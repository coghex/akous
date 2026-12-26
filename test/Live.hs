-- | Playing live, as a game does it. No test here opens a sound card or looks for one.
-- Most of them are the audio thread themselves, so that they decide when it does what.
module Live
    ( spec, countMaterial, eventually, countFreed
    , Tracks' (..), withTracks, prepared, draws
    , Hooks (..), counting, countingBy
    , Desk (..), voices, effectVoices, withDesk, withDeskOf, ask, settle, advance, bits, silent
    , Card, cCard, cCardDestroy, cCards, cCardFault, cCardStopTime, cNoCardsOrTime, cClock, cClockMove, cClockHold
    ) where

import Akous
import Akous.Engine (Cards, Engine, Performance, Report (..), carriedOut, createCue, createPerformance, destroyPerformance, renderEngine, report)
import Akous.Live (Driver (..), Means (..), outputDriver, prepareWith, usualMeans, withAkousBy)
import Akous.Request (Prepared (..))
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Bits (shiftR, xor)
import Data.IORef
import Data.List (isInfixOf)
import Data.Word (Word64, Word8)
import Foreign.C.Types (CFloat (..), CInt (..), CSize (..))
import Foreign.Concurrent (addForeignPtrFinalizer)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Clock (getMonotonicTime)
import GHC.Float (castFloatToWord32)
import HeldUp (heldUp)
import Scores (at, endAt, midi, track)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec hiding (before)
import Tracks (loaded, musicAt, put, putBytes)

foreign import ccall unsafe "akous_resume" cResume :: Ptr Performance -> IO ()
foreign import ccall safe "akous_render" cRender :: Ptr Performance -> Ptr () -> CSize -> Ptr CFloat -> IO CInt

foreign import ccall unsafe "test_no_cards_or_time" cNoCardsOrTime :: IO (Ptr Cards)
foreign import ccall unsafe "test_card_stop_time" cCardStopTime :: Ptr Card -> IO ()
foreign import ccall unsafe "test_clock" cClock :: IO Word64
foreign import ccall unsafe "test_clock_move" cClockMove :: Word64 -> IO ()
foreign import ccall unsafe "test_clock_hold" cClockHold :: CInt -> IO ()

data Card
foreign import ccall unsafe "test_no_cards" cNoCards :: IO (Ptr Cards)
foreign import ccall unsafe "test_card_create" cCard :: CInt -> CInt -> CInt -> CSize -> IO (Ptr Card)
foreign import ccall unsafe "test_card_destroy" cCardDestroy :: Ptr Card -> IO ()
foreign import ccall unsafe "test_card_cards" cCards :: Ptr Card -> IO (Ptr Cards)
foreign import ccall unsafe "test_card_change" cCardChange :: Ptr Card -> CInt -> IO ()
foreign import ccall unsafe "test_card_fault" cCardFault :: Ptr Card -> CInt -> IO ()
foreign import ccall unsafe "test_card_open" cCardOpen :: Ptr Card -> IO CInt
foreign import ccall unsafe "test_card_count" cCardCount :: Ptr Card -> IO CSize
foreign import ccall unsafe "test_card_heard" cCardHeard :: Ptr Card -> IO (Ptr CFloat)

-- Tracks.

-- Two that differ, one of a minute, and one without any length. In the first a note without
-- a note-off starts at a quarter of a second, and it lasts for three.
data Tracks' = Tracks' { first, second, minute, empty :: Track }

withTracks :: (Tracks' -> IO a) -> IO a
withTracks action = inTemporaryDirectory $ \directory -> do
    let load name score tailSeconds instrument = do
            putBytes (directory </> name ++ ".mid") (midi 480 [track score])
            put (directory </> name ++ ".toml")
                ["score = '" ++ name ++ ".mid'", "tail_seconds = " ++ tailSeconds, "[channels]", "1 = { instrument = '" ++ instrument ++ "' }", "[music]", "top_hz = 3500"]
            loadTrack (directory </> name ++ ".toml") >>= loaded
        note key = [0x90, key, 100] :: [Word8]
        noteOff key = [0x80, key, 0]
    put (directory </> "saw.toml") ["[[oscillator]]", "waveform = 'saw'", "[[noise]]", "color = 'white'", "level = 0.2", "[envelope]", "attack_ms = 5", "decay_ms = 50", "sustain = 0.7", "release_ms = 300"]
    put (directory </> "sine.toml") ["[[oscillator]]", "waveform = 'sine'", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 100"]
    action =<< Tracks'
        <$> load "first" [at 0 (note 57), at 240 (note 64), at 480 (noteOff 57), at 480 (note 60), at 480 (noteOff 60), endAt 720] "0.5" "saw.toml"
        <*> load "second" [at 0 (note 69), at 1440 (noteOff 69), endAt 0] "0.25" "saw.toml"
        <*> load "minute" [at 0 (note 69), endAt 57600] "0" "sine.toml"
        <*> load "empty" [endAt 0] "0" "sine.toml"

prepared :: Akous -> Track -> IO Prepared
prepared akous file = prepareTrack akous file >>= either (fail . show) pure

-- An Akous whose performances are counted, and can be held up or refused.

data Hooks = Hooks
    { making :: IORef (IO Bool)
    -- ^ Done before a performance is made. Whether there is memory for it.
    , collecting :: IORef (IO ())
    , between :: IORef [IO ()]
    -- ^ The first is done at the next gap between two reads of what other threads change, the
    -- second at the one after that, and so on.
    , madeCount, freedCount :: IORef Int
    , cueing :: IORef (IO Bool)
    -- ^ The same as the first, for the cue of an effect.
    , timedCount :: IORef Int
    -- ^ How many requests have got their time.
    }

-- | All performances must be freed when this returns, however it does.
counting :: (Output -> IO Driver) -> Settings -> (Hooks -> Akous -> IO a) -> IO a
counting = countingBy (readClock usualMeans)

-- | With another clock.
countingBy :: IO Word64 -> (Output -> IO Driver) -> Settings -> (Hooks -> Akous -> IO a) -> IO a
countingBy time open settings action = do
    hooks <- Hooks <$> newIORef (pure True) <*> newIORef (pure ()) <*> newIORef [] <*> newIORef 0 <*> newIORef 0 <*> newIORef (pure True) <*> newIORef 0
    let means = Means
            { openDriver = open
            , makePerformance = \material number place -> do
                memory <- join (readIORef (making hooks))
                if not memory then pure nullPtr else do
                    count (madeCount hooks)
                    createPerformance material number place
            , freePerformance = \performance -> count (freedCount hooks) >> destroyPerformance performance
            , makeCue = \made effect -> do
                memory <- join (readIORef (cueing hooks))
                if memory then createCue made effect else pure nullPtr
            , beforeCollecting = join (readIORef (collecting hooks))
            , readClock = time <* count (timedCount hooks)
            , betweenReads = join (atomicModifyIORef' (between hooks) (\acts -> (drop 1 acts, sequence_ (take 1 acts))))
            }
        count counter = atomicModifyIORef' counter (\n -> (n + 1, ()))
    result <- try (withAkousBy means settings (action hooks))
    made <- readIORef (madeCount hooks)
    readIORef (freedCount hooks) `shouldReturn` made
    either (throwIO :: SomeException -> IO a) pure result

-- | An Akous whose audio thread is the test.
data Desk = Desk
    { deskAkous :: Akous
    , deskHooks :: Hooks
    , deskEngine :: Ptr Engine
    , deskRate :: Int
    , deskAccepted :: IORef Word64
    , deskProblem :: IORef (Maybe String)
    -- ^ That of the sound card.
    }

voices, effectVoices :: Int
voices = 8
effectVoices = 4

withDesk :: Int -> (Desk -> IO a) -> IO a
withDesk = withDeskOf effectVoices

-- | With a number of voices for effects.
withDeskOf :: Int -> Int -> (Desk -> IO a) -> IO a
withDeskOf forEffects rate action = do
    started <- newEmptyMVar
    card <- newIORef Nothing
    let driver = Driver rate (putMVar started) (pure ()) (readIORef card)
    counting (const (pure driver)) (Settings Silence voices forEffects 5) $ \hooks akous -> do
        engine <- takeMVar started
        accepted <- newIORef 0
        action (Desk akous hooks engine rate accepted card)

-- | Make a request that must be accepted.
ask :: Desk -> (Akous -> IO Accepted) -> IO ()
ask desk wanted = do
    wanted (deskAkous desk) `shouldReturn` Accepted
    modifyIORef' (deskAccepted desk) (+ 1)

-- | Wait for something, for a long time.
eventually :: String -> IO Bool -> IO ()
eventually what check = timeout 30000000 waiting >>= maybe (expectationFailure ("never: " ++ what)) pure
  where
    waiting = check >>= \done -> unless done (threadDelay 500 >> waiting)

-- | Have the audio thread carry out everything that was asked for, without any time going
-- by for the music. The last request is one that does nothing, for one that gets no memory
-- is never carried out.
settle :: Desk -> IO ()
settle desk = do
    ask desk (`setMusicLevel` (0 / 0))
    number <- readIORef (deskAccepted desk)
    eventually "all requests carried out" $ do
        void (advance desk 0)
        (>= number) . reportCarried <$> report (deskEngine desk)

-- | The next frames, interleaved.
advance :: Desk -> Int -> IO [Float]
advance desk frames = allocaArray (2 * frames + 1) $ \output -> do
    renderEngine (deskEngine desk) frames output
    map (\(CFloat value) -> value) <$> peekArray (2 * frames) output

-- | What a performance alone plays from a frame of a track.
alone :: Prepared -> Word64 -> Int -> IO [Float]
alone file place frames = withForeignPtr (preparedMaterial file) $ \material ->
    bracket (createPerformance material voices place) destroyPerformance $ \performance ->
        allocaArray (2 * frames) $ \output -> do
            cResume performance
            void (cRender performance nullPtr (fromIntegral frames) output)
            map (\(CFloat value) -> value) <$> peekArray (2 * frames) output

bits :: [Float] -> [Float] -> IO ()
bits actual expected = do
    length actual `shouldBe` length expected
    -- Only a few, for hspec takes very long to compare long lists.
    take 5 [index | (index, a, b) <- zip3 [0 :: Int ..] actual expected, castFloatToWord32 a /= castFloatToWord32 b] `shouldBe` []

silent :: [Float] -> Expectation
silent output = take 5 (filter (/= 0) output) `shouldBe` []

-- | The music that was just asked for plays on from a frame. What it replaced has 50 ms to
-- fade, and after that it is alone.
playsFrom :: Desk -> Prepared -> Word64 -> IO ()
playsFrom desk file place = do
    let fade = deskRate desk `div` 20 + 1
        frames = fade + 1000
    actual <- advance desk frames
    expected <- alone file place frames
    drop (2 * fade) actual `bits` drop (2 * fade) expected
    any ((> 0.001) . abs) expected `shouldBe` True

music :: Desk -> IO (MusicState, Double, Double)
music desk = (\now -> (statusMusic now, statusPosition now, statusLength now)) <$> status (deskAkous desk)

-- | The status is this while the requests wait, and once they have been carried out.
bothWays :: Desk -> (MusicState, Double, Double) -> IO ()
bothWays desk expected = do
    music desk `shouldReturn` expected
    settle desk
    music desk `shouldReturn` expected

draws :: Word64 -> [Word64]
draws seed = mixed : draws next
  where
    next = seed + 0x9e3779b97f4a7c15
    step shift factor value = (value `xor` (value `shiftR` shift)) * factor
    mixed = let z = step 27 0x94d049bb133111eb (step 30 0xbf58476d1ce4e5b9 next) in z `xor` (z `shiftR` 31)

-- | Every kind of request, with some that would do nothing.
kinds :: Prepared -> [Akous -> IO Accepted]
kinds file = [(`play` file), pause, resume, stop, (`seek` 1), (`setMusicLevel` 0.5), (`seek` (0 / 0)), (`setMusicLevel` (0 / 0)), (`setEffectsLevel` 0.5)]

-- | Counts what is freed once nothing refers to it.
countMaterial :: IORef Int -> Prepared -> IO ()
countMaterial freed file = countFreed freed (preparedMaterial file)

countFreed :: IORef Int -> ForeignPtr a -> IO ()
countFreed freed pointer = addForeignPtrFinalizer pointer (atomicModifyIORef' freed (\n -> (n + 1, ())))

spec :: Spec
spec = around withTracks $ do
    describe "a track" $ do
        it "sounds as it does when it is rendered, and is finished at its end" $ \Tracks' {first} -> withDesk 44100 $ \desk -> do
            (score, frames) <- musicAt 44100 first
            rendering <- render (RenderSettings 44100 voices 1 5) score (Effects [] [] 1) [fromIntegral frames] >>= either (fail . show) pure
            expected <- audioSamples (renderedAudio rendering)
            file <- prepared (deskAkous desk) first
            music desk `shouldReturn` (Stopped, 0, 0)
            ask desk (`play` file)
            bothWays desk (Playing, 0, fromIntegral frames / 44100)
            start <- advance desk 1000
            music desk `shouldReturn` (Playing, 1000 / 44100, fromIntegral frames / 44100)
            rest <- advance desk (fromIntegral frames - 1000)
            (start ++ rest) `bits` expected
            music desk `shouldReturn` (Finished, fromIntegral frames / 44100, fromIntegral frames / 44100)
            void (advance desk 2205)
            advance desk 500 >>= silent

        it "can be played again and again" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            file <- prepared (deskAkous desk) first
            forM_ [1 :: Int .. 12] $ \_ -> ask desk (`play` file) >> settle desk >> playsFrom desk file 0

        it "is refused for the reason that render gives at that rate" $ \_ -> inTemporaryDirectory $ \directory -> do
            putBytes (directory </> "score.mid") (midi 480 [track [at 0 [0x90, 60, 100], endAt 480]])
            put (directory </> "bright.toml") ["[[oscillator]]", "waveform = 'saw'", "[filter]", "kind = 'ladder'", "cutoff_hz = 11500", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]
            put (directory </> "track.toml") ["score = 'score.mid'", "[channels]", "1 = { instrument = 'bright.toml' }"]
            bright <- loadTrack (directory </> "track.toml") >>= loaded
            withDesk 48000 $ \desk -> void (prepared (deskAkous desk) bright)
            (score, frames) <- musicAt 22050 bright
            Left expected <- render (RenderSettings 22050 voices 1 5) score (Effects [] [] 1) [fromIntegral frames]
            withDesk 22050 $ \desk -> do
                Left found <- prepareTrack (deskAkous desk) bright
                found `shouldBe` expected

        it "uses the voices and the seed that were set" $ \Tracks' {first} -> do
            let start voices' seed = do
                    started <- newEmptyMVar
                    withAkousBy usualMeans {openDriver = const (pure (Driver 8000 (putMVar started) (pure ()) (pure Nothing)))}
                        (Settings Silence voices' 16 seed) $ \akous -> do
                            engine <- takeMVar started
                            file <- prepared akous first
                            play akous file `shouldReturn` Accepted
                            let desk = Desk akous undefined engine 8000 undefined undefined
                            eventually "played" (advance desk 0 >> (== 1) . reportCarried <$> report engine)
                            advance desk 6000
            usual <- start 8 5
            (== usual) <$> start 8 5 `shouldReturn` True
            (== usual) <$> start 8 6 `shouldReturn` False
            (== usual) <$> start 1 5 `shouldReturn` False

    describe "status" $ do
        it "is the same before the audio thread has taken a request and after" $ \Tracks' {first, second, empty} -> withDesk 8010 $ \desk -> do
            files <- mapM (prepared (deskAkous desk)) [first, second, empty]
            let go _ 0 = pure ()
                go (a : b : c : more) n = do
                    let place = fromIntegral (b `mod` 4000) / 1000 - 0.3
                        burst = 1 + fromIntegral (a `mod` 3) :: Int
                    forM_ (zip [0 ..] (take burst (draws c))) $ \(i, d) -> ask desk $ case (d + i) `mod` 7 of
                        0 -> (`play` (files !! fromIntegral (d `div` 7 `mod` 3)))
                        1 -> pause
                        2 -> resume
                        3 -> stop
                        4 -> (`setMusicLevel` place)
                        _ -> (`seek` place)
                    waiting <- status (deskAkous desk)
                    settle desk
                    status (deskAkous desk) `shouldReturn` waiting
                    -- Long enough for every fade, so that settling never has to wait for one.
                    void (advance desk (401 + fromIntegral (c `mod` 3000)))
                    go more (n - 1 :: Int)
                go _ _ = pure ()
            go (draws 3) 300

        it "goes on by exactly 20 seconds with two seeks of 10, and only to the end near it" $ \Tracks' {minute} -> withDesk 48000 $ \desk -> do
            file <- prepared (deskAkous desk) minute
            let forward = ask desk $ \akous -> status akous >>= seek akous . (+ 10) . statusPosition
            ask desk (`play` file)
            settle desk
            void (advance desk 12345)
            forward >> forward
            bothWays desk (Playing, 20 + 12345 / 48000, 60)
            void (advance desk 4800)
            replicateM_ 5 forward
            bothWays desk (Finished, 60, 60)
            void (advance desk 4800)
            ask desk (`seek` 45) >> ask desk pause
            replicateM_ 2 forward
            bothWays desk (Finished, 60, 60)

        it "counts a seek to the nearest frame, and to the later of two" $ \Tracks' {minute} -> withDesk 8000 $ \desk -> do
            file <- prepared (deskAkous desk) minute
            ask desk (`play` file) >> ask desk pause
            forM_ [(1, 8000), (1.00005, 8000), (1.0001, 8001), (0.00006, 0), (1 / 128, 63), (3 / 128, 188), (5 / 128, 313), (0.00007, 1), (0, 0), (-0.0001, 0), (-1e300, 0), (-1 / 0, 0), (59.9998, 479998)] $ \(time, frame) -> do
                ask desk (`seek` time)
                bothWays desk (Paused, frame / 8000, 60)
                void (advance desk 401)
            forM_ [60, 59.99995, 60.1, 1e300, 1 / 0] $ \time -> do
                ask desk (`play` file) >> ask desk pause >> ask desk (`seek` time)
                bothWays desk (Finished, 60, 60)
                void (advance desk 401)
            ask desk (`play` file) >> ask desk (`seek` 2) >> ask desk (`seek` (0 / 0))
            bothWays desk (Playing, 2, 60)

        it "has the level that was last asked for, limited to 0 to 1" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            statusLevel <$> status akous `shouldReturn` 1
            forM_ [(0.25, 0.25), (-1, 0), (7, 1), (1 / 0, 1), (0.5, 0.5), (0 / 0, 0.5), (-1 / 0, 0), (0.75, 0.75)] $ \(asked, expected) -> do
                ask desk (`setMusicLevel` asked)
                statusLevel <$> status akous `shouldReturn` expected
            file <- prepared akous first
            ask desk (`play` file)
            settle desk
            statusLevel <$> status akous `shouldReturn` 0.75
            void (advance desk 401)
            actual <- advance desk 1000
            expected <- drop 802 <$> alone file 0 1401
            maximum (zipWith (\a b -> abs (a - 0.75 * b)) actual expected) `shouldSatisfy` (< 1e-6)

        it "is one that there was, whatever is carried out while it is made" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
                memory = writeIORef (making (deskHooks desk)) . pure
                -- What is asked for and carried out between the two things that status reads.
                during requests = do
                    -- The second time takes what the first has carried out from the queue.
                    writeIORef (between (deskHooks desk)) [forM_ requests (ask desk) >> settle desk >> settle desk]
                    found <- status akous
                    -- The settling did not take the place of the status.
                    status akous `shouldReturn` found
                    pure (statusMusic found, statusPosition found, statusLevel found, length (statusProblems found))
            file <- prepared akous first
            during [(`setMusicLevel` 0.5), (`play` file)] `shouldReturn` (Playing, 0, 0.5, 0)
            during [(`seek` 1), pause, (`setMusicLevel` 0.25)] `shouldReturn` (Paused, 1, 0.25, 0)
            during [stop, (`setMusicLevel` 1)] `shouldReturn` (Stopped, 0, 1, 0)
            memory False >> ask desk (`play` file)
            eventually "without memory" (not . null . statusProblems <$> status akous)
            void (advance desk 401)
            memory True
            during [(`play` file), (`seek` 2)] `shouldReturn` (Playing, 2, 1, 0)

        it "is one that there was when the track ends by itself while it is made" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            file <- prepared akous first
            let total = fromIntegral (preparedFrames file) / 8000
            forM_ [([pause], (Finished, total)), ([pause, (`seek` 1)], (Playing, 1)), ([stop], (Stopped, 0)), ([], (Finished, total))] $ \(requests, expected) -> do
                ask desk (`play` file) >> ask desk (`seek` (total - 0.01)) >> settle desk
                writeIORef (between (deskHooks desk)) [advance desk 100 >> forM_ requests (ask desk)]
                found <- status akous
                (statusMusic found, statusPosition found) `shouldBe` expected
                settle desk
                (\(state, position, _) -> (state, position)) <$> music desk `shouldReturn` expected
                void (advance desk 401)

        -- Everything that status combines, and everything that changes any of it.
        it "is one that there was, whichever two things happen in whichever gap of it" $ \Tracks' {first, second} -> do
            let events =
                    [ ("pause", \desk _ -> ask desk pause)
                    , ("seek", \desk _ -> ask desk (`seek` 1))
                    , ("stop", \desk _ -> ask desk stop)
                    , ("resume", \desk _ -> ask desk resume)
                    , ("play", \desk file -> ask desk (`play` file))
                    , ("level", \desk _ -> ask desk (`setMusicLevel` 0.5))
                    , ("carried out", \desk _ -> settle desk >> settle desk)
                    , ("the end of the track or some time", \desk _ -> void (advance desk 100))
                    , ("no memory", \desk file -> do
                        writeIORef (making (deskHooks desk)) (pure False)
                        ask desk (`play` file)
                        eventually "without memory" (any ("memory" `isInfixOf`) . statusProblems <$> status (deskAkous desk))
                        writeIORef (making (deskHooks desk)) (pure True))
                    , ("the card", \desk _ -> writeIORef (deskProblem desk) (Just "gone"))
                    ]
            wrong <- fmap concat $ forM [0, 1 :: Int] $ \gap -> fmap concat $ forM events $ \(name1, event1) -> forM events $ \(name2, event2) ->
                withDesk 8000 $ \desk -> do
                    let akous = deskAkous desk
                    file <- prepared akous first
                    other <- prepared akous second
                    ask desk (`play` file) >> settle desk >> void (advance desk 401)
                    ask desk (`seek` (fromIntegral (preparedFrames file) / 8000 - 0.01)) >> settle desk
                    -- What a status is while nothing else happens. This is the only thread that
                    -- does anything, and it is not in the middle of one.
                    start <- status akous
                    history <- newIORef [start]
                    let happen event = event desk other >> status akous >>= \now -> modifyIORef' history (now :)
                    writeIORef (between (deskHooks desk)) (replicate gap (pure ()) ++ [happen event1 >> happen event2])
                    found <- status akous
                    all' <- readIORef history
                    length all' `shouldBe` 3
                    -- The worker may just have made a performance, and the problem of memory is gone.
                    after' <- status akous
                    pure [(gap, name1, name2, found) | found `notElem` after' : all']
            take 5 (concat wrong) `shouldBe` []

        it "is one that there was, while another thread keeps asking" $ \Tracks' {minute} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            file <- prepared akous minute
            ask desk (`play` file) >> ask desk stop >> settle desk
            over <- newIORef False
            ended <- newEmptyMVar
            let repeating act = void (forkFinally act (putMVar ended))
                until' act = readIORef over >>= \done -> unless done (act >> yield >> until' act)
                -- A time and then a level that belongs to it, which only one thread asks for.
                insist wanted = wanted akous >>= \done -> when (done == Refused) (readIORef over >>= \late -> unless late (yield >> insist wanted))
                asking n = readIORef over >>= \done -> unless done $ do
                    insist (`seek` fromIntegral n)
                    insist (`setMusicLevel` (fromIntegral n / 64))
                    asking ((n + 1) `mod` 50 :: Int)
            insist (`setMusicLevel` (49 / 64))
            insist (`seek` 49)
            (do repeating (until' (void (advance desk 1)))
                repeating (asking 0)
                found <- replicateM 20000 (status akous <* yield)
                let belongs now = level == time || (level + 1) `mod` 50 == time
                      where (time, level) = (round (statusPosition now), round (64 * statusLevel now)) :: (Int, Int)
                take 3 (filter (not . belongs) found) `shouldBe` []
                length (filter ((> 5) . statusPosition) found) `shouldSatisfy` (> 0))
                `finally` (writeIORef over True >> replicateM_ 2 (takeMVar ended))

    describe "the current track" $ do
        let track' desk = statusTrack <$> status (deskAkous desk)
            both desk expected = do
                track' desk `shouldReturn` expected
                settle desk
                track' desk `shouldReturn` expected
                -- Its length goes with it.
                now <- status (deskAkous desk)
                statusLength now `shouldBe` maybe 0 preparedSeconds (statusTrack now)
        it "is the one that was prepared by the same call, before and after each request is carried out" $ \Tracks' {first, second, empty} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            one <- prepared akous first
            same <- prepared akous first
            two <- prepared akous second
            none <- prepared akous empty
            [[a == b | b <- [one, same, two, none]] | a <- [one, same, two, none]]
                `shouldBe` [[a == b | b <- [1 .. 4]] | a <- [1 .. 4 :: Int]]
            both desk Nothing
            forM_ (drop 1 (kinds one)) $ \wanted -> ask desk wanted >> both desk Nothing
            forM_ [one, same, two, none, one, one, same] $ \file -> do
                ask desk (`play` file) >> both desk (Just file)
                forM_ (drop 1 (kinds file)) $ \wanted -> ask desk wanted >> both desk (Just file)
                -- Also at its end, and after a stop there.
                ask desk (`seek` 99) >> both desk (Just file)
                void (advance desk 401)
                both desk (Just file)
                ask desk stop >> both desk (Just file)
            -- With others that wait, the last one is.
            mapM_ (ask desk) [(`play` two), pause, (`play` none), stop, (`play` one), (`seek` 1)]
            both desk (Just one)

        it "is the one before a play that gets no memory" $ \Tracks' {first, second} -> withDesk 8000 $ \desk -> do
            one <- prepared (deskAkous desk) first
            two <- prepared (deskAkous desk) second
            let without wanted = do
                    entered <- newEmptyMVar
                    gate <- newEmptyMVar
                    writeIORef (making (deskHooks desk)) (putMVar entered () >> takeMVar gate >> pure False)
                    ask desk wanted
                    takeMVar entered
                    -- It is the new one until that is known.
                    during <- track' desk
                    putMVar gate ()
                    eventually "without memory" (not . null . statusProblems <$> status (deskAkous desk))
                    writeIORef (making (deskHooks desk)) (pure True)
                    pure during
            without (`play` one) `shouldReturn` Just one
            both desk Nothing
            ask desk (`play` one) >> both desk (Just one)
            without (`play` two) `shouldReturn` Just two
            both desk (Just one)
            music desk `shouldReturn` (Playing, 0, preparedSeconds one)

        it "is the last that could be made, with two plays and a stop in the queue" $ \Tracks' {first, second, minute} ->
            forM_ [True, False] $ \bothFail -> withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                [a, b, c] <- mapM (prepared akous) [first, second, minute]
                ask desk (`play` a) >> settle desk >> void (advance desk 1000)
                gate <- newEmptyMVar
                tries <- newIORef (0 :: Int)
                writeIORef (making (deskHooks desk)) $ do
                    readMVar gate
                    number <- atomicModifyIORef' tries (\n -> (n + 1, n))
                    pure (number == 0 && not bothFail)
                mapM_ (ask desk) [(`play` b), (`play` c), stop]
                track' desk `shouldReturn` Just c
                putMVar gate ()
                settle desk
                let left = if bothFail then a else b
                both desk (Just left)
                music desk `shouldReturn` (Stopped, 0, preparedSeconds left)
                length . statusProblems <$> status akous `shouldReturn` 1
                -- And that is what plays then.
                writeIORef (making (deskHooks desk)) (pure True)
                ask desk resume >> settle desk
                playsFrom desk left 0

        it "is none once the Akous is closed, and holds nothing that was replaced" $ \Tracks' {empty} -> do
            freed <- newIORef 0
            akous <- withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                    -- Without any length, so that there is no performance that the worker waits for.
                    new = prepared akous empty >>= \file -> file <$ countMaterial freed file
                new >>= \file -> ask desk (`play` file) >> settle desk
                file <- new
                ask desk (`play` file)
                -- For the worker to hand it on and find nothing more to do.
                threadDelay 100000
                eventually "carried out" (advance desk 0 >> (>= 3) . reportCarried <$> report (deskEngine desk))
                eventually "freed" (performMajorGC >> threadDelay 1000 >> (== (1 :: Int)) <$> readIORef freed)
                both desk (Just file)
                pure akous
            statusTrack <$> status akous `shouldReturn` Nothing
            eventually "all freed" (performMajorGC >> threadDelay 1000 >> (== 2) <$> readIORef freed)

        it "has its length before it is played, at the rate of its Akous" $ \Tracks' {first, minute, empty} -> forM_ [8000, 44100] $ \rate -> withDesk rate $ \desk -> do
            files <- mapM (prepared (deskAkous desk)) [first, minute, empty]
            frames <- mapM (fmap snd . musicAt rate) [first, minute, empty]
            map preparedSeconds files `shouldBe` [fromIntegral n / fromIntegral rate | n <- frames]
            drop 1 (map preparedSeconds files) `shouldBe` [60, 0]
            forM_ files $ \file -> do
                ask desk (`play` file)
                statusLength <$> status (deskAkous desk) `shouldReturn` preparedSeconds file

    describe "after a stop" $ do
        it "seeks in silence, and plays from there" $ \Tracks' {first} -> withDesk 48000 $ \desk -> do
            file <- prepared (deskAkous desk) first
            let total = fromIntegral (preparedFrames file) / 48000
                quiet position = bothWays desk (Stopped, position, total) >> advance desk 700 >>= silent
                stopped = ask desk stop >> settle desk >> void (advance desk 2401)
            ask desk (`play` file) >> settle desk >> void (advance desk 30000)
            stopped
            quiet 0
            forM_ [(1, 1), (0.25, 0.25), (-4, 0), (2, 2), (0 / 0, 2), (1e9, total), (0.5, 0.5)] $ \(time, position) ->
                ask desk (`seek` time) >> quiet position
            ask desk pause >> quiet 0.5
            -- Within the score, where a note is held that has no note-off.
            ask desk resume
            bothWays desk (Playing, 0.5, total)
            playsFrom desk file 24000
            stopped
            ask desk (`seek` 1) >> quiet 1
            ask desk stop >> quiet 0
            ask desk resume >> bothWays desk (Playing, 0, total)
            playsFrom desk file 0
            stopped
            ask desk (`seek` total) >> quiet total
            ask desk resume >> bothWays desk (Playing, 0, total)
            playsFrom desk file 0
            -- While the old music still fades, and all at once.
            ask desk stop >> settle desk >> void (advance desk 100)
            ask desk (`seek` 1.5) >> ask desk resume >> bothWays desk (Playing, 1.5, total)
            playsFrom desk file 72000
            ask desk stop >> ask desk (`seek` 0.75) >> ask desk resume >> bothWays desk (Playing, 0.75, total)
            playsFrom desk file 36000

        it "does the same for a track without any length, in silence" $ \Tracks' {empty} -> withDesk 48000 $ \desk -> do
            file <- prepared (deskAkous desk) empty
            ask desk (`play` file) >> bothWays desk (Finished, 0, 0)
            ask desk stop >> bothWays desk (Stopped, 0, 0)
            forM_ [(`seek` 1), (`seek` (-1)), (`seek` (0 / 0)), pause, stop] $ \wanted -> ask desk wanted >> bothWays desk (Stopped, 0, 0)
            ask desk resume >> bothWays desk (Finished, 0, 0)
            ask desk (`seek` 1) >> bothWays desk (Finished, 0, 0)
            advance desk 5000 >>= silent

        it "is different from before any play, when nothing does anything" $ \Tracks' {first} -> withDesk 48000 $ \desk -> do
            forM_ [stop, resume, pause, (`seek` 1), resume] $ \wanted -> ask desk wanted >> bothWays desk (Stopped, 0, 0)
            advance desk 1000 >>= silent
            readIORef (madeCount (deskHooks desk)) `shouldReturn` 0
            file <- prepared (deskAkous desk) first
            ask desk (`play` file) >> settle desk >> playsFrom desk file 0

    describe "requests that wait together" $ do
        let together name wanted = it name $ \Tracks' {first, second} -> withDesk 8000 $ \desk -> do
                one <- prepared (deskAkous desk) first
                two <- prepared (deskAkous desk) second
                ask desk (`play` one) >> settle desk >> void (advance desk 3000)
                let (requests, state, place, ofSecond) = wanted one two
                    file = if ofSecond then two else one
                mapM_ (ask desk) requests
                bothWays desk (state, place, fromIntegral (preparedFrames file) / 8000)
                if state == Stopped then advance desk 401 >> advance desk 1000 >>= silent
                    else playsFrom desk file (round (place * 8000))
        together "are two seeks" $ \_ _ -> ([(`seek` 2), (`seek` 0.5)], Playing, 0.5, False)
        together "are a play of another track and a seek" $ \_ two -> ([(`play` two), (`seek` 0.5)], Playing, 0.5, True)
        together "are the same track twice, with a seek between" $ \one _ -> ([(`play` one), (`seek` 1), (`play` one)], Playing, 0, False)
        together "are a seek and a stop" $ \_ _ -> ([(`seek` 1), stop], Stopped, 0, False)
        together "are a stop, a seek and a resume" $ \_ _ -> ([stop, (`seek` 1), resume], Playing, 1, False)

        it "do what they should when the track ends before they are carried out" $ \Tracks' {first, second} ->
            withDesk 8000 $ \desk -> do
                one <- prepared (deskAkous desk) first
                two <- prepared (deskAkous desk) second
                let total = fromIntegral (preparedFrames one) / 8000
                    ended = (Finished, total, total)
                forM_ [ ([pause], ended), ([resume], ended), ([pause, resume], ended), ([stop], (Stopped, 0, total))
                      , ([(`seek` 1)], (Playing, 1, total)), ([(`seek` 99)], ended)
                      , ([(`play` two)], (Playing, 0, fromIntegral (preparedFrames two) / 8000)) ] $ \(requests, expected) -> do
                    ask desk (`play` one) >> ask desk (`seek` (total - 0.01)) >> settle desk
                    gate <- newEmptyMVar
                    writeIORef (collecting (deskHooks desk)) (readMVar gate)
                    -- The worker may be past that point, but then this is all that it hands on.
                    ask desk (`setMusicLevel` 1)
                    mapM_ (ask desk) requests
                    void (advance desk 100)
                    music desk `shouldReturn` expected
                    writeIORef (collecting (deskHooks desk)) (pure ())
                    putMVar gate ()
                    bothWays desk expected
                    void (advance desk 401)

    describe "a request" $ do
        it "is refused while 64 wait, whatever it asks for, and changes nothing" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            file <- prepared akous first
            ask desk (`play` file) >> settle desk >> void (advance desk 1000)
            ask desk (`setMusicLevel` 1) >> ask desk (`seek` 1)
            replicateM_ 61 (ask desk (`seek` (0 / 0)))
            ask desk pause
            before <- status akous
            forM_ (kinds file) $ \wanted -> wanted akous `shouldReturn` Refused
            status akous `shouldReturn` before
            statusMusic before `shouldBe` Paused
            eventually "carried out" (advance desk 0 >> (== 66) . reportCarried <$> report (deskEngine desk))
            status akous `shouldReturn` before
            ask desk resume >> settle desk
            playsFrom desk file 8000

        it "is not refused for what has been carried out since it looked" $ \_ -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
                hooks = deskHooks desk
            replicateM_ 63 (ask desk (`setMusicLevel` 1))
            gate <- newEmptyMVar
            -- Two find 63 that wait. Then these are carried out, and both join. The worker is held
            -- up, for it would tidy the queue.
            let carry = do
                    eventually "carried out" (advance desk 0 >> (== 63) . reportCarried <$> report (deskEngine desk))
                    writeIORef (collecting hooks) (readMVar gate)
            writeIORef (between hooks) [writeIORef (between hooks) [carry] >> ask desk stop]
            stop akous `shouldReturn` Accepted
            writeIORef (collecting hooks) (pure ()) >> putMVar gate ()
            eventually "both" (advance desk 0 >> (== 65) . reportCarried <$> report (deskEngine desk))

        it "finds room as soon as others are carried out, although their block is not at its end" $ \Tracks' {minute} -> withDesk 48000 $ \desk -> do
            let akous = deskAkous desk
                engine = deskEngine desk
                -- Until the block was long enough for all of this.
                attempt :: Int -> IO ()
                attempt seconds = do
                    file <- prepared akous minute
                    ask desk stop >> settle desk >> void (advance desk 2401)
                    ask desk (`play` file) >> ask desk (`seek` 1)
                    replicateM_ 61 (ask desk (`setMusicLevel` 1))
                    ask desk (`setMusicLevel` 0.5)
                    number <- readIORef (deskAccepted desk)
                    stop akous `shouldReturn` Refused
                    -- For the worker to hand all of them on, for the block takes no more after it
                    -- has begun. If it does not, this is tried again.
                    threadDelay 200000
                    waited <- status akous
                    earlier <- reportNumber <$> report engine
                    ended <- newEmptyMVar
                    void $ forkIO $ allocaArray (2 * 48000 * seconds) (renderEngine engine (48000 * seconds)) >> putMVar ended ()
                    void (timeout 1000000 (let wait = carriedOut engine >>= \done -> unless (done == number) (yield >> wait) in wait))
                    during <- status akous
                    accepted <- replicateM 64 (pause akous)
                    full <- pause akous
                    asked <- status akous
                    later <- reportNumber <$> report engine
                    takeMVar ended
                    modifyIORef' (deskAccepted desk) (+ fromIntegral (length (filter (== Accepted) (full : accepted))))
                    asked' <- readIORef (deskAccepted desk)
                    eventually "drained" (advance desk 0 >> (== asked') <$> carriedOut engine)
                    if later /= earlier then attempt (2 * seconds) else do
                        during `shouldBe` waited
                        (statusMusic during, statusPosition during, statusLevel during) `shouldBe` (Playing, 1, 0.5)
                        (all (== Accepted) accepted, full) `shouldBe` (True, Refused)
                        asked `shouldBe` waited {statusMusic = Paused}
            attempt 8

        it "is accepted or refused as at some moment while it was made, whichever two things happen then" $ \Tracks' {first} -> do
            -- The first that waits is a play whose performance is still being made. Each says how
            -- many wait after it, and 64 is the most.
            let events =
                    [ ("another request", \desk _ number -> do
                        done <- setMusicLevel (deskAkous desk) 1
                        done `shouldBe` (if number < 64 then Accepted else Refused)
                        pure (min 64 (number + 1)))
                    , ("no memory", \desk release number -> do
                        tried <- release False
                        if not tried then pure number else do
                            eventually "given up" (not . null . statusProblems <$> status (deskAkous desk))
                            pure (number - 1))
                    , ("all carried out", \desk release _ -> do
                        void (release True)
                        -- Nothing tidies the queue here but the worker, and not always.
                        last' <- readIORef (deskAccepted desk)
                        eventually "carried out" (advance desk 0 >> (>= last') . reportCarried <$> report (deskEngine desk))
                        pure (0 :: Int))
                    ]
            wrong <- fmap concat $ forM [0, 1 :: Int] $ \gap -> fmap concat $ forM [62, 63, 64] $ \before' ->
                fmap concat $ forM events $ \(name1, event1) -> forM events $ \(name2, event2) -> withDesk 8000 $ \desk -> do
                    let akous = deskAkous desk
                        hooks = deskHooks desk
                    file <- prepared akous first
                    gate <- newEmptyMVar
                    writeIORef (making hooks) (readMVar gate)
                    ask desk (`play` file)
                    replicateM_ (before' - 1) (ask desk (`setMusicLevel` 1))
                    history <- newIORef [before']
                    let happen event = do
                            number <- sum . take 1 <$> readIORef history
                            now <- event desk (tryPutMVar gate) number
                            modifyIORef' history (now :)
                    writeIORef (between hooks) (replicate gap (pure ()) ++ [happen event1 >> happen event2])
                    found <- stop akous
                    all' <- readIORef history
                    void (tryPutMVar gate True)
                    pure [ (gap, before', name1, name2, found)
                         | if found == Accepted then all (>= 64) all' else all (< 64) all' ]
            take 5 (concat wrong) `shouldBe` []

        it "is refused while 64 wait behind one that waits for a fade" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
                carried = reportCarried <$> report (deskEngine desk)
            file <- prepared akous first
            ask desk (`play` file) >> settle desk >> void (advance desk 100)
            -- Four fade and one is current, so the next one has to wait.
            forM_ [1 .. 4] $ \place -> ask desk (`seek` (place / 4)) >> settle desk
            taken <- carried
            ask desk (`seek` 1.5)
            replicateM_ 63 (ask desk (`setMusicLevel` 1))
            before <- status akous
            forM_ [1 :: Int .. 4] $ \_ -> do
                threadDelay 20000
                forM_ (kinds file) $ \wanted -> wanted akous `shouldReturn` Refused
                carried `shouldReturn` taken
                (\now -> now {statusPosition = 0}) <$> status akous `shouldReturn` before {statusPosition = 0}
                void (advance desk 100)
            eventually "room" (advance desk 1 >> (== taken + 64) <$> carried)
            settle desk
            statusMusic <$> status akous `shouldReturn` Playing

        it "never has more than eight performances made, however many are asked for" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            file <- prepared (deskAkous desk) first
            replicateM_ 60 (ask desk (`play` file))
            let made = readIORef (madeCount (deskHooks desk))
            eventually "made" ((== 8) <$> made)
            threadDelay 50000
            made `shouldReturn` 8
            eventually "all played" (advance desk 101 >> (== 60) . reportCarried <$> report (deskEngine desk))
            made `shouldReturn` 60

        it "returns while a performance is still being made, and is carried out in order" $ \Tracks' {first, second} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            one <- prepared akous first
            two <- prepared akous second
            entered <- newEmptyMVar
            gate <- newEmptyMVar
            writeIORef (making (deskHooks desk)) (tryPutMVar entered () >> readMVar gate >> pure True)
            ask desk (`play` one)
            takeMVar entered
            forM_ [(`seek` 1), pause, resume, stop, (`seek` 0.25), resume, (`setMusicLevel` 0.5), (`play` two), (`seek` 0.5), pause] (ask desk)
            let expected = (Paused, 0.5, fromIntegral (preparedFrames two) / 8000)
            music desk `shouldReturn` expected
            void (advance desk 500)
            reportCarried <$> report (deskEngine desk) `shouldReturn` 0
            putMVar gate ()
            eventually "carried out" (advance desk 401 >> (== 11) . reportCarried <$> report (deskEngine desk))
            music desk `shouldReturn` expected
            statusLevel <$> status akous `shouldReturn` 0.5

        it "without memory for it does nothing, which status says until there is some" $ \Tracks' {first, second, empty} -> withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
                memory = writeIORef (making (deskHooks desk)) . pure
                problems = statusProblems <$> status akous
                without wanted = memory False >> ask desk wanted >> settle desk >> memory True
            one <- prepared akous first
            two <- prepared akous second
            none <- prepared akous empty
            let total = fromIntegral (preparedFrames one) / 8000
                noted = problems >>= \found -> (length found, all ("no memory" `isInfixOf`) found, any ('\n' `elem`) found) `shouldBe` (1, True, False)
            -- With nothing behind it that could be carried out.
            memory False >> ask desk (`play` one)
            eventually "without memory" (not . null <$> problems)
            music desk `shouldReturn` (Stopped, 0, 0)
            settle desk >> memory True
            music desk `shouldReturn` (Stopped, 0, 0)
            noted
            ask desk (`play` one) >> settle desk
            problems `shouldReturn` []
            playsFrom desk one 0
            -- All later ones are for the track before it.
            without (`play` two)
            music desk >>= \(state, _, found) -> (state, found) `shouldBe` (Playing, total)
            forM_ [pause, resume, (`setMusicLevel` 1), (`seek` 99), stop, (`seek` 1)] $ \wanted -> ask desk wanted >> settle desk >> noted
            void (advance desk 401)
            without resume
            music desk `shouldReturn` (Stopped, 1, total)
            noted
            ask desk resume >> settle desk
            problems `shouldReturn` []
            playsFrom desk one 8000
            before <- music desk
            without (`seek` 0.5)
            music desk `shouldReturn` before
            noted
            ask desk (`seek` 0.5) >> settle desk
            problems `shouldReturn` []
            playsFrom desk one 4000
            -- One without any length needs no memory.
            without (`play` two)
            memory False >> ask desk (`play` none) >> settle desk
            music desk `shouldReturn` (Finished, 0, 0)
            noted
            -- All at once, and only the play goes without.
            memory True >> ask desk (`play` one) >> settle desk >> void (advance desk 401)
            tries <- newIORef (0 :: Int)
            writeIORef (making (deskHooks desk)) (atomicModifyIORef' tries (\n -> (n + 1, n /= 0)))
            mapM_ (ask desk) [(`play` two), stop, (`seek` 1), resume]
            settle desk
            music desk `shouldReturn` (Playing, 1, total)
            playsFrom desk one 8000

        it "waits while nothing is freed, and the music goes on" $ \Tracks' {first} -> do
            let held action = withDesk 8000 $ \desk -> do
                    let akous = deskAkous desk
                    file <- prepared akous first
                    ask desk (`play` file) >> settle desk
                    forM_ [1 .. 3] $ \place -> ask desk (`seek` (place / 4))
                    settle desk
                    gate <- newEmptyMVar
                    writeIORef (collecting (deskHooks desk)) (readMVar gate)
                    -- For longer than all fades.
                    void (advance desk 1000)
                    replicateM_ 64 (setMusicLevel akous 1 >>= \done -> when (done == Accepted) (modifyIORef' (deskAccepted desk) (+ 1)))
                    eventually "all wait" (void (advance desk 0) >> (== Refused) <$> setMusicLevel akous 1 >>= \full ->
                        full <$ unless full (modifyIORef' (deskAccepted desk) (+ 1)))
                    forM_ (kinds file) $ \wanted -> wanted akous `shouldReturn` Refused
                    readIORef (freedCount (deskHooks desk)) `shouldReturn` 0
                    statusMusic <$> status akous `shouldReturn` Playing
                    any (/= 0) <$> advance desk 500 `shouldReturn` True
                    action desk file (writeIORef (collecting (deskHooks desk)) (pure ()) >> putMVar gate ())
            held $ \_ _ _ -> pure ()
            held $ \desk file release -> do
                release
                eventually "carried out" (readIORef (deskAccepted desk) >>= \number -> advance desk 0 >> (== number) . reportCarried <$> report (deskEngine desk))
                ask desk (`play` file) >> settle desk
                playsFrom desk file 0
                eventually "freed" ((== 4) <$> readIORef (freedCount (deskHooks desk)))

    describe "withAkous" $ do
        it "throws for no voices and a negative number, before it opens anything" $ \_ -> forM_ [0, -1, minBound] $ \number -> do
            opened <- newIORef False
            withAkousBy usualMeans {openDriver = \_ -> writeIORef opened True >> fail "opened"} defaultSettings {settingsVoices = number} (const (pure ()))
                `shouldThrow` (== RenderError "settingsVoices")
            readIORef opened `shouldReturn` False

        it "leaves an Akous that refuses everything, and a stopped music" $ \Tracks' {first} -> do
            (akous, file) <- withAkous (Settings Silence 8 16 1) $ \akous -> do
                file <- prepared akous first
                play akous file `shouldReturn` Accepted
                setMusicLevel akous 0.5 `shouldReturn` Accepted
                pure (akous, file)
            forM_ (kinds file) $ \wanted -> wanted akous `shouldReturn` Refused
            status akous `shouldReturn` Status Nothing Stopped 0 0 0.5 1 0 []
            Left (RenderError problem) <- prepareTrack akous first
            problem `shouldContain` "closed"

        it "gives an error to a preparation that is running when it ends, whether it works or fails, without waiting for it" $ \Tracks' {first} ->
            forM_ [True, False] $ \works -> do
                gate <- newEmptyMVar
                result <- newEmptyMVar
                freed <- newIORef 0
                withAkous (Settings Silence 8 16 1) $ \akous -> do
                    file <- prepared akous first
                    countMaterial freed file
                    running <- newEmptyMVar
                    void $ forkIO $ do
                        done <- prepareWith akous $ \_ _ _ -> do
                            putMVar running ()
                            takeMVar gate
                            pure (if works then Right (preparedMaterial file, preparedFrames file) else Left (RenderError "its own"))
                        putMVar result (either show (const "prepared") done)
                    takeMVar running
                putMVar gate ()
                takeMVar result `shouldReturn` show (RenderError "the Akous is closed")
                when works $ readIORef freed `shouldReturn` (1 :: Int)

        it "can end in any gap of a status or a request" $ \Tracks' {first} -> forM_ [0, 1] $ \gap -> do
            at' <- newEmptyMVar
            gate <- newEmptyMVar
            answers <- newEmptyMVar
            withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                    inGap act = do
                        writeIORef (between (deskHooks desk)) (replicate gap (pure ()) ++ [putMVar at' () >> readMVar gate])
                        void (forkIO (act >>= putMVar answers))
                        takeMVar at'
                file <- prepared akous first
                ask desk (`play` file) >> settle desk >> ask desk pause
                inGap (Left <$> status akous)
                when (gap == 1) $ do
                    -- Only a request that finds the queue full has a second gap.
                    replicateM_ 63 (ask desk (`setMusicLevel` 1))
                inGap (Right <$> resume akous)
            putMVar gate ()
            found <- replicateM 2 (takeMVar answers)
            [accepted | Right accepted <- found] `shouldBe` [Refused]
            [(statusMusic now, statusPosition now, null (statusProblems now)) | Left now <- found]
                `shouldBe` [(if gap == 0 then Stopped else Paused, 0, True)]

        it "throws for a track that another Akous prepared, before anything else" $ \Tracks' {first} -> withDesk 8000 $ \desk -> do
            own <- prepared (deskAkous desk) first
            let other = (== RenderError "the track was prepared by another Akous")
            (akous, file) <- withAkous (Settings Silence 8 16 1) $ \akous -> do
                play akous own `shouldThrow` other
                (,) akous <$> prepared akous first
            play (deskAkous desk) file `shouldThrow` other
            replicateM_ 64 (ask desk stop)
            play (deskAkous desk) file `shouldThrow` other
            play akous own `shouldThrow` other
            music desk `shouldReturn` (Stopped, 0, 0)

        it "frees everything, whatever several threads ask for and however it ends" $ \Tracks' {first, second, empty} -> do
            made <- newIORef 0
            freed <- newIORef 0
            let round' seconds end = counting (\_ -> outputDriver False nullPtr) (Settings Silence 8 16 1) $ \_ akous -> do
                    files <- forM [first, second, empty] $ \file -> do
                        ready <- prepared akous file
                        modifyIORef' made (+ 1)
                        ready <$ countMaterial freed ready
                    finish <- (+ seconds) <$> getMonotonicTime
                    ends <- forM [1 .. 4] $ \seed -> do
                        ended <- newEmptyMVar
                        ended <$ forkFinally (busy akous files finish (draws seed)) (putMVar ended)
                    forM_ ends (takeMVar >=> either throwIO pure)
                    end akous files
                busy akous files finish (a : b : more) = do
                    let time = fromIntegral (b `mod` 3500) / 1000
                    void $ case a `mod` 7 of
                        0 -> play akous (files !! fromIntegral (b `mod` 3))
                        1 -> pause akous
                        2 -> resume akous
                        3 -> stop akous
                        4 -> setMusicLevel akous time
                        _ -> seek akous time
                    now <- status akous
                    (statusPosition now <= statusLength now, null (statusProblems now)) `shouldBe` (True, True)
                    when (a `mod` 5 == 0) (threadDelay (fromIntegral (b `mod` 2000)))
                    late <- (> finish) <$> getMonotonicTime
                    unless late (busy akous files finish more)
                busy _ _ _ _ = pure ()
            round' 2 (\_ _ -> pure ())
            -- While performances fade, with requests in the queue, and by an exception.
            round' 0.1 (\akous files -> forM_ [1 .. 60] $ \n -> play akous (files !! (n `mod` 2)))
            round' 0.1 (\akous files -> mapM_ (play akous) (take 1 files) >> threadDelay 30000 >> stop akous >> throwIO (userError "over"))
                `shouldThrow` (== userError "over")
            eventually "all material freed" $ performMajorGC >> threadDelay 1000 >> ((==) <$> readIORef made <*> readIORef freed)
            readIORef made `shouldReturn` (9 :: Int)

        it "is not held up by a long preparation, and nor is another thread" $ \_ -> inTemporaryDirectory $ \directory -> do
            putBytes (directory </> "long.mid") (midi 480 [track (concat (replicate 60000 [at 1 [0x90, 60, 100], at 1 [0x80, 60, 0]]) ++ [endAt 0])])
            put (directory </> "sine.toml") ["[[oscillator]]", "waveform = 'sine'", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 100"]
            put (directory </> "long.toml") ["score = 'long.mid'", "[channels]", "1 = { instrument = 'sine.toml', }", "[groups.hall]", "reverb = { amount = 0.5, decay_seconds = 5 }"]
            long <- loadTrack (directory </> "long.toml") >>= loaded
            withAkous (Settings Silence 8 16 1) $ \akous -> do
                calls <- newIORef (0 :: Int)
                share <- bracket (forkIO (forever (setMusicLevel akous 0.5 >> status akous >> modifyIORef' calls (+ 1) >> threadDelay 200))) killThread $ \_ ->
                    heldUp (void (prepared akous long))
                share `shouldSatisfy` (< 0.6)
                readIORef calls >>= (`shouldSatisfy` (> 3))

    describe "without a sound card" $ do
        it "music keeps time with the clock, and stands still in a pause" $ \Tracks' {minute} -> counting (openDriver usualMeans) (Settings Silence 8 16 1) $ \_ akous -> do
            file <- prepared akous minute
            start <- getMonotonicTime
            play akous file `shouldReturn` Accepted
            eventually "half a second" ((> 0.5) . statusPosition <$> status akous)
            let both = (,) <$> (statusPosition <$> status akous) <*> getMonotonicTime
            (position, now) <- both
            position `shouldSatisfy` (< now - start + 0.02)
            -- A busy machine can hold it up for a while, but not every time.
            eventually "in step" $ do
                (position1, time1) <- both
                threadDelay 500000
                (position2, time2) <- both
                pure (abs ((position2 - position1) - (time2 - time1)) < 0.05)
            pause akous `shouldReturn` Accepted
            seek akous 7 `shouldReturn` Accepted
            threadDelay 100000
            still <- status akous
            (statusMusic still, statusPosition still) `shouldBe` (Paused, 7)
            threadDelay 200000
            status akous `shouldReturn` still

        it "it plays to its end by itself" $ \Tracks' {second} -> withAkous (Settings Silence 8 16 1) $ \akous -> do
            file <- prepared akous second
            play akous file `shouldReturn` Accepted
            seek akous 1 `shouldReturn` Accepted
            eventually "finished" ((== Finished) . statusMusic <$> status akous)

        it "status says why, if one was asked for, and the rate is 48000 Hz" $ \Tracks' {minute} -> do
            cards <- cNoCards
            broken <- cCard 44100 1 300 0
            brokenCards <- cCards broken
            forM_ [cards, brokenCards] $ \found -> do
                rate <- newIORef 0
                counting (\_ -> outputDriver True found >>= \driver -> driver <$ writeIORef rate (driverRate driver)) defaultSettings $ \_ akous -> do
                    readIORef rate `shouldReturn` 48000
                    [problem] <- statusProblems <$> status akous
                    problem `shouldStartWith` "no sound card could be opened: "
                    lines problem `shouldBe` [problem]
                    file <- prepared akous minute
                    play akous file `shouldReturn` Accepted
                    eventually "going on" ((> 0.1) . statusPosition <$> status akous)
            cCardOpen broken `shouldReturn` 0
            cCardDestroy broken

        it "music goes on when the sound card goes away" $ \Tracks' {minute} -> forM_ [(2, 1000000), (3, 300)] $ \(fault, patience) ->
            -- It is seen at once that a card has stopped, and only patience tells that it says nothing.
            bracket (cCard 44100 0 patience 0) cCardDestroy $ \card -> do
                cards <- cCards card
                counting (\_ -> outputDriver True cards) defaultSettings $ \_ akous -> do
                    file <- prepared akous minute
                    play akous file `shouldReturn` Accepted
                    eventually "played" ((> 0.1) . statusPosition <$> status akous)
                    status akous >>= (`shouldBe` []) . statusProblems
                    cCardOpen card `shouldReturn` 1
                    cCardFault card fault
                    eventually "noticed" (not . null . statusProblems <$> status akous)
                    [problem] <- statusProblems <$> status akous
                    problem `shouldContain` "the sound card has gone"
                    lines problem `shouldBe` [problem]
                    cCardOpen card `shouldReturn` 0
                    before <- statusPosition <$> status akous
                    eventually "going on" ((> before + 0.1) . statusPosition <$> status akous)
                    statusMusic <$> status akous `shouldReturn` Playing

        -- The clock of these only goes on when they say so. So a slow machine changes nothing, and
        -- a position is exact, but for a request that waits for the next block of 512 frames.
        let -- Requests, and how much time goes by after them. The output only sees the time at the end.
            suspended hooks akous parts = (`finally` cClockHold 0) $ do
                cClockHold 1
                -- It may just have looked at the clock before that, which has not moved yet.
                forM_ parts $ \(gone, requests) -> do
                    earlier <- readIORef (timedCount hooks)
                    -- A request gets its time just before it is sent. They are sent in order, so when
                    -- one more has its time, which changes no position, the others are sent.
                    let more = [setMusicLevel akous 1 | not (null requests)]
                    forM_ (requests ++ more) (`shouldReturn` Accepted)
                    eventually "handed on" ((== earlier + length (requests ++ more)) <$> readIORef (timedCount hooks))
                    cClockMove (round (gone * 1e9 :: Double))
            -- Whatever is wrong is reported with the name of the case and what was found.
            comesTo akous name state (from, to) = do
                let right now = statusMusic now == state && statusPosition now >= from - 1e-6 && statusPosition now <= to + 1e-6
                    waiting = status akous >>= \now -> unless (right now) (threadDelay 500 >> waiting)
                timeout 30000000 waiting >>= \done -> when (null done) $ do
                    now <- status akous
                    expectationFailure (name ++ ": " ++ show now ++ " and should be " ++ show state ++ " from " ++ show from ++ " to " ++ show to)
                -- The same a little later, for nothing goes on without the clock.
                threadDelay 20000
                now <- status akous
                unless (right now) $ expectationFailure (name ++ ", later: " ++ show now)
                pure (statusPosition now)
            block = 512 / 44100
            exactly place = (place - 1 / 44100, place + 1 / 44100)
            -- A request can be that late, so what it starts is behind by as much.
            within place = (place - block, place + 1 / 44100)

        it "a request counts from when it was made, also if the sound card had gone by then" $ \Tracks' {second, minute} ->
            -- The card says nothing any more, and that is noticed later. The music that plays goes on
            -- by all of the time, and what comes in between starts in between.
            forM_ [3, 14 :: Double] $ \gone -> do
                -- It is noticed after the clock has moved, unless the machine is very slow.
                let outage name requests expected = bracket (cCard 44100 0 600 0) cCardDestroy $ \card -> do
                        cCardStopTime card
                        cards <- cCards card
                        countingBy cClock (\_ -> outputDriver True cards) defaultSettings $ \hooks akous -> do
                            long <- prepared akous minute
                            short <- prepared akous second
                            play akous long `shouldReturn` Accepted
                            eventually "played" ((> 0.1) . statusPosition <$> status akous)
                            cCardFault card 3
                            still <- standing akous
                            suspended hooks akous [(gone - 1.25, []), (1.25, map ($ (short, akous)) requests)]
                            eventually "noticed" (not . null . statusProblems <$> status akous)
                            let (state, places) = expected still
                            void (comesTo akous (name ++ ", " ++ show gone ++ " s") state places)
                    -- Where it stands since the card has said nothing.
                    standing akous = do
                        found <- statusPosition <$> status akous
                        threadDelay 50000
                        later <- statusPosition <$> status akous
                        if found == later then pure found else standing akous
                outage "nothing" [] $ \still -> (Playing, exactly (still + gone))
                outage "a play" [\(short, akous) -> play akous short] $ const (Playing, within 1.25)
                outage "a seek" [\(_, akous) -> seek akous 30] $ const (Playing, within 31.25)
                outage "a pause" [\(_, akous) -> pause akous] $ \still ->
                    (Paused, (still + gone - 1.25 - 1 / 44100, still + gone - 1.25 + block))

        it "music makes up for any time, and a request only for what came after it" $ \Tracks' {second, minute} -> do
            cards <- cNoCardsOrTime
            countingBy cClock (\_ -> outputDriver True cards) defaultSettings $ \hooks akous -> do
                long <- prepared akous minute
                short <- prepared akous second
                let total = 60
                    after' name parts state places = suspended hooks akous parts >> comesTo akous name state places
                void $ after' "no track" [(36000, [])] Stopped (0, 0)
                begun <- after' "a play after ten hours" [(36000, [setMusicLevel akous 0.5]), (20, [play akous long])] Playing (within 20)
                void $ after' "no request" [(25, [])] Playing (exactly (begun + 25))
                void $ after' "two seeks" [(12, [seek akous 5]), (15, [seek akous 30])] Playing (within 45)
                still <- after' "a play and a pause" [(11, [play akous long]), (13, [pause akous])] Paused (11 - block, 11 + block)
                void $ after' "a pause" [(36000, [])] Paused (still, still)
                void $ after' "a resume" [(36000, [setMusicLevel akous 1]), (20, [resume akous])] Playing (within (still + 20))
                void $ after' "the end" [(36000, [])] Finished (total, total)
                void $ after' "a finished track" [(36000, []), (15, [seek akous 10])] Playing (within 25)
                void $ after' "a stopped track" [(11, [stop akous]), (36000, [seek akous 7]), (15, [resume akous])] Playing (within 22)
                void $ after' "a stop and a play" [(11, [stop akous]), (1, [play akous short])] Playing (within 1)

        it "music keeps the time from before the output's thread runs" $ \Tracks' {minute} -> do
            cards <- cNoCardsOrTime
            -- The thread is seldom that late, so this is done many times.
            forM_ [1 .. 100 :: Int] $ \turn ->
                countingBy cClock (\_ -> outputDriver True cards) defaultSettings $ \hooks akous -> do
                    long <- prepared akous minute
                    suspended hooks akous [(0.5, [play akous long])]
                    comesTo akous ("turn " ++ show turn) Playing (within 0.5)

        it "it can end while music still makes up for ten hours" $ \_ -> inTemporaryDirectory $ \directory -> do
            putBytes (directory </> "day.mid") (midi 480 [track [at 0 [0x90, 69, 100], endAt (960 * 36000)]])
            put (directory </> "sine.toml") ["[[oscillator]]", "waveform = 'sine'", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 100"]
            put (directory </> "day.toml") ["score = 'day.mid'", "[channels]", "1 = { instrument = 'sine.toml' }"]
            day <- loadTrack (directory </> "day.toml") >>= loaded
            cards <- cNoCardsOrTime
            (rest, start) <- countingBy cClock (\_ -> outputDriver True cards) defaultSettings $ \hooks akous -> do
                file <- prepared akous day
                suspended hooks akous [(35000, [play akous file])]
                eventually "making up" ((> 10) . statusPosition <$> status akous)
                let look = (,) . statusPosition <$> status akous <*> getMonotonicTime
                (place1, time1) <- look
                threadDelay 100000
                (place2, time2) <- look
                place2 `shouldSatisfy` (< 34000)
                -- How long the rest would take at that speed.
                pure ((35000 - place2) * (time2 - time1) / (place2 - place1), time2)
            took <- subtract start <$> getMonotonicTime
            took `shouldSatisfy` (< rest / 4)

    it "keeps its rate, time and pitch when the sound card changes to another rate" $ \Tracks' {minute} ->
        bracket (cCard 44100 0 5000 400000) cCardDestroy $ \card -> do
            cards <- cCards card
            rate <- newIORef 0
            counting (\_ -> outputDriver True cards >>= \driver -> driver <$ writeIORef rate (driverRate driver)) defaultSettings $ \_ akous -> do
                readIORef rate `shouldReturn` 44100
                file <- prepared akous minute
                play akous file `shouldReturn` Accepted
                eventually "sound" ((> 0.2) . statusPosition <$> status akous)
                cCardChange card 48000
                changed <- fromIntegral <$> cCardCount card
                -- The change comes with the next block at the latest.
                let from = changed + 2000 :: Int
                eventually "a second more" ((> from + 48000) . fromIntegral <$> cCardCount card)
                before' <- fromIntegral <$> cCardCount card
                position <- statusPosition <$> status akous
                given <- fromIntegral <$> cCardCount card :: IO Int
                -- Some of what was given came before the change, and the start of the track after it began.
                position `shouldSatisfy` (> fromIntegral (before' - changed - 6000) / 48000)
                position `shouldSatisfy` (< fromIntegral given / 44100 + 0.1)
                statusProblems <$> status akous `shouldReturn` []
                heard <- cCardHeard card >>= peekArray (2 * (from + 48000))
                let left = [value | (index, CFloat value) <- zip [0 :: Int ..] heard, even index, index >= 2 * from]
                    rises = length (filter id (zipWith (\a b -> a < 0 && b >= 0) left (drop 1 left)))
                -- An A of 440 Hz, for one second of the new output.
                rises `shouldSatisfy` (\n -> n >= 439 && n <= 441)
            cCardOpen card `shouldReturn` 0
