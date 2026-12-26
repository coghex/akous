-- | Effects that play live, over the music. No test here opens a sound card or looks for one.
-- Where time matters, the test moves it: it is the audio thread, or it moves the clock.
module LiveEffects (spec) where

import Akous
import Akous.Engine (Report (..), report)
import Akous.Live (PreparedEffect (..), outputDriver, prepareEffectWith)
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import Data.List (sort)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.Ptr (nullPtr)
import HeldUp (heldUp)
import Live hiding (spec)
import Mono (grit, noEffects, sampled)
import Strikes (effectOf)
import System.Mem (performMajorGC)
import Test.Hspec hiding (before)
import Tracks (musicAt)

-- Effects.

-- | One value on both sides, for some frames at a rate, and then a release in frames.
steady :: Int -> Double -> Double -> Double -> Effect
steady rate value hold release = effectOf patch 69 127 (inMs hold)
  where
    patch = whole {instrumentSamples = [sample {sampleLoop = Just (Loop 0 (inMs 100) 0)} | sample <- instrumentSamples whole], amplitudeEnvelope = Envelope 0 0 1 (inMs release)}
    whole = sampled [0] [Recording rate (Vector.replicate 100 (realToFrac value))]
    inMs frames = frames * 1000 / fromIntegral rate

-- | With everything that varies: two instruments, takes, noise, pitch and level.
rich :: Effect
rich = (effectOf one 69 100 30)
    { effectInstruments = [one, two], effectPitchVariationCents = 500, effectLevelVariationDb = 9, effectLimit = Just 2 }
  where
    one = (sampled [-0.5, 0.5] [grit 44100 900, grit 48000 1300, grit 22050 700])
        { oscillators = [Oscillator Saw 8 3 0.2 0.1], noises = [Noise Pink 0.1], amplitudeEnvelope = Envelope 2 10 0.6 40 }
    two = one {oscillators = [Oscillator Square 16 0 0.2 (-0.3)], noises = [Noise White 0.05], instrumentMode = Mono
              , ladderFilter = Just (LadderFilter 900 0.4 (Envelope 1 20 0.2 10) 2 1)}

-- | One with no limit that cuts itself, and one that is long.
assorted :: Int -> [Effect]
assorted rate = [rich, (effectOf cut 69 90 80) {effectLevelVariationDb = 3}, steady rate 0.05 2100.4 333.3]
  where cut = (sampled [0.2] [grit rate 2500]) {instrumentMode = Mono, amplitudeEnvelope = Envelope 0 0 1 25}

ready :: Akous -> Effect -> IO PreparedEffect
ready akous effect = prepareEffect akous effect >>= either (fail . show) pure

here :: Placement
here = Placement 1 0

strike :: Akous -> PreparedEffect -> Placement -> IO ()
strike akous effect placement = trigger akous effect placement `shouldReturn` Accepted

nothing :: Music
nothing = Music [] [] [] (MusicBus Nothing Nothing Nothing 1 1)

-- | What render makes of effects, with the settings of a desk, and how many it skips.
rendered :: Int -> Int -> Music -> Effects -> Int -> IO ([Float], Word64)
rendered rate forEffects score effects frames = do
    rendering <- render (RenderSettings rate voices forEffects 5) score effects [frames] >>= either (fail . show) pure
    output <- audioSamples (renderedAudio rendering)
    pure (output, skippedEffects rendering)

-- | Some triggers, of effects numbered from one, in order of frame.
scattered :: Word64 -> Int -> Int -> Int -> [Trigger]
scattered seed effects count frames = zipWith chosen (sort (map (`mod` fromIntegral frames) (take count (draws seed)))) (draws (seed + 1))
  where
    chosen frame n = Trigger frame (1 + fromIntegral (n `mod` fromIntegral effects))
        (Placement (fromIntegral (n `div` 7 `mod` 5) / 4) (fromIntegral (n `div` 64 `mod` 9) / 4 - 1))

-- | Play triggers live, each at its frame, in blocks of at most a size.
performing :: Desk -> [PreparedEffect] -> Int -> Int -> [Trigger] -> IO [Float]
performing desk effects size frames = go 0
  where
    go frame triggers
        | frame == frames = pure []
        | otherwise = do
            let (due, later) = span ((== fromIntegral frame) . triggerFrame) triggers
                count = minimum (size : frames - frame : [fromIntegral (triggerFrame next) - frame | next <- take 1 later])
            forM_ due $ \(Trigger _ effect placement) -> strike (deskAkous desk) (effects !! (effect - 1)) placement
            (++) <$> advance desk count <*> go (frame + count) later

lefts :: [Float] -> [Float]
lefts (left : _ : rest) = left : lefts rest
lefts _ = []

-- | Every left side is this, by the frame counted from zero, and every right side the same.
follows :: [Float] -> (Double -> Double) -> Expectation
follows output value = take 3
    [ (frame, side) | (frame, side) <- zip [0 :: Int ..] output
    , abs (realToFrac side - value (fromIntegral (frame `div` 2))) > 1e-6 ] `shouldBe` []

audible :: [Float] -> Expectation
audible output = any ((> 0.001) . abs) output `shouldBe` True

skips :: Desk -> IO Word64
skips desk = statusSkipped <$> status (deskAkous desk)

-- | Wait until so many are freed, with garbage collections.
freeing :: String -> IORef Int -> Int -> IO ()
freeing what freed count = eventually what (performMajorGC >> threadDelay 1000 >> (== count) <$> readIORef freed)

-- | For long enough that anything which could be freed would be.
remains :: IORef Int -> Int -> IO ()
remains freed count = do
    replicateM_ 5 (performMajorGC >> threadDelay 25000)
    readIORef freed `shouldReturn` count

-- | An effect that nothing refers to after it has been used, and whose end is counted.
passing :: Akous -> IORef Int -> Effect -> (PreparedEffect -> IO a) -> IO a
passing akous freed effect use = do
    made <- ready akous effect
    countFreed freed (effectCue made)
    use made
{-# NOINLINE passing #-}

spec :: Spec
spec = do
    describe "sound" $ do
        it "as render plays them, to the bit, in blocks of any size and at any rate" $
            forM_ [(48000, 1, 1), (48000, 64, 1), (44100, 441, 1), (44101, 5000, 1), (8010, 77, 0.375)] $ \(rate, size, level) -> withDesk rate $ \desk -> do
                let frames = if size == 1 then 6000 else 20000
                    triggers = scattered (fromIntegral rate) 3 (if size == 1 then 30 else 90) (frames - 2000)
                (expected, skipped) <- rendered rate effectVoices nothing (Effects (assorted rate) triggers level) frames
                skipped `shouldSatisfy` (> 3)
                effects <- mapM (ready (deskAkous desk)) (assorted rate)
                ask desk (`setEffectsLevel` level) >> settle desk
                -- For the level to get there.
                advance desk rate >>= silent
                performing desk effects size frames triggers >>= (`bits` expected)
                audible expected
                skips desk `shouldReturn` skipped

        it "over music as render plays both, to the bit" $ withTracks $ \Tracks' {first} -> forM_ [(44100, 700), (8010, 64)] $ \(rate, size) -> withDesk rate $ \desk -> do
            (score, total) <- musicAt rate first
            let frames = fromIntegral total
                triggers = scattered 9 3 120 frames
                overs = Effects (assorted rate) triggers 1
            (expected, skipped) <- rendered rate effectVoices score overs frames
            (alone, _) <- rendered rate effectVoices score noEffects frames
            effects <- mapM (ready (deskAkous desk)) (assorted rate)
            file <- prepared (deskAkous desk) first
            ask desk (`play` file) >> settle desk
            performing desk effects size frames triggers >>= (`bits` expected)
            skips desk `shouldReturn` skipped
            (expected == alone) `shouldBe` False

        it "with the seed and the voices that were set" $ do
            let effect = rich {effectLimit = Nothing, effectInstruments = take 1 (effectInstruments rich)}
                start seed number = withDeskOf number 8000 $ \desk -> do
                    made <- ready (deskAkous desk) effect
                    replicateM_ 6 (strike (deskAkous desk) made here)
                    output <- advance desk 600
                    count <- skips desk
                    rendering <- render (RenderSettings 8000 voices number seed) nothing (Effects [effect] (replicate 6 (Trigger 0 1 here)) 1) [600] >>= either (fail . show) pure
                    expected <- audioSamples (renderedAudio rendering)
                    pure (output == expected, count, skippedEffects rendering)
            start 5 2 `shouldReturn` (True, 4, 4)
            start 5 6 `shouldReturn` (True, 0, 0)
            (\(same, _, _) -> same) <$> start 6 2 `shouldReturn` False

        it "the same before the first play and while music plays, is paused, sought, replaced, stopped and finished, and leave it as it is" $ withTracks $ \Tracks' {first, second} -> do
            let rate = 8000
                -- What is asked for, and how long it goes on then.
                steps one two =
                    [ ([], 1500), ([(`play` one)], 3000), ([pause], 2000), ([resume], 1200), ([(`seek` 0.6)], 1500), ([(`play` two)], 1300), ([stop], 1500)
                    , ([(`seek` 1), resume], 900), ([(`seek` 99)], 2000), ([(`play` one), (`setMusicLevel` 0.5)], 1000), ([pause, (`seek` 1)], 1200) ]
                run withMusic withEffects = withDesk rate $ \desk -> do
                    one <- prepared (deskAkous desk) first
                    two <- prepared (deskAkous desk) second
                    effects <- mapM (ready (deskAkous desk)) [steady rate 0.06 700 300, rich {effectLimit = Nothing}]
                    fmap concat $ forM (zip [0 :: Int ..] (steps one two)) $ \(n, (requests, frames)) -> do
                        when withMusic $ mapM_ (ask desk) requests >> settle desk
                        -- Some sound when the next request is carried out, and some start then.
                        when withEffects $ forM_ effects $ \effect -> strike (deskAkous desk) effect (Placement 1 (fromIntegral (n `mod` 3) - 1))
                        start <- advance desk (frames - 400)
                        when withEffects $ strike (deskAkous desk) (effects !! (n `mod` 2)) here
                        end <- advance desk 400
                        pure [start ++ end]
            both <- run True True
            alone <- run False True
            quiet <- run True False
            forM_ (zip3 both alone quiet) $ \(mix, effect, music) -> do
                audible effect
                take 3 [n | (n, a, b, c) <- zip4' mix effect music, abs (a - (b + c)) > 1e-6] `shouldBe` []
            -- Nothing plays before the first play, after a stop and an end, and in a pause.
            forM_ [0, 6, 8, 10] (silent . drop 2000 . (quiet !!))
            mapM_ (audible . (quiet !!)) [1, 3, 4, 5, 7, 9]

        it "with the next block, whatever the worker does and however many requests wait" $ withTracks $ \Tracks' {first} -> do
            let rate = 8000
                now desk effect = do
                    -- What it plays by itself, for 40 frames.
                    before <- advance desk 1
                    strike (deskAkous desk) effect here
                    output <- advance desk 40
                    drop 2 before `shouldBe` []
                    output `follows` const 0.25
                    void (advance desk 40)
            withDesk rate $ \desk -> do
                file <- prepared (deskAkous desk) first
                effect <- ready (deskAkous desk) (steady rate 0.25 40 0)
                gate <- newEmptyMVar
                entered <- newEmptyMVar
                writeIORef (making (deskHooks desk)) (tryPutMVar entered () >> readMVar gate)
                ask desk (`play` file)
                takeMVar entered
                now desk effect
                replicateM_ 63 (ask desk (`setMusicLevel` 0))
                pause (deskAkous desk) `shouldReturn` Refused
                replicateM_ 5 (now desk effect)
                putMVar gate True
            withDesk rate $ \desk -> do
                file <- prepared (deskAkous desk) first
                effect <- ready (deskAkous desk) (steady rate 0.25 40 0)
                ask desk (`setMusicLevel` 0) >> settle desk
                void (advance desk 401)
                ask desk (`play` file) >> settle desk
                -- Four fade and one is current, so the next one has to wait.
                forM_ [1 .. 4] $ \place -> ask desk (`seek` (place / 4)) >> settle desk
                taken <- reportCarried <$> report (deskEngine desk)
                ask desk (`seek` 1.5)
                replicateM_ 63 (ask desk (`setMusicLevel` 0))
                replicateM_ 4 (now desk effect)
                reportCarried <$> report (deskEngine desk) `shouldReturn` taken
                pause (deskAkous desk) `shouldReturn` Refused

    describe "a trigger" $ do
        it "is accepted while fewer than 64 wait, and one that is refused changes nothing that follows" $ withDeskOf 200 48000 $ \desk -> do
            let akous = deskAkous desk
                effect = rich {effectLimit = Nothing}
            (expected, _) <- rendered 48000 200 nothing (Effects [effect] (replicate 64 (Trigger 0 1 (Placement 0.1 0)) ++ replicate 64 (Trigger 10 1 (Placement 0.1 0))) 1) 3000
            made <- ready akous effect
            let go = trigger akous made (Placement 0.1 0)
            replicateM 64 go `shouldReturn` replicate 64 Accepted
            replicateM 3 go `shouldReturn` replicate 3 Refused
            start <- advance desk 10
            replicateM 64 go `shouldReturn` replicate 64 Accepted
            go `shouldReturn` Refused
            rest <- advance desk 2990
            (start ++ rest) `bits` expected
            go `shouldReturn` Accepted
            skips desk `shouldReturn` 0

        it "is limited to the ranges of its level and pan" $ do
            let output placement = withDesk 8000 $ \desk -> do
                    effect <- ready (deskAkous desk) (steady 8000 0.25 40 0)
                    strike (deskAkous desk) effect placement
                    advance desk 20
            forM_ [ (Placement 1.5 0, Placement 1 0), (Placement (1 / 0) 0, Placement 1 0), (Placement (-0.5) 0, Placement 0 0), (Placement (-1 / 0) 0, Placement 0 0)
                  , (Placement 1 1.5, Placement 1 1), (Placement 1 (1 / 0), Placement 1 1), (Placement 1 (-7), Placement 1 (-1)), (Placement 1 (-1 / 0), Placement 1 (-1)) ] $ \(beyond, end) ->
                join (bits <$> output beyond <*> output end)
            -- And these are different from each other.
            map (take 2) <$> mapM output [Placement 1 0, Placement 0 0, Placement 1 1, Placement 1 (-1)]
                `shouldReturn` [[0.25, 0.25], [0, 0], [0, 0.25], [0.25, 0]]

        it "with a level or a pan that is not a number does nothing, and does not count" $ withDeskOf 200 48000 $ \desk -> do
            let akous = deskAkous desk
                nan = 0 / 0
                none = [Placement nan 0, Placement 1 nan, Placement nan nan]
            (expected, _) <- rendered 48000 200 nothing (Effects [rich {effectLimit = Nothing}] (replicate 64 (Trigger 0 1 here)) 0.1) 2000
            made <- ready akous rich {effectLimit = Nothing}
            only <- ready akous (steady 48000 0.25 40 0) {effectLimit = Just 1}
            ask desk (`setEffectsLevel` 0.1) >> settle desk
            advance desk 2400 >>= silent
            forM_ none (strike akous only)
            advance desk 100 >>= silent
            replicateM_ 64 (forM_ none (strike akous made) >> strike akous made here)
            -- Also with 64 in the queue, where it takes no place.
            forM_ none (strike akous made)
            trigger akous made here `shouldReturn` Refused
            advance desk 2000 >>= (`bits` expected)
            skips desk `shouldReturn` 0

        it "is refused once the Akous is closed, whatever it is, and throws for one that another prepared" $ do
            let other = (== RenderError "the effect was prepared by another Akous")
            withDesk 8000 $ \desk -> do
                own <- ready (deskAkous desk) rich
                (akous, effect) <- withAkous (Settings Silence 8 16 1) $ \akous -> do
                    trigger akous own here `shouldThrow` other
                    effect <- ready akous rich
                    strike akous effect here
                    pure (akous, effect)
                forM_ [here, Placement (0 / 0) 0, Placement 7 0] $ \placement -> do
                    trigger akous effect placement `shouldReturn` Refused
                    trigger akous own placement `shouldThrow` other
                    trigger (deskAkous desk) effect placement `shouldThrow` other
                Left (RenderError problem) <- prepareEffect akous rich
                problem `shouldContain` "closed"
                setEffectsLevel akous 0.5 `shouldReturn` Refused
                skips desk `shouldReturn` 0

        it "is neither lost nor doubled, from several threads at once" $ withDeskOf 200 8000 $ \desk -> do
            let akous = deskAkous desk
                each = 2000
            freed <- newIORef 0
            -- Each sound is one frame of a value on one side, so their sum counts them.
            ends <- forM [0 .. 7 :: Int] $ \thread -> do
                ended <- newEmptyMVar
                effect <- ready akous (steady 8000 (1 / 256) 1 0)
                countFreed freed (effectCue effect)
                let go 0 = pure ()
                    go n = trigger akous effect (Placement 1 (if even thread then -1 else 1)) >>= \done -> case done of
                        Accepted -> go (n - 1 :: Int)
                        Refused -> yield >> go n
                ended <$ forkFinally (go each) (putMVar ended)
            let listen sums = do
                    output <- advance desk 3
                    let now = zipWith (+) sums [sum (lefts output), sum (lefts (drop 1 output))]
                    now `seq` sum now `seq` pure now
                hearing sums = do
                    next <- listen sums
                    left <- length . filter id <$> mapM isEmptyMVar ends
                    if left > 0 then hearing next else listen next
            sums <- hearing [0, 0]
            mapM_ (takeMVar >=> either throwIO pure) ends
            sums `shouldBe` replicate 2 (4 * fromIntegral each / 256)
            skips desk `shouldReturn` 0
            freeing "all of them" freed 8

        it "returns at once while another thread is in any gap of its own" $ withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            freed <- newIORef 0
            forM_ [0, 1] $ \gap -> do
                entered <- newEmptyMVar
                gate <- newEmptyMVar
                done <- newEmptyMVar
                writeIORef (between (deskHooks desk)) (replicate gap (pure ()) ++ [putMVar entered () >> takeMVar gate])
                void $ forkIO $ passing akous freed (steady 8000 0.5 10 0) (\effect -> trigger akous effect here) >>= putMVar done
                takeMVar entered
                effect <- ready akous (steady 8000 0.25 20 0)
                strike akous effect here
                -- In the second gap the other has been accepted, although its thread does not know yet.
                output <- advance desk 40
                output `follows` (\frame -> (if gap == 1 && frame < 10 then 0.5 else 0) + (if frame < 20 then 0.25 else 0))
                -- What it needs stays until that thread goes on, and no longer than it should.
                strike akous effect here
                void (advance desk 40)
                remains freed gap
                putMVar gate ()
                takeMVar done `shouldReturn` Accepted
                when (gap == 0) $ advance desk 40 >>= (`follows` (\frame -> if frame < 10 then 0.5 else 0))
                freeing "the other" freed (gap + 1)

    describe "the level of effects" $ do
        it "moves in a straight line over 50 ms, for one that sounds and those to come, and not for the music" $ forM_ [48000, 8010] $ \rate -> withDesk rate $ \desk -> do
            let akous = deskAkous desk
                length' = fromIntegral rate / 20 :: Double
                line from to frame = if frame >= length' then to else from + (to - from) * frame / length'
                part = floor (length' / 3) :: Int
            effect <- ready akous (steady rate 0.5 (10 * fromIntegral rate) 0)
            strike akous effect here
            advance desk 100 >>= (`follows` const 0.5)
            ask desk (`setEffectsLevel` 0.25) >> settle desk
            advance desk part >>= (`follows` (\frame -> 0.5 * line 1 0.25 frame))
            -- Another starts while it moves, and it turns back while it moves.
            strike akous effect here
            let there = line 1 0.25 (fromIntegral (2 * part))
            advance desk part >>= (`follows` (\frame -> line 1 0.25 (frame + fromIntegral part)))
            ask desk (`setEffectsLevel` 0.75) >> settle desk
            advance desk (rate `div` 10) >>= (`follows` line there 0.75)
            ask desk (`setMusicLevel` 0) >> settle desk
            advance desk (rate `div` 10) >>= (`follows` const 0.75)
            ask desk (`setEffectsLevel` 0) >> settle desk
            void (advance desk (rate `div` 10))
            strike akous effect here
            advance desk 100 >>= silent

        it "is refused if others take all room before it each time, and then nothing is changed" $ withDesk 8000 $ \desk -> do
            lost <- newIORef 0
            let akous = deskAkous desk
                gaps = between (deskHooks desk)
                fill = setMusicLevel akous 0.25 >>= \done -> when (done == Accepted) fill
                -- What was asked for is carried out, and others have filled the queue again.
                lose = do
                    writeIORef gaps []
                    eventually "room" (advance desk 0 >> (== Accepted) <$> setMusicLevel akous 0.25)
                    fill
                    times <- atomicModifyIORef' lost (\n -> (n + 1, n + 1))
                    -- Without a bound it would go on.
                    when (times < 500) $ writeIORef gaps (cycle [pure (), lose])
            fill
            writeIORef gaps (cycle [pure (), lose])
            setEffectsLevel akous 0.5 `shouldReturn` Refused
            writeIORef gaps []
            readIORef lost `shouldReturn` (65 :: Int)
            now <- status akous
            (statusLevel now, statusEffectsLevel now) `shouldBe` (0.25, 1)
            eventually "room" (advance desk 0 >> (== Accepted) <$> setEffectsLevel akous 0.5)

        it "is the one that was last asked for in status, limited to 0 to 1, and apart from the music's" $ do
            akous <- withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                    levels = (\now -> (statusLevel now, statusEffectsLevel now)) <$> status akous
                levels `shouldReturn` (1, 1)
                ask desk (`setMusicLevel` 0.125)
                forM_ [(0.25, 0.25), (-1, 0), (7, 1), (1 / 0, 1), (0.5, 0.5), (0 / 0, 0.5), (-1 / 0, 0), (0.75, 0.75)] $ \(asked, expected) -> do
                    ask desk (`setEffectsLevel` asked)
                    levels `shouldReturn` (0.125, expected)
                    settle desk
                    levels `shouldReturn` (0.125, expected)
                pure akous
            status akous `shouldReturn` Status Nothing Stopped 0 0 0.125 0.75 0 []

    describe "status" $
        it "counts those that were skipped, for the limit and for want of a voice, once they are carried out" $ withDeskOf 3 8000 $ \desk -> do
            let akous = deskAkous desk
            limited <- ready akous (steady 8000 0.1 100 50) {effectLimit = Just 1}
            free <- ready akous (steady 8000 0.1 100 0)
            skips desk `shouldReturn` 0
            strike akous limited here
            strike akous limited here
            -- Both wait.
            skips desk `shouldReturn` 0
            void (advance desk 1)
            skips desk `shouldReturn` 1
            strike akous free here >> strike akous free here
            void (advance desk 1)
            skips desk `shouldReturn` 1
            strike akous free here
            skips desk `shouldReturn` 1
            void (advance desk 0)
            skips desk `shouldReturn` 2
            -- The limited one ends at 150, and the others at 101.
            void (advance desk 147)
            strike akous limited here >> void (advance desk 1)
            skips desk `shouldReturn` 3
            strike akous limited here >> void (advance desk 1000)
            skips desk `shouldReturn` 3
            -- Whatever the music does.
            ask desk stop >> settle desk
            skips desk `shouldReturn` 3

    describe "preparing" $ do
        it "refuses what render refuses at that rate, for the same reason" $ do
            let bright = effectOf ((sampled [0] [grit 48000 100]) {oscillators = [Oscillator Saw 8 0 1 0], ladderFilter = Just (LadderFilter 11500 0 (Envelope 0 0 1 0) 0 0)}) 69 127 1
                loud = effectOf (sampled [0] [Recording 48000 (Vector.fromList [0, 1.5])]) 69 127 1
                wrong = [bright, loud, rich {effectInstruments = []}, rich {effectKey = 128}, rich {effectLevel = 1.1}, rich {effectLimit = Just 0}, effectOf (sampled [0] [grit 48000 100]) 60 127 1]
            withDesk 48000 $ \desk -> void (ready (deskAkous desk) bright)
            withDesk 22050 $ \desk -> forM_ wrong $ \effect -> do
                Left expected <- render (RenderSettings 22050 voices 1 5) nothing (Effects [effect] [] 1) [10]
                Left found <- prepareEffect (deskAkous desk) effect
                found `shouldBe` expected

        it "gives an error without memory, and leaves the rest as it was" $ withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
                noMemory = RenderError "core allocation failed"
            freed <- newIORef 0
            effect <- ready akous (steady 8000 0.25 1000 0)
            strike akous effect here
            void (advance desk 100)
            before <- status akous
            -- For the cue, and before that for the effect itself.
            writeIORef (cueing (deskHooks desk)) (pure False)
            either Just (const Nothing) <$> prepareEffect akous rich `shouldReturn` Just noMemory
            writeIORef (cueing (deskHooks desk)) (pure True)
            either Just (const Nothing) <$> prepareEffectWith akous (\_ -> pure (Left noMemory)) `shouldReturn` Just noMemory
            status akous `shouldReturn` before
            advance desk 100 >>= (`follows` const 0.25)
            passing akous freed rich (\other -> strike akous other here)
            advance desk 100 >>= audible
            readIORef freed `shouldReturn` 0

        it "gives an error if the Akous ends meanwhile, which does not wait for it" $ forM_ [True, False] $ \works -> do
            gate <- newEmptyMVar
            result <- newEmptyMVar
            withAkous (Settings Silence 8 16 1) $ \akous -> do
                running <- newEmptyMVar
                void $ forkIO $ do
                    done <- prepareEffectWith akous $ \_ -> do
                        putMVar running ()
                        takeMVar gate
                        if works then prepareEffect akous rich >>= either (pure . Left) (const (pure (Left (RenderError "too late"))))
                                 else pure (Left (RenderError "its own"))
                    putMVar result (either show (const "prepared") done)
                takeMVar running
            putMVar gate ()
            takeMVar result `shouldReturn` show (RenderError "the Akous is closed")

        it "holds up no other call and no other thread" $ withDesk 48000 $ \desk -> do
            let akous = deskAkous desk
                long = effectOf (sampled [0] (replicate 8 (grit 44100 3000000))) 69 127 1
            void (evaluate (sum [Vector.sum (recordingAudio take') | patch <- effectInstruments long, sample <- instrumentSamples patch, take' <- sampleTakes sample]))
            effect <- ready akous (steady 48000 0.25 10 0)
            -- What holds them up does so every time, and a busy machine does not.
            let attempts left = do
                    calls <- newIORef (0 :: Int)
                    share <- bracket (forkIO (forever (trigger akous effect here >> advance desk 10 >> status akous >> modifyIORef' calls (+ 1) >> threadDelay 200))) killThread $ \_ ->
                        heldUp (void (ready akous long))
                    count <- readIORef calls
                    unless (share < 0.5 && count > 3) $
                        if left > (1 :: Int) then attempts (left - 1) else expectationFailure (show (share, count))
            attempts 10

    describe "a prepared effect" $ do
        it "is freed after its last trigger has been carried out and has died away, and not before" $ withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            freed <- newIORef 0
            -- While its trigger waits.
            passing akous freed (steady 8000 0.25 100 100) $ \effect -> strike akous effect here >> strike akous effect here
            remains freed 0
            advance desk 50 >>= (`follows` const 0.5)
            -- While it sounds.
            remains freed 0
            advance desk 50 >>= (`follows` const 0.5)
            -- While it is released.
            advance desk 50 >>= (`follows` (\frame -> 0.5 * (1 - frame / 100)))
            remains freed 0
            advance desk 49 >>= (`follows` (\frame -> 0.5 * (0.5 - frame / 100)))
            remains freed 0
            void (advance desk 1)
            freeing "after its release" freed 1
            -- One that was not triggered, one that was skipped and one that nothing refers to later.
            passing akous freed rich (const (pure ()))
            freeing "never triggered" freed 2
            kept <- ready akous (steady 8000 0.25 10 0)
            countFreed freed (effectCue kept)
            strike akous kept here
            void (advance desk 100)
            remains freed 2
            strike akous kept here
            advance desk 5 >>= (`follows` const 0.25)
            void (advance desk 100)
            freeing "in the end" freed 3

        it "is freed beside one that goes on sounding, and when it was skipped" $ withDeskOf 2 8000 $ \desk -> do
            let akous = deskAkous desk
            freed <- newIORef 0
            forever' <- ready akous (steady 8000 0.25 1e9 0)
            strike akous forever' here
            void (advance desk 10)
            passing akous freed (steady 8000 0.25 10 0) (\effect -> strike akous effect here >> strike akous effect here)
            void (advance desk 5)
            skips desk `shouldReturn` 1
            remains freed 0
            advance desk 10 >>= (`follows` (\frame -> if frame < 5 then 0.5 else 0.25))
            freeing "beside another" freed 1
            passing akous freed (steady 8000 0.25 10 0) {effectLimit = Just 1} (\effect -> strike akous effect here)
            passing akous freed (steady 8000 0.25 10 0) (\effect -> strike akous effect here)
            void (advance desk 1)
            freeing "skipped" freed 2
            void (advance desk 10)
            freeing "then the other" freed 3

        it "is freed after withAkous has returned, at whatever point it was then" $ forM_ [0, 50, 120, 500] $ \frames -> do
            freed <- newIORef 0
            akous <- withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                passing akous freed (steady 8000 0.25 100 100) $ \effect -> do
                    strike akous effect here
                    void (advance desk frames)
                    -- One more that waits.
                    strike akous effect here
                akous <$ passing akous freed rich (const (pure ()))
            freeing (show frames) freed 2
            -- What is still referred to stays.
            kept <- withDesk 8000 $ \desk -> do
                kept <- ready (deskAkous desk) rich
                countFreed freed (effectCue kept)
                kept <$ strike (deskAkous desk) kept here
            remains freed 2
            trigger akous kept here `shouldThrow` (== RenderError "the effect was prepared by another Akous")
            freeing "and then it" freed 3

        it "is freed when withAkous ends in any gap of its trigger" $ forM_ [0, 1] $ \gap -> do
            freed <- newIORef 0
            entered <- newEmptyMVar
            gate <- newEmptyMVar
            done <- newEmptyMVar
            withDesk 8000 $ \desk -> do
                let akous = deskAkous desk
                writeIORef (between (deskHooks desk)) (replicate gap (pure ()) ++ [putMVar entered () >> takeMVar gate])
                void $ forkIO $ passing akous freed rich (\effect -> trigger akous effect here) >>= putMVar done
                takeMVar entered
                void (advance desk 10)
            remains freed 0
            putMVar gate ()
            void (takeMVar done)
            freeing "after the gap" freed 1

        it "leaves room for the next, however many thousand are prepared, triggered and dropped" $ withDesk 48000 $ \desk -> do
            let akous = deskAkous desk
                count = 3000 :: Int
                large = effectOf (sampled [0] [grit 48000 400000]) 69 127 1
            void (evaluate (sum [Vector.sum (recordingAudio take') | patch <- effectInstruments large, sample <- instrumentSamples patch, take' <- sampleTakes sample]))
            freed <- newIORef 0
            -- One that goes on all the time.
            forever' <- ready akous (steady 48000 0.25 1e9 0)
            strike akous forever' here
            most <- newIORef 0
            forM_ [1 .. count] $ \n -> do
                passing akous freed large (\effect -> strike akous effect here)
                void (advance desk 1)
                alive <- (n -) <$> readIORef freed
                modifyIORef' most (max alive)
            -- Each takes 1.6 MB. The garbage collector alone would leave hundreds.
            readIORef most >>= (`shouldSatisfy` (< 60))
            void (advance desk 100)
            freeing "all" freed count

        it "is let go of by triggers, while the worker is held up" $ withDesk 8000 $ \desk -> do
            let akous = deskAkous desk
            freed <- newIORef 0
            gate <- newEmptyMVar
            writeIORef (collecting (deskHooks desk)) (readMVar gate)
            forM_ [1 .. 40 :: Int] $ \_ -> passing akous freed (steady 8000 0.1 10 0) $ \effect ->
                replicateM_ 10 (strike akous effect here) >> void (advance desk 20)
            eventually "some of them" (performMajorGC >> threadDelay 1000 >> (> 15) <$> readIORef freed)
            putMVar gate ()
            freeing "all of them" freed 40

    describe "without a sound card" $ do
        let hour = 3600 :: Double
            move seconds = cClockMove (round (seconds * 1e9 :: Double))
            -- The output sees only what the clock has come to at the end.
            held act = bracket_ (cClockHold 1) (cClockHold 0) act
            timed settings' action = do
                cards <- cNoCardsOrTime
                countingBy cClock (\_ -> outputDriver True cards) defaultSettings {settingsEffectVoices = settings'} (const action)
            skipped akous number = eventually (show number ++ " skipped") ((== number) . statusSkipped <$> status akous)
            -- That the output has come to the time, for a trigger that is always skipped is then carried out.
            still akous number = threadDelay 50000 >> (statusSkipped <$> status akous) >>= (`shouldBe` number)

        it "they take their time in silence, and one is skipped as long as another has its voice" $ timed 1 $ \akous -> do
            effect <- ready akous (steady 48000 0.25 48000 4800)
            held $ strike akous effect here >> move 1.05 >> strike akous effect here >> move 0.02
            skipped akous 1
            -- That has its voice until 1.1 s, and a trigger can be late by a block, which is 11 ms.
            held $ strike akous effect here >> move 0.02
            skipped akous 2
            held $ move 0.03 >> strike akous effect here >> move 0.02
            still akous 2
            held $ strike akous effect here >> move 0.05
            skipped akous 3

        it "one that was accepted before a sleep goes on after it at the same age" $ timed 1 $ \akous -> do
            effect <- ready akous (steady 48000 0.25 48000 0)
            held (strike akous effect here >> move 0.5)
            -- The clock stands still while the computer sleeps, and so does the sound.
            threadDelay 1300000
            held (strike akous effect here >> move 0.4)
            skipped akous 1
            held (move 0.2 >> strike akous effect here >> move 0.1)
            still akous 1

        it "a trigger counts from when it was made, in the middle of a loss of the sound card" $
            -- The card says nothing any more, and that is noticed later.
            bracket (cCard 44100 0 600 0) cCardDestroy $ \card -> do
                cCardStopTime card
                cards <- cCards card
                countingBy cClock (\_ -> outputDriver True cards) defaultSettings {settingsEffectVoices = 1} $ \_ akous -> do
                    effect <- ready akous (steady 44100 0.25 44100 4410)
                    -- The card asks for frames, so this one is carried out and skips the next.
                    strike akous effect here >> strike akous effect here
                    skipped akous 1
                    cCardFault card 3
                    threadDelay 50000
                    -- That one goes on for all of the time. The next comes in its middle, for one voice.
                    held $ do
                        move 5 >> strike akous effect here
                        move 1 >> strike akous effect here
                        move 0.2 >> strike akous effect here
                        move 20
                    eventually "noticed" (not . null . statusProblems <$> status akous)
                    skipped akous 2
                    held $ strike akous effect here >> move 0.5
                    held $ strike akous effect here >> move 0.1
                    skipped akous 3

        it "a very long time without any sound is made up for at once, before and after an effect" $ timed 1 $ \akous -> do
            effect <- ready akous (steady 48000 0.25 4800 0)
            forM_ [1 .. 5] $ \n -> held $ do
                move (10000 * hour) >> strike akous effect here
                move 0.05 >> strike akous effect here
                when (n == (5 :: Int)) (move (10000 * hour))
                move 0.2
            skipped akous 5

        it "everything is freed, whatever several threads ask for and however it ends" $ withTracks $ \Tracks' {first, second} -> do
            made <- newIORef 0
            freed <- newIORef 0
            let round' steps end = counting (\_ -> outputDriver False nullPtr) (Settings Silence 8 4 1) $ \_ akous -> do
                    files <- mapM (prepared akous) [first, second]
                    ends <- forM [1 .. 4] $ \seed -> do
                        ended <- newEmptyMVar
                        ended <$ forkFinally (busy akous files steps 0 (draws seed)) (putMVar ended)
                    forM_ ends (takeMVar >=> either throwIO pure)
                    end akous
                new akous = do
                    effect <- ready akous rich
                    atomicModifyIORef' made (\n -> (n + 1, ()))
                    effect <$ countFreed freed (effectCue effect)
                busy _ _ 0 _ _ = pure ()
                busy akous files steps count (a : b : more) = do
                    void $ case a `mod` 6 of
                        0 -> play akous (files !! fromIntegral (b `mod` 2))
                        1 -> stop akous
                        2 -> setEffectsLevel akous (fromIntegral (b `mod` 3) / 2)
                        3 -> seek akous (fromIntegral (b `mod` 3500) / 1000)
                        _ -> new akous >>= \effect -> replicateM_ (fromIntegral (b `mod` 4)) (trigger akous effect here) >> pure Accepted
                    now <- statusSkipped <$> status akous
                    now `shouldSatisfy` (>= count)
                    when (a `mod` 5 == 0) (threadDelay (fromIntegral (b `mod` 2000)))
                    busy akous files (steps - 1 :: Int) now more
                busy _ _ _ _ _ = pure ()
            round' 200 (const (pure ()))
            -- With triggers in the queue, and by an exception.
            round' 10 (\akous -> new akous >>= \effect -> replicateM_ 60 (trigger akous effect here))
            round' 10 (\akous -> new akous >>= \effect -> trigger akous effect here >> threadDelay 20000 >> throwIO (userError "over"))
                `shouldThrow` (== userError "over")
            eventually "all freed" $ performMajorGC >> threadDelay 1000 >> ((==) <$> readIORef made <*> readIORef freed)
            readIORef made >>= (`shouldSatisfy` (> (50 :: Int)))

    it "need at least one voice, or withAkous throws" $ forM_ [0, -1, minBound] $ \number ->
        withAkous defaultSettings {settingsOutput = Silence, settingsEffectVoices = number} (const (pure ()))
            `shouldThrow` (== RenderError "settingsEffectVoices")

zip4' :: [Float] -> [Float] -> [Float] -> [(Int, Float, Float, Float)]
zip4' as bs cs = [(n, a, b, c) | (n, (a, b, c)) <- zip [0 ..] (zip3 as bs cs)]
