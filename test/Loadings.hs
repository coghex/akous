-- | The keys of the player, and how it loads a track to play it, on the silent output.
module Loadings (spec) where

import Akous
import Control.Concurrent
import Control.Exception (AsyncException (ThreadKilled), finally, throwIO, try)
import Control.Monad
import Data.IORef
import qualified Graphics.Vty as Vty
import Player (Event (..), Key (..), Known (..), Player (..), Seen (..), Version (..), begin, shownEffects)
import Playing
import Akous.Live (PreparedEffect (..))
import Live (countFreed, countMaterial, eventually, withDesk, withDeskOf, Desk (..), advance)
import Strikes (effectOf)
import Mono (sampled)
import Data.List (isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as Bytes
import Data.Unique (Unique)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.Concurrent (newForeignPtr)
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (newArray)
import GHC.Fingerprint (fingerprint0)
import System.Directory
import SampleFiles (pcm16, wav)
import Scores (endAt, midi, track)
import System.Mem (performMajorGC)
import System.FilePath ((</>))
import Temporary (inTemporaryDirectory)
import Test.Hspec
import TrackList (Entry (..), Listed (..))
import Tracks (put, putBytes, tone)

-- See 'playedIn'.
data Folder' = Folder'
    { opened' :: IO ()
    , openedFor :: Int -> IO ()
    , openedThen :: [Key] -> IO ()
    , plays :: [Key] -> IO (Bool, Word64)
    , remain :: Int -> IO ()
    , passes :: Int -> IO ()
    , state :: IO (Player Unique PreparedEffect Prepared)
    }

-- | To be used after '>>'.
returns :: (HasCallStack, Eq a, Show a) => IO a -> a -> Expectation
returns = shouldReturn
infixl 2 `returns`

spec :: Spec
spec = do
    it "has the keys of the design, and no other" $ do
        let plain key = keyFor key []
            named = [(Vty.KDown, Down), (Vty.KUp, Up), (Vty.KRight, Open), (Vty.KLeft, Back), (Vty.KEsc, Browse), (Vty.KEnter, Enter)]
            letters = [('j', Down), ('k', Up), ('l', Open), ('h', Back), (' ', Space), ('s', StopKey), ('r', Rewind), ('F', Forward), ('p', Restart), ('R', Repeat), ('-', Quieter), ('+', Louder), ('f', EffectsKey), ('q', Leave)] ++ zip "123456789" [One, Two, Three, Four, Five, Six, Seven, Eight, Nine]
            others = [Vty.KBS, Vty.KHome, Vty.KEnd, Vty.KPageUp, Vty.KPageDown, Vty.KDel, Vty.KBackTab, Vty.KFun 1]
        [(key, plain key) | (key, _) <- named] `shouldBe` [(key, Just wanted) | (key, wanted) <- named]
        -- The key of + without Shift is a = on many keyboards.
        [(char, wanted) | char <- [minBound .. '\x2ff'], Just wanted <- [plain (Vty.KChar char)], char /= '='] `shouldMatchList` letters
        plain (Vty.KChar '=') `shouldBe` Just Louder
        map plain others `shouldBe` map (const Nothing) others
        keyFor (Vty.KChar 'c') [Vty.MCtrl] `shouldBe` Just Leave
        [key | (key, _) <- named ++ [(Vty.KChar char, wanted) | (char, wanted) <- letters], modifier <- [Vty.MCtrl, Vty.MMeta, Vty.MAlt], Just _ <- [keyFor key [modifier]]] `shouldBe` []

    it "does with an Akous what the player decides" $ inTemporaryDirectory $ \directory -> do
        let file = directory </> "one.toml"
        putBytes (directory </> "score.mid") (midi 480 [track [endAt 0]])
        put (directory </> "tone.toml") tone
        put file ["score = 'score.mid'", "tail_seconds = 60", "[channels]", "1 = { instrument = 'tone.toml' }"]
        withAkous defaultSettings {settingsOutput = Silence} $ \akous -> do
            chosen <- newIORef []
            player <- newIORef (begin directory ([Track (Listed "One" file Nothing)], []))
            let happens event = do
                    (next, goesOn) <- readIORef player >>= \now -> follow akous (Background (\path -> modifyIORef chosen (path :)) (const (pure ()))) now event
                    goesOn <$ writeIORef player next
                gives keys check = do
                    forM_ keys $ \key -> happens (Pressed key) `shouldReturn` True
                    now <- status akous
                    (keys, now) `shouldSatisfy` (check . snd)
                    -- And the player has seen it.
                    seenMusic . seen <$> readIORef player `shouldReturn` statusMusic now
            gives [Enter] ((== Stopped) . statusMusic)
            readIORef chosen `shouldReturn` [file]
            loadFile akous file >>= happens >>= (`shouldBe` True)
            gives [] ((== Playing) . statusMusic)
            gives [Space] ((== Paused) . statusMusic)
            gives [Forward] (\now -> statusPosition now >= 10 && statusPosition now < 60)
            gives [Space] ((== Playing) . statusMusic)
            gives [StopKey] (\now -> (statusMusic now, statusPosition now) == (Stopped, 0))
            gives [Down, Quieter] ((== 0.95) . statusLevel)
            gives (replicate 25 Quieter) ((== 0) . statusLevel)
            gives (replicate 25 Louder) ((== 1) . statusLevel)
            gives [Restart] ((== Playing) . statusMusic)
            happens (Pressed Leave) `shouldReturn` False

    it "lets go of the recordings of each track that is replaced, also if it was stopped at once" $ inTemporaryDirectory $ \directory -> do
        let file = directory </> "one.toml"
        putBytes (directory </> "score.mid") (midi 480 [track [endAt 0]])
        put (directory </> "tone.toml") tone
        put file ["score = 'score.mid'", "tail_seconds = 60", "[channels]", "1 = { instrument = 'tone.toml' }"]
        withAkous defaultSettings {settingsOutput = Silence} $ \akous -> do
            freed <- newIORef (0 :: Int)
            player <- newIORef (begin directory ([Track (Listed "One" file Nothing)], []))
            let happens event = readIORef player >>= \now -> follow akous (Background (const (pure ())) (const (pure ()))) now event >>= writeIORef player . fst
                again = do
                    happens (Pressed Enter)
                    event <- loadFile akous file
                    case event of
                        Ready _ _ (_, prepared) -> countMaterial freed prepared
                        _ -> fail "Not loaded"
                    -- Stopped before a look could see it move, and never drawn.
                    happens event >> happens (Pressed StopKey)
            replicateM_ 10 again
            eventually "freed" (performMajorGC >> threadDelay 1000 >> (== 9) <$> readIORef freed)
            -- The player is still in use, and still has the last.
            happens (Pressed Space)
            statusMusic <$> status akous `shouldReturn` Playing
            readIORef freed `shouldReturn` 9

    it "loads a track with all that its details show" $ inTemporaryDirectory $ \directory -> do
        let file = directory </> "deep-blue_wall.toml"
            channels = ["[channels]", "2 = { instrument = 'tone.toml' }", "1 = { instrument = 'kit.v2.toml' }", "3 = { instrument = 'plain' }"]
            write heading = put file (heading ++ ["score = 'score.mid'", "tail_seconds = 2.5"] ++ channels)
        putBytes (directory </> "score.mid") (midi 480 [track [endAt 0]])
        forM_ ["tone.toml", "plain"] $ \name -> put (directory </> name) tone
        put (directory </> "kit.v2.toml") ["[keys]", "C1 = { instrument = 'tone.toml' }"]
        akous <- withAkous defaultSettings {settingsOutput = Silence} $ \akous -> do
            let gives expected = do
                    Ready path facts (_, prepared) <- loadFile akous file
                    (path, facts) `shouldBe` (file, expected)
                    play akous prepared `shouldReturn` Accepted
                    now <- status akous
                    (statusTrack now, statusLength now) `shouldBe` (Just prepared, knownSeconds facts)
            write []
            gives (Known "Deep blue wall" 2.5 ["kit.v2", "tone", "plain"] Nothing)
            -- As it is in the file now.
            write ["title = 'A wall'", "about = \"\"\"One.\nTwo.\"\"\""]
            gives (Known "A wall" 2.5 ["kit.v2", "tone", "plain"] (Just "One.\nTwo."))
            put file ["score = 1"]
            Failed path problem <- loadFile akous file
            (path, lines problem) `shouldBe` (file, [problem])
            problem `shouldStartWith` (file ++ ": ")
            Failed _ missing <- loadFile akous (directory </> "none.toml")
            missing `shouldBe` directory </> "none.toml: cannot be read: does not exist (No such file or directory)"
            akous <$ write []
        Failed path closed <- loadFile akous file
        (path, closed) `shouldBe` (file, file ++ ": cannot be played: the Akous is closed")

    describe "effects" $ do
        let strike = ["instruments = ['tone.toml']", "key = 'A3'", "hold_ms = 5"]
            -- All that a search tells.
            search akous place number = do
                told <- newIORef []
                remembered <- newMVar Map.empty
                findEffects akous remembered place number (\event -> modifyIORef told (event :))
                reverse <$> readIORef told
            silently = withAkous defaultSettings {settingsOutput = Silence}
        it "are looked for, and then loaded one after the other, whatever is wrong with some" $ inTemporaryDirectory $ \directory -> do
            put (directory </> "tone.toml") tone
            put (directory </> "b.toml") (["title = 'Buzz'", "limit = 3"] ++ strike)
            put (directory </> "a.toml") strike
            put (directory </> "c.toml") ("colour = 1" : strike)
            -- This one can be loaded, but not be played at 8 kHz.
            put (directory </> "high.toml") (tone ++ ["[filter]", "kind = 'ladder'", "cutoff_hz = 6000"])
            put (directory </> "d.toml") ["instruments = ['high.toml']", "key = 'A3'", "hold_ms = 5"]
            put (directory </> "e.toml") ["= ="]
            withDesk 8000 $ \Desk {deskAkous = akous} -> do
                events <- search akous directory 7
                let path name = directory </> name ++ ".toml"
                case events of
                    Found 7 (found, problems) : loaded -> do
                        [(listedName effect, listedPath effect) | effect <- found] `shouldBe` [("A", path "a"), ("Buzz", path "b"), ("C", path "c"), ("D", path "d")]
                        map loadErrorFile problems `shouldBe` [path "e"]
                        [(number, name, either id (const "ready") result) | Tried number name version <- loaded, let result = outcome version]
                            `shouldBe` [ (7, path "a", "ready"), (7, path "b", "ready"), (7, path "c", path "c" ++ ": colour: is not a known field")
                                       , (7, path "d", path "d" ++ ": cannot be played: cutoffHz (Nyquist)") ]
                        [(title, limit) | Tried _ _ (Version title limit _) <- loaded] `shouldBe` [("A", Nothing), ("Buzz", Just 3)]
                        length loaded `shouldBe` 4
                        forM_ [effect | Tried _ _ (Version _ _ effect) <- loaded] $ \effect -> trigger akous effect (Placement 1 0) `shouldReturn` Accepted
                    _ -> expectationFailure "Nothing found"
        it "are none where there are none" $ inTemporaryDirectory $ \directory -> silently $ \akous -> do
            [Found 1 (found, problems)] <- search akous directory 1
            (length found, length problems) `shouldBe` (0, 0)
        it "end with an error that says so once the player is left" $ inTemporaryDirectory $ \directory -> do
            put (directory </> "tone.toml") tone >> put (directory </> "a.toml") strike
            akous <- silently pure
            events <- search akous directory 1
            [problem | Tried _ _ (Broken problem) <- events] `shouldBe` [directory </> "a.toml: cannot be played: the Akous is closed"]

        it "are searched for by the player when the panel opens, and are heard in the centre at the level of their details" $ withDesk 8000 $ \desk -> do
            let effect = effectOf (sampled [0] [Recording 8000 (Vector.replicate 800 0.5)]) 69 127 100
                akous = deskAkous desk
            made <- prepareEffect akous effect >>= either (fail . show) pure
            asked <- newIORef []
            player <- newIORef (begin "music" ([], []))
            let happens event = readIORef player >>= \now -> follow akous (Background (const (pure ())) (\number -> modifyIORef asked (number :))) now event >>= writeIORef player . fst
                -- What is heard of the effect, as a share of its level, and the light.
                heard keys = do
                    mapM_ (happens . Pressed) keys
                    output <- advance desk 1200
                    let (left, right) = (maximum [side | (n, side) <- zip [0 :: Int ..] output, even n], maximum [side | (n, side) <- zip [0 :: Int ..] output, odd n])
                    left `shouldBe` right
                    pure left
            happens (Pressed EffectsKey)
            readIORef asked `shouldReturn` [1]
            happens (Found 1 ([Listed "Buzz" "music/buzz.toml" Nothing], []))
            happens (Tried 1 "music/buzz.toml" (Version "Buzz" Nothing made))
            whole <- heard [Enter]
            whole `shouldSatisfy` (> 0.1)
            forM_ [(5 :: Int, 0.75 :: Double), (5, 0.5), (10, 0)] $ \(steps, share) -> do
                level <- heard (Open : replicate steps Quieter ++ [One])
                realToFrac level `shouldSatisfy` (\found -> abs (found - share * realToFrac whole) < 1e-6)
            fmap fst . Map.lookupMin . lights <$> readIORef player `shouldReturn` Just "music/buzz.toml"

        it "that were skipped are counted by a look, whose time goes on" $ inTemporaryDirectory $ \directory -> do
            put (directory </> "tone.toml") tone
            put (directory </> "a.toml") ["instruments = ['tone.toml']", "key = 'A3'", "hold_ms = 60000", "limit = 1"]
            silently $ \akous -> do
                [_, Tried _ _ (Version _ _ effect)] <- search akous directory 1
                start <- look akous
                seenSkipped start `shouldBe` 0
                replicateM_ 3 (trigger akous effect (Placement 1 0))
                eventually "two skipped" ((== 2) . seenSkipped <$> look akous)
                after' <- look akous
                threadDelay 2000
                later <- look akous
                -- In nanoseconds.
                (seenTime after' > seenTime start, seenTime later - seenTime after' >= 2000000) `shouldBe` (True, True)

        it "that are replaced are let go of" $ silently $ \akous -> do
            freed <- newIORef 0
            player <- newIORef (begin "music" ([], []))
            let happens event = readIORef player >>= \now -> follow akous (Background (const (pure ())) (const (pure ()))) now event >>= writeIORef player . fst
                quiet = effectOf (sampled [0] [Recording 48000 (Vector.replicate 100 0.1)]) 69 127 1
                again number = do
                    mapM_ (happens . Pressed) [EffectsKey, EffectsKey]
                    happens (Found number ([Listed "Buzz" "buzz.toml" Nothing], []))
                    Right made <- prepareEffect akous quiet
                    countFreed freed (effectCue made)
                    happens (Tried number "buzz.toml" (Version "Buzz" Nothing made))
                    -- And one that comes too late.
                    Right late <- prepareEffect akous quiet
                    countFreed freed (effectCue late)
                    happens (Tried (number - 1) "buzz.toml" (Version "Buzz" Nothing late))
            happens (Pressed EffectsKey)
            forM_ [2 .. 6] again
            eventually "freed" (performMajorGC >> threadDelay 1000 >> (== 9) <$> readIORef freed)
            happens (Pressed Enter)
            seenSkipped . seen <$> readIORef player `shouldReturn` 0
            readIORef freed `shouldReturn` (9 :: Int)

        -- The player with a folder. 'opened' opens the panel, also again, until all are loaded or the
        -- search is given up after some events, or 'openedThen' with keys before the first event comes.
        -- 'plays' presses keys, and gives whether something is
        -- heard at once and how many were skipped so far.
        let playedIn directory action = withDeskOf 16 8000 $ \desk -> do
                let akous = deskAkous desk
                player <- newIORef (begin directory ([], []))
                told <- newIORef []
                remembered <- newMVar Map.empty
                left <- newIORef maxBound
                [given, freed] <- replicateM 2 (newIORef 0)
                let background = Background (const (pure ())) $ \number -> void $ try @AsyncException $ findEffects akous remembered directory number $ \event -> do
                        count <- readIORef left
                        when (count == 0) (throwIO ThreadKilled)
                        writeIORef left (count - 1 :: Int)
                        modifyIORef told (event :)
                        forM_ [effectCue effect | Tried _ _ (Version _ _ effect) <- [event]] $ \cue -> modifyIORef' given (+ 1) >> countFreed freed cue
                    happens event = readIORef player >>= \now -> follow akous background now event >>= \(next, _) -> writeIORef player $! next
                    openedFor count = openedWith count []
                    openedWith count keys = do
                        writeIORef left count
                        isOpen <- (/= Nothing) . panel <$> readIORef player
                        when isOpen (happens (Pressed EffectsKey))
                        happens (Pressed EffectsKey)
                        events <- reverse <$> readIORef told
                        writeIORef told []
                        mapM_ (happens . Pressed) keys >> mapM_ happens events
                    plays keys = do
                        mapM_ (happens . Pressed) keys
                        output <- advance desk 80
                        (,) (maximum (map abs output) > 0.01) . seenSkipped <$> look akous
                    -- As many as were given and are not freed, one for each time it was given.
                    remain expected = eventually ("only " ++ show expected ++ " held") $
                        performMajorGC >> threadDelay 1000 >> ((== expected) <$> ((-) <$> readIORef given <*> readIORef freed))
                () <- action (Folder' (openedFor maxBound) openedFor (openedWith maxBound) plays remain (void . advance desk) (readIORef player))
                pure ()
            long file = put file ["instruments = ['patch.toml']", "key = 60", "hold_ms = 60000", "limit = 1"]
        it "that have not changed go on, with their limit, and those that have begin anew" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', plays} -> do
            let hears = shouldReturn (plays [Enter])
                patch level = put (directory </> "patch.toml") (("level = " ++ level) : tone)
                effect = directory </> "long.toml"
            patch "0.0" >> long effect
            opened' >> hears (False, 0)
            opened' >> hears (False, 1)
            -- Not what is written counts, but what it says.
            put effect ["# The same", "key = 'C3'", "limit = 1", "instruments = ['patch.toml']", "hold_ms = 6e4"]
            opened' >> hears (False, 2)
            -- Broken in between, in a way that leaves it in the list and in one that does not.
            forM_ (zip [["instruments = ['patch.toml']"], ["= ="]] [2 ..]) $ \(broken, soFar) -> do
                put effect broken
                opened' >> hears (False, soFar)
                long effect
                opened' >> hears (False, soFar + 1)
            patch "0.5"
            opened' >> hears (True, 4)
            hears (True, 5)
            -- The first one still sounds, so it is that one again.
            patch "0.0"
            opened' >> hears (True, 6)
        it "whose recording was replaced under its name begin anew" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', plays} -> do
            let hears = shouldReturn (plays [Enter])
                recorded samples = Bytes.writeFile (directory </> "take.wav") (wav pcm16 (Bytes.concat samples))
                silence count = Bytes.replicate (2 * count) 0
            put (directory </> "patch.toml") ["[[sample]]", "key = 60", "takes = ['take.wav']", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]
            long (directory </> "long.toml")
            recorded [silence 48000]
            opened' >> hears (False, 0)
            opened' >> hears (False, 1)
            -- The same length, and only the last sample differs.
            recorded [silence 47999, Bytes.pack [0, 1]]
            opened' >> hears (False, 1)
            opened' >> hears (False, 2)
            recorded [Bytes.pack (concat (replicate 48000 [0, 0x40]))]
            opened' >> hears (True, 2)
        it "that are gone are freed, one that was renamed again and again too, and the level stays with its path" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', plays, remain, state} -> do
            let name n = directory </> "e" ++ show (n :: Int) ++ ".toml"
            put (directory </> "patch.toml") tone >> long (name 0)
            opened' >> void (plays [Open, Quieter])
            forM_ [1 .. 30] $ \n -> renameFile (name (n - 1)) (name n) >> opened'
            remain 1
            renameFile (name 30) (name 0) >> opened' >> remain 1
            effectLevels <$> state `shouldReturn` Map.fromList [(name 0, 95)]
        it "that are gone or changed are freed with the panel closed too" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', openedThen, plays, remain} -> do
            let name letter = directory </> letter : ".toml"
            put (directory </> "patch.toml") tone >> mapM_ (long . name) "ab"
            opened' >> remain 2
            -- The highlighted one is gone, and the other is another.
            removeFile (name 'a') >> put (name 'b') ["instruments = ['patch.toml']", "key = 61", "hold_ms = 1"]
            openedThen [EffectsKey] >> remain 1
            removeFile (name 'b')
            openedThen [EffectsKey] >> remain 0
            plays [] `shouldReturn` (False, 0)
        it "that are gone are held only while they sound, however often is searched" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', plays, remain, passes} -> do
            let name n = directory </> "e" ++ show (n :: Int) ++ ".toml"
                others = forM_ [2 .. 60] (long . name)
            put (directory </> "patch.toml") tone
            put (name 1) ["title = '1'", "instruments = ['patch.toml']", "key = 60", "hold_ms = 2000", "limit = 1"]
            others
            opened' >> remain 60
            plays [One] `shouldReturn` (True, 0)
            forM_ [1 .. 60] (removeFile . name)
            opened' >> remain 1
            replicateM_ 4 opened' >> remain 1
            put (name 1) ["title = '1'", "instruments = ['patch.toml']", "key = 60", "hold_ms = 2000", "limit = 1"]
            opened' >> plays [One] `returns` (True, 1)
            removeFile (name 1) >> opened'
            passes 17000 >> remain 0
        it "are those of the folder as it is, also if it is emptied, renamed, replaced or removed, and what sounds goes on" $ inTemporaryDirectory $ \directory -> do
            let folder' = directory </> "music"
                away = directory </> "away"
            createDirectory folder'
            put (folder' </> "patch.toml") (("level = 0.0") : tone) >> long (folder' </> "long.toml")
            playedIn folder' $ \Folder' {opened', plays, state} -> do
                opened' >> plays [Enter] `returns` (False, 0)
                let gone = [ (createDirectory folder', removeDirectory folder', False), (pure (), pure (), True)
                           , (writeFile folder' "", removeFile folder', True)
                           , (createDirectory folder' >> put (folder' </> "patch.toml") tone >> put (folder' </> "other.toml") ["instruments = ['patch.toml']", "key = 60", "hold_ms = 0"], removeDirectoryRecursive folder', False) ]
                forM_ (zip [1 ..] gone) $ \(soFar, (instead, back, wrong)) -> do
                    renamePath folder' away >> instead
                    replicateM_ 2 opened'
                    there <- state
                    fmap (folder' `isPrefixOf`) (unreadable there) `shouldBe` (if wrong then Just True else Nothing)
                    fmap (map listedName) (effects there) `shouldBe` Just ["Other" | soFar == 4]
                    plays [One | soFar /= 4] `shouldReturn` (False, soFar - 1)
                    back >> renamePath away folder'
                    opened'
                    unreadable <$> state `shouldReturn` Nothing
                    plays [Enter] `shouldReturn` (False, soFar)
        it "are right after a search that was given up at any point" $ inTemporaryDirectory $ \directory -> playedIn directory $ \Folder' {opened', openedFor, plays, remain, passes} -> do
            let name = \letter -> directory </> letter : ".toml"
                all' = [One, Two, Three]
            put (directory </> "patch.toml") tone >> forM_ "abc" (\letter -> put (name letter) ["instruments = ['patch.toml']", "key = 60", "hold_ms = 1000", "limit = 1"])
            opened' >> plays all' `returns` (True, 0)
            forM_ (zip [0 .. 4] [0, 2 ..]) $ \(far, soFar) -> do
                -- Old and new ones are the same, and each is given up as often as it plays.
                openedFor far >> plays all' `returns` (True, 3 * soFar + 3)
                opened' >> plays all' `returns` (True, 3 * soFar + 6)
            -- After a change, those that were loaded are new and the others old.
            forM_ [0 .. 4] $ \far -> do
                passes 9000
                (_, soFar) <- plays all'
                put (directory </> "patch.toml") (("level = 0." ++ show (far + 1)) : tone)
                openedFor far >> plays all' `returns` (True, soFar + 3 - fromIntegral (max 0 (far - 1)))
                opened' >> plays all' `returns` (True, soFar + 3)
            mapM_ (removeFile . name) "abc" >> opened'
            passes 9000 >> remain 0
        it "are in the order of their titles, also if one was edited after the search and before it was loaded" $ inTemporaryDirectory $ \directory -> silently $ \akous -> do
            let file name title = put (directory </> name ++ ".toml") ["title = '" ++ title ++ "'", "instruments = ['patch.toml']", "key = 60", "hold_ms = 5"]
            put (directory </> "patch.toml") tone >> file "one" "Buzz" >> file "two" "Strike"
            told <- newIORef []
            remembered <- newMVar Map.empty
            player <- newIORef (begin directory ([], []))
            let background = Background (const (pure ())) $ \number -> findEffects akous remembered directory number $ \event -> do
                    modifyIORef told (event :)
                    -- The first is loaded, and the second not yet.
                    case event of { Tried {} -> file "two" "Ash"; _ -> pure () }
                happens event = readIORef player >>= \now -> follow akous background now event >>= \(next, _) -> writeIORef player $! next
                names = map listedName . concat . shownEffects <$> readIORef player
            happens (Pressed EffectsKey)
            [first', second, third] <- reverse <$> readIORef told
            happens first' >> names `returns` ["Buzz", "Strike"]
            happens second >> names `returns` ["Buzz", "Strike"]
            happens third >> names `returns` ["Ash", "Buzz"]
            -- The first number is the first row, and Enter still plays Buzz.
            forM_ [(One, "two"), (Enter, "one")] $ \(key, name) -> do
                modifyIORef player (\now -> now {lights = Map.empty})
                happens (Pressed key)
                Map.keys . lights <$> readIORef player `shouldReturn` [directory </> name ++ ".toml"]

        it "are the same for two searches at once" $ inTemporaryDirectory $ \directory -> silently $ \akous -> do
            -- Long, so that preparing one takes a while.
            Bytes.writeFile (directory </> "take.wav") (wav pcm16 (Bytes.replicate 2000000 1))
            put (directory </> "patch.toml") ["[[sample]]", "key = 60", "takes = ['take.wav']", "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]
            forM_ [1 .. 8 :: Int] (\n -> long (directory </> show n ++ ".toml"))
            remembered <- newMVar Map.empty
            [here, there] <- replicateM 2 newEmptyMVar
            -- Each begins with the next effect when the other does too.
            both <- forM [(here, there), (there, here)] $ \(mine, other) -> do
                ended <- newEmptyMVar
                told <- newIORef []
                ended <$ forkIO (findEffects akous remembered directory 1 (\event -> modifyIORef told (event :) >> putMVar mine () >> takeMVar other) >> readIORef told >>= putMVar ended)
            [one, two] <- mapM takeMVar both
            let cues events = [effectCue effect | Tried _ _ (Version _ _ effect) <- events]
            length (cues one) `shouldBe` 8
            (cues one == cues two) `shouldBe` True

    describe "the contents of an effect" $ do
        let audio count = Vector.generate count (\n -> fromIntegral (n `mod` 97) / 100) :: Vector.Vector Float
            made takes = effectOf (sampled [0] takes) 69 127 100
            whole = made [Recording 48000 (audio 40000), Recording 48000 (audio 100)]
            changedAt n = audio 40000 Vector.// [(n, 0.999)]
        it "differ if anything does" $ do
            let effects' =
                    [ whole, made [Recording 44100 (audio 40000), Recording 48000 (audio 100)], made [Recording 48000 (audio 100), Recording 48000 (audio 40000)]
                    , made [Recording 48000 (audio 40000)], made [Recording 48000 (audio 40100)], made [Recording 48000 (audio 39999), Recording 48000 (audio 100)]
                    , whole {effectKey = 70}, whole {effectVelocity = 126}, whole {effectHoldMs = 100.00000000000001}, whole {effectLevel = 0.5}, whole {effectPitchVariationCents = 1}
                    , whole {effectLevelVariationDb = 1}, whole {effectLimit = Just 1}, whole {effectInstruments = concat (replicate 2 (effectInstruments whole))}
                    , whole {effectInstruments = [patch {instrumentLevel = 0.3} | patch <- effectInstruments whole]}
                    , whole {effectInstruments = [patch {instrumentSamples = [sample {sampleLoop = Just (Loop 0 1 0)} | sample <- instrumentSamples patch]} | patch <- effectInstruments whole]} ]
                    ++ [made [Recording 48000 (changedAt n), Recording 48000 (audio 100)] | n <- [0, 16383, 16384, 32767, 32768, 39999]]
                    -- The same samples, but cut into two takes at other places.
                    ++ [made [Recording 48000 (Vector.take n (audio 40000)), Recording 48000 (Vector.drop n (audio 40000))] | n <- [16384, 32768, 20000]]
            found <- mapM contentsOf effects'
            length (nub found) `shouldBe` length effects'
            -- And are the same for one that was made again.
            contentsOf (made [Recording 48000 (Vector.fromList (Vector.toList (audio 40000))), Recording 48000 (audio 100)]) `shouldReturn` head' found
        it "hold nothing of it" $ do
            freed <- newIORef False
            pointer <- newArray (replicate 1000 0.5)
            samples <- newForeignPtr pointer (free pointer >> writeIORef freed True)
            contents <- contentsOf (made [Recording 48000 (Vector.unsafeFromForeignPtr0 samples 1000)])
            eventually "freed" (performMajorGC >> threadDelay 1000 >> readIORef freed)
            contents `shouldBe` contents

    describe "what is done in the background" $ do
        it "is given up for something newer, wherever it is, and the newer goes on" $ do
            begin' <- newest
            done <- newIORef []
            stuck <- newEmptyMVar :: IO (MVar ())
            [first, second, ended] <- replicateM 3 newEmptyMVar
            begin' ((putMVar first () >> takeMVar stuck >> modifyIORef done ("first" :)) `finally` putMVar ended ())
            takeMVar first
            begin' (modifyIORef done ("second" :) >> putMVar second ())
            takeMVar second >> takeMVar ended
            readIORef done `shouldReturn` ["second" :: String]
        it "gives up loading effects too, and tells no error for that" $ inTemporaryDirectory $ \directory -> do
            put (directory </> "tone.toml") tone
            forM_ [1 .. 300 :: Int] $ \n -> put (directory </> "e" ++ show n ++ ".toml") ["instruments = ['tone.toml']", "key = 'A3'", "hold_ms = 5"]
            withAkous defaultSettings {settingsOutput = Silence} $ \akous -> do
                begin' <- newest
                remembered <- newMVar Map.empty
                told <- newIORef []
                finished <- newEmptyMVar
                let tell event = atomicModifyIORef' told (\events -> ((case event of
                        Found number _ -> (number, "found")
                        Tried number _ (Version {}) -> (number, "ready")
                        Tried number _ (Broken problem) -> (number, problem)
                        _ -> (0, "other")) : events, ()))
                    search number = findEffects akous remembered directory number tell
                -- Each is given up after a while that differs.
                forM_ [1 .. 20] $ \number -> begin' (search number) >> threadDelay (fromIntegral number * 700)
                begin' (search 21 >> putMVar finished ())
                takeMVar finished
                events <- reverse <$> readIORef told
                [event | event@(_, what) <- events, what `notElem` ["found", "ready"]] `shouldBe` []
                length [() | (21, "ready") <- events] `shouldBe` 300
                length events `shouldSatisfy` (< 21 * 301)
  where
    head' = foldr const fingerprint0
    outcome :: Version effect -> Either String ()
    outcome version = case version of
        Version {} -> Right ()
        Broken problem -> Left problem
