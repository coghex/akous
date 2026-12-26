-- | The keys of the player, and how it loads a track to play it, on the silent output.
module Loadings (spec) where

import Akous
import Control.Concurrent
import Control.Exception (finally)
import Control.Monad
import Data.IORef
import qualified Graphics.Vty as Vty
import Player (Event (..), Key (..), Known (..), Player (..), Seen (..), Version (..), begin)
import Playing
import Akous.Live (PreparedEffect (..))
import Live (countFreed, countMaterial, eventually, withDesk, Desk (..), advance)
import Strikes (effectOf)
import Mono (sampled)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Storable as Vector
import Scores (endAt, midi, track)
import System.Mem (performMajorGC)
import System.FilePath ((</>))
import Temporary (inTemporaryDirectory)
import Test.Hspec
import TrackList (Entry (..), Listed (..))
import Tracks (put, putBytes, tone)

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
                findEffects akous place number (\event -> modifyIORef told (event :))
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
                        [limit | Tried _ _ (Version limit _) <- loaded] `shouldBe` [Nothing, Just 3]
                        length loaded `shouldBe` 4
                        forM_ [effect | Tried _ _ (Version _ effect) <- loaded] $ \effect -> trigger akous effect (Placement 1 0) `shouldReturn` Accepted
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
            happens (Tried 1 "music/buzz.toml" (Version Nothing made))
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
                [_, Tried _ _ (Version _ effect)] <- search akous directory 1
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
                    happens (Tried number "buzz.toml" (Version Nothing made))
                    -- And one that comes too late.
                    Right late <- prepareEffect akous quiet
                    countFreed freed (effectCue late)
                    happens (Tried (number - 1) "buzz.toml" (Version Nothing late))
            happens (Pressed EffectsKey)
            forM_ [2 .. 6] again
            eventually "freed" (performMajorGC >> threadDelay 1000 >> (== 9) <$> readIORef freed)
            happens (Pressed Enter)
            seenSkipped . seen <$> readIORef player `shouldReturn` 0
            readIORef freed `shouldReturn` (9 :: Int)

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
                told <- newIORef []
                finished <- newEmptyMVar
                let tell event = atomicModifyIORef' told (\events -> ((case event of
                        Found number _ -> (number, "found")
                        Tried number _ (Version _ _) -> (number, "ready")
                        Tried number _ (Broken problem) -> (number, problem)
                        _ -> (0, "other")) : events, ()))
                    search number = findEffects akous directory number tell
                -- Each is given up after a while that differs.
                forM_ [1 .. 20] $ \number -> begin' (search number) >> threadDelay (fromIntegral number * 700)
                begin' (search 21 >> putMVar finished ())
                takeMVar finished
                events <- reverse <$> readIORef told
                [event | event@(_, what) <- events, what `notElem` ["found", "ready"]] `shouldBe` []
                length [() | (21, "ready") <- events] `shouldBe` 300
                length events `shouldSatisfy` (< 21 * 301)
  where
    outcome :: Version PreparedEffect -> Either String ()
    outcome version = case version of
        Version _ _ -> Right ()
        Broken problem -> Left problem
