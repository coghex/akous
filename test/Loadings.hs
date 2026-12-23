-- | The keys of the player, and how it loads a track to play it, on the silent output.
module Loadings (spec) where

import Akous
import Control.Concurrent (threadDelay)
import Control.Monad
import Data.IORef
import qualified Graphics.Vty as Vty
import Player (Event (..), Key (..), Known (..), Player (..), Seen (..), begin)
import Playing
import Live (countMaterial, eventually)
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
            letters = [('j', Down), ('k', Up), ('l', Open), ('h', Back), (' ', Space), ('s', StopKey), ('r', Rewind), ('F', Forward), ('p', Restart), ('R', Repeat), ('-', Quieter), ('+', Louder), ('q', Leave)]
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
                    (next, goesOn) <- readIORef player >>= \now -> follow akous (\path -> modifyIORef chosen (path :)) now event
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
            let happens event = readIORef player >>= \now -> follow akous (const (pure ())) now event >>= writeIORef player . fst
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
