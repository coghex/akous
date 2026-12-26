-- | Reading effect files.
module EffectFiles (spec) where

import Akous
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (displayException)
import Control.Monad (forM_, when)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Text
import Data.List (isPrefixOf)
import qualified Data.Vector.Storable as Vector
import InstrumentFiles (above, below, decimal, largest, notFinite)
import SampleFiles (le, pcm16, sampleLines, wav)
import System.Directory
import System.FilePath ((</>))
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.Process (callProcess)
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec
import Text.Printf (printf)
import Tracks (loaded, put, steady, tone, toneValue)

-- Work in a folder with two tones, a recording that plays only on key 60, and a kit.
withFiles :: IO a -> IO a
withFiles action = inTemporaryDirectory $ \directory -> withCurrentDirectory directory $ do
    put "tone.toml" tone
    put "soft.toml" ("level = 0.5" : tone)
    put "hit.toml" (sampleLines ["hit.wav"])
    Bytes.writeFile "hit.wav" (wav pcm16 (le 2 8192 <> le 2 4096))
    put "kit.toml" ["[keys]", "C1 = { instrument = 'tone.toml' }"]
    action

soft, hit :: Instrument
soft = toneValue {instrumentLevel = 0.5}
hit = toneValue {oscillators = [], instrumentSamples =
    [Sample 60 False (60, 60) (0, 127) 1 [0] Nothing [Recording 48000 (Vector.fromList [0.25, 0.125])]]}

loadLines :: [String] -> IO (Either LoadError Effect)
loadLines file = put "strike.toml" file >> loadEffect "strike.toml"

-- Refused with exactly this message, on one line.
refuses :: [String] -> String -> Expectation
refuses file problem = loadLines file >>= message >>= (`shouldBe` "strike.toml: " ++ problem)

message :: Either LoadError a -> IO String
message = either (pure . displayException) (const (fail "Loaded an effect that is wrong"))

-- With no two settings the same, and no default.
full :: Effect
full = Effect
    { effectInstruments = [toneValue, soft], effectKey = 61, effectVelocity = 99, effectHoldMs = 400.5, effectLevel = 0.75
    , effectPitchVariationCents = 60.5, effectLevelVariationDb = 2.5, effectLimit = Just 3
    , effectTitle = Just "Strike", effectFiles = ["strike.toml", "tone.toml", "soft.toml"], effectInstrumentFiles = ["tone.toml", "soft.toml"] }

-- The lines of an effect, by field.
written :: Effect -> [(String, String)]
written effect =
    [ ("title", maybe "" show (effectTitle effect)), ("instruments", "['tone.toml', 'soft.toml']"), ("key", show (effectKey effect))
    , ("velocity", show (effectVelocity effect)), ("hold_ms", decimal (effectHoldMs effect)), ("level", decimal (effectLevel effect))
    , ("pitch_variation_cents", decimal (effectPitchVariationCents effect)), ("level_variation_db", decimal (effectLevelVariationDb effect))
    , ("limit", maybe "" show (effectLimit effect)) ]

fileOf :: [(String, String)] -> [String]
fileOf fields = [field ++ " = " ++ value | (field, value) <- fields]

-- The full effect with something else written for one field, or without it.
with :: String -> String -> [String]
with field value = fileOf [(name, if name == field then value else old) | (name, old) <- written full]

without :: String -> [String]
without field = fileOf (filter ((/= field) . fst) (written full))

-- The least that an effect can have, with a list of instruments.
smallest :: String -> [String]
smallest instruments = ["instruments = " ++ instruments, "key = 60", "hold_ms = 10"]

rendering :: Effect -> IO (Either RenderError Rendering)
rendering effect = render (RenderSettings 48000 1 16 1) (Music [] [] [] defaultMusicBus) (Effects [effect] [Trigger 0 1 (Placement 1 0), Trigger 700 1 (Placement 1 0)] 1) [2000]

heard :: Effect -> IO [Float]
heard effect = rendering effect >>= either (fail . show) (audioSamples . renderedAudio)

missing :: String
missing = "cannot be read: does not exist (No such file or directory)"

spec :: Spec
spec = do
    it "can be written like the example of the design, which is also in the README" $ do
        readme <- map Text.unpack . Text.lines <$> Bytes.readFile "README.md"
        let file = [ "title = \"Strike\"", "instruments = [\"strike-1.toml\", \"strike-2.toml\"]", "key = \"C3\"", "hold_ms = 400"
                   , "pitch_variation_cents = 60", "level_variation_db = 2", "limit = 3" ]
        takeWhile (/= "```") (dropWhile (`notElem` take 1 file) readme) `shouldBe` file
        withFiles $ do
            copyFile "tone.toml" "strike-1.toml"
            copyFile "soft.toml" "strike-2.toml"
            loadLines file >>= (`shouldBe` Right (Effect [toneValue, soft] 60 127 400 1 60 2 (Just 3) (Just "Strike")
                ["strike.toml", "strike-1.toml", "strike-2.toml"] ["strike-1.toml", "strike-2.toml"]))

    around_ withFiles settingsAndFiles

settingsAndFiles :: Spec
settingsAndFiles = do
    it "hold every setting" $ loadLines (fileOf (written full)) >>= (`shouldBe` Right full)

    it "have a default for each setting that can be left out" $
        forM_ [ ("title", full {effectTitle = Nothing}), ("velocity", full {effectVelocity = 127}), ("level", full {effectLevel = 1})
              , ("pitch_variation_cents", full {effectPitchVariationCents = 0}), ("level_variation_db", full {effectLevelVariationDb = 0})
              , ("limit", full {effectLimit = Nothing}) ] $ \(field, expected) ->
            loadLines (without field) >>= (`shouldBe` Right expected)

    it "name a required setting that is missing" $
        forM_ ["instruments", "key", "hold_ms"] $ \field -> refuses (without field) (field ++ ": is required")

    it "accept both ends of each range and refuse the next value outside, as render does" $ do
        let accepted effect = do
                loadLines (fileOf (written effect)) >>= (`shouldBe` Right effect)
                rendering effect >>= either (expectationFailure . show) (const (pure ()))
            refused field name problem effect = do
                refuses (fileOf (written effect)) (field ++ ": " ++ problem)
                rendering effect >>= either (`shouldBe` RenderError name) (const (expectationFailure ("render accepted " ++ field)))
            found value = " (found " ++ value ++ ")"
        forM_ [ ("level", "effectLevel", 1, \x -> full {effectLevel = x})
              , ("pitch_variation_cents", "effectPitchVariationCents", 1200, \x -> full {effectPitchVariationCents = x})
              , ("level_variation_db", "effectLevelVariationDb", 60, \x -> full {effectLevelVariationDb = x}) ] $ \(field, name, highest, change) -> do
            mapM_ (accepted . change) [0, highest]
            forM_ ([below 0, above highest] ++ notFinite) $ \x ->
                refused field name ("must be from 0 to " ++ show (round highest :: Int) ++ found (show x)) (change x)
        forM_ [ ("key", "effectKey", \x -> full {effectKey = x}), ("velocity", "effectVelocity", \x -> full {effectVelocity = x}) ] $ \(field, name, change) -> do
            mapM_ (accepted . change) [0, 127]
            forM_ [-1, 128] $ \x -> refused field name
                ((if field == "key" then "must be a note from C-2 to G8 or a whole number from 0 to 127" else "must be from 0 to 127") ++ found (show x)) (change x)
        mapM_ (\x -> accepted full {effectHoldMs = x}) [0, 5e-324, 1e300]
        forM_ (below 0 : notFinite) $ \x -> refused "hold_ms" "effectHoldMs" ("must be finite and not negative" ++ found (show x)) full {effectHoldMs = x}
        mapM_ (\x -> accepted full {effectLimit = Just x}) [1, maxBound]
        forM_ [0, -1, minBound] $ \x -> refused "limit" "effectLimit" ("must be at least 1" ++ found (show x)) full {effectLimit = Just x}

    it "take a limit that is too large to hold for the largest that can be" $
        forM_ [toInteger (maxBound :: Int) + 1, 2 ^ (64 :: Int), 2 ^ (64 :: Int) + 1, 10 ^ (30 :: Int)] $ \limit ->
            loadLines (with "limit" (show limit)) >>= (`shouldBe` Right full {effectLimit = Just maxBound})

    it "take a whole number for a decimal, and any name of a key" $ do
        forM_ [ ("hold_ms", full {effectHoldMs = 1}), ("level", full {effectLevel = 1}), ("pitch_variation_cents", full {effectPitchVariationCents = 1})
              , ("level_variation_db", full {effectLevelVariationDb = 1}) ] $ \(field, expected) -> loadLines (with field "1") >>= (`shouldBe` Right expected)
        forM_ [("'C-2'", 0), ("'C#3'", 61), ("'Db3'", 61), ("'G8'", 127)] $ \(name, key) ->
            loadLines (with "key" name) >>= (`shouldBe` Right full {effectKey = key})
        forM_ ["'H3'", "'G#8'", "'c3'", "''"] $ \name ->
            refuses (with "key" name) ("key: must be a note from C-2 to G8 or a whole number from 0 to 127 (found " ++ show (init (drop 1 name)) ++ ")")

    it "leave limits that depend on the sample rate to render" $ do
        effect <- loadLines (with "hold_ms" (decimal largest)) >>= loaded
        rendering effect >>= either (`shouldBe` RenderError "effectHoldMs") (const (expectationFailure "Rendered"))

    it "name a setting of the wrong type" $ do
        let others = [("'a'", "string"), ("true", "boolean"), ("[1]", "array"), ("{ a = 1 }", "table"), ("1.5", "float"), ("7", "integer")]
            wrong field wanted refused = forM_ [other | other <- others, snd other `elem` refused] $ \(value, kind) ->
                refuses (with field value) (field ++ ": must be " ++ wanted ++ " (found " ++ kind ++ ")")
        wrong "title" "a string" ["boolean", "array", "table", "float", "integer"]
        wrong "instruments" "a list of instrument files" ["string", "boolean", "table", "float", "integer"]
        wrong "key" "a note name or a whole number" ["boolean", "array", "table", "float"]
        forM_ ["velocity", "limit"] $ \field -> wrong field "a whole number" ["string", "boolean", "array", "table", "float"]
        forM_ ["hold_ms", "level", "pitch_variation_cents", "level_variation_db"] $ \field ->
            wrong field "a number" ["string", "boolean", "array", "table"]
        refuses (with "instruments" "['tone.toml', 1]") "instruments 2: must be a string (found integer)"

    it "name a setting that they do not know, and the line of broken TOML" $ do
        forM_ ["levle", "pan", "about", "instrument", "keys"] $ \field ->
            refuses ((field ++ " = 1") : smallest "['tone.toml']") (field ++ ": is not a known field")
        refuses (smallest "['tone.toml']" ++ ["[music]"]) "music: is not a known field"
        refuses (smallest "['tone.toml']" ++ ["level = = 1"]) "line 4: parse error: unexpected '='"
        refuses (smallest "['tone.toml']" ++ ["key = 61"]) "line 4: key is defined more than once"

    it "have a title by the rules of a track's title" $ do
        let titled text = Builder.writeFile "strike.toml" (Builder.stringUtf8 (unlines
                (("title = \"" ++ concatMap (printf "\\U%08X" . fromEnum) text ++ "\"") : smallest "['tone.toml']"))) >> loadEffect "strike.toml"
        forM_ [" two  spaces ", "?", "Größe — 壁 🎸 e\x0301 \x200d\x00a0", "a\\b\"c'"] $ \text ->
            titled text >>= loaded >>= (`shouldBe` Just text) . effectTitle
        forM_ ["", " ", "\x3000\x00a0"] $ \text -> titled text >>= message >>= (`shouldBe` "strike.toml: title: must not be empty or only spaces")
        forM_ (['\0' .. '\x1f'] ++ ['\x7f' .. '\x9f'] ++ ['\x2028', '\x2029']) $ \char ->
            titled ['a', char, 'b'] >>= message >>= (`shouldBe` "strike.toml: title: must not contain the character " ++ show char)

    describe "with their instruments" $ do
        it "need at least one" $ refuses (smallest "[]") "instruments: must not be empty"

        it "refuse a path that is listed twice, at its second place" $ do
            refuses (smallest "['tone.toml', 'soft.toml', 'tone.toml']") "instruments 3: is the same file as instruments 1"
            refuses (smallest "['tone.toml', 'tone.toml', 'tone.toml']") "instruments 2: is the same file as instruments 1"
            refuses (smallest "['tone.toml', 'soft.toml', 'soft.toml', 'tone.toml']") "instruments 3: is the same file as instruments 2"
            -- Before any of them is read.
            refuses (smallest "['none.toml', \"none.toml\"]") "instruments 2: is the same file as instruments 1"

        it "take one file under two spellings for two choices" $ do
            effect <- loadLines (smallest "['tone.toml', './tone.toml']") >>= loaded
            effectInstruments effect `shouldBe` [toneValue, toneValue]
            effectInstrumentFiles effect `shouldBe` ["tone.toml", "./tone.toml"]
            effectFiles effect `shouldBe` ["strike.toml", "tone.toml", "./tone.toml"]
            createFileLink "tone.toml" "link.toml"
            linked <- loadLines (smallest "['tone.toml', 'link.toml']") >>= loaded
            effectInstruments linked `shouldBe` [toneValue, toneValue]

        it "refuse a drum kit" $ do
            refuses (smallest "['kit.toml']") "instruments 1: kit.toml: is a drum kit, and an effect plays only instruments"
            refuses (smallest "['tone.toml', 'kit.toml']") "instruments 2: kit.toml: is a drum kit, and an effect plays only instruments"

        it "need a source in each at the key and velocity" $ do
            let ranged = ["[[sample]]", "key = 60", "takes = ['hit.wav']", "keys = [58, 61]", "velocity = [20, 90]"] ++ steady
                struck key velocity = ["key = " ++ show (key :: Int), "velocity = " ++ show (velocity :: Int), "hold_ms = 1", "instruments = ['tone.toml', 'ranged.toml']"]
                none key name velocity = "instruments 2: ranged.toml: has no source at key " ++ show (key :: Int) ++ " (" ++ name ++ ") and velocity " ++ show (velocity :: Int)
            put "ranged.toml" ranged
            forM_ [(58, 20), (58, 90), (61, 20), (61, 90)] $ \(key, velocity) -> loadLines (struck key velocity) >>= loaded
            forM_ [(57, "A2", 50), (62, "D3", 50), (0, "C-2", 50), (127, "G8", 50), (60, "C3", 19), (60, "C3", 91), (60, "C3", 0), (60, "C3", 127)] $ \(key, name, velocity) ->
                refuses (struck key velocity) (none key name velocity)
            -- The velocity that a file leaves out counts too.
            refuses (smallest "['ranged.toml']") "instruments 1: ranged.toml: has no source at key 60 (C3) and velocity 127"
            -- Any oscillator or noise is one, whatever the samples cover.
            forM_ [["[[oscillator]]", "waveform = 'sine'"], ["[[noise]]", "color = 'pink'"]] $ \source -> do
                put "ranged.toml" (source ++ ranged)
                loadLines (struck 0 0) >>= loaded

        it "give the whole message of an error in an instrument or a recording" $ do
            refuses (smallest "['tone.toml', 'hat.toml']") ("instruments 2: hat.toml: " ++ missing)
            put "hat.toml" ["[[oscillator]]", "waveform = 'sine'"]
            refuses (smallest "['tone.toml', 'hat.toml']") "instruments 2: hat.toml: envelope: is required"
            put "hat.toml" ("levle = 1" : tone)
            refuses (smallest "['tone.toml', 'hat.toml']") "instruments 2: hat.toml: levle: is not a known field"
            put "hat.toml" ["level = = 1"]
            refuses (smallest "['hat.toml']") "instruments 1: hat.toml: line 1: parse error: unexpected '='"
            put "hat.toml" (sampleLines ["hit.wav", "hat.wav"])
            refuses (smallest "['hat.toml']") ("instruments 1: hat.toml: sample 1: takes 2: ./hat.wav: " ++ missing)
            loadEffect "none.toml" >>= message >>= (`shouldBe` "none.toml: " ++ missing)
            put "two\nlines.toml" ["levle = 2"]
            refuses (smallest "[\"two\\nlines.toml\"]") "instruments 1: two\\nlines.toml: levle: is not a known field"

        it "are read only when the effect file is right" $
            refuses (smallest "['none.toml']" ++ ["level = 2"]) "level: must be from 0 to 1 (found 2.0)"

        it "are found from the effect file, and listed once each with their recordings" $ do
            mapM_ createDirectory ["sounds", "sounds/patches", "sounds/takes"]
            here <- getCurrentDirectory
            put "sounds/patches/hit.toml" (sampleLines ["../takes/a.wav", "../takes/a.wav", "../takes/b.wav"])
            put "sounds/patches/other.toml" (sampleLines ["../takes/b.wav"])
            put "sounds/near.toml" tone
            forM_ ["a", "b"] $ \name -> copyFile "hit.wav" ("sounds/takes/" ++ name ++ ".wav")
            let file = smallest ("['patches/other.toml', '" ++ here </> "tone.toml" ++ "', 'patches/hit.toml', 'near.toml']")
                instruments = ["sounds/patches/other.toml", here </> "tone.toml", "sounds/patches/hit.toml", "sounds/near.toml"]
            put "sounds/strike.toml" file
            effect <- loadEffect "sounds/strike.toml" >>= loaded
            effectInstrumentFiles effect `shouldBe` instruments
            effectFiles effect `shouldBe` "sounds/strike.toml" : instruments
                ++ ["sounds/patches/../takes/b.wav", "sounds/patches/../takes/a.wav"]
            length (effectInstruments effect) `shouldBe` 4
            whole <- loadEffect (here </> "sounds" </> "strike.toml") >>= loaded
            effectInstruments whole `shouldBe` effectInstruments effect
            effectFiles whole `shouldSatisfy` all (here `isPrefixOf`)

        it "must be ordinary files, and nothing else is opened" $ do
            callProcess "mkfifo" ["pipe"]
            createDirectory "folder"
            createFileLink "pipe" "link"
            let soon load = do
                    done <- newEmptyMVar
                    _ <- forkIO (load >>= putMVar done)
                    timeout 10000000 (takeMVar done) >>= maybe (fail "Still waiting") message
                refused path = do
                    soon (loadEffect path) >>= (`shouldBe` path ++ ": is not an ordinary file")
                    soon (loadLines (smallest ("['" ++ path ++ "']"))) >>= (`shouldBe` "strike.toml: instruments 1: " ++ path ++ ": is not an ordinary file")
            mapM_ refused ["pipe", "link", "/dev/zero", "/dev/null", "folder"]
            withBinaryFile "pipe" ReadWriteMode $ \_ -> refused "pipe"

    it "sound as the same effect built in Haskell" $ do
        let file = [ "title = 'Hit'", "instruments = ['hit.toml', 'tone.toml', 'soft.toml']", "key = 60", "velocity = 80", "hold_ms = 5", "level = 0.7"
                   , "pitch_variation_cents = 300", "level_variation_db = 6", "limit = 1" ]
            built = Effect [hit, toneValue, soft] 60 80 5 0.7 300 6 (Just 1) Nothing [] []
        effect <- loadLines file >>= loaded
        effect {effectTitle = Nothing, effectFiles = [], effectInstrumentFiles = []} `shouldBe` built
        output <- heard effect
        any (/= 0) output `shouldBe` True
        wanted <- heard built
        when (output /= wanted) $ expectationFailure "Not the same samples"
