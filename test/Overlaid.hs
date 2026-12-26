-- | Effects over a track, as the akous command renders them.
module Overlaid (spec) where

import Akous
import Control.Monad (forM_)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.Int (Int32)
import Data.List (isInfixOf)
import Data.Ratio ((%))
import Mono (near, noEffects, perform)
import Overlays
import Report (report)
import SampleFiles (le, pcm16, sampleLines, wav)
import Scores (at, endAt, midi, track)
import System.Directory
import System.Exit (ExitCode (..))
import Temporary (inTemporaryDirectory)
import Test.Hspec
import Tracks (akous, failsWith, loaded, musicAt, put, putBytes, tone, usage)

-- Work in a folder with a silent track of half a second, and effects a and b: 10 frames
-- of one level, which is twice as high for b.
withFiles :: IO a -> IO a
withFiles action = inTemporaryDirectory $ \directory -> withCurrentDirectory directory $ do
    putBytes "score.mid" (midi 480 [track [endAt 480]])
    put "tone.toml" tone
    put "track.toml" silent
    forM_ [("a", 2000), ("b", 4000)] $ \(name, level) -> do
        Bytes.writeFile (name ++ ".wav") (flat 10 level)
        put (name ++ "-hit.toml") (sampleLines [name ++ ".wav"])
        put (name ++ ".toml") (playing (name ++ "-hit.toml"))
    action

silent :: [String]
silent = ["score = 'score.mid'", "tail_seconds = 0", "[channels]", "1 = { instrument = 'tone.toml' }"]

-- An effect with one instrument, on key 60 for 20 ms.
playing :: FilePath -> [String]
playing patch = ["instruments = ['" ++ patch ++ "']", "key = 60", "hold_ms = 20"]

flat :: Int -> Integer -> Bytes.ByteString
flat frames level = wav pcm16 (Bytes.concat (replicate frames (le 2 level)))

-- A track of music with noise in it, whose notes go on to its end.
musical :: [String]
musical = ["score = 'notes.mid'", "tail_seconds = 0.2", "[channels]", "1 = { instrument = 'hiss.toml', group = 'wall' }"
    , "[groups.wall]", "drive = 0.4", "reverb = { amount = 0.4, decay_seconds = 0.5 }"]

-- An effect that has everything, with 200 ms of release.
strange :: [String]
strange = ["title = 'Strange'", "instruments = ['hiss.toml', 'a-hit.toml', 'long.toml']", "key = 60", "hold_ms = 133.3", "velocity = 90"
    , "level = 0.6", "pitch_variation_cents = 700", "level_variation_db = 9", "limit = 2"]

putMusical :: IO ()
putMusical = do
    putBytes "notes.mid" (midi 480 [track [at 0 [0x90, 45, 100], at 100 [0x90, 57, 80], at 200 [0x90, 64, 90], endAt 180]])
    put "hiss.toml" (["level = 0.2", "[[noise]]", "color = 'white'"] ++ tone)
    put "long.toml" ["level = 0.2", "[[oscillator]]", "waveform = 'saw'", "[envelope]", "attack_ms = 1", "decay_ms = 0", "sustain = 1", "release_ms = 200"]
    put "track.toml" musical
    put "strange.toml" strange

-- Render with these effects, and give the frames where the left side changes, with what it
-- changes to in 24 bits. What the command says comes with them. Both sides must be alike.
changes :: [String] -> IO ([(Int, Int32)], [String])
changes effects = do
    (code, output, problems) <- rendering effects
    (code, problems) `shouldBe` (ExitSuccess, "")
    sides <- frames . Bytes.drop 44 <$> Bytes.readFile "out.wav"
    [side | side@(left, right) <- sides, left /= right] `shouldBe` []
    let lefts = map fst sides
    pure ([(frame, new) | (frame, old, new) <- zip3 [0 ..] (0 : lefts) lefts, old /= new], drop 3 (lines output))
  where
    frames bytes | Bytes.null bytes = []
                 | otherwise = let (frame, rest) = Bytes.splitAt 6 bytes in (value (Bytes.take 3 frame), value (Bytes.drop 3 frame)) : frames rest
    value bytes = case map fromIntegral (Bytes.unpack bytes) of
        [low, middle, high] -> (low .|. shiftL middle 8 .|. shiftL (if high > 127 then high - 256 else high) 16)
        _ -> error "Not three bytes"

rendering :: [String] -> IO (ExitCode, String, String)
rendering effects = akous (arguments effects)

arguments :: [String] -> [String]
arguments effects = "render" : concatMap (\effect -> ["--effect", effect]) effects ++ ["track.toml", "out.wav"]

-- The frames where a or b starts and ends alone, and nothing else is heard.
starts :: [(Char, Int)] -> [(Int, Int32)]
starts = concatMap (\(name, frame) -> [(frame, levelOf [name]), (frame + 10, 0)])

-- What a and b sound at together, in 24 bits: at full level, in the centre, where both sides
-- have all of it.
levelOf :: [Char] -> Int32
levelOf names = 256 * sum [if name == 'a' then 2000 else 4000 | name <- names]

fails :: [String] -> String -> Expectation
fails effects = failsWith "." (arguments effects)

spec :: Spec
spec = do
    describe "a time" $ do
        it "is the exact number that is written, after the last @" $ do
            overlay "strike.toml@12.5" `shouldBe` Right (Overlay "strike.toml" 12.5)
            overlay "a@b@2/c@d.toml@007.0250" `shouldBe` Right (Overlay "a@b@2/c@d.toml" (281 % 40))
            overlay "@@0" `shouldBe` Right (Overlay "@" 0)
            overlay "x@0.0039062499999999999" `shouldBe` Right (Overlay "x" (39062499999999999 % 10000000000000000000))

        it "is any decimal number, zero or more, and nothing else" $ do
            forM_ ["-1", "-0", "-0.5", "+1", "abc", "1,5", "1e3", "0x10", "NaN", "Infinity", " 1", "1 ", "1.", ".5", ".", "1.5.2", "1.-5", "\x0661", "1\n"] $ \time ->
                (time, overlay ("x@" ++ time)) `shouldBe` (time, Left "the time must be a decimal number of seconds, zero or more, such as 1.5")
            forM_ ["", "x", "x@", "@", "@1"] $ \text ->
                (text, overlay text) `shouldBe` (text, Left "must be an effect file and a time, such as strike.toml@1.5")

        it "is rounded to the nearest frame at any rate, up from exactly half" $ do
            let frame rate time = either error (startFrame rate) (overlay ("x@" ++ time))
            [frame 48000 time | time <- ["0", "0.00001041666", "0.00001041667", "0.00390625", "0.0039062499999999999", "0.0039062500000000001"]]
                `shouldBe` [0, 0, 1, 188, 187, 188]
            [frame rate "0.5" | rate <- [1, 2, 3, 44100, 44101, 11025]] `shouldBe` [1, 1, 2, 22050, 22051, 5513]
            -- Beyond what a Double or a Word64 can count.
            frame 48000 "9007199254740993.00001" `shouldBe` 48000 * 9007199254740993
            frame 48000 ('1' : replicate 40 '0') `shouldBe` 48000 * 10 ^ (40 :: Int)

    around_ withFiles $ describe "akous render --effect" $ do
        it "starts an effect at exactly the nearest frame, at full level and in the centre" $ do
            -- 4800.4 and 4800.6 frames, and one that a Double would take for exactly half.
            forM_ [("0", 0), ("0.1", 4800), ("0.10000833", 4800), ("0.1000125", 4801), ("0.00390625", 188), ("0.0039062499999999999", 187)] $ \(time, frame) ->
                changes ["a.toml@" ++ time] >>= (`shouldBe` (starts [('a', frame)], []))

        it "plays several files, in any order on the command line" $ do
            changes ["b.toml@0.2", "a.toml@0.1", "b.toml@0.05"] >>= (`shouldBe` (starts [('b', 2400), ('a', 4800), ('b', 9600)], []))
            copyFile "a.toml" "at@home@2.toml"
            changes ["at@home@2.toml@0.1"] >>= (`shouldBe` (starts [('a', 4800)], []))

        it "renders what the library does with one effect for each path, each time the same" $ do
            putMusical
            put "strange.toml" strange
            let asked = ["strange.toml@0.3", "a.toml@0.1", "strange.toml@0", "strange.toml@0.02", "strange.toml@0.05", "a.toml@0.3", "strange.toml@0.4", "strange.toml@0.06", "strange.toml@0.07"]
            (music, end) <- loadTrack "track.toml" >>= loaded >>= musicAt 48000
            effects <- mapM (\path -> loadEffect path >>= loaded) ["strange.toml", "a.toml"]
            let starting (frame, effect) = Trigger frame effect (Placement 1 0)
            wanted <- render (RenderSettings 48000 64 16 1) music
                (Effects effects (map starting [(0, 1), (960, 1), (2400, 1), (2880, 1), (3360, 1), (4800, 2), (14400, 1), (14400, 2), (19200, 1)]) 1) [fromIntegral end]
                >>= either (fail . show) pure
            -- At most one in two of the first five plays the short recording.
            skippedEffects wanted `shouldSatisfy` (> 0)
            writeWav "wanted.wav" (renderedAudio wanted)
            bytes <- Bytes.readFile "wanted.wav"
            said <- report wanted
            lines said `shouldSatisfy` elem ("Effects skipped: " ++ show (skippedEffects wanted))
            forM_ [(), ()] $ \_ -> do
                rendering asked >>= (`shouldBe` (ExitSuccess, said, ""))
                same <- (== bytes) <$> Bytes.readFile "out.wav"
                same `shouldBe` True
                removeFile "out.wav"
            -- And without any, only the music.
            (_, _, _) <- rendering []
            quiet <- render (RenderSettings 48000 64 1 1) music noEffects [fromIntegral end] >>= either (fail . show) pure
            writeWav "wanted.wav" (renderedAudio quiet)
            without <- (==) <$> Bytes.readFile "wanted.wav" <*> Bytes.readFile "out.wav"
            without `shouldBe` True

        it "goes on with the limit and the takes of a file that is given again" $ do
            -- Each note sounds for 20 ms, by its envelope, and its takes follow each other.
            forM_ [("one", 2000), ("two", 4000), ("three", 6000)] $ \(name, level) -> Bytes.writeFile (name ++ ".wav") (flat 5000 level)
            put "turns.toml" (sampleLines ["one.wav", "two.wav", "three.wav"])
            put "limited.toml" ("limit = 2" : playing "turns.toml")
            let level = (* 256)
            changes ["limited.toml@0.1", "limited.toml@0.11", "limited.toml@0.115"] >>= (`shouldBe`
                ([(4800, level 2000), (5280, level 6000), (5760, level 4000), (6240, 0)], ["Effects skipped: 1"]))
            -- The first has ended by the third time, so nothing is said about skipping.
            changes ["limited.toml@0.1", "limited.toml@0.11", "limited.toml@0.12"] >>= (`shouldBe`
                ([(4800, level 2000), (5280, level 6000), (5760, level 10000), (6240, level 6000), (6720, 0)], []))

        it "takes a file under two spellings for two effects" $ do
            put "a.toml" ("limit = 1" : playing "a-hit.toml")
            changes ["a.toml@0.1", "./a.toml@0.1"] >>= (`shouldBe` ([(4800, levelOf "aa"), (4810, 0)], []))
            changes ["a.toml@0.1", "a.toml@0.1"] >>= (`shouldBe` (starts [('a', 4800)], ["Effects skipped: 1"]))

        it "has 16 voices, and starts those at one frame in the order in which they are given" $ do
            Bytes.writeFile "nothing.wav" (flat 5000 0)
            put "still-hit.toml" (sampleLines ["nothing.wav"])
            put "still.toml" (playing "still-hit.toml")
            let still count = replicate count "still.toml@0.1"
            changes (still 14 ++ ["a.toml@0.1", "b.toml@0.1"]) >>= (`shouldBe` ([(4800, levelOf "ab"), (4810, 0)], []))
            changes (still 15 ++ ["a.toml@0.1", "b.toml@0.1"]) >>= (`shouldBe` (starts [('a', 4800)], ["Effects skipped: 1"]))
            changes (still 15 ++ ["b.toml@0.1", "a.toml@0.1"]) >>= (`shouldBe` (starts [('b', 4800)], ["Effects skipped: 1"]))
            -- Whichever time is the earlier, if both are rounded to that frame.
            changes (still 15 ++ ["b.toml@0.100005", "a.toml@0.099995"]) >>= (`shouldBe` (starts [('b', 4800)], ["Effects skipped: 1"]))
            changes (still 15 ++ ["a.toml@0.100005", "b.toml@0.099995", "b.toml@0.1"]) >>= (`shouldBe` (starts [('a', 4800)], ["Effects skipped: 2"]))

        it "keeps the length of the track, and refuses a time that is not in it before it renders" $ do
            changes ["a.toml@0.49998"] >>= (`shouldBe` ([(23999, levelOf "a")], []))
            Bytes.length <$> Bytes.readFile "out.wav" >>= (`shouldBe` 44 + 6 * 24000)
            let late time = fails ["a.toml@0", "b.toml@" ++ time] ("akous: --effect b.toml@" ++ time
                    ++ ": starts at or after the end of the track, at 0.5 seconds, to the nearest frame")
                times = ["0.5", "0.499999", "0.49998958333333333334", "0.6", "100", "384307168202282325.4", '9' : replicate 2000 '0']
            mapM_ late times
            changes ["a.toml@0.49998958333333333333"] >>= (`shouldBe` ([(23999, levelOf "a")], []))
            -- Only render finds what is wrong with this one.
            put "track.toml" (silent ++ ["[music]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"])
            mapM_ late (take 2 times)
            fails ["a.toml@0"] "akous: cannot render the track with its effects: musicCompressor.compressorAttackMs"
            -- No time is in a track of no length.
            putBytes "score.mid" (midi 480 [track [endAt 0]])
            fails ["a.toml@0"] "akous: --effect a.toml@0: starts at or after the end of the track, at 0.0 seconds, to the nearest frame"

        it "refuses a time that is missing, negative or not a number, and other wrong arguments" $ do
            let number text = fails [text] ("akous: --effect " ++ text ++ ": the time must be a decimal number of seconds, zero or more, such as 1.5\n" ++ usage)
                both text = fails ["a.toml@0", text] ("akous: --effect " ++ text ++ ": must be an effect file and a time, such as strike.toml@1.5\n" ++ usage)
            mapM_ number ["a.toml@-1", "a.toml@-0.1", "a.toml@soon", "a.toml@1e-3", "at@home.toml"]
            mapM_ both ["a.toml", "a.toml@", "@0.1", ""]
            fails ["two\nlines"] ("akous: --effect two\\nlines: must be an effect file and a time, such as strike.toml@1.5\n" ++ usage)
            forM_ [ ["--effect"], ["--effect", "a.toml@0"], ["--effect", "a.toml@0", "track.toml"], ["--effect", "a.toml@0", "track.toml", "out.wav", "out.wav"]
                  , ["track.toml", "--effect", "a.toml@0", "out.wav"], ["track.toml", "out.wav", "--effect", "a.toml@0"], ["--effects", "a.toml@0", "track.toml", "out.wav"] ] $ \given ->
                failsWith "." ("render" : given) usage
            failsWith "." ["render", "--effect", "a.toml@0", "track.toml", "out"] ("akous: OUTPUT must end in .wav\n" ++ usage)

        it "refuses an effect that cannot be loaded or rendered, and leaves the output as it was" $ do
            Bytes.writeFile "out.wav" (Text.pack "old")
            fails ["none.toml@0"] "none.toml: cannot be read: does not exist (No such file or directory)"
            put "hat.toml" ["[[oscillator]]", "waveform = 'sine'"]
            put "strike.toml" ["instruments = ['tone.toml', 'hat.toml']", "key = 60", "hold_ms = 1"]
            fails ["a.toml@0", "strike.toml@0"] "strike.toml: instruments 2: hat.toml: envelope: is required"
            put "strike.toml" ["instruments = ['tone.toml']", "key = 60", "hold_ms = 1.7e308"]
            fails ["a.toml@0", "strike.toml@0"] "akous: cannot render the track with its effects: effectHoldMs"

        it "refuses to write over any file that an effect was loaded from, by any name" $ do
            createDirectory "sounds"
            copyFile "b.wav" "sounds/take.wav"
            put "sounds/hit.wav" (sampleLines ["take.wav"])
            put "sounds/strike.wav" (playing "hit.wav")
            createDirectoryLink "sounds" "shortcut"
            let refusing output = failsWith "." ["render", "--effect", "a.toml@0", "--effect", "sounds/strike.wav@0", "track.toml", output]
            forM_ ["strike.wav", "hit.wav", "take.wav"] $ \name -> do
                createFileLink ("sounds/" ++ name) "link.wav"
                createFileLink "link.wav" "twice.wav"
                forM_ ["sounds/" ++ name, "./sounds/../sounds/" ++ name, "shortcut/" ++ name, "link.wav", "twice.wav"] $ \output ->
                    refusing output "akous: OUTPUT is one of the files that an effect was loaded from"
                mapM_ removeFile ["link.wav", "twice.wav"]
            refusing "a.wav" "akous: OUTPUT is one of the files that an effect was loaded from"
            createDirectoryLink "sounds" "folder.wav"
            refusing "folder.wav" "akous: OUTPUT is a folder, or a link to one"
            -- One that this command does not load can be replaced.
            (code, _, problems) <- akous ["render", "--effect", "a.toml@0", "track.toml", "sounds/take.wav"]
            (code, problems) `shouldBe` (ExitSuccess, "")

    around_ withFiles $ it "add to a track only themselves" $ do
        putMusical
        put "strange.toml" (filter (not . isInfixOf "limit") strange)
        (music, end) <- loadTrack "track.toml" >>= loaded >>= musicAt 48000
        effects <- mapM (\path -> loadEffect path >>= loaded) ["strange.toml", "a.toml"]
        let config = RenderSettings 48000 64 16 1
            over = Effects effects [Trigger frame effect (Placement 1 0) | (frame, effect) <- [(0, 1), (961, 1), (9001, 2), (14003, 1)]] 1
        (with, skipped) <- perform config music over [fromIntegral end]
        (without, _) <- perform config music noEffects [fromIntegral end]
        (alone, _) <- perform config music {musicEvents = []} over [fromIntegral end]
        skipped `shouldBe` 0
        [any (/= 0) samples | samples <- [without, alone]] `shouldBe` [True, True]
        zipWith (-) with without `near` alone
