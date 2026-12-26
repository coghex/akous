module Tracks (spec, put, putBytes, steady, tone, toneValue, loaded, musicAt, refusal, failsWith, everything, akous, usage) where

import Akous
import Control.Concurrent (forkIO, newEmptyMVar, isEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (bracket_, displayException)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.Char (toUpper)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn, stripPrefix)
import Data.Ratio (denominator, (%))
import qualified Data.Set as Set
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64, Word8)
import InstrumentFiles (above, below, decimal, largest, notFinite)
import Mono (seat)
import Report (report)
import SampleFiles (le, pcm16, sampleLines, shared, wav)
import Scores (at, endAt, midi, tempo, track)
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeFileName, (</>))
import System.Info (os)
import System.IO (IOMode (ReadWriteMode), withBinaryFile)
import System.IO.Error (catchIOError)
import System.Process (callProcess, readProcess, readProcessWithExitCode)
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec hiding (after, before)

-- Writing files.

put :: FilePath -> [String] -> IO ()
put path = Text.writeFile path . Text.pack . concatMap encoded . unlines
  where
    -- Enough of UTF-8 for the names used here.
    encoded char | char < '\x80' = [char]
                 | otherwise = [toEnum (0xc0 + fromEnum char `div` 64), toEnum (0x80 + fromEnum char `mod` 64)]

putBytes :: FilePath -> [Word8] -> IO ()
putBytes path = Bytes.writeFile path . Bytes.pack

steady, tone :: [String]
steady = ["[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]
tone = ["[[oscillator]]", "waveform = 'sine'"] ++ steady

toneValue :: Instrument
toneValue = Instrument [Oscillator Sine 8 0 1 0] [] [] Nothing (Envelope 0 0 1 0) 0 1 0 Poly [] []

-- A tone at some level, so that instruments can be told apart.
levelled :: Double -> ([String], Instrument)
levelled level = (("level = " ++ decimal level) : tone, toneValue {instrumentLevel = level})

-- Half a second, with a note on channel 1 for half of it.
halfSecond :: [Word8]
halfSecond = midi 480 [track [at 0 [0x90, 69, 100], at 240 [0x80, 69, 0], endAt 240]]

-- A directory with a score and a tone, for tracks that need nothing more.
withFiles :: (FilePath -> IO a) -> IO a
withFiles action = inTemporaryDirectory $ \directory -> do
    putBytes (directory </> "score.mid") halfSecond
    put (directory </> "tone.toml") tone
    action directory

smallest :: [String]
smallest = ["score = 'score.mid'", "[channels]", "1 = { instrument = 'tone.toml' }"]

-- Loading tracks.

loadLines :: FilePath -> [String] -> IO (Either LoadError Track)
loadLines directory file = do
    put (directory </> "track.toml") file
    loadTrack (directory </> "track.toml")

loaded :: Either LoadError a -> IO a
loaded = either (fail . displayException) pure

musicAt :: Int -> Track -> IO (Music, Word64)
musicAt rate = either (fail . show) pure . trackMusic rate

musicOf :: [String] -> IO (Music, Word64)
musicOf file = withFiles $ \directory -> loadLines directory file >>= loaded >>= musicAt 48000

-- What a track is refused for, which must be the whole message on one line. It
-- starts with the path of the track.
refusal :: FilePath -> Either LoadError Track -> IO String
refusal path result = case result of
    Right _ -> fail "Loaded a track that is wrong"
    Left err -> do
        let message = displayException err
        loadErrorFile err `shouldBe` path
        lines message `shouldBe` [message]
        maybe (fail message) pure (stripPrefix (path ++ ": ") message)

refuses :: [String] -> String -> String -> Expectation
refuses file field problem = withFiles $ \directory -> do
    message <- loadLines directory file >>= refusal (directory </> "track.toml")
    message `shouldSatisfy` isPrefixOf (field ++ ": " ++ problem)

-- Every setting that a track can hold, with no two the same.
data Mix = Mix { tailOf :: Double, groupOf :: Group, busOf :: MusicBus }

full :: Mix
full = Mix 3.5 (Group (Just 0.3) (Just (Compressor (-24.5) 4.5 5.5 250.5)) (Just (Reverb 0.35 4.25)))
    (MusicBus (Just (Compressor (-18.5) 3.5 10.5 260.5)) (Just 0.25) (Just 5000.5) 1.5 0.75)

written :: Mix -> [String]
written (Mix end (Group drive compress reverb) bus) =
    [ "score = 'score.mid'", "tail_seconds = " ++ decimal end
    , "[channels]", "1 = { instrument = 'tone.toml', group = 'wall' }", "[groups.wall]" ]
    ++ ["drive = " ++ decimal x | Just x <- [drive]] ++ ["compress = " ++ compressor x | Just x <- [compress]]
    ++ ["reverb = { amount = " ++ decimal a ++ ", decay_seconds = " ++ decimal d ++ " }" | Just (Reverb a d) <- [reverb]]
    ++ ["[music]"] ++ ["compress = " ++ compressor x | Just x <- [musicCompressor bus]]
    ++ ["saturation = " ++ decimal x | Just x <- [musicSaturation bus]] ++ ["top_hz = " ++ decimal x | Just x <- [musicTopHz bus]]
    ++ ["level = " ++ decimal (musicLevel bus), "ceiling = " ++ decimal (musicCeiling bus)]
  where
    compressor (Compressor a b c d) = "{ threshold_db = " ++ decimal a ++ ", ratio = " ++ decimal b
        ++ ", attack_ms = " ++ decimal c ++ ", release_ms = " ++ decimal d ++ " }"

-- Each number in a file, its name to render if it has one, and a way to set it.
type Setting = (String, Maybe String, Double -> Mix)

closed :: [(Setting, Double, Double)]
closed =
    [ (("tail_seconds", Nothing, \x -> full {tailOf = x}), 0, 600)
    , (("groups.wall.drive", Just "groupDrive", \x -> grouped (\g -> g {groupDrive = Just x})), 0, 1)
    , (("groups.wall.compress.threshold_db", Just "groupCompressor.thresholdDb", \x -> squeezed (\c -> c {thresholdDb = x})), -100, 0)
    , (("groups.wall.compress.ratio", Just "groupCompressor.ratio", \x -> squeezed (\c -> c {ratio = x})), 1, largest)
    , (("groups.wall.reverb.amount", Just "reverbAmount", \x -> echoed (\r -> r {reverbAmount = x})), 0, 1)
    , (("groups.wall.reverb.decay_seconds", Just "reverbDecaySeconds", \x -> echoed (\r -> r {reverbDecaySeconds = x})), 0.1, 60)
    , (("music.compress.threshold_db", Just "musicCompressor.thresholdDb", \x -> bussed (\c -> c {thresholdDb = x})), -100, 0)
    , (("music.compress.ratio", Just "musicCompressor.ratio", \x -> bussed (\c -> c {ratio = x})), 1, largest)
    , (("music.saturation", Just "musicSaturation", \x -> bus' (\b -> b {musicSaturation = Just x})), 0, 1)
    , (("music.top_hz", Just "musicTopHz", \x -> bus' (\b -> b {musicTopHz = Just x})), 20, 20000)
    , (("music.level", Just "musicLevel", \x -> bus' (\b -> b {musicLevel = x})), 0, 4)
    , (("music.ceiling", Just "musicCeiling", \x -> bus' (\b -> b {musicCeiling = x})), 0, 1) ]

-- Any that is finite in frames, and not negative.
times :: [Setting]
times =
    [ ("groups.wall.compress.attack_ms", Just "groupCompressor.compressorAttackMs", \x -> squeezed (\c -> c {compressorAttackMs = x}))
    , ("groups.wall.compress.release_ms", Just "groupCompressor.compressorReleaseMs", \x -> squeezed (\c -> c {compressorReleaseMs = x}))
    , ("music.compress.attack_ms", Just "musicCompressor.compressorAttackMs", \x -> bussed (\c -> c {compressorAttackMs = x}))
    , ("music.compress.release_ms", Just "musicCompressor.compressorReleaseMs", \x -> bussed (\c -> c {compressorReleaseMs = x})) ]

grouped :: (Group -> Group) -> Mix
grouped change = full {groupOf = change (groupOf full)}

squeezed, bussed :: (Compressor -> Compressor) -> Mix
squeezed change = grouped (\g -> g {groupCompressor = change <$> groupCompressor g})
bussed change = bus' (\b -> b {musicCompressor = change <$> musicCompressor b})

echoed :: (Reverb -> Reverb) -> Mix
echoed change = grouped (\g -> g {groupReverb = change <$> groupReverb g})

bus' :: (MusicBus -> MusicBus) -> Mix
bus' change = full {busOf = change (busOf full)}

renderAt :: Int -> Music -> [Int] -> IO (Either RenderError Rendering)
renderAt rate music = render (RenderSettings rate 64 1 1) music (Effects [] [] 1)

expected :: Mix -> Music
expected (Mix _ group bus) = Music [seat toneValue (Just 1)] [group]
    [Event 0 1 (NoteOn 69 100), Event 12000 1 (NoteOff 69)] bus

accepted, refusedByBoth :: Setting -> Double -> Expectation
accepted (_, _, mix) x = do
    (music, end) <- musicOf (written (mix x))
    music `shouldBe` expected (mix x)
    end `shouldBe` 24000 + round (48000 * tailOf (mix x))
    renderAt 48000 music [1] >>= either (expectationFailure . show) (const (pure ()))
refusedByBoth (field, name, mix) x = do
    refuses (written (mix x)) field "must"
    forM_ name $ \rendered -> renderAt 48000 (expected (mix x)) [1] >>= \result -> case result of
        Left (RenderError problem) -> problem `shouldBe` rendered
        Right _ -> expectationFailure ("render accepted " ++ rendered ++ " = " ++ show x)

-- Replace every copy of some text.
replacing :: String -> String -> String -> String
replacing old new text
    | Just rest <- stripPrefix old text = new ++ replacing old new rest
    | c : rest <- text = c : replacing old new rest
    | otherwise = []

-- Everything in a directory: files with what they hold, links with where they lead.
data Entry = File Bytes.ByteString | Link FilePath | Directory deriving (Eq, Show)

everything :: FilePath -> IO [(FilePath, Entry)]
everything directory = fmap concat $ listDirectory directory >>= \names -> forM (sort names) $ \name -> do
    let path = directory </> name
    link <- pathIsSymbolicLink path
    folder <- doesDirectoryExist path
    if link then (\target -> [(path, Link target)]) <$> getSymbolicLinkTarget path
        else if folder then ((path, Directory) :) <$> everything path
        else (\bytes -> [(path, File bytes)]) <$> Bytes.readFile path

-- Whether an action leaves every file as it was. Says which changed, not how.
unchanged :: FilePath -> IO a -> IO a
unchanged directory action = do
    before <- everything directory
    result <- action
    after <- everything directory
    map fst after `shouldBe` map fst before
    [path | ((path, a), (_, b)) <- zip before after, a /= b] `shouldBe` []
    pure result

akous :: [String] -> IO (ExitCode, String, String)
akous = running "akous"

-- No command here has much to do, so one that takes long has gone wrong.
running :: FilePath -> [String] -> IO (ExitCode, String, String)
running program arguments = timeout 30000000 (readProcessWithExitCode program arguments "") >>= maybe (fail "Still running") pure

-- Fails with exactly this message, prints nothing else and leaves every file as it was.
failsWith :: FilePath -> [String] -> String -> Expectation
failsWith directory arguments message =
    unchanged directory (akous arguments) >>= (`shouldBe` (ExitFailure 1, "", message ++ "\n"))

tooManyLinks :: String
tooManyLinks = "invalid argument (Too many levels of symbolic links)"

-- Other paths to a folder, which links do not explain. macOS has two: one through
-- the volume that holds every user's files, and one by the folder's number. Linux
-- has none that a test can make, since a bind mount needs the superuser. The
-- nearest is a path through a link that the system makes for each process.
otherPaths :: FilePath -> IO [FilePath]
otherPaths directory = do
    whole <- canonicalizePath directory
    paths <- if os == "darwin"
        then (\number -> ["/System/Volumes/Data" ++ whole, "/.vol/" ++ filter (/= '\n') number]) <$> readProcess "stat" ["-f", "%d/%i", directory] ""
        else pure ["/proc/self/root" ++ whole]
    paths <$ (mapM doesDirectoryExist paths >>= (`shouldBe` map (const True) paths))

usage :: String
usage = "Usage: akous play [--silent] [FOLDER]\n\
    \       akous render [--effect FILE@SECONDS]... TRACK OUTPUT.wav\n\n\
    \play opens a player in the terminal, on the tracks in a folder, or in portfolio.\n\
    \With --silent it uses no sound card and makes no sound.\n\n\
    \render writes a track file to a 48 kHz, 24-bit stereo WAV file. No sound is played.\n\
    \Each --effect plays an effect file over the track, starting at a time in seconds."

spec :: Spec
spec = do
    describe "the track file" $ do
        it "plays the example of the design, without its kit, as the same music built in Haskell" $
            inTemporaryDirectory $ \directory -> do
                createDirectory (directory </> "samples")
                let audio n = [fromIntegral ((i * i * (7 + 2 * n) + 31 * i) `mod` 20011 - 10005) | i <- [0 .. 4000 :: Int]] :: [Integer]
                    takes = [(n, "samples/a-" ++ show n ++ ".wav") | n <- [1 .. 3]]
                    recorded n = Recording 48000 (Vector.fromList [fromInteger x / 32768 | x <- audio n])
                forM_ takes $ \(n, name) -> Bytes.writeFile (directory </> name) (wav pcm16 (Bytes.concat (map (le 2) (audio n))))
                put (directory </> "drone.toml")
                    [ "[[oscillator]]", "waveform = 'saw'", "footage = 16", "detune_cents = -4.0", "level = 0.5", "pan = -0.6"
                    , "[[noise]]", "color = 'pink'", "level = 0.08", "[filter]", "kind = 'ladder'", "cutoff_hz = 240", "resonance = 0.35"
                    , "[envelope]", "attack_ms = 40", "decay_ms = 0", "sustain = 1.0", "release_ms = 90" ]
                put (directory </> "chord.toml")
                    [ "[[sample]]", "key = 'A1'", "lanes = [-1.0, 0.2, 1.0]", "takes = " ++ show (map snd takes)
                    , "[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1.0", "release_ms = 400" ]
                put (directory </> "bass.toml") (["drive = 0.2", "[[oscillator]]", "waveform = 'square'", "footage = 16", "level = 0.8"] ++ steady)
                putBytes (directory </> "first-wall.mid") $ midi 480
                    [ track [at 0 (tempo 500000), at 0 [0x90, 45, 100], at 200 [0x91, 45, 110], at 100 [0x92, 33, 90], endAt 20]
                    , track [at 310 [0x80, 45, 0], at 0 [0x92, 36, 70], at 90 [0x81, 45, 0], at 40 [0x82, 33, 0], at 0 [0x82, 36, 0], endAt 0] ]
                (music, end) <- loadLines directory
                    [ "score = \"first-wall.mid\"", "", "[channels]", "1 = { instrument = \"drone.toml\", group = \"wall\" }"
                    , "2 = { instrument = \"chord.toml\", group = \"wall\" }", "3 = { instrument = \"bass.toml\" }", "", "[groups.wall]", "drive = 0.3"
                    , "compress = { threshold_db = -24, ratio = 4, attack_ms = 5, release_ms = 250 }"
                    , "reverb = { amount = 0.35, decay_seconds = 4.5 }" ] >>= loaded >>= musicAt 48000
                let drone = Instrument [Oscillator Saw 16 (-4) 0.5 (-0.6)] [Noise Pink 0.08] []
                        (Just (LadderFilter 240 0.35 (Envelope 0 0 1 0) 0 0)) (Envelope 40 0 1 90) 0 1 0 Poly [] []
                    chord = Instrument [] [] [Sample 45 False (45, 45) (0, 127) 1 [-1, 0.2, 1] Nothing (map (recorded . fst) takes)] Nothing (Envelope 0 0 1 400) 0 1 0 Poly [] []
                    bass = Instrument [Oscillator Square 16 0 0.8 0] [] [] Nothing (Envelope 0 0 1 0) 0.2 1 0 Poly [] []
                    wanted = Music [seat drone (Just 1), seat chord (Just 1), seat bass Nothing]
                        [Group (Just 0.3) (Just (Compressor (-24) 4 5 250)) (Just (Reverb 0.35 4.5))]
                        [ Event 0 1 (NoteOn 45 100), Event 10000 2 (NoteOn 45 110), Event 15000 3 (NoteOn 33 90), Event 15500 1 (NoteOff 45)
                        , Event 15500 3 (NoteOn 36 70), Event 20000 2 (NoteOff 45), Event 22000 3 (NoteOff 33), Event 22000 3 (NoteOff 36) ]
                        defaultMusicBus
                (music == wanted, end) `shouldBe` (True, 22000 + 480000)
                [heard, built] <- forM [music, wanted] $ \each ->
                    renderAt 48000 each [60000] >>= either (fail . show) (audioSamples . renderedAudio)
                any (/= 0) heard `shouldBe` True
                (heard == built) `shouldBe` True

        it "holds every setting" $ do
            (music, end) <- musicOf (written full)
            music `shouldBe` expected full
            end `shouldBe` 24000 + 168000

        it "has a default for each setting that can be left out" $ do
            let bare = (expected full) {musicChannels = [seat toneValue Nothing], musicGroups = [], musicBus = defaultMusicBus}
                grouped' fields = take 2 smallest ++ ["1 = { instrument = 'tone.toml', group = 'wall' }", "[groups.wall]"] ++ fields
                nothing = Group Nothing Nothing Nothing
            musicOf smallest >>= (`shouldBe` (bare, 24000 + 480000))
            musicOf (smallest ++ ["[groups]", "[music]"]) >>= (`shouldBe` (bare, 24000 + 480000))
            forM_ [ ([], nothing), (["drive = 0.5"], nothing {groupDrive = Just 0.5})
                  , (["compress = { threshold_db = -9, ratio = 2, attack_ms = 3, release_ms = 4 }"], nothing {groupCompressor = Just (Compressor (-9) 2 3 4)})
                  , (["reverb = { amount = 1, decay_seconds = 2 }"], nothing {groupReverb = Just (Reverb 1 2)}) ] $ \(fields, group) -> do
                (music, _) <- musicOf (grouped' fields)
                music `shouldBe` bare {musicChannels = [seat toneValue (Just 1)], musicGroups = [group]}

        it "changes only its own setting of the music with each field" $
            forM_ [ ("compress = { threshold_db = -9, ratio = 2, attack_ms = 3, release_ms = 4 }", defaultMusicBus {musicCompressor = Just (Compressor (-9) 2 3 4)})
                  , ("saturation = 0.5", defaultMusicBus {musicSaturation = Just 0.5}), ("top_hz = 300", defaultMusicBus {musicTopHz = Just 300})
                  , ("level = 2", defaultMusicBus {musicLevel = 2}), ("ceiling = 0.9", defaultMusicBus {musicCeiling = 0.9}) ] $ \(field, bus) -> do
                (music, _) <- musicOf (smallest ++ ["[music]", field])
                musicBus music `shouldBe` bus

        it "accepts both ends of each range and refuses the next value outside, as render does" $
            forM_ closed $ \(setting, low, high) -> do
                mapM_ (accepted setting) [low, high]
                mapM_ (refusedByBoth setting) ([below low] ++ [above high | high /= largest] ++ notFinite)

        it "accepts any time of a compressor that is finite and not negative, as render does" $
            forM_ times $ \setting -> do
                mapM_ (accepted setting) [0, 5e-324, 3e306]
                mapM_ (refusedByBoth setting) ([below 0, -1] ++ notFinite)

        it "leaves limits that depend on the sample rate to render" $ do
            let long = (squeezed (\c -> c {compressorAttackMs = largest})) {busOf = defaultMusicBus {musicTopHz = Just 100}}
                high = bus' (\b -> b {musicTopHz = Just 20000})
            forM_ [(long, 1000, 1001, "groupCompressor.compressorAttackMs"), (high, 40001, 40000, "musicTopHz (Nyquist)")] $ \(mix, good, bad, field) ->
                withFiles $ \directory -> do
                    found <- loadLines directory (written mix) >>= loaded
                    forM_ [(good, Nothing), (bad, Just (RenderError field))] $ \(rate, problem) -> do
                        (music, _) <- musicAt rate found
                        renderAt rate music [1] >>= (`shouldBe` problem) . either Just (const Nothing)

        it "names a field of the wrong type" $ do
            let marker = 0.015625
            forM_ ([s | (s, _, _) <- closed] ++ times) $ \(field, _, mix) -> do
                -- A value outside a range is still found by its type first.
                let file value = map (replacing (show marker) value) (written (mix marker))
                file (show marker) `shouldNotBe` file "'1'"
                refuses (file "'1'") field "must be a number (found string)"
                refuses (file "[1]") field "must be a number (found array)"
            let channel text = take 2 smallest ++ [text]
            refuses ("score = 1" : drop 1 smallest) "score" "must be a string (found integer)"
            refuses ["score = 'score.mid'", "channels = 1"] "channels" "must be a table (found integer)"
            refuses ["score = 'score.mid'", "channels = ['tone.toml']"] "channels" "must be a table (found array)"
            refuses (channel "1 = 'tone.toml'") "channels.1" "must be a table (found string)"
            refuses (channel "16 = { instrument = ['tone.toml'] }") "channels.16.instrument" "must be a string (found array)"
            refuses (channel "1 = { instrument = 'tone.toml', group = 1 }" ++ ["[groups.wall]"]) "channels.1.group" "must be a string (found integer)"
            refuses ("groups = 1" : smallest) "groups" "must be a table (found integer)"
            refuses (smallest ++ ["[[groups]]", "drive = 1"]) "groups" "must be a table (found array)"
            refuses (smallest ++ ["[groups]", "wall = 0.3"]) "groups.wall" "must be a table (found float)"
            refuses (smallest ++ ["[groups.wall]", "compress = 4"]) "groups.wall.compress" "must be a table (found integer)"
            refuses (smallest ++ ["[groups.wall]", "reverb = true"]) "groups.wall.reverb" "must be a table (found boolean)"
            refuses ("music = 1" : smallest) "music" "must be a table (found integer)"
            refuses (smallest ++ ["[music]", "compress = 4"]) "music.compress" "must be a table (found integer)"

        it "names a required field that is missing" $ do
            refuses (drop 1 smallest) "score" "is required"
            refuses (take 1 smallest) "channels" "is required"
            refuses (take 2 smallest) "channels" "must list at least one channel"
            refuses (take 2 smallest ++ ["7 = { group = 'wall' }", "[groups.wall]"]) "channels.7.instrument" "is required"
            let without name fields = "{ " ++ drop 2 (concat [", " ++ field ++ " = " ++ value | (field, value) <- fields, field /= name]) ++ " }"
                compress = [("threshold_db", "-9"), ("ratio", "2"), ("attack_ms", "3"), ("release_ms", "4")]
                reverb = [("amount", "0.5"), ("decay_seconds", "2")]
            forM_ (map fst compress) $ \name -> do
                refuses (smallest ++ ["[groups.wall]", "compress = " ++ without name compress]) ("groups.wall.compress." ++ name) "is required"
                refuses (smallest ++ ["[music]", "compress = " ++ without name compress]) ("music.compress." ++ name) "is required"
            forM_ (map fst reverb) $ \name ->
                refuses (smallest ++ ["[groups.wall]", "reverb = " ++ without name reverb]) ("groups.wall.reverb." ++ name) "is required"

        it "names a field it does not know, at each level of the file" $ do
            let unknown = "is not a known field"
                compress = "compress = { threshold_db = -9, ratio = 2, attack_ms = 3, release_ms = 4, knee = 1 }"
            refuses ("tail = 1" : smallest) "tail" unknown
            refuses (smallest ++ ["[music]", "drive = 1"]) "music.drive" unknown
            refuses (smallest ++ ["[music]", compress]) "music.compress.knee" unknown
            refuses (smallest ++ ["[groups.wall]", "level = 1"]) "groups.wall.level" unknown
            refuses (smallest ++ ["[groups.wall]", compress]) "groups.wall.compress.knee" unknown
            refuses (smallest ++ ["[groups.wall]", "reverb = { amount = 1, decay_seconds = 1, size = 1 }"]) "groups.wall.reverb.size" unknown
            refuses (smallest ++ ["[groups.'two words']", "level = 1"]) "groups.\"two words\".level" unknown
            refuses (take 2 smallest ++ ["1 = { instrument = 'tone.toml', pan = 0 }"]) "channels.1.pan" unknown
            forM_ ["0", "17", "01", "001", "1_0", "0x1", "drums", "-1"] $ \name ->
                refuses (smallest ++ [name ++ " = { instrument = 'tone.toml' }"]) ("channels." ++ name) unknown
            refuses (smallest ++ ["' 1' = { instrument = 'tone.toml' }"]) "channels.\" 1\"" unknown

        it "gives the line of broken TOML" $ withFiles $ \directory -> do
            let message file = loadLines directory file >>= refusal (directory </> "track.toml")
            message (smallest ++ ["2 = = 1"]) >>= (`shouldBe` "line 4: parse error: unexpected '='")
            message (smallest ++ ["1 = { instrument = 'tone.toml' }"]) >>= (`shouldBe` "line 4: 1 is defined more than once")

    describe "the channels of a track" $ do
        it "are joined to instruments by number, in any order and with gaps" $ withFiles $ \directory -> do
            let numbers = [16, 2, 10, 5, 1]
                patches = [(n, levelled (fromIntegral n / 32)) | n <- numbers]
                name n = "level" ++ show n ++ ".toml"
                -- The highest first, so that no order but the number's is right.
                notes = [[0x90 + fromIntegral n - 1, 40 + fromIntegral n, 100] | n <- numbers]
            forM_ patches $ \(n, (file, _)) -> put (directory </> name n) file
            putBytes (directory </> "score.mid") (midi 480 [track (map (at 48) notes ++ [endAt 0])])
            (music, _) <- loadLines directory (take 2 smallest ++ [show n ++ " = { instrument = '" ++ name n ++ "' }" | n <- numbers])
                >>= loaded >>= musicAt 48000
            [ (eventFrame event, key, channelInstrument (musicChannels music !! (eventChannel event - 1)))
                | event@(Event _ _ (NoteOn key _)) <- musicEvents music ]
                `shouldBe` [(2400 * i, 40 + n, patch) | (i, (n, (_, patch))) <- zip [1 ..] patches]
            length (musicEvents music) `shouldBe` 5
            map channelInstrument (musicChannels music) `shouldBe` [snd patch | n <- [1, 2, 5, 10, 16], Just patch <- [lookup n patches]]
            map channelGroup (musicChannels music) `shouldBe` replicate 5 Nothing

        it "can be any of the sixteen" $ forM_ [1 .. 16 :: Int] $ \n -> withFiles $ \directory -> do
            putBytes (directory </> "score.mid") (midi 480 [track [at 0 [0x90 + fromIntegral n - 1, 60, 1], endAt 0]])
            (music, _) <- loadLines directory (take 2 smallest ++ [show n ++ " = { instrument = 'tone.toml' }"]) >>= loaded >>= musicAt 48000
            musicEvents music `shouldBe` [Event 0 1 (NoteOn 60 1)]

        it "join groups by name, whatever their order, and leave a group unused" $ do
            (music, _) <- musicOf $ take 2 smallest ++
                [ "1 = { instrument = 'tone.toml', group = 'wall' }", "3 = { instrument = 'tone.toml', group = 'air' }"
                , "4 = { instrument = 'tone.toml' }", "5 = { instrument = 'tone.toml', group = 'two words' }"
                , "6 = { instrument = 'tone.toml', group = 'wall' }"
                , "[groups.wall]", "drive = 0.1", "[groups.spare]", "drive = 0.2", "[groups.air]", "drive = 0.3", "[groups.'two words']", "drive = 0.4" ]
            [(groupDrive . (musicGroups music !!) . subtract 1) =<< channelGroup channel | channel <- musicChannels music]
                `shouldBe` [Just 0.1, Just 0.3, Nothing, Just 0.4, Just 0.1]
            length (musicGroups music) `shouldBe` 4
            renderAt 48000 music [1] >>= either (expectationFailure . show) (const (pure ()))

        it "cannot join a group that is not in the file" $ do
            let joined name groups = take 2 smallest ++ ["1 = { instrument = 'tone.toml', group = '" ++ name ++ "' }"] ++ groups
                problem name = "must be the name of a group in this file (found " ++ show name ++ ")"
            refuses (joined "wall" []) "channels.1.group" (problem "wall")
            forM_ ["Wall", "wal", "", "1"] $ \name -> refuses (joined name ["[groups.wall]"]) "channels.1.group" (problem name)

        it "must hold every note of the score, but not every controller change" $ withFiles $ \directory -> do
            let load events = do
                    putBytes (directory </> "score.mid") (midi 480 [track (events ++ [endAt 48])])
                    loadLines directory (smallest ++ ["7 = { instrument = 'tone.toml' }"])
                missing n = "channels: must list channel " ++ show (n :: Int) ++ ", because the score has notes on it"
            load [at 0 [0x90, 60, 1], at 0 [0x92, 60, 1]] >>= refusal (directory </> "track.toml") >>= (`shouldBe` missing 3)
            -- The last of many notes counts, and the lowest channel is named.
            load (replicate 500 (at 1 [0x90, 60, 1]) ++ [at 0 [0x9f, 60, 1], at 0 [0x91, 60, 1]])
                >>= refusal (directory </> "track.toml") >>= (`shouldBe` missing 2)
            (music, end) <- load [at 0 [0xb2, 74, 5], at 48 [0xb0, 74, 6], at 0 [0xb6, 7, 8], at 0 [0xbf, 1, 2], at 0 [0x96, 60, 1], at 0 [0x81, 60, 0]]
                >>= loaded >>= musicAt 48000
            (musicEvents music, end) `shouldBe`
                ([Event 2400 1 (ControlChange 74 6), Event 2400 2 (ControlChange 7 8), Event 2400 2 (NoteOn 60 1)], 4800 + 480000)
            renderAt 48000 music [1] >>= either (expectationFailure . show) (const (pure ()))

        it "share the recordings of one instrument path, and only of one written the same way" $ withFiles $ \directory -> do
            Bytes.writeFile (directory </> "a.wav") (wav pcm16 (Bytes.replicate 200 1))
            put (directory </> "chord.toml") (sampleLines ["a.wav"])
            createFileLink "chord.toml" (directory </> "link.toml")
            let names = ["chord.toml", "./chord.toml", "chord.toml", "link.toml", "./chord.toml", directory </> "chord.toml"]
            (music, _) <- loadLines directory (take 2 smallest ++ [show n ++ " = { instrument = '" ++ name ++ "' }" | (n, name) <- zip [1 :: Int ..] names])
                >>= loaded >>= musicAt 48000
            let recordings = concatMap (concatMap sampleTakes . instrumentSamples . channelInstrument) (musicChannels music)
            length recordings `shouldBe` 6
            [[shared a b | b <- recordings] | a <- recordings] `shouldBe` [[a == b | b <- names] | a <- names]

        it "play one note at a time where their instrument is mono, each by itself" $ withFiles $ \directory -> do
            -- Two notes that overlap on the first channel, and one on the second.
            putBytes (directory </> "score.mid") (midi 480 [track
                [at 0 [0x90, 45, 100], at 0 [0x91, 57, 100], at 240 [0x90, 52, 100], at 240 [0x80, 45, 0], at 0 [0x80, 52, 0], at 0 [0x81, 57, 0], endAt 0]])
            let load = loadLines directory (take 2 smallest ++ ["1 = { instrument = 'bass.toml' }", "2 = { instrument = 'bass.toml' }"]) >>= loaded >>= musicAt 48000
                playing music = renderAt 48000 music [24000] >>= either (fail . show) (audioSamples . renderedAudio)
                built mode = [seat toneValue {instrumentMode = mode} Nothing | _ <- [1, 2 :: Int]]
            put (directory </> "bass.toml") ("mode = 'mono'" : tone)
            (mono, _) <- load
            put (directory </> "bass.toml") tone
            (poly, _) <- load
            map musicChannels [mono, poly] `shouldBe` [built Mono, built Poly]
            [one, two, both] <- mapM playing [mono, poly, mono {musicEvents = [event {eventChannel = 1} | event <- musicEvents mono]}]
            -- The first note is cut, and only by the second on its own channel.
            let early = 2 * 12000
            (take early one == take early two, one == two, take early one == take early both) `shouldBe` (True, False, False)

        it "find the recordings beside each link to one instrument" $ withFiles $ \directory -> do
            forM_ [("one", 1), ("two", 2)] $ \(name, value) -> do
                createDirectory (directory </> name)
                Bytes.writeFile (directory </> name </> "a.wav") (wav pcm16 (le 2 value))
                createFileLink "../chord.toml" (directory </> name </> "chord.toml")
            put (directory </> "chord.toml") (sampleLines ["a.wav"])
            found <- loadLines directory (take 2 smallest ++ ["1 = { instrument = 'one/chord.toml' }", "2 = { instrument = 'two/chord.toml' }"]) >>= loaded
            (music, _) <- musicAt 48000 found
            [map recordingAudio (concatMap sampleTakes (instrumentSamples (channelInstrument channel))) | channel <- musicChannels music]
                `shouldBe` [[Vector.fromList [1 / 32768]], [Vector.fromList [2 / 32768]]]
            trackFiles found `shouldBe` map (directory </>)
                ["track.toml", "score.mid", "one/chord.toml", "two/chord.toml", "one/a.wav", "two/a.wav"]

    describe "the files of a track" $ do
        it "are found from the track, and listed once each" $ inTemporaryDirectory $ \directory -> do
            forM_ ["tracks", "patches/samples"] $ createDirectoryIfMissing True . (directory </>)
            putBytes (directory </> "score.mid") halfSecond
            forM_ ["a.wav", "samples/b.wav"] $ \name -> Bytes.writeFile (directory </> "patches" </> name) (wav pcm16 (le 2 5))
            put (directory </> "patches" </> "chord.toml") (["[[sample]]", "key = 1", "takes = ['samples/b.wav', 'a.wav']"] ++ sampleLines ["a.wav"])
            put (directory </> "patches" </> "tone.toml") tone
            put (directory </> "tracks" </> "track.toml") $ "score = '../score.mid'" : "[channels]" :
                [show n ++ " = { instrument = '" ++ name ++ "' }" | (n, name) <- zip [1 :: Int ..]
                    ["../patches/chord.toml", "../patches/tone.toml", "../patches/chord.toml", directory </> "patches/tone.toml"]]
            forM_ [(directory, "tracks/track.toml", "tracks/../"), (directory </> "tracks", "track.toml", "../"), (directory </> "patches", "../tracks/track.toml", "../tracks/../")] $
                \(from, path, up) -> withCurrentDirectory from $ do
                    found <- loadTrack path >>= loaded
                    sort (trackFiles found) `shouldBe` sort
                        ([path, directory </> "patches/tone.toml"] ++ map (up ++) ["score.mid", "patches/chord.toml", "patches/tone.toml", "patches/samples/b.wav", "patches/a.wav"])
                    mapM doesFileExist (trackFiles found) >>= (`shouldBe` replicate 7 True)
                    trackInstruments found `shouldBe` [up ++ "patches/chord.toml", up ++ "patches/tone.toml", directory </> "patches/tone.toml"]

        it "have the instruments of the channels in their order, whatever that of the file" $ withFiles $ \directory -> do
            forM_ ["a", "b", "c"] $ \name -> put (directory </> name ++ ".toml") tone
            put (directory </> "kit.toml") ["[keys]", "C1 = { instrument = 'b.toml' }", "D1 = { instrument = 'tone.toml' }"]
            let named channels = do
                    put (directory </> "named.toml") ("score = 'score.mid'" : "[channels]" : [show n ++ " = { instrument = '" ++ name ++ ".toml' }" | (n, name) <- channels])
                    found <- loadTrack (directory </> "named.toml") >>= loaded
                    trackInstruments found `shouldBe` nub [directory </> name ++ ".toml" | (_, name) <- sortOn fst channels]
                    filter (`notElem` trackFiles found) (trackInstruments found) `shouldBe` []
            -- One path on two channels, and a kit without what it names.
            named [(10 :: Int, "kit"), (2, "c"), (16, "a"), (1, "c"), (3, "tone")]
            named [(1, "tone")]
            named [(n, name) | (n, name) <- zip [16, 15 .. 1] (cycle ["a", "kit", "c", "tone", "a"])]

        it "report an error in the track, the score, an instrument or a recording in one whole line" $ withFiles $ \directory ->
            withCurrentDirectory directory $ do
                let message = loadTrack "wall.toml" >>= either (pure . displayException) (const (fail "Loaded"))
                    wall = ["score = 'score.mid'", "[channels]", "1 = { instrument = 'tone.toml' }", "3 = { instrument = 'bass.toml' }"]
                    gives file problem = put "wall.toml" file >> message >>= (`shouldBe` problem)
                    missing = "cannot be read: does not exist (No such file or directory)"
                message >>= (`shouldBe` "wall.toml: " ++ missing)
                gives (wall ++ ["[music]", "level = 5"]) "wall.toml: music.level: must be from 0 to 4 (found 5.0)"
                gives (wall ++ ["[groups.wall]", "reverb = { amount = 1, decay_seconds = 0 }"])
                    "wall.toml: groups.wall.reverb.decay_seconds: must be from 0.1 to 60 (found 0.0)"
                gives (wall ++ ["[music]", "compress = { threshold_db = 0, ratio = 0.5, attack_ms = 0, release_ms = 0 }"])
                    "wall.toml: music.compress.ratio: must be finite and at least 1 (found 0.5)"
                gives wall ("wall.toml: channels.3.instrument: bass.toml: " ++ missing)
                put "bass.toml" (["[[oscillator]]", "waveform = 'saw'", "[[oscillator]]"] ++ steady)
                gives wall "wall.toml: channels.3.instrument: bass.toml: oscillator 2: waveform: is required"
                put "bass.toml" ["level = = 1"]
                gives wall "wall.toml: channels.3.instrument: bass.toml: line 1: parse error: unexpected '='"
                put "bass.toml" (sampleLines ["kick.wav"])
                gives wall ("wall.toml: channels.3.instrument: bass.toml: sample 1: takes 1: ./kick.wav: " ++ missing)
                Bytes.writeFile "kick.wav" (Text.pack "RIFF")
                gives wall "wall.toml: channels.3.instrument: bass.toml: sample 1: takes 1: ./kick.wav: is not a WAV file"
                putBytes "score.mid" (midi 480 [track [endAt 0], track [at 0 [5], endAt 0]])
                gives wall "wall.toml: score: score.mid: track 2: byte 35: a data byte where a status byte is needed"
                gives ("score = 'none.mid'" : drop 1 wall) ("wall.toml: score: none.mid: " ++ missing)

        it "keep an error to one line when a name has a line break in it" $ withFiles $ \directory -> do
            let shown = directory </> "two\\nlines"
                named score patch = ["score = " ++ show score, "[channels]", "1 = { instrument = " ++ show patch ++ " }"]
                message file = loadLines directory file >>= refusal (directory </> "track.toml")
                bad = "two\nlines"
            message (named bad "tone.toml") >>= (`shouldSatisfy` isPrefixOf ("score: " ++ shown ++ ": cannot be read"))
            message (named "score.mid" bad) >>= (`shouldSatisfy` isPrefixOf ("channels.1.instrument: " ++ shown ++ ": cannot be read"))
            put (directory </> bad) (sampleLines [bad ++ ".wav"])
            message (named "score.mid" bad) >>= (`shouldSatisfy` isPrefixOf ("channels.1.instrument: " ++ shown ++ ": sample 1: takes 1: " ++ shown ++ ".wav: cannot be read"))
            put (directory </> bad ++ ".toml") []
            loadTrack (directory </> bad ++ ".toml") >>= either ((`shouldBe` shown ++ ".toml: score: is required") . displayException) (const (fail "Loaded"))

        it "are read only when the track file is right" $
            refuses ("score = 'none.mid'" : drop 1 smallest ++ ["[music]", "level = 5"]) "music.level" "must be from 0 to 4"

        it "must be ordinary, and nothing else is opened" $ withFiles $ \directory -> do
            let pipe = directory </> "pipe"
                wall score patch = put (directory </> "track.toml") ["score = '" ++ score ++ "'", "[channels]", "1 = { instrument = '" ++ patch ++ "' }"]
                problem = "is not an ordinary file"
                named path = path ++ ": " ++ problem
                -- In a thread of its own, so that a wait inside a system call still
                -- ends the test.
                message :: IO (Either LoadError a) -> IO String
                message load = do
                    done <- newEmptyMVar
                    _ <- forkIO (load >>= putMVar done . either displayException (const "loaded"))
                    timeout 10000000 (takeMVar done) >>= maybe (fail "Still waiting") pure
                refused path = do
                    message (loadTrack path) >>= (`shouldBe` named path)
                    message (loadInstrument path) >>= (`shouldBe` named path)
                    message (loadScore path) >>= (`shouldBe` named path)
                    wall path "tone.toml"
                    message (loadTrack (directory </> "track.toml")) >>= (`shouldBe` (directory </> "track.toml: score: ") ++ named path)
                    wall "score.mid" path
                    message (loadTrack (directory </> "track.toml")) >>= (`shouldBe` (directory </> "track.toml: channels.1.instrument: ") ++ named path)
                    failsWith' ["render", path, directory </> "out.wav"] (named path)
                failsWith' arguments wanted = akous arguments >>= (`shouldBe` (ExitFailure 1, "", wanted ++ "\n"))
            callProcess "mkfifo" [pipe]
            createFileLink "pipe" (directory </> "link")
            mapM_ refused [pipe, directory </> "link", "/dev/zero", "/dev/null", directory]
            -- And with a writer that never writes, so that a reader would wait.
            withBinaryFile pipe ReadWriteMode $ \_ -> refused pipe

    describe "the length of a track" $ do
        it "is the score's and the tail's, to the nearest frame" $ withFiles $ \directory -> do
            let tails = ["0", "0.0", "1.23456", "0.1", "599.995", "600", "600.0"]
                    ++ [show n ++ "e-3" | n <- [1 :: Int, 8 .. 2000]] ++ [show n ++ "e-7" | n <- [1 :: Int, 9973 .. 9999999]]
            forM_ tails $ \text -> do
                found <- loadLines directory (("tail_seconds = " ++ text) : smallest) >>= loaded
                forM_ [44100, 48000, 96000] $ \rate -> do
                    (_, end) <- musicAt rate found
                    let exact = toRational (read text :: Double) * fromIntegral rate
                        added = toRational end - fromIntegral (rate `div` 2)
                    (text, rate, abs (added - exact) <= 1 / 2) `shouldBe` (text, rate, True)

        it "rounds the exact value of the tail's Double, up from half a frame" $ withFiles $ \directory -> do
            let adds rate text added = do
                    found <- loadLines directory (("tail_seconds = " ++ text) : smallest) >>= loaded
                    (_, end) <- musicAt rate found
                    (rate, text, end) `shouldBe` (rate, text, fromIntegral (rate `div` 2) + added)
            adds 32768 "100.0000152587890625" 3276801
            adds 48000 "0.0039062499999999996" 187
            adds 48000 "0.00390625" 188
            -- Written as half a frame, but a little less and a little more as a Double.
            adds 44100 "0.015" 661
            adds 44100 "0.005" 221
            -- The least time that is half a frame over and also a Double. All of its
            -- odd multiples are too.
            forM_ [(32768, 1 % 65536), (44100, 1 % 8), (48000, 1 % 256), (96000, 1 % 512)] $ \(rate, least) ->
                forM_ (takeWhile (<= 600) [least * fromInteger (2 * n + 1) | n <- [0 .. 40] ++ map (^ (2 :: Int)) [7, 40 .. 4430]]) $ \tie -> do
                    let frames = floor (tie * fromIntegral rate)
                        half = fromRational tie :: Double
                    (toRational half == tie, denominator (tie * fromIntegral rate)) `shouldBe` (True, 2)
                    adds rate (decimal half) (frames + 1)
                    adds rate (decimal (below half)) frames
                    adds rate (decimal (above half)) (frames + 1)

        it "reaches the last frame a Word64 can hold, and is an error beyond it" $ withFiles $ \directory -> do
            -- At this rate a tail of 2.5e-10 is one frame, one of 1/4096 is exactly
            -- 976562.5, and a tick at a tempo of 1 is half of one.
            let rate = 4000000000
                slowest = 16777215
                ending frames = midi 8000 [track ([at 0 (tempo slowest)] ++ replicate (fromInteger jumps) (at longest [0xff, 1, 0]) ++ [at more (tempo 1), at few [0x90, 60, 1], endAt 0])]
                  where
                    longest = 268435455
                    (jumps, rest) = (2 * frames) `divMod` (toInteger slowest * toInteger longest)
                    (more, few) = fromInteger rest `divMod` slowest
                lastFrame = toInteger (maxBound :: Word64)
                long frames tail' = do
                    putBytes (directory </> "score.mid") (ending frames)
                    either (\(RenderError problem) -> Left problem) (Right . toInteger . snd) . trackMusic rate
                        <$> (loadLines directory (("tail_seconds = " ++ tail') : smallest) >>= loaded)
            forM_ [(lastFrame, "0", 0), (lastFrame, "1.2e-10", 0), (lastFrame - 1, "2.5e-10", 1), (lastFrame - 976562, decimal (below (1 / 4096)), 976562), (lastFrame - 976563, decimal (1 / 4096), 976563), (lastFrame - 976563, decimal (above (1 / 4096)), 976563), (lastFrame - 600 * toInteger rate, "600", 600 * toInteger rate)] $
                \(frames, tail', added) -> long frames tail' >>= (`shouldBe` Right (frames + added))
            forM_ [(lastFrame, "1.3e-10"), (lastFrame - 976562, decimal (1 / 4096)), (lastFrame - 976562, decimal (above (1 / 4096))), (lastFrame, "10"), (lastFrame - 1, "5e-10"), (lastFrame - 600 * toInteger rate + 1, "600")] $ \(frames, tail') ->
                long frames tail' >>= either (`shouldSatisfy` isInfixOf "the track is too long") (const (expectationFailure "Accepted a track that is too long"))
            long (lastFrame + 1) "0" >>= either (`shouldSatisfy` isInfixOf "the score is too long") (const (expectationFailure "Accepted a score that is too long"))

        it "can be had at every rate that render accepts, and no other" $ withFiles $ \directory -> do
            found <- loadLines directory ("tail_seconds = 1" : smallest) >>= loaded
            forM_ [(1, 2), (4294967295, 2147483648 + 4294967295)] $ \(rate, end) -> musicAt rate found >>= (`shouldBe` end) . snd
            forM_ [0, -1, minBound, 4294967296, maxBound] $ \rate ->
                either (\(RenderError field) -> field) (const "accepted") (trackMusic rate found) `shouldBe` "sampleRate"

    describe "the akous command" $ do
        -- A track whose noise shows the seed and whose notes, more than there are
        -- voices, show how many there are.
        let crowded directory = do
                putBytes (directory </> "score.mid") $ midi 480 [track
                    ([at (if key == 20 then 0 else 3) [0x90, key, 100] | key <- [20 .. 99]] ++ [at 0 [0x80, key, 0] | key <- [20 .. 60]] ++ [endAt 40])]
                put (directory </> "hiss.toml") (["level = 0.1", "[[noise]]", "color = 'white'"] ++ tone)
                put (directory </> "track.toml") ["score = 'score.mid'", "tail_seconds = 1.3", "[channels]", "1 = { instrument = 'hiss.toml', group = 'wall' }"
                    , "[groups.wall]", "reverb = { amount = 0.4, decay_seconds = 0.5 }"]
            rendered directory = [directory </> "track.toml", directory </> "out.wav"]

        it "renders a track to the same file each time, and says what it wrote" $ withFiles $ \directory -> do
            crowded directory
            (music, end) <- loadTrack (directory </> "track.toml") >>= loaded >>= musicAt 48000
            renderings <- forM [(64, 1), (63, 1), (65, 1), (64, 2)] $ \(voices, seed) ->
                render (RenderSettings 48000 voices 4 seed) music (Effects [] [] 1) [fromIntegral end] >>= either (fail . show) pure
            files <- forM renderings $ \rendering -> do
                writeWav (directory </> "wanted.wav") (renderedAudio rendering)
                Bytes.readFile (directory </> "wanted.wav")
            said <- mapM report (take 1 renderings)
            removeFile (directory </> "wanted.wav")
            before <- everything directory
            written' <- forM ["out.wav", "again.wav", "out.wav"] $ \name -> do
                akous ["render", directory </> "track.toml", directory </> name] >>= (`shouldBe` (ExitSuccess, concat said, ""))
                Bytes.readFile (directory </> name)
            map (== head' files) (written' ++ files) `shouldBe` [True, True, True, True, False, False, False]
            after <- everything directory
            map fst after `shouldBe` sort (map fst before ++ map (directory </>) ["again.wav", "out.wav"])
            [entry | entry@(path, _) <- after, takeFileName path `notElem` ["again.wav", "out.wav"]] == before `shouldBe` True

        it "says when the output was clamped, and how long it is" $ withFiles $ \directory -> do
            -- The highest that the music can reach is full scale, so nothing is.
            put (directory </> "track.toml") ("tail_seconds = 0" : smallest ++ ["[music]", "ceiling = 0.25", "level = 4"])
            akous ("render" : rendered directory) >>= (`shouldBe`
                (ExitSuccess, "Length: 0.5 seconds\nPeak level: 0.250 of full scale (-12.0 dB)\nSafety clamp: not reached\n", ""))

        it "needs no room anywhere but beside the output" $ withFiles $ \directory -> do
            put (directory </> "track.toml") ("tail_seconds = 0" : smallest)
            -- Nothing can be made in the root directory, unless by the superuser.
            (code, _, problems) <- withCurrentDirectory "/" (akous ("render" : rendered directory))
            (code, problems) `shouldBe` (ExitSuccess, "")

        it "never shows an unfinished file by a name that an output could have" $ withFiles $ \directory -> do
            -- Long enough to be seen while it is written.
            put (directory </> "track.toml") ("tail_seconds = 60" : smallest)
            done <- newEmptyMVar
            _ <- forkIO (akous ("render" : rendered directory) >>= putMVar done)
            let size = 44 + 6 * (24000 + 60 * 48000)
                usual = ["score.mid", "tone.toml", "track.toml"]
                watch seen = do
                    result <- tryTakeMVar done
                    names <- filter (`notElem` usual) <$> listDirectory directory
                    when ("out.wav" `elem` names) $ getFileSize (directory </> "out.wav") >>= (`shouldBe` size)
                    let new = seen <> Set.fromList names
                    maybe (watch new) (pure . (,) new) result
            (seen, (code, _, problems)) <- timeout 30000000 (watch Set.empty) >>= maybe (fail "Still running") pure
            (code, problems) `shouldBe` (ExitSuccess, "")
            let others = filter (/= "out.wav") (Set.toList seen)
            length others `shouldBe` 1
            others `shouldSatisfy` all (isSuffixOf ".tmp")

        it "replaces a pipe without waiting for a reader" $ withFiles $ \directory -> do
            put (directory </> "track.toml") ("tail_seconds = 0" : smallest)
            callProcess "mkfifo" [directory </> "out.wav"]
            (code, _, problems) <- akous ("render" : rendered directory)
            (code, problems) `shouldBe` (ExitSuccess, "")
            doesFileExist (directory </> "out.wav") >>= (`shouldBe` True)
            Bytes.length <$> Bytes.readFile (directory </> "out.wav") >>= (`shouldBe` 44 + 6 * 24000)

        it "renders a track of no length" $ withFiles $ \directory -> do
            putBytes (directory </> "score.mid") (midi 480 [track [endAt 0]])
            put (directory </> "track.toml") ("tail_seconds = 0" : smallest)
            (code, output, problems) <- akous ("render" : rendered directory)
            (code, take 1 (lines output), problems) `shouldBe` (ExitSuccess, ["Length: 0.0 seconds"], "")
            Bytes.length <$> Bytes.readFile (directory </> "out.wav") >>= (`shouldBe` 44)

        it "refuses wrong arguments with the usage" $ withFiles $ \directory -> do
            put (directory </> "track.toml") smallest
            let track' = directory </> "track.toml"
                output = directory </> "out.wav"
            forM_ [[], ["render"], ["render", track'], ["render", track', output, output], ["play", track', output], [track', output], ["--help"], ["render", "--rate=1", track', output]] $ \arguments ->
                failsWith directory arguments usage
            forM_ ["out", "out.WAV", "out.wav.mp3", "out.wav/", "wav", "", "outwav"] $ \name ->
                failsWith directory ["render", track', if null name then "" else directory </> name] ("akous: OUTPUT must end in .wav\n" ++ usage)

        it "refuses a track that cannot be loaded or rendered, and leaves the output as it was" $ withFiles $ \directory -> do
            Bytes.writeFile (directory </> "out.wav") (Text.pack "old")
            let failing file problem = do
                    put (directory </> "track.toml") file
                    failsWith directory ("render" : rendered directory) problem
                blamed = ((directory </> "track.toml: ") ++)
            failing (take 1 smallest) (blamed "channels: is required")
            failing (take 2 smallest ++ ["1 = { instrument = 'none.toml' }"])
                (blamed ("channels.1.instrument: " ++ directory </> "none.toml: cannot be read: does not exist (No such file or directory)"))
            failing (smallest ++ ["[groups.wall]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"])
                "akous: cannot render the track: groupCompressor.compressorAttackMs"
            -- Beyond the last frame at this rate, but not at every rate.
            putBytes (directory </> "score.mid") (midi 1 [track ([at 0 (tempo 16777215)] ++ replicate 90000 (at 268435455 [0xff, 1, 0]) ++ [endAt 0])])
            failing smallest "akous: cannot render the track: the score is too long: it ends beyond the last frame at this sampleRate"

        it "refuses a track of more than an hour, tail and all, before it renders any" $ withFiles $ \directory -> do
            Bytes.writeFile (directory </> "out.wav") (Text.pack "old")
            let long = "akous: the track is longer than one hour, with its tail"
                -- At this tempo a tick is a millisecond.
                lasting ms = putBytes (directory </> "score.mid") (midi 480 [track [at 0 (tempo 480000), at 0 [0x90, 60, 100], endAt ms]])
                trackWith tail' rest = put (directory </> "track.toml") (("tail_seconds = " ++ tail') : smallest ++ rest)
                quickly action = timeout 10000000 action >>= maybe (expectationFailure "Not refused quickly") pure
                failing = failsWith directory ("render" : rendered directory)
                -- Only render finds this, so it shows that the length was accepted.
                broken = ["[music]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"]
            forM_ [(3600000, "0.0000209"), (3000001, "600"), (3600001, "0"), (200000000, "10")] $ \(ms, tail') -> do
                lasting ms
                trackWith tail' []
                quickly (failing long)
            forM_ [(3600000, "0"), (3600000, "0.00001"), (3000000, "600")] $ \(ms, tail') -> do
                lasting ms
                trackWith tail' broken
                failing "akous: cannot render the track: musicCompressor.compressorAttackMs"

        it "refuses to write over any file that the track was loaded from, by any name" $ withFiles $ \directory -> do
            createDirectory (directory </> "folder")
            put (directory </> "track.wav") ["score = 'score.wav'", "[channels]", "1 = { instrument = 'tone.wav' }", "2 = { instrument = 'link.wav' }"]
            putBytes (directory </> "score.wav") halfSecond
            put (directory </> "tone.wav") tone
            put (directory </> "chord.wav") (sampleLines ["take.wav", "folder/other.wav"])
            createFileLink "chord.wav" (directory </> "link.wav")
            Bytes.writeFile (directory </> "take.wav") (wav pcm16 (le 2 5))
            Bytes.writeFile (directory </> "folder" </> "other.wav") (wav pcm16 (le 2 6))
            createDirectoryLink "folder" (directory </> "shortcut")
            let names = ["track.wav", "score.wav", "tone.wav", "chord.wav", "link.wav", "take.wav", "folder/other.wav"]
                refused = "akous: OUTPUT is one of the files that the track was loaded from"
                refusing output = failsWith directory ["render", directory </> "track.wav", output] refused
            forM_ names $ \name -> do
                let other = directory </> "elsewhere.wav"
                createFileLink name other
                createFileLink "elsewhere.wav" (directory </> "twice.wav")
                mapM_ refusing [directory </> name, directory </> "." </> name, directory </> "folder" </> ".." </> name, other, directory </> "twice.wav"]
                withCurrentDirectory directory (refusing name)
                mapM_ removeFile [other, directory </> "twice.wav"]
            refusing (directory </> "shortcut" </> "other.wav")
            -- Another case names the same file on some file systems, and not on others.
            same <- doesFileExist (directory </> "TAKE.wav")
            when same $ refusing (directory </> "TAKE.wav")

        it "refuses to write over an input through another path to its folder" $ withFiles $ \directory -> do
            createDirectory (directory </> "folder")
            let names = ["track.wav", "score.wav", "tone.wav", "chord.wav", "take.wav", "folder/other.wav", "k\xe9.wav"]
                refused = "akous: OUTPUT is one of the files that the track was loaded from"
                write from takes = do
                    put (directory </> "track.wav") ["score = '" ++ from </> "score.wav'", "[channels]"
                        , "1 = { instrument = '" ++ from </> "tone.wav' }", "2 = { instrument = '" ++ from </> "chord.wav' }"]
                    put (directory </> "chord.wav") (["[[sample]]", "key = 60", "takes = ["] ++ ["'" ++ from </> name ++ "'," | name <- takes] ++ ["]"] ++ steady)
                shouted name = map toUpper (dropExtension name) ++ ".wav"
            putBytes (directory </> "score.wav") halfSecond
            put (directory </> "tone.wav") tone
            forM_ (zip [5 ..] (drop 4 names)) $ \(n, name) -> Bytes.writeFile (directory </> name) (wav pcm16 (le 2 n))
            createFileLink "take.wav" (directory </> "link.wav")
            -- A link to a folder, whose parent is not the one that the link is in.
            createDirectory (directory </> "folder" </> "inner")
            createDirectoryLink "folder/inner" (directory </> "shortcut")
            others <- otherPaths directory
            forM_ others $ \other -> do
                -- A recording named through a link, and then the recording itself.
                forM_ [("link.wav", "take.wav"), ("take.wav", "link.wav"), ("link.wav", "link.wav"), ("shortcut/../other.wav", "folder/other.wav"), ("folder/other.wav", "shortcut/../other.wav")] $ \(one, two) ->
                    forM_ [(other, directory), (directory, other), (other, other)] $ \(from, to) -> do
                        write directory [one]
                        when (from /= directory) $ put (directory </> "chord.wav") (sampleLines [from </> one])
                        failsWith directory ["render", directory </> "track.wav", to </> two] refused
                write "." (drop 4 names)
                -- Whether another letter case names the same file, and an accent that
                -- is a character of its own, is for the disk to say.
                caseless <- doesFileExist (directory </> "TAKE.wav")
                accents <- doesFileExist (directory </> "ke\x301.wav")
                let spelled = [shouted name | caseless, name <- names] ++ ["ke\x301.wav" | accents]
                forM_ (names ++ spelled ++ ["link.wav"]) $ \name ->
                    failsWith directory ["render", directory </> "track.wav", other </> name] refused
                forM_ (names ++ spelled) $ \name ->
                    failsWith directory ["render", other </> "track.wav", directory </> name] refused
                -- And where the files themselves name each other that way.
                write other (if caseless then map shouted (drop 4 names) else drop 4 names)
                forM_ names $ \name ->
                    failsWith directory ["render", directory </> "track.wav", directory </> name] refused

        it "can replace a hard link to a recording, in its folder or another, and leaves the recording as it was" $
            withFiles $ \directory -> do
                let recording = wav pcm16 (Bytes.concat (replicate 500 (le 2 5000)))
                createDirectory (directory </> "folder")
                Bytes.writeFile (directory </> "take.wav") recording
                put (directory </> "chord.toml") (sampleLines ["take.wav"])
                put (directory </> "track.toml") ("tail_seconds = 0" : take 2 smallest ++ ["1 = { instrument = 'chord.toml' }"])
                others <- otherPaths directory
                forM_ [(path, name) | path <- directory : others, name <- ["out.wav", "folder/take.wav"]] $ \(path, name) -> do
                    callProcess "ln" [directory </> "take.wav", directory </> name]
                    (code, _, problems) <- akous ["render", directory </> "track.toml", path </> name]
                    (code, problems) `shouldBe` (ExitSuccess, "")
                    [kept, new] <- mapM (Bytes.readFile . (directory </>)) ["take.wav", name]
                    (kept == recording, Bytes.length new) `shouldBe` (True, 44 + 6 * 24000)
                    removeFile (directory </> name)
                -- Unless the track names that one too, whichever comes first.
                callProcess "ln" [directory </> "take.wav", directory </> "out.wav"]
                forM_ [["take.wav", "out.wav"], ["out.wav", "take.wav"]] $ \takes -> do
                    put (directory </> "chord.toml") (sampleLines takes)
                    forM_ [path </> name | path <- directory : others, name <- takes] $ \output ->
                        failsWith directory ["render", directory </> "track.toml", output] "akous: OUTPUT is one of the files that the track was loaded from"

        it "fails before it renders if it cannot examine the folder or the file" $ withFiles $ \directory -> do
            -- Only render finds what is wrong with this track.
            put (directory </> "track.toml") (smallest ++ ["[music]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"])
            createDirectory (directory </> "locked")
            Bytes.writeFile (directory </> "locked" </> "out.wav") (Text.pack "old")
            let failing name = failsWith directory ["render", directory </> "track.toml", directory </> name] . ("akous: cannot write OUTPUT: " ++)
            failing "none/out.wav" "does not exist (No such file or directory)"
            failing "tone.toml/out.wav" "inappropriate type (Not a directory)"
            original <- getPermissions (directory </> "locked")
            (code, output, problems) <- bracket_ (setPermissions (directory </> "locked") emptyPermissions) (setPermissions (directory </> "locked") original) $ do
                -- The superuser can examine it all the same.
                canRead <- readable <$> getPermissions (directory </> "locked")
                if canRead then pure (ExitFailure 1, "", "akous: cannot write OUTPUT: permission denied (Permission denied)\n")
                    else akous ["render", directory </> "track.toml", directory </> "locked" </> "out.wav"]
            (code, output, problems) `shouldBe` (ExitFailure 1, "", "akous: cannot write OUTPUT: permission denied (Permission denied)\n")
            Bytes.readFile (directory </> "locked" </> "out.wav") >>= (`shouldBe` Text.pack "old")
            -- Links in a circle, which look the same as too many links in a row.
            createFileLink "loop.wav" (directory </> "loop.wav")
            createFileLink "there.wav" (directory </> "back.wav")
            createFileLink "back.wav" (directory </> "there.wav")
            forM_ ["loop.wav", "back.wav", "there.wav"] $ \name -> failing name tooManyLinks
            createFileLink "tone.toml/out.wav" (directory </> "through.wav")
            failing "through.wav" "inappropriate type (Not a directory)"
            -- A link to what is not there is no input, so nothing stands in the way of it.
            createFileLink "nowhere.wav" (directory </> "dangling.wav")
            failsWith directory ["render", directory </> "track.toml", directory </> "dangling.wav"]
                "akous: cannot render the track: musicCompressor.compressorAttackMs"

        it "fails before it renders if it cannot list a folder to tell two hard links apart" $ withFiles $ \directory -> do
            let folder = directory </> "folder"
            createDirectory folder
            Bytes.writeFile (folder </> "take.wav") (wav pcm16 (le 2 5))
            callProcess "ln" [folder </> "take.wav", folder </> "hard.wav"]
            put (directory </> "chord.toml") (sampleLines ["folder/take.wav"])
            put (directory </> "track.toml") (take 2 smallest ++ ["1 = { instrument = 'chord.toml' }"]
                ++ ["[music]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"])
            let render' name = akous ["render", directory </> "track.toml", folder </> name]
                failed problem = (ExitFailure 1, "", "akous: " ++ problem ++ "\n")
            before <- everything directory
            original <- getPermissions folder
            (superuser, results) <- bracket_ (setPermissions folder (setOwnerReadable False original)) (setPermissions folder original) $
                (,) <$> (readable <$> getPermissions folder) <*> mapM render' ["hard.wav", "take.wav"]
            results `shouldBe`
                [ failed (if superuser then "cannot render the track: musicCompressor.compressorAttackMs" else "cannot write OUTPUT: permission denied (Permission denied)")
                , failed "OUTPUT is one of the files that the track was loaded from" ]
            everything directory >>= \after -> (after == before) `shouldBe` True

        it "fails before it renders if there are too many links on the way to say what OUTPUT is" $ withFiles $ \temporary -> do
            directory <- canonicalizePath temporary
            createDirectory (directory </> "assets")
            putBytes (directory </> "assets" </> "score.wav") halfSecond
            put (directory </> "assets" </> "chord.wav") (sampleLines ["last.wav", "twice.wav"])
            Bytes.writeFile (directory </> "assets" </> "take.wav") (wav pcm16 (le 2 5))
            -- Each link, and how many it takes to follow it. The track names them all,
            -- or is loaded through them.
            let links = [("last.wav", "take.wav", 1), ("twice.wav", "last.wav", 2), ("folder.wav", ".", 1), ("again.wav", "folder.wav", 2)
                    , ("notes.wav", "score.wav", 1), ("sound.wav", "chord.wav", 1), ("song.wav", "track.wav", 1)] :: [(FilePath, FilePath, Int)]
                track' = directory </> "assets" </> "song.wav"
            put (directory </> "assets" </> "track.wav") ["score = 'folder.wav/notes.wav'", "[channels]", "1 = { instrument = 'again.wav/sound.wav' }"]
            forM_ links $ \(name, target, _) -> createFileLink target (directory </> "assets" </> name)
            -- Links in a row, each to the one before. The system says how many are too many.
            let chain = directory </> "chain"
                parent count = chain </> show count
                most = 100 :: Int
            createDirectory chain
            forM_ [1 .. most] $ \count -> createDirectoryLink (if count == 1 then "../assets" else show (count - 1)) (parent count)
            limit <- length . takeWhile id <$> mapM (doesDirectoryExist . parent) [1 .. most]
            (limit > 3, limit < most) `shouldBe` (True, True)
            let refused name
                    | name `elem` ["folder.wav", "again.wav"] = "akous: OUTPUT is a folder, or a link to one"
                    | otherwise = "akous: OUTPUT is one of the files that the track was loaded from"
            forM_ [limit - 2 .. limit + 1] $ \count -> do
                forM_ links $ \(name, _, more) ->
                    failsWith directory ["render", track', parent count </> name]
                        (if count + more > limit then "akous: cannot write OUTPUT: " ++ tooManyLinks else refused name)
                forM_ ["take.wav", "score.wav", "chord.wav", "track.wav"] $ \name ->
                    failsWith directory ["render", track', parent count </> name]
                        (if count > limit then "akous: cannot write OUTPUT: " ++ tooManyLinks else refused name)
            -- The other way round, a track loaded at the limit and a plain OUTPUT.
            put (directory </> "assets" </> "plain.wav") ["score = 'score.wav'", "[channels]", "1 = { instrument = 'tone.wav' }"]
            put (directory </> "assets" </> "tone.wav") (sampleLines ["take.wav"])
            forM_ ["plain.wav", "score.wav", "tone.wav", "take.wav", "last.wav", "twice.wav", "notes.wav", "folder.wav"] $ \name ->
                failsWith directory ["render", parent limit </> "plain.wav", directory </> "assets" </> name] (refused name)
            -- At the limit, a name that is free can still be written.
            (code, _, problems) <- akous ["render", track', parent limit </> "out.wav"]
            (code, problems) `shouldBe` (ExitSuccess, "")
            doesFileExist (directory </> "assets" </> "out.wav") >>= (`shouldBe` True)

        it "replaces a link and not the file it leads to, and gives the file the usual permissions" $ withFiles $ \directory -> do
            put (directory </> "track.toml") ("tail_seconds = 0" : smallest)
            Bytes.writeFile (directory </> "precious.wav") (Text.pack "old")
            forM_ ["precious.wav", "nowhere.wav", "/dev/null"] $ \target -> do
                createFileLink target (directory </> "out.wav")
                (code, _, problems) <- akous ("render" : rendered directory)
                (code, problems) `shouldBe` (ExitSuccess, "")
                pathIsSymbolicLink (directory </> "out.wav") >>= (`shouldBe` False)
                Bytes.length <$> Bytes.readFile (directory </> "out.wav") >>= (`shouldBe` 44 + 6 * 24000)
                Bytes.readFile (directory </> "precious.wav") >>= (`shouldBe` Text.pack "old")
                [usual, given] <- forM ["precious.wav", "out.wav"] $ \name -> take 10 <$> readProcess "ls" ["-l", directory </> name] ""
                given `shouldBe` usual
                removeFile (directory </> "out.wav")

        it "leaves the output as it was, and nothing else behind, when it cannot be written" $ withFiles $ \directory -> do
            put (directory </> "track.toml") smallest
            Bytes.writeFile (directory </> "out.wav") (Text.pack "old")
            -- No directory to write in.
            failsWith directory ["render", directory </> "track.toml", directory </> "none" </> "out.wav"]
                "akous: cannot write OUTPUT: does not exist (No such file or directory)"
            -- A limit on the size of files, which stops it partway.
            (code, output, problems) <- unchanged directory $ running "sh"
                (["-c", "trap '' XFSZ; ulimit -f 100; exec akous \"$@\"", "sh", "render"] ++ rendered directory)
            (code, output, problems) `shouldBe` (ExitFailure 1, "", "akous: cannot write OUTPUT: permission denied (File too large)\n")
            -- And a directory where nothing can be made.
            createDirectory (directory </> "locked")
            Bytes.writeFile (directory </> "locked" </> "out.wav") (Text.pack "old")
            original <- getPermissions (directory </> "locked")
            bracket_ (setPermissions (directory </> "locked") (setOwnerWritable False original)) (setPermissions (directory </> "locked") original) $ do
                -- The superuser can write there all the same.
                canWrite <- writable <$> getPermissions (directory </> "locked")
                unless canWrite $ failsWith directory ["render", directory </> "track.toml", directory </> "locked" </> "out.wav"]
                    "akous: cannot write OUTPUT: permission denied (Permission denied)"

        it "leaves nothing behind when only the rename fails" $ withFiles $ \directory -> do
            put (directory </> "track.toml") ("tail_seconds = 60" : smallest)
            let folder = directory </> "out.wav"
                usual = ["score.mid", "tone.toml", "track.toml"]
                -- A folder takes the place of OUTPUT while the file is written.
                attempt :: Int -> IO ()
                attempt left = do
                    done <- newEmptyMVar
                    _ <- forkIO (akous ["render", directory </> "track.toml", folder] >>= putMVar done)
                    let waiting = do
                            names <- listDirectory directory
                            running' <- isEmptyMVar done
                            when (running' && not (any (isSuffixOf ".tmp") names)) waiting
                    waiting
                    made <- (True <$ createDirectory folder) `catchIOError` const (pure False)
                    result <- takeMVar done
                    names <- sort . filter (`notElem` usual) <$> listDirectory directory
                    if made then (result, names) `shouldBe`
                            ((ExitFailure 1, "", "akous: cannot write OUTPUT: inappropriate type (is a directory)\n"), ["out.wav"])
                        else do
                            left `shouldSatisfy` (> 1)
                            removeFile folder
                            attempt (left - 1)
            timeout 100000000 (attempt 5) >>= maybe (expectationFailure "Still running") pure
            listDirectory folder >>= (`shouldBe` [])

        it "refuses a folder and any link to one, before it renders" $ withFiles $ \directory -> do
            createDirectory (directory </> "assets")
            createDirectory (directory </> "empty")
            createDirectory (directory </> "plain.wav")
            Bytes.writeFile (directory </> "plain.wav" </> "kept") (Text.pack "old")
            forM_ [("assets", "assets.wav"), ("assets.wav", "twice.wav"), ("empty", "other.wav"), ("..", "assets/up.wav")] $ \(target, name) ->
                createDirectoryLink target (directory </> name)
            -- Only render finds what is wrong with this track.
            let wall from = ["score = '" ++ from </> "score.mid'", "[channels]", "1 = { instrument = '" ++ from </> "chord.toml' }"
                    , "[music]", "compress = { threshold_db = 0, ratio = 1, attack_ms = 1.7e308, release_ms = 0 }"]
            put (directory </> "assets" </> "track.toml") (wall ".")
            put (directory </> "assets" </> "through.toml") (wall "../twice.wav")
            putBytes (directory </> "assets" </> "score.mid") halfSecond
            put (directory </> "assets" </> "chord.toml") (sampleLines ["take.wav"])
            Bytes.writeFile (directory </> "assets" </> "take.wav") (wav pcm16 (le 2 5))
            others <- otherPaths directory
            forM_ ["assets/track.toml", "assets.wav/track.toml", "twice.wav/track.toml", "assets/through.toml"] $ \path ->
                forM_ [from </> name | from <- directory : others, name <- ["assets.wav", "twice.wav", "other.wav", "assets/up.wav", "plain.wav"]] $ \output ->
                    failsWith directory ["render", directory </> path, output] "akous: OUTPUT is a folder, or a link to one"
            -- The same track with an output that is no folder gets as far as render.
            failsWith directory ["render", directory </> "assets.wav/track.toml", directory </> "assets.wav/out.wav"]
                "akous: cannot render the track: musicCompressor.compressorAttackMs"

        it "prints an error whatever the terminal can show" $ withFiles $ \directory -> do
            put (directory </> "track.toml") ("score = 'n\xf6.mid'" : drop 1 smallest)
            before <- lookupEnv "LC_ALL"
            (code, output, problems) <- bracket_ (setEnv "LC_ALL" "C") (maybe (unsetEnv "LC_ALL") (setEnv "LC_ALL") before) $
                akous ("render" : rendered directory)
            (code, output, length (lines problems)) `shouldBe` (ExitFailure 1, "", 1)
            problems `shouldSatisfy` isPrefixOf (directory </> "track.toml: score: " ++ directory)
            problems `shouldSatisfy` isInfixOf ".mid: cannot be read: "
  where
    head' values = case values of
        value : _ -> value
        [] -> error "Nothing"
