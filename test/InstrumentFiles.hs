module InstrumentFiles (spec, decimal, above, below, notFinite, largest) where

import Akous hiding (play)
import Control.Exception (displayException)
import Control.Monad (forM_, when)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.Either (isLeft)
import Data.List (isInfixOf, isPrefixOf)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Mono (seat)
import System.Directory (emptyPermissions, getPermissions, readable, setPermissions)
import System.FilePath ((</>))
import Temporary (inTemporaryDirectory)
import Test.Hspec

-- Load a file that holds the given bytes, and give its path too.
loadBytes :: Bytes.ByteString -> IO (FilePath, Either LoadError Instrument)
loadBytes contents = inTemporaryDirectory $ \directory -> do
    let path = directory </> "patch.toml"
    Bytes.writeFile path contents
    (,) path <$> loadInstrument path

load :: [String] -> IO (FilePath, Either LoadError Instrument)
load = loadBytes . Text.pack . unlines

loads :: [String] -> Instrument -> Expectation
loads file expected = do
    (_, result) <- load file
    result `shouldBe` Right expected

-- The line, field and part of the problem that an error should give. The error
-- must name the file, and print as one line with all of it.
fails :: (FilePath, Either LoadError Instrument) -> (Maybe Int, Maybe String, String) -> Expectation
fails (path, result) (line, field, problem) = case result of
    Right patch -> expectationFailure ("Loaded " ++ show patch)
    Left err -> do
        (loadErrorFile err, loadErrorLine err, loadErrorField err) `shouldBe` (path, line, field)
        loadErrorProblem err `shouldSatisfy` isInfixOf problem
        let message = displayException err
            shown = concatMap (\char -> if char == '\0' then "\\NUL" else [char]) path
        message `shouldBe` shown ++ ": " ++ maybe "" (\n -> "line " ++ show n ++ ": ") line
            ++ maybe "" (++ ": ") field ++ loadErrorProblem err
        lines message `shouldBe` [message]

refuses :: [String] -> String -> String -> Expectation
refuses file field problem = load file >>= (`fails` (Nothing, Just field, problem))

-- The smallest instrument, for adding lines to.
tone, steady :: [String]
tone = ["[[oscillator]]", "waveform = 'sine'"]
steady = ["[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]

ladder :: [String]
ladder = ["[filter]", "kind = 'ladder'", "cutoff_hz = 240"]

flat :: Envelope
flat = Envelope 0 0 1 0

plain :: Instrument
plain = Instrument [Oscillator Sine 8 0 1 0] [] [] Nothing flat 0 1 0 Poly [] []

-- Every field that a file can hold, with no two the same.
full :: Instrument
full = Instrument
    [Oscillator Sine 16.5 (-4.5) 0.5 (-0.6), Oscillator Saw 4.25 5.5 0.25 0.7, Oscillator Square 2.125 6.5 0.75 0.8]
    [Noise White 0.08, Noise Pink 0.09] []
    (Just (LadderFilter 240.5 0.35 (Envelope 1.5 160.5 0.125 60.5) 3.5 (-1.5)))
    (Envelope 2.5 220.5 0.4 70.5) 0.3 0.9 (-0.2) Mono
    [Control 11 InstrumentLevel 0.6 0.2, Control 74 FilterCutoff 120.5 2400.5]
    [Formant 420.5 4.25 2.125, Formant 820.5 6.5 1.45]

-- An instrument as a file that gives every field.
written :: Instrument -> [String]
written patch =
    ["mode = " ++ (case instrumentMode patch of Poly -> "\"poly\""; Mono -> "\"mono\"")]
    ++ ["drive = " ++ decimal (instrumentDrive patch), "level = " ++ decimal (instrumentLevel patch), "pan = " ++ decimal (instrumentPan patch)]
    ++ concat [ [ "[[oscillator]]", "waveform = " ++ name (waveform o), "footage = " ++ decimal (footage o)
                , "detune_cents = " ++ decimal (detuneCents o), "level = " ++ decimal (oscillatorLevel o)
                , "pan = " ++ decimal (oscillatorPan o) ] | o <- oscillators patch ]
    ++ concat [ ["[[noise]]", "color = " ++ color (noiseColor n), "level = " ++ decimal (noiseLevel n)] | n <- noises patch ]
    ++ concat [ ["[[formant]]", "hz = " ++ decimal hz, "q = " ++ decimal q, "gain = " ++ decimal gain] | Formant hz q gain <- instrumentFormants patch ]
    ++ concat [ [ "[filter]", "kind = \"ladder\"", "cutoff_hz = " ++ decimal (cutoffHz f), "resonance = " ++ decimal (resonance f)
                , "envelope_octaves = " ++ decimal (envelopeOctaves f), "velocity_octaves = " ++ decimal (velocityOctaves f)
                , "[filter.envelope]" ] ++ envelope (filterEnvelope f) | Just f <- [ladderFilter patch] ]
    ++ ["[envelope]"] ++ envelope (amplitudeEnvelope patch)
    ++ concat [ [ "[controls.cc" ++ show (controlNumber c) ++ "]", "setting = " ++ moved (controlSetting c)
                , "from = " ++ decimal (controlFrom c), "to = " ++ decimal (controlTo c) ] | c <- instrumentControls patch ]
  where
    name wave = case wave of Sine -> "\"sine\""; Saw -> "\"saw\""; Square -> "\"square\""
    moved setting = case setting of FilterCutoff -> "\"filter.cutoff_hz\""; InstrumentLevel -> "\"level\""
    color hue = case hue of White -> "\"white\""; Pink -> "\"pink\""
    envelope e = [ "attack_ms = " ++ decimal (attackMs e), "decay_ms = " ++ decimal (decayMs e)
                 , "sustain = " ++ decimal (sustain e), "release_ms = " ++ decimal (releaseMs e) ]

decimal :: Double -> String
decimal x
    | isNaN x = "nan"
    | isInfinite x = if x > 0 then "inf" else "-inf"
    | otherwise = show x

-- The next values that a Double can hold.
above, below :: Double -> Double
above x
    | x == 0 = 5e-324
    | x > 0 = castWord64ToDouble (castDoubleToWord64 x + 1)
    | otherwise = castWord64ToDouble (castDoubleToWord64 x - 1)
below = negate . above . negate

-- Each number in a file: its name there, its name to render, and a way to set it.
type Setting = (String, String, Double -> Instrument)

closed :: [(Setting, Double, Double)]
closed =
    [ (("oscillator 2: level", "oscillatorLevel", \x -> second (\o -> o {oscillatorLevel = x})), 0, 1)
    , (("noise 2: level", "noiseLevel", \x -> full {noises = [Noise White 0.08, Noise Pink x]}), 0, 1)
    , (("filter.resonance", "resonance", \x -> filtered (\f -> f {resonance = x})), 0, 1)
    , (("filter.envelope.sustain", "filterEnvelope.sustain", \x -> swept (\e -> e {sustain = x})), 0, 1)
    , (("envelope.sustain", "amplitudeEnvelope.sustain", \x -> shaped (\e -> e {sustain = x})), 0, 1)
    , (("drive", "instrumentDrive", \x -> full {instrumentDrive = x}), 0, 1)
    , (("level", "instrumentLevel", \x -> full {instrumentLevel = x}), 0, 1)
    , (("oscillator 2: pan", "oscillatorPan", \x -> second (\o -> o {oscillatorPan = x})), -1, 1)
    , (("pan", "instrumentPan", \x -> full {instrumentPan = x}), -1, 1)
    , (("filter.cutoff_hz", "cutoffHz", \x -> filtered (\f -> f {cutoffHz = x})), 20, 20000)
    , (("formant 2: hz", "formantHz", \x -> vowel (\f -> f {formantHz = x})), 20, 20000)
    , (("formant 2: q", "formantQ", \x -> vowel (\f -> f {formantQ = x})), 0.1, 100)
    , (("formant 2: gain", "formantGain", \x -> vowel (\f -> f {formantGain = x})), 0, 8)
    , (("controls.cc11.from", "controlFrom", \x -> steered 11 (\c -> c {controlFrom = x})), 0, 1)
    , (("controls.cc11.to", "controlTo", \x -> steered 11 (\c -> c {controlTo = x})), 0, 1)
    , (("controls.cc74.from", "controlFrom", \x -> steered 74 (\c -> c {controlFrom = x})), 20, 20000)
    , (("controls.cc74.to", "controlTo", \x -> steered 74 (\c -> c {controlTo = x})), 20, 20000) ]

times, anyFinite :: [Setting]
times =
    [ ("envelope.attack_ms", "amplitudeEnvelope.attackMs", \x -> shaped (\e -> e {attackMs = x}))
    , ("envelope.decay_ms", "amplitudeEnvelope.decayMs", \x -> shaped (\e -> e {decayMs = x}))
    , ("envelope.release_ms", "amplitudeEnvelope.releaseMs", \x -> shaped (\e -> e {releaseMs = x}))
    , ("filter.envelope.attack_ms", "filterEnvelope.attackMs", \x -> swept (\e -> e {attackMs = x}))
    , ("filter.envelope.decay_ms", "filterEnvelope.decayMs", \x -> swept (\e -> e {decayMs = x}))
    , ("filter.envelope.release_ms", "filterEnvelope.releaseMs", \x -> swept (\e -> e {releaseMs = x})) ]
anyFinite =
    [ ("filter.envelope_octaves", "envelopeOctaves", \x -> filtered (\f -> f {envelopeOctaves = x}))
    , ("filter.velocity_octaves", "velocityOctaves", \x -> filtered (\f -> f {velocityOctaves = x})) ]

tuning, feet :: Setting
tuning = ("oscillator 2: detune_cents", "detuneCents", \x -> second (\o -> o {detuneCents = x}))
feet = ("oscillator 2: footage", "footage", \x -> second (\o -> o {footage = x, detuneCents = 0}))

second :: (Oscillator -> Oscillator) -> Instrument
second change = full {oscillators = [if i == 2 then change o else o | (i, o) <- zip [1 :: Int ..] (oscillators full)]}

filtered :: (LadderFilter -> LadderFilter) -> Instrument
filtered change = full {ladderFilter = change <$> ladderFilter full}

swept, shaped :: (Envelope -> Envelope) -> Instrument
swept change = filtered (\f -> f {filterEnvelope = change (filterEnvelope f)})
shaped change = full {amplitudeEnvelope = change (amplitudeEnvelope full)}

vowel :: (Formant -> Formant) -> Instrument
vowel change = full {instrumentFormants = [if i == 2 then change f else f | (i, f) <- zip [1 :: Int ..] (instrumentFormants full)]}

steered :: Int -> (Control -> Control) -> Instrument
steered controller change = full {instrumentControls = [if controlNumber c == controller then change c else c | c <- instrumentControls full]}

play :: Int -> Instrument -> [Event] -> Int -> IO (Either RenderError [Float])
play rate patch events frames = do
    let music = Music [seat patch Nothing] [] events (MusicBus Nothing Nothing Nothing 1 1)
    render (RenderSettings rate 4 1 7) music (Effects [] [] 1) [frames]
        >>= traverse (audioSamples . renderedAudio)

-- A file and render both take a value, or both refuse it by its own names.
accepted :: Setting -> Double -> Expectation
accepted (_, _, patch) x = do
    loads (written (patch x)) (patch x)
    play 48000 (patch x) [] 1 >>= (`shouldBe` Right [0, 0])

refusedByBoth :: Setting -> Double -> Expectation
refusedByBoth (field, name, patch) x = do
    refuses (written (patch x)) field "must"
    play 48000 (patch x) [] 1 >>= \result -> case result of
        Left (RenderError message) -> message `shouldSatisfy` isPrefixOf name
        Right _ -> expectationFailure ("render accepted " ++ name ++ " = " ++ show x)

notFinite :: [Double]
notFinite = [0 / 0, 1 / 0, -1 / 0]

largest :: Double
largest = 1.7976931348623157e308

spec :: Spec
spec = do
    let performed file expected = do
            loads file expected
            (_, result) <- load file
            let score = [ Event 0 1 (NoteOn 45 127), Event 20 1 (ControlChange 74 100), Event 30 1 (NoteOn 52 90)
                        , Event 2000 1 (ControlChange 74 3), Event 3000 1 (NoteOff 45) ]
            heard <- traverse (\patch -> play 48000 patch score 6000) result
            wanted <- play 48000 expected score 6000
            fmap (either (const False) (any (/= 0))) heard `shouldBe` Right True
            (heard == Right wanted) `shouldBe` True
            unmoved <- play 48000 expected [event | event@(Event _ _ action) <- score, action `notElem` [ControlChange 74 100, ControlChange 74 3]] 6000
            (unmoved == wanted) `shouldBe` null (instrumentControls expected)

    it "loads the drone of the design and plays it as the same value built in Haskell" $
        performed
            [ "[[oscillator]]", "waveform = \"saw\"", "footage = 16", "detune_cents = -4.0", "level = 0.5", "pan = -0.6", ""
            , "[[oscillator]]", "waveform = \"saw\"", "footage = 16", "detune_cents = 5.0", "level = 0.5", "pan = 0.6", ""
            , "[[noise]]", "color = \"pink\"", "level = 0.08", ""
            , "[filter]", "kind = \"ladder\"", "cutoff_hz = 240", "resonance = 0.35", ""
            , "[envelope]", "attack_ms = 4000", "decay_ms = 0", "sustain = 1.0", "release_ms = 9000", ""
            , "[controls]", "cc74 = { setting = \"filter.cutoff_hz\", from = 120, to = 2400 }" ]
            (Instrument [Oscillator Saw 16 (-4) 0.5 (-0.6), Oscillator Saw 16 5 0.5 0.6] [Noise Pink 0.08] []
                (Just (LadderFilter 240 0.35 (Envelope 0 0 1 0) 0 0)) (Envelope 4000 0 1 9000) 0 1 0 Poly
                [Control 74 FilterCutoff 120 2400] [])

    it "loads the sequence bass of the design and plays it as the same value built in Haskell" $
        performed
            [ "mode = \"mono\"", ""
            , "[[oscillator]]", "waveform = \"square\"", "footage = 16", "level = 0.8", ""
            , "[filter]", "kind = \"ladder\"", "cutoff_hz = 180", "resonance = 0.5"
            , "envelope_octaves = 3.0", "velocity_octaves = 1.0"
            , "envelope = { attack_ms = 1, decay_ms = 160, sustain = 0.0, release_ms = 60 }", ""
            , "[envelope]", "attack_ms = 1", "decay_ms = 220", "sustain = 0.4", "release_ms = 60" ]
            (Instrument [Oscillator Square 16 0 0.8 0] [] []
                (Just (LadderFilter 180 0.5 (Envelope 1 160 0 60) 3 1)) (Envelope 1 220 0.4 60) 0 1 0 Mono [] [])

    it "loads the choir of the design and plays it as the same value built in Haskell" $
        performed
            [ "[[oscillator]]", "waveform = \"saw\"", "footage = 8", "detune_cents = -7.0", "level = 0.4", "pan = -0.7", ""
            , "[[oscillator]]", "waveform = \"saw\"", "footage = 8", "detune_cents = 6.0", "level = 0.4", "pan = 0.7", ""
            , "[[formant]]", "hz = 420", "q = 4.2", "gain = 2.1", ""
            , "[[formant]]", "hz = 820", "q = 6.5", "gain = 1.45", ""
            , "[[formant]]", "hz = 2300", "q = 8.0", "gain = 0.65", ""
            , "[envelope]", "attack_ms = 700", "decay_ms = 0", "sustain = 1.0", "release_ms = 1600" ]
            (Instrument [Oscillator Saw 8 (-7) 0.4 (-0.7), Oscillator Saw 8 6 0.4 0.7] [] []
                Nothing (Envelope 700 0 1 1600) 0 1 0 Poly []
                [Formant 420 4.2 2.1, Formant 820 6.5 1.45, Formant 2300 8 0.65])

    it "loads every field" $ loads (written full) full

    it "gives optional fields their defaults" $ do
        loads (tone ++ steady) plain
        loads (["[[noise]]", "color = 'white'"] ++ steady) plain {oscillators = [], noises = [Noise White 1]}
        loads (tone ++ ladder ++ steady) plain {ladderFilter = Just (LadderFilter 240 0 flat 0 0)}
        loads (tone ++ ["[[formant]]", "hz = 420", "q = 4.2"] ++ steady) plain {instrumentFormants = [Formant 420 4.2 1]}
        loads (["formant = []"] ++ tone ++ steady) plain

    it "accepts a whole number wherever a decimal is" $ do
        let whole = Instrument [Oscillator Saw 4 (-7) 1 (-1)] [Noise Pink 0] []
                (Just (LadderFilter 300 1 (Envelope 2 3 1 4) (-2) 5)) (Envelope 6 7 0 8) 1 0 1 Mono
                [Control 0 FilterCutoff 20 300, Control 127 InstrumentLevel 1 0]
                [Formant 420 4 2]
            shorten line = if ".0" `isInfixOf` line then takeWhile (/= '.') line else line
            file = map shorten (written whole)
        filter (elem '.') file `shouldBe` ["[filter.envelope]", "[controls.cc0]", "setting = \"filter.cutoff_hz\"", "[controls.cc127]"]
        loads file whole

    it "rounds a whole number to the nearest decimal" $
        forM_ [("9007199254740995", 9007199254740996), ("-9007199254740995", -9007199254740996), ("0x10", 16)] $ \(text, value) ->
            loads (tone ++ ladder ++ ["velocity_octaves = " ++ text] ++ steady)
                plain {ladderFilter = Just (LadderFilter 240 0 flat 0 value)}

    it "keeps a filter's envelope as written, and needs one only if it moves the filter" $ do
        let moving octaves = ladder ++ ["envelope_octaves = " ++ octaves]
            given = ["envelope = { attack_ms = 1, decay_ms = 2, sustain = 0.5, release_ms = 3 }"]
            expected octaves env = plain {ladderFilter = Just (LadderFilter 240 0 env octaves 0)}
        loads (tone ++ ladder ++ given ++ steady) (expected 0 (Envelope 1 2 0.5 3))
        loads (tone ++ moving "0" ++ given ++ steady) (expected 0 (Envelope 1 2 0.5 3))
        loads (tone ++ moving "0.0" ++ steady) (expected 0 flat)
        loads (tone ++ moving "-1" ++ given ++ steady) (expected (-1) (Envelope 1 2 0.5 3))
        forM_ ["3.0", "-1", "5e-324"] $ \octaves ->
            refuses (tone ++ moving octaves ++ steady) "filter.envelope" "is required when envelope_octaves is not zero"

    it "accepts both ends of each range and refuses the next value outside, as render does" $
        forM_ closed $ \(setting, low, high) -> do
            mapM_ (accepted setting) [low, high]
            mapM_ (refusedByBoth setting) ([below low, above high] ++ notFinite)

    it "accepts any envelope time that is finite and not negative, as render does" $
        forM_ times $ \setting -> do
            mapM_ (accepted setting) [0, 5e-324, 3e306]
            mapM_ (refusedByBoth setting) ([below 0, -1] ++ notFinite)

    it "accepts any finite octaves and detuning, as render does" $ do
        forM_ anyFinite $ \setting -> do
            mapM_ (accepted setting) [0, -largest, largest]
            mapM_ (refusedByBoth setting) notFinite
        mapM_ (accepted tuning) [-1e6, 0, 1e6]
        mapM_ (refusedByBoth tuning) notFinite

    it "accepts any footage above zero that gives a finite pitch, as render does" $ do
        -- Key 127 is 58 semitones above 440 Hz, and 8 feet leave it there.
        let sounds x = not (isInfinite (440 * 2 ** (58 / 12 + 3 - logBase 2 x) :: Double))
            search low high
                | above low == high = high
                | otherwise =
                    let middle = castWord64ToDouble ((castDoubleToWord64 low + castDoubleToWord64 high) `div` 2)
                    in if sounds middle then search low middle else search middle high
            smallest = search 5e-324 8
            (_, name, patch) = feet
        smallest `shouldSatisfy` (\x -> x > 1e-305 && x < 1e-302)
        mapM_ (accepted feet) [smallest, 1, 1e300]
        mapM_ (refusedByBoth feet) ([0, -8, below 0] ++ notFinite)
        refusedByBoth ("oscillator 2: footage and detune_cents", name, patch) (below smallest)

    it "refuses a footage and a detuning that are only valid apart, as render does" $ do
        let tuned x cents = second (\o -> o {footage = x, detuneCents = cents})
        -- The third is too low only for the lowest keys.
        forM_ [(1e-300, 1200 * 100), (1e300, -1200 * 1000), (1e300, -1200 * 81)] $ \(x, cents) -> do
            mapM_ (\patch -> loads (written patch) patch) [tuned x 0, tuned 8 cents]
            refusedByBoth ("oscillator 2: footage and detune_cents", "footage/detuneCents (pitch)", const (tuned x cents)) 0

    it "leaves limits that depend on the sample rate to render" $ do
        let low = plain {oscillators = [Oscillator Sine 1e300 (-1200 * 71) 1 0]}
            high = plain {ladderFilter = Just (LadderFilter 20000 0 flat 0 0)}
            long = plain {amplitudeEnvelope = Envelope largest 0 1 0}
            ringing = plain {instrumentFormants = [Formant 420 4 1, Formant 16000 4 1]}
            opening = plain {ladderFilter = Just (LadderFilter 200 0 flat 0 0), instrumentControls = [Control 1 FilterCutoff 100 20000]}
        forM_ [(low, 1, 4294967295), (high, 48000, 40000), (opening, 48000, 40000), (ringing, 32001, 32000), (long, 1000, 1001)] $ \(patch, good, bad) -> do
            loads (written patch) patch
            play good patch [] 1 >>= (`shouldBe` Right [0, 0])
            play bad patch [] 1 >>= (`shouldSatisfy` isLeft)

    it "leaves render to accept what only a file must have" $
        forM_ [plain {oscillators = []}, plain {oscillators = [], instrumentFormants = [Formant 420 4 1]}, plain {ladderFilter = Just (LadderFilter 240 0 flat 3 0)}] $ \patch ->
            play 48000 patch [] 1 >>= (`shouldBe` Right [0, 0])

    it "names a required field that is missing" $ do
        let drops name file = filter (not . isPrefixOf name) file
            without = written full
        forM_ [("waveform", "oscillator 1: waveform"), ("color", "noise 1: color"), ("kind", "filter.kind"), ("cutoff_hz", "filter.cutoff_hz"), ("hz", "formant 1: hz"), ("q", "formant 1: q")] $
            \(name, field) -> refuses (drops name without) field "is required"
        refuses (tone ++ ["[[oscillator]]", "level = 1"] ++ steady) "oscillator 2: waveform" "is required"
        refuses tone "envelope" "is required"
        forM_ ["attack_ms", "decay_ms", "sustain", "release_ms"] $ \name -> do
            refuses (tone ++ drops name steady) ("envelope." ++ name) "is required"
            refuses (tone ++ ladder ++ ["[filter.envelope]"] ++ drops name (drop 1 steady) ++ steady)
                ("filter.envelope." ++ name) "is required"

    it "names a field of the wrong type" $ do
        let numbers = [ (field, setting) | (field, _, setting) <- [s | (s, _, _) <- closed] ++ times ++ anyFinite ++ [tuning, feet] ]
        -- A value no other field has marks the one to replace.
        forM_ numbers $ \(field, setting) -> do
            let marker = 0.015625
                replace line = if show marker `isInfixOf` line then takeWhile (/= '=') line ++ "= \"1\"" else line
            refuses (map replace (written (setting marker))) field "must be a number (found string)"
        refuses (["[[oscillator]]", "waveform = 1"] ++ steady) "oscillator 1: waveform" "must be a string (found integer)"
        refuses (["[[noise]]", "color = true"] ++ steady) "noise 1: color" "must be a string (found boolean)"
        refuses (tone ++ ["[filter]", "kind = []", "cutoff_hz = 240"] ++ steady) "filter.kind" "must be a string (found array)"
        refuses (["mode = true"] ++ tone ++ steady) "mode" "must be a string (found boolean)"
        refuses (["filter = 1"] ++ tone ++ steady) "filter" "must be a table (found integer)"
        refuses (["envelope = 1"] ++ tone) "envelope" "must be a table (found integer)"
        refuses (tone ++ ladder ++ ["envelope = 1"] ++ steady) "filter.envelope" "must be a table (found integer)"
        refuses (["[oscillator]", "waveform = 'sine'"] ++ steady) "oscillator" "written [[oscillator]] (found table)"
        refuses (tone ++ ["[noise]", "color = 'pink'"] ++ steady) "noise" "written [[noise]] (found table)"
        refuses (tone ++ ["[formant]", "hz = 420", "q = 4"] ++ steady) "formant" "written [[formant]] (found table)"
        refuses (["formant = [{ hz = 420, q = 4 }, 420]"] ++ tone ++ steady) "formant 2" "must be a table (found integer)"
        refuses (["oscillator = [{ waveform = 'sine' }, 3]"] ++ steady) "oscillator 2" "must be a table (found integer)"

    it "names a field it does not know, at each level of the file" $ do
        let unknown = "is not a known field"
        refuses (["choke = 'hat'"] ++ tone ++ steady) "choke" unknown
        refuses (tone ++ ["mode = 'mono'"] ++ steady) "oscillator 1: mode" unknown
        refuses (tone ++ steady ++ ["[[formant]]", "hz = 420", "q = 4", "width = 1"]) "formant 1: width" unknown
        refuses (tone ++ steady ++ ["[[formants]]", "hz = 420", "q = 4"]) "formants" unknown
        refuses (tone ++ ["[[oscillator]]", "wavefrom = 'saw'"] ++ steady) "oscillator 2: wavefrom" unknown
        refuses (["[[noise]]", "color = 'pink'", "pan = 0"] ++ steady) "noise 1: pan" unknown
        refuses (tone ++ ladder ++ ["cutoff = 1"] ++ steady) "filter.cutoff" unknown
        refuses (tone ++ steady ++ ["hold_ms = 1"]) "envelope.hold_ms" unknown
        refuses (tone ++ ladder ++ ["[filter.envelope]", "attack = 1"] ++ steady) "filter.envelope.attack" unknown
        refuses (["\"two\\nlines\" = 1"] ++ tone ++ steady) "\"two\\nlines\"" unknown

    it "reads the controls of a level and a cutoff, and an empty table as none" $ do
        let level = "{ setting = 'level', from = 0.0, to = 0.8 }"
            cutoff = "{ setting = 'filter.cutoff_hz', from = 2400, to = 120 }"
            swept' = plain {ladderFilter = Just (LadderFilter 240 0 flat 0 0)}
        loads (tone ++ steady ++ ["[controls]"]) plain
        loads (["controls = {}"] ++ tone ++ steady) plain
        forM_ [0, 9, 127] $ \number ->
            loads (tone ++ steady ++ ["[controls]", "cc" ++ show number ++ " = " ++ level]) plain {instrumentControls = [Control number InstrumentLevel 0 0.8]}
        -- They come in the order of their numbers, however they are written.
        loads (tone ++ ladder ++ steady ++ ["[controls]", "cc100 = " ++ level, "cc20 = " ++ cutoff])
            swept' {instrumentControls = [Control 20 FilterCutoff 2400 120, Control 100 InstrumentLevel 0 0.8]}

    it "refuses any other controller, and what a control lacks or gets wrong" $ do
        let with line = tone ++ ladder ++ steady ++ ["[controls]", line]
            level = " = { setting = 'level', from = 0.0, to = 0.8 }"
        forM_ ["cc128", "cc07", "cc074", "CC74", "cc", "cc-1", "74", "cc1000"] $ \name -> refuses (with (name ++ level)) ("controls." ++ name) "is not a known field"
        refuses (with "cc74 = { setting = 'level', from = 0, to = 1, curve = 2 }") "controls.cc74.curve" "is not a known field"
        refuses (with "cc74 = { from = 0, to = 1 }") "controls.cc74.setting" "is required"
        refuses (with "cc74 = { setting = 'level', to = 1 }") "controls.cc74.from" "is required"
        refuses (with "cc74 = { setting = 'level', from = 1 }") "controls.cc74.to" "is required"
        refuses (with "cc74 = 'filter.cutoff'") "controls.cc74" "must be a table (found string)"
        refuses (["controls = 1"] ++ tone ++ steady) "controls" "must be a table (found integer)"
        refuses (with "cc74 = { setting = 1, from = 0, to = 1 }") "controls.cc74.setting" "must be a string (found integer)"
        forM_ ["filter.cutoff", "cutoff_hz", "Level", "pan", ""] $ \name ->
            refuses (with ("cc74 = { setting = '" ++ name ++ "', from = 0, to = 1 }")) "controls.cc74.setting"
                ("must be \"filter.cutoff_hz\" or \"level\" (found " ++ show name ++ ")")
        load (with ("cc74" ++ level) ++ ["cc74" ++ level]) >>= (`fails` (Just 13, Nothing, "cc74 is defined more than once"))

    it "refuses two controllers for one setting, and a cutoff without a filter" $ do
        let control setting = " = { setting = '" ++ setting ++ "', from = 1, to = 1 }"
            bright = " = { setting = 'filter.cutoff_hz', from = 100, to = 200 }"
        refuses (tone ++ steady ++ ["[controls]", "cc9" ++ control "level", "cc10" ++ control "level"]) "controls.cc10.setting" "is already moved by cc9"
        refuses (tone ++ ladder ++ steady ++ ["[controls]", "cc74" ++ bright, "cc1" ++ bright]) "controls.cc74.setting" "is already moved by cc1"
        refuses (tone ++ steady ++ ["[controls]", "cc74" ++ bright]) "controls.cc74.setting" "needs a [filter]"

    it "reads either mode" $
        forM_ [("poly", Poly), ("mono", Mono)] $ \(name, mode) ->
            loads (["mode = '" ++ name ++ "'"] ++ tone ++ steady) plain {instrumentMode = mode}

    it "names an unknown mode, waveform, color and kind" $ do
        refuses (["mode = 'Mono'"] ++ tone ++ steady) "mode" "must be \"poly\" or \"mono\" (found \"Mono\")"
        refuses (["[[oscillator]]", "waveform = 'triangle'"] ++ steady) "oscillator 1: waveform"
            "must be \"sine\" or \"saw\" or \"square\" (found \"triangle\")"
        refuses (["[[noise]]", "color = 'Pink'"] ++ steady) "noise 1: color" "must be \"white\" or \"pink\" (found \"Pink\")"
        refuses (tone ++ ["[filter]", "kind = 'comb'", "cutoff_hz = 240"] ++ steady) "filter.kind" "must be \"ladder\" (found \"comb\")"

    it "needs a source" $
        forM_ [steady, ["oscillator = []", "noise = []", "sample = []"] ++ steady, ["[[formant]]", "hz = 420", "q = 4"] ++ steady] $ \file ->
            load file >>= (`fails` (Nothing, Nothing, "has no source"))

    it "gives the line of broken TOML" $ do
        let broken = tone ++ ["level = = 1"] ++ steady
        load broken >>= (`fails` (Just 3, Nothing, "unexpected '='"))
        load (tone ++ steady ++ ["level = \"open"]) >>= (`fails` (Just 8, Nothing, ""))
        load (tone ++ ["level = 1", "level = 0.5"] ++ steady) >>= (`fails` (Just 4, Nothing, "level is defined more than once"))
        load (tone ++ steady ++ steady) >>= (`fails` (Just 8, Nothing, "envelope is defined more than once"))

    it "reads UTF-8, and refuses anything else" $ do
        let file = Text.pack (unlines (tone ++ steady))
        (_, result) <- loadBytes (Bytes.pack [0x23, 0xc3, 0xa9, 0x0a] <> file)
        result `shouldBe` Right plain
        forM_ [[0xff], [0xe9], [0xed, 0xa0, 0x80]] $ \bytes ->
            loadBytes (Bytes.pack (0x23 : bytes ++ [0x0a]) <> file) >>= (`fails` (Nothing, Nothing, "is not UTF-8 text"))

    it "reports a file that cannot be read" $ inTemporaryDirectory $ \directory -> do
        let failing path problem = do
                result <- loadInstrument path
                (path, result) `fails` (Nothing, Nothing, problem)
        failing (directory </> "missing.toml") "cannot be read: does not exist"
        failing directory "is not an ordinary file"
        failing "a\0b" "cannot be read: invalid argument"
        let locked = directory </> "locked.toml"
        Bytes.writeFile locked (Text.pack (unlines (tone ++ steady)))
        original <- getPermissions locked
        setPermissions locked emptyPermissions
        -- The superuser can read it all the same.
        canRead <- readable <$> getPermissions locked
        when (not canRead) $ failing locked "cannot be read: permission denied"
        setPermissions locked original
