module Main (main) where

import Akous
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Word (Word64)
import GHC.Float (castFloatToWord32)
import Test.Hspec

settings :: RenderSettings
settings = RenderSettings 48000 8 4 12345

sine :: Instrument
sine = Instrument [Oscillator Sine 8 0 1 0] [] Nothing (Envelope 0 0 1 0) 0 1 0

on :: Word64 -> Int -> Int -> Event
on frame key velocity = Event frame 1 (NoteOn key velocity)

off :: Word64 -> Int -> Event
off frame key = Event frame 1 (NoteOff key)

-- A bus that changes nothing below full scale.
plainBus :: MusicBus
plainBus = MusicBus Nothing Nothing Nothing 1 1

plain :: [Instrument] -> [Event] -> Music
plain instruments events = Music [Channel patch Nothing | patch <- instruments] [] events plainBus

silence :: Music
silence = plain [] []

noEffects :: Effects
noEffects = Effects [] [] 1

data Result = Result { heard :: [Float], clamped :: Bool, skipped :: Word64 } deriving (Eq, Show)

perform :: RenderSettings -> Music -> Effects -> [Int] -> IO Result
perform config music effects blocks = do
    result <- render config music effects blocks
    case result of
        Left err -> expectationFailure (show err) >> pure (Result [] False 0)
        Right rendering -> do
            let audio = renderedAudio rendering
            audioFrames audio `shouldBe` sum blocks
            output <- audioSamples audio
            length output `shouldBe` (2 * audioFrames audio)
            pure (Result output (outputClamped rendering) (skippedEffects rendering))

-- Exactly equal. Names the first difference, since comparing whole renders with
-- shouldBe spends minutes describing a failure.
same :: [Float] -> [Float] -> Expectation
same actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, castFloatToWord32 a /= castFloatToWord32 b]
        `shouldBe` []

sameResult :: Result -> Result -> Expectation
sameResult actual expected = do
    (clamped actual, skipped actual) `shouldBe` (clamped expected, skipped expected)
    same (heard actual) (heard expected)

-- One compressor on the music bus, and then on a group holding every instrument.
compressing :: Compressor -> Music -> [Music]
compressing compressor music =
    [ music {musicBus = plainBus {musicCompressor = Just compressor}}
    , music { musicChannels = [channel {channelGroup = Just 1} | channel <- musicChannels music]
            , musicGroups = [Group Nothing (Just compressor) Nothing] } ]

-- The plain sum of some instruments. The ceiling would hide what happens above
-- full scale, so render at an eighth of the level and scale back, both exact.
samples :: RenderSettings -> [Instrument] -> [Event] -> [Int] -> IO [Float]
samples config instruments events blocks = do
    let music = (plain instruments events) {musicBus = plainBus {musicLevel = 0.125}}
    result <- perform config music noEffects blocks
    maximum (0 : map abs (heard result)) `shouldSatisfy` (< 1)
    pure (map (* 8) (heard result))

left :: [Float] -> [Float]
left (l : _ : rest) = l : left rest
left _ = []

near :: [Float] -> [Float] -> Expectation
near actual expected = do
    length actual `shouldBe` length expected
    maximum (0 : zipWith (\a b -> abs (a - b)) actual expected) `shouldSatisfy` (< 1e-6)

measurePitch :: [Float] -> Double
measurePitch wave =
    let crossings = [ fromIntegral i - realToFrac a / (realToFrac b - realToFrac a)
                    | (i, a, b) <- zip3 [0 :: Int ..] wave (drop 1 wave), a <= 0, b > 0 ]
    in case crossings of
        first : rest -> fromIntegral (length rest) * 48000 / (foldl (\_ x -> x) first rest - first)
        [] -> 0

peak :: [Float] -> Double
peak = realToFrac . maximum . (0 :) . map abs

decibels :: Double -> Double
decibels x = 20 * logBase 10 x

-- A sine at a quarter of the sample rate, which repeats 0, 1, 0, -1.
quarterTone :: Int -> Instrument
quarterTone rate = sine {oscillators = [Oscillator Sine (8 * 440 * 4 / fromIntegral rate) 0 1 0]}

-- Seconds for the energy still to come to fall by 60 dB.
decayTime :: Int -> [Float] -> Double
decayTime rate tail' =
    let remaining = scanr1 (+) [realToFrac x * realToFrac x | x <- tail'] :: [Double]
    in case remaining of
        total : _ -> fromIntegral (length (takeWhile (> total * 1e-6) remaining)) / fromIntegral rate
        [] -> 0

-- Direct discrete Fourier transform at an integer bin of a periodic excerpt.
magnitude :: [Double] -> Int -> Double
magnitude wave bin =
    let step = 2 * pi * fromIntegral bin / fromIntegral (length wave)
        terms = zip wave [0 :: Int ..]
        re = sum [x * cos (step * fromIntegral i) | (x, i) <- terms]
        im = sum [x * sin (step * fromIntegral i) | (x, i) <- terms]
    in sqrt (re * re + im * im)

blocksOf :: Int -> Int -> [Int]
blocksOf size total
    | total <= 0 = []
    | otherwise = min size total : blocksOf size (total - size)

varying :: Int -> [Int] -> [Int]
varying total sizes
    | total == 0 = []
    | otherwise = case sizes of
        [] -> error "test block sizes exhausted"
        size : rest -> min size total : varying (total - min size total) rest

-- Decibels of gain reduction at the odd frames after a loud tone ends, seen
-- through a quiet one below the threshold.
recovery :: Int -> Compressor -> Word64 -> IO [(Int, Double)]
recovery rate compressor end = do
    let quiet = (quarterTone rate) {instrumentLevel = 0.05}
        music = (plain [quiet, quarterTone rate] [on 0 69 127, Event 0 2 (NoteOn 69 127), Event end 2 (NoteOff 69)])
            {musicBus = plainBus {musicCompressor = Just compressor}}
    output <- left . heard <$> perform settings {sampleRate = rate} music noEffects [4000]
    pure [ (frame, negate (decibels (realToFrac (abs x) / 0.05)))
         | (frame, x) <- zip [0 ..] output, odd frame, frame >= fromIntegral end ]

-- White noise, and nothing else.
hiss :: Instrument
hiss = sine {oscillators = [], noises = [Noise White 0.3]}

-- Neither sequence is the other, even moved by a frame or two.
unrelated :: [Float] -> [Float] -> Expectation
unrelated a b = forM_ [(a, b), (b, a)] $ \(earlier, later) ->
    forM_ [0 .. 2] $ \shift ->
        (take (length later - shift) later == drop shift earlier) `shouldBe` False

partitions :: Int -> [[Int]]
partitions total =
    [blocksOf 1 total, blocksOf 64 total, blocksOf 1021 total, varying total (cycle [7, 101, 1, 256])]

-- One instrument alone in a group.
grouping :: Group -> Instrument -> [Event] -> Music
grouping group patch events =
    (plain [patch] events) {musicChannels = [Channel patch (Just 1)], musicGroups = [group]}

-- Loud, dense music that uses every processor, with one instrument in no group.
wall :: Music
wall = Music
    { musicChannels = [Channel drone (Just 1), Channel drone {instrumentPan = 0.4} (Just 1), Channel sine Nothing]
    , musicGroups = [Group (Just 0.4) (Just (Compressor (-24) 4 5 250)) (Just (Reverb 0.35 1.5))]
    , musicEvents = [ on 0 45 127, on 63 52 127, Event 64 2 (NoteOn 57 127), Event 65 3 (NoteOn 33 127)
                    , off 3000 45, Event 4001 2 (NoteOff 57) ]
    , musicBus = defaultMusicBus
    }
  where
    drone = Instrument [Oscillator Saw 8 (-4) 0.7 (-0.6), Oscillator Saw 8 5 0.7 0.6] [Noise Pink 0.1]
        (Just (LadderFilter 900 0.3 (Envelope 3 50 0.7 20) 2 1)) (Envelope 5 30 0.8 15) 0.2 1 (-0.1)

strikes :: Effects
strikes = Effects [pick]
    [ Trigger 100 1 69 127 0.4 (-0.5) 5, Trigger 1023 1 76 100 0.4 0.5 20
    , Trigger 1023 1 81 90 0.3 0 1, Trigger 4096 1 60 127 0.4 0 30 ] 0.8
  where
    pick = Instrument [Oscillator Square 8 0 0.5 0] [Noise White 0.3] Nothing (Envelope 0 20 0.2 10) 0.3 0.8 0

main :: IO ()
main = hspec $ do
    describe "synthesized voices" $ do
        it "plays a sine at the expected pitch, footage and detune within one cent" $
            forM_ [(8, 0, 440), (16, 0, 220), (4, 25, 880 * 2 ** (25 / 1200))] $
                \(feet, cents, expected) -> do
                    let patch = sine {oscillators = [Oscillator Sine feet cents 1 0]}
                    wave <- left <$> samples settings [patch] [on 0 69 127] [48000]
                    let errorCents = 1200 * logBase 2 (measurePitch wave / expected)
                    abs errorCents `shouldSatisfy` (< 1)

        it "starts notes at their specified frames on both sides of a block boundary" $
            forM_ [63, 64, 65] $ \frame -> do
                wave <- left <$> samples settings [sine] [on frame 69 127] [64, 64]
                take (fromIntegral frame + 1) wave `shouldSatisfy` all (== 0)
                wave !! (fromIntegral frame + 1) `shouldSatisfy` (/= 0)

        it "holds a note and releases to silence at its release time" $ do
            let patch = sine {amplitudeEnvelope = Envelope 5 10 0.5 10}
            wave <- left <$> samples settings [patch] [on 0 69 127, off 2400 69] [3400]
            maximum (map abs (take 800 (drop 1200 wave))) `shouldSatisfy` (> 0.49)
            maximum (map abs (take 400 (drop 2400 wave))) `shouldSatisfy` (> 0.3)
            drop 2880 wave `shouldSatisfy` all (== 0)

        it "follows envelope times that are not whole frames exactly" $ do
            let config = settings {sampleRate = 44100}
                patch = sine {amplitudeEnvelope = Envelope 0.1 0.3 0.5 0.2}
                (attack, decay, release) = (4.41, 13.23, 8.82) :: (Double, Double, Double)
                held age
                    | age < attack = age / attack
                    | age < attack + decay = 1 - 0.5 * (age - attack) / decay
                    | otherwise = 0.5
                level end frame
                    | frame < end = held frame
                    | otherwise = held end * max 0 (1 - (frame - end) / release)
            -- Released during the attack, the decay and the sustain.
            forM_ [3, 10, 40] $ \end -> do
                output <- left <$> samples config [patch] [on 0 105 127, off end 105] [60]
                near output [ realToFrac (level (fromIntegral end) (fromIntegral i) * sin (2 * pi * 3520 * fromIntegral i / 44100))
                            | i <- [0 .. 59 :: Int] ]

        it "band-limits saw and square at 1760 Hz below 10 kHz" $
            forM_ [Saw, Square] $ \shape -> do
                let patch = sine {oscillators = [Oscillator shape 8 0 1 0]}
                wave <- map realToFrac . left <$> samples settings [patch] [on 0 93 127] [1200]
                let fundamental = magnitude wave 44
                    unwanted = [magnitude wave bin | bin <- [0..249], bin == 0 || bin `mod` 44 /= 0]
                fundamental `shouldSatisfy` (> 100)
                maximum unwanted / fundamental `shouldSatisfy` (<= 0.01)
                let second = magnitude wave 88 / fundamental
                    third = magnitude wave 132 / fundamental
                third `shouldSatisfy` (\x -> x > 0.32 && x < 0.34)
                case shape of
                    Saw -> second `shouldSatisfy` (\x -> x > 0.49 && x < 0.51)
                    Square -> second `shouldSatisfy` (< 0.01)
                    Sine -> expectationFailure "unexpected sine in band-limit test"

        it "applies source pan, then instrument drive, level and pan after summing notes" $ do
            let patch = sine {oscillators = [Oscillator Sine 8 0 1 (-1)],
                              instrumentDrive = 0.5, instrumentLevel = 0.3, instrumentPan = 0.5}
                expectedInput = 2 * sin (2 * pi * 440 / 48000) :: Double
                driven = expectedInput + 0.5 * (tanh (5.5 * expectedInput) - expectedInput)
            wave <- samples settings [patch] [on 0 69 127, on 0 69 127] [2]
            near wave [0, 0, realToFrac (0.15 * driven), 0]

        it "opens the ladder cutoff with its envelope and velocity" $ do
            let filt = LadderFilter 150 0.2 (Envelope 0 20 0 10) 4 2
                patch = sine {ladderFilter = Just filt}
                fixed = patch {ladderFilter = Just filt {envelopeOctaves = 0, velocityOctaves = 0}}
            modulated <- left <$> samples settings [patch] [on 0 81 127] [2000]
            constant <- left <$> samples settings [fixed] [on 0 81 127] [2000]
            maximum (map abs (take 500 modulated)) `shouldSatisfy` (> 0.1)
            maximum (map abs (drop 1000 constant)) `shouldSatisfy` (< 0.01)
            let velocityOnly = patch {ladderFilter = Just filt {envelopeOctaves = 0}}
            velocityWave <- left <$> samples settings [velocityOnly] [on 0 81 127] [2000]
            maximum (map abs (drop 1000 velocityWave)) `shouldSatisfy` (> 0.02)
            maximum (map abs (take 500 modulated)) `shouldSatisfy`
                (> 2 * maximum (map abs (take 500 velocityWave)))

        it "settles at maximum ladder resonance for a sustained note at cutoff" $ do
            let patch = sine {ladderFilter = Just (LadderFilter 440 1 (Envelope 0 0 1 0) 0 0)}
            wave <- left <$> samples settings [patch] [on 0 69 127] [96000]
            wave `shouldSatisfy` all (\x -> not (isNaN x || isInfinite x))
            let first = peak (take 24000 (drop 24000 wave))
                lastWindow = peak (drop 72000 wave)
            first `shouldSatisfy` (\x -> x > 1 && x < 6)
            abs (lastWindow - first) `shouldSatisfy` (< 0.01)
            peak wave `shouldSatisfy` (< 6)

        it "gives consecutive noise notes distinct sequences even with seeds zero and one" $
            forM_ [0, 1] $ \seed -> do
                let config = settings {voiceCount = 1, noiseSeed = seed}
                    patch = sine {oscillators = [], noises = [Noise White 1]}
                wave <- left <$> samples config [patch] [on 0 69 127, on 256 69 127, on 512 69 127] [768]
                let a = take 256 wave
                    b = take 256 (drop 256 wave)
                    c = drop 512 wave
                forM_ [(a, b), (a, c), (b, c), (b, a), (c, a), (c, b)] $ \(earlier, later) ->
                    forM_ [0..2] $ \shift ->
                        (take (256 - shift) later == drop shift earlier) `shouldBe` False

    describe "event order and voice limits" $ do
        it "releases a chord member without ending the others or affecting another channel" $ do
            let events = [on 0 69 127, on 0 72 127, Event 0 2 (NoteOn 69 127), off 100 69]
            actual <- samples settings [sine, sine] events [400]
            expected <- samples settings [sine, sine] (drop 1 events) [400]
            near (drop 200 actual) (drop 200 expected)

        it "releases overlapping notes on the same key in FIFO order" $ do
            actual <- samples settings [sine] [on 0 69 127, on 19 69 64, off 60 69, off 120 69] [160]
            second <- samples settings [sine] [on 19 69 64, off 120 69] [160]
            near (drop 120 actual) (drop 120 second)
            drop 240 actual `shouldSatisfy` all (== 0)

        it "consumes note-offs for stolen notes before matching surviving notes" $ do
            let config = settings {voiceCount = 1}
            actual <- samples config [sine] [on 0 69 127, on 10 69 64, off 20 69, off 30 72, off 40 69] [60]
            survivor <- samples config [sine] [on 10 69 64, off 40 69] [60]
            near (drop 20 actual) (drop 20 survivor)
            drop 80 actual `shouldSatisfy` all (== 0)

        it "processes events sharing a frame in list order" $ do
            silent <- samples settings [sine] [on 0 69 127, off 0 69] [20]
            audible <- samples settings [sine] [off 0 69, on 0 69 127] [20]
            silent `shouldSatisfy` all (== 0)
            audible `shouldSatisfy` any (/= 0)

        it "steals the quietest releasing voice rather than an older held voice" $ do
            let config = settings {voiceCount = 3}
                patch = sine {amplitudeEnvelope = Envelope 0 0 1 100}
                held = on 0 69 127
                loud = on 11 72 127
                quiet = on 21 76 64
                new = on 110 79 127
            actual <- samples config [patch] [held, loud, quiet, off 50 72, off 60 76, new] [400]
            expected <- samples config [patch] [held, loud, off 50 72, new] [400]
            near (drop 220 actual) (drop 220 expected)

        it "accounts for oscillator and noise source gains when stealing between instruments" $ do
            let config = settings {voiceCount = 2}
                gainPatch level = sine {oscillators = [Oscillator Sine 8 0 level 0]}
                noisePatch level = sine {oscillators = [], noises = [Noise White level]}
                released patch = patch {amplitudeEnvelope = Envelope 0 0 1 1000}
                events = [on 0 69 100, Event 0 2 (NoteOn 72 127),
                          off 20 69, Event 20 2 (NoteOff 72), on 40 76 127]
            forM_ [(gainPatch 1, gainPatch 0.01), (noisePatch 1, noisePatch 0.01)] $
                \(loud, quiet) -> do
                    let loudPatch = released loud
                        quietPatch = released quiet
                    actual <- samples config [loudPatch, quietPatch] events [400]
                    expected <- samples config {voiceCount = 3}
                        [loudPatch, quietPatch {instrumentLevel = 0}] events [400]
                    near (drop 80 actual) (drop 80 expected)

        it "steals the oldest held voice even when another is quieter" $ do
            let config = settings {voiceCount = 2}
            actual <- samples config [sine] [on 0 69 127, on 10 72 10, on 40 76 127] [200]
            expected <- samples config [sine] [on 10 72 10, on 40 76 127] [200]
            near (drop 80 actual) (drop 80 expected)

    describe "rendering" $ do
        it "is bit-identical with mixed oscillators, noise, filters and drive at all block sizes" $ do
            let patch = Instrument [Oscillator Saw 16 (-4) 0.5 (-0.6), Oscillator Square 16 5 0.5 0.6]
                            [Noise Pink 0.08, Noise White 0.09]
                            (Just (LadderFilter 240 0.35 (Envelope 3 50 0.7 20) 3 1))
                            (Envelope 5 30 0.8 15) 0.3 0.5 (-0.1)
                events = [on 0 69 127, on 63 72 90, off 64 69, on 65 76 80, off 1021 72, off 1022 76]
                total = 4085
            whole <- samples settings [patch] events [total]
            whole `shouldSatisfy` any (/= 0)
            forM_ [blocksOf 1 total, blocksOf 64 total, blocksOf 1021 total,
                   varying total (cycle [7, 101, 1, 256])] $ \blocks -> do
                split <- samples settings [patch] events blocks
                split `same` whole
            changed <- samples settings {noiseSeed = 99} [patch] events [total]
            changed `shouldNotBe` whole

        it "renders an empty score and zero frames" $ do
            samples settings [] [] [32] >>= (`shouldBe` replicate 64 0)
            samples settings [] [] [] >>= (`shouldBe` [])

        it "uses the chosen sample rate" $ do
            wave <- left <$> samples settings {sampleRate = 24000} [sine] [on 0 69 127] [2]
            near wave [0, realToFrac (sin (2 * pi * 440 / 24000 :: Double))]

    describe "groups" $ do
        it "drives the sum of a group's instruments and leaves the rest alone" $ do
            let events = [on 0 69 127, Event 0 2 (NoteOn 76 127)]
                quiet = sine {instrumentLevel = 0.3}
                driven = Group (Just 0.6) Nothing Nothing
                grouped members = (plain [quiet, quiet] events)
                    {musicChannels = [Channel quiet group | group <- members], musicGroups = [driven, driven]}
                run members = heard <$> perform settings (grouped members) noEffects [2000]
                only event member = heard <$> perform settings
                    (grouped member) {musicEvents = [event]} noEffects [2000]
            shared <- run [Just 1, Just 1]
            separate <- run [Just 1, Just 2]
            peak (zipWith (-) shared separate) `shouldSatisfy` (> 0.01)
            mixed <- run [Just 1, Nothing]
            inGroup <- only (events !! 0) [Just 1, Nothing]
            alone <- heard <$> perform settings (plain [quiet, quiet] (drop 1 events)) noEffects [2000]
            near mixed (zipWith (+) inGroup alone)

        it "gives each group its own settings" $ do
            let dense = Group (Just 0.8) (Just (Compressor (-30) 8 1 20)) (Just (Reverb 0.6 0.4))
                light = Group (Just 0.2) (Just (Compressor (-10) 2 5 100)) (Just (Reverb 0.3 0.1))
                quiet = sine {instrumentLevel = 0.4}
                run music = heard <$> perform settings music noEffects [9600]
            both <- run (plain [quiet, quiet] [on 0 57 127, Event 0 2 (NoteOn 76 127), off 4800 57])
                { musicChannels = [Channel quiet (Just 1), Channel quiet (Just 2)]
                , musicGroups = [dense, light] }
            first <- run (grouping dense quiet [on 0 57 127, off 4800 57])
            second <- run (grouping light quiet [on 0 76 127])
            near both (zipWith (+) first second)

        it "leaves the signal unchanged when every processor is left out" $ do
            let events = [on 0 57 127, off 1000 57]
                patch = sine {instrumentDrive = 0.4, instrumentPan = 0.3}
                grouped = (plain [patch] events)
                    {musicChannels = [Channel patch (Just 1)], musicGroups = [Group Nothing Nothing Nothing]}
            bare <- perform settings (plain [patch] events) noEffects [2000]
            perform settings grouped noEffects [2000] >>= (`sameResult` bare)
            perform settings grouped { musicGroups = [Group (Just 0) Nothing Nothing]
                                     , musicBus = plainBus {musicSaturation = Just 0} } noEffects [2000]
                >>= (`sameResult` bare)

        it "drives before compressing" $ do
            let level = 0.1
                driven = level + 0.8 * (tanh (8.2 * level) - level) :: Double
                compressor = Compressor (-20) 4 1 50
                music = grouping (Group (Just 0.8) (Just compressor) Nothing)
                    sine {instrumentLevel = level} [on 0 69 127]
            output <- left . heard <$> perform settings music noEffects [24000]
            decibels (peak (drop 12000 output)) `shouldSatisfy`
                (\x -> abs (x - (-20 + (decibels driven + 20) / 4)) < 0.1)

    describe "compression" $ do
        it "settles a steady tone at the level its ratio predicts" $
            forM_ [ (key, threshold, amount, attack, release)
                  | key <- [21, 69, 100], (threshold, amount) <- [(-20, 4), (-40, 2), (-6, 20), (-30, 1)]
                  , (attack, release) <- [(0, 0), (5, 250), (50, 1)] ] $
                \(key, threshold, amount, attack, release) -> do
                    let compressor = Compressor threshold amount attack release
                        predicted = threshold - threshold / amount
                    forM_ (compressing compressor (plain [sine] [on 0 key 127])) $ \music -> do
                        output <- left . heard <$> perform settings music noEffects [28800]
                        decibels (peak (drop 24000 output)) `shouldSatisfy` (\x -> abs (x - predicted) < 0.5)

        it "turns both channels down together, at the speed of its attack" $
            forM_ [1, 20] $ \attack -> do
                -- The left channel alone would stay below the threshold.
                let music = plain [sine {instrumentPan = 0.75}] [on 0 100 127]
                    compressor = Compressor (-6) 4 attack 250
                    average = sum . map (realToFrac . abs) :: [Float] -> Double
                    nearby frame = take 96 . drop (frame - 48)
                dry <- heard <$> perform settings music noEffects [9600]
                forM_ (compressing compressor music) $ \compressed -> do
                    output <- heard <$> perform settings compressed noEffects [9600]
                    forM_ [left, left . drop 1] $ \side ->
                        forM_ [240, 480, 960, 9000] $ \frame -> do
                            let gain = average (nearby frame (side output)) / average (nearby frame (side dry))
                                predicted = -4.5 * (1 - exp (-(fromIntegral frame / 48) / attack))
                            abs (decibels gain - predicted) `shouldSatisfy` (< 0.1)

        it "recovers from a loud tone at the speed of its release" $
            forM_ [20, 100] $ \release -> do
                -- A quiet tone, below the threshold, shows the gain after a loud one ends.
                let quiet = sine {instrumentLevel = 0.1}
                    struck = [Event 0 2 (NoteOn 69 127), Event 9600 2 (NoteOff 69)]
                    music = plain [quiet, sine] (on 0 100 127 : struck)
                    compressor = Compressor (-12) 4 1 release
                    average = sum . map (realToFrac . abs) :: [Float] -> Double
                    nearby frame = take 96 . drop (9600 + frame - 48) . left . heard
                    loudest = decibels 1.1
                dry <- perform settings (plain [quiet] [on 0 100 127]) noEffects [19200]
                forM_ (compressing compressor music) $ \compressed -> do
                    output <- perform settings compressed noEffects [19200]
                    forM_ [600, 1800, 2400, 3600, 6000] $ \frame -> do
                        -- The peak is held for 25 ms, and up to one 1.7 ms bin more.
                        let releasing = max 0 (fromIntegral frame - 1240) / 48
                            predicted = -0.75 * (loudest + 12) * exp (-releasing / release)
                            gain = average (nearby frame output) / average (nearby frame dry)
                        abs (decibels gain - predicted) `shouldSatisfy` (< 0.4)

        it "follows attack and release times that are not whole frames exactly" $ do
            let config = settings {sampleRate = 44100}
                compressor = Compressor (-20) 4 0.05 0.2
                attacked i = 10 ** (-15 * (1 - exp (-(fromIntegral i / 2.205))) / 20) :: Double
            forM_ (compressing compressor (plain [quarterTone 44100] [on 0 69 127])) $ \music -> do
                output <- left . heard <$> perform config music noEffects [12]
                near output [ if even i then 0 else realToFrac (if i `mod` 4 == 1 then attacked i else negate (attacked i))
                            | i <- [0 .. 11 :: Int] ]
            reductions <- recovery 44100 compressor 2000
            let falling = [ later / earlier | ((_, earlier), (_, later)) <- zip reductions (drop 1 reductions)
                          , earlier < 14, later > 0.5 ]
            length falling `shouldSatisfy` (> 5)
            falling `shouldSatisfy` all (\x -> abs (x - exp (-(2 / 8.82))) < 1e-4)

        it "holds a peak for 25 ms, and at most a fifteenth of that more" $
            forM_ [8000, 44100] $ \rate -> do
                let window = 0.025 * fromIntegral rate :: Double
                -- End the peak at every place within one step of the window.
                forM_ [2000, 2002 .. 2080] $ \end -> do
                    reductions <- recovery rate (Compressor (-20) 4 0 0.2) end
                    let expired = [frame | (frame, reduction) <- reductions, reduction < 15]
                        held = fromIntegral (minimum (maxBound : expired) - (fromIntegral end - 1))
                    held `shouldSatisfy` (\x -> x >= window && x <= window * 16 / 15 + 16)

        it "keeps a steady gain through a tone as low as 20 Hz" $ do
            let low = sine {oscillators = [Oscillator Sine (8 * 440 / 20) 0 1 0]}
                bus = plainBus {musicCompressor = Just (Compressor (-20) 4 0 0)}
            dry <- heard <$> perform settings (plain [low] [on 0 69 127]) noEffects [9600]
            output <- heard <$> perform settings (plain [low] [on 0 69 127]) {musicBus = bus} noEffects [9600]
            near (drop 4800 output) (map (* realToFrac (10 ** (-15 / 20) :: Double)) (drop 4800 dry))

        it "leaves a tone below the threshold alone and recovers after a loud one" $ do
            let compressor = Compressor (-12) 8 1 20
                compressed = plainBus {musicCompressor = Just compressor}
                quiet = plain [sine] [on 0 69 25]
                loud = plain [sine, sine]
                    [on 0 69 25, Event 4800 2 (NoteOn 81 127), Event 9600 2 (NoteOff 81)]
            bare <- perform settings quiet noEffects [4800]
            perform settings quiet {musicBus = compressed} noEffects [4800] >>= (`sameResult` bare)
            output <- left . heard <$> perform settings loud {musicBus = compressed} noEffects [38400]
            peak (drop 33600 output) `shouldSatisfy` (\x -> abs (x - 25 / 127) < 0.001)

    describe "reverb" $ do
        it "rings on in stereo and falls by 60 dB in the decay time" $
            forM_ [(48000, 0.1), (48000, 0.5), (48000, 1.5), (24000, 0.4), (1000, 60)] $ \(rate, seconds) -> do
                let total = 4800 + round (seconds * 1.6 * fromIntegral rate)
                    run group = perform settings {sampleRate = rate} (grouping group hiss [on 0 69 127, off 4800 69]) noEffects [total]
                    checkTail output = do
                        let ringing = drop 9600 (heard output)
                        forM_ [left ringing, left (drop 1 ringing)] $ \side ->
                            decayTime rate side / seconds `shouldSatisfy` (\x -> x > 0.85 && x < 1.15)
                        peak (zipWith (-) (left ringing) (left (drop 1 ringing))) `shouldSatisfy` (> 0.01)
                run (Group Nothing Nothing (Just (Reverb 0.5 seconds))) >>= checkTail
                -- Compression comes first, so it cannot change how the tail decays.
                run (Group (Just 0.3) (Just (Compressor (-30) 4 0 10)) (Just (Reverb 1 seconds))) >>= checkTail

        it "stays silent without input even where its lines lose everything" $
            forM_ [1, 7, 1000] $ \rate -> do
                result <- perform settings {sampleRate = rate}
                    (grouping (Group Nothing Nothing (Just (Reverb 1 0.1))) sine []) noEffects [200]
                heard result `shouldSatisfy` all (== 0)

        it "weighs dry against reverb by its amount, and is only reverb at one" $ do
            let events = [on 0 69 127, off 2400 69]
                run amount = heard <$> perform settings
                    (grouping (Group Nothing Nothing (Just (Reverb amount 1))) hiss events) noEffects [9600]
            dry <- heard <$> perform settings (plain [hiss] events) noEffects [9600]
            wet <- run 1
            peak wet `shouldSatisfy` (\x -> x > 0.1 && x < 1)
            -- Nothing is heard until the first reflection arrives.
            take 400 dry `shouldSatisfy` any (/= 0)
            take 400 wet `shouldSatisfy` all (== 0)
            forM_ [0.25, 0.6] $ \amount -> do
                mixed <- run amount
                near mixed (zipWith (\d w -> d + realToFrac amount * (w - d)) dry wet)

        it "is about as loud as a broad sound fed to it" $
            forM_ [0.1, 0.8, 1.5] $ \seconds -> do
                let power = sum . map (\x -> realToFrac x * realToFrac x) . drop 144000 :: [Float] -> Double
                dry <- heard <$> perform settings (plain [hiss] [on 0 69 127]) noEffects [96000]
                wet <- heard <$> perform settings
                    (grouping (Group Nothing Nothing (Just (Reverb 1 seconds))) hiss [on 0 69 127]) noEffects [96000]
                abs (10 * logBase 10 (power wet / power dry)) `shouldSatisfy` (< 1.5)

        it "is dry at amount zero" $ do
            dry <- perform settings (plain [sine] [on 0 69 100]) noEffects [4000]
            perform settings (grouping (Group Nothing Nothing (Just (Reverb 0 2))) sine [on 0 69 100])
                noEffects [4000] >>= (`sameResult` dry)

    describe "music bus" $ do
        it "saturates, then softens the top end" $ do
            let tone key = plain [sine {instrumentLevel = 0.5}] [on 0 key 127]
                level bus key = peak . drop 4800 . left . heard <$>
                    perform settings (tone key) {musicBus = bus} noEffects [9600]
                softened hz = plainBus {musicTopHz = Just hz}
            forM_ [0.4, 1] $ \amount -> do
                saturated <- level plainBus {musicSaturation = Just amount} 45
                abs (saturated - (0.5 + amount * (tanh (0.5 + 4.5 * amount) - 0.5))) `shouldSatisfy` (< 0.001)
            forM_ [(1760, [45, 93, 117], [0, -3.01, -25.31]), (440, [21, 69, 81, 93], [0, -3.01, -12.32, -24.18])] $
                \(hz, keys, expected) -> do
                    levels <- mapM (level (softened hz)) keys
                    let relative = map (subtract (decibels 0.5) . decibels) levels
                    zipWith (\a b -> abs (a - b)) relative expected `shouldSatisfy` all (< 0.1)
            slower <- left . heard <$> perform settings {sampleRate = 24000}
                (tone 93) {musicBus = softened 1760} noEffects [9600]
            abs (decibels (peak (drop 4800 slower) / 0.5) + 3.01) `shouldSatisfy` (< 0.1)
            -- Saturation makes this tone nearly square before its top end is lost.
            -- Softened first, it would be saturated back up to about 0.4.
            both <- left . heard <$> perform settings
                (tone 93) {musicBus = (softened 500) {musicSaturation = Just 1}} noEffects [6000]
            peak (drop 4800 both) `shouldSatisfy` (< 0.15)

        it "compresses before saturating" $ do
            let bus = plainBus {musicCompressor = Just (Compressor (-18) 4 1 50), musicSaturation = Just 0.5}
                compressed = 10 ** (-13.5 / 20) :: Double
                predicted = compressed + 0.5 * (tanh (5.5 * compressed) - compressed)
            output <- left . heard <$> perform settings (plain [sine] [on 0 69 127]) {musicBus = bus} noEffects [9600]
            abs (peak (drop 4800 output) - predicted) `shouldSatisfy` (< 0.001)

        it "takes in grouped and ungrouped instruments alike" $ do
            let quiet = sine {instrumentLevel = 0.6}
                run membership = heard <$> perform settings
                    (plain [quiet, quiet] [on 0 57 127, Event 0 2 (NoteOn 76 127)])
                        { musicChannels = map (Channel quiet) membership
                        , musicGroups = [Group Nothing Nothing Nothing], musicBus = defaultMusicBus }
                    noEffects [4800]
            neither <- run [Nothing, Nothing]
            forM_ [[Just 1, Nothing], [Just 1, Just 1]] $ \membership -> run membership >>= (`near` neither)

        it "has the documented defaults" $
            defaultMusicBus `shouldBe` MusicBus (Just (Compressor (-18) 4 10 250)) (Just 0.3) (Just 6000) 1 0.5

        it "scales music below the ceiling by its level and leaves effects unchanged" $ do
            let music level = wall {musicBus = defaultMusicBus {musicLevel = level, musicCeiling = 1}}
                run level effects = heard <$> perform settings (music level) effects [9600]
            half <- run 0.5 noEffects
            quarter <- run 0.25 noEffects
            peak half `shouldSatisfy` (\x -> x > 0.05 && x < 0.9)
            near (map (* 2) quarter) half
            halfBoth <- run 0.5 strikes
            quarterBoth <- run 0.25 strikes
            near (zipWith (-) halfBoth half) (zipWith (-) quarterBoth quarter)
            let soft bus = heard <$> perform settings
                    (plain [sine {instrumentLevel = 0.2}] [on 0 69 127]) {musicBus = bus} noEffects [2000]
            unchanged <- soft plainBus
            soft plainBus {musicLevel = 4} >>= (`same` map (* 4) unchanged)

        it "never exceeds the ceiling" $
            forM_ [ bus {musicLevel = 4, musicCeiling = ceiling'}
                  | bus <- [plainBus, defaultMusicBus], ceiling' <- [0, 0.1, 0.6, 1] ] $ \bus -> do
                result <- perform settings wall {musicBus = bus} noEffects [4800]
                peak (heard result) `shouldSatisfy` (<= musicCeiling bus)
                peak (heard result) `shouldSatisfy` (>= musicCeiling bus * 0.9999)
                clamped result `shouldBe` False

    describe "effects" $ do
        it "pass through untouched by the music's processing" $ do
            let run music effects = perform settings music effects [9600]
            both <- run wall strikes
            music <- run wall noEffects
            effects <- run silence strikes
            let open = plainBus {musicCompressor = musicCompressor defaultMusicBus, musicLevel = 0.25}
                steady = peak . drop 9600 . heard
            compressed <- run wall {musicBus = open} noEffects
            uncompressed <- run wall {musicBus = open {musicCompressor = Nothing}} noEffects
            steady uncompressed `shouldSatisfy` (> 1.5 * steady compressed)
            clamped both `shouldBe` False
            peak (heard effects) `shouldSatisfy` (> 0.1)
            near (zipWith (-) (heard both) (heard music)) (heard effects)

        it "cannot disturb the music by overflowing their voices" $ do
            let config = settings {effectVoiceCount = 2, voiceCount = 4}
                burst = strikes {effectTriggers =
                    [Trigger frame 1 (60 + key) 127 0.1 0 50 | frame <- [100, 200], key <- [0 .. 4]]}
            both <- perform config wall burst [4800]
            music <- perform config wall noEffects [4800]
            effects <- perform config silence burst [4800]
            near (zipWith (-) (heard both) (heard effects)) (heard music)
            map skipped [both, music, effects] `shouldBe` [8, 0, 8]

        it "keep their voices when the music overflows its own" $ do
            let config = settings {voiceCount = 1}
                busy = plain [sine {instrumentLevel = 0.2}] [on (50 * n) (60 + fromIntegral n) 127 | n <- [0 .. 40]]
            both <- perform config busy strikes [6000]
            music <- perform config busy noEffects [6000]
            effects <- perform config silence strikes [6000]
            near (zipWith (-) (heard both) (heard music)) (heard effects)

        it "each have their own noise, whatever the music does and whichever are skipped" $
            forM_ [0, 1] $ \seed -> do
                let run voices music triggers = left . heard <$> perform
                        settings {noiseSeed = seed, effectVoiceCount = voices} music (Effects [hiss] triggers 1) [2300]
                    burst frame = Trigger frame 1 69 127 1 0 (256 / 48)
                    from frame = take 256 . drop frame
                    long = (burst 0) {triggerHoldMs = 20}
                consecutive <- run 1 silence [burst 0, burst 256, burst 512]
                unrelated (from 0 consecutive) (from 256 consecutive)
                unrelated (from 0 consecutive) (from 512 consecutive)
                unrelated (from 256 consecutive) (from 512 consecutive)
                note <- run 1 (plain [hiss] [on 0 69 127]) []
                unrelated (from 0 consecutive) (from 0 note)
                played <- run 2 silence [long, burst 100, burst 2000]
                skipping <- run 1 silence [long, burst 100, burst 2000]
                from 100 played `shouldNotBe` from 100 skipping
                from 2000 skipping `same` from 2000 played

        it "gives the last voice to the first trigger in the list at every block size" $ do
            let config = settings {effectVoiceCount = 2}
                playing = Trigger 0 1 57 127 0.3 0 100
                first = Trigger 100 1 69 127 0.3 (-1) 100
                second = Trigger 100 1 76 127 0.3 1 100
                run triggers = perform config silence (Effects [sine] triggers 1)
            expected <- run [playing, first] [1000]
            forM_ (partitions 1000) $ \blocks ->
                run [playing, first, second] blocks >>= (`sameResult` expected {skipped = 1})
            other <- run [playing, second, first] [1000]
            heard other `shouldNotBe` heard expected

        it "start at exactly their frame, end after hold and release, and free their voice" $ do
            let config = settings {effectVoiceCount = 1}
                sustained release = sine {amplitudeEnvelope = Envelope 0 0 1 release}
                run release triggers = perform config silence (Effects [sustained release] triggers 1) [3000]
                strike frame = Trigger frame 1 69 127 1 0 10
            forM_ [(0, 480), (10, 960)] $ \(release, frames) -> do
                once <- run release [strike 100]
                let output = left (heard once)
                take 101 output `shouldSatisfy` all (== 0)
                output !! 101 `shouldSatisfy` (/= 0)
                peak (take 100 (drop (frames - 10) output)) `shouldSatisfy` (> 0)
                drop (100 + frames) output `shouldSatisfy` all (== 0)
                early <- run release [strike 100, strike (99 + fromIntegral frames)]
                early `sameResult` once {skipped = 1}
                again <- run release [strike 100, strike (100 + fromIntegral frames)]
                skipped again `shouldBe` 0
                take 480 (drop (100 + frames) (left (heard again))) `same` take 480 (drop 100 output)

        it "round their hold time to the nearest frame" $ do
            let config = settings {sampleRate = 44100, effectVoiceCount = 1}
                run triggers = skipped <$> perform config silence (Effects [sine] triggers 1) [200]
            -- 44.1 frames and 30.87 frames.
            forM_ [(1, 44), (0.7, 31)] $ \(hold, frames) -> do
                let strike frame = Trigger frame 1 69 127 1 0 hold
                run [strike 10, strike (9 + frames)] >>= (`shouldBe` 1)
                run [strike 10, strike (10 + frames)] >>= (`shouldBe` 0)

        it "with no hold or release time are silent and keep no voice" $ do
            let config = settings {effectVoiceCount = 1}
                run triggers = perform config silence (Effects [sine] triggers 1) [600]
                next = Trigger 10 1 69 127 1 0 5
            alone <- run [next]
            run [Trigger 10 1 80 127 1 0 0, next] >>= (`sameResult` alone)

        it "each play their own key, velocity, level, pan and hold time" $ do
            let triggers = [Trigger 100 1 57 64 0.5 (-0.5) 5, Trigger 1000 1 81 100 0.8 0.25 8]
                tone frequency amplitude start frames = [ if i < start || i >= start + frames then 0
                    else amplitude * sin (2 * pi * frequency * fromIntegral (i - start) / 48000)
                    | i <- [0 .. 1999 :: Int] ] :: [Double]
                side low high = map realToFrac
                    (zipWith (+) (tone 220 (low * 0.5 * 64 / 127) 100 240) (tone 880 (high * 0.8 * 100 / 127) 1000 384))
            result <- perform settings silence (Effects [sine] triggers 1) [2000]
            near (left (heard result)) (side 1 0.75)
            near (left (drop 1 (heard result))) (take 1999 (side 0.5 1))

        it "each play the instrument they name" $ do
            let bright = sine {oscillators = [Oscillator Saw 4 0 0.5 0, Oscillator Square 8 0 0.2 0]}
                run instruments triggers = heard <$> perform settings silence (Effects instruments triggers 1) [2000]
                strike frame instrument = Trigger frame instrument 69 127 0.4 0 10
            both <- run [sine, bright] [strike 0 2, strike 300 1, strike 1200 2]
            sines <- run [sine] [strike 300 1]
            brights <- run [bright] [strike 0 1, strike 1200 1]
            near both (zipWith (+) sines brights)

        it "apply their own drive, level and pan, then the bus level" $ do
            let patch = sine {instrumentDrive = 0.5, instrumentLevel = 0.5}
                input = sin (2 * pi * 440 / 48000) :: Double
                driven = input + 0.5 * (tanh (5.5 * input) - input)
                triggers = [Trigger 0 1 69 127 0.5 (-0.5) 10, Trigger 0 1 69 127 0.25 1 10]
            result <- perform settings silence (Effects [patch] triggers 2) [2]
            near (heard result) [0, 0, realToFrac (0.5 * driven), realToFrac (0.5 * driven)]

    describe "output" $ do
        it "clamps to full scale and reports it only when needed" $ do
            let run level = perform settings silence
                    (Effects [sine] [Trigger 0 1 69 127 1 0 100] level) [2000]
            full <- run 1
            clamped full `shouldBe` False
            peak (heard full) `shouldSatisfy` (> 0.999)
            over <- run 2
            clamped over `shouldBe` True
            peak (heard over) `shouldBe` 1
            heard over `same` map (max (-1) . min 1 . (* 2)) (heard full)

        it "clamps music and effects that exceed full scale only together" $ do
            let quieter = sine {instrumentLevel = 0.7}
                music = plain [quieter] [on 0 69 127]
                effects = Effects [quieter] [Trigger 0 1 69 127 1 0 100] 1
                run m e = perform settings m e [2000]
            alone <- run music noEffects
            struck <- run silence effects
            both <- run music effects
            map clamped [alone, struck, both] `shouldBe` [False, False, True]
            let total = zipWith (+) (heard alone) (heard struck)
            (maximum total, minimum total) `shouldSatisfy` (\(hi, lo) -> hi > 1.3 && lo < -1.3)
            near (heard both) (map (max (-1) . min 1) total)

        it "is bit-identical at all block sizes with groups, both buses and effects" $ do
            let total = 6007
            whole <- perform settings wall strikes [total]
            heard whole `shouldSatisfy` any (/= 0)
            forM_ (partitions total) $ \blocks -> do
                split <- perform settings wall strikes blocks
                split `sameResult` whole

    describe "validation" $ do
        it "refuses invalid mixer and effect settings" $ do
            let nan = 0 / 0
                compressor = Compressor (-20) 4 5 250
                group g = grouping g sine []
                squeezed c = group (Group Nothing (Just c) Nothing)
                echoing v = group (Group Nothing Nothing (Just v))
                bus b = silence {musicBus = b}
                trigger = Trigger 5 1 69 127 1 0 10
                struck t = Effects [sine] [t] 1
                music =
                    [ (group (Group (Just 1.1) Nothing Nothing), "groupDrive")
                    , (squeezed compressor {thresholdDb = 1}, "groupCompressor.thresholdDb")
                    , (squeezed compressor {ratio = 0.5}, "groupCompressor.ratio")
                    , (squeezed compressor {ratio = 1 / 0}, "groupCompressor.ratio")
                    , (squeezed compressor {compressorAttackMs = -1}, "groupCompressor.compressorAttackMs")
                    , (squeezed compressor {compressorReleaseMs = nan}, "groupCompressor.compressorReleaseMs")
                    , (echoing (Reverb nan 1), "reverbAmount")
                    , (echoing (Reverb 0.5 0), "reverbDecaySeconds")
                    , (echoing (Reverb 0.5 61), "reverbDecaySeconds")
                    , ((plain [sine] []) {musicChannels = [Channel sine (Just 1)]}, "channelGroup")
                    , ((group (Group Nothing Nothing Nothing)) {musicChannels = [Channel sine (Just 0)]}, "channelGroup")
                    , (bus plainBus {musicCompressor = Just compressor {thresholdDb = -101}}, "musicCompressor.thresholdDb")
                    , (bus plainBus {musicCompressor = Just compressor {ratio = nan}}, "musicCompressor.ratio")
                    , (bus plainBus {musicCompressor = Just compressor {compressorAttackMs = nan}}, "musicCompressor.compressorAttackMs")
                    , (bus plainBus {musicCompressor = Just compressor {compressorReleaseMs = -1}}, "musicCompressor.compressorReleaseMs")
                    , (bus plainBus {musicSaturation = Just (-0.1)}, "musicSaturation")
                    , (bus plainBus {musicTopHz = Just 10}, "musicTopHz")
                    , (bus plainBus {musicLevel = 4.1}, "musicLevel")
                    , (bus plainBus {musicCeiling = 1.1}, "musicCeiling")
                    ]
                effects =
                    [ (Effects [sine {instrumentPan = 2}] [] 1, "instrumentPan")
                    , (Effects [sine] [trigger, trigger {triggerFrame = 4}] 1, "triggerFrame")
                    , (struck trigger {triggerInstrument = 2}, "triggerInstrument")
                    , (struck trigger {triggerInstrument = 0}, "triggerInstrument")
                    , (struck trigger {triggerKey = -1}, "triggerKey")
                    , (struck trigger {triggerVelocity = 128}, "triggerVelocity")
                    , (struck trigger {triggerLevel = nan}, "triggerLevel")
                    , (struck trigger {triggerPan = -1.1}, "triggerPan")
                    , (struck trigger {triggerHoldMs = 1 / 0}, "triggerHoldMs")
                    , (Effects [] [] (-1), "effectsLevel")
                    ]
            forM_ music $ \(input, field) -> render settings input noEffects [1] >>= refused field
            forM_ effects $ \(input, field) -> render settings silence input [1] >>= refused field
            render settings {effectVoiceCount = 0} silence noEffects [1] >>= refused "effectVoiceCount"
            render settings {sampleRate = 11025} silence {musicBus = defaultMusicBus} noEffects [1]
                >>= refused "musicTopHz"

        it "accepts exactly the documented ranges" $ do
            let compressor = Compressor (-20) 4 5 250
                filt = LadderFilter 240 0.2 (Envelope 0 0 1 0) 0 0
                patch change v = (settings, plain [change v] [], noEffects)
                group change v = (settings, grouping (change v) sine [], noEffects)
                bus change v = (settings, silence {musicBus = change v}, noEffects)
                struck change v = (settings, silence, Effects [sine] [change v] 1)
                trigger = Trigger 0 1 69 127 1 0 10
                accepts (config, music, effects) = do
                    result <- render config music effects [1]
                    either (expectationFailure . show) (const (pure ())) result
                refuses field (config, music, effects) = render config music effects [1] >>= refused field
                tiny = 1e-9
                ranges =
                    [ ("sustain", 0, 1, patch (\v -> sine {amplitudeEnvelope = Envelope 0 0 v 0}))
                    , ("oscillatorLevel", 0, 1, patch (\v -> sine {oscillators = [Oscillator Sine 8 0 v 0]}))
                    , ("oscillatorPan", -1, 1, patch (\v -> sine {oscillators = [Oscillator Sine 8 0 1 v]}))
                    , ("noiseLevel", 0, 1, patch (\v -> sine {noises = [Noise Pink v]}))
                    , ("resonance", 0, 1, patch (\v -> sine {ladderFilter = Just filt {resonance = v}}))
                    , ("cutoffHz", 20, 20000, patch (\v -> sine {ladderFilter = Just filt {cutoffHz = v}}))
                    , ("instrumentDrive", 0, 1, patch (\v -> sine {instrumentDrive = v}))
                    , ("instrumentLevel", 0, 1, patch (\v -> sine {instrumentLevel = v}))
                    , ("instrumentPan", -1, 1, patch (\v -> sine {instrumentPan = v}))
                    , ("groupDrive", 0, 1, group (\v -> Group (Just v) Nothing Nothing))
                    , ("thresholdDb", -100, 0, group (\v -> Group Nothing (Just compressor {thresholdDb = v}) Nothing))
                    , ("reverbAmount", 0, 1, group (\v -> Group Nothing Nothing (Just (Reverb v 1))))
                    , ("reverbDecaySeconds", 0.1, 60, group (\v -> Group Nothing Nothing (Just (Reverb 0.5 v))))
                    , ("musicSaturation", 0, 1, bus (\v -> plainBus {musicSaturation = Just v}))
                    , ("musicTopHz", 20, 20000, bus (\v -> plainBus {musicTopHz = Just v}))
                    , ("musicLevel", 0, 4, bus (\v -> plainBus {musicLevel = v}))
                    , ("musicCeiling", 0, 1, bus (\v -> plainBus {musicCeiling = v}))
                    , ("effectsLevel", 0, 4, \v -> (settings, silence, Effects [] [] v))
                    , ("triggerLevel", 0, 1, struck (\v -> trigger {triggerLevel = v}))
                    , ("triggerPan", -1, 1, struck (\v -> trigger {triggerPan = v})) ]
                keys =
                    [ ("key", \v -> (settings, plain [sine] [on 0 v 127], noEffects))
                    , ("key", \v -> (settings, plain [sine] [off 0 v], noEffects))
                    , ("velocity", \v -> (settings, plain [sine] [on 0 69 v], noEffects))
                    , ("triggerKey", struck (\v -> trigger {triggerKey = v}))
                    , ("triggerVelocity", struck (\v -> trigger {triggerVelocity = v})) ]
            forM_ ranges $ \(field, low, high, input) -> do
                mapM_ (accepts . input) [low, high]
                mapM_ (refuses field . input) [low - tiny, high + tiny]
            forM_ keys $ \(field, input) -> do
                mapM_ (accepts . input) [0, 127]
                mapM_ (refuses field . input) [-1, 128]
            let ratioOf v = group (\x -> Group Nothing (Just compressor {ratio = x}) Nothing) v
                slowTop hz = (settings {sampleRate = 8000}, silence {musicBus = plainBus {musicTopHz = Just hz}}, noEffects)
            accepts (ratioOf 1)
            refuses "ratio" (ratioOf (1 - tiny))
            accepts (slowTop 3999)
            refuses "musicTopHz" (slowTop 4000)

        it "reports a core too large to allocate, after refusing invalid fields" $
            forM_ [settings {voiceCount = maxBound}, settings {effectVoiceCount = maxBound}] $ \huge -> do
                render huge silence noEffects [1] >>= refused "allocation"
                render huge silence {musicBus = plainBus {musicLevel = -1}} noEffects [1] >>= refused "musicLevel"

        it "refuses non-finite settings, negative time, bad cutoff and unordered events" $ do
            let filt = LadderFilter 240 0.2 (Envelope 0 0 1 0) 0 0
                invalid =
                    [ (sine {instrumentLevel = 0 / 0}, "instrumentLevel")
                    , (sine {oscillators = [Oscillator Saw 8 (1 / 0) 1 0]}, "detuneCents")
                    , (sine {amplitudeEnvelope = Envelope (-1) 0 1 0}, "attackMs")
                    , (sine {ladderFilter = Just filt {cutoffHz = 10}}, "cutoffHz")
                    , (sine {ladderFilter = Just filt {cutoffHz = 22000}}, "cutoffHz")
                    , (sine {ladderFilter = Just filt {filterEnvelope = Envelope 0 0 1 (-1)}}, "releaseMs")
                    , (sine {ladderFilter = Just filt {envelopeOctaves = 0 / 0}}, "envelopeOctaves")
                    ]
            forM_ invalid $ \(patch, field) ->
                render settings (plain [patch] []) noEffects [1] >>= refused field
            render settings (plain [sine] [on 1 69 127, on 0 69 127]) noEffects [2] >>= refused "eventFrame"
            render settings (plain [sine] [Event 0 2 (NoteOn 69 127)]) noEffects [2] >>= refused "eventChannel"
            render settings (plain [sine] [on 0 128 127]) noEffects [2] >>= refused "key"
            render settings (plain [sine] [on 0 69 128]) noEffects [2] >>= refused "velocity"
            render settings (plain [sine] []) noEffects [0] >>= refused "block length"
            render settings {voiceCount = 0} (plain [sine] []) noEffects [1] >>= refused "voiceCount"

refused :: String -> Either RenderError Rendering -> Expectation
refused field result = case result of
    Left (RenderError message) -> message `shouldSatisfy` isInfixOf field
    Right _ -> expectationFailure ("Accepted invalid " ++ field)
