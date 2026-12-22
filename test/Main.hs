module Main (main) where

import Akous
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Word (Word64)
import GHC.Float (castFloatToWord32)
import Test.Hspec

settings :: RenderSettings
settings = RenderSettings 48000 8 12345

sine :: Instrument
sine = Instrument [Oscillator Sine 8 0 1 0] [] Nothing (Envelope 0 0 1 0) 0 1 0

on :: Word64 -> Int -> Int -> Event
on frame key velocity = Event frame 1 (NoteOn key velocity)

off :: Word64 -> Int -> Event
off frame key = Event frame 1 (NoteOff key)

samples :: RenderSettings -> [Instrument] -> [Event] -> [Int] -> IO [Float]
samples config instruments events blocks = do
    result <- render config instruments events blocks
    case result of
        Left err -> expectationFailure (show err) >> pure []
        Right audio -> do
            audioFrames audio `shouldBe` sum blocks
            wave <- audioSamples audio
            length wave `shouldBe` (2 * audioFrames audio)
            pure wave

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
                peak = maximum . map abs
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
                map castFloatToWord32 split `shouldBe` map castFloatToWord32 whole
            changed <- samples settings {noiseSeed = 99} [patch] events [total]
            changed `shouldNotBe` whole

        it "renders an empty score and zero frames" $ do
            samples settings [] [] [32] >>= (`shouldBe` replicate 64 0)
            samples settings [] [] [] >>= (`shouldBe` [])

        it "uses the chosen sample rate" $ do
            wave <- left <$> samples settings {sampleRate = 24000} [sine] [on 0 69 127] [2]
            near wave [0, realToFrac (sin (2 * pi * 440 / 24000 :: Double))]

    describe "validation" $ do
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
                render settings [patch] [] [1] >>= refused field
            render settings [sine] [on 1 69 127, on 0 69 127] [2] >>= refused "eventFrame"
            render settings [sine] [Event 0 2 (NoteOn 69 127)] [2] >>= refused "eventChannel"
            render settings [sine] [on 0 128 127] [2] >>= refused "key"
            render settings [sine] [on 0 69 128] [2] >>= refused "velocity"
            render settings [sine] [] [0] >>= refused "block length"
            render settings {voiceCount = 0} [sine] [] [1] >>= refused "voiceCount"

refused :: String -> Either RenderError Audio -> Expectation
refused field result = case result of
    Left (RenderError message) -> message `shouldSatisfy` isInfixOf field
    Right _ -> expectationFailure ("Accepted invalid " ++ field)
