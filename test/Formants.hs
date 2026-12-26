module Formants (spec) where

import Akous
import Control.Monad (forM_)
import Controls (agrees, filteredNote, lefts, rights, same)
import Data.Bits (shiftL, shiftR)
import Data.Complex (Complex (..), cis, magnitude, phase, realPart)
import Data.List (isPrefixOf, sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.Types (CSize (..), CUInt (..))
import Foreign.ForeignPtr (mallocForeignPtrArray, withForeignPtr)
import Foreign.Ptr (Ptr)
import InstrumentFiles (above, below)
import Mono hiding (spec)
import Numeric (log1p)
import Strikes (Strike (..), effectOf, striking)
import Test.Hspec hiding (after)

-- The core's filter by itself.

foreign import ccall safe "test_ring" cRing
    :: CUInt -> Double -> Double -> Double -> CSize -> Ptr Double -> Ptr Double -> IO ()

type Wave = Vector.Vector Double

ring :: Int -> Formant -> Wave -> IO Wave
ring rate (Formant hz q gain) input = do
    let count = Vector.length input
    output <- mallocForeignPtrArray count
    Vector.unsafeWith input $ \from -> withForeignPtr output $ cRing (fromIntegral rate) hz q gain (fromIntegral count) from
    pure (Vector.unsafeFromForeignPtr0 output count)

-- One full sample and then zeros.
click :: Int -> Wave
click count = Vector.generate count (\n -> if n == 0 then 1 else 0)

-- What should come of a click, in closed form from the poles of the filter. A pole
-- s of the analog filter s^2 + k s + 1 becomes (1 + g s) / (1 - g s), whose logarithm is
-- accurate however near to 1 it is. Above a quarter of the rate the poles
-- are those of the mirror image, and every other sample is negated. A q of exactly a half
-- has a double pole, which this leaves out.
response :: Int -> Formant -> Int -> Wave
response rate (Formant hz q gain) count = Vector.generate count at
  where
    r = fromIntegral rate
    mirrored = 4 * hz > r
    g = tan (pi * (if mirrored then r / 2 - hz else hz) / r)
    k = 1 / q
    first' = gain * g * k / (1 + g * g + g * k)
    half = sqrt (abs (k * k / 4 - 1))
    (one, two) | q > 0.5 = ((-k / 2) :+ half, (-k / 2) :+ negate half)
               -- The product of the two is 1.
               | otherwise = ((-1 / (k / 2 + half)) :+ 0, negate (k / 2 + half) :+ 0)
    term s other = (2 * real first' * s * (1 - real g * other) / ((1 + real g * s) * (s - other)), logOnePlus (real g * s) - logOnePlus (negate (real g * s)))
    (size1, turn1) = term one two
    (size2, turn2) = term two one
    at 0 = first'
    at n = (if mirrored && odd n then negate else id) $
        let after size turn' = realPart (size * exp (real (fromIntegral n) * turn'))
        in if q > 0.5 then 2 * after size1 turn1 else after size1 turn1 + after size2 turn2

real :: Double -> Complex Double
real = (:+ 0)

logOnePlus :: Complex Double -> Complex Double
logOnePlus (x :+ y) = (log1p (x * (2 + x) + y * y) / 2) :+ atan2 y (1 + x)

-- The same from the equations that define the filter, in whole numbers of 2^-400. Their
-- rounding is far too small to matter in this form of the filter.
defined :: Int -> Formant -> Int -> [Double]
defined rate (Formant hz q gain) count = take count (map toDouble (go 0 0 0 0 (one : repeat 0)))
  where
    bits = 400 :: Int
    one = 1 `shiftL` bits :: Integer
    fixed x = floor (toRational x * fromInteger one) :: Integer
    times x y = (x * y) `shiftR` bits
    over x y = (x `shiftL` bits) `div` y
    toDouble x = fromRational (toRational x / toRational one) :: Double
    arctan inverse = sum (takeWhile (/= 0) [(if even n then id else negate) (one `div` (inverse ^ (2 * n + 1) * (2 * toInteger n + 1))) | n <- [0 :: Int ..]])
    piFixed = 16 * arctan 5 - 4 * arctan 239
    w = floor (2 * toRational piFixed * toRational hz / fromIntegral rate) :: Integer
    series start = sum (takeWhile (/= 0) (scanl (\term n -> negate (times (times term w) w) `div` (n * (n + 1))) start' [first', first' + 2 ..]))
      where (start', first') = start
    sine = series (w, 2)
    cosine = series (one, 1)
    alpha = over sine (2 * fixed q)
    b = over (times (fixed gain) alpha) (one + alpha)
    a1 = over (-2 * cosine) (one + alpha)
    a2 = over (one - alpha) (one + alpha)
    go x1 x2 y1 y2 (x : rest) =
        let y = times b (x - x2) - times a1 y1 - times a2 y2 in y : go x x1 y y1 rest
    go _ _ _ _ [] = []

-- The largest error, as a part of the highest level of what is expected.
within' :: Double -> Wave -> Wave -> Expectation
within' limit actual expected = do
    Vector.length actual `shouldBe` Vector.length expected
    let highest = Vector.maximum (Vector.map abs expected)
        wrong = Vector.filter (not . (<= limit * highest)) (Vector.zipWith (\a b -> abs (a - b)) actual expected)
    highest `shouldSatisfy` (> 0)
    Vector.length wrong `shouldBe` 0

rates :: [Int]
rates = [44100, 48000, 96000]

-- As near to half the rate and as low for the rate as render accepts.
extremes :: [(Int, Formant)]
extremes =
    [ (rate, Formant hz q 1)
    | (rate, hz) <- [(32000, below 16000), (32000, 15999.999999), (4294967295, 20), (4294967295, 20000)], q <- [0.1, 100] ]

-- The equations again in Double, which is accurate enough at ordinary settings.
through :: Int -> [Formant] -> [Double] -> [Double]
through rate formants input = foldr1 (zipWith (+)) (map one formants)
  where
    one formant = go (coefficients rate formant) 0 0 0 0 input
    go c@(b, a1, a2) !x1 !x2 !y1 !y2 (x : rest) =
        let y = b * (x - x2) - a1 * y1 - a2 * y2 in y : go c x x1 y y1 rest
    go _ _ _ _ _ [] = []

coefficients :: Int -> Formant -> (Double, Double, Double)
coefficients rate (Formant hz q gain) = (gain * alpha / (1 + alpha), -2 * cos w / (1 + alpha), (1 - alpha) / (1 + alpha))
  where
    w = 2 * pi * hz / fromIntegral rate
    alpha = sin w / (2 * q)

-- What the equations do to a steady tone: how much louder it becomes and how far ahead.
steady :: Int -> Formant -> Double -> Complex Double
steady rate formant hz = real b * (1 - z * z) / (1 + real a1 * z + real a2 * z * z)
  where
    (b, a1, a2) = coefficients rate formant
    z = cis (-2 * pi * hz / fromIntegral rate)

-- Instruments.

vowels :: [Formant]
vowels = [Formant 420 4.2 2.1, Formant 820 6.5 1.45, Formant 2300 8 0.65]

shaped :: [Formant] -> Instrument -> Instrument
shaped formants patch = patch {instrumentFormants = formants}

fading :: Instrument -> Instrument
fading patch = patch {amplitudeEnvelope = Envelope 0 0 1 1e7}

panned :: Double -> Instrument -> Instrument
panned pan patch = patch {instrumentPan = pan}

-- An oscillator on the left, a sample on the right and noise on both.
crowd :: Int -> Int -> Instrument
crowd rate frames = (sampled [0.9] [grit rate frames]) {oscillators = [Oscillator Saw 8 0 0.2 (-0.8)], noises = [Noise Pink 0.2]}

doubles :: [Float] -> [Double]
doubles = map realToFrac

inOrder :: [Event] -> [Event]
inOrder = sortOn eventFrame

spec :: Spec
spec = do
    describe "the filter itself" $ do
        it "is compared with a reference that obeys the equations of the design" $
            forM_ (extremes ++ [ (rate, Formant hz q gain) | rate <- 41 : rates, hz <- [20, 440, 0.2499 * fromIntegral rate, 0.2501 * fromIntegral rate, 20000]
                               , 2 * hz < fromIntegral rate, hz >= 20, hz <= 20000, (q, gain) <- [(0.1, 8), (0.6, 1), (4.2, 2.1), (100, 1)] ]) $ \(rate, formant) ->
                within' 1e-9 (response rate formant 10000) (Vector.fromList (defined rate formant 10000))

        it "answers a click as the reference does, at every limit of its settings" $
            forM_ [(rate, Formant hz q gain) | rate <- rates, hz <- [20, 1000, 20000], q <- [0.1, 4.2, 100], gain <- [1, 8]] $ \(rate, formant) -> do
                output <- ring rate formant (click 10000)
                within' 1e-6 output (response rate formant 10000)

        it "answers a click as the reference does just below half the rate and at the highest rate" $
            -- However quiet the sound that goes in.
            forM_ [(rate, formant {formantGain = gain}, level) | (rate, formant) <- extremes, gain <- [1, 8], level <- [1, 1e-30]] $ \(rate, formant, level) -> do
                output <- ring rate formant (Vector.map (* level) (click 10000))
                within' 1e-6 output (Vector.map (* level) (response rate formant 10000))

        it "answers a click as the reference does at settings of all kinds" $ do
            let part n = fromIntegral (n `mod` 100000) / 100000 :: Double
                between low high x = low * (high / low) ** x :: Double
                settings' (a : b : c : d : rest) = (rate, Formant hz q (8 * part d)) : settings' rest
                  where
                    rate = round (between 41 200000 (part a))
                    hz = between 20 (min 20000 (below (fromIntegral rate / 2))) (part b)
                    q = between 0.1 100 (part c)
                settings' _ = []
            forM_ (take 400 [s | s@(_, Formant _ q gain) <- settings' (randoms 3), abs (q - 0.5) > 0.001, gain > 0]) $ \(rate, formant) -> do
                output <- ring rate formant (click 2000)
                within' 1e-6 output (response rate formant 2000)

        it "is exactly silent at a gain of zero" $
            forM_ ([(rate, Formant hz q 0) | rate <- rates, hz <- [20, 20000], q <- [0.1, 100]] ++ [(rate, formant {formantGain = 0}) | (rate, formant) <- extremes]) $ \(rate, formant) -> do
                output <- ring rate formant (Vector.map (\x -> 1 - x / 2) (click 10000))
                Vector.all (== 0) output `shouldBe` True

        it "lets a steady tone at its frequency through at its gain, and less two octaves away for a higher q" $
            forM_ [(rate, hz, gain) | rate <- rates, hz <- [440, 3000], gain <- [0.65, 8]] $ \(rate, hz, gain) -> do
                let heardAt q tone' = do
                        let formant = Formant hz q gain
                            wave = Vector.generate 80000 (\n -> sin (2 * pi * tone' * fromIntegral n / fromIntegral rate))
                            answer = steady rate formant tone'
                        output <- ring rate formant wave
                        -- Compared frame by frame, so that the level and the phase are both right.
                        let expected = Vector.generate 80000 (\n -> magnitude answer * sin (2 * pi * tone' * fromIntegral n / fromIntegral rate + phase answer))
                        within' 1e-6 (Vector.drop 70000 output) (Vector.drop 70000 expected)
                        pure (Vector.maximum (Vector.map abs (Vector.drop 70000 output)))
                forM_ [0.1, 1, 4.2, 20] $ \q -> do
                    _ <- heardAt q hz
                    magnitude (steady rate (Formant hz q gain) hz) `shouldSatisfy` (\level -> abs (level - gain) <= 1e-6 * gain)
                forM_ [hz / 4, hz * 4] $ \away -> do
                    levels <- mapM (`heardAt` away) [0.1, 1, 4.2, 20]
                    levels `shouldSatisfy` all (< gain)
                    zipWith (>) levels (drop 1 levels) `shouldBe` [True, True, True]

        it "stays within what its reference allows through a million frames of noise and a million of silence" $ do
            let loud = 1000000
                total = 2 * loud
                noise = Vector.unfoldrExactN loud (\x -> let next = x * 6364136223846793005 + 1442695040888963407 :: Word64
                                                          in (fromIntegral (next `shiftR` 11) / 2 ^ (52 :: Int) - 1, next)) 9 :: Wave
                input = noise Vector.++ Vector.replicate loud 0
            Vector.maximum noise `shouldSatisfy` (> 0.999)
            Vector.minimum noise `shouldSatisfy` (< -0.999)
            forM_ extremes $ \(rate, formant) -> do
                output <- ring rate formant input
                let sums = Vector.scanl' (\s x -> s + abs x) 0 (response rate formant total)
                    allowed n = 1e-6 * Vector.last sums + (sums Vector.! (n + 1) - sums Vector.! max 0 (n + 1 - loud))
                    wrong = Vector.ifilter (\n x -> not (abs x <= allowed n)) output
                Vector.any (/= 0) output `shouldBe` True
                Vector.length wrong `shouldBe` 0

        it "comes to rest in a long silence" $
            forM_ [(rate, Formant hz q 1) | rate <- rates, hz <- [3000, 20000], q <- [0.6, 4.2]] $ \(rate, formant) -> do
                output <- ring rate formant (click 100000)
                Vector.all (== 0) (Vector.drop 99000 output) `shouldBe` True

    describe "in a note" $ do
        it "ring as the sum of their references, at the level and pan of the note" $
            forM_ rates $ \rate -> do
                let count = 10000
                    recording = Recording rate (Vector.generate count (\n -> if n == 0 then 1 else 0))
                    patch = shaped vowels ((sampled [0.25] [recording]) {instrumentLevel = 0.9, instrumentPan = -0.4})
                    total = foldr1 (Vector.zipWith (+)) [response rate formant count | formant <- vowels]
                    scaled gain = Vector.toList (Vector.map (* gain) total)
                output <- played (settings rate) [patch] [on 0 1 69 100] count
                lefts output `closeTo` scaled (100 / 127 * 0.75 * 0.9)
                rights output `closeTo` scaled (100 / 127 * 0.9 * 0.6)

        it "end with their note, though they would ring" $ do
            let recording = Recording 48000 (Vector.fromList [1])
                patch = shaped vowels (sampled [0] [recording])
            output <- lefts <$> played (settings 48000) [patch] [on 0 1 69 127] 3000
            take 1 output `closeTo` [sum [b | formant <- vowels, let (b, _, _) = coefficients 48000 formant]]
            all (== 0) (drop 1 output) `shouldBe` True
            -- So does a release.
            released <- played (settings 48000) [shaped vowels hiss] [on 0 1 69 127, off 500 1 69] 3000
            any (/= 0) (drop 998 (take 1000 released)) `shouldBe` True
            all (== 0) (drop 1000 released) `shouldBe` True

        it "replace the sum of an oscillator, noise and a sample, on each side by itself" $
            forM_ rates $ \rate -> do
                dry <- played (settings rate) [crowd rate 6000] [on 0 1 69 127] 6000
                wet <- played (settings rate) [shaped vowels (crowd rate 6000)] [on 0 1 69 127] 6000
                any (/= 0) (zipWith (-) (lefts dry) (rights dry)) `shouldBe` True
                lefts wet `agrees` through rate vowels (doubles (lefts dry))
                rights wet `agrees` through rate vowels (doubles (rights dry))

        it "come before a filter that moves, the envelope and the drive, in music and in an effect" $
            forM_ rates $ \rate -> do
                let count = 6000
                    source = crowd rate count
                    moving = LadderFilter 300 0.4 (Envelope 20 60 0.3 40) 3 1
                    patch = source {ladderFilter = Just moving, amplitudeEnvelope = Envelope 15 40 0.4 30}
                    cutoffs = replicate count (cutoffHz moving)
                    note wave = filteredNote rate patch (through rate vowels (doubles wave)) cutoffs count (0, Just 4000, 100)
                    driven x = 0.4 * x + 0.6 * tanh (6.4 * x)
                dry <- played (settings rate) [source] [on 0 1 69 127] count
                let score = [on 0 1 69 100, off 4000 1 69]
                wet <- played (settings rate) [shaped vowels patch] score count
                lefts wet `agrees` note (lefts dry)
                rights wet `agrees` note (rights dry)
                loud <- played (settings rate) [(shaped vowels patch) {instrumentDrive = 0.6}] score count
                lefts loud `agrees` map driven (note (lefts dry))
                rights loud `agrees` map driven (note (rights dry))
                -- An effect has noise of its own, so it is without any here.
                let quiet = patch {noises = []}
                    strike = Strike 0 1 69 100 0.5 0 (4000 * 1000 / fromIntegral rate)
                silent <- played (settings rate) [source {noises = []}] [on 0 1 69 127] count
                (struck', _) <- struck (settings rate) [(shaped vowels quiet) {instrumentDrive = 0.6}] [strike] count
                lefts struck' `agrees` map ((* 0.5) . driven) (note (lefts silent))
                rights struck' `agrees` map ((* 0.5) . driven) (note (rights silent))

    describe "of several notes" $ do
        let voiced = fading (tone {oscillators = [Oscillator Saw 8 0 0.2 (-0.4)]})
            taken = (fading (sampled [0.3] [grit 48000 9000])) {instrumentSamples = [Sample 60 True (0, 127) (0, 127) 0.5 [0.3] Nothing [grit 48000 9000]]}

        it "do not touch each other" $
            forM_ [voiced, taken] $ \source -> do
                let patch = shaped vowels source
                    one = [on 100 1 60 127, off 4000 1 60]
                    two = [on 1500 1 67 90, off 5000 1 67]
                    run score = played (settings 48000) [patch] (inOrder score) 7000
                together <- run (one ++ two)
                first' <- run one
                second <- run two
                together `near` zipWith (+) first' second

        it "start at rest in a voice that another note had" $ do
            let other = shaped [Formant 440 100 8] voiced
                single = (settings 48000) {voiceCount = 1}
                quick = (shaped [Formant 440 100 8, Formant 445 100 8] tone) {amplitudeEnvelope = Envelope 0 0 1 0}
            forM_ [shaped vowels voiced, shaped vowels taken, shaped (take 1 vowels) taken] $ \patch ->
                -- The voice is taken from a note that is held, and given up by one that has ended.
                forM_ [(other, []), (quick, [off 2000 2 60]), (patch, [])] $ \(earlier, end) -> do
                    let run score = drop 6000 <$> played single [patch, earlier] score 9000
                    alone <- run [on 3000 1 69 127]
                    after <- run ([on 0 2 60 127] ++ end ++ [on 3000 1 69 127])
                    any (/= 0) alone `shouldBe` True
                    after `same` alone

        it "decide by their own level which fading note gives up its voice, young or old" $
            -- A tone through a formant, on the left, against a steady level on the right.
            forM_ [(patch, age) | patch <- [Formant 440 4 1.5, Formant 3000 8 1, Formant 100 20 8, Formant 445 100 0.5], age <- [300, 1100, 1300, 9000]] $ \(formant, age) -> do
                let source = tone {oscillators = [Oscillator Sine 8 0 0.4 0]}
                    wave = through 48000 [formant] [0.4 * sin (2 * pi * 440 * fromIntegral n / 48000) | n <- [0 .. 12000 :: Int]]
                    -- Within 25 ms it counts for the highest that it will reach in them, and later
                    -- for the highest of the last 25 ms and no more than 30.
                    highest = maximum . map abs
                    (least, most) | age < 1200 = (highest (take 1200 wave), highest (take 1200 wave))
                                  | otherwise = (highest (take 1200 (drop (age - 1200) wave)), highest (take 1440 (drop (max 0 (age - 1440)) (take age wave))))
                    level value = fading (sampled [0] [Recording 48000 (Vector.replicate 20000 (realToFrac value))])
                    start = 500 :: Word64
                    needed = start + fromIntegral age
                    score = [on start 1 69 127, on start 2 69 127, off (start + 5) 1 69, off (start + 5) 2 69, on needed 3 69 0]
                    stay value = sidesFrom needed <$> played (settings 48000) {voiceCount = 2}
                        [panned (-1) (shaped [formant] (fading source)), panned 1 (level value), level (0.1 :: Double)] score (fromIntegral needed + 60)
                stay (0.98 * least) >>= (`shouldBe` (True, False))
                stay (1.02 * most) >>= (`shouldBe` (False, True))

        it "sound the same at any block size, in music and in effects" $ do
            let patch = (shaped vowels (crowd 44101 3000)) {ladderFilter = Just (LadderFilter 600 0.3 (Envelope 3 30 0.5 9) 2 1), amplitudeEnvelope = Envelope 2 30 0.6 20, instrumentDrive = 0.2, instrumentLevel = 0.5}
                bare = shaped [Formant 20000 100 8, Formant 20 0.1 8] tone {instrumentLevel = 0.3}
                score = inOrder (concat [[on (400 * n) (1 + fromIntegral n `mod` 2) 69 100, off (400 * n + 900) (1 + fromIntegral n `mod` 2) 69] | n <- [0 .. 14]])
                scene = Music [seat patch Nothing, seat bare Nothing] [] score defaultMusicBus
                effects = striking [patch] [Strike (701 * n) 1 69 90 0.4 0.2 15 | n <- [0 .. 7]] 1
                run = perform (settings 44101) {voiceCount = 3, effectVoiceCount = 2} scene effects
            (whole, _) <- run [9000]
            any (/= 0) whole `shouldBe` True
            forM_ [1, 7, 64, 4096] $ \size -> do
                (split, _) <- run (blocksOf size 9000)
                split `same` whole

    describe "in render" $ do
        let verdict rate patch asEffect = either (\(RenderError message) -> message) (const "") <$>
                render (settings rate) (Music [seat patch Nothing | not asEffect] [] [] (MusicBus Nothing Nothing Nothing 1 1)) (Effects [effectOf patch 69 100 10 | asEffect] [] 1) [1]
            accepts rate formant = forM_ [False, True] $ \asEffect -> verdict rate (shaped [Formant 440 4 1, formant] tone) asEffect >>= (`shouldBe` "")
            refuses rate formant name = forM_ [False, True] $ \asEffect -> verdict rate (shaped [Formant 440 4 1, formant] tone) asEffect >>= (`shouldSatisfy` isPrefixOf name)

        it "must be below half the sample rate" $ do
            accepts 32000 (Formant (below 16000) 4 1)
            refuses 32000 (Formant 16000 4 1) "formantHz (Nyquist)"
            refuses 32000 (Formant (above 16000) 4 1) "formantHz (Nyquist)"
            refuses 2000 (Formant 20000 4 1) "formantHz (Nyquist)"
            verdict 41 (shaped [Formant 20 4 1] tone) False >>= (`shouldBe` "")

        it "keep to their limits, in an effect too" $ do
            forM_ [Formant 20 0.1 0, Formant 20000 100 8] (accepts 48000)
            forM_ [below 20, above 20000, 0 / 0, 1 / 0, -1 / 0] $ \hz -> refuses 48000 (Formant hz 4 1) "formantHz"
            forM_ [below 0.1, above 100, 0, 0 / 0, 1 / 0, -1 / 0] $ \q -> refuses 48000 (Formant 440 q 1) "formantQ"
            forM_ [below 0, above 8, 0 / 0, 1 / 0, -1 / 0] $ \gain -> refuses 48000 (Formant 440 4 gain) "formantGain"

        it "are not a source" $ do
            let empty = shaped vowels tone {oscillators = []}
            -- It takes no voice from the note that has the only one.
            alone <- played (settings 48000) {voiceCount = 1} [tone, empty] [on 0 1 69 127] 2000
            both <- played (settings 48000) {voiceCount = 1} [tone, empty] [on 0 1 69 127, on 500 2 69 127] 2000
            both `same` alone
            silent <- played (settings 48000) [empty] [on 0 1 69 127] 2000
            all (== 0) silent `shouldBe` True

-- To within a millionth of the highest level of what is expected, however low that is.
closeTo :: [Float] -> [Double] -> Expectation
closeTo actual expected = within' 1e-6 (Vector.fromList (doubles actual)) (Vector.fromList expected)
