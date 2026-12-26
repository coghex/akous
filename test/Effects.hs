-- | How effects vary, and how many of them sound at once.
module Effects (spec) where

import Akous hiding (play)
import Akous.Cues (withCues)
import Control.Exception (bracket, throwIO, try)
import Control.Monad (forM, forM_, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sort)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CSize (..))
import Foreign.Ptr (nullPtr)
import GHC.Float (castFloatToWord32, float2Double)
import Mono (blocksOf, constant, grit, mono, near, noEffects, pairs, perform, sampled, settings)
import Strikes (effectOf)
import System.IO.Error (ioeGetErrorString)
import Test.Hspec hiding (before)
import Unchanged

foreign import ccall unsafe "test_effect_name" cName :: CSize -> IO CString
foreign import ccall safe "test_effect" cCheck :: CSize -> IO CString

-- The names of all checks in effects.c, in order.
names :: IO [String]
names = from 0
  where
    from index = cName index >>= \name ->
        if name == nullPtr then pure [] else (:) <$> peekCString name <*> from (index + 1)

nothing :: Music
nothing = Music [] [] [] (MusicBus Nothing Nothing Nothing 1 1)

bare :: Instrument
bare = Instrument [] [] [] Nothing (Envelope 0 0 1 0) 0 1 0 Poly [] []

sine :: Instrument
sine = bare {oscillators = [Oscillator Sine 8 0 1 0]}

-- Effects over silence.
play :: RenderSettings -> [Effect] -> [Trigger] -> Int -> IO ([Float], Word64)
play config effects triggers frames = perform config nothing (Effects effects triggers 1) [frames]

here :: Placement
here = Placement 1 0

at :: Word64 -> Int -> Trigger
at frame effect = Trigger frame effect here

-- The hold time of a number of frames.
held :: Int -> Int -> Double
held rate frames = fromIntegral frames * 1000 / fromIntegral rate

lefts, rights :: [Float] -> [Double]
lefts = map (float2Double . fst) . pairs
rights = map (float2Double . snd) . pairs

-- The cycles in each frame and the level of a sine that begins at zero, from its second
-- and third frame.
measured :: [Double] -> (Double, Double)
measured (_ : one : two : _) = (angle / (2 * pi), one / sin angle)
  where angle = acos (two / (2 * one))
measured _ = error "too short"

-- What each of many triggers of an effect on key 105 did, at 48 kHz: its cents and decibels.
variationsOf :: RenderSettings -> Effect -> Int -> IO [(Double, Double)]
variationsOf config effect count = do
    (output, skipped) <- play config [effect {effectKey = 105, effectHoldMs = held 48000 3}]
        [at (4 * fromIntegral n) 1 | n <- [0 .. count - 1]] (4 * count)
    skipped `shouldBe` 0
    pure (map given (chunks (lefts output)))
  where
    given wave = let (cycles, level) = measured wave in (1200 * logBase 2 (cycles * 48000 / 3520), 20 * logBase 10 level)

chunks :: [a] -> [[a]]
chunks [] = []
chunks list = let (chunk, rest) = splitAt 4 list in chunk : chunks rest

-- The instrument that each of many triggers played, by the level of a recording.
playedBy :: Word64 -> Int -> Int -> IO [Int]
playedBy seed instruments count = do
    let effect = (effectOf bare 69 127 (held 48000 1)) {effectInstruments = [sampled [0] [constant 48000 (fromIntegral n / 64)] | n <- [1 .. instruments]]}
    (output, _) <- play (settings 48000) {noiseSeed = seed} [effect] [at (fromIntegral n) 1 | n <- [0 .. count - 1]] count
    pure (map (round . (* 64)) (lefts output))

-- The strength of a wave at a frequency, as the level of a sine, under a window that hides
-- what is more than a few steps away.
strengthAt :: Double -> [Double] -> Double
strengthAt frequency wave = 2 * sqrt (part cos ^ (2 :: Int) + part sin ^ (2 :: Int)) / total
  where
    count = fromIntegral (length wave) :: Double
    window n = 0.35875 - 0.48829 * cos (2 * pi * n / count) + 0.14128 * cos (4 * pi * n / count) - 0.01168 * cos (6 * pi * n / count)
    total = sum [window n | n <- [0 .. count - 1]]
    part f = sum [x * window n * f (2 * pi * frequency * n) | (n, x) <- zip [0 ..] wave]

-- For a wave on the left and a sine of its pitch on the right: the pitch, the level of the
-- wave's fundamental, and the most of what its harmonics above half the rate would fold
-- to. Nothing if both are silent.
aliased :: Waveform -> [Float] -> Maybe (Double, Double, Double)
aliased shape output
    | all (== 0) output = Nothing
    | otherwise = Just (cycles, strengthAt cycles wave, maximum [strengthAt f wave | f <- filter apart folded])
  where
    wave = lefts output
    (cycles, _) = measured (rights output)
    harmonics = [k * cycles | k <- if shape == Saw then [1 ..] else [1, 3 ..]]
    folded = [abs (f - fromIntegral (round f :: Int)) | f <- takeWhile (< 8) (dropWhile (< 0.5) harmonics)]
    apart f = all (\h -> abs (f - h) > 0.004) (takeWhile (< 0.5) harmonics)

-- Exactly equal, with the first difference named.
same :: [Float] -> [Float] -> Expectation
same actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, castFloatToWord32 a /= castFloatToWord32 b] `shouldBe` []

spec :: Spec
spec = do
    checks <- runIO names
    forM_ (zip [0 ..] checks) $ \(index, name) -> it name $ do
        problem <- cCheck index
        found <- if problem == nullPtr then pure "" else peekCString problem
        found `shouldBe` ""

    describe "of the pitch" $ do
        it "spread evenly from minus to plus the cents, in broken cents too, at any rate" $
            forM_ [(48000, 60), (44100, 1200), (48000, 0.37)] $ \(seed, cents) -> do
                found <- map fst <$> variationsOf (settings 48000) {noiseSeed = seed} (effectOf sine 69 127 0) {effectPitchVariationCents = cents} 8000
                let share low high = fromIntegral (length [() | c <- found, c / cents >= low, c / cents < high]) / 8000 :: Double
                    -- What single precision leaves of so short a wave.
                    slip = 0.001
                minimum found `shouldSatisfy` (\c -> c >= -cents - slip && c < -0.99 * cents)
                maximum found `shouldSatisfy` (\c -> c <= cents + slip && c > 0.99 * cents)
                forM_ [-1, -0.75 .. 0.75] $ \low -> share low (low + 0.25) `shouldSatisfy` (\s -> abs (s - 0.125) < 0.02)

        -- Each source is given the cents that a sine beside it, on the right, shows.
        it "move a recording by exactly as much as an oscillator, whether it follows pitch or not" $
            forM_ [(rate, own, follow, semitones, cents) | (rate, own) <- [(48000, 48000), (44100, 96000)], (follow, semitones) <- [(False, 7), (True, 7), (True, -5)], cents <- [1200, 33.3]] $
                \(rate, own, follow, semitones, cents) -> do
                    let hz = 300
                        audio = Recording own (Vector.generate (own `div` 4) (\n -> realToFrac (0.5 * sin (2 * pi * hz * fromIntegral n / fromIntegral own :: Double))))
                        patch = bare { oscillators = [Oscillator Sine 8 0 0.4 1]
                                     , instrumentSamples = [Sample 69 follow (0, 127) (0, 127) 1 [-1] Nothing [audio]] }
                        effect = (effectOf patch (69 + semitones) 127 (held rate 2000)) {effectPitchVariationCents = cents}
                        frequency = 440 * 2 ** (fromIntegral semitones / 12) :: Double
                    (output, _) <- play (settings rate) [effect] [at (3000 * n) 1 | n <- [0 .. 5]] 18000
                    moved <- forM [0 .. 5] $ \n -> do
                        let part = take 2000 . drop (3000 * n)
                            (cycles, _) = measured (part (rights output))
                            ratio = cycles * fromIntegral rate / frequency
                            recorded = hz * ratio * (if follow then frequency / 440 else 1) / fromIntegral rate
                            expected = [0.5 * sin (2 * pi * recorded * k) | k <- [0 .. 1999]] :: [Double]
                        abs (1200 * logBase 2 ratio) `shouldSatisfy` (<= cents + 0.01)
                        -- The recording begins with a corner, which the interpolation rounds.
                        maximum (map abs (zipWith (-) (drop 100 (part (lefts output))) (drop 100 expected))) `shouldSatisfy` (< 2e-3)
                        pure ratio
                    (minimum moved, maximum moved) `shouldSatisfy` (\(low, high) -> low < 1 && high > 1)

        -- For each seed, a variation whose first trigger moves by exactly so many semitones.
        it "play exactly what another key does when they make whole semitones" $
            forM_ [(0, -1, 189.27105684233507), (3, -11, 1188.4170077946842), (12, 7, 851.33634428171865)] $ \(seed, semitones, cents) ->
                -- At 7040 Hz the A of key 105 is at half the rate, and those below it at the limits
                -- of the tables. So are others at 14080 Hz, with a detuning of 13 semitones.
                forM_ [(rate, wanted) | rate <- [48000, 7040, 14080], wanted <- [21, 44, 45, 57, 69, 81, 93, 105, 116]] $ \(rate, wanted) -> do
                    let patches = [bare {oscillators = [Oscillator shape 8 0 0.7 0]} | shape <- [Sine, Saw, Square]]
                            ++ [bare {oscillators = [Oscillator Saw footage detune 0.7 0]} | (footage, detune) <- [(1, 1300), (1, -1300), (4, -1234.5), (16 / 3, 33.3), (8, 0.07)]]
                            ++ [following (sampled [0] [grit own 300]) | own <- [24000, 44100, 7040]]
                        following patch = patch {instrumentSamples = [s {sampleKey = 69, sampleFollowsPitch = True, sampleKeys = (0, 127)} | s <- instrumentSamples patch]}
                    forM_ patches $ \patch -> do
                        let effect key = effectOf patch key 127 (held rate 400)
                            run it' = fst <$> play (settings rate) {noiseSeed = seed} [it'] [at 0 1] 400
                        moved <- run (effect (wanted - semitones)) {effectPitchVariationCents = cents}
                        unmoved <- run (effect wanted)
                        moved `same` unmoved

        it "go on beyond both ends of the keyboard" $
            forM_ [(19, 1131.1912436900791, 127, 126, 4), (3, 1188.4170077946842, 0, 1, 16)] $ \(seed, cents, key, other, footage) -> do
                -- Eleven semitones beyond the last key are one short of an octave.
                let run it' = fst <$> play (settings 48000) {noiseSeed = seed} [it'] [at 0 1] 2000
                    saw feet = bare {oscillators = [Oscillator Saw feet 0 0.7 0]}
                moved <- run (effectOf (saw 8) key 127 (held 48000 2000)) {effectPitchVariationCents = cents}
                run (effectOf (saw footage) other 127 (held 48000 2000)) >>= (moved `near`)

        it "end a recording on the exact frame when cents and semitones make an octave" $ do
            -- The key is 13 semitones up, and the first trigger 100 cents down.
            let audio = grit 24000 1000
                patch = bare {instrumentSamples = [Sample 60 True (0, 127) (0, 127) 1 [0] Nothing [audio]]}
                effect = (effectOf patch 73 127 1000) {effectPitchVariationCents = 189.27105684233507}
                run triggers = play (settings 48000) {noiseSeed = 0, effectVoiceCount = 1} [effect] triggers 1100
            (alone, _) <- run [at 0 1]
            map fst (pairs alone) `shouldBe` Vector.toList (recordingAudio audio) ++ replicate 100 0
            snd <$> run [at 0 1, at 999 1] >>= (`shouldBe` 1)
            snd <$> run [at 0 1, at 1000 1] >>= (`shouldBe` 0)

        it "leave noise, formants and the filter as they are" $ do
            let vowels = [Formant 420 4 2, Formant 2300 8 0.7]
                filtered = Just (LadderFilter 900 0.4 (Envelope 2 20 0.4 10) 2 1)
                hiss = bare {noises = [Noise White 0.3, Noise Pink 0.2], instrumentLevel = 0.5}
                run patch cents = play (settings 48000) [(effectOf patch 60 100 20) {effectPitchVariationCents = cents}] [at (1500 * n) 1 | n <- [0 .. 4]] 7500
            forM_ [hiss, hiss {instrumentFormants = vowels}, hiss {ladderFilter = filtered}, hiss {instrumentFormants = vowels, ladderFilter = filtered}] $ \patch -> do
                (still, _) <- run patch 0
                any (/= 0) still `shouldBe` True
                (moved, _) <- run patch 1200
                moved `same` still

        it "alias no more than an unmoved note of the same pitch, on the highest keys" $ do
            -- The triggers among the first that move furthest down and up, by nearly 1200 cents.
            found <- map fst <$> variationsOf (settings 48000) (effectOf sine 69 127 0) {effectPitchVariationCents = 1200} 4000
            let place cents = length (takeWhile (/= cents) found)
            forM_ [(cents, shape, key) | cents <- [minimum found, maximum found], shape <- [Saw, Square], key <- [100, 112, 115, 120, 127]] $ \(cents, shape, key) -> do
                abs cents `shouldSatisfy` (> 1197)
                let (octave, footage) = if cents < 0 then (-12, 16) else (12, 4)
                    patch feet = bare {oscillators = [Oscillator shape feet 0 0.5 (-1), Oscillator Sine feet 0 0.5 1]}
                    silent = effectOf bare {oscillators = [Oscillator Sine 8 0 0 0]} 69 127 0
                    note feet variation = drop (2 * place cents) . fst <$> play (settings 48000) {effectVoiceCount = 1}
                        [silent, (effectOf (patch feet) key 127 (held 48000 2000)) {effectPitchVariationCents = variation}]
                        ([at (fromIntegral n) 1 | n <- [0 .. place cents - 1]] ++ [at (fromIntegral (place cents)) 2]) (place cents + 2000)
                moved <- note 8 1200
                unmoved <- note footage 0
                -- The two are less than 3 cents apart, and alias much alike.
                case (aliased shape moved, aliased shape unmoved) of
                    (Nothing, Nothing) -> 440 * 2 ** ((fromIntegral key + octave - 69) / 12) `shouldSatisfy` (>= (24000 :: Double))
                    (Just (pitch, level, most), Just (pitch', level', most')) -> do
                        abs (1200 * logBase 2 (pitch / pitch')) `shouldSatisfy` (< 3)
                        abs (level - level') `shouldSatisfy` (< 0.001)
                        most `shouldSatisfy` (\it' -> it' < 0.001 && it' < most' + 1e-4)
                    _ -> expectationFailure ("Only one is silent: " ++ show (cents, shape, key))

        it "end a recording at the first whole frame after its end" $
            -- A take of 1000 frames on the left, and an oscillator that shows its cents on the right.
            forM_ [48000, 44100] $ \rate -> do
                let patch = bare { oscillators = [Oscillator Sine 1 0 0.5 1]
                                 , instrumentSamples = [Sample 69 False (0, 127) (0, 127) 1 [-1] Nothing [Recording rate (Vector.replicate 1000 0.5)]] }
                (output, _) <- play (settings rate) [(effectOf patch 69 127 (held rate 2400)) {effectPitchVariationCents = 1200}] [at (2500 * n) 1 | n <- [0 .. 39]] 100000
                forM_ [0 .. 39] $ \n -> do
                    let part = take 2500 . drop (2500 * n)
                        (cycles, _) = measured (part (rights output))
                        exact = 1000 / (cycles * fromIntegral rate / 3520)
                        frames = fromIntegral (length (dropWhile (== 0) (reverse (part (lefts output)))))
                    frames - exact `shouldSatisfy` (\over -> over > -0.001 && over < 1.001)

        it "read a recording at no more than twice its speed, and so never beyond a loop" $
            -- The loop is one cycle of a sine. Read any faster, it would miss what comes after its
            -- end. Two of the rates are just below a whole number of octaves above the output's.
            forM_ [(own, follow) | own <- [91200, 192000, 364800], follow <- [False, True]] $ \(own, follow) -> do
                let at' samples = samples * 1000 / fromIntegral own
                    looped = Sample 127 follow (0, 127) (0, 127) 1 [-1] (Just (Loop (at' 200) (at' 1200) 0))
                        [Recording own (Vector.generate 1200 (\n -> realToFrac (0.5 * sin (2 * pi * fromIntegral n / 1000 :: Double))))]
                    patch = bare {oscillators = [Oscillator Sine 16 0 0.5 1], instrumentSamples = [looped]}
                (output, _) <- play (settings 48000) [(effectOf patch 127 127 (held 48000 4000)) {effectPitchVariationCents = 1200}] [at (4000 * n) 1 | n <- [0 .. 7]] 32000
                speeds <- forM [0 .. 7] $ \n -> do
                    let part = take 4000 . drop (4000 * n)
                        (cycles, _) = measured (part (rights output))
                        speed = cycles * 48000 / (440 * 2 ** (46 / 12)) :: Double
                        expected = [0.5 * sin (2 * pi * speed * fromIntegral own / 48000 * k / 1000) | k <- [0 .. 3999]] :: [Double]
                    maximum (map abs (zipWith (-) (drop 100 (part (lefts output))) (drop 100 expected))) `shouldSatisfy` (< 1e-3)
                    pure speed
                maximum speeds `shouldSatisfy` (> 1.5)

    describe "of the level" $ do
        it "spread evenly from the effect's level down by the decibels" $
            forM_ [(3, 2), (4, 60)] $ \(seed, decibels) -> do
                found <- map snd <$> variationsOf (settings 48000) {noiseSeed = seed} (effectOf sine 69 127 0) {effectLevelVariationDb = decibels} 8000
                let share low = fromIntegral (length [() | d <- found, -d / decibels >= low, -d / decibels < low + 0.125]) / 8000 :: Double
                maximum found `shouldSatisfy` (\d -> d <= 1e-4 && d > -0.01 * decibels)
                minimum found `shouldSatisfy` (\d -> d >= -decibels - 1e-3 && d < -0.99 * decibels)
                forM_ [0, 0.125 .. 0.875] $ \low -> share low `shouldSatisfy` (\s -> abs (s - 0.125) < 0.02)

        it "apply after the drive with the levels and pans of the instrument, the effect and the placement" $
            forM_ [ (own, effect, placed, pan, place, decibels) | (own, pan) <- [(1, 0), (0.6, 0.3)], effect <- [1, 0.7], (placed, place) <- [(1, 0), (0.5, 0), (1, -0.4), (0.8, 0.9)], decibels <- [0, 12]] $
                \(own, effect, placed, pan, place, decibels) -> do
                    let patch = (sampled [0] [constant 48000 0.4]) {instrumentLevel = own, instrumentPan = pan, instrumentDrive = 0.5}
                        driven = 0.5 * 0.4 + 0.5 * tanh (5.5 * 0.4) :: Double
                        side which p = 1 - max 0 (which * p)
                        run decibels' = play (settings 48000) [(effectOf patch 69 127 1) {effectLevel = effect, effectLevelVariationDb = decibels'}]
                            [Trigger (100 * n) 1 (Placement placed place) | n <- [0 .. 9]] 1000
                    (output, _) <- run decibels
                    (varied, _) <- play (settings 48000) [(effectOf (sampled [0] [constant 48000 0.4]) 69 127 1) {effectLevelVariationDb = decibels}]
                        [at (100 * n) 1 | n <- [0 .. 9]] 1000
                    lowered <- forM [0 .. 9] $ \n -> do
                        let (left, right) = (lefts output !! (100 * n + 5), rights output !! (100 * n + 5))
                            loudest which = driven * own * side which pan * effect * placed * side which place
                            gain = left / loudest 1
                        right / loudest (-1) `shouldSatisfy` (\other -> abs (other - gain) < 1e-6)
                        -- The variation is the same as without any of the levels.
                        gain `shouldSatisfy` (\it' -> abs (it' - lefts varied !! (100 * n + 5) / 0.4) < 1e-6)
                        pure (20 * logBase 10 gain)
                    if decibels == 0
                        then maximum (map abs lowered) `shouldSatisfy` (< 1e-5)
                        else (minimum lowered, maximum lowered) `shouldSatisfy` (\(low, high) -> low >= -decibels - 1e-5 && high <= 1e-5 && low < high - 3)

        it "have nothing to do with those of the pitch, or with the time before" $ do
            (cents, decibels) <- unzip <$> variationsOf (settings 48000) (effectOf sine 69 127 0) {effectPitchVariationCents = 900, effectLevelVariationDb = 9} 8000
            let centred list = map (subtract (sum list / fromIntegral (length list))) list
                likeness xs ys = abs (sum (zipWith (*) (centred xs) (centred ys))) / sqrt (sum (map (^ (2 :: Int)) (centred xs)) * sum (map (^ (2 :: Int)) (centred ys)))
            forM_ [(cents, decibels), (drop 1 cents, cents), (drop 1 decibels, decibels), (drop 1 cents, decibels), (drop 1 decibels, cents)] $ \(xs, ys) ->
                likeness xs ys `shouldSatisfy` (< 0.05)

    describe "of the instrument" $ do
        it "never play one twice in a row, and play all equally often" $
            forM_ [2, 3, 7] $ \count -> do
                chosen <- playedBy 5 count 9000
                [() | (a, b) <- zip chosen (drop 1 chosen), a == b] `shouldBe` []
                sort (nub chosen) `shouldBe` [1 .. count]
                -- From each, each of the others comes next equally often.
                forM_ [(a, b) | a <- [1 .. count], b <- [1 .. count], a /= b] $ \pair -> do
                    let share = fromIntegral (length (filter (== pair) (zip chosen (drop 1 chosen)))) / 9000 :: Double
                    share `shouldSatisfy` (\s -> abs (s * fromIntegral (count * (count - 1)) - 1) < 0.25)

        it "begin with any of them" $ do
            begun <- concat <$> mapM (\seed -> playedBy seed 3 1) [1 .. 300]
            forM_ [1 .. 3] $ \n -> length (filter (== n) begun) `shouldSatisfy` (\count -> count > 70 && count < 130)

        it "play the only one every time" $ playedBy 5 1 50 >>= (`shouldBe` replicate 50 1)

        it "count from the one that played last, however many are skipped" $
            forM_ [1 .. 12] $ \seed -> do
                let patches = [panned (-1), panned 1]
                    panned side = (sampled [0] [constant 48000 0.5]) {instrumentPan = side}
                    effect = (effectOf bare 69 127 (held 48000 100)) {effectInstruments = patches}
                    config = (settings 48000) {noiseSeed = seed, effectVoiceCount = 1}
                forM_ [0 .. 4] $ \skips -> do
                    (output, skipped) <- play config [effect] ([at 0 1] ++ replicate skips (at 50 1) ++ [at 100 1]) 200
                    skipped `shouldBe` fromIntegral skips
                    let sides frame = (lefts output !! frame /= 0, rights output !! frame /= 0)
                    sides 150 `shouldBe` (let (left, right) = sides 0 in (right, left))
                    sides 99 `shouldBe` sides 0

    describe "depend" $ do
        -- Instruments, cents, decibels and noise, all in one.
        let rich = Effect [bare {oscillators = [Oscillator Saw 8 0 0.3 pan], noises = [Noise White 0.1]} | pan <- [-0.8, 0, 0.8]] 60 100 (held 48000 200) 1 700 20 Nothing Nothing [] []
            other = effectOf (sampled [0] [constant 48000 0]) 69 127 (held 48000 200)
            part n = take 400 . drop (400 * n)

        it "on the seed, and give the same each time" $ do
            let run seed = fst <$> play (settings 48000) {noiseSeed = seed} [rich] [at (200 * n) 1 | n <- [0 .. 9]] 2000
            first <- run 1
            run 1 >>= (`same` first)
            second <- run 2
            [n | n <- [0 .. 9], part n first == part n second] `shouldBe` []

        it "on the number of the trigger among all of them, and on no frame, voice or other effect" $ do
            let run voices triggers = fst <$> play (settings 48000) {effectVoiceCount = voices} [rich {effectInstruments = take 1 (effectInstruments rich)}, other] triggers 2000
            plain <- run 4 [at (200 * n) 1 | n <- [0 .. 9]]
            -- Each is like none of the others.
            length (nub [part n plain | n <- [0 .. 9]]) `shouldBe` 10
            -- The seventh is the same whichever effects the six before it were, and wherever.
            forM_ [[2, 2, 2, 2, 2, 2], [1, 2, 1, 1, 2, 2]] $ \earlier -> do
                output <- run 9 ([at 0 effect | effect <- earlier] ++ [at 200 2, at 400 1])
                drop 1 [n | n <- [0 .. 9], part 2 output == part n plain] `shouldBe` []
                part 2 output `same` part 7 plain

        it "on nothing that a skipped one changes, which is counted all the same" $ do
            let long = (effectOf (sampled [0] [constant 48000 0]) 69 127 (held 48000 1900)) {effectLimit = Just 1}
                run second = play (settings 48000) [rich, long, other] [at 0 2, at 10 second, at 20 second, at 400 1, at 800 1] 2000
            (skipping, skipped) <- run 2
            (playing, none) <- run 3
            (skipped, none) `shouldBe` (2, 0)
            any (/= 0) playing `shouldBe` True
            skipping `same` playing

        it "on no variation where there is none, so that all are alike" $ do
            let patch = bare {oscillators = [Oscillator Saw 8 0 0.3 0]}
            (output, _) <- play (settings 48000) [effectOf patch 60 100 (held 48000 200)] [at (200 * n) 1 | n <- [0 .. 9]] 2000
            (music, _) <- perform (settings 48000) nothing {musicChannels = [Channel patch Nothing 1 0 Nothing], musicEvents = [Event 0 1 (NoteOn 60 100)]} noEffects [200]
            forM_ [0 .. 9] $ \n -> part n output `same` music

    it "go through the takes of a sample for each effect by itself, and through none when skipped" $ do
        let patch = sampled [0] [constant 48000 value | value <- [0.1, 0.2, 0.3]]
            effect = effectOf patch 69 127 (held 48000 50)
        (output, skipped) <- play (settings 48000) [effect {effectLimit = Just 1}, effect]
            [at 0 1, at 10 1, at 100 2, at 200 1, at 210 1, at 300 2, at 400 1, at 500 1] 600
        skipped `shouldBe` 2
        [output !! (2 * frame + 1) | frame <- [5, 105, 205, 305, 405, 505]] `shouldBe` [0.1, 0.1, 0.2, 0.2, 0.3, 0.1]

    describe "a limit" $ do
        -- One level for each note, so that the number of notes can be read at any frame.
        let releasing = (sampled [0] [constant 48000 0.01]) {amplitudeEnvelope = Envelope 0 0 1 (held 48000 100)}
            limited limit = (effectOf releasing 69 127 (held 48000 200)) {effectLimit = limit}
            sounding frame output = round (lefts output !! frame * 100) :: Int

        it "lets exactly as many sound at once, whatever the number of voices" $
            forM_ [(voices, limit) | voices <- [1, 16, 17], limit <- [Nothing, Just 1, Just 3, Just 16, Just 17, Just 18]] $ \(voices, limit) -> do
                let room = maybe voices (min voices) limit
                forM_ [room - 1, room, room + 1, room + 5] $ \count -> do
                    (output, skipped) <- play (settings 48000) {effectVoiceCount = voices} [limited limit] (replicate count (at 10 1)) 100
                    (sounding 50 output, skipped) `shouldBe` (min room count, fromIntegral (max 0 (count - room)))

        it "counts a note until its release has ended, and not at the frame where it has" $
            forM_ [(voices, limit) | voices <- [1, 16, 17], limit <- [Nothing, Just 1, Just 16]] $ \(voices, limit) -> do
                let full = replicate (maybe voices (min voices) limit) (at 0 1)
                (alone, _) <- play (settings 48000) [limited Nothing] full 400
                forM_ [(200, 1), (250, 1), (299, 1), (300, 0), (301, 0)] $ \(later, wanted) -> do
                    (output, skipped) <- play (settings 48000) {effectVoiceCount = voices} [limited limit] (full ++ [at later 1]) 400
                    (voices, limit, later, skipped) `shouldBe` (voices, limit, later, wanted)
                    -- The notes that sound go on as they would, and the new one is heard if it starts.
                    take 600 output `same` take 600 alone
                    sounding 350 output `shouldBe` fromIntegral (1 - wanted)

        it "is each effect's own, and all share the voices" $ do
            let run voices = play (settings 48000) {effectVoiceCount = voices}
                    [limited (Just 2), (limited (Just 3)) {effectInstruments = [releasing {instrumentPan = 1}]}, limited Nothing]
                both = concat (replicate 4 [at 10 1, at 10 2])
            (output, skipped) <- run 16 both 100
            (sounding 50 output, round (rights output !! 50 * 100), skipped) `shouldBe` (2, 5 :: Int, 3)
            -- The third takes all the voices that are left.
            (full, others) <- run 16 (both ++ replicate 20 (at 20 3)) 100
            (round (rights full !! 50 * 100), others) `shouldBe` (16 :: Int, 3 + 9)
            (_, crowded) <- run 4 both 100
            crowded `shouldBe` 4

    describe "a mono instrument" $ do
        let single = mono (sampled [0] [constant 48000 0.25, constant 48000 0.5])
            limited limit patches = (effectOf bare 69 127 (held 48000 2000)) {effectInstruments = patches, effectLimit = limit}
            run voices effects triggers = play (settings 48000) {effectVoiceCount = voices} effects triggers 1500

        it "with a limit of one cuts its note for the new one, unless that has the only voice" $ do
            (output, skipped) <- run 2 [limited (Just 1) [single]] [at 0 1, at 1000 1]
            skipped `shouldBe` 0
            map (lefts output !!) [999, 1000, 1120, 1240] `shouldSatisfy` \found ->
                and (zipWith (\a b -> abs (a - b) < 1e-6) found [0.25, 0.75, 0.625, 0.5])
            (kept, one) <- run 1 [limited (Just 1) [single]] [at 0 1, at 1000 1]
            (map (lefts kept !!) [999, 1000, 1240], one) `shouldBe` ([0.25, 0.25, 0.25], 1)
            -- The voices of two that fade are not free until 240 frames after their cut.
            forM_ [(1239, 1), (1240, 0)] $ \(frame, wanted) ->
                snd <$> run 2 [limited (Just 1) [single]] [at 0 1, at 1000 1, at frame 1] >>= (`shouldBe` wanted)
            -- At one frame, a note gives its voice to the next at once.
            (last', none) <- run 1 [limited (Just 1) [single]] [at 100 1, at 100 1, at 100 1]
            (lefts last' !! 200, none) `shouldBe` (0.25, 0)

        it "cuts nothing of another effect, though it be the same instrument" $ do
            (output, skipped) <- run 4 [limited (Just 1) [single], limited (Just 1) [single]] [at 0 1, at 500 2]
            (lefts output !! 1400, skipped) `shouldBe` (0.5, 0)

        it "cuts nothing of another instrument in its effect, which counts for the limit" $
            forM_ [1 .. 8] $ \seed -> do
                -- Two take turns, on the left and on the right.
                let sides = [mono (sampled [pan] [constant 48000 0.25, constant 48000 0.5]) | pan <- [-1, 1]]
                    effect limit = limited limit sides
                    config = (settings 48000) {noiseSeed = seed, effectVoiceCount = 8}
                    found limit triggers = do
                        (output, skipped) <- play config [effect limit] triggers 1500
                        pure (\frame -> sort [lefts output !! frame, rights output !! frame], skipped)
                (one, skipped) <- found (Just 1) [at 0 1, at 500 1, at 600 1]
                (one 400, one 1400, skipped) `shouldBe` ([0, 0.25], [0, 0.25], 2)
                (two, none) <- found (Just 2) [at 0 1, at 500 1, at 1000 1]
                (two 400, two 900, two 1400, none) `shouldBe` ([0, 0.25], [0.25, 0.25], [0.25, 0.5], 0)
                -- One that still fades does not count either when the other instrument starts.
                (fading, all') <- found (Just 2) [at 0 1, at 500 1, at 1000 1, at 1100 1]
                (fading 1450, all') `shouldBe` ([0.5, 0.5], 0)

    it "render the same at any block size, whatever starts, ends, is cut and is skipped" $ do
        let strange = (sampled [-0.7, 0.7] [grit 48000 900, grit 44100 700]) {oscillators = [Oscillator Saw 8 3 0.2 0], noises = [Noise Pink 0.1], instrumentDrive = 0.3, instrumentLevel = 0.3}
            looped = strange {oscillators = [], noises = [], instrumentSamples = [s {sampleLoop = Just (Loop 1 9 1)} | s <- instrumentSamples strange]}
            swept = strange {ladderFilter = Just (LadderFilter 700 0.4 (Envelope 1 9 0.3 4) 3 0), instrumentFormants = [Formant 700 3 1], amplitudeEnvelope = Envelope 1 5 0.6 4}
            effects = Effects
                [ Effect [mono strange, looped, mono swept] 69 110 3.3 0.6 900 9 (Just 2) Nothing [] []
                , Effect [swept] 69 90 7 0.5 35.5 3 Nothing Nothing [] []
                , Effect [mono looped] 69 127 11 0.4 1200 60 (Just 1) Nothing [] [] ]
                [Trigger (37 * n) (1 + fromIntegral (n * 5 `mod` 3)) (Placement 0.7 (fromIntegral (n `mod` 5) / 4 - 0.5)) | n <- [0 .. 199]] 0.9
            run blocks = perform (settings 44100) {effectVoiceCount = 4} nothing effects blocks
        (whole, skipped) <- run [9000]
        skipped `shouldSatisfy` (\count -> count > 20 && count < 150)
        forM_ [1, 7, 64, 441, 4096] $ \size -> do
            (split, others) <- run (blocksOf size 9000)
            others `shouldBe` skipped
            split `same` whole

    describe "are freed only after the voices that may play them" $ do
        -- What is made and freed in turn, for three effects, where one step may fail.
        let steps failing = do
                done <- newIORef []
                let step name = do
                        when (name == failing) $ throwIO (userError name)
                        name <$ modifyIORef' done (name :)
                    hold name act = bracket (step ("effect " ++ name)) (const (() <$ step ("free effect " ++ name))) (const (act name))
                result <- try $ withCues hold (step "voices") (const (() <$ step "free voices"))
                    (\_ name -> name <$ step ("cue " ++ name)) (\name -> () <$ step ("free cue " ++ name))
                    ["1", "2", "3"] (\_ cues -> cues <$ step "play")
                (,) (either (\failed -> Left (ioeGetErrorString failed)) Right result) . reverse <$> readIORef done
            effects = map ("effect " ++)
            freed made = map ("free effect " ++) (reverse made)
            every = ["1", "2", "3"]
        it "when all goes well" $
            steps "" >>= (`shouldBe` (Right every, effects every ++ ["voices", "cue 1", "cue 2", "cue 3", "play", "free voices", "free cue 1", "free cue 2", "free cue 3"] ++ freed every))
        it "when the playing fails" $
            steps "play" >>= (`shouldBe` (Left "play", effects every ++ ["voices", "cue 1", "cue 2", "cue 3", "free voices", "free cue 1", "free cue 2", "free cue 3"] ++ freed every))
        it "when a cue cannot be made" $
            steps "cue 3" >>= (`shouldBe` (Left "cue 3", effects every ++ ["voices", "cue 1", "cue 2", "free voices", "free cue 1", "free cue 2"] ++ freed every))
        it "when there are no voices" $
            steps "voices" >>= (`shouldBe` (Left "voices", effects every ++ freed every))
        it "when an effect cannot be prepared" $
            steps "effect 2" >>= (`shouldBe` (Left "effect 2", ["effect 1", "free effect 1"]))

    it "add nothing to the music but themselves, and are not changed by it" $ do
        let patch = bare {oscillators = [Oscillator Saw 8 0 0.2 0], noises = [Noise White 0.05]}
            music = nothing {musicChannels = [Channel patch Nothing 1 0 Nothing], musicEvents = [Event (700 * n) 1 (NoteOn (50 + fromIntegral n) 90) | n <- [0 .. 9]], musicBus = defaultMusicBus}
            effects = Effects [Effect [patch, patch {instrumentPan = 0.5}] 60 100 9 0.4 300 6 (Just 2) Nothing [] []] [at (300 * n) 1 | n <- [0 .. 30]] 0.8
        (alone, _) <- perform (settings 48000) music noEffects [9600]
        (over, skipped) <- perform (settings 48000) nothing effects [9600]
        (both, skipped') <- perform (settings 48000) music effects [9600]
        both `near` zipWith (+) alone over
        skipped' `shouldBe` skipped

    describe "without any variation, render as before there were any" $
        forM_ (zip pieces before) $ \((name, run), (skips, exact)) -> it name $ do
            (output, skipped) <- run
            skipped `shouldBe` skips
            let found = checksum output
            when (found /= exact) $ expectationFailure (advice exact found)
