module Loops (spec, endless) where

import Akous
import Control.Monad (forM, forM_, unless, when)
import Data.List (sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.Types (CDouble (..), CFloat, CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray, withArrayLen)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Mono hiding (spec)
import Strikes (Strike (..), effectOf, striking)
import Test.Hspec hiding (before)

-- A loop in samples: its start, end and crossfade.
type Points = (Int, Int, Int)

-- The start of the endless recording that a looped one stands for, from its definition.
endless :: Int -> Points -> Vector.Vector Float -> Vector.Vector Float
endless count (start, end, crossfade) audio = Vector.constructN count next
  where
    next made
        | k >= end = made Vector.! (k - (end - start))
        | n >= 0 = realToFrac (at k * cos t + at (start - crossfade + n) * sin t)
        | otherwise = audio Vector.! k
      where
        k = Vector.length made
        n = k - (end - crossfade)
        t = fromIntegral n / fromIntegral crossfade * pi / 2 :: Double
    at k = realToFrac (audio Vector.! k) :: Double

-- Times that stand for whole samples at a rate. A crossfade as long as the loop is
-- exactly that long in milliseconds too.
loopAt :: Int -> Points -> Loop
loopAt rate (start, end, crossfade) = Loop (ms start) (ms end) (min (ms crossfade) (ms end - ms start))
  where ms samples = fromIntegral samples * 1000 / fromIntegral rate

pointsAt :: Int -> Loop -> Points
pointsAt rate (Loop start end crossfade) = (samples start, samples end, min (samples crossfade) (samples end - samples start))
  where samples ms = floor (toRational ms * fromIntegral rate / 1000 + 1 / 2)

-- On key 60 as recorded, on the left at full gain.
following :: Maybe Loop -> [Recording] -> Sample
following loop = Sample 60 True (0, 127) (0, 127) 1 [-1] loop

playing :: [Sample] -> Instrument
playing parts = (sampled [0] []) {instrumentSamples = parts}

-- The same sample with its takes written out for a number of frames, and as far again
-- as a read or the making of a copy can reach. It is never transposed further up than
-- it is said to be.
written :: Int -> Int -> Int -> Sample -> Sample
written rate frames highest sample = case sampleLoop sample of
    Nothing -> sample
    Just loop -> sample {sampleLoop = Nothing, sampleTakes = map (long loop) (sampleTakes sample)}
  where
    long loop (Recording own audio) =
        let speed = fromIntegral own / fromIntegral rate * 2 ** (fromIntegral highest / 12) :: Double
        in Recording own (endless (ceiling ((fromIntegral frames + 200) * speed) + 200) (pointsAt own loop) audio)

writtenIn :: Int -> Int -> Int -> Instrument -> Instrument
writtenIn rate frames highest patch = patch {instrumentSamples = map (written rate frames highest) (instrumentSamples patch)}

-- The limit that the reading of a loop keeps to, at full gain.
close :: [Float] -> [Float] -> Expectation
close = within 1e-5

within :: Float -> [Float] -> [Float] -> Expectation
within limit actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, not (abs (a - b) <= limit)] `shouldBe` []

lefts :: [Float] -> [Float]
lefts = map fst . pairs

-- The next Double up or down from one above zero.
up, down :: Double -> Double
up x = let (m, e) = decodeFloat x in encodeFloat (m + 1) e
down x = let (m, e) = decodeFloat x in if m == 2 ^ (52 :: Int) then encodeFloat (2 * m - 1) (e - 1) else encodeFloat (m - 1) e

foreign import ccall safe "test_read" cRead
    :: CUInt -> CUInt -> Ptr CFloat -> CSize -> CSize -> CSize -> CSize -> CInt -> CInt -> CDouble
    -> CSize -> Ptr Word64 -> Ptr Double -> Ptr Double -> Ptr Double -> Ptr Word64 -> IO CInt

-- The place and value read at each age, the speed of the copy that is read, and how
-- many samples all copies hold. Prepared for any transposition up to 127 semitones.
readAt :: Int -> Recording -> Points -> Int -> [Word64] -> IO ([(Double, Double)], Double, Integer)
readAt rate recording points semitones = readMoved rate recording points semitones 0

-- The same moved by cents, and prepared for as many up.
readMoved :: Int -> Recording -> Points -> Int -> Double -> [Word64] -> IO ([(Double, Double)], Double, Integer)
readMoved rate (Recording own audio) (start, end, crossfade) semitones cents ages =
    Vector.unsafeWith audio $ \values -> withArrayLen ages $ \count wanted ->
        allocaArray count $ \places -> allocaArray count $ \heard -> alloca $ \speed -> alloca $ \held -> do
            ready <- cRead (fromIntegral rate) (fromIntegral own) (castPtr values) (fromIntegral (Vector.length audio))
                (fromIntegral start) (fromIntegral end) (fromIntegral crossfade) 127 (fromIntegral semitones) (realToFrac cents)
                (fromIntegral count) wanted places heard speed held
            ready `shouldBe` 1
            (,,) <$> (zip <$> peekArray count places <*> peekArray count heard) <*> peek speed <*> (toInteger <$> peek held)

-- Loops with the length of their recording: of one to three samples, 100 and more, odd
-- and even, from sample 0 and to the last sample, and with no crossfade, one sample of
-- it, and one as long as the start, as the loop, and as both.
shapes :: [(Int, Points)]
shapes =
    [ (1, (0, 1, 0)), (9, (0, 1, 0)), (60, (40, 41, 1)), (60, (40, 42, 0)), (60, (41, 43, 2)), (53, (50, 53, 0)), (70, (50, 53, 3))
    , (300, (200, 300, 0)), (400, (201, 301, 1)), (250, (100, 200, 100)), (400, (30, 331, 30)), (700, (500, 601, 101))
    , (333, (0, 333, 0)), (1000, (7, 1000, 7)), (640, (300, 556, 200)) ]

spec :: Spec
spec = do
    forM_ [44100, 48000, 96000] $ \own ->
        it ("play as the endless recording would, from " ++ show own ++ " Hz and at any transposition") $
            forM_ [(shape, semitones) | shape <- shapes, semitones <- [-24, 0, 7, 11, 12, 24, 60]] $ \((len, points@(start, end, _)), semitones) -> do
                let speed = fromIntegral own / 48000 * 2 ** (fromIntegral semitones / 12) :: Double
                    -- More than twenty times round a short loop, and three round a long one.
                    held = max 600 (ceiling (fromIntegral (end + 3 * (end - start)) / speed))
                    frames = held + 500
                    sample = following (Just (loopAt own points)) [grit own len]
                    run part = played (settings 48000) [(playing [part]) {amplitudeEnvelope = Envelope 0 0 1 (400 / 48)}]
                        [on 0 1 (60 + semitones) 127, off (fromIntegral held) 1 (60 + semitones)] frames
                output <- run sample
                expected <- run (written 48000 frames semitones sample)
                any (/= 0) (drop (2 * held) output) `shouldBe` True
                all (== 0) (drop (2 * (held + 400)) output) `shouldBe` True
                output `close` expected

    it "leave behind what comes before the loop, however loud it is" $
        forM_ [(start, size, semitones) | start <- [60 .. 70], size <- [1, 2, 101], semitones <- [0, 11, 23, 24, 29, 36]] $ \(start, size, semitones) -> do
            let audio = Vector.replicate start 0.9 <> Vector.map (* 0.1) (recordingAudio (grit 96000 size))
                sample = following (Just (loopAt 96000 (start, start + size, 0))) [Recording 96000 audio]
                run part = played (settings 48000) [playing [part]] [on 0 1 (60 + semitones) 127] 400
            output <- run sample
            run (written 48000 400 semitones sample) >>= close output

    it "play exactly the endless recording at its own rate, on every key if they do not follow pitch" $
        forM_ [(rate, shape) | rate <- [44100, 48000, 96000], shape <- shapes] $ \(rate, (len, points)) -> do
            let recording = grit rate len
                sample = following (Just (loopAt rate points)) [recording]
                expected = concat [[x, 0] | x <- Vector.toList (endless 4000 points (recordingAudio recording))]
            forM_ [(sample, 60), (sample {sampleFollowsPitch = False}, 97)] $ \(part, key) ->
                played (settings rate) [playing [part]] [on 0 1 key 127] 4000 >>= \output -> (output == expected) `shouldBe` True

    it "keep their place for a note of ten seconds" $
        forM_ [(0, (1234, 5678, 900)), (7, (1234, 5679, 900))] $ \(semitones, points) -> do
            let sample = following (Just (loopAt 48000 points)) [grit 48000 6000]
                run part = played (settings 48000) [playing [part]] [on 0 1 (60 + semitones) 127] 480000
            output <- run sample
            any (/= 0) (drop 959000 output) `shouldBe` True
            run (written 48000 480000 semitones sample) >>= close output

    it "can fade two loud parts to more than full level, which only the output clamps" $
        forM_ [(before, inside) | before <- [1, -1], inside <- [1, -1, 0.5]] $ \(before, inside) -> do
            let points = (300, 700, 250)
                audio = Vector.generate 800 (\k -> if k < 300 then realToFrac before else if k < 700 then realToFrac inside else 0)
                sample = following (Just (loopAt 48000 points)) [Recording 48000 audio]
                table = [ if k < 700 then value k else value (300 + (k - 300) `mod` 400) | k <- [0 .. 1999 :: Int] ]
                value k | k < 300 = before
                        | k < 450 = inside
                        | otherwise = let t = fromIntegral (k - 450) / 250 * pi / 2 in inside * cos t + before * sin t :: Double
                run part = render (settings 48000) (Music [] [] [] defaultMusicBus)
                    (striking [playing [part]] [Strike 0 1 60 127 1 0 1000] 1) [2000] >>= either (fail . show) pure
                heard = fmap lefts . audioSamples . renderedAudio
            when (before == inside) $ maximum (map abs table) `shouldSatisfy` (> 1.414)
            quiet <- run sample {sampleLevel = 0.5}
            outputClamped quiet `shouldBe` False
            heard quiet >>= (`near` map (realToFrac . (0.5 *)) table)
            loud <- run sample
            outputClamped loud `shouldBe` (maximum (map abs table) > 1)
            heard loud >>= (`near` map (realToFrac . max (-1) . min 1) table)

    describe "read directly" $ do
        let far = [0 .. 40] ++ concat [[2 ^ n - 1, 2 ^ n, 2 ^ n + 1] | n <- [6 .. 39 :: Int]] ++ [2 ^ (40 :: Int) - k | k <- [0 .. 40]]
            loops = [(1, (0, 1, 0)), (30, (20, 21, 1)), (30, (20, 22, 0)), (40, (20, 23, 3)), (300, (150, 250, 50)), (300, (150, 251, 50)), (4096, (0, 4096, 0)), (5000, (900, 4999, 900))]

        it "keep their place up to 2^40 frames, at any speed" $
            forM_ [ (own, rate, semitones, cents, loop) | (own, rate) <- [(48000, 48000), (44100, 48000), (384000, 8000), (1, 4294967295), (4294967295, 1), (4294967291, 4294967295)]
                  , (semitones, cents) <- [(-127, 0), (-24, 0), (0, 0), (7, 0), (127, 0), (-127, -1200), (0, 1200), (3, -70.3), (127, 1200)], loop <- loops ] $ \(own, rate, semitones, cents, (len, points@(start, end, _))) -> do
                (reads', speed, _) <- readMoved rate (grit own len) points semitones cents far
                let whole = fromIntegral own / fromIntegral rate * 2 ** (fromIntegral semitones / 12 + cents / 1200) :: Double
                    halvings = round (logBase 2 (whole / speed)) :: Int
                    scale = 2 ^ halvings :: Integer
                    size = toInteger (end - start)
                    -- The samples after which this copy repeats.
                    period = fromInteger (size `div` gcd size scale) :: Rational
                speed `shouldSatisfy` (< 2)
                halvings == 0 || speed >= 1 `shouldBe` True
                abs (speed * fromInteger scale / whole - 1) `shouldSatisfy` (< 1e-12)
                forM_ (zip far reads') $ \(age, (place, value)) -> do
                    let exact = toRational age * toRational speed
                        rounds = round ((exact - toRational place) / period) :: Integer
                        slip = exact - toRational place - fromInteger rounds * period
                    unless (abs slip <= 1 / 1024 && rounds >= 0 && (rounds == 0 || toRational place * fromInteger scale >= fromIntegral start) && abs value < 1) $
                        expectationFailure (show (own, rate, semitones, points, age, place, value, speed, fromRational exact :: Double))

        it "give the same value whenever they come to the same place" $
            -- The speeds are a few halves and quarters, so the places repeat exactly.
            forM_ [(own, loop) | own <- [24000, 72000, 84000, 240000, 336000], loop <- loops] $ \(own, (len, points@(start, end, _))) -> do
                let cycle' = 4 * 8 * fromIntegral (end - start) :: Word64
                    from = 4 * fromIntegral start + 2000
                    late = [age | age <- far, age >= from]
                (reads', _, _) <- readAt 48000 (grit own len) points 0 late
                (early, _, _) <- readAt 48000 (grit own len) points 0 [from + (age - from) `mod` cycle' | age <- late]
                map snd reads' `shouldBe` map snd early

        it "hold no more than a few copies of the part that is played" $
            forM_ [(own, points) | own <- [24000, 48000, 384000], points <- [(0, 1, 0), (0, 99999, 0), (0, 65536, 0), (90000, 90001, 0), (5000, 100000, 5000)]] $ \(own, points@(start, end, _)) -> do
                (_, _, held) <- readAt 48000 (grit own 200000) points 0 []
                let copies = 1 + length (takeWhile (>= 2) (iterate (/ 2) (fromIntegral own / 48000 * 2 ** (127 / 12) :: Double)))
                    fixed = 128 * copies
                held `shouldSatisfy` (<= toInteger (2 * start + copies * (end - start) + fixed))
                -- A loop that can be halved each time takes no more than two of it.
                when (end - start == 65536) $ held `shouldSatisfy` (<= toInteger (2 * end + fixed))

    it "keep a tone of whole cycles steady without a crossfade, at its own pitch and a fifth up" $ do
        let audio = Vector.generate 1500 (\k -> realToFrac (0.9 * sin (2 * pi * fromIntegral k / 100 :: Double)))
            sample = following (Just (loopAt 48000 (250, 1250, 0))) [Recording 48000 audio]
        forM_ [(0, 1e-6), (7, 1e-3)] $ \(semitones, limit) -> do
            output <- lefts <$> played (settings 48000) [playing [sample]] [on 0 1 (60 + semitones) 127] 20000
            let step = 2 * pi * 2 ** (fromIntegral semitones / 12) / 100 :: Double
            -- The recording begins with a step, which is not part of the loop.
            within limit (drop 200 output) [realToFrac (0.9 * sin (step * n)) | n <- [200 .. 19999]]

    describe "round their times" $ do
        let audio n = grit 32000 n
            -- A sample at 32000 Hz is 1/32 ms, so half of one is exact.
            at samples = samples / 32
            plays loop n points = do
                output <- played (settings 32000) [playing [following (Just loop) [audio n]]] [on 0 1 60 127] 1000
                output `shouldBe` concat [[x, 0] | x <- Vector.toList (endless 1000 points (recordingAudio (audio n)))]
            refused loop n = render (settings 32000) (Music [seat (playing [following (Just loop) [audio n]]) Nothing] [] [] defaultMusicBus) (Effects [] [] 1) [1]
                >>= either (`shouldBe` RenderError "loopEndMs") (const (expectationFailure (show loop)))

        it "to the nearest sample, and half a sample to the later one" $ do
            forM_ [(id, 1), (up, 1), (down, 0)] $ \(nudge, later) -> do
                plays (Loop (nudge (at 40.5)) (at 90) (at 20)) 100 (40 + later, 90, 20)
                plays (Loop (at 40) (nudge (at 90.5)) (at 20)) 100 (40, 90 + later, 20)
                plays (Loop (at 40) (at 90) (nudge (at 20.5))) 100 (40, 90, 20 + later)
            plays (Loop 0 (at 0.5) 0) 100 (0, 1, 0)
            refused (Loop 0 (down (at 0.5)) 0) 100

        it "and hold a crossfade that rounding makes too long to the loop" $ do
            plays (Loop (at 40.5) (at 60.25) (at 19.75)) 100 (41, 60, 19)
            plays (Loop (at 40.5) (at 41.75) (at 1.25)) 100 (41, 42, 1)
            plays (Loop (at 40.5) (at 42.25) (at 1.75)) 100 (41, 42, 1)

        it "to at least one sample from start to end" $ do
            plays (Loop (down (at 40.5)) (at 40.5) 0) 100 (40, 41, 0)
            refused (Loop (at 40.5) (down (at 41.5)) 0) 100
            refused (Loop (at 40) (down (at 40.5)) 0) 100

        it "at the end of a recording, and refuse only half a sample more" $ do
            plays (Loop 0 (down (at 100.5)) 0) 100 (0, 100, 0)
            refused (Loop 0 (at 100.5) 0) 100
            refused (Loop 0 (up (at 100.5)) 0) 100
            forM_ [(rate, n) | rate <- [44100, 48000, 96000, 22050], n <- [1, 7, 100, 12345]] $ \(rate, n) -> do
                let nearest = fromRational (toRational n * 1000 / fromIntegral rate) :: Double
                    run end = render (settings rate) (Music [seat (playing [following (Just (Loop 0 end 0)) [grit rate n]]) Nothing] [] [on 0 1 60 127] (MusicBus Nothing Nothing Nothing 1 1))
                        (Effects [] [] 1) [3 * n]
                forM_ [down nearest, nearest, up nearest] $ \end -> do
                    output <- run end >>= either (fail . show) (audioSamples . renderedAudio)
                    lefts output `shouldBe` concat (replicate 3 (Vector.toList (recordingAudio (grit rate n))))
                either (const True) (const False) <$> run (fromRational ((toRational n + 0.51) * 1000 / fromIntegral rate)) >>= (`shouldBe` True)

    -- Each instrument is compared with one that has its takes written out.
    describe "leave the rest of a note as it is" $ do
        let loop = loopAt 48000 (600, 1000, 300)
            sample = following (Just loop) [grit 48000 1100]
            shaped parts = (playing parts) {amplitudeEnvelope = Envelope 2 5 0.7 30, ladderFilter = Just (LadderFilter 900 0.4 (Envelope 1 30 0.2 40) 2 1), instrumentDrive = 0.3}
            compared config patches events frames = do
                output <- played config patches events frames
                any (/= 0) output `shouldBe` True
                played config (map (writtenIn 48000 frames 12) patches) events frames >>= close output
                pure output

        it "released before the loop, within it and after several times round, for longer than the loop" $
            forM_ [(patch, frame, key) | patch <- [shaped [sample], (playing [sample]) {amplitudeEnvelope = Envelope 0 0 1 30}], frame <- [1, 300, 599, 600, 601, 800, 999, 1000, 1001, 5000], key <- [60, 65]] $ \(patch, frame, key) -> do
                output <- compared (settings 48000) [patch] [on 0 1 key 127, off frame 1 key] (fromIntegral frame + 1600)
                -- The release is 1440 frames, more than three times round.
                any (/= 0) (take 200 (drop (2 * (fromIntegral frame + 1300)) output)) `shouldBe` True
                all (== 0) (drop (2 * (fromIntegral frame + 1440)) output) `shouldBe` True

        it "held as an effect for longer than the recording" $ do
            let config = (settings 48000) {effectVoiceCount = 1}
                patch = (playing [sample]) {amplitudeEnvelope = Envelope 0 0 1 10}
                triggers = [Strike 0 1 62 127 1 0 100, Strike 5279 1 60 127 1 0 10, Strike 5280 1 60 127 1 0 10]
            (output, skipped) <- struck config [patch] triggers 7000
            (expected, _) <- struck config [writtenIn 48000 7000 12 patch] triggers 7000
            output `close` expected
            any (/= 0) (take 200 (drop (2 * 5150) output)) `shouldBe` True
            -- It keeps its voice for exactly its hold and release.
            skipped `shouldBe` 1

        it "together with a sample that has no loop and ends" $ do
            let plain = Sample 60 True (0, 127) (0, 127) 0.5 [1] Nothing [grit 48000 700]
            forM_ [[sample, plain], [plain, sample]] $ \parts -> do
                output <- compared (settings 48000) {voiceCount = 1} [playing parts] [on 0 1 60 127] 5000
                let (left, right) = unzip (pairs output)
                map fromEnum [any (/= 0) (drop 4900 left), any (/= 0) (take 700 right), any (/= 0) (drop 700 right)] `shouldBe` [1, 1, 0]

        it "with several takes on several lanes, each with the loop at its own rate" $ do
            let several = Sample 60 True (0, 127) (0, 127) 0.4 [-1, 0.3, 1] (Just (Loop 7.3 19.77 3.1))
                    [grit 48000 1000, grit 44100 872, grit 96000 2500, grit 22050 500]
                notes = concat [[on (700 * n) 1 key 100, off (700 * n + 2500) 1 key] | (n, key) <- zip [0 ..] [60, 60, 67, 60, 48, 67]]
            _ <- compared (settings 48000) [playing [several]] (sortOn eventFrame notes) 8000
            -- Each lane by itself.
            forM_ [0 .. 3] $ \turn -> do
                let lane = several {sampleLanes = [-1], sampleLevel = 1, sampleTakes = [cycle (sampleTakes several) !! turn]}
                compared (settings 48000) [playing [lane]] [on 0 1 63 127] 5000

    it "are cut, stolen and released as an oscillator is" $ do
        -- At this rate key 69 is 100 samples long.
        let audio = Vector.generate 1000 (\k -> realToFrac (sin (2 * pi * fromIntegral k / 100 :: Double)))
            looped = (sampled [0] [Recording 44000 audio]) {instrumentLevel = 0.2}
            loops = looped {instrumentSamples = [part {sampleLoop = Just (loopAt 44000 (300, 900, 0))} | part <- instrumentSamples looped]}
            oscillates = looped {instrumentSamples = [], oscillators = [Oscillator Sine 8 0 1 0]}
            other = tone {instrumentLevel = 0.3}
            shape mode patch = patch {instrumentMode = mode, amplitudeEnvelope = Envelope 1 20 0.6 40, ladderFilter = Just (LadderFilter 1500 0.2 (Envelope 0 0 1 0) 0 1)}
            notes = sortOn eventFrame (concat
                [ [on (311 * n) channel 69 velocity, off (311 * n + 900 + 700 * (n `mod` 5)) channel 69]
                | (n, velocity) <- zip [0 .. 40] (cycle [127, 60, 90, 30, 110, 75, 20]), let channel = 1 + fromIntegral (n `mod` 3) `div` 2 ])
            triggers = [Strike (411 * n) 1 69 100 1 0 (fromIntegral (n `mod` 4) * 23) | n <- [0 .. 30]]
        forM_ [(mode, voices) | mode <- [Poly, Mono], voices <- [1, 2, 4, 64]] $ \(mode, voices) -> do
            let config = (settings 44000) {voiceCount = voices, effectVoiceCount = min 3 voices}
            output <- played config [shape mode loops, other] notes 16000
            played config [shape mode oscillates, other] notes 16000 >>= near output
            (hits, skipped) <- struck config [shape mode loops] triggers 16000
            (expected, skipped') <- struck config [shape mode oscillates] triggers 16000
            hits `near` expected
            skipped `shouldBe` skipped'

    it "are cut by a choke on another channel, while held and in their release" $
        forM_ [44100, 48000] $ \rate -> do
            let sample = following (Just (loopAt rate (200, 300, 20))) [grit rate 300]
                bell part = (playing [part]) {amplitudeEnvelope = Envelope 0 0 1 100, instrumentLevel = 0.7}
                channels part = [(seat (bell part) Nothing) {channelChoke = Just 1}, (seat tone Nothing) {channelChoke = Just 1, channelPan = 1}]
                run part events = fst <$> perform (settings rate) (Music (channels part) [] events (MusicBus Nothing Nothing Nothing 1 1)) noEffects [2600]
                gone = 2000 + rate `div` 200 + 1
            forM_ [[], [off 1700 1 60]] $ \release -> do
                -- The recording has gone round many times by the cut.
                let events = [on 0 1 60 127] ++ release ++ [on 2000 2 60 127]
                output <- run sample events
                cutsChannels rate (channels sample) events 2600
                run (written rate 2600 0 sample) events >>= (output `close`)
                -- The loop is on the left, and what cuts it is on the right.
                any (/= 0) (take 200 (drop 2000 (lefts output))) `shouldBe` True
                all (== 0) (drop gone (lefts output)) `shouldBe` True

    it "render the same at any block size" $ do
        let parts = [ Sample 60 True (0, 127) (0, 127) 0.4 [-0.7, 0.7] (Just (loopAt 48000 (400, 731, 200))) [grit 48000 900, grit 44100 700, grit 96000 1700]
                    , Sample 60 False (0, 127) (0, 127) 0.3 [0] (Just (loopAt 48000 (5, 8, 1))) [grit 48000 10] ]
            patch = (playing parts) {amplitudeEnvelope = Envelope 1 40 0.5 20, instrumentDrive = 0.2, instrumentLevel = 0.3}
            score = sortOn eventFrame (concat [[on (150 * n) 1 key 100, off (150 * n + 3000) 1 key] | (n, key) <- zip [0 ..] [60, 60, 67, 84, 40, 120, 60, 61]])
            effects = striking [patch] [Strike (333 * n) 1 key 90 0.5 0 40 | (n, key) <- zip [0 ..] [60, 72, 53, 60]] 1
            run = perform (settings 48000) {voiceCount = 5, effectVoiceCount = 2} (Music [seat patch Nothing] [] score defaultMusicBus) effects
        whole <- run [6000]
        fst whole `shouldSatisfy` any (/= 0)
        forM_ [1, 7, 64, 4096] $ \size -> run (blocksOf size 6000) >>= \split -> (split == whole) `shouldBe` True

    it "keep to their rules in render, in music and in effects" $ do
        let recording = grit 48000 4800
            second = grit 48000 480
            tried loop takes = forM [(1 :: Int), 2] $ \place -> do
                let patch = playing [following Nothing [recording], following (Just loop) takes]
                    (channels, others) = if place == 1 then ([seat patch Nothing], []) else ([], [patch])
                render (settings 48000) (Music channels [] [] defaultMusicBus) (Effects [effectOf other 60 100 10 | other <- others] [] 1) [1]
            accepts loop = tried loop [recording] >>= mapM_ (either (expectationFailure . show . (,) loop) (const (pure ())))
            refuses field loop takes = tried loop takes >>= mapM_ (either (`shouldBe` RenderError field) (const (expectationFailure (show loop))))
            huge = 1.7976931348623157e308
        mapM_ accepts [ Loop 0 100 0, Loop 10 20 10, Loop 10 60 10, Loop 50 60 10, Loop 0 0.011 0, Loop 99.5 100 0, Loop 20 (up 40) 20, Loop (-0.0) 5 (-0.0)
                      , Loop 5e-324 100 0, Loop 5e-324 100 5e-324 ]
        forM_ [-5e-324, -1, 0 / 0, 1 / 0, -1 / 0] $ \bad -> do
            refuses "loopStartMs" (Loop bad 100 0) [recording]
            refuses "loopEndMs" (Loop 0 bad 0) [recording]
            refuses "loopCrossfadeMs" (Loop 50 100 bad) [recording]
        forM_ [Loop 0 0 0, Loop 50 50 0, Loop 50 (down 50) 0, Loop (up 50) 50 0, Loop 60 50 0] $ \loop -> refuses "loopEndMs" loop [recording]
        refuses "loopCrossfadeMs" (Loop 10 60 (up 10)) [recording]
        refuses "loopCrossfadeMs" (Loop 0 60 5e-324) [recording]
        refuses "loopCrossfadeMs" (Loop 50 60 (up 10)) [recording]
        refuses "loopCrossfadeMs" (Loop 0.30000000000000004 0.5 0.2) [recording]
        forM_ [100.011, 200, 1e300, huge] $ \end -> refuses "loopEndMs" (Loop 0 end 0) [recording]
        refuses "loopEndMs" (Loop huge (huge / 2) 0) [recording]
        -- Every take must be long enough.
        accepts (Loop 0 10 0) >> tried (Loop 0 10 0) [recording, second, recording] >>= mapM_ (either (expectationFailure . show) (const (pure ())))
        refuses "loopEndMs" (Loop 0 10.011 0) [recording, second, recording]
        refuses "loopEndMs" (Loop 0 10.011 0) [second, recording]
        refuses "loopEndMs" (Loop 0 0.02 0) [recording, Recording 8000 (Vector.replicate 100 0)]
