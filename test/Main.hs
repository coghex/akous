module Main (main) where

import Akous
import qualified Chokes
import qualified Controls
import Control.Monad (forM, forM_)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.Either (isLeft)
import Data.List (isInfixOf, nub, sort, sortOn, tails)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import FirstListen
import qualified EffectFiles
import qualified Effects
import qualified Engines
import qualified Formants
import GHC.Float (castFloatToWord32)
import HeldUp (heldUp)
import qualified InstrumentFiles
import qualified Kits
import qualified Live
import qualified LiveEffects
import qualified Loadings
import qualified Loops
import qualified Mono
import Mono (seat)
import qualified Overlaid
import qualified Places
import qualified Panels
import qualified Players
import qualified Portfolio
import qualified Ranges
import Report (report)
import qualified SampleFiles
import Scores
import qualified Screens
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hGetContents')
import System.IO.Error (isDoesNotExistError)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, readProcessWithExitCode, waitForProcess)
import Temporary (inTemporaryDirectory)
import qualified Terminals
import Strikes (Strike (..), effectOf, striking)
import Test.Hspec
import qualified Titles
import qualified TrackLists
import qualified Tracks

settings :: RenderSettings
settings = RenderSettings 48000 8 4 12345

sine :: Instrument
sine = Instrument [Oscillator Sine 8 0 1 0] [] [] Nothing (Envelope 0 0 1 0) 0 1 0 Poly [] []

on :: Word64 -> Int -> Int -> Event
on frame key velocity = Event frame 1 (NoteOn key velocity)

off :: Word64 -> Int -> Event
off frame key = Event frame 1 (NoteOff key)

-- A bus that changes nothing below full scale.
plainBus :: MusicBus
plainBus = MusicBus Nothing Nothing Nothing 1 1

plain :: [Instrument] -> [Event] -> Music
plain instruments events = Music [seat patch Nothing | patch <- instruments] [] events plainBus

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

-- Whether another thread gets to run well before some work ends. Work that never
-- lets one in holds it up for all its time at every attempt, while a busy
-- machine only spoils some of them.
sharesTime :: IO () -> Expectation
sharesTime work = attempts (10 :: Int)
  where
    attempts left' = do
        share <- heldUp work
        if share < 0.5 || left' == 1 then share `shouldSatisfy` (< 0.5) else attempts (left' - 1)

-- Rates, times in milliseconds and the whole number of frames they stand for.
-- Hardly any is exact in milliseconds, and each is worked out in several ways.
wholeFrameTimes :: [(Int, Double, Word64)]
wholeFrameTimes =
    [(280, 25, 7), (140, 50, 7), (44100, 10, 441), (48000, 2.5, 120), (44100, 517000 / 44100, 517)] ++
    [ (rate, time, frames)
    | rate <- [1, 7, 280, 8000, 11025, 22050, 44100, 48000, 96000, 192000, 4294967295]
    , frames <- [1, 3, 47, 517, 577, 1001, 1691]
    , let (k, r) = (fromIntegral frames, fromIntegral rate) :: (Double, Double)
    , time <- nub [k * 1000 / r, k / r * 1000, fromRational (toRational k * 1000 / toRational r)] ]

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

-- The white noise of a numbered note, worked out here so that a change to the
-- numbers, or to what they seed, is noticed.
whiteNoise :: Word64 -> Word64 -> [Float]
whiteNoise seed number =
    [ realToFrac (fromIntegral (mix state `shiftR` 11) * 2 ** (-52) - 1 :: Double)
    | state <- drop 1 (iterate (+ 0x9e3779b97f4a7c15) (mix (seed `xor` (number * 0xd1b54a32d192ed03)))) ]
  where
    mix z0 = z2 `xor` (z2 `shiftR` 31)
      where
        z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb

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
    (plain [patch] events) {musicChannels = [seat patch (Just 1)], musicGroups = [group]}

-- Loud, dense music that uses every processor, with one instrument in no group.
wall :: Music
wall = Music
    { musicChannels = [seat drone (Just 1), seat drone {instrumentPan = 0.4} (Just 1), seat sine Nothing]
    , musicGroups = [Group (Just 0.4) (Just (Compressor (-24) 4 5 250)) (Just (Reverb 0.35 1.5))]
    , musicEvents = [ on 0 45 127, on 63 52 127, Event 64 2 (NoteOn 57 127), Event 65 3 (NoteOn 33 127)
                    , off 3000 45, Event 4001 2 (NoteOff 57) ]
    , musicBus = defaultMusicBus
    }
  where
    drone = Instrument [Oscillator Saw 8 (-4) 0.7 (-0.6), Oscillator Saw 8 5 0.7 0.6] [Noise Pink 0.1] []
        (Just (LadderFilter 900 0.3 (Envelope 3 50 0.7 20) 2 1)) (Envelope 5 30 0.8 15) 0.2 1 (-0.1) Poly [] []

strikes :: Effects
strikes = striking [pick]
    [ Strike 100 1 69 127 0.4 (-0.5) 5, Strike 1023 1 76 100 0.4 0.5 20
    , Strike 1023 1 81 90 0.3 0 1, Strike 4096 1 60 127 0.4 0 30 ] 0.8

pick :: Instrument
pick = Instrument [Oscillator Square 8 0 0.5 0] [Noise White 0.3] [] Nothing (Envelope 0 20 0.2 10) 0.3 0.8 0 Poly [] []

-- An instrument that only plays samples, with key 69 as recorded.
sampled :: [Double] -> [Recording] -> Instrument
sampled pans takes = sine {oscillators = [], instrumentSamples = [Sample 69 False (69, 69) (0, 127) 1 pans Nothing takes]}

following :: Instrument -> Instrument
following patch = patch {instrumentSamples = [s {sampleFollowsPitch = True, sampleKeys = (0, 127)} | s <- instrumentSamples patch]}

-- A take that holds one value, so that it can be recognized in a mix.
flat :: Int -> Float -> Recording
flat frames value = Recording 48000 (Vector.replicate frames value)

toneAt :: Int -> Double -> Int -> Recording
toneAt rate hz frames = Recording rate
    (Vector.generate frames (\i -> realToFrac (sin (2 * pi * hz * fromIntegral i / fromIntegral rate))))

-- Noise that has no pattern a wrong read could hide behind.
grit :: Int -> Recording
grit frames = Recording 48000 (Vector.generate frames
    (\i -> fromIntegral ((i * i * 7919 + i * 104729) `mod` 65537) / 32768.5 - 1))

pairs :: [Float] -> [(Float, Float)]
pairs (l : r : rest) = (l, r) : pairs rest
pairs _ = []

-- The stereo frames at the given places.
framesAt :: [Int] -> [Float] -> [(Float, Float)]
framesAt places output = [pairs output !! place | place <- places]

littleEndian :: Bytes.ByteString -> Int
littleEndian = Bytes.foldr (\byte rest -> rest `shiftL` 8 .|. fromIntegral byte) 0

-- The fields of a WAV file's header, in order, and its 24-bit samples.
readWav :: FilePath -> IO ([String], [Int], [Int])
readWav path = do
    file <- Bytes.readFile path
    let text start = Text.unpack (Bytes.take 4 (Bytes.drop start file))
        field (start, size) = littleEndian (Bytes.take size (Bytes.drop start file))
        signed x = if x >= 8388608 then x - 16777216 else x
        body = Bytes.drop 44 file
    pure ( map text [0, 8, 12, 36]
         , map field [(4, 4), (16, 4), (20, 2), (22, 2), (24, 4), (28, 4), (32, 2), (34, 2), (40, 4)]
         , [ signed (littleEndian (Bytes.take 3 (Bytes.drop i body))) | i <- [0, 3 .. Bytes.length body - 1] ] )

rendered :: RenderSettings -> Music -> Effects -> [Int] -> IO Rendering
rendered config music effects blocks = render config music effects blocks >>= either (fail . show) pure

main :: IO ()
main = hspec $ do
    describe "instrument files" InstrumentFiles.spec

    describe "sample files" SampleFiles.spec

    describe "tracks" Tracks.spec
    describe "the title of a track and the text about it" Titles.spec
    describe "the list of the tracks in a folder" TrackLists.spec

    describe "the portfolio" Portfolio.spec
    describe "what the player does" Players.spec
    describe "the player's effects panel" Panels.spec
    describe "the player's screen" Screens.spec
    describe "loading for the player" Loadings.spec
    describe "akous play" Terminals.spec

    describe "drum kits" Kits.spec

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

        it "ends an attack or a decay on the exact frame when it is a whole number of frames" $
            forM_ wholeFrameTimes $ \(rate, time, frames) -> do
                let steady = Instrument [] [] [Sample 69 False (69, 69) (0, 127) 1 [0] Nothing [Recording rate (Vector.replicate 2000 0.5)]] Nothing
                    end = fromIntegral frames
                    sounding envelope = map (/= 0) . left <$>
                        samples settings {sampleRate = rate} [steady envelope 0 1 0 Poly [] []] [on 0 69 127] [end + 5]
                -- With no sustain the note is silent as soon as the stage ends.
                sounding (Envelope time 0 0 0) >>= (`shouldBe` [i > 0 && i < end | i <- [0 .. end + 4]])
                sounding (Envelope 0 time 0 0) >>= (`shouldBe` [i < end | i <- [0 .. end + 4]])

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

        it "ends every stage of the filter's envelope on the exact frame, and follows times that are not whole frames" $ do
            let source = Vector.generate 2000 (\n -> 0.3 + 0.2 * sin (1.3 * fromIntegral n)) :: Vector.Vector Float
                -- The ladder without resonance: four equal low-pass stages.
                ladder gains input = iterate (lowPass 0 gains) input !! 4
                lowPass state (g : gs) (x : xs) = let v = (x - state) * g in (v + state) : lowPass (2 * v + state) gs xs
                lowPass _ _ _ = [] :: [Double]
                held (attack, decay, sustained, _) age
                    | age < attack = age / attack
                    | age < attack + decay = 1 + (sustained - 1) * (age - attack) / decay
                    | otherwise = sustained
                level stages@(_, _, _, release) end age
                    | age < end = held stages age
                    | age - end < release = held stages end * (1 - (age - end) / release)
                    | otherwise = 0 :: Double
                follows rate octaves envelope stages end count = do
                    let patch = Instrument [] [] [Sample 69 False (69, 69) (0, 127) 1 [0] Nothing [Recording rate source]]
                            (Just (LadderFilter 20 0 envelope octaves 0)) (Envelope 0 0 1 1e300) 0 1 0 Poly [] []
                        gain age = let cutoff = min (min 20000 (0.49 * fromIntegral rate)) (20 * 2 ** (octaves * level stages (fromIntegral end) age))
                                       g = tan (pi * cutoff / fromIntegral rate)
                                   in g / (1 + g)
                        expected = ladder (map (gain . fromIntegral) [0 .. count - 1]) (map realToFrac (Vector.toList source))
                    output <- left <$> samples settings {sampleRate = rate} [patch] [on 0 69 127, off end 69] [count]
                    length output `shouldBe` length expected
                    [(i, x, y) | (i, x, y) <- zip3 [0 :: Int ..] (map realToFrac output) expected, abs (x - y) > 1e-5 * abs y]
                        `shouldBe` []
            -- With this many octaves the filter is wide open until the envelope is exactly zero.
            forM_ [(rate, time, frames) | (rate, time, frames) <- wholeFrameTimes, rate > 40] $ \(rate, time, frames) -> do
                let (whole, count) = (fromIntegral frames, fromIntegral frames + 8)
                follows rate 1e300 (Envelope time 0 0 0) (whole, 0, 0, 0) 1900 count
                follows rate 1e300 (Envelope 0 time 0 0) (0, whole, 0, 0) 1900 count
                follows rate 1e300 (Envelope 0 0 1 time) (0, 0, 1, whole) 3 count
            -- Released during the attack, the decay and the sustain.
            forM_ [3, 10, 40] $ \end ->
                follows 44100 8 (Envelope 0.1 0.3 0.5 0.2) (4.41, 13.23, 0.5, 8.82) end 60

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

    describe "formants" Formants.spec

    describe "mono instruments" Mono.spec
    describe "controls" Controls.spec

    describe "channels with a place and a choke" Chokes.spec

    describe "a performance" Places.spec
    describe "the engine" Engines.spec
    describe "playing live" Live.spec
    describe "effects that play live" LiveEffects.spec

    describe "samples with ranges" Ranges.spec

    describe "samples with loops" Loops.spec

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
                            [Noise Pink 0.08, Noise White 0.09] []
                            (Just (LadderFilter 240 0.35 (Envelope 3 50 0.7 20) 3 1))
                            (Envelope 5 30 0.8 15) 0.3 0.5 (-0.1) Poly [] []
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

    scoreTests

    describe "scores and controller changes" $ do
        it "renders a score read from a file as the same events written in Haskell" $ do
            let file = midi 480
                    [ track [at 0 (tempo 200000), at 960 (tempo 100000), endAt 0]
                    , track [at 0 [0x90, 45, 127], at 24 [52, 100], at 0 [0xb0, 74, 9], at 960 [45, 0], at 0 [0x80, 52, 0], endAt 0]
                    , track [at 48 [0x91, 57, 80], at 100 [0x92, 33, 127], at 900 [0x81, 57, 64], endAt 9] ]
                -- A tick is 20 frames, and from tick 960 on it is 10.
                events =
                    [ on 0 45 127, on 480 52 100, Event 480 1 (ControlChange 74 9), Event 960 2 (NoteOn 57 80)
                    , Event 2960 3 (NoteOn 33 127), Event 19440 1 (ControlChange 45 0), off 19440 52
                    , Event 20080 2 (NoteOff 57) ]
            (read', end) <- eventsOf 48000 file
            (read', end) `shouldBe` (events, 20170)
            expected <- perform settings wall {musicEvents = events} strikes [fromIntegral end]
            actual <- perform settings wall {musicEvents = read'} strikes [fromIntegral end]
            sameResult actual expected
            peak (heard actual) `shouldSatisfy` (> 0.1)

        it "alters no sample of the music with controller changes anywhere in it" $ do
            let layered = (sampled [-1, 1] [grit 300, grit 900, flat 500 0.4, flat 700 (-0.3)])
                    {noises = [Noise White 0.2, Noise Pink 0.3], amplitudeEnvelope = Envelope 1 5 0.6 8}
                music = (plain [layered, hiss] notes) {musicBus = defaultMusicBus}
                notes = concat
                    [ [ Event (400 * n) (1 + fromIntegral (n `mod` 3) `div` 2) (NoteOn 69 (90 + fromIntegral n))
                      , Event (400 * n + 250) (1 + fromIntegral (n `mod` 3) `div` 2) (NoteOff 69) ] | n <- [0 .. 11] ]
                changes frame = [Event frame channel (ControlChange controller value)
                    | (channel, controller, value) <- [(1, 0, 127), (2, 7, 0), (1, 64, 127), (2, 123, 0), (1, 69, 90)]]
                -- With one voice, a note takes that of the one still fading.
                run events = perform settings {voiceCount = 1} music {musicEvents = events} noEffects [2500, 2500]
            expected <- run notes
            length (nub (heard expected)) `shouldSatisfy` (> 1000)
            forM_ [0 .. length notes] $ \place -> do
                let (earlier, later) = splitAt place notes
                    frame = if null later then 4999 else minimum (map eventFrame later)
                run (earlier ++ changes frame ++ later) >>= (`sameResult` expected)
            run (concat [changes (eventFrame note) ++ [note] ++ changes (eventFrame note + 1) | note <- notes]) >>= (`sameResult` expected)
            quiet <- perform settings (plain [hiss, hiss] (changes 0)) noEffects [10]
            quiet `shouldBe` Result (replicate 20 0) False 0

        it "numbers a note by its place among note-ons and note-offs" $
            forM_ [0, 12345, maxBound] $ \seed -> do
                let patch = hiss {noises = [Noise White 1]}
                    -- Interleaved, overlapping, and with a note-off that ends nothing.
                    score = [on 0 60 127, off 100 60, off 100 61, on 100 62 127, on 200 63 0, off 300 62, off 300 63, on 300 64 127]
                output <- left <$> samples settings {noiseSeed = seed} [patch] score [400]
                let expected = concat [take 100 (whiteNoise seed 1), take 200 (whiteNoise seed 4), take 100 (whiteNoise seed 8)]
                near output expected

    describe "samples" $ do
        it "plays a take exactly as recorded on its own key and at its own rate" $
            forM_ [48000, 44100] $ \rate -> do
                let take' = (grit 500) {recordingRate = rate}
                forM_ [sampled [0] [take'], following (sampled [0] [take'])] $ \patch -> do
                    output <- samples settings {sampleRate = rate} [patch] [on 3 69 127] [600]
                    left output `same` (replicate 3 0 ++ Vector.toList (recordingAudio take') ++ replicate 97 0)
                    map snd (pairs output) `same` left output

        it "plays a recording made at another rate at its own pitch and length" $
            forM_ [(from, to) | from <- [8000, 22050, 44100, 96000, 192000], to <- [44100, 48000], from /= to] $ \(from, to) -> do
                let config = settings {sampleRate = to, voiceCount = 1}
                    frames = from `div` 10
                    patch = sampled [0] [toneAt from 1000 frames]
                    len = to `div` 10
                output <- left <$> samples config [patch] [on 0 69 127] [len + 50]
                -- Within a few frames of either end the take begins or stops.
                let inner = drop 150 . take (len - 150)
                    worst = maximum (zipWith (\a b -> abs (a - b)) (inner output)
                        (inner (Vector.toList (recordingAudio (toneAt to 1000 len)))))
                worst `shouldSatisfy` (< 0.002)
                peak (drop (len - 40) (take len output)) `shouldSatisfy` (> 0.5)
                drop len output `shouldSatisfy` all (== 0)

        it "transposes a take that follows pitch, and plays it faster or slower to match" $
            forM_ [(from, key) | from <- [48000, 44100], key <- [0, 45, 62, 68, 70, 81, 88, 100, 127]] $ \(from, key) -> do
                let factor = 2 ** ((fromIntegral key - 69) / 12) :: Double
                    -- Enough frames for the highest key, and few at the lowest.
                    frames = if key > 90 then 40000 else 6000
                    hz = 300 / factor * min 1 (factor * 4)
                    patch = following (sampled [0] [toneAt from hz frames])
                    len = fromIntegral frames * 48000 / fromIntegral from / factor :: Double
                    shown = min 3000 (ceiling len)
                    expected = Vector.toList (recordingAudio (toneAt 48000 (hz * factor) shown))
                    -- The take's edges are smoothed over 16 of its own frames.
                    edge = 40 + ceiling (16 / min 1 factor)
                    inner = drop edge . take (shown - edge)
                output <- left <$> samples settings [patch] [on 0 key 127] [shown + 20]
                maximum (zipWith (\a b -> abs (a - b)) (inner output) (inner expected)) `shouldSatisfy` (< 0.003)
                if ceiling len <= (3000 :: Int)
                    then drop shown output `shouldSatisfy` all (== 0)
                    else peak (drop shown output) `shouldSatisfy` (> 0)

        it "leaves other keys silent unless it follows pitch" $ do
            let patch = sampled [0] [flat 100 0.5]
            forM_ [68, 70, 81] $ \key -> do
                samples settings [patch] [on 0 key 127] [50] >>= (`shouldSatisfy` all (== 0))
                samples settings [following patch] [on 0 key 127] [50] >>= (`shouldSatisfy` all (> 0.4)) . take 60 . drop 40

        it "gives each sample of an instrument its own key, level and lanes" $ do
            let patch = (sampled [0] [flat 100 0.5]) {instrumentSamples =
                    [ Sample 40 False (40, 40) (0, 127) 1 [-1] Nothing [flat 100 0.5], Sample 41 False (41, 41) (0, 127) 0.5 [1] Nothing [flat 100 0.25]
                    , Sample 41 False (41, 41) (0, 127) 1 [-0.5] Nothing [flat 100 0.125] ]}
            low <- samples settings [patch] [on 0 40 127] [10]
            high <- samples settings [patch] [on 0 41 127] [10]
            framesAt [0, 9] low `shouldBe` replicate 2 (0.5, 0)
            framesAt [0, 9] high `shouldBe` replicate 2 (0.125, 0.1875)

        it "removes what would fold back when a take is played faster, and keeps the rest" $ do
            let level from hz key = do
                    let patch = following (sampled [0] [toneAt from hz (from `div` 2)])
                    output <- left <$> samples settings [patch] [on 0 key 127] [3000]
                    pure (decibels (peak (take 2000 (drop 500 output)) + 1e-12))
            -- Heard at 26 to 60 kHz, above half of 48 kHz.
            forM_ [(96000, 26000, 69), (96000, 40000, 69), (192000, 60000, 69), (48000, 20000, 81), (48000, 14000, 81)
                  , (48000, 9000, 93), (44100, 10000, 88)] $ \(from, hz, key) ->
                level from hz key >>= (`shouldSatisfy` (< -55))
            -- Heard at up to 0.77 of that, whatever the speed.
            forM_ [(96000, 18000, 69), (44100, 15000, 69), (192000, 18000, 69), (48000, 9000, 81), (48000, 12000, 74)
                  , (48000, 3000, 100)] $ \(from, hz, key) ->
                level from hz key >>= (`shouldSatisfy` (\x -> abs x < 0.35))

        it "plays every lane at once, each at its own pan position" $ do
            let values = [0.5, 0.25, 0.125, 0.0625, 0.03125, 0.015625]
                pans = [-1, -0.6, -0.2, 0.2, 0.6, 1]
                balance pan = (realToFrac (1 - max 0 pan), realToFrac (1 + min 0 pan)) :: (Float, Float)
            forM_ [6, 3, 1] $ \count -> do
                let chosen = take count pans
                    patch = sampled chosen (map (flat 100) values)
                    expected side = sum (zipWith (*) (map (side . balance) chosen) values)
                output <- samples settings [patch] [on 0 69 127] [100]
                near output (concat (replicate 100 [expected fst, expected snd]))

        it "moves takes to other lanes on each repeated note, and never repeats one within a note" $
            forM_ [(lanes, takes) | lanes <- [1, 2, 3, 6], takes <- [1 .. 8]] $ \(lanes, takes) -> do
                -- Hear one lane at a time by placing only that one on the left.
                heardTakes <- forM [0 .. lanes - 1] $ \lane -> do
                    let pans = [if i == lane then -1 else 1 | i <- [0 .. lanes - 1]]
                        patch = sampled pans [flat 10 (fromIntegral n / 16) | n <- [1 .. takes]]
                        notes = 2 * takes
                    output <- left <$> samples settings [patch] [on (20 * fromIntegral n) 69 127 | n <- [0 .. notes - 1]] [20 * notes]
                    pure [round (16 * (output !! (20 * n))) | n <- [0 .. notes - 1]] :: IO [Int]
                forM_ heardTakes $ \lane -> do
                    -- A lane goes through every take before it repeats one.
                    forM_ (take (takes + 1) (tails lane)) $ \later ->
                        sort (take takes later) `shouldBe` [1 .. takes]
                let notes = [map (!! n) heardTakes | n <- [0 .. 2 * takes - 1]]
                forM_ notes $ \note -> length (nub note) `shouldBe` min lanes takes

        it "alternates the takes of a key whatever is played between" $ do
            let patch = following (sampled [0] [flat 1000 0.25, flat 1000 0.5])
                keys = [69, 57, 69, 57, 57, 69, 69]
            output <- left <$> samples settings {voiceCount = 1} [patch]
                [on (100 * n) key 127 | (n, key) <- zip [0 ..] keys] [700]
            map (\n -> round (4 * (output !! (100 * n + 50)))) [0 .. 6 :: Int] `shouldBe` [1, 1, 2, 2, 1, 1, 2 :: Int]

        it "lets each lane run out by itself, and gives the voice back after the last" $ do
            let patch = sampled [-1, 1, 1] [flat 100 0.5, flat 250 0.25, flat 200 0.125]
                config = settings {voiceCount = 2}
                held = [on 0 69 127, Event 10 2 (NoteOn 69 127)]
                late frame = Event frame 1 (NoteOn 72 127)
            -- The oldest note is a held tone. It is only taken if no voice is free.
            tone <- samples config [sine] [on 0 69 127] [400]
            layered <- samples config [sine, patch] held [400]
            let lanes = zipWith (-) layered tone
            framesAt [109, 110, 209, 210, 259, 260] lanes `shouldSatisfy` \actual -> and
                [ abs (a - c) < 1e-6 && abs (b - d) < 1e-6
                | ((a, b), (c, d)) <- zip actual
                    [(0.5, 0.375), (0, 0.375), (0, 0.375), (0, 0.25), (0, 0.25), (0, 0)] ]
            both <- samples config [sine] [on 0 69 127, late 260] [400]
            freed <- samples config [sine, patch] (held ++ [late 260]) [400]
            near (drop 520 freed) (drop 520 both)
            alone <- samples config [sine] [late 259] [400]
            stolen <- samples config [sine, patch] (held ++ [late 259]) [400]
            near (drop 520 stolen) (drop 520 alone)

        it "ends a take made at another rate on the exact frame" $
            forM_ [(44100, 441, 480), (96000, 1000, 500), (32000, 1001, 1502), (48000, 480, 480)] $ \(rate, frames, len) -> do
                let patch = sampled [0] [Recording rate (Vector.replicate frames 0.5)]
                    strike frame = Strike frame 1 69 127 1 0 1000
                    run second = skipped <$> perform settings {effectVoiceCount = 1} silence
                        (striking [patch] [strike 5, strike second] 1) [2000]
                run (4 + len) >>= (`shouldBe` 1)
                run (5 + len) >>= (`shouldBe` 0)

        it "ends a take at the first whole frame after its end at other transpositions" $
            forM_ [(69 + 7, 1000 / 2 ** (7 / 12)), (69 - 5, 1000 * 2 ** (5 / 12)), (69 + 25, 1000 / 2 ** (25 / 12))] $ \(key, len) -> do
                let patch = following (sampled [0] [flat 1000 0.5])
                    strike frame = Strike frame 1 key 127 1 0 1000
                    run second = skipped <$> perform settings {effectVoiceCount = 1} silence
                        (striking [patch] [strike 0, strike second] 1) [2000]
                    end = ceiling (len :: Double)
                run (end - 1) >>= (`shouldBe` 1)
                run end >>= (`shouldBe` 0)

        it "ends a take on the exact frame at every octave, even where rounding in a double would miss it" $
            -- Among these are a fraction of a frame as small as a four-billionth.
            forM_ [ (4294967295, 4294967295, 2100001, 0), (4294967294, 4294967295, 2100001, 0), (4294967291, 4290559666, 4200812, 0)
                  , (4294967291, 4290559666, 4200812, 1), (4294967291, 4290559666, 4200812, -1)
                  , (44100, 48000, 1001, -3), (44100, 48000, 1001, 2), (96000, 44100, 77777, 4) ] $
                \(from, to, frames, octaves) -> do
                    let patch = following (sampled [0] [Recording from (Vector.replicate frames 0.5)])
                        strike frame = Strike frame 1 (69 + 12 * octaves) 127 1 0 1000
                        over = toInteger from * 2 ^ max 0 octaves
                        len = fromInteger ((toInteger frames * toInteger to * 2 ^ max 0 (negate octaves) + over - 1) `div` over)
                        run second = skippedEffects <$> rendered settings {sampleRate = to, effectVoiceCount = 1} silence
                            (striking [patch] [strike 0, strike second] 1) [fromIntegral len + 1]
                    run (len - 1) >>= (`shouldBe` 1)
                    run len >>= (`shouldBe` 0)

        it "layers with oscillators or noise, which sustain after the take ends" $
            forM_ [sine, hiss, sine {noises = [Noise Pink 0.2]}] $ \synthesized -> do
                let take' = grit 300
                    patch = synthesized {instrumentSamples = instrumentSamples (sampled [0.5] [take'])}
                    events = [on 0 69 127, off 800 69]
                    config = settings {voiceCount = 1}
                both <- samples config [patch] events [1000]
                bare <- samples config [synthesized] events [1000]
                recorded <- samples config [sampled [0.5] [take']] events [1000]
                near both (zipWith (+) bare recorded)
                drop 600 both `same` drop 600 bare
                peak (drop 1500 (take 1600 both)) `shouldSatisfy` (> 0.1)

        it "shapes samples with velocity, envelope, filter, drive, level and pan like any source" $ do
            let config = settings {sampleRate = 44100}
                -- A recording of the tone that the oscillator makes.
                recorded = Recording 44100 (Vector.generate 2000 (\i -> realToFrac (sin (2 * pi * 440 * fromIntegral i / 44100 :: Double))))
                shaped patch = patch
                    { amplitudeEnvelope = Envelope 3.3 5.1 0.6 7.7, instrumentDrive = 0.4, instrumentLevel = 0.7, instrumentPan = 0.3
                    , ladderFilter = Just (LadderFilter 900 0.4 (Envelope 2 5 0.3 4) 2 1) }
                events = [on 7 69 90, off 1000 69]
            expected <- samples config [shaped sine] events [1600]
            actual <- samples config [shaped (sampled [0] [recorded])] events [1600]
            near actual expected
            peak expected `shouldSatisfy` (> 0.05)

        it "steals the quietest releasing note, by what can be heard of it at that moment" $ do
            let releasing patch = patch {amplitudeEnvelope = (amplitudeEnvelope patch) {releaseMs = 100000}}
                tone level = releasing sine {oscillators = [Oscillator Sine 8 0 level 0]}
                oscillating parts = sine {oscillators = [Oscillator Sine feet 0 level pan | (feet, level, pan) <- parts]}
                levelled level patch = patch {instrumentSamples = [s {sampleLevel = level} | s <- instrumentSamples patch]}
                recording rate parts = Recording rate (Vector.concat [Vector.replicate n x | (n, x) <- parts])
                constant value = recording 8000 [(2000, value)]
                long = constant 0.2
                short = recording 8000 [(50, 0.2)]
                -- Loud for a quarter of a second and then quiet, or the reverse.
                falling rate = recording rate [(rate `div` 4, -0.8), (rate `div` 4, 0.1)]
                rising rate = recording rate [(rate `div` 4, 0.1), (rate `div` 4, -0.8)]
                -- Content at half its own rate, which vanishes when played any faster.
                buzzing rate = Recording rate (Vector.generate rate (\n -> if even n then 0.8 else -0.8))
                filtered patch = patch {ladderFilter = Just (LadderFilter 50 0 (Envelope 0 0 1 0) 0 0)}
                -- The instrument, its key, the frame of the new note and its
                -- loudness then. A note is young until frame 200.
                steadyCases =
                    [ (sampled [0, 0, 0] [long], 69, 0.6), (levelled 0.5 (sampled [0] [long]), 69, 0.1)
                    , (sampled [0] [constant 0], 69, 0), (sampled [-1] [constant (-0.4)], 69, 0.4), (sampled [1] [constant (-0.4)], 69, 0.4)
                    -- Pan, and the louder side of what is spread out.
                    , (sampled [-1, 1, 1] [long], 69, 0.4), (sampled [-1, -1, 1] [long], 69, 0.4)
                    , ((sampled [-1] [long]) {instrumentPan = 1}, 69, 0), ((sampled [1] [long]) {instrumentPan = -0.5}, 69, 0.1)
                    , (oscillating [(8, 0.5, -1), (8, 0.3, 1)], 69, 0.5), (oscillating [(8, 0.3, -1), (8, 0.5, 1)], 69, 0.5)
                    , ((oscillating [(8, 0.5, 1)]) {instrumentPan = -1}, 69, 0)
                    -- An oscillator above half the sample rate is silent.
                    , (oscillating [(8, 0.1, 0), (1, 0.6, 0)], 81, 0.1)
                    , (hiss {instrumentPan = -1}, 69, 0.3), (hiss {instrumentPan = 1}, 69, 0.3)
                    , ((sampled [0] [constant 0.4]) {instrumentLevel = 0.5}, 69, 0.2)
                    , ((sampled [0] [constant 0.4]) {amplitudeEnvelope = Envelope 0 0 0.25 0}, 69, 0.1)
                    , ((oscillating [(8, 0.3, 0)]) {instrumentSamples = instrumentSamples (sampled [0] [constant 0.0001, short])}, 69, 0.3) ]
                laterCases =
                    -- Two lanes of three end within the first 25 ms.
                    [ (sampled [0, 0, 0] [long, short, short], 69, 199, 0.6), (sampled [0, 0, 0] [long, short, short], 69, 400, 0.2)
                    , (sampled [0] [falling 8000], 69, 1000, 0.8), (sampled [0] [falling 8000], 69, 3000, 0.1)
                    , (sampled [0] [rising 8000], 69, 1000, 0.1), (sampled [0] [rising 8000], 69, 3000, 0.8)
                    , (sampled [0] [falling 16000], 69, 1000, 0.8), (sampled [0] [falling 16000], 69, 3000, 0.1)
                    , (following (sampled [0] [falling 8000]), 81, 500, 0.8), (following (sampled [0] [falling 8000]), 81, 1500, 0.1)
                    , (following (sampled [0] [falling 8000]), 57, 2000, 0.8), (following (sampled [0] [falling 8000]), 57, 6000, 0.1)
                    -- What resampling or the filter has removed is not heard.
                    , (sampled [0] [buzzing 8000], 69, 1000, 0.8), (sampled [0] [buzzing 16000], 69, 1000, 0)
                    , (sampled [0] [buzzing 12000], 69, 1000, 0), (sampled [0] [buzzing 10000], 69, 1000, 0)
                    , (following (sampled [0] [buzzing 8000]), 74, 1000, 0)
                    , (filtered (oscillating [(4, 1, 0)]), 81, 1000, 0), (filtered (sampled [0] [long]), 69, 1000, 0.2)
                    -- A tone of 25 Hz is as loud at its zero crossing.
                    , (oscillating [(140.8, 0.8, 0)], 69, 640, 0.8)
                    -- A rise is noticed at once, and a drop within 30 ms.
                    , (sampled [0] [rising 8000], 69, 2001, 0.8), (sampled [0] [falling 8000], 69, 2240, 0.1)
                    -- A note only just struck counts for what it will reach.
                    , (oscillating [(8, 0.5, 0)], 69, 2, 0.5), (sampled [0] [long], 69, 2, 0.2) ]
                driven x pan = (sampled [0] [constant (realToFrac x)]) {instrumentDrive = 1, instrumentPan = pan}
                cases = [ (patch, key, frame, (* level)) | (patch, key, level) <- steadyCases, frame <- [199, 400] ]
                    ++ [ (patch, key, frame, (* level)) | (patch, key, frame, level) <- laterCases ]
                    -- Drive raises a quiet note by more than a loud one.
                    ++ [ (driven x pan, 69, frame, \velocity -> tanh (10 * x * velocity)) | (x, pan) <- [(0.02, -1), (0.1, 1)], frame <- [199, 400] ]
            forM_ [(c, velocity) | c <- cases, velocity <- [127, 64]] $ \((patch, key, frame, level), velocity) -> do
                let loudness = level (fromIntegral velocity / 127)
                -- A tone a little quieter or louder than the note competes with it.
                forM_ ([(0.8 * loudness, False) | loudness > 0] ++ [(max 0.001 (1.25 * loudness), True)]) $ \(gain, takesNote) -> do
                    let note = releasing patch
                        events = [ on 0 key velocity, Event 0 2 (NoteOn 81 127), off 1 key, Event 1 2 (NoteOff 81)
                                 , Event frame 3 (NoteOn 76 127) ]
                        quieted = if takesNote then [note {instrumentLevel = 0}, tone gain] else [note, tone 0]
                        run voices patches = drop (2 * fromIntegral frame) <$>
                            samples settings {sampleRate = 8000, voiceCount = voices} (patches ++ [releasing sine]) events [fromIntegral frame + 200]
                    actual <- run 2 [note, tone gain]
                    run 3 quieted >>= near actual

        it "judges a note in its first 25 ms by the highest level it plays in them" $ do
            let releasing patch = patch {amplitudeEnvelope = Envelope 0 0 1 100000}
                filtered cutoff opening patch = releasing patch
                    {ladderFilter = Just (LadderFilter cutoff 0 (Envelope (if opening > 0 then 20 else 0) 0 1 5) opening 0)}
                wave rate hz gain = Recording rate (Vector.generate rate
                    (\n -> gain * realToFrac (sin (2 * pi * hz * fromIntegral n / fromIntegral rate :: Double))))
                -- Short enough that the earlier note is over.
                brief gain = Recording 8000 (Vector.take 500 (recordingAudio (wave 8000 700 gain)))
                buzzing = Recording 12000 (Vector.generate 12000 (\n -> if even n then 0.8 else -0.8))
                tone feet gain = sine {oscillators = [Oscillator Sine feet 0 gain 0]}
                steps = Recording 8000 (Vector.generate 4000 (\n -> if n < 110 then 0.03 else 0.9))
                -- An instrument, and how many earlier notes have moved its takes on.
                cases =
                    [ (releasing (tone 8 0.2), 0), (releasing (tone 8 0.05), 0), (releasing (tone 8 0.6), 0)
                    -- Content far from the pitch of its key, and a filter far below it.
                    , (filtered 100 0 (sampled [0] [wave 8000 2000 0.8]), 0), (filtered 440 0 (sampled [0] [wave 8000 3500 0.9]), 0)
                    -- Low tones, one with as low a filter, reach their level late.
                    , (releasing (tone 140.8 0.4), 0), (filtered 50 0 (tone 140.8 0.9), 0)
                    -- A filter that opens until the note is released.
                    , (filtered 60 5 (tone 8 0.9), 0), (filtered 60 5 (sampled [0] [wave 8000 1000 0.9]), 0)
                    , (filtered 200 0 hiss, 0), (releasing (sampled [0] [buzzing]), 0)
                    , ((filtered 300 0 (tone 8 0.7)) {instrumentDrive = 0.8}, 0)
                    -- A release that ends before the loud part, and takes in turn.
                    , ((sampled [0] [steps]) {amplitudeEnvelope = Envelope 0 0 1 8}, 0)
                    , (releasing (sampled [0] [brief 0.02, brief 0.7]), 1), (releasing (sampled [0] [brief 0.7, brief 0.02]), 1) ]
                config = settings {sampleRate = 8000, voiceCount = 2}
                earlier channel turns = concat [[Event (10 * n) channel (NoteOn 69 127), Event (10 * n + 5) channel (NoteOff 69)] | n <- take turns [0 ..]]
                start = 1000
                strike channel release = [Event start channel (NoteOn 69 127), Event (start + release) channel (NoteOff 69)]
                -- Its own first 25 ms, with nothing else playing.
                fade release frame (patch, _) =
                    1 - realToFrac (fromIntegral (frame - release) / (8 * releaseMs (amplitudeEnvelope patch)))
                level release (patch, turns) = peak . drop (2 * fromIntegral start) <$>
                    samples config [patch] (earlier 1 turns <> strike 1 release) [fromIntegral start + 200]
            forM_ [(40, 41), (40, 60), (20, 60)] $ \(release, frame) -> do
                levels <- mapM (level release) cases
                let ranked = zip cases (zipWith (*) levels (map (fade release frame) cases))
                    pairs' = [(a, b) | (a, x) <- ranked, (b, y) <- ranked, x * 1.25 < y]
                length pairs' `shouldSatisfy` (> 60)
                forM_ pairs' $ \(quieter, louder) -> forM_ [False, True] $ \swapped -> do
                    let sides = if swapped then [louder, quieter] else [quieter, louder]
                        silent (patch, turns) = (patch {instrumentLevel = 0}, turns)
                        run voices patches = drop (2 * fromIntegral (start + frame)) <$> samples config {voiceCount = voices}
                            (map fst patches <> [sine {instrumentLevel = 0}])
                            (sortOn eventFrame (concat [earlier c n <> strike c release | (c, (_, n)) <- zip [1 ..] patches]
                                <> [Event (start + frame) 3 (NoteOn 60 127)]))
                            [fromIntegral (start + frame) + 100]
                    actual <- run 2 sides
                    run 3 (if swapped then [louder, silent quieter] else [silent quieter, louder]) >>= near actual

        it "judges a young noise by the noise it plays itself" $ do
            let side pan = hiss { instrumentPan = pan, amplitudeEnvelope = Envelope 0 0 1 100000
                                , ladderFilter = Just (LadderFilter 60 0 (Envelope 0 0 1 0) 0 0) }
                events = [ on 0 69 127, Event 0 2 (NoteOn 69 127), off 40 69, Event 40 2 (NoteOff 69), Event 60 3 (NoteOn 60 127) ]
                run seed voices = pairs <$> samples settings {sampleRate = 8000, voiceCount = voices, noiseSeed = seed}
                    [side (-1), side 1, sine {instrumentLevel = 0}] events [300]
            outcomes <- forM [1 .. 40] $ \seed -> do
                (lefts, rights) <- unzip . take 200 <$> run seed 3
                (leftAfter, rightAfter) <- unzip . drop 60 <$> run seed 2
                pure [ (peak lefts < peak rights, peak leftAfter == 0, peak rightAfter == 0)
                     | max (peak lefts) (peak rights) > 1.1 * min (peak lefts) (peak rights) ]
            let clear = concat outcomes
            length clear `shouldSatisfy` (> 20)
            forM_ clear $ \(leftQuieter, leftStolen, rightStolen) -> (leftStolen, rightStolen) `shouldBe` (leftQuieter, not leftQuieter)

        it "steals a filtered note rather than a louder one when both are younger than 25 ms" $
            forM_ [48, 240, 960] $ \frame -> do
                let sampled' pan level hz = (sampled [pan] [Recording 48000 (Vector.generate 48000
                        (\n -> level * realToFrac (sin (2 * pi * hz * fromIntegral n / 48000 :: Double))))])
                            {amplitudeEnvelope = Envelope 0 0 1 1000}
                    dull = (sampled' (-1) 0.8 2000) {ladderFilter = Just (LadderFilter 100 0 (Envelope 0 0 1 0) 0 0)}
                    events = [ on 0 69 127, Event 0 2 (NoteOn 69 127), off 24 69, Event 24 2 (NoteOff 69)
                             , Event frame 3 (NoteOn 60 127) ]
                output <- samples settings {sampleRate = 48000, voiceCount = 2} [dull, sampled' 1 0.2 2000, sine {instrumentLevel = 0}]
                    events [fromIntegral frame + 200]
                let (lefts, rights) = unzip (drop (fromIntegral frame) (pairs output))
                (peak lefts > 0, peak rights > 0) `shouldBe` (False, True)

        it "judges a releasing note by its envelope as it is now, not as it was" $
            forM_ [(0.15, True), (0.25, False)] $ \(gain, takesTone) -> do
                -- Three quarters of the way down a release of 10 ms, 0.8 has become 0.2.
                let note = (sampled [-1] [Recording 8000 (Vector.replicate 4000 0.8)]) {amplitudeEnvelope = Envelope 0 0 1 10}
                    tone = sine { oscillators = [Oscillator Sine 8 0 gain 1], amplitudeEnvelope = Envelope 0 0 1 100000 }
                    events = [ on 0 69 127, Event 0 2 (NoteOn 69 127), off 1000 69, Event 1000 2 (NoteOff 69)
                             , Event 1060 3 (NoteOn 60 127) ]
                output <- samples settings {sampleRate = 8000, voiceCount = 2} [note, tone, sine {instrumentLevel = 0}] events [1100]
                let (lefts, rights) = unzip (drop 1060 (pairs output))
                (peak lefts > 0, peak rights > 0) `shouldBe` (takesTone, not takesTone)

        it "steals the older of two notes that are equally loud" $
            forM_ [(swapped, later) | swapped <- [False, True], later <- [False, True]] $ \(swapped, later) -> do
                -- A first note, soon over, can give the older of the two the later voice.
                let config = settings {sampleRate = 8000, voiceCount = 2}
                    side pan = (sampled [pan] [Recording 8000 (Vector.replicate 4000 0.5)]) {amplitudeEnvelope = Envelope 0 0 1 1000}
                    (older, younger) = if swapped then (3, 2) else (2, 3)
                    first = if later then id else drop 1
                    events = first [ on 0 69 127, Event 0 older (NoteOn 69 127), off 1 69, Event 2 younger (NoteOn 69 127)
                                   , Event 10 older (NoteOff 69), Event 10 younger (NoteOff 69), Event 600 1 (NoteOn 60 127) ]
                output <- samples config [sine {instrumentLevel = 0}, side (-1), side 1] events [700]
                let (lefts, rights) = unzip (drop 600 (pairs output))
                (peak lefts > 0, peak rights > 0) `shouldBe` (swapped, not swapped)

        it "steals the same notes at every block size and wherever the music starts" $ do
            let releasing patch = patch {amplitudeEnvelope = Envelope 0 0 1 400}
                fading pan = releasing (sampled [pan] [Recording 8000 (Vector.generate 4000 (\i -> 0.9 * exp (-(fromIntegral i / 500))))])
                low = releasing sine {oscillators = [Oscillator Sine 140.8 0 0.3 0.5]}
                patches = [fading (-1), low, fading 1]
                config = settings {sampleRate = 8000, voiceCount = 3}
                score = concat [ [Event t c (NoteOn 69 127), Event (t + 90) c (NoteOff 69)]
                               | (n, c) <- zip [0 ..] (take 24 (cycle [1, 2, 3, 2, 1, 1, 3])), let t = 131 * n ]
                shifted by = [event {eventFrame = eventFrame event + by} | event <- score']
                score' = sortOn eventFrame score
            whole <- samples config patches (shifted 0) [3500]
            unlimited <- samples config {voiceCount = 30} patches (shifted 0) [3500]
            whole `shouldNotBe` unlimited
            forM_ (partitions 3500) $ \blocks -> samples config patches (shifted 0) blocks >>= (`same` whole)
            forM_ [1, 17, 40, 333] $ \by -> do
                later <- samples config patches (shifted by) [3500 + fromIntegral by]
                drop (2 * fromIntegral by) later `same` whole
            -- A drop at the end of a span of its own is noticed five spans later.
            let half = Vector.replicate 2000
                falling = releasing (sampled [-1] [Recording 8000 (half 0.8 <> half 0.1)])
                tone = releasing sine {oscillators = [Oscillator Sine 8 0 0.3 1]}
            forM_ [(by, wait) | by <- [0, 1, 17, 39], wait <- [2200, 2201]] $ \(by, wait) -> do
                output <- samples config {voiceCount = 2} [falling, tone, sine {instrumentLevel = 0}]
                    [ on by 69 127, Event by 2 (NoteOn 69 127), off (by + 1) 69, Event (by + 1) 2 (NoteOff 69)
                    , Event (by + wait) 3 (NoteOn 60 127) ] [fromIntegral (by + wait) + 50]
                let (lefts, rights) = unzip (drop (fromIntegral (by + wait)) (pairs output))
                (peak lefts > 0, peak rights > 0) `shouldBe` (wait == 2200, wait == 2201)

        it "steals the oldest held sampled note when none is releasing" $ do
            let config = settings {voiceCount = 2}
                patch = following (sampled [0] [flat 4000 0.25, flat 4000 0.5])
            output <- left <$> samples config [patch] [on 0 69 127, on 10 57 127, on 20 45 127] [100]
            -- Key 69 goes. Every key begins with its first take.
            map (output !!) [5, 80] `shouldSatisfy` \actual -> and (zipWith (\a b -> abs (a - b) < 0.01) actual [0.25, 0.5])

        it "takes no voice for a note that has no source" $ do
            let config = settings {voiceCount = 1}
                patch = sampled [0] [flat 1000 0.5]
            alone <- samples config [patch] [on 0 69 127] [500]
            samples config [patch] [on 0 69 127, on 100 70 127, off 150 70] [500] >>= (`same` alone)

        it "skips a sampled effect when the pool is full, without disturbing what plays" $ do
            let config = settings {effectVoiceCount = 2}
                patch = (sampled [-0.5, 0.5] [grit 3000, flat 2000 0.2, flat 1500 0.1]) {instrumentLevel = 0.2}
                strike frame = Strike frame 1 69 127 1 0 1000
                run music triggers = perform config music (striking [patch] triggers 1) [4000]
            playing <- run silence [strike 0, strike 100]
            crowded <- run silence [strike 0, strike 100, strike 100, strike 500, strike 1000]
            crowded `sameResult` playing {skipped = 3}
            -- A skipped effect does not use up a take.
            next <- run silence [strike 0, strike 100, strike 500, strike 3200]
            expected <- run silence [strike 0, strike 100, strike 3200]
            next `sameResult` expected {skipped = 1}
            music <- perform config wall noEffects [4000]
            both <- run wall [strike 0, strike 100, strike 500]
            near (zipWith (-) (heard both) (heard playing)) (heard music)

        it "releases a sampled effect at its hold time" $ do
            let patch = (sampled [0] [flat 3000 0.5]) {amplitudeEnvelope = Envelope 0 0 1 10}
            output <- left . heard <$> perform settings silence (striking [patch] [Strike 0 1 69 127 1 0 10] 1) [1200]
            near (map (output !!) [479, 480, 720, 959, 960]) [0.5, 0.5, 0.25, 0.5 / 480, 0]

        it "is bit-identical at all block sizes, in music and effects, and from one render to the next" $ do
            let lanes = [-1, -0.6, -0.2, 0.2, 0.6, 1]
                takes = [(grit (400 + 37 * n)) {recordingRate = 30000 + 7000 * n} | n <- [0 .. 6]]
                patch = (following (sampled lanes takes))
                    { oscillators = [Oscillator Saw 8 3 0.3 0], amplitudeEnvelope = Envelope 2 5 0.7 8, instrumentDrive = 0.2
                    , ladderFilter = Just (LadderFilter 2000 0.3 (Envelope 1 9 0.5 5) 1 1), instrumentLevel = 0.3 }
                bare = (following (sampled lanes takes)) {instrumentLevel = 0.1}
                music = wall { musicChannels = [seat patch (Just 1), seat bare Nothing]
                             , musicEvents = [ on 0 69 127, on 63 50 90, Event 64 2 (NoteOn 90 127), off 700 69, on 1021 69 80
                                             , Event 1022 2 (NoteOn 69 127), off 1500 50, on 2000 69 127 ] }
                effects = striking [bare, patch] [Strike 5 1 69 127 1 0.3 30, Strike 1021 2 72 100 1 (-0.3) 5, Strike 1022 1 69 127 1 0 90] 0.5
                total = 4085
                -- Few enough voices that notes are stolen.
                config = settings {voiceCount = 2}
            whole <- perform config music effects [total]
            forM_ ([total] : partitions total) $ \blocks ->
                perform config music effects blocks >>= (`sameResult` whole)

        it "stays finite and bounded at the extremes of rate and transposition" $
            forM_ [(from, to, own, key) | from <- [1, 7, 4294967295], to <- [1, 11, 48000], (own, key) <- [(0, 127), (127, 0), (69, 69)]] $
                \(from, to, own, key) -> do
                    let takes = [Recording from (Vector.fromList audio) | audio <- [[1], [1, -1, 1], replicate 5000 1]]
                        patch = (sampled [0, 0, 0] takes) {instrumentSamples = [Sample own True (0, 127) (0, 127) 1 [0, 0, 0] Nothing takes]}
                    output <- samples settings {sampleRate = to} [patch] [on 0 key 127, on 20 key 127] [40]
                    output `shouldSatisfy` all (\x -> not (isNaN x) && abs x < 7.9)

    describe "WAV files" $ do
        it "hold 24-bit stereo samples in a standard header" $
            inTemporaryDirectory $ \directory -> forM_ [48000, 44100] $ \rate -> do
                let path = directory </> "out.wav"
                    -- More than one chunk, with full scale both ways.
                    recording = (grit 5000) {recordingRate = rate}
                    extremes = recording {recordingAudio = recordingAudio recording Vector.// [(0, 1), (1, -1), (2, 0.5), (3, -0.25), (4, 2 ** (-23))]}
                    effects = striking [sampled [0.5] [extremes]] [Strike 0 1 69 127 1 0 1000] 1
                Bytes.writeFile path (Bytes.replicate 100000 1)
                rendering <- rendered settings {sampleRate = rate} silence effects [5000]
                let audio = renderedAudio rendering
                writeWav path audio
                (names, fields, values) <- readWav path
                names `shouldBe` ["RIFF", "WAVE", "fmt ", "data"]
                fields `shouldBe` [30036, 16, 1, 2, rate, rate * 6, 6, 24, 30000]
                heardSamples <- audioSamples audio
                audioRate audio `shouldBe` rate
                values `shouldBe` [min 8388607 (round (realToFrac x * 8388608 :: Double)) | x <- heardSamples]
                take 10 values `shouldBe` [4194304, 8388607, -4194304, -8388608, 2097152, 4194304, -1048576, -2097152, 0, 1]

        it "can be empty" $ inTemporaryDirectory $ \directory -> do
            rendering <- rendered settings silence noEffects []
            writeWav (directory </> "out.wav") (renderedAudio rendering)
            readWav (directory </> "out.wav") >>= (`shouldBe`
                (["RIFF", "WAVE", "fmt ", "data"], [36, 16, 1, 2, 48000, 288000, 6, 24, 0], []))
            audioPeak (renderedAudio rendering) >>= (`shouldBe` 0)

        it "report a path that cannot be written" $ inTemporaryDirectory $ \directory -> do
            rendering <- rendered settings silence noEffects [1]
            writeWav (directory </> "missing" </> "out.wav") (renderedAudio rendering) `shouldThrow` isDoesNotExistError

        it "come with a peak level taken from either side of zero" $
            forM_ [([0.25, -0.75, 0.5], 0.75), ([0.25, -0.5, 0.625], 0.625)] $ \(audio, expected) ->
                forM_ [-1, 1] $ \pan -> do
                    let patch = sampled [pan] [Recording 48000 (Vector.fromList audio)]
                    rendering <- rendered settings silence (striking [patch] [Strike 1 1 69 127 1 0 10] 1) [10]
                    audioPeak (renderedAudio rendering) >>= (`shouldBe` expected)

        it "come with the peak level of all of a long render" $
            forM_ [0, 32767, 32768, 65535, 70000] $ \frame -> do
                let patch = sampled [1] [Recording 48000 (Vector.fromList [-0.75])]
                rendering <- rendered settings silence (striking [patch] [Strike frame 1 69 127 1 0 10] 1) [70001]
                audioPeak (renderedAudio rendering) >>= (`shouldBe` 0.75)

    describe "the first-listen command" $ do
        it "writes identical files each time, and says what it wrote" $ inTemporaryDirectory $ \directory -> do
            let start name = createProcess (proc "first-listen" [directory </> name])
                    {std_out = CreatePipe, std_err = CreatePipe}
                finish (_, Just output, Just problems, process) =
                    (,,) <$> hGetContents' output <*> hGetContents' problems <*> waitForProcess process
                finish _ = fail "no pipes"
            both <- mapM start ["one.wav", "two.wav"]
            (output, problems, code) <- finish (both !! 0)
            (problems, code) `shouldBe` ("", ExitSuccess)
            finish (both !! 1) >>= (`shouldBe` (output, "", ExitSuccess))
            one <- Bytes.readFile (directory </> "one.wav")
            two <- Bytes.readFile (directory </> "two.wav")
            (one == two) `shouldBe` True
            let field place = littleEndian (Bytes.take 4 (Bytes.drop place one))
                seconds = fromIntegral (field 40) / 288000 :: Double
            (field 24, field 32) `shouldBe` (48000, 6 + 24 * 65536)
            seconds `shouldSatisfy` (\x -> x >= 30 && x <= 60)
            output `shouldContain` ("Length: " ++ show seconds ++ " seconds\n")
            output `shouldContain` "Safety clamp: not reached\n"

        it "fails with a clear error for a path that cannot be written" $ inTemporaryDirectory $ \directory -> do
            (code, output, problems) <- readProcessWithExitCode "first-listen" [directory </> "missing" </> "out.wav"] ""
            (code, output) `shouldBe` (ExitFailure 1, "")
            problems `shouldContain` "cannot write"
            problems `shouldContain` (directory </> "missing" </> "out.wav")

        it "reports length, peak level and the safety clamp" $ do
            let take' = (flat 100 0.5) {recordingRate = 8000}
                run level = rendered settings {sampleRate = 8000} silence
                    (striking [sampled [0] [take']] [Strike 0 1 69 127 1 0 1000] level) [12000] >>= report
            run 1 >>= (`shouldBe` "Length: 1.5 seconds\nPeak level: 0.500 of full scale (-6.0 dB)\nSafety clamp: not reached\n")
            run 4 >>= (`shouldBe` "Length: 1.5 seconds\nPeak level: 1.000 of full scale (0.0 dB)\nSafety clamp: REACHED\n")

        it "lists every option with its default" $ do
            Right help <- firstListen ["--help"]
            let described = zip ["--threshold", "--ratio", "--top", "--ceiling", "--lanes"]
                    ["default -18.0", "default 4.0", "default 6000.0", "default 0.5", "default 6"]
                sections = [unwords (words line ++ words next) | (line, next) <- zip (lines help) (drop 1 (lines help))]
            forM_ described $ \(name, value) ->
                filter (\section -> name `isInfixOf` section && value `isInfixOf` section) sections `shouldSatisfy` (not . null)
            defaultOptions `shouldBe` Options (-18) 4 6000 0.5 6
            let bus = musicBus (pieceMusic defaultOptions)
            bus {musicLevel = 1} `shouldBe` defaultMusicBus

        it "refuses bad arguments by name and writes nothing" $ inTemporaryDirectory $ \directory -> do
            let path = directory </> "missing" </> "out.wav"
            forM_ [ (["--ratio", "0.5", path], "--ratio"), (["--ratio=NaN", path], "--ratio"), (["--threshold", "1", path], "--threshold")
                  , (["--top", "loud", path], "--top"), (["--ceiling", "1.1", path], "--ceiling"), (["--lanes", "7", path], "--lanes")
                  , (["--threshold=-Infinity", path], "--threshold"), (["--top=1e999999999", path], "--top"), (["--ceiling=0.5x", path], "--ceiling")
                  -- As an Int each of these would be 1 or 6.
                  , (["--lanes=18446744073709551617", path], "--lanes"), (["--lanes=18446744073709551622", path], "--lanes")
                  , (["--lanes=-18446744073709551615", path], "--lanes"), (["--lanes=1e0", path], "--lanes"), (["--lanes=3x", path], "--lanes")
                  , (["--lanes", "0", path], "--lanes"), (["--lanes", "2.5", path], "--lanes"), (["--volume", "1", path], "--volume")
                  , ([], "output file"), ([path, path], "output file") ] $ \(arguments, expected) -> do
                result <- firstListen arguments
                result `shouldSatisfy` isLeft
                either id id result `shouldContain` expected
                either id id result `shouldNotContain` "cannot write"

        it "changes what is heard with every option" $ inTemporaryDirectory $ \directory -> do
            -- The first seconds are enough, and much quicker than the whole piece.
            let opening options = heard <$> perform (RenderSettings 48000 16 4 1) (pieceMusic options) noEffects [48000]
                distance a b = sqrt (sum (map (^ (2 :: Int)) (zipWith (-) a b)) / sum (map (^ (2 :: Int)) a)) :: Float
            usual <- opening defaultOptions
            forM_ [ defaultOptions {optionThreshold = -30}, defaultOptions {optionRatio = 10}, defaultOptions {optionTop = 2500}
                  , defaultOptions {optionCeiling = 0.25}, defaultOptions {optionLanes = 3} ] $ \options ->
                (distance usual <$> opening options) >>= (`shouldSatisfy` (> 0.05))
            -- And the command line reaches the same options.
            let path = directory </> "out.wav"
            Right _ <- firstListen ["--threshold", "-30", "--ratio=10", "--top", "2500", path, "--ceiling", "0.25", "--lanes", "3"]
            Right expected <- renderPiece (Options (-30) 10 2500 0.25 3)
            writeWav (directory </> "expected.wav") (renderedAudio expected)
            files <- mapM (Bytes.readFile . (directory </>)) ["out.wav", "expected.wav"]
            length (nub files) `shouldBe` 1

    describe "the first-listen piece" $ do
        it "opens with the wall, strikes over it and lets its tail ring out" $ do
            Right rendering <- renderPiece defaultOptions
            outputClamped rendering `shouldBe` False
            skippedEffects rendering `shouldBe` 0
            output <- Vector.fromList <$> audioSamples (renderedAudio rendering)
            let loudness from to = sqrt (Vector.sum (Vector.map (^ (2 :: Int)) part) / fromIntegral (Vector.length part)) :: Float
                  where part = Vector.slice (96000 * from) (96000 * (to - from)) output
                strikeFrames = map triggerFrame (effectTriggers pieceEffects)
                released = maximum (map eventFrame (musicEvents (pieceMusic defaultOptions)))
                seconds = audioFrames (renderedAudio rendering) `div` 48000
            length strikeFrames `shouldSatisfy` (>= 3)
            minimum strikeFrames `shouldSatisfy` (> 5 * 48000)
            maximum strikeFrames `shouldSatisfy` (< released)
            fromIntegral released `shouldSatisfy` (< (seconds - 3) * 48000)
            loudness 1 5 `shouldSatisfy` (> 0.1)
            -- The wall is loud enough that the ceiling matters.
            Vector.maximum (Vector.map abs (Vector.slice 0 (96000 * 5) output)) `shouldBe` 0.5
            let end = fromIntegral released `div` 48000
            loudness (end + 1) (end + 2) `shouldSatisfy` (> 0.02)
            loudness (seconds - 1) seconds `shouldSatisfy` (< 0.001)

        it "is dense chords in one group, with a separate performance for each take" $ do
            let music = pieceMusic defaultOptions
                guitarSamples = concatMap (instrumentSamples . channelInstrument) (musicChannels music)
            map channelGroup (musicChannels music) `shouldSatisfy` all (== Just 1)
            guitarSamples `shouldSatisfy` (not . null)
            forM_ guitarSamples $ \chord -> do
                length (sampleLanes chord) `shouldBe` 6
                length (sampleTakes chord) `shouldBe` 6
                forM_ [(a, b) | a : rest <- tails (map recordingAudio (sampleTakes chord)), b <- rest] $ \(a, b) -> do
                    -- No scaling of one gives the other, even moved a little.
                    let dot x y = Vector.sum (Vector.zipWith (*) x y)
                        part = Vector.slice 24000 48000
                        alike shift = abs (dot x (part b)) / sqrt (dot x x * dot (part b) (part b))
                          where x = Vector.slice (24000 + shift) 48000 a
                    maximum (map alike [-200, -190 .. 200]) `shouldSatisfy` (< 0.7)

        it "keeps the guitar's power on each side the same for any number of lanes" $
            forM_ [1 .. 6] $ \count -> do
                let channels = musicChannels (pieceMusic defaultOptions {optionLanes = count})
                    chords = concatMap (instrumentSamples . channelInstrument) channels
                forM_ chords $ \chord -> do
                    length (sampleLanes chord) `shouldBe` count
                    forM_ [1, -1] $ \side -> do
                        let gains = [sampleLevel chord * (1 - max 0 (side * pan)) | pan <- sampleLanes chord]
                        abs (sum (map (^ (2 :: Int)) gains) - 1) `shouldSatisfy` (< 1e-9)

        it "strikes with an immediate attack" $ do
            forM_ (concatMap effectInstruments (effectsList pieceEffects)) $ \strike -> do
                attackMs (amplitudeEnvelope strike) `shouldBe` 0
                forM_ (concatMap sampleTakes (instrumentSamples strike)) $ \take' -> do
                    let audio = recordingAudio take'
                        early = Vector.maximum (Vector.map abs (Vector.take 144 audio))
                    early `shouldSatisfy` (> 0.7 * Vector.maximum (Vector.map abs audio))

    describe "groups" $ do
        it "drives the sum of a group's instruments and leaves the rest alone" $ do
            let events = [on 0 69 127, Event 0 2 (NoteOn 76 127)]
                quiet = sine {instrumentLevel = 0.3}
                driven = Group (Just 0.6) Nothing Nothing
                grouped members = (plain [quiet, quiet] events)
                    {musicChannels = [seat quiet group | group <- members], musicGroups = [driven, driven]}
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
                { musicChannels = [seat quiet (Just 1), seat quiet (Just 2)]
                , musicGroups = [dense, light] }
            first <- run (grouping dense quiet [on 0 57 127, off 4800 57])
            second <- run (grouping light quiet [on 0 76 127])
            near both (zipWith (+) first second)

        it "leaves the signal unchanged when every processor is left out" $ do
            let events = [on 0 57 127, off 1000 57]
                patch = sine {instrumentDrive = 0.4, instrumentPan = 0.3}
                grouped = (plain [patch] events)
                    {musicChannels = [seat patch (Just 1)], musicGroups = [Group Nothing Nothing Nothing]}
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
                        { musicChannels = map (seat quiet) membership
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

    describe "varied and limited effects" Effects.spec
    describe "effect files" EffectFiles.spec
    describe "effects over a track" Overlaid.spec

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
                burst = striking [pick] [Strike frame 1 (60 + key) 127 0.1 0 50 | frame <- [100, 200], key <- [0 .. 4]] 0.8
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
                        settings {noiseSeed = seed, effectVoiceCount = voices} music (striking [hiss] triggers 1) [2300]
                    burst frame = Strike frame 1 69 127 1 0 (256 / 48)
                    from frame = take 256 . drop frame
                    long = (burst 0) {strikeHoldMs = 20}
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
                playing = Strike 0 1 57 127 0.3 0 100
                first = Strike 100 1 69 127 0.3 (-1) 100
                second = Strike 100 1 76 127 0.3 1 100
                run triggers = perform config silence (striking [sine] triggers 1)
            expected <- run [playing, first] [1000]
            forM_ (partitions 1000) $ \blocks ->
                run [playing, first, second] blocks >>= (`sameResult` expected {skipped = 1})
            other <- run [playing, second, first] [1000]
            heard other `shouldNotBe` heard expected

        it "start at exactly their frame, end after hold and release, and free their voice" $ do
            let config = settings {effectVoiceCount = 1}
                sustained release = sine {amplitudeEnvelope = Envelope 0 0 1 release}
                run release triggers = perform config silence (striking [sustained release] triggers 1) [3000]
                strike frame = Strike frame 1 69 127 1 0 10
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
                run triggers = skipped <$> perform config silence (striking [sine] triggers 1) [200]
            -- 44.1 frames and 30.87 frames.
            forM_ [(1, 44), (0.7, 31)] $ \(hold, frames) -> do
                let strike frame = Strike frame 1 69 127 1 0 hold
                run [strike 10, strike (9 + frames)] >>= (`shouldBe` 1)
                run [strike 10, strike (10 + frames)] >>= (`shouldBe` 0)

        it "free their voice on the exact frame when their release is a whole number of frames" $
            -- The last is a millionth of a frame more than 1000, so it does not end until 1001.
            forM_ (wholeFrameTimes ++ [(48000, 1000.000001 / 48, 1001)]) $ \(rate, release, frames) -> do
                let patch = sine {amplitudeEnvelope = Envelope 0 0 1 release}
                    strike frame = Strike frame 1 69 127 1 0 0
                    run second = skipped <$> perform settings {sampleRate = rate, effectVoiceCount = 1} silence
                        (striking [patch] [strike 5, strike second] 1) [fromIntegral frames + 10]
                run (4 + frames) >>= (`shouldBe` 1)
                run (5 + frames) >>= (`shouldBe` 0)

        it "with no hold or release time are silent and keep no voice" $ do
            let config = settings {effectVoiceCount = 1}
                run triggers = perform config silence (striking [sine] triggers 1) [600]
                next = Strike 10 1 69 127 1 0 5
            alone <- run [next]
            run [Strike 10 1 80 127 1 0 0, next] >>= (`sameResult` alone)

        it "each play their own key, velocity, level, pan and hold time" $ do
            let triggers = [Strike 100 1 57 64 0.5 (-0.5) 5, Strike 1000 1 81 100 0.8 0.25 8]
                tone frequency amplitude start frames = [ if i < start || i >= start + frames then 0
                    else amplitude * sin (2 * pi * frequency * fromIntegral (i - start) / 48000)
                    | i <- [0 .. 1999 :: Int] ] :: [Double]
                side low high = map realToFrac
                    (zipWith (+) (tone 220 (low * 0.5 * 64 / 127) 100 240) (tone 880 (high * 0.8 * 100 / 127) 1000 384))
            result <- perform settings silence (striking [sine] triggers 1) [2000]
            near (left (heard result)) (side 1 0.75)
            near (left (drop 1 (heard result))) (take 1999 (side 0.5 1))

        it "each play the instrument they name" $ do
            let bright = sine {oscillators = [Oscillator Saw 4 0 0.5 0, Oscillator Square 8 0 0.2 0]}
                run instruments triggers = heard <$> perform settings silence (striking instruments triggers 1) [2000]
                strike frame instrument = Strike frame instrument 69 127 0.4 0 10
            both <- run [sine, bright] [strike 0 2, strike 300 1, strike 1200 2]
            sines <- run [sine] [strike 300 1]
            brights <- run [bright] [strike 0 1, strike 1200 1]
            near both (zipWith (+) sines brights)

        it "apply their own drive, level and pan, then the bus level" $ do
            let patch = sine {instrumentDrive = 0.5, instrumentLevel = 0.5}
                input = sin (2 * pi * 440 / 48000) :: Double
                driven = input + 0.5 * (tanh (5.5 * input) - input)
                triggers = [Strike 0 1 69 127 0.5 (-0.5) 10, Strike 0 1 69 127 0.25 1 10]
            result <- perform settings silence (striking [patch] triggers 2) [2]
            near (heard result) [0, 0, realToFrac (0.5 * driven), realToFrac (0.5 * driven)]

    describe "output" $ do
        it "clamps to full scale and reports it only when needed" $ do
            let run level = perform settings silence
                    (striking [sine] [Strike 0 1 69 127 1 0 100] level) [2000]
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
                effects = striking [quieter] [Strike 0 1 69 127 1 0 100] 1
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
                once = Trigger 5 1 (Placement 1 0)
                effect = effectOf sine 69 127 10
                struck t = Effects [effect] [t] 1
                varied e = Effects [effect, e] [] 1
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
                    , ((plain [sine] []) {musicChannels = [seat sine (Just 1)]}, "channelGroup")
                    , ((group (Group Nothing Nothing Nothing)) {musicChannels = [seat sine (Just 0)]}, "channelGroup")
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
                    [ (varied effect {effectInstruments = [sine, sine {instrumentPan = 2}]}, "instrumentPan")
                    , (varied effect {effectInstruments = []}, "effectInstruments")
                    , (varied effect {effectInstruments = [sine, sampled [0] [flat 1 0]], effectKey = 70}, "effectInstruments")
                    , (varied effect {effectInstruments = [sine {oscillators = []}]}, "effectInstruments")
                    , (varied effect {effectKey = -1}, "effectKey")
                    , (varied effect {effectVelocity = 128}, "effectVelocity")
                    , (varied effect {effectHoldMs = 1 / 0}, "effectHoldMs")
                    , (varied effect {effectHoldMs = -1}, "effectHoldMs")
                    , (varied effect {effectLevel = nan}, "effectLevel")
                    , (varied effect {effectPitchVariationCents = nan}, "effectPitchVariationCents")
                    , (varied effect {effectLevelVariationDb = nan}, "effectLevelVariationDb")
                    , (varied effect {effectLimit = Just 0}, "effectLimit")
                    , (varied effect {effectLimit = Just (-1)}, "effectLimit")
                    , (varied effect {effectLimit = Just minBound}, "effectLimit")
                    , (Effects [effect] [once, once {triggerFrame = 4}] 1, "triggerFrame")
                    , (struck once {triggerEffect = 2}, "triggerEffect")
                    , (struck once {triggerEffect = 0}, "triggerEffect")
                    , (struck once {triggerEffect = minBound}, "triggerEffect")
                    , (struck once {triggerPlacement = Placement nan 0}, "placementLevel")
                    , (struck once {triggerPlacement = Placement 1 (-1.1)}, "placementPan")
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
                placed change v = (settings, silence, Effects [effectOf sine 69 127 10] [Trigger 0 1 (change v)] 1)
                varied change v = (settings, silence, Effects [change v (effectOf sine 69 127 10)] [Trigger 0 1 (Placement 1 0)] 1)
                accepts (config, music, effects) = do
                    result <- render config music effects [1]
                    either (expectationFailure . show) (const (pure ())) result
                refuses field (config, music, effects) = render config music effects [1] >>= refused field
                tiny = 1e-9
                recorded v = (sampled [0] [flat 4 0]) {instrumentSamples = [v]}
                ranges =
                    [ ("sampleLevel", 0, 1, patch (\v -> recorded (Sample 69 True (0, 127) (0, 127) v [0] Nothing [flat 4 0])))
                    , ("sampleLanes", -1, 1, patch (\v -> sampled [0, v] [flat 4 0]))
                    , ("sustain", 0, 1, patch (\v -> sine {amplitudeEnvelope = Envelope 0 0 v 0}))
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
                    , ("effectLevel", 0, 1, varied (\v effect -> effect {effectLevel = v}))
                    , ("effectPitchVariationCents", 0, 1200, varied (\v effect -> effect {effectPitchVariationCents = v}))
                    , ("effectLevelVariationDb", 0, 60, varied (\v effect -> effect {effectLevelVariationDb = v}))
                    , ("placementLevel", 0, 1, placed (\v -> Placement v 0))
                    , ("placementPan", -1, 1, placed (Placement 1)) ]
                keys =
                    [ ("sampleKey", patch (\v -> recorded (Sample v False (0, 127) (0, 127) 1 [0] Nothing [flat 4 0])))
                    , ("sampleKeys", patch (\v -> recorded (Sample 69 True (v, 127) (0, 127) 1 [0] Nothing [flat 4 0])))
                    , ("sampleKeys", patch (\v -> recorded (Sample 69 True (0, v) (0, 127) 1 [0] Nothing [flat 4 0])))
                    , ("sampleVelocities", patch (\v -> recorded (Sample 69 True (0, 127) (v, 127) 1 [0] Nothing [flat 4 0])))
                    , ("sampleVelocities", patch (\v -> recorded (Sample 69 True (0, 127) (0, v) 1 [0] Nothing [flat 4 0])))
                    , ("key", \v -> (settings, plain [sine] [on 0 v 127], noEffects))
                    , ("key", \v -> (settings, plain [sine] [off 0 v], noEffects))
                    , ("velocity", \v -> (settings, plain [sine] [on 0 69 v], noEffects))
                    , ("controller", \v -> (settings, plain [sine] [Event 0 1 (ControlChange v 0)], noEffects))
                    , ("value", \v -> (settings, plain [sine] [Event 0 1 (ControlChange 0 v)], noEffects))
                    , ("effectKey", varied (\v effect -> effect {effectKey = v}))
                    , ("effectVelocity", varied (\v effect -> effect {effectVelocity = v})) ]
            forM_ ranges $ \(field, low, high, input) -> do
                mapM_ (accepts . input) [low, high]
                mapM_ (refuses field . input) [low - tiny, high + tiny]
            mapM_ (accepts . varied (\v effect -> effect {effectLimit = v})) [Nothing, Just 1, Just maxBound]
            forM_ keys $ \(field, input) -> do
                mapM_ (accepts . input) [0, 127]
                -- The last three would be valid again in 32 bits.
                mapM_ (refuses field . input) [-1, 128, minBound, 2 ^ (32 :: Int) + 60, 60 - 2 ^ (32 :: Int)]
            let recording rate values = patch id (sampled [0] [flat 1 0, Recording rate (Vector.fromList values)])
            mapM_ accepts [recording 1 [1], recording 4294967295 [-1], recording 48000 [0, 1, -1]]
            forM_ [recording 0 [0], recording (-1) [0], recording 4294967296 [0]] (refuses "recordingRate")
            forM_ [[], [0, 1.0001], [-1.0001, 0], [0 / 0], [0, 1 / 0]] (refuses "recordingAudio" . recording 48000)
            refuses "sampleLanes" (patch id (sampled [] [flat 1 0]))
            refuses "sampleTakes" (patch id (sampled [0] []))
            let spanning field across velocities = [(field, input) | input <-
                    [ patch id (recorded (Sample 69 True across velocities 1 [0] Nothing [flat 4 0]))
                    , (settings, silence, Effects [effectOf (recorded (Sample 69 True across velocities 1 [0] Nothing [flat 4 0])) (fst across) (fst velocities) 10] [] 1) ]]
            forM_ [(0, 0), (127, 127), (64, 64), (63, 64)] $ \span' ->
                mapM_ (accepts . snd) (spanning "" span' (0, 127) ++ spanning "" (0, 127) span')
            forM_ [(1, 0), (127, 126), (64, 63), (127, 0)] $ \span' ->
                mapM_ (uncurry refuses) (spanning "sampleKeys" span' (0, 127) ++ spanning "sampleVelocities" (0, 127) span')
            refuses "sampleLanes" (settings, silence, Effects [effectOf (sampled [2] [flat 1 0]) 69 100 10] [] 1)
            let ratioOf v = group (\x -> Group Nothing (Just compressor {ratio = x}) Nothing) v
                slowTop hz = (settings {sampleRate = 8000}, silence {musicBus = plainBus {musicTopHz = Just hz}}, noEffects)
            accepts (ratioOf 1)
            refuses "ratio" (ratioOf (1 - tiny))
            accepts (slowTop 3999)
            refuses "musicTopHz" (slowTop 4000)

        it "accepts any time that is finite in frames, and no other" $ do
            let largest = 1.7976931348623157e308
                timed rate time = map (\(field, music, effects) -> (field, settings {sampleRate = rate}, music, effects))
                    [ ("attackMs", plain [sine {amplitudeEnvelope = Envelope time 0 1 0}] score, noEffects)
                    , ("decayMs", plain [sine {amplitudeEnvelope = Envelope 0 time 1 0}] score, noEffects)
                    , ("releaseMs", plain [sine {amplitudeEnvelope = Envelope 0 0 1 time}] score, noEffects)
                    , ("compressorAttackMs", silence {musicBus = plainBus {musicCompressor = Just (Compressor (-20) 4 time 0)}}, noEffects)
                    , ("compressorReleaseMs", silence {musicBus = plainBus {musicCompressor = Just (Compressor (-20) 4 0 time)}}, noEffects)
                    , ("effectHoldMs", silence, striking [sine] [Strike 0 1 69 127 1 0 time] 1) ]
                score = [on 0 69 127, off 5 69]
            forM_ [(1, largest), (1000, largest), (48000, 3e306), (4294967295, 4e301), (48000, 5e-324)] $ \(rate, time) ->
                forM_ (timed rate time) $ \(_, config, music, effects) -> do
                    output <- heard <$> perform config music effects [20]
                    output `shouldSatisfy` all (\x -> abs x <= 1)
            forM_ [(1001, largest), (48000, 4e306), (4294967295, 5e301)] $ \(rate, time) ->
                forM_ (timed rate time) $ \(field, config, music, effects) ->
                    render config music effects [1] >>= refused field

        it "lets other threads run while it prepares a long score" $ do
            let score = concat [[on (5000 * n) 60 100, off (5000 * n + 1000) 60] | n <- [0 .. 19999]]
                patch = sine {oscillators = [Oscillator Saw 8 0 1 0], amplitudeEnvelope = Envelope 0 0 1 100}
            sharesTime $ () <$ perform settings (plain [patch] score) noEffects [1]

        it "lets other threads run while it reads a long score, whether it is kept or skipped" $
            forM_ [(10000, [0, 0xe0, 0, 64]), (600, [0, 0x90, 60, 1]), (600, 0 : tempo 65793)] $ \(thousands, event) ->
              inTemporaryDirectory $ \directory -> do
                let path = directory </> "long.mid"
                    many n = Bytes.concat . replicate n
                    body = many thousands (many 1000 (Bytes.pack event)) <> Bytes.pack (endAt 0)
                    size = Bytes.pack [fromIntegral (Bytes.length body `shiftR` place) | place <- [24, 16, 8, 0]]
                Bytes.writeFile path (Bytes.take 14 (Bytes.pack (midi 480 [track []])) <> Text.pack "MTrk" <> size <> body)
                sharesTime $ loadScore path >>= either (expectationFailure . show) (const (pure ()))

        it "lets other threads run while it checks a long recording" $ do
            let long = Vector.replicate 14400000 0.5 Vector.// [(14399999, 2)]
            peak' <- pure $! Vector.maximum long
            peak' `shouldBe` 2
            -- Refused at the very end, so that nothing but the check runs.
            sharesTime $ render settings (plain [sampled [0] [Recording 48000 long]] []) noEffects [1] >>= refused "recordingAudio"

        it "lets other threads run while it loads a long recording" $ inTemporaryDirectory $ \directory -> do
            let path = directory </> "patch.toml"
                bytes = 2 * 40000000
                start = SampleFiles.wav SampleFiles.pcm16 Bytes.empty
            Bytes.writeFile path (Text.pack (unlines (SampleFiles.sampleLines ["long.wav"])))
            SampleFiles.sparse (directory </> "long.wav") (44 + bytes)
                [(0, Bytes.take 40 start <> SampleFiles.le 4 bytes)]
            sharesTime $ loadInstrument path >>= either (expectationFailure . show) (const (pure ()))

        it "checks every value of a long recording" $
            forM_ [0, 65535, 65536, 131071, 131072, 150000] $ \place -> do
                let audio = Vector.replicate 150001 0.5
                    run values = render settings (plain [sine, sampled [0] [flat 1 0, Recording 48000 values]] []) noEffects [1]
                run audio >>= either (expectationFailure . show) (const (pure ()))
                run (audio Vector.// [(place, -1.5)]) >>= refused "recordingAudio"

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
            forM_ [0, 2] $ \channel ->
                render settings (plain [sine] [Event 0 channel (ControlChange 1 1)]) noEffects [2] >>= refused "eventChannel"
            render settings (plain [sine] [on 1 69 127, Event 0 1 (ControlChange 1 1)]) noEffects [2] >>= refused "eventFrame"
            render settings (plain [sine] [Event 1 1 (ControlChange 1 1), on 0 69 127]) noEffects [2] >>= refused "eventFrame"
            render settings (plain [sine] [on 0 128 127]) noEffects [2] >>= refused "key"
            render settings (plain [sine] [on 0 69 128]) noEffects [2] >>= refused "velocity"
            render settings (plain [sine] []) noEffects [0] >>= refused "block length"
            render settings {voiceCount = 0} (plain [sine] []) noEffects [1] >>= refused "voiceCount"

refused :: String -> Either RenderError Rendering -> Expectation
refused field result = case result of
    Left (RenderError message) -> message `shouldSatisfy` isInfixOf field
    Right _ -> expectationFailure ("Accepted invalid " ++ field)
