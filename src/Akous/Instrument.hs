-- | Instruments, and the rules their settings follow wherever they come from.
module Akous.Instrument
    ( Instrument (..)
    , Mode (..)
    , Oscillator (..)
    , Waveform (..)
    , Noise (..)
    , NoiseColor (..)
    , Sample (..)
    , Recording (..)
    , Envelope (..)
    , LadderFilter (..)
    , checkOscillator
    , checkNoise
    , checkSample
    , checkTakes
    , checkEnvelope
    , checkFilter
    , checkOutput
    ) where

import Akous.Fault
import Control.Monad (forM_, unless, when)
import qualified Data.Vector.Storable as Vector

data Waveform = Sine | Saw | Square deriving (Eq, Show, Enum)

data Oscillator = Oscillator
    { waveform :: Waveform
    , footage :: Double
    , detuneCents :: Double
    , oscillatorLevel :: Double
    , oscillatorPan :: Double
    } deriving (Eq, Show)

data NoiseColor = White | Pink deriving (Eq, Show, Enum)

data Noise = Noise
    { noiseColor :: NoiseColor
    , noiseLevel :: Double
    } deriving (Eq, Show)

-- | Recorded audio that plays for each note whose key and velocity are both in its
-- ranges. If it follows pitch it is transposed by the distance from its own key,
-- which does not have to be in the range, and otherwise it sounds as recorded on
-- every key.
--
-- A note plays every lane at once, each a different take while there are enough
-- takes. Each time the sample plays on a key, its lanes there move on by one take,
-- so with one lane repeated notes go through the takes in order.
--
-- A take plays once and does not loop. A note with no oscillators or noise ends
-- when its longest lane does, even if it is still held.
data Sample = Sample
    { sampleKey :: Int
    , sampleFollowsPitch :: Bool
    , sampleKeys :: (Int, Int)
    -- ^ The lowest and highest key that play it, both included. From 0 to 127.
    , sampleVelocities :: (Int, Int)
    -- ^ The lowest and highest velocity, in the same way.
    , sampleLevel :: Double
    -- ^ From zero to one, for each lane.
    , sampleLanes :: [Double]
    -- ^ The pan position of each lane, from -1 to 1. At least one.
    , sampleTakes :: [Recording]
    -- ^ Separate performances of the same sound. At least one.
    } deriving (Eq, Show)

-- | Mono audio at any sample rate, with values from -1 to 1. It cannot be empty.
data Recording = Recording
    { recordingRate :: Int
    , recordingAudio :: Vector.Vector Float
    } deriving (Eq, Show)

-- | Times are in milliseconds. Sustain is a linear level from zero to one.
data Envelope = Envelope
    { attackMs :: Double
    , decayMs :: Double
    , sustain :: Double
    , releaseMs :: Double
    } deriving (Eq, Show)

data LadderFilter = LadderFilter
    { cutoffHz :: Double
    , resonance :: Double
    , filterEnvelope :: Envelope
    , envelopeOctaves :: Double
    , velocityOctaves :: Double
    } deriving (Eq, Show)

-- | Levels and drive range from zero to one; pan ranges from -1 to 1.
-- Zero drive bypasses saturation. The filter is optional. A note sounds all
-- of its sources together: every oscillator and noise, and the samples that it
-- plays. One that has none takes no voice.
data Instrument = Instrument
    { oscillators :: [Oscillator]
    , noises :: [Noise]
    , instrumentSamples :: [Sample]
    , ladderFilter :: Maybe LadderFilter
    , amplitudeEnvelope :: Envelope
    , instrumentDrive :: Double
    , instrumentLevel :: Double
    , instrumentPan :: Double
    , instrumentMode :: Mode
    } deriving (Eq, Show)

-- | What happens to the other notes of an instrument when one starts. 'Poly'
-- leaves them to sound together. 'Mono' cuts them: each fades to nothing in 5 ms,
-- whether it is held or released, and does not come back when the new note ends.
-- Of several that start at one frame, only the last sounds.
--
-- A note that has no source cuts nothing. Each channel, and each of
-- the effects' instruments, cuts only its own notes, unless channels share a choke
-- number.
data Mode = Poly | Mono deriving (Eq, Show)

checkOscillator :: Maybe Int -> Oscillator -> Either Fault ()
checkOscillator rate osc = do
    number "footage" "footage" "must be finite and above zero" (\x -> finite x && x > 0) (footage osc)
    number "detuneCents" "detune_cents" "must be finite" finite (detuneCents osc)
    forM_ [0, 127 :: Int] $ \key -> do
        let pitch = 440 * 2 ** ((fromIntegral key - 69) / 12
                    + detuneCents osc / 1200 + 3 - logBase 2 (footage osc))
            valid = finite pitch && pitch > 0 && maybe True (\r -> pitch / fromIntegral r > 0) rate
        unless valid $ Left (Fault "footage/detuneCents (pitch)" "footage and detune_cents"
            "must together give a finite pitch above zero at every key")
    range "oscillatorLevel" "level" 0 1 (oscillatorLevel osc)
    range "oscillatorPan" "pan" (-1) 1 (oscillatorPan osc)

checkNoise :: Noise -> Either Fault ()
checkNoise = range "noiseLevel" "level" 0 1 . noiseLevel

-- | Everything about a sample but its key and its takes.
checkSample :: Sample -> Either Fault ()
checkSample sample = do
    ends "sampleKeys" "keys" (sampleKeys sample)
    ends "sampleVelocities" "velocity" (sampleVelocities sample)
    range "sampleLevel" "level" 0 1 (sampleLevel sample)
    notEmpty "sampleLanes (none)" "lanes" (sampleLanes sample)
    forM_ (zip [1 :: Int ..] (sampleLanes sample)) $ \(n, pan) ->
        range "sampleLanes" ("lanes " ++ show n) (-1) 1 pan
  where
    ends field key (lowest, highest) = do
        forM_ [(1 :: Int, lowest), (2, highest)] $ \(n, end) ->
            unless (end >= 0 && end <= 127) $
                Left (Fault field (key ++ " " ++ show n) ("must be from 0 to 127 (found " ++ show end ++ ")"))
        when (lowest > highest) $
            Left (Fault field key ("must have the lower value first (found " ++ show lowest ++ " and then " ++ show highest ++ ")"))

checkTakes :: [take] -> Either Fault ()
checkTakes = notEmpty "sampleTakes (none)" "takes"

notEmpty :: String -> String -> [a] -> Either Fault ()
notEmpty field key values = when (null values) (Left (Fault field key "must not be empty"))

checkEnvelope :: Maybe Int -> Envelope -> Either Fault ()
checkEnvelope rate env = do
    time "attackMs" "attack_ms" (attackMs env)
    time "decayMs" "decay_ms" (decayMs env)
    range "sustain" "sustain" 0 1 (sustain env)
    time "releaseMs" "release_ms" (releaseMs env)
  where
    time field key = number field key "must be finite and not negative" (validTime rate)

-- | The filter's envelope is checked by itself, as any envelope is.
checkFilter :: Maybe Int -> LadderFilter -> Either Fault ()
checkFilter rate filt = do
    range "cutoffHz" "cutoff_hz" 20 20000 (cutoffHz filt)
    forM_ rate $ \r -> number "cutoffHz (Nyquist)" "cutoff_hz" "must be below half the sample rate"
        (< fromIntegral r / 2) (cutoffHz filt)
    range "resonance" "resonance" 0 1 (resonance filt)
    number "envelopeOctaves" "envelope_octaves" "must be finite" finite (envelopeOctaves filt)
    number "velocityOctaves" "velocity_octaves" "must be finite" finite (velocityOctaves filt)

-- | What an instrument does to the sum of its notes.
checkOutput :: Instrument -> Either Fault ()
checkOutput instrument = do
    range "instrumentDrive" "drive" 0 1 (instrumentDrive instrument)
    range "instrumentLevel" "level" 0 1 (instrumentLevel instrument)
    range "instrumentPan" "pan" (-1) 1 (instrumentPan instrument)
