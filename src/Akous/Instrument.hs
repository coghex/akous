-- | Instruments, and the rules their settings follow wherever they come from.
module Akous.Instrument
    ( Instrument (..)
    , Mode (..)
    , Oscillator (..)
    , Waveform (..)
    , Noise (..)
    , NoiseColor (..)
    , Sample (..)
    , Loop (..)
    , Recording (..)
    , Envelope (..)
    , Formant (..)
    , LadderFilter (..)
    , Control (..)
    , ControlledSetting (..)
    , checkOscillator
    , checkNoise
    , checkSample
    , checkTakes
    , checkLoopIn
    , loopSamples
    , checkEnvelope
    , checkFormant
    , checkFilter
    , checkOutput
    , checkControls
    , hasSource
    ) where

import Akous.Fault
import Control.Monad (foldM_, forM_, unless, when)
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
-- Without a loop a take plays once, and a note with no oscillators or noise ends when
-- its longest lane does, even if it is still held. A lane that loops goes on until the
-- note is released and has faded out.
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
    , sampleLoop :: Maybe Loop
    -- ^ The part of each take that repeats.
    , sampleTakes :: [Recording]
    -- ^ Separate performances of the same sound. At least one.
    } deriving (Eq, Show)

-- | Where a recording loops, in milliseconds of the recording as it was made. At the
-- end it goes back to the start, and what comes after the end is never heard. The
-- crossfade is the last part of the loop, in which it fades at equal power into what
-- comes just before the start.
--
-- The start must be before the end, and the crossfade no longer than the start or than
-- the loop. In each take, the exact value of each time is rounded to the nearest sample,
-- and the later of two that are equally near. There the loop must end within the take
-- and be at least one sample long.
data Loop = Loop
    { loopStartMs :: Double
    , loopEndMs :: Double
    , loopCrossfadeMs :: Double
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

-- | A resonance that stays in place whatever note is played. It lets a steady tone at
-- its frequency through at its gain, and a higher q lets less through beside it.
--
-- The frequency is from 20 to 20000 Hz and below half the sample rate, q from 0.1 to 100,
-- and the gain from 0 to 8.
data Formant = Formant
    { formantHz :: Double
    , formantQ :: Double
    , formantGain :: Double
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
--
-- With formants, a note is the sum of what each lets through of its sources, before the
-- filter.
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
    , instrumentControls :: [Control]
    -- ^ In any order, with no two for one controller or for one setting.
    , instrumentFormants :: [Formant]
    } deriving (Eq, Show)

-- | A controller of the score, from 0 to 127, that moves a setting of the instrument on
-- its channel. Its value 0 asks for the first end and 127 for the second, and those
-- between for values at equal steps, which for the cutoff are equal musical distances.
-- Both ends are values that the setting itself could have. They can be equal, and the
-- second can be the lower.
--
-- The setting has its own value until the controller first changes. From the frame of
-- each change it takes 50 ms to move, in a straight line or for the cutoff in octaves,
-- from where it is to the value asked for. This moves every note of the channel, those
-- that already sound included. Effects are not moved.
data Control = Control
    { controlNumber :: Int
    , controlSetting :: ControlledSetting
    , controlFrom :: Double
    , controlTo :: Double
    } deriving (Eq, Show)

-- | The 'cutoffHz' of the filter, which the instrument must have, or 'instrumentLevel'.
data ControlledSetting = FilterCutoff | InstrumentLevel deriving (Eq, Show, Enum)

-- | What happens to the other notes of an instrument when one starts. 'Poly'
-- leaves them to sound together. 'Mono' cuts them: each fades to nothing in 5 ms,
-- whether it is held or released, and does not come back when the new note ends.
-- Of several that start at one frame, only the last sounds.
--
-- A note that has no source cuts nothing. Each channel, and each of
-- the instruments of an effect, cuts only its own notes, unless channels share a choke
-- number.
data Mode = Poly | Mono deriving (Eq, Show)

-- | Whether an instrument has a source for a note at a key and a velocity.
hasSource :: Int -> Int -> Instrument -> Bool
hasSource key velocity instrument = not (null (oscillators instrument) && null (noises instrument))
    || any plays (instrumentSamples instrument)
  where
    plays sample = key `inside` sampleKeys sample && velocity `inside` sampleVelocities sample
    inside value (lowest, highest) = value >= lowest && value <= highest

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
    forM_ (sampleLoop sample) checkLoop
  where
    ends field key (lowest, highest) = do
        forM_ [(1 :: Int, lowest), (2, highest)] $ \(n, end) ->
            unless (end >= 0 && end <= 127) $
                Left (Fault field (key ++ " " ++ show n) ("must be from 0 to 127 (found " ++ show end ++ ")"))
        when (lowest > highest) $
            Left (Fault field key ("must have the lower value first (found " ++ show lowest ++ " and then " ++ show highest ++ ")"))

-- | What must be true of a loop in any recording.
checkLoop :: Loop -> Either Fault ()
checkLoop (Loop start end crossfade) = do
    time "loopStartMs" "start_ms" start
    time "loopEndMs" "end_ms" end
    time "loopCrossfadeMs" "crossfade_ms" crossfade
    number "loopEndMs" "loop.end_ms" ("must be after start_ms, which is " ++ show start) (> start) end
    number "loopCrossfadeMs" "loop.crossfade_ms" ("must be no longer than start_ms, which is " ++ show start) (<= start) crossfade
    -- The difference is exact unless the start is less than half the end, and then the
    -- loop is longer than the start.
    number "loopCrossfadeMs" "loop.crossfade_ms" "must be no longer than the loop" (<= end - start) crossfade
  where
    time field key = number field ("loop." ++ key) "must be finite and not negative" (validTime Nothing)

-- | What must be true of a loop, already checked by itself, in one of its takes.
checkLoopIn :: Recording -> Loop -> Either Fault ()
checkLoopIn (Recording rate audio) loop = do
    unless (end <= toInteger (Vector.length audio)) $ ends
        ("must not be after the end of the recording, which has " ++ show (Vector.length audio) ++ " samples at " ++ show rate ++ " Hz")
    unless (end > start) $ ends ("must be at least one sample after start_ms, at " ++ show rate ++ " Hz")
  where
    (start, end, _) = loopSamples rate loop
    ends rule = Left (Fault "loopEndMs" "loop.end_ms"
        (rule ++ " (found " ++ show (loopEndMs loop) ++ ")"))

-- | The start, end and crossfade of a loop in the samples of a recording at a rate.
-- Rounding can make the crossfade a sample longer than the loop, so it is held to that.
loopSamples :: Int -> Loop -> (Integer, Integer, Integer)
loopSamples rate (Loop startMs endMs crossfadeMs) = (start, end, min (samples crossfadeMs) (end - start))
  where
    (start, end) = (samples startMs, samples endMs)
    samples ms = floor (toRational ms * fromIntegral rate / 1000 + 1 / 2)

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

checkFormant :: Maybe Int -> Formant -> Either Fault ()
checkFormant rate formant = do
    checkFrequency rate "formantHz" "hz" (formantHz formant)
    number "formantQ" "q" "must be from 0.1 to 100" (within 0.1 100) (formantQ formant)
    range "formantGain" "gain" 0 8 (formantGain formant)

-- | The filter's envelope is checked by itself, as any envelope is.
checkFilter :: Maybe Int -> LadderFilter -> Either Fault ()
checkFilter rate filt = do
    checkFrequency rate "cutoffHz" "cutoff_hz" (cutoffHz filt)
    range "resonance" "resonance" 0 1 (resonance filt)
    number "envelopeOctaves" "envelope_octaves" "must be finite" finite (envelopeOctaves filt)
    number "velocityOctaves" "velocity_octaves" "must be finite" finite (velocityOctaves filt)

checkFrequency :: Maybe Int -> String -> String -> Double -> Either Fault ()
checkFrequency rate field key value = do
    range field key 20 20000 value
    forM_ rate $ \r -> number (field ++ " (Nyquist)") key "must be below half the sample rate"
        (< fromIntegral r / 2) value

-- | What an instrument does to the sum of its notes.
checkOutput :: Instrument -> Either Fault ()
checkOutput instrument = do
    range "instrumentDrive" "drive" 0 1 (instrumentDrive instrument)
    range "instrumentLevel" "level" 0 1 (instrumentLevel instrument)
    range "instrumentPan" "pan" (-1) 1 (instrumentPan instrument)

-- | The controls of an instrument, each by itself and together.
checkControls :: Maybe Int -> Instrument -> Either Fault ()
checkControls rate instrument = foldM_ checkControl [] (instrumentControls instrument)
  where
    checkControl earlier control@(Control controller setting from to) = do
        let key = "controls.cc" ++ show controller
            refuse field name problem = Left (Fault field name problem)
        unless (controller >= 0 && controller <= 127) $
            refuse "controlNumber" key "must be from cc0 to cc127"
        when (controller `elem` map controlNumber earlier) $
            refuse "controlNumber (repeated)" key "must have only one control"
        forM_ [other | other <- earlier, controlSetting other == setting] $ \other ->
            refuse "controlSetting (repeated)" (key ++ ".setting") ("is already moved by cc" ++ show (controlNumber other))
        when (setting == FilterCutoff && null (ladderFilter instrument)) $
            refuse "controlSetting (no filter)" (key ++ ".setting") "needs a [filter] to move"
        forM_ [("controlFrom", ".from", from), ("controlTo", ".to", to)] $ \(field, end, value) -> case setting of
            FilterCutoff -> checkFrequency rate field (key ++ end) value
            InstrumentLevel -> range field (key ++ end) 0 1 value
        pure (control : earlier)
