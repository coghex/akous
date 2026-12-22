-- | Read scores from MIDI files, prepare synthesized and sampled instruments,
-- render timed notes and effects to stereo memory, and write the result to a WAV
-- file.
--
-- Music and effects meet only at the output. Music instruments pass through
-- their group, if they have one, and then the music bus. Effects have their own
-- voices and a level, and none of the music's processing.
module Akous
    ( RenderSettings (..)
    , Instrument (..)
    , Oscillator (..)
    , Waveform (..)
    , Noise (..)
    , NoiseColor (..)
    , Sample (..)
    , Recording (..)
    , Envelope (..)
    , LadderFilter (..)
    , Event (..)
    , Action (..)
    , Score
    , loadScore
    , scoreEvents
    , LoadError (..)
    , Music (..)
    , Channel (..)
    , Group (..)
    , Compressor (..)
    , Reverb (..)
    , MusicBus (..)
    , defaultMusicBus
    , Effects (..)
    , Trigger (..)
    , Rendering (..)
    , Audio
    , audioRate
    , audioFrames
    , audioSamples
    , audioPeak
    , writeWav
    , RenderError (..)
    , render
    ) where

import Akous.Audio (Audio (..), audioPeak, audioSamples, foldPieces, writeWav)
import Akous.LoadError (LoadError (..))
import Akous.Score (Action (..), Event (..), Score, eventsAt, loadScore)
import Control.Exception (Exception, bracket, catch, throwIO)
import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..), CSize (..), CUInt (..))
import Foreign.ForeignPtr (mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (sizeOf)

-- | Music and effects have separate pools of voices. When the music's is full
-- a new note takes the voice of another. When the effects' is full a new effect
-- is skipped.
data RenderSettings = RenderSettings
    { sampleRate :: Int
    , voiceCount :: Int
    , effectVoiceCount :: Int
    , noiseSeed :: Word64
    } deriving (Eq, Show)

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

-- | Recorded audio that belongs to a key, from 0 to 127. That key plays it as
-- recorded. Other keys play it transposed if it follows pitch, and otherwise
-- not at all.
--
-- A note plays every lane at once, each a different take while there are enough
-- takes. Each time a key is played its lanes move on by one take, so with one
-- lane repeated notes go through the takes in order.
--
-- A take plays once and does not loop. A note with no oscillators or noise ends
-- when its longest lane does, even if it is still held.
data Sample = Sample
    { sampleKey :: Int
    , sampleFollowsPitch :: Bool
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
-- Zero drive bypasses saturation. The filter is optional. A note sounds every
-- source together, and one that has no source for its key takes no voice.
data Instrument = Instrument
    { oscillators :: [Oscillator]
    , noises :: [Noise]
    , instrumentSamples :: [Sample]
    , ladderFilter :: Maybe LadderFilter
    , amplitudeEnvelope :: Envelope
    , instrumentDrive :: Double
    , instrumentLevel :: Double
    , instrumentPan :: Double
    } deriving (Eq, Show)

-- | A score, the instruments that perform it and the way they are mixed.
data Music = Music
    { musicChannels :: [Channel]
    , musicGroups :: [Group]
    , musicEvents :: [Event]
    , musicBus :: MusicBus
    } deriving (Eq, Show)

-- | Groups are numbered from one in the order of 'musicGroups'. An instrument
-- in no group goes straight to the music bus.
data Channel = Channel
    { channelInstrument :: Instrument
    , channelGroup :: Maybe Int
    } deriving (Eq, Show)

-- | Processing applied in this order to the sum of a group's instruments.
-- 'Nothing' leaves the signal unchanged. Drive ranges from zero to one.
data Group = Group
    { groupDrive :: Maybe Double
    , groupCompressor :: Maybe Compressor
    , groupReverb :: Maybe Reverb
    } deriving (Eq, Show)

-- | A level above the threshold rises by only one decibel for each 'ratio'
-- decibels of input. Levels are peaks relative to full scale. The threshold
-- ranges from -100 to 0, and the ratio is at least one. Both channels are turned
-- down together. No gain is added to make up for the reduction.
data Compressor = Compressor
    { thresholdDb :: Double
    , ratio :: Double
    , compressorAttackMs :: Double
    , compressorReleaseMs :: Double
    } deriving (Eq, Show)

-- | An amount of zero is dry and one is only reverb. The tail falls by 60 dB in
-- the decay time, from 0.1 to 60 seconds.
data Reverb = Reverb
    { reverbAmount :: Double
    , reverbDecaySeconds :: Double
    } deriving (Eq, Show)

-- | Processing of all the music, applied in this order. For the first three,
-- 'Nothing' leaves the signal unchanged.
data MusicBus = MusicBus
    { musicCompressor :: Maybe Compressor
    , musicSaturation :: Maybe Double
    -- ^ From zero to one, as for drive.
    , musicTopHz :: Maybe Double
    -- ^ Where the softened top end begins, from 20 to 20000 and below half the
    -- sample rate. Sound above it falls away by 12 dB an octave, so a lower
    -- frequency removes more.
    , musicLevel :: Double
    -- ^ From zero to four. Above one makes up for the level lost to compression.
    , musicCeiling :: Double
    -- ^ The highest sample value the music can reach, from zero to one. It
    -- always applies, and what is left above it is room for effects.
    } deriving (Eq, Show)

-- | Starting values, to be settled by listening: compression of 4 to 1 above
-- -18 dB, with an attack of 10 ms and a release of 250 ms, saturation of 0.3, a
-- top end softened from 6000 Hz, a level of 1 and a ceiling of 0.5 (-6 dB).
defaultMusicBus :: MusicBus
defaultMusicBus = MusicBus
    { musicCompressor = Just (Compressor (-18) 4 10 250)
    , musicSaturation = Just 0.3
    , musicTopHz = Just 6000
    , musicLevel = 1
    , musicCeiling = 0.5
    }

-- | The effects level ranges from zero to four. One leaves them unchanged.
data Effects = Effects
    { effectInstruments :: [Instrument]
    , effectTriggers :: [Trigger]
    , effectsLevel :: Double
    } deriving (Eq, Show)

-- | Play an instrument once, starting at exactly the given frame and released
-- when the hold time ends. Instruments are numbered from one in the order of
-- 'effectInstruments'. Each effect is driven by itself, and then its own level
-- (from zero to one) and pan apply after those of its instrument. Triggers are in
-- order of frame, and those sharing a frame claim free voices in list order.
data Trigger = Trigger
    { triggerFrame :: Word64
    , triggerInstrument :: Int
    , triggerKey :: Int
    , triggerVelocity :: Int
    , triggerLevel :: Double
    , triggerPan :: Double
    , triggerHoldMs :: Double
    } deriving (Eq, Show)

-- | The output, whether any of it had to be clamped to full scale, and how many
-- effects were skipped because every effect voice was busy.
data Rendering = Rendering
    { renderedAudio :: Audio
    , outputClamped :: Bool
    , skippedEffects :: Word64
    }

-- | Invalid fields, a score too long to count in frames, or failure to allocate
-- the prepared core.
newtype RenderError = RenderError String deriving (Eq, Show)
instance Exception RenderError

-- | The events of a score at a sample rate, in order, and its length in frames,
-- which is when its last track ends. Any rate that 'render' accepts will do.
--
-- Each frame is the nearest to the exact time, and the later of two that are
-- equally near. A score that ends beyond the last frame that a 'Word64' can hold
-- is an error.
scoreEvents :: Int -> Score -> Either RenderError ([Event], Word64)
scoreEvents rate score = do
    validateRate "sampleRate" rate
    maybe (Left (RenderError "the score is too long: it ends beyond the last frame at this sampleRate"))
        Right (eventsAt rate score)

data Core

-- An unsafe call holds up every other Haskell thread, so only calls that take a
-- short, fixed time are unsafe.
foreign import ccall safe "akous_create" cCreate
    :: CUInt -> Word64 -> CSize -> CSize -> CSize -> CSize -> CSize -> CSize -> CSize
    -> IO (Ptr Core)
foreign import ccall safe "akous_destroy" cDestroy :: Ptr Core -> IO ()
foreign import ccall safe "akous_instrument" cInstrument
    :: Ptr Core -> CSize -> CSize -> CSize -> CSize -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall safe "akous_oscillator" cOscillator
    :: Ptr Core -> CSize -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_noise" cNoise
    :: Ptr Core -> CSize -> CSize -> CInt -> CDouble -> IO ()
foreign import ccall safe "akous_sample" cSample
    :: Ptr Core -> CSize -> CSize -> CUInt -> CInt -> CDouble -> CSize -> CSize -> IO CInt
foreign import ccall unsafe "akous_lane" cLane
    :: Ptr Core -> CSize -> CSize -> CSize -> CDouble -> IO ()
foreign import ccall safe "akous_take" cTake
    :: Ptr Core -> CSize -> CSize -> CSize -> CUInt -> Ptr CFloat -> CSize -> IO CInt
foreign import ccall unsafe "akous_envelope" cEnvelope
    :: Ptr Core -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_filter" cFilter
    :: Ptr Core -> CSize -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_event" cEvent
    :: Ptr Core -> CSize -> Word64 -> CSize -> Word64 -> CInt -> CUInt -> CUInt -> IO ()
foreign import ccall unsafe "akous_trigger" cTrigger
    :: Ptr Core -> CSize -> Word64 -> CSize -> CUInt -> CUInt -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_join_group" cJoinGroup :: Ptr Core -> CSize -> CSize -> IO ()
foreign import ccall unsafe "akous_group_drive" cGroupDrive :: Ptr Core -> CSize -> CDouble -> IO ()
foreign import ccall unsafe "akous_group_compressor" cGroupCompressor
    :: Ptr Core -> CSize -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall safe "akous_group_reverb" cGroupReverb
    :: Ptr Core -> CSize -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_music_compressor" cMusicCompressor
    :: Ptr Core -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_music_softener" cMusicSoftener :: Ptr Core -> CDouble -> IO ()
foreign import ccall unsafe "akous_levels" cLevels
    :: Ptr Core -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_clamped" cClamped :: Ptr Core -> IO CInt
foreign import ccall unsafe "akous_skipped" cSkipped :: Ptr Core -> IO Word64
foreign import ccall safe "akous_prepare" cPrepare :: Ptr Core -> IO CInt
foreign import ccall safe "akous_render" cRender :: Ptr Core -> CSize -> Ptr CFloat -> IO ()

-- | Render the sum of the requested block lengths. Each length must be
-- positive; an empty list renders zero frames. All input is validated before
-- preparing the C core. A single core is retained across the blocks.
render :: RenderSettings -> Music -> Effects -> [Int] -> IO (Either RenderError Rendering)
render settings music effects blocks =
    case validate settings music effects blocks of
        Left err -> pure (Left err)
        Right frames ->
            catch (mapM_ checkAudio recordings >> Right <$> renderAudio frames) (pure . Left)
  where
    instruments = map channelInstrument (musicChannels music) ++ effectInstruments effects
    recordings = [recordingAudio take' | instrument <- instruments
                                       , sample <- instrumentSamples instrument, take' <- sampleTakes sample]
    -- Notes are numbered by their place in this list, and their noise depends on
    -- the number, so what makes no sound stays out of it.
    notes = filter (not . isControl . eventAction) (musicEvents music)
    isControl action = case action of
        ControlChange _ _ -> True
        _ -> False
    -- Long enough to need foldPieces, so not part of validate.
    checkAudio audio = do
        valid <- foldPieces (\ok piece -> ok && Vector.all (\x -> x >= -1 && x <= 1) piece) True audio
        unless valid (throwIO (RenderError "recordingAudio"))
    renderAudio frames =
        bracket create cDestroy $ \core -> do
            forM_ (zip [0..] instruments) $ uncurry (prepareInstrument core settings)
            prepareEvents core notes
            prepareMix core settings music effects
            requireAllocation (cPrepare core)
            buffer <- mallocForeignPtrArray (2 * frames)
            _ <- withForeignPtr buffer $ \samples ->
                foldM (renderBlock core) samples blocks
            clamped <- cClamped core
            Rendering (Audio (sampleRate settings) frames buffer) (clamped /= 0) <$> cSkipped core
    create = do
        core <- cCreate (fromIntegral (sampleRate settings))
                        (noiseSeed settings)
                        (fromIntegral (voiceCount settings))
                        (fromIntegral (effectVoiceCount settings))
                        (count (musicChannels music))
                        (count (effectInstruments effects))
                        (count (musicGroups music))
                        (count notes)
                        (count (effectTriggers effects))
        when (core == nullPtr) allocationError
        pure core
    count :: [a] -> CSize
    count = fromIntegral . length
    renderBlock core samples frames = do
        cRender core (fromIntegral frames) samples
        pure (samples `advancePtr` (2 * frames))

allocationError :: IO a
allocationError = throwIO (RenderError "core allocation failed")

requireAllocation :: IO CInt -> IO ()
requireAllocation action = action >>= \ok -> when (ok == 0) allocationError

prepareInstrument :: Ptr Core -> RenderSettings -> CSize -> Instrument -> IO ()
prepareInstrument core settings index instrument = do
    requireAllocation $
        cInstrument core index (fromIntegral (length (oscillators instrument)))
            (fromIntegral (length (noises instrument)))
            (fromIntegral (length (instrumentSamples instrument)))
            (realToFrac (instrumentDrive instrument))
            (realToFrac (instrumentLevel instrument))
            (realToFrac (instrumentPan instrument))
    forM_ (zip [0..] (oscillators instrument)) $ \(i, osc) ->
        requireAllocation $
            cOscillator core index i (fromIntegral (fromEnum (waveform osc)))
                (realToFrac (footage osc)) (realToFrac (detuneCents osc))
                (realToFrac (oscillatorLevel osc)) (realToFrac (oscillatorPan osc))
    forM_ (zip [0..] (noises instrument)) $ \(i, noise) ->
        cNoise core index i (fromIntegral (fromEnum (noiseColor noise))) (realToFrac (noiseLevel noise))
    forM_ (zip [0..] (instrumentSamples instrument)) $ uncurry (prepareSample core index)
    prepareEnvelope 0 (amplitudeEnvelope instrument)
    forM_ (ladderFilter instrument) $ \filt -> do
        prepareEnvelope 1 (filterEnvelope filt)
        cFilter core index (realToFrac (cutoffHz filt)) (realToFrac (resonance filt))
            (realToFrac (envelopeOctaves filt)) (realToFrac (velocityOctaves filt))
  where
    prepareEnvelope kind env =
        cEnvelope core index kind (frames (attackMs env)) (frames (decayMs env))
            (realToFrac (sustain env)) (frames (releaseMs env))
    frames = realToFrac . framesIn (sampleRate settings)

prepareSample :: Ptr Core -> CSize -> CSize -> Sample -> IO ()
prepareSample core instrument index sample = do
    requireAllocation $
        cSample core instrument index (fromIntegral (sampleKey sample))
            (fromBool (sampleFollowsPitch sample)) (realToFrac (sampleLevel sample))
            (fromIntegral (length (sampleLanes sample)))
            (fromIntegral (length (sampleTakes sample)))
    forM_ (zip [0..] (sampleLanes sample)) $ \(i, pan) ->
        cLane core instrument index i (realToFrac pan)
    forM_ (zip [0..] (sampleTakes sample)) $ \(i, Recording rate audio) ->
        requireAllocation $ Vector.unsafeWith audio $ \values ->
            cTake core instrument index i (fromIntegral rate) (castPtr values)
                (fromIntegral (Vector.length audio))

-- | Convert milliseconds to frames. Few whole numbers of frames are an exact
-- 'Double' in milliseconds, so a result as near to a whole number as the
-- rounding of the time can bring it is taken as that number.
framesIn :: Int -> Double -> Double
framesIn rate ms
    | abs (frames - fromInteger whole) * 2 ^ (51 :: Int) <= frames = fromInteger whole
    | otherwise = fromRational frames
  where
    frames = toRational ms * fromIntegral rate / 1000
    whole = round frames :: Integer

prepareMix :: Ptr Core -> RenderSettings -> Music -> Effects -> IO ()
prepareMix core settings music effects = do
    forM_ (zip [0..] (musicChannels music)) $ \(index, channel) ->
        forM_ (channelGroup channel) (cJoinGroup core index . fromIntegral)
    forM_ (zip [0..] (musicGroups music)) $ \(index, group) -> do
        forM_ (groupDrive group) (cGroupDrive core index . realToFrac)
        forM_ (groupCompressor group) (prepareCompressor (cGroupCompressor core index))
        forM_ (groupReverb group) $ \reverb ->
            requireAllocation $ cGroupReverb core index
                (realToFrac (reverbAmount reverb)) (realToFrac (reverbDecaySeconds reverb))
    forM_ (musicCompressor bus) (prepareCompressor (cMusicCompressor core))
    forM_ (musicTopHz bus) (cMusicSoftener core . realToFrac)
    cLevels core (maybe 0 realToFrac (musicSaturation bus)) (realToFrac (musicLevel bus))
        (realToFrac (musicCeiling bus)) (realToFrac (effectsLevel effects))
    forM_ (zip [0..] (effectTriggers effects)) $ \(index, trigger) ->
        cTrigger core index (triggerFrame trigger)
            (fromIntegral (triggerInstrument trigger - 1))
            (fromIntegral (triggerKey trigger)) (fromIntegral (triggerVelocity trigger))
            (realToFrac (triggerLevel trigger)) (realToFrac (triggerPan trigger))
            (wholeFrames (triggerHoldMs trigger))
  where
    bus = musicBus music
    frames = realToFrac . framesIn (sampleRate settings)
    wholeFrames ms = fromInteger (round (framesIn (sampleRate settings) ms))
    prepareCompressor send compressor =
        send (realToFrac (thresholdDb compressor)) (realToFrac (ratio compressor))
            (frames (compressorAttackMs compressor)) (frames (compressorReleaseMs compressor))

-- Pair note-offs with note-on IDs before rendering, even if the target will
-- already have been stolen. The render thread needs only scan its voice pool.
-- There are no controller changes among these events.
prepareEvents :: Ptr Core -> [Event] -> IO ()
prepareEvents core events = go Map.empty (zip [0..] events)
  where
    go _ [] = pure ()
    go held ((index, Event frame channel action) : rest) =
        case action of
            ControlChange _ _ -> go held rest
            NoteOn key velocity -> do
                let noteId = fromIntegral index + 1
                send index frame channel noteId 1 key velocity
                go (Map.alter (Just . maybe (Seq.singleton noteId) (Seq.|> noteId)) (channel, key) held) rest
            NoteOff key -> do
                let address = (channel, key)
                    queue = Map.findWithDefault Seq.empty address held
                case Seq.viewl queue of
                    Seq.EmptyL -> do
                        send index frame channel 0 0 key 0
                        go held rest
                    noteId Seq.:< remaining -> do
                        send index frame channel noteId 0 key 0
                        let next = if Seq.null remaining
                                then Map.delete address held
                                else Map.insert address remaining held
                        go next rest
    send index frame channel noteId kind key velocity =
        cEvent core index frame (fromIntegral (channel - 1)) noteId kind
            (fromIntegral key) (fromIntegral velocity)

validate :: RenderSettings -> Music -> Effects -> [Int] -> Either RenderError Int
validate settings music effects blocks = do
    validateRate "sampleRate" rate
    check "voiceCount" (voiceCount settings > 0)
    check "effectVoiceCount" (effectVoiceCount settings > 0)
    forM_ (musicChannels music) $ \channel -> do
        validateInstrument rate (channelInstrument channel)
        forM_ (channelGroup channel) $ \group ->
            check "channelGroup" (group >= 1 && group <= length (musicGroups music))
    forM_ (musicGroups music) $ \group -> do
        forM_ (groupDrive group) (range "groupDrive" 0 1)
        forM_ (groupCompressor group) (validateCompressor rate "groupCompressor")
        forM_ (groupReverb group) $ \reverb -> do
            range "reverbAmount" 0 1 (reverbAmount reverb)
            range "reverbDecaySeconds" 0.1 60 (reverbDecaySeconds reverb)
    validateMusicBus rate (musicBus music)
    _ <- foldM validateEvent 0 (musicEvents music)
    forM_ (effectInstruments effects) (validateInstrument rate)
    range "effectsLevel" 0 4 (effectsLevel effects)
    _ <- foldM validateTrigger 0 (effectTriggers effects)
    foldM addBlock 0 blocks
  where
    rate = sampleRate settings
    channels = length (musicChannels music)
    validateTrigger previous trigger = do
        check "triggerFrame (out of order)" (triggerFrame trigger >= previous)
        check "triggerInstrument" (triggerInstrument trigger >= 1
            && triggerInstrument trigger <= length (effectInstruments effects))
        check "triggerKey" (triggerKey trigger >= 0 && triggerKey trigger <= 127)
        check "triggerVelocity" (triggerVelocity trigger >= 0 && triggerVelocity trigger <= 127)
        range "triggerLevel" 0 1 (triggerLevel trigger)
        range "triggerPan" (-1) 1 (triggerPan trigger)
        validateTime rate "triggerHoldMs" (triggerHoldMs trigger)
        pure (triggerFrame trigger)
    validateEvent previous event = do
        check "eventFrame (out of order)" (eventFrame event >= previous)
        check "eventChannel" (eventChannel event >= 1 && eventChannel event <= channels)
        case eventAction event of
            NoteOn key velocity -> do
                check "key" (key >= 0 && key <= 127)
                check "velocity" (velocity >= 0 && velocity <= 127)
            NoteOff key -> check "key" (key >= 0 && key <= 127)
            ControlChange controller value -> do
                check "controller" (controller >= 0 && controller <= 127)
                check "value" (value >= 0 && value <= 127)
        pure (eventFrame event)
    addBlock total frames = do
        check "block length" (frames > 0 && frames <= maxFrames - total)
        pure (total + frames)
    maxFrames = maxBound `div` (2 * sizeOf (undefined :: CFloat))

validateMusicBus :: Int -> MusicBus -> Either RenderError ()
validateMusicBus rate bus = do
    forM_ (musicCompressor bus) (validateCompressor rate "musicCompressor")
    forM_ (musicSaturation bus) (range "musicSaturation" 0 1)
    forM_ (musicTopHz bus) $ \hz -> do
        range "musicTopHz" 20 20000 hz
        check "musicTopHz (Nyquist)" (hz < fromIntegral rate / 2)
    range "musicLevel" 0 4 (musicLevel bus)
    range "musicCeiling" 0 1 (musicCeiling bus)

validateCompressor :: Int -> String -> Compressor -> Either RenderError ()
validateCompressor rate field compressor = do
    range (field ++ ".thresholdDb") (-100) 0 (thresholdDb compressor)
    check (field ++ ".ratio") (finite (ratio compressor) && ratio compressor >= 1)
    validateTime rate (field ++ ".compressorAttackMs") (compressorAttackMs compressor)
    validateTime rate (field ++ ".compressorReleaseMs") (compressorReleaseMs compressor)

validateInstrument :: Int -> Instrument -> Either RenderError ()
validateInstrument rate instrument = do
    forM_ (oscillators instrument) $ \osc -> do
        check "footage" (finite (footage osc) && footage osc > 0)
        check "detuneCents" (finite (detuneCents osc))
        forM_ [0, 127 :: Int] $ \key -> do
            let pitch = 440 * 2 ** ((fromIntegral key - 69) / 12
                        + detuneCents osc / 1200 + 3 - logBase 2 (footage osc))
            check "footage/detuneCents (pitch)" (finite pitch && pitch > 0 && pitch / fromIntegral rate > 0)
        range "oscillatorLevel" 0 1 (oscillatorLevel osc)
        range "oscillatorPan" (-1) 1 (oscillatorPan osc)
    forM_ (noises instrument) (range "noiseLevel" 0 1 . noiseLevel)
    forM_ (instrumentSamples instrument) $ \sample -> do
        check "sampleKey" (sampleKey sample >= 0 && sampleKey sample <= 127)
        range "sampleLevel" 0 1 (sampleLevel sample)
        check "sampleLanes (none)" (not (null (sampleLanes sample)))
        forM_ (sampleLanes sample) (range "sampleLanes" (-1) 1)
        check "sampleTakes (none)" (not (null (sampleTakes sample)))
        forM_ (sampleTakes sample) $ \take' -> do
            validateRate "recordingRate" (recordingRate take')
            check "recordingAudio (empty)" (not (Vector.null (recordingAudio take')))
    validateEnvelope "amplitudeEnvelope" (amplitudeEnvelope instrument)
    forM_ (ladderFilter instrument) $ \filt -> do
        range "cutoffHz" 20 20000 (cutoffHz filt)
        check "cutoffHz (Nyquist)" (cutoffHz filt < fromIntegral rate / 2)
        range "resonance" 0 1 (resonance filt)
        check "envelopeOctaves" (finite (envelopeOctaves filt))
        check "velocityOctaves" (finite (velocityOctaves filt))
        validateEnvelope "filterEnvelope" (filterEnvelope filt)
    range "instrumentDrive" 0 1 (instrumentDrive instrument)
    range "instrumentLevel" 0 1 (instrumentLevel instrument)
    range "instrumentPan" (-1) 1 (instrumentPan instrument)
  where
    validateEnvelope field env = do
        time (field ++ ".attackMs") (attackMs env)
        time (field ++ ".decayMs") (decayMs env)
        range (field ++ ".sustain") 0 1 (sustain env)
        time (field ++ ".releaseMs") (releaseMs env)
    time = validateTime rate

validateRate :: String -> Int -> Either RenderError ()
validateRate field rate =
    check field (rate > 0 && toInteger rate <= toInteger (maxBound :: CUInt))

validateTime :: Int -> String -> Double -> Either RenderError ()
validateTime rate field ms = check field (finite ms && ms >= 0 && finite (framesIn rate ms))

range :: String -> Double -> Double -> Double -> Either RenderError ()
range field lo hi value = check field (finite value && value >= lo && value <= hi)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

check :: String -> Bool -> Either RenderError ()
check field valid = unless valid (Left (RenderError field))
