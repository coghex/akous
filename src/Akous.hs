-- | Prepare synthesized instruments and render timed notes to stereo memory.
module Akous
    ( RenderSettings (..)
    , Instrument (..)
    , Oscillator (..)
    , Waveform (..)
    , Noise (..)
    , NoiseColor (..)
    , Envelope (..)
    , LadderFilter (..)
    , Event (..)
    , Note (..)
    , Audio
    , audioFrames
    , audioSamples
    , RenderError (..)
    , render
    ) where

import Control.Exception (Exception, bracket, catch, throwIO)
import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..), CSize (..), CUInt (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (sizeOf)

data RenderSettings = RenderSettings
    { sampleRate :: Int
    , voiceCount :: Int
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
-- Zero drive bypasses saturation. The filter is optional.
data Instrument = Instrument
    { oscillators :: [Oscillator]
    , noises :: [Noise]
    , ladderFilter :: Maybe LadderFilter
    , amplitudeEnvelope :: Envelope
    , instrumentDrive :: Double
    , instrumentLevel :: Double
    , instrumentPan :: Double
    } deriving (Eq, Show)

-- | Keys and note-on velocities range from 0 to 127.
data Note = NoteOn Int Int | NoteOff Int deriving (Eq, Show)

-- | Frame zero is the first sample; channels are numbered from one in the
-- order of the supplied instruments. Events at one frame follow list order.
data Event = Event
    { eventFrame :: Word64
    , eventChannel :: Int
    , eventNote :: Note
    } deriving (Eq, Show)

-- | Interleaved stereo samples, with storage owned by Haskell.
data Audio = Audio !Int !(ForeignPtr CFloat)

audioFrames :: Audio -> Int
audioFrames (Audio frames _) = frames

audioSamples :: Audio -> IO [Float]
audioSamples (Audio frames buffer) = withForeignPtr buffer $ \samples ->
    map (\(CFloat value) -> value) <$> peekArray (2 * frames) samples

-- | Invalid fields or failure to allocate the prepared core.
newtype RenderError = RenderError String deriving (Eq, Show)
instance Exception RenderError

data Core

foreign import ccall unsafe "akous_create" cCreate
    :: CUInt -> CSize -> Word64 -> CSize -> CSize -> IO (Ptr Core)
foreign import ccall unsafe "akous_destroy" cDestroy :: Ptr Core -> IO ()
foreign import ccall unsafe "akous_instrument" cInstrument
    :: Ptr Core -> CSize -> CSize -> CSize -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_oscillator" cOscillator
    :: Ptr Core -> CSize -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_noise" cNoise
    :: Ptr Core -> CSize -> CSize -> CInt -> CDouble -> IO ()
foreign import ccall unsafe "akous_envelope" cEnvelope
    :: Ptr Core -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_filter" cFilter
    :: Ptr Core -> CSize -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_event" cEvent
    :: Ptr Core -> CSize -> Word64 -> CSize -> Word64 -> CInt -> CUInt -> CUInt -> IO ()
foreign import ccall unsafe "akous_prepare" cPrepare :: Ptr Core -> IO CInt
foreign import ccall safe "akous_render" cRender :: Ptr Core -> CSize -> Ptr CFloat -> IO ()

-- | Render the sum of the requested block lengths. Each length must be
-- positive; an empty list renders zero frames. All input is validated before
-- preparing the C core. A single core is retained across the blocks.
render :: RenderSettings -> [Instrument] -> [Event] -> [Int] -> IO (Either RenderError Audio)
render settings instruments events blocks =
    case validate settings instruments events blocks of
        Left err -> pure (Left err)
        Right frames ->
            catch (Right <$> renderAudio frames) (pure . Left)
  where
    renderAudio frames =
        bracket create cDestroy $ \core -> do
            forM_ (zip [0..] instruments) $ uncurry (prepareInstrument core settings)
            prepareEvents core events
            requireAllocation (cPrepare core)
            buffer <- mallocForeignPtrArray (2 * frames)
            _ <- withForeignPtr buffer $ \samples ->
                foldM (renderBlock core) samples blocks
            pure (Audio frames buffer)
    create = do
        core <- cCreate (fromIntegral (sampleRate settings))
                        (fromIntegral (voiceCount settings))
                        (noiseSeed settings)
                        (fromIntegral (length instruments))
                        (fromIntegral (length events))
        when (core == nullPtr) allocationError
        pure core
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
    prepareEnvelope 0 (amplitudeEnvelope instrument)
    forM_ (ladderFilter instrument) $ \filt -> do
        prepareEnvelope 1 (filterEnvelope filt)
        cFilter core index (realToFrac (cutoffHz filt)) (realToFrac (resonance filt))
            (realToFrac (envelopeOctaves filt)) (realToFrac (velocityOctaves filt))
  where
    prepareEnvelope kind env =
        cEnvelope core index kind (frames (attackMs env)) (frames (decayMs env))
            (realToFrac (sustain env)) (frames (releaseMs env))
    frames ms = realToFrac (ms * (fromIntegral (sampleRate settings) / 1000))

-- Pair note-offs with note-on IDs before rendering, even if the target will
-- already have been stolen. The render thread needs only scan its voice pool.
prepareEvents :: Ptr Core -> [Event] -> IO ()
prepareEvents core events = go Map.empty (zip [0..] events)
  where
    go _ [] = pure ()
    go held ((index, Event frame channel note) : rest) =
        case note of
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

validate :: RenderSettings -> [Instrument] -> [Event] -> [Int] -> Either RenderError Int
validate settings instruments events blocks = do
    check "sampleRate" (sampleRate settings > 0 && toInteger (sampleRate settings) <= toInteger (maxBound :: CUInt))
    check "voiceCount" (voiceCount settings > 0)
    forM_ instruments (validateInstrument (sampleRate settings))
    _ <- foldM validateEvent 0 events
    foldM addBlock 0 blocks
  where
    channels = length instruments
    validateEvent previous event = do
        check "eventFrame (out of order)" (eventFrame event >= previous)
        check "eventChannel" (eventChannel event >= 1 && eventChannel event <= channels)
        case eventNote event of
            NoteOn key velocity -> do
                check "key" (key >= 0 && key <= 127)
                check "velocity" (velocity >= 0 && velocity <= 127)
            NoteOff key -> check "key" (key >= 0 && key <= 127)
        pure (eventFrame event)
    addBlock total frames = do
        check "block length" (frames > 0 && frames <= maxFrames - total)
        pure (total + frames)
    maxFrames = maxBound `div` (2 * sizeOf (undefined :: CFloat))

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
    time field ms = check field (finite ms && ms >= 0 && finite (ms * (fromIntegral rate / 1000)))

range :: String -> Double -> Double -> Double -> Either RenderError ()
range field lo hi value = check field (finite value && value >= lo && value <= hi)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

check :: String -> Bool -> Either RenderError ()
check field valid = unless valid (Left (RenderError field))
