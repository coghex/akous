-- | The parts of the C core that play live, as @akous_engine.h@ and @akous_output.h@
-- describe them.
module Akous.Engine
    ( Material
    , Performance
    , createPerformance
    , destroyPerformance
    , CoreEffect
    , Voices
    , createVoices
    , destroyVoices
    , Cue
    , createCue
    , destroyCue
    , cueMemory
    , Engine
    , newEngine
    , performanceLimit
    , Kind (..)
    , send
    , collect
    , MusicState (..)
    , Now (..)
    , Report (..)
    , report
    , carriedOut
    , Call
    , newCall
    , sendCall
    , Effects (..)
    , effectsInUse
    , clock
    , renderEngine
    , Output
    , Cards
    , newOutput
    , outputRate
    , startOutput
    , closeOutput
    , outputProblem
    ) where

import Akous.RenderError (allocationError)
import Control.Monad (unless)
import Data.Word (Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..), CSize (..), CUInt (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekElemOff, pokeByteOff)

data Material
data Performance
-- | What one effect plays.
data CoreEffect
-- | Those of all effects together.
data Voices
-- | What some voices need to play one effect.
data Cue
-- | A trigger.
data Call
data Engine
data Output
-- | How to look for a sound card. The null pointer is the usual way.
data Cards

-- An unsafe call holds up every other Haskell thread, so only calls that take a
-- short, fixed time are unsafe.
foreign import ccall safe "akous_performance_create" cPerformance
    :: Ptr Material -> CSize -> Word64 -> CInt -> IO (Ptr Performance)
foreign import ccall safe "akous_performance_destroy" destroyPerformance :: Ptr Performance -> IO ()
foreign import ccall safe "akous_effects_create" cVoices :: Word64 -> CSize -> CDouble -> IO (Ptr Voices)
foreign import ccall safe "akous_effects_destroy" destroyVoices :: Ptr Voices -> IO ()
-- | A cue for an effect, or the null pointer. The voices are not changed, and may play others.
foreign import ccall safe "akous_cue_create" createCue :: Ptr Voices -> Ptr CoreEffect -> IO (Ptr Cue)
foreign import ccall safe "akous_cue_destroy" destroyCue :: Ptr Cue -> IO ()
foreign import ccall safe "akous_cue_memory" cCueMemory :: Ptr Cue -> IO CSize
foreign import ccall unsafe "akous_engine_size" cEngineSize :: CSize -> IO CSize
foreign import ccall unsafe "akous_engine_prepare" cEnginePrepare :: Ptr Engine -> CUInt -> Ptr Voices -> CSize -> IO ()
foreign import ccall unsafe "akous_engine_trigger" cTrigger :: Ptr Engine -> Ptr Call -> IO Word64
foreign import ccall unsafe "akous_engine_effects" cEffects :: Ptr Engine -> Ptr Word64 -> Ptr CSize -> IO Word64
foreign import ccall unsafe "akous_engine_limit" cLimit :: IO CSize
foreign import ccall unsafe "akous_engine_send" cSend
    :: Ptr Engine -> Word64 -> CInt -> Ptr Performance -> Word64 -> CDouble -> Word64 -> IO CInt
foreign import ccall unsafe "akous_engine_collect" collect :: Ptr Engine -> IO (Ptr Performance)
-- | The number of the last request that is carried out, which rises as soon as it is.
foreign import ccall unsafe "akous_engine_carried" carriedOut :: Ptr Engine -> IO Word64
-- | The time, for 'send'.
foreign import ccall unsafe "akous_now" clock :: IO Word64
foreign import ccall unsafe "akous_engine_report" cReport :: Ptr Engine -> Ptr Word64 -> IO ()
foreign import ccall safe "akous_engine_render" cEngineRender :: Ptr Engine -> CSize -> Ptr CFloat -> IO ()
foreign import ccall unsafe "akous_output_size" cOutputSize :: IO CSize
foreign import ccall safe "akous_output_open" cOutputOpen :: Ptr Output -> CInt -> Ptr Cards -> IO ()
foreign import ccall unsafe "akous_output_rate" cOutputRate :: Ptr Output -> IO CUInt
foreign import ccall safe "akous_output_start" cOutputStart :: Ptr Output -> Ptr Engine -> IO CInt
foreign import ccall safe "akous_output_close" closeOutput :: Ptr Output -> IO ()
foreign import ccall unsafe "akous_output_problem" cOutputProblem :: Ptr Output -> IO CString

-- | A performance that waits at a frame, with a number of voices, or the null pointer.
createPerformance :: Ptr Material -> Int -> Word64 -> IO (Ptr Performance)
createPerformance material voices frame = cPerformance material (fromIntegral voices) frame 0

-- | A number of voices for effects, with a seed and a level, or the null pointer.
createVoices :: Word64 -> Int -> Double -> IO (Ptr Voices)
createVoices seed number level = cVoices seed (fromIntegral number) (CDouble level)

-- | About how many bytes a cue and its effect take.
cueMemory :: Ptr Cue -> IO Int
cueMemory cue = fromIntegral <$> cCueMemory cue

-- | An engine at a rate, in memory that is freed when Haskell no longer refers to it. It plays
-- effects with these voices, of which there are so many.
newEngine :: Int -> Ptr Voices -> Int -> IO (ForeignPtr Engine)
newEngine rate effects number = do
    engine <- cEngineSize (fromIntegral number) >>= mallocForeignPtrBytes . fromIntegral
    withForeignPtr engine $ \new -> cEnginePrepare new (fromIntegral rate) effects (fromIntegral number)
    pure engine

-- | A trigger with its level and pan, which are in their ranges, and its time.
newCall :: Ptr Cue -> Double -> Double -> Word64 -> IO (ForeignPtr Call)
newCall cue level pan time = do
    call <- mallocForeignPtrBytes 32
    withForeignPtr call $ \new -> do
        pokeByteOff new 0 cue
        pokeByteOff new 8 (CDouble level)
        pokeByteOff new 16 (CDouble pan)
        pokeByteOff new 24 time
    pure call

-- | Put a trigger in the queue for them, from any thread. Gives its number, or nothing if the
-- queue is full. The call and its cue must stay for as long as they are in use.
sendCall :: Ptr Engine -> Ptr Call -> IO (Maybe Word64)
sendCall engine call = (\number -> if number == 0 then Nothing else Just number) <$> cTrigger engine call

-- | The triggers that are in use: all with a number above that of the last one that was carried
-- out, and those that a voice still plays.
data Effects = Effects {lastTriggered :: !Word64, stillPlaying :: ![Word64]}

-- | What is in use now, with a number of voices for effects.
effectsInUse :: Ptr Engine -> Int -> IO Effects
effectsInUse engine number = allocaArray number $ \playing -> alloca $ \count -> do
    triggered <- cEffects engine playing count
    found <- peek count
    Effects triggered <$> peekArray (fromIntegral found) playing

-- | The most performances that can have been sent and not yet collected.
performanceLimit :: IO Int
performanceLimit = fromIntegral <$> cLimit

-- | What a request asks for, in the order of @akous_engine.h@.
data Kind = DoNothing | DoPlay | DoPause | DoResume | DoStop | DoSeek | DoSetLevel | DoSetEffectsLevel
    deriving (Eq, Show, Enum)

-- | Send a request with its number, its performance or the null pointer, its frame or
-- length, its level and its time. Gives 'False' if the queue is full.
send :: Ptr Engine -> Word64 -> Kind -> Ptr Performance -> Word64 -> Double -> Word64 -> IO Bool
send engine number kind performance frame level time =
    (/= 0) <$> cSend engine number (fromIntegral (fromEnum kind)) performance frame (CDouble level) time

-- | What the current track does. It is 'Stopped' too while there is none.
data MusicState = Stopped | Playing | Paused | Finished
    deriving (Eq, Show, Enum)

-- | The current track, if there is one, with its position and length in frames.
data Now = NoTrack | Now !MusicState !Word64 !Word64
    deriving (Eq, Show)

-- | What the audio thread has come to at the end of a block.
data Report = Report
    { reportCarried :: !Word64
    -- ^ The number of the last request that it had carried out then.
    , reportNow :: !Now
    , reportSkipped :: !Word64
    -- ^ How many effects have been skipped so far.
    , reportNumber :: !Word64
    -- ^ This rises with every block.
    } deriving (Eq, Show)

report :: Ptr Engine -> IO Report
report engine = allocaArray 6 $ \values -> do
    cReport engine values
    carried <- peekElemOff values 0
    state <- peekElemOff values 1
    now <- Now (toEnum (max 0 (fromIntegral state - 1))) <$> peekElemOff values 2 <*> peekElemOff values 3
    Report carried (if state == 0 then NoTrack else now) <$> peekElemOff values 4 <*> peekElemOff values 5

-- | Carry out what is in the queue and write the next frames. Only the audio thread does.
renderEngine :: Ptr Engine -> Int -> Ptr CFloat -> IO ()
renderEngine engine frames = cEngineRender engine (fromIntegral frames)

-- | Open the sound card if one is wanted. The memory is freed when Haskell no longer
-- refers to it, and must stay until after 'closeOutput'.
newOutput :: Bool -> Ptr Cards -> IO (ForeignPtr Output)
newOutput wanted cards = do
    output <- cOutputSize >>= mallocForeignPtrBytes . fromIntegral
    withForeignPtr output $ \opened -> cOutputOpen opened (fromBool wanted) cards
    pure output

outputRate :: Ptr Output -> IO Int
outputRate output = fromIntegral <$> cOutputRate output

startOutput :: Ptr Output -> Ptr Engine -> IO ()
startOutput output engine = do
    started <- cOutputStart output engine
    unless (started /= 0) allocationError

-- | Why there is no sound card though one was wanted.
outputProblem :: Ptr Output -> IO (Maybe String)
outputProblem output = do
    problem <- cOutputProblem output
    if problem == nullPtr then pure Nothing else Just <$> peekCString problem
