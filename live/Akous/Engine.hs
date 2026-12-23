-- | The parts of the C core that play live, as @akous_engine.h@ and @akous_output.h@
-- describe them.
module Akous.Engine
    ( Material
    , Performance
    , createPerformance
    , destroyPerformance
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
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekElemOff)

data Material
data Performance
data Engine
data Output
-- | How to look for a sound card. The null pointer is the usual way.
data Cards

-- An unsafe call holds up every other Haskell thread, so only calls that take a
-- short, fixed time are unsafe.
foreign import ccall safe "akous_performance_create" cPerformance
    :: Ptr Material -> CSize -> Word64 -> CInt -> IO (Ptr Performance)
foreign import ccall safe "akous_performance_destroy" destroyPerformance :: Ptr Performance -> IO ()
foreign import ccall unsafe "akous_engine_size" cEngineSize :: IO CSize
foreign import ccall unsafe "akous_engine_prepare" cEnginePrepare :: Ptr Engine -> CUInt -> IO ()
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

-- | An engine at a rate, in memory that is freed when Haskell no longer refers to it.
newEngine :: Int -> IO (ForeignPtr Engine)
newEngine rate = do
    engine <- cEngineSize >>= mallocForeignPtrBytes . fromIntegral
    withForeignPtr engine (`cEnginePrepare` fromIntegral rate)
    pure engine

-- | The most performances that can have been sent and not yet collected.
performanceLimit :: IO Int
performanceLimit = fromIntegral <$> cLimit

-- | What a request asks for, in the order of @akous_engine.h@.
data Kind = DoNothing | DoPlay | DoPause | DoResume | DoStop | DoSeek | DoSetLevel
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
    , reportNumber :: !Word64
    -- ^ This rises with every block.
    } deriving (Eq, Show)

report :: Ptr Engine -> IO Report
report engine = allocaArray 5 $ \values -> do
    cReport engine values
    carried <- peekElemOff values 0
    state <- peekElemOff values 1
    now <- Now (toEnum (max 0 (fromIntegral state - 1))) <$> peekElemOff values 2 <*> peekElemOff values 3
    Report carried (if state == 0 then NoTrack else now) <$> peekElemOff values 4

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
