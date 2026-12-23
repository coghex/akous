-- | Renders a track through the engine that plays live, with requests at fixed times, and
-- measures how long its blocks take. It opens no audio device.
module Main (main) where

import Akous
import Akous.Engine (Engine, Report (..), renderEngine, report)
import Akous.Live (Driver (..), Means (..), usualMeans, withAkousBy)
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (displayException)
import Control.Monad (forM, forM_, replicateM_, unless, void)
import qualified Data.ByteString.Builder as Builder
import Data.IORef (modifyIORef', newIORef, readIORef)
import Foreign.C.Types (CFloat (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr, peekArray)
import Foreign.Ptr (Ptr)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (LineBuffering), Handle, IOMode (WriteMode), hSetBuffering, stdout, withBinaryFile)
import Text.Printf (printf)

rate, block :: Int
rate = 48000
-- 10 ms.
block = 480

-- | When each request comes, in seconds from the start, and what it is. The track needs to be
-- longer than 62 seconds.
timeline :: Prepared -> [(Int, String, Akous -> IO Accepted)]
timeline track =
    [ (0, "play", (`play` track))
    , (10, "pause", pause)
    , (13, "resume", resume)
    , (20, "seek to 60 seconds", (`seek` 60))
    , (30, "level 0.25", (`setMusicLevel` 0.25))
    , (35, "level 1", (`setMusicLevel` 1))
    , (40, "play from the beginning, over what sounds", (`play` track))
    , (50, "stop", stop)
    ]

ending :: Int
ending = 52

main :: IO ()
main = hSetBuffering stdout LineBuffering >> getArgs >>= \arguments -> case arguments of
    [path, output] -> do
        track <- loadTrack path >>= either (die . displayException) pure
        started <- newEmptyMVar
        let driver = Driver rate (putMVar started) (pure ()) (pure Nothing)
        withAkousBy usualMeans {openDriver = const (pure driver)} defaultSettings {settingsOutput = Silence} $ \akous -> do
            engine <- takeMVar started
            prepared <- prepareTrack akous track >>= either (die . show) pure
            rehearse akous engine prepared output
    _ -> die "Usage: rehearsal TRACK OUTPUT.wav\n\nThe track must be longer than 62 seconds."

rehearse :: Akous -> Ptr Engine -> Prepared -> FilePath -> IO ()
rehearse akous engine track output = do
    asked <- newIORef 0
    let request wanted = do
            accepted <- wanted akous
            unless (accepted == Accepted) (die "a request was refused")
            modifyIORef' asked (+ 1)
        -- No time goes by for the music until everything has been carried out.
        settle target = do
            number <- readIORef asked
            renderEngine engine 0 target
            carried <- reportCarried <$> report engine
            unless (carried >= number) (threadDelay 100 >> settle target)
        at target wanted = request wanted >> settle target
        -- The processor time of each block, in microseconds.
        timed :: Int -> Ptr CFloat -> IO [Double]
        timed count target = forM [1 .. count] $ \_ -> do
            start <- getCPUTime
            renderEngine engine block target
            finish <- getCPUTime
            pure $! fromIntegral (finish - start) / 1e6

    recording <- mallocForeignPtrArray (2 * rate * ending) :: IO (ForeignPtr CFloat)
    withForeignPtr recording $ \samples -> do
        forM_ [0 .. ending * 100 - 1] $ \index -> do
            let target = samples `advancePtr` (2 * block * index)
            forM_ [entry | entry@(second, _, _) <- timeline track, second * 100 == index] $ \(second, name, wanted) -> do
                printf "%2d s: %s\n" second name
                at target wanted
            renderEngine engine block target
        withBinaryFile output WriteMode (writeFloats samples)
    printf "%2d s: end of %s\n\n" ending output

    scratch <- mallocForeignPtrArray (2 * block) :: IO (ForeignPtr CFloat)
    withForeignPtr scratch $ \target -> do
        total <- (at target (`play` track) >>) $ statusLength <$> status akous
        alone <- timed (min 12000 (floor (total * 100))) target
        summary "alone, all of the track" alone
            -- For 50 ms after four seeks, five play at once.
        crowded <- forM [0 .. 59] $ \n -> do
            forM_ [0 .. 3] $ \k -> request (`seek` (total * (n + k / 4) / 62))
            settle target
            times <- timed 5 target
            times <$ replicateM_ 10 (renderEngine engine block target)
        summary "with four that fade" (concat crowded)
        at target (`seek` (total / 2))
        void (timed 500 target)
        at target pause
        summary "in the first second of a pause" =<< timed 100 target
        replicateM_ 5900 (renderEngine engine block target)
        summary "a minute after the pause" =<< timed 100 target

summary :: String -> [Double] -> IO ()
summary name times = printf "10 ms blocks %s: average %.0f us, longest %.0f us, of %d\n" name
    (foldl' (+) 0 times / fromIntegral (length times)) (foldl' max 0 times) (length times)

-- | A 32-bit float WAV file with everything that was rendered.
writeFloats :: Ptr CFloat -> Handle -> IO ()
writeFloats samples file = do
    let bytes = 8 * rate * ending
        word = Builder.word32LE . fromIntegral
        half = Builder.word16LE
    Builder.hPutBuilder file $ mconcat
        [ Builder.string7 "RIFF", word (36 + bytes), Builder.string7 "WAVEfmt ", word (16 :: Int), half 3, half 2
        , word rate, word (8 * rate), half 8, half 32, Builder.string7 "data", word bytes ]
    forM_ [0 .. ending - 1] $ \second -> do
        values <- peekArray (2 * rate) (samples `advancePtr` (2 * rate * second))
        Builder.hPutBuilder file (foldMap (\(CFloat value) -> Builder.floatLE value) values)
