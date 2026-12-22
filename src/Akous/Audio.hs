-- | Rendered audio and writing it to a file.
module Akous.Audio
    ( Audio (..)
    , audioSamples
    , audioPeak
    , writeWav
    ) where

import Control.Monad (foldM, forM_, when)
import qualified Data.ByteString.Builder as Builder
import Data.Bits (shiftR)
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.C.Types (CFloat (..))
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Array (advancePtr, peekArray)
import Foreign.Storable (peekElemOff)
import System.IO (IOMode (WriteMode), withBinaryFile)

-- | Interleaved stereo samples, with storage owned by Haskell.
data Audio = Audio
    { audioRate :: !Int
    , audioFrames :: !Int
    , audioBuffer :: !(ForeignPtr CFloat)
    }

audioSamples :: Audio -> IO [Float]
audioSamples audio = readSamples audio 0 (2 * audioFrames audio)

readSamples :: Audio -> Int -> Int -> IO [Float]
readSamples audio start count = withForeignPtr (audioBuffer audio) $ \buffer ->
    map (\(CFloat value) -> value) <$> peekArray count (buffer `advancePtr` start)

-- | The highest absolute sample value, relative to full scale.
audioPeak :: Audio -> IO Float
audioPeak audio = withForeignPtr (audioBuffer audio) $ \buffer ->
    let louder peak i = do
            CFloat value <- peekElemOff buffer i
            pure $! max peak (abs value)
    in foldM louder 0 [0 .. 2 * audioFrames audio - 1]

-- | Write a 24-bit stereo WAV file, replacing any file already there. Throws an
-- 'IOError' if the file cannot be written or the audio is too long for one.
writeWav :: FilePath -> Audio -> IO ()
writeWav path audio = do
    when (max (36 + bytes) (rate * frameBytes) > toInteger (maxBound :: Word32)) $
        ioError (userError (path ++ ": too large for a WAV file"))
    withBinaryFile path WriteMode $ \file -> do
        Builder.hPutBuilder file header
        forM_ [0, chunk .. count - 1] $ \start -> do
            values <- readSamples audio start (min chunk (count - start))
            Builder.hPutBuilder file (foldMap sample24 values)
  where
    count = 2 * audioFrames audio
    chunk = 8192
    frameBytes = 6
    rate = toInteger (audioRate audio)
    bytes = toInteger (audioFrames audio) * frameBytes
    word32 = Builder.word32LE . fromInteger
    header = Builder.string7 "RIFF" <> word32 (36 + bytes) <> Builder.string7 "WAVEfmt "
        <> word32 16 <> Builder.word16LE 1 <> Builder.word16LE 2
        <> word32 rate <> word32 (rate * frameBytes)
        <> Builder.word16LE (fromInteger frameBytes) <> Builder.word16LE 24
        <> Builder.string7 "data" <> word32 bytes

-- Full scale is 2^23, which leaves the highest positive value one step short.
sample24 :: Float -> Builder.Builder
sample24 value =
    Builder.word16LE (fromIntegral scaled) <> Builder.int8 (fromIntegral (scaled `shiftR` 16))
  where
    scaled = min 8388607 (round (value * 8388608)) :: Int32
