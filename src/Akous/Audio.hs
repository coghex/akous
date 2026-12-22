-- | Rendered audio and writing it to a file.
module Akous.Audio
    ( Audio (..)
    , audioSamples
    , audioPeak
    , foldPieces
    , writeWav
    ) where

import Control.Concurrent (yield)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import qualified Data.ByteString.Builder as Builder
import Data.Bits (shiftR)
import Data.Int (Int32)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word32)
import Foreign.C.Types (CFloat (..))
import Foreign.ForeignPtr (ForeignPtr, castForeignPtr, withForeignPtr)
import Foreign.Marshal.Array (advancePtr, peekArray)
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
audioPeak audio = foldPieces (Vector.foldl' (\peak value -> max peak (abs value))) 0
    (Vector.unsafeFromForeignPtr0 (castForeignPtr (audioBuffer audio)) (2 * audioFrames audio))

-- | Fold over audio in short pieces, letting other threads run between them. A
-- loop that allocates nothing would hold them up until it ended.
foldPieces :: (a -> Vector.Vector Float -> a) -> a -> Vector.Vector Float -> IO a
foldPieces step result audio
    | Vector.null audio = pure result
    | otherwise = do
        let (piece, rest) = Vector.splitAt 65536 audio
        next <- evaluate (step result piece)
        yield
        foldPieces step next rest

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
            yield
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
