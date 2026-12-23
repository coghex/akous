{-# LANGUAGE OverloadedStrings #-}

-- | Reading a recording from a WAV file.
module Akous.WavFile (isOrdinaryFile, readWav) where

import Akous.Instrument (Recording (..))
import Control.Exception (Exception, throwIO, try)
import Control.Monad (forM_, when)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import qualified Data.ByteString.Unsafe as Bytes
import Data.Int (Int32)
import qualified Data.Vector.Storable as Vector
import qualified Data.Vector.Storable.Mutable as Mutable
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import GHC.IO.Device (IODeviceType (RegularFile))
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)
import System.Posix.Internals (fileType)

-- | What is wrong with a file.
newtype Problem = Problem String deriving Show
instance Exception Problem

refuse :: String -> IO a
refuse = throwIO . Problem

data Encoding = Int16 | Int24 | Float32

width :: Encoding -> Int
width encoding = case encoding of Int16 -> 2; Int24 -> 3; Float32 -> 4

-- | Whether a path leads to an ordinary file, which it finds without opening it.
-- Throws an 'IOError' if the path leads nowhere.
isOrdinaryFile :: FilePath -> IO Bool
isOrdinaryFile path = (== RegularFile) <$> fileType path

-- | Read a mono WAV file, or say what is wrong with it. Throws an 'IOError' if
-- it cannot be read. Other threads run while it works.
--
-- It must be an ordinary file, since opening a pipe or a device can wait or have
-- effects of its own.
readWav :: FilePath -> IO (Either String Recording)
readWav path = fmap (either (\(Problem problem) -> Left problem) Right) . try $
    withBinaryFile path ReadMode $ \file -> do
        size <- hFileSize file
        start <- Bytes.hGet file 12
        let (form, content) = (Bytes.take 4 start, Bytes.drop 8 start)
        when (form `elem` ["RF64", "RIFX"] && content == "WAVE") $
            refuse ("is an " ++ Text.unpack form ++ " file, and only RIFF WAV can be read")
        when (form /= "RIFF" || content /= "WAVE") $ refuse "is not a WAV file"
        readChunks file size

-- | Read the chunks up to the audio, and then the audio. Sizes and positions are
-- of any length, so that no number in a file can wrap.
readChunks :: Handle -> Integer -> IO Recording
readChunks file size = go (1 :: Int) 12 Nothing
  where
    go count position format = do
        when (count > 1000) $ refuse "has no audio among its first 1000 chunks"
        hSeek file AbsoluteSeek position
        header <- Bytes.hGet file 8
        when (Bytes.length header < 8) $ refuse "ends before its audio"
        let name = Bytes.take 4 header
            len = toInteger (little 4 4 header)
            body = position + 8
            left = size - body
            next = go (count + 1) (body + len + len `mod` 2)
        when (len > left) $ refuse ("ends too soon: its " ++ show (Text.unpack name)
            ++ " chunk declares " ++ show len ++ " bytes, and " ++ show left ++ " are left")
        case (name, format) of
            ("data", Nothing) -> refuse "has no \"fmt \" chunk before its audio"
            ("data", Just (rate, encoding)) -> do
                let (count', extra) = len `divMod` toInteger (width encoding)
                when (len == 0) $ refuse "has no audio"
                when (extra /= 0) $ refuse "ends its audio partway through a sample"
                when (count' > maxSamples) $ refuse
                    ("is too long: it has " ++ show count' ++ " samples, and the most is " ++ show maxSamples)
                Recording rate <$> readAudio file encoding (fromInteger count')
            ("fmt ", Just _) -> refuse "has a second \"fmt \" chunk before its audio"
            ("fmt ", Nothing) -> do
                found <- Bytes.hGet file (fromInteger (min 40 len)) >>= either refuse pure . readFormat
                next (Just found)
            _ -> next format

maxSamples :: Integer
maxSamples = 2 ^ (26 :: Int)

-- | The sample rate and encoding in the first 40 bytes of a format chunk, or as
-- many as it has.
readFormat :: Bytes.ByteString -> Either String (Int, Encoding)
readFormat chunk
    | Bytes.length chunk < 16 = short 16
    | tag == 0xfffe && Bytes.length chunk < 40 = short 40
    | tag == 0xfffe && field 16 2 < 22 =
        Left ("has a damaged \"fmt \" chunk: its extra size is " ++ show (field 16 2) ++ ", and the least is 22")
    | otherwise = do
        when (tag == 0xfffe && valid /= bits) $
            unsupported (show valid ++ "-bit samples in " ++ show bits ++ "-bit containers")
        encoding <- case (kind, bits) of
            (Just Whole, 16) -> Right Int16
            (Just Whole, 24) -> Right Int24
            (Just Real, 32) -> Right Float32
            (Just Whole, _) -> unsupported (show bits ++ "-bit integers")
            (Just Real, _) -> unsupported (show bits ++ "-bit float")
            (Nothing, _) | tag == 0xfffe -> unsupported "an extensible format that is neither PCM nor float"
                         | otherwise -> unsupported ("format " ++ show tag ++ ", which is compressed or unknown")
        when (channels /= 1) $ Left ("has " ++ show channels ++ " channels, and must have one")
        when (rate < 1 || rate > 384000) $
            Left ("has a sample rate of " ++ show rate ++ " Hz, and it must be from 1 to 384000")
        when (align /= width encoding) $
            Left ("has a block alignment of " ++ show align ++ ", and it must be " ++ show (width encoding))
        Right (rate, encoding)
  where
    field at count = little at count chunk
    (tag, channels, rate) = (field 0 2, field 2 2, field 4 4)
    (align, bits, valid) = (field 12 2, field 14 2, field 18 2)
    kind = case tag of
        1 -> Just Whole
        3 -> Just Real
        0xfffe | subtype == 1 : common -> Just Whole
               | subtype == 3 : common -> Just Real
        _ -> Nothing
    subtype = Bytes.unpack (Bytes.take 16 (Bytes.drop 24 chunk))
    common = [0, 0, 0, 0, 0, 0x10, 0, 0x80, 0, 0, 0xaa, 0, 0x38, 0x9b, 0x71]
    short least = Left ("has a \"fmt \" chunk of " ++ show (Bytes.length chunk)
        ++ " bytes, and the least is " ++ show (least :: Int))
    unsupported found = Left ("has " ++ found
        ++ ", and only 16-bit integers, 24-bit integers and 32-bit float can be read")

data Kind = Whole | Real

-- | An unsigned number of up to four bytes, the lowest first. The bytes must be
-- there.
little :: Int -> Int -> Bytes.ByteString -> Int
little at count bytes =
    sum [fromIntegral (Bytes.index bytes (at + i)) `shiftL` (8 * i) | i <- [0 .. count - 1]]

-- | Read a number of samples in short pieces. A loop that allocates nothing holds
-- up other threads until it ends, and reading each piece lets them in.
readAudio :: Handle -> Encoding -> Int -> IO (Vector.Vector Float)
readAudio file encoding count = do
    audio <- Mutable.unsafeNew count
    forM_ [0, piece .. count - 1] $ \start -> do
        let wanted = min piece (count - start)
        bytes <- Bytes.hGet file (wanted * width encoding)
        when (Bytes.length bytes < wanted * width encoding) $ refuse "ended while it was being read"
        let values = Vector.generate wanted (decode encoding bytes)
        forM_ (Vector.find (\x -> not (x >= -1 && x <= 1)) values) $ \x ->
            refuse ("has a value of " ++ show x ++ ", and each must be from -1 to 1")
        Vector.copy (Mutable.slice start wanted audio) values
    Vector.unsafeFreeze audio
  where
    piece = 65536

-- | One sample. It must be among the bytes.
decode :: Encoding -> Bytes.ByteString -> Int -> Float
decode encoding bytes index = case encoding of
    -- Shifted to the top of 32 bits and back, for the sign.
    Int16 -> whole 16 (byte 0 16 .|. byte 1 24) / 32768
    Int24 -> whole 8 (byte 0 8 .|. byte 1 16 .|. byte 2 24) / 8388608
    Float32 -> castWord32ToFloat (byte 0 0 .|. byte 1 8 .|. byte 2 16 .|. byte 3 24)
  where
    byte i up = fromIntegral (Bytes.unsafeIndex bytes (index * width encoding + i)) `shiftL` up :: Word32
    whole down word = fromIntegral ((fromIntegral word :: Int32) `shiftR` down) :: Float
