-- | The command that writes stand-ins for the guitar recordings of the portfolio
-- piece. It never opens an audio device.
module Main (main) where

import Akous (Recording (..))
import Control.Exception (IOException, bracketOnError, try)
import Control.Monad (forM_, unless)
import qualified Data.ByteString.Builder as Builder
import Data.Bits (shiftR)
import Data.Int (Int32)
import qualified Data.Vector.Storable as Vector
import StandIn (chordTake)
import System.Directory
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFileWithDefaultPermissions)
import System.IO.Error (catchIOError, isDoesNotExistError)

main :: IO ()
main = getArgs >>= \arguments -> case arguments of
    [] -> standIns False
    ["--replace"] -> standIns True
    _ -> die usage

usage :: String
usage = "Usage: stand-ins [--replace]\n\n\
    \Write synthesized stand-ins for the guitar recordings to " ++ folder ++ ".\n\
    \A file that is there already is left as it is, unless --replace is given.\n\
    \Run it from the root of the repository. No sound is played."

piece, folder :: FilePath
piece = "portfolio/first-wall"
folder = piece ++ "/samples"

-- | The files by name, each with its seed and the keys that sound in it. The
-- instrument's guitar.toml names the same files.
recordings :: [(FilePath, Int, [Int])]
recordings =
    [ (name ++ "-" ++ show n ++ ".wav", 100 * root + n, keys)
    | (name, keys@(root : _)) <- chords, n <- [1 .. 6] ]
  where
    chords =
        [ ("a-minor", [45, 52, 57, 60, 64])
        , ("b-flat-major-7", [46, 53, 57, 62, 65])
        , ("g-minor-add-9", [43, 50, 55, 58, 62, 69])
        , ("f-major-7", [41, 48, 53, 57, 60, 64]) ]

standIns :: Bool -> IO ()
standIns replace = do
    here <- doesDirectoryExist piece
    unless here $ die ("stand-ins: there is no " ++ piece ++ " here. Run it from the root of the repository")
    result <- try $ do
        createDirectoryIfMissing False folder
        forM_ recordings $ \(name, seed, keys) -> do
            let path = folder </> name
            taken <- if replace then pure False else occupied path
            unless taken $ writeWhole path (chordTake (fromIntegral seed) (map frequency keys) seconds seconds)
            putStrLn ((if taken then "left " else "wrote ") ++ path)
    either (\problem -> die ("stand-ins: " ++ show (problem :: IOException))) pure result
  where
    frequency key = 440 * 2 ** ((fromIntegral key - 69) / 12)
    seconds = 8

-- | Whether anything has a path, a link that leads nowhere included.
occupied :: FilePath -> IO Bool
occupied path = (True <$ pathIsSymbolicLink path) `catchIOError` \problem ->
    if isDoesNotExistError problem then pure False else ioError problem

-- | Write a recording all at once, so that one cut short is never taken for whole.
writeWhole :: FilePath -> Recording -> IO ()
writeWhole path recording =
    bracketOnError (openBinaryTempFileWithDefaultPermissions folder "stand-in.tmp")
        (\(temporary, file) -> hClose file >> removeFile temporary) $ \(temporary, file) -> do
            Builder.hPutBuilder file (wav recording)
            hClose file
            renameFile temporary path

-- | A mono WAV file of 24 bits.
wav :: Recording -> Builder.Builder
wav (Recording rate audio) =
    Builder.string7 "RIFF" <> word32 (36 + bytes) <> Builder.string7 "WAVEfmt " <> word32 16
        <> word16 1 <> word16 1 <> word32 rate <> word32 (3 * rate) <> word16 3 <> word16 24
        <> Builder.string7 "data" <> word32 bytes <> Vector.foldr ((<>) . sample) mempty audio
  where
    bytes = 3 * Vector.length audio
    word32 = Builder.word32LE . fromIntegral
    word16 = Builder.word16LE . fromIntegral :: Int -> Builder.Builder
    sample value = Builder.word16LE (fromIntegral whole) <> Builder.int8 (fromIntegral (whole `shiftR` 16))
      where whole = round (value * 8388607) :: Int32
