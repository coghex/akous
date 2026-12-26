-- | What can go wrong when a file is loaded.
module Akous.LoadError
    ( LoadError (..)
    , loadError
    , oneLine
    , unreadable
    , unlisted
    , isOrdinaryFile
    , readOrdinary
    ) where

import Control.Exception (Exception (..), try)
import Data.Char (GeneralCategory (..), generalCategory)
import Data.List (intercalate)
import GHC.IO.Device (IODeviceType (RegularFile))
import GHC.IO.Exception (IOException (..))
import System.Posix.Internals (fileType)

-- | Why a file could not be loaded. 'displayException' gives it as one readable
-- line.
data LoadError = LoadError
    { loadErrorFile :: FilePath
    , loadErrorLine :: Maybe Int
    -- ^ Counted from one, where the file is not valid TOML.
    , loadErrorField :: Maybe String
    -- ^ As it is named in the file, for example @filter.cutoff_hz@. An entry in a
    -- list is named by its position, counted from one: @oscillator 2: waveform@.
    , loadErrorTrack :: Maybe Int
    -- ^ The track of a score, counted from one, where the fault is inside one.
    , loadErrorOffset :: Maybe Int
    -- ^ Counted in bytes from zero: where the faulty part of a score begins, or
    -- where its file or track ended too soon.
    , loadErrorProblem :: String
    } deriving (Eq, Show)

instance Exception LoadError where
    displayException (LoadError file line field track offset problem) =
        oneLine $ intercalate ": " $
            [file] ++ ["line " ++ show n | Just n <- [line]] ++ [name | Just name <- [field]]
            ++ ["track " ++ show n | Just n <- [track]] ++ ["byte " ++ show n | Just n <- [offset]] ++ [problem]

-- | Escapes what would break the line or could not be printed. A file can have
-- almost any name.
oneLine :: String -> String
oneLine = concatMap printable
  where
    printable char
        | generalCategory char `elem` [Control, LineSeparator, ParagraphSeparator, Surrogate] = init (drop 1 (show char))
        | otherwise = [char]

-- | An error that names only the file and the problem.
loadError :: FilePath -> String -> LoadError
loadError file = LoadError file Nothing Nothing Nothing Nothing

unreadable :: FilePath -> IOException -> LoadError
unreadable = failed "cannot be read"

-- | The same for a folder whose files cannot be listed.
unlisted :: FilePath -> IOException -> LoadError
unlisted = failed "cannot be listed"

failed :: String -> FilePath -> IOException -> LoadError
failed problem file err = loadError file (problem ++ ": " ++ show err {ioe_location = "", ioe_filename = Nothing})

-- | Whether a path leads to an ordinary file, which it finds without opening it.
-- Throws an 'IOError' if the path leads nowhere.
isOrdinaryFile :: FilePath -> IO Bool
isOrdinaryFile path = (== RegularFile) <$> fileType path

-- | Read a file if it is an ordinary one. Opening a pipe or a device can wait or
-- have effects of its own, and reading it may never end.
readOrdinary :: (FilePath -> IO a) -> FilePath -> IO (Either LoadError a)
readOrdinary reader path = either (Left . unreadable path) id <$> try (isOrdinaryFile path >>= contents)
  where
    contents ordinary
        | ordinary = Right <$> reader path
        | otherwise = pure (Left (loadError path "is not an ordinary file"))
