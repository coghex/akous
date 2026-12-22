-- | What can go wrong when a file is loaded.
module Akous.LoadError
    ( LoadError (..)
    , loadError
    , unreadable
    ) where

import Control.Exception (Exception (..))
import Data.Char (GeneralCategory (..), generalCategory)
import Data.List (intercalate)
import GHC.IO.Exception (IOException (..))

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
        concatMap printable $ intercalate ": " $
            [file] ++ ["line " ++ show n | Just n <- [line]] ++ [name | Just name <- [field]]
            ++ ["track " ++ show n | Just n <- [track]] ++ ["byte " ++ show n | Just n <- [offset]] ++ [problem]

-- | Escapes what would break the line or could not be printed. A file can have
-- almost any name.
printable :: Char -> String
printable char
    | generalCategory char `elem` [Control, LineSeparator, ParagraphSeparator, Surrogate] = init (drop 1 (show char))
    | otherwise = [char]

-- | An error that names only the file and the problem.
loadError :: FilePath -> String -> LoadError
loadError file = LoadError file Nothing Nothing Nothing Nothing

unreadable :: FilePath -> IOException -> LoadError
unreadable file err =
    loadError file ("cannot be read: " ++ show err {ioe_location = "", ioe_filename = Nothing})
