-- | What can go wrong when a file is loaded.
module Akous.LoadError
    ( LoadError (..)
    , readWholeFile
    ) where

import Control.Exception (Exception (..), try)
import Data.Bifunctor (first)
import qualified Data.ByteString as Bytes
import Data.List (intercalate)
import GHC.IO.Exception (IOException (..))
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)

-- | Why a file could not be loaded. 'displayException' gives it as one readable
-- line.
data LoadError = LoadError
    { loadErrorFile :: FilePath
    , loadErrorTrack :: Maybe Int
    -- ^ The track of a score, counted from one, where the fault is inside one.
    , loadErrorOffset :: Maybe Int
    -- ^ Counted in bytes from zero: where the faulty part of a score begins, or
    -- where its file or track ended too soon.
    , loadErrorProblem :: String
    } deriving (Eq, Show)

instance Exception LoadError where
    displayException (LoadError file track offset problem) = intercalate ": " $
        [file] ++ ["track " ++ show n | Just n <- [track]] ++ ["byte " ++ show n | Just n <- [offset]] ++ [problem]

-- | Asking for the size refuses a device, which may never end.
readWholeFile :: FilePath -> IO (Either LoadError Bytes.ByteString)
readWholeFile path = first unreadable <$> try (withBinaryFile path ReadMode contents)
  where
    contents file = hFileSize file >>= Bytes.hGet file . fromInteger
    unreadable err = LoadError path Nothing Nothing
        ("cannot be read: " ++ show err {ioe_location = "", ioe_filename = Nothing})
