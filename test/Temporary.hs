module Temporary (inTemporaryDirectory) where

import Control.Exception (bracket)
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (hClose, openTempFile)

inTemporaryDirectory :: (FilePath -> IO a) -> IO a
inTemporaryDirectory = bracket create removeDirectoryRecursive
  where
    create = do
        parent <- getTemporaryDirectory
        (path, handle) <- openTempFile parent "akous-test"
        hClose handle
        removeFile path
        createDirectory path
        pure path
