-- | Writing a file without taking the place of one that is there.
module Placing (provide, place) where

import Control.Exception (bracket, bracketOnError, finally)
import qualified Data.ByteString.Builder as Builder
import Foreign.C (throwErrnoPathIfMinus1_)
import System.Directory
import System.FilePath (takeDirectory)
import System.IO (Handle, hClose, openBinaryTempFileWithDefaultPermissions)
import System.IO.Error (catchIOError, isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Internals (c_link, withFilePath)

-- | Make a file and put it at a path, and say whether it is there now. Unless it may
-- replace, what has the path already is left, a link that leads nowhere included. Then
-- the file is not made, if that was there from the start.
provide :: Bool -> FilePath -> IO Builder.Builder -> IO Bool
provide replace path make = do
    taken <- if replace then pure False else occupied
    if taken then pure False else make >>= place replace path
  where
    occupied = (True <$ pathIsSymbolicLink path) `catchIOError` \problem ->
        if isDoesNotExistError problem then pure False else ioError problem

-- | Put a file at a path in one step, once it is whole, and say whether it is there.
-- Unless it may replace, that step fails if anything has the path at that moment. Where
-- there are no hard links it is an error, whatever has the path.
place :: Bool -> FilePath -> Builder.Builder -> IO Bool
place replace path contents
    | replace = bracketOnError create discard $ \new -> True <$ (write new >> renameFile (fst new) path)
    | otherwise = bracket create discard $ \new -> write new >> link (fst new)
  where
    create = openBinaryTempFileWithDefaultPermissions (takeDirectory path) "stand-in.tmp"
    write (_, file) = Builder.hPutBuilder file contents >> hClose file
    -- Closing fails too when the disk is full.
    discard :: (FilePath, Handle) -> IO ()
    discard (temporary, file) = hClose file `finally` removeFile temporary
    link temporary = (True <$ linked) `catchIOError` \problem ->
        if isAlreadyExistsError problem then pure False else ioError problem
      where
        linked = withFilePath temporary $ \from -> withFilePath path $ \to ->
            throwErrnoPathIfMinus1_ "cannot make a hard link" path (c_link from to)
