-- | What a new file must not take the place of.
module Replacing (obstacle) where

import Control.Monad (filterM)
import Data.List (nub)
import Foreign (allocaBytes)
import Foreign.C (Errno (..), eNOENT, throwErrnoPathIfMinus1_)
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath, listDirectory, pathIsSymbolicLink)
import System.FilePath (takeDirectory, takeFileName)
import System.IO.Error (catchIOError)
import System.Posix.Internals (c_stat, s_isdir, sizeof_stat, st_dev, st_ino, st_mode, withFilePath)
import System.Posix.Types (CDev, CIno)

-- | What a file cannot be put at a path for, if anything: a folder or one of some
-- files is there, or a link that leads to one. The files are those that the named thing was
-- loaded from. Paths cannot answer this by themselves, since one folder can have several
-- that no link explains.
--
-- Another hard link to one of the files is not that file: replacing it leaves the
-- file as it was.
--
-- Throws an 'IOError' if it cannot tell. Only a path that is not found has nothing
-- there. Any other error says nothing about what is: a system follows only so many
-- links in one path, and a shorter path can lead to the same place.
obstacle :: FilePath -> String -> [FilePath] -> IO (Maybe String)
obstacle path owner files = do
    _ <- examine (takeDirectory path)
    found <- (Just <$> examine path) `catchIOError` \err ->
        if ioe_errno err == Just notFound then pure Nothing else ioError err
    case found of
        Nothing -> pure Nothing
        Just (True, _) -> pure (Just "a folder, or a link to one")
        Just (False, file) -> do
            same <- filterM (fmap (== file) . identity) (nub files)
            input <- if null same then pure False else do
                settled <- mapM settle (path : same)
                case sequence settled of
                    Just (whole : others) -> or <$> mapM (samePlace whole) others
                    _ -> pure True
            pure (if input then Just ("one of the files that " ++ owner ++ " was loaded from") else Nothing)
  where
    Errno notFound = eNOENT

-- | The canonical path of a file, unless links are left in it or it leads elsewhere.
-- That happens on macOS under @\/.vol@, where a folder goes by its number.
settle :: FilePath -> IO (Maybe FilePath)
settle path = do
    whole <- canonicalizePath path
    file <- identity path
    good <- (&&) <$> (not <$> pathIsSymbolicLink whole) <*> ((== file) <$> identity whole)
    pure (if good then Just whole else Nothing)
  -- Then the caller takes the path for an input.
  `catchIOError` const (pure Nothing)

-- | Whether two canonical paths to one file share its place in a folder too. They do
-- unless the folders differ, or the one folder lists both names. A name that is not
-- listed is another spelling of one that is, in another letter case for example.
samePlace :: FilePath -> FilePath -> IO Bool
samePlace a b
    | a == b = pure True
    | otherwise = do
        folders <- mapM (identity . takeDirectory) [a, b]
        names <- listDirectory (takeDirectory a)
        let apart = takeFileName a /= takeFileName b && all ((`elem` names) . takeFileName) [a, b]
        pure (length (nub folders) == 1 && not apart)

-- | The device and number of what a path leads to, which no two files share.
identity :: FilePath -> IO (CDev, CIno)
identity = fmap snd . examine

-- | Whether a path leads to a folder, and the identity of what it leads to.
examine :: FilePath -> IO (Bool, (CDev, CIno))
examine path = allocaBytes sizeof_stat $ \status -> do
    withFilePath path (throwErrnoPathIfMinus1_ "" path . (`c_stat` status))
    (,) <$> (s_isdir <$> st_mode status) <*> ((,) <$> st_dev status <*> st_ino status)
