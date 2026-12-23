-- | What a new file would take the place of.
module Replacing (replacesOneOf) where

import Control.Monad (filterM)
import Data.List (nub)
import Foreign (allocaBytes)
import Foreign.C (Errno (..), eLOOP, eNOENT, throwErrnoPathIfMinus1_)
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath, listDirectory, pathIsSymbolicLink)
import System.FilePath (takeDirectory, takeFileName)
import System.IO.Error (catchIOError)
import System.Posix.Internals (c_stat, sizeof_stat, st_dev, st_ino, withFilePath)
import System.Posix.Types (CDev, CIno)

-- | Whether a file put at a path would replace one of some files, or a link that
-- leads to one. Paths cannot answer this by themselves, since one folder can have
-- several that no link explains. Throws an 'IOError' if it cannot tell.
--
-- Another hard link to one of the files is not that file: replacing it leaves the
-- file as it was.
replacesOneOf :: FilePath -> [FilePath] -> IO Bool
replacesOneOf path files = do
    _ <- identity (takeDirectory path)
    found <- (Just <$> identity path) `catchIOError` \err ->
        if leadsNowhere err then pure Nothing else ioError err
    case found of
        Nothing -> pure False
        Just file -> do
            same <- filterM (fmap (== file) . identity) (nub files)
            if null same then pure False else do
                settled <- mapM settle (path : same)
                case sequence settled of
                    Just (whole : others) -> or <$> mapM (samePlace whole) others
                    _ -> pure True
  where
    leadsNowhere err = ioe_errno err `elem` [Just code | Errno code <- [eNOENT, eLOOP]]

-- | The canonical path of a file, unless links are left in it or it leads elsewhere.
-- That happens on macOS under @\/.vol@, where a folder goes by its number.
settle :: FilePath -> IO (Maybe FilePath)
settle path = do
    whole <- canonicalizePath path
    file <- identity path
    good <- (&&) <$> (not <$> pathIsSymbolicLink whole) <*> ((== file) <$> identity whole)
    pure (if good then Just whole else Nothing)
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
identity path = allocaBytes sizeof_stat $ \status -> do
    withFilePath path (throwErrnoPathIfMinus1_ "" path . (`c_stat` status))
    (,) <$> st_dev status <*> st_ino status
