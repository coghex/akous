-- | Finding the tracks in a folder, for the player.
module TrackList
    ( Listed (..)
    , Entry (..)
    , listTracks
    , nameOf
    ) where

import Akous (LoadError (..))
import Akous.LoadError (loadError, unlisted, unreadable)
import Akous.TrackText (Titled (..), readTitle, unprintable)
import Control.Exception (try)
import Data.Char (GeneralCategory (Surrogate), generalCategory, toLower, toUpper)
import Data.Either (partitionEithers)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (fromMaybe)
import GHC.IO.Device (IODeviceType (..))
import System.Directory (listDirectory, pathIsSymbolicLink)
import System.FilePath (stripExtension, (</>))
import System.Posix.Internals (fileType)

-- | A track file, whose path starts with that of the folder given to 'listTracks'.
data Listed = Listed
    { listedName :: String
    -- ^ The name to show, on one line.
    , listedPath :: FilePath
    , listedAbout :: Maybe String
    -- ^ Its text about itself, if it has a valid one.
    } deriving (Eq, Show)

data Entry
    = Track Listed
    | Heading String FilePath [Listed]
    -- ^ The name to show for a folder, its path, and its tracks, at least two.
    deriving (Eq, Show)

-- | The tracks in a folder, in the order to show them, and every problem met on the
-- way, in the order of the paths. A folder directly in it is one entry, with the tracks
-- at any depth in it: a heading, or only the track if there is one.
--
-- A track can be listed and still not load. Only its own file is read, not the files
-- that it names. Files and folders whose names start with a dot are skipped, and
-- links to folders are not followed.
listTracks :: FilePath -> IO ([Entry], [LoadError])
listTracks folder = do
    kind <- try (fileType folder)
    case kind of
        Left err -> pure ([], [unlisted folder err])
        Right Directory -> do
            (problems, found) <- look folder
            (deeper, entries) <- unzip <$> mapM entry found
            pure (inOrder place (concat entries), sortOn loadErrorFile (problems ++ concat deeper))
        Right _ -> pure ([], [loadError folder "is not a folder"])
  where
    entry (File track) = pure ([], [Track track])
    entry (Folder path name) = do
        (problems, tracks) <- tracksIn path
        pure $ (,) problems $ case tracks of
            [] -> []
            [track] -> [Track track]
            _ -> [Heading name path (inOrder listed tracks)]
    place (Track track) = listed track
    place (Heading name path _) = (name, path)
    listed track = (listedName track, listedPath track)

-- | Sort by the name shown, whatever the case of its letters, and then by the path.
inOrder :: (a -> (String, FilePath)) -> [a] -> [a]
inOrder place = sortOn (\a -> let (name, path) = place a in (map toLower name, path))

-- | The tracks at any depth in a folder.
tracksIn :: FilePath -> IO ([LoadError], [Listed])
tracksIn folder = do
    (problems, found) <- look folder
    (deeper, tracks) <- unzip <$> mapM within found
    pure (problems ++ concat deeper, concat tracks)
  where
    within (File track) = pure ([], [track])
    within (Folder path _) = tracksIn path

data Found = File Listed | Folder FilePath String

-- | The tracks and the folders directly in a folder.
look :: FilePath -> IO ([LoadError], [Found])
look folder = try (listDirectory folder) >>= either (\err -> pure ([unlisted folder err], [])) examineAll
  where
    examineAll names = fmap concat . partitionEithers <$> mapM examine (filter (not . ("." `isPrefixOf`)) names)
    examine name = do
        let path = folder </> name
            shown = nameOf name
        kind <- try (kindOf path (".toml" `isSuffixOf` name))
        case kind of
            Left err -> pure (Left (unreadable path err))
            Right IsFolder -> pure (Right [Folder path shown])
            Right IsToml -> fmap (\file -> [File (Listed (fromMaybe shown given) path about) | Just (Titled given about) <- [file]]) <$> readTitle path
            Right Neither -> pure (Right [])

data Kind = IsFolder | IsToml | Neither

-- | What a path is, found without opening it. Where a link leads is looked up only if
-- it could be a track, because no other link matters. Throws an 'IOError' if it cannot
-- tell.
kindOf :: FilePath -> Bool -> IO Kind
kindOf path toml = do
    link <- pathIsSymbolicLink path
    if link && not toml then pure Neither else do
        kind <- fileType path
        pure $ case kind of
            Directory | not link -> IsFolder
            RegularFile | toml -> IsToml
            _ -> Neither

-- | The name to show for a file or folder, made from its own name.
nameOf :: FilePath -> String
nameOf file = case map shown (fromMaybe file (stripExtension "toml" file)) of
    first : rest -> toUpper first : rest
    [] -> []
  where
    shown char
        | char `elem` "-_" = ' '
        -- A byte that is not text is a surrogate here, which no title can have.
        | unprintable char || generalCategory char == Surrogate = '?'
        | otherwise = char
