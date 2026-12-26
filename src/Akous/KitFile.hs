{-# LANGUAGE OverloadedStrings #-}

-- | Reading the instruments and drum kits that a track names, each once, and those of an effect.
module Akous.KitFile
    ( Patch (..)
    , Drum (..)
    , Named
    , Found
    , nothingFound
    , foundFiles
    , findPatch
    , readInstrument
    , inside
    ) where

import Akous.Instrument (Instrument)
import Akous.InstrumentFile (UnreadInstrument, addRecordings, instrument, keyNames, noteKey)
import Akous.LoadError
import Akous.Mix (checkPlace)
import Akous.TomlFile
import Control.Exception (displayException, throwIO, try)
import Control.Monad (foldM, when)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Traversable (mapAccumM)
import System.FilePath (isAbsolute, replaceFileName, takeDirectory)
import Toml.Semantics (Table' (..), Value' (..))
import Toml.Syntax (Position (..))

-- | What a channel of a track plays: one instrument, or a kit of them by key.
data Patch = Single Instrument | Kit (Map.Map Int (Drum Instrument))

-- | An entry of a kit.
data Drum instrument = Drum
    { drumInstrument :: instrument
    , drumKey :: Int
    -- ^ The key that the instrument plays.
    , drumLevel :: Double
    , drumPan :: Double
    , drumChoke :: Maybe String
    } deriving (Functor, Foldable, Traversable)

-- | A path as it is written, and its field.
type Named = (String, FilePath)

-- | What has been read so far. Two uses of a path share what was read when it is
-- written the same way and starts from the same folder, as text.
data Found = Found
    { foundInstruments :: Map.Map Place (FilePath, Instrument, [FilePath])
    , foundKits :: Map.Map Place (FilePath, Map.Map Int (Drum Instrument))
    }

type Place = (FilePath, FilePath)

nothingFound :: Found
nothingFound = Found Map.empty Map.empty

-- | The kits, the instruments and then their recordings.
foundFiles :: Found -> [FilePath]
foundFiles found = map fst (Map.elems (foundKits found)) ++ [file | (file, _, _) <- instruments]
    ++ concat [recordings | (_, _, recordings) <- instruments]
  where
    instruments = Map.elems (foundInstruments found)

-- | Where a path is found by a file in a folder. An absolute path starts from none.
placeIn :: FilePath -> FilePath -> Place
placeIn folder name = (if isAbsolute name then "" else folder, name)

-- | Do something with the file that a field of another names. An error in it is an
-- error in the other, at that field. Throws a 'LoadError'.
inside :: FilePath -> Named -> (FilePath -> IO (Either LoadError a)) -> IO a
inside owner (field, name) load = load (replaceFileName owner name) >>= either (throwIO . outer) pure
  where outer err = wrong Nothing (Just field) (displayException err) owner

-- | The instrument or kit that a track names, given the path of the track. Throws a
-- 'LoadError'.
findPatch :: FilePath -> Found -> Named -> IO (Found, Patch)
findPatch track found named@(_, name)
    | Just (_, drums) <- Map.lookup place (foundKits found) = pure (found, Kit drums)
    | Just (_, patch, _) <- Map.lookup place (foundInstruments found) = pure (found, Single patch)
    | otherwise = inside track named $ \file -> readToml file contents >>= \result -> case result of
        Left err -> pure (Left err)
        Right (Left unread) -> fmap (fmap Single) <$> addInstrument place file found unread
        Right (Right entries') -> try $ do
            (known, drums) <- mapAccumM (addDrum file) found entries'
            pure (known {foundKits = Map.insert place (file, drums) (foundKits known)}, Kit drums)
  where
    place = placeIn here name
    -- The folder of the track itself, as takeDirectory gives it for a name alone.
    here = "."
    addDrum file known entry = do
        (known', patch) <- findInstrument file (takeDirectory name) known (drumInstrument entry)
        pure (known', entry {drumInstrument = patch})

-- | The instrument that an entry of a kit names, given the path of the kit and its
-- folder as the track writes it. Throws a 'LoadError'.
findInstrument :: FilePath -> FilePath -> Found -> Named -> IO (Found, Instrument)
findInstrument kit folder found named@(_, name)
    | Just (_, patch, _) <- Map.lookup place (foundInstruments found) = pure (found, patch)
    | otherwise = inside kit named $ \file ->
        fmap (addTo place file found) <$> readInstrument "an entry of a kit must be an instrument" file
  where
    place = placeIn folder name

addInstrument :: Place -> FilePath -> Found -> UnreadInstrument -> IO (Either LoadError (Found, Instrument))
addInstrument place file found unread = fmap (addTo place file found) <$> addRecordings file unread

addTo :: Place -> FilePath -> Found -> (Instrument, [FilePath]) -> (Found, Instrument)
addTo place file found (patch, recordings) =
    (found {foundInstruments = Map.insert place (file, patch, recordings) (foundInstruments found)}, patch)

-- | An instrument and the paths of its recordings, where a drum kit is an error, for the
-- given reason.
readInstrument :: String -> FilePath -> IO (Either LoadError (Instrument, [FilePath]))
readInstrument reason file = readToml file contents >>= \result -> case result of
    Left err -> pure (Left err)
    Right (Left unread) -> addRecordings file unread
    Right (Right _) -> pure (Left (loadError file ("is a drum kit, and " ++ reason)))

-- | An instrument, or the entries of a kit.
contents :: Table' Position -> Load (Either UnreadInstrument (Map.Map Int (Drum Named)))
contents file@(MkTable values)
    | "keys" `Map.member` values = do
        top <- section "" ["keys"] file
        Right <$> required top "keys" keys
    | otherwise = Left <$> instrument file

-- | Entries by key, read in the order of the file.
keys :: Reader (Map.Map Int (Drum Named))
keys field value = case value of
    Table' _ (MkTable values) -> do
        when (Map.null values) $ refuse field "must list at least one key"
        fmap snd <$> foldM add Map.empty (sortOn (posIndex . fst . snd) (Map.toList values))
    _ -> mismatch "a table" field value
  where
    add known (name, (_, entry)) = do
        let named = field ++ "." ++ keyName name
        key <- maybe (refuse named "must be named by a note from C-2 to G8 or a whole number from 0 to 127, written plainly")
            pure (lookup name entryKeys)
        case Map.lookup key known of
            Just (other, _) -> refuse named ("is the same key as " ++ keyName other)
            Nothing -> (\read' -> Map.insert key (name, read') known) <$> drum key named entry

entryKeys :: [(Text, Int)]
entryKeys = keyNames ++ [(Text.pack (show key), key) | key <- [0 .. 127]]

drum :: Int -> Reader (Drum Named)
drum own field value = do
    entry <- table (field ++ ".") ["instrument", "key", "level", "pan", "choke"] field value
    result <- Drum
        <$> required entry "instrument" (\name path -> (,) name <$> string name path)
        <*> (fromMaybe own <$> optional entry "key" noteKey)
        <*> numberOr 1 entry "level" <*> numberOr 0 entry "pan" <*> optional entry "choke" chokeName
    result <$ obey entry (checkPlace (drumLevel result) (drumPan result))
  where
    chokeName name chosen = do
        found <- string name chosen
        found <$ when (null found) (refuse name "must not be empty")
