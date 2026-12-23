{-# LANGUAGE OverloadedStrings #-}

-- | Reading a track from a TOML file, with the files that it names.
module Akous.TrackFile (Track (..), Patch (..), Drum (..), loadTrack) where

import Akous.Fault (range)
import Akous.KitFile
import Akous.LoadError
import Akous.Mix
import Akous.Score (Score, loadScore, playedKeys)
import Akous.TomlFile
import Akous.TrackText (about, title)
import Control.Applicative ((<|>))
import Control.Exception (throwIO, try)
import Control.Monad (forM_, when)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Traversable (mapAccumM)
import System.FilePath (replaceFileName)
import Toml.Semantics (Table')
import Toml.Syntax (Position)

-- | A score, its instruments and the way they are mixed, ready for any sample
-- rate.
data Track = Track
    { trackScore :: Score
    , trackTailSeconds :: Double
    , trackChannels :: Map.Map Int (Patch, Maybe Int)
    -- ^ By MIDI channel, each with the number of its group.
    , trackGroups :: [Group]
    , trackBus :: MusicBus
    , trackFiles :: [FilePath]
    -- ^ Every file that the track was loaded from, each path once: the track, the
    -- score, the kits, the instruments and their recordings. A relative path starts
    -- where the one given to 'loadTrack' does.
    , trackInstruments :: [FilePath]
    -- ^ The instrument files and drum kits that the channels name, in the order of the
    -- channels and each path once. The paths are as in 'trackFiles', and the instruments of
    -- a kit are not among them.
    , trackTitle :: Maybe String
    -- ^ One line of text with no control characters.
    , trackAbout :: Maybe String
    -- ^ Text about the track, with no control characters but the line feeds between
    -- its lines.
    }

-- | Read a track file, and the score, instruments and drum kits that it names by
-- paths relative to it. A field that is not known, a value that 'render' would refuse
-- at every sample rate, a group that is not in the file, and a note on a channel that
-- the track does not list or a key that its kit does not are errors. So is a file that
-- is not an ordinary one, such as a pipe or a device, which is not opened.
--
-- An error in a file that the track names is an error in the track, at the field
-- that names it, and its problem is the whole message for that file.
--
-- Channels that give the same path, written the same way, share the instrument or
-- kit, which is read once. So do the entries of kits, whose paths start from the
-- folder of the kit, as the track writes it.
loadTrack :: FilePath -> IO (Either LoadError Track)
loadTrack path = readToml path trackFrom >>= either (pure . Left) (try . addFiles path)

-- | A track without what its files hold.
data Unread = Unread
    { unreadScore :: FilePath
    , unreadTail :: Double
    , unreadChannels :: Map.Map Int (Named, Maybe Int)
    , unreadGroups :: [Group]
    , unreadBus :: MusicBus
    , unreadTitle :: Maybe String
    , unreadAbout :: Maybe String
    }

-- | Read the files, once the track file is known to be right. Throws a 'LoadError'.
addFiles :: FilePath -> Unread -> IO Track
addFiles path unread = do
    score <- inside path ("score", unreadScore unread) loadScore
    let played = playedKeys score
    forM_ (Set.lookupMin (Map.keysSet played `Set.difference` Map.keysSet (unreadChannels unread))) $ \channel ->
        throwIO (wrong Nothing (Just "channels")
            ("must list channel " ++ show channel ++ ", because the score has notes on it") path)
    (found, channels) <- mapAccumM addPatch nothingFound (unreadChannels unread)
    forM_ (Map.toList (Map.intersectionWith (,) played channels)) $ \(channel, (keys, (patch, _))) ->
        forM_ (missing keys patch) $ \key -> inside path (fst (unreadChannels unread Map.! channel)) $ \kit ->
            pure (Left (wrong Nothing (Just "keys") ("must list key " ++ show key ++ " (" ++ noteName key
                ++ "), because the score plays it on channel " ++ show channel) kit))
    pure Track
        { trackScore = score
        , trackTailSeconds = unreadTail unread
        , trackChannels = channels
        , trackGroups = unreadGroups unread
        , trackBus = unreadBus unread
        , trackFiles = nubOrd (path : replaceFileName path (unreadScore unread) : foundFiles found)
        , trackInstruments = nubOrd [replaceFileName path file | ((_, file), _) <- Map.elems (unreadChannels unread)]
        , trackTitle = unreadTitle unread
        , trackAbout = unreadAbout unread
        }
  where
    addPatch known (file, number') = fmap (\patch -> (patch, number')) <$> findPatch path known file
    missing keys patch = case patch of
        Single _ -> Nothing
        Kit drums -> Set.lookupMin (keys `Set.difference` Map.keysSet drums)
    noteName key = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"] !! (key `mod` 12)
        ++ show (key `div` 12 - 2)

trackFrom :: Table' Position -> Load Unread
trackFrom contents = do
    top <- section "" ["title", "about", "score", "tail_seconds", "channels", "groups", "music"] contents
    name <- optional top "title" title
    description <- optional top "about" about
    score <- required top "score" string
    tailSeconds <- numberOr 10 top "tail_seconds"
    obey top (range "trackTailSeconds" "tail_seconds" 0 600 tailSeconds)
    groups <- fromMaybe Map.empty <$> optional top "groups" (tableOf group)
    channels <- required top "channels" (channelsIn (Map.keys groups))
    bus <- fromMaybe defaultMusicBus <$> optional top "music" music
    pure (Unread score tailSeconds channels (Map.elems groups) bus name description)

-- | Channels by number, given the names of the groups in order.
channelsIn :: [Text] -> Reader (Map.Map Int (Named, Maybe Int))
channelsIn groups field value = do
    entry <- table (field ++ ".") (map (Text.pack . show) numbers) field value
    found <- traverse (\n -> fmap ((,) n) <$> optional entry (Text.pack (show n)) (channelIn groups)) numbers
    when (null (catMaybes found)) $ refuse field "must list at least one channel"
    pure (Map.fromList (catMaybes found))
  where
    numbers = [1 .. 16 :: Int]

channelIn :: [Text] -> Reader (Named, Maybe Int)
channelIn groups field value = do
    entry <- table (field ++ ".") ["instrument", "group"] field value
    (,) <$> required entry "instrument" (\name path -> (,) name <$> string name path)
        <*> optional entry "group" groupNumber
  where
    groupNumber name chosen = do
        wanted <- string name chosen
        maybe (refuse name ("must be the name of a group in this file (found " ++ show wanted ++ ")")) pure
            (lookup (Text.pack wanted) (zip groups [1 ..]))

group :: Reader Group
group field value = do
    entry <- table (field ++ ".") ["drive", "compress", "reverb"] field value
    result <- Group <$> optional entry "drive" number <*> optional entry "compress" compressor
        <*> optional entry "reverb" reverb
    result <$ obey entry (checkGroup result)

compressor :: Reader Compressor
compressor field value = do
    entry <- table (field ++ ".") ["threshold_db", "ratio", "attack_ms", "release_ms"] field value
    result <- Compressor <$> required entry "threshold_db" number <*> required entry "ratio" number
        <*> required entry "attack_ms" number <*> required entry "release_ms" number
    result <$ obey entry (checkCompressor Nothing result)

reverb :: Reader Reverb
reverb field value = do
    entry <- table (field ++ ".") ["amount", "decay_seconds"] field value
    result <- Reverb <$> required entry "amount" number <*> required entry "decay_seconds" number
    result <$ obey entry (checkReverb result)

music :: Reader MusicBus
music field value = do
    entry <- table (field ++ ".") ["compress", "saturation", "top_hz", "level", "ceiling"] field value
    result <- MusicBus
        <$> ((<|> musicCompressor defaultMusicBus) <$> optional entry "compress" compressor)
        <*> ((<|> musicSaturation defaultMusicBus) <$> optional entry "saturation" number)
        <*> ((<|> musicTopHz defaultMusicBus) <$> optional entry "top_hz" number)
        <*> numberOr (musicLevel defaultMusicBus) entry "level"
        <*> numberOr (musicCeiling defaultMusicBus) entry "ceiling"
    result <$ obey entry (checkMusicBus Nothing result)
