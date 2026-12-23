-- | Timed events, and reading them from a Standard MIDI File.
module Akous.Score
    ( Event (..)
    , Action (..)
    , Score
    , loadScore
    , eventsAt
    , playedChannels
    ) where

import Akous.LoadError
import Control.Exception (evaluate, try)
import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import qualified Data.ByteString.Unsafe as Bytes (unsafeIndex)
import Data.List (sortOn)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)

-- | Frame zero is the first sample; channels are numbered from one in the
-- order of the supplied instruments. Events at one frame follow list order.
data Event = Event
    { eventFrame :: Word64
    , eventChannel :: Int
    , eventAction :: Action
    } deriving (Eq, Show)

-- | Keys, note-on velocities, controllers and their values range from 0 to 127.
data Action
    = NoteOn Int Int
    | NoteOff Int
    | ControlChange Int Int
    -- ^ A controller and its new value. No instrument responds to one yet.
    deriving (Eq, Show)

-- | The notes and controller changes of a MIDI file, at their exact times.
-- Channels keep their MIDI numbers, from 1 to 16.
data Score = Score !Integer !Integer ![Timed]
-- How many units of time make a second, then the end and the actions in those
-- units.

data Timed = Timed !Integer !Int !Action

-- | The events in order, and the length in frames, unless the score ends beyond
-- the last frame. A time halfway between two frames takes the later one.
eventsAt :: Int -> Score -> Maybe ([Event], Word64)
eventsAt rate (Score second end actions)
    -- Nothing comes after the end, so if it fits then so does every event.
    | frame end > toInteger (maxBound :: Word64) = Nothing
    | otherwise = Just
        ([Event (fromInteger (frame time)) channel action | Timed time channel action <- actions], fromInteger (frame end))
  where
    frame time = (2 * time * toInteger rate + second) `div` (2 * second)

-- | The channels on which a note begins.
playedChannels :: Score -> Set Int
playedChannels (Score _ _ actions) = Set.fromList [channel | Timed _ channel (NoteOn _ _) <- actions]

-- | Read a Standard MIDI File of format 0 or 1, timed in ticks per quarter note.
-- Notes and controller changes are kept, and tempo changes are applied to every
-- track. All else is skipped. Format 2 and SMPTE timing are errors.
--
-- So is a malformed file: one whose header, chunks, times, events or meta events
-- break the structure that the standard gives them, or whose chunk types are not
-- printable ASCII. What a skipped event or chunk holds is not checked, only that
-- it fits. A header may be longer than six bytes, and the rest is skipped.
loadScore :: FilePath -> IO (Either LoadError Score)
loadScore path = do
    contents <- first (unreadable path) <$> try (withBinaryFile path ReadMode whole)
    evaluate (contents >>= either (Left . inFile) Right . score)
  where
    -- Asking for the size refuses a device, which may never end.
    whole file = hFileSize file >>= Bytes.hGet file . fromInteger
    inFile (Fault track offset problem) =
        (loadError path problem) {loadErrorTrack = track, loadErrorOffset = Just offset}

data Fault = Fault (Maybe Int) Int String

type Parsed = Either Fault

-- | A file up to the end of the part being read, which may be a track.
data Part = Part
    { partBytes :: !Bytes.ByteString
    , partEnd :: !Int
    , partTrack :: !(Maybe Int)
    }

faultAt :: Part -> Int -> String -> Parsed a
faultAt part offset = Left . Fault (partTrack part) offset

byteAt :: Part -> Int -> Parsed Word8
byteAt part offset
    | offset < partEnd part = Right (Bytes.unsafeIndex (partBytes part) offset)
    | otherwise = faultAt part (partEnd part)
        (maybe "the file" (const "the track") (partTrack part) ++ " ends too soon")

-- | A big-endian number of a fixed number of bytes.
wordAt :: Part -> Int -> Int -> Parsed Int
wordAt part size offset = go offset 0
  where
    go at value
        | at == offset + size = Right value
        | otherwise = byteAt part at >>= \byte -> go (at + 1) (value `shiftL` 8 .|. fromIntegral byte)

-- | A number of variable length, and the offset after it.
quantityAt :: Part -> Int -> Parsed (Int, Int)
quantityAt part offset = go offset 0
  where
    go at value
        | at == offset + 4 = faultAt part offset "a number takes more than four bytes"
        | otherwise = do
            byte <- byteAt part at
            let !next = value `shiftL` 7 .|. fromIntegral (byte .&. 0x7f)
            if byte >= 0x80 then go (at + 1) next else Right (next, at + 1)

-- | The end of some data, given its size and where that size is written.
sized :: Part -> Int -> Int -> Int -> Parsed Int
sized part sizeOffset size start
    | size <= left = Right (start + size)
    | otherwise = faultAt part sizeOffset
        ("a size of " ++ show size ++ " bytes, where only " ++ show left ++ " are left")
  where
    left = partEnd part - start

-- | What a track holds that matters, with its time in ticks.
data Entry = Entry !Word64 !Content

data Content = Sound !Int !Action | Tempo !Int

score :: Bytes.ByteString -> Parsed Score
score contents = do
    _ <- byteAt file 3
    when (Bytes.take 4 contents /= headerType) (faultAt file 0 "not a MIDI file: it does not begin with MThd")
    headerSize <- wordAt file 4 4
    when (headerSize < 6) (faultAt file 4 "the header is shorter than six bytes")
    afterHeader <- sized file 4 headerSize 8
    format <- wordAt file 2 8
    count <- wordAt file 2 10
    division <- wordAt file 2 12
    when (format == 2) (faultAt file 8 "format 2 is not supported, only formats 0 and 1")
    when (format > 2) (faultAt file 8 ("unknown format " ++ show format))
    when (format == 0 && count /= 1) $
        faultAt file 10 ("a format 0 file has one track, but the header gives " ++ show count)
    when (count == 0) (faultAt file 10 "the header gives no tracks")
    when (division >= 0x8000) (faultAt file 12 "SMPTE timing is not supported, only ticks per quarter note")
    when (division == 0) (faultAt file 12 "the header gives zero ticks per quarter note")
    found <- tracks file count afterHeader
    pure $! timed division found
  where
    file = Part contents (Bytes.length contents) Nothing

-- | The first four bytes of a chunk. Its size takes the next four.
chunkType :: Part -> Int -> Parsed Bytes.ByteString
chunkType part offset = Bytes.pack <$> mapM letter [offset .. offset + 3]
  where
    letter at = do
        byte <- byteAt part at
        when (byte < 0x20 || byte > 0x7e) (faultAt part at "a chunk type that is not printable ASCII")
        pure byte

headerType, trackType :: Bytes.ByteString
headerType = Text.pack "MThd"
trackType = Text.pack "MTrk"

-- | Every track, each with its end in ticks.
tracks :: Part -> Int -> Int -> Parsed [(Word64, [Entry])]
tracks file count = go 1 []
  where
    go number found offset
        | offset == partEnd file = if number > count then Right (reverse found) else
            faultAt file offset ("the header gives " ++ show count ++ " tracks, but there are " ++ show (number - 1))
        | otherwise = do
            kind <- chunkType file offset
            let isTrack = kind == trackType
                part = if isTrack then file {partTrack = Just number} else file
            when (kind == headerType) (faultAt file offset "a second header")
            when (isTrack && number > count) $
                faultAt file offset ("there are more tracks than the " ++ show count ++ " that the header gives")
            size <- wordAt part 4 (offset + 4)
            end <- sized part (offset + 4) size (offset + 8)
            if isTrack
                then do
                    !entries <- trackFrom part {partEnd = end} (offset + 8)
                    go (number + 1) (entries : found) end
                else go number found end

trackFrom :: Part -> Int -> Parsed (Word64, [Entry])
trackFrom part = go 0 Nothing []
  where
    -- The running status is the last one, unless something has cancelled it.
    go :: Word64 -> Maybe Word8 -> [Entry] -> Int -> Parsed (Word64, [Entry])
    go before running found offset
        | offset == partEnd part = faultAt part offset "the track has no end of track"
        | otherwise = do
            (delta, at) <- quantityAt part offset
            let !tick = before + fromIntegral delta
            lead <- byteAt part at
            case running of
                _ | lead == 0xff -> meta tick found (at + 1)
                  | lead == 0xf0 || lead == 0xf7 -> do
                    (size, start) <- quantityAt part (at + 1)
                    sized part (at + 1) size start >>= go tick Nothing found
                  | lead > 0xf0 -> faultAt part at "a system message that a file cannot hold"
                  | lead >= 0x80 -> message tick lead found (at + 1)
                Just status -> message tick status found at
                Nothing -> faultAt part at "a data byte where a status byte is needed"
    message tick status found at = do
        one <- dataAt at
        let channel = fromIntegral (status .&. 0x0f) + 1
            keep action = Entry tick (Sound channel action) : found
            continue !entries = go tick (Just status) entries
        case status `shiftR` 4 of
            0xc -> continue found (at + 1)
            0xd -> continue found (at + 1)
            kind -> do
                two <- dataAt (at + 1)
                let !entries = case kind of
                        0x8 -> keep (NoteOff one)
                        0x9 | two == 0 -> keep (NoteOff one)
                            | otherwise -> keep (NoteOn one two)
                        0xb -> keep (ControlChange one two)
                        _ -> found
                continue entries (at + 2)
    dataAt at = do
        byte <- byteAt part at
        when (byte >= 0x80) (faultAt part at "a status byte where a data byte is needed")
        pure $! fromIntegral byte
    meta tick found at = do
        kind <- dataAt at
        (size, start) <- quantityAt part (at + 1)
        end <- sized part (at + 1) size start
        case kind :: Int of
            0x2f -> do
                when (size /= 0) (faultAt part (at + 1) "an end of track that is not empty")
                when (end /= partEnd part) (faultAt part end "the track goes on after its end of track")
                pure (tick, reverse found)
            0x51 -> do
                when (size /= 3) (faultAt part (at + 1) "a tempo that is not three bytes long")
                tempo <- wordAt part 3 start
                when (tempo == 0) (faultAt part start "a tempo of zero")
                go tick Nothing (Entry tick (Tempo tempo) : found) end
            _ -> go tick Nothing found end

-- | A tempo is the microseconds in a quarter note, so a tick lasts that many
-- millionths of a second divided by the ticks in one. Leaving the division to
-- the end makes every time a whole number.
timed :: Int -> [(Word64, [Entry])] -> Score
timed division found =
    Score (toInteger division * 1000000) (elapsed final (maximum (map fst found))) (reverse actions)
  where
    -- A stable sort, so what shares a tick stays in the order of the tracks.
    entries = sortOn (\(Entry tick _) -> tick) (concatMap snd found)
    (final, actions) = foldl' next (Clock 0 0 500000, []) entries
    next (clock, done) (Entry tick content) = case content of
        Sound channel action -> let !this = Timed (elapsed clock tick) channel action in (clock, this : done)
        Tempo tempo -> let !changed = Clock tick (elapsed clock tick) tempo in (changed, done)

-- | The last tempo change: its tick, its time and the tempo from there on.
data Clock = Clock !Word64 !Integer !Int

elapsed :: Clock -> Word64 -> Integer
elapsed (Clock since time tempo) tick = time + toInteger (tick - since) * toInteger tempo
