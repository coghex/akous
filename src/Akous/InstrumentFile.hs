{-# LANGUAGE OverloadedStrings #-}

-- | Reading an instrument from a TOML file.
module Akous.InstrumentFile
    ( loadInstrument
    , UnreadInstrument
    , instrument
    , addRecordings
    , noteKey
    , keyNames
    , noteName
    ) where

import Akous.Fault (Fault (..))
import Akous.Instrument
import Akous.LoadError
import Akous.TomlFile
import Akous.WavFile (readWav)
import Control.Exception (throwIO, try)
import Control.Monad (forM_, when)
import Data.Bifunctor (first)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Traversable (mapAccumM)
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory, (</>))
import Toml.Semantics (Table', Value' (..))
import Toml.Syntax (Position)

-- | Read an instrument file, and the WAV files that its samples name by paths
-- relative to it. A field that is not known, and a value that 'render' would
-- refuse at every sample rate, are errors. So are an instrument with no source, a
-- filter with @envelope_octaves@ but no envelope, and a WAV file that cannot be
-- used or is too short for its sample's loop, which the error names too.
--
-- Recordings are mono, of 16-bit or 24-bit integers or 32-bit float, at 1 to
-- 384000 Hz, and have at most 2^26 samples. A file named more than once is read
-- and held once.
loadInstrument :: FilePath -> IO (Either LoadError Instrument)
loadInstrument path = readToml path instrument >>= either (pure . Left) (fmap (fmap fst) . addRecordings path)

-- | An instrument without its samples, and those without their takes.
type UnreadInstrument = (Instrument, [Unread])

-- | An instrument whose file has the given path, and the path of each take in the
-- order that they are written.
addRecordings :: FilePath -> UnreadInstrument -> IO (Either LoadError (Instrument, [FilePath]))
addRecordings path (patch, unread) = try $ do
    let found = [(sample', [(field, takeDirectory path </> name) | (field, name) <- names]) | (sample', names) <- unread]
    samples <- readSamples path found
    pure (patch {instrumentSamples = samples}, concatMap (map snd . snd) found)

-- | A sample without its takes, and the field and path of each.
type Unread = (Sample, [(String, FilePath)])

-- | Read the takes of each sample, once the rest of the instrument file, whose path
-- comes first, is known to be right. Throws a 'LoadError'.
readSamples :: FilePath -> [Unread] -> IO [Sample]
readSamples path unread = snd <$> mapAccumM addTakes Map.empty (zip [1 :: Int ..] unread)
  where
    addTakes known (place, (recorded, names)) =
        fmap (\takes -> recorded {sampleTakes = takes})
            <$> mapAccumM (addTake ("sample " ++ show place ++ ": ") (sampleLoop recorded)) known names
    addTake prefix loop' known (field, file) = do
        result <- try $ do
            -- Another path to a file already read can still be wrong itself.
            ordinary <- isOrdinaryFile file
            whole <- canonicalizePath file
            recording <- case Map.lookup whole known of
                _ | not ordinary -> pure (Left "is not an ordinary file")
                Just found -> pure (Right found)
                Nothing -> readWav file
            pure ((,) whole <$> recording)
        let usable = do
                (whole, recording) <- first ((,) field) (either (Left . loadErrorProblem . unreadable file) id result)
                forM_ loop' (first (\fault -> (prefix ++ faultKey fault, faultProblem fault)) . checkLoopIn recording)
                pure (whole, recording)
        case usable of
            Left (at, problem) -> throwIO (wrong Nothing (Just at) (file ++ ": " ++ problem) path)
            Right (whole, recording) -> pure (Map.insert whole recording known, recording)

instrument :: Table' Position -> Load UnreadInstrument
instrument contents = do
    top <- section "" ["mode", "oscillator", "noise", "sample", "formant", "filter", "envelope", "drive", "level", "pan", "controls"] contents
    sources <- entries top "oscillator" oscillator
    hiss <- entries top "noise" noise
    recorded <- entries top "sample" sample
    when (null sources && null hiss && null recorded) $
        Left (wrong Nothing Nothing "has no source: it needs an [[oscillator]], a [[noise]] or a [[sample]]")
    resonances <- entries top "formant" formant
    filt <- optional top "filter" ladder
    amplitude <- required top "envelope" envelope
    result <- Instrument sources hiss [] filt amplitude
        <$> numberOr 0 top "drive" <*> numberOr 1 top "level" <*> numberOr 0 top "pan"
        <*> (fromMaybe Poly <$> optional top "mode" (choice [("poly", Poly), ("mono", Mono)]))
        <*> (fromMaybe [] <$> optional top "controls" controls)
        <*> pure resonances
    (result, recorded) <$ obey top (checkOutput result >> checkControls Nothing result)

oscillator :: String -> Value' Position -> Load Oscillator
oscillator field value = do
    entry <- table (field ++ ": ") ["waveform", "footage", "detune_cents", "level", "pan"] field value
    result <- Oscillator
        <$> required entry "waveform" (choice [("sine", Sine), ("saw", Saw), ("square", Square)])
        <*> numberOr 8 entry "footage" <*> numberOr 0 entry "detune_cents"
        <*> numberOr 1 entry "level" <*> numberOr 0 entry "pan"
    result <$ obey entry (checkOscillator Nothing result)

noise :: String -> Value' Position -> Load Noise
noise field value = do
    entry <- table (field ++ ": ") ["color", "level"] field value
    result <- Noise
        <$> required entry "color" (choice [("white", White), ("pink", Pink)]) <*> numberOr 1 entry "level"
    result <$ obey entry (checkNoise result)

sample :: String -> Value' Position -> Load Unread
sample field value = do
    entry <- table (field ++ ": ") ["key", "follow_pitch", "keys", "velocity", "level", "lanes", "loop", "takes"] field value
    key <- required entry "key" noteKey
    follows <- fromMaybe False <$> optional entry "follow_pitch" boolean
    result <- Sample key follows
        <$> (fromMaybe (if follows then (0, 127) else (key, key)) <$> optional entry "keys" (pair "a list of two keys" noteKey))
        <*> (fromMaybe (0, 127) <$> optional entry "velocity" (pair "a list of two whole numbers" (wholeNumber 0 127)))
        <*> numberOr 1 entry "level" <*> (fromMaybe [0] <$> optional entry "lanes" (list "a list of numbers" number))
        <*> optional entry "loop" loop <*> pure []
    takes <- required entry "takes" (list "a list of file names" (\name path -> (,) name <$> string name path))
    (result, takes) <$ obey entry (checkSample result >> checkTakes takes)

loop :: String -> Value' Position -> Load Loop
loop field value = do
    entry <- table (field ++ ".") ["start_ms", "end_ms", "crossfade_ms"] field value
    Loop <$> required entry "start_ms" number <*> required entry "end_ms" number <*> numberOr 0 entry "crossfade_ms"

formant :: String -> Value' Position -> Load Formant
formant field value = do
    entry <- table (field ++ ": ") ["hz", "q", "gain"] field value
    result <- Formant <$> required entry "hz" number <*> required entry "q" number <*> numberOr 1 entry "gain"
    result <$ obey entry (checkFormant Nothing result)

ladder :: String -> Value' Position -> Load LadderFilter
ladder field value = do
    entry <- table (field ++ ".")
        ["kind", "cutoff_hz", "resonance", "envelope", "envelope_octaves", "velocity_octaves"] field value
    () <- required entry "kind" (choice [("ladder", ())])
    moving <- optional entry "envelope" envelope
    result <- LadderFilter
        <$> required entry "cutoff_hz" number <*> numberOr 0 entry "resonance"
        <*> pure (fromMaybe (Envelope 0 0 1 0) moving)
        <*> numberOr 0 entry "envelope_octaves" <*> numberOr 0 entry "velocity_octaves"
    obey entry (checkFilter Nothing result)
    when (envelopeOctaves result /= 0 && isNothing moving) $
        refuse (fieldIn entry "envelope") "is required when envelope_octaves is not zero"
    pure result

envelope :: String -> Value' Position -> Load Envelope
envelope field value = do
    entry <- table (field ++ ".") ["attack_ms", "decay_ms", "sustain", "release_ms"] field value
    result <- Envelope <$> required entry "attack_ms" number <*> required entry "decay_ms" number
        <*> required entry "sustain" number <*> required entry "release_ms" number
    result <$ obey entry (checkEnvelope Nothing result)

-- | In the order of the controllers' numbers.
controls :: Reader [Control]
controls field value = do
    entry <- table (field ++ ".") (map snd names) field value
    catMaybes <$> traverse (\(controller, name) -> optional entry name (control controller)) names
  where
    names = [(controller, Text.pack ("cc" ++ show controller)) | controller <- [0 .. 127]]

control :: Int -> Reader Control
control controller field value = do
    entry <- table (field ++ ".") ["setting", "from", "to"] field value
    Control controller
        <$> required entry "setting" (choice [("filter.cutoff_hz", FilterCutoff), ("level", InstrumentLevel)])
        <*> required entry "from" number <*> required entry "to" number

-- | A key by its number or its name. C3 is middle C, key 60.
noteKey :: Reader Int
noteKey field value = case value of
    Integer' _ key | key >= 0 && key <= 127 -> Right (fromInteger key)
                   | otherwise -> unknown (show key)
    Text' _ name -> maybe (unknown (show (Text.unpack name))) Right (lookup name keyNames)
    _ -> mismatch "a note name or a whole number" field value
  where
    unknown found = refuse field
        ("must be a note from C-2 to G8 or a whole number from 0 to 127 (found " ++ found ++ ")")

-- | One name of a key, with a sharp if it needs one.
noteName :: Int -> String
noteName key = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"] !! (key `mod` 12)
    ++ show (key `div` 12 - 2)

-- | Every name of every key. A few keys take their octave from a neighbor: B#-3
-- is key 0.
keyNames :: [(Text, Int)]
keyNames =
    [ (Text.pack (letter : sign ++ show octave), key)
    | octave <- [-3 .. 8 :: Int]
    , (letter, above) <- [('C', 0), ('D', 2), ('E', 4), ('F', 5), ('G', 7), ('A', 9), ('B', 11)]
    , (sign, shift) <- [("", 0), ("#", 1), ("b", -1)]
    , let key = 12 * (octave + 2) + above + shift
    , key >= 0 && key <= 127 ]
