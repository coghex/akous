{-# LANGUAGE OverloadedStrings #-}

-- | Reading an instrument from a TOML file.
module Akous.InstrumentFile
    ( loadInstrument
    , LoadError (..)
    ) where

import Akous.Instrument
import Akous.WavFile (readWav)
import Control.Exception (Exception (..), evaluate, throwIO, try)
import Control.Monad (forM_, unless, when, zipWithM)
import Data.Bifunctor (first)
import qualified Data.ByteString as Bytes
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Traversable (mapAccumM)
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory, (</>))
import Toml.Pretty (prettySimpleKey)
import Toml.Semantics (SemanticError (..), Table' (..), Value' (..), semantics)
import Toml.Semantics.Types (valueType)
import Toml.Syntax (Located (..), Position (..), parseRawToml)

-- | Why a file could not be loaded. 'displayException' gives it as one readable
-- line.
data LoadError = LoadError
    { loadErrorFile :: FilePath
    , loadErrorLine :: Maybe Int
    -- ^ Counted from one, where the file is not valid TOML.
    , loadErrorField :: Maybe String
    -- ^ As it is named in the file, for example @filter.cutoff_hz@. An entry in a
    -- list is named by its position, counted from one: @oscillator 2: waveform@.
    , loadErrorProblem :: String
    } deriving (Eq, Show)

instance Exception LoadError where
    displayException (LoadError file line field problem) = intercalate ": " $
        [file] ++ ["line " ++ show n | Just n <- [line]] ++ [name | Just name <- [field]] ++ [problem]

-- | Read an instrument file, and the WAV files that its samples name by paths
-- relative to it. A field that is not known, and a value that 'render' would
-- refuse at every sample rate, are errors. So are an instrument with no source, a
-- filter with @envelope_octaves@ but no envelope, and a WAV file that cannot be
-- used, which the error names too.
--
-- Recordings are mono, of 16-bit or 24-bit integers or 32-bit float, at 1 to
-- 384000 Hz, and have at most 2^26 samples. A file named more than once is read
-- and held once.
loadInstrument :: FilePath -> IO (Either LoadError Instrument)
loadInstrument path = do
    contents <- try (Bytes.readFile path)
    parsed <- evaluate (first (wrong Nothing Nothing . unreadable) contents >>= parse >>= instrument)
    either (pure . Left . ($ path)) (try . addSamples path) parsed

unreadable :: IOException -> String
unreadable err = "cannot be read: " ++ show err {ioe_location = "", ioe_filename = Nothing}

-- | A sample without its takes, and the field and path of each.
type Unread = (Sample, [(String, FilePath)])

-- | Read the takes of each sample, once the rest of the file is known to be
-- right. Throws a 'LoadError'.
addSamples :: FilePath -> (Instrument, [Unread]) -> IO Instrument
addSamples path (patch, unread) = do
    (_, complete) <- mapAccumM addTakes Map.empty unread
    pure patch {instrumentSamples = complete}
  where
    addTakes known (recorded, names) =
        fmap (\takes -> recorded {sampleTakes = takes}) <$> mapAccumM addTake known names
    addTake known (field, name) = do
        let file = takeDirectory path </> name
        result <- try $ do
            whole <- canonicalizePath file
            fmap ((,) whole) <$> maybe (readWav file) (pure . Right) (Map.lookup whole known)
        case either (Left . unreadable) id result of
            Left problem -> throwIO (wrong Nothing (Just field) (file ++ ": " ++ problem) path)
            Right (whole, recording) -> pure (Map.insert whole recording known, recording)

-- | A result, or an error that lacks only the name of the file.
type Load = Either (FilePath -> LoadError)

wrong :: Maybe Int -> Maybe String -> String -> FilePath -> LoadError
wrong line field problem file = LoadError file line field problem

refuse :: String -> String -> Load a
refuse field = Left . wrong Nothing (Just field)

parse :: Bytes.ByteString -> Load (Table' Position)
parse contents = do
    text <- first (const (wrong Nothing Nothing "is not UTF-8 text")) (decodeUtf8' contents)
    expressions <- first (\(Located at problem) -> wrong (Just (posLine at)) Nothing problem) (parseRawToml text)
    first (\(SemanticError at key _) -> wrong (Just (posLine at)) Nothing (keyName key ++ " is defined more than once"))
        (semantics expressions)

instrument :: Table' Position -> Load (Instrument, [Unread])
instrument contents = do
    top <- section "" ["oscillator", "noise", "sample", "filter", "envelope", "drive", "level", "pan"] contents
    sources <- entries top "oscillator" oscillator
    hiss <- entries top "noise" noise
    recorded <- entries top "sample" sample
    when (null sources && null hiss && null recorded) $
        Left (wrong Nothing Nothing "has no source: it needs an [[oscillator]], a [[noise]] or a [[sample]]")
    filt <- optional top "filter" ladder
    amplitude <- required top "envelope" envelope
    result <- Instrument sources hiss [] filt amplitude
        <$> numberOr 0 top "drive" <*> numberOr 1 top "level" <*> numberOr 0 top "pan"
    (result, recorded) <$ obey top (checkOutput result)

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
    entry <- table (field ++ ": ") ["key", "follow_pitch", "level", "lanes", "takes"] field value
    result <- Sample
        <$> required entry "key" noteKey <*> (fromMaybe False <$> optional entry "follow_pitch" boolean)
        <*> numberOr 1 entry "level" <*> (fromMaybe [0] <$> optional entry "lanes" (list "a list of numbers" number))
        <*> pure []
    takes <- required entry "takes" (list "a list of file names" (\name path -> (,) name <$> string name path))
    (result, takes) <$ obey entry (checkSample result >> checkTakes takes)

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

-- | A table, and what comes before the names of its fields in an error.
data Section = Section String (Map.Map Text (Position, Value' Position))

-- | Reads a value, given the name of its field for errors.
type Reader a = String -> Value' Position -> Load a

section :: String -> [Text] -> Table' Position -> Load Section
section prefix known (MkTable values) = do
    let entry = Section prefix values
    forM_ (Map.keys values) $ \key ->
        unless (key `elem` known) (refuse (fieldIn entry key) "is not a known field")
    pure entry

fieldIn :: Section -> Text -> String
fieldIn (Section prefix _) key = prefix ++ keyName key

-- | Quoted and escaped if it needs to be, so that it stays on one line.
keyName :: Text -> String
keyName = show . prettySimpleKey

obey :: Section -> Either Fault () -> Load ()
obey (Section prefix _) = first (\fault -> wrong Nothing (Just (prefix ++ faultKey fault)) (faultProblem fault))

optional :: Section -> Text -> Reader a -> Load (Maybe a)
optional entry@(Section _ values) key reader =
    traverse (reader (fieldIn entry key) . snd) (Map.lookup key values)

required :: Section -> Text -> Reader a -> Load a
required entry key reader =
    optional entry key reader >>= maybe (refuse (fieldIn entry key) "is required") pure

numberOr :: Double -> Section -> Text -> Load Double
numberOr absent entry key = fromMaybe absent <$> optional entry key number

entries :: Section -> Text -> Reader a -> Load [a]
entries entry key reader =
    fromMaybe [] <$> optional entry key (list ("a list of tables, written [[" ++ keyName key ++ "]]") reader)

-- | Each value in a list is named by its position, counted from one.
list :: String -> Reader a -> Reader [a]
list _ reader field (List' _ values) =
    zipWithM (\n -> reader (field ++ " " ++ show n)) [1 :: Int ..] values
list expected _ field value = mismatch expected field value

table :: String -> [Text] -> Reader Section
table prefix known _ (Table' _ values) = section prefix known values
table _ _ field value = mismatch "a table" field value

number :: Reader Double
number _ (Double' _ value) = Right value
number _ (Integer' _ value) = Right (fromInteger value)
number field value = mismatch "a number" field value

boolean :: Reader Bool
boolean _ (Bool' _ value) = Right value
boolean field value = mismatch "true or false" field value

string :: Reader String
string _ (Text' _ value) = Right (Text.unpack value)
string field value = mismatch "a string" field value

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

choice :: [(Text, a)] -> Reader a
choice choices field (Text' _ name) = maybe (refuse field problem) Right (lookup name choices)
  where
    problem = "must be " ++ intercalate " or " (map (show . fst) choices)
        ++ " (found " ++ show (Text.unpack name) ++ ")"
choice _ field value = mismatch "a string" field value

mismatch :: String -> Reader a
mismatch expected field value = refuse field ("must be " ++ expected ++ " (found " ++ valueType value ++ ")")
