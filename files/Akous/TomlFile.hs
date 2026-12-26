{-# LANGUAGE OverloadedStrings #-}

-- | Reading settings from a TOML file, with errors that name the field.
module Akous.TomlFile
    ( Load
    , readToml
    , wrong
    , refuse
    , Section
    , Reader
    , section
    , fieldIn
    , keyName
    , obey
    , optional
    , required
    , numberOr
    , entries
    , list
    , pair
    , table
    , tableOf
    , number
    , wholeNumber
    , atLeastOne
    , boolean
    , string
    , choice
    , mismatch
    ) where

import Akous.Fault (Fault (..))
import Akous.LoadError
import Control.Exception (evaluate)
import Control.Monad (forM_, unless, zipWithM, (>=>))
import Data.Bifunctor (first)
import qualified Data.ByteString as Bytes
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Toml.Pretty (prettySimpleKey)
import Toml.Semantics (SemanticError (..), Table' (..), Value' (..), semantics)
import Toml.Semantics.Types (valueType)
import Toml.Syntax (Located (..), Position (..), parseRawToml)

-- | Read a file with a reader of its top level, whose fields have no prefix.
readToml :: FilePath -> (Table' Position -> Load a) -> IO (Either LoadError a)
readToml path reader = do
    contents <- readOrdinary Bytes.readFile path
    evaluate (contents >>= first ($ path) . (parse >=> reader))

-- | A result, or an error that lacks only the name of the file.
type Load = Either (FilePath -> LoadError)

wrong :: Maybe Int -> Maybe String -> String -> FilePath -> LoadError
wrong line field problem file = (loadError file problem) {loadErrorLine = line, loadErrorField = field}

refuse :: String -> String -> Load a
refuse field = Left . wrong Nothing (Just field)

parse :: Bytes.ByteString -> Load (Table' Position)
parse contents = do
    text <- first (const (wrong Nothing Nothing "is not UTF-8 text")) (decodeUtf8' contents)
    expressions <- first (\(Located at problem) -> wrong (Just (posLine at)) Nothing problem) (parseRawToml text)
    first (\(SemanticError at key _) -> wrong (Just (posLine at)) Nothing (keyName key ++ " is defined more than once"))
        (semantics expressions)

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

-- | A list of exactly two values.
pair :: String -> Reader a -> Reader (a, a)
pair expected reader field value = case value of
    List' _ [one, two] -> (,) <$> reader (field ++ " 1") one <*> reader (field ++ " 2") two
    List' _ values -> refuse field ("must be " ++ expected ++ " (found a list of " ++ show (length values) ++ ")")
    _ -> mismatch expected field value

table :: String -> [Text] -> Reader Section
table prefix known _ (Table' _ values) = section prefix known values
table _ _ field value = mismatch "a table" field value

-- | A table whose fields can have any name.
tableOf :: Reader a -> Reader (Map.Map Text a)
tableOf reader field (Table' _ (MkTable values)) =
    Map.traverseWithKey (\key -> reader (field ++ "." ++ keyName key) . snd) values
tableOf _ field value = mismatch "a table" field value

number :: Reader Double
number _ (Double' _ value) = Right value
number _ (Integer' _ value) = Right (fromInteger value)
number field value = mismatch "a number" field value

wholeNumber :: Int -> Int -> Reader Int
wholeNumber lowest highest field value = case value of
    Integer' _ found | found >= toInteger lowest && found <= toInteger highest -> Right (fromInteger found)
                     | otherwise -> refuse field
                        ("must be from " ++ show lowest ++ " to " ++ show highest ++ " (found " ++ show found ++ ")")
    _ -> mismatch "a whole number" field value

-- | A whole number from 1. The largest that an 'Int' can hold stands for any above it.
atLeastOne :: Reader Int
atLeastOne field value = case value of
    Integer' _ found | found >= 1 -> Right (fromInteger (min (toInteger (maxBound :: Int)) found))
                     | otherwise -> refuse field ("must be at least 1 (found " ++ show found ++ ")")
    _ -> mismatch "a whole number" field value

boolean :: Reader Bool
boolean _ (Bool' _ value) = Right value
boolean field value = mismatch "true or false" field value

string :: Reader String
string _ (Text' _ value) = Right (Text.unpack value)
string field value = mismatch "a string" field value

choice :: [(Text, a)] -> Reader a
choice choices field (Text' _ name) = maybe (refuse field problem) Right (lookup name choices)
  where
    problem = "must be " ++ intercalate " or " (map (show . fst) choices)
        ++ " (found " ++ show (Text.unpack name) ++ ")"
choice _ field value = mismatch "a string" field value

mismatch :: String -> Reader a
mismatch expected field value = refuse field ("must be " ++ expected ++ " (found " ++ valueType value ++ ")")
