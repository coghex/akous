{-# LANGUAGE OverloadedStrings #-}

-- | What a track or an effect file says about itself, for a person to read.
module Akous.TrackText
    ( title
    , about
    , unprintable
    , Titled (..)
    , readTitle
    ) where

import Akous.LoadError (LoadError)
import Akous.TomlFile
import Control.Monad (when)
import Data.Char (isControl, isSpace)
import Data.Foldable (forM_)
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Toml.Semantics (Table' (..))

-- | Text on one line, not only spaces.
title :: Reader String
title = textWithout unprintable id

-- | Text on any number of lines, not only spaces. Each line ends in a line feed alone.
about :: Reader String
about = textWithout (\char -> char /= '\n' && unprintable char) unix
  where
    unix ('\r' : '\n' : rest) = '\n' : unix rest
    unix (char : rest) = char : unix rest
    unix [] = []

textWithout :: (Char -> Bool) -> (String -> String) -> Reader String
textWithout refused change field value = do
    text <- change <$> string field value
    when (all isSpace text) $ refuse field "must not be empty or only spaces"
    forM_ (find refused text) $ \char -> refuse field ("must not contain the character " ++ show char)
    pure text

-- | Whether a character ends a line or controls a terminal, so that no title has it.
unprintable :: Char -> Bool
unprintable char = isControl char || char `elem` ['\x2028', '\x2029']

-- | A file with its title and the text about it, each if it has a valid one.
data Titled = Titled !(Maybe String) !(Maybe String) deriving (Eq, Show)

-- | Read only what a file says about itself, if it is of the kind that has this field: valid TOML
-- with the field at its top level, whatever else is wrong with it.
readTitle :: String -> FilePath -> IO (Either LoadError (Maybe Titled))
readTitle kind path = readToml path $ \(MkTable fields) ->
    -- Strict, so that the rest of the file is not kept.
    if Map.member (Text.pack kind) fields
        then Right $! Just $! Titled (valid title "title" fields) (valid about "about" fields)
        else Right Nothing
  where
    valid reader field fields = either (const Nothing) Just . reader (Text.unpack field) . snd =<< Map.lookup field fields
