{-# LANGUAGE OverloadedStrings #-}

-- | What a track file says about itself, for a person to read.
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

-- | A track file, with its title if it has a valid one.
data Titled = Titled !(Maybe String) deriving (Eq, Show)

-- | Read only what a track file is called. A file is one if it is valid TOML with a
-- @score@ at its top level, whatever else is wrong with it.
readTitle :: FilePath -> IO (Either LoadError (Maybe Titled))
readTitle path = readToml path $ \(MkTable fields) ->
    -- Strict, so that the rest of the file is not kept.
    if Map.member "score" fields
        then Right $! Just $! Titled (either (const Nothing) Just . title "title" . snd =<< Map.lookup "title" fields)
        else Right Nothing
