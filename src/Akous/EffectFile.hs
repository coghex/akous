{-# LANGUAGE OverloadedStrings #-}

-- | Reading an effect from a TOML file, with the files that it names.
module Akous.EffectFile (loadEffect) where

import Akous.Effect
import Akous.Instrument (hasSource)
import Akous.InstrumentFile (noteKey, noteName)
import Akous.KitFile (Named, inside, readInstrument)
import Akous.LoadError
import Akous.TomlFile
import Akous.TrackText (title)
import Control.Exception (try)
import Control.Monad (foldM_, forM)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import System.FilePath (replaceFileName)
import Toml.Semantics (Table')
import Toml.Syntax (Position)

-- | Read an effect file, and the instruments that it names by paths relative to it. A
-- field that is not known, and a value that 'Akous.render' would refuse at every sample
-- rate, are errors. So are a drum kit, an instrument without a source at the effect's key
-- and velocity, and a path that is listed twice, written the same way. A file that is not
-- an ordinary one, such as a pipe or a device, is not opened.
--
-- An error in an instrument file is an error in the effect, at the place of the
-- instrument, counted from one. Its problem is the whole message for that file.
loadEffect :: FilePath -> IO (Either LoadError Effect)
loadEffect path = readToml path effectFrom >>= either (pure . Left) (try . addInstruments path)

-- | Read the instruments, once the effect file is known to be right. Throws a 'LoadError'.
addInstruments :: FilePath -> (Effect, [Named]) -> IO Effect
addInstruments path (effect, names) = do
    found <- forM names $ \named -> inside path named $ \file ->
        (>>= sourced file) <$> readInstrument "an effect plays only instruments" file
    let files = nubOrd (map (replaceFileName path . snd) names)
    pure effect
        { effectInstruments = map fst found
        , effectFiles = nubOrd (path : files ++ concatMap snd found)
        , effectInstrumentFiles = files
        }
  where
    (key, velocity) = (effectKey effect, effectVelocity effect)
    sourced file read'
        | hasSource key velocity (fst read') = Right read'
        | otherwise = Left (loadError file ("has no source at key " ++ show key ++ " (" ++ noteName key
            ++ ") and velocity " ++ show velocity))

-- | An effect without what its files hold, and the path of each instrument.
effectFrom :: Table' Position -> Load (Effect, [Named])
effectFrom contents = do
    top <- section "" ["title", "instruments", "key", "hold_ms", "velocity", "level", "pitch_variation_cents", "level_variation_db", "limit"] contents
    name <- optional top "title" title
    names <- required top "instruments" (list "a list of instrument files" (\field value -> (,) field <$> string field value))
    obey top (checkInstruments names)
    foldM_ different Map.empty names
    result <- Effect [] <$> required top "key" noteKey
        <*> (fromMaybe 127 <$> optional top "velocity" (wholeNumber 0 127))
        <*> required top "hold_ms" number <*> numberOr 1 top "level"
        <*> numberOr 0 top "pitch_variation_cents" <*> numberOr 0 top "level_variation_db"
        <*> optional top "limit" atLeastOne
        <*> pure name <*> pure [] <*> pure []
    (result, names) <$ obey top (checkEffect Nothing result)
  where
    different known (field, file) = case Map.lookup file known of
        Just other -> refuse field ("is the same file as " ++ other)
        Nothing -> pure (Map.insert file field known)
