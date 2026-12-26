-- | Effects, and the rules their settings follow wherever they come from.
module Akous.Effect (Effect (..), checkEffect, checkInstruments) where

import Akous.Fault
import Akous.Instrument (Instrument)
import Control.Monad (forM_, unless, when)

-- | One note of an instrument, which varies each time that it is triggered.
--
-- One of its instruments plays, chosen at random. If there are two or more, it is never the
-- one that played last. Each instrument by itself is driven as it would be in music, and a
-- 'Mono' one cuts only what it plays itself in this effect. The takes of a sample go on in
-- turn for each effect.
--
-- A trigger is skipped if the effect already sounds as often as its limit allows, or if no
-- voice is free. One that is skipped cuts nothing, uses no take and did not play. A note
-- sounds until its release has ended. One that has been cut, or that the new one would
-- cut, does not count for the limit, but it keeps its voice for the 5 ms in which it fades.
--
-- The variations depend on 'Akous.noiseSeed', on the place of the trigger among all triggers, on the
-- effect, and on which of its instruments played last.
data Effect = Effect
    { effectInstruments :: [Instrument]
    -- ^ At least one, and each has a source at the key and velocity.
    , effectKey :: Int
    , effectVelocity :: Int
    -- ^ Both from 0 to 127.
    , effectHoldMs :: Double
    -- ^ How long the note is held, to the nearest frame, before its release begins.
    , effectLevel :: Double
    -- ^ From zero to one. It applies after the instrument's own.
    , effectPitchVariationCents :: Double
    -- ^ From 0 to 1200. The note goes up or down by at most this much. That moves its
    -- oscillators and recordings, also those that do not follow pitch, and nothing else.
    , effectLevelVariationDb :: Double
    -- ^ From 0 to 60. The note is quieter by at most this much.
    , effectLimit :: Maybe Int
    -- ^ How many of its notes can sound at once, at least 1. Without it only the voices
    -- of all effects limit them.
    , effectTitle :: Maybe String
    -- ^ What a person knows it by. From a file it is one line of text with no control
    -- characters. This and what follows change nothing about the sound.
    , effectFiles :: [FilePath]
    -- ^ Every file that the effect was loaded from, each path once: the effect, the
    -- instruments and their recordings. A relative path starts where the one given to
    -- 'Akous.loadEffect' does. There are none if it was made in Haskell.
    , effectInstrumentFiles :: [FilePath]
    -- ^ The instrument files that the effect names, in its order and each path once. The
    -- paths are as in 'effectFiles'.
    } deriving (Eq, Show)

-- | Everything about an effect but its instruments.
checkEffect :: Maybe Int -> Effect -> Either Fault ()
checkEffect rate effect = do
    midi "effectKey" "key" (effectKey effect)
    midi "effectVelocity" "velocity" (effectVelocity effect)
    number "effectHoldMs" "hold_ms" "must be finite and not negative" (validTime rate) (effectHoldMs effect)
    range "effectLevel" "level" 0 1 (effectLevel effect)
    range "effectPitchVariationCents" "pitch_variation_cents" 0 1200 (effectPitchVariationCents effect)
    range "effectLevelVariationDb" "level_variation_db" 0 60 (effectLevelVariationDb effect)
    forM_ (effectLimit effect) $ \limit ->
        unless (limit >= 1) $ Left (Fault "effectLimit" "limit" ("must be at least 1 (found " ++ show limit ++ ")"))
  where
    midi field key value = unless (value >= 0 && value <= 127) $
        Left (Fault field key ("must be from 0 to 127 (found " ++ show value ++ ")"))

checkInstruments :: [instrument] -> Either Fault ()
checkInstruments instruments =
    when (null instruments) (Left (Fault "effectInstruments (none)" "instruments" "must not be empty"))
