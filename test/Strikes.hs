-- | Single notes of instruments, each as an effect that does not vary.
module Strikes (Strike (..), effectOf, sourced, striking) where

import Akous
import Data.List (elemIndex, nub)
import Data.Maybe (fromJust)
import Data.Word (Word64)

-- | The frame, instrument, key, velocity, level, pan and hold time of an effect. Instruments
-- are numbered from one.
data Strike = Strike
    { strikeFrame :: Word64
    , strikeInstrument :: Int
    , strikeKey :: Int
    , strikeVelocity :: Int
    , strikeLevel :: Double
    , strikePan :: Double
    , strikeHoldMs :: Double
    }

-- | An effect with one instrument, a key, a velocity and a hold time.
effectOf :: Instrument -> Int -> Int -> Double -> Effect
effectOf patch key velocity hold = Effect [patch] key velocity hold 1 0 0 Nothing Nothing [] []

-- | Whether an instrument has a source at a key and a velocity.
sourced :: Instrument -> Int -> Int -> Bool
sourced patch key velocity = not (null (oscillators patch) && null (noises patch)) || any plays (instrumentSamples patch)
  where
    plays sample = key `elem` range (sampleKeys sample) && velocity `elem` range (sampleVelocities sample)
    range (lowest, highest) = [lowest .. highest]

-- | The strikes at an effects level, with an effect for each different note among them. Those
-- without a source are left out, because an effect must have one.
striking :: [Instrument] -> [Strike] -> Double -> Effects
striking patches strikes = Effects
    [effectOf (patches !! (instrument - 1)) key velocity hold | (instrument, key, velocity, hold) <- notes]
    [Trigger (strikeFrame strike) (1 + fromJust (elemIndex (note strike) notes)) (Placement (strikeLevel strike) (strikePan strike)) | strike <- heard]
  where
    heard = [strike | strike <- strikes, sourced (patches !! (strikeInstrument strike - 1)) (strikeKey strike) (strikeVelocity strike)]
    notes = nub (map note heard)
    note (Strike _ instrument key velocity _ _ hold) = (instrument, key, velocity, hold)
