module Strikes (Strike (..), striking) where

import Akous
import Data.Word (Word64)

-- | The frame, instrument, key, velocity, level, pan and hold time of an effect.
data Strike = Strike Word64 Int Int Int Double Double Double

striking :: [Instrument] -> [Strike] -> Double -> Effects
striking patches strikes = Effects patches
    [Trigger frame patch key velocity level pan hold | Strike frame patch key velocity level pan hold <- strikes]
