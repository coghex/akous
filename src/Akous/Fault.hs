-- | The rules that settings follow wherever they come from.
module Akous.Fault
    ( Fault (..)
    , range
    , number
    , validTime
    , within
    , finite
    , framesIn
    , nearWhole
    ) where

import Control.Monad (unless)

-- | A setting that breaks a rule: its field in Haskell, its field in a file, and
-- what is wrong with it.
data Fault = Fault
    { faultField :: String
    , faultKey :: String
    , faultProblem :: String
    }

-- A check of settings takes the sample rate if there is one. Without it, only what
-- is wrong at every rate is a fault.

range :: String -> String -> Int -> Int -> Double -> Either Fault ()
range field key lo hi = number field key ("must be from " ++ show lo ++ " to " ++ show hi)
    (within (fromIntegral lo) (fromIntegral hi))

number :: String -> String -> String -> (Double -> Bool) -> Double -> Either Fault ()
number field key rule valid value =
    unless (valid value) (Left (Fault field key (rule ++ " (found " ++ show value ++ ")")))

-- | A time in milliseconds is finite, in frames too, and not negative.
validTime :: Maybe Int -> Double -> Bool
validTime rate ms = finite ms && ms >= 0 && maybe True (\r -> finite (framesIn r ms)) rate

within :: Double -> Double -> Double -> Bool
within lo hi value = value >= lo && value <= hi

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

-- | Convert milliseconds to frames.
framesIn :: Int -> Double -> Double
framesIn rate ms = fromRational (nearWhole (toRational ms * fromIntegral rate / 1000))

-- | Few times that are a whole number of frames are an exact 'Double' in seconds or
-- milliseconds, so a result as near to a whole number as the rounding of the time
-- can bring it is taken as that number.
nearWhole :: Rational -> Rational
nearWhole x
    | abs (x - whole) * 2 ^ (51 :: Int) <= x = whole
    | otherwise = x
  where
    whole = fromInteger (round x)
