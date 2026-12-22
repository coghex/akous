-- | Synthesized stand-ins for the owner's guitar recordings.
module StandIn
    ( chordTake
    , strikeTake
    ) where

import Akous (Recording (..))
import Control.Monad (forM_)
import Data.Bits (shiftR, xor)
import qualified Data.Vector.Storable as Vector
import qualified Data.Vector.Storable.Mutable as Mutable
import Data.Word (Word64)

rate :: Int
rate = 48000

frames :: Double -> Int
frames seconds = round (seconds * fromIntegral rate)

-- Numbers from zero to one that depend only on a seed and a place.
random :: Word64 -> Int -> Double
random seed place = fromIntegral (mixed `shiftR` 11) / 2 ^ (53 :: Int)
  where
    mixed = step 31 1 (step 27 0x94d049bb133111eb (step 30 0xbf58476d1ce4e5b9
        ((seed + 1) * 0x9e3779b97f4a7c15 + fromIntegral place * 0xd1b54a32d192ed03)))
    step bits factor z = (z `xor` (z `shiftR` bits)) * factor :: Word64

around :: Double -> Double -> Double
around spread x = spread * (2 * x - 1)

-- | A pick stroke at a time in seconds, with a strength.
type Stroke = (Double, Double)

-- | A plucked string: bursts of noise circulating in a delay one period long,
-- losing a little of its top end on each trip.
string :: Word64 -> Double -> Double -> Double -> Int -> [Stroke] -> Vector.Vector Double
string seed frequency ringSeconds softness total strokes = Vector.create $ do
    wave <- Mutable.replicate total 0
    forM_ (zip [0 ..] strokes) $ \(n, (time, strength)) -> do
        let start = frames time
            burst = \i -> random (seed + 7919 * n) i * 2 - 1
        forM_ [0 .. min (ceiling period) (total - start) - 1] $ \i ->
            Mutable.modify wave
                (+ strength * ((1 - softness) * burst (i + 1) + softness * burst i)) (start + i)
    -- The strokes are written first and the string's motion added in place.
    forM_ [whole + 2 .. total - 1] $ \i -> do
        a <- Mutable.unsafeRead wave (i - whole)
        b <- Mutable.unsafeRead wave (i - whole - 1)
        c <- Mutable.unsafeRead wave (i - whole - 2)
        let returned = 0.5 * ((1 - part) * a + b + part * c)
        Mutable.unsafeModify wave (+ loss * returned) i
    pure wave
  where
    period = fromIntegral rate / frequency
    whole = floor (period - 0.5) :: Int
    part = period - 0.5 - fromIntegral whole
    loss = 10 ** (-3 * period / (ringSeconds * fromIntegral rate))

lowPass, highPass :: Double -> Vector.Vector Double -> Vector.Vector Double
lowPass hz = Vector.postscanl' (\y x -> y + gain * (x - y)) 0
  where gain = 1 - exp (-2 * pi * hz / fromIntegral rate)
highPass hz wave = Vector.zipWith (-) wave (lowPass hz wave)

-- | Bring the highest peak to a level and store it.
record :: Double -> Vector.Vector Double -> Recording
record level wave = Recording rate (Vector.map (\x -> realToFrac (x * level / loudest)) wave)
  where loudest = max 1e-9 (Vector.foldl' (\peak x -> max peak (abs x)) 0 wave)

-- | One performance of a chord, picked over and over for some seconds and then
-- left to ring, through an overdriven amplifier. The strings distort together.
-- Tuning, timing, strength and tone all differ with the seed, as they would
-- between two performances by the same player.
chordTake :: Word64 -> [Double] -> Double -> Double -> Recording
chordTake seed notes pickedSeconds seconds = record 0.9 (cabinet (Vector.map amplifier (highPass 90 strings)))
  where
    total = frames seconds
    vary place spread = around spread (random seed place)
    interval = 0.155 + vary 1 0.008
    strokes = (0.004, 1) :
        [ (n * interval + vary (10 + 2 * round n) 0.012, 0.5 + vary (11 + 2 * round n) 0.15)
        | n <- takeWhile (\n -> n * interval < pickedSeconds) [1 ..] ]
    strings = foldr1 (Vector.zipWith (+))
        [ string (seed * 31 + fromIntegral i) (frequency * 2 ** (vary (1000 + i) 5 / 1200)) 9 0.6 total
            [(time + fromIntegral i * (0.005 + vary 2 0.003), strength) | (time, strength) <- strokes]
        | (i, frequency) <- zip [0 ..] notes ]
    drive = 5 + vary 3 1
    amplifier x = tanh (drive * x + 0.15) - tanh 0.15
    tone = 3600 + vary 4 500
    cabinet = highPass 70 . lowPass tone . lowPass tone

-- | One dry strike of a pick on a string at the given pitch.
strikeTake :: Word64 -> Double -> Recording
strikeTake seed frequency = record 1 (Vector.imap (\i x -> fade i * x) (Vector.zipWith (+) click struck))
  where
    total = frames 1.2
    struck = highPass 250 (string seed frequency 1.4 0.1 total [(0, 1)])
    click = Vector.generate total $ \i ->
        0.9 * (random (seed + 5) i * 2 - 1) * exp (-(fromIntegral i / (0.0025 * fromIntegral rate)))
    -- Reach silence by the end of the take.
    fade i = min 1 (fromIntegral (total - i) / fromIntegral (frames 0.3))
