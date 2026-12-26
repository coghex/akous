-- | What must sound as it did before effects could vary: the first-listen piece, and a
-- piece of music with effects over it.
module Unchanged (pieces, checksum, sums, arithmetic) where

import Akous
import Data.Bits (shiftR, xor)
import Data.List (sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import FirstListen (defaultOptions, renderPiece)
import GHC.Float (castFloatToWord32, float2Double)
import Strikes (Strike (..), striking)

-- | The same number means that this system calculates to the same bits.
foreign import ccall unsafe "test_arithmetic" arithmetic :: Word64

-- | Each with its samples and the number of effects that are skipped.
pieces :: [(String, IO (Vector.Vector Float, Word64))]
pieces = [("the first-listen piece", heard (renderPiece defaultOptions)), ("a piece of music with effects over it", heard busy)]
  where
    heard run = do
        rendering <- run >>= either (fail . show) pure
        output <- audioSamples (renderedAudio rendering)
        pure (Vector.fromList output, skippedEffects rendering)

checksum :: Vector.Vector Float -> Word64
checksum = Vector.foldl' (\hash value -> (hash `xor` fromIntegral (castFloatToWord32 value)) * 0x100000001b3) 0xcbf29ce484222325

-- | For each second, the sum of all samples, each times a number from -1 to 1 that depends
-- on its place alone. Rounding hardly moves it, and any other change does.
sums :: Vector.Vector Float -> [Double]
sums output = [ Vector.sum (Vector.imap (\i value -> float2Double value * weight (from + i)) (Vector.slice from (min 96000 (Vector.length output - from)) output))
              | from <- [0, 96000 .. Vector.length output - 1] ]
  where
    weight place = fromIntegral (mixed (fromIntegral place + 1) `shiftR` 11) / 2 ^ (52 :: Int) - 1
    mixed n = step 31 1 (step 27 0x94d049bb133111eb (step 30 0xbf58476d1ce4e5b9 (n * 0x9e3779b97f4a7c15)))
    step bits factor z = (z `xor` (z `shiftR` bits)) * factor :: Word64

-- | Everything that an instrument and a mix can have, with effects that end, are cut and
-- are skipped.
busy :: IO (Either RenderError Rendering)
busy = render (RenderSettings 44100 5 3 77) music effects [220500]
  where
    music = Music
        { musicChannels = [ Channel swept (Just 1) 0.8 (-0.3) Nothing, Channel recorded (Just 1) 0.7 0.4 Nothing
                          , Channel struck Nothing 0.6 0 (Just 1), Channel vowel Nothing 0.5 0.2 (Just 1) ]
        , musicGroups = [Group (Just 0.3) (Just (Compressor (-20) 3 5 200)) (Just (Reverb 0.3 1.2))]
        , musicEvents = sortOn eventFrame
            ([ event | n <- [0 .. 39], let channel = 1 + fromIntegral n `mod` 4, let key = 40 + fromIntegral (n * 7 `mod` 36)
                     , event <- [Event (4700 * n) channel (NoteOn key (60 + fromIntegral n)), Event (4700 * n + 9000) channel (NoteOff key)] ]
             ++ [Event (9100 * n) 1 (ControlChange 74 (fromIntegral (n * 37 `mod` 128))) | n <- [0 .. 20]])
        , musicBus = defaultMusicBus
        }
    effects = striking [struck, recorded, pick, vowel]
        [ Strike (3001 * n) patch key velocity (0.3 + fromIntegral (n `mod` 5) / 10) (fromIntegral (n `mod` 9) / 4 - 1) hold
        | n <- [0 .. 69]
        , let (patch, key, velocity, hold) = sounds !! fromIntegral (n * 5 `mod` 7) ] 0.7
    sounds = [(1, 60, 127, 30), (3, 47, 90, 80), (2, 64, 100, 400), (2, 81, 127, 17.3), (3, 72, 80, 0), (3, 90, 127, 55.5), (4, 52, 110, 120)]
    swept = Instrument [Oscillator Saw 8 (-6) 0.4 (-0.5), Oscillator Square 16 3 0.3 0.5] [Noise Pink 0.1] []
        (Just (LadderFilter 700 0.4 (Envelope 3 90 0.4 60) 2 1)) (Envelope 4 60 0.7 90) 0.3 0.8 0 Poly
        [Control 74 FilterCutoff 200 5000] []
    recorded = Instrument [] []
        [ Sample 60 True (0, 127) (0, 127) 0.6 [-0.7, 0.6] (Just (Loop 20 90 15)) [audio 1 44100 5000, audio 2 48000 6000, audio 3 96000 11000]
        , Sample 50 False (0, 80) (95, 127) 0.4 [0] Nothing [audio 4 44100 3000, audio 5 32000 2500] ]
        Nothing (Envelope 1 0 1 70) 0 0.7 0.1 Poly [] []
    pick = Instrument [Oscillator Sine 4 0 0.5 0] [Noise White 0.3] [] Nothing (Envelope 0 40 0.2 25) 0.6 0.8 (-0.2) Poly [] []
    struck = pick {oscillators = [Oscillator Saw 8 0 0.4 0.3], instrumentMode = Mono, amplitudeEnvelope = Envelope 1 30 0.5 200}
    vowel = swept {instrumentFormants = [Formant 420 4 2, Formant 2300 8 0.7], instrumentControls = [], ladderFilter = Nothing}
    audio seed rate frames = Recording rate (Vector.generate frames
        (\i -> realToFrac (0.7 * sin (2 * pi * (110 * seed) * fromIntegral i / fromIntegral rate :: Double)
                           + 0.0002 * fromIntegral ((i * i * 79 + i * 104729) `mod` 1009))))
