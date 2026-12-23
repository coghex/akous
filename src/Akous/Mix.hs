-- | How music is mixed, and the rules those settings follow wherever they come
-- from.
module Akous.Mix
    ( Group (..)
    , Compressor (..)
    , Reverb (..)
    , MusicBus (..)
    , defaultMusicBus
    , checkPlace
    , checkGroup
    , checkCompressor
    , checkReverb
    , checkMusicBus
    ) where

import Akous.Fault
import Control.Monad (forM_)

-- | Processing applied in this order to the sum of a group's instruments.
-- 'Nothing' leaves the signal unchanged. Drive ranges from zero to one.
data Group = Group
    { groupDrive :: Maybe Double
    , groupCompressor :: Maybe Compressor
    , groupReverb :: Maybe Reverb
    } deriving (Eq, Show)

-- | A level above the threshold rises by only one decibel for each 'ratio'
-- decibels of input. Levels are peaks relative to full scale. The threshold
-- ranges from -100 to 0, and the ratio is at least one. Both channels are turned
-- down together. No gain is added to make up for the reduction.
data Compressor = Compressor
    { thresholdDb :: Double
    , ratio :: Double
    , compressorAttackMs :: Double
    , compressorReleaseMs :: Double
    } deriving (Eq, Show)

-- | An amount of zero is dry and one is only reverb. The tail falls by 60 dB in
-- the decay time, from 0.1 to 60 seconds.
data Reverb = Reverb
    { reverbAmount :: Double
    , reverbDecaySeconds :: Double
    } deriving (Eq, Show)

-- | Processing of all the music, applied in this order. For the first three,
-- 'Nothing' leaves the signal unchanged.
data MusicBus = MusicBus
    { musicCompressor :: Maybe Compressor
    , musicSaturation :: Maybe Double
    -- ^ From zero to one, as for drive.
    , musicTopHz :: Maybe Double
    -- ^ Where the softened top end begins, from 20 to 20000 and below half the
    -- sample rate. Sound above it falls away by 12 dB an octave, so a lower
    -- frequency removes more.
    , musicLevel :: Double
    -- ^ From zero to four. Above one makes up for the level lost to compression.
    , musicCeiling :: Double
    -- ^ The highest sample value the music can reach, from zero to one. It
    -- always applies, and what is left above it is room for effects.
    } deriving (Eq, Show)

-- | Starting values, to be settled by listening: compression of 4 to 1 above
-- -18 dB, with an attack of 10 ms and a release of 250 ms, saturation of 0.3, a
-- top end softened from 6000 Hz, a level of 1 and a ceiling of 0.5 (-6 dB).
defaultMusicBus :: MusicBus
defaultMusicBus = MusicBus
    { musicCompressor = Just (Compressor (-18) 4 10 250)
    , musicSaturation = Just 0.3
    , musicTopHz = Just 6000
    , musicLevel = 1
    , musicCeiling = 0.5
    }

-- | The level and pan that a channel adds to those of its instrument.
checkPlace :: Double -> Double -> Either Fault ()
checkPlace level pan = do
    range "channelLevel" "level" 0 1 level
    range "channelPan" "pan" (-1) 1 pan

-- | A group's compressor and reverb are checked by themselves, as any are.
checkGroup :: Group -> Either Fault ()
checkGroup group = forM_ (groupDrive group) (range "groupDrive" "drive" 0 1)

checkCompressor :: Maybe Int -> Compressor -> Either Fault ()
checkCompressor rate compressor = do
    range "thresholdDb" "threshold_db" (-100) 0 (thresholdDb compressor)
    number "ratio" "ratio" "must be finite and at least 1" (\x -> finite x && x >= 1) (ratio compressor)
    time "compressorAttackMs" "attack_ms" (compressorAttackMs compressor)
    time "compressorReleaseMs" "release_ms" (compressorReleaseMs compressor)
  where
    time field key = number field key "must be finite and not negative" (validTime rate)

checkReverb :: Reverb -> Either Fault ()
checkReverb reverb = do
    range "reverbAmount" "amount" 0 1 (reverbAmount reverb)
    number "reverbDecaySeconds" "decay_seconds" "must be from 0.1 to 60" (within 0.1 60) (reverbDecaySeconds reverb)

-- | The compressor is checked by itself, as any is.
checkMusicBus :: Maybe Int -> MusicBus -> Either Fault ()
checkMusicBus rate bus = do
    forM_ (musicSaturation bus) (range "musicSaturation" "saturation" 0 1)
    forM_ (musicTopHz bus) $ \hz -> do
        range "musicTopHz" "top_hz" 20 20000 hz
        forM_ rate $ \r -> number "musicTopHz (Nyquist)" "top_hz" "must be below half the sample rate"
            (< fromIntegral r / 2) hz
    range "musicLevel" "level" 0 4 (musicLevel bus)
    range "musicCeiling" "ceiling" 0 1 (musicCeiling bus)
