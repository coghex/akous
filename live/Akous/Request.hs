-- | What the requests are, and what each one does to the music.
module Akous.Request
    ( Prepared (..)
    , preparedSeconds
    , Request (..)
    , seekTo
    , levelTo
    , after
    ) where

import Akous.Engine
import Data.Unique (Unique)
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr)

-- | A track that is ready to be played, any number of times, by the 'Akous.Akous' that
-- prepared it. Two are equal only if they come from the same call of 'Akous.prepareTrack'.
data Prepared = Prepared
    { preparedName :: !Unique
    -- ^ No other has it.
    , preparedBy :: !Unique
    , preparedRate :: !Int
    , preparedMaterial :: !(ForeignPtr Material)
    , preparedFrames :: !Word64
    }

instance Eq Prepared where
    a == b = preparedName a == preparedName b

-- | Only for people to read, since equal lengths do not mean equal tracks.
instance Show Prepared where
    show track = "<a prepared track of " ++ show (preparedSeconds track) ++ " s>"

-- | How long a track lasts, with its tail, in seconds. It is the length that 'Akous.status'
-- gives while the track is the current one.
preparedSeconds :: Prepared -> Double
preparedSeconds track = fromIntegral (preparedFrames track) / fromIntegral (preparedRate track)

-- | Places are in frames.
data Request
    = Play !Prepared
    | Pause
    | Resume
    | Stop
    | Seek !Word64
    | SetLevel !Double
    | SetEffectsLevel !Double
    | Neither
    -- ^ Accepted like any other, but its value was not a number.

-- | To seconds from the beginning, at a rate. The exact value is rounded to the nearest
-- frame, and to the later of two that are equally near.
seekTo :: Int -> Double -> Request
seekTo rate seconds
    | isNaN seconds = Neither
    | isInfinite seconds = Seek (if seconds > 0 then maxBound else 0)
    | otherwise = Seek (fromInteger (max 0 (min (toInteger (maxBound :: Word64)) nearest)))
  where
    nearest = floor (toRational seconds * fromIntegral rate + 1 / 2)

-- | To a level from 0 to 1, given which one to set.
levelTo :: (Double -> Request) -> Double -> Request
levelTo set level
    | isNaN level = Neither
    | otherwise = set (max 0 (min 1 level))

-- | The music after a request, given what it was before. The engine does the same.
after :: Now -> Request -> Now
after now request = case (request, now) of
    (Play track, _) -> beginning (preparedFrames track)
    (Pause, Now Playing position total) -> Now Paused position total
    (Resume, Now Paused position total) -> Now Playing position total
    (Resume, Now Stopped position total)
        | position < total -> Now Playing position total
        | otherwise -> beginning total
    (Stop, Now _ _ total) -> Now Stopped 0 total
    (Seek place, Now Stopped _ total) -> Now Stopped (min place total) total
    (Seek place, Now state _ total)
        | place >= total -> Now Finished total total
        | state == Paused -> Now Paused place total
        | otherwise -> Now Playing place total
    _ -> now
  where
    beginning total = Now (if total == 0 then Finished else Playing) 0 total
