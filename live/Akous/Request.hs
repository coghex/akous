-- | What the requests are, and what each one does to the music.
module Akous.Request
    ( Prepared (..)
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
-- prepared it.
data Prepared = Prepared
    { preparedBy :: !Unique
    , preparedMaterial :: !(ForeignPtr Material)
    , preparedFrames :: !Word64
    }

-- | Places are in frames.
data Request
    = Play !Prepared
    | Pause
    | Resume
    | Stop
    | Seek !Word64
    | SetLevel !Double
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

levelTo :: Double -> Request
levelTo level
    | isNaN level = Neither
    | otherwise = SetLevel (max 0 (min 1 level))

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
