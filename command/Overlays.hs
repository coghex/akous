-- | The effects that a command plays over a track.
module Overlays (Overlay (..), overlay, startFrame) where

import Data.Char (isDigit)

-- | An effect file and when it plays, in seconds, which is not negative. The time is exact,
-- because a 'Double' near the middle of two frames could be nearer to the wrong one.
data Overlay = Overlay
    { overlayFile :: FilePath
    , overlaySeconds :: Rational
    } deriving (Eq, Show)

-- | Read @FILE\@SECONDS@, or say what is wrong with it. The last @\@@ is the one that counts.
overlay :: String -> Either String Overlay
overlay text = case break (== '@') (reverse text) of
    (emit, '@' : elif) | not (null emit || null elif) -> Overlay (reverse elif) <$> decimal (reverse emit)
    _ -> Left "must be an effect file and a time, such as strike.toml@1.5"

decimal :: String -> Either String Rational
decimal text = case span isDigit text of
    (whole@(_ : _), "") -> Right (fromInteger (read whole))
    (whole@(_ : _), '.' : part@(_ : _)) | all isDigit part ->
        Right (fromInteger (read (whole ++ part)) / 10 ^ length part)
    _ -> Left "the time must be a decimal number of seconds, zero or more, such as 1.5"

-- | The nearest frame at a sample rate, and the later of two that are equally near.
startFrame :: Int -> Overlay -> Integer
startFrame rate timed = floor (overlaySeconds timed * fromIntegral rate + 1 / 2)
