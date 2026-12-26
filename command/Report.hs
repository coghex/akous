-- | What a command says about what it rendered.
module Report (report) where

import Akous
import Text.Printf (printf)

-- | The length, peak level and whether the safety clamp was reached. Then how many effects
-- were skipped, if any were.
report :: Rendering -> IO String
report rendering = do
    let audio = renderedAudio rendering
        seconds = fromIntegral (audioFrames audio) / fromIntegral (audioRate audio) :: Double
        skipped = skippedEffects rendering
    peak <- realToFrac <$> audioPeak audio :: IO Double
    pure (printf "Length: %.1f seconds\nPeak level: %.3f of full scale (%.1f dB)\nSafety clamp: %s\n"
        seconds peak (20 * logBase 10 peak)
        (if outputClamped rendering then "REACHED" else "not reached")
        ++ (if skipped > 0 then "Effects skipped: " ++ show skipped ++ "\n" else ""))
