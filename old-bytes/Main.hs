-- | Print what the code before issue 39 renders, for the test that nothing has changed.
module Main (main) where

import Control.Monad (forM_)
import qualified Data.Vector.Storable as Vector
import System.Info (arch, os)
import Unchanged

main :: IO ()
main = do
    putStrLn ("old bytes on " ++ os ++ " " ++ arch ++ ": arithmetic " ++ show arithmetic)
    forM_ pieces $ \(name, run) -> do
        (output, skipped) <- run
        putStrLn ("old bytes: " ++ name ++ ": " ++ show (Vector.length output) ++ " samples, "
                  ++ show skipped ++ " skipped, checksum " ++ show (checksum output))
        putStrLn ("old bytes: sums " ++ show (sums output))
