-- | A program that has only the library. It plays the end of a track in silence, and checks
-- that this takes as long as it should.
module Main (main) where

import Akous
import Control.Concurrent (forkIO, killThread, rtsSupportsBoundThreads, threadDelay)
import Control.Exception (bracket, displayException)
import Control.Monad (forever, unless, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)

main :: IO ()
main = getArgs >>= \arguments -> case arguments of
    [path] -> loadTrack path >>= either (die . displayException) (withAkous defaultSettings {settingsOutput = Silence} . playEnd)
    _ -> die "Usage: example TRACK"

playEnd :: Track -> Akous -> IO ()
playEnd file akous = do
    (track, whole, longest) <- watched (prepareTrack akous file >>= either (die . show) pure)
    printf "Prepared in %.3f s. Another thread stood still for %.3f s at most.\n" whole longest
    when (rtsSupportsBoundThreads && longest > 0.5 && longest > whole / 2) $ die "The preparation held it up."

    accepted <- play akous track
    total <- statusLength <$> status akous
    moved <- seek akous (total - 2)
    unless (accepted == Accepted && moved == Accepted) $ die "A request was refused."
    start <- getMonotonicTime
    let wait = do
            now <- status akous
            late <- subtract start <$> getMonotonicTime
            unless (statusMusic now == Finished) $ do
                when (late > 60) $ die ("It does not end: " ++ show now)
                threadDelay 10000 >> wait
    wait
    finish <- getMonotonicTime
    printf "The last 2 s took %.2f s.\n" (finish - start)
    when (finish - start < 1.9) $ die "That is too fast."

-- | Do something, and say how long it took, and the longest that another thread stood still.
watched :: IO a -> IO (a, Double, Double)
watched action = do
    latest <- getMonotonicTime >>= newIORef
    longest <- newIORef 0
    let note = do
            now <- getMonotonicTime
            before <- readIORef latest
            writeIORef latest now
            modifyIORef' longest (max (now - before))
    bracket (forkIO (forever (threadDelay 200 >> note))) killThread $ \_ -> do
        start <- getMonotonicTime
        result <- action
        note
        finish <- getMonotonicTime
        (,,) result (finish - start) <$> readIORef longest
