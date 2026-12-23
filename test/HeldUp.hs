module HeldUp (heldUp) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forever)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTime)

-- The longest time another thread was held up, as a share of the whole.
heldUp :: IO () -> IO Double
heldUp work = do
    latest <- getMonotonicTime >>= newIORef
    longest <- newIORef 0
    let note = do
            now <- getMonotonicTime
            previous <- readIORef latest
            writeIORef latest now
            modifyIORef' longest (max (now - previous))
    bracket (forkIO (forever (threadDelay 200 >> note))) killThread $ \_ -> do
        start <- getMonotonicTime
        writeIORef latest start
        work
        note
        finish <- getMonotonicTime
        (/ (finish - start)) <$> readIORef longest
