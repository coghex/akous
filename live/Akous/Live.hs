{-# LANGUAGE LambdaCase #-}
-- | Music through the sound card. The functions that a game calls put requests in a queue,
-- a worker makes the performances that they need and hands them on, and the engine in C
-- carries them out.
module Akous.Live
    ( Akous
    , Settings (..)
    , Output (..)
    , defaultSettings
    , withAkous
    , Prepared
    , preparedSeconds
    , prepareWith
    , Accepted (..)
    , play
    , pause
    , resume
    , stop
    , seek
    , setMusicLevel
    , Status (..)
    , MusicState (..)
    , status
    -- * For tests
    , Means (..)
    , Driver (..)
    , usualMeans
    , outputDriver
    , withAkousBy
    ) where

import Akous.Engine hiding (Output)
import Akous.RenderError
import Akous.Request
import Control.Concurrent (forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (forM_, unless, void)
import Data.Foldable (find)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Unique (Unique, newUnique)
import Data.Word (Word64)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, touchForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, nullPtr)
import System.Timeout (timeout)

-- | Where the sound goes.
data Output
    = SoundCard
    -- ^ The system's default output, at its own rate. The sound follows it where it can
    -- when the default changes.
    | Silence
    -- ^ Nowhere. The music keeps its time, and no sound card is looked for.
    deriving (Eq, Show)

data Settings = Settings
    { settingsOutput :: Output
    , settingsVoices :: Int
    -- ^ How many notes of the music can sound at once, above zero. When there are more, a
    -- new one takes the voice of another.
    , settingsSeed :: Word64
    -- ^ Decides what the noise is.
    } deriving (Eq, Show)

-- | The sound card, and the voices and seed of @akous render@.
defaultSettings :: Settings
defaultSettings = Settings {settingsOutput = SoundCard, settingsVoices = 64, settingsSeed = 1}

-- | A request is refused, whatever it asks for, when 64 others have not been carried out
-- yet, and when the 'Akous' is closed. It then changes nothing. Any other is accepted, also
-- one that will do nothing.
data Accepted = Accepted | Refused deriving (Eq, Show)

-- | Plays music, one track at a time. It can be used from any thread, and from several at
-- the same time.
data Akous = Akous
    { identity :: !Unique
    , akousRate :: !Int
    , akousVoices :: !Int
    , akousSeed :: !Word64
    , akousState :: !(IORef State)
    , akousWake :: !(MVar ())
    -- ^ Filled when there is something for the worker to do.
    , akousBetween :: !(IO ())
    }

data State
    = Open !Link !Queue
    | Closed !Double
    -- ^ With the level that was last asked for.

-- | What is only there while the 'Akous' is open.
data Link = Link
    { linkEngine :: !(ForeignPtr Engine)
    , linkProblem :: !(IO (Maybe String))
    }

-- | What has been asked for.
data Queue = Queue
    { waiting :: !(Seq (Word64, Request))
    -- ^ Accepted, numbered and not in any report that the worker has seen. The last of them may
    -- have been carried out, by a block that is not at its end.
    , playedBefore :: !(Maybe Prepared)
    -- ^ The current track as it was before all that wait.
    , lastNumber :: !Word64
    , askedLevel :: !Double
    , noMemory :: !Bool
    -- ^ For the last performance that was needed.
    }

requestLimit :: Int
requestLimit = 64

-- | Open the output, run an action that plays music through it, and close it when the
-- action returns or throws. That stops what sounds at once, and does not wait for requests
-- that have not been carried out, or for a preparation that is still running.
--
-- The 'Akous' is closed then. It can still be used, but its requests are refused, its music
-- is stopped, and nothing can be prepared.
--
-- If there is no sound card, or it goes away and there is no other, music goes on in
-- silence, and 'status' says why.
--
-- Throws a 'RenderError' for a number of voices that 'Akous.render' would refuse, before it
-- opens anything.
--
-- Build the program with GHC's threaded runtime, which is the option @-threaded@. Then no
-- function here holds up another Haskell thread. With the other runtime all Haskell threads
-- stand still while a track is prepared, and for the few milliseconds that it takes to
-- start one or to go to another place in it. The sound goes on with both.
withAkous :: Settings -> (Akous -> IO a) -> IO a
withAkous = withAkousBy usualMeans

-- | What the worker and 'withAkous' work with, which tests replace.
data Means = Means
    { openDriver :: Output -> IO Driver
    , makePerformance :: Ptr Material -> Int -> Word64 -> IO (Ptr Performance)
    , freePerformance :: Ptr Performance -> IO ()
    , beforeCollecting :: IO ()
    -- ^ The worker does this each time before it frees what the engine gave back.
    , betweenReads :: IO ()
    -- ^ A request and 'status' do this between any two reads of what other threads change.
    , readClock :: IO Word64
    -- ^ The time of a request, by the clock of the output.
    }

-- | What asks the engine for frames, at a rate that does not change. After it is closed, it
-- does not use the engine any more. It can be closed twice.
data Driver = Driver
    { driverRate :: Int
    , startDriver :: Ptr Engine -> IO ()
    , closeDriver :: IO ()
    , driverProblem :: IO (Maybe String)
    }

usualMeans :: Means
usualMeans = Means
    { openDriver = \output -> outputDriver (output == SoundCard) nullPtr
    , makePerformance = createPerformance
    , freePerformance = destroyPerformance
    , beforeCollecting = pure ()
    , betweenReads = pure ()
    , readClock = clock
    }

outputDriver :: Bool -> Ptr Cards -> IO Driver
outputDriver wanted cards = do
    output <- newOutput wanted cards
    rate <- withForeignPtr output outputRate
    pure Driver
        { driverRate = rate
        , startDriver = \engine -> withForeignPtr output (`startOutput` engine)
        , closeDriver = withForeignPtr output closeOutput
        , driverProblem = withForeignPtr output outputProblem
        }

withAkousBy :: Means -> Settings -> (Akous -> IO a) -> IO a
withAkousBy means settings action = do
    unless (settingsVoices settings > 0) $ throwIO (RenderError "settingsVoices")
    -- Every performance that there is, with its track, whose material it needs.
    alive <- newIORef Map.empty
    let discard performance = mask_ $ do
            tracks <- readIORef alive
            freePerformance means performance
            forM_ (Map.lookup performance tracks) (touchForeignPtr . preparedMaterial)
            writeIORef alive (Map.delete performance tracks)
        discardAll = readIORef alive >>= mapM_ discard . Map.keys
    flip finally discardAll $ bracket (openDriver means (settingsOutput settings)) closeDriver $ \driver -> do
        engine <- newEngine (driverRate driver)
        name <- newUnique
        state <- newIORef (Open (Link engine (driverProblem driver)) (Queue Seq.empty Nothing 0 1 False))
        wake <- newEmptyMVar
        let akous = Akous name (driverRate driver) (settingsVoices settings) (settingsSeed settings) state wake (betweenReads means)
        -- The engine must stay until the driver is closed.
        withForeignPtr engine $ \running -> flip finally (closeDriver driver) $
            withWorker (work means akous running alive discard) $
                (startDriver driver running >> action akous) `finally` close akous

close :: Akous -> IO ()
close akous = atomicModifyIORef' (akousState akous) $ \state -> case state of
    Open _ queue -> (Closed (askedLevel queue), ())
    Closed _ -> (state, ())

withWorker :: IO () -> IO a -> IO a
withWorker worker action = do
    ended <- newEmptyMVar
    bracket (forkIOWithUnmask (\unmask -> unmask worker `finally` putMVar ended ()))
        -- It may be in a call to C for a moment, and must have ended before anything is freed.
        (\thread -> uninterruptibleMask_ (killThread thread >> takeMVar ended))
        (const action)

-- | The current track as the worker sees it, and its position if it is stopped. Only
-- requests stop a track or start one after that, so the worker knows for certain.
data Current = None | Current !Prepared !(Maybe Word64)

-- | Hand requests on to the engine in order, with the performances that they need, and free
-- those that it gives back.
work :: Means -> Akous -> Ptr Engine -> IORef (Map.Map (Ptr Performance) Prepared)
     -> (Ptr Performance -> IO ()) -> IO ()
work means akous engine alive discard = do
    limit <- performanceLimit
    let go done current = do
            collectAll
            (next, idle) <- nextAfter done
            case next of
                Nothing -> rest idle >> go done current
                Just (number, wanted) -> handOn number wanted current >>= go number

        nextAfter done = do
            carried <- reportCarried <$> report engine
            atomicModifyIORef' (akousState akous) $ \state -> case state of
                -- What has been carried out goes, or it would keep its track.
                Open link queue -> let (gone, left) = Seq.spanl ((<= carried) . fst) (waiting queue)
                                   in ( Open link queue {waiting = left, playedBefore = lastPlayed gone (playedBefore queue)}
                                      , (find ((> done) . fst) left, null left) )
                Closed _ -> (state, (Nothing, True))

        -- The audio thread cannot call when it gives something back or has carried something
        -- out, so look now and then while it could.
        rest idle = do
            none <- Map.null <$> readIORef alive
            if none && idle then takeMVar (akousWake akous) else void (timeout 20000 (takeMVar (akousWake akous)))

        collectAll = beforeCollecting means >> collecting
        collecting = do
            performance <- collect engine
            unless (performance == nullPtr) (discard performance >> collecting)

        handOn number wanted current = case (wanted, current) of
            (Play track, _) -> starting DoPlay track 0 (preparedFrames track)
            (Resume, Current track (Just place)) ->
                starting DoResume track (if place < preparedFrames track then place else 0) 0
            (Seek place, Current track Nothing) | place < preparedFrames track -> starting DoSeek track place place
            (Seek place, Current track (Just _)) ->
                Current track (Just (min place (preparedFrames track))) <$ plain DoSeek place 0
            (Seek place, _) -> current <$ plain DoSeek place 0
            (Stop, Current track _) -> Current track (Just 0) <$ plain DoStop 0 0
            (Stop, None) -> current <$ plain DoStop 0 0
            (Pause, _) -> current <$ plain DoPause 0 0
            (Resume, _) -> current <$ plain DoResume 0 0
            (SetLevel level, _) -> current <$ plain DoSetLevel 0 level
            (Neither, _) -> current <$ plain DoNothing 0 0
          where
            plain kind frame level = hand kind nullPtr frame level
            hand kind performance frame level = do
                sent <- readClock means >>= send engine number kind performance frame level
                unless sent (collectAll >> threadDelay 2000 >> hand kind performance frame level)
            -- With a performance that begins at a place, unless the track has no length.
            starting kind track place frame
                | preparedFrames track == 0 = Current track Nothing <$ plain kind frame 0
                | otherwise = do
                    performance <- make track place
                    remember number (performance == nullPtr)
                    if performance == nullPtr then pure current else
                        Current track Nothing <$ hand kind performance frame 0

        -- Every performance that is made has a place among those that the engine gives back.
        make track place = do
            living <- Map.size <$> readIORef alive
            if living >= limit then threadDelay 2000 >> collectAll >> make track place else mask_ $ do
                performance <- withForeignPtr (preparedMaterial track) $ \material ->
                    makePerformance means material (akousVoices akous) place
                unless (performance == nullPtr) $ modifyIORef' alive (Map.insert performance track)
                pure performance

        -- Whether there was memory. A request without does nothing, and waits no longer.
        remember number failed = atomicModifyIORef' (akousState akous) $ \state -> case state of
            Open link queue -> (Open link queue
                { noMemory = failed
                , waiting = if failed then Seq.filter ((/= number) . fst) (waiting queue) else waiting queue }, ())
            Closed _ -> (state, ())
    go 0 None

-- | Join the queue.
--
-- By an old count the queue can look full when it is not. So it is only full if nothing has
-- been carried out since. Otherwise this tries again, which takes another block of the audio
-- thread each time. Other threads that ask cannot keep it here.
request :: Akous -> Request -> IO Accepted
request akous !wanted = mask_ $ readIORef (akousState akous) >>= \case
    Closed _ -> pure Refused
    Open link _ -> latestOf link >>= joinWith link
  where
    latestOf link = withForeignPtr (linkEngine link) carriedOut
    joinWith link carried = do
        akousBetween akous
        joined <- atomicModifyIORef' (akousState akous) (joining carried)
        case joined of
            Just Accepted -> Accepted <$ tryPutMVar (akousWake akous) ()
            Just Refused -> pure Refused
            Nothing -> do
                akousBetween akous
                latest <- latestOf link
                if latest == carried then pure Refused else joinWith link latest
    -- Nothing if it looks full.
    joining carried state = case state of
        Closed _ -> (state, Just Refused)
        Open link queue
            | Seq.length (uncarried carried queue) >= requestLimit -> (state, Nothing)
            | otherwise -> (Open link queue
                -- What is carried out stays until a report has it, for 'status'.
                { waiting = waiting queue |> (number, wanted)
                , lastNumber = number
                , askedLevel = case wanted of
                    SetLevel level -> level
                    _ -> askedLevel queue
                }, Just Accepted)
          where
            number = lastNumber queue + 1

-- | The last track that some requests play, if they do, or else the one before them.
lastPlayed :: Seq (Word64, Request) -> Maybe Prepared -> Maybe Prepared
lastPlayed requests before = foldl' (\track (_, wanted) -> case wanted of
    Play new -> Just new
    _ -> track) before requests

-- | The requests that wait, given the number of the last that was carried out.
uncarried :: Word64 -> Queue -> Seq (Word64, Request)
uncarried carried = Seq.dropWhileL ((<= carried) . fst) . waiting

-- | Play a track from its beginning, in place of any other. That one fades out over 50 ms
-- while the new one starts. Throws a 'RenderError' if another 'Akous' prepared the track.
play :: Akous -> Prepared -> IO Accepted
play akous track = do
    unless (preparedBy track == identity akous) $
        throwIO (RenderError "the track was prepared by another Akous")
    request akous (Play track)

-- | Release the notes that sound, and wait at this place in the score. Does nothing unless
-- a track is playing.
pause :: Akous -> IO Accepted
pause akous = request akous Pause

-- | Go on from a pause. A stopped track plays from its position, or from the beginning if
-- that is the end. Does nothing to a track that plays or is finished.
resume :: Akous -> IO Accepted
resume akous = request akous Resume

-- | Fade the music out over 50 ms, and go back to the beginning of the track. It stays the
-- current one, so that 'seek' moves its position and 'resume' plays it.
stop :: Akous -> IO Accepted
stop akous = request akous Stop

-- | Go to a time in seconds from the beginning of the current track, limited to its length.
-- It keeps playing there, or stays paused or stopped. A finished track plays again. At the
-- end a track is finished, unless it is stopped. A time that is not a number changes nothing.
seek :: Akous -> Double -> IO Accepted
seek akous seconds = request akous (seekTo (akousRate akous) seconds)

-- | The volume of all music, limited to 0 to 1. It is 1 at first, and moves there over
-- 50 ms. A level that is not a number changes nothing.
setMusicLevel :: Akous -> Double -> IO Accepted
setMusicLevel akous level = request akous (levelTo level)

-- | What the music does, as it will be once every request that was accepted has been
-- carried out.
data Status = Status
    { statusTrack :: !(Maybe Prepared)
    -- ^ The current track, also while it is stopped or finished. There is none before the first
    -- 'play' and once the 'Akous' is closed. If there was no memory for a 'play', it is the
    -- track before that one again.
    , statusMusic :: !MusicState
    , statusPosition :: !Double
    -- ^ In the current track, in seconds from its beginning.
    , statusLength :: !Double
    -- ^ That of the current track in seconds, with its tail. Both are zero while there is none.
    , statusLevel :: !Double
    -- ^ The level that was last asked for.
    , statusProblems :: ![String]
    -- ^ Why there is no sound card though one was asked for, and that there was no memory
    -- for the last 'play', 'seek' or 'resume' that needed some. Each is one line.
    } deriving (Eq, Show)

status :: Akous -> IO Status
status akous = readIORef (akousState akous) >>= \case
    Closed level -> pure (closedAt level)
    Open link _ -> look link >>= readWith link
  where
    -- The engine and the output before the queue is read and after it. If they are the same,
    -- this is how all of them were at the moment when it was read. If not, the audio thread
    -- has just finished a block, and this tries again. Other threads cannot keep it here.
    look link = (,) <$> withForeignPtr (linkEngine link) report <*> linkProblem link
    readWith link earlier = do
        akousBetween akous
        -- As a write too, so that it is really read between the two.
        atomicModifyIORef' (akousState akous) (\state -> (state, state)) >>= \case
            Closed level -> pure (closedAt level)
            Open _ queue -> do
                akousBetween akous
                later <- look link
                if later == earlier then pure $! statusOf later queue else readWith link later
    statusOf (latest, card) queue =
        case foldl' (\music -> after music . snd) (reportNow latest) (uncarried (reportCarried latest) queue) of
            NoTrack -> Status Nothing Stopped 0 0 (askedLevel queue) problems
            Now music position total -> Status track music (seconds position) (seconds total) (askedLevel queue) problems
      where
        -- A play that waits here has not failed, whether it has been carried out or not.
        track = lastPlayed (waiting queue) (playedBefore queue)
        problems = maybeToList card ++ ["there was no memory for the last play, seek or resume" | noMemory queue]
    seconds frames = fromIntegral frames / fromIntegral (akousRate akous)
    closedAt level = Status Nothing Stopped 0 0 level []

-- | Prepare a track, given how to do it at a rate, with a number of voices and a seed.
prepareWith :: Akous -> (Int -> Int -> Word64 -> IO (Either RenderError (ForeignPtr Material, Word64)))
            -> IO (Either RenderError Prepared)
prepareWith akous prepare = do
    openBefore <- isOpen
    result <- if openBefore then prepare (akousRate akous) (akousVoices akous) (akousSeed akous) else pure closed
    name <- newUnique
    openStill <- isOpen
    case result of
        _ | openStill -> pure (uncurry (Prepared name (identity akous) (akousRate akous)) <$> result)
        Right (material, _) -> closed <$ finalizeForeignPtr material
        Left _ -> pure closed
  where
    closed = Left (RenderError "the Akous is closed")
    isOpen = readIORef (akousState akous) >>= \state -> pure $ case state of
        Open _ _ -> True
        Closed _ -> False
