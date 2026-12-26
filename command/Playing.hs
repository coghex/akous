-- | The player in the terminal: it reads the keys, draws the screen, loads tracks and effects in
-- the background, and does with an 'Akous' what "Player" decides.
module Playing
    ( playFolder
    -- * For tests
    , Background (..)
    , follow
    , look
    , loadFile
    , findEffects
    , Remembered
    , contentsOf
    , newest
    , keyFor
    ) where

import Akous
import Akous.Live (whileHeld)
import Akous.Request (preparedName)
import Brick (App (..), BrickEvent (..), EventM, customMain, get, getVtyHandle, halt, neverShowCursor, put)
import Brick.BChan (newBChan, writeBChan)
import Control.Concurrent (forkIO, killThread, myThreadId, threadDelay, yield)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, takeMVar, tryPutMVar)
import Control.DeepSeq (force)
import Control.Exception
import Control.Monad (forM, forM_, forever, void, when, (>=>))
import Control.Monad.IO.Class (liftIO)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Unique (Unique)
import qualified Data.Vector.Storable as Vector
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Fingerprint (Fingerprint, fingerprintData, fingerprintFingerprints, fingerprintString)
import qualified Graphics.Vty as Vty
import Graphics.Vty.CrossPlatform (mkVty)
import Player hiding (Event)
import qualified Player
import Screen (Name, colours, draw)
import System.FilePath (stripExtension, takeFileName)
import System.IO (hIsTerminalDevice, stdin, stdout)
import System.Posix.IO (stdInput)
import System.Posix.Signals
import System.Posix.Terminal (TerminalState (Immediately), getTerminalAttributes, setTerminalAttributes)
import TrackList (Listed (..), listEffects, listTracks, nameOf)

-- | Play the tracks in a folder until a key or a signal ends it, or give the reason why it
-- could not begin.
playFolder :: Output -> FilePath -> IO (Maybe String)
playFolder output place = do
    interactive <- (&&) <$> isTerminal stdin <*> isTerminal stdout
    if not interactive then pure (Just "play needs a terminal, for its input and its output") else do
        found <- listTracks place
        endedBySignals $ withAkous defaultSettings {settingsOutput = output} $ \akous -> do
            channel <- newBChan 10
            searching <- newest
            remembered <- newMVar Map.empty
            let tell = writeBChan channel . Happened
                background = Background
                    { loadTrackThere = \path -> void (forkIO (loadFile akous path >>= tell))
                    , searchThere = \number -> searching (findEffects akous remembered place number tell) }
            inTerminal $ \vty -> withClock (writeBChan channel . Time) $
                void $ customMain vty newVty (Just channel) (app akous background) (begin place found)
  where
    -- One that is closed is none.
    isTerminal side = hIsTerminalDevice side `catch` \problem -> False <$ evaluate (problem :: IOException)

data Message
    = Happened (Player.Event Unique PreparedEffect Prepared)
    | Time (MVar ())
    -- ^ For a regular look at the status, to be filled after it.

-- | How to begin what 'Load' and 'Search' ask for.
data Background = Background
    { loadTrackThere :: FilePath -> IO ()
    , searchThere :: Int -> IO ()
    }

-- | Something that does one thing at a time in the background, and gives it up when it is given
-- another. What was given up can still go on for a moment. It is for one thread only.
newest :: IO (IO () -> IO ())
newest = do
    running <- newIORef Nothing
    pure $ \action -> do
        -- That can take a while, if the thread is in a call to C.
        readIORef running >>= mapM_ (forkIO . killThread)
        forkIO action >>= writeIORef running . Just

app :: Akous -> Background -> App (Player Unique PreparedEffect Prepared) Message Name
app akous background = App
    { appDraw = \player -> [draw player]
    , appChooseCursor = neverShowCursor
    , appHandleEvent = \event -> case event of
        VtyEvent (Vty.EvKey key modifiers) -> mapM_ (happened . Pressed) (keyFor key modifiers)
        AppEvent (Happened event') -> happened event'
        VtyEvent (Vty.EvResize width height) -> happened (Resized (width, height))
        AppEvent (Time looked) -> regularLook >> liftIO (putMVar looked ())
        _ -> pure ()
    , appStartEvent = getVtyHandle >>= liftIO . Vty.displayBounds . Vty.outputIface >>= happened . Resized >> regularLook
    , appAttrMap = const colours
    }
  where
    regularLook = liftIO (look akous) >>= happened . Looked Regular
    happened :: Player.Event Unique PreparedEffect Prepared -> EventM Name (Player Unique PreparedEffect Prepared) ()
    happened event = do
        (player, goesOn) <- get >>= \player -> liftIO (follow akous background player event)
        put player
        when (not goesOn) halt

-- | Tell the player what has happened, and do what it decides, with all that follows at once
-- from that. Gives 'False' if it is over then.
follow :: Akous -> Background -> Player Unique PreparedEffect Prepared -> Player.Event Unique PreparedEffect Prepared -> IO (Player Unique PreparedEffect Prepared, Bool)
follow akous background = go
  where
    go player event = case step player event of
        (next, Nothing) -> pure (next, True)
        (next, Just action) -> case action of
            Load path -> (next, True) <$ loadTrackThere background path
            Search number -> (next, True) <$ searchThere background number
            Ask request -> ask request >>= go next . Answered request
            LookAgain -> look akous >>= go next . Looked AfterRequest
            Quit -> pure (next, False)
    ask request = case request of
        Play _ track -> play akous (loadedTrack track)
        Pause -> pause akous
        Resume -> resume akous
        Stop -> stop akous
        Seek seconds -> seek akous seconds
        SetLevel level -> setMusicLevel akous (fromIntegral level / 100)
        Sound _ _ level effect -> trigger akous effect (Placement (fromIntegral level / 100) 0)

look :: Akous -> IO (Seen Unique Prepared)
look akous = do
    Status track music position total level _ skipped problems <- status akous
    Seen (named <$> track) music position total level problems skipped <$> getMonotonicTimeNSec

-- | A track with the name that no other has. It is worked out at once, or it would hold the track.
named :: Prepared -> (Unique, Prepared)
named track = let !name = preparedName track in (name, track)

-- | Load and prepare a track. Whatever goes wrong is what happened then, on one line.
loadFile :: Akous -> FilePath -> IO (Player.Event Unique PreparedEffect Prepared)
loadFile akous path = either (\problem -> Failed path (oneLine problem)) id <$> try loaded
  where
    loaded = loadTrack path >>= either throwIO ready
    ready track = prepareTrack akous track >>= \result -> case result of
        Left (RenderError problem) -> pure (Failed path (path ++ ": cannot be played: " ++ problem))
        -- All of it now, for a part that was not worked out yet would keep the whole track.
        Right prepared -> do
            title <- evaluate (force (fromMaybe (nameOf (takeFileName path)) (trackTitle track)))
            names <- evaluate (force (map (nameless . takeFileName) (trackInstruments track)))
            about <- evaluate (force (trackAbout track))
            seconds <- evaluate (preparedSeconds prepared)
            pure (Ready path (Known title seconds names about) (named prepared))
    nameless file = fromMaybe file (stripExtension "toml" file)

-- | How to get each effect again that was prepared, by its contents, for as long as something holds
-- it. So one that has not changed since it was loaded last, or since it was triggered and still
-- sounds, is the same one: its limit, its last instrument and its takes go on.
type Remembered = MVar (Map.Map Fingerprint (IO (Maybe PreparedEffect)))

-- | Look for the effects in a folder, tell what there is, and then load and prepare each of them.
findEffects :: Akous -> Remembered -> FilePath -> Int -> (Player.Event Unique PreparedEffect Prepared -> IO ()) -> IO ()
findEffects akous remembered place number tell = do
    (found, problems) <- listEffects place
    tell (Found number (found, problems))
    -- At once, or what is left to be worked out would hold those that nothing else does.
    modifyMVar_ remembered (Map.traverseMaybeWithKey (\_ again -> (again <$) <$> again) >=> evaluate)
    forM_ found $ \effect -> do
        let path = listedPath effect
        loadVersion akous remembered path >>= tell . Tried number path

loadVersion :: Akous -> Remembered -> FilePath -> IO (Version PreparedEffect)
loadVersion akous remembered path = try loaded >>= \result -> case result of
    Right version -> pure version
    -- It was given up.
    Left problem | Just ThreadKilled <- fromException problem -> throwIO problem
                 | otherwise -> pure (Broken (oneLine problem))
  where
    loaded = loadEffect path >>= either throwIO ready
    -- All of it now, or it would keep the whole effect.
    ready effect = do
        title <- evaluate (force (fromMaybe (nameOf (takeFileName path)) (effectTitle effect)))
        limit <- evaluate (force (effectLimit effect))
        contents <- contentsOf effect
        either (\(RenderError problem) -> Broken (path ++ ": cannot be played: " ++ problem)) (Version title limit) <$> same contents effect
    -- One at a time, also with a search that was given up, so that no two have the same contents.
    same contents effect = modifyMVar remembered $ \known -> fromMaybe (pure Nothing) (Map.lookup contents known) >>= \before -> case before of
        Just prepared -> pure (known, Right prepared)
        Nothing -> prepareEffect akous effect >>= \result -> case result of
            Left problem -> pure (known, Left problem)
            Right prepared -> whileHeld prepared >>= \again -> pure (Map.insert contents again known, Right prepared)

-- | Two effects have the same only if everything about them is the same, to the last sample of
-- their recordings. It is small, and holds nothing of the effect.
contentsOf :: Effect -> IO Fingerprint
contentsOf effect = do
    recorded <- forM [take' | instrument <- effectInstruments effect, sample <- instrumentSamples instrument, take' <- sampleTakes sample] (pieces . recordingAudio)
    evaluate (fingerprintFingerprints (fingerprintString (show written) : recorded))
  where
    written = effect {effectInstruments = [instrument {instrumentSamples = map without (instrumentSamples instrument)} | instrument <- effectInstruments effect]}
    without sample = sample {sampleTakes = [take' {recordingAudio = Vector.empty} | take' <- sampleTakes sample]}
    -- Each call for a short piece, because no other thread can run during one.
    pieces audio = fingerprintFingerprints <$> forM [0, 16384 .. Vector.length audio - 1] (\start -> do
        let piece = Vector.take 16384 (Vector.drop start audio)
        Vector.unsafeWith piece (\samples -> fingerprintData (castPtr samples) (4 * Vector.length piece)) <* yield)

oneLine :: SomeException -> String
oneLine = unwords . lines . displayException

keyFor :: Vty.Key -> [Vty.Modifier] -> Maybe Key
keyFor key modifiers = case (key, modifiers) of
    (Vty.KChar 'c', [Vty.MCtrl]) -> Just Leave
    (_, _ : _) -> Nothing
    (Vty.KDown, _) -> Just Down
    (Vty.KUp, _) -> Just Up
    (Vty.KRight, _) -> Just Open
    (Vty.KLeft, _) -> Just Back
    (Vty.KEsc, _) -> Just Browse
    (Vty.KEnter, _) -> Just Enter
    (Vty.KChar char, _) -> lookup char $
        zip ['1' ..] [One .. Nine] ++
        [ ('j', Down), ('k', Up), ('l', Open), ('h', Back), (' ', Space), ('s', StopKey), ('r', Rewind), ('F', Forward)
        , ('p', Restart), ('R', Repeat), ('-', Quieter), ('+', Louder), ('=', Louder), ('f', EffectsKey), ('q', Leave) ]
    _ -> Nothing

-- | While an action runs, ask for a regular look a little more than ten times a second, but
-- never for one before the last is over.
withClock :: (MVar () -> IO ()) -> IO a -> IO a
withClock tell action = do
    looked <- newEmptyMVar
    bracket (forkIO (forever (threadDelay 70000 >> tell looked >> takeMVar looked))) killThread (const action)

newVty :: IO Vty.Vty
newVty = mkVty Vty.defaultConfig

-- | Use the terminal for an action, and leave it as it was, whatever happens, or give the reason
-- why it cannot be used. Its settings are put back here too, for opening it can fail when some of
-- them are changed already.
inTerminal :: (Vty.Vty -> IO ()) -> IO (Maybe String)
inTerminal action = bracket (getTerminalAttributes stdInput) putBack $ \_ ->
    bracket opened (mapM_ Vty.shutdown) (either (pure . Just) (\vty -> Nothing <$ action vty))
  where
    -- A terminal of a kind that is not known, or that cannot do what is needed.
    opened = try newVty >>= \result -> case result of
        Right vty -> pure (Right vty)
        Left problem | Just (SomeAsyncException _) <- fromException problem -> throwIO problem
                     | otherwise -> pure (Left ("the terminal cannot be used: " ++ oneLine problem))
    -- If the terminal is gone there is nothing to put back.
    putBack before = setTerminalAttributes stdInput before Immediately `catch` \problem -> void (evaluate (problem :: IOException))

-- | The program is to end because of a signal.
newtype Ended = Ended Signal deriving Show
instance Exception Ended where
    toException = asyncExceptionToException
    fromException = asyncExceptionFromException

-- | An action that is ended, and cleaned up, by a signal that asks the program to end. Then the
-- program ends as that signal ends any other.
endedBySignals :: IO (Maybe String) -> IO (Maybe String)
endedBySignals action = do
    thread <- myThreadId
    first <- newEmptyMVar
    -- Another one must not interrupt the cleaning up.
    let end signal = Catch (tryPutMVar first () >>= \new -> when new (throwTo thread (Ended signal)))
        signals = [sigINT, sigTERM, sigHUP, sigQUIT]
        restore handlers = mapM_ (\(signal, handler) -> installHandler signal handler Nothing) (zip signals handlers)
    result <- try (bracket (mapM (\signal -> installHandler signal (end signal) Nothing) signals) restore (const action))
    case result of
        Right reason -> pure reason
        Left problem | Just (Ended signal) <- fromException problem -> do
            _ <- installHandler signal Default Nothing
            raiseSignal signal
            pure (Just "was ended by a signal")
        Left problem -> throwIO (problem :: SomeException)
