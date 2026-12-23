-- | The player in the terminal: it reads the keys, draws the screen, loads tracks in the
-- background, and does with an 'Akous' what "Player" decides.
module Playing
    ( playFolder
    -- * For tests
    , follow
    , look
    , loadFile
    , keyFor
    ) where

import Akous
import Akous.Request (preparedName)
import Brick (App (..), BrickEvent (..), EventM, customMain, get, getVtyHandle, halt, neverShowCursor, put)
import Brick.BChan (newBChan, writeBChan)
import Control.Concurrent (forkIO, killThread, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.DeepSeq (force)
import Control.Exception
import Control.Monad (foldM, forever, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Data.Unique (Unique)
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
import TrackList (listTracks, nameOf)

-- | Play the tracks in a folder until a key or a signal ends it, or give the reason why it
-- could not begin.
playFolder :: Output -> FilePath -> IO (Maybe String)
playFolder output place = do
    interactive <- (&&) <$> isTerminal stdin <*> isTerminal stdout
    if not interactive then pure (Just "play needs a terminal, for its input and its output") else do
        found <- listTracks place
        endedBySignals $ withAkous defaultSettings {settingsOutput = output} $ \akous -> do
            channel <- newBChan 10
            inTerminal $ \vty -> withClock (writeBChan channel . Time) $
                void $ customMain vty newVty (Just channel) (app akous (writeBChan channel . Happened)) (begin place found)
  where
    -- One that is closed is none.
    isTerminal side = hIsTerminalDevice side `catch` \problem -> False <$ evaluate (problem :: IOException)

data Message
    = Happened (Player.Event Unique Prepared)
    | Time (MVar ())
    -- ^ For a regular look at the status, to be filled after it.

app :: Akous -> (Player.Event Unique Prepared -> IO ()) -> App (Player Unique Prepared) Message Name
app akous tell = App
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
    happened :: Player.Event Unique Prepared -> EventM Name (Player Unique Prepared) ()
    happened event = do
        (player, goesOn) <- get >>= \player -> liftIO (follow akous background player event)
        put player
        when (not goesOn) halt
    background path = void (forkIO (loadFile akous path >>= tell))

-- | Tell the player what has happened, and do what it decides, with all that follows at once
-- from that. Gives 'False' if it is over then.
follow :: Akous -> (FilePath -> IO ()) -> Player Unique Prepared -> Player.Event Unique Prepared -> IO (Player Unique Prepared, Bool)
follow akous background = go
  where
    go player event = let (next, actions) = step player event in foldM act (next, True) actions
    act (player, False) _ = pure (player, False)
    act (player, True) action = case action of
        Load path -> (player, True) <$ background path
        Ask request -> ask request >>= go player . Answered request
        LookAgain -> look akous >>= go player . Looked AfterRequest
        Quit -> pure (player, False)
    ask request = case request of
        Play _ track -> play akous (loadedTrack track)
        Pause -> pause akous
        Resume -> resume akous
        Stop -> stop akous
        Seek seconds -> seek akous seconds
        SetLevel level -> setMusicLevel akous (fromIntegral level / 100)

look :: Akous -> IO (Seen Unique Prepared)
look akous = do
    Status track music position total level problems <- status akous
    pure (Seen (named <$> track) music position total level problems)

-- | A track with the name that no other has. It is worked out at once, or it would hold the track.
named :: Prepared -> (Unique, Prepared)
named track = let !name = preparedName track in (name, track)

-- | Load and prepare a track. Whatever goes wrong is what happened then, on one line.
loadFile :: Akous -> FilePath -> IO (Player.Event Unique Prepared)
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
    (Vty.KChar char, _) -> lookup char
        [ ('j', Down), ('k', Up), ('l', Open), ('h', Back), (' ', Space), ('s', StopKey), ('r', Rewind), ('F', Forward)
        , ('p', Restart), ('R', Repeat), ('-', Quieter), ('+', Louder), ('=', Louder), ('q', Leave) ]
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
