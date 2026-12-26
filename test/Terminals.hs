-- | The command in a pseudoterminal, always with @--silent@.
module Terminals (spec) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Text
import Data.Bits (complement, (.&.))
import Data.IORef
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (readHex, showHex)
import Portfolio (withStandIns)
import Scores (at, endAt, midi, track)
import System.Directory (createDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
import System.Posix.IO (closeFd, dup, fdToHandle)
import System.Posix.Signals
import System.Posix.Signals.Exts (windowChange)
import System.Posix.Terminal (openPseudoTerminal)
import System.Process
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec hiding (before)
import Tracks (put, putBytes, tone)

-- | A player that runs in a terminal of its own.
data Session = Session
    { keyboard :: Handle
    , printed :: IORef Bytes.ByteString
    -- ^ All that the player has written.
    , mark :: IORef Int
    , player :: ProcessHandle
    , settings :: IO String
    -- ^ Those of the terminal now.
    , settingsBefore :: String
    , resize :: (Int, Int) -> IO ()
    }

-- | Run the player with these arguments, in a terminal of a size and of a kind.
playing :: String -> (Int, Int) -> [String] -> (Session -> IO a) -> IO a
playing = playingIn Nothing

playingIn :: Maybe FilePath -> String -> (Int, Int) -> [String] -> (Session -> IO a) -> IO a
playingIn directory kind (width, height) arguments action =
    bracket openPseudoTerminal (\(_, side) -> closeFd side) $ \(master, side) -> bracket (fdToHandle master) hClose $ \outside -> do
        hSetBinaryMode outside True >> hSetBuffering outside NoBuffering
        let inside = dup side >>= fdToHandle
            stty what = inside >>= \input -> readCreateProcessIn input (proc "stty" what)
            sized (columns, lines') = void (stty ["rows", show lines', "cols", show columns])
        sized (width, height)
        before <- stty ["-g"]
        output <- newIORef Bytes.empty
        environment <- filter ((`notElem` ["TERM", "COLORTERM"]) . fst) <$> getEnvironment
        [input, normal, errors] <- replicateM 3 inside
        -- Reading ends with an error when the terminal is closed.
        -- The player must not have this side of it, or it would never find it closed.
        bracket (forkIO (reading outside output `catch` \problem -> void (evaluate (problem :: IOException)))) killThread $ \_ ->
            bracket (createProcess (proc "akous" ("play" : "--silent" : arguments)) {cwd = directory, close_fds = True, env = Just (("TERM", kind) : environment), std_in = UseHandle input, std_out = UseHandle normal, std_err = UseHandle errors})
                (\(_, _, _, process) -> stopped process) $ \(_, _, _, process) -> do
                    start <- newIORef 0
                    action (Session outside output start process (withoutPending <$> stty ["-g"]) (withoutPending before) (\new -> do
                        sized new
                        -- The system tells only the programs that the terminal belongs to.
                        getPid process >>= mapM_ (signalProcess windowChange)))
  where
    reading outside output = forever $ Bytes.hGetSome outside 65536 >>= \new ->
        if Bytes.null new then threadDelay 10000 else atomicModifyIORef' output (\old -> (old <> new, ()))
    -- Only if a test has failed is it still there.
    stopped process = do
        ended <- getProcessExitCode process
        when (null ended) $ getPid process >>= mapM_ (signalProcess sigKILL) >> void (waitForProcess process)
    readCreateProcessIn input command = do
        (_, Just out, _, process) <- createProcess command {std_in = UseHandle input, std_out = CreatePipe}
        found <- hGetContents' out
        found <$ waitForProcess process

-- | What @stty -g@ says, but for a flag that macOS sets by itself when a program gives the
-- terminal back, until something is read.
withoutPending :: String -> String
withoutPending text = case Text.breakSubstring (Text.pack "lflag=") (Text.pack text) of
    (start, found) | [(flags, rest)] <- readHex (drop 6 (Text.unpack found)) ->
        Text.unpack start ++ "lflag=" ++ showHex ((flags :: Word64) .&. complement 0x20000000) rest
    _ -> text

usual :: [String] -> (Session -> IO a) -> IO a
usual = playing "xterm-256color" (80, 24)

send :: Session -> String -> IO ()
send session keys = do
    Bytes.length <$> readIORef (printed session) >>= writeIORef (mark session)
    Bytes.hPut (keyboard session) (Text.pack keys)

-- | What was written since the last keys, without what moves the cursor and sets colours.
-- A row that changes is written again as a whole.
written :: Session -> IO Bytes.ByteString
written session = plain <$> (Bytes.drop <$> readIORef (mark session) <*> readIORef (printed session))
  where
    plain bytes = case Bytes.break (== 27) bytes of
        (start, rest) | Bytes.null rest -> start
                      | otherwise -> start <> Text.pack "\n" <> plain (sequenceEnd (Bytes.drop 1 rest))
    sequenceEnd rest
        | Text.pack "[" `Bytes.isPrefixOf` rest = Bytes.drop 1 (Bytes.dropWhile (\byte -> byte < 0x40 || byte > 0x7e) (Bytes.drop 1 rest))
        | otherwise = Bytes.drop 1 rest

-- | Wait until something was written since the last keys, for a long time.
sees :: Session -> String -> IO ()
sees session expected = do
    done <- timeout 60000000 waiting
    when (null done) $ written session >>= \found -> expectationFailure ("never " ++ show expected ++ " in " ++ show found)
  where
    text = encoded expected
    waiting = untilM ((text `Bytes.isInfixOf`) <$> written session)

untilM :: IO Bool -> IO ()
untilM check = check >>= \done -> unless done (threadDelay 5000 >> untilM check)

encoded :: String -> Bytes.ByteString
encoded = Bytes.toStrict . Builder.toLazyByteString . Builder.stringUtf8

-- | The player ends in this way, and leaves the terminal as it was.
ends :: Session -> ExitCode -> IO ()
ends session expected = do
    timeout 60000000 (waitForProcess (player session)) `shouldReturn` Just expected
    settings session `shouldReturn` settingsBefore session
    leaves session

-- | The usual screen and the cursor are back.
leaves :: Session -> IO ()
leaves session = do
    found <- readIORef (printed session)
    let fromEnd part = Bytes.length (fst (Bytes.breakSubstring (Bytes.reverse (Text.pack part)) (Bytes.reverse found)))
        used part = Text.pack part `Bytes.isInfixOf` found
    [ (on, off) | (on, off) <- [("\ESC[?1049h", "\ESC[?1049l"), ("\ESC[?25l", "\ESC[?25h")], used on, fromEnd off >= fromEnd on ] `shouldBe` []

-- | A track with its title, whose length is that of its tail, and the notes of its score.
putTrack :: FilePath -> String -> Double -> IO ()
putTrack folder title seconds = putNotes folder title seconds [endAt 0]

putNotes :: FilePath -> String -> Double -> [[Word8]] -> IO ()
putNotes folder title seconds notes = do
    putBytes (folder </> title ++ ".mid") (midi 480 [track notes])
    put (folder </> "tone.toml") tone
    put (folder </> title ++ ".toml") ["title = '" ++ title ++ "'", "score = '" ++ title ++ ".mid'", "tail_seconds = " ++ show seconds, "[channels]", "1 = { instrument = 'tone.toml' }"]

inFolder :: (FilePath -> IO a) -> IO a
inFolder action = inTemporaryDirectory $ \directory -> createDirectory (directory </> "music") >> action (directory </> "music")

-- | One that takes a few seconds to load.
putLong :: FilePath -> IO ()
putLong folder = putNotes folder "Long" 0 (concat (replicate 1200000 [at 1 [0x90, 60, 100], at 1 [0x80, 60, 0]]) ++ [endAt 0])

spec :: Spec
spec = do
    aroundAll withStandIns $ it "plays the portfolio, pauses, goes on, seeks and quits" $ \(directory, _) ->
        playingIn (Just directory) "xterm-256color" (80, 24) [] $ \session -> do
            sees session "First wall"
            send session "\r"
            sees session "Playing · First wall" >> sees session "0:01" >> sees session "0:02"
            send session " "
            sees session "Paused · First wall"
            -- Nothing on the screen changes in a pause, though it is drawn again.
            threadDelay 300000
            let text = Bytes.filter (/= 10) <$> written session
            still <- text
            threadDelay 1300000
            text `shouldReturn` still
            send session " " >> sees session "Playing · First wall" >> sees session "0:03"
            send session "F" >> sees session "0:13"
            send session "FF" >> sees session "0:33"
            send session "r" >> sees session "0:24"
            send session "s" >> sees session "Stopped · First wall" >> sees session "0:00"
            send session "q"
            ends session ExitSuccess

    it "opens the effects panel, plays effects over a track, and closes it" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        createDirectory (folder </> "effects")
        put (folder </> "effects" </> "tone.toml") tone
        forM_ ["Buzz", "Strike", "Tick"] $ \title -> put (folder </> "effects" </> title ++ ".toml") ["title = '" ++ title ++ "'", "instruments = ['tone.toml']", "key = 'A3'", "hold_ms = 50"]
        put (folder </> "effects" </> "Vent.toml") ["title = 'Vent'", "instruments = ['tone.toml']", "key = 'A3'"]
        -- The path in the error has the same length wherever the folder is, or it could be wrapped.
        playingIn (Just folder) "xterm-256color" (80, 24) ["."] $ \session -> do
            sees session "› One"
            send session "\r" >> sees session "Playing · One"
            -- All of them are loaded, in their order.
            send session "f" >> sees session "Effects" >> sees session "!" >> sees session "4 Vent"
            send session "j" >> sees session "effects/Strike.toml"
            -- The light goes on, and off again by itself.
            send session "\r" >> sees session "●"
            -- Only a row that changes is written again.
            let sinceLight = snd . Bytes.breakSubstring (encoded "●") <$> written session
            timeout 60000000 (untilM ((encoded "○" `Bytes.isInfixOf`) <$> sinceLight)) `shouldReturn` Just ()
            send session "1" >> sees session "●"
            send session "4" >> sees session "Vent.toml: hold_ms: is required"
            -- The music has gone on.
            send session " " >> sees session "Paused · One"
            send session " " >> sees session "Playing · One"
            send session "f" >> sees session "f Effects"
            send session "1\rq"
            ends session ExitSuccess

    it "can be left while effects are looked for and loaded, also with the panel closed or opened again" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        forM_ [1 .. 200 :: Int] $ \n -> put (folder </> "effect-" ++ show n ++ ".toml") ["instruments = ['tone.toml']", "key = 'A3'", "hold_ms = 50"]
        forM_ ["f", "ff", "fffff", "f1\r"] $ \keys -> usual [folder] $ \session -> do
            sees session "› One"
            send session (keys ++ "q")
            ends session ExitSuccess
        -- All of them are there in the end, after any number of searches.
        usual [folder] $ \session -> do
            sees session "› One"
            send session (concat (replicate 20 "f") ++ "f") >> sees session "1 Effect 1"
            send session (replicate 250 'j') >> sees session "Effect 99"
            -- It may not be ready yet. The light is off again before the next key, or it would not be
            -- written another time.
            let lightSeen = timeout 1000000 (untilM ((encoded "●" `Bytes.isInfixOf`) <$> written session))
            timeout 60000000 (untilM (send session "\r" >> (== Just ()) <$> lightSeen)) `shouldReturn` Just ()
            send session "q"
            ends session ExitSuccess

    it "quits with Ctrl-C too, and takes the arrow keys" $ inFolder $ \folder -> do
        putTrack folder "One" 60 >> putTrack folder "Two" 60
        usual [folder] $ \session -> do
            sees session "› One"
            send session "\ESC[B" >> sees session "› Two"
            send session "\ESC[C" >> sees session "Title  Two"
            send session "\ESC[D\ESC[A" >> sees session "› One"
            send session "\ETX"
            ends session ExitSuccess

    it "ends at a signal that asks it to, as any program does, but leaves the terminal as it was" $ inFolder $ \folder -> do
        putTrack folder "One" 60 >> putLong folder
        forM_ [sigTERM, sigINT, sigHUP, sigQUIT] $ \signal -> forM_ ["", "\r", "\rh\r"] $ \keys -> usual [folder] $ \session -> do
            sees session "› Long"
            unless (null keys) (send session keys >> sees session "Loading Long")
            getPid (player session) >>= mapM_ (signalProcess signal)
            ends session (ExitFailure (negate (fromIntegral signal)))

    it "ends when its terminal is gone, also without a signal" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        usual [folder] $ \session -> do
            sees session "› One"
            send session "\r" >> sees session "Playing · One"
            hClose (keyboard session)
            code <- timeout 60000000 (waitForProcess (player session))
            code `shouldSatisfy` (`notElem` [Nothing, Just ExitSuccess])

    it "needs a terminal on both sides, and says so" $ do
        let command = proc "akous" ["play", "--silent", "nowhere"]
            says = "akous: play needs a terminal, for its input and its output\n"
        readCreateProcessWithExitCode command "" `shouldReturn` (ExitFailure 1, "", says)
        bracket openPseudoTerminal (\(master, side) -> closeFd master >> closeFd side) $ \(_, side) -> do
            let inTime action = timeout 60000000 action >>= maybe (fail "Still running") pure
                terminal = UseHandle <$> (dup side >>= fdToHandle)
            -- These end the player if it goes on.
            input <- terminal
            withCreateProcess command {std_in = input, std_out = CreatePipe, std_err = CreatePipe} $ \_ output errors process -> inTime $ do
                mapM hGetContents' output `shouldReturn` Just ""
                mapM hGetContents' errors `shouldReturn` Just says
                waitForProcess process `shouldReturn` ExitFailure 1
            screen <- terminal
            withCreateProcess command {std_in = CreatePipe, std_out = screen, std_err = CreatePipe} $ \_ _ errors process -> inTime $ do
                mapM hGetContents' errors `shouldReturn` Just says
                waitForProcess process `shouldReturn` ExitFailure 1

    it "leaves the terminal as it was if it cannot use it" $ inFolder $ \folder ->
        forM_ ["no-such-terminal", "dumb"] $ \kind -> playing kind (80, 24) [folder] $ \session -> do
            sees session "akous: the terminal cannot be used: "
            ends session (ExitFailure 1)
            -- That and nothing else.
            length . Text.lines <$> readIORef (printed session) `shouldReturn` 1

    it "shows what is wrong with the folder" $ inFolder $ \folder -> playingIn (Just folder) "xterm-256color" (80, 24) ["none"] $ \session -> do
        sees session "none: cannot be listed: does not exist"
        send session " \rjq"
        ends session ExitSuccess

    it "shows the whole error in an instrument whose path is longer than the terminal is wide" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        let long = concat (replicate 6 "drones-and-basses-")
        put (folder </> long ++ ".toml") ["level = 0.5"]
        put (folder </> "Bad.toml") ["score = 'One.mid'", "[channels]", "1 = { instrument = '" ++ long ++ ".toml' }"]
        forM_ [(80, 24), (40, 12)] $ \size -> playingIn (Just folder) "xterm-256color" size ["."] $ \session -> do
            sees session "› Bad"
            send session "\r"
            -- The end of the reason, after a path that takes several lines.
            sees session "[[sample]]"
            send session "q"
            ends session ExitSuccess

    it "works in a terminal of any size" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        forM_ [(0, 0), (1, 1), (2, 2), (7, 3), (500, 2), (3, 90)] $ \size -> playing "xterm-256color" size [folder] $ \session -> do
            -- Keys from before the player has the terminal only arrive with the next one.
            timeout 60000000 (untilM ((Text.pack "\ESC[?25l" `Bytes.isInfixOf`) <$> readIORef (printed session))) `shouldReturn` Just ()
            send session "\rjj--F"
            threadDelay 200000
            getProcessExitCode (player session) `shouldReturn` Nothing
            send session "q"
            ends session ExitSuccess

    it "knows the size of its terminal, also after a change, so that a long text can be read to its end" $ inFolder $ \folder -> do
        putTrack folder "One" 60
        whole <- Text.readFile (folder </> "One.toml")
        Text.writeFile (folder </> "One.toml") (Text.pack ("about = \"\"\"" ++ unlines ["Line " ++ show n ++ "." | n <- [1 .. 40 :: Int]] ++ "\"\"\"\n") <> whole)
        forM_ [((80, 24), Nothing), ((80, 60), Just (40, 12))] $ \(size, later) -> playing "xterm-256color" size [folder] $ \session -> do
            sees session "› One"
            send session "l" >> sees session "Line 1."
            forM_ later $ \new -> do
                resize session new
                sees session "Repeat off"
            send session (replicate 60 'j') >> sees session "Line 40."
            send session "q"
            ends session ExitSuccess

    it "reads the files again at Enter, so that an edited track is heard" $ inFolder $ \folder -> do
        putTrack folder "One" 20
        playingIn (Just folder) "xterm-256color" (80, 24) ["."] $ \session -> do
            sees session "› One"
            send session "\r" >> sees session "Length  0:20" >> sees session "−0:19"
            putTrack folder "One" 90
            -- Not by any other key.
            send session "p" >> sees session "−0:20"
            send session "\r" >> sees session "Length  1:30" >> sees session "−1:29"
            Bytes.writeFile (folder </> "One.toml") (Text.pack "score = ")
            send session "\r" >> sees session "One.toml: line 1" >> sees session "−1:27"
            send session "q"
            ends session ExitSuccess

    it "takes keys and plays on while a track is loaded, and can quit then" $ inFolder $ \folder -> do
        putLong folder >> putTrack folder "One" 100
        forM_ [False, True] $ \quits -> usual [folder] $ \session -> do
            sees session "› Long"
            send session "j\r" >> sees session "Playing · One"
            send session "hk\r" >> sees session "Loading Long…"
            begun <- getMonotonicTime
            send session "R" >> sees session "Loading Long…  ·  Repeat on"
            if quits then send session "q" >> ends session ExitSuccess else do
                sees session "Playing · Long"
                took <- subtract begun <$> getMonotonicTime
                during <- fst . Bytes.breakSubstring (encoded "Playing · Long") <$> written session
                let labels = [label | n <- [0 .. 99 :: Int], let label = "0:" ++ (if n < 10 then "0" else "") ++ show n, Text.pack ("\n" ++ label) `Bytes.isInfixOf` during]
                (took, length labels) `shouldSatisfy` (\(time, count) -> time > 1 && fromIntegral count > time - 1.5)
                send session "q" >> ends session ExitSuccess

    it "plays a track of a few milliseconds again and again, until that is turned off" $ inFolder $ \folder -> do
        putTrack folder "Blip" 0.004
        usual [folder] $ \session -> do
            sees session "› Blip"
            send session "R" >> sees session "Repeat on"
            -- Each time that its end is seen it plays again at once.
            send session "\r" >> sees session "Playing · Blip  ·  Repeat on"
            threadDelay 1000000
            getProcessExitCode (player session) `shouldReturn` Nothing
            send session "R" >> sees session "Finished · Blip  ·  Repeat off"
            send session "q"
            ends session ExitSuccess

    it "refuses other arguments with the usage" $
        forM_ [["play", "a", "b"], ["play", "--loud"], ["play", "a", "--silent"], ["play", "--silent", "--silent"], ["play", "--silent", "a", "b"], ["pause"], []] $ \arguments -> do
            (code, output, errors) <- readCreateProcessWithExitCode (proc "akous" arguments) ""
            (arguments, code, output) `shouldBe` (arguments, ExitFailure 1, "")
            errors `shouldContain` "Usage: akous play [--silent] [FOLDER]\n       akous render [--effect FILE@SECONDS]... TRACK OUTPUT.wav\n"
