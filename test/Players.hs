{-# OPTIONS_GHC -Wno-orphans #-}
-- | What the player decides, without a terminal and without any sound. It plays on a
-- stand-in for an 'Akous' here, whose requests are refused and fail when a test says so.
module Players
    ( spec
    , player
    , tracksOf
    -- * The stand-in
    , Stage (..)
    , onStage
    , happens
    , press
    , tick
    , passes
    , carryOut
    , ready
    , fails
    , did
    , says
    , playing
    , abc
    , queueFull
    , withA
    , situations
    , musicKeys
    ) where

import Akous (Accepted (..), LoadError (..), MusicState (..))
import Akous.LoadError (loadError)
import Control.Monad
import Data.Foldable (toList)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Fingerprint (fingerprint0)
import Player
import Test.Hspec hiding (before)
import TrackList (Entry (..), Listed (..))

-- The stand-in. A track that can be played is a number here, and so is an effect.

data Stage = Stage
    { now :: IORef (Player Int Int Int)
    , started :: IORef Now
    -- ^ The music without the requests that wait.
    , waiting :: IORef [Request Int Int Int]
    , level :: IORef Double
    , memoryProblem, card :: IORef Bool
    , places :: IORef [Bool]
    -- ^ Whether each of the next requests is accepted. All later ones are.
    , actions :: IORef [Action Int Int Int]
    -- ^ Since a test last asked, the latest first.
    , loads :: IORef [FilePath]
    -- ^ All of them, the latest first.
    , lengths :: IORef (Map.Map Int Double)
    , nextNumber :: IORef Int
    , skips :: IORef Word64
    -- ^ How many effects were skipped so far.
    , time :: IORef Word64
    -- ^ In nanoseconds. Only a test moves it.
    , meanwhile :: IORef (IO ())
    -- ^ What goes on in the music before each answer and before each look.
    , log' :: IORef [Either (Event Int Int Int) (Action Int Int Int)]
    -- ^ All that has happened and was done, the latest first.
    }

data Now = Now (Maybe Int) MusicState Double Double deriving (Eq, Show)

onStage :: [Entry] -> (Stage -> IO a) -> IO a
onStage found action = do
    stage <- Stage <$> newIORef (player found) <*> newIORef (Now Nothing Stopped 0 0) <*> newIORef [] <*> newIORef 1
        <*> newIORef False <*> newIORef False <*> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef Map.empty <*> newIORef 1 <*> newIORef 0 <*> newIORef 1000 <*> newIORef (pure ()) <*> newIORef []
    tick stage
    action stage

player :: [Entry] -> Player Int Int Int
player found = begin "music" (found, [])

-- What a request does to the music, as the library says.
doing :: Map.Map Int Double -> Now -> Request Int Int Int -> Now
doing known (Now track state position total) request = case request of
    Play _ new -> begun (Just (loadedTrack new)) (Map.findWithDefault 0 (loadedTrack new) known)
    Pause | state == Playing -> Now track Paused position total
    Resume | state == Paused -> Now track Playing position total
           | state == Stopped, Just _ <- track -> if position < total then Now track Playing position total else begun track total
    Stop -> Now track Stopped 0 total
    Seek place
        | Just _ <- track, state == Stopped -> Now track Stopped (max 0 (min total place)) total
        | Just _ <- track -> if place >= total then Now track Finished total total
            else Now track (if state == Paused then Paused else Playing) (max 0 place) total
    _ -> Now track state position total
  where begun which whole = Now which (if whole == 0 then Finished else Playing) 0 whole

statusOf :: Stage -> IO (Seen Int Int)
statusOf stage = do
    Now track state position total <- foldl' <$> (doing <$> readIORef (lengths stage)) <*> readIORef (started stage) <*> readIORef (waiting stage)
    problems <- (\gone failed -> ["no sound card" | gone] ++ ["no memory" | failed]) <$> readIORef (card stage) <*> readIORef (memoryProblem stage)
    asked <- readIORef (level stage)
    Seen (two <$> track) state position total asked problems <$> readIORef (skips stage) <*> readIORef (time stage)
  where two number = (number, number)

-- Something happens, and all that follows from it.
happens :: Stage -> Event Int Int Int -> IO ()
happens stage event = do
    (next, wanted) <- (`step` event) <$> readIORef (now stage)
    writeIORef (now stage) next
    modifyIORef' (log' stage) (Left event :)
    forM_ wanted $ \action -> do
        modifyIORef' (actions stage) (action :)
        modifyIORef' (log' stage) (Right action :)
        case action of
            Search _ -> pure ()
            LookAgain -> join (readIORef (meanwhile stage)) >> statusOf stage >>= happens stage . Looked AfterRequest
            Ask request -> do
                join (readIORef (meanwhile stage))
                accepted <- and . take 1 <$> readIORef (places stage)
                modifyIORef' (places stage) (drop 1)
                when accepted $ do
                    modifyIORef' (waiting stage) (++ [request])
                    case request of
                        SetLevel percent -> writeIORef (level stage) (fromIntegral percent / 100)
                        _ -> pure ()
                happens stage (Answered request (if accepted then Accepted else Refused))
            Load path -> modifyIORef' (loads stage) (path :)
            Quit -> pure ()

press :: Stage -> [Key] -> IO ()
press stage = mapM_ (happens stage . Pressed)

tick :: Stage -> IO ()
tick stage = statusOf stage >>= happens stage . Looked Regular

-- All that waits is carried out. A play that is among these numbers gets no memory.
carryOut :: Stage -> [Int] -> IO ()
carryOut stage failing = do
    known <- readIORef (lengths stage)
    requests <- readIORef (waiting stage)
    writeIORef (waiting stage) []
    forM_ requests $ \request -> case request of
        Play _ track | loadedTrack track `elem` failing -> writeIORef (memoryProblem stage) True
        _ -> do
            when (isPlay request) (writeIORef (memoryProblem stage) False)
            modifyIORef' (started stage) (\music -> doing known music request)
  where
    isPlay request = case request of
        Play _ _ -> True
        _ -> False

-- Everything is carried out, and then time goes by in the music. The player does not look.
passes :: Stage -> Double -> IO ()
passes stage seconds = do
    carryOut stage []
    modifyIORef' (started stage) $ \(Now track state position total) ->
        if state /= Playing then Now track state position total
            else if position + seconds >= total then Now track Finished total total else Now track Playing (position + seconds) total

-- The track that is being loaded is ready, with a new number, a title and a length.
ready :: Stage -> String -> Double -> IO Int
ready stage title seconds = do
    number <- readIORef (nextNumber stage)
    writeIORef (nextNumber stage) (number + 1)
    modifyIORef' (lengths stage) (Map.insert number seconds)
    path <- lastLoad stage
    number <$ happens stage (Ready path (Known title seconds ["drone", "kit"] (Just ("On " ++ title))) (number, number))

fails :: Stage -> String -> IO ()
fails stage problem = lastLoad stage >>= \path -> happens stage (Failed path problem)

lastLoad :: Stage -> IO FilePath
lastLoad stage = readIORef (loads stage) >>= \paths -> case paths of
    path : _ -> pure path
    [] -> fail "Nothing is being loaded"

-- What the player did since this was last asked, without its looks.
did :: Stage -> [Action Int Int Int] -> Expectation
did stage expected = do
    done <- reverse <$> readIORef (actions stage)
    writeIORef (actions stage) []
    filter (/= LookAgain) done `shouldBe` expected

says :: Stage -> String -> Expectation
says stage expected = statusLine <$> readIORef (now stage) `shouldReturn` expected ++ "  ·  Repeat off"

times :: Stage -> Maybe (String, String) -> Expectation
times stage expected = fmap (\(passed, _, left) -> (passed, left)) . timeline <$> readIORef (now stage) `shouldReturn` expected

detail :: Stage -> Field -> IO (Maybe String)
detail stage name = lookup name . details . trackView <$> readIORef (now stage)

deriving instance Foldable (Player name effect)
deriving instance Foldable (Seen name)

-- The numbers of all the tracks that the player holds, wherever in it that is.
keeps :: Stage -> [Int] -> Expectation
keeps stage expected = toList <$> readIORef (now stage) `shouldReturn` expected

playing :: Int -> String -> Action Int Int Int
playing number title = Ask (Play Chosen (Loaded number number (pathOf title) title))

again :: Int -> String -> Action Int Int Int
again number title = Ask (Play Repeated (Loaded number number (pathOf title) title))

pathOf :: String -> FilePath
pathOf title = "music/" ++ take 1 title ++ ".toml"

tracksOf :: [String] -> [Entry]
tracksOf names = [Track (Listed name (pathOf name) Nothing) | name <- names]

-- Three tracks, named for their files.
abc :: [Entry]
abc = tracksOf ["A", "B", "C"]

-- A and B are loaded and played, and A is the current one, as in most of these tests. The
-- highlighted track and the details are those of B.
withA :: (Stage -> IO a) -> IO a
withA action = onStage abc $ \stage -> do
    press stage [Enter]
    1 <- ready stage "A" 60
    passes stage 5 >> tick stage >> tick stage
    press stage [Back, Down, Open]
    did stage [Load "music/A.toml", playing 1 "A"]
    keeps stage [1]
    action stage

-- What the music does, with the highlighted track B, which is also the one in the details, and the
-- current track A, if there is one.
situations :: [(String, Stage -> IO (), Bool)]
situations =
    [ ("nothing loaded", const (pure ()), False), ("one loading", \stage -> press stage [Enter], False)
    , ("playing", const (pure ()), True), ("paused", \stage -> press stage [Space], True)
    , ("stopped", \stage -> press stage [StopKey], True), ("finished", \stage -> passes stage 100 >> tick stage, True)
    , ("playing, one loading", \stage -> press stage [Enter], True) ]

-- What the keys for the music do in each situation.
musicKeys :: [(Key, [[Action Int Int Int]])]
musicKeys =
    [ (Space, [loadsB, [], [Ask Pause], [Ask Resume], [Ask Resume], playsA, [Ask Pause]])
    , (StopKey, [[], [], [Ask Stop], [Ask Stop], [Ask Stop], [Ask Stop], [Ask Stop]])
    , (Restart, [loadsB, [], playsA, playsA, playsA, playsA, playsA])
    , (Rewind, [[], [], [Ask (Seek (-5))], [Ask (Seek (-5))], [Ask (Seek (-10))], [Ask (Seek 50)], [Ask (Seek (-5))]])
    , (Forward, [[], [], [Ask (Seek 15)], [Ask (Seek 15)], [Ask (Seek 10)], [Ask (Seek 70)], [Ask (Seek 15)]])
    , (Leave, replicate 7 [Quit]) ]
  where
    loadsB = [Load "music/B.toml"]
    playsA = [playing 1 "A"]

queueFull :: String -> String
queueFull what = what ++ " was refused, because too many requests are waiting"

spec :: Spec
spec = do
    describe "the list" $ do
        let songs = [Heading "Caves" "music/caves" [Listed "One" "music/caves/1.toml" Nothing, Listed "Two" "music/caves/2.toml" Nothing], Track (Listed "Wall" "music/w.toml" Nothing)]
            shown stage = map name . rows <$> readIORef (now stage)
            name (HeadingRow open title _) = (if open then "v " else "> ") ++ title
            name (TrackRow inside track) = (if inside then "  " else "") ++ listedName track
            closed = ["> Caves", "Wall"]
            open' = ["v Caves", "  One", "  Two", "Wall"]
        it "opens and closes a heading, and stays on it" $ onStage songs $ \stage -> do
            shown stage `shouldReturn` closed
            forM_ [(Open, open'), (Open, open'), (Back, closed), (Back, closed), (Enter, open'), (Enter, closed)] $ \(key, expected) -> do
                press stage [key]
                shown stage `shouldReturn` expected
                (\state -> (row state, pane state, inspected state)) <$> readIORef (now stage) `shouldReturn` (0, Tracks, Nothing)
            -- Not from one of its tracks.
            press stage [Open, Down, Down, Back]
            shown stage `shouldReturn` open'
            press stage [Up, Up, Back, Down]
            row <$> readIORef (now stage) `shouldReturn` 1
            did stage []

        it "stops at both ends, and so do the details" $ onStage songs $ \stage -> do
            let place = row <$> readIORef (now stage)
                field' = highlighted . trackView <$> readIORef (now stage)
            press stage [Up]
            place `shouldReturn` 0
            press stage [Down, Down, Down]
            place `shouldReturn` 1
            press stage [Open, Up]
            field' `shouldReturn` Title
            press stage [Down]
            field' `shouldReturn` Level
            press stage [Down]
            field' `shouldReturn` File
            press stage [Down, Down]
            field' `shouldReturn` File
            press stage [Up]
            field' `shouldReturn` Level
            place `shouldReturn` 1
            press stage [Back, Up]
            place `shouldReturn` 0

        it "can be empty, when keys do nothing but turn repeat on and quit" $ onStage [] $ \stage -> do
            says stage "No tracks found in music"
            forM_ [minBound .. maxBound] $ \key -> do
                writeIORef (now stage) (player [])
                press stage [key]
                did stage ([Quit | key == Leave] ++ [Search 1 | key == EffectsKey])
                state <- readIORef (now stage)
                panel state `shouldBe` (if key == EffectsKey then Just InList else Nothing)
                state {repeating = False, notice = Nothing, panel = Nothing, searches = 0} `shouldBe` (player []) {notice = Nothing}
                repeating state `shouldBe` (key == Repeat)

        it "begins with the first problem, and how many more there are" $ do
            let bad file = loadError file "is bad"
                start problems = statusLine (begin "music" (abc, problems) :: Player Int Int Int)
            start [] `shouldBe` "Stopped  ·  Repeat off"
            start [bad "a"] `shouldBe` "a: is bad  ·  Repeat off"
            start [bad "a", bad "b", (bad "c") {loadErrorLine = Just 3}] `shouldBe` "a: is bad (and 2 more)  ·  Repeat off"

    describe "each key" $ do
        -- What it does in every state, with the highlighted track B, which is also the one in the
        -- details, and the current track A.
        let within pane' prepare stage = do
                press stage [Open]
                () <- prepare stage
                when (pane' == Tracks) (press stage [Browse])
                writeIORef (actions stage) []
            table = musicKeys ++ [(Enter, [loadsB, [], loadsB, loadsB, loadsB, loadsB, []]), (EffectsKey, replicate 7 [Search 1])]
            loadsB = [Load "music/B.toml"]
            -- An effect is played by its number only while the panel is open.
            silentKeys = [Down, Up, Open, Back, Browse, Repeat, Quieter, Louder] ++ [One .. Nine]
        it "is in the table of this test" $ [key | key <- [minBound ..], key `notElem` (map fst table ++ silentKeys)] `shouldBe` []
        forM_ [Tracks, Details] $ \pane' -> forM_ (zip [0 ..] situations) $ \(index, (name, prepare, withCurrent)) ->
            it ("does what it should in " ++ show pane' ++ ", " ++ name) $
                forM_ (table ++ [(key, replicate 7 []) | key <- silentKeys]) $ \(key, expected) ->
                    (if withCurrent then withA else onStage abc . (\act stage -> press stage [Down] >> act stage)) $ \stage -> do
                        within pane' prepare stage
                        before <- readIORef (now stage)
                        press stage [key]
                        found <- reverse <$> readIORef (actions stage)
                        (key, filter (/= LookAgain) found) `shouldBe` (key, expected !! index)
                        state <- readIORef (now stage)
                        let begins = not withCurrent && key `elem` [Space, Restart] && not (null (expected !! index))
                        (key, pane state, row state, highlighted (trackView state), repeating state) `shouldBe` case key of
                            Down | pane' == Tracks -> (key, Tracks, 2, Title, False)
                                 | otherwise -> (key, Details, 1, Level, False)
                            Up | pane' == Tracks -> (key, Tracks, 0, Title, False)
                            Open -> (key, Details, 1, Title, False)
                            Enter -> (key, Details, 1, Title, False)
                            Back -> (key, Tracks, 1, Title, False)
                            Browse -> (key, Tracks, 1, Title, False)
                            Repeat -> (key, pane', 1, Title, True)
                            -- They show the track that they load, as Enter does.
                            _ | begins -> (key, Details, 1, Title, False)
                            _ -> (key, pane', 1, Title, False)
                        -- Only on the Level of the details.
                        levels state `shouldBe` Map.empty
                        (key, panel state) `shouldBe` (key, if key == EffectsKey then Just InList else Nothing)
                        -- These give up what is being loaded.
                        when (key `elem` [Space, StopKey, Restart]) $
                            loading state `shouldBe` (if loading before == Wanted then Unwanted Nothing else if begins then Wanted else Idle)

        it "without a current track plays the highlighted one, with its details" $
            forM_ [Space, Restart] $ \key -> onStage (tracksOf ["A", "B"] ++ [Heading "H" "music/h" []]) $ \stage -> do
                press stage [Down, Down, key]
                did stage []
                press stage [Up, key]
                did stage [Load "music/B.toml"]
                (\state -> (pane state, listedName <$> inspected state)) <$> readIORef (now stage) `shouldReturn` (Details, Just "B")
                fails stage "broken"
                press stage [Back, Up, key]
                did stage [Load "music/A.toml"]
                (\state -> (pane state, listedName <$> inspected state)) <$> readIORef (now stage) `shouldReturn` (Details, Just "A")

        it "without a current track does not play one that was looked at before, once another is highlighted" $
            forM_ [Space, Restart] $ \key -> onStage (tracksOf ["A", "B"] ++ [Heading "H" "music/h" []]) $ \stage -> do
                -- The details are those of A all the time.
                press stage [Open, Back, Down, Down, key]
                did stage []
                (\state -> (pane state, listedName <$> inspected state)) <$> readIORef (now stage) `shouldReturn` (Tracks, Just "A")
                press stage [Up, key]
                did stage [Load "music/B.toml"]
                says stage "Loading B…"
                -- In the details it is the track that they are of, whichever is highlighted.
                fails stage "broken"
                modifyIORef' (now stage) (\state -> state {row = 0})
                press stage [key]
                did stage [Load "music/B.toml"]

    describe "a level" $ do
        it "goes from 0 to 100 percent in steps of 5, and is heard at once if the track is the current one" $ withA $ \stage -> do
            press stage [Browse, Up, Open, Down, Louder]
            detail stage Level `shouldReturn` Just "100%"
            did stage []
            press stage [Quieter] >> did stage [Ask (SetLevel 95)]
            detail stage Level `shouldReturn` Just "95%"
            press stage (replicate 25 Quieter)
            detail stage Level `shouldReturn` Just "0%"
            did stage [Ask (SetLevel percent) | percent <- [90, 85 .. 0]]
            press stage [Louder] >> did stage [Ask (SetLevel 5)]
            press stage (replicate 25 Louder)
            detail stage Level `shouldReturn` Just "100%"
            did stage [Ask (SetLevel percent) | percent <- [10, 15 .. 100]]

        it "changes only where Level is highlighted, for the track in the details" $ withA $ \stage -> do
            press stage [Quieter, Down, Down, Quieter, Up, Quieter, Quieter]
            detail stage Level `shouldReturn` Just "90%"
            -- B is not the current track.
            did stage []
            tick stage >> did stage []
            press stage [Browse, Quieter, Open]
            detail stage Level `shouldReturn` Just "90%"
            press stage [Browse, Up, Open]
            detail stage Level `shouldReturn` Just "100%"
            -- It is asked for when B plays, and that of A when A does.
            press stage [Browse, Down, Enter]
            2 <- ready stage "B" 60
            did stage [Load "music/B.toml", playing 2 "B", Ask (SetLevel 90)]
            press stage [Browse, Up, Enter]
            3 <- ready stage "A" 60
            did stage [Load "music/A.toml", playing 3 "A", Ask (SetLevel 100)]
            tick stage >> did stage []

        it "that is refused is asked for at each look until there is room, without a notice" $ withA $ \stage -> do
            press stage [Down, Quieter, Quieter, Enter]
            writeIORef (places stage) (True : replicate 6 False)
            2 <- ready stage "B" 60
            did stage [Load "music/B.toml", playing 2 "B", Ask (SetLevel 90)]
            forM_ [1 :: Int .. 5] $ \_ -> tick stage >> did stage [Ask (SetLevel 90)]
            says stage "Playing · B"
            readIORef (level stage) `shouldReturn` 1
            tick stage >> did stage [Ask (SetLevel 90)]
            readIORef (level stage) `shouldReturn` 0.9
            tick stage >> did stage []
            -- The same for one that a key asks for, and one more key.
            writeIORef (places stage) [False, False, False]
            press stage [Quieter] >> did stage [Ask (SetLevel 85)]
            press stage [Quieter] >> did stage [Ask (SetLevel 80)]
            tick stage >> did stage [Ask (SetLevel 80)]
            tick stage >> did stage [Ask (SetLevel 80)]
            tick stage >> did stage []

        it "of the track before is asked for again after a play that fails, also if the new one's was accepted" $ withA $ \stage -> do
            press stage [Down, Quieter, Enter]
            2 <- ready stage "B" 60
            did stage [Load "music/B.toml", playing 2 "B", Ask (SetLevel 95)]
            says stage "Playing · B"
            carryOut stage [2]
            readIORef (level stage) `shouldReturn` 0.95
            tick stage
            did stage [Ask (SetLevel 100)]
            says stage "Playing · A"
            tick stage >> did stage []
            -- And if B fails just before its level is asked for.
            press stage [Enter]
            writeIORef (places stage) [True, False]
            3 <- ready stage "B" 60
            carryOut stage [3]
            writeIORef (actions stage) []
            happens stage (Looked Regular (Seen (Just (3, 3)) Playing 0 60 1 [] 0 0))
            -- The look after the first request puts it right.
            did stage [Ask (SetLevel 95), Ask (SetLevel 100)]
            readIORef (level stage) `shouldReturn` 1

        it "is never asked for after a refused play" $ withA $ \stage -> do
            press stage [Down, Quieter, Enter]
            writeIORef (places stage) [False]
            2 <- ready stage "B" 60
            did stage [Load "music/B.toml", playing 2 "B"]
            tick stage >> tick stage >> did stage []
            readIORef (level stage) `shouldReturn` 1

    describe "loading" $ do
        it "goes on beside what plays, and then the track plays with its details" $ withA $ \stage -> do
            press stage [Enter]
            says stage "Loading B…"
            passes stage 3 >> tick stage
            times stage (Just ("0:08", "−0:52"))
            2 <- ready stage "Bee" 30
            did stage [Load "music/B.toml", Ask (Play Chosen (Loaded 2 2 "music/B.toml" "Bee"))]
            says stage "Playing · Bee"
            times stage (Just ("0:00", "−0:30"))
            -- The keys act on it from then on.
            press stage [Space, Restart] >> did stage [Ask Pause, Ask (Play Chosen (Loaded 2 2 "music/B.toml" "Bee"))]

        it "is of one track at a time, and only the last one that was chosen is played" $ onStage abc $ \stage -> do
            press stage [Enter, Back, Down, Enter]
            says stage "Loading B…"
            press stage [Back, Down, Enter]
            says stage "Loading C…"
            did stage [Load "music/A.toml"]
            1 <- ready stage "A" 60
            says stage "Loading C…"
            -- B is never loaded.
            did stage [Load "music/C.toml"]
            2 <- ready stage "C" 60
            did stage [Ask (Play Chosen (Loaded 2 2 "music/C.toml" "C"))]
            says stage "Playing · C"
            loading <$> readIORef (now stage) `shouldReturn` Idle
            keeps stage [2]
            -- A was loaded well, so its length is known.
            press stage [Back, Up, Up, Open]
            detail stage Length `shouldReturn` Just "1:00"
            press stage [Back, Down, Open]
            detail stage Length `shouldReturn` Nothing

        it "reads a track again that is chosen again while it loads" $ onStage abc $ \stage -> do
            press stage [Enter, Enter]
            did stage [Load "music/A.toml"]
            1 <- ready stage "A" 60
            did stage [Load "music/A.toml"]
            2 <- ready stage "A" 70
            did stage [playing 2 "A"]

        it "can be quit" $ onStage abc $ \stage -> press stage [Enter, Leave] >> did stage [Load "music/A.toml", Quit]

        it "shows an error on the status line, while the music plays on" $ withA $ \stage -> do
            press stage [Enter] >> fails stage "b.toml: score: is required"
            says stage "b.toml: score: is required"
            did stage [Load "music/B.toml"]
            passes stage 1 >> tick stage
            times stage (Just ("0:06", "−0:54"))
            says stage "b.toml: score: is required"
            -- Keys that are not about playing leave it, and any that is removes it.
            press stage [Up, Down, Open, Rewind, Forward, Repeat, Repeat, Back]
            says stage "b.toml: score: is required"
            forM_ [Space, StopKey, Restart] $ \key -> do
                shown <- readIORef (now stage)
                press stage [key]
                notice <$> readIORef (now stage) `shouldReturn` Nothing
                modifyIORef' (now stage) (\state -> state {notice = notice shown})

        it "is given up by the keys for playing, which then act on the current track" $
            forM_ [(Space, Ask Pause, "Paused · A"), (StopKey, Ask Stop, "Stopped · A"), (Restart, playing 1 "A", "Playing · A")] $ \(key, expected, state) ->
                -- Also if the one that would be played waits for another.
                forM_ [False, True] $ \waits -> forM_ [True, False] $ \well -> withA $ \stage -> do
                    press stage [Enter]
                    when waits (press stage [Back, Down, Enter])
                    did stage [Load "music/B.toml"]
                    press stage [key]
                    did stage [expected]
                    says stage state
                    before <- readIORef (now stage)
                    if well then void (ready stage "Bee" 30) else fails stage "broken"
                    did stage []
                    says stage state
                    found <- readIORef (now stage)
                    loading found `shouldBe` Idle
                    Map.lookup "music/B.toml" (known found) `shouldBe` (if well then Just (Known "Bee" 30 ["drone", "kit"] (Just "On Bee")) else Nothing)
                    found {known = known before, loading = loading before} `shouldBe` before

        it "is only given up without a current track, and can begin again" $ forM_ [Space, StopKey, Restart] $ \key -> onStage abc $ \stage -> do
            press stage [Enter, key]
            did stage [Load "music/A.toml"]
            says stage "Stopped"
            -- The next key finds nothing that it could give up.
            press stage [Space]
            did stage []
            says stage "Loading A…"
            1 <- ready stage "A" 60
            did stage [Load "music/A.toml"]
            says stage "Loading A…"
            2 <- ready stage "A" 60
            did stage [playing 2 "A"]

        it "that is not wanted any more changes no notice, however it ends" $ forM_ [True, False] $ \well -> withA $ \stage -> do
            let end = if well then void (ready stage "B" 30) else fails stage "broken"
            -- Another took its place.
            press stage [Enter, Back, Down, Enter]
            end
            says stage "Loading C…"
            did stage [Load "music/B.toml", Load "music/C.toml"]
            -- It was given up, and something else was refused since.
            press stage [Space]
            writeIORef (places stage) [False]
            press stage [Forward]
            says stage (queueFull "Moving")
            end
            says stage (queueFull "Moving")
            keeps stage [1]

    describe "a play that is refused" $ do
        it "leaves the track before it the current one, and Enter tries again" $ withA $ \stage -> do
            press stage [Enter]
            writeIORef (places stage) [False]
            2 <- ready stage "B" 30
            says stage (queueFull "Playing B")
            detail stage Length `shouldReturn` Just "0:30"
            keeps stage [1]
            did stage [Load "music/B.toml", playing 2 "B"]
            tick stage >> tick stage >> did stage []
            press stage [Space]
            did stage [Ask Pause]
            says stage "Paused · A"
            press stage [Enter]
            3 <- ready stage "B" 30
            did stage [Load "music/B.toml", playing 3 "B"]
            says stage "Playing · B"

    describe "any other request that is refused" $ do
        it "is shown, not repeated, and changes nothing" $
            forM_ [([], Space, "Pausing"), ([Space], Space, "Going on"), ([StopKey], Space, "Going on"), ([], StopKey, "Stopping"), ([], Rewind, "Moving"), ([], Forward, "Moving"), ([], Restart, "Playing A")] $
                \(before, key, what) -> withA $ \stage -> do
                    press stage before
                    was <- statusOf stage
                    writeIORef (actions stage) []
                    writeIORef (places stage) [False]
                    press stage [key]
                    says stage (queueFull what)
                    tick stage >> tick stage
                    length <$> readIORef (actions stage) `shouldReturn` 1
                    statusOf stage `shouldReturn` was

    describe "a play that fails after it was accepted" $ do
        it "leaves everything about the track before it" $ withA $ \stage -> do
            press stage [Enter]
            2 <- ready stage "B" 30
            says stage "Playing · B"
            keeps stage [2]
            carryOut stage [2]
            passes stage 2 >> writeIORef (memoryProblem stage) True
            tick stage
            says stage "Playing · A"
            keeps stage [1]
            times stage (Just ("0:07", "−0:53"))
            seenProblems . seen <$> readIORef (now stage) `shouldReturn` ["no memory"]
            writeIORef (actions stage) []
            press stage [Forward, Space, Restart, Repeat]
            did stage [Ask (Seek 17), Ask Pause, playing 1 "A"]
            passes stage 100 >> tick stage
            did stage [again 1 "A"]
            -- Then another one plays.
            press stage [Repeat, Enter]
            3 <- ready stage "B" 30
            did stage [Load "music/B.toml", playing 3 "B"]
            carryOut stage []
            passes stage 1 >> tick stage
            says stage "Playing · B"
            seenProblems . seen <$> readIORef (now stage) `shouldReturn` []

        it "is not shown if it came and went between two looks" $ withA $ \stage -> do
            press stage [Enter]
            2 <- ready stage "B" 30
            carryOut stage [2]
            -- The player still thinks that B plays.
            press stage [Space, Space]
            writeIORef (memoryProblem stage) False
            tick stage
            seenProblems . seen <$> readIORef (now stage) `shouldReturn` []
            says stage "Playing · A"

        it "leaves whichever track the status names, with several plays and a stop" $ forM_ [Restart, Space] $ \key -> forM_ [True, False] $ \both -> withA $ \stage -> do
            press stage [Enter]
            2 <- ready stage "B" 30
            press stage [Back, Down, Enter]
            3 <- ready stage "C" 40
            press stage [StopKey]
            says stage "Stopped · C"
            keeps stage [3]
            carryOut stage (3 : [2 | both])
            tick stage
            let (number, title) = if both then (1, "A") else (2, "B")
            says stage ("Stopped · " ++ title)
            writeIORef (actions stage) []
            press stage [key]
            did stage [if key == Space then Ask Resume else playing number title]
            says stage ("Playing · " ++ title)

        it "leaves none if there was none" $ onStage abc $ \stage -> do
            press stage [Enter]
            1 <- ready stage "A" 60
            carryOut stage [1]
            tick stage
            says stage "Stopped"
            times stage Nothing
            keeps stage []
            press stage [StopKey, Forward] >> did stage [Load "music/A.toml", playing 1 "A"]

    describe "the recordings that are kept" $
        it "are only those of the current track, however short a time the others played" $ withA $ \stage -> do
            -- No look ever sees one of these move.
            forM_ (zip [2 .. 20] (cycle [[StopKey], [Space], [Space, StopKey], [Forward, StopKey], [StopKey, Forward, Space, StopKey], [Restart, StopKey], []])) $ \(number, keys) -> do
                press stage [Enter]
                found <- ready stage "B" 60
                found `shouldBe` number
                press stage keys
                keeps stage [number]
                -- Some have been carried out by then and some wait.
                when (even number) (carryOut stage [])
                tick stage
                keeps stage [number]
            -- And any of those that wait can come back, with its title.
            press stage [Back, Down, Enter]
            21 <- ready stage "C" 40
            carryOut stage [21] >> tick stage
            keeps stage [20]
            says stage "Stopped · B"

    describe "a track that is loaded again after a change" $ do
        let changed answer = withA $ \stage -> do
                press stage [Back, Up, Enter]
                says stage "Loading A…"
                writeIORef (places stage) [answer]
                2 <- ready stage "Again" 90
                map listedName . (\state -> [track | TrackRow _ track <- rows state]) <$> readIORef (now stage) `shouldReturn` ["Again", "B", "C"]
                writeIORef (actions stage) []
                pure stage
            newDetails stage = details . trackView <$> readIORef (now stage) `shouldReturn`
                [(Title, "Again"), (Level, "100%"), (Length, "1:30"), (File, "A.toml"), (Instruments, "drone, kit"), (About, "On Again")]
            old stage = do
                newDetails stage
                times stage (Just ("0:05", "−0:55"))
                press stage [Restart] >> did stage [playing 1 "A"]
                says stage "Playing · A"
                press stage [Repeat] >> passes stage 100 >> tick stage >> did stage [again 1 "A"]
                press stage [Repeat, Enter] >> did stage [Load "music/A.toml"]
        it "is still the earlier one if the new play is refused" $ do
            stage <- changed False
            says stage (queueFull "Playing Again")
            press stage [Rewind, Forward]
            writeIORef (actions stage) []
            writeIORef (started stage) (Now (Just 1) Playing 5 60) >> writeIORef (waiting stage) []
            tick stage
            old stage
        it "is still the earlier one if the new play fails" $ do
            stage <- changed True
            says stage "Playing · Again"
            newDetails stage
            times stage (Just ("0:00", "−1:30"))
            carryOut stage [2] >> tick stage
            says stage "Playing · A"
            old stage
        it "keeps what is known of it if it cannot be loaded" $ withA $ \stage -> do
            press stage [Back, Up, Open]
            before <- details . trackView <$> readIORef (now stage)
            press stage [Enter] >> fails stage "a.toml: is gone"
            details . trackView <$> readIORef (now stage) `shouldReturn` before

    describe "notices and problems" $
        it "stand on their own lines, one notice at a time and every problem" $ withA $ \stage -> do
            let problems expected = seenProblems . seen <$> readIORef (now stage) `shouldReturn` expected
                both = ["no sound card", "no memory"]
            writeIORef (card stage) True >> writeIORef (memoryProblem stage) True
            tick stage
            says stage "Playing · A" >> problems both
            press stage [Enter]
            says stage "Loading B…" >> problems both
            fails stage "broken"
            says stage "broken" >> problems both
            press stage [Back, Down, Enter]
            says stage "Loading C…" >> problems both
            writeIORef (places stage) [False]
            2 <- ready stage "C" 30
            says stage (queueFull "Playing C") >> problems both
            press stage [Space]
            says stage "Paused · A" >> problems both
            press stage [Enter]
            3 <- ready stage "C" 30
            carryOut stage [] >> tick stage
            says stage "Playing · C" >> problems ["no sound card"]

    describe "repeat" $ do
        let finish stage = passes stage 100 >> tick stage
        it "plays a finished track again, only while it is on" $ withA $ \stage -> do
            finish stage >> tick stage
            did stage []
            says stage "Finished · A"
            -- Turned on after the end.
            press stage [Repeat] >> did stage []
            tick stage >> did stage [again 1 "A"]
            statusLine <$> readIORef (now stage) `shouldReturn` "Playing · A  ·  Repeat on"
            tick stage >> did stage []
            finish stage >> did stage [again 1 "A"]
            -- Turned off before the end.
            press stage [Repeat] >> finish stage >> tick stage >> did stage []
            -- Not after a stop or in a pause.
            press stage [Repeat, Restart, StopKey] >> tick stage >> did stage [playing 1 "A", Ask Stop]
            press stage [Space, Space] >> tick stage >> did stage [Ask Resume, Ask Pause]

        it "that is refused gives no notice, and is tried again only at the next regular look" $ withA $ \stage -> do
            press stage [Repeat]
            writeIORef (places stage) [False, True]
            finish stage
            did stage [again 1 "A"]
            statusLine <$> readIORef (now stage) `shouldReturn` "Finished · A  ·  Repeat on"
            -- This is accepted, and looked at.
            press stage [Rewind] >> did stage [Ask (Seek 50)]
            writeIORef (places stage) [True, False]
            press stage [Forward]
            did stage [Ask (Seek 60)]
            tick stage >> did stage [again 1 "A"]
            tick stage >> did stage [again 1 "A"]
            tick stage >> did stage []

        it "leaves a track without any length finished" $ onStage abc $ \stage -> do
            press stage [Repeat, Enter]
            1 <- ready stage "A" 0
            replicateM_ 5 (passes stage 1 >> tick stage)
            did stage [Load "music/A.toml", playing 1 "A"]
            statusLine <$> readIORef (now stage) `shouldReturn` "Finished · A  ·  Repeat on"
            times stage (Just ("0:00", "−0:00"))

        it "asks for a very short track once at each look, and leaves the keys their time" $ onStage abc $ \stage -> do
            press stage [Repeat, Enter]
            1 <- ready stage "A" 0.004
            did stage [Load "music/A.toml", playing 1 "A"]
            replicateM_ 20 $ do
                -- It is over before the player looks at what it has asked for.
                carryOut stage [] >> passes stage 1
                tick stage
                did stage [again 1 "A"]
                happens stage (Looked AfterRequest (Seen (Just (1, 1)) Finished 0.004 0.004 1 [] 0 0))
                did stage []
            press stage [Repeat] >> finish stage >> tick stage >> did stage []
            press stage [Leave] >> did stage [Quit]

        it "is of the track that the look after a level shows, and of none if that one plays" $
            forM_ [(level', aEnds, same) | level' <- [True, False], aEnds <- [True, False], same <- [True, False]] $ \(level', aEnds, same) -> withA $ \stage -> do
                -- B has another level than the last that was accepted. A has that one, or the same
                -- as B, so that nothing is asked for between the look that shows A and the repeat.
                writeIORef (places stage) [False]
                when same (press stage [Back, Up, Open, Down, Quieter, Back, Down, Open])
                writeIORef (places stage) []
                press stage [Repeat, Down, Quieter, Enter]
                writeIORef (places stage) [True, False]
                2 <- ready stage "B" 60
                writeIORef (actions stage) []
                -- A look finds B at its end, as after a seek, while it still waits for its memory.
                writeIORef (places stage) [level']
                -- Before the answer about its level it fails.
                once <- newIORef True
                writeIORef (meanwhile stage) $ do
                    first <- readIORef once
                    writeIORef once False
                    when first $ do
                        writeIORef (waiting stage) []
                        when aEnds (modifyIORef' (started stage) (\(Now track _ _ total) -> Now track Finished total total))
                happens stage (Looked Regular (Seen (Just (2, 2)) Finished 60 60 1 [] 0 0))
                -- A's own level is asked for after that of B, and then A is repeated if it has finished.
                did stage ([Ask (SetLevel 95)] ++ [Ask (SetLevel 100) | level', not same] ++ [again 1 "A" | level', aEnds])
                tick stage
                did stage ([Ask (SetLevel 95) | not level', same] ++ [again 1 "A" | not level', aEnds])
                statusLine <$> readIORef (now stage) `shouldReturn` "Playing · A  ·  Repeat on"
                tick stage >> did stage []

        it "is only of the current track of the newest look, once at most for a regular look, in any order of things" $ do
            counts <- forM [1 .. 4000] $ \seed -> onStage abc $ \stage -> do
                dice <- newIORef (seed * 7919 :: Int)
                let roll sides = do
                        modifyIORef' dice (\n -> (n * 1103515245 + 12345) `mod` 2147483648)
                        (\n -> n `div` 65536 `mod` sides) <$> readIORef dice
                    -- Some requests are carried out, some plays among them fail, and time goes by.
                    world = roll 3 >>= \chance -> when (chance == 0) $ do
                        (requests, later) <- splitAt <$> roll 5 <*> readIORef (waiting stage)
                        failing <- filterM (const ((== 0) <$> roll 3)) [loadedTrack track | Play _ track <- requests]
                        writeIORef (waiting stage) requests
                        carryOut stage failing
                        roll 4 >>= passes stage . fromIntegral
                        writeIORef (waiting stage) later
                        full <- roll 4
                        writeIORef (places stage) (replicate (if full == 0 then 2 else 0) False)
                    end = do
                        found <- readIORef (now stage)
                        underWay <- (\paths -> not (null paths) && loading found /= Idle) <$> readIORef (loads stage)
                        good <- roll 4
                        when underWay (if good == 0 then fails stage "broken" else roll 4 >>= void . ready stage "X" . fromIntegral)
                writeIORef (meanwhile stage) world
                press stage [EffectsKey]
                happens stage (Found 1 ([Listed "Strike" "music/strike.toml" Nothing], [])) >> happens stage (Tried 1 "music/strike.toml" (Version Nothing (fingerprint0, 7)))
                press stage [EffectsKey, Repeat]
                replicateM_ 120 $ roll 10 >>= \what -> case what of
                    0 -> end
                    1 -> world
                    n | n < 6 -> tick stage
                    -- An effect now and then, with the panel open for no more than that.
                    9 -> press stage [EffectsKey, One, EffectsKey]
                    _ -> roll (fromEnum Louder + 1) >>= \key -> press stage [toEnum key]
                history <- reverse <$> readIORef (log' stage)
                let check (looked, fresh, asked, repeats) entry = case entry of
                        Left (Looked look new) -> pure (Just new, True, if look == Regular then 0 else asked, repeats)
                        Left (Answered _ Accepted) -> pure (looked, False, asked, repeats)
                        Right (Ask request) -> do
                            -- Every request comes after a look at what the last one has done.
                            (seed, fresh) `shouldBe` (seed, True)
                            case request of
                                Play Repeated track -> do
                                    (seed, (\found -> (seenTrack found, seenMusic found, seenLength found > 0)) <$> looked)
                                        `shouldBe` (seed, Just (Just (loadedName track, loadedTrack track), Finished, True))
                                    (seed, asked) `shouldBe` (seed, 0 :: Int)
                                    pure (looked, fresh, asked + 1, repeats + 1)
                                _ -> pure (looked, fresh, asked, repeats)
                        _ -> pure (looked, fresh, asked, repeats)
                (_, _, _, repeats) <- foldM check (Nothing, True, 1, 0 :: Int) history
                let levelsBefore = length [() | (Right (Ask (SetLevel _)), Right (Ask (Play Repeated _))) <- zip history' (drop 1 history')]
                    history' = [Right action | Right action@(Ask _) <- history] :: [Either () (Action Int Int Int)]
                pure (repeats, levelsBefore)
            -- It has really tried that, also straight after a level.
            (sum (map fst counts), sum (map snd counts)) `shouldSatisfy` (\(repeats, both) -> repeats > 1000 && both > 30)

        it "is asked for at no other look, not even if the last regular one came to nothing" $ withA $ \stage -> do
            press stage [Repeat] >> tick stage
            -- The regular look saw it play, and a key takes it to its end.
            press stage (replicate 6 Forward)
            did stage [Ask (Seek place) | place <- [15, 25 .. 65]]
            statusLine <$> readIORef (now stage) `shouldReturn` "Finished · A  ·  Repeat on"
            tick stage >> did stage [again 1 "A"]
            -- And one at which a level was refused is over with that.
            press stage [Back, Up, Open, Down]
            finish stage >> did stage [again 1 "A"]
            passes stage 100
            writeIORef (places stage) [False, False]
            press stage [Quieter] >> tick stage
            did stage [Ask (SetLevel 95), Ask (SetLevel 95)]
            press stage [Forward, Quieter]
            did stage [Ask (Seek 70), Ask (SetLevel 95), Ask (SetLevel 90)]
            tick stage >> did stage [again 1 "A"]

        it "asks for the level too if that is another" $ withA $ \stage -> do
            press stage [Back, Up, Open, Down, Repeat]
            writeIORef (places stage) [False]
            press stage [Quieter]
            finish stage
            did stage [Ask (SetLevel 95), Ask (SetLevel 95), again 1 "A"]

    describe "the timeline" $ do
        it "follows the keys after a stop, and Space plays on from there" $ withA $ \stage -> do
            press stage [StopKey] >> times stage (Just ("0:00", "−1:00"))
            press stage [Forward] >> times stage (Just ("0:10", "−0:50"))
            press stage [Forward] >> times stage (Just ("0:20", "−0:40"))
            press stage [Rewind] >> times stage (Just ("0:10", "−0:50"))
            says stage "Stopped · A"
            press stage [Space] >> times stage (Just ("0:10", "−0:50"))
            passes stage 2 >> tick stage
            says stage "Playing · A" >> times stage (Just ("0:12", "−0:48"))
            press stage [StopKey] >> times stage (Just ("0:00", "−1:00"))
            did stage [Ask Stop, Ask (Seek 10), Ask (Seek 20), Ask (Seek 10), Ask Resume, Ask Stop]
        it "has nothing before a track has played, when those keys do nothing" $ onStage [] $ \stage -> do
            press stage [StopKey, Forward, Forward, Rewind, Space]
            did stage []
            times stage Nothing
        it "is in minutes and two digits of seconds" $
            map timeLabel [0, 9, 10, 59, 60, 61, 69, 600, 6000] `shouldBe` ["0:00", "0:09", "0:10", "0:59", "1:00", "1:01", "1:09", "10:00", "100:00"]
        it "rounds what is left up to a second, and what is over down" $ do
            let at' position total = (\(passed, share, left) -> (passed, share, left)) <$> timeline ((player []) {seen = Seen (Just (1, 1)) Playing position total 1 [] 0 0} :: Player Int Int Int)
            at' 0 125.5 `shouldBe` Just ("0:00", 0, "−2:06")
            at' 41.9999 125.5 `shouldBe` Just ("0:41", 41.9999 / 125.5, "−1:24")
            at' 125 125.5 `shouldBe` Just ("2:05", 125 / 125.5, "−0:01")
            at' 3 3 `shouldBe` Just ("0:03", 1, "−0:00")
            at' 0 6000 `shouldBe` Just ("0:00", 0, "−100:00")
            -- Whole frames that a Double is a little beside.
            [ frame | rate <- [44100, 48000, 384000 :: Double], frame <- [1 .. 59], let whole = 60 - 59 / rate * rate + (frame * rate) / rate - 1
                    , Just (passed, _, left) <- [at' frame 60], (passed, left) /= (label frame, '−' : label (60 - frame)) || whole < 0 ] `shouldBe` []
            [ n | n <- [1 .. 2000 :: Int], Just (_, _, left) <- [at' (0.1 * fromIntegral n) (0.1 * fromIntegral n + 7)], left /= "−0:07" ] `shouldBe` []

    describe "the details" $ do
        let entry about = [Track (Listed "Wall" "music/deep/wall.toml" about)]
        it "are what the list gives before the track is loaded, and what the track gives after it" $ onStage (entry (Just "From the list.\nTwo lines.")) $ \stage -> do
            details . trackView <$> readIORef (now stage) `shouldReturn` []
            press stage [Open]
            details . trackView <$> readIORef (now stage) `shouldReturn` [(Title, "Wall"), (Level, "100%"), (File, "deep/wall.toml"), (About, "From the list.\nTwo lines.")]
            press stage [Enter]
            happens stage (Ready "music/deep/wall.toml" (Known "The wall" 125.9 ["drone", "a.b", "drone"] Nothing) (1, 1))
            details . trackView <$> readIORef (now stage) `shouldReturn` [(Title, "The wall"), (Level, "100%"), (Length, "2:05"), (File, "deep/wall.toml"), (Instruments, "drone, a.b, drone")]
            -- And of the last time that this worked.
            press stage [Enter]
            happens stage (Ready "music/deep/wall.toml" (Known "Wall 2" 5 ["bass"] (Just "New.")) (2, 2))
            details . trackView <$> readIORef (now stage) `shouldReturn` [(Title, "Wall 2"), (Level, "100%"), (Length, "0:05"), (File, "deep/wall.toml"), (Instruments, "bass"), (About, "New.")]
        it "have no About if the list has none" $ onStage (entry Nothing) $ \stage -> do
            press stage [Open]
            map fst . details . trackView <$> readIORef (now stage) `shouldReturn` [Title, Level, File]
        it "can be read to their end when one is taller than its pane" $ do
            let text n = unwords ["Line", show (n :: Int)]
                about = unlines (map text [1 .. 30])
                state0 = foldl' (\state event -> fst (step state event)) (player (entry (Just about))) [Resized (80, 24), Pressed Open]
                go state keys = foldl' (\now' key -> fst (step now' (Pressed key))) state keys
                place' state = (highlighted (trackView state), readFrom (trackView state))
            -- 24 rows are 17 lines within the frame, and 13 of the 30 do not fit.
            room (trackView state0) `shouldBe` (44, 17)
            map (place' . go state0) [replicate n Down | n <- [0 .. 20]]
                `shouldBe` [(Title, 0), (Level, 0), (File, 0)] ++ [(About, n) | n <- [0 .. 13]] ++ replicate 4 (About, 13)
            -- The way back is the same.
            map (place' . go state0) [replicate 20 Down ++ replicate n Up | n <- [0 .. 18]]
                `shouldBe` [(About, n) | n <- [13, 12 .. 0]] ++ [(File, 0), (Level, 0), (Title, 0), (Title, 0), (Title, 0)]
            -- Coming from below, it is met at its end.
            let tall = foldl' (\state event -> fst (step state event)) state0 [Resized (30, 10), Ready "music/deep/wall.toml" (Known "Wall" 5 (map text [1 .. 30]) (Just "Short")) (1 :: Int, 1 :: Int)]
                lowest = go tall (replicate 200 Down)
            highlighted (trackView lowest) `shouldBe` About
            let above = go lowest [Up]
            (highlighted (trackView above), movedTo (reading above) > 0, movedTo (reading (go above [Down]))) `shouldBe` (Instruments, True, 0)
            highlighted (trackView (go above [Down])) `shouldBe` About
            -- A larger terminal shows more of it, and the next key goes on from what is shown.
            let end = go state0 (replicate 20 Down)
                larger = fst (step end (Resized (80, 34)))
            room (trackView larger) `shouldBe` (44, 27)
            readFrom (trackView larger) `shouldBe` 3
            highlighted (trackView (go larger [Up])) `shouldBe` About
            movedTo (reading (go larger [Up])) `shouldBe` 2
            -- With all of it in sight there is nothing to move, nor for a new track.
            place' (go (fst (step end (Resized (80, 60)))) [Up]) `shouldBe` (File, 0)
            movedTo (reading (go end [Back, Open])) `shouldBe` 0
        it "begin at the first one for each track" $ onStage abc $ \stage -> do
            press stage [Open, Down, Down, Back, Down, Open]
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` Title
        it "keep the highlighted one when others come and go" $ onStage (entry Nothing) $ \stage -> do
            press stage [Open, Down, Down, Enter]
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` File
            happens stage (Ready "music/deep/wall.toml" (Known "Wall" 5 ["bass"] (Just "New.")) (1, 1))
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` File
            press stage [Down, Down, Enter]
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` About
            happens stage (Ready "music/deep/wall.toml" (Known "Wall" 5 ["bass"] Nothing) (2, 2))
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` Instruments
            press stage [Up]
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` File
        it "have the path from the folder, however that was written" $ forM_ ["music", "music/", ".", "./", "/a b/c", "/"] $ \place -> do
            let start = if last place == '/' then place else place ++ "/"
                state = begin place ([Track (Listed "X" (start ++ "in/x.toml") Nothing)], []) :: Player Int Int Int
            lookup File (details (trackView (fst (step state (Pressed Open))))) `shouldBe` Just "in/x.toml"
  where
    label :: Double -> String
    label seconds = timeLabel (round seconds)
