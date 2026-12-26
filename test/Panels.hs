-- | What the player decides about the effects panel, on the stand-in of "Players".
module Panels (spec) where

import Akous.LoadError (loadError)
import Control.Monad
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.List (sortOn)
import Data.Maybe (isJust, listToMaybe)
import Player
import Players hiding (spec)
import Test.Hspec hiding (before)
import TrackList (Entry (..), Listed (..))

pathOf :: String -> FilePath
pathOf title = "music/effects/" ++ title ++ ".toml"

listed :: String -> Listed
listed title = Listed title (pathOf title) Nothing

found :: Stage -> Int -> [String] -> IO ()
found stage number titles = happens stage (Found number (map listed titles, []))

works :: Stage -> Int -> String -> Int -> IO ()
works stage number title effect = happens stage (Tried number (pathOf title) (Version title Nothing effect))

breaks :: Stage -> Int -> String -> String -> IO ()
breaks stage number title problem = happens stage (Tried number (pathOf title) (Broken problem))

sound :: String -> Int -> Int -> Action Int Int Int
sound title level' effect = Ask (Sound (pathOf title) title level' effect)

-- What there is to see: each effect with its light, and the details of the highlighted one.
shows' :: Stage -> [(String, Light)] -> Expectation
shows' stage expected = do
    state <- readIORef (now stage)
    [(listedName effect, lit (listedPath effect) state) | effects' <- maybe [] pure (shownEffects state), effect <- effects'] `shouldBe` expected

detailsAre :: Stage -> [(Field, String)] -> Expectation
detailsAre stage expected = details . effectView <$> readIORef (now stage) `shouldReturn` expected

using :: Stage -> Maybe Panel -> Expectation
using stage expected = panel <$> readIORef (now stage) `shouldReturn` expected

-- The effects that the player holds, wherever a version can be.
held :: Stage -> [Int] -> Expectation
held stage expected = (\state -> [effect | Version _ _ effect <- Map.elems (versions state)]) <$> readIORef (now stage) `shouldReturn` expected

onRow :: Stage -> Int -> Expectation
onRow stage expected = effectRow <$> readIORef (now stage) `shouldReturn` expected

-- The panel is open on three effects, which are ready as 1, 2 and 3.
opening :: Stage -> IO ()
opening stage = do
    press stage [EffectsKey]
    found stage 1 three
    zipWithM_ (works stage 1) three [1 ..]
    writeIORef (actions stage) []

three :: [String]
three = ["Buzz", "Strike", "Tick"]

withPanel :: (Stage -> IO a) -> IO a
withPanel action = withA $ \stage -> opening stage >> action stage

forward :: Stage -> Int -> IO ()
forward stage ms = modifyIORef' (time stage) (+ fromIntegral ms * 1000000)

spec :: Spec
spec = do
    describe "opening and closing" $ do
        it "goes to the list, and back to the pane that was in use" $ forM_ [Tracks, Details] $ \before -> forM_ [[EffectsKey], [Back], [Browse], [Open, EffectsKey], [Open, Back, Back], [Open, Browse, Browse]] $ \keys -> onStage abc $ \stage -> do
            press stage (Down : [Open | before == Details])
            press stage [Down | before == Details]
            was <- readIORef (now stage)
            opening stage
            using stage (Just InList)
            press stage keys
            using stage Nothing
            is <- readIORef (now stage)
            is {effects = effects was, versions = versions was, searches = searches was, effectChosen = effectChosen was, effectReading = effectReading was} `shouldBe` was
            -- The keys belong to that pane again.
            press stage [Up]
            (\state -> (row state, highlighted (trackView state))) <$> readIORef (now stage) `shouldReturn` (if before == Tracks then (0, Title) else (1, Title))

        it "leaves the track details at the place that was read, with fewer lines to be seen" $ onStage [Track (Listed "Wall" "music/w.toml" (Just (unlines (replicate 40 "A line."))))] $ \stage -> do
            press stage (Open : replicate 14 Down)
            let reads' lines' line = (\view -> (room view, highlighted view, readFrom view)) . trackView <$> readIORef (now stage) `shouldReturn` ((44, lines'), About, line)
            reads' 17 11
            press stage [EffectsKey] >> reads' 8 11
            press stage [EffectsKey] >> reads' 17 11

        it "looks for effects each time, with a new number" $ onStage abc $ \stage -> do
            press stage (concat (replicate 3 [EffectsKey, EffectsKey]) ++ [EffectsKey, Back, EffectsKey])
            did stage (map Search [1 .. 5])

    describe "each key" $ do
        -- In all that the music can do, with the second effect highlighted.
        let panelKeys = [Down, Up, Open, Back, Browse, Enter, EffectsKey, Quieter, Louder, Repeat] ++ [One .. Nine]
        it "is in the tables of this test" $ [key | key <- [minBound ..], key `notElem` (map fst musicKeys ++ panelKeys)] `shouldBe` []
        forM_ [Tracks, Details] $ \behind -> forM_ [InList, InDetails] $ \part -> forM_ (zip [0 ..] situations) $ \(index, (name, prepare, withCurrent)) ->
            it ("does what it should " ++ show part ++ " over " ++ show behind ++ ", " ++ name) $
                forM_ (map (fmap (!! index)) musicKeys ++ map (, []) panelKeys) $ \(key, music) ->
                    (if withCurrent then withA else onStage abc . (\act stage -> press stage [Down] >> act stage)) $ \stage -> do
                        press stage [Open]
                        () <- prepare stage
                        when (behind == Tracks) (press stage [Browse])
                        opening stage
                        press stage (Down : [Open | part == InDetails])
                        before <- readIORef (now stage)
                        press stage [key]
                        done <- reverse <$> readIORef (actions stage)
                        let effect = lookup key ([(Enter, sound "Strike" 100 2)] ++ [(One, sound "Buzz" 100 1), (Two, sound "Strike" 100 2), (Three, sound "Tick" 100 3)])
                            -- Down does not leave the first detail, which the last keys were about.
                            inDetails = part == InDetails
                        (key, filter (/= LookAgain) done) `shouldBe` (key, music ++ maybe [] pure effect)
                        state <- readIORef (now stage)
                        (key, panel state, effectRow state, highlighted (effectView state)) `shouldBe` case key of
                            Down | inDetails -> (key, Just InDetails, 1, File)
                                 | otherwise -> (key, Just InList, 2, Level)
                            Up | not inDetails -> (key, Just InList, 0, Level)
                            Open -> (key, Just InDetails, 1, Level)
                            EffectsKey -> (key, Nothing, 1, Level)
                            _ | key `elem` [Back, Browse] -> (key, if inDetails then Just InList else Nothing, 1, Level)
                            _ -> (key, Just part, 1, Level)
                        effectLevels state `shouldBe` Map.fromList [(pathOf "Strike", 95) | key == Quieter, inDetails] <> Map.fromList [(pathOf "Strike", 100) | key == Louder, inDetails]
                        -- Nothing behind the panel moves.
                        (key, pane state, row state, levels state, highlighted (trackView state), listedName <$> inspected state)
                            `shouldBe` (key, behind, 1, Map.empty, Title, Just "B")
                        repeating state `shouldBe` (key == Repeat)
                        (key, loading state) `shouldBe` (key, if key `notElem` [Space, StopKey, Restart] then loading before
                            else if loading before == Wanted "B" then Unwanted Nothing
                            else if not (null music) && not withCurrent then Wanted "B" else Idle)

        it "for playing gives up what is loaded first, and then plays the highlighted track, with the panel in use" $
            forM_ [Space, Restart] $ \key -> forM_ [InList, InDetails] $ \part -> forM_ [Tracks, Details] $ \behind -> onStage abc $ \stage -> do
                press stage (Down : [Open | behind == Details])
                opening stage
                press stage [Open | part == InDetails]
                let same = (\state -> (panel state, pane state, row state)) <$> readIORef (now stage) `shouldReturn` (Just part, behind, 1)
                    loads' = says stage "Loading B…" >> same
                press stage [key] >> did stage [Load "music/B.toml"] >> loads'
                -- Its details are to be seen above the panel.
                fmap listedName . inspected <$> readIORef (now stage) `shouldReturn` Just "B"
                press stage [key] >> did stage [] >> says stage "Stopped" >> same
                press stage [key] >> did stage [] >> loads'
                1 <- ready stage "B" 60
                did stage [Load "music/B.toml"]
                2 <- ready stage "B" 60
                did stage [playing 2 "B"] >> says stage "Playing · B" >> same

        it "for playing does nothing over a heading" $ forM_ [Space, Restart] $ \key -> onStage [Heading "H" "music/h" [Listed "One" "music/h/1.toml" Nothing]] $ \stage -> do
            opening stage
            press stage [key]
            did stage []

        it "does nothing but close the panel and act on the music where there are no effects" $ forM_ [Nothing, Just []] $ \none ->
            forM_ [key | key <- [minBound ..], key `notElem` map fst musicKeys] $ \key -> withA $ \stage -> do
                press stage [EffectsKey]
                forM_ none (found stage 1)
                writeIORef (actions stage) []
                before <- readIORef (now stage)
                press stage [key]
                did stage []
                state <- readIORef (now stage)
                (key, state {repeating = False}) `shouldBe` (key, if key `elem` [Back, Browse, EffectsKey] then before {panel = Nothing} else before)
                detailsAre stage []

    describe "the list" $ do
        it "is empty before the effects are found, and then has them all, whatever becomes of them" $ onStage abc $ \stage -> do
            press stage [EffectsKey]
            effects <$> readIORef (now stage) `shouldReturn` Nothing
            found stage 1 three
            shows' stage [(name, NotReady) | name <- three]
            works stage 1 "Buzz" 1
            breaks stage 1 "Strike" "strike.toml: key: is required"
            shows' stage [("Buzz", Usable), ("Strike", Faulty), ("Tick", NotReady)]
            says stage "Stopped"
        it "stops at both ends" $ withPanel $ \stage -> do
            press stage [Up] >> onRow stage 0
            press stage [Down, Down] >> onRow stage 2
            press stage [Down] >> onRow stage 2
        it "gives the first nine a number, whichever is highlighted" $ forM_ [1, 8, 9, 10, 12] $ \count -> withA $ \stage -> do
            let names = [['E', letter] | letter <- take count ['a' ..]]
            press stage [EffectsKey]
            found stage 1 names
            zipWithM_ (works stage 1) names [1 ..]
            forM_ [[], [Down], replicate 20 Down] $ \keys -> do
                press stage keys
                writeIORef (actions stage) []
                forM_ (zip [One .. Nine] [1 ..]) $ \(key, number) -> do
                    press stage [key]
                    did stage [sound name 100 number | name <- take 1 (drop (number - 1) names)]
            -- The others are played by Enter.
            onRow stage (count - 1)
            press stage [Enter] >> did stage [sound (last names) 100 count]
        it "shows what was wrong while the effects were looked for" $ withA $ \stage -> do
            press stage [EffectsKey]
            let bad file = loadError file "is bad"
            happens stage (Found 1 ([listed "Buzz"], [bad "a.toml"]))
            says stage "a.toml: is bad"
            shows' stage [("Buzz", NotReady)]
            press stage [EffectsKey, EffectsKey]
            happens stage (Found 2 ([], [bad "a.toml", bad "b.toml", bad "c.toml"]))
            says stage "a.toml: is bad (and 2 more)"

    describe "playing an effect" $ do
        let ways = [([], Enter), ([Open], Enter), ([], One), ([Open], One)]
        it "that is not ready does nothing but say so" $ forM_ ways $ \(keys, key) -> withA $ \stage -> do
            press stage [EffectsKey]
            found stage 1 three
            press stage keys
            writeIORef (actions stage) []
            before <- readIORef (now stage)
            press stage [key]
            did stage []
            says stage "Buzz was not ready yet"
            (\state -> state {notice = notice before}) <$> readIORef (now stage) `shouldReturn` before
            -- It does not play later by itself.
            works stage 1 "Buzz" 1 >> tick stage >> did stage []
            press stage [key] >> did stage [sound "Buzz" 100 1]
            says stage "Playing · A"
        it "that has an error shows it, and what is playing goes on" $ forM_ ways $ \(keys, key) -> withA $ \stage -> do
            press stage [EffectsKey]
            found stage 1 three >> breaks stage 1 "Buzz" "music/effects/Buzz.toml: key: is required"
            says stage "Playing · A"
            press stage keys
            writeIORef (actions stage) []
            press stage [key]
            did stage []
            says stage "music/effects/Buzz.toml: key: is required"
            detailsAre stage [(Error, "music/effects/Buzz.toml: key: is required")]
            shows' stage [("Buzz", Faulty), ("Strike", NotReady), ("Tick", NotReady)]
        it "that is refused says so, and changes nothing" $ forM_ ways $ \(keys, key) -> withPanel $ \stage -> do
            press stage keys
            writeIORef (places stage) [False]
            before <- readIORef (now stage)
            press stage [key]
            did stage [sound "Buzz" 100 1]
            says stage (queueFull "Playing Buzz")
            (\state -> state {notice = notice before}) <$> readIORef (now stage) `shouldReturn` before
            tick stage >> tick stage >> did stage []
        it "gives its notices by the rules of the others" $ withPanel $ \stage -> do
            let refuse = writeIORef (places stage) [False] >> press stage [Enter]
            -- Keys that are not about playing leave it, and any that is removes it.
            refuse
            press stage [Down, Up, Open, Down, Up, Quieter, Louder, Back, Repeat, Repeat, Rewind, EffectsKey, EffectsKey]
            says stage (queueFull "Playing Buzz")
            forM_ [Space, StopKey, Restart, Enter, One] $ \key -> do
                refuse
                notice <$> readIORef (now stage) `shouldReturn` Just (Problem (queueFull "Playing Buzz"))
                press stage [key]
                notice <$> readIORef (now stage) `shouldReturn` Nothing
            -- A track that is being loaded is still said to be.
            press stage [EffectsKey, Enter, EffectsKey, Enter, Two]
            says stage "Loading B…"
            2 <- ready stage "B" 60
            says stage "Playing · B"

    describe "the status line" $ do
        let skipped = "An effect was skipped, because too many sound at once"
            unread = "a.toml: is bad"
            refuse stage key = writeIORef (places stage) [False] >> press stage [key]
            newest stage = searches <$> readIORef (now stage)
            searched stage problems = do
                number <- newest stage
                happens stage (Found number (map listed three ++ [Listed "Vent" (pathOf "Vent") Nothing], problems))
            unreadIn stage = searched stage [loadError "a.toml" "is bad"]
            reopen stage = press stage [EffectsKey, EffectsKey]
            -- What there can be to say, how it comes to that, and what is left when a search has
            -- found all well, has not read a file, and when 1, which plays Buzz, or p is pressed.
            loadingB = "Loading B…"
            begun stage = press stage [EffectsKey, Enter, EffectsKey]
            music = "Playing · A"
            table =
                [ ("nothing", \_ -> pure (), music, music, unread, music, music)
                , ("a track that is loading", begun, loadingB, loadingB, loadingB, loadingB, music)
                , ("a track that failed", \stage -> begun stage >> happens stage (Failed "music/B.toml" "B.toml: is bad"), "B.toml: is bad", "B.toml: is bad", "B.toml: is bad", music, music)
                , ("a refused request", (`refuse` Forward), queueFull "Moving", queueFull "Moving", queueFull "Moving", music, music)
                , ("a refused effect", (`refuse` One), queueFull "Playing Buzz", queueFull "Playing Buzz", queueFull "Playing Buzz", music, music)
                , ("a refused request while a track is loading", \stage -> begun stage >> refuse stage Forward, queueFull "Moving", queueFull "Moving", queueFull "Moving", loadingB, music)
                , ("a skipped effect", \stage -> modifyIORef' (skips stage) (+ 1) >> tick stage, skipped, skipped, skipped, music, music)
                , ("a file that was not read", unreadIn, unread, music, unread, music, music)
                , ("an effect that is broken", \stage -> press stage [Four], "is broken", "is broken", "is broken", music, music)
                , ("one while a track is loading", \stage -> begun stage >> press stage [Four], "is broken", "is broken", "is broken", loadingB, music)
                ]
            ready' stage = breaks stage 1 "Vent" "is broken"
            opened' action = withPanel $ \stage -> searched stage [] >> ready' stage >> action stage
        it "tells what a key or the music gave before what a search could not read, which waits" $
            forM_ table $ \(name, come, before, well, bad, afterOne, afterRestart) -> forM_ [False, True] $ \late -> forM_ [False, True] $ \closed -> do
                -- It comes before the search begins, or after that.
                let set action = opened' $ \stage -> do
                        () <- if late then reopen stage >> come stage else come stage >> reopen stage
                        when closed (press stage [EffectsKey])
                        is before stage
                        () <- action stage
                        pure ()
                    is expected stage = (\state -> (what, statusLine state)) <$> readIORef (now stage) `shouldReturn` (what, expected ++ "  ·  Repeat off")
                    what = (name, late, closed)
                set $ \stage -> searched stage [] >> is well stage
                set $ \stage -> do
                    unreadIn stage >> is bad stage
                    -- That it is loaded says nothing new either.
                    newest stage >>= \number -> works stage number "Tick" 3 >> is bad stage
                    -- It is told once nothing else is, and then taken away by the next key.
                    press stage [Restart] >> is (if bad == unread then music else unread) stage
                    press stage [Restart] >> is music stage
                unless closed $ set $ \stage -> press stage [One] >> is afterOne stage
                set $ \stage -> press stage [Restart] >> is afterRestart stage
        it "tells the newest of what keys and the music gave" $ do
            let givers = [(come, said') | (name, come, said', _, _, _, _) <- table, name `notElem` ["nothing", "a track that is loading", "a file that was not read"]]
            forM_ givers $ \(first', _) -> forM_ givers $ \(second, said') -> opened' $ \stage -> do
                unreadIn stage >> first' stage
                -- Nothing is being loaded any more, or Enter would only wait.
                modifyIORef' (now stage) (\state -> state {loading = Idle})
                second stage >> says stage said'
        it "tells what was not read once the track is loaded, and also if it cannot be" $ forM_ [True, False] $ \well -> opened' $ \stage -> do
            begun stage >> writeIORef (actions stage) []
            unreadIn stage >> says stage loadingB
            if well then void (ready stage "B" 60) else do
                happens stage (Failed "music/B.toml" "B.toml: is bad") >> says stage "B.toml: is bad"
                press stage [One]
            says stage unread
            press stage [One] >> says stage (if well then "Playing · B" else music)
        it "tells it once an effect that did not play is ready, and goes on with the track that is loading" $ opened' $ \stage -> do
            begun stage >> press stage [Four] >> says stage "is broken"
            newest stage >>= \number -> works stage number "Vent" 4 >> says stage loadingB
            newest stage >>= \number -> breaks stage number "Vent" "is broken" >> press stage [Four]
            unreadIn stage >> says stage "is broken"
            press stage [StopKey] >> says stage unread
        it "takes away one message with one key, also if that loads the highlighted track" $ onStage abc $ \stage -> do
            press stage [EffectsKey] >> found stage 1 three >> breaks stage 1 "Buzz" "is broken" >> press stage [One]
            happens stage (Found 1 (map listed three, [loadError "a.toml" "is bad"])) >> says stage "is broken"
            press stage [Space] >> says stage "Loading A…"
            1 <- ready stage "A" 60
            says stage unread
        it "never loses what was not read before it could be seen, also if requests are refused again and again" $ opened' $ \stage -> do
            begun stage >> unreadIn stage >> writeIORef (places stage) [False]
            _ <- ready stage "B" 60
            says stage (queueFull "Playing B")
            forM_ [One, One, Space, Restart] $ \key -> do
                refuse stage key
                isJust . notice <$> readIORef (now stage) `shouldReturn` True
            press stage [One] >> says stage unread
            press stage [One] >> says stage music

    describe "effects that are skipped" $ do
        let skipped = "An effect was skipped, because too many sound at once"
            more stage count = modifyIORef' (skips stage) (+ count)
        it "are noticed at the look that counts more of them, and at no other" $ withPanel $ \stage -> do
            press stage [Enter] >> tick stage
            says stage "Playing · A"
            more stage 1 >> says stage "Playing · A"
            tick stage >> says stage skipped
            tick stage >> says stage skipped
            press stage [StopKey] >> tick stage
            says stage "Stopped · A"
            more stage 3 >> tick stage >> says stage skipped
            press stage [One] >> tick stage >> says stage "Stopped · A"
        it "are noticed by the look after a request too, and with the panel closed" $ withPanel $ \stage -> do
            press stage [Enter, EffectsKey]
            more stage 1
            press stage [Forward] >> says stage skipped
        it "are no news if the count goes back" $ withPanel $ \stage -> do
            more stage 5 >> tick stage >> press stage [StopKey]
            writeIORef (skips stage) 0 >> tick stage >> says stage "Stopped · A"

    describe "the light" $ do
        let lightsAre stage expected = map snd . (\state -> [(effect, lit (listedPath effect) state) | effects' <- maybe [] pure (effects state), effect <- effects']) <$> readIORef (now stage) `shouldReturn` expected
        it "is on for 180 ms after a trigger that was accepted" $ withPanel $ \stage -> do
            -- The look before was some time ago.
            forward stage 60
            press stage [Enter] >> lightsAre stage [On, Usable, Usable]
            forward stage 100 >> tick stage >> lightsAre stage [On, Usable, Usable]
            modifyIORef' (time stage) (+ 79999999) >> tick stage >> lightsAre stage [On, Usable, Usable]
            modifyIORef' (time stage) (+ 1) >> tick stage >> lightsAre stage [Usable, Usable, Usable]
            lights <$> readIORef (now stage) `shouldReturn` Map.empty
            press stage [Enter] >> lightsAre stage [On, Usable, Usable]
            forward stage 5000 >> tick stage >> lightsAre stage [Usable, Usable, Usable]
        it "is on for as long after the last of two" $ withPanel $ \stage -> do
            press stage [Two]
            forward stage 100 >> press stage [Two]
            forward stage 100 >> tick stage >> lightsAre stage [Usable, On, Usable]
            forward stage 79 >> tick stage >> lightsAre stage [Usable, On, Usable]
            forward stage 1 >> tick stage >> lightsAre stage [Usable, Usable, Usable]
        it "is each effect's own, and goes off with the panel closed too" $ withPanel $ \stage -> do
            press stage [One]
            forward stage 100 >> press stage [Three]
            lightsAre stage [On, Usable, On]
            press stage [EffectsKey]
            forward stage 100 >> tick stage >> lightsAre stage [Usable, Usable, On]
            forward stage 100 >> tick stage >> lightsAre stage [Usable, Usable, Usable]
        it "stays off for a trigger that was refused, and leaves one that is on as it was" $ withPanel $ \stage -> do
            press stage [Two]
            forward stage 100
            writeIORef (places stage) [False, False]
            press stage [One, Two]
            lightsAre stage [Usable, On, Usable]
            forward stage 80 >> tick stage >> lightsAre stage [Usable, Usable, Usable]

    describe "the details" $ do
        it "are the level, the limit if there is one, and the file, or else what is wrong" $ onStage abc $ \stage -> do
            press stage [EffectsKey] >> detailsAre stage []
            found stage 1 three
            detailsAre stage [(Level, "100%"), (File, "effects/Buzz.toml")]
            happens stage (Tried 1 (pathOf "Buzz") (Version "Buzz" (Just 3) 1))
            detailsAre stage [(Level, "100%"), (Limit, "3"), (File, "effects/Buzz.toml")]
            works stage 1 "Buzz" 1
            detailsAre stage [(Level, "100%"), (File, "effects/Buzz.toml")]
            breaks stage 1 "Strike" "no good"
            press stage [Down] >> detailsAre stage [(Error, "no good")]
            highlighted . effectView <$> readIORef (now stage) `shouldReturn` Error
            press stage [Open, Down, Up, Quieter] >> detailsAre stage [(Error, "no good")]
            effectLevels <$> readIORef (now stage) `shouldReturn` Map.empty
        it "begin at the first one for each effect" $ withPanel $ \stage -> do
            let at' expected = highlighted . effectView <$> readIORef (now stage) `shouldReturn` expected
            press stage [Open, Down] >> at' File
            press stage [Back] >> at' File
            press stage [Open] >> at' Level
            press stage [Down, Back, Down] >> at' Level
        it "can be read to their end when one is taller than the pane" $ onStage abc $ \stage -> do
            press stage [EffectsKey]
            found stage 1 three >> breaks stage 1 "Buzz" (unwords ["part-" ++ show n | n <- [1 .. 40 :: Int]])
            press stage [Open]
            let at' expected = readFrom . effectView <$> readIORef (now stage) `shouldReturn` expected
                lines' = (\state -> let view = effectView state in length (concat [detailLines (fst (room view)) name text | (name, text) <- details view]) - snd (room view)) <$> readIORef (now stage)
            -- 80 by 24 leaves 9 rows for the panel, 7 of them within its frame.
            room . effectView <$> readIORef (now stage) `shouldReturn` (21, 7)
            hidden <- lines'
            hidden `shouldSatisfy` (> 5)
            forM_ ([1 .. hidden] ++ [hidden, hidden]) $ \expected -> press stage [Down] >> at' expected
            forM_ ([hidden - 1, hidden - 2 .. 0] ++ [0]) $ \expected -> press stage [Up] >> at' expected
            -- A larger terminal shows more of it.
            press stage (replicate 100 Down)
            happens stage (Resized (80, 60))
            room . effectView <$> readIORef (now stage) `shouldReturn` (21, 8)
            at' (hidden - 1)
        it "begin at the first line of another one that takes the place of the one that was read" $ withPanel $ \stage -> do
            let long = unwords ["part-" ++ show n | n <- [1 .. 40 :: Int]]
                at' expected = (\view -> (highlighted view, readFrom view)) . effectView <$> readIORef (now stage) `shouldReturn` expected
                name = concat (replicate 20 "long-name-")
            press stage [Open]
            breaks stage 1 "Buzz" long
            press stage (replicate 5 Down) >> at' (Error, 5)
            works stage 1 "Buzz" 1 >> at' (File, 0)
            breaks stage 1 "Buzz" long >> at' (Error, 5)
            press stage [EffectsKey, EffectsKey]
            found stage 2 [name] >> works stage 2 name 1
            press stage (Open : replicate 4 Down) >> at' (File, 3)
            breaks stage 2 name long >> at' (Error, 0)
            press stage [Down] >> at' (Error, 1)

    describe "a level" $ do
        it "goes from 0 to 100 percent in steps of 5, and counts from the next time" $ withPanel $ \stage -> do
            press stage [Down, Open, Louder, Enter] >> did stage [sound "Strike" 100 2]
            press stage [Quieter] >> did stage []
            press stage [Enter, Two, One] >> did stage [sound "Strike" 95 2, sound "Strike" 95 2, sound "Buzz" 100 1]
            detailsAre stage [(Level, "95%"), (File, "effects/Strike.toml")]
            press stage (replicate 25 Quieter ++ [Enter]) >> did stage [sound "Strike" 0 2]
            detailsAre stage [(Level, "0%"), (File, "effects/Strike.toml")]
            press stage [Louder, Enter] >> did stage [sound "Strike" 5 2]
            press stage (replicate 25 Louder ++ [Enter]) >> did stage [sound "Strike" 100 2]
        it "changes only where it is highlighted, and never that of the track behind the panel" $ withA $ \stage -> do
            press stage [Down]
            highlighted . trackView <$> readIORef (now stage) `shouldReturn` Level
            opening stage
            press stage [Quieter, Open, Down, Quieter, Louder, Back, Quieter]
            state <- readIORef (now stage)
            (levels state, effectLevels state) `shouldBe` (Map.empty, Map.empty)
        it "stays with the path of its effect, also while that is away" $ withPanel $ \stage -> do
            press stage [Down, Open, Quieter, Quieter, EffectsKey, EffectsKey]
            found stage 2 ["Ash", "Buzz", "Strike"]
            zipWithM_ (works stage 2) ["Ash", "Buzz", "Strike"] [4 ..]
            writeIORef (actions stage) []
            press stage [One, Two, Three] >> did stage [sound "Ash" 100 4, sound "Buzz" 100 5, sound "Strike" 90 6]
            press stage [EffectsKey, EffectsKey]
            found stage 3 ["Ash"]
            press stage [EffectsKey, EffectsKey]
            found stage 4 ["Strike"] >> works stage 4 "Strike" 7
            writeIORef (actions stage) []
            press stage [One] >> did stage [sound "Strike" 90 7]

    describe "opening the panel again" $ do
        it "plays each earlier version until the new one is ready" $ withPanel $ \stage -> do
            press stage [EffectsKey, EffectsKey] >> did stage [Search 2]
            let plays = press stage [One, Two, Three]
            shows' stage [(name, Usable) | name <- three]
            plays >> did stage [sound "Buzz" 100 1, sound "Strike" 100 2, sound "Tick" 100 3]
            -- Buzz is gone, Strike is edited, Tick is broken now, and Vent is new.
            found stage 2 ["Strike", "Tick", "Vent"]
            held stage [2, 3]
            forward stage 1000 >> tick stage
            shows' stage [("Strike", Usable), ("Tick", Usable), ("Vent", NotReady)]
            plays >> did stage [sound "Strike" 100 2, sound "Tick" 100 3]
            says stage "Vent was not ready yet"
            works stage 2 "Strike" 12
            plays >> did stage [sound "Strike" 100 12, sound "Tick" 100 3]
            breaks stage 2 "Tick" "tick.toml: is broken"
            press stage [One, Two] >> did stage [sound "Strike" 100 12]
            says stage "tick.toml: is broken"
            works stage 2 "Vent" 14
            plays >> did stage [sound "Strike" 100 12, sound "Vent" 100 14]
            held stage [12, 14]
            -- And one that is right again.
            press stage [EffectsKey, EffectsKey] >> found stage 3 ["Strike", "Tick", "Vent"]
            works stage 3 "Tick" 23
            writeIORef (actions stage) []
            press stage [Two] >> did stage [sound "Tick" 100 23]
        it "says what would play until the new version is there, also if two files exchange their titles" $ withA $ \stage -> do
            let files titles = [Listed title path Nothing | (title, path) <- titles]
                (a, b) = ("music/a.toml", "music/b.toml")
                loads' number path title effect = happens stage (Tried number path (Version title Nothing effect))
                plays (key, title, path, effect) = do
                    press stage [key] >> did stage [Ask (Sound path title 100 effect)]
                    writeIORef (places stage) [False]
                    press stage [key] >> says stage (queueFull ("Playing " ++ title))
                    writeIORef (actions stage) []
            press stage [EffectsKey]
            happens stage (Found 1 (files [("Buzz", a), ("Strike", b)], []))
            loads' 1 a "Buzz" 1 >> loads' 1 b "Strike" 2
            forM_ [(One, "Buzz", a, 1), (Two, "Strike", b, 2), (Enter, "Buzz", a, 1)] $ \what -> writeIORef (actions stage) [] >> plays what
            -- Now b is Buzz. The rows move only with what plays.
            press stage [EffectsKey, EffectsKey]
            happens stage (Found 2 (files [("Buzz", b), ("Strike", a)], []))
            shows' stage [("Buzz", On), ("Strike", On)]
            writeIORef (actions stage) []
            mapM_ plays [(One, "Buzz", a, 1), (Two, "Strike", b, 2), (Enter, "Buzz", a, 1)]
            loads' 2 b "Buzz" 12
            -- With equal titles they are in the order of their paths.
            shows' stage [("Buzz", On), ("Buzz", On)]
            mapM_ plays [(One, "Buzz", a, 1), (Two, "Buzz", b, 12), (Enter, "Buzz", a, 1)]
            loads' 2 a "Strike" 11
            shows' stage [("Buzz", On), ("Strike", On)]
            mapM_ plays [(One, "Buzz", b, 12), (Two, "Strike", a, 11), (Enter, "Strike", a, 11)]
            -- One that cannot be played has the title that was found.
            press stage [EffectsKey, EffectsKey]
            happens stage (Found 3 (files [("Ash", a), ("Buzz", b), ("Vent", "music/v.toml")], []))
            shows' stage [("Buzz", On), ("Strike", On), ("Vent", NotReady)]
            press stage [Three] >> says stage "Vent was not ready yet"
            happens stage (Tried 3 a (Broken "a.toml: is broken"))
            shows' stage [("Ash", On), ("Buzz", On), ("Vent", NotReady)]
        it "is in the order of the titles that it shows, with the same one highlighted, wherever that goes" $ forM_ [InList, InDetails] $ \part -> withA $ \stage -> do
            let path letter = "music/" ++ letter : ".toml"
                paths = map path ['a' .. 'l']
                titles = ["T" ++ letter : "" | letter <- ['a' .. 'l']]
                loads' number letter title effect = happens stage (Tried number (path letter) (Version title Nothing effect))
                -- The rows, the numbers, the highlighted one and its details.
                are rows' (chosen, title, effect) = do
                    state <- readIORef (now stage)
                    [(listedName row', listedPath row') | row' <- concat (shownEffects state)] `shouldBe` rows'
                    writeIORef (actions stage) []
                    press stage [One .. Nine]
                    played' <- reverse <$> readIORef (actions stage)
                    [(name, file) | Ask (Sound file name _ _) <- played'] `shouldBe` [row' | row' <- take 9 rows', snd row' /= path 'l']
                    writeIORef (actions stage) []
                    press stage [Enter] >> did stage [Ask (Sound (path chosen) title 95 effect)]
                    effectRow state `shouldBe` length (takeWhile ((/= path chosen) . snd) rows')
                    using stage (Just part)
                    (\view -> (highlighted view, lookup File (details view))) . effectView <$> readIORef (now stage) `shouldReturn` (if part == InDetails then File else Level, Just (drop 6 (path chosen)))
                start = zip titles paths
                without letter = filter ((/= path letter) . snd)
            press stage [EffectsKey]
            happens stage (Found 1 ([Listed title file Nothing | (title, file) <- start], []))
            forM_ (zip3 ['a' .. 'k'] titles [1 ..]) $ \(letter, title, effect) -> loads' 1 letter title effect
            -- The one in row 9, at a level of its own.
            press stage (replicate 8 Down ++ [Open, Quieter] ++ (if part == InDetails then [Down] else [Back]))
            are start ('i', "Ti", 9)
            -- Another goes from behind the ninth row to the front, and the highlighted one to row 10.
            loads' 1 'k' "Ash" 11
            are (("Ash", path 'k') : without 'k' start) ('i', "Ti", 9)
            -- Letters count as in the search, whatever their case.
            loads' 1 'k' "tAA" 11
            are (take 1 start ++ ("tAA", path 'k') : drop 1 (without 'k' start)) ('i', "Ti", 9)
            -- The highlighted one goes there itself.
            loads' 1 'i' "Aa" 9
            are (("Aa", path 'i') : take 1 start ++ ("tAA", path 'k') : drop 1 (without 'i' (without 'k' start))) ('i', "Aa", 9)
            -- An equal title comes after it or before it, by the path.
            loads' 1 'k' "Aa" 11
            are (("Aa", path 'i') : ("Aa", path 'k') : without 'i' (without 'k' start)) ('i', "Aa", 9)
            loads' 1 'c' "Aa" 3
            are (("Aa", path 'c') : ("Aa", path 'i') : ("Aa", path 'k') : without 'c' (without 'i' (without 'k' start))) ('i', "Aa", 9)
            -- One that breaks takes back the title that was found, and its row.
            happens stage (Tried 1 (path 'c') (Broken "is broken"))
            rows' <- concat . shownEffects <$> readIORef (now stage)
            map listedPath rows' `shouldBe` map path "ikabcdefghjl"
            effectRow <$> readIORef (now stage) `shouldReturn` 0
            happens stage (Tried 1 (path 'i') (Broken "is broken"))
            effectRow <$> readIORef (now stage) `shouldReturn` 9
            press stage [Enter] >> says stage "is broken"
            using stage (Just part)
        it "highlights the one in the same row if the highlighted one is gone, by the rows that were shown" $ onStage abc $ \stage -> do
            press stage [EffectsKey]
            let files titles = [Listed title ("music/" ++ file ++ ".toml") Nothing | (title, file) <- titles]
            happens stage (Found 1 (files [("A", "a"), ("B", "b"), ("C", "c")], []))
            -- It is the last row now.
            happens stage (Tried 1 "music/a.toml" (Version "Z" Nothing 1)) >> onRow stage 2
            -- The keys go through the rows as they are shown.
            forM_ [(Up, "c"), (Up, "b"), (Up, "b"), (Down, "c"), (Down, "a"), (Down, "a")] $ \(key, file) -> do
                press stage [key]
                effectChosen <$> readIORef (now stage) `shouldReturn` Just ("music/" ++ file ++ ".toml")
            press stage [EffectsKey, EffectsKey]
            happens stage (Found 2 (files [("B", "b"), ("C", "c"), ("D", "d"), ("E", "e")], [])) >> onRow stage 2
            press stage [Enter] >> says stage "D was not ready yet"
        it "takes away a notice of the search before that is not true any more" $ onStage abc $ \stage -> do
            let search number names bad = press stage [EffectsKey, EffectsKey] >> happens stage (Found number (map listed names, [loadError file "is bad" | file <- bad]))
            press stage [EffectsKey]
            happens stage (Found 1 (map listed three, [loadError "a.toml" "is bad", loadError "b.toml" "is bad"]))
            says stage "a.toml: is bad (and 1 more)"
            search 2 three ["b.toml"] >> says stage "b.toml: is bad"
            press stage [EffectsKey, EffectsKey] >> says stage "b.toml: is bad"
            -- That one is too late, and the next counts.
            happens stage (Found 2 ([], [])) >> says stage "b.toml: is bad"
            happens stage (Found 3 (map listed three, [])) >> says stage "Stopped"
            search 4 three ["a.toml", "b.toml"] >> says stage "a.toml: is bad (and 1 more)"
            search 5 three [] >> says stage "Stopped"
        it "takes away what was wrong in the folder at the start too" $ do
            let opened' at' = fst (step at' (Pressed EffectsKey)) :: Player Int Int Int
                bad = opened' (begin "music" ([Track (listed "A")], [loadError "a.toml" "is bad"]))
                after' at' number = statusLine (fst (step at' (Found number ([], []))))
            after' bad 0 `shouldBe` "a.toml: is bad  ·  Repeat off"
            after' bad 1 `shouldBe` "Stopped  ·  Repeat off"
            -- That there are no tracks is as true as before.
            after' (opened' (begin "music" ([], []))) 1 `shouldBe` "No tracks found in music  ·  Repeat off"
        it "keeps the notice about an effect that did not play true" $ do
            let said keys = \act -> withA $ \stage -> do
                    press stage [EffectsKey]
                    found stage 1 three >> breaks stage 1 "Strike" "is broken"
                    press stage keys
                    () <- act stage
                    pure ()
                again stage = press stage [EffectsKey, EffectsKey]
            -- Not ready, and then ready or broken. Another effect changes nothing.
            said [One] $ \stage -> do
                says stage "Buzz was not ready yet"
                works stage 1 "Tick" 3 >> says stage "Buzz was not ready yet"
                works stage 1 "Buzz" 1 >> says stage "Playing · A"
            said [One] $ \stage -> breaks stage 1 "Buzz" "is wrong" >> says stage "is wrong"
            -- Broken, and then right, broken in another way, or gone.
            said [Two] $ \stage -> do
                again stage >> found stage 2 three >> says stage "is broken"
                works stage 1 "Strike" 2 >> says stage "is broken"
                works stage 2 "Buzz" 1 >> says stage "is broken"
                works stage 2 "Strike" 2 >> says stage "Playing · A"
            said [Two] $ \stage -> again stage >> found stage 2 three >> breaks stage 2 "Strike" "is worse" >> says stage "is worse"
            said [Two] $ \stage -> again stage >> found stage 2 ["Buzz"] >> says stage "Playing · A"
        it "leaves every other notice as it is" $ do
            let skipped = "An effect was skipped, because too many sound at once"
                others = [ (\stage -> writeIORef (places stage) [False] >> press stage [One], queueFull "Playing Buzz")
                         , (\stage -> writeIORef (places stage) [False] >> press stage [Space], queueFull "Pausing")
                         , (\stage -> modifyIORef' (skips stage) (+ 1) >> tick stage, skipped)
                         , (\stage -> press stage [EffectsKey, Enter, EffectsKey], "Loading B…")
                         , (\stage -> press stage [EffectsKey, Enter, EffectsKey] >> happens stage (Failed "music/B.toml" "B.toml: is bad"), "B.toml: is bad") ]
            forM_ others $ \(act, notice') -> withPanel $ \stage -> do
                -- Each comes after a notice of the search and one about an effect.
                happens stage (Found 1 (map listed three, [loadError "a.toml" "is bad"]))
                breaks stage 1 "Strike" "is broken" >> press stage [Two]
                () <- act stage
                says stage notice'
                last' <- searches <$> readIORef (now stage)
                press stage [EffectsKey, EffectsKey]
                found stage (last' + 1) three
                zipWithM_ (works stage (last' + 1)) three [1 ..]
                says stage notice'
        it "leaves the highlighted effect highlighted if it is still there" $ forM_ [InList, InDetails] $ \part -> withPanel $ \stage -> do
            press stage [Down, EffectsKey, EffectsKey]
            onRow stage 1
            press stage (if part == InDetails then [Open, Down] else [])
            found stage 2 ["Ash", "Buzz", "Mast", "Strike"]
            onRow stage 3
            using stage (Just part)
            highlighted . effectView <$> readIORef (now stage) `shouldReturn` (if part == InDetails then File else Level)
            -- If it is gone, another is, and its details are not in use.
            press stage [EffectsKey, EffectsKey]
            press stage (if part == InDetails then [Open, Down] else [])
            found stage 3 ["Ash", "Buzz"]
            onRow stage 1
            using stage (Just InList)
            highlighted . effectView <$> readIORef (now stage) `shouldReturn` Level
            press stage [EffectsKey, EffectsKey]
            found stage 4 [] >> onRow stage 0 >> detailsAre stage []
            press stage [Down, Up, Open, Enter, One] >> using stage (Just InList)
        it "counts only what the last search gives, whichever ends first" $ forM_ [True, False] $ \closed -> onStage abc $ \stage -> do
            press stage [EffectsKey]
            found stage 1 three
            works stage 1 "Buzz" 1
            press stage [EffectsKey, EffectsKey]
            -- What the first search has given is an earlier version. The rest of it comes too late.
            shows' stage [("Buzz", Usable), ("Strike", NotReady), ("Tick", NotReady)]
            works stage 1 "Strike" 2
            shows' stage [("Buzz", Usable), ("Strike", NotReady), ("Tick", NotReady)]
            found stage 2 ["Buzz", "Strike", "Vent"]
            works stage 2 "Buzz" 11 >> breaks stage 2 "Strike" "new error" >> works stage 2 "Vent" 13
            when closed (press stage [EffectsKey])
            writeIORef (actions stage) []
            before <- readIORef (now stage)
            found stage 1 three
            happens stage (Found 1 ([], [loadError "a" "is bad"]))
            works stage 1 "Buzz" 1 >> breaks stage 1 "Buzz" "old error" >> works stage 1 "Strike" 2 >> works stage 1 "Tick" 3
            readIORef (now stage) `shouldReturn` before
            unless closed $ do
                press stage [One, Two, Three] >> did stage [sound "Buzz" 100 11, sound "Vent" 100 13]
                detailsAre stage [(Level, "100%"), (File, "effects/Buzz.toml")]
        it "has what was loaded while it was closed" $ onStage abc $ \stage -> do
            press stage [EffectsKey, EffectsKey]
            found stage 1 three >> works stage 1 "Buzz" 1
            using stage Nothing
            press stage [One] >> did stage [Search 1]
            press stage [EffectsKey, One] >> did stage [Search 2, sound "Buzz" 100 1]

    it "lets the player be left while effects are looked for and loaded" $ forM_ [0 .. 2 :: Int] $ \far -> withA $ \stage -> do
        press stage [EffectsKey]
        when (far > 0) (found stage 1 three)
        when (far > 1) (works stage 1 "Buzz" 1)
        press stage [Leave] >> did stage [Search 1, Quit]

    it "never shows, holds or plays what is not there, in any order of things" $ do
        played' <- forM [1 .. 4000] $ \seed -> onStage abc $ \stage -> do
            dice <- newIORef (seed * 7919 :: Int)
            let roll sides = do
                    modifyIORef' dice (\n -> (n * 1103515245 + 12345) `mod` 2147483648)
                    (\n -> n `div` 65536 `mod` sides) <$> readIORef dice
                paths = ["music/" ++ letter : ".toml" | letter <- "abcdefghijkl"]
                -- The chances of a key.
                pressing = [6 .. 9]
                titleFor = (\n -> "Title " ++ show n) <$> roll 6
            -- Of the last search: what it found, and what came of each. Titles have nothing to do
            -- with paths, and can change at any time.
            truth <- newIORef (0 :: Int, Nothing :: Maybe [(String, FilePath)], Map.empty :: Map.Map FilePath (Version Int))
            replicateM_ 120 $ do
                last' <- searches <$> readIORef (now stage)
                chance <- roll 10
                before <- readIORef (now stage)
                number <- (\late -> if late == 0 then max 0 (last' - 1) else last') <$> roll 4
                case chance of
                    0 -> do
                        there <- filterM (const ((< 2) <$> roll 3)) paths >>= mapM (\path -> (, path) <$> titleFor)
                        when (last' > 0) $ do
                            unread <- roll 2
                            happens stage (Found number ([Listed title path Nothing | (title, path) <- there], [loadError "bad.toml" ("is bad since " ++ show number) | unread == 1]))
                            when (number == last') $ unreadable <$> readIORef (now stage) `shouldReturn` (if unread == 1 then Just ("bad.toml: is bad since " ++ show number) else Nothing)
                            when (number == last') $ modifyIORef' truth (\(_, _, old) -> (number, Just there, Map.filterWithKey (\path _ -> path `elem` map snd there) old))
                    n | n < 4 -> do
                        (known', names, _) <- readIORef truth
                        forM_ (if known' == last' then names else Nothing) $ \there -> unless (null there) $ do
                            path <- snd . (there !!) <$> roll (length there)
                            good <- roll 5
                            title <- titleFor
                            effect <- roll 100000
                            let version = if good == 0 then Broken (path ++ " is broken") else Version title Nothing effect
                            happens stage (Tried number path version)
                            when (number == last') $ modifyIORef' truth (\(a, b, old) -> (a, b, Map.insert path version old))
                    4 -> do
                        more <- roll 3
                        when (more == 0) $ modifyIORef' (skips stage) (+ 1)
                        forward stage 70 >> tick stage
                        when (more == 0) $ notice <$> readIORef (now stage) `shouldReturn` Just (Problem "An effect was skipped, because too many sound at once")
                    5 -> roll 60 >>= \width -> roll 30 >>= \height -> happens stage (Resized (width, height))
                    n | n < 8 -> roll 6 >>= \key -> (roll 4 >>= \full -> when (full == 0) (writeIORef (places stage) [False])) >> press stage [[EffectsKey, Open, Enter, One, Two, Three] !! key]
                    _ -> roll (fromEnum (maxBound :: Key) + 1) >>= \key -> press stage [toEnum key]
                state <- readIORef (now stage)
                writeIORef (places stage) []
                (_, names, versions') <- readIORef truth
                -- What comes by itself takes away no notice but its own, and what was not read is
                -- lost only after it was told.
                when (chance `elem` [0, 1, 2, 3, 5]) $ case notice before of
                    Just (OfEffect _ _) -> pure ()
                    other -> (seed, notice state) `shouldBe` (seed, other)
                when (chance /= 0 && unreadable state /= unreadable before) $
                    (seed, unreadable state, telling before) `shouldBe` (seed, Nothing, unreadable before)
                forM_ (notice state) $ \_ -> (seed, telling state == unreadable state) `shouldBe` (seed, False)
                done <- readIORef (actions stage)
                writeIORef (actions stage) []
                -- What plays is what the list says.
                let shown = sortOn (\(title, path) -> (title, path)) [(title', path) | (title, path) <- maybe [] id names, let title' = case Map.lookup path versions' of { Just (Version other _ _) -> other; _ -> title }]
                forM_ [(title, path, effect) | Ask (Sound path title _ effect) <- done] $ \(title, path, effect) -> do
                    (seed, Map.lookup path versions') `shouldBe` (seed, Just (Version title Nothing effect))
                    (seed, shown) `shouldSatisfy` (((title, path) `elem`) . snd)
                (seed, versions state) `shouldBe` (seed, versions')
                forM_ (notice state) $ \said -> case said of
                    OfEffect path problem -> (seed, Just problem) `shouldBe` (seed, case (lookup path [(there, title) | (title, there) <- shown], Map.lookup path versions') of
                        (Just title, Nothing) -> Just (title ++ " was not ready yet")
                        (Just _, Just (Broken now')) -> Just now'
                        _ -> Nothing)
                    _ -> pure ()
                (seed, map (\effect -> (listedName effect, listedPath effect)) <$> shownEffects state) `shouldBe` (seed, shown <$ names)
                let count = length shown
                -- The highlighted one stays while it is there, unless a key was pressed.
                (seed, effectChosen state) `shouldSatisfy` (\(_, path) -> maybe (count == 0) (`elem` map snd shown) path)
                when (effectChosen before /= effectChosen state && not (chance `elem` pressing)) $
                    (seed, effectChosen before) `shouldSatisfy` (maybe True (`notElem` map snd shown) . snd)
                (seed, effectChosen state) `shouldBe` (seed, listToMaybe (drop (effectRow state) (map snd shown)))
                (seed, effectRow state) `shouldSatisfy` (\(_, at') -> at' >= 0 && at' <= max 0 (count - 1))
                when (panel state == Just InDetails) $ (seed, count) `shouldSatisfy` ((> 0) . snd)
                (seed, null (details (effectView state))) `shouldBe` (seed, count == 0)
                unless (count == 0) $ (seed, isJust (lookup (highlighted (effectView state)) (details (effectView state)))) `shouldBe` (seed, True)
            history <- readIORef (log' stage)
            pure (length [() | Right (Ask Sound {}) <- history])
        sum played' `shouldSatisfy` (> 4000)
