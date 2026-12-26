-- | How the player looks, drawn to memory.
module Screens (spec) where

import Akous (MusicState (..))
import Brick (renderWidget)
import Control.Monad
import Data.Char (isControl)
import Data.Foldable (toList)
import Data.List (elemIndices, find, isInfixOf, isPrefixOf, transpose)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import qualified Data.Text.Lazy as Text
import Graphics.Text.Width (safeWcswidth, safeWcwidth)
import qualified Graphics.Vty as Vty
import Graphics.Vty.PictureToSpans (displayOpsForPic)
import Graphics.Vty.Span (SpanOp (..))
import Layout (wrap)
import Player
import Players (player, tracksOf)
import Screen
import Test.Hspec
import TrackList (Entry (..), Listed (..))

-- | What a terminal of a size shows: each row, with the look of each character.
shot :: (Int, Int) -> Player Int Int Int -> [[(Char, Vty.Attr)]]
shot size state = map (concatMap cells . toList) (toList (displayOpsForPic picture size))
  where
    picture = renderWidget (Just colours) [draw state] size
    cells operation = case operation of
        TextSpan look _ _ text -> [(char, look) | char <- Text.unpack text]
        Skip count -> replicate count (' ', Vty.defAttr)
        RowEnd count -> replicate count (' ', Vty.defAttr)

rowsOf :: (Int, Int) -> Player Int Int Int -> [String]
rowsOf size = map (map fst) . shot size

keysAtMost :: [String]
keysAtMost =
    [ "↑↓/j/k Move   ←/h Back   →/l Open   Esc Tracks   Enter Toggle/Play"
    , "Space Play/Pause   s Stop   r/F −/+10s   p Restart   R Repeat"
    , "−/+ Level   f Effects   q Quit" ]

press :: [Key] -> Player Int Int Int -> Player Int Int Int
press keys state = foldl' (\now key -> fst (step now (Pressed key))) state keys

-- The one in the design, with its two entries.
sample :: Player Int Int Int
sample = (press [Open, Down] (player songs))
    { known = Map.fromList [("music/first-wall/first-wall.toml", Known "First wall" 125.4 ["drone", "kit"] Nothing)]
    , played = Map.fromList [(1, Played "music/first-wall/first-wall.toml" "First wall")]
    , seen = Seen (Just (1, 1)) Playing 42.3 125.4 1 [] 0 0 }
  where
    songs = [ Track (Listed "First wall" "music/first-wall/first-wall.toml" Nothing)
            , Heading "Caves" "music/caves" [Listed "One" "music/caves/1.toml" Nothing, Listed "Two" "music/caves/2.toml" Nothing] ]

-- The same with the panel over it: an effect whose light is on, one that is ready, one that has an
-- error and one that is not ready.
sampled :: Player Int Int Int
sampled = (withEffects ["Buzz", "Signal", "Strike", "Thud"] sample)
    { versions = Map.fromList [(effectAt "Buzz", Version "Buzz" (Just 2) 1), (effectAt "Signal", Version "Signal" Nothing 2), (effectAt "Strike", Broken "strike.toml: key: is required")]
    , lights = Map.fromList [(effectAt "Buzz", Nothing)] }

effectAt :: String -> FilePath
effectAt name = "music/effects/" ++ name ++ ".toml"

-- Open the panel on effects with these titles.
withEffects :: [String] -> Player Int Int Int -> Player Int Int Int
withEffects titles state = fst (step (press [EffectsKey] state) (Found (searches state + 1) ([Listed title (effectAt title) Nothing | title <- titles], [])))

keysWithPanel :: [String]
keysWithPanel =
    [ "↑↓/j/k Move   ←/h/Esc Back   →/l Details   Enter/1–9 Play effect"
    , "Space Play/Pause   s Stop   r/F −/+10s   p Restart   R Repeat"
    , "−/+ Level   f Close effects   q Quit" ]

many :: Player Int Int Int
many = (player (Heading "Open" "music/o" [Listed ("In " ++ show n) ("music/o/" ++ show n) Nothing | n <- [1 .. 30 :: Int]] : tracksOf ["Track " ++ show n | n <- [1 .. 30 :: Int]]))
    { opened = Set.singleton "music/o" }

-- The keys by the rule of the issue, worked out in another way than on the screen.
expectedKeys :: [String] -> Int -> [String]
expectedKeys whole width = concatMap (fill . apart) whole
  where
    apart text = case breakOn text of
        (key, "") -> [key]
        (key, rest) -> key : apart (drop 3 rest)
    breakOn text = fromMaybe (text, "") (find (("   " `isPrefixOf`) . snd) [splitAt n text | n <- [0 .. length text]])
    fill [] = []
    fill keys = let count = maximum (1 : [n | n <- [1 .. length keys], length (joined (take n keys)) <= width])
                in joined (take count keys) : fill (drop count keys)
    joined = foldr1 (\a b -> a ++ "   " ++ b)

trimmed :: String -> String
trimmed = reverse . dropWhile (== ' ') . reverse

spec :: Spec
spec = do
    it "is as in the design at 80 by 24" $
        map trimmed (rowsOf (80, 24) sample) `shouldBe`
            [ "╭Tracks────────────────────────╮╭Track details─────────────────────────────────╮"
            , "│› First wall                  ││  Title  First wall                           │"
            , "│  ▶ Caves                     ││› Level  100%                                 │"
            , "│                              ││  Length  2:05                                │"
            , "│                              ││  File  first-wall/first-wall.toml            │"
            , "│                              ││  Instruments  drone, kit                     │" ]
            ++ replicate 12 "│                              ││                                              │" ++
            [ "╰──────────────────────────────╯╰──────────────────────────────────────────────╯"
            , "Playing · First wall  ·  Repeat off"
            , "0:42   ██████████████████████░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░  −1:24"
            , "↑↓/j/k Move   ←/h Back   →/l Open   Esc Tracks   Enter Toggle/Play"
            , "Space Play/Pause   s Stop   r/F −/+10s   p Restart   R Repeat"
            , "−/+ Level   f Effects   q Quit" ]

    it "wraps the keys and the details at 40 by 12" $
        map trimmed (rowsOf (40, 12) (press [Down, Down] sample)) `shouldBe`
            [ "╭Tracks────────╮╭Track details─────────╮"
            , "│› First wall  ││› File                │"
            , "│  ▶ Caves     ││  first-wall/first-wal│" 
            , "│              ││  l.toml              │"
            , "╰──────────────╯╰──────────────────────╯"
            , "Playing · First wall  ·  Repeat off"
            , "0:42   ████████░░░░░░░░░░░░░░░░░░  −1:24"
            , "↑↓/j/k Move   ←/h Back   →/l Open"
            , "Esc Tracks   Enter Toggle/Play"
            , "Space Play/Pause   s Stop   r/F −/+10s"
            , "p Restart   R Repeat"
            , "−/+ Level   f Effects   q Quit" ]

    it "uses all of 200 by 60, and shows a corner at 1 by 1" $ do
        let large = rowsOf (200, 60) sample
        length large `shouldBe` 60
        map safeWcswidth large `shouldBe` replicate 60 200
        take 1 large `shouldBe` ["╭Tracks" ++ replicate 72 '─' ++ "╮╭Track details" ++ replicate 105 '─' ++ "╮"]
        rowsOf (1, 1) sample `shouldBe` ["╭"]

    it "has the parts that there is room for at every size, and cuts off the rest" $ do
        let problems = ["no sound card", "no memory"]
            states = [ ("tracks", press [Browse] sample, []), ("details", sample {seen = (seen sample) {seenProblems = problems}}, problems)
                     , ("many", press (replicate 45 Down) many, []), ("empty", player [], []) ]
            wrong = [ (name, size, what)
                    | width <- [1 .. 100], height <- [1 .. 40], let size = (width, height)
                    , (name, state, listed) <- states, let found = rowsOf size state, what <- faults width height state listed found ]
            faults width height state listed found = concat
                [ ["rows" | length found /= height], ["width" | any ((/= width) . safeWcswidth) found]
                , ["below: " ++ show (map trimmed below) | map trimmed below /= map (trimmed . take width) expected]
                , ["frame" | paneHeight >= 2, not (all (\r -> take 1 r `elem` ["╭", "│", "╰"]) panes) ]
                , ["highlight" | width >= 10, paneHeight >= 3, let count = length (filter (== '›') (concat panes))
                               , count /= length (filter id [not (null (rows state)), not (null (details (trackView state)))])] ]
              where
                (panes, below) = splitAt paneHeight found
                paneHeight = height - length expected
                state' = if isJust (telling state) then wrap width (statusLine state) else [statusLine state]
                expected = take (height - 5) (state' ++ concatMap (wrap width) listed ++ [timeRow] ++ expectedKeys keysAtMost width)
                -- Its bar is tested apart.
                timeRow = case timeline state of
                    Nothing -> ""
                    Just (passed, share, left) -> let room = max 0 (width - 14); done = floor (share * fromIntegral room)
                        in passed ++ replicate (7 - length passed) ' ' ++ replicate done '█' ++ replicate (room - done) '░' ++ replicate (7 - length left) ' ' ++ left
        take 3 wrong `shouldBe` []

    it "has the effects panel below the track details at 80 by 24" $
        map trimmed (rowsOf (80, 24) sampled) `shouldBe`
            [ "╭Tracks────────────────────────╮╭Track details─────────────────────────────────╮"
            , "│› First wall                  ││  Title  First wall                           │"
            , "│  ▶ Caves                     ││› Level  100%                                 │"
            , "│                              ││  Length  2:05                                │"
            , "│                              ││  File  first-wall/first-wall.toml            │"
            , "│                              ││  Instruments  drone, kit                     │"
            , "│                              ││                                              │"
            , "│                              ││                                              │"
            , "│                              ││                                              │"
            , "│                              │╰──────────────────────────────────────────────╯"
            , "│                              │╭Effects───────────────────────────────────────╮"
            , "│                              ││› ● 1 Buzz             › Level  100%          │"
            , "│                              ││  ○ 2 Signal             Limit  2             │"
            , "│                              ││  ! 3 Strike             File                 │"
            , "│                              ││  · 4 Thud               effects/Buzz.toml    │"
            , "│                              ││                                              │"
            , "│                              ││                                              │"
            , "│                              ││                                              │"
            , "╰──────────────────────────────╯╰──────────────────────────────────────────────╯"
            , "Playing · First wall  ·  Repeat off"
            , "0:42   ██████████████████████░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░  −1:24"
            , "↑↓/j/k Move   ←/h/Esc Back   →/l Details   Enter/1–9 Play effect"
            , "Space Play/Pause   s Stop   r/F −/+10s   p Restart   R Repeat"
            , "−/+ Level   f Close effects   q Quit" ]

    it "has the panel at every size, with as many rows as there are for it" $ do
        let long = unwords (replicate 30 "a-long-reason")
            always = [("list", sampled), ("long notice", sampled {notice = Just (Problem long)})]
            -- These are drawn at some of the sizes only, to save time.
            others = [ ("details", press [Down, Down, Open] sampled), ("no track", withEffects ["Buzz"] (player [])), ("none", withEffects [] sample)
                     , ("looking", press [EffectsKey] sample), ("problems", sampled {seen = (seen sampled) {seenProblems = ["no sound card", "no memory"]}}) ]
            wrong = [ (name, size, what) | width <- [1 .. 100], height <- [1 .. 40], let size = (width, height)
                    , (name, state) <- always ++ (if width < 5 || (width + 3 * height) `mod` 11 == 0 then others else []), what <- faults size state (rowsOf size state) ]
            faults (width, height) state shown = concat
                [ ["rows" | length shown /= height], ["width" | any ((/= width) . safeWcswidth) shown]
                , ["below: " ++ show keysShown | keysShown /= map (trimmed . take width) (take (height - whole - length status - 1) (expectedKeys keysWithPanel width))]
                , ["heights: " ++ show heights | heights /= expected]
                , ["titles" | and (zipWith (/=) titles (map (take (max 1 (width - left - 1))) (["╭Track details" | length heights == 2] ++ ["╭Effects"])))]
                , ["highlights: " ++ show marks | width >= 20, height >= 5, marks /= length (filter id ([not (null (rows state)), length heights == 2 && not (null (details (trackView state)))] ++ replicate 2 (maybe False (not . null) (effects state))))] ]
              where
                left = width * 2 `div` 5
                status = (if isJust (telling state) then wrap width else pure) (statusLine state) ++ concatMap (wrap width) (seenProblems (seen state))
                -- The panes keep 5 rows for as long as there are as many.
                rowsWith count = max (min height 5) (height - count - 1 - length (expectedKeys keysWithPanel width))
                whole = rowsWith (length status)
                (panes, below) = splitAt whole shown
                keysShown = map trimmed (drop (length status + 1) below)
                -- The rows of the frames on the right.
                right = map (drop left) panes
                tops = elemIndices '╭' (concatMap (take 1) right)
                heights = zipWith (-) (drop 1 tops ++ [whole]) tops
                titles = [trimmedFrame (right !! top) | top <- tops]
                trimmedFrame = takeWhile (`notElem` "─╮")
                marks = length (elemIndices '›' (concat panes))
                -- Half of what there is with a status of one line, but at most 10. The track details
                -- give up theirs first, down to 5, and then the panel does.
                wanted = min 10 (rowsWith 1 `div` 2)
                expected | whole < 10 = [whole]
                         | whole - wanted >= 5 = [whole - wanted, wanted]
                         | otherwise = [5, whole - 5]
        take 3 wrong `shouldBe` []
        -- So there have been all three of these.
        let heightsAt size state = let shown = map (drop (fst size * 2 `div` 5)) (rowsOf size state)
                                       tops = elemIndices '╭' (concatMap (take 1) shown)
                                       ends = elemIndices '╰' (concatMap (take 1) shown)
                                   in zipWith (\top end -> end - top + 1) tops ends
        map (\height -> heightsAt (80, height) sampled) [40, 26, 25, 24, 17, 16, 15, 14, 10, 7] `shouldBe` [[25, 10], [11, 10], [10, 10], [10, 9], [6, 6], [6, 5], [5, 5], [9], [5], [5]]
        map (\count -> heightsAt (80, 24) sampled {seen = (seen sampled) {seenProblems = replicate count "x"}}) [0 .. 10] `shouldBe` [[10, 9], [9, 9], [8, 9], [7, 9], [6, 9], [5, 9], [5, 8], [5, 7], [5, 6], [5, 5], [9]]

    it "keeps the highlighted effect in sight in a list that is longer than the panel, with numbers for nine" $ do
        let state = withEffects (map name [1 .. 30]) sample
            name n = "Effect " ++ ['0' | n < 10] ++ show (n :: Int) ++ "."
            list keys' = [trimmed (take 23 (drop 33 r)) | r <- drop 11 (take 18 (rowsOf (80, 24) (press keys' state)))]
        list [] `shouldBe` "› · 1 Effect 01." : ["  · " ++ show n ++ ' ' : name n | n <- [2 .. 7]]
        forM_ ([replicate n Down | n <- [0 .. 29]] ++ [replicate 29 Down ++ replicate n Up | n <- [0 .. 29]]) $ \keys' -> do
            let number = effectRow (press keys' state) + 1
            [r | r <- list keys', "›" `isPrefixOf` r] `shouldBe` ["› · " ++ (if number < 10 then show number else " ") ++ ' ' : name number]

    it "says that there are no effects, and that they are looked for" $ do
        let says state = trimmed (drop 33 (rowsOf (80, 24) state !! 11))
        says (withEffects [] sample) `shouldBe` "No effects found in music                     │"
        says (press [EffectsKey] sample) `shouldBe` "Looking for effects…                          │"

    it "names each effect after the version that plays" $ do
        let known = (withEffects ["Ash", "Buzz", "Strike"] sample) {versions = Map.fromList [(effectAt "Ash", Version "Earlier" Nothing 1), (effectAt "Buzz", Broken "is broken")]}
            panelRows = [take 22 (drop 33 line) | line <- drop 11 (rowsOf (80, 24) known)]
        [name | line <- take 3 panelRows, name <- take 1 [name | name <- ["Earlier", "Ash", "Buzz", "Strike"], name `isInfixOf` line]] `shouldBe` ["Buzz", "Earlier", "Strike"]

    it "marks the half of the panel that is in use, and has a colour for each light" $ do
        let looks keys' column = [(char, Vty.attrForeColor look, Vty.attrStyle look) | r <- shot (80, 24) (press keys' sampled), (char, look) <- take 1 (drop column r), char `elem` "›●○!·"]
            used = ('›', Vty.SetTo Vty.cyan, Vty.SetTo Vty.bold)
            other = ('›', Vty.Default, Vty.SetTo Vty.dim)
        -- The panes behind the panel are not in use.
        (looks [] 1, looks [] 33, looks [] 56) `shouldBe` ([other], [other, used], [other])
        (looks [Open] 1, looks [Open] 33, looks [Open] 56) `shouldBe` ([other], [other, other], [used])
        looks [] 35 `shouldBe` [('●', Vty.SetTo Vty.green, Vty.SetTo Vty.bold), ('○', Vty.Default, Vty.SetTo Vty.dim), ('!', Vty.SetTo Vty.red, Vty.Default), ('·', Vty.Default, Vty.SetTo Vty.dim)]
        let frames state = [Vty.attrForeColor look | (r, column) <- [(0, 0), (0, 32), (10, 32)], (_, look) <- take 1 (drop column (shot (80, 24) state !! r))]
        frames sampled `shouldBe` [Vty.SetTo Vty.brightBlack, Vty.SetTo Vty.brightBlack, Vty.SetTo Vty.cyan]

    it "shows every line of a long error in the panel" $ do
        let words' = ["part-" ++ show n ++ "." | n <- [1 .. 60 :: Int]]
            state0 = press [Open] (withEffects ["Buzz"] sample) {versions = Map.fromList [(effectAt "Buzz", Broken (unwords words'))]}
        forM_ [(60, 16), (80, 24), (100, 40), (40, 12)] $ \size -> do
            let shown = map (concat . rowsOf size) (take 70 (iterate (press [Down]) (fst (step state0 (Resized size)))))
            (size, filter (\word -> not (any (word `isInfixOf`) shown)) words') `shouldBe` (size, [])

    it "wraps a notice and the problems, and cuts nothing off while the panes have more than 5 rows" $ do
        let long = concat (replicate 9 "drones-and-basses/") ++ "low-drone.toml"
            reason = "music/first-wall.toml: channels.1.instrument: " ++ long ++ ": oscillator.1.waveform: must be \"sine\", \"saw\" or \"square\" (found \"sign\")"
            card = "the sound card cannot be used: " ++ unwords (replicate 12 "no such device")
            state = sample {notice = Just (Problem reason), seen = (seen sample) {seenProblems = [card, "no memory"]}}
            solid = filter (/= ' ')
            text = solid (reason ++ "  ·  Repeat off" ++ card ++ "no memory")
            faults size = concat
                [ ["cut off at " ++ show size | not (text `isPrefixOf` found), length panes > 5 || not (found `isPrefixOf` text)]
                , ["too low at " ++ show size | snd size >= 5, length panes < 5], ["rows at " ++ show size | length shown /= snd size] ]
              where
                shown = rowsOf size state
                (panes, below) = splitAt (1 + length (takeWhile ((/= "╰") . take 1) shown)) shown
                found = solid (concat below)
        length long `shouldSatisfy` (> 160)
        take 3 (concat [faults (width, height) | width <- [1 .. 100], height <- [2 .. 60]]) `shouldBe` []
        -- What a search could not read is wrapped as a notice is, and so is the title of a track that is loading.
        rowsOf (80, 24) state {notice = Nothing, unreadable = Just reason} `shouldBe` rowsOf (80, 24) state
        rowsOf (80, 24) state {notice = Nothing, loading = Wanted long} `shouldBe` rowsOf (80, 24) state {notice = Just (Problem ("Loading " ++ long ++ "…"))}
        -- At 40 by 12 there are 7 lines for it, and the panes keep their 5.
        map trimmed (drop 5 (rowsOf (40, 12) state {notice = Just (Problem ("first-wall.toml: " ++ take 90 long ++ ": level: is required")), seen = seen sample}))
            `shouldBe` [ "first-wall.toml:", "drones-and-basses/drones-and-basses/dron", "es-and-basses/drones-and-basses/drones-a", "nd-basses/: level: is required  ·", "Repeat off"
                       , "0:42   ████████░░░░░░░░░░░░░░░░░░  −1:24", "↑↓/j/k Move   ←/h Back   →/l Open" ]
        -- A long title is still cut off, for it is in the details.
        let titled = sample {played = Map.fromList [(1, Played "x" long)]}
        map trimmed (drop 18 (rowsOf (80, 24) titled)) `shouldSatisfy` ((== 6) . length)

    it "scrolls to keep the highlighted row in sight, both ways" $ do
        let at' count = rowsOf (80, 24) (press (replicate count Down) many)
            marked shown = [r | r <- shown, "│› " `isPrefixOf` r]
        forM_ [0 .. 60] $ \count -> do
            let state = press (replicate count Down) many
                name = case rows state !! row state of
                    HeadingRow _ title _ -> title
                    TrackRow _ track -> listedName track
            map (isInfixOf (name ++ " ")) (marked (at' count)) `shouldBe` [True]
        take 2 (drop 1 (at' 60)) `shouldSatisfy` all ("│  Track " `isPrefixOf`)

    it "shows every line of a detail that is taller than its pane, and the last one at the end" $ do
        let about = unlines ["Line " ++ show n ++ "." | n <- [1 .. 30 :: Int]]
            state0 = press [Open] (player [Track (Listed "Wall" "music/wall.toml" (Just about))])
        forM_ [(width, height) | width <- [30, 40, 80, 200], height <- [6, 8, 9, 12, 24, 40]] $ \size -> do
            let states = take 60 (iterate (press [Down]) (fst (step state0 (Resized size))))
                shown = map (unlines . rowsOf size) states
                unseen screens = [n | n <- [1 .. 30 :: Int], not (any (("Line " ++ show n ++ ".") `isInfixOf`) screens)]
            (size, unseen shown) `shouldBe` (size, [])
            (size, "Line 30." `isInfixOf` last shown) `shouldBe` (size, True)
            -- The highlighted part is what was moved to, and fills the pane.
            let cells = concat [take 1 [look | (char, look) <- drop (fst size * 2 `div` 5 + 1) r, char == 'L'] | r <- shot size (last states), "Line " `isInfixOf` map fst r]
            map Vty.attrStyle cells `shouldBe` map (const (Vty.SetTo Vty.bold)) cells
        -- No size fails while it is read.
        forM_ [(width, height) | width <- [1 .. 12], height <- [1 .. 12]] $ \size -> do
            let state = foldl' (\now key -> fst (step now key)) state0 (Resized size : map Pressed (replicate 40 Down ++ [Up]))
            map length (map (rowsOf size) [state]) `shouldBe` [snd size]

    it "has a cyan frame around the pane in use, and marks its row" $ do
        let looks state = (corner 0, corner 32, markOf 1, markOf 33)
              where
                cells = transpose (shot (80, 24) state)
                corner x = Vty.attrForeColor . snd <$> take 1 (cells !! x)
                markOf x = (\(_, look) -> (Vty.attrForeColor look, Vty.attrStyle look)) <$> find ((== '›') . fst) (cells !! x)
            cyan = Vty.SetTo Vty.cyan
            gray = Vty.SetTo Vty.brightBlack
            used = Just (cyan, Vty.SetTo Vty.bold)
            other = Just (Vty.Default, Vty.SetTo Vty.dim)
        looks sample `shouldBe` ([gray], [cyan], other, used)
        looks (press [Browse] sample) `shouldBe` ([cyan], [gray], used, other)

    it "shows an open heading with its tracks" $
        [take 15 r | r <- take 4 (drop 1 (rowsOf (80, 24) (press [Back, Down, Open] sample)))]
            `shouldBe` ["│  First wall  ", "│› ▼ Caves     ", "│    One       ", "│    Two       "]

    it "has a notice in place of the state, and every problem below it" $ do
        let state = sample {notice = Just (Problem "b.toml: score: is required"), seen = (seen sample) {seenProblems = ["no sound card", "no memory"]}}
        map trimmed (take 3 (drop 17 (rowsOf (80, 24) state))) `shouldBe` ["b.toml: score: is required  ·  Repeat off", "no sound card", "no memory"]
        trimmed (rowsOf (80, 24) (player []) !! 20) `shouldBe` ""

    it "cuts off and wraps by the width that characters have in a terminal" $ do
        let title = "壁壁壁壁壁壁壁壁壁壁 e\x0301nde 🎸🎸🎸🎸 Donaudampfschifffahrtsgesellschaftskapitän"
            state = press [Open] (player [Track (Listed title "music/x.toml" (Just ("One  two.\n\n" ++ title)))])
        forM_ [(width, height) | width <- [1 .. 60], height <- [1, 7, 24]] $ \size -> do
            let found = rowsOf size state
            (size, filter ((/= fst size) . safeWcswidth) found) `shouldBe` (size, [])
            -- So does the panel, with the names of effects.
            let wide = rowsOf size (press [Open] (withEffects [title, "e\x0301", title ++ title] state) {versions = Map.fromList [(effectAt title, Broken title)]})
            (size, length wide, filter ((/= fst size) . safeWcswidth) wide) `shouldBe` (size, snd size, [])
        -- Nothing is lost where a value wraps.
        let about = [trimmed (drop 35 (reverse (drop 1 (reverse r)))) | r <- drop 7 (take 19 (rowsOf (60, 24) state {inspected = Nothing}))]
        length about `shouldBe` 12
        forM_ [2 .. 30] $ \width -> do
            let parts = wrap width title
            filter ((> width) . safeWcswidth) parts `shouldBe` []
            filter (/= ' ') (concat parts) `shouldBe` filter (/= ' ') title
        wrap 5 "one two three  four" `shouldBe` ["one", "two", "three", "four"]
        wrap 7 "one two\n\n  in" `shouldBe` ["one two", "", "  in"]
        wrap 3 "abcdefgh ij" `shouldBe` ["abc", "def", "gh", "ij"]
        wrap 1 "壁a" `shouldBe` ["a"]
        wrap 4 "壁壁壁" `shouldBe` ["壁壁", "壁"]
        wrap 0 "ab" `shouldBe` [""]
        wrap 4 "" `shouldBe` [""]

    it "lets nothing through that could control the terminal" $ do
        let bad = "a\ESC[31m\r\n\t\0\DEL\x9b\&2J\x2028\x2029\xdcff\x202e\&b"
            state = (press [Open] (player [Heading bad "music/h" [], Track (Listed bad ("music/" ++ bad) (Just bad))])
                {row = 1}) {notice = Just (Problem bad), seen = Seen (Just (1, 1)) Playing 0 5 1 [bad] 0 0}
            inside = press [Open] state
            loaded = inside {known = Map.fromList [("music/" ++ bad, Known bad 5 [bad, bad] (Just bad))]}
        forM_ [state, inside, loaded, loaded {notice = Nothing, loading = Wanted bad}, loaded {notice = Nothing, played = Map.fromList [(1, Played "x" bad)]}] $ \shown -> do
            let found = rowsOf (120, 30) shown
            [char | char <- concat found, isControl char || char `elem` "\x2028\x2029\x202e" || safeWcwidth char < 1] `shouldBe` []
            map safeWcswidth found `shouldBe` replicate 30 120
            isJust (find ("a?[31m????" `isInfixOf`) found) `shouldBe` True
        -- In the panel: a name and a path, what is wrong, a notice of each, and the folder.
        let effect = withEffects [bad, "Buzz"] (player [])
            broken = effect {versions = Map.fromList [(effectAt bad, Broken bad)]}
        forM_ [effect, broken, press [Enter] effect, press [Enter] broken, (withEffects [] (player [])) {folder = bad}] $ \shown -> do
            let found = rowsOf (160, 30) shown
            [char | char <- concat found, isControl char || char `elem` "\x2028\x2029\x202e" || safeWcwidth char < 1] `shouldBe` []
            map safeWcswidth found `shouldBe` replicate 30 160
            isJust (find ("a?[31m????" `isInfixOf`) found) `shouldBe` True
