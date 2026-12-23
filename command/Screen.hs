-- | How the player looks.
module Screen
    ( draw
    , colours
    , Name (..)
    , wrap
    ) where

import Brick
import Data.Char (GeneralCategory (..), generalCategory)
import Data.List (intercalate, isPrefixOf)
import Graphics.Text.Width (safeWcwidth)
import qualified Graphics.Vty as Vty
import Player
import TrackList (Listed (..))

-- | The lists that scroll.
data Name = TrackList | DetailList deriving (Eq, Ord, Show)

-- | The whole screen, at whatever size it has. The panes have at least 5 rows while there
-- are as many. If the lines below them do not all fit then, the last ones are left out.
draw :: Eq prepared => Player prepared -> Widget Name
draw player = Widget Greedy Greedy $ do
    width <- availWidth <$> getContext
    height <- availHeight <$> getContext
    let below = take (height - 5) $
            [line width (statusLine player)] ++ map (line width) (seenProblems (seen player))
            ++ [timeRow width player] ++ map (withAttr dimmed . line width) (concatMap (keyLines width) keys)
        paneHeight = height - length below
        left = width * 2 `div` 5
    render $ vBox $
        hBox
            [ frame left paneHeight "Tracks" (pane player == Tracks) (tracks (left - 2))
            , frame (width - left) paneHeight "Track details" (pane player == Details) (fields (width - left - 2)) ]
        : below
  where
    tracks width = list TrackList width (pane player == Tracks) (row player) (map item (rows player))
    item (HeadingRow open name _) = (withAttr heading, (if open then "▼ " else "▶ ") ++ clean name)
    item (TrackRow inside track) = (id, (if inside then "  " else "") ++ clean (listedName track))
    fields width = case details player of
        [] -> vBox (map str (wrap width "Choose a track to see its details."))
        shown -> wrapped DetailList width (pane player == Details) (length (takeWhile ((/= highlighted player) . fst) shown))
            [(id, show name ++ "  " ++ intercalate "\n" (map clean (lines value))) | (name, value) <- shown]

-- | A list whose items are cut off, and one whose items are wrapped.
list, wrapped :: Name -> Int -> Bool -> Int -> [(Widget Name -> Widget Name, String)] -> Widget Name
list = listOf (\width text -> [cut width text])
wrapped = listOf wrap

listOf :: (Int -> String -> [String]) -> Name -> Int -> Bool -> Int -> [(Widget Name -> Widget Name, String)] -> Widget Name
listOf fit name width used chosen items = viewport name Vertical (vBox (zipWith item [0 ..] items))
  where
    item index (look, text)
        | index == chosen = visible (withAttr (if used then selected else dimmed) (shown "› " text))
        | otherwise = look (shown "  " text)
    shown mark text = vBox [str (cut width (start ++ part)) | (start, part) <- zip (mark : repeat "  ") (fit (width - 2) text)]

-- | A pane with its title. It is cut off where there is not enough room.
frame :: Int -> Int -> String -> Bool -> Widget Name -> Widget Name
frame width height title used inside = hLimit width $ vLimit height $ vBox
    [ edge ('╭' : take (width - 2) (title ++ repeat '─') ++ "╮")
    , vLimit (max 0 (height - 2)) (hBox [side, hLimit (max 0 (width - 2)) (padRight Max (padBottom Max inside)), side])
    , edge ('╰' : replicate (width - 2) '─' ++ "╯") ]
  where
    edge = border . str
    side = border (hLimit 1 (fill '│'))
    border = withAttr (if used then usedFrame else otherFrame)

-- | One line of the whole width, also if there is no text, for brick gives that no height.
line :: Int -> String -> Widget Name
line width text = str (shown ++ replicate (width - widthOf shown) ' ')
  where shown = cut width (clean text)

timeRow :: Eq prepared => Int -> Player prepared -> Widget Name
timeRow width player = case timeline player of
    Nothing -> line width ""
    Just (passed, share, left) -> hBox
        [ str (cut width start), withAttr barDone (str (replicate done '█')), withAttr barLeft (str (replicate (room - done) '░'))
        , str (cut (width - length start - room) end) ]
      where
        start = passed ++ replicate (7 - length passed) ' '
        end = replicate (7 - length left) ' ' ++ left
        room = max 0 (width - length start - length end)
        done = floor (share * fromIntegral room)

-- | The keys, on the lines that they have where there is room.
keys :: [[String]]
keys =
    [ ["↑↓/j/k Move", "←/h Back", "→/l Open", "Esc Tracks", "Enter Toggle/Play"]
    , ["Space Play/Pause", "s Stop", "r/F −/+10s", "p Restart", "R Repeat"]
    , ["−/+ Level", "q Quit"] ]

-- | A new line begins only between two keys, once the next one does not fit.
keyLines :: Int -> [String] -> [String]
keyLines width = go
  where
    go (key : next : more) | widthOf joined <= width = go (joined : more)
      where joined = key ++ "   " ++ next
    go (key : more) = key : go more
    go [] = []

-- | Break text into lines of a width at most, between words where it can. There is at least
-- one line.
wrap :: Int -> String -> [String]
wrap width text = case lines text of
    [] -> [""]
    given -> concatMap broken given
  where
    broken whole
        | widthOf whole <= width = [whole]
        | null fitting = if width < 1 then [""] else broken (drop 1 rest)
        | " " `isPrefixOf` rest || null (trimmed atSpace) = trimmed fitting : next rest
        | otherwise = trimmed atSpace : next (drop (length atSpace) whole)
      where
        (fitting, rest) = splitWidth width whole
        atSpace = reverse (dropWhile (/= ' ') (reverse fitting))
    next left = case dropWhile (== ' ') left of
        "" -> []
        more -> broken more
    trimmed = reverse . dropWhile (== ' ') . reverse

cut :: Int -> String -> String
cut width = fst . splitWidth width

-- | The longest start of a text that is no wider than this, and the rest.
splitWidth :: Int -> String -> (String, String)
splitWidth room text = case text of
    char : more | safeWcwidth char <= room -> let (start, rest) = splitWidth (room - safeWcwidth char) more in (char : start, rest)
    _ -> ("", text)

widthOf :: String -> Int
widthOf = sum . map safeWcwidth

-- | Text from anywhere, on one line and without anything that could control a terminal.
-- What is only a hint about its layout is left out, for terminals differ in what they make
-- of it.
clean :: String -> String
clean = concatMap $ \char -> case generalCategory char of
    category | category `elem` [Control, LineSeparator, ParagraphSeparator, Surrogate] -> "?"
    Format -> ""
    _ -> [char]

usedFrame, otherFrame, selected, dimmed, heading, barDone, barLeft :: AttrName
usedFrame = attrName "usedFrame"
otherFrame = attrName "otherFrame"
selected = attrName "selected"
dimmed = attrName "dimmed"
heading = attrName "heading"
barDone = attrName "barDone"
barLeft = attrName "barLeft"

colours :: AttrMap
colours = attrMap Vty.defAttr
    [ (usedFrame, fg Vty.cyan)
    , (otherFrame, fg Vty.brightBlack)
    , (selected, fg Vty.cyan `Vty.withStyle` Vty.bold)
    , (dimmed, Vty.defAttr `Vty.withStyle` Vty.dim)
    , (heading, Vty.defAttr `Vty.withStyle` Vty.bold)
    , (barDone, fg Vty.cyan)
    , (barLeft, fg Vty.brightBlack) ]
