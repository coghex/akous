-- | How much room there is on the screen, and how text fills it.
module Layout
    ( detailPane
    , effectPane
    , paneWidths
    , panelWidths
    , paneHeight
    , rightHeights
    , keyRows
    , wrap
    , cut
    , widthOf
    , clean
    ) where

import Data.Char (GeneralCategory (..), generalCategory)
import Data.List (isPrefixOf)
import Graphics.Text.Width (safeWcwidth)

-- | The width of a value in the details of a track, and how many of its lines can be seen at once,
-- given whether the effects panel is open, the size of the terminal and the number of lines that
-- the status and the problems need.
detailPane :: Bool -> (Int, Int) -> Int -> (Int, Int)
detailPane open size@(width, _) status = (snd (paneWidths width) - 4, max 1 (fst (rightHeights open size status) - 2))

-- | The same for the details of an effect, in the panel.
effectPane :: (Int, Int) -> Int -> (Int, Int)
effectPane size@(width, _) status = (snd (panelWidths width) - 2, max 1 (snd (rightHeights True size status) - 2))

-- | Both panes, with their frames, in a width.
paneWidths :: Int -> (Int, Int)
paneWidths width = (left, width - left)
  where left = width * 2 `div` 5

-- | The list of effects and the details of one, inside the frame of the panel.
panelWidths :: Int -> (Int, Int)
panelWidths width = (left, inside - left)
  where
    inside = max 0 (snd (paneWidths width) - 2)
    left = inside `div` 2

-- | The panes have at least 5 rows while there are as many. The lines below them have the rest:
-- the status and the problems, the timeline and the keys.
paneHeight :: Bool -> (Int, Int) -> Int -> Int
paneHeight open (width, height) status = height - max 0 (min (height - 5) (status + 1 + length (keyRows open width)))

-- | The rows of the track details and of the effects panel below them. The panel has half of them,
-- but at most 10. When the status and the problems need more than one line, the track details give
-- up rows for that first. Where there are not 5 for each, the panel has them all.
rightHeights :: Bool -> (Int, Int) -> Int -> (Int, Int)
rightHeights open size status
    | not open = (whole, 0)
    | whole < 10 = (0, whole)
    | otherwise = (whole - below, below)
  where
    whole = paneHeight open size status
    below = min (whole - 5) (min 10 (paneHeight open size 1 `div` 2))

keyRows :: Bool -> Int -> [String]
keyRows open width = concatMap (keyLines width) (keys open)

-- | The keys, on the lines that they have where there is room, given whether the effects panel is
-- open.
keys :: Bool -> [[String]]
keys open =
    [ if open then ["↑↓/j/k Move", "←/h/Esc Back", "→/l Details", "Enter/1–9 Play effect"]
        else ["↑↓/j/k Move", "←/h Back", "→/l Open", "Esc Tracks", "Enter Toggle/Play"]
    , ["Space Play/Pause", "s Stop", "r/F −/+10s", "p Restart", "R Repeat"]
    , ["−/+ Level", if open then "f Close effects" else "f Effects", "q Quit"] ]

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
