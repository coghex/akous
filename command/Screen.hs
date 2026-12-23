-- | How the player looks.
module Screen
    ( draw
    , colours
    , Name (..)
    ) where

import Brick
import qualified Graphics.Vty as Vty
import Layout
import Player
import TrackList (Listed (..))

-- | The lists that scroll.
data Name = TrackList | DetailList deriving (Eq, Ord, Show)

-- | The whole screen, at whatever size it has. If the lines below the panes do not all fit,
-- the last ones are left out.
draw :: Ord name => Player name prepared -> Widget Name
draw known = Widget Greedy Greedy $ do
    width <- availWidth <$> getContext
    height <- availHeight <$> getContext
    render (drawn width height known {size = (width, height)})

drawn :: Ord name => Int -> Int -> Player name prepared -> Widget Name
drawn width height player = vBox $
    hBox
        [ frame left rowsOfPanes "Tracks" (pane player == Tracks) (tracks (left - 2))
        , frame right rowsOfPanes "Track details" (pane player == Details) fields ]
    : below
  where
    status = statusLines player
    rowsOfPanes = paneHeight (width, height) (length status)
    below = take (height - rowsOfPanes) $
        map (line width) status ++ [timeRow width player] ++ map (withAttr dimmed . line width) (keyRows width)
    (left, right) = paneWidths width
    tracks room = list TrackList room (pane player == Tracks) (row player) (map item (rows player))
    item (HeadingRow open name _) = (withAttr heading, (if open then "▼ " else "▶ ") ++ clean name)
    item (TrackRow inside track) = (id, (if inside then "  " else "") ++ clean (listedName track))
    fields = case details player of
        [] -> vBox (map str (wrap (right - 2) "Choose a track to see its details."))
        shown -> viewport DetailList Vertical (vBox (map detail shown))
    (lineWidth, visibleLines) = detailRoom player
    -- Of a highlighted one that is taller than the pane, the part that was moved to is shown.
    detail (name, value)
        | name == highlighted player = withAttr (mark (pane player == Details)) $ vBox
            [vBox (map str above), visible (vBox (map str part)), vBox (map str under)]
        | otherwise = vBox (map str (shown "  "))
      where
        (above, rest) = splitAt (readFrom (lineWidth, visibleLines) player) (shown "› ")
        (part, under) = splitAt visibleLines rest
        shown start = zipWith (\before text -> cut (lineWidth + 2) (before ++ text)) (start : repeat "  ") (detailLines lineWidth name value)

-- | The rows of the tracks, given which one is highlighted and whether the pane is in use.
list :: Name -> Int -> Bool -> Int -> [(Widget Name -> Widget Name, String)] -> Widget Name
list name width used chosen items = viewport name Vertical (vBox (zipWith item [0 ..] items))
  where
    item index (look, text)
        | index == chosen = visible (withAttr (mark used) (shown "› " text))
        | otherwise = look (shown "  " text)
    shown start text = str (cut width (start ++ text))

mark :: Bool -> AttrName
mark used = if used then selected else dimmed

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

timeRow :: Int -> Player name prepared -> Widget Name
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
