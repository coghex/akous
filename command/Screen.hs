-- | How the player looks.
module Screen
    ( draw
    , colours
    , Name (..)
    ) where

import Brick
import Data.Maybe (isJust)
import qualified Graphics.Vty as Vty
import Layout
import Player
import TrackList (Listed (..))

-- | The lists that scroll.
data Name = TrackList | DetailList | EffectList | EffectDetailList deriving (Eq, Ord, Show)

-- | The whole screen, at whatever size it has. If the lines below the panes do not all fit,
-- the last ones are left out.
draw :: Ord name => Player name effect prepared -> Widget Name
draw known = Widget Greedy Greedy $ do
    width <- availWidth <$> getContext
    height <- availHeight <$> getContext
    render (drawn width height known {size = (width, height)})

drawn :: Ord name => Int -> Int -> Player name effect prepared -> Widget Name
drawn width height player = vBox $
    hBox
        [ frame left whole "Tracks" (outside Tracks) (tracks (left - 2))
        , vBox $
            [frame right above "Track details" (outside Details) (ofTrack (trackView player)) | not open || above > 0]
            ++ [frame right below' "Effects" True (effectsPanel player (panelWidths width)) | open] ]
    : below
  where
    open = isJust (panel player)
    outside part = not open && pane player == part
    status = statusLines player
    whole = paneHeight open (width, height) (length status)
    (above, below') = rightHeights open (width, height) (length status)
    below = take (height - whole) $
        map (line width) status ++ [timeRow width player] ++ map (withAttr dimmed . line width) (keyRows open width)
    (left, right) = paneWidths width
    tracks space = list TrackList space (outside Tracks) (row player) (map item (rows player))
    item (HeadingRow unfolded name _) = Item (withAttr heading) Nothing ((if unfolded then "▼ " else "▶ ") ++ clean name)
    item (TrackRow inside track) = Item id Nothing ((if inside then "  " else "") ++ clean (listedName track))
    ofTrack view
        | null (details view) = message (right - 2) "Choose a track to see its details."
        | otherwise = fields DetailList (outside Details) view

-- | The effects on the left and the details of the highlighted one on the right, in these widths.
effectsPanel :: Ord name => Player name effect prepared -> (Int, Int) -> Widget Name
effectsPanel player (left, right) = case shownEffects player of
    Nothing -> message (left + right) "Looking for effects…"
    Just [] -> message (left + right) ("No effects found in " ++ clean (folder player))
    Just found -> hBox
        [ hLimit left (list EffectList left (panel player == Just InList) (effectRow player) (zipWith item [1 ..] found))
        , hLimit right (fields EffectDetailList (panel player == Just InDetails) (effectView player)) ]
  where
    item :: Int -> Listed -> Item
    item number effect = Item id (Just (light (lit (listedPath effect) player))) ((if number < 10 then ' ' : show number else "  ") ++ ' ' : clean (listedName effect))
    light state = case state of
        On -> (lightOn, '●')
        Usable -> (dimmed, '○')
        NotReady -> (dimmed, '·')
        Faulty -> (lightBad, '!')

message :: Int -> String -> Widget Name
message width = vBox . map str . wrap width

-- | Details. Of a highlighted one that is taller than the pane, the part that was moved to is
-- shown.
fields :: Name -> Bool -> View -> Widget Name
fields name used view = viewport name Vertical (vBox (map detail (details view)))
  where
    (lineWidth, visibleLines) = room view
    detail (field', value)
        | field' == highlighted view = withAttr (mark used) $ vBox
            [vBox (map str above), visible (vBox (map str part)), vBox (map str under)]
        | otherwise = vBox (map str (shown "  "))
      where
        (above, rest) = splitAt (readFrom view) (shown "› ")
        (part, under) = splitAt visibleLines rest
        shown start = zipWith (\before text -> cut (lineWidth + 2) (before ++ text)) (start : repeat "  ") (detailLines lineWidth field' value)

-- | A row of a list: how it looks while it is not highlighted, a light with its own look, if it
-- has one, and its text.
data Item = Item (Widget Name -> Widget Name) (Maybe (AttrName, Char)) String

-- | The rows of a list, given which one is highlighted and whether the pane is in use.
list :: Name -> Int -> Bool -> Int -> [Item] -> Widget Name
list name width used chosen items = viewport name Vertical (vBox (zipWith item [0 ..] items))
  where
    item index (Item look light text)
        | index == chosen = visible (withAttr (mark used) (shown "› " light text))
        | otherwise = look (shown "  " light text)
    shown start Nothing text = str (cut width (start ++ text))
    shown start (Just (look, light)) text = hBox [str (cut width start), withAttr look (str (cut (width - 2) [light])), str (cut (width - 3) text)]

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

timeRow :: Int -> Player name effect prepared -> Widget Name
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

usedFrame, otherFrame, selected, dimmed, heading, lightOn, lightBad, barDone, barLeft :: AttrName
usedFrame = attrName "usedFrame"
otherFrame = attrName "otherFrame"
selected = attrName "selected"
dimmed = attrName "dimmed"
heading = attrName "heading"
lightOn = attrName "lightOn"
lightBad = attrName "lightBad"
barDone = attrName "barDone"
barLeft = attrName "barLeft"

colours :: AttrMap
colours = attrMap Vty.defAttr
    [ (usedFrame, fg Vty.cyan)
    , (otherFrame, fg Vty.brightBlack)
    , (selected, fg Vty.cyan `Vty.withStyle` Vty.bold)
    , (dimmed, Vty.defAttr `Vty.withStyle` Vty.dim)
    , (heading, Vty.defAttr `Vty.withStyle` Vty.bold)
    , (lightOn, fg Vty.green `Vty.withStyle` Vty.bold)
    , (lightBad, fg Vty.red)
    , (barDone, fg Vty.cyan)
    , (barLeft, fg Vty.brightBlack) ]
