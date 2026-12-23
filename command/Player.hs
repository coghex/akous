{-# LANGUAGE StrictData #-}
-- | What the player does, apart from the terminal and from the sound. 'step' takes one thing
-- that has happened and decides everything that follows from it.
--
-- The data is strict, because what is not worked out yet can hold the recordings of a track
-- that is not needed any more.
module Player
    ( Player (..)
    , Pane (..)
    , Field (..)
    , Loading (..)
    , Notice (..)
    , Known (..)
    , Loaded (..)
    , Played (..)
    , Seen (..)
    , begin
    -- * What happens, and what is to be done
    , Event (..)
    , Key (..)
    , Look (..)
    , Action (..)
    , Request (..)
    , Reason (..)
    , step
    -- * What there is to see
    , Row (..)
    , rows
    , details
    , highlighted
    , detailLines
    , readFrom
    , detailRoom
    , statusLine
    , statusLines
    , timeline
    , timeLabel
    ) where

import Akous (Accepted (..), LoadError, MusicState (..))
import Control.Exception (displayException)
import Data.List (intercalate, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Set as Set
import Layout (clean, cut, detailPane, wrap)
import System.FilePath (addTrailingPathSeparator)
import TrackList (Entry (..), Listed (..))

-- | The player, given what a track is once it can be played, and a name that tells one such
-- track from another without holding its recordings. In the list, tracks go by their paths.
data Player name prepared = Player
    { folder :: FilePath
    , entries :: [Entry]
    , opened :: Set.Set FilePath
    -- ^ The headings that show their tracks.
    , row :: Int
    -- ^ The highlighted one of 'rows'.
    , pane :: Pane
    -- ^ The one in use. It is 'Details' only if they are those of a track.
    , inspected :: Maybe Listed
    , field :: Field
    -- ^ The highlighted detail. It may not be known now, see 'highlighted'.
    , movedTo :: Int
    -- ^ The first line of it that is shown, if it is taller than its pane, see 'readFrom'.
    , size :: (Int, Int)
    -- ^ The columns and rows of the terminal.
    , levels :: Map.Map FilePath Int
    -- ^ In percent, where it is not 100.
    , known :: Map.Map FilePath Known
    , loading :: Loading
    , notice :: Maybe Notice
    , repeating :: Bool
    , seen :: Seen name prepared
    -- ^ This holds the only track that the player keeps. One that can become the current one
    -- again, because a later 'Play' may still fail, is kept by the 'Akous.Akous', and comes
    -- back with 'Looked'.
    , played :: Map.Map name Played
    -- ^ The paths and titles of all whose 'Play' was accepted.
    } deriving (Eq, Show)

data Pane = Tracks | Details deriving (Eq, Show, Enum, Bounded)

-- | The details, in their order.
data Field = Title | Level | Length | File | Instruments | About
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | One track is loaded at a time.
data Loading
    = Idle
    | Wanted
    -- ^ One is being loaded, to be played.
    | Unwanted (Maybe FilePath)
    -- ^ One is being loaded and will not be played. Another may wait for it to end.
    deriving (Eq, Show)

data Notice
    = NowLoading String
    -- ^ With the title.
    | Problem String
    deriving (Eq, Show)

-- | What is known of a track since it was last loaded.
data Known = Known
    { knownTitle :: String
    , knownSeconds :: Double
    , knownInstruments :: [String]
    , knownAbout :: Maybe String
    } deriving (Eq, Show)

-- | A track that can be played, with the title that it was loaded with.
data Loaded name prepared = Loaded
    { loadedName :: name
    , loadedTrack :: prepared
    , loadedPath :: FilePath
    , loadedTitle :: String
    } deriving (Eq, Show)

data Played = Played FilePath String deriving (Eq, Show)

-- | What 'Akous.status' gives.
data Seen name prepared = Seen
    { seenTrack :: Maybe (name, prepared)
    , seenMusic :: MusicState
    , seenPosition :: Double
    , seenLength :: Double
    , seenLevel :: Double
    , seenProblems :: [String]
    } deriving (Eq, Show)

-- | The player at its start, given a folder and what 'TrackList.listTracks' found in it.
begin :: FilePath -> ([Entry], [LoadError]) -> Player name prepared
begin place (found, problems) = Player
    { folder = place, entries = found, opened = Set.empty, row = 0, pane = Tracks, inspected = Nothing, field = Title, movedTo = 0, size = (80, 24)
    , levels = Map.empty, known = Map.empty, loading = Idle, notice = first, repeating = False
    , seen = Seen Nothing Stopped 0 0 1 [], played = Map.empty }
  where
    first = case problems of
        [] | null found -> Just (Problem ("No tracks found in " ++ place))
           | otherwise -> Nothing
        [problem] -> Just (Problem (displayException problem))
        problem : more -> Just (Problem (displayException problem ++ " (and " ++ show (length more) ++ " more)"))

data Event name prepared
    = Pressed Key
    | Resized (Int, Int)
    -- ^ The terminal has this many columns and rows, now or from the start.
    | Ready FilePath Known (name, prepared)
    -- ^ The track that was being loaded can be played.
    | Failed FilePath String
    -- ^ It cannot, for this reason.
    | Looked Look (Seen name prepared)
    | Answered (Request name prepared) Accepted
    deriving (Eq, Show)

data Key
    = Down | Up | Open | Back | Browse | Enter | Space | StopKey | Rewind | Forward | Restart | Repeat | Quieter | Louder | Leave
    deriving (Eq, Show, Enum, Bounded)

-- | Why the player looks at the status: because it is time, which it is ten or so times a
-- second, or because a request was accepted.
data Look = Regular | AfterRequest deriving (Eq, Show)

data Action name prepared
    = Load FilePath
    -- ^ In the background. 'Ready' or 'Failed' follows some time later.
    | Ask (Request name prepared)
    -- ^ 'Answered' follows before anything else.
    | LookAgain
    -- ^ 'Looked' 'AfterRequest' follows before anything else.
    | Quit
    deriving (Eq, Show)

data Request name prepared
    = Play Reason (Loaded name prepared)
    | Pause
    | Resume
    | Stop
    | Seek Double
    | SetLevel Int
    -- ^ In percent.
    deriving (Eq, Show)

data Reason = Chosen | Repeated deriving (Eq, Show)

-- | What the player is after something has happened, and what is to be done, in this order.
step :: Ord name => Player name prepared -> Event name prepared -> (Player name prepared, [Action name prepared])
step player event = case event of
    Pressed key -> press key player
    Resized now -> (player {size = now}, [])
    Ready path facts (name, track) -> case loading player of
        Wanted -> (learnt {loading = Idle, notice = withoutLoading (notice player)}, [Ask (Play Chosen (Loaded name track path (knownTitle facts)))])
        _ -> loadNext learnt
      where learnt = player {known = Map.insert path facts (known player)}
    Failed _ problem -> case loading player of
        Wanted -> (player {loading = Idle, notice = Just (Problem problem)}, [])
        _ -> loadNext player
    Looked look now -> (noted, relevel noted ++
        [ Ask (Play Repeated track)
        | look == Regular, repeating player, seenMusic now == Finished, seenLength now > 0, Just track <- [current noted] ])
      where noted = player {seen = now}
    Answered request Accepted -> (,) (case request of
        Play _ track -> player {played = Map.insert (loadedName track) (Played (loadedPath track) (loadedTitle track)) (played player)}
        _ -> player) [LookAgain]
    Answered request Refused -> case request of
        -- Both are asked for again after another look.
        SetLevel _ -> (player, [])
        Play Repeated _ -> (player, [])
        Play Chosen (Loaded _ _ _ title) -> refused ("Playing " ++ title)
        Pause -> refused "Pausing"
        Resume -> refused "Going on"
        Stop -> refused "Stopping"
        Seek _ -> refused "Moving"
  where
    refused what = (player {notice = Just (Problem (what ++ " was refused, because too many requests are waiting"))}, [])
    withoutLoading shown = case shown of
        Just (NowLoading _) -> Nothing
        _ -> shown

-- | The track that the status names.
current :: Ord name => Player name prepared -> Maybe (Loaded name prepared)
current player = do
    (name, track) <- seenTrack (seen player)
    Played path title <- Map.lookup name (played player)
    pure (Loaded name track path title)

levelOf :: FilePath -> Player name prepared -> Int
levelOf path = Map.findWithDefault 100 path . levels

-- | Ask for the level of the current track, if another was asked for last.
relevel :: Ord name => Player name prepared -> [Action name prepared]
relevel player =
    [ Ask (SetLevel level) | Just track <- [current player], let level = levelOf (loadedPath track) player
                           , fromIntegral level / 100 /= seenLevel (seen player) ]

press :: Ord name => Key -> Player name prepared -> (Player name prepared, [Action name prepared])
press key player = case key of
    Down -> (move 1, [])
    Up -> (move (-1), [])
    Open -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow _ _ path)) -> (player {opened = Set.insert path (opened player)}, [])
        (Tracks, Just (TrackRow _ track)) -> (inspect track player, [])
        _ -> (player, [])
    Back -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow _ _ path)) -> (player {opened = Set.delete path (opened player)}, [])
        _ -> (player {pane = Tracks}, [])
    Browse -> (player {pane = Tracks}, [])
    Enter -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow open _ path)) -> (player {opened = (if open then Set.delete else Set.insert) path (opened player)}, [])
        (Tracks, Just (TrackRow _ track)) -> load track (inspect track player)
        (Details, _) | Just track <- inspected player -> load track player
        _ -> (player, [])
    Space -> transport $ \calm -> case (current calm, seenMusic (seen calm)) of
        (Just _, Playing) -> (calm, [Ask Pause])
        (Just _, state) | state /= Finished -> (calm, [Ask Resume])
        _ -> playAgain calm
    StopKey -> transport $ \calm -> (calm, [Ask Stop | isJust (current calm)])
    Restart -> transport playAgain
    Rewind -> (player, seekBy (-10))
    Forward -> (player, seekBy 10)
    Repeat -> (player {repeating = not (repeating player)}, [])
    Quieter -> change (-5)
    Louder -> change 5
    Leave -> (player, [Quit])
  where
    chosen = listToMaybe (drop (row player) (rows player))
    move by = case pane player of
        Tracks -> player {row = within (length (rows player)) (row player + by)}
        Details
            -- Within a detail that is taller than the pane, and then on to the next one.
            | inside == within (hidden (highlighted player) + 1) inside -> player {movedTo = inside}
            | next == highlighted player -> player
            | otherwise -> player {field = next, movedTo = if by < 0 then hidden next else 0}
      where
        inside = readFrom room player + by
        next = fields !! within (length fields) (length (takeWhile (/= highlighted player) fields) + by)
    fields = map fst (details player)
    room = detailRoom player
    hidden = hiddenLines room player
    within count = max 0 . min (count - 1)
    inspect track on = on {inspected = Just track, field = Title, movedTo = 0, pane = Details}

    -- For the keys that give up a track that would be played, and then act on the current one.
    transport act
        | wanted (loading player) && null (current player) = (calm, [])
        | otherwise = act calm
      where
        calm = player {notice = Nothing, loading = if loading player == Idle then Idle else Unwanted Nothing}
    wanted state = state `notElem` [Idle, Unwanted Nothing]
    playAgain calm = case current calm of
        Just track -> (calm, [Ask (Play Chosen track)])
        Nothing -> case (pane calm, inspected calm, chosen) of
            (Details, Just track, _) -> load track calm
            (Tracks, _, Just (TrackRow _ track)) -> load track (inspect track calm)
            _ -> (calm, [])
    seekBy seconds = [Ask (Seek (seenPosition (seen player) + seconds)) | isJust (current player)]

    change by = case inspected player of
        Just track | pane player == Details, highlighted player == Level ->
            let path = listedPath track
                changed = player {levels = Map.insert path (max 0 (min 100 (levelOf path player + by))) (levels player)}
            in (changed, if (loadedPath <$> current player) == Just path then relevel changed else [])
        _ -> (player, [])

-- | Load a track to play it, as soon as nothing else is being loaded.
load :: Listed -> Player name prepared -> (Player name prepared, [Action name prepared])
load track player = case loading player of
    Idle -> (shown {loading = Wanted}, [Load (listedPath track)])
    _ -> (shown {loading = Unwanted (Just (listedPath track))}, [])
  where
    shown = player {notice = Just (NowLoading (titleOf player track))}

-- | After one that is not wanted.
loadNext :: Player name prepared -> (Player name prepared, [Action name prepared])
loadNext player = case loading player of
    Unwanted (Just path) -> (player {loading = Wanted}, [Load path])
    _ -> (player {loading = Idle}, [])

data Row
    = HeadingRow Bool String FilePath
    -- ^ Whether it is open, its name and its path.
    | TrackRow Bool Listed
    -- ^ Whether it is below a heading.
    deriving (Eq, Show)

-- | The list of tracks as it is open now.
rows :: Player name prepared -> [Row]
rows player = concatMap shown (entries player)
  where
    shown (Track track) = [TrackRow False (titled track)]
    shown (Heading name path tracks)
        | path `Set.member` opened player = HeadingRow True name path : map (TrackRow True . titled) tracks
        | otherwise = [HeadingRow False name path]
    titled track = track {listedName = titleOf player track}

-- | The title since the track was last loaded, or else that in the list.
titleOf :: Player name prepared -> Listed -> String
titleOf player track = maybe (listedName track) knownTitle (Map.lookup (listedPath track) (known player))

-- | What is known of the track that is looked at.
details :: Player name prepared -> [(Field, String)]
details player = case inspected player of
    Nothing -> []
    Just track ->
        [ (Title, titleOf player track), (Level, show (levelOf path player) ++ "%") ]
        ++ [(Length, timeLabel (wholeSeconds (knownSeconds facts))) | Just facts <- [found]]
        ++ [(File, fromMaybe path (stripPrefix (addTrailingPathSeparator (folder player)) path))]
        ++ [(Instruments, intercalate ", " (knownInstruments facts)) | Just facts <- [found]]
        ++ [(About, text) | Just text <- [maybe (listedAbout track) knownAbout found]]
      where
        path = listedPath track
        found = Map.lookup path (known player)

-- | The highlighted detail, or the one before it if that is not known now.
highlighted :: Player name prepared -> Field
highlighted player = foldl' (\_ next -> next) Title (takeWhile (<= field player) (map fst (details player)))

-- | The width of a detail and how many of its lines can be seen, as the player knows them.
detailRoom :: Ord name => Player name prepared -> (Int, Int)
detailRoom player = detailPane (size player) (length (statusLines player))

-- | How many lines of a detail there is no room for.
hiddenLines :: (Int, Int) -> Player name prepared -> Field -> Int
hiddenLines (width, room) player name =
    max 0 (maybe 0 (length . detailLines width name) (lookup name (details player)) - room)

-- | The first line of the highlighted detail that is shown, given its width and the lines that
-- can be seen.
readFrom :: (Int, Int) -> Player name prepared -> Int
readFrom room player = min (movedTo player) (hiddenLines room player (highlighted player))

-- | A detail with its name, as lines of a width.
detailLines :: Int -> Field -> String -> [String]
detailLines width name value = wrap width (show name ++ "  " ++ intercalate "\n" (map clean (lines value)))

-- | The status line and then the problems, at the width of the terminal. A notice and a problem
-- have as many lines as they need. The state has one, with a title that can be cut off.
statusLines :: Ord name => Player name prepared -> [String]
statusLines player = status ++ concatMap wrapped (seenProblems (seen player))
  where
    status = if isJust (notice player) then wrapped (statusLine player) else [cut width (clean (statusLine player))]
    wrapped = wrap width . clean
    width = fst (size player)

statusLine :: Ord name => Player name prepared -> String
statusLine player = start ++ "  ·  Repeat " ++ (if repeating player then "on" else "off")
  where
    start = case notice player of
        Just (NowLoading title) -> "Loading " ++ title ++ "…"
        Just (Problem problem) -> problem
        Nothing -> show (seenMusic (seen player)) ++ maybe "" ((" · " ++) . loadedTitle) (current player)

-- | The time that has passed, the share of the whole and the time that is left. There are
-- none without a current track.
timeline :: Player name prepared -> Maybe (String, Double, String)
timeline player = case seenTrack now of
    Nothing -> Nothing
    Just _ -> Just
        ( timeLabel (wholeSeconds (seenPosition now))
        , if seenLength now > 0 then max 0 (min 1 (seenPosition now / seenLength now)) else 0
        , '−' : timeLabel (max 0 (negate (wholeSeconds (seenPosition now - seenLength now)))) )
  where now = seen player

-- | The seconds that are over. Times are whole frames, and their 'Double's may be a little
-- less than the number that they stand for.
wholeSeconds :: Double -> Integer
wholeSeconds seconds = floor (seconds + 1e-6)

timeLabel :: Integer -> String
timeLabel seconds = show minutes ++ ":" ++ (if rest < 10 then "0" else "") ++ show rest
  where (minutes, rest) = seconds `divMod` 60
