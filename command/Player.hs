{-# LANGUAGE StrictData #-}
-- | What the player does, apart from the terminal and from the sound. 'step' takes one thing
-- that has happened and decides everything that follows from it.
--
-- The data is strict, because what is not worked out yet can hold the recordings of a track
-- that is not needed any more.
module Player
    ( Player (..)
    , Pane (..)
    , Panel (..)
    , Field (..)
    , Reading (..)
    , Loading (..)
    , Notice (..)
    , telling
    , Known (..)
    , Loaded (..)
    , Played (..)
    , Version (..)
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
    , shownEffects
    , effectRow
    , Light (..)
    , lit
    , View (..)
    , trackView
    , effectView
    , highlighted
    , detailLines
    , readFrom
    , statusLine
    , statusLines
    , timeline
    , timeLabel
    ) where

import Akous (Accepted (..), LoadError, MusicState (..))
import Control.Exception (displayException)
import Data.Foldable (asum)
import Data.List (find, findIndex, intercalate, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Word (Word64)
import Layout (clean, cut, detailPane, effectPane, wrap)
import System.FilePath (addTrailingPathSeparator)
import TrackList (Entry (..), Listed (..), byName)

-- | The player, given what a track is once it can be played, and a name that tells one such
-- track from another without holding its recordings, and what an effect is once it can be
-- played. In the lists, tracks and effects go by their paths.
data Player name effect prepared = Player
    { folder :: FilePath
    , entries :: [Entry]
    , opened :: Set.Set FilePath
    -- ^ The headings that show their tracks.
    , row :: Int
    -- ^ The highlighted one of 'rows'.
    , pane :: Pane
    -- ^ The one in use while the effects panel is closed, and again after it. It is 'Details'
    -- only if they are those of a track.
    , inspected :: Maybe Listed
    , reading :: Reading
    , size :: (Int, Int)
    -- ^ The columns and rows of the terminal.
    , levels :: Map.Map FilePath Int
    -- ^ In percent, where it is not 100.
    , known :: Map.Map FilePath Known
    , loading :: Loading
    , notice :: Maybe Notice
    -- ^ What came last of a key or of the music, see 'telling'.
    , unreadable :: Maybe String
    -- ^ What could not be read when the folder was last looked through.
    , repeating :: Bool
    , mayRepeat :: Bool
    -- ^ A regular look had to ask for a level first. If the look after that shows a finished
    -- track, it may be played again.
    , seen :: Seen name prepared
    -- ^ This holds the only track that the player keeps. One that can become the current one
    -- again, because a later 'Play' may still fail, is kept by the 'Akous.Akous', and comes
    -- back with 'Looked'.
    , played :: Map.Map name Played
    -- ^ The paths and titles of all whose 'Play' was accepted.
    , panel :: Maybe Panel
    -- ^ The part of the effects panel that is in use, while it is open.
    , searches :: Int
    -- ^ How often effects have been looked for. Only what the last search gives counts.
    , effects :: Maybe [Listed]
    -- ^ What the last search found. What there is to see of it is 'shownEffects'. There are none
    -- before the first has ended.
    , versions :: Map.Map FilePath (Version effect)
    -- ^ How each of them was when it was last loaded. One that has not been is not here.
    , effectChosen :: Maybe FilePath
    -- ^ The highlighted one, if there are any. Its row can change, see 'effectRow'.
    , effectReading :: Reading
    , effectLevels :: Map.Map FilePath Int
    -- ^ In percent, where it is not 100.
    , lights :: Map.Map FilePath (Maybe Word64)
    -- ^ The effects whose light is on, and since when. That is the time of the look that
    -- follows the trigger, and not known before it.
    } deriving (Eq, Show)

data Pane = Tracks | Details deriving (Eq, Show, Enum, Bounded)

data Panel = InList | InDetails deriving (Eq, Show, Enum, Bounded)

-- | The details of tracks and of effects, in their order.
data Field = Title | Level | Limit | Length | File | Instruments | About | Error
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | A place in the details.
data Reading = Reading
    { field :: Field
    -- ^ The highlighted detail. It may not be known now, see 'highlighted'.
    , movedTo :: Int
    -- ^ The first line of it that is shown, if it is taller than its pane, see 'readFrom'.
    } deriving (Eq, Show)

atStart :: Reading
atStart = Reading Title 0

-- | One track is loaded at a time.
data Loading
    = Idle
    | Wanted String
    -- ^ The track with this title is being loaded and will be played.
    | Unwanted (Maybe Listed)
    -- ^ One is being loaded and will not be played. Another may wait for it to end.
    deriving (Eq, Show)

data Notice
    = Problem String
    -- ^ With the music, or with a request.
    | OfEffect FilePath String
    -- ^ Why the effect with this path did not play, see 'whyNot'.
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

-- | What came of loading an effect.
data Version effect
    = Version String (Maybe Int) effect
    -- ^ With its title, and its limit if it has one.
    | Broken String
    -- ^ It cannot be played, for this reason.
    deriving (Eq, Show)

-- | What 'Akous.status' gives, and when.
data Seen name prepared = Seen
    { seenTrack :: Maybe (name, prepared)
    , seenMusic :: MusicState
    , seenPosition :: Double
    , seenLength :: Double
    , seenLevel :: Double
    , seenProblems :: [String]
    , seenSkipped :: Word64
    -- ^ How many effects were skipped so far.
    , seenTime :: Word64
    -- ^ In nanoseconds, by a clock that never goes back.
    } deriving (Eq, Show)

-- | The player at its start, given a folder and what 'TrackList.listTracks' found in it.
begin :: FilePath -> ([Entry], [LoadError]) -> Player name effect prepared
begin folder' (found, problems) = Player
    { folder = folder', entries = found, opened = Set.empty, row = 0, pane = Tracks, inspected = Nothing, reading = atStart, size = (80, 24)
    , levels = Map.empty, known = Map.empty, loading = Idle, notice = first, unreadable = problemsOf problems, repeating = False, mayRepeat = False
    , seen = Seen Nothing Stopped 0 0 1 [] 0 0, played = Map.empty
    , panel = Nothing, searches = 0, effects = Nothing, versions = Map.empty, effectChosen = Nothing, effectReading = atStart
    , effectLevels = Map.empty, lights = Map.empty }
  where
    first | null problems, null found = Just (Problem ("No tracks found in " ++ folder'))
          | otherwise = Nothing

-- | The first problem that was met in a folder, and how many more there are.
problemsOf :: [LoadError] -> Maybe String
problemsOf problems = case problems of
    [] -> Nothing
    [problem] -> Just (displayException problem)
    problem : more -> Just (displayException problem ++ " (and " ++ show (length more) ++ " more)")

data Event name effect prepared
    = Pressed Key
    | Resized (Int, Int)
    -- ^ The terminal has this many columns and rows, now or from the start.
    | Ready FilePath Known (name, prepared)
    -- ^ The track that was being loaded can be played.
    | Failed FilePath String
    -- ^ It cannot, for this reason.
    | Found Int ([Listed], [LoadError])
    -- ^ What the search with this number found, as 'TrackList.listEffects' gives it.
    | Tried Int FilePath (Version effect)
    -- ^ The same search has loaded one of them.
    | Looked Look (Seen name prepared)
    | Answered (Request name effect prepared) Accepted
    deriving (Eq, Show)

data Key
    = Down | Up | Open | Back | Browse | Enter | Space | StopKey | Rewind | Forward | Restart | Repeat | Quieter | Louder | Leave
    | EffectsKey
    | One | Two | Three | Four | Five | Six | Seven | Eight | Nine
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | Why the player looks at the status: because it is time, which it is ten or so times a
-- second, or because a request was accepted.
data Look = Regular | AfterRequest deriving (Eq, Show)

data Action name effect prepared
    = Load FilePath
    -- ^ In the background. 'Ready' or 'Failed' follows some time later.
    | Search Int
    -- ^ Look for effects and load them all, in the background too. 'Found' follows, and then
    -- 'Tried' for each of them. An earlier search need not go on.
    | Ask (Request name effect prepared)
    -- ^ 'Answered' follows before anything else.
    | LookAgain
    -- ^ 'Looked' 'AfterRequest' follows before anything else.
    | Quit
    deriving (Eq, Show)

data Request name effect prepared
    = Play Reason (Loaded name prepared)
    | Pause
    | Resume
    | Stop
    | Seek Double
    | SetLevel Int
    -- ^ In percent.
    | Sound FilePath String Int effect
    -- ^ Play an effect, given its path, its title and its level in percent.
    deriving (Eq, Show)

data Reason = Chosen | Repeated deriving (Eq, Show)

-- | What the player is after something has happened, and what is to be done.
--
-- That is one thing at most, so nothing is ever done because of a status that is older than
-- an answer or another look. Whatever is to follow is decided when that has come.
step :: Ord name => Player name effect prepared -> Event name effect prepared -> (Player name effect prepared, Maybe (Action name effect prepared))
step player event = case event of
    Pressed key -> press key player
    Resized now -> (player {size = now}, Nothing)
    Ready path facts (name, track) -> case loading player of
        Wanted _ -> (learnt {loading = Idle}, Just (Ask (Play Chosen (Loaded name track path (knownTitle facts)))))
        _ -> loadNext learnt
      where learnt = player {known = Map.insert path facts (known player)}
    Failed _ problem -> case loading player of
        Wanted _ -> (player {loading = Idle, notice = Just (Problem problem)}, Nothing)
        _ -> loadNext player
    Found number (found, problems)
        | number == searches player -> (stillTrue (listed found player) {unreadable = problemsOf problems}, Nothing)
        | otherwise -> (player, Nothing)
    Tried number path version
        | number == searches player -> (stillTrue player {versions = Map.insert path version (versions player)}, Nothing)
        | otherwise -> (player, Nothing)
    Looked look now
        -- The level comes first, and the look after it is the one that a repeat is decided by.
        | Just level <- relevel noted -> (noted {mayRepeat = due}, Just level)
        | due, repeating player, seenMusic now == Finished, seenLength now > 0, Just track <- current noted ->
            (noted {mayRepeat = False}, Just (Ask (Play Repeated track)))
        | otherwise -> (noted {mayRepeat = False}, Nothing)
      where
        noted = player
            { seen = now
            , notice = if seenSkipped now > seenSkipped (seen player) then Just (Problem skipped) else notice player
            , lights = Map.filter (maybe False (\since -> seenTime now < since + lightTime)) (Just . fromMaybe (seenTime now) <$> lights player) }
        due = look == Regular || mayRepeat player
    Answered request Accepted -> (case request of
        Play _ track -> player {played = Map.insert (loadedName track) (Played (loadedPath track) (loadedTitle track)) (played player)}
        Sound path _ _ _ -> player {lights = Map.insert path Nothing (lights player)}
        _ -> player, Just LookAgain)
    -- There is no room now, so none for a repeat either.
    Answered request Refused -> (player {mayRepeat = False, notice = maybe (notice player) (Just . Problem . refused) (case request of
        -- Both are asked for again after another look.
        SetLevel _ -> Nothing
        Play Repeated _ -> Nothing
        Play Chosen (Loaded _ _ _ title) -> Just ("Playing " ++ title)
        Pause -> Just "Pausing"
        Resume -> Just "Going on"
        Stop -> Just "Stopping"
        Seek _ -> Just "Moving"
        Sound _ title _ _ -> Just ("Playing " ++ title))}, Nothing)
  where
    skipped = "An effect was skipped, because too many sound at once"
    refused what = what ++ " was refused, because too many requests are waiting"

-- | How long the light of an effect is on, in nanoseconds.
lightTime :: Word64
lightTime = 180000000

-- | The effects are these from now on. Those that were there before stay as they were loaded last,
-- until they are loaded again.
listed :: [Listed] -> Player name effect prepared -> Player name effect prepared
listed found player
    | isJust (chosenEffect now) = now
    -- It is gone, and so are its details. The one in its row is highlighted now, or the last.
    | otherwise = now {effectChosen = pathInRow (within (length found) (effectRow player)) now, effectReading = atStart, panel = InList <$ panel player}
  where
    now = player {effects = Just found, versions = Map.restrictKeys (versions player) (Set.fromList (map listedPath found))}

-- | What there is to say in place of the state. What a key or the music gave comes first, then the
-- track that is being loaded, and then the folder, which a search tells by itself at any time: it
-- waits until there is nothing else.
telling :: Player name effect prepared -> Maybe String
telling player = asum [text <$> notice player, (\title -> "Loading " ++ title ++ "…") <$> awaited (loading player), unreadable player]
  where
    text said = case said of
        Problem problem -> problem
        OfEffect _ problem -> problem

-- | The title of the track that is to be played once it is loaded.
awaited :: Loading -> Maybe String
awaited state = case state of
    Wanted title -> Just title
    Unwanted next -> listedName <$> next
    Idle -> Nothing

-- | After a key that is about playing: without the message that there is now, but if a track is
-- being loaded, that is still told. What could not be read goes only if it was the message, so it
-- is never lost before it was told.
heard :: Player name effect prepared -> Player name effect prepared
heard player
    | isNothing (notice player), isNothing (awaited (loading player)) = player {unreadable = Nothing}
    | otherwise = player {notice = Nothing}

-- | Without a notice about an effect that is not true any more, or with what is true of it now.
stillTrue :: Player name effect prepared -> Player name effect prepared
stillTrue player = case notice player of
    Just (OfEffect path _) -> player {notice = find ((== path) . listedPath) (fromMaybe [] (shownEffects player)) >>= whyNot player}
    _ -> player

-- | Why an effect cannot be played now, if it cannot.
whyNot :: Player name effect prepared -> Listed -> Maybe Notice
whyNot player (Listed title path _) = OfEffect path <$> case Map.lookup path (versions player) of
    Nothing -> Just (title ++ " was not ready yet")
    Just (Broken problem) -> Just problem
    Just (Version {}) -> Nothing

-- | The track that the status names.
current :: Ord name => Player name effect prepared -> Maybe (Loaded name prepared)
current player = do
    (name, track) <- seenTrack (seen player)
    Played path title <- Map.lookup name (played player)
    pure (Loaded name track path title)

levelOf :: FilePath -> Player name effect prepared -> Int
levelOf path = Map.findWithDefault 100 path . levels

-- | Ask for the level of the current track, if another was asked for last.
relevel :: Ord name => Player name effect prepared -> Maybe (Action name effect prepared)
relevel player = do
    track <- current player
    let level = levelOf (loadedPath track) player
    if fromIntegral level / 100 == seenLevel (seen player) then Nothing else Just (Ask (SetLevel level))

press :: Ord name => Key -> Player name effect prepared -> (Player name effect prepared, Maybe (Action name effect prepared))
press key player = case panel player of
    Just part | Just done <- pressInPanel part key player -> done
    _ -> pressOutside key player

-- | What a key does in the effects panel, or nothing if it does there what it does elsewhere.
pressInPanel :: Ord name => Panel -> Key -> Player name effect prepared -> Maybe (Player name effect prepared, Maybe (Action name effect prepared))
pressInPanel part key player = case key of
    Down -> only (move 1)
    Up -> only (move (-1))
    Open | part == InList, isJust (chosenEffect player) -> only player {panel = Just InDetails, effectReading = atStart}
         | otherwise -> only player
    Back -> only back
    Browse -> only back
    EffectsKey -> only closed
    Enter -> Just (playEffect (chosenEffect player))
    Quieter -> only (change (-5))
    Louder -> only (change 5)
    _ | key >= One -> Just (playEffect (inRow (fromEnum key - fromEnum One) player))
      | otherwise -> Nothing
  where
    only next = Just (next, Nothing)
    closed = player {panel = Nothing}
    back = if part == InDetails then player {panel = Just InList} else closed
    move by
        | part == InDetails = player {effectReading = moved by (effectView player)}
        | next == effectRow player = player
        | otherwise = player {effectChosen = pathInRow next player, effectReading = atStart}
      where next = within (maybe 0 length (effects player)) (effectRow player + by)
    change by = case chosenEffect player of
        Just effect | part == InDetails, highlighted (effectView player) == Level ->
            player {effectLevels = Map.insert (listedPath effect) (changed by (effectLevelOf (listedPath effect) player)) (effectLevels player)}
        _ -> player
    playEffect chosen = case chosen of
        Nothing -> (player, Nothing)
        Just effect@(Listed title path _) -> case Map.lookup path (versions player) of
            Just (Version _ _ sound) -> (heard player, Just (Ask (Sound path title (effectLevelOf path player) sound)))
            _ -> (player {notice = whyNot player effect}, Nothing)

pressOutside :: Ord name => Key -> Player name effect prepared -> (Player name effect prepared, Maybe (Action name effect prepared))
pressOutside key player = case key of
    Down -> (move 1, Nothing)
    Up -> (move (-1), Nothing)
    Open -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow _ _ path)) -> (player {opened = Set.insert path (opened player)}, Nothing)
        (Tracks, Just (TrackRow _ track)) -> (inspect track player, Nothing)
        _ -> (player, Nothing)
    Back -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow _ _ path)) -> (player {opened = Set.delete path (opened player)}, Nothing)
        _ -> (player {pane = Tracks}, Nothing)
    Browse -> (player {pane = Tracks}, Nothing)
    Enter -> case (pane player, chosen) of
        (Tracks, Just (HeadingRow open _ path)) -> (player {opened = (if open then Set.delete else Set.insert) path (opened player)}, Nothing)
        (Tracks, Just (TrackRow _ track)) -> load track (inspect track (heard player))
        (Details, _) | Just track <- inspected player -> load track (heard player)
        _ -> (player, Nothing)
    Space -> transport $ \calm -> case (current calm, seenMusic (seen calm)) of
        (Just _, Playing) -> (calm, Just (Ask Pause))
        (Just _, state) | state /= Finished -> (calm, Just (Ask Resume))
        _ -> playAgain calm
    StopKey -> transport $ \calm -> (calm, Ask Stop <$ current calm)
    Restart -> transport playAgain
    Rewind -> (player, seekBy (-10))
    Forward -> (player, seekBy 10)
    Repeat -> (player {repeating = not (repeating player)}, Nothing)
    Quieter -> change (-5)
    Louder -> change 5
    Leave -> (player, Just Quit)
    EffectsKey -> let number = searches player + 1 in (player {panel = Just InList, searches = number}, Just (Search number))
    _ -> (player, Nothing)
  where
    chosen = listToMaybe (drop (row player) (rows player))
    move by = case pane player of
        Tracks -> player {row = within (length (rows player)) (row player + by)}
        Details -> player {reading = moved by (trackView player)}
    -- The panel stays in use if it is open.
    inspect track on = on {inspected = Just track, reading = atStart, pane = if isNothing (panel on) then Details else pane on}

    -- For the keys that give up a track that would be played, and then act on the current one.
    transport act
        | isJust (awaited (loading player)) && null (current player) = (calm, Nothing)
        | otherwise = act calm
      where
        calm = (heard player) {loading = if loading player == Idle then Idle else Unwanted Nothing}
    playAgain calm = case current calm of
        Just track -> (calm, Just (Ask (Play Chosen track)))
        Nothing -> case (pane calm, inspected calm, chosen) of
            (Details, Just track, _) -> load track calm
            (Tracks, _, Just (TrackRow _ track)) -> load track (inspect track calm)
            _ -> (calm, Nothing)
    seekBy seconds = Ask (Seek (seenPosition (seen player) + seconds)) <$ current player

    change by = case inspected player of
        Just track | pane player == Details, highlighted (trackView player) == Level ->
            let path = listedPath track
                next = player {levels = Map.insert path (changed by (levelOf path player)) (levels player)}
            in (next, if (loadedPath <$> current player) == Just path then relevel next else Nothing)
        _ -> (player, Nothing)

-- | A level in percent after a step.
changed :: Int -> Int -> Int
changed by = max 0 . min 100 . (+ by)

-- | The nearest place in a list of a length, or the first if there is none.
within :: Int -> Int -> Int
within count = max 0 . min (count - 1)

-- | Load a track to play it, as soon as nothing else is being loaded.
load :: Listed -> Player name effect prepared -> (Player name effect prepared, Maybe (Action name effect prepared))
load track player = case loading player of
    Idle -> (player {loading = Wanted title}, Just (Load (listedPath track)))
    _ -> (player {loading = Unwanted (Just track {listedName = title})}, Nothing)
  where
    -- At once, or it would hold all that there is now.
    !title = titleOf player track

-- | After one that is not wanted.
loadNext :: Player name effect prepared -> (Player name effect prepared, Maybe (Action name effect prepared))
loadNext player = case loading player of
    Unwanted (Just track) -> (player {loading = Wanted (listedName track)}, Just (Load (listedPath track)))
    _ -> (player {loading = Idle}, Nothing)

data Row
    = HeadingRow Bool String FilePath
    -- ^ Whether it is open, its name and its path.
    | TrackRow Bool Listed
    -- ^ Whether it is below a heading.
    deriving (Eq, Show)

-- | The list of tracks as it is open now.
rows :: Player name effect prepared -> [Row]
rows player = concatMap shown (entries player)
  where
    shown (Track track) = [TrackRow False (titled track)]
    shown (Heading name path tracks)
        | path `Set.member` opened player = HeadingRow True name path : map (TrackRow True . titled) tracks
        | otherwise = [HeadingRow False name path]
    titled track = track {listedName = titleOf player track}

-- | The title since the track was last loaded, or else that in the list.
titleOf :: Player name effect prepared -> Listed -> String
titleOf player track = maybe (listedName track) knownTitle (Map.lookup (listedPath track) (known player))

-- | The effects in the list, in the order of the titles that they have there. That is the title of
-- the version that plays, which can be older or newer than what the last search found, or if none
-- plays that of the search.
shownEffects :: Player name effect prepared -> Maybe [Listed]
shownEffects player = byName . map titled <$> effects player
  where
    titled effect = case Map.lookup (listedPath effect) (versions player) of
        Just (Version title _ _) -> effect {listedName = title}
        _ -> effect

-- | The highlighted one.
chosenEffect :: Player name effect prepared -> Maybe Listed
chosenEffect player = find ((== effectChosen player) . Just . listedPath) (fromMaybe [] (shownEffects player))

-- | Its row, or the first if there is none.
effectRow :: Player name effect prepared -> Int
effectRow player = fromMaybe 0 (findIndex ((== effectChosen player) . Just . listedPath) (fromMaybe [] (shownEffects player)))

-- | The effect in a row, counted from zero.
inRow :: Int -> Player name effect prepared -> Maybe Listed
inRow index = listToMaybe . drop index . fromMaybe [] . shownEffects

-- | Its path, worked out at once, or it would hold the versions that there are now.
pathInRow :: Int -> Player name effect prepared -> Maybe FilePath
pathInRow index player = case inRow index player of
    Just (Listed _ !path _) -> Just path
    Nothing -> Nothing

effectLevelOf :: FilePath -> Player name effect prepared -> Int
effectLevelOf path = Map.findWithDefault 100 path . effectLevels

-- | What is to be seen of an effect in the list.
data Light = On | Usable | NotReady | Faulty deriving (Eq, Show, Enum, Bounded)

lit :: FilePath -> Player name effect prepared -> Light
lit path player
    | path `Map.member` lights player = On
    | otherwise = case Map.lookup path (versions player) of
        Just (Version {}) -> Usable
        Just (Broken _) -> Faulty
        Nothing -> NotReady

-- | Details with the place in them.
data View = View
    { room :: (Int, Int)
    -- ^ The width of a detail, and how many of its lines can be seen, as the player knows them.
    , details :: [(Field, String)]
    , place :: Reading
    } deriving (Eq, Show)

-- | What is known of the track that is looked at.
trackView :: Ord name => Player name effect prepared -> View
trackView player = View (detailPane (isJust (panel player)) (size player) (length (statusLines player))) known' (reading player)
  where
    known' = case inspected player of
        Nothing -> []
        Just track ->
            [ (Title, titleOf player track), (Level, show (levelOf path player) ++ "%") ]
            ++ [(Length, timeLabel (wholeSeconds (knownSeconds facts))) | Just facts <- [found]]
            ++ [(File, fileOf player path)]
            ++ [(Instruments, intercalate ", " (knownInstruments facts)) | Just facts <- [found]]
            ++ [(About, text) | Just text <- [maybe (listedAbout track) knownAbout found]]
          where
            path = listedPath track
            found = Map.lookup path (known player)

-- | What is known of the highlighted effect, or only what is wrong with it.
effectView :: Ord name => Player name effect prepared -> View
effectView player = View (effectPane (size player) (length (statusLines player))) known' (effectReading player)
  where
    known' = case chosenEffect player of
        Nothing -> []
        Just (Listed _ path _) -> case Map.lookup path (versions player) of
            Just (Broken problem) -> [(Error, problem)]
            found -> [(Level, show (effectLevelOf path player) ++ "%")] ++ [(Limit, show limit) | Just (Version _ (Just limit) _) <- [found]] ++ [(File, fileOf player path)]

-- | A path from the folder that was opened.
fileOf :: Player name effect prepared -> FilePath -> String
fileOf player path = fromMaybe path (stripPrefix (addTrailingPathSeparator (folder player)) path)

-- | The highlighted detail, or the one before it if that is not known now, or the first.
highlighted :: View -> Field
highlighted view = foldl' (\_ next -> next) (maybe Title fst (listToMaybe (details view))) (takeWhile (<= field (place view)) (map fst (details view)))

-- | How many lines of a detail there is no room for.
hiddenLines :: View -> Field -> Int
hiddenLines view name = max 0 (maybe 0 (length . detailLines width name) (lookup name (details view)) - height)
  where (width, height) = room view

-- | The first line of the highlighted detail that is shown. In one that stands in for the one
-- that was moved to, that is its beginning.
readFrom :: View -> Int
readFrom view
    | highlighted view == field (place view) = min (movedTo (place view)) (hiddenLines view (highlighted view))
    | otherwise = 0

-- | One line or one detail down or up: within a detail that is taller than the pane, and then on
-- to the next one.
moved :: Int -> View -> Reading
moved by view
    | inside == within (hiddenLines view now + 1) inside = Reading now inside
    | otherwise = case drop (within (length fields) (length (takeWhile (/= now) fields) + by)) fields of
        next : _ | next /= now -> Reading next (if by < 0 then hiddenLines view next else 0)
        _ -> place view
  where
    now = highlighted view
    inside = readFrom view + by
    fields = map fst (details view)

-- | A detail with its name, as lines of a width.
detailLines :: Int -> Field -> String -> [String]
detailLines width name value = wrap width (show name ++ "  " ++ intercalate "\n" (map clean (lines value)))

-- | The status line and then the problems, at the width of the terminal. A message and a problem
-- have as many lines as they need. The state has one, with a title that can be cut off.
statusLines :: Ord name => Player name effect prepared -> [String]
statusLines player = status ++ concatMap wrapped (seenProblems (seen player))
  where
    status = if isJust (telling player) then wrapped (statusLine player) else [cut width (clean (statusLine player))]
    wrapped = wrap width . clean
    width = fst (size player)

statusLine :: Ord name => Player name effect prepared -> String
statusLine player = start ++ "  ·  Repeat " ++ (if repeating player then "on" else "off")
  where
    start = fromMaybe (show (seenMusic (seen player)) ++ maybe "" ((" · " ++) . loadedTitle) (current player)) (telling player)

-- | The time that has passed, the share of the whole and the time that is left. There are
-- none without a current track.
timeline :: Player name effect prepared -> Maybe (String, Double, String)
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
