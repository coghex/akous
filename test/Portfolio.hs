-- | The portfolio piece, and the command that writes stand-ins for its recordings.
module Portfolio (spec, withStandIns) where

import Akous
import Control.Concurrent (forkOn, getNumCapabilities, newEmptyMVar, putMVar, setNumCapabilities, takeMVar)
import Control.Exception (IOException, bracket, throw, try)
import Control.Monad (filterM, forM, forM_, when)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Text
import Data.List (find, isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Vector.Storable as Vector
import qualified Placing
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Temporary (inTemporaryDirectory)
import Test.Hspec
import Text.Read (readMaybe)
import Tracks (loaded, musicAt)

piece, samples, effectsFolder :: FilePath
piece = "portfolio/first-wall"
effectsFolder = "portfolio/effects"
samples = piece </> "samples"

-- A folder with a copy of the piece, without any recordings that are here.
withPiece :: (FilePath -> IO a) -> IO a
withPiece action = inTemporaryDirectory $ \directory -> do
    createDirectoryIfMissing True (directory </> piece)
    names <- filter (\name -> name /= "samples" && not ("." `isPrefixOf` name)) <$> listDirectory piece
    forM_ names $ \name -> copyFile (piece </> name) (directory </> piece </> name)
    action directory

-- The same, with the stand-ins and what the command printed.
withStandIns :: ((FilePath, String) -> IO a) -> IO a
withStandIns action = withPiece $ \directory -> do
    (code, output, problems) <- standIns directory []
    (code, problems) `shouldBe` (ExitSuccess, "")
    action (directory, output)

standIns :: FilePath -> [String] -> IO (ExitCode, String, String)
standIns directory arguments = readCreateProcessWithExitCode (proc "stand-ins" arguments) {cwd = Just directory} ""

filesIn :: FilePath -> IO [FilePath]
filesIn folder = do
    paths <- map (folder </>) <$> listDirectory folder
    folders <- filterM doesDirectoryExist paths
    (filter (`notElem` folders) paths ++) . concat <$> mapM filesIn folders

-- The piece at a rate that all of its settings allow, which is quick to render.
rate :: Int
rate = 16000

seconds :: Integral a => a -> Double
seconds frames = fromIntegral frames / fromIntegral rate

loadPiece :: FilePath -> IO Track
loadPiece directory = loadTrack (directory </> piece </> "first-wall.toml") >>= loaded

-- A channel with its events.
data Line = Line { place :: Int, seat :: Channel, events :: [Event] }

instrument :: Line -> Instrument
instrument = channelInstrument . seat

linesOf :: Music -> [Line]
linesOf music =
    [ Line n channel [event | event <- musicEvents music, eventChannel event == n]
    | (n, channel) <- zip [1 ..] (musicChannels music) ]

starts :: Line -> [Double]
starts line = [seconds frame | Event frame _ (NoteOn _ _) <- events line]

-- When each note starts and ends.
notes :: Line -> [(Double, Double)]
notes line =
    [ (seconds frame, seconds end)
    | (n, Event frame _ (NoteOn key _)) <- zip [1 ..] (events line)
    , end <- take 1 [later | Event later _ (NoteOff other) <- drop n (events line), other == key] ]

-- The values of a controller that change by small steps upwards, for as long as they do.
climbs :: Int -> Line -> [[(Double, Int)]]
climbs controller line = foldr join [] [(seconds frame, value) | Event frame _ (ControlChange number value) <- events line, number == controller]
  where
    join change (run@((_, next) : _) : rest) | next > snd change && next <= snd change + 4 = (change : run) : rest
    join change runs = [change] : runs

-- An effect of the portfolio: its name, its title, the most milliseconds that it can last,
-- and whether a player hears it often.
data Expected = Expected { named :: String, titled :: String, longest :: Int, common :: Bool }

six :: [Expected]
six =
    [ Expected "strike" "Strike" 3000 True
    , Expected "thud" "Thud" 500 True
    , Expected "tick" "Tick" 100 True
    , Expected "buzz" "Buzz" 500 False
    , Expected "vent" "Vent" 3000 False
    , Expected "signal" "Signal" 3000 False
    ]

fileOf :: Expected -> FilePath
fileOf expected = effectsFolder </> named expected ++ ".toml"

-- What each of many triggers of an effect sounds like alone, for as long as it can last and
-- a tenth of a second more. Each is the left and right of every frame in turn.
eachTime :: Int -> Int -> Int -> Effect -> IO [Vector.Vector Float]
eachTime atRate count ms effect = do
    let every = (ms + 100) * atRate `div` 1000
        silence = Music [] [] [] (MusicBus Nothing Nothing Nothing 1 1)
        triggers = [Trigger (fromIntegral (n * every)) 1 (Placement 1 0) | n <- [0 .. count - 1]]
    rendering <- render (RenderSettings atRate 1 1 1) silence (Effects [effect] triggers 1) [count * every]
        >>= either (fail . show) pure
    skippedEffects rendering `shouldBe` 0
    output <- Vector.fromList <$> audioSamples (renderedAudio rendering)
    pure [Vector.slice (2 * every * n) (2 * every) output | n <- [0 .. count - 1]]

peakOf :: Vector.Vector Float -> Float
peakOf = Vector.foldl' (\peak value -> max peak (abs value)) 0

energy :: Vector.Vector Float -> Float
energy = Vector.sum . Vector.map (^ (2 :: Int))

-- The left side of a part of a sound, from one millisecond to another.
stretch :: Int -> Int -> Int -> Vector.Vector Float -> Vector.Vector Float
stretch atRate from to sound = Vector.generate (frame to - frame from) (\n -> sound Vector.! (2 * (frame from + n)))
  where frame ms = ms * atRate `div` 1000

-- The mean frequency of a sound, where each counts by its energy, squared before the mean.
meanHz :: Int -> Vector.Vector Float -> Float
meanHz atRate wave = fromIntegral atRate / pi * asin (sqrt (energy steps / energy wave) / 2)
  where steps = Vector.zipWith (-) (Vector.drop 1 wave) wave

-- How strong a frequency is, under a window that hides what is further away.
strengthAt :: Int -> Float -> Vector.Vector Float -> Float
strengthAt atRate hz wave = sqrt (against cos ^ (2 :: Int) + against sin ^ (2 :: Int))
  where
    size = fromIntegral (Vector.length wave)
    against turn = Vector.sum (Vector.imap (\n value -> value * (1 - cos (2 * pi * fromIntegral n / size))
        * turn (2 * pi * hz * fromIntegral n / fromIntegral atRate)) wave)

-- The command of the README that plays the effects over the piece, as arguments of akous.
readmeCommand :: IO [String]
readmeCommand = do
    text <- lines . Text.unpack <$> Bytes.readFile "README.md"
    let commands = [ concatMap (words . filter (/= '\\')) (continued ++ take 1 rest)
                   | (n, line) <- zip [0 ..] text, "cabal run exe:akous -- render" `isPrefixOf` line
                   , let (continued, rest) = span ("\\" `isSuffixOf`) (drop n text) ]
    case filter (any (effectsFolder `isInfixOf`)) commands of
        [command] -> pure (drop 4 command)
        found -> fail ("The README has " ++ show (length found) ++ " commands with these effects")

standIn :: Builder.Builder
standIn = Builder.string7 "a stand-in"

spec :: Spec
spec = do
    aroundAll withStandIns $ describe "the portfolio piece" $ do
        it "loads with the stand-ins, and uses every file of its folder" $ \(directory, _) -> do
            track <- loadPiece directory
            found <- filesIn (directory </> piece)
            sort (trackFiles track) `shouldBe` sort found
            trackTitle track `shouldBe` Just "First wall"
            trackAbout track `shouldSatisfy` isJust
            (_, frames) <- musicAt rate track
            seconds frames `shouldSatisfy` (\x -> x >= 110 && x <= 130)

        it "has a name for each track of a score of format 1" $ \(directory, _) -> do
            score <- Bytes.readFile (directory </> piece </> "first-wall.mid")
            let chunks bytes | Bytes.null bytes = []
                             | otherwise = (Bytes.take 4 bytes, body) : chunks rest
                  where (body, rest) = Bytes.splitAt (Bytes.foldl' (\n byte -> 256 * n + fromIntegral byte) 0 (Bytes.take 4 (Bytes.drop 4 bytes))) (Bytes.drop 8 bytes)
                tracks = [body | (kind, body) <- chunks score, kind == Text.pack "MTrk"]
            Bytes.unpack (Bytes.take 2 (Bytes.drop 8 score)) `shouldBe` [0, 1]
            length tracks `shouldSatisfy` (> 1)
            forM_ tracks $ \body -> do
                Bytes.unpack (Bytes.take 3 body) `shouldBe` [0, 0xff, 3]
                Bytes.index body 3 `shouldSatisfy` (> 0)

        it "grows from a drone to a wall and falls back to the drone" $ \(directory, _) -> do
            (music, _) <- loadPiece directory >>= musicAt rate
            let parts = linesOf music
                only what test = case filter test parts of
                    [line] -> pure line
                    found -> fail ("There are " ++ show (length found) ++ " channels with " ++ what)
                opens line = or [True | Control _ FilterCutoff from to <- instrumentControls (instrument line), from < to]
                sampled = not . null . instrumentSamples . instrument
            drone <- only "a poly synthesizer whose filter opens" (\line -> opens line && instrumentMode (instrument line) == Poly)
            sequence' <- only "a mono synthesizer" ((== Mono) . instrumentMode . instrument)
            guitar <- only "recordings" sampled
            choir <- only "formants on held notes" (\line -> not (null (instrumentFormants (instrument line)))
                && sustain (amplitudeEnvelope (instrument line)) > 0)
            let named = map place [drone, sequence', guitar, choir]
                drums = filter ((`notElem` named) . place) parts
                firsts = map (minimum . concatMap starts) [[drone], [sequence'], drums, [guitar], [choir]]
            firsts `shouldBe` nub (sort firsts)

            -- The filter opens for half a minute under a note that is held.
            let openings = [ (from, fst (last run)) | Control number FilterCutoff _ _ <- instrumentControls (instrument drone)
                                                    , run@((from, _) : _) <- climbs number drone ]
            [ () | (from, to) <- openings, to - from >= 30, (start, end) <- notes drone, start <= from, end >= to ]
                `shouldSatisfy` (not . null)

            -- A closed hat starts while an open one still sounds.
            [ () | open <- drums, closed <- drums, place open /= place closed
                 , Just choke <- [channelChoke (seat open)], channelChoke (seat closed) == Just choke
                 , ringing <- starts open, cut <- starts closed
                 , cut > ringing, cut < ringing + decayMs (amplitudeEnvelope (instrument open)) / 1000 ]
                `shouldSatisfy` (not . null)

            -- Every chord has lanes, takes that differ, and a loop that its notes reach.
            forM_ (instrumentSamples (instrument guitar)) $ \chord -> do
                length (sampleLanes chord) `shouldSatisfy` (>= 2)
                length (sampleTakes chord) `shouldSatisfy` (>= 2)
                length (nub (map recordingAudio (sampleTakes chord))) `shouldBe` length (sampleTakes chord)
                maybe 0 loopCrossfadeMs (sampleLoop chord) `shouldSatisfy` (> 0)
            let loopEnds = [loopEndMs loop / 1000 | chord <- instrumentSamples (instrument guitar), Just loop <- [sampleLoop chord]]
                played = [key | Event _ _ (NoteOn key _) <- events guitar]
            sort (nub played) `shouldBe` sort (map sampleKey (instrumentSamples (instrument guitar)))
            maximum [end - start | (start, end) <- notes guitar] `shouldSatisfy` (> maximum loopEnds)

            -- The guitars and the choir share a group that does everything a group can.
            channelGroup (seat guitar) `shouldBe` channelGroup (seat choir)
            case channelGroup (seat guitar) of
                Just number -> musicGroups music !! (number - 1) `shouldSatisfy`
                    (\(Group drive compress reverb) -> drive > Just 0 && compress /= Nothing && maybe 0 reverbAmount reverb > 0)
                Nothing -> expectationFailure "The guitars have no group"
            musicBus music `shouldBe` defaultMusicBus

            -- What sounds last is the drone.
            let ends = [(end, place line) | line <- parts, (_, end) <- notes line]
            snd (maximum ends) `shouldBe` place drone
            maximum [end | (end, n) <- ends, n /= place drone] `shouldSatisfy` (< fst (maximum ends))

        it "is heard all the way to its tail, and is not clamped" $ \(directory, _) -> do
            track <- loadPiece directory
            (music, frames) <- musicAt rate track
            (_, end) <- loadScore (directory </> piece </> "first-wall.mid") >>= loaded >>= either (fail . show) pure . scoreEvents rate
            Right rendering <- render (RenderSettings rate 64 1 1) music (Effects [] [] 1) [fromIntegral frames]
            outputClamped rendering `shouldBe` False
            output <- Vector.fromList <$> audioSamples (renderedAudio rendering)
            let loudness from = sqrt (Vector.sum (Vector.map (^ (2 :: Int)) part) / fromIntegral (Vector.length part)) :: Float
                  where part = Vector.slice (2 * rate * from) (2 * rate * 5) output
            minimum (map loudness [0 .. fromIntegral end `div` rate - 5]) `shouldSatisfy` (> 0.01)

        it "has its recordings in the README, with their loops" $ \(directory, _) -> do
            readme <- lines . Text.unpack <$> Bytes.readFile "README.md"
            (music, _) <- loadPiece directory >>= musicAt rate
            names <- listDirectory (directory </> samples)
            let kinds = nub [reverse (dropWhile (/= '-') (reverse name)) | name <- names]
                loops = nub [loop | line <- linesOf music, sample <- instrumentSamples (instrument line), Just loop <- [sampleLoop sample]]
            forM_ kinds $ \name -> do
                row <- maybe (fail ("no row for " ++ name)) pure (find (("| `" ++ name ++ "1.wav`") `isPrefixOf`) readme)
                row `shouldContain` (name ++ show (length [() | other <- names, name `isPrefixOf` other]) ++ ".wav`")
                forM_ loops $ \(Loop start end crossfade) -> do
                    let ms time = show (round time :: Int)
                    row `shouldContain` ("| " ++ ms end ++ " ms | " ++ ms start ++ " to " ++ ms end ++ " ms, crossfade " ++ ms crossfade ++ " ms |")

    describe "the portfolio's effects" $ do
        it "are six, with titles, comments and limits, and without recordings" $ do
            effects <- mapM (\expected -> loadEffect (fileOf expected) >>= loaded) six
            map effectTitle effects `shouldBe` map (Just . titled) six
            found <- filter (not . ("/." `isInfixOf`)) <$> filesIn effectsFolder
            sort (nub (concatMap effectFiles effects)) `shouldBe` sort found
            [name | effect <- effects, name <- effectFiles effect, not (".toml" `isSuffixOf` name)] `shouldBe` []
            forM_ found $ \name -> do
                text <- lines . Text.unpack <$> Bytes.readFile name
                (name, any ("# " `isPrefixOf`) text) `shouldBe` (name, True)
            forM_ (zip six effects) $ \(expected, effect) -> do
                (named expected, isJust (effectLimit effect)) `shouldBe` (named expected, True)
                when (common expected) $ do
                    length (effectInstruments effect) `shouldSatisfy` (>= 2)
                    effectPitchVariationCents effect `shouldSatisfy` (> 0)
                    effectLevelVariationDb effect `shouldSatisfy` (> 0)

        forM_ six $ \expected -> do
            it ("start at once, peak between 0.25 and 0.5 and end in time: " ++ titled expected) $ do
                effect <- loadEffect (fileOf expected) >>= loaded
                -- White noise has less energy in the audible range at a high rate.
                forM_ [44100, 48000, 192000] $ \atRate -> do
                    sounds <- eachTime atRate 40 (longest expected) effect
                    forM_ (zip [1 :: Int ..] sounds) $ \(n, sound) -> do
                        let frames ms = 2 * (ms * atRate `div` 1000)
                            peak = peakOf sound
                            end = maybe 0 (+ 1) (Vector.findIndexR (/= 0) sound)
                            check what ok = (atRate, n, what :: String, ok) `shouldBe` (atRate, n, what, True)
                        check ("peak " ++ show peak) (peak >= 0.25 && peak <= 0.5)
                        -- A quarter of its peak is well above where it would be missed.
                        check "start" (peakOf (Vector.take (frames 2) sound) >= peak / 4)
                        check "end" (end <= frames (longest expected))
                        -- It fades out, and is not cut off with a click.
                        check "last millisecond" (peakOf (Vector.slice (end - frames 1) (frames 1) sound) < peak / 20)

        it "never sound the same twice in a row, if the file sets a variation" $ do
            effects <- mapM (\expected -> loadEffect (fileOf expected) >>= loaded) six
            forM_ (zip six effects) $ \(expected, effect) -> do
                let several = length (effectInstruments effect) > 1
                    decibels = effectLevelVariationDb effect
                    -- As long as it lasts, which the test before this one limits.
                    whole = ceiling (effectHoldMs effect + maximum (map (releaseMs . amplitudeEnvelope) (effectInstruments effect)))
                    pitched = effectPitchVariationCents effect > 0
                    same version = forM [44100, 48000] $ \atRate -> do
                        sounds <- eachTime atRate 30 whole version
                        pure [n | (n, one, next) <- zip3 [1 :: Int ..] sounds (drop 1 sounds), energy (Vector.zipWith (-) one next) <= 0.01 * energy one]
                    never what version = same version >>= \found -> (named expected, what :: String, found) `shouldBe` (named expected, what, [[], []])
                    -- The noise differs each time, so the rest has to differ without it.
                    still = effect {effectInstruments = [patch {noises = []} | patch <- effectInstruments effect], effectPitchVariationCents = 0, effectLevelVariationDb = 0}
                when (several || pitched || decibels > 0) $ never "as it is" effect
                when several $ never "by its instruments alone" still
                when pitched $ never "by its pitch alone"
                    still {effectInstruments = take 1 (effectInstruments still), effectPitchVariationCents = effectPitchVariationCents effect}
                -- The same sounds without this variation, noise included, are louder by its gains.
                when (decibels > 0) $ forM_ [44100, 48000] $ \atRate -> do
                    [with, without] <- forM [effect, effect {effectLevelVariationDb = 0}] $ \version ->
                        map peakOf <$> eachTime atRate 30 whole version
                    let gains = zipWith (/) with without
                    (named expected, [gain | gain <- gains, gain > 1.0001 || gain < 10 ** (-(realToFrac decibels / 20)) - 0.0001]) `shouldBe` (named expected, [])
                    (named expected, [gain | (gain, next) <- zip gains (drop 1 gains), gain == next]) `shouldBe` (named expected, [])
                    maximum gains - minimum gains `shouldSatisfy` (> (1 - 10 ** (-(realToFrac decibels / 20))) / 2)

        -- Only what numbers can show, with much room. How they sound is for a person to judge.
        it "are what their descriptions say" $ do
            [strike, thud, tick, buzz, vent, signal] <- mapM (\expected -> loadEffect (fileOf expected) >>= loaded) six
            let atRate = 48000
                first effect = eachTime atRate 10 3000 effect
                hz from to = meanHz atRate . stretch atRate from to
                each what sounds test = [n | (n, sound) <- zip [1 :: Int ..] sounds, not (test sound)] `shouldBe'` what
                found `shouldBe'` what = (what :: String, found) `shouldBe` (what, [])
            -- A bright crack, then a ring. No two of its tones are near a simple ratio.
            strikes <- first strike
            each "Strike" strikes (\sound -> hz 0 10 sound > 2000 && hz 0 10 sound > 1.5 * hz 300 400 sound)
            forM_ (effectInstruments strike) $ \patch -> do
                let pitches = [1200 * logBase 2 (8 / footage tone) + detuneCents tone | tone <- oscillators patch]
                    simple = nub [1200 * logBase 2 (fromIntegral n / fromIntegral m) | n <- [1 .. 5 :: Int], m <- [1 .. 5 :: Int], n >= m]
                length pitches `shouldSatisfy` (>= 3)
                [(low, high) | low <- pitches, high <- pitches, high > low, any (\cents -> abs (high - low - cents) < 25) simple] `shouldBe` []
            thuds <- first thud
            each "Thud" thuds ((< 200) . hz 0 400)
            ticks <- first tick
            each "Tick" ticks ((> 1000) . hz 0 30)
            buzzes <- first buzz
            each "Buzz" buzzes ((< 1000) . hz 0 200)
            -- It closes over a second or two.
            vents <- first vent
            each "Vent" vents (\sound -> hz 0 50 sound > 4000 && hz 1000 1100 sound < 1000 && energy (stretch atRate 1000 1100 sound) > 0
                && energy (stretch atRate 2100 3000 sound) == 0)
            map (null . oscillators) (effectInstruments vent) `shouldBe` [True]
            -- Two notes, with little between them, below or above.
            signals <- first signal
            let keyHz cents = 440 * 2 ** ((fromIntegral (effectKey signal) - 69 + realToFrac cents / 100) / 12)
                tones = sort (nub [fromIntegral (round (detuneCents tone / 100) * 100 :: Int) | patch <- effectInstruments signal, tone <- oscillators patch]) :: [Double]
            [low, high] <- pure (map keyHz tones)
            each "Signal" signals (\sound -> let strong at' = strengthAt atRate at' (stretch atRate 0 260 sound) in
                minimum (map strong [low, high]) > 5 * maximum (map strong [low * 0.8, sqrt (low * high), high * 1.2]))

        aroundAll withStandIns $ it "play over the piece by the command in the README, with nothing clamped or skipped" $ \(directory, _) -> do
            createDirectoryIfMissing True (directory </> effectsFolder)
            found <- filesIn effectsFolder
            forM_ found $ \name -> copyFile name (directory </> name)
            command <- readmeCommand
            let times = [ (reverse (drop 1 file), fromMaybe (-1) (readMaybe (reverse time)))
                        | ("--effect", overlay) <- zip command (drop 1 command), let (time, file) = break (== '@') (reverse overlay) ] :: [(FilePath, Double)]
            -- Each is heard over the drone alone, and over the wall of guitars.
            (music, _) <- loadPiece directory >>= musicAt rate
            let sounding time = [line | line <- linesOf music, or [start <= time && time < end | (start, end) <- notes line]]
                isWall line = not (null (instrumentSamples (instrument line)))
                passage time = case sounding time of
                    [line] | not (isWall line) -> "quiet"
                    several | any isWall several -> "wall"
                    _ -> "neither"
            sort [(file, passage time) | (file, time) <- times]
                `shouldBe` sort [(fileOf expected, part) | expected <- six, part <- ["quiet", "wall" :: String]]
            (code, output, problems) <- readCreateProcessWithExitCode (proc "akous" command) {cwd = Just directory} ""
            (code, problems) `shouldBe` (ExitSuccess, "")
            lines output `shouldSatisfy` elem "Safety clamp: not reached"
            output `shouldSatisfy` not . ("skipped" `isInfixOf`)
            doesFileExist (directory </> last command) >>= (`shouldBe` True)

        it "are in the README with their titles" $ do
            readme <- lines . Text.unpack <$> Bytes.readFile "README.md"
            forM_ six $ \expected ->
                filter (("| `" ++ named expected ++ ".toml` | " ++ titled expected ++ " |") `isPrefixOf`) readme `shouldSatisfy` ((== 1) . length)

    describe "the stand-ins command" $ do
        it "writes the same bytes again, and replaces a file only with --replace" $ withStandIns $ \(directory, output) -> do
            let folder = directory </> samples
                shown name = samples </> name
                contents = listDirectory folder >>= \names -> forM (sort names) $ \name -> (,) name <$> Bytes.readFile (folder </> name)
            original <- contents
            let names = map fst original
            sort (lines output) `shouldBe` sort ["wrote " ++ shown name | name <- names]
            -- One is a recording now, one is a link to a disk that is away, one is
            -- missing, and one file is not the command's.
            recording : link : missing : others <- pure names
            let own = Text.pack "a recording of the owner's"
            Bytes.writeFile (folder </> recording) own
            removeFile (folder </> link)
            createFileLink (directory </> "away" </> link) (folder </> link)
            removeFile (folder </> missing)
            Bytes.writeFile (folder </> "notes.txt") own
            (code, second, problems) <- standIns directory []
            (code, problems) `shouldBe` (ExitSuccess, "")
            sort (lines second) `shouldBe` sort (("wrote " ++ shown missing) : ["left " ++ shown name | name <- recording : link : others])
            pathIsSymbolicLink (folder </> link) >>= (`shouldBe` True)
            Bytes.readFile (folder </> recording) >>= (`shouldBe` own)
            standIns directory ["--replace"] >>= (`shouldBe` (ExitSuccess, output, ""))
            after' <- contents
            map fst after' `shouldBe` sort ("notes.txt" : names)
            [name | (name, bytes) <- after', lookup name (("notes.txt", own) : original) /= Just bytes] `shouldBe` []

        it "leaves what has taken the name while a file was made" $ do
            let own = Text.pack "a recording of the owner's"
                recording path = Bytes.writeFile path own
                link path = createFileLink (path ++ ".away") path
                stays path = Bytes.readFile path >>= (`shouldBe` own)
                stillLeads path = do
                    getSymbolicLinkTarget path >>= (`shouldBe` (path ++ ".away"))
                    doesPathExist (path ++ ".away") >>= (`shouldBe` False)
                -- By itself, and after the first look has found nothing.
                ways = [ \path takes -> takes >> Placing.place False path standIn, \path takes -> Placing.provide False path (standIn <$ takes) ]
            forM_ ways $ \way -> forM_ [(recording, stays), (link, stillLeads), (createDirectory, \path -> listDirectory path >>= (`shouldBe` []))] $
                \(takes, check) -> inTemporaryDirectory $ \folder -> do
                    way (folder </> "a.wav") (takes (folder </> "a.wav")) >>= (`shouldBe` False)
                    check (folder </> "a.wav")
                    -- And with the name taken from the start, nothing is made.
                    Placing.provide False (folder </> "a.wav") (fail "made") >>= (`shouldBe` False)
                    listDirectory folder >>= (`shouldBe` ["a.wav"])

        -- At the same moment, so on several processors.
        it "lets only one of several files take a name" $ inTemporaryDirectory $ \folder -> bracket getNumCapabilities setNumCapabilities $ \_ -> do
            setNumCapabilities 4
            forM_ [1 .. 100 :: Int] $ \n -> do
                let path = folder </> show n
                dones <- forM [1 .. 8 :: Int] $ \writer -> do
                    done <- newEmptyMVar
                    _ <- forkOn writer (try (Placing.place False path (Builder.intDec writer)) >>= putMVar done)
                    pure done
                results <- mapM takeMVar dones
                winners <- forM (zip [1 :: Int ..] results) $ \(writer, result) -> case result of
                    Left problem -> fail (show (problem :: IOException))
                    Right placed -> pure [writer | placed]
                contents <- Bytes.readFile path
                map (Text.pack . show) (concat winners) `shouldBe` [contents]
                length <$> listDirectory folder >>= (`shouldBe` n)

        it "leaves nothing behind when it fails" $ inTemporaryDirectory $ \folder ->
            forM_ [False, True] $ \replace ->
                -- A name that is too long, and a file that is cut short.
                forM_ [(replicate 300 'a', standIn), ("a.wav", standIn <> throw (userError "cut short"))] $ \(name, contents) -> do
                    Placing.place replace (folder </> name) contents `shouldThrow` (const True :: Selector IOException)
                    listDirectory folder >>= (`shouldBe` [])

        it "is needed before the piece can be rendered" $ withPiece $ \directory -> do
            (code, output, problems) <- readCreateProcessWithExitCode
                (proc "akous" ["render", piece </> "first-wall.toml", "out.wav"]) {cwd = Just directory} ""
            (code, output) `shouldBe` (ExitFailure 1, "")
            problems `shouldContain` samples
            problems `shouldContain` "guitar.toml"
            doesFileExist (directory </> "out.wav") >>= (`shouldBe` False)

        it "writes nothing for other arguments or in another folder" $ withPiece $ \directory -> do
            forM_ [["--replace", "x"], ["--Replace"], ["x"]] $ \arguments -> do
                (code, output, problems) <- standIns directory arguments
                (code, output) `shouldBe` (ExitFailure 1, "")
                problems `shouldContain` "Usage: stand-ins [--replace]"
            (code, output, problems) <- standIns (takeDirectory (directory </> piece)) []
            (code, output) `shouldBe` (ExitFailure 1, "")
            problems `shouldContain` "root of the repository"
            found <- filesIn directory
            filter ((/= directory </> piece) . takeDirectory) found `shouldBe` []
