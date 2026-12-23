-- | The portfolio piece, and the command that writes stand-ins for its recordings.
module Portfolio (spec, withStandIns) where

import Akous
import Control.Concurrent (forkOn, getNumCapabilities, newEmptyMVar, putMVar, setNumCapabilities, takeMVar)
import Control.Exception (IOException, bracket, throw, try)
import Control.Monad (filterM, forM, forM_)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Char8 as Text
import Data.List (find, isPrefixOf, nub, sort)
import Data.Maybe (isJust)
import qualified Data.Vector.Storable as Vector
import qualified Placing
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Temporary (inTemporaryDirectory)
import Test.Hspec
import Tracks (loaded, musicAt)

piece, samples :: FilePath
piece = "portfolio/first-wall"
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
