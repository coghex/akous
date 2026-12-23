-- | MIDI files built as bytes, and what comes of reading them.
module Scores (scoreTests, eventsOf, midi, track, at, tempo, endAt) where

import Akous
import Control.Exception (displayException, evaluate)
import Control.Monad (forM, forM_)
import Data.Bits (shiftR, (.&.), (.|.))
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Data.Ratio ((%))
import Data.Word (Word64, Word8)
import System.FilePath ((</>))
import System.Mem (getAllocationCounter)
import Temporary
import Test.Hspec hiding (after, before)

type File = [Word8]

big :: Int -> Int -> File
big size value = [fromIntegral (value `shiftR` (8 * place)) | place <- [size - 1, size - 2 .. 0]]

chunk :: String -> File -> File
chunk kind body = Bytes.unpack (Text.pack kind) ++ big 4 (length body) ++ body

header :: Int -> Int -> Int -> File
header format count division = chunk "MThd" (concatMap (big 2) [format, count, division])

track :: [File] -> File
track = chunk "MTrk" . concat

-- | A file of format 1 with some ticks in a quarter note.
midi :: Int -> [File] -> File
midi division parts = header 1 (length parts) division ++ concat parts

-- | Something a number of ticks after what comes before it.
at :: Int -> File -> File
at delta bytes = quantity delta ++ bytes

quantity :: Int -> File
quantity value = go (value `shiftR` 7) [fromIntegral (value .&. 127)]
  where
    go 0 done = done
    go rest done = go (rest `shiftR` 7) ((fromIntegral (rest .&. 127) .|. 128) : done)

endAt :: Int -> File
endAt delta = at delta [0xff, 0x2f, 0]

tempo :: Int -> File
tempo value = [0xff, 0x51, 3] ++ big 3 value

load :: File -> IO (Either LoadError Score)
load bytes = inTemporaryDirectory $ \directory -> loadIn directory bytes

loadIn :: FilePath -> File -> IO (Either LoadError Score)
loadIn directory bytes = do
    let path = directory </> "score.mid"
    Bytes.writeFile path (Bytes.pack bytes)
    loadScore path

eventsOf :: Int -> File -> IO ([Event], Word64)
eventsOf rate bytes = load bytes >>= either (fail . displayException) pure >>= timedAt rate

timedAt :: Int -> Score -> IO ([Event], Word64)
timedAt rate = either (fail . show) pure . scoreEvents rate

-- At this many ticks in a quarter note and this rate, a frame is one tick for as
-- long as the tempo is 120 beats a minute.
ticks :: Int
ticks = 480

inTicks :: File -> IO ([Event], Word64)
inTicks = eventsOf 960

-- Names only the first difference. shouldBe spends minutes describing one in a
-- long list.
agreesWith :: (Eq a, Show a) => [a] -> [a] -> Expectation
agreesWith actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, a /= b] `shouldBe` []

-- What a file is refused for: where, in which track, and words from the message.
refusedAt :: Maybe Int -> Int -> String -> File -> Expectation
refusedAt number offset words' bytes = inTemporaryDirectory $ \directory -> do
    result <- loadIn directory bytes
    case result of
        Right _ -> expectationFailure ("Accepted a file with: " ++ words')
        Left err -> do
            loadErrorFile err `shouldBe` directory </> "score.mid"
            err `shouldBe` LoadError (loadErrorFile err) Nothing Nothing number (Just offset) (loadErrorProblem err)
            loadErrorProblem err `shouldSatisfy` isInfixOf words'

-- One of everything that is read or skipped, in two tracks.
varied :: File
varied = concat variedChunks

variedChunks :: [File]
variedChunks =
    [ chunk "MThd" (concatMap (big 2) [1, 2, 96] ++ [9, 9]), chunk "XFIH" [1, 2, 3]
    , track [ at 0 (tempo 400000), at 5 [0x90, 60, 100], at 200 [64, 90], at 0 [0xc0, 7], at 1 [8]
            , at 3 [0xf0, 3, 1, 2, 0xf7], at 0 [0x80, 60, 0], at 1 [0xff, 1, 2, 65, 66], endAt 300 ]
    , chunk "junk" []
    , track [at 10 [0xb1, 74, 5], at 128 [74, 6], at 0 [0xe1, 0, 64], at 7 (tempo 700000), at 0 [0xf7, 1, 0xfe], endAt 20000] ]

-- Numbers that look random, the same on every run.
randoms :: Word64 -> [Int]
randoms = map (\x -> fromIntegral (x `shiftR` 33)) . drop 1 . iterate (\x -> x * 6364136223846793005 + 1442695040888963407)

scoreTests :: Spec
scoreTests = do
    describe "MIDI files" $ do
        it "give their notes and controller changes on channels 1 to 16" $ do
            let bytes = header 0 1 ticks ++ track
                    [ at 0 [0x90, 0, 1], at 10 [0x9f, 127, 127], at 0 [0x85, 1, 64], at 300 [0xb0, 0, 127], at 5 [0xbf, 127, 0], endAt 7 ]
            inTicks bytes `shouldReturn`
                ( [ Event 0 1 (NoteOn 0 1), Event 10 16 (NoteOn 127 127), Event 10 6 (NoteOff 1)
                  , Event 310 1 (ControlChange 0 127), Event 315 16 (ControlChange 127 0) ], 322 )

        it "end a note with a note-on of velocity 0, under running status too" $
            inTicks (midi ticks [track [at 0 [0x92, 60, 100], at 4 [60, 0], at 1 [0x92, 61, 0], endAt 0]]) `shouldReturn`
                ([Event 0 3 (NoteOn 60 100), Event 4 3 (NoteOff 60), Event 5 3 (NoteOff 61)], 5)

        it "merge the tracks of format 1 by time, then track, then place in the track" $ do
            let first = track [at 5 [0x90, 1, 1], at 0 [0x90, 2, 1], at 5 [0x90, 3, 1], endAt 0]
                second = track [at 0 [0x91, 4, 1], at 5 [0x81, 4, 0], at 0 [0x91, 5, 1], at 5 [0x91, 4, 1], endAt 90]
                third = track [at 5 [0x92, 0, 1], endAt 1]
                note frame channel key = Event frame channel (NoteOn key 1)
            inTicks (midi ticks [first, second, third]) `shouldReturn`
                ( [ note 0 2 4, note 5 1 1, note 5 1 2, Event 5 2 (NoteOff 4), note 5 2 5, note 5 3 0
                  , note 10 1 3, note 10 2 4 ], 100 )
            inTicks (midi ticks [second, first, third]) `shouldReturn`
                ( [ note 0 2 4, Event 5 2 (NoteOff 4), note 5 2 5, note 5 1 1, note 5 1 2, note 5 3 0
                  , note 10 2 4, note 10 1 3 ], 100 )

        it "last until the last end of track, wherever it is and whatever sounds" $ do
            let quiet n = track [endAt n]
            forM_ [[7, 300, 2], [300, 7, 2], [2, 7, 300]] $ \ends ->
                inTicks (midi ticks (map quiet ends)) `shouldReturn` ([], 300)
            inTicks (midi ticks [quiet 0]) `shouldReturn` ([], 0)

        it "may have a longer header and chunks of an unknown type anywhere" $ do
            let one = track [at 3 [0x90, 60, 1], endAt 0]
                other = track [at 4 [0x91, 61, 1], endAt 0]
                strange = chunk " ~~ " [0, 0xff] ++ chunk "MTrK" [0x4d, 0x54, 0x72, 0x6b, 0, 0, 0, 0, 0]
                long n = chunk "MThd" (concatMap (big 2) [1, 2, ticks] ++ replicate n 0xff)
                expected = ([Event 3 1 (NoteOn 60 1), Event 4 2 (NoteOn 61 1)], 4)
            forM_ [0, 1, 200] $ \n -> do
                inTicks (long n ++ one ++ other) `shouldReturn` expected
                inTicks (long n ++ strange ++ one ++ chunk "    " [] ++ strange ++ other ++ strange) `shouldReturn` expected

        it "may use numbers of any length up to four bytes" $
            inTicks (midi ticks [track
                [ 0x80 : 0x80 : 0x80 : 5 : [0x90, 60, 1], at 0 [0xff, 1, 0x80, 0x80, 0x81, 0, 65] ++ replicate 127 66
                , at 127 [0x90, 1, 1], at 128 [2, 1], at 16383 [3, 1], at 16384 [4, 1], at 2097151 [5, 1], at 2097152 [6, 1]
                , endAt 268435455 ]])
                `shouldReturn`
                ( zipWith (\tick key -> Event tick 1 (NoteOn key 1))
                    [5, 132, 260, 16643, 33027, 2130178, 4227330] [60, 1, 2, 3, 4, 5, 6], 272662785 )

        it "carry running status over every channel message, and apply it to skipped ones" $
            forM_ [0x80, 0x90, 0xa0, 0xb0, 0xc0, 0xd0, 0xe0] $ \status -> do
                let short = status `elem` [0xc0, 0xd0]
                    values = if short then [61] else [61, 9]
                    expected frame = [Event frame 4 action | Just action <- [lookup status
                        [(0x80, NoteOff 61), (0x90, NoteOn 61 9), (0xb0, ControlChange 61 9)]]]
                result <- inTicks (midi ticks [track
                    [ at 1 [0x90, 60, 100], at 1 ((status .|. 3) : values), at 1 values, at 1 values
                    , at 1 [0x90, 62, 100], at 1 [63, 100], endAt 0 ]])
                result `shouldBe`
                    ( [Event 1 1 (NoteOn 60 100)] ++ concatMap expected [2, 3, 4]
                    ++ [Event 5 1 (NoteOn 62 100), Event 6 1 (NoteOn 63 100)], 6 )

        it "cancel running status after a meta event, a system exclusive event and in a new track" $ do
            let note = at 0 [0x90, 60, 100]
                bare = at 0 [61, 100]
                -- The header takes 14 bytes, the chunk's own 8, the note 4 and the delta 1.
                after skipped = refusedAt (Just 1) (27 + length skipped) "status byte is needed"
                    (midi ticks [track [note, skipped, bare, endAt 0]])
            mapM_ (after . at 0)
                [[0xff, 1, 1, 65], [0xff, 0x7f, 0], tempo 500000, [0xf0, 2, 1, 0xf7], [0xf0, 0], [0xf7, 2, 0x90, 60], [0xf7, 0]]
            refusedAt (Just 2) (14 + 8 + 8 + 8 + 1) "status byte is needed" (midi ticks [track [note, endAt 0], track [bare, endAt 0]])
            refusedAt (Just 1) 23 "status byte is needed" (midi ticks [track [bare, endAt 0]])

        it "skip system exclusive and other meta events whatever they hold" $ do
            let decoy = [0x90, 60, 100, 0xff, 0x2f, 0]
                skipped = [[0xf0, 6] ++ decoy, [0xf7, 6] ++ decoy] ++ [[0xff, kind, 6] ++ decoy | kind <- [0 .. 127], kind `notElem` [0x2f, 0x51]]
            inTicks (midi ticks [track (map (at 1) skipped ++ [at 1 [0x90, 1, 2], endAt 1])]) `shouldReturn`
                ([Event 129 1 (NoteOn 1 2)], 130)

        it "may give a skipped event any size at any place, and a tempo or an end of track more than it needs" $ do
            let empty = [[0xff, kind, 0] | kind <- [0 .. 127], kind `notElem` [0x2f, 0x51]] ++ [[0xf0, 0], [0xf7, 0]]
                slower = [0xff, 0x51, 5] ++ big 3 1000000 ++ [0x90, 60]
            eventsOf 960 (midi ticks [track ([at 0 [0x90, 1, 2]] ++ map (at 1) empty
                ++ [at 0 slower, at 1 [0x90, 3, 4], at 2 [0xff, 0x2f, 2, 0x90, 60]])]) `shouldReturn`
                ([Event 0 1 (NoteOn 1 2), Event 130 1 (NoteOn 3 4)], 134)

        it "are refused with the place of the fault when malformed" $ do
            let whole = track [endAt 0]
                inTrack offset problem events = refusedAt (Just 1) (22 + offset) problem (midi ticks [track events])
            refusedAt Nothing 0 "does not begin with MThd" (Bytes.unpack (Text.pack "RIFF") ++ drop 4 (midi ticks [whole]))
            refusedAt Nothing 0 "does not begin with MThd" (Bytes.unpack (Text.pack "RIFF"))
            refusedAt Nothing 0 "the file ends too soon" []
            forM_ [(14, [header 1 1 ticks, whole]), (26, [whole, header 1 1 ticks]), (26, [whole, Bytes.unpack (Text.pack "MThd")])] $
                \(offset, chunks) -> refusedAt Nothing offset "a second header" (header 1 1 ticks ++ concat chunks)
            refusedAt Nothing 26 "more tracks than the 1" (midi ticks [whole] ++ take 4 whole)
            refusedAt Nothing 4 "shorter than six" (chunk "MThd" [0, 1, 0, 1, 1])
            refusedAt Nothing 8 "format 2 is not supported" (header 2 1 ticks ++ whole)
            refusedAt Nothing 8 "unknown format 3" (header 3 1 ticks ++ whole)
            refusedAt Nothing 8 "unknown format 256" (header 256 1 ticks ++ whole)
            refusedAt Nothing 12 "SMPTE timing is not supported" (header 1 1 0xe728 ++ whole)
            refusedAt Nothing 12 "SMPTE timing is not supported" (header 1 1 0x8000 ++ whole)
            refusedAt Nothing 12 "zero ticks" (header 1 1 0 ++ whole)
            refusedAt Nothing 10 "one track, but the header gives 0" (header 0 0 ticks)
            refusedAt Nothing 10 "one track, but the header gives 2" (header 0 2 ticks ++ whole ++ whole)
            refusedAt Nothing 26 "more tracks than the 1" (header 0 1 ticks ++ whole ++ whole)
            refusedAt Nothing 10 "no tracks" (header 1 0 ticks)
            refusedAt Nothing 26 "2 tracks, but there are 1" (header 1 2 ticks ++ whole)
            refusedAt Nothing 14 "2 tracks, but there are 0" (header 1 2 ticks)
            refusedAt Nothing 38 "more tracks than the 2" (header 1 2 ticks ++ whole ++ whole ++ whole)
            refusedAt Nothing 27 "the file ends too soon" (midi ticks [whole] ++ [0x20])
            refusedAt Nothing 26 "not printable ASCII" (midi ticks [whole] ++ [0])
            refusedAt Nothing 26 "not printable ASCII" (midi ticks [whole] ++ replicate 8 0)
            refusedAt Nothing 26 "not printable ASCII" (midi ticks [whole] ++ replicate 4 0xff ++ replicate 4 0)
            forM_ [0 .. 3] $ \place -> forM_ [0, 0x1f, 0x7f, 0x80, 0xff] $ \byte -> do
                let strange = take place whole ++ [byte] ++ drop (place + 1) whole
                refusedAt Nothing (14 + place) "not printable ASCII" (header 1 1 ticks ++ strange ++ whole)
                refusedAt Nothing (26 + place) "not printable ASCII" (header 1 2 ticks ++ whole ++ strange ++ whole)
            inTrack 0 "no end of track" []
            inTrack 4 "no end of track" [at 0 [0x90, 60, 1]]
            inTrack 4 "goes on after its end" [endAt 0, at 0 [0x90, 60, 1]]
            inTrack 5 "goes on after its end" [at 0 [0xff, 0x2f, 1, 0], at 0 [0x90, 60, 1]]
            inTrack 4 "tempo of zero" [at 0 (tempo 0), endAt 0]
            inTrack 4 "tempo of zero" [at 0 [0xff, 0x51, 4, 0, 0, 0, 1], endAt 0]
            forM_ [0 .. 2] $ \size -> inTrack 3 "shorter than three" [at 0 ([0xff, 0x51, fromIntegral size] ++ replicate size 1), endAt 0]
            inTrack 0 "more than four bytes" [[0x80, 0x80, 0x80, 0x80, 0], [0x90, 60, 1], endAt 0]
            inTrack 3 "more than four bytes" [at 0 [0xff, 1, 0x80, 0x80, 0x80, 0x80, 0], endAt 0]
            inTrack 2 "status byte where a data byte" [at 0 [0xff, 0x80, 0], endAt 0]
            inTrack 2 "status byte where a data byte" [at 0 [0x90, 0x80, 1], endAt 0]
            inTrack 3 "status byte where a data byte" [at 0 [0x90, 60, 0xff], endAt 0]
            inTrack 2 "status byte where a data byte" [at 0 [0xc0, 0x90], endAt 0]
            forM_ ([0xf1 .. 0xf6] ++ [0xf8 .. 0xfe]) $ \status -> inTrack 1 "system message" [at 0 [status, 0], endAt 0]
            inTrack 3 "the track ends too soon" [at 0 [0x90, 60]]
            inTrack 1 "the track ends too soon" [[0x81]]
            -- A track cannot borrow from what follows it.
            refusedAt (Just 1) 25 "the track ends too soon" (midi ticks [track [at 0 [0x90, 60]], track [endAt 0]])
            refusedAt (Just 2) (26 + 9) "status byte is needed" (midi ticks [whole, track [at 0 [1], endAt 0]])
            -- Only tracks are counted.
            refusedAt (Just 2) (26 + 9 + 9) "status byte is needed" (header 1 2 ticks ++ whole ++ chunk "junk" [0] ++ track [at 0 [1], endAt 0])

        it "are refused when a size is larger than what is left" $ do
            let huge = [0xff, 0xff, 0xff, 0xff]
                most = [0xff, 0xff, 0xff, 0x7f]
                start = header 1 1 ticks
                name = Bytes.unpack . Text.pack
                files =
                    [ (Nothing, 4, name "MThd" ++ huge ++ drop 8 start)
                    , (Just 1, 18, start ++ name "MTrk" ++ huge ++ endAt 0)
                    , (Just 1, 18, start ++ name "MTrk" ++ big 4 5 ++ endAt 0)
                    , (Nothing, 18, start ++ name "junk" ++ huge ++ endAt 0)
                    , (Nothing, 30, start ++ track [endAt 0] ++ name "junk" ++ big 4 1)
                    , (Just 1, 24, start ++ track [at 0 (0xf0 : most), endAt 0])
                    , (Just 1, 24, start ++ track [at 0 (0xf7 : most), endAt 0])
                    , (Just 1, 25, start ++ track [at 0 (0xff : 1 : most), endAt 0])
                    , (Just 1, 25, start ++ track [at 0 [0xff, 1, 5], endAt 0]) ]
            forM_ files $ \(number, offset, bytes) -> refusedAt number offset "are left" bytes
            -- None of them makes the reader set that much memory aside.
            forM_ ((Nothing, 14, header 1 65535 ticks) : files) $ \(_, _, bytes) -> inTemporaryDirectory $ \directory -> do
                let path = directory </> "score.mid"
                Bytes.writeFile path (Bytes.pack bytes)
                before <- getAllocationCounter
                result <- loadScore path
                after <- getAllocationCounter
                either (const (pure ())) (const (expectationFailure "Accepted a size beyond the file")) result
                before - after `shouldSatisfy` (< 1000000)

        it "are refused when cut short anywhere, with the track that was cut" $
            forM_ [variedChunks, [header 0 1 96, track [at 0 [0x90, 60, 1], at 300 [60, 0], endAt 1]]] $ \chunks ->
                inTemporaryDirectory $ \directory -> do
                    let bytes = concat chunks
                        isTrack = (== Bytes.unpack (Text.pack "MTrk")) . take 4
                        -- A chunk is known by its first four bytes. Once its size
                        -- is there too, that is what is wrong.
                        expected size =
                            ( if isTrack (chunks !! n) && size >= start + 4
                                then Just (length (filter isTrack (take (n + 1) chunks))) else Nothing
                            , Just (if size >= start + 8 then start + 4 else size) )
                          where
                            (n, start) = last (takeWhile ((<= size) . snd) (zip [0 ..] starts))
                        starts = init (scanl (+) 0 (map length chunks))
                    loadIn directory bytes >>= either (expectationFailure . displayException) (const (pure ()))
                    forM_ [0 .. length bytes - 1] $ \size -> do
                        result <- loadIn directory (take size bytes)
                        case result of
                            Right _ -> expectationFailure ("Accepted the first " ++ show size ++ " bytes")
                            Left err -> (size, (loadErrorTrack err, loadErrorOffset err)) `shouldBe` (size, expected size)

        it "never cause an exception, however they are corrupted" $ inTemporaryDirectory $ \directory -> do
            let size = length varied
                corrupt (kind : place : value : more : _) = case kind `mod` 4 of
                    0 -> replace (place `mod` size) [fromIntegral value] varied
                    1 -> replace (place `mod` size) (replicate (more `mod` 5) 0xff) varied
                    2 -> take (place `mod` size) varied ++ drop (value `mod` size) varied
                    _ -> replace (place `mod` size) [fromIntegral value] (replace (more `mod` size) [fromIntegral (value `shiftR` 8)] varied)
                corrupt _ = varied
                replace place new old = take place old ++ new ++ drop (place + length new) old
            outcomes <- forM [1 .. 4000] $ \seed -> do
                let bytes = corrupt (randoms (seed * 7919))
                result <- loadIn directory bytes
                case result of
                    Left err -> do
                        loadErrorOffset err `shouldSatisfy` maybe False (\offset -> offset >= 0 && offset <= length bytes)
                        False <$ evaluate (length (displayException err))
                    Right score -> do
                        (events, end) <- timedAt 48000 score
                        let frames = map eventFrame events
                        and (zipWith (<=) frames (drop 1 frames ++ [end])) `shouldBe` True
                        map eventChannel events `shouldSatisfy` all (\channel -> channel >= 1 && channel <= 16)
                        pure True
            -- Enough of each for the test to mean something.
            length (filter id outcomes) `shouldSatisfy` (> 400)
            length (filter not outcomes) `shouldSatisfy` (> 400)

        it "that cannot be read are errors that say why, as are directories and devices" $ inTemporaryDirectory $ \directory -> do
            let refuses path words' = loadScore path >>= \result -> case result of
                    Right _ -> expectationFailure ("Read " ++ show path)
                    Left err -> do
                        err `shouldBe` LoadError path Nothing Nothing Nothing Nothing (loadErrorProblem err)
                        loadErrorProblem err `shouldSatisfy` (\problem -> all (`isInfixOf` problem) ["cannot be read", words'])
            refuses (directory </> "missing.mid") "does not exist"
            refuses directory "directory"
            refuses "/dev/zero" "not a regular file"
            refuses "a\0b" ""
            refuses "" ""

        it "are refused in one readable line" $ inTemporaryDirectory $ \directory -> do
            let path = directory </> "score.mid"
                message bytes = either displayException (const "accepted") <$> loadIn directory bytes
            message (midi ticks [track [endAt 0], track [at 0 [5], endAt 0]]) `shouldReturn`
                path ++ ": track 2: byte 35: a data byte where a status byte is needed"
            message (header 1 1 0) `shouldReturn` path ++ ": byte 12: the header gives zero ticks per quarter note"
            missing <- either displayException (const "accepted") <$> loadScore (directory </> "missing.mid")
            missing `shouldSatisfy` isPrefixOf (directory </> "missing.mid: cannot be read: ")
            length (lines missing) `shouldBe` 1

        it "name any file in one line, as instrument files do" $ inTemporaryDirectory $ \directory -> do
            -- Line breaks of every kind, what else moves a terminal, half a
            -- character, and what has nothing wrong with it.
            let names = [ ("a\nb", "a\\nb"), ("a\r\nb", "a\\r\\nb"), ("a\v\f\ESC\DEL", "a\\v\\f\\ESC\\DEL"), ("a\x85\&b", "a\\133b")
                        , ("a\x2028\x2029", "a\\8232\\8233"), ("a\xdcff", "a\\56575"), ("é 'a\" \\n", "é 'a\" \\n") ]
                describes path shown failure = do
                    loadErrorFile failure `shouldBe` path
                    displayException failure `shouldBe` shown ++ drop (length path) (displayException failure {loadErrorFile = map (const 'x') path})
                    length (lines (displayException failure)) `shouldBe` 1
                unread path shown result = either (describes path shown) (const (expectationFailure "Read a missing file")) result
            forM_ names $ \(name, shown) -> do
                loadScore (directory </> name) >>= unread (directory </> name) (directory </> shown)
                loadInstrument (directory </> name) >>= unread (directory </> name) (directory </> shown)
            -- And where the file is there, but wrong.
            let path = directory </> "a\nb"
            Bytes.writeFile path (Bytes.pack [0xff])
            loadScore path >>= either (describes path (directory </> "a\\nb")) (const (expectationFailure "Read a broken score"))
            loadInstrument path >>= either (describes path (directory </> "a\\nb")) (const (expectationFailure "Read a broken instrument"))

    describe "the time of a score" $ do
        it "is exact for hours through many tempo changes, in either format, held notes and all" $ do
            let changes = [ (3 + n * 977 + n * n `mod` 700, 150000 + (n * 7919) `mod` 3000000) | n <- [0 .. 3999] ]
                notes = [ (n * 1301, 0x90, n `mod` 128) | n <- [0 .. 3000] ] ++ [ (n * 1301 + 5000, 0x80, n `mod` 128) | n <- [0 .. 3000] ]
                end = 4100000
                body = [(tick, tempo value) | (tick, value) <- changes]
                played = [(tick, [status, fromIntegral key, 64]) | (tick, status, key) <- notes]
                together entries = track (spaced 0 (sortOn fst entries))
                spaced before ((tick, bytes) : rest) = at (tick - before) bytes : spaced tick rest
                spaced before [] = [endAt (end - before)]
                -- Worked out from the start for each tick, and shared by none.
                seconds tick = toInteger (sum
                    [ (min tick until' - from) * value
                    | ((from, value), until') <- zip ((0, 500000) : changes) (map fst changes ++ [end]), from < tick ]) % (480 * 1000000)
                sorted = sortOn (\(tick, _, _) -> tick) notes
                times = map seconds (end : [tick | (tick, _, _) <- sorted])
            seconds end `shouldSatisfy` (> 3 * 3600)
            map fst changes `shouldBe` sortOn id (map fst changes)
            files <- mapM load
                [ header 0 1 480 ++ together (body ++ played)
                , midi 480 [together played, together body], midi 480 [together body, together [], together played] ]
            forM_ files $ \file -> do
                score <- either (fail . displayException) pure file
                forM_ [44100, 48000, 96000, 1, 4294967295] $ \rate -> do
                    (events, end') <- timedAt rate score
                    let nearest time = floor (time * fromIntegral rate + 1 % 2)
                    (end' : map eventFrame events) `agreesWith` map nearest times
                    map eventAction events `agreesWith`
                        [if status == 0x90 then NoteOn key 64 else NoteOff key | (_, status, key) <- sorted]

        it "starts at 120 beats a minute" $
            eventsOf 48000 (midi 96 [track [at 96 [0x90, 60, 1], at 96 (tempo 1000000), at 96 [0x80, 60, 0], endAt 48]])
                `shouldReturn` ([Event 24000 1 (NoteOn 60 1), Event 96000 1 (NoteOff 60)], 120000)

        it "rounds to the nearest frame, and up from exactly between two" $ do
            -- Two ticks in a quarter note at two frames a second: half a frame each.
            let keys = [0 .. 5]
                file = midi 2 [track ([at 1 [0x90, key, 1] | key <- keys] ++ [endAt 1])]
                tuned value = midi 2 [track [at 0 (tempo value), at 1 [0x90, 60, 1], at 2 [0x90, 60, 1], endAt 0]]
            (\(events, end) -> (map eventFrame events, end)) <$> eventsOf 2 file `shouldReturn` ([1, 1, 2, 2, 3, 3], 4)
            (\(events, end) -> (map eventFrame events, end)) <$> eventsOf 2 (tuned 499999) `shouldReturn` ([0, 1], 1)
            (\(events, end) -> (map eventFrame events, end)) <$> eventsOf 2 (tuned 500001) `shouldReturn` ([1, 2], 2)

        it "follows the last of several tempo changes at one tick, in the order of the tracks" $ do
            let several = [at 480 (tempo 300000), at 0 [0x90, 1, 1], at 0 (tempo 700000), at 0 (tempo 250000)]
                note = [at 960 [0x91, 60, 1], endAt 0]
                frames bytes = (\(events, end) -> (map eventFrame events, end)) <$> eventsOf 1000 bytes
            frames (midi 480 [track (several ++ [endAt 0]), track note]) `shouldReturn` ([500, 750], 750)
            -- A later track has the last word, and an earlier one does not.
            let other = track [at 480 (tempo 1000000), endAt 0]
            frames (midi 480 [track (several ++ [endAt 0]), other, track note]) `shouldReturn` ([500, 1500], 1500)
            frames (midi 480 [other, track (several ++ [endAt 0]), track note]) `shouldReturn` ([500, 750], 750)
            frames (midi 480 [track note, other, track (several ++ [endAt 0])]) `shouldReturn` ([500, 750], 750)
            -- Changes after the last end of another track still count.
            frames (midi 480 [track [endAt 1], track (at 100 (tempo 1000000) : [endAt 480])]) `shouldReturn` ([], 1104)

        it "reaches the last frame a Word64 can hold, and is an error beyond it" $ do
            -- At this rate and division, a tick at a tempo of 1 is half a frame.
            let lastFrame = maxBound :: Word64
                rate = 4000000000
                slowest = 16777215
                longest = 268435455
                halves = 2 * toInteger lastFrame
                (jumps, rest) = halves `divMod` (toInteger slowest * toInteger longest)
                (more, few) = fromInteger rest `divMod` slowest
                wait extra = [at 0 (tempo slowest)] ++ replicate (fromInteger jumps) (at longest [0xff, 1, 0])
                    ++ [at more (tempo 1), at (few + extra) [0x90, 60, 1], endAt 0]
                ending extra = [at 0 [0x90, 60, 1]] ++ init (init (wait 0)) ++ [endAt (few + extra)]
                file events = midi 8000 [track events]
                tooLong bytes = do
                    score <- load bytes >>= either (fail . displayException) pure
                    case scoreEvents rate score of
                        Left (RenderError problem) -> problem `shouldSatisfy` isInfixOf "beyond the last frame"
                        Right _ -> expectationFailure "Accepted a score beyond the last frame"
                    _ <- timedAt (rate - 1) score
                    pure ()
            eventsOf rate (file (wait 0)) `shouldReturn` ([Event lastFrame 1 (NoteOn 60 1)], lastFrame)
            eventsOf rate (file (wait (-1))) `shouldReturn` ([Event lastFrame 1 (NoteOn 60 1)], lastFrame)
            eventsOf rate (file (wait (-2))) `shouldReturn` ([Event (lastFrame - 1) 1 (NoteOn 60 1)], lastFrame - 1)
            eventsOf rate (file (ending 0)) `shouldReturn` ([Event 0 1 (NoteOn 60 1)], lastFrame)
            mapM_ (tooLong . file) [wait 1, wait 2, ending 1, ending 2]

        it "can be had at every rate that render accepts, and no other" $ do
            score <- load (midi 480 [track [at 960 [0x90, 60, 1], endAt 0]]) >>= either (fail . displayException) pure
            timedAt 1 score `shouldReturn` ([Event 1 1 (NoteOn 60 1)], 1)
            timedAt 4294967295 score `shouldReturn` ([Event 4294967295 1 (NoteOn 60 1)], 4294967295)
            forM_ [0, -1, minBound, 4294967296, maxBound] $ \rate ->
                either (\(RenderError field) -> field) (const "accepted") (scoreEvents rate score) `shouldBe` "sampleRate"
