module Kits (spec) where

import Akous
import Control.Monad (forM, forM_)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.List (permutations, sort, sortOn, stripPrefix)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64, Word8)
import Controls (asks, controlled, course)
import InstrumentFiles (above, below, decimal, notFinite)
import Mono (seat, sidesFrom)
import SampleFiles (le, pcm16, sampleLines, shared, wav)
import Scores (at, endAt, midi, track)
import System.Directory
import System.FilePath ((</>))
import Temporary (inTemporaryDirectory)
import Test.Hspec hiding (after, before)
import Tracks (failsWith, loaded, musicAt, put, putBytes, refusal, steady, tone, toneValue)

-- What a score plays: MIDI channels, and frames that are whole ticks of 50.
data Played = Hit Int Int | Lift Int Int | Turn Int Int Int

scored :: [(Word64, Played)] -> [Word8]
scored notes = midi 480 [track (zipWith timed (0 : map fst notes) notes ++ [endAt 0])]
  where
    timed before (frame, played) = at (fromIntegral (frame - before) `div` 50) $ case played of
        Hit channel key -> [0x8f + fromIntegral channel, fromIntegral key, 100]
        Lift channel key -> [0x7f + fromIntegral channel, fromIntegral key, 0]
        Turn channel controller value -> [0xaf + fromIntegral channel, fromIntegral controller, fromIntegral value]

-- A directory where wall.toml has kit.toml on channel 10, with a tone and a score
-- that plays keys 36 and 38 beside it.
inKit :: (FilePath -> IO a) -> IO a
inKit action = inTemporaryDirectory $ \directory -> do
    score directory [(0, Hit 10 36), (500, Lift 10 36), (1000, Hit 10 38), (1500, Lift 10 38)]
    put (directory </> "tone.toml") tone
    wall directory ["10 = { instrument = 'kit.toml' }"]
    action directory

score :: FilePath -> [(Word64, Played)] -> IO ()
score directory = putBytes (directory </> "score.mid") . scored

wall :: FilePath -> [String] -> IO ()
wall directory channels = put (directory </> "wall.toml")
    (["score = 'score.mid'", "tail_seconds = 0", "[channels]"] ++ channels ++ ["[groups.all]", "drive = 0.3"])

kit :: FilePath -> [String] -> IO ()
kit directory listed = put (directory </> "kit.toml") ("[keys]" : listed)

musicIn :: FilePath -> IO Music
musicIn directory = loadTrack (directory </> "wall.toml") >>= loaded >>= fmap fst . musicAt 48000

-- What the track is refused for, after its own path. Paths in the directory are
-- shown without it.
problem :: FilePath -> IO String
problem directory = without <$> (loadTrack (directory </> "wall.toml") >>= refusal (directory </> "wall.toml"))
  where
    without text
        | Just rest <- stripPrefix (directory ++ "/") text = without rest
        | c : rest <- text = c : without rest
        | otherwise = []

-- The kit is refused, with exactly this after its name.
refuses :: [String] -> String -> Expectation
refuses file wanted = inKit $ \directory -> do
    put (directory </> "kit.toml") file
    problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: " ++ wanted)

-- Entries for both of the keys that are played, the first with more fields.
entries :: String -> [String]
entries fields = ["[keys]", "C1 = { instrument = 'tone.toml'" ++ fields ++ " }", "D1 = { instrument = 'tone.toml' }"]

playing :: Music -> Int -> IO [Float]
playing music frames = render (RenderSettings 48000 64 1 1) music (Effects [] [] 1) [frames]
    >>= either (fail . show) (audioSamples . renderedAudio)

-- A bus that changes nothing.
quiet :: MusicBus
quiet = MusicBus Nothing Nothing Nothing 1 1

recordings :: Music -> [Recording]
recordings = concatMap (concatMap sampleTakes . instrumentSamples . channelInstrument) . musicChannels

-- Small drums, as files and as they are in Haskell.
drums :: [(String, [String], Instrument)]
drums =
    [ ("kick", ["[[oscillator]]", "waveform = 'sine'", "footage = 16"] ++ shape 0 90 0 90, Instrument [Oscillator Sine 16 0 1 0] [] [] Nothing (Envelope 0 90 0 90) 0 1 0 Poly [] [])
    , ("snare", ["drive = 0.3", "pan = 0.2", "[[noise]]", "color = 'white'", "level = 0.5"] ++ shape 0 60 0 60, Instrument [] [Noise White 0.5] [] Nothing (Envelope 0 60 0 60) 0.3 1 0.2 Poly [] [])
    , ("hat-closed", ["[[noise]]", "color = 'white'", "level = 0.4"] ++ shape 0 0 1 20, Instrument [] [Noise White 0.4] [] Nothing (Envelope 0 0 1 20) 0 1 0 Poly [] [])
    , ("hat-open", ["[[noise]]", "color = 'pink'", "level = 0.4"] ++ shape 0 0 1 400, Instrument [] [Noise Pink 0.4] [] Nothing (Envelope 0 0 1 400) 0 1 0 Poly [] [])
    , ("tom", ["mode = 'mono'", "[[oscillator]]", "waveform = 'saw'", "level = 0.5"] ++ shape 1 0 1 200, Instrument [Oscillator Saw 8 0 0.5 0] [] [] Nothing (Envelope 1 0 1 200) 0 1 0 Mono [] []) ]
  where
    shape :: Int -> Int -> Int -> Int -> [String]
    shape a d s r = ["[envelope]", "attack_ms = " ++ show a, "decay_ms = " ++ show d, "sustain = " ++ show s, "release_ms = " ++ show r]

drum :: String -> Instrument
drum name = foldr (\(name', _, patch) other -> if name == name' then patch else other) (error name) drums

withDrums :: (FilePath -> IO a) -> IO a
withDrums action = inKit $ \directory -> do
    forM_ drums $ \(name, file, _) -> put (directory </> name ++ ".toml") file
    action directory

-- A kick, a snare, a tom and both hats, with overlapping notes on one key.
groove :: [(Word64, Bool, Int)]
groove =
    [ (0, True, 36), (0, True, 42), (1000, False, 42), (1000, True, 46), (1500, False, 46), (3000, True, 42), (3000, True, 38), (3750, False, 36)
    , (3750, True, 40), (4000, True, 46), (4500, True, 40), (4500, False, 42), (5500, True, 42), (5500, False, 40), (5750, False, 38), (7250, False, 40)
    , (7250, False, 42), (7300, True, 46), (7300, True, 42), (9000, False, 46), (9000, False, 46), (9500, False, 42) ]

-- Still there, so that the others keep their noise.
silenced :: Event -> Event
silenced event = case eventAction event of
    NoteOn key _ -> event {eventAction = NoteOn key 0}
    _ -> event

onChannel :: (Int -> Int) -> [(Word64, Played)]
onChannel channelOf = [(frame, (if starts then Hit else Lift) (channelOf key) key) | (frame, starts, key) <- groove]

spec :: Spec
spec = do
    describe "the kit file" $ do
        it "plays the example of the issue as the same music built in Haskell" $ withDrums $ \directory -> do
            score directory (onChannel (const 10))
            wall directory ["10 = { instrument = 'kit.toml', group = 'all' }"]
            put (directory </> "kit.toml")
                [ "[keys]", "C1  = { instrument = \"kick.toml\" }", "D1  = { instrument = \"snare.toml\", pan = 0.1 }"
                , "\"F#1\" = { instrument = \"hat-closed.toml\", choke = \"hat\" }", "\"A#1\" = { instrument = \"hat-open.toml\", choke = \"hat\", level = 0.8 }"
                , "E1  = { instrument = \"tom.toml\", key = \"G2\" }" ]
            found <- musicIn directory
            let -- The key of a note, its channel and the key that is played.
                routes = [(36, (1, 36)), (38, (2, 38)), (40, (3, 55)), (42, (4, 42)), (46, (5, 46))]
                wanted = Music
                    [ Channel (drum "kick") (Just 1) 1 0 Nothing, Channel (drum "snare") (Just 1) 1 0.1 Nothing, Channel (drum "tom") (Just 1) 1 0 Nothing
                    , Channel (drum "hat-closed") (Just 1) 1 0 (Just 1), Channel (drum "hat-open") (Just 1) 0.8 0 (Just 1) ]
                    [Group (Just 0.3) Nothing Nothing]
                    [ Event frame channel (if starts then NoteOn key 100 else NoteOff key)
                    | (frame, starts, hit) <- groove, Just (channel, key) <- [lookup hit routes] ]
                    defaultMusicBus
            found `shouldBe` wanted
            [heard, built] <- mapM (`playing` 14000) [found, wanted]
            any (/= 0) heard `shouldBe` True
            (heard == built) `shouldBe` True
            -- The hats do cut each other.
            free <- playing found {musicChannels = [channel {channelChoke = Nothing} | channel <- musicChannels found]} 14000
            (heard == free) `shouldBe` False

        it "renders as a track that gives each drum a channel to itself" $ withDrums $ \directory -> do
            let places = [(36, "kick"), (38, "snare"), (40, "tom"), (42, "hat-closed"), (46, "hat-open")]
                numbers = zip (map fst places) [2, 3, 5, 9, 16]
            -- In another order than that of the keys.
            kit directory [show key ++ " = { instrument = '" ++ name ++ ".toml' }" | (key, name) <- reverse places]
            score directory (onChannel (const 10))
            wall directory ["10 = { instrument = 'kit.toml', group = 'all' }"]
            whole <- musicIn directory
            score directory (onChannel (\key -> maybe 1 id (lookup key numbers)))
            wall directory [show (maybe 1 id (lookup key numbers) :: Int) ++ " = { instrument = '" ++ name ++ ".toml', group = 'all' }" | (key, name) <- places]
            apart <- musicIn directory
            [one, other] <- mapM (`playing` 14000) [whole, apart]
            any (/= 0) one `shouldBe` True
            (one == other) `shouldBe` True

        it "has a default for each field but the instrument" $ inKit $ \directory -> do
            let first' fields = do
                    put (directory </> "kit.toml") (entries fields)
                    found <- musicIn directory
                    pure (head' (musicChannels found), [key | Event _ 1 (NoteOn key _) <- musicEvents found])
                plain = seat toneValue Nothing
            first' "" >>= (`shouldBe` (plain, [36]))
            first' ", key = 'C-2'" >>= (`shouldBe` (plain, [0]))
            first' ", key = 127" >>= (`shouldBe` (plain, [127]))
            first' ", level = 0.5" >>= (`shouldBe` (plain {channelLevel = 0.5}, [36]))
            first' ", pan = -0.5" >>= (`shouldBe` (plain {channelPan = -0.5}, [36]))
            first' ", choke = ' '" >>= (`shouldBe` (plain {channelChoke = Just 1}, [36]))
            refuses ["[keys]", "C1 = { level = 1 }"] "keys.C1.instrument: is required"

        it "accepts both ends of each range and refuses the next value outside" $ do
            forM_ [("level", 0, 1, channelLevel, "0 to 1"), ("pan", -1, 1, channelPan, "-1 to 1")] $ \(field, low, high, value, ends) -> do
                forM_ [low, high] $ \x -> inKit $ \directory -> do
                    put (directory </> "kit.toml") (entries (", " ++ field ++ " = " ++ decimal x))
                    found <- musicIn directory
                    value (head' (musicChannels found)) `shouldBe` x
                    playing found 1 >>= (`shouldSatisfy` ((== 2) . length))
                forM_ ([below low, above high] ++ notFinite) $ \x ->
                    refuses (entries (", " ++ field ++ " = " ++ decimal x)) ("keys.C1." ++ field ++ ": must be from " ++ ends ++ " (found " ++ show x ++ ")")
            forM_ [("-1", "-1"), ("128", "128"), ("18446744073709551616", "18446744073709551616"), ("'H1'", "\"H1\""), ("'G#8'", "\"G#8\""), ("'36'", "\"36\"")] $ \(key, shown) ->
                refuses (entries (", key = " ++ key)) ("keys.C1.key: must be a note from C-2 to G8 or a whole number from 0 to 127 (found " ++ shown ++ ")")
            refuses (entries ", choke = ''") "keys.C1.choke: must not be empty"

        it "names a field of the wrong type, and one it does not know" $ do
            forM_ [ ("level", "'1'", "a number (found string)"), ("pan", "[0]", "a number (found array)"), ("key", "36.0", "a note name or a whole number (found float)")
                  , ("choke", "1", "a string (found integer)") ] $ \(field, value, wanted) ->
                refuses (entries (", " ++ field ++ " = " ++ value)) ("keys.C1." ++ field ++ ": must be " ++ wanted)
            refuses ["[keys]", "C1 = { instrument = 1 }"] "keys.C1.instrument: must be a string (found integer)"
            refuses ["[keys]", "C1 = 'tone.toml'"] "keys.C1: must be a table (found string)"
            refuses ["keys = 36"] "keys: must be a table (found integer)"
            refuses ["[[keys]]", "C1 = { instrument = 'tone.toml' }"] "keys: must be a table (found array)"
            refuses (entries ", drive = 1") "keys.C1.drive: is not a known field"
            refuses ["[keys]", "\"F#1\" = { instrument = 'tone.toml', gain = 1 }"] "keys.\"F#1\".gain: is not a known field"
            -- Nothing goes beside the keys, not even what an instrument could have.
            refuses ("level = 1" : entries "") "level: is not a known field"
            refuses (tone ++ entries "") "envelope: is not a known field"
            refuses ["[keys]"] "keys: must list at least one key"

        it "names each entry by a key, in any way that a sample can" $ do
            forM_ [ ("C-2", 0), ("0", 0), ("'B#-3'", 0), ("'C#1'", 37), ("Db1", 37), ("37", 37), ("'F#1'", 42), ("Gb1", 42), ("C3", 60), ("Cb3", 59), ("'B#2'", 60)
                  , ("'36'", 36), ("127", 127), ("G8", 127) ] $ \(name, key) -> inKit $ \directory -> do
                score directory [(0, Hit 10 key)]
                kit directory [name ++ " = { instrument = 'tone.toml' }"]
                musicEvents <$> musicIn directory >>= (`shouldBe` [Event 0 1 (NoteOn key 100)])
            forM_ ["01", "128", "-1", "1_0", "0x1", "036", "c1", "C", "H1", "C9", "Ab8", "' C1'", "'C##1'", "''"] $ \name -> do
                let shown = if take 1 name == "'" then "\"" ++ filter (/= '\'') name ++ "\"" else name
                refuses ["[keys]", name ++ " = { instrument = 'tone.toml' }"]
                    ("keys." ++ shown ++ ": must be named by a note from C-2 to G8 or a whole number from 0 to 127, written plainly")

        it "refuses two entries for one key, at the second in the file" $ do
            let entry name = name ++ " = { instrument = 'tone.toml' }"
            forM_ [("'C#1'", "\"C#1\"", "Db1", "Db1"), ("C1", "C1", "36", "36"), ("'B#0'", "\"B#0\"", "C1", "C1")] $ \(one, shownOne, two, shownTwo) -> do
                refuses ["[keys]", entry one, entry "E4", entry two] ("keys." ++ shownTwo ++ ": is the same key as " ++ shownOne)
                refuses ["[keys]", entry two, entry "E4", entry one] ("keys." ++ shownOne ++ ": is the same key as " ++ shownTwo)
                refuses ["[keys." ++ two ++ "]", "instrument = 'tone.toml'", "[keys." ++ one ++ "]", "instrument = 'tone.toml'"]
                    ("keys." ++ shownOne ++ ": is the same key as " ++ shownTwo)
            inKit $ \directory -> do
                kit directory [entry "C1", entry "C1"]
                problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: line 3: C1 is defined more than once")

        it "cannot have a kit as an entry" $ inKit $ \directory -> do
            let refused name = "channels.10.instrument: kit.toml: keys.D1.instrument: " ++ name ++ ": is a drum kit, and an entry of a kit must be an instrument"
            put (directory </> "other.toml") (entries "")
            put (directory </> "both.toml") (tone ++ entries "")
            forM_ ["other.toml", "both.toml", "kit.toml"] $ \name -> do
                kit directory ["C1 = { instrument = 'tone.toml' }", "D1 = { instrument = '" ++ name ++ "' }"]
                if name == "both.toml"
                    then problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: keys.D1.instrument: both.toml: envelope: is not a known field")
                    else problem directory >>= (`shouldBe` refused name)
            -- Nor one that a channel has already named.
            kit directory ["C1 = { instrument = 'tone.toml' }", "D1 = { instrument = 'other.toml' }"]
            wall directory ["2 = { instrument = 'other.toml' }", "10 = { instrument = 'kit.toml' }"]
            problem directory >>= (`shouldBe` refused "other.toml")

        it "gives the whole message of an error in any file on the way, on one line" $ inKit $ \directory -> do
            let missing = "cannot be read: does not exist (No such file or directory)"
                gives wanted = problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: " ++ wanted)
            gives missing
            put (directory </> "kit.toml") ["[keys]", "C1 = = 1"]
            gives "line 2: parse error: unexpected '='"
            kit directory ["C1 = { instrument = 'tone.toml' }", "D1 = { instrument = 'tone.toml' }", "\"F#1\" = { instrument = 'hat.toml' }"]
            gives ("keys.\"F#1\".instrument: hat.toml: " ++ missing)
            put (directory </> "hat.toml") ("level = 2" : tone)
            gives "keys.\"F#1\".instrument: hat.toml: level: must be from 0 to 1 (found 2.0)"
            put (directory </> "hat.toml") (sampleLines ["hat.wav"])
            problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: keys.\"F#1\".instrument: hat.toml: sample 1: takes 1: hat.wav: " ++ missing)
            Bytes.writeFile (directory </> "hat.wav") (Text.pack "RIFF")
            problem directory >>= (`shouldBe` "channels.10.instrument: kit.toml: keys.\"F#1\".instrument: hat.toml: sample 1: takes 1: hat.wav: is not a WAV file")
            put (directory </> "hat.toml") (entries "")
            kit directory ["C1 = { instrument = \"two\\nlines\" }"]
            gives ("keys.C1.instrument: two\\nlines: " ++ missing)

    describe "the notes of a kit" $ do
        it "must all be on keys that it lists, but a note-off alone need not be" $ inKit $ \directory -> do
            put (directory </> "kit.toml") (entries "")
            let missing key name channel = "channels." ++ show (channel :: Int) ++ ".instrument: kit.toml: keys: must list key " ++ show (key :: Int)
                    ++ " (" ++ name ++ "), because the score plays it on channel " ++ show channel
            -- The lowest key is named.
            score directory [(0, Hit 10 36), (0, Hit 10 127), (50, Hit 10 37), (100, Hit 10 38)]
            problem directory >>= (`shouldBe` missing 37 "C#1" 10)
            forM_ [(0, "C-2"), (39, "D#1"), (59, "B2"), (127, "G8")] $ \(key, name) -> do
                score directory [(0, Hit 10 36), (50, Hit 10 key)]
                problem directory >>= (`shouldBe` missing key name 10)
            -- What another channel plays is no matter to this one.
            wall directory ["3 = { instrument = 'kit.toml' }", "10 = { instrument = 'tone.toml' }"]
            score directory [(0, Hit 10 60), (0, Hit 3 36)]
            map eventChannel . musicEvents <$> musicIn directory >>= (`shouldBe` [3, 1])
            score directory [(0, Hit 10 60), (0, Hit 3 60)]
            problem directory >>= (`shouldBe` missing 60 "C3" 3)
            wall directory ["10 = { instrument = 'kit.toml' }"]
            score directory [(0, Lift 10 50), (0, Hit 10 38), (50, Lift 10 37), (100, Lift 10 38), (100, Lift 10 36)]
            musicEvents <$> musicIn directory >>= (`shouldBe` [Event 0 2 (NoteOn 38 100), Event 100 2 (NoteOff 38), Event 100 1 (NoteOff 36)])

        it "keep their own velocity" $ inKit $ \directory -> do
            put (directory </> "kit.toml") (entries "")
            putBytes (directory </> "score.mid") (midi 480 [track [at 0 [0x99, 36, 1], at 0 [0x99, 38, 127], at 0 [0x99, 36, 0], endAt 0]])
            musicEvents <$> musicIn directory >>= (`shouldBe` [Event 0 1 (NoteOn 36 1), Event 0 2 (NoteOn 38 127), Event 0 1 (NoteOff 36)])

        it "end by themselves where entries play the same key of the same file" $ inKit $ \directory -> do
            Bytes.writeFile (directory </> "one.wav") (wav pcm16 (Bytes.concat (replicate 4000 (le 2 8000))))
            put (directory </> "bell.toml") (["[[sample]]", "key = 90", "takes = ['one.wav']"] ++ steady)
            kit directory [ "C1 = { instrument = 'bell.toml', key = 'F#5', pan = -1 }", "D1 = { instrument = 'bell.toml', key = 90, pan = 1 }", "E1 = { instrument = 'tone.toml', key = 1 }" ]
            put (directory </> "wall.toml") ["score = 'score.mid'", "tail_seconds = 0", "[channels]", "10 = { instrument = 'kit.toml' }", "[music]", "ceiling = 1"]
            forM_ [[36, 38], [38, 36]] $ \starts -> forM_ (permutations [36, 36, 38, 38 :: Int]) $ \ends -> do
                -- Each key starts twice, and the ends come in every order.
                let begun = zip [0, 100 ..] (starts ++ starts)
                    ended = zip [1000, 1500 ..] ends
                    place key = if key == 36 then 1 else 2
                score directory ([(frame, Hit 10 key) | (frame, key) <- begun] ++ [(frame, Lift 10 key) | (frame, key) <- ended] ++ [(3000, Lift 10 40)])
                found <- musicIn directory
                length (musicChannels found) `shouldBe` 3
                musicEvents found `shouldBe` [Event frame (place key) (NoteOn 90 100) | (frame, key) <- begun]
                    ++ [Event frame (place key) (NoteOff 90) | (frame, key) <- ended] ++ [Event 3000 3 (NoteOff 1)]
                output <- playing found {musicBus = quiet} 3000
                let lastEnd key = maximum [frame | (frame, key') <- ended, key' == key]
                forM_ (map fst ended) $ \frame ->
                    sidesFrom frame output `shouldBe` (frame < lastEnd 36, frame < lastEnd 38)

        it "share their channel's controller changes, one for each entry and in place" $ inKit $ \directory -> do
            kit directory [key ++ " = { instrument = 'hiss.toml' }" | key <- ["E1", "C1", "D1"]]
            put (directory </> "hiss.toml") (["level = 0.2", "[[noise]]", "color = 'white'"] ++ steady)
            wall directory ["2 = { instrument = 'hiss.toml' }", "10 = { instrument = 'kit.toml' }", "11 = { instrument = 'hiss.toml' }"]
            let turning = [ (0, Turn 10 74 1), (0, Hit 10 38), (0, Turn 2 7 2), (0, Turn 10 7 3), (0, Hit 10 36), (0, Hit 11 50), (0, Hit 2 50), (0, Turn 10 1 4)
                          , (0, Turn 5 1 1), (1000, Turn 11 74 5), (1000, Lift 10 38), (1000, Turn 10 74 6) ]
                each controller value = [ControlChange controller value | _ <- [1 .. 3 :: Int]]
                kitEvents frame = zipWith (Event frame) [2 ..]
            score directory turning
            found <- musicIn directory
            musicEvents found `shouldBe` concat
                [ kitEvents 0 (each 74 1), [Event 0 3 (NoteOn 38 100), Event 0 1 (ControlChange 7 2)], kitEvents 0 (each 7 3)
                , [Event 0 2 (NoteOn 36 100), Event 0 5 (NoteOn 50 100), Event 0 1 (NoteOn 50 100)], kitEvents 0 (each 1 4)
                , [Event 1000 5 (ControlChange 74 5), Event 1000 3 (NoteOff 38)], kitEvents 1000 (each 74 6) ]
            score directory [event | event@(_, played) <- turning, case played of { Turn {} -> False; _ -> True }]
            still <- musicIn directory
            [one, other] <- mapM (`playing` 2000) [found, still]
            any (/= 0) one `shouldBe` True
            (one == other) `shouldBe` True

        it "move each entry by a controller of the channel, as the entry's instrument has it" $ withDrums $ \directory -> do
            -- The two hats have the controls, in opposite directions, and the kick has none.
            let falling = Control 11 InstrumentLevel 1 0.2
                rising = Control 11 InstrumentLevel 0.1 0.9
                hats = [("hat-closed", falling), ("hat-open", rising)]
                changes = [(1000, 90), (2000, 127), (6000, 5)]
                notes = [(0, Hit 10 36), (0, Hit 10 42), (0, Hit 10 46), (3000, Hit 10 36), (5000, Hit 10 46), (7000, Lift 10 42)]
            forM_ hats $ \(name, Control controller _ from to) -> do
                let (_, file, _) = head' [found | found@(name', _, _) <- drums, name' == name]
                put (directory </> name ++ ".toml") (file ++ ["[controls]", "cc" ++ show controller ++ " = { setting = 'level', from = " ++ show from ++ ", to = " ++ show to ++ " }"])
            kit directory ["C1 = { instrument = 'kick.toml', level = 0.3 }", "'F#1' = { instrument = 'hat-closed.toml', level = 0.3 }", "'A#1' = { instrument = 'hat-open.toml', level = 0.3 }"]
            score directory (sortOn fst (notes ++ [(frame, Turn 10 11 value) | (frame, value) <- changes]))
            found <- musicIn directory
            map channelInstrument (musicChannels found) `shouldBe` [drum "kick", controlled [falling] (drum "hat-closed"), controlled [rising] (drum "hat-open")]
            output <- playing found {musicBus = quiet} 9000
            -- Each entry by itself with nothing that moves, times its line.
            parts <- forM (zip [1 ..] [Nothing, Just falling, Just rising]) $ \(place, control) -> do
                alone <- playing found
                    { musicBus = quiet
                    , musicChannels = [channel {channelInstrument = controlled [] (channelInstrument channel)} | channel <- musicChannels found]
                    , musicEvents = [ if eventChannel event == place then event else silenced event | event <- musicEvents found] } 9000
                let line = case control of
                        Nothing -> replicate 9000 1
                        Just moving -> take 9000 (course 48000 InstrumentLevel 1 [(frame, asks moving value) | (frame, value) <- changes])
                pure (zipWith (*) (concatMap (\x -> [x, x]) line) (map realToFrac alone))
            let expected = foldr1 (zipWith (+)) parts :: [Double]
            maximum (zipWith (\a b -> abs (realToFrac a - b)) output expected) `shouldSatisfy` (< 1e-6 * maximum (map abs expected))

    describe "a choke name" $
        it "belongs to its kit and its channel" $ withDrums $ \directory -> do
            let choking = ["C1 = { instrument = 'hat-open.toml', choke = 'a' }", "D1 = { instrument = 'kick.toml', choke = 'b' }"
                          , "E1 = { instrument = 'hat-closed.toml', choke = 'a' }", "F1 = { instrument = 'snare.toml' }"]
                chokes = map channelChoke . musicChannels
            kit directory choking
            put (directory </> "other.toml") ("[keys]" : choking)
            wall directory ["1 = { instrument = 'other.toml' }", "2 = { instrument = 'tone.toml' }", "3 = { instrument = 'kit.toml' }", "10 = { instrument = 'kit.toml' }"]
            -- The open hat of each, and then the closed one of one of them.
            forM_ [1, 3, 10] $ \closing -> do
                score directory ([(0, Hit channel 36) | channel <- [1, 3, 10]] ++ [(2000, Hit closing 40)])
                found <- musicIn directory
                let numbers = chokes found
                    alike = map (== head' numbers) numbers
                -- The kit on channel 1 has four entries, and the tone on 2 comes after it.
                (alike, length (filter (== Nothing) numbers)) `shouldBe` ([True, False, True] ++ replicate 10 False, 4)
                -- The three open hats and the closed one, without chokes and by themselves.
                let loose = found {musicChannels = [channel {channelChoke = Nothing} | channel <- musicChannels found]}
                    only n = loose {musicEvents = [if i == n then event else silent event | (i, event) <- zip [0 :: Int ..] (musicEvents loose)]}
                    silent event = case eventAction event of
                        NoteOn key _ -> event {eventAction = NoteOn key 0}
                        _ -> event
                    after = drop (2 * 2300)
                parts <- forM [0 .. 3] $ \n -> after <$> playing (only n) {musicBus = quiet} 3000
                heard <- after <$> playing found {musicBus = quiet} 3000
                let left = [part | (channel, part) <- zip [1, 3, 10, 0] parts, channel /= closing]
                [n | (n, x, y) <- zip3 [0 :: Int ..] heard (foldr1 (zipWith (+)) left), abs (x - y) > 1e-5] `shouldBe` []

    describe "the files of a kit" $ do
        let bell directory name value = do
                Bytes.writeFile (directory </> name ++ ".wav") (wav pcm16 (Bytes.concat (replicate 100 (le 2 value))))
                put (directory </> name ++ ".toml") (sampleLines [name ++ ".wav"])

        it "are shared by the uses of one path from one folder, and by no others" $ inKit $ \directory -> do
            createDirectory (directory </> "drums")
            createDirectory (directory </> "more")
            bell directory "kick" 1
            bell (directory </> "drums") "kick" 2
            bell (directory </> "more") "kick" 3
            score directory [(0, Hit 10 36)]
            let whole = directory </> "kick.toml"
                entry key name = key ++ " = { instrument = '" ++ name ++ "' }"
                own = [entry "C1" "kick.toml", entry "D1" "kick.toml", entry "E1" "./kick.toml", entry "F1" whole]
            kit directory own
            put (directory </> "drums" </> "kit.toml") ("[keys]" : own)
            put (directory </> "more" </> "kit.toml") ["[keys]", entry "C1" "kick.toml"]
            wall directory [ show n ++ " = { instrument = '" ++ name ++ "' }"
                           | (n, name) <- zip [1 :: Int ..] ["kick.toml", "kit.toml", "drums/kit.toml", "more/kit.toml", "drums/kick.toml", whole, "kit.toml", "drums/kit.toml", "tone.toml", "kit.toml"] ]
            found <- musicIn directory
            let inKitOf folder = [(folder, "kick.toml"), (folder, "kick.toml"), (folder, "./kick.toml"), ("", whole)]
                uses = [(".", "kick.toml")] ++ inKitOf "." ++ inKitOf "drums" ++ [("more", "kick.toml"), (".", "drums/kick.toml"), ("", whole)] ++ inKitOf "." ++ inKitOf "drums" ++ inKitOf "."
                value (folder, name) | name == whole || folder == "." && name /= "drums/kick.toml" = 1
                                     | folder == "more" = 3
                                     | otherwise = 2
                takes = recordings found
            [Vector.head (recordingAudio take') | take' <- takes] `shouldBe` [value use / 32768 | use <- uses]
            [[shared a b | b <- takes] | a <- takes] `shouldBe` [[a == b | b <- uses] | a <- uses]

        it "are found from the kit, and listed once each" $ inKit $ \directory -> do
            createDirectory (directory </> "drums")
            createDirectory (directory </> "drums" </> "low")
            bell (directory </> "drums" </> "low") "kick" 2
            put (directory </> "drums" </> "kit.toml") ["[keys]", "C1 = { instrument = 'low/kick.toml' }", "D1 = { instrument = '../tone.toml' }", "E1 = { instrument = 'low/kick.toml', key = 1 }"]
            wall directory ["1 = { instrument = 'tone.toml' }", "10 = { instrument = 'drums/kit.toml' }", "11 = { instrument = 'drums/kit.toml' }"]
            withCurrentDirectory directory $ do
                files <- trackFiles <$> (loadTrack "wall.toml" >>= loaded)
                sort files `shouldBe` sort ["wall.toml", "score.mid", "tone.toml", "drums/kit.toml", "drums/low/kick.toml", "drums/../tone.toml", "drums/low/kick.wav"]
                mapM doesFileExist files >>= (`shouldBe` map (const True) files)

        it "cannot be written over by akous render" $ inTemporaryDirectory $ \directory -> do
            score directory [(0, Hit 10 36)]
            createDirectory (directory </> "drums")
            Bytes.writeFile (directory </> "drums" </> "take.wav") (wav pcm16 (le 2 5))
            put (directory </> "drums" </> "kick.wav") (sampleLines ["take.wav"])
            put (directory </> "drums" </> "kit.wav") ["[keys]", "C1 = { instrument = 'kick.wav' }"]
            wall directory ["10 = { instrument = 'drums/kit.wav' }"]
            forM_ ["kit.wav", "kick.wav", "take.wav"] $ \name ->
                failsWith directory ["render", directory </> "wall.toml", directory </> "drums" </> name] "akous: OUTPUT is one of the files that the track was loaded from"

head' :: [a] -> a
head' = foldr const (error "None")
