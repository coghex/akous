module Controls (spec, controlled, turn, course, asks, filteredNote, agrees, same, lefts, rights) where

import Akous
import Control.Monad (forM_, when)
import Data.List (isPrefixOf, sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray, withArray, withArrayLen)
import Foreign.Ptr (Ptr)
import InstrumentFiles (above, below, notFinite)
import Mono hiding (spec)
import Strikes (Strike (..), effectOf, striking)
import Test.Hspec hiding (after, before)

-- What the controls should do, from their definition.

-- What a controller's value asks for.
asks :: Control -> Int -> Double
asks (Control _ setting from to) value = case setting of
    FilterCutoff -> from * (to / from) ** part
    InstrumentLevel -> from + (to - from) * part
  where part = fromIntegral value / 127

-- A setting at every frame from zero, given its own value and what is asked for at each
-- frame of a change.
course :: Int -> ControlledSetting -> Double -> [(Word64, Double)] -> [Double]
course rate setting own = go 0 (own, own, 0)
  where
    go frame move changes =
        let here = valueAt move frame
            (due, later) = span ((== frame) . fst) changes
            next = if null due then move else (here, snd (last due), frame)
        in here : go (frame + 1) next later
    valueAt (from, to, begun) frame
        | part >= 1 = to
        | setting == FilterCutoff = 2 ** (logBase 2 from + (logBase 2 to - logBase 2 from) * part)
        | otherwise = from + (to - from) * part
      where part = fromIntegral (frame - begun) / (fromIntegral rate * 0.05)

-- The course of a setting of an instrument that has one control, for these changes.
courseOf :: Int -> Instrument -> [(Word64, Int)] -> [Double]
courseOf rate patch changes = case instrumentControls patch of
    [control] -> courseBy rate patch control changes
    _ -> error "one control is expected"

courseBy :: Int -> Instrument -> Control -> [(Word64, Int)] -> [Double]
courseBy rate patch control changes = course rate setting own [(frame, asks control value) | (frame, value) <- changes]
  where
    setting = controlSetting control
    own = case setting of
        FilterCutoff -> maybe (error "no filter") cutoffHz (ladderFilter patch)
        InstrumentLevel -> instrumentLevel patch

-- Four trapezoidal one-pole low-pass stages, whose output is fed back without delay.
ladder :: Int -> Double -> [Double] -> [Double] -> [Double]
ladder rate resonance' = go 0 0 0 0
  where
    feedback = 3.8 * resonance'
    go !a !b !c !d (cutoff : rest) (input : later) =
        let g = tan (pi * cutoff / fromIntegral rate)
            through state x = (g * x + state) / (1 + g)
            -- What comes out with nothing going in, and what each unit going in adds.
            offset = through d (through c (through b (through a 0)))
            slope = (g / (1 + g)) ^ (4 :: Int)
            output = (slope * input + offset) / (1 + feedback * slope)
            one = through a (input - feedback * output)
            two = through b one
            three = through c two
        in output : go (2 * one - a) (2 * two - b) (2 * three - c) (2 * output - d) rest later
    go _ _ _ _ _ _ = []

-- An envelope at an age, for a note released at some age.
envelopeAt :: Int -> Envelope -> Maybe Word64 -> Word64 -> Double
envelopeAt rate env released age = case released of
    Just off' | age >= off' -> held off' * max 0 (1 - since off' / frames (releaseMs env))
    _ -> held age
  where
    since off' = fromIntegral (age - off')
    frames ms = ms * fromIntegral rate / 1000
    held at
        | t < frames (attackMs env) = t / frames (attackMs env)
        | t < frames (attackMs env + decayMs env) = 1 + (sustain env - 1) * (t - frames (attackMs env)) / frames (decayMs env)
        | otherwise = sustain env
      where t = fromIntegral at

-- A note by its start, length and velocity, played by an instrument whose filtered source
-- is a recording at the rate of the render, before the level of the instrument.
filteredNote :: Int -> Instrument -> [Double] -> [Double] -> Int -> (Word64, Maybe Word64, Int) -> [Double]
filteredNote rate patch source cutoffs total (start, released, velocity) = take total (replicate (fromIntegral start) 0 ++ zipWith (*) amplitudes heard)
  where
    filt = maybe (error "no filter") id (ladderFilter patch)
    speed = fromIntegral velocity / 127
    heard = ladder rate (resonance filt) (zipWith opened [0 ..] (drop (fromIntegral start) cutoffs)) source
    opened age cutoff
        | envelopeOctaves filt == 0 && velocityOctaves filt == 0 = cutoff
        | otherwise = max 20 (min (min 20000 (0.49 * fromIntegral rate)) (cutoff * 2 **
            (envelopeOctaves filt * envelopeAt rate (filterEnvelope filt) released age + velocityOctaves filt * speed)))
    amplitudes = [speed * envelopeAt rate (amplitudeEnvelope patch) released age | age <- [0 ..]]

-- To within a millionth of the highest level of what is expected.
agrees :: [Float] -> [Double] -> Expectation
agrees actual expected = do
    length actual `shouldBe` length expected
    let highest = maximum (map abs expected)
    highest `shouldSatisfy` (> 0.01)
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, not (abs (realToFrac a - b) <= 1e-6 * highest)] `shouldBe` []

same :: [Float] -> [Float] -> Expectation
same actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, a /= b] `shouldBe` []

differs :: [Float] -> [Float] -> Expectation
differs actual expected = (actual == expected) `shouldBe` False

-- Instruments and scores.

turn :: Word64 -> Int -> Int -> Int -> Event
turn frame channel controller value = Event frame channel (ControlChange controller value)

turns :: Int -> [(Word64, Int)] -> [Event]
turns controller changes = [turn frame 1 controller value | (frame, value) <- changes]

controlled :: [Control] -> Instrument -> Instrument
controlled controls patch = patch {instrumentControls = controls}

loudness, brightness :: Double -> Double -> Control
loudness = Control 11 InstrumentLevel
brightness = Control 74 FilterCutoff

filtered :: LadderFilter -> Instrument -> Instrument
filtered filt patch = patch {ladderFilter = Just filt}

fading :: Double -> Instrument -> Instrument
fading ms patch = patch {amplitudeEnvelope = Envelope 0 0 1 ms}

panned :: Double -> Instrument -> Instrument
panned pan patch = patch {instrumentPan = pan}

still :: Envelope
still = Envelope 0 0 1 0

inOrder :: [Event] -> [Event]
inOrder = sortOn eventFrame

lefts, rights :: [Float] -> [Float]
lefts = map fst . pairs
rights = map snd . pairs

doubles :: Vector.Vector Float -> [Double]
doubles = map realToFrac . Vector.toList

-- Changes of all kinds, for a note that is held from frame 100. A move takes this many
-- frames.
journeys :: Word64 -> [[(Word64, Int)]]
journeys move =
    [ [(300, 100)], [(100, 100)], [(0, 127)], [(99, 0)]
    , [(300, 127), (300 + move `div` 3, 20), (300 + move `div` 2, 90), (301 + move `div` 2, 5)]
    , [(300, 127), (300, 0), (300, 64)]
    , [(300, 64), (300 + 2 * move, 64), (300 + 2 * move + 7, 64)], [(300, 64), (300 + move, 64), (301 + move, 3)]
    , [(300, 0), (310 + move, 127), (320 + 2 * move, 0)], [(300, 127), (300 + move - 1, 0)] ]

-- The settings themselves.

foreign import ccall safe "test_settings" cSettings
    :: CUInt -> Double -> Double -> CSize -> Ptr Word64 -> Ptr CInt -> Ptr Double
    -> CSize -> Ptr Word64 -> Ptr Double -> Ptr Double -> IO CInt

foreign import ccall unsafe "akous_between" cBetween :: Double -> Double -> CInt -> Double -> Double

-- The cutoff and the level that the core has at each of some frames, given their own
-- values and the changes in order.
settingsAt :: Int -> (Double, Double) -> [(Word64, ControlledSetting, Double)] -> [Word64] -> IO [(Double, Double)]
settingsAt rate (cutoff, level) changes frames =
    withArrayLen [frame | (frame, _, _) <- changes] $ \count at -> withArray [fromIntegral (fromEnum setting) | (_, setting, _) <- changes] $ \settings' ->
        withArray [value | (_, _, value) <- changes] $ \values -> withArrayLen frames $ \wanted places ->
            allocaArray wanted $ \cutoffs -> allocaArray wanted $ \levels -> do
                ready <- cSettings (fromIntegral rate) cutoff level (fromIntegral count) at settings' values (fromIntegral wanted) places cutoffs levels
                ready `shouldBe` 1
                zip <$> peekArray wanted cutoffs <*> peekArray wanted levels

-- What the core is asked for, as render works it out.
coreAsks :: Control -> Int -> Double
coreAsks (Control _ setting from to) value = cBetween from to (if setting == FilterCutoff then 1 else 0) (fromIntegral value / 127)

between :: Double -> Double -> Double -> Bool
between a b x = x >= min a b && x <= max a b

spec :: Spec
spec = do
    it "move the level of a held note in a straight line, after its drive" $
        forM_ [44100, 48000, 96000] $ \rate -> do
            let move = fromIntegral rate `div` 20
                total = fromIntegral (4 * move)
                patches = [(tone, loudness 0 0.8), (hiss, loudness 0.8 0), (tone {instrumentDrive = 0.7}, loudness 0.1 1)]
            forM_ patches $ \(patch, control) -> do
                plain <- played (settings rate) [patch] [on 100 1 69 127] total
                forM_ (journeys move) $ \changes -> do
                    let moved = controlled [control] patch
                    output <- played (settings rate) [moved] (inOrder (on 100 1 69 127 : turns 11 changes)) total
                    output `agrees` zipWith (*) (concatMap (\x -> [x, x]) (courseOf rate moved changes)) (map realToFrac plain)

    it "move the level before, between and during notes, and in a release" $ do
        let patch = controlled [loudness 0.1 0.9] (fading 200 tone)
            notes = [on 1000 1 69 100, off 5000 1 69, on 16000 1 72 90, off 20000 1 72]
        plain <- played (settings 48000) [patch] notes 32000
        forM_ [[(0, 90)], [(900, 90)], [(15900, 0)], [(15000, 0)], [(3000, 0)], [(4900, 0)], [(6000, 127), (21000, 0)]] $ \changes -> do
            output <- played (settings 48000) [patch] (inOrder (turns 11 changes ++ notes)) 32000
            output `agrees` zipWith (*) (concatMap (\x -> [x, x]) (courseOf 48000 patch changes)) (map realToFrac plain)

    it "move the cutoff as the ladder does when calculated, with and without its envelope and velocity" $
        forM_ [44100, 48000, 96000] $ \rate -> do
            let move = fromIntegral rate `div` 20
                total = fromIntegral (3 * move)
                audio = grit rate total
            forM_ [LadderFilter 500 0.4 still 0 0, LadderFilter 500 0.4 still 0 1.5, LadderFilter 300 0.2 (Envelope 20 60 0.3 40) 3 (-1)] $ \filt ->
                forM_ (journeys move) $ \changes -> do
                    let patch = controlled [brightness 120 2400] (filtered filt (sampled [0] [audio]))
                    output <- played (settings rate) [patch] (inOrder (on 100 1 69 90 : turns 74 changes)) total
                    lefts output `agrees` filteredNote rate patch (doubles (recordingAudio audio)) (courseOf rate patch changes) total (100, Nothing, 90)

    it "move the cutoff before, between and during notes, and in a release, and both settings at once" $ do
        let audio = grit 48000 14000
            source = doubles (recordingAudio audio) ++ repeat 0
            patches = [fading 100 (filtered filt (sampled [0] [audio])) | filt <- [LadderFilter 400 0.3 (Envelope 2 50 0.4 60) 2 1, LadderFilter 400 0.3 still 0 0]]
            bright = brightness 3000 90
            loud = loudness 0.9 0.2
            notes = [(1000, Just 3000, 100), (2000, Just 5000, 127), (12000, Just 1000, 80)]
            score = concat [[on start 1 69 velocity, off (start + held) 1 69] | (start, Just held, velocity) <- notes]
            total = 18000
        forM_ patches $ \patch -> forM_ [[(0, 90)], [(900, 90)], [(1000, 9)], [(11000, 9)], [(11900, 9)], [(1900, 50), (3000, 120)], [(4500, 0), (7100, 127), (13500, 0)]] $ \changes -> do
            let expected cutoffs = foldr1 (zipWith (+)) (map (filteredNote 48000 patch source cutoffs total) notes)
                opened = expected (courseBy 48000 patch bright changes)
                alone = controlled [bright] patch
            -- The notes are on one key, so they end in the order that they start.
            output <- played (settings 48000) [alone] (inOrder (turns 74 changes ++ score)) total
            lefts output `agrees` opened
            both <- played (settings 48000) [controlled [loud, bright] patch] (inOrder (turns 74 changes ++ turns 11 [(3500, 100)] ++ score)) total
            lefts both `agrees` zipWith (*) (courseBy 48000 patch loud [(3500, 100)]) opened

    it "leave a note as if its instrument had the cutoff that it moved to" $
        forM_ [0, 40, 127] $ \value -> do
            let control = brightness 200 3000
                filt = LadderFilter 700 0.5 still 0 0
                patch = tone {oscillators = [Oscillator Saw 16 0 0.3 0]}
            output <- played (settings 48000) [controlled [control] (filtered filt patch)] [on 0 1 69 127, turn 500 1 74 value] 60000
            expected <- played (settings 48000) [filtered filt {cutoffHz = asks control value} patch] [on 0 1 69 127] 60000
            drop 80000 output `agrees` map realToFrac (drop 80000 expected)

    it "have the setting of a file with that value once they have moved, bit for bit" $
        forM_ [44100, 48000, 44101] $ \rate -> forM_ [0, 1, 63, 126, 127] $ \value -> do
            let bright = brightness 150 5000
                loud = loudness 0.7 0.1
                patch = tone {oscillators = [Oscillator Saw 16 0 0.3 0.2], noises = [Noise Pink 0.1], instrumentPan = 0.3, instrumentDrive = 0.2, instrumentLevel = 0.9}
                filt = LadderFilter 700 0.5 (Envelope 3 40 0.4 0) 1 1
                -- A move that starts at frame 0 has ended by here.
                note = on (fromIntegral rate `div` 20 + 1) 1 60 100
                total = rate `div` 10
            output <- played (settings rate) [controlled [bright, loud] (filtered filt patch)] [turn 0 1 74 value, turn 0 1 11 value, note] total
            expected <- played (settings rate) [filtered filt {cutoffHz = coreAsks bright value} patch {instrumentLevel = coreAsks loud value}] [note] total
            output `same` expected
            any (/= 0) output `shouldBe` True

    it "move from the instrument's own value to one asked for, wherever it lies" $ do
        let audio = grit 48000 9000
        plain <- played (settings 48000) [sampled [0] [audio]] [on 0 1 69 127] 9000
        forM_ [1, 0.05] $ \own -> do
            let patch = controlled [loudness 0.1 0.8] (sampled [0] [audio]) {instrumentLevel = own}
                line = replicate 3000 own ++ [own + (0.8 - own) * k / 2400 | k <- [0 .. 2399]] ++ repeat 0.8
            output <- played (settings 48000) [patch] [on 0 1 69 127, turn 3000 1 11 127] 9000
            lefts output `agrees` zipWith (*) line (map realToFrac (lefts plain))
        forM_ [40, 9000] $ \own -> do
            let patch = controlled [brightness 120 2400] (filtered (LadderFilter own 0.3 still 0 0) (sampled [0] [audio]))
                line = replicate 3000 own ++ [own * (2400 / own) ** (k / 2400) | k <- [0 .. 2399]] ++ repeat 2400
            output <- played (settings 48000) [patch] [on 0 1 69 127, turn 3000 1 74 127] 9000
            lefts output `agrees` filteredNote 48000 patch (doubles (recordingAudio audio)) line 9000 (0, Nothing, 127)

    it "move only the instrument on their own channel" $ do
        let shared pan = panned pan (controlled [brightness 100 4000, loudness 0 1] (filtered (LadderFilter 600 0.3 still 1 1) hiss))
            notes = [on 0 1 69 100, on 0 2 69 100, off 4000 1 69, on 4000 1 72 90, on 6000 2 72 90]
            changes channel = [turn 500 channel 74 120, turn 700 channel 11 10, turn 5000 channel 74 0]
            run events = played (settings 48000) [shared (-1), shared 1] (inOrder (events ++ notes)) 9000
        neither <- run []
        first' <- run (changes 1)
        second <- run (changes 2)
        rights first' `same` rights neither
        lefts second `same` lefts neither
        lefts first' `differs` lefts neither
        rights second `differs` rights neither

    it "go on while a mono instrument cuts a note" $ do
        let audio = grit 48000 9000
            patch = controlled [brightness 3000 200, loudness 1 0.1] (filtered (LadderFilter 400 0.3 still 0 0) (mono (sampled [0] [audio])))
            changes = [turn 2000 1 74 127, turn 2100 1 11 127]
            line cut = replicate cut 1 ++ [1 - k / 240 | k <- [0 .. 239]] ++ repeat 0
            note = filteredNote 48000 patch (doubles (recordingAudio audio)) (courseBy 48000 patch (brightness 3000 200) [(2000, 127)]) 8000
            expected = zipWith (*) (courseBy 48000 patch (loudness 1 0.1) [(2100, 127)])
                (zipWith (+) (zipWith (*) (line 3000) (note (500, Nothing, 100))) (note (3000, Nothing, 100)))
        output <- played (settings 48000) [patch] (inOrder (changes ++ [on 500 1 69 100, on 3000 1 69 100])) 8000
        lefts output `agrees` expected

    it "leave effects at the values of the file" $ do
        let own = filtered (LadderFilter 600 0.3 still 1 1) hiss
            patch = controlled [brightness 100 4000, loudness 0 0.5] own
            struck' = [Strike 0 1 69 100 1 1 60, Strike 3000 1 72 100 1 1 60]
            changes = [turn 0 1 74 127, turn 100 1 11 0, turn 1500 1 11 90]
            scene seats events = Music seats [] events (MusicBus Nothing Nothing Nothing 1 1)
        (plain, _) <- perform (settings 48000) (scene [] []) (striking [own] struck' 1) [7000]
        -- The music has the instrument too, on the other side.
        (output, _) <- perform (settings 48000) (scene [seat (panned (-1) patch) Nothing] (on 0 1 69 90 : changes)) (striking [patch] struck' 1) [7000]
        any (/= 0) plain `shouldBe` True
        any (/= 0) (lefts output) `shouldBe` True
        rights output `same` rights plain

    it "change nothing when both ends are the value of the file" $ do
        let own = (filtered (LadderFilter 730.1 0.4 (Envelope 3 30 0.5 9) 2 1) (fading 50 hiss)) {instrumentLevel = 0.37, instrumentPan = 0.3, instrumentDrive = 0.4}
            simple = filtered (LadderFilter 730.1 0.4 still 0 0) own
            notes = [on 10 1 69 100, on 900 1 72 100, off 2500 1 69, off 4000 1 72, on 5000 1 69 127]
            changes controller = [turn frame 1 controller value | (frame, value) <- zip [0, 5, 10, 700, 700, 2400, 2600, 4000] [3, 127, 0, 9, 80, 64, 127, 1]]
        forM_ [own, simple] $ \patch -> do
            plain <- played (settings 44100) [patch] notes 8000
            forM_ [(74, brightness 730.1 730.1), (11, loudness 0.37 0.37)] $ \(controller, control) -> do
                output <- played (settings 44100) [controlled [control] patch] (inOrder (changes controller ++ notes)) 8000
                output `same` plain

    it "respond to their own controller and no other" $ do
        let patch = controlled [brightness 100 4000, loudness 0 0.5] (filtered (LadderFilter 600 0.3 still 0 0) hiss)
            run events = played (settings 48000) [patch] (on 0 1 69 127 : events) 6000
        plain <- run []
        run [turn 100 1 controller 127 | controller <- [0 .. 127], controller `notElem` [11, 74]] >>= (`same` plain)
        forM_ [11, 74] $ \controller -> run [turn 100 1 controller 127] >>= (`differs` plain)
        -- The lowest and highest that there are.
        forM_ [0, 127] $ \controller ->
            played (settings 48000) [controlled [Control controller InstrumentLevel 0 0.5] hiss] [on 0 1 69 127, turn 100 1 controller 127] 6000
                >>= (`differs` plain)

    it "leave the noise of every note as it was, on this channel and on others" $ do
        let quiet = controlled [loudness 0 1, brightness 100 4000] (filtered (LadderFilter 600 0.3 still 0 0) (panned (-1) (fading 20 tone)))
            noisy = panned 1 (fading 20 hiss)
            notes = [on 500 1 69 100, on 500 2 69 100, off 1500 2 69, on 1500 2 71 90, off 2000 1 69, on 2500 1 72 100, on 3000 2 69 100]
            run events = played (settings 48000) [quiet, noisy] events 6000
        plain <- run notes
        any (/= 0) (rights plain) `shouldBe` True
        forM_ [0 .. length notes] $ \place -> do
            let (earlier, later) = splitAt place notes
                frame = if null later then 5000 else minimum (map eventFrame later)
            forM_ [frame, max (if null earlier then 0 else maximum (map eventFrame earlier)) (frame - 1)] $ \at -> do
                output <- run (earlier ++ [turn at 1 11 3, turn at 1 74 100, turn at 1 11 90] ++ later)
                rights output `same` rights plain

    it "render the same at any block size, also within a move" $ do
        let patch = controlled [brightness 100 4000, loudness 0 1] (filtered (LadderFilter 600 0.3 (Envelope 3 30 0.5 9) 2 1) (fading 30 hiss))
            simple = controlled [brightness 4000 100] (filtered (LadderFilter 600 0.3 still 0 0) (panned 0.5 (fading 30 tone)))
            score = inOrder ([on 0 1 69 100, on 100 2 69 100, off 3000 1 69, on 3100 1 70 100, off 5000 2 69]
                ++ [turn (37 * n) (1 + fromIntegral n `mod` 2) controller (fromIntegral (n * 29 `mod` 128)) | n <- [0 .. 200], controller <- [11, 74]])
            scene = Music [seat patch Nothing, seat simple Nothing] [] score (MusicBus Nothing Nothing Nothing 1 1)
        (whole, _) <- perform (settings 44101) scene noEffects [9000]
        forM_ [1, 7, 64, 4096] $ \size -> do
            (split, _) <- perform (settings 44101) scene noEffects (blocksOf size 9000)
            split `same` whole

    describe "when a voice is needed" $ do
        it "judge a fading note at the level it has moved to at that frame" $
            -- The first is the quieter from the frame when its level is below 0.6. With a
            -- move from frame 0 that is 1066.7 frames later. The notes are older than 25 ms,
            -- and then younger.
            forM_ [(3000, 0), (3000, 5000), (200, 1000)] $ \(age, first') -> do
                let steady value = (sampled [0] [Recording 48000 (Vector.replicate 20000 value)]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
                    patches = [panned (-1) (controlled [loudness 1 0.1] (steady 0.5)), panned 1 (steady 0.3), steady 0.5]
                    heldFrom = first' + 2000
                    stolen changed = do
                        output <- played (settings 48000) {voiceCount = 2} patches (inOrder
                            ([turn changed 1 11 127] ++ [on heldFrom c 69 127 | c <- [1, 2]] ++ [off (heldFrom + 5) c 69 | c <- [1, 2]] ++ [on taken 3 69 0]))
                            (fromIntegral taken + 3)
                        sidesFrom (taken - 1) (take (2 * fromIntegral taken) output) `shouldBe` (True, True)
                        pure (sidesFrom taken output)
                    taken = heldFrom + age
                stolen (taken - 1066) >>= (`shouldBe` (True, False))
                stolen (taken - 1067) >>= (`shouldBe` (False, True))
                -- A change at that very frame has not moved it yet.
                stolen taken >>= (`shouldBe` (True, False))
                stolen (taken - 2400) >>= (`shouldBe` (False, True))

        it "judge a note in its first 25 ms by its opening with the cutoff as it will move" $
            forM_ [LadderFilter 900 0.3 still 0 0, LadderFilter 900 0.3 (Envelope 0 20 0 1e7) 1 (-1)] $ \filt -> do
                let audio = grit 48000 9000
                    lasting patch' = patch' {amplitudeEnvelope = Envelope 0 0 1 1e7}
                    steady value = lasting (sampled [0] [Recording 48000 (Vector.replicate 9000 value)])
                    -- On key 71 a louder note, whose opening goes on after the next note starts.
                    loud = Sample 71 False (71, 71) (0, 127) 1 [0] Nothing [Recording 48000 (Vector.replicate 9000 0.9)]
                    dull = filtered filt (lasting (sampled [0] [audio]))
                    patch = panned (-1) (controlled [brightness 60 6000] dull {instrumentSamples = instrumentSamples dull ++ [loud]})
                    peakAfter changes = maximum (map abs (take 1200 (drop 2000 (filteredNote 48000 patch
                        (doubles (recordingAudio audio)) (courseOf 48000 patch changes) 3200 (2000, Just 5, 127)))))
                    score earlier = [on earlier 1 71 127, off (earlier + 5) 1 71, on 2000 1 69 127, on 2000 2 69 127, off 2005 1 69, off 2005 2 69, on 2700 3 69 0]
                    -- Before the note, just before it, while it starts, and after the voice is needed.
                    scenes = [ [], [(0, 0)], [(0, 127)], [(1700, 127)], [(1700, 0)], [(1900, 127), (2100, 0)], [(2000, 127)], [(2300, 127)]
                             , [(2690, 0)], [(2710, 0), (2710, 127)], [(1000, 0), (2750, 127)], [(1650, 0), (2050, 127), (2050, 90), (2500, 10)] ]
                    -- The left always has the loud note, so the right tells which one went.
                    rightStays earlier changes value = snd . sidesFrom 2700 <$> played (settings 48000) {voiceCount = 3}
                        [patch, panned 1 (steady (realToFrac value)), steady 0.1] (inOrder (turns 74 changes ++ score earlier)) 2703
                -- A move within the opening matters, also one that starts after the voice is needed.
                forM_ [[(2300, 127)], [(2710, 127)]] $ \changes -> peakAfter changes `shouldSatisfy` (> 1.05 * peakAfter [])
                forM_ [(earlier, changes) | earlier <- [1600, 1990], changes <- scenes] $ \(earlier, changes) -> do
                    rightStays earlier changes (0.99 * peakAfter changes) >>= (`shouldBe` False)
                    rightStays earlier changes (1.01 * peakAfter changes) >>= (`shouldBe` True)

    describe "the setting itself" $ do
        it "is exactly what each end says, and stays below half the rate" $ do
            let highest = below 16000
                -- Between two cutoffs side by side, rounding alone would go beyond them.
                beside = above 27.7317
                controls = [brightness 27.7317 beside, brightness beside 27.7317, brightness 1234 highest, brightness highest 1234, brightness 20 highest, loudness 0 0.8, loudness 1 0.3, loudness (1 / 3) (1 / 7)]
            forM_ controls $ \control -> do
                (coreAsks control 0, coreAsks control 127) `shouldBe` (controlFrom control, controlTo control)
                forM_ [0 .. 127] $ \value -> do
                    let asked = coreAsks control value
                    asked `shouldSatisfy` between (controlFrom control) (controlTo control)
                    abs (asked - asks control value) `shouldSatisfy` (<= 1e-13 * asked)
                let equal = control {controlTo = controlFrom control}
                map (coreAsks equal) [0 .. 127] `shouldBe` replicate 128 (controlFrom control)
            besides <- map fst <$> settingsAt 32000 (27.7317, 1) [(0, FilterCutoff, beside), (1700, FilterCutoff, 27.7317)] [0 .. 3400]
            take 1 (filter (`notElem` [27.7317, beside]) besides) `shouldBe` []
            -- From each of the controller's values to each other.
            let control = brightness 1234 highest
            settled <- settingsAt 32000 (1234, 1) [(2000 * fromIntegral value, FilterCutoff, coreAsks control value) | value <- [0 .. 127]] [2000 * n + 1600 | n <- [0 .. 127]]
            map fst settled `shouldBe` map (coreAsks control) [0 .. 127]
            forM_ [(a, b) | a <- [0, 1, 64, 126, 127], b <- [0, 1, 64, 126, 127]] $ \(a, b) -> do
                let (one, two) = (coreAsks control a, coreAsks control b)
                values <- map fst <$> settingsAt 32000 (highest, 1) [(0, FilterCutoff, one), (1700, FilterCutoff, two)] [0 .. 3400]
                take 1 values `shouldBe` [highest]
                take 101 (drop 1600 values) `shouldBe` replicate 101 one
                drop 3300 values `shouldBe` replicate 101 two
                take 1 (filter (not . between highest one) (take 1700 values)) `shouldBe` []
                take 1 (filter (not . between one two) (drop 1700 values)) `shouldBe` []
                take 1 (filter (>= 16000) values) `shouldBe` []

        it "follows its line at each frame, and ends at the first whole frame after 50 ms" $
            forM_ [(44101, 2206), (44100, 2205), (48000, 2400), (11025, 552), (30, 2), (20, 1), (7, 1)] $ \(rate, move) -> do
                let changes = [(5, 100, 0.25), (5 + 4 * move, 9000, 0), (5 + 4 * move + move `div` 2, 333, 1), (5 + 8 * move, 333, 1), (5 + 12 * move, 20, 0.5)]
                    frames = [0 .. 5 + 14 * move]
                actual <- settingsAt rate (440, 0.75) (concat [[(at, FilterCutoff, cutoff), (at, InstrumentLevel, level)] | (at, cutoff, level) <- changes]) frames
                let cutoffs = course rate FilterCutoff 440 [(at, cutoff) | (at, cutoff, _) <- changes]
                    levels = course rate InstrumentLevel 0.75 [(at, level) | (at, _, level) <- changes]
                take 1 (filter (\((a, b), (c, d)) -> abs (a - c) > 1e-11 * c || abs (b - d) > 1e-13) (zip actual (zip cutoffs levels))) `shouldBe` []
                -- The old value at the change, and the new one no sooner than it should be.
                map (actual !!) [5, 5 + fromIntegral move] `shouldBe` [(440, 0.75), (100, 0.25)]
                when (move > 1) $ actual !! (4 + fromIntegral move) `shouldNotBe` (100, 0.25)

        it "is between two frames of its line at 44101 Hz, where 50 ms is no whole number" $ do
            found <- settingsAt 44101 (440, 1) [(10, FilterCutoff, 3000), (10, InstrumentLevel, 0)] [10, 2215, 2216]
            case found of
                [before, last', after] -> do
                    before `shouldBe` (440, 1)
                    snd last' `shouldSatisfy` (\level -> abs (level - 0.05 / 2205.05) < 1e-12)
                    fst last' `shouldSatisfy` (\cutoff -> abs (cutoff - 3000 * (440 / 3000) ** (0.05 / 2205.05)) < 1e-9)
                    after `shouldBe` (3000, 0)
                _ -> expectationFailure "three frames are expected"

        it "is exactly the last value asked for after ten thousand changes" $ do
            let gaps = [[1, 3, 0, 700, 2204, 2205, 40, 2500, 1, 90] !! (n `mod` 10) | n <- take 10000 (randoms 5)]
                values = [n `mod` 128 | n <- randoms 6]
                bright = brightness 33.3 (below 20000)
                loud = loudness (1 / 3) (6 / 7)
                changes = zip (scanl1 (+) gaps) values
                (end, final) = last changes
            found <- settingsAt 44100 (440, 1) (concat [[(at, FilterCutoff, coreAsks bright value), (at, InstrumentLevel, coreAsks loud value)] | (at, value) <- changes])
                [end + 2204, end + 2205, end + 9000]
            drop 1 found `shouldBe` replicate 2 (coreAsks bright final, coreAsks loud final)
            -- Where it is on the way depends only on where the last move began.
            let few = take 300 changes
                frames = [0 .. fst (last few) + 3000]
            actual <- settingsAt 44100 (440, 1) [(at, InstrumentLevel, coreAsks loud value) | (at, value) <- few] frames
            take 1 (filter (\(a, b) -> abs (a - b) > 1e-12) (zip (map snd actual) (course 44100 InstrumentLevel 1 [(at, asks loud value) | (at, value) <- few]))) `shouldBe` []

    describe "render" $ do
        let verdict rate patch = either (\(RenderError message) -> message) (const "") <$>
                render (settings rate) (Music [seat patch Nothing] [] [] (MusicBus Nothing Nothing Nothing 1 1)) noEffects [1]
            asEffect patch = either (\(RenderError message) -> message) (const "") <$>
                render (settings 48000) (Music [] [] [] (MusicBus Nothing Nothing Nothing 1 1)) (Effects [effectOf patch 69 100 10] [] 1) [1]
            open = filtered (LadderFilter 240 0 still 0 0) tone
            accepts rate controls = verdict rate (controlled controls open) >>= (`shouldBe` "")
            refuses rate controls name = do
                verdict rate (controlled controls open) >>= (`shouldSatisfy` isPrefixOf name)
                when (rate == 48000) $ asEffect (controlled controls open) >>= (`shouldSatisfy` isPrefixOf name)

        it "accepts exactly the documented controllers and ends" $ do
            forM_ [0, 127] $ \controller -> accepts 48000 [Control controller InstrumentLevel 0 1]
            forM_ [-1, 128, minBound, maxBound] $ \controller -> refuses 48000 [Control controller InstrumentLevel 0 1] "controlNumber"
            forM_ [(0, 1), (1, 0), (0.5, 0.5)] $ \(from, to) -> accepts 48000 [loudness from to]
            forM_ [(20, 20000), (20000, 20), (99, 99)] $ \(from, to) -> accepts 48000 [brightness from to]
            forM_ (below 0 : above 1 : notFinite) $ \value -> do
                refuses 48000 [loudness value 1] "controlFrom"
                refuses 48000 [loudness 1 value] "controlTo"
            forM_ (below 20 : above 20000 : notFinite) $ \value -> do
                refuses 48000 [brightness value 100] "controlFrom"
                refuses 48000 [brightness 100 value] "controlTo"

        it "refuses a cutoff at half the sample rate, at either end" $ do
            forM_ [(100, below 16000), (below 16000, 100)] $ \(from, to) -> accepts 32000 [brightness from to]
            refuses 32000 [brightness 100 16000] "controlTo (Nyquist)"
            refuses 32000 [brightness 16000 100] "controlFrom (Nyquist)"

        it "refuses a controller or a setting that comes twice, and a cutoff without a filter" $ do
            accepts 48000 [brightness 100 200, loudness 0 1]
            accepts 48000 [loudness 0 1, brightness 100 200]
            refuses 48000 [loudness 0 1, loudness 0 1] "controlNumber"
            refuses 48000 [Control 5 InstrumentLevel 0 1, Control 5 FilterCutoff 100 200] "controlNumber"
            refuses 48000 [Control 5 InstrumentLevel 0 1, Control 6 FilterCutoff 100 200, Control 5 InstrumentLevel 0 1] "controlNumber"
            refuses 48000 [Control 5 InstrumentLevel 0 1, Control 6 InstrumentLevel 0 1] "controlSetting"
            refuses 48000 [Control 5 FilterCutoff 100 200, loudness 0 1, Control 6 FilterCutoff 100 200] "controlSetting"
            verdict 48000 (controlled [brightness 100 200] tone) >>= (`shouldSatisfy` isPrefixOf "controlSetting")
            verdict 48000 (controlled [loudness 0 1] tone) >>= (`shouldBe` "")
