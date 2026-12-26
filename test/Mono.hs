module Mono
    ( spec, settings, perform, played, struck, near, tone, hiss, mono, sampled, grit, constant, on, off, mixed
    , randoms, pairs, sidesFrom, blocksOf, seat, cutsChannels, noEffects
    ) where

import Akous
import Control.Monad (forM, forM_)
import Data.Bits (shiftR, xor)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Strikes (Strike (..), sourced, striking)
import Test.Hspec hiding (before)

-- A channel that only adds an instrument to a group, if any.
seat :: Instrument -> Maybe Int -> Channel
seat patch group = Channel patch group 1 0 Nothing

settings :: Int -> RenderSettings
settings rate = RenderSettings rate 64 64 5

music :: [Instrument] -> [Event] -> Music
music patches events = Music [seat patch Nothing | patch <- patches] [] events (MusicBus Nothing Nothing Nothing 1 1)

noEffects :: Effects
noEffects = Effects [] [] 1

-- The samples, and the number of effects skipped.
perform :: RenderSettings -> Music -> Effects -> [Int] -> IO ([Float], Word64)
perform config score effects blocks = do
    rendering <- render config score effects blocks >>= either (fail . show) pure
    -- What reaches full scale would hide a difference.
    outputClamped rendering `shouldBe` False
    output <- audioSamples (renderedAudio rendering)
    pure (output, skippedEffects rendering)

played :: RenderSettings -> [Instrument] -> [Event] -> Int -> IO [Float]
played config patches events frames = fst <$> perform config (music patches events) noEffects [frames]

struck :: RenderSettings -> [Instrument] -> [Strike] -> Int -> IO ([Float], Word64)
struck config patches triggers frames = perform config (music [] []) (striking patches triggers 1) [frames]

near :: [Float] -> [Float] -> Expectation
near actual expected = do
    length actual `shouldBe` length expected
    take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] actual expected, not (abs (a - b) < 1e-6)] `shouldBe` []

flat :: Envelope
flat = Envelope 0 0 1 0

tone, hiss :: Instrument
tone = Instrument [Oscillator Sine 8 0 0.3 (-0.4)] [] [] Nothing flat 0 1 0 Poly [] []
hiss = tone {oscillators = [], noises = [Noise White 0.2, Noise Pink 0.1]}

mono, poly :: Instrument -> Instrument
mono patch = patch {instrumentMode = Mono}
poly patch = patch {instrumentMode = Poly}

-- Plays samples on key 69 only.
sampled :: [Double] -> [Recording] -> Instrument
sampled pans takes = tone {oscillators = [], instrumentSamples = [Sample 69 False (69, 69) (0, 127) 1 pans Nothing takes]}

grit :: Int -> Int -> Recording
grit rate frames = Recording rate (Vector.generate frames
    (\i -> fromIntegral ((i * i * 7919 + i * 104729) `mod` 65537) / 131072 - 0.25))

constant :: Int -> Float -> Recording
constant rate value = Recording rate (Vector.replicate 20000 value)

on :: Word64 -> Int -> Int -> Int -> Event
on frame channel key velocity = Event frame channel (NoteOn key velocity)

off :: Word64 -> Int -> Int -> Event
off frame channel key = Event frame channel (NoteOff key)

-- What a cut at a frame multiplies each stereo sample by.
cutLine :: Int -> Word64 -> [Float]
cutLine rate cut =
    [ realToFrac (max 0 (min 1 (1 - (frame - fromIntegral cut) * 200 / fromIntegral rate)) :: Double)
    | frame <- [0 ..], _ <- [(), ()] ]

-- Every note of a list by itself, in a poly instrument, times the line of its
-- first cut. The other notes are silent but still there, so that each has its own
-- noise and takes. Given for each note: its start, what it cuts, if anything, and
-- whether its instrument has a source for its key.
data Part = Part { partStart :: Word64, partCuts :: Maybe Cuts, partSounds :: Bool }

-- The notes of one instrument, or those with one choke number.
data Cuts = Own Int | Choke Int deriving Eq

cutsOf :: Int -> Channel -> Maybe Cuts
cutsOf place channel = case channelChoke channel of
    Just number -> Just (Choke number)
    Nothing | instrumentMode (channelInstrument channel) == Mono -> Just (Own place)
            | otherwise -> Nothing

cutParts :: Int -> [Part] -> [[Float]] -> [[Float]]
cutParts rate parts = zipWith3 cut [1 ..] parts
  where
    cut n part wave = case listToMaybe [ partStart later | Just _ <- [partCuts part], later <- drop n parts
                                       , partCuts later == partCuts part, partSounds later ] of
        Nothing -> wave
        Just frame | frame == partStart part -> map (const 0) wave
                   | otherwise -> zipWith (*) wave (cutLine rate frame)

mixed :: Int -> [[Float]] -> [Float]
mixed frames = foldl (zipWith (+)) (replicate (2 * frames) 0)

sounds :: Instrument -> Int -> Bool
sounds patch key = not (null (oscillators patch) && null (noises patch))
    || or [key >= fst (sampleKeys s) && key <= snd (sampleKeys s) | s <- instrumentSamples patch]

-- Music renders as the sum of its notes, each cut as it should be.
cutsMusic :: Int -> [Instrument] -> [Event] -> Int -> Expectation
cutsMusic rate patches = cutsChannels rate [seat patch Nothing | patch <- patches]

cutsChannels :: Int -> [Channel] -> [Event] -> Int -> Expectation
cutsChannels rate channels events frames = do
    actual <- playing channels events
    waves <- forM notes $ \(n, _) -> playing uncut (map (only n) numbered)
    actual `near` mixed frames (cutParts rate [part | (_, part) <- notes] waves)
  where
    playing seats scene = fst <$> perform (settings rate) (music [] scene) {musicChannels = seats} noEffects [frames]
    uncut = [channel {channelInstrument = poly (channelInstrument channel), channelChoke = Nothing} | channel <- channels]
    numbered = zip [0 :: Int ..] events
    notes = [ (n, Part frame (cutsOf place channel) (sounds (channelInstrument channel) key))
            | (n, Event frame place (NoteOn key _)) <- numbered, let channel = channels !! (place - 1) ]
    only n (i, event) = case eventAction event of
        NoteOn key _ | i /= n -> event {eventAction = NoteOn key 0}
        _ -> event

cutsEffects :: Int -> [Instrument] -> [Strike] -> Int -> Expectation
cutsEffects rate patches every frames = do
    (actual, skipped) <- struck (settings rate) patches triggers frames
    skipped `shouldBe` 0
    waves <- forM [0 .. length triggers - 1] $ \n -> fst <$> struck (settings rate) (map poly patches)
        [if i == n then t else t {strikeLevel = 0} | (i, t) <- zip [0 ..] triggers] frames
    actual `near` mixed frames (cutParts rate
        [ Part (strikeFrame t) (if instrumentMode patch == Mono then Just (Own (effect t)) else Nothing) True
        | t <- triggers, let patch = patches !! (strikeInstrument t - 1) ] waves)
  where
    triggers = [t | t <- every, sourced (patches !! (strikeInstrument t - 1)) (strikeKey t) (strikeVelocity t)]
    -- An instrument has one hold time and velocity here, so each of its keys is one effect.
    effect t = 128 * strikeInstrument t + strikeKey t

-- Numbers that depend only on a seed.
randoms :: Int -> [Int]
randoms seed = [fromIntegral (mix (fromIntegral seed * 1000003 + n) `shiftR` 33) | n <- [1 ..]]
  where
    mix :: Word64 -> Word64
    mix z0 = let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
                 z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
             in z2 `xor` (z2 `shiftR` 31)

pairs :: [a] -> [(a, a)]
pairs (l : r : rest) = (l, r) : pairs rest
pairs _ = []

-- Whether the left and the right sound in the three frames from the given one.
sidesFrom :: Word64 -> [Float] -> (Bool, Bool)
sidesFrom frame output = (any ((/= 0) . fst) heard, any ((/= 0) . snd) heard)
  where heard = take 3 (drop (fromIntegral frame) (pairs output))

blocksOf :: Int -> Int -> [Int]
blocksOf size total = replicate (total `div` size) size ++ [total `mod` size | total `mod` size > 0]

drive :: Float -> Float -> Float
drive amount x = x + amount * (tanh (x * (1 + 9 * amount)) - x)

spec :: Spec
spec = do
    -- The new note is silent, so only the one it cuts is heard.
    it "fade a cut note to nothing in 5 ms, on top of its own envelope and filter" $
        forM_ [44100, 48000, 96000] $ \rate -> do
            let ms x = round (x * fromIntegral rate / 1000 :: Double)
                moving = Just (LadderFilter 900 0.3 (Envelope 3 20 0.5 9) 2 1)
                sources = [ tone, hiss, sampled [-0.6, 0.3] [grit rate 9000, grit rate 8000]
                          , sampled [0] [grit 32000 9000], tone {ladderFilter = moving}, hiss {ladderFilter = moving} ]
                cut = ms 30.3
                states = [ (flat, []), (Envelope 60 0 1 0, []), (Envelope 2 80 0.2 0, [])
                         , (Envelope 0 0 1 50, [off (ms 20.1) 1 69]), (Envelope 60 0 1 50, [off (ms 20.1) 1 69]) ]
            forM_ [(patch, state) | patch <- sources, state <- states] $ \(patch, (envelope, release)) -> do
                let shaped = patch {amplitudeEnvelope = envelope}
                    before = on 11 1 69 100 : release
                    frames = fromIntegral cut + rate `div` 100
                whole <- played (settings rate) [shaped] before frames
                actual <- played (settings rate) [mono shaped] (before ++ [on cut 1 69 0]) frames
                any (/= 0) (drop (2 * fromIntegral cut) whole) `shouldBe` True
                actual `near` zipWith (*) whole (cutLine rate cut)

    it "start each note afresh, and never bring back one that was cut" $
        forM_ [44100, 48000, 96000] $ \rate -> do
            let voice release = mono tone {amplitudeEnvelope = Envelope 2 5 0.5 release, instrumentLevel = 0.5}
                n = fromIntegral (rate `div` 200) :: Word64
                a = on 10 1 69
                b = on 1000 1 76
                scenes =
                    -- Overlapping, touching in either order, apart, and one inside the other.
                    [ [a 100, b 90, off 1500 1 69, off 2000 1 76], [a 100, off 1000 1 69, b 90, off 2000 1 76]
                    , [a 100, b 90, off 1000 1 69, off 2000 1 76], [a 100, off 900 1 69, b 90, off 2000 1 76]
                    , [a 100, b 90, off 1400 1 76, off 2400 1 69]
                    -- The same key again.
                    , [a 100, on 1000 1 69 90, off 1500 1 69, off 2000 1 69], [a 100, on 1000 1 69 90]
                    -- Several cuts within 5 ms.
                    , [a 100, b 90, on 1050 1 72 80, on 1051 1 81 70, on (999 + n) 1 60 60], [a 100, b 90, on 1100 1 69 80, off 1120 1 69, off 1150 1 76]
                    -- A note-off during the cut, at its last frames and after it.
                    , [a 100, b 90, off 1001 1 69], [a 100, b 90, off (999 + n) 1 69], [a 100, b 90, off (1002 + n) 1 69] ]
            -- The shorter releases end within the cut.
            forM_ [(scene, release) | scene <- scenes, release <- [0, 0.7, 30]] $ \(scene, release) ->
                cutsMusic rate [voice release] scene 2600

    it "are cut as they should be in any order of notes, whatever plays beside them" $
        forM_ [1 .. 60] $ \seed -> do
            let rate = [44100, 48000, 96000, 11025] !! (seed `mod` 4)
                pick numbers list = [list !! (number `mod` length list) | number <- numbers]
                next k = drop (1000 * k) (randoms seed)
                frames' = pick (next 0) [0, 37, 100, 101, 150, 240, 241, 340, 341, 600, 900]
                channels = pick (next 1) [1, 1, 1, 2, 3, 3, 4]
                keys = pick (next 2) [69, 69, 70]
                lengths = pick (next 3) [0, 1, 50, 200, 240, 500, 5000]
                notes = take 9 (zip (zip frames' channels) (zip keys lengths))
                scene = sortOn eventFrame (concat
                    [[on f c k 100, off (f + l) c k] | ((f, c), (k, l)) <- notes])
                swept = tone { ladderFilter = Just (LadderFilter 700 0.4 (Envelope 1 9 0.3 4) 3 0)
                             , amplitudeEnvelope = Envelope 3 4 0.6 (pick (next 4) [0, 2, 40] !! 0), instrumentLevel = 0.2 }
                recorded = (sampled [-1, 0.5] [grit rate 700, grit rate 300, grit 48000 5000])
                    {amplitudeEnvelope = Envelope 0 0 1 6, instrumentLevel = 0.3}
                patches = [mono swept, mono swept, mono recorded, hiss {instrumentLevel = 0.2}]
            cutsMusic rate patches scene 1600
            cutsEffects rate patches [Strike f c k 100 1 0 (fromIntegral (lengths !! c) * 1000 / fromIntegral rate)
                                     | ((f, c), (k, _)) <- sortOn (fst . fst) notes] 1600

    it "are not cut by a key that has no source, by another channel or by an effect" $ do
        let patch = mono (sampled [0] [grit 48000 9000, constant 48000 0.2]) {instrumentLevel = 0.4}
            uncut = [on 0 1 69 127, on 300 1 70 127, on 300 2 69 127, off 900 1 70]
            config = settings 48000
        whole <- played config [patch] [on 0 1 69 127] 2000
        played config [patch] [on 0 1 69 127, on 300 1 70 127, on 400 1 68 127] 2000 >>= (`near` whole)
        cutsMusic 48000 [patch, patch] uncut 2000
        beside <- played config [patch] [on 300 1 69 127] 2000
        played config [patch, patch] uncut 2000 >>= (`near` zipWith (+) whole beside)
        (effect, _) <- struck config [patch] [Strike 300 1 69 127 1 0 20] 2000
        (both, _) <- perform config (music [patch] [on 0 1 69 127, on 600 1 69 127]) (striking [patch] [Strike 300 1 69 127 1 0 20] 1) [2000]
        later <- played config [patch] [on 0 1 69 127, on 600 1 69 127] 2000
        both `near` zipWith (+) later effect

    it "sound only the last of several notes that start at one frame, and use a take for each" $ do
        let patch = mono (sampled [0] [constant 48000 value | value <- [0.1, 0.2, 0.3, 0.4, 0.5]])
            starts = [0, 1000, 1000, 1000, 2000]
            wanted = [0.1, 0.4, 0.5]
            values output = [fst (pairs output !! place) | place <- [999, 1300, 2300]]
        output <- played (settings 48000) [patch] [on frame 1 69 127 | frame <- starts] 2400
        values output `near` wanted
        (effects, skipped) <- struck (settings 48000) [patch] [Strike frame 1 69 127 1 0 100 | frame <- starts] 2400
        skipped `shouldBe` 0
        effects `near` output
        -- Only the first of them cut the note before, and none of them was ever heard.
        map (fst . (pairs output !!)) [1000, 1120, 1239] `near` [0.1 + 0.4, 0.05 + 0.4, 0.1 / 240 + 0.4]

    it "take the only voice of the music at once" $ do
        let patch = tone {amplitudeEnvelope = Envelope 1 0 1 10}
            events = [on 0 1 69 127, on 500 1 72 100, on 700 1 60 90, on 700 1 64 80, off 900 1 64]
            config = (settings 48000) {voiceCount = 1}
        actual <- played config [mono patch] events 1800
        drop 1000 actual `shouldSatisfy` any (/= 0)
        played config [patch] events 1800 >>= (actual `shouldBe`)

    it "start several effects at one frame with one voice free, and skip them with none" $ do
        let patch = mono (sampled [-1] [constant 48000 value | value <- [0.1, 0.2, 0.3, 0.4, 0.5]])
            other = sampled [1] [constant 48000 0.25]
            burst = replicate 3 (1000, 1)
            run voices hold triggers places = do
                (output, skipped) <- struck (settings 48000) {effectVoiceCount = voices} [patch, other]
                    [Strike frame instrument 69 127 1 0 hold | (frame, instrument) <- triggers] 6000
                pure (map (pairs output !!) places, skipped)
            left' values = [(value, 0) | value <- values]
        -- Three for one free voice, beside another instrument and beside an earlier note.
        run 2 100 ((0, 2) : burst) [999, 1000, 1300] >>= (`shouldBe` ([(0, 0.25), (0.3, 0.25), (0.3, 0.25)], 0))
        run 2 100 ((0, 1) : burst) [999, 1300] >>= (`shouldBe` (left' [0.1, 0.4], 0))
        run 1 100 (burst ++ [(5900, 1)]) [1000, 1300, 5900] >>= (`shouldBe` (left' [0.3, 0.3, 0.4], 0))
        -- With none free nothing is cut and no take is used.
        run 2 50 ([(0, 1), (0, 2)] ++ burst ++ [(3000, 1)]) [1000, 1300, 2399, 3000]
            >>= (`shouldBe` ([(0.1, 0.25), (0.1, 0.25), (0.1, 0.25), (0.2, 0)], 3))
        run 1 50 ([(0, 1)] ++ burst ++ [(3000, 1)]) [1300, 2399, 3000] >>= (`shouldBe` (left' [0.1, 0.1, 0.2], 3))
        -- Another instrument gets no voice from it, and keeps its own.
        run 1 100 [(1000, 1), (1000, 2), (1000, 1)] [1000, 1300] >>= (`shouldBe` (left' [0.2, 0.2], 1))
        run 1 100 [(1000, 2), (1000, 1), (1000, 1)] [1000, 1300] >>= (`shouldBe` ([(0, 0.25), (0, 0.25)], 2))

    it "free the voice of a cut note at the first whole frame after 5 ms" $
        forM_ [(44100, 221), (48000, 240), (96000, 480), (11025, 56), (8000, 40), (201, 2), (200, 1), (100, 1), (1, 1)] $ \(rate, frames) -> do
            let patch = mono (sampled [0] [constant rate 0.5])
                strike frame instrument = Strike frame instrument 69 127 0.4 0 1e6
                run at = snd <$> struck (settings rate) {effectVoiceCount = 2} [patch, patch]
                    [strike 0 1, strike 700 1, strike (700 + at) 2] 1500
            run (frames - 1) >>= (`shouldBe` 1)
            run frames >>= (`shouldBe` 0)
            -- In music, a new note takes the voice of a quieter one until then.
            let faint = (sampled [1] [constant rate 0.0002]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
                loud = patch {instrumentPan = -1}
                silent = sampled [0] [constant rate 0]
                note at = sidesFrom (700 + at) <$> played (settings rate) {voiceCount = 3} [loud, faint, silent]
                    [on 0 1 69 127, on 0 2 69 127, off 1 2 69, on 700 1 69 0, on (700 + at) 3 69 127] 1500
            snd <$> note frames >>= (`shouldBe` True)
            if frames == 1 then pure () else snd <$> note (frames - 1) >>= (`shouldBe` False)

    it "cut before the drive, of a whole instrument in music and of each effect by itself" $ do
        let patch = tone {instrumentLevel = 0.6, instrumentPan = 0.2, amplitudeEnvelope = Envelope 1 0 1 10}
            driven = mono patch {instrumentDrive = 0.7}
            clean = patch {instrumentLevel = 1, instrumentPan = 0}
            output wave = zipWith (*) (map (drive 0.7) wave) (cycle [0.6 * 0.8, 0.6])
            notes a b = [on 0 1 69 a, on 700 1 76 b]
        first <- zipWith (*) (cutLine 48000 700) <$> played (settings 48000) [clean] (notes 127 0) 1200
        second <- played (settings 48000) [clean] (notes 0 100) 1200
        played (settings 48000) [driven] (notes 127 100) 1200 >>= (`near` output (zipWith (+) first second))
        again <- played (settings 48000) [clean] [on 700 1 69 127] 1200
        struck (settings 48000) [driven] [Strike frame 1 69 127 1 0 100 | frame <- [0, 700]] 1200
            >>= (`near` zipWith (+) (output first) (output again)) . fst

    -- A cut note on the left and a released tone on the right compete, beside an
    -- older held note and the silent one that made the cut.
    let compete rate patch before cut frame gain = do
            let right = (sampled [1] [constant rate gain]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
                silent = sampled [0] [constant rate 0]
                events = sortOn eventFrame ([on 0 4 69 127, on 0 2 69 127, off 1 2 69] ++ before ++ [on cut 1 69 0, on frame 3 69 127])
            sidesFrom frame <$> played (settings rate) {voiceCount = 4} [patch {instrumentPan = -1}, right, silent, silent] events (fromIntegral frame + 10)

    it "are judged by their level as it is now, with the cut" $ do
        let patch = mono (sampled [0] [constant 8000 0.4])
            slow = patch {amplitudeEnvelope = Envelope 500 0 1 500}
            start = on 0 1 69 127
            -- A note, what happens to it before it is judged, when it is cut and its envelope then.
            cases cut =
                [ (patch, [start], const 1), (slow, [start], (/ 4000)), (patch {amplitudeEnvelope = Envelope 0 0 0.25 0}, [start], const 0.25)
                , (patch {amplitudeEnvelope = Envelope 0 0 1 500}, [start, off (cut - 20) 1 69], \frame -> 1 - (frame - (fromIntegral cut - 20)) / 4000)
                , (patch {instrumentLevel = 0.5}, [start], const 0.5) ]
        -- Within the first 25 ms, and after it.
        forM_ [(cut, age) | cut <- [40, 150, 1000], age <- [0, 1, 20, 36]] $ \(cut, age) ->
            forM_ (cases cut) $ \(note, before, envelope) -> do
                let level = 0.4 * envelope (fromIntegral (cut + age)) * (1 - fromIntegral age / 40) :: Double
                compete 8000 note before cut (cut + age) (realToFrac (0.8 * level)) >>= (`shouldBe` (True, False))
                compete 8000 note before cut (cut + age) (realToFrac (1.25 * level)) >>= (`shouldBe` (False, True))
        -- The drive comes after the cut.
        forM_ [(cut, age) | cut <- [40, 1000], age <- [20, 36]] $ \(cut, age) -> do
            let level = tanh (10 * 0.05 * (1 - fromIntegral age / 40)) :: Double
                driven = mono (sampled [0] [constant 8000 0.05]) {instrumentDrive = 1}
            compete 8000 driven [start] cut (cut + age) (realToFrac (0.9 * level)) >>= (`shouldBe` (True, False))
            compete 8000 driven [start] cut (cut + age) (realToFrac (1.1 * level)) >>= (`shouldBe` (False, True))

    it "are cut before their successor takes a voice, so it can be theirs" $ do
        let side pan value = (sampled [pan] [constant 8000 value]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
            run events = pairs <$> played (settings 8000) {voiceCount = 2} [mono (side (-1) 0.4), side 1 0.2] events 1100
        -- An older held note stays.
        held <- run [on 0 2 69 127, on 5 1 69 127, on 1000 1 69 64]
        held !! 999 `shouldBe` (0.4, 0.2)
        [fst (held !! 1000), snd (held !! 1000)] `near` [0.4 * 64 / 127, 0.2]
        -- A quieter one that is fading goes instead, and the cut note fades.
        fading <- run [on 0 2 69 127, on 5 1 69 127, off 900 2 69, on 1000 1 69 0]
        [fst (fading !! 1020), snd (fading !! 1020)] `near` [0.2, 0]

    it "are judged in their first 25 ms by the highest level they play before the cut ends" $ do
        let spike rate place = Recording rate (Vector.generate 4000 (\n -> if n == place then 0.9 else 0.03))
            struckAt release rate place = mono (sampled [0] [spike rate place]) {amplitudeEnvelope = Envelope 0 0 1 release}
            start = on 0 1 69 127
            counts patch before cut frame rate wanted = compete rate patch before cut frame 0.1 >>= (`shouldBe` (wanted, not wanted))
        -- A rate, the cut, a frame soon after it, and the first frame that is not heard.
        forM_ [(8000, 40, 60, 80), (8000, 170, 190, 200), (44100, 300, 400, 521), (96000, 300, 500, 780)] $ \(rate, cut, frame, end) ->
            forM_ [(end - 1, True), (end, False), (end + 1, False)] $ \(place, wanted) -> do
                counts (struckAt 0 rate place) [start] cut frame rate wanted
                -- A note-off that comes after the cut, or not long before it.
                counts (struckAt 1000 rate place) [start, off (fromIntegral end + 5) 1 69] cut frame rate wanted
                counts (struckAt 1000 rate place) [start, off (cut - 10) 1 69] cut frame rate wanted
        -- Its release ends within the cut.
        forM_ [(60, True), (61, False)] $ \(place, wanted) ->
            counts (struckAt 2 8000 place) [start, off 45 1 69] 40 50 8000 wanted
        -- Neither a key without a source nor a poly instrument's next note cuts it.
        forM_ [(id, 70), (poly, 69)] $ \(mode, key) -> do
            let patch = mode (struckAt 1e7 8000 100)
                right = (sampled [1] [constant 8000 0.1]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
                voices = if key == 69 then 3 else 2
            output <- played (settings 8000) {voiceCount = voices} [patch {instrumentPan = -1}, right, tone {instrumentLevel = 0}]
                [start, on 0 2 69 127, off 1 2 69, on 10 1 key 0, off 40 1 69, on 60 3 69 127] 100
            sidesFrom 60 output `shouldBe` (True, False)

    it "are judged by their first cut alone" $
        forM_ [(79, True), (80, False)] $ \(place, wanted) -> do
            let recording = Recording 8000 (Vector.generate 4000 (\n -> if n == place then 0.9 else 0.03))
                right = (sampled [1] [constant 8000 0.1]) {amplitudeEnvelope = Envelope 0 0 1 1e7}
                -- The first of the new notes takes the silent one that was cut second.
                events = [ on 0 1 69 127, on 0 2 69 127, off 1 2 69, on 40 1 69 0, on 55 1 69 0, on 60 3 69 0, on 60 3 69 0 ]
            output <- played (settings 8000) {voiceCount = 4} [mono (sampled [-1] [recording]), right, tone] events 100
            sidesFrom 60 output `shouldBe` (wanted, not wanted)

    it "render the same at any block size, with cuts in progress" $ do
        let swept = (mono tone) { ladderFilter = Just (LadderFilter 400 0.5 (Envelope 1 30 0 10) 3 1)
                                , amplitudeEnvelope = Envelope 1 40 0.4 30, instrumentDrive = 0.3 }
            recorded = mono (sampled [-0.7, 0.7] [grit 48000 5000, grit 44100 4000, grit 48000 900])
            group = Group (Just 0.3) (Just (Compressor (-24) 4 5 100)) (Just (Reverb 0.3 0.5))
            events = sortOn eventFrame (concat [ [on (97 * n) c 69 (60 + n' `mod` 60), off (97 * n + 130) c 69]
                                               | n <- [0 .. 80], let n' = fromIntegral n, let c = 1 + n' `mod` 3 ])
            score = (music [swept, recorded, hiss] events)
                {musicChannels = [seat swept (Just 1), seat recorded (Just 1), seat hiss Nothing], musicGroups = [group], musicBus = defaultMusicBus}
            effects = striking [recorded, swept] [Strike (71 * n) (1 + fromIntegral n `mod` 2) 69 100 0.2 0 4 | n <- [0 .. 110]] 1
            run voices = perform (settings 48000) {voiceCount = voices, effectVoiceCount = 3} score effects
        forM_ [3, 20] $ \voices -> do
            whole <- run voices [8200]
            fst whole `shouldSatisfy` any (/= 0)
            forM_ [1, 7, 64, 4096] $ \size -> do
                split <- run voices (blocksOf size 8200)
                (split == whole) `shouldBe` True
