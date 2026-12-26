module Ranges (spec) where

import Akous
import Control.Monad (forM_)
import Data.List (isInfixOf, sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Mono hiding (spec)
import Strikes (Strike (..), effectOf, striking)
import Test.Hspec

recorded :: [Sample] -> Instrument
recorded parts = (sampled [0] []) {instrumentSamples = parts}

-- Key 69 as recorded, on one lane in the middle.
covering :: Bool -> (Int, Int) -> (Int, Int) -> [Recording] -> Sample
covering follow keys velocities = Sample 69 follow keys velocities 1 [0] Nothing

panned :: Double -> Instrument -> Instrument
panned pan patch = patch {instrumentPan = pan}

-- A range, what is in it and what is not.
ranges :: [((Int, Int), [Int], [Int])]
ranges =
    [ ((0, 0), [0], [1, 2, 126, 127]), ((127, 127), [127], [0, 1, 125, 126]), ((69, 69), [69], [0, 68, 70, 127])
    , ((0, 127), [0, 1, 64, 126, 127], []), ((28, 50), [28, 29, 49, 50], [0, 27, 51, 127])
    , ((0, 5), [0, 1, 4, 5], [6, 127]), ((90, 127), [90, 91, 126, 127], [0, 89]), ((1, 126), [1, 126], [0, 127]) ]

-- The same list, begun at another place.
rotate :: Int -> [a] -> [a]
rotate count list = take (length list) (drop (count `mod` length list) (cycle list))

-- Members of a list, chosen by numbers that depend only on a seed and a place.
pick :: Int -> Int -> [a] -> [a]
pick seed place list = [list !! (number `mod` length list) | number <- drop (1000 * place) (randoms seed)]

-- The same note as an effect, with its hold in frames at 48 kHz.
struckBy :: Word64 -> Event -> [Strike]
struckBy hold (Event frame instrument (NoteOn key velocity)) =
    [Strike frame instrument key velocity 1 0 (fromIntegral hold * 1000 / 48000)]
struckBy _ _ = []

spec :: Spec
spec = do
    -- A velocity of zero is silent, so a note is also known by the voice it takes.
    it "play a note at each end of a range and none just outside it, by key and by velocity" $
        forM_ [(range, follow, byKey) | range <- ranges, follow <- [False, True], byKey <- [True, False]] $
            \((range, inside, outside), follow, byKey) -> do
                let part | byKey = covering follow range (0, 127)
                         | otherwise = covering follow (69, 69) range
                    patch = panned (-1) (recorded [part [constant 48000 0.5]])
                    other = panned 1 (recorded [covering False (69, 69) (0, 127) [constant 48000 0.25]])
                    one = (settings 48000) {voiceCount = 1, effectVoiceCount = 1}
                forM_ (map ((,) True) inside ++ map ((,) False) outside) $ \(plays, value) -> do
                    let (key, velocity) = if byKey then (value, 100) else (69, value)
                    -- It takes the only voice from another note.
                    output <- played one [patch, other] [on 0 2 69 127, on 100 1 key velocity] 110
                    (value, sidesFrom 97 output) `shouldBe` (value, (False, True))
                    (value, sidesFrom 100 output) `shouldBe` (value, (plays && velocity > 0, not plays))
                    -- As an effect it leaves no voice for a later one.
                    if plays
                        then do
                            (struckOutput, skipped) <- struck one [patch, other] [Strike 0 1 key velocity 1 0 1000, Strike 10 2 69 127 1 0 1000] 20
                            (value, sidesFrom 0 struckOutput) `shouldBe` (value, (velocity > 0, False))
                            (value, sidesFrom 10 struckOutput, skipped) `shouldBe` (value, (velocity > 0, False), 1)
                        -- An effect must have a source.
                        else do
                            result <- render one (Music [] [] [] defaultMusicBus) (Effects [effectOf patch key velocity 10] [] 1) [1]
                            (value, either show (const "") result) `shouldSatisfy` isInfixOf "effectInstruments (no source" . snd

    it "play as recorded on every key they cover if they do not follow pitch, whatever their own key is" $
        forM_ [(rate, own) | rate <- [44100, 48000, 96000], own <- [0, 50, 61, 127]] $ \(rate, own) -> do
            let recording = grit rate 300
                patch = recorded [Sample own False (60, 63) (0, 127) 1 [0] Nothing [recording]]
                expected = concat [[x, x] | x <- replicate 5 0 ++ Vector.toList (recordingAudio recording) ++ replicate 20 0]
            forM_ [59 .. 64] $ \key -> do
                let wanted = if key >= 60 && key <= 63 then expected else map (const 0) expected
                played (settings rate) [patch] [on 5 1 key 127] 325 >>= (`shouldBe` wanted)
                struck (settings rate) [patch] [Strike 5 1 key 127 1 0 1000] 325 >>= (`shouldBe` (wanted, 0))

    it "are transposed from their own key if they follow pitch, whether it is below, within or above the range" $
        forM_ [(rate, own) | rate <- [44100, 48000], own <- [0, 40, 60, 62, 64, 80, 127]] $ \(rate, own) -> do
            let sample keys = recorded [Sample own True keys (0, 127) 1 [-0.5, 0.5] Nothing [grit 48000 3000, grit 44100 2000]]
            forM_ [59 .. 65] $ \key -> do
                let notes = [on 3 1 key 127, on 200 1 key 90]
                    triggers = concatMap (struckBy 700) notes
                whole <- played (settings rate) [sample (0, 127)] notes 900
                any (/= 0) whole `shouldBe` True
                let wanted = if key >= 60 && key <= 64 then whole else map (const 0) whole
                played (settings rate) [sample (60, 64)] notes 900 >>= (`shouldBe` wanted)
                everywhere <- struck (settings rate) [sample (0, 127)] triggers 900
                struck (settings rate) [sample (60, 64)] triggers 900
                    >>= (`shouldBe` if key >= 60 && key <= 64 then everywhere else (wanted, 0))

    it "add up where their ranges overlap, together with oscillators and noise" $ do
        let low = Sample 60 False (50, 70) (0, 90) 0.5 [-0.6] Nothing [grit 48000 500, grit 48000 400]
            high = Sample 64 True (65, 80) (60, 127) 0.4 [0.3, 0.9] Nothing [grit 44100 700, grit 48000 600]
            synthesized = tone {noises = [Noise White 0.05], instrumentLevel = 0.5}
            with parts = synthesized {oscillators = [], noises = [], instrumentSamples = parts}
            notes = [on (150 * n) 1 key velocity | (n, (key, velocity)) <- zip [0 ..] [(key, velocity) | key <- [49, 50, 64, 65, 70, 71, 80, 81], velocity <- [59, 60, 90, 91]]]
            triggers = concatMap (struckBy 400) notes
            sumsTo parts whole = do
                waves <- mapM (\patch -> played (settings 48000) [patch] notes 5500) parts
                played (settings 48000) [whole] notes 5500 >>= (`near` mixed 5500 waves)
                hits <- mapM (\patch -> fst <$> struck (settings 48000) [patch] triggers 5500) parts
                struck (settings 48000) [whole] triggers 5500 >>= (`near` mixed 5500 hits) . fst
        sumsTo [with [low], with [high]] (with [low, high])
        sumsTo [with [low], with [high], synthesized] synthesized {instrumentSamples = [low, high]}

    it "render as the sum of what each sample plays for each note, for any ranges, takes and lanes" $
        forM_ [1 .. 40] $ \seed -> do
            let ends place = [(min a b, max a b) | (a, b) <- pairs (pick seed place [0, 30, 60, 64, 69, 70, 100, 127])]
                parts = take 4
                    [ Sample own follow keys velocities 1 lanes Nothing (take takes [grit 48000 700, grit 44100 300, grit 48000 450])
                    | ((own, follow), ((keys, velocities), (lanes, takes))) <- zip (zip (pick seed 0 [57, 64, 69, 76]) (pick seed 1 [False, True]))
                        (zip (zip (ends 2) (ends 3)) (zip (pick seed 4 [[0], [-0.7, 0.4], [1, 0, -1]]) (pick seed 5 [1, 2, 3]))) ]
                notes = take 12 (zip3 [0, 60 ..] (pick seed 6 [60, 64, 69, 69, 70, 71]) (pick seed 7 [0, 1, 30, 63, 64, 65, 100, 127]))
                quiet samples' = (recorded samples') {instrumentLevel = 0.03}
                event (frame, key, velocity) = on frame 1 key velocity
                -- One sample on every key and velocity, for one note, from the take that is next.
                aloneBy alike = [ (note, sample {sampleKeys = (0, 127), sampleVelocities = (0, 127), sampleTakes = rotate turn (sampleTakes sample)})
                        | sample <- parts, (n, note) <- zip [0 ..] notes, covers sample note
                        , let turn = length [() | earlier <- take n notes, alike earlier note, covers sample earlier] ]
                alone = aloneBy (\(_, key, _) (_, key', _) -> key == key')
                -- Each velocity is an effect of its own, with its own turns.
                aloneInEffects = aloneBy (\(_, key, velocity) (_, key', velocity') -> (key, velocity) == (key', velocity'))
                covers sample (_, key, velocity) = within (sampleKeys sample) key && within (sampleVelocities sample) velocity
                within (lowest, highest) value = value `elem` [lowest .. highest]
            let wavesOf = mapM (\(note, sample) -> played (settings 48000) [quiet [sample]] [event note] 1600)
            waves <- wavesOf alone
            played (settings 48000) [quiet parts] (map event notes) 1600 >>= (`near` mixed 1600 waves)
            (hits, skipped) <- struck (settings 48000) [quiet parts] (concatMap (struckBy 5000 . event) notes) 1600
            wavesOf aloneInEffects >>= (hits `near`) . mixed 1600
            skipped `shouldBe` 0

    -- Four samples of the same recording, each for a quarter of the notes.
    it "choose what plays and nothing else, so level and filter still follow velocity" $ do
        let quarter keys velocities = Sample 64 True keys velocities 0.5 [-0.4, 0.7] Nothing [grit 48000 2000]
            shaped mode parts = (recorded parts)
                { ladderFilter = Just (LadderFilter 500 0.4 (Envelope 2 9 0.3 5) 1 3), amplitudeEnvelope = Envelope 2 5 0.6 9
                , instrumentDrive = 0.3, instrumentLevel = 0.3, instrumentMode = mode }
            notes = take 40 (zip3 [0, 130 ..] (pick 9 0 [55, 63, 64, 65, 66, 80]) (pick 9 1 [0, 1, 40, 79, 80, 81, 127]))
            score = sortOn eventFrame (concat [[on frame 1 key velocity, off (frame + 300) 1 key] | (frame, key, velocity) <- notes])
            triggers = concatMap (struckBy 300) score
            config = (settings 48000) {voiceCount = 3, effectVoiceCount = 3}
        forM_ [Poly, Mono] $ \mode -> do
            let whole = shaped mode [quarter (0, 127) (0, 127)]
                split = shaped mode [quarter keys velocities | keys <- [(0, 64), (65, 127)], velocities <- [(80, 127), (0, 79)]]
            expected <- played config [whole] score 6000
            any (/= 0) expected `shouldBe` True
            played config [split] score 6000 >>= \output -> (output == expected) `shouldBe` True
            hits <- struck config [whole] triggers 6000
            struck config [split] triggers 6000 >>= \output -> (output == hits) `shouldBe` True

    it "each go through their own takes in order on each key, whatever else is played there" $ do
        let soft = covering False (60, 72) (0, 63) (map (constant 48000) [0.1, 0.2, 0.3])
            hard = covering False (60, 72) (65, 127) (map (constant 48000) [0.4, 0.5])
            -- A key, a velocity and the take that is wanted. A velocity of zero uses a take
            -- that is not heard, and none covers 64.
            notes = [ (69, 100, 0.4), (69, 20, 0.1), (70, 100, 0.4), (69, 0, 0.2), (69, 64, 0), (69, 100, 0.5), (70, 20, 0.1), (69, 63, 0.3)
                    , (70, 64, 0), (69, 65, 0.4), (70, 127, 0.5), (69, 20, 0.1), (70, 63, 0.2), (69, 20, 0.2), (69, 127, 0.5), (70, 65, 0.4) ]
            score = concat [[on (100 * n) 1 key velocity, off (100 * n + 90) 1 key] | (n, (key, velocity, _)) <- zip [0 ..] notes]
            heard output = [fst (pairs output !! (100 * n + 50)) | n <- [0 .. length notes - 1]]
            wanted = [value * fromIntegral velocity / 127 | (_, velocity, value) <- notes]
        played (settings 48000) [recorded [soft, hard]] score 1600 >>= (`near` wanted) . heard
        (output, skipped) <- struck (settings 48000) [recorded [soft, hard]] (concatMap (struckBy 90) score) 1600
        -- As effects each key and velocity has takes of its own.
        let own n (key, velocity, _) = fromIntegral velocity / 127 * turns !! length [() | (key', velocity', _) <- take n notes, (key', velocity') == (key, velocity)]
              where turns | velocity < 64 = cycle [0.1, 0.2, 0.3]
                          | velocity > 64 = cycle [0.4, 0.5]
                          | otherwise = repeat 0
        heard output `near` zipWith own [0 ..] notes
        skipped `shouldBe` 0

    describe "leave a note that only its velocity keeps from a source" $ do
        let loud = recorded [covering False (69, 69) (64, 127) [grit 48000 3000, constant 48000 0.2]]
            -- A note-off that ends nothing keeps the places of the notes after it, and so their noise.
            unplayed frame = off frame 1 1

        it "without a voice when the music has none free" $ do
            let patches = [loud, hiss, tone]
                run velocity = played (settings 48000) {voiceCount = 3} patches (score (on 500 1 69 velocity))
                score extra = [on 0 3 69 127, on 0 1 69 100, on 10 2 69 100, off 400 2 69, extra, on 900 2 60 100, on 1000 1 69 100]
            expected <- played (settings 48000) {voiceCount = 3} patches (score (unplayed 500)) 2000
            forM_ [0, 1, 63] $ \velocity -> run velocity 2000 >>= \output -> (output == expected) `shouldBe` True
            run 64 2000 >>= \output -> (output == expected) `shouldBe` False

        it "without cutting a note of a mono instrument" $ do
            let run extra = played (settings 48000) [mono loud, hiss] [on 0 1 69 100, extra, on 600 2 69 100, on 1500 1 69 100] 2000
            expected <- run (unplayed 500)
            forM_ [0, 63] $ \velocity -> run (on 500 1 69 velocity) >>= \output -> (output == expected) `shouldBe` True
            run (on 500 1 69 64) >>= \output -> (output == expected) `shouldBe` False

        it "out of the level that a mono note is judged by in its first 25 ms" $ do
            -- Its loudest part comes after the cut that the second note would make.
            let spike = Recording 8000 (Vector.generate 4000 (\n -> if n == 100 then 0.9 else 0.03))
                fading patch = patch {amplitudeEnvelope = Envelope 0 0 1 1e7}
                left' = mono (fading (panned (-1) (recorded [covering False (69, 69) (64, 127) [spike]])))
                right = fading (panned 1 (recorded [covering False (69, 69) (0, 127) [constant 8000 0.1]]))
            output <- played (settings 8000) {voiceCount = 2} [left', right, tone {instrumentLevel = 0}]
                [on 0 1 69 127, on 0 2 69 127, off 1 2 69, on 10 1 69 63, off 40 1 69, on 60 3 69 127] 100
            sidesFrom 60 output `shouldBe` (True, False)

        it "to take its own note-off, in the order the notes began" $ do
            let patch = loud {amplitudeEnvelope = Envelope 1 2 0.8 3}
                run events = played (settings 48000) [patch] events 1000
                offs = [off 300 1 69, off 600 1 69]
                same actual expected = do
                    wanted <- run expected
                    any (/= 0) wanted `shouldBe` True
                    run actual >>= (`shouldBe` wanted)
            forM_ [0, 1, 63] $ \velocity -> do
                ([on 0 1 69 100, on 100 1 69 velocity] ++ offs) `same` [on 0 1 69 100, off 300 1 69]
                ([on 0 1 69 velocity, on 100 1 69 100] ++ offs) `same` [on 100 1 69 100, off 600 1 69]
                ([on 0 1 69 velocity, on 0 1 69 100] ++ offs) `same` [on 0 1 69 100, off 600 1 69]

    it "render the same at any block size" $ do
        let follows = Sample 60 True (50, 75) (0, 80) 0.6 [-0.7, 0.7] Nothing [grit 48000 3000, grit 44100 2000, grit 48000 900]
            fixed = Sample 90 False (60, 90) (50, 127) 0.5 [0] Nothing [grit 96000 4000, grit 48000 1500]
            patch = (recorded [follows, fixed]) { ladderFilter = Just (LadderFilter 900 0.4 (Envelope 1 30 0.2 10) 2 1)
                                                , amplitudeEnvelope = Envelope 1 40 0.5 20, instrumentDrive = 0.3 }
            group = Group (Just 0.3) (Just (Compressor (-24) 4 5 100)) (Just (Reverb 0.3 0.5))
            events = sortOn eventFrame (concat
                [ [on (97 * n) channel key velocity, off (97 * n + 330) channel key]
                | (n, r) <- zip [0 .. 80] (pairs (randoms 3)), let channel = 1 + fromIntegral n `mod` 2
                , let key = 45 + fst r `mod` 50, let velocity = snd r `mod` 128 ])
            score = Music [seat patch (Just 1), seat (mono patch) Nothing] [group] events defaultMusicBus
            effects = striking [patch, mono patch] [Strike (71 * n) (1 + fst r `mod` 2) (45 + snd r `mod` 50) (snd r `div` 50 `mod` 128) 0.2 0 4
                                                  | (n, r) <- zip [0 .. 110] (pairs (randoms 4))] 1
            run = perform (settings 48000) {voiceCount = 4, effectVoiceCount = 2} score effects
        whole <- run [8200]
        fst whole `shouldSatisfy` any (/= 0)
        forM_ [1, 7, 64, 4096] $ \size -> do
            split <- run (blocksOf size 8200)
            (split == whole) `shouldBe` True
