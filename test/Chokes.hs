module Chokes (spec) where

import Akous
import Control.Monad (forM_)
import Data.List (sortOn)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import InstrumentFiles (above, below, notFinite)
import Mono hiding (spec)
import Strikes (Strike (..), striking)
import Test.Hspec hiding (before)

choked :: Int -> Instrument -> Channel
choked number patch = (seat patch Nothing) {channelChoke = Just number}

scoreOf :: [Channel] -> [Event] -> Music
scoreOf channels events = Music channels [] events (MusicBus Nothing Nothing Nothing 1 1)

heard :: RenderSettings -> [Channel] -> [Event] -> Int -> IO [Float]
heard config channels events frames = fst <$> perform config (scoreOf channels events) noEffects [frames]

-- Never ends by itself, and fades so slowly that it does not seem to.
lasting :: Instrument -> Instrument
lasting patch = patch {amplitudeEnvelope = Envelope 0 0 1 1e7}

-- One value on both sides, on key 69 only.
level :: Int -> Float -> Instrument
level rate value = lasting (sampled [0] [constant rate value])

drive :: Double -> Double -> Double
drive amount x = x + amount * (tanh (x * (1 + 9 * amount)) - x)

spec :: Spec
spec = do
    it "cut each other and themselves, and nothing else" $ do
        let ring = tone {amplitudeEnvelope = Envelope 1 30 0.6 20, instrumentLevel = 0.6}
            noisy = hiss {amplitudeEnvelope = Envelope 0 0 1 30}
            recorded = (sampled [-0.5, 0.5] [grit 48000 5000, grit 44100 4000]) {amplitudeEnvelope = Envelope 0 0 1 30, instrumentLevel = 0.5}
            hats = [choked 1 ring, choked 1 noisy]
            three = hats ++ [choked 1 recorded]
            scenes =
                -- The second after the first, and the first after the second.
                [ (hats, [on 10 1 69 100, on 900 2 69 100, off 1500 1 69, off 1700 2 69])
                , (hats, [on 10 2 69 100, on 900 1 69 100, off 1500 2 69, off 1700 1 69])
                -- One of them twice.
                , (hats, [on 10 1 69 100, on 900 1 69 100, off 1500 1 69]), (hats, [on 10 1 69 100, on 900 1 76 100])
                -- Both at one frame, with a note before.
                , (hats, [on 10 1 69 100, on 900 1 69 100, on 900 2 69 100]), (hats, [on 10 1 69 100, on 900 2 69 100, on 900 1 69 100])
                -- Three, also within one cut.
                , (three, [on 10 1 69 100, on 700 2 69 100, on 1400 3 69 100]), (three, [on 10 3 69 100, on 700 1 69 100, on 760 2 69 100, on 800 3 69 100])
                -- Two groups side by side, and a channel in none.
                , ([choked 1 ring, choked 2 noisy, choked 1 recorded, choked 2 ring, seat noisy Nothing]
                  , [on 10 1 69 90, on 20 2 69 90, on 30 5 69 90, on 600 3 69 90, on 1200 4 69 90, on 1300 5 69 90])
                -- A group of one, beside the same instrument in none.
                , ([choked 7 ring, seat ring Nothing], [on 10 1 69 90, on 20 2 69 90, on 600 1 72 90, on 700 2 72 90])
                -- A mono instrument in a group, and one outside it.
                , ([choked 1 noisy, choked 1 (mono ring), seat (mono ring) Nothing]
                  , [on 10 2 69 90, on 20 3 69 90, on 600 2 72 90, on 900 1 69 90, on 1400 2 69 90, on 1500 3 72 90])
                -- A key without a source cuts nothing.
                , ([choked 1 ring, choked 1 recorded], [on 10 1 69 100, on 600 2 70 100, on 1200 2 69 100, on 1500 2 68 100])
                -- A release in progress, before and during the cut.
                , (hats, [on 10 2 69 100, off 500 2 69, on 900 1 69 100]), (hats, [on 10 2 69 100, on 900 1 69 100, off 950 2 69]) ]
        forM_ [44100, 48000, 96000] $ \rate -> forM_ scenes $ \(channels, events) -> cutsChannels rate channels events 2600

    it "are cut as they should be in any arrangement" $
        forM_ [1 .. 60] $ \seed -> do
            let rate = [44100, 48000, 96000, 11025] !! (seed `mod` 4)
                pick numbers list = [list !! (number `mod` length list) | number <- numbers]
                next k = drop (1000 * k) (randoms seed)
                notes = take 9 (zip (zip (pick (next 0) [0, 37, 100, 101, 150, 240, 241, 340, 341, 600, 900]) (pick (next 1) [1 .. 5]))
                                    (zip (pick (next 2) [69, 69, 70]) (pick (next 3) [0, 1, 50, 200, 500, 5000])))
                scene = sortOn eventFrame (concat [[on f c k 100, off (f + l) c k] | ((f, c), (k, l)) <- notes])
                swept = tone { ladderFilter = Just (LadderFilter 700 0.4 (Envelope 1 9 0.3 4) 3 0)
                             , amplitudeEnvelope = Envelope 3 4 0.6 2, instrumentLevel = 0.3 }
                recorded = (sampled [-1, 0.5] [grit rate 700, grit rate 300, grit 48000 5000]) {amplitudeEnvelope = Envelope 0 0 1 6, instrumentLevel = 0.3}
                patches = pick (next 4) [swept, mono swept, recorded, mono recorded, hiss {instrumentLevel = 0.3}]
                chokes = pick (next 5) [Nothing, Just 1, Just 1, Just 40, Just maxBound]
                channels = take 5 [ Channel patch Nothing gain pan choke
                                  | ((patch, choke), (gain, pan)) <- zip (zip patches chokes) (zip (pick (next 6) [1, 0.5, 0.25]) (pick (next 7) [0, -0.5, 1])) ]
            cutsChannels rate channels scene 1600
            -- In the opposite order the same notes are cut.
            forward <- heard (settings rate) channels scene 1600
            heard (settings rate) (reverse channels) [event {eventChannel = 6 - eventChannel event} | event <- scene] 1600 >>= (`near` forward)

    it "leave effects alone, and are left alone by them" $ do
        let patch = lasting tone {instrumentLevel = 0.3}
            channels = [choked 1 patch, choked 1 patch, choked 2 patch]
            events = [on 0 1 69 100, on 10 3 69 100, on 500 2 72 100]
            effects = striking [mono patch, patch, mono patch] [Strike frame n key 100 0.5 0 40 | (frame, n, key) <- [(5, 1, 60), (300, 2, 62), (400, 3, 64), (600, 1, 65), (700, 2, 66)]] 1
        music <- heard (settings 48000) channels events 1500
        (alone, _) <- perform (settings 48000) (scoreOf [] []) effects [1500]
        (both, _) <- perform (settings 48000) (scoreOf channels events) effects [1500]
        both `near` zipWith (+) music alone

    it "take the only voice of the music at once" $ do
        let patch = tone {amplitudeEnvelope = Envelope 1 0 1 10}
            events = [on 0 1 69 127, on 500 2 72 100, on 700 1 60 90, on 700 2 64 80, off 900 2 64]
            config = (settings 48000) {voiceCount = 1}
        actual <- heard config [choked 1 patch, choked 1 patch] events 1800
        drop 1000 actual `shouldSatisfy` any (/= 0)
        heard config [seat patch Nothing, seat patch Nothing] events 1800 >>= (actual `shouldBe`)

    -- A note on the left that the silent fourth channel chokes, and a released tone
    -- on the right, beside silent notes that are held. Another note takes a voice.
    let compete rate patch before cut frame gain = do
            let silent = seat (level rate 0) Nothing
                channels = [(choked 3 patch) {channelPan = -1}, (seat (level rate gain) Nothing) {channelPan = 1}, silent, silent {channelChoke = Just 3}]
                events = sortOn eventFrame ([on 0 3 69 127, on 0 2 69 127, off 1 2 69] ++ before ++ [on cut 4 69 0, on frame 3 69 127])
            sidesFrom frame <$> heard (settings rate) {voiceCount = 4} channels events (fromIntegral frame + 10)

    it "compete for a voice by their level as it is now, with the cut" $
        forM_ [(cut, age) | cut <- [40, 150, 1000], age <- [0, 1, 20, 36]] $ \(cut, age) -> do
            let now = 0.4 * (1 - fromIntegral age / 40) :: Float
            compete 8000 (level 8000 0.4) [on 0 1 69 127] cut (cut + age) (0.8 * now) >>= (`shouldBe` (True, False))
            compete 8000 (level 8000 0.4) [on 0 1 69 127] cut (cut + age) (1.25 * now) >>= (`shouldBe` (False, True))

    it "are judged in their first 25 ms by the highest level they play before the cut ends" $ do
        let spike rate place = lasting (sampled [0] [Recording rate (Vector.generate 4000 (\n -> if n == place then 0.9 else 0.03))])
        forM_ [(8000, 40, 60, 80), (8000, 170, 190, 200), (44100, 300, 400, 521), (96000, 300, 500, 780)] $ \(rate, cut, frame, end) ->
            forM_ [(end - 1, True), (end, False)] $ \(place, wanted) ->
                compete rate (spike rate place) [on 0 1 69 127] cut frame 0.1 >>= (`shouldBe` (wanted, not wanted))
        -- Neither a key without a source nor another group ends it.
        forM_ [(choked 3 (level 8000 0), 70, 2), (choked 4 (level 8000 0), 69, 3), (seat (mono (level 8000 0)) Nothing, 69, 3)] $ \(other, key, voices) -> do
            let channels = [(choked 3 (spike 8000 100)) {channelPan = -1}, (seat (level 8000 0.1) Nothing) {channelPan = 1}, other, seat (level 8000 0) Nothing]
            output <- heard (settings 8000) {voiceCount = voices} channels
                [on 0 1 69 127, on 0 2 69 127, off 1 2 69, on 10 3 key 0, off 40 1 69, on 60 4 69 127] 100
            sidesFrom 60 output `shouldBe` (True, False)

    it "give up the voice of the note that its channel makes quieter" $ do
        let patch = level 8000 0.4
            right = patch {instrumentPan = 1}
            wider = patch {instrumentPan = 0.5}
            place gain pan channel = channel {channelLevel = gain, channelPan = pan}
            -- The quieter and then the louder, with what each side of the louder plays.
            contests =
                [ (patch, place 0 0, place 1 0, (0.4, 0.4)), (patch, place 0.2 0, place 0.3 0, (0.12, 0.12)), (patch, place 0.9 0, place 1 0, (0.4, 0.4))
                , (right, place 1 (-1), place 1 0, (0, 0.4)), (right, place 1 (-0.6), place 1 (-0.5), (0, 0.2)), (wider, place 1 (-0.5), place 1 0, (0.2, 0.4)) ]
            silent = seat (level 8000 0) Nothing
        forM_ contests $ \(drum, quiet, loud, (l, r)) -> forM_ [False, True] $ \later -> do
            let pair | later = [loud, quiet]
                     | otherwise = [quiet, loud]
                channels = [place' (choked n drum) | (n, place') <- zip [1, 2] pair] ++ [choked 1 (level 8000 0), choked 2 (level 8000 0), silent]
            -- After the first 25 ms and within them, where 200 frames are 25 ms.
            forM_ [1000, 60] $ \start -> do
                let begun = [on 0 1 69 127, on 0 2 69 127]
                    left fade = [realToFrac (fade * l :: Double), realToFrac (fade * r)]
                    found voices ends = take 2 . drop (2 * (fromIntegral start + 20)) <$>
                        heard (settings 8000) {voiceCount = voices} channels (begun ++ ends ++ [on (start + 20) 5 69 127]) 1100
                released <- found 2 [off start 1 69, off start 2 69]
                released `near'` left 1
                cut <- found 4 [on start 3 69 0, on start 4 69 0]
                cut `near'` left 0.5

    it "apply their level and pan after those of the instrument" $ do
        let patch = tone {instrumentDrive = 0.7, instrumentLevel = 0.6, instrumentPan = 0.3, amplitudeEnvelope = Envelope 1 0 1 5}
            events = [on 0 1 69 127, on 100 1 76 100, off 900 1 69]
            group = Group (Just 0.4) Nothing Nothing
            run channel groups = fst <$> perform (settings 44100) (scoreOf [channel] events) {musicGroups = groups} noEffects [1500]
        clean <- run (seat patch {instrumentDrive = 0, instrumentLevel = 1, instrumentPan = 0} Nothing) []
        forM_ [(gain, pan) | gain <- [0, 0.25, 1], pan <- [-1, -0.4, 0, 0.7, 1]] $ \(gain, pan) -> do
            let sides = [0.6 * 0.7 * gain * (1 - max 0 pan), 0.6 * gain * (1 + min 0 pan)]
                placed = [side * drive 0.7 (realToFrac x) | (side, x) <- zip (cycle sides) clean]
                channel member = Channel patch member gain pan Nothing
            run (channel Nothing) [] >>= (`near` map realToFrac placed)
            run (channel (Just 1)) [group] >>= (`near` map (realToFrac . drive 0.4) placed)

    it "accept exactly the documented ranges" $ do
        let result channel = either (\(RenderError field) -> field) (const "") <$> render (settings 48000) (scoreOf [channel] []) noEffects [1]
            plain = seat tone Nothing
        forM_ [1, 2, 1000, maxBound] $ \number -> result plain {channelChoke = Just number} >>= (`shouldBe` "")
        forM_ [0, -1, minBound] $ \number -> result plain {channelChoke = Just number} >>= (`shouldBe` "channelChoke")
        forM_ [0, 1] $ \gain -> result plain {channelLevel = gain} >>= (`shouldBe` "")
        forM_ ([below 0, above 1] ++ notFinite) $ \gain -> result plain {channelLevel = gain} >>= (`shouldBe` "channelLevel")
        forM_ [-1, 1] $ \pan -> result plain {channelPan = pan} >>= (`shouldBe` "")
        forM_ ([below (-1), above 1] ++ notFinite) $ \pan -> result plain {channelPan = pan} >>= (`shouldBe` "channelPan")

    it "render the same at any block size, with chokes in progress" $ do
        let swept = tone { ladderFilter = Just (LadderFilter 400 0.5 (Envelope 1 30 0 10) 3 1)
                         , amplitudeEnvelope = Envelope 1 40 0.4 30, instrumentDrive = 0.3 }
            recorded = sampled [-0.7, 0.7] [grit 48000 5000, grit 44100 4000, grit 48000 900]
            group = Group (Just 0.3) (Just (Compressor (-24) 4 5 100)) (Just (Reverb 0.3 0.5))
            channels = [Channel swept (Just 1) 0.8 0.2 (Just 5), Channel recorded (Just 1) 0.7 (-0.3) (Just 5), Channel hiss Nothing 1 0 (Just 9), Channel (mono swept) Nothing 0.5 0 (Just 9)]
            events = sortOn eventFrame (concat [ [on (97 * n) c 69 (60 + fromIntegral n `mod` 60), off (97 * n + 130) c 69]
                                               | n <- [0 .. 80 :: Word64], let c = 1 + fromIntegral (n * n `div` 3) `mod` 4 ])
            score = (scoreOf channels events) {musicGroups = [group], musicBus = defaultMusicBus}
        forM_ [3, 20] $ \voices -> do
            let run blocks = fst <$> perform (settings 48000) {voiceCount = voices} score noEffects blocks
            whole <- run [8200]
            whole `shouldSatisfy` any (/= 0)
            forM_ [1, 7, 64, 4096] $ \size -> run (blocksOf size 8200) >>= (`shouldBe` True) . (== whole)
  where
    near' actual expected = [a | (a, b) <- zip actual expected, abs (a - b) > 1e-3] `shouldBe` []
