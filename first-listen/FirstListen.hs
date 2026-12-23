-- | The first-listen piece, and the command that renders it to a WAV file.
module FirstListen
    ( Options (..)
    , defaultOptions
    , pieceMusic
    , pieceEffects
    , renderPiece
    , firstListen
    , report
    ) where

import Akous
import Control.Exception (IOException, try)
import Data.Word (Word64)
import StandIn (chordTake, strikeTake)
import System.Console.GetOpt
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | What the owner will settle by listening.
data Options = Options
    { optionThreshold :: Double
    , optionRatio :: Double
    , optionTop :: Double
    , optionCeiling :: Double
    , optionLanes :: Int
    } deriving (Eq, Show)

-- | The defaults of the music bus, and the six lanes of the design.
defaultOptions :: Options
defaultOptions = Options (-18) 4 6000 0.5 6

settings :: RenderSettings
settings = RenderSettings
    {sampleRate = 48000, voiceCount = 16, effectVoiceCount = 4, noiseSeed = 1}

at :: Double -> Word64
at seconds = round (seconds * fromIntegral (sampleRate settings))

-- Chords are named by the key of their root, and last this many seconds.
chordSeconds, releaseSeconds, pieceSeconds :: Double
chordSeconds = 7
releaseSeconds = 2.5
pieceSeconds = 42

progression :: [Int]
progression = [33, 34, 31, 29, 33]

-- | The guitar's chords, by root: A minor, B flat major 7, G minor add 9 and F
-- major 7. All of them hold an A.
chords :: [(Int, [Int])]
chords =
    [ (33, [33, 40, 45, 48, 52])
    , (34, [34, 41, 45, 50, 53])
    , (31, [31, 38, 45, 46, 50])
    , (29, [29, 36, 45, 48, 52])
    ]

frequencyOf :: Int -> Double
frequencyOf key = 440 * 2 ** ((fromIntegral key - 69) / 12)

-- | The wall: a guitar and a drone sharing one group. The group compresses only
-- a little, so that the music bus has work to do.
pieceMusic :: Options -> Music
pieceMusic options = Music
    { musicChannels = [Channel (guitar (optionLanes options)) (Just 1), Channel drone (Just 1)]
    , musicGroups = [Group (Just 0.3) (Just (Compressor (-12) 2 5 250)) (Just (Reverb 0.35 4.5))]
    , musicEvents = concat
        [ [Event (at start) channel (NoteOff previous) | Just previous <- [before], channel <- [1, 2]]
            ++ [Event (at start) channel (NoteOn root 110) | Just root <- [after], channel <- [1, 2]]
        | (n, before, after) <- zip3 [0 :: Int ..] (Nothing : map Just progression) (map Just progression ++ [Nothing])
        , let start = fromIntegral n * chordSeconds ]
    , musicBus = defaultMusicBus
        { musicCompressor = Just (Compressor (optionThreshold options) (optionRatio options) 10 250)
        , musicTopHz = Just (optionTop options)
        -- Loud enough for its peaks to meet the default ceiling.
        , musicLevel = 1.6
        , musicCeiling = optionCeiling options
        }
    }

-- | Six performances of each chord.
chordTakes :: [(Int, [Recording])]
chordTakes =
    [ (root, [ chordTake (fromIntegral (100 * root + n)) (map frequencyOf notes)
                    chordSeconds (chordSeconds + releaseSeconds)
             | n <- [1 .. 6 :: Int] ])
    | (root, notes) <- chords ]

guitar :: Int -> Instrument
guitar count = Instrument
    { oscillators = []
    , noises = []
    , instrumentSamples = [Sample root False level pans takes | (root, takes) <- chordTakes]
    , ladderFilter = Nothing
    , amplitudeEnvelope = Envelope 60 0 1 (1000 * releaseSeconds)
    , instrumentDrive = 0
    , instrumentLevel = 1
    , instrumentPan = 0
    , instrumentMode = Poly
    }
  where
    pans | count == 1 = [0]
         | otherwise = [2 * fromIntegral i / fromIntegral (count - 1) - 1 | i <- [0 .. count - 1]]
    -- Keep the power on each side the same for any number of lanes, so that
    -- what changes is the weight and not the volume.
    level = 1 / sqrt (sum [(1 - max 0 pan) ^ (2 :: Int) | pan <- pans])

drone :: Instrument
drone = Instrument
    { oscillators = [Oscillator Saw 8 (-4) 0.4 (-0.6), Oscillator Saw 8 5 0.4 0.6, Oscillator Sine 8 0 0.4 0]
    , noises = [Noise Pink 0.06]
    , instrumentSamples = []
    , ladderFilter = Just (LadderFilter 260 0.3 (Envelope 3000 0 1 2000) 1 0)
    , amplitudeEnvelope = Envelope 900 0 1 (1000 * releaseSeconds)
    , instrumentDrive = 0.2
    , instrumentLevel = 0.8
    , instrumentPan = 0
    , instrumentMode = Poly
    }

-- | Dry pick strikes over the wall.
pieceEffects :: Effects
pieceEffects = Effects
    { effectInstruments = [strike]
    , effectTriggers =
        [ Trigger (at seconds) 1 key 127 1 pan 1200
        | (seconds, key, pan) <-
            [(10, 64, 0), (14.6, 69, -0.6), (17.3, 63, 0.5), (22, 64, -0.3), (24.2, 71, 0.7), (29.5, 64, 0)] ]
    , effectsLevel = 0.48
    }
  where
    strike = Instrument [] [] [Sample 64 True 1 [0] [strikeTake n (frequencyOf 64) | n <- [1, 2, 3]]]
        Nothing (Envelope 0 0 1 10) 0 1 0 Poly

renderPiece :: Options -> IO (Either RenderError Rendering)
renderPiece options = render settings (pieceMusic options) pieceEffects
    [fromIntegral (at pieceSeconds)]

data Flag = Help | Change (Options -> Either String Options)

flags :: [OptDescr Flag]
flags =
    [ number "threshold" "DB" optionThreshold (\x o -> o {optionThreshold = x}) (-100, 0)
        "level above which the music bus compresses"
    , number "ratio" "N" optionRatio (\x o -> o {optionRatio = x}) (1, 100)
        "how hard it compresses, as N to 1"
    , number "top" "HZ" optionTop (\x o -> o {optionTop = x}) (20, 20000)
        "where the music's top end starts to fall away"
    , number "ceiling" "LEVEL" optionCeiling (\x o -> o {optionCeiling = x}) (0, 1)
        "highest level of the music, where 1 is full scale"
    -- Read as an Integer, because an Int would wrap round into the range.
    , number "lanes" "N" (toInteger . optionLanes) (\x o -> o {optionLanes = fromInteger x}) (1, 6)
        "guitar performances heard at once, a whole number"
    , Option [] ["help"] (NoArg Help) "show this help"
    ]

number :: (Ord a, Read a, Show a)
    => String -> String -> (Options -> a) -> (a -> Options -> Options) -> (a, a) -> String -> OptDescr Flag
number name unit get set (low, high) description = Option [] [name] (ReqArg (Change . change) unit)
    (printf "%s\nfrom %s to %s, default %s" description (show low) (show high) (show (get defaultOptions)))
  where
    change text options = case readMaybe text of
        Just value | value >= low && value <= high -> Right (set value options)
        _ -> Left (printf "--%s must be from %s to %s, not %s\n" name (show low) (show high) (show text))

usage :: String
usage = usageInfo "Usage: first-listen [OPTION...] OUTPUT.wav\n\n\
    \Render the first-listen piece to a 48 kHz, 24-bit stereo WAV file.\n\
    \No sound is played.\n" flags

-- | Run the command with its arguments, giving what to print or what went
-- wrong. It opens no audio device.
firstListen :: [String] -> IO (Either String String)
firstListen arguments = case getOpt Permute flags arguments of
    (chosen, _, []) | or [True | Help <- chosen] -> pure (Right usage)
    (chosen, [path], []) ->
        either (pure . failure) (run path) (foldl (>>=) (Right defaultOptions) [f | Change f <- chosen])
    (_, _, problems@(_ : _)) -> pure (failure (concat problems))
    _ -> pure (failure "name one output file\n")
  where
    failure problem = Left ("first-listen: " ++ problem ++ "Try first-listen --help")
    run path options = renderPiece options >>= either (pure . Left . show) (save path)

save :: FilePath -> Rendering -> IO (Either String String)
save path rendering = do
    written <- try (writeWav path (renderedAudio rendering))
    case written of
        Left problem -> pure (Left ("first-listen: cannot write the file: " ++ show (problem :: IOException)))
        Right () -> Right <$> report rendering

-- | The length, peak level and whether the safety clamp was reached.
report :: Rendering -> IO String
report rendering = do
    let audio = renderedAudio rendering
        seconds = fromIntegral (audioFrames audio) / fromIntegral (audioRate audio) :: Double
    peak <- realToFrac <$> audioPeak audio :: IO Double
    pure (printf "Length: %.1f seconds\nPeak level: %.3f of full scale (%.1f dB)\nSafety clamp: %s\n"
        seconds peak (20 * logBase 10 peak)
        (if outputClamped rendering then "REACHED" else "not reached"))
