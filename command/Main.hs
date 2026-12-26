-- | The @akous@ command. Only @akous play@ without @--silent@ opens an audio device.
module Main (main) where

import Akous
import Akous.LoadError (oneLine)
import Control.Exception (Exception, bracketOnError, displayException, throwIO, try)
import Control.Monad (forM, forM_, when)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isSuffixOf, sortOn)
import qualified Data.Map.Strict as Map
import GHC.IO.Exception (IOException (..))
import Overlays (Overlay (..), overlay, startFrame)
import Playing (playFolder)
import Report (report)
import Replacing (obstacle)
import System.Directory (removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory)
import System.IO

-- | Why the command failed, as it is printed.
newtype Failure = Failure String deriving Show
instance Exception Failure

failure :: String -> IO a
failure = throwIO . Failure

main :: IO ()
main = do
    -- What the terminal cannot show must not stop an error from being printed.
    hGetEncoding stderr >>= mapM_ (\encoding -> mkTextEncoding (show encoding ++ "//TRANSLIT") >>= hSetEncoding stderr)
    result <- getArgs >>= try . command
    either (\(Failure problem) -> die problem) putStr result

command :: [String] -> IO String
command ("render" : arguments) = overlaid [] arguments
  where
    overlaid found ("--effect" : text : rest) = case overlay text of
        Right timed -> overlaid ((text, timed) : found) rest
        Left problem -> failure (blaming text problem ++ "\n" ++ usage)
    overlaid found [track, output]
        | ".wav" `isSuffixOf` output = renderTrack (reverse found) track output
        | otherwise = failure ("akous: OUTPUT must end in .wav\n" ++ usage)
    overlaid _ _ = failure usage
command ("play" : arguments) = case arguments of
    "--silent" : rest -> playing Silence rest
    rest -> playing SoundCard rest
  where
    playing output [] = playing output ["portfolio"]
    playing output [folder] | take 1 folder /= "-" = "" <$ (playFolder output folder >>= mapM_ (failure . ("akous: " ++)))
    playing _ _ = failure usage
command _ = failure usage

-- | A problem with what was given to one @--effect@.
blaming :: String -> String -> String
blaming text problem = "akous: --effect " ++ oneLine text ++ ": " ++ problem

usage :: String
usage = "Usage: akous play [--silent] [FOLDER]\n\
    \       akous render [--effect FILE@SECONDS]... TRACK OUTPUT.wav\n\n\
    \play opens a player in the terminal, on the tracks in a folder, or in portfolio.\n\
    \With --silent it uses no sound card and makes no sound.\n\n\
    \render writes a track file to a 48 kHz, 24-bit stereo WAV file. No sound is played.\n\
    \Each --effect plays an effect file over the track, starting at a time in seconds."

settings :: RenderSettings
settings = RenderSettings
    { sampleRate = 48000, voiceCount = settingsVoices defaultSettings, effectVoiceCount = 16
    , noiseSeed = settingsSeed defaultSettings }

-- | Render a track with effects over it, each with the text that asked for it.
renderTrack :: [(String, Overlay)] -> FilePath -> FilePath -> IO String
renderTrack overlays path output = do
    track <- loaded (loadTrack path)
    -- One effect for each path, so that its limit, takes and variations go on.
    let files = nubOrd (map (overlayFile . snd) overlays)
        numbers = Map.fromList (zip files [1 ..])
    effects <- mapM (loaded . loadEffect) files
    forM_ (("the track", trackFiles track) : map ((,) "an effect" . effectFiles) effects) $ \(owner, inputs) ->
        writing (obstacle output owner inputs) >>= mapM_ (failure . ("akous: OUTPUT is " ++))
    (music, frames) <- rendered "the track" (trackMusic (sampleRate settings) track)
    when (frames > 3600 * second) $ failure "akous: the track is longer than one hour, with its tail"
    triggers <- forM overlays $ \(text, timed) -> do
        let start = startFrame (sampleRate settings) timed
        when (start >= toInteger frames) $ failure $ blaming text
            ("starts at or after the end of the track, at " ++ show (fromIntegral frames / second :: Double) ++ " seconds, to the nearest frame")
        pure (Trigger (fromInteger start) (numbers Map.! overlayFile timed) (Placement 1 0))
    let (seconds, rest) = fromIntegral frames `divMod` second
    -- In short blocks, so that it can be interrupted.
    rendering <- render settings music (Effects effects (sortOn triggerFrame triggers) 1) (replicate seconds second ++ [rest | rest > 0])
        >>= rendered (if null effects then "the track" else "the track with its effects")
    summary <- report rendering
    summary <$ replaceWav output (renderedAudio rendering)
  where
    second :: Num a => a
    second = fromIntegral (sampleRate settings)
    loaded = (>>= either (failure . displayException) pure)
    rendered what = either (\(RenderError problem) -> failure ("akous: cannot render " ++ what ++ ": " ++ problem)) pure

-- | Put a WAV file in place of whatever has the path now, all at once, or change
-- nothing.
replaceWav :: FilePath -> Audio -> IO ()
replaceWav output audio = writing $ bracketOnError create removeFile $ \temporary -> do
    writeWav temporary audio
    renameFile temporary output
  where
    -- With the permissions that any new file has, and a name that OUTPUT cannot be.
    create = do
        (temporary, file) <- openBinaryTempFileWithDefaultPermissions (takeDirectory output) "akous.tmp"
        temporary <$ hClose file

-- | Do something that OUTPUT needs, and say so if it fails.
writing :: IO a -> IO a
writing action = try action >>= either (failure . problem) pure
  where
    problem err = "akous: cannot write OUTPUT: " ++ show (err :: IOException) {ioe_handle = Nothing, ioe_location = "", ioe_filename = Nothing}
