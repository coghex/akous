-- | The @akous@ command. Only @akous play@ without @--silent@ opens an audio device.
module Main (main) where

import Akous
import Control.Exception (Exception, bracketOnError, displayException, throwIO, try)
import Control.Monad (when)
import Data.List (isSuffixOf)
import GHC.IO.Exception (IOException (..))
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
command ["render", track, output]
    | ".wav" `isSuffixOf` output = renderTrack track output
    | otherwise = failure ("akous: OUTPUT must end in .wav\n" ++ usage)
command ("play" : arguments) = case arguments of
    "--silent" : rest -> playing Silence rest
    rest -> playing SoundCard rest
  where
    playing output [] = playing output ["portfolio"]
    playing output [folder] | take 1 folder /= "-" = "" <$ (playFolder output folder >>= mapM_ (failure . ("akous: " ++)))
    playing _ _ = failure usage
command _ = failure usage

usage :: String
usage = "Usage: akous play [--silent] [FOLDER]\n\
    \       akous render TRACK OUTPUT.wav\n\n\
    \play opens a player in the terminal, on the tracks in a folder, or in portfolio.\n\
    \With --silent it uses no sound card and makes no sound.\n\n\
    \render writes a track file to a 48 kHz, 24-bit stereo WAV file. No sound is played."

settings :: RenderSettings
settings = RenderSettings
    { sampleRate = 48000, voiceCount = settingsVoices defaultSettings, effectVoiceCount = 1
    , noiseSeed = settingsSeed defaultSettings }

renderTrack :: FilePath -> FilePath -> IO String
renderTrack path output = do
    track <- loadTrack path >>= either (failure . displayException) pure
    writing (output `obstacle` trackFiles track) >>= mapM_ (failure . ("akous: OUTPUT is " ++))
    (music, frames) <- rendered (trackMusic (sampleRate settings) track)
    when (frames > 3600 * second) $ failure "akous: the track is longer than one hour, with its tail"
    let (seconds, rest) = fromIntegral frames `divMod` second
    -- In short blocks, so that it can be interrupted.
    rendering <- render settings music (Effects [] [] 1) (replicate seconds second ++ [rest | rest > 0]) >>= rendered
    summary <- report rendering
    summary <$ replaceWav output (renderedAudio rendering)
  where
    second :: Num a => a
    second = fromIntegral (sampleRate settings)
    rendered = either (\(RenderError problem) -> failure ("akous: cannot render the track: " ++ problem)) pure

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
