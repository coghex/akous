-- | The title of a track and the text about it.
module Titles (spec) where

import Akous
import Control.Monad (forM, forM_)
import qualified Data.ByteString.Builder as Builder
import Data.Char (isControl)
import Data.List (isPrefixOf)
import System.FilePath ((</>))
import Temporary (inTemporaryDirectory)
import Test.Hspec
import Text.Printf (printf)
import Tracks (loaded, musicAt, put, putBytes, refusal, tone)
import Scores (at, endAt, midi, track)

-- Load a track with these characters before its score, whatever they are.
loadWith :: String -> IO (FilePath, Either LoadError Track)
loadWith start = inTemporaryDirectory $ \directory -> do
    putBytes (directory </> "score.mid") (midi 480 [track [at 0 [0x90, 69, 100], at 240 [0x80, 69, 0], endAt 240]])
    put (directory </> "tone.toml") tone
    let path = directory </> "track.toml"
    Builder.writeFile path (Builder.stringUtf8 (start ++ "score = 'score.mid'\ntail_seconds = 0\n[channels]\n1 = { instrument = 'tone.toml' }\n"))
    (,) path <$> loadTrack path

-- The title and the text of the track, given what is written for a field.
given :: String -> String -> IO (Maybe String, Maybe String)
given field value = do
    found <- loadWith (field ++ " = " ++ value ++ "\n") >>= loaded . snd
    pure (trackTitle found, trackAbout found)

refuses :: String -> String -> String -> Expectation
refuses field value problem = do
    (path, result) <- loadWith (field ++ " = " ++ value ++ "\n")
    either loadErrorField (const Nothing) result `shouldBe` Just field
    refusal path result >>= (`shouldBe` field ++ ": " ++ problem)

-- Text written with a TOML escape for each character.
escaped :: String -> String
escaped text = "\"" ++ concatMap (printf "\\U%08X" . fromEnum) text ++ "\""

both :: [String]
both = ["title", "about"]

spec :: Spec
spec = do
    it "can both be left out" $ do
        found <- loadWith "" >>= loaded . snd
        (trackTitle found, trackAbout found) `shouldBe` (Nothing, Nothing)

    it "are kept as they are written, each for itself" $ do
        found <- loadWith "about = 'Slow and dense.'\ntitle = 'Caves'\n" >>= loaded . snd
        (trackTitle found, trackAbout found) `shouldBe` (Just "Caves", Just "Slow and dense.")
        forM_ [" two  spaces ", "?", "Größe — 壁 🎸 e\x0301 \x200d\x00a0", "a\\b\"c'"] $ \text -> do
            given "title" (escaped text) >>= (`shouldBe` (Just text, Nothing))
            given "about" (escaped text) >>= (`shouldBe` (Nothing, Just text))
        given "title" "'Größe — 壁 🎸'" >>= (`shouldBe` (Just "Größe — 壁 🎸", Nothing))
        given "about" "'Größe — 壁 🎸'" >>= (`shouldBe` (Nothing, Just "Größe — 壁 🎸"))

    it "must be text that shows something" $ forM_ both $ \field -> do
        forM_ ["", " ", "   ", "\x3000\x00a0"] $ \text ->
            refuses field (escaped text) "must not be empty or only spaces"
        refuses field "1" "must be a string (found integer)"
        refuses field "['a']" "must be a string (found array)"
        refuses field "{ a = 'a' }" "must be a string (found table)"
        refuses field "true" "must be a string (found boolean)"
    it "is not only empty lines" $ refuses "about" (escaped " \n\r\n") "must not be empty or only spaces"

    it "refuse each character that ends a line or controls a terminal, and no other" $ do
        let refused = ['\0' .. '\x1f'] ++ ['\x7f' .. '\x9f'] ++ ['\x2028', '\x2029']
            near = [' ', '~', '\xa0', '\x2027', '\x202a']
        filter isControl [minBound ..] `shouldBe` take 65 refused
        forM_ both $ \field -> do
            forM_ [char | char <- refused, (field, char) /= ("about", '\n')] $ \char ->
                refuses field (escaped ['a', char, 'b']) ("must not contain the character " ++ show char)
            forM_ near $ \char -> do
                (title, about) <- given field (escaped ['a', char, 'b'])
                [title, about] `shouldMatchList` [Just ['a', char, 'b'], Nothing]
            -- At either end too, and written as itself where TOML allows that.
            refuses field (escaped "\ESCa") "must not contain the character '\\ESC'"
            refuses field (escaped "a\ESC") "must not contain the character '\\ESC'"
            refuses field "'a\x9b'" "must not contain the character '\\155'"
            refuses field "'a\x2028'" "must not contain the character '\\8232'"
            refuses field "'a\tb'" "must not contain the character '\\t'"

    it "can have several lines only in the text about the track, which end in line feeds" $ do
        let lines' ending = "\"\"\"" ++ ending ++ "one" ++ ending ++ ending ++ "two\"\"\""
        forM_ ["\n", "\r\n"] $ \ending -> given "about" (lines' ending) >>= (`shouldBe` (Nothing, Just "one\n\ntwo"))
        given "about" (escaped "one\r\ntwo\nthree\r\n") >>= (`shouldBe` (Nothing, Just "one\ntwo\nthree\n"))
        refuses "title" (lines' "\n") "must not contain the character '\\n'"
        refuses "title" (lines' "\r\n") "must not contain the character '\\r'"
        forM_ ["one\rtwo", "one\r\r\ntwo", "one\n\rtwo", "one\r"] $ \text ->
            refuses "about" (escaped text) "must not contain the character '\\r'"

    it "leave a character that TOML does not allow to TOML, which gives its line" $ forM_ both $ \field -> do
        (path, result) <- loadWith ("\n" ++ field ++ " = 'a\ESC'\n")
        message <- refusal path result
        message `shouldSatisfy` ("line 2: " `isPrefixOf`)
        either (\err -> (loadErrorLine err, loadErrorField err)) (const (Nothing, Nothing)) result `shouldBe` (Just 2, Nothing)

    it "change nothing about the sound" $ do
        heard <- forM ["", "title = 'Caves'\nabout = 'Slow and dense.'\n"] $ \start -> do
            (music, end) <- loadWith start >>= loaded . snd >>= musicAt 48000
            Right rendering <- render (RenderSettings 48000 8 1 1) music (Effects [] [] 1) [fromIntegral end]
            samples <- audioSamples (renderedAudio rendering)
            pure (music, end, samples)
        let samplesOf (_, _, samples) = samples
        any (/= 0) (concatMap samplesOf heard) `shouldBe` True
        case heard of
            [without, with] -> (without == with) `shouldBe` True
            _ -> expectationFailure "Not two"
