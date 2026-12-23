module SampleFiles (spec, wav, pcm16, le, sparse, sampleLines, shared) where

import Akous hiding (play)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (displayException, evaluate)
import Control.Monad (forM, forM_, when, zipWithM_)
import Data.Bits (shiftR, xor)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Text
import Data.List (isInfixOf, isPrefixOf, nub)
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTime)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import Loops (endless)
import Mono (seat)
import System.Directory
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), SeekMode (AbsoluteSeek), hSeek, hSetFileSize, withBinaryFile)
import System.Mem (getAllocationCounter)
import System.Process (callProcess)
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec

-- Building WAV files. A chunk is padded to an even length.

le :: Int -> Integer -> Bytes.ByteString
le count value = Bytes.pack [fromInteger (value `shiftR` (8 * i)) | i <- [0 .. count - 1]]

chunk :: String -> Bytes.ByteString -> Bytes.ByteString
chunk name body = declared name (toInteger (Bytes.length body)) body <> Bytes.replicate (Bytes.length body `mod` 2) 0

-- A chunk that declares any length, with no padding.
declared :: String -> Integer -> Bytes.ByteString -> Bytes.ByteString
declared name size body = Text.pack name <> le 4 size <> body

wave :: [Bytes.ByteString] -> Bytes.ByteString
wave chunks = Text.pack "RIFF" <> le 4 (toInteger (Bytes.length body)) <> body
  where
    body = Text.pack "WAVE" <> Bytes.concat chunks

data Format = Format
    { tag :: Integer, channels :: Integer, rate :: Integer, byteRate :: Integer, align :: Integer, bits :: Integer }

basic :: Format -> Bytes.ByteString
basic (Format a b c d e f) = Bytes.concat [le 2 a, le 2 b, le 4 c, le 4 d, le 2 e, le 2 f]

-- What an extensible format adds: extra size, valid bits, channel mask, subtype.
data Extra = Extra { extraSize :: Integer, valid :: Integer, mask :: Integer, subtype :: [Word8] }

extended :: Format -> Extra -> Bytes.ByteString
extended format (Extra a b c d) = basic format {tag = 0xfffe} <> Bytes.concat [le 2 a, le 2 b, le 4 c, Bytes.pack d]

pcm16, pcm24, float32 :: Format
pcm16 = Format 1 1 48000 96000 2 16
pcm24 = Format 1 1 48000 144000 3 24
float32 = Format 3 1 48000 192000 4 32

pcmType, floatType :: [Word8]
pcmType = [1, 0, 0, 0, 0, 0, 0x10, 0, 0x80, 0, 0, 0xaa, 0, 0x38, 0x9b, 0x71]
floatType = 3 : drop 1 pcmType

extra16, extra24, extraFloat :: Extra
extra16 = Extra 22 16 4 pcmType
extra24 = Extra 22 24 4 pcmType
extraFloat = Extra 22 32 4 floatType

wav :: Format -> Bytes.ByteString -> Bytes.ByteString
wav format audio = wave [chunk "fmt " (basic format), chunk "data" audio]

-- Two samples of 16 bits, one of 24 and one of 32, and what they stand for.
two16, one24, one32 :: Bytes.ByteString
two16 = Bytes.pack [0x34, 0x12, 0x00, 0x80]
one24 = Bytes.pack [0x56, 0x34, 0x12]
one32 = Bytes.pack [0, 0, 0x20, 0xbf]

heard16, heard24, heard32 :: [Float]
heard16 = [4660 / 32768, -1]
heard24 = [1193046 / 8388608]
heard32 = [-0.625]

-- Each format with some audio in it.
encodings :: [(Format, Extra, Bytes.ByteString, [Float])]
encodings = [(pcm16, extra16, two16, heard16), (pcm24, extra24, one24, heard24), (float32, extraFloat, one32, heard32)]

-- Loading them.

steady :: [String]
steady = ["[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1", "release_ms = 0"]

flat :: Envelope
flat = Envelope 0 0 1 0

sampleLines :: [String] -> [String]
sampleLines names = ["[[sample]]", "key = 60", "takes = " ++ show names] ++ steady

sampled :: [Sample] -> Instrument
sampled samples = Instrument [] [] samples Nothing flat 0 1 0 Poly [] []

loadLines :: FilePath -> [String] -> IO (Either LoadError Instrument)
loadLines directory file = do
    let path = directory </> "patch.toml"
    Bytes.writeFile path (Text.pack (unlines file))
    loadInstrument path

takesOf :: Instrument -> [Recording]
takesOf = concatMap sampleTakes . instrumentSamples

-- Load the only take of an instrument from a file already in the directory.
loadTake :: FilePath -> FilePath -> IO (Either LoadError Recording)
loadTake directory name = fmap only <$> loadLines directory (sampleLines [name])
  where
    only patch = case takesOf patch of
        [take'] -> take'
        takes -> error ("Loaded " ++ show (length takes) ++ " takes")

loadBytes :: Bytes.ByteString -> IO (Either LoadError Recording)
loadBytes contents = inTemporaryDirectory $ \directory -> do
    Bytes.writeFile (directory </> "a.wav") contents
    loadTake directory "a.wav"

-- Every bit is compared, since zero equals minus zero.
gives :: Either LoadError Recording -> (Int, [Float]) -> Expectation
gives result (expectedRate, expected) = case result of
    Left err -> expectationFailure (displayException err)
    Right (Recording found audio) -> do
        (found, Vector.length audio) `shouldBe` (expectedRate, length expected)
        take 1 [(i, a, b) | (i, a, b) <- zip3 [0 :: Int ..] (Vector.toList audio) expected, castFloatToWord32 a /= castFloatToWord32 b]
            `shouldBe` []

reads' :: Bytes.ByteString -> [Float] -> Expectation
reads' contents expected = loadBytes contents >>= (`gives` (48000, expected))

-- An error names the instrument file, the field and the audio file, on one line.
blames :: Either LoadError a -> (FilePath, String, FilePath, String) -> Expectation
blames result (directory, field, name, problem) = case result of
    Right _ -> expectationFailure ("Loaded " ++ name ++ ", expecting: " ++ problem)
    Left err -> do
        let file = directory </> "patch.toml"
            audio = directory </> name
        (loadErrorFile err, loadErrorLine err, loadErrorField err) `shouldBe` (file, Nothing, Just field)
        loadErrorProblem err `shouldSatisfy` isPrefixOf (audio ++ ": ")
        drop (length audio + 2) (loadErrorProblem err) `shouldSatisfy` isInfixOf problem
        displayException err `shouldBe` file ++ ": " ++ field ++ ": " ++ loadErrorProblem err
        length (lines (displayException err)) `shouldBe` 1

refuses :: Bytes.ByteString -> String -> Expectation
refuses contents problem = inTemporaryDirectory $ \directory -> do
    Bytes.writeFile (directory </> "a.wav") contents
    result <- loadTake directory "a.wav"
    result `blames` (directory, "sample 1: takes 1", "a.wav", problem)

-- What an instrument file is refused for, when no audio file is at fault.
refusesLines :: [String] -> String -> String -> Expectation
refusesLines file field problem = inTemporaryDirectory $ \directory -> do
    Bytes.writeFile (directory </> "a.wav") (wav pcm16 two16)
    result <- loadLines directory file
    case result of
        Right patch -> expectationFailure ("Loaded " ++ show patch)
        Left err -> do
            loadErrorField err `shouldBe` Just field
            loadErrorProblem err `shouldSatisfy` isInfixOf problem

-- Write some parts of a file at their places, with holes between them, and give
-- it a size.
sparse :: FilePath -> Integer -> [(Integer, Bytes.ByteString)] -> IO ()
sparse path size parts = withBinaryFile path WriteMode $ \file -> do
    hSetFileSize file size
    forM_ parts $ \(place, bytes) -> hSeek file AbsoluteSeek place >> Bytes.hPut file bytes

-- How many bytes an action allocates, large blocks included.
allocated :: IO a -> IO (a, Integer)
allocated action = do
    left <- getAllocationCounter
    result <- action >>= evaluate
    remaining <- getAllocationCounter
    pure (result, toInteger left - toInteger remaining)

-- Refused with little work, whatever size the file declares.
cheaply :: IO a -> IO a
cheaply action = do
    start <- getMonotonicTime
    (result, bytes) <- allocated action
    finish <- getMonotonicTime
    bytes `shouldSatisfy` (< 4000000)
    finish - start `shouldSatisfy` (< 2)
    pure result

stored :: Recording -> Vector.Vector Float
stored = recordingAudio

-- Whether two recordings are one block of memory.
shared :: Recording -> Recording -> Bool
shared a b = fst (Vector.unsafeToForeignPtr0 (stored a)) == fst (Vector.unsafeToForeignPtr0 (stored b))

play :: Instrument -> [Event] -> Int -> IO (Either RenderError [Float])
play patch events frames =
    render (RenderSettings 48000 8 1 7) (Music [seat patch Nothing] [] events (MusicBus Nothing Nothing Nothing 1 1))
        (Effects [] [] 1) [frames] >>= traverse (audioSamples . renderedAudio)

-- A fixed sequence of numbers that look random.
scramble :: Word64 -> Word64
scramble z0 = z2 `xor` (z2 `shiftR` 31)
  where
    z1 = (z0' `xor` (z0' `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
    z0' = z0 * 0x9e3779b97f4a7c15 + 0x9e3779b97f4a7c15

spec :: Spec
spec = do
    describe "audio" $ do
        it "reads 16-bit integers exactly, every one of them" $ do
            reads' (wav pcm16 (Bytes.pack [0x00, 0x80, 0x01, 0x80, 0xff, 0xff, 0x00, 0x00, 0x01, 0x00, 0xff, 0x7f, 0x34, 0x12]))
                [-1, -32767 / 32768, -1 / 32768, 0, 1 / 32768, 32767 / 32768, 4660 / 32768]
            -- More than are read at a time.
            let values = [-32768 .. 32767] ++ [32767, 32766 .. -32768]
            reads' (wav pcm16 (Bytes.concat (map (le 2) values))) [fromInteger value / 32768 | value <- values]

        it "reads 24-bit integers exactly" $ do
            reads' (wav pcm24 (Bytes.pack [0x00, 0x00, 0x80, 0x01, 0x00, 0x80, 0xff, 0xff, 0xff, 0, 0, 0, 1, 0, 0, 0xff, 0xff, 0x7f, 0x56, 0x34, 0x12]))
                [-1, -8388607 / 8388608, -1 / 8388608, 0, 1 / 8388608, 8388607 / 8388608, 1193046 / 8388608]
            let values = [-8388608, -8388608 + 97 .. 8388607]
            length values `shouldSatisfy` (> 2 * 65536)
            reads' (wav pcm24 (Bytes.concat (map (le 3) values))) [fromInteger value / 8388608 | value <- values]

        it "keeps 32-bit float as it is, to the last bit" $ do
            let word = le 4 . toInteger . castFloatToWord32
                values = [-1, 1, 0, -0.0, 0.1, -0.7, castWord32ToFloat 1, castWord32ToFloat 0x807fffff, castWord32ToFloat 0x3f7fffff]
            reads' (wav float32 (Bytes.concat (map word values))) values
            Bytes.unpack (word 0.1) `shouldBe` [0xcd, 0xcc, 0xcc, 0x3d]

        it "refuses a float value that is not finite or is outside -1 to 1, wherever it is" $ do
            let quiet = 70000
                among place word = Bytes.replicate (4 * place) 0 <> le 4 word <> Bytes.replicate (4 * (quiet - place - 1)) 0
            forM_ [ (0x7fc00000, "NaN"), (0xffc00000, "NaN"), (0x7f800001, "NaN"), (0x7f800000, "Infinity"), (0xff800000, "-Infinity")
                  , (0x3f800001, "1.0000001"), (0xbf800001, "-1.0000001") ] $ \(word, found) ->
                forM_ [0, 65535, 65536, quiet - 1] $ \place ->
                    refuses (wav float32 (among place word)) ("has a value of " ++ found)

        it "reads any sample rate from 1 to 384000 Hz, and refuses 0 and 384001" $
            forM_ encodings $ \(format, extra, audio, expected) -> do
                forM_ [1, 44100, 48000, 96000, 384000] $ \hz -> do
                    loadBytes (wav format {rate = hz} audio) >>= (`gives` (fromInteger hz, expected))
                    loadBytes (wave [chunk "fmt " (extended format {rate = hz} extra), chunk "data" audio])
                        >>= (`gives` (fromInteger hz, expected))
                forM_ [0, 384001, 0xffffffff] $ \hz ->
                    refuses (wav format {rate = hz} audio) ("sample rate of " ++ show hz ++ " Hz")

    describe "the format chunk" $ do
        let formatted body audio = wave [chunk "fmt " body, chunk "data" audio]

        it "needs 16 bytes, or 40 if it is extensible, and ignores any more" $
            forM_ encodings $ \(format, extra, audio, expected) -> do
                let long = extended format extra
                    more = Bytes.replicate 60 0xff
                forM_ [0, 1, 2, 24, 25, 60] $ \count -> do
                    reads' (formatted (basic format <> Bytes.take count more) audio) expected
                    reads' (formatted (long <> Bytes.take count more) audio) expected
                forM_ [0, 1, 2, 14, 15] $ \count ->
                    refuses (formatted (Bytes.take count (basic format)) audio) (show count ++ " bytes, and the least is 16")
                forM_ [16, 18, 38, 39] $ \count ->
                    refuses (formatted (Bytes.take count long) audio) (show count ++ " bytes, and the least is 40")

        it "refuses other depths, compression and unknown formats, and says what it found" $ do
            let whole depth = show depth ++ "-bit integers, and only"
                refused format = refuses (wav format (Bytes.replicate 48 0))
            forM_ [0, 1, 8, 15, 17, 20, 32, 64] $ \depth ->
                refused (Format 1 1 48000 0 (max 1 ((depth + 7) `div` 8)) depth) (whole depth)
            forM_ [0, 16, 24, 31, 33, 64] $ \depth ->
                refused (Format 3 1 48000 0 (max 1 ((depth + 7) `div` 8)) depth) (show depth ++ "-bit float, and only")
            forM_ [0, 2, 4, 6, 7, 17, 85, 257, 0xfffd, 0xffff] $ \code ->
                forM_ [pcm16, pcm24, float32] $ \format ->
                    refused format {tag = code} ("format " ++ show code ++ ", which is compressed or unknown")

        it "refuses any number of channels but one" $
            forM_ encodings $ \(format, extra, audio, _) ->
                forM_ [0, 2, 3, 257, 65535] $ \count -> do
                    let many = format {channels = count, align = align format * count `mod` 65536}
                    forM_ [basic many, extended many extra, basic format {channels = count}] $ \body ->
                        refuses (formatted body (Bytes.concat (replicate 12 audio))) ("has " ++ show count ++ " channels")

        it "refuses a block alignment that is not the bytes in one sample" $
            forM_ encodings $ \(format, extra, audio, _) ->
                forM_ [0, align format - 1, align format + 1, 2 * align format, align format + 256, 65535] $ \wrong ->
                    forM_ [basic format {align = wrong}, extended format {align = wrong} extra] $ \body ->
                        refuses (formatted body (Bytes.concat (replicate 12 audio))) ("block alignment of " ++ show wrong)

        it "ignores the byte rate and the channel mask" $
            forM_ encodings $ \(format, extra, audio, expected) ->
                forM_ [0, 1, 0xffffffff] $ \wrong -> do
                    reads' (formatted (basic format {byteRate = wrong}) audio) expected
                    reads' (formatted (extended format {byteRate = wrong} extra) audio) expected
                    reads' (formatted (extended format extra {mask = wrong}) audio) expected

        it "needs an extensible format to have an extra size of at least 22" $
            forM_ encodings $ \(format, extra, audio, expected) -> do
                forM_ [22, 23, 65535] $ \size -> reads' (formatted (extended format extra {extraSize = size}) audio) expected
                forM_ [0, 21] $ \size -> refuses (formatted (extended format extra {extraSize = size}) audio) ("extra size is " ++ show size)

        it "needs the valid bits of an extensible format to fill their container" $ do
            forM_ encodings $ \(format, extra, audio, _) ->
                forM_ [0, 1, 8, 12, 20, bits format - 1, bits format + 1, 65535] $ \wrong ->
                    refuses (formatted (extended format extra {valid = wrong}) audio)
                        (show wrong ++ "-bit samples in " ++ show (bits format) ++ "-bit containers")
            let container = Format 1 1 48000 192000 4 32
            refuses (formatted (extended container extra24) (Bytes.replicate 12 0)) "24-bit samples in 32-bit containers"

        it "needs the whole subtype of an extensible format, with a depth that goes with it" $ do
            forM_ encodings $ \(format, extra, audio, _) ->
                forM_ [0 .. 15] $ \place -> do
                    let changed = [if i == place then byte `xor` 0x40 else byte | (i, byte) <- zip [0 :: Int ..] (subtype extra)]
                    refuses (formatted (extended format extra {subtype = changed}) audio) "neither PCM nor float"
            forM_ [(pcm16, extra16), (pcm24, extra24)] $ \(format, extra) ->
                refuses (formatted (extended format extra {subtype = floatType}) (Bytes.replicate 12 0)) (show (bits format) ++ "-bit float")
            refuses (formatted (extended float32 extraFloat {subtype = pcmType}) one32) "32-bit integers"
            forM_ [(pcmType, 8, "8-bit integers"), (floatType, 64, "64-bit float")] $ \(kind, depth, found) ->
                refuses (formatted (extended (Format 1 1 48000 0 (depth `div` 8) depth) (Extra 22 depth 4 kind)) (Bytes.replicate 16 0)) found

    describe "the parts of a file" $ do
        let format = chunk "fmt " (basic pcm16)
            audio = chunk "data" two16
            other size = chunk "LIST" (Bytes.replicate size 0x7f)
            loud = chunk "data" (Bytes.replicate 6 0x11)

        it "refuses what is not RIFF WAV" $ do
            let body = Bytes.drop 4 (wave [format, audio])
            forM_ ["RF64", "RIFX"] $ \name -> refuses (Text.pack name <> body) ("is an " ++ name ++ " file")
            forM_ ["riff", "RIFf", "FORM", "OggS", "fLaC"] $ \name -> refuses (Text.pack name <> body) "is not a WAV file"
            refuses (Text.pack "RIFF" <> le 4 36 <> Text.pack "AVI " <> format <> audio) "is not a WAV file"
            forM_ [Bytes.empty, Text.pack "RIFF", Text.pack (unlines (sampleLines ["a.wav"])), Bytes.replicate 5000 0] $ \bytes ->
                refuses bytes "is not a WAV file"

        it "refuses a stereo file from writeWav" $ inTemporaryDirectory $ \directory -> do
            result <- render (RenderSettings 48000 1 1 0) (Music [] [] [] defaultMusicBus) (Effects [] [] 1) [10]
            either (expectationFailure . show) (writeWav (directory </> "a.wav") . renderedAudio) result
            loadTake directory "a.wav" >>= (`blames` (directory, "sample 1: takes 1", "a.wav", "has 2 channels"))

        it "ignores the length that the file declares" $
            forM_ [0, 1, 4, 35, 37, 0xffffffff] $ \size ->
                reads' (Text.pack "RIFF" <> le 4 size <> Bytes.drop 8 (wave [format, audio])) heard16

        it "skips other chunks before the audio, of odd and even length" $ do
            forM_ [0, 1, 2, 7, 26, 9000, 9001] $ \size -> do
                reads' (wave [other size, format, audio]) heard16
                reads' (wave [format, other size, audio]) heard16
                reads' (wave [other size, other (size + 1), format, other size, audio]) heard16
            -- What they hold is not read, nor is the value of the padding byte.
            reads' (wave [chunk "LIST" loud, format, chunk "note" (format <> loud), audio]) heard16
            reads' (wave [format, declared "LIST" 3 (Bytes.pack [1, 2, 3, 0xff]), audio]) heard16
            reads' (wave [format, chunk "DATA" loud, chunk "FMT " two16, audio]) heard16

        it "refuses a chunk before the audio that runs past the end of the file" $ do
            forM_ [5, 6, 0x7fffffff, 0x80000000, 0xfffffffe, 0xffffffff] $ \size ->
                refuses (wave [format, declared "LIST" size (Bytes.replicate 4 0)]) ("\"LIST\" chunk declares " ++ show size ++ " bytes, and 4 are left")
            refuses (wave [declared "fmt " 17 (basic pcm16)]) "\"fmt \" chunk declares 17 bytes, and 16 are left"
            refuses (wave [declared "LIST" 0xffffffff (format <> audio)]) "ends too soon"

        it "refuses a file without audio" $ do
            refuses (wave [format, declared "LIST" 4 (Bytes.replicate 4 0)]) "ends before its audio"
            refuses (wave []) "ends before its audio"
            refuses (wave [format]) "ends before its audio"
            refuses (wave [format, Text.pack "data"]) "ends before its audio"
            refuses (wave [format, chunk "data" Bytes.empty]) "has no audio"
            refuses (wave [format, chunk "data" Bytes.empty, audio]) "has no audio"

        it "reads nothing after the first audio" $ do
            forM_ [ [other 3], [other 4], [audio], [loud], [format, loud], [chunk "fmt " (basic float32)]
                  , [declared "LIST" 0xffffffff Bytes.empty], [Text.pack "da"], [Bytes.replicate 100 0xff] ] $ \rest ->
                reads' (wave ([format, audio] ++ rest)) heard16
            forM_ [Bytes.empty, Bytes.pack [0xff], format <> loud] $ \rest ->
                reads' (wave [chunk "fmt " (basic pcm24), declared "data" 3 one24, rest]) heard24

        it "needs exactly one format chunk before the audio" $ do
            refuses (wave [audio]) "has no \"fmt \" chunk"
            refuses (wave [audio, format]) "has no \"fmt \" chunk"
            forM_ [format, chunk "fmt " (basic float32), chunk "fmt " Bytes.empty] $ \second -> do
                refuses (wave [format, second, audio]) "has a second \"fmt \" chunk"
                refuses (wave [format, other 5, second, audio]) "has a second \"fmt \" chunk"

        it "refuses audio that is not whole samples, or is longer than the file" $ do
            forM_ [(pcm16, 2), (pcm24, 3), (float32, 4)] $ \(kind, size) ->
                forM_ [1 .. 3 * size] $ \count ->
                    if count `mod` size == 0
                        then reads' (wav kind (Bytes.replicate count 0)) (replicate (count `div` size) 0)
                        else refuses (wav kind (Bytes.replicate count 0)) "partway through a sample"
            forM_ [5, 6, 0x7fffffff, 0x80000000, 0xfffffffe, 0xffffffff] $ \size ->
                refuses (wave [format, declared "data" size two16]) ("\"data\" chunk declares " ++ show size ++ " bytes, and 4 are left")

        it "refuses every file that ends before its last byte of audio, and reads every longer one" $
            forM_ encodings $ \(kind, extra, bytes, expected) -> do
                let start = wave [other 3, chunk "fmt " (extended kind extra), other 4]
                    whole = start <> declared "data" (toInteger (Bytes.length bytes)) bytes
                    file = whole <> Bytes.replicate (Bytes.length bytes `mod` 2) 0 <> other 5
                forM_ [0 .. Bytes.length file] $ \size ->
                    if size < Bytes.length whole
                        then refuses (Bytes.take size file) ""
                        else reads' (Bytes.take size file) expected

        it "gives an error or a valid recording for many random changes" $ inTemporaryDirectory $ \directory -> do
            let files = concat
                    [ [ wave [other 5, chunk "fmt " (basic kind), other 2, chunk "data" sound, other 3]
                      , wave [chunk "fmt " (extended kind extra), chunk "data" sound] ]
                    | (kind, extra, bytes, _) <- encodings, let sound = Bytes.concat (replicate 6 bytes) ]
                change file seed = foldl' (\bytes n ->
                    let random = scramble (seed * 8 + n)
                        (start, end) = Bytes.splitAt (fromIntegral (random `mod` fromIntegral (Bytes.length bytes))) bytes
                    in start <> Bytes.pack [fromIntegral (random `shiftR` 48)] <> Bytes.drop 1 end) file [0 .. seed `mod` 4]
            outcomes <- forM (zip [1 .. 3000] (cycle files)) $ \(seed, file) -> do
                Bytes.writeFile (directory </> "a.wav") (change file seed)
                result <- loadTake directory "a.wav"
                case result of
                    Left _ -> False <$ (result `blames` (directory, "sample 1: takes 1", "a.wav", ""))
                    Right (Recording hz sound) -> do
                        hz `shouldSatisfy` (\x -> x >= 1 && x <= 384000)
                        Vector.length sound `shouldSatisfy` (> 0)
                        Vector.all (\x -> x >= -1 && x <= 1) sound `shouldBe` True
                        pure True
            length (filter id outcomes) `shouldSatisfy` (\n -> n > 300 && n < 2700)

    describe "limits" $ do
        let limited name parts size check = inTemporaryDirectory $ \directory -> do
                sparse (directory </> name) size parts
                check directory
            header kind bytes = wave [chunk "fmt " (basic kind)] <> declared "data" bytes Bytes.empty
            most = 67108864

        it "loads 2^26 samples and refuses one more without reserving memory" $ do
            limited "a.wav" [(0, header pcm16 (2 * most)), (44, two16), (44 + 2 * most - 2, Bytes.pack [0, 0x40])] (44 + 2 * most) $ \directory -> do
                result <- loadTake directory "a.wav"
                case result of
                    Left err -> expectationFailure (displayException err)
                    Right (Recording hz audio) -> do
                        (hz, Vector.length audio) `shouldBe` (48000, fromInteger most)
                        map (audio Vector.!) [0, 1, 2, 65536, fromInteger most - 2, fromInteger most - 1] `shouldBe` heard16 ++ [0, 0, 0, 0.5]
            forM_ [(pcm16, 2), (pcm24, 3), (float32, 4)] $ \(kind, size) ->
                limited "a.wav" [(0, header kind (size * (most + 1)))] (44 + size * (most + 1)) $ \directory -> do
                    result <- cheaply (loadTake directory "a.wav")
                    result `blames` (directory, "sample 1: takes 1", "a.wav", "is too long: it has 67108865 samples, and the most is 67108864")

        it "refuses the largest length there can be, quickly and in little memory" $
            forM_ [("data", pcm16), ("data", pcm24), ("data", float32), ("LIST", pcm16)] $ \(name, kind) ->
                forM_ [0xffffffff, 0xfffffffe, 0xfffffffc] $ \size -> inTemporaryDirectory $ \directory -> do
                    Bytes.writeFile (directory </> "a.wav") (wave [chunk "fmt " (basic kind), declared name size (Bytes.replicate 12 0)])
                    result <- cheaply (loadTake directory "a.wav")
                    result `blames` (directory, "sample 1: takes 1", "a.wav", "bytes, and 12 are left")

        it "skips more than four gigabytes to the audio, without reading them" $ do
            let start = wave [chunk "fmt " (basic pcm16)] <> declared "LIST" 0xffffffff Bytes.empty
                -- The odd length is padded.
                place = 44 + 0x100000000
            limited "a.wav" [(0, start), (place, audio')] (place + 12) $ \directory ->
                cheaply (loadTake directory "a.wav") >>= (`gives` (48000, heard16))

        it "skips what a format chunk has beyond the format, without reading it" $ do
            let size = 100000001
                place = 20 + size + 1
            limited "a.wav" [(0, wave [declared "fmt " size (basic pcm16)]), (place, audio')] (place + 12) $ \directory ->
                cheaply (loadTake directory "a.wav") >>= (`gives` (48000, heard16))

        it "finds audio in the 1000th chunk and not in the next" $ do
            let gap = 1000000
                spread count = (0, wave [chunk "fmt " (basic pcm16)])
                    : [(36 + n * (gap + 8), declared "LIST" gap Bytes.empty) | n <- [0 .. count - 1]]
                    ++ [(36 + count * (gap + 8), audio')]
                size count = 36 + count * (gap + 8) + 12
            limited "a.wav" (spread 998) (size 998) $ \directory ->
                cheaply (loadTake directory "a.wav") >>= (`gives` (48000, heard16))
            limited "a.wav" (spread 999) (size 999) $ \directory -> do
                result <- loadTake directory "a.wav"
                result `blames` (directory, "sample 1: takes 1", "a.wav", "no audio among its first 1000 chunks")

        it "refuses a named pipe without waiting for a writer" $ inTemporaryDirectory $ \directory -> do
            callProcess "mkfifo" [directory </> "a.wav"]
            createFileLink (directory </> "a.wav") (directory </> "b.wav")
            forM_ ["a.wav", "b.wav"] $ \name -> do
                done <- newEmptyMVar
                -- In a thread of its own, so that a wait inside a system call
                -- still ends the test.
                _ <- forkIO (loadTake directory name >>= putMVar done)
                timeout 10000000 (takeMVar done) >>= maybe (expectationFailure "Still waiting")
                    (`blames` (directory, "sample 1: takes 1", name, "is not an ordinary file"))

        it "refuses a directory and a device" $ inTemporaryDirectory $ \directory -> do
            createDirectory (directory </> "folder.wav")
            createDirectoryLink (directory </> "folder.wav") (directory </> "link.wav")
            forM_ ["folder.wav", "link.wav", "", ".", "/dev/null", "/dev/zero"] $ \name ->
                loadTake directory name >>= (`blames` (directory, "sample 1: takes 1", name, "is not an ordinary file"))

    describe "paths" $ do
        it "finds a file from the directory of the instrument, by any name" $ inTemporaryDirectory $ \directory -> do
            let patches = directory </> "patches"
            mapM_ (createDirectoryIfMissing True) [patches </> "samples" </> "deep", directory </> "other"]
            forM_ [ (patches </> "a.wav", "a.wav"), (patches </> "samples" </> "deep" </> "b.wav", "samples/deep/b.wav")
                  , (directory </> "other" </> "c.wav", "../other/c.wav"), (directory </> "d.wav", directory </> "d.wav")
                  , (patches </> "kick", "kick"), (patches </> "e.flac", "e.flac"), (patches </> "two words.txt", "two words.txt") ] $
                \(place, name) -> do
                    Bytes.writeFile place (wav pcm16 two16)
                    loadTake patches name >>= (`gives` (48000, heard16))
                    -- From here, and from beside other files of the same name.
                    forM_ [(patches, "patch.toml"), (directory, "patches" </> "patch.toml"), (directory </> "other", "../patches/patch.toml")] $
                        \(from, path) -> withCurrentDirectory from $ do
                            result <- loadInstrument path
                            fmap (map stored . takesOf) result `shouldBe` Right [Vector.fromList heard16]

        it "names the sample, the take and the file that is at fault" $ inTemporaryDirectory $ \directory -> do
            Bytes.writeFile (directory </> "good.wav") (wav pcm16 two16)
            Bytes.writeFile (directory </> "bad.wav") (wav pcm16 {channels = 2, align = 4} two16)
            let first' = ["[[sample]]", "key = 1", "takes = ['good.wav', 'good.wav']"]
                second takes = ["[[sample]]", "key = 2", "takes = " ++ show takes] ++ steady
            result <- loadLines directory (first' ++ second ["good.wav", "good.wav", "bad.wav", "missing.wav"])
            result `blames` (directory, "sample 2: takes 3", "bad.wav", "has 2 channels")
            missing <- loadLines directory (first' ++ second ["missing.wav", "bad.wav"])
            missing `blames` (directory, "sample 2: takes 1", "missing.wav", "cannot be read: does not exist")

        it "reports a file that cannot be opened" $ inTemporaryDirectory $ \directory -> do
            createFileLink "nowhere" (directory </> "broken.wav")
            createFileLink "loop.wav" (directory </> "loop.wav")
            Bytes.writeFile (directory </> "plain") two16
            forM_ ["broken.wav", "loop.wav", "plain/a.wav", replicate 5000 'a'] $ \name ->
                loadTake directory name >>= (`blames` (directory, "sample 1: takes 1", name, "cannot be read"))
            result <- loadLines directory (["[[sample]]", "key = 1", "takes = [\"a\\u0000b\"]"] ++ steady)
            either loadErrorField (const Nothing) result `shouldBe` Just "sample 1: takes 1"
            Bytes.writeFile (directory </> "locked.wav") (wav pcm16 two16)
            original <- getPermissions (directory </> "locked.wav")
            setPermissions (directory </> "locked.wav") emptyPermissions
            -- The superuser can read it all the same.
            canRead <- readable <$> getPermissions (directory </> "locked.wav")
            when (not canRead) $
                loadTake directory "locked.wav" >>= (`blames` (directory, "sample 1: takes 1", "locked.wav", "cannot be read: permission denied"))
            setPermissions (directory </> "locked.wav") original

        it "keeps an error to one line when a file name has a line break in it" $ inTemporaryDirectory $ \directory -> do
            let name = "two\nlines.wav"
                shown problem = directory </> "patch.toml" ++ ": sample 1: takes 1: " ++ directory </> "two\\nlines.wav" ++ ": " ++ problem
                fault = loadTake directory name >>= either pure (const (fail "Loaded"))
            missing <- fault
            loadErrorProblem missing `shouldSatisfy` isPrefixOf (directory </> name ++ ": cannot be read: does not exist")
            displayException missing `shouldSatisfy` isPrefixOf (shown "cannot be read: does not exist")
            lines (displayException missing) `shouldBe` [displayException missing]
            Bytes.writeFile (directory </> name) two16
            bad <- fault
            loadErrorProblem bad `shouldBe` directory </> name ++ ": is not a WAV file"
            displayException bad `shouldBe` shown "is not a WAV file"
            Bytes.writeFile (directory </> name) (wav pcm16 two16)
            loadTake directory name >>= (`gives` (48000, heard16))

        it "reads and holds a file once, whatever paths and samples name it" $ inTemporaryDirectory $ \directory -> do
            createDirectory (directory </> "samples")
            let file = wav pcm16 (Bytes.concat (replicate 100000 two16))
            forM_ ["a.wav", "b.wav"] $ \name -> Bytes.writeFile (directory </> "samples" </> name) file
            createFileLink "a.wav" (directory </> "samples" </> "link.wav")
            createDirectoryLink "samples" (directory </> "folder")
            let same = ["samples/a.wav", "samples/a.wav", "./samples/../samples//a.wav", directory </> "samples/a.wav", "samples/link.wav", "folder/a.wav"]
                one names = ["[[sample]]", "key = 1", "takes = " ++ show names]
                loaded result = either (\err -> [] <$ expectationFailure (displayException err)) (pure . takesOf) result
            (single, small) <- allocated (loadLines directory (one ["samples/a.wav"] ++ steady))
            _ <- loaded single
            (result, bytes) <- allocated (loadLines directory (one same ++ one ["samples/b.wav"] ++ one (reverse same) ++ steady))
            takes <- loaded result
            length takes `shouldBe` 13
            [shared (head' takes) recording | recording <- takes] `shouldBe` replicate 6 True ++ [False] ++ replicate 6 True
            -- Two files are read here and one above.
            bytes `shouldSatisfy` (< 3 * small)

        it "judges each path as it is written, whatever other paths name the same file" $ inTemporaryDirectory $ \directory -> do
            createDirectory (directory </> "folder")
            Bytes.writeFile (directory </> "a.wav") (wav pcm16 two16)
            forM_ [("gone.wav", "nowhere.wav"), ("bent.wav", "missing/../a.wav"), ("slash.wav", "a.wav/"), ("good.wav", "a.wav")] $ \(name, target) ->
                createFileLink target (directory </> name)
            let entry names = ["[[sample]]", "key = 1", "takes = " ++ show names]
                -- In one sample and across two, and the field of each path.
                layouts x y =
                    [ (entry [x, y] ++ steady, "sample 1: takes 1", "sample 1: takes 2")
                    , (entry [x] ++ entry [y] ++ steady, "sample 1: takes 1", "sample 2: takes 1") ]
            forM_ [ "a.wav/", "a.wav//", "./a.wav/", "a.wav/.", "a.wav/../a.wav", "missing/../a.wav", "folder/missing/../../a.wav"
                  , directory </> "a.wav/", "gone.wav", "bent.wav", "slash.wav", "good.wav/", "folder", "folder/../a.wav/" ] $ \bad -> do
                alone <- loadTake directory bad
                problem <- either (pure . loadErrorProblem) (const (fail ("Loaded " ++ bad))) alone
                forM_ (layouts "a.wav" bad) $ \(file, _, field) -> do
                    result <- loadLines directory file
                    either (\err -> (loadErrorField err, loadErrorProblem err)) (const (Nothing, "loaded " ++ bad)) result `shouldBe` (Just field, problem)
                forM_ (layouts bad "a.wav") $ \(file, field, _) -> do
                    result <- loadLines directory file
                    either (\err -> (loadErrorField err, loadErrorProblem err)) (const (Nothing, "loaded " ++ bad)) result `shouldBe` (Just field, problem)
            forM_ ["a.wav", "./a.wav", "folder/../a.wav", ".//a.wav", directory </> "a.wav", "good.wav"] $ \good ->
                forM_ (layouts "a.wav" good ++ layouts good "a.wav") $ \(file, _, _) ->
                    loadLines directory file >>= either (expectationFailure . displayException) (\patch -> case takesOf patch of
                        [one, two] -> shared one two `shouldBe` True
                        takes -> length takes `shouldBe` 2)

    describe "samples in an instrument file" $ do
        let write directory names = zipWithM_ (\n name -> do
                Bytes.writeFile (directory </> name) (wav pcm24 (Bytes.concat (map (le 3) (performance n))))) [1 ..] names
            performance n = [toInteger (scramble (n * 1000 + i) `shiftR` 40) - 8388608 | i <- [0 .. 599]]
            recorded n = Recording 48000 (Vector.fromList [fromInteger value / 8388608 | value <- performance n])

        it "loads the guitar chords of the design and plays them as the same value built in Haskell" $
            inTemporaryDirectory $ \directory -> do
                createDirectory (directory </> "samples")
                let names shape = ["samples/a-" ++ shape ++ "-" ++ show n ++ ".wav" | n <- [1 .. 6 :: Int]]
                    lanes = [-1, -0.6, -0.2, 0.2, 0.6, 1]
                    expected = (sampled
                        [ Sample 45 False (45, 45) (0, 127) 1 lanes Nothing (map recorded [1 .. 6]), Sample 57 False (57, 57) (0, 127) 1 lanes Nothing (map recorded [7 .. 12]) ])
                        {amplitudeEnvelope = Envelope 0 0 1 400}
                    chord key name = ["[[sample]]", "key = " ++ show key, "follow_pitch = false", "lanes = [-1.0, -0.6, -0.2, 0.2, 0.6, 1.0]", "takes = ["]
                        ++ ["    " ++ show file ++ "," | file <- names name] ++ ["]", ""]
                write directory (names "low-fifth" ++ names "minor")
                result <- loadLines directory (["# A, with the fifth below the root"] ++ chord "A1" "low-fifth" ++ ["# A minor"] ++ chord "A2" "minor"
                    ++ ["[envelope]", "attack_ms = 0", "decay_ms = 0", "sustain = 1.0", "release_ms = 400"])
                sounds result expected [Event 0 1 (NoteOn 45 127), Event 100 1 (NoteOn 57 90), Event 300 1 (NoteOff 45), Event 700 1 (NoteOn 45 60)] 1400

        it "loads an oscillator, noise and samples together, with every field of a sample" $
            inTemporaryDirectory $ \directory -> do
                write directory ["a.wav", "b.wav", "c.wav"]
                let expected = Instrument [Oscillator Saw 16 0 0.2 0] [Noise Pink 0.1]
                        [Sample 60 True (0, 127) (0, 127) 0.75 [-0.5, 0.25] Nothing [recorded 1, recorded 2], Sample 0 False (0, 0) (0, 127) 1 [0] Nothing [recorded 3]]
                        Nothing (Envelope 1 0 1 5) 0.2 0.9 0.1 Poly [] []
                result <- loadLines directory
                    [ "drive = 0.2", "level = 0.9", "pan = 0.1", "[[oscillator]]", "waveform = 'saw'", "footage = 16", "level = 0.2"
                    , "[[noise]]", "color = 'pink'", "level = 0.1"
                    , "[[sample]]", "key = 'C3'", "follow_pitch = true", "level = 0.75", "lanes = [-0.5, 0.25]", "takes = ['a.wav', 'b.wav']"
                    , "[[sample]]", "key = 0", "takes = ['c.wav']"
                    , "[envelope]", "attack_ms = 1", "decay_ms = 0", "sustain = 1", "release_ms = 5" ]
                -- Key 67 is heard only because the first sample follows pitch.
                sounds result expected [Event 0 1 (NoteOn 67 127), Event 50 1 (NoteOn 0 90), Event 500 1 (NoteOff 67)] 1000

        it "gives optional fields their defaults, each by itself" $ inTemporaryDirectory $ \directory -> do
            write directory ["a.wav"]
            let fields = [ ("follow_pitch = true", \s -> s {sampleFollowsPitch = True, sampleKeys = (0, 127)}), ("level = 0.5", \s -> s {sampleLevel = 0.5})
                         , ("lanes = [1, -1]", \s -> s {sampleLanes = [1, -1]}), ("follow_pitch = false", id), ("lanes = [0]", id), ("level = 1", id)
                         , ("keys = [58, 62]", \s -> s {sampleKeys = (58, 62)}), ("velocity = [1, 80]", \s -> s {sampleVelocities = (1, 80)})
                         , ("keys = [60, 60]", id), ("velocity = [0, 127]", id) ]
                needed = ["[[sample]]", "key = 60", "takes = ['a.wav']"]
                bare = Sample 60 False (60, 60) (0, 127) 1 [0] Nothing [recorded 1]
            loadLines directory (needed ++ steady) >>= (`shouldBe` Right (sampled [bare]))
            forM_ fields $ \(line, change) ->
                loadLines directory (needed ++ [line] ++ steady) >>= (`shouldBe` Right (sampled [change bare]))
            loadLines directory (needed ++ map fst (take 3 fields) ++ steady)
                >>= (`shouldBe` Right (sampled [Sample 60 True (0, 127) (0, 127) 0.5 [1, -1] Nothing [recorded 1]]))

        it "accepts both ends of the ranges of level and lanes and refuses the next value outside, as render does" $ do
            let line name number = ["[[sample]]", "key = 60", "takes = ['a.wav']", name ++ number] ++ steady
                recording = Recording 48000 (Vector.fromList heard16)
                fields = [ ("level = ", id, "level", "sampleLevel", 0, \x -> Sample 60 False (60, 60) (0, 127) x [0] Nothing [recording])
                         , ("lanes = ", \x -> "[0.5, " ++ x ++ "]", "lanes 2", "sampleLanes", -1, \x -> Sample 60 False (60, 60) (0, 127) 1 [0.5, x] Nothing [recording]) ]
            forM_ fields $ \(name, wrap, field, rendered, low, build) -> do
                forM_ [low, 1] $ \x -> inTemporaryDirectory $ \directory -> do
                    Bytes.writeFile (directory </> "a.wav") (wav pcm16 two16)
                    loadLines directory (line name (wrap (show x))) >>= (`shouldBe` Right (sampled [build x]))
                    play (sampled [build x]) [] 1 >>= (`shouldBe` Right [0, 0])
                forM_ [("1.0000000000000002", 1.0000000000000002), (if low == 0 then "-5e-324" else "-1.0000000000000002", if low == 0 then -5e-324 else -1.0000000000000002)
                      , ("nan", 0 / 0), ("inf", 1 / 0), ("-inf", -1 / 0)] $ \(text, x) -> do
                    refusesLines (line name (wrap text)) ("sample 1: " ++ field) "must be from"
                    play (sampled [build x]) [] 1 >>= (`shouldBe` Left (RenderError rendered))

        it "refuses empty lanes and takes, as render does" $ do
            refusesLines (["[[sample]]", "key = 60", "takes = ['a.wav']", "lanes = []"] ++ steady) "sample 1: lanes" "must not be empty"
            refusesLines (["[[sample]]", "key = 60", "takes = []"] ++ steady) "sample 1: takes" "must not be empty"
            let recording = Recording 48000 (Vector.fromList [0])
            play (sampled [Sample 60 False (60, 60) (0, 127) 1 [] Nothing [recording]]) [] 1 >>= (`shouldBe` Left (RenderError "sampleLanes (none)"))
            play (sampled [Sample 60 False (60, 60) (0, 127) 1 [0] Nothing []]) [] 1 >>= (`shouldBe` Left (RenderError "sampleTakes (none)"))

        it "names a field that is missing, unknown or of the wrong type" $ do
            let good = ["[[sample]]", "key = 60", "takes = ['a.wav']"]
                entry fields = good ++ ["[[sample]]"] ++ fields ++ steady
                takes = "takes = ['a.wav']"
            refusesLines (entry [takes]) "sample 2: key" "is required"
            refusesLines (entry ["key = 60"]) "sample 2: takes" "is required"
            refusesLines (entry ["key = 60", takes, "loop = 1"]) "sample 2: loop" "must be a table (found integer)"
            forM_ ["true", "[60]", "{ note = 60 }", "2026-12-22"] $ \value ->
                refusesLines (entry ["key = " ++ value, takes]) "sample 2: key" "must be a note name or a whole number (found"
            forM_ ["1", "'true'", "[]"] $ \value ->
                refusesLines (entry ["key = 60", takes, "follow_pitch = " ++ value]) "sample 2: follow_pitch" "must be true or false (found"
            forM_ ["'1'", "true", "[1]"] $ \value ->
                refusesLines (entry ["key = 60", takes, "level = " ++ value]) "sample 2: level" "must be a number (found"
            forM_ ["0.5", "'0'", "true"] $ \value -> do
                refusesLines (entry ["key = 60", takes, "lanes = " ++ value]) "sample 2: lanes" "must be a list of numbers (found"
                refusesLines (entry ["key = 60", "takes = " ++ value]) "sample 2: takes" "must be a list of file names (found"
            refusesLines (entry ["key = 60", takes, "lanes = [0, '1']"]) "sample 2: lanes 2" "must be a number (found string)"
            refusesLines (entry ["key = 60", "takes = ['a.wav', 1]"]) "sample 2: takes 2" "must be a string (found integer)"
            refusesLines (["[sample]", "key = 60", takes] ++ steady) "sample" "written [[sample]] (found table)"
            refusesLines (["sample = [1]"] ++ steady) "sample 1" "must be a table (found integer)"

        it "reports what is wrong with the file before it reads any audio" $
            refusesLines (["[[sample]]", "key = 60", "takes = ['missing.wav']"] ++ map (\line -> if "sustain" `isPrefixOf` line then "sustain = 2" else line) steady)
                "envelope.sustain" "must be from 0 to 1"

    describe "ranges in an instrument file" $ do
        let file fields = ["[[sample]]", "key = 60", "takes = ['a.wav']"] ++ fields ++ steady
            loads fields expected = inTemporaryDirectory $ \directory -> do
                Bytes.writeFile (directory </> "a.wav") (wav pcm16 two16)
                result <- loadLines directory (file fields)
                either (Left . displayException) (Right . map (\s -> (sampleKeys s, sampleVelocities s)) . instrumentSamples) result
                    `shouldBe` Right [expected]
            second line = ["[[sample]]", "key = 1", "takes = ['a.wav']"] ++ file [line]

        it "are every velocity when absent, and every key only if the sample follows pitch" $ do
            loads [] ((60, 60), (0, 127))
            loads ["follow_pitch = false"] ((60, 60), (0, 127))
            loads ["follow_pitch = true"] ((0, 127), (0, 127))
            loads ["follow_pitch = true", "velocity = [5, 6]"] ((0, 127), (5, 6))
            loads ["follow_pitch = false", "velocity = [5, 6]"] ((60, 60), (5, 6))
            forM_ ["true", "false"] $ \follow -> loads ["follow_pitch = " ++ follow, "keys = [70, 80]"] ((70, 80), (0, 127))

        it "take each key by its number or its name, and velocities from 0 to 127" $ do
            forM_ [ ("[28, 50]", (28, 50)), ("['E1', 'D2']", (40, 50)), ("[40, 'D2']", (40, 50)), ("['E1', 50]", (40, 50)), ("['Db3', 'C#3']", (61, 61))
                  , ("['C-2', 'G8']", (0, 127)), ("[0, 0]", (0, 0)), ("[127, 127]", (127, 127)), ("[0, 127]", (0, 127)), ("[0x10, 0x11]", (16, 17)) ] $
                \(keys, expected) -> loads ["keys = " ++ keys] (expected, (0, 127))
            forM_ [("[0, 0]", (0, 0)), ("[127, 127]", (127, 127)), ("[0, 127]", (0, 127)), ("[1, 80]", (1, 80)), ("[64, 64]", (64, 64))] $
                \(velocities, expected) -> loads ["velocity = " ++ velocities] ((60, 60), expected)

        it "refuse a list of another length, and what is not a list" $
            forM_ [("keys", "a list of two keys"), ("velocity", "a list of two whole numbers")] $ \(field, expected) -> do
                forM_ [("[]", 0), ("[60]", 1), ("[60, 61, 62]", 3), ("[60, 61, 'x', 200]", 4 :: Int)] $ \(value, count) ->
                    refusesLines (second (field ++ " = " ++ value)) ("sample 2: " ++ field) ("must be " ++ expected ++ " (found a list of " ++ show count ++ ")")
                forM_ ["60", "'C3'", "60.0", "true", "{ low = 1, high = 2 }"] $ \value ->
                    refusesLines (second (field ++ " = " ++ value)) ("sample 2: " ++ field) ("must be " ++ expected ++ " (found ")

        it "refuse values that are the wrong way round" $ do
            forM_ ["[61, 60]", "['C#3', 'C3']", "['C#3', 60]", "[127, 0]"] $ \value ->
                refusesLines (second ("keys = " ++ value)) "sample 2: keys" "must have the lower value first"
            forM_ ["[1, 0]", "[80, 79]", "[127, 0]"] $ \value ->
                refusesLines (second ("velocity = " ++ value)) "sample 2: velocity" "must have the lower value first"

        it "refuse one value of the wrong kind or out of range, by its place" $ do
            let both field bad problem = do
                    refusesLines (second (field ++ " = [" ++ bad ++ ", 127]")) ("sample 2: " ++ field ++ " 1") problem
                    refusesLines (second (field ++ " = [0, " ++ bad ++ "]")) ("sample 2: " ++ field ++ " 2") problem
            forM_ ["60.0", "nan", "true", "[60]"] $ \bad -> both "keys" bad "must be a note name or a whole number (found"
            forM_ ["-1", "128", "18446744073709551676", "'H3'", "'G#8'", "'60'"] $ \bad -> both "keys" bad "must be a note from C-2 to G8"
            forM_ ["80.0", "0.0", "1e1", "nan", "inf", "'80'", "'C3'", "true", "[1]"] $ \bad -> both "velocity" bad "must be a whole number (found"
            -- The last three are 60 in 32 and 64 bits, and 0 in 64.
            forM_ ["-1", "128", "4294967356", "18446744073709551676", "-18446744073709551616"] $ \bad ->
                both "velocity" bad ("must be from 0 to 127 (found " ++ bad ++ ")")

        it "load as the same instrument built in Haskell, and render the same" $ inTemporaryDirectory $ \directory -> do
            createDirectory (directory </> "samples")
            let audio n = Bytes.concat [le 2 (toInteger (scramble (n * 1000 + i) `shiftR` 49)) | i <- [0 .. 799]]
                value n = Recording 48000 (Vector.fromList [fromIntegral (scramble (n * 1000 + i) `shiftR` 49) / 32768 | i <- [0 .. 799]])
                expected = sampled
                    [ Sample 45 True (40, 50) (1, 80) 1 [0] Nothing [value 1, value 2], Sample 57 False (48, 60) (70, 127) 0.5 [0] Nothing [value 3] ]
                score = concat [[Event (100 * n) 1 (NoteOn key velocity)] | (n, (key, velocity)) <- zip [0 ..] [(k, v) | k <- [39, 40, 48, 50, 51, 60], v <- [69, 70, 80, 81]]]
            forM_ [("a-soft-1", 1), ("a-soft-2", 2), ("chord", 3)] $ \(name, n) ->
                Bytes.writeFile (directory </> "samples" </> name ++ ".wav") (wav pcm16 (audio n))
            result <- loadLines directory (
                [ "[[sample]]", "key = \"A1\"", "follow_pitch = true", "keys = [\"E1\", \"D2\"]", "velocity = [1, 80]"
                , "takes = [\"samples/a-soft-1.wav\", \"samples/a-soft-2.wav\"]"
                , "[[sample]]", "key = 57", "keys = [48, 'C3']", "velocity = [70, 127]", "level = 0.5", "takes = ['samples/chord.wav']" ] ++ steady)
            sounds result expected {instrumentLevel = 1} score 3000

    describe "loops in an instrument file" $ do
        -- 600 samples at 48000 Hz are 12.5 ms.
        let performance n = [toInteger (scramble (n * 1000 + i) `shiftR` 40) - 8388608 | i <- [0 .. 599]]
            recorded n = Recording 48000 (Vector.fromList [fromInteger value / 8388608 | value <- performance n])
            write directory name format values = Bytes.writeFile (directory </> name) (wav format (Bytes.concat (map (le 3) values)))
            takes names = ["[[sample]]", "key = 60", "takes = " ++ show names]
            second fields = takes ["a.wav"] ++ takes ["a.wav"] ++ fields ++ steady
            refusesLoop fields = refusesLines (second ["loop = " ++ fields])
            -- An instrument whose second sample has a loop and some takes.
            blamesLoop names fields name problem = inTemporaryDirectory $ \directory -> do
                write directory "a.wav" pcm24 (performance 1)
                write directory "short.wav" pcm24 (take 480 (performance 2))
                write directory "slow.wav" pcm24 {rate = 1000} (performance 3)
                result <- loadLines directory (takes ["a.wav", "short.wav"] ++ takes names ++ ["loop = " ++ fields] ++ steady)
                result `blames` (directory, "sample 2: loop.end_ms", name, problem)

        it "are read with all their fields, without a crossfade when it is absent, and not at all when they are absent" $
            forM_ [ ([], Nothing), (["loop = { start_ms = 4.5, end_ms = 9.25, crossfade_ms = 1.5 }"], Just (Loop 4.5 9.25 1.5))
                  , (["loop = { start_ms = 4.5, end_ms = 9.25 }"], Just (Loop 4.5 9.25 0)), (["loop = { end_ms = 12, start_ms = 0 }"], Just (Loop 0 12 0))
                  , (["[sample.loop]", "start_ms = 4", "end_ms = 9", "crossfade_ms = 4"], Just (Loop 4 9 4)) ] $ \(fields, expected) ->
                inTemporaryDirectory $ \directory -> do
                    write directory "a.wav" pcm24 (performance 1)
                    result <- loadLines directory (takes ["a.wav"] ++ fields ++ steady)
                    result `shouldBe` Right (sampled [Sample 60 False (60, 60) (0, 127) 1 [0] expected [recorded 1]])

        it "need a start and an end, and no field that is unknown or of the wrong type" $ do
            refusesLoop "{ end_ms = 9 }" "sample 2: loop.start_ms" "is required"
            refusesLoop "{ start_ms = 4 }" "sample 2: loop.end_ms" "is required"
            refusesLoop "{}" "sample 2: loop.start_ms" "is required"
            refusesLoop "{ start_ms = 4, end_ms = 9, fade_ms = 1 }" "sample 2: loop.fade_ms" "is not a known field"
            forM_ ["true", "[4, 9]", "'4'", "4.5"] $ \value -> refusesLoop value "sample 2: loop" "must be a table (found"
            forM_ ["'4'", "true", "[4]"] $ \value -> do
                refusesLoop ("{ start_ms = " ++ value ++ ", end_ms = 9 }") "sample 2: loop.start_ms" "must be a number (found"
                refusesLoop ("{ start_ms = 4, end_ms = " ++ value ++ " }") "sample 2: loop.end_ms" "must be a number (found"
                refusesLoop ("{ start_ms = 4, end_ms = 9, crossfade_ms = " ++ value ++ " }") "sample 2: loop.crossfade_ms" "must be a number (found"

        it "keep to the rules of render, and are refused before any audio is read" $ do
            forM_ ["-5e-324", "-1", "nan", "inf", "-inf"] $ \value -> do
                refusesLoop ("{ start_ms = " ++ value ++ ", end_ms = 9 }") "sample 2: loop.start_ms" "must be finite and not negative"
                refusesLoop ("{ start_ms = 4, end_ms = " ++ value ++ " }") "sample 2: loop.end_ms" "must be finite and not negative"
                refusesLoop ("{ start_ms = 4, end_ms = 9, crossfade_ms = " ++ value ++ " }") "sample 2: loop.crossfade_ms" "must be finite and not negative"
            refusesLoop "{ start_ms = 9, end_ms = 9 }" "sample 2: loop.end_ms" "must be after start_ms, which is 9.0 (found 9.0)"
            refusesLoop "{ start_ms = 9.000000000000002, end_ms = 9 }" "sample 2: loop.end_ms" "must be after start_ms"
            refusesLoop "{ start_ms = 4, end_ms = 9, crossfade_ms = 4.000000000000001 }" "sample 2: loop.crossfade_ms" "must be no longer than start_ms, which is 4.0"
            refusesLoop "{ start_ms = 6, end_ms = 9, crossfade_ms = 3.0000000000000004 }" "sample 2: loop.crossfade_ms" "must be no longer than the loop"

        it "must end within every take, which the error names, once rounded to its samples" $ do
            -- The short one has 480 samples, 10 ms.
            blamesLoop ["short.wav"] "{ start_ms = 1, end_ms = 10.02 }" "short.wav" "must not be after the end of the recording, which has 480 samples at 48000 Hz (found 10.02)"
            blamesLoop ["a.wav", "short.wav", "a.wav"] "{ start_ms = 1, end_ms = 12 }" "short.wav" "must not be after the end"
            blamesLoop ["short.wav", "a.wav"] "{ start_ms = 1, end_ms = 1e308 }" "short.wav" "must not be after the end"
            blamesLoop ["a.wav", "slow.wav"] "{ start_ms = 1, end_ms = 1.4 }" "slow.wav" "must be at least one sample after start_ms, at 1000 Hz (found 1.4)"
            inTemporaryDirectory $ \directory -> do
                write directory "a.wav" pcm24 (performance 1)
                write directory "short.wav" pcm24 (take 480 (performance 2))
                forM_ ["10", "10.01", "10.000000000000002"] $ \end -> do
                    result <- loadLines directory (takes ["a.wav", "short.wav"] ++ ["loop = { start_ms = 1, end_ms = " ++ end ++ " }"] ++ steady)
                    either (Left . displayException) (Right . length . takesOf) result `shouldBe` Right 2

        it "can differ between samples that name the same file, which is held once" $ inTemporaryDirectory $ \directory -> do
            write directory "a.wav" pcm24 (performance 1)
            let entry key loop = ["[[sample]]", "key = " ++ show (key :: Int), "level = 0.5", "takes = ['a.wav']"] ++ loop
                file = entry 60 ["loop = { start_ms = 1, end_ms = 5 }"] ++ entry 61 ["loop = { start_ms = 5, end_ms = 12.5, crossfade_ms = 2.5 }"] ++ entry 62 []
                audio = recordingAudio (recorded 1)
            Right patch <- loadLines directory (file ++ steady)
            and (zipWith shared (takesOf patch) (drop 1 (takesOf patch))) `shouldBe` True
            forM_ [(60, endless 3000 (48, 240, 0) audio), (61, endless 3000 (240, 600, 120) audio), (62, audio <> Vector.replicate 2400 0)] $ \(key, expected) ->
                play patch [Event 0 1 (NoteOn key 127)] 3000 >>= (`shouldBe` Right (concat [[x / 2, x / 2] | x <- Vector.toList expected]))
            -- Each keeps to the file by itself.
            forM_ [(1, "12.52", "5"), (2, "5", "12.52")] $ \(place, one, two) -> do
                result <- loadLines directory (entry 60 ["loop = { start_ms = 1, end_ms = " ++ one ++ " }"] ++ entry 61 ["loop = { start_ms = 1, end_ms = " ++ two ++ " }"] ++ steady)
                result `blames` (directory, "sample " ++ show (place :: Int) ++ ": loop.end_ms", "a.wav", "must not be after the end")

        it "load as the same instrument built in Haskell, and render the same" $ inTemporaryDirectory $ \directory -> do
            forM_ [1, 2, 3] $ \n -> write directory (show n ++ ".wav") pcm24 (performance n)
            let expected = sampled
                    [ Sample 57 True (0, 127) (0, 127) 0.2 [-1, 1] (Just (Loop 4.2 11.3 0.9)) [recorded 1, recorded 2], Sample 60 False (60, 60) (0, 127) 0.3 [0] Nothing [recorded 3] ]
            result <- loadLines directory (
                [ "[[sample]]", "key = 'A2'", "follow_pitch = true", "lanes = [-1, 1]", "level = 0.2", "takes = ['1.wav', '2.wav']"
                , "loop = { start_ms = 4.2, end_ms = 11.3, crossfade_ms = 0.9 }"
                , "[[sample]]", "key = 60", "level = 0.3", "takes = ['3.wav']" ] ++ steady)
            sounds result expected [Event 0 1 (NoteOn 60 127), Event 900 1 (NoteOn 45 90), Event 3000 1 (NoteOff 60), Event 3500 1 (NoteOn 69 60)] 5000

    describe "keys" $ do
        let keyed value = ["[[sample]]", "key = " ++ value, "takes = ['a.wav']"] ++ steady
            keysOf values = inTemporaryDirectory $ \directory -> do
                Bytes.writeFile (directory </> "a.wav") (wav pcm16 two16)
                forM values $ \value -> either (Left . displayException) (Right . map sampleKey . instrumentSamples) <$> loadLines directory (keyed value)
            quoted text = "'" ++ text ++ "'"
            rejected value found = refusesLines (keyed value) "sample 1: key" found

        it "names every key, with C3 as key 60" $ do
            let all' = take 128 [name ++ show n | n <- [-2 .. 8 :: Int], name <- words "C C# D D# E F F# G G# A A# B"]
            keysOf (map quoted all') >>= (`shouldBe` [Right [key] | key <- [0 .. 127]])
            length (nub all') `shouldBe` 128
            keysOf (map quoted ["C-2", "G8", "C3", "A3", "C1", "A1", "A2", "B2", "C-1", "C0"])
                >>= (`shouldBe` map (Right . (: [])) [0, 127, 60, 69, 36, 45, 57, 59, 12, 24])

        it "reads flats, and sharps and flats that cross an octave" $
            keysOf (map quoted ["Db3", "Eb3", "Gb3", "Ab3", "Bb3", "Fb3", "E#3", "Cb3", "B#2", "Cb-1", "B#-2", "Gb8", "F#8", "Db-2", "B#-3"])
                >>= (`shouldBe` map (Right . (: [])) [61, 63, 66, 68, 70, 64, 65, 59, 60, 11, 12, 126, 126, 1, 0])

        it "reads whole numbers from 0 to 127, and refuses a decimal" $ do
            keysOf (map show [0 .. 127 :: Int]) >>= (`shouldBe` [Right [key] | key <- [0 .. 127]])
            keysOf ["0x3c"] >>= (`shouldBe` [Right [60]])
            -- The last three are key 60 in 32 and 64 bits, and key 0 in 64.
            forM_ ["-1", "128", "4294967356", "18446744073709551676", "-18446744073709551616"] $ \number ->
                rejected number ("(found " ++ number ++ ")")
            forM_ ["60.0", "60.5", "0.0", "6e1", "nan"] $ \number -> rejected number "must be a note name or a whole number (found float)"

        it "refuses names outside the range, and what is not a name" $ do
            forM_ ["Cb-2", "B-3", "G#8", "Ab8", "A8", "C9", "Cb9", "C-3", "C99999999999999999999"] $ \name ->
                rejected (quoted name) ("must be a note from C-2 to G8 or a whole number from 0 to 127 (found " ++ show name ++ ")")
            forM_ ["", "C", "3", "60", "c3", "H3", "C##3", "Cbb3", "C#", "C 3", " C3", "C3 ", "C+3", "C03", "C-0", "C3.0", "C#b3", "CB3", "C3C3", "-2"] $ \name ->
                rejected (quoted name) "must be a note from C-2 to G8"
  where
    audio' = chunk "data" two16
    head' takes = case takes of
        recording : _ -> recording
        [] -> error "No takes"

    -- The loaded instrument is the one built in Haskell, and so is its sound.
    sounds result expected score frames = case result of
        Left err -> expectationFailure (displayException err)
        Right patch -> do
            (patch == expected) `shouldBe` True
            heard <- play patch score frames
            wanted <- play expected score frames
            fmap (any (/= 0)) heard `shouldBe` Right True
            (heard == wanted) `shouldBe` True
