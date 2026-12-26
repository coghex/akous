-- | Finding the tracks in a folder.
module TrackLists (spec) where

import Akous
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket_, displayException)
import Control.Monad (forM_, when)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Builder as Builder
import Data.List (isPrefixOf, sortOn)
import System.Directory
import System.FilePath (takeDirectory, (</>))
import System.Process (callProcess)
import System.Timeout (timeout)
import Temporary (inTemporaryDirectory)
import Test.Hspec
import TrackList

-- Write files with their folders, in this order.
withFiles :: [(FilePath, String)] -> IO a -> IO a
withFiles files action = inTemporaryDirectory $ \directory -> withCurrentDirectory directory $ do
    createDirectory "music"
    forM_ files $ \(name, contents) -> do
        createDirectoryIfMissing True (takeDirectory ("music" </> name))
        Builder.writeFile ("music" </> name) (Builder.stringUtf8 contents)
    action

-- A track whose score does not exist, with a title or without.
titled :: String -> String
titled name = "title = '" ++ name ++ "'\n" ++ plain
plain :: String
plain = "score = 'none.mid'\n"

-- Paths here are in the folder, and problems are as they are printed. In a thread of
-- its own, so that waiting for a pipe ends the test.
gives :: [Entry] -> [String] -> Expectation
gives entries problems = do
    done <- newEmptyMVar
    _ <- forkIO (listTracks "music" >>= putMVar done)
    found <- timeout 10000000 (takeMVar done) >>= maybe (fail "Still waiting") pure
    fmap (map displayException) found `shouldBe` (map placed entries, map ("music/" ++) problems)
  where
    placed (Track track) = Track (inside track)
    placed (Heading name path tracks) = Heading name ("music" </> path) (map inside tracks)
    inside track = track {listedPath = "music" </> listedPath track}

one :: String -> FilePath -> Entry
one name path = Track (listed name path)

-- One without a text about itself.
listed :: String -> FilePath -> Listed
listed name path = Listed name path Nothing

nowhere, locked :: String
nowhere = "does not exist (No such file or directory)"
locked = "permission denied (Permission denied)"

-- Do something while nobody may use a file or folder, if this user can be kept out.
withLocked :: FilePath -> IO a -> IO a
withLocked path action = do
    original <- getPermissions path
    bracket_ (setPermissions path emptyPermissions) (setPermissions path original) $ do
        superuser <- readable <$> getPermissions path
        when superuser $ pendingWith "This user is refused nothing"
        action

spec :: Spec
spec = do
    describe "the entries" $ do
        it "are none for a folder without tracks" $ do
            withFiles [] $ gives [] []
            withFiles [("notes/a.txt", plain), ("notes/deep/b.wav", "")] $ gives [] []

        it "are the tracks directly in the folder, and one for each folder in it that has any" $
            withFiles
                [ ("caves.toml", plain), ("ash.toml", titled "Zero")
                , ("single/x.toml", titled "Alone"), ("far/down/there/far-off.toml", plain), ("empty/notes.txt", "")
                , ("old_songs/b.toml", titled "Second"), ("old_songs/one/a.toml", titled "Third"), ("old_songs/one/two/c.toml", titled "First") ] $
                gives
                    [ one "Alone" "single/x.toml", one "Caves" "caves.toml", one "Far off" "far/down/there/far-off.toml"
                    , Heading "Old songs" "old_songs"
                        [listed "First" "old_songs/one/two/c.toml", listed "Second" "old_songs/b.toml", listed "Third" "old_songs/one/a.toml"]
                    , one "Zero" "ash.toml" ] []

        it "have the path that opens the track, from the folder as it was given" $
            withFiles [("a/x.toml", plain), ("b.toml", plain)] $ do
                createDirectoryLink "music" "link"
                whole <- makeAbsolute "music"
                forM_ [("music", "music/"), ("music/", "music/"), ("./music", "./music/"), ("link", "link/"), (whole, whole ++ "/")] $ \(folder, start) ->
                    listTracks folder >>= (`shouldBe` ([one "B" (start ++ "b.toml"), one "X" (start ++ "a/x.toml")], []))
                withCurrentDirectory "music" $ listTracks "." >>= (`shouldBe` ([one "B" "./b.toml", one "X" "./a/x.toml"], []))

        it "are only files with a score at their top level" $
            withFiles
                [ ("tone.toml", "[[oscillator]]\nwaveform = 'sine'\n"), ("kit.toml", "[keys]\nC1 = { instrument = 'tone.toml' }\n")
                , ("strike.toml", "instruments = ['tone.toml']\nkey = 'C3'\n"), ("empty.toml", ""), ("inner.toml", "[a]\nscore = 'none.mid'\n")
                , ("a.TOML", plain), ("a.toml.bak", plain), ("toml", plain), ("a.txt", "= =") ] $ gives [] []

        it "are any files with one, whatever else is wrong with them" $
            withFiles
                [ ("unknown.toml", "colour = 1\n" ++ plain), ("no-score.toml", plain), ("number.toml", "score = 1\n")
                , ("table.toml", "[score]\n"), ("dotted.toml", "score.a = 1\n")
                , ("title-number.toml", "title = 1\n" ++ plain), ("title-empty.toml", titled ""), ("title-spaces.toml", titled "  ")
                , ("title-line.toml", "title = \"a\\nb\"\n" ++ plain), ("title-escape.toml", "title = \"\\u001B[31m\"\n" ++ plain)
                , ("about.toml", "about = 1\n" ++ titled "Good") ] $
                gives [ one "Dotted" "dotted.toml", one "Good" "about.toml", one "No score" "no-score.toml", one "Number" "number.toml", one "Table" "table.toml"
                      , one "Title empty" "title-empty.toml", one "Title escape" "title-escape.toml", one "Title line" "title-line.toml"
                      , one "Title number" "title-number.toml", one "Title spaces" "title-spaces.toml", one "Unknown" "unknown.toml" ] []

        it "leave out what is hidden" $
            withFiles [(".hidden.toml", plain), (".toml", plain), (".broken.toml", "="), (".git/a.toml", plain), ("a/.b/c.toml", plain), ("a/.c.toml", plain), ("a/d.toml", plain)] $ do
                gives [one "D" "a/d.toml"] []
                -- Unless it is the folder that was asked for.
                listTracks "music/.git" >>= (`shouldBe` ([one "A" "music/.git/a.toml"], []))

        it "include a folder whose name ends as a track's does" $
            withFiles [("one.toml/a.toml", plain), ("the-wall.toml/a.toml", plain), ("the-wall.toml/b.toml", plain), ("none.toml/a.txt", "")] $
                gives [one "A" "one.toml/a.toml", Heading "The wall" "the-wall.toml" [listed "A" "the-wall.toml/a.toml", listed "B" "the-wall.toml/b.toml"]] []

    describe "links and pipes" $ do
        it "counts a link to a file as that file, and follows none to a folder" $
            withFiles [("a/x.toml", titled "Wall"), ("a/tone.toml", steadyTone), ("b/notes.txt", "")] $ do
                createDirectory "away"
                Builder.writeFile "away/y.toml" (Builder.stringUtf8 plain)
                createFileLink "../a/x.toml" "music/b/link.toml"
                createFileLink "../a/tone.toml" "music/b/tone.toml"
                createFileLink "../../away/y.toml" "music/b/y-link.toml"
                createDirectoryLink "../away" "music/away"
                createDirectoryLink "../away" "music/away.toml"
                createDirectoryLink ".." "music/a/up"
                createDirectoryLink ".." "music/a/up.toml"
                createDirectoryLink "." "music/a/self"
                gives [Heading "B" "b" [listed "Wall" "b/link.toml", listed "Y link" "b/y-link.toml"], one "Wall" "a/x.toml"] []

        it "reports a link that leads nowhere, if it could be a track" $ withFiles [("a.toml", plain)] $ do
            createFileLink "away.toml" "music/b.toml"
            createFileLink "c.toml" "music/c.toml"
            createFileLink "away.wav" "music/d.wav"
            createDirectoryLink "away" "music/e"
            gives [one "A" "a.toml"]
                ["b.toml: cannot be read: " ++ nowhere, "c.toml: cannot be read: invalid argument (Too many levels of symbolic links)"]

        it "never opens a pipe" $ withFiles [("a.toml", plain)] $ do
            callProcess "mkfifo" ["music/b.toml", "music/c"]
            createFileLink "b.toml" "music/d.toml"
            gives [one "A" "a.toml"] []

    describe "the names" $ do
        it "are made from those of files and folders" $
            [nameOf name | name <- ["first-wall.toml", "first-wall", "a_b--c.toml", "ALL Caps", "x.toml.toml", "über.toml", "3.5.toml", "-a.toml"]]
                `shouldBe` ["First wall", "First wall", "A b  c", "ALL Caps", "X.toml", "Über", "3.5", " a"]

        it "have a question mark for each character that a title could not contain" $ do
            nameOf "a\nb\ESC[31m\x2028\x2029\x9b\DEL\t.toml" `shouldBe` "A?b?[31m?????"
            -- A byte that is not text, as the system gives it.
            nameOf "a\xdcff.toml" `shouldBe` "A?"
            let bad = "a\nb\ESC[31m\x2028"
            withFiles [(bad ++ ".toml", plain), (bad ++ "/a.toml", plain), (bad ++ "/b.toml", plain)] $ do
                gives [Heading "A?b?[31m?" bad [listed "A" (bad ++ "/a.toml"), listed "B" (bad ++ "/b.toml")], one "A?b?[31m?" (bad ++ ".toml")] []
                (entries, _) <- listTracks "music"
                mapM doesFileExist [path | Track (Listed _ path _) <- entries] >>= (`shouldBe` [True])

    describe "the text about a track" $ do
        it "is beside its name, and is none if it has none that is valid" $ do
            let about value = "about = " ++ value ++ "\n" ++ plain
                with name path text = Listed name path (Just text)
            withFiles
                [ ("a.toml", about "'Slow and dense.'"), ("b.toml", plain), ("c.toml", about "\"One\\r\\n\\ntwo\""), ("d.toml", about "1"), ("e.toml", about "''")
                , ("f.toml", about "\"a\\u001B[31m\""), ("g.toml", "title = 1\n" ++ about "'Good'"), ("h.toml", "about = 'Not a track'\n")
                , ("k/one.toml", about "'First'"), ("k/two.toml", about "'Second'") ] $
                gives [ Track (with "A" "a.toml" "Slow and dense."), one "B" "b.toml", Track (with "C" "c.toml" "One\n\ntwo"), one "D" "d.toml", one "E" "e.toml"
                      , one "F" "f.toml", Track (with "G" "g.toml" "Good"), Heading "K" "k" [with "One" "k/one.toml" "First", with "Two" "k/two.toml" "Second"] ] []

    describe "the order" $ do
        it "is that of the names shown, whatever their case, and then of the paths" $
            withFiles
                [ ("9.toml", titled "beta"), ("8.toml", titled "Alpha"), ("7.toml", titled "GAMMA"), ("6.toml", titled "alpha"), ("5.toml", titled "ALPHA"), ("4.toml", titled "Ärger"), ("3.toml", titled "ähnlich")
                , ("beta/2.toml", titled "same"), ("beta/1.toml", titled "Same"), ("beta/0.toml", titled "z"), ("beta/x/1.toml", titled "SAME") ] $
                gives [ one "ALPHA" "5.toml", one "alpha" "6.toml", one "Alpha" "8.toml", one "beta" "9.toml"
                      , Heading "Beta" "beta" [listed "Same" "beta/1.toml", listed "same" "beta/2.toml", listed "SAME" "beta/x/1.toml", listed "z" "beta/0.toml"]
                      , one "GAMMA" "7.toml", one "ähnlich" "3.toml", one "Ärger" "4.toml" ] []

        it "is not that in which the system lists files" $ do
            let names = [[a, b] | a <- "abcdef", b <- "uvwxyz"]
                shuffled = sortOn (\name -> sum (map fromEnum name) * 7919 `mod` 101) names
                files = [(start ++ name ++ ".toml", titled "Same") | start <- ["", "d/"], name <- shuffled]
                broken = [("e/" ++ name ++ ".toml", "=") | name <- shuffled]
            withFiles (files ++ broken) $ do
                (entries, problems) <- listTracks "music"
                [path | Track (Listed _ path _) <- entries] `shouldBe` ["music/" ++ name ++ ".toml" | name <- names]
                [map listedPath tracks | Heading _ _ tracks <- entries] `shouldBe` [["music/d/" ++ name ++ ".toml" | name <- names]]
                map loadErrorFile problems `shouldBe` ["music/e/" ++ name ++ ".toml" | name <- names]

    describe "the problems" $ do
        it "are files that are not valid TOML, and hide nothing else" $
            withFiles
                [ ("wall/good.toml", titled "Good"), ("wall/bad.toml", "score = 'a'\nb = = 1\n"), ("bad.toml", "score = 'a'\nscore = 'b'\n")
                , ("a/b/bad.toml", "title = 'a\ESC'"), ("z.toml", plain) ] $ do
                Bytes.writeFile "music/a/bytes.toml" (Bytes.pack [0x23, 0xff, 0x0a])
                gives [one "Good" "wall/good.toml", one "Z" "z.toml"]
                    [ "a/b/bad.toml: line 1: lexical error: control characters prohibited", "a/bytes.toml: is not UTF-8 text"
                    , "bad.toml: line 2: score is defined more than once", "wall/bad.toml: line 2: parse error: unexpected '='" ]

        it "are files that cannot be read" $
            withFiles [("a.toml", plain), ("b/bad.toml", plain), ("b/good.toml", plain)] $ withLocked "music/b/bad.toml" $
                gives [one "A" "a.toml", one "Good" "b/good.toml"] ["b/bad.toml: cannot be read: " ++ locked]

        it "are folders that cannot be listed" $
            withFiles [("a.toml", plain), ("b/x/a.toml", plain), ("b/good.toml", plain), ("c/a.toml", plain)] $
                withLocked "music/b/x" $ withLocked "music/c" $
                    gives [one "A" "a.toml", one "Good" "b/good.toml"] ["b/x: cannot be listed: " ++ locked, "c: cannot be listed: " ++ locked]

        it "are paths whose kind cannot be found out" $
            withFiles [("a.toml", plain), ("b/a.toml", plain), ("b/c/d.toml", plain)] $ withLocked "music/b" $ do
                -- It can be listed, and nothing more.
                setPermissions "music/b" (setOwnerReadable True emptyPermissions)
                gives [one "A" "a.toml"] ["b/a.toml: cannot be read: " ++ locked, "b/c: cannot be read: " ++ locked]

        it "are only the folder that was given, if it cannot be opened" $ withFiles [("a.toml", plain)] $ do
            let only folder problem = fmap (map displayException) <$> listTracks folder >>= (`shouldBe` ([], [folder ++ ": " ++ problem]))
            only "nothing" ("cannot be listed: " ++ nowhere)
            only "music/a.toml" "is not a folder"
            callProcess "mkfifo" ["pipe"]
            only "pipe" "is not a folder"
        it "are only the folder that was given, if it cannot be listed" $ withFiles [("a.toml", plain)] $
            withLocked "music" $ fmap (map displayException) <$> listTracks "music" >>= (`shouldBe` ([], ["music: cannot be listed: " ++ locked]))

    describe "the effects in a folder" $ do
        let effect name = "title = '" ++ name ++ "'\n" ++ untitled
            untitled = "instruments = []\n"
            holds expected problems = fmap (map displayException) <$> listEffects "music"
                >>= (`shouldBe` ([listed name ("music" </> path) | (name, path) <- expected], map ("music/" ++) problems))
        it "are those at any depth, in the order of their names and then of their paths" $
            withFiles
                [ ("z.toml", effect "beta"), ("a/b/c/low_thud.toml", untitled), ("a/b/2.toml", effect "Beta"), ("y.toml", effect "Alpha"), ("b.toml", effect "BETA")
                , ("wall.toml", plain), ("a/tone.toml", steadyTone), ("notes.txt", untitled) ] $
                holds [("Alpha", "y.toml"), ("Beta", "a/b/2.toml"), ("BETA", "b.toml"), ("beta", "z.toml"), ("Low thud", "a/b/c/low_thud.toml")] []
        it "are any files with instruments at their top level, whatever else is wrong with them" $
            withFiles
                [ ("number.toml", "instruments = 1\n"), ("table.toml", "[instruments]\n"), ("unknown.toml", "colour = 1\nabout = 'Bang'\n" ++ untitled), ("title-line.toml", "title = \"a\\nb\"\n" ++ untitled)
                , ("inner.toml", "[a]\ninstruments = []\n"), ("both.toml", untitled ++ plain) ] $ do
                (found, problems) <- listEffects "music"
                ([(name, path) | Listed name path _ <- found], problems)
                    `shouldBe` ([("Both", "music/both.toml"), ("Number", "music/number.toml"), ("Table", "music/table.toml"), ("Title line", "music/title-line.toml"), ("Unknown", "music/unknown.toml")], [])
        it "follow the rules for hidden files and links, and give their problems in the order of the paths" $
            withFiles [("a/x.toml", untitled), (".hidden.toml", untitled), (".git/a.toml", untitled), ("b/bad.toml", "= ="), ("a/z.toml", "a = 1\na = 2\n")] $ do
                createFileLink "a/x.toml" "music/link.toml"
                createDirectoryLink "a" "music/folder"
                createFileLink "away.toml" "music/c.toml"
                callProcess "mkfifo" ["music/pipe.toml"]
                holds [("Link", "link.toml"), ("X", "a/x.toml")]
                    ["a/z.toml: line 2: a is defined more than once", "b/bad.toml: line 1: parse error: unexpected '='", "c.toml: cannot be read: " ++ nowhere]
        it "are none in a folder without any, and in none" $ withFiles [("a.toml", plain)] $ do
            holds [] []
            fmap (map displayException) <$> listEffects "nothing" >>= (`shouldBe` ([], ["nothing: cannot be listed: " ++ nowhere]))
            fmap (map displayException) <$> listEffects "music/a.toml" >>= (`shouldBe` ([], ["music/a.toml: is not a folder"]))
        it "are the six of the portfolio" $ do
            (found, problems) <- listEffects "portfolio"
            ([(name, path) | Listed name path _ <- found], problems)
                `shouldBe` ([(name, "portfolio/effects/" ++ path ++ ".toml") | (name, path) <- [("Buzz", "buzz"), ("Signal", "signal"), ("Strike", "strike"), ("Thud", "thud"), ("Tick", "tick"), ("Vent", "vent")]], [])

    it "finds the portfolio piece" $ do
        (entries, problems) <- listTracks "portfolio"
        ([Track track {listedAbout = Nothing} | Track track <- entries], length entries, problems)
            `shouldBe` ([one "First wall" "portfolio/first-wall/first-wall.toml"], 1, [])
        [text | Track (Listed _ _ (Just text)) <- entries] `shouldSatisfy` all ("A drone, with a sequence" `isPrefixOf`)
        length [() | Track (Listed _ _ (Just _)) <- entries] `shouldBe` 1
        -- By its title, and not only by the name of its file.
        written <- readFile "portfolio/first-wall/first-wall.toml"
        filter ("title" `isPrefixOf`) (lines written) `shouldBe` ["title = \"First wall\""]
  where
    steadyTone = "[[oscillator]]\nwaveform = 'sine'\n"
