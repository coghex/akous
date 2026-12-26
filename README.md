# Akous

Akous is a Haskell library for game music and sound effects. It is being built
to perform MIDI scores live on synthesized and sampled instruments, with
effects mixed into the same output.

**Status:** early. The library loads tracks, instruments and MIDI scores from
files, and plays a track live through the sound card, with pause, seek and volume, and
effects over it. A player in the terminal plays a folder of tracks, with a panel for effects.
Akous also renders music and effects to memory or a WAV file.

The [vision](docs/vision.md) describes where it is going:

- Instruments, effects and track settings are plain text files.
- Synthesis and mixing run in a C core, behind a Haskell interface.
- A small command-line tool plays and renders the same material without a game.

Its first consumer is Widdershins, a game built on the
[Hetoimasia](https://github.com/coghex/hetoimasia) engine. Akous depends on
neither.

## Build

Requires GHC 9.14.1 and Cabal 3.18.1.0.

```sh
cabal build
```

The player's screen needs the development files of ncurses, which macOS has. On Debian and
Ubuntu they are in `libncurses-dev`. A project that uses only the library does not need them.

## Play tracks in the terminal

From the root of the repository, the first command writes stand-ins for the recordings of
the piece in `portfolio`, and the second opens the player on that folder:

```sh
cabal run stand-ins
cabal run exe:akous -- play
```

For other tracks, name their folder: `cabal run exe:akous -- play FOLDER`. With `--silent`
before the folder it uses no sound card and makes no sound.

| Key | Action |
| --- | --- |
| `j` `k`, `↓` `↑` | Move down or up in the pane in use |
| `l`, `→` | Open a folder, or go to a track's details |
| `h`, `←` | Close a folder, or go back to the tracks |
| `Esc` | Go back to the tracks |
| `Enter` | Open or close a folder, or play a track |
| `Space` | Pause or go on |
| `s` | Stop, and go back to the beginning |
| `r`, `F` | Go back or forward 10 seconds |
| `p` | Play the current track from its beginning |
| `R` | Repeat the track when it finishes, or not |
| `-`, `+` | In the details, with Level highlighted, change the track's level |
| `f` | Open or close the effects panel |
| `q`, `Ctrl-C` | Quit |

`Enter` reads the track's files again, so a change to them is heard at once. An error in
them is shown, and what is playing goes on. Without a current track, `Space` and `p` play the
highlighted one.

The effects panel lists every [effect file](#add-effects-to-a-render) at any depth in the
folder. They play over the music, or without any:

| Key, with the panel open | Action |
| --- | --- |
| `Enter` | Play the highlighted effect |
| `1` to `9` | Play one of the first nine, whichever is highlighted |
| `l`, `→` | Go to the effect's details |
| `h`, `←`, `Esc` | Go back to the list, and from there close the panel |
| `-`, `+` | In the details, with Level highlighted, change the effect's level from the next time |

The other keys do what they do elsewhere. The sign beside an effect is `●` for a moment when it
is played, `○` when it is ready, `·` until it is loaded, and `!` if it has an error. The details
show the error. The status line says when an effect was skipped because too many sound at once.

To hear a change to an effect, close the panel and open it again. That reads all effects again in
the background. Until one is ready its earlier version plays. An effect that has not changed goes
on as it was. One that has changed begins anew, so notes of the version before do not count for
its limit.

## Render a track

A track is a text file that joins a MIDI score to its instruments:

```toml
score = "first-wall.mid"

[channels]
1 = { instrument = "drone.toml", group = "wall" }
3 = { instrument = "bass.toml" }

[groups.wall]
drive = 0.3
reverb = { amount = 0.35, decay_seconds = 4.5 }
```

This renders it to a 48 kHz, 24-bit stereo WAV file, without opening an audio
device:

```sh
cabal run exe:akous -- render wall.toml wall.wav
```

The design lists every field of an
[instrument](docs/designs/first-player.md#3-instrument-files), of a
[track](docs/designs/first-player.md#4-tracks-and-effects) and of an
[effect](docs/designs/first-player.md#effect-files).

## Add effects to a render

An effect is a text file too. It plays one note of one of its instruments, a little different
each time:

```toml
title = "Strike"
instruments = ["strike-1.toml", "strike-2.toml"]
key = "C3"
hold_ms = 400
pitch_variation_cents = 60
level_variation_db = 2
limit = 3
```

This renders the track with the effect over it, at 1.5 and at 2 seconds:

```sh
cabal run exe:akous -- render --effect strike.toml@1.5 --effect strike.toml@2 wall.toml wall.wav
```

At most `limit` notes of an effect sound at once, and 16 of all effects together. One more
is skipped, and the command says how many were.

## Play a track live

A program opens the system's default output, plays tracks through it and triggers effects
over them. Each request returns at once, and `status` says where the music is:

```haskell
import Akous
import Control.Concurrent (threadDelay)

main :: IO ()
main = withAkous defaultSettings $ \akous -> do
    track <- loadTrack "wall.toml" >>= either (fail . show) pure
    prepared <- prepareTrack akous track >>= either (fail . show) pure
    _ <- play akous prepared
    _ <- setMusicLevel akous 0.5
    _ <- seek akous 60
    effect <- loadEffect "strike.toml" >>= either (fail . show) pure
    strike <- prepareEffect akous effect >>= either (fail . show) pure
    threadDelay 5000000
    _ <- trigger akous strike (Placement 1 0)
    threadDelay 5000000
    status akous >>= print
```

Build it with GHC's `-threaded`. Without a sound card the music keeps its time in
silence, and `status` says why. A program's own tests can ask for that with
`defaultSettings {settingsOutput = Silence}`. [`example/`](example) is a small project
that does so, and the design describes
[every function](docs/designs/first-player.md#5-what-a-game-sees).

## First wall

[`portfolio/first-wall/`](portfolio/first-wall) holds an original piece of about two
minutes: a drone, a sequence over it, slow drums, and then a wall of guitars and a choir.
From the root of the repository, the first command writes stand-ins for the guitar
recordings, and the second renders the piece:

```sh
cabal run stand-ins
cabal run exe:akous -- render portfolio/first-wall/first-wall.toml first-wall.wav
```

Everything in it can be edited: the score in any MIDI editor, and the rest as text.

The guitars are recordings of whole chords, six performances of each. To replace a
stand-in, put a recording with the same name in `portfolio/first-wall/samples/`:

| Files | Chord | Frets, low E first | Format | Least length | Loop |
| --- | --- | --- | --- | --- | --- |
| `a-minor-1.wav` to `a-minor-6.wav` | A minor | x02210 | mono WAV | 7000 ms | 2000 to 7000 ms, crossfade 1000 ms |
| `b-flat-major-7-1.wav` to `b-flat-major-7-6.wav` | B flat major 7 | x13231 | mono WAV | 7000 ms | 2000 to 7000 ms, crossfade 1000 ms |
| `g-minor-add-9-1.wav` to `g-minor-add-9-6.wav` | G minor add 9 | 355335 | mono WAV | 7000 ms | 2000 to 7000 ms, crossfade 1000 ms |
| `f-major-7-1.wav` to `f-major-7-6.wav` | F major 7 | 133210 | mono WAV | 7000 ms | 2000 to 7000 ms, crossfade 1000 ms |

- The stand-ins are picked fast all the way through. Keep a recording as loud from the
  start of its loop to the end, or the loop will be heard to swell.
- 48 kHz and 24 bits are best. Any rate up to 384 kHz can be read, and so can 16-bit
  integers and 32-bit float.
- The loops are in `guitar.toml`, one for each chord. For shorter recordings, change them
  there.
- `cabal run stand-ins` leaves every file that is there already. With `-- --replace` it
  writes all 24 stand-ins again, over your recordings too.
- Git ignores the folder.

## The portfolio's effects

[`portfolio/effects/`](portfolio/effects) holds six effects. All of them are synthesized, so
they need no recordings:

| File | Title | What it is |
| --- | --- | --- |
| `strike.toml` | Strike | Metal hit hard: a bright crack and a short ring |
| `thud.toml` | Thud | A heavy, low blow, felt more than heard |
| `tick.toml` | Tick | A very short, dry click, for a choice that was made |
| `buzz.toml` | Buzz | A short, rough, low buzz, for one that was refused |
| `vent.toml` | Vent | Air let out under pressure |
| `signal.toml` | Signal | A cold electronic tone of two notes at once |

This renders all six over First wall, first in its quiet beginning and then during the wall:

```sh
cabal run stand-ins
cabal run exe:akous -- render \
  --effect portfolio/effects/strike.toml@5 --effect portfolio/effects/strike.toml@70 \
  --effect portfolio/effects/thud.toml@9 --effect portfolio/effects/thud.toml@75 \
  --effect portfolio/effects/tick.toml@13 --effect portfolio/effects/tick.toml@80 \
  --effect portfolio/effects/buzz.toml@17 --effect portfolio/effects/buzz.toml@85 \
  --effect portfolio/effects/vent.toml@21 --effect portfolio/effects/vent.toml@90 \
  --effect portfolio/effects/signal.toml@25 --effect portfolio/effects/signal.toml@95 \
  portfolio/first-wall/first-wall.toml effects.wav
```

Comments in the files say what the settings are for. The tests check that each effect starts
at once, ends in time and peaks between 0.25 and 0.5 of full scale. If one does not after a
change, its instruments' `level` is the first thing to adjust.

## First listen

This renders a short original piece, a dense wall of chords with sharp pick
strikes over it, to a 48 kHz, 24-bit stereo WAV file:

```sh
cabal run first-listen -- first-listen.wav
```

It never opens an audio device. It prints the length, the peak level and whether
the output had to be clamped. The guitars are synthesized stand-ins until the
recordings exist.

Options change how hard the music is compressed, how much top end it loses, its
ceiling and the number of guitar lanes. To list them with their defaults:

```sh
cabal run first-listen -- --help
```

## License

[GPL-3.0-only](LICENSE)
