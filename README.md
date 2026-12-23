# Akous

Akous is a Haskell library for game music and sound effects. It is being built
to perform MIDI scores live on synthesized and sampled instruments, with
effects mixed into the same output.

**Status:** early. The library loads tracks, instruments and MIDI scores from
files, and renders music and effects to memory or a WAV file. It does not play to a
sound card yet.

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
[instrument](docs/designs/first-player.md#3-instrument-files) and of a
[track](docs/designs/first-player.md#4-tracks-and-effects).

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
