# Akous

Akous is a Haskell library for game music and sound effects. It is being built
to perform MIDI scores live on synthesized and sampled instruments, with
effects mixed into the same output.

**Status:** just started. The library builds but does not play anything yet.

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

## License

[GPL-3.0-only](LICENSE)
