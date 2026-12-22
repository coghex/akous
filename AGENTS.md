# Working in Akous

Akous is a Haskell library, with a C core, that plays music and sound effects
for a game. This file says **how to work** here, for every agent. `CLAUDE.md`
imports it; do not keep rules anywhere else.

What to build and why lives elsewhere, in this order of authority:

1. [docs/vision.md](docs/vision.md): the owner's direction and principles
   (V-1 to V-8).
2. [docs/designs/first-player.md](docs/designs/first-player.md): the working
   plan for the first milestone. Field names and details may improve through
   normal issue review. A change of direction goes to the owner.

If the code, the design and the vision disagree, stop and ask the owner. Never
change the vision or the design to fit code, or quietly pick one side.

## Build and test

Requires GHC 9.14.1 and Cabal 3.18.1.0. `cabal.project` selects the compiler.

```sh
cabal build all
cabal test all
```

There is no test suite yet. The change that adds one, or that alters these
commands, updates this section.

- **Automated checks are silent.** They render to memory or to a temporary
  file. Never open an audio device or play sound in a test, in CI or while
  checking your own work.
- **The owner judges how it sounds.** Tests can show timing, pitch, levels and
  identical output, never that something sounds good. A change that alters
  sound gives the exact command that renders it to a WAV file.
- CI runs on GitHub-hosted runners only. Never add a self-hosted runner.

## The C core

One C function produces the next block of audio, for the sound card and for
offline rendering alike (design section 1). That function:

- never allocates, locks, reads files or calls Haskell;
- reads only data prepared in advance, which does not change while in use;
- takes commands from a fixed-size queue, and a sender is told at once when it
  is full;
- returns finished tracks and samples through a second queue, and Haskell frees
  them;
- gives the same output at any block size.

The core knows nothing about MIDI files. Games see only the Haskell library.

## Boundaries

- Akous depends on neither Hetoimasia nor Widdershins, and names no game in its
  code, tests or defaults.
- `~/work/alternatim` and `~/work/idou` are sources of ideas. Read them, never
  edit them, and do not port code by default.
- The owner records the samples. Never add sample libraries or recordings. Use
  synthesized stand-ins until the recordings exist.
- No placeholder APIs or settings for later features (V-5). Add a dependency
  only for a concrete use.
- Never commit rendered audio or build output.

## Delivery

The GitHub-project rules in the owner's global instructions apply. The tracker
is GitHub `coghex/akous`, the default branch is `master`, and the primary
checkout is `~/work/akous`.

Report what happened, including failing output and skipped steps. Describe
nothing as done before it is.

Keep this file short. It holds rules for how to work, with no history. Put a
subsystem's rules in the document that owns them and link to it.
