# Akous vision

Approved by the owner on 22 December 2026.

This records what Akous is for and the choices that should hold as it grows.
New owner decisions can revise any of it. Keep the principle IDs stable.

## What Akous is

Akous is a Haskell library that plays music and sound effects for a game. It
performs composed scores live, on synthesized and sampled instruments, and
mixes effects into the same output. A small command-line tool plays and renders
the same material without a game.

Its first consumer is Widdershins, a game built on the
[Hetoimasia](https://github.com/coghex/hetoimasia) engine. Widdershins will pin
a revision of Akous, so the two can develop side by side at their own pace.

## Principles

### V-1. A generic library with a particular purpose

Akous knows nothing about any game. Which event makes which sound, when a track
starts and what the player hears underground are the game's rules, and they
live with the game.

It is still built for one game first. Where a choice suits that game and would
look odd in a general audio library, choose what suits the game. Generality
nobody has asked for is not a goal.

Akous does not depend on Hetoimasia. The game connects the two in a thin
adapter, so neither project's pin constrains the other.

### V-2. Scores are performed, not played back

Music is a composed MIDI score performed live by Akous's instruments. The score
and the instruments stay separate, so changing a patch changes the performance
without touching the composition.

Pausing music releases the sounding notes and lets their tails decay. Resuming
continues from the same place in the score.

### V-3. Synthesis and samples are equal partners

An instrument can be synthesized, sampled or both layered together. A score
does not know or care which it is playing.

Percussion is a first-class need: drum kits, where each note selects its own
sound, belong in the instrument model from the start.

Instruments can play chords, and the mix is stereo. Alternatim plays one note at
a time on each channel and renders scores in mono, which suited chant but would
not suit this palette.

### V-4. Music and effects share one mix

An effect can be a sample or a synthesized sound, as an instrument can. Effects
and music meet in one mixer and one output, drawing on the same palette.

They are treated differently on the way there (V-8). Each has its own
processing, level and limit on simultaneous voices. Compression and saturation
of the music never touch the effects, and a burst of effects cannot cut off the
music.

### V-5. A solid player first, with room to grow

The first version plays MIDI files well. Two later capabilities shape its
boundaries without being built yet:

- **Generated music.** The player consumes timed musical events. A MIDI file is
  one source of them. A generator could later be another, with no change to the
  instruments or the mixer.
- **Music that reacts to the game.** Outside control of tempo, parts or
  intensity should be an addition at that same boundary.

Do not add placeholder APIs, settings or modules for either. Keeping the
boundary clean is the preparation.

### V-6. Sound never stutters and never disturbs the game

A garbage collection pause or a busy frame should not be audible. Synthesis,
sample playback and mixing therefore run in a C core that never waits on
Haskell. Haskell loads files, prepares scores and instruments, and directs the
core.

Games see only a Haskell library. How much of the work happens in C is an
internal detail, free to change.

Around that core:

- Loading, decoding and preparation finish before a sound is played.
- Requests from the game return immediately and are bounded. Under overload an
  extra effect is skipped and what is already playing continues.
- A missing audio device or a broken asset produces a clear report and silence.
  It does not stop the game.
- Audio never feeds back into game state.

### V-7. Files and a small command-line tool

Instruments, effects and track settings are plain text files that a person or
an agent can read and edit. There is no graphical interface and no patch
editor.

The command-line tool stays simple: choose a track, press play, hear it.
Pause, stop, seek and effect triggers sit beside that. It uses the same library
the game does, so what is heard there is what the game will play.

The tool can also render to a WAV file. Automated checks use that path and make
no sound. How something sounds is the owner's judgment.

### V-8. Its own sound

Most game audio is pleasant, generic and soon muted. Akous is for something
distinctive enough that many people will not like it.

The first game is dark science fiction. Its music joins slow, dense black metal,
drone and noise with early electronic music, and is mostly instrumental. The
reference in the owner's mind is the fourth track of The Ruins of Beverast's
*Rain Upon the Impure*, "Blood Vaults". Around it sit Burzum, Ulver, The Body,
Sunn O))) and Godspeed You! Black Emperor on one side, and Depeche Mode,
Kraftwerk, Paul Lansky and Aphex Twin on the other. They guide the sound.
The compositions are original.

**Music is dense and far away. Effects are sharp and close.** Contrast keeps
them apart, so the music does not have to be thin or step aside:

- Music is a compressed, saturated wall with softened attacks. It feels quieter
  than it is and sits audibly in the background.
- Effects are crisp and dynamic, each with a clear place in space.

This asks a few things of the instruments and mixer: distortion, compression and
reverb across a group of instruments, chords recorded as chords, several takes
of a note, long sounds that loop smoothly, and changes that unfold over minutes.

Samples are recorded by the owner in their own studio, from a guitar and
amplifier, an analog synthesizer and an analog drum machine. The recordings
live in this repository under its license. Do not add public sample libraries.
Until the recordings exist, use synthesized instruments.

Akous carries a small portfolio of tracks and effects that shows what it can do
and gives changes something real to be heard against.

The portfolio belongs to Akous. The game's own soundtrack and effects live in
Widdershins.

## What came before

Akous takes ideas from two earlier projects. It is a fresh start, and code is
not carried over by default.

**Alternatim**, a Rust sound layer for a medieval strategy game, works very
well. Keep its simple player, its live performance of MIDI scores, instruments
written as text, synthesized and sampled layers in one instrument, and bounded
effects playing over the music. Its medieval repertoire and instruments stay
with it.

**Idou**, a Haskell engine, set out to phrase music dynamically from the
beginning. That goal, and a patch editor to serve it, arrived before a solid
player existed. The interface grew too large and was mostly unusable. The
lesson is order: get the player right, then extend it.

## Not in the first version

- Generated or reactive music
- A graphical interface or patch editor
- Audio recording or live MIDI input
- Spatial audio beyond level and pan

## Open question

**How should the world shape an effect?** A clear place in space is central to
V-8. The first milestone needs only level and pan. Spatial audio for effects
follows it and needs its own design discussion: distance, echo underground, muffling through rock, and how the game
describes any of these to Akous.
