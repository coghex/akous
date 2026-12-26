# The first player: C core and instrument files

Status: proposed, 22 December 2026, and partly built. Sections 3 and 4 say which
instrument, track and effect fields can be read today. New ones will come as real
patches are written.

This covers how Akous turns a score, some instruments and a burst of effects
into sound. It serves the first milestone in the [vision](../vision.md): one
MIDI track played well from the command line, with effects over it.

## 1. Who does what

| Haskell | C core |
| --- | --- |
| Reads track, instrument and effect files | Runs oscillators, samples, filters and envelopes |
| Parses MIDI and turns it into timed events | Performs those events at the exact sample |
| Decodes and checks samples before playback | Mixes groups, music and effects |
| Sends commands and reads status | Fills the sound card's buffer |

One C function produces the next block of audio. The sound card calls it when
playing, and Akous calls it in a loop when rendering a WAV. Both paths
therefore sound the same, and tests need no audio device.

Rules for that function:

- It never allocates, locks, reads files or calls Haskell.
- Everything it reads is prepared in advance and does not change while in use.
- Commands arrive through a fixed-size queue. When it is full, the sender is
  told at once.
- Finished tracks and samples go back through a second queue, and Haskell frees
  them.
- The result does not depend on the block size.

[miniaudio](https://miniaud.io) opens the device. Akous reads WAV files itself,
and does its own mixing, because groups, shared distortion and exact event timing
are the heart of the project.

### Scores and seeking

Haskell converts a MIDI file into a list of events, each with a frame number,
channel, and note or controller change. The core knows nothing about MIDI
files, which keeps V-5 open: something else could supply those events later.

What is read from a Standard MIDI File:

| | |
| --- | --- |
| Read | Formats 0 and 1, timed in ticks per quarter note. Notes and controller changes on channels 1 to 16. Tempo changes, which apply to every track whichever one holds them. The end of each track, the last of which is the length of the score. |
| Skipped | Program changes, pitch bend and aftertouch. System exclusive events. Every other meta event, such as names, lyrics, markers, and time and key signatures. Chunks of an unknown type. What these hold is not checked, only that it fits. Extra bytes in the header are skipped too. |
| Refused | Format 2, SMPTE timing and malformed files. A file is malformed if its header, chunks, delta times, events or meta events break the structure that the standard gives them, or a chunk type is not four printable ASCII characters. The error gives the byte and the track. |

Each time is worked out exactly from the start of the score, and then rounded to
the nearest frame. Events at the same tick follow the order of the tracks. An
instrument responds only to the controllers that its `[controls]` name (section 3).

### Playing from any place

What the core plays is in two parts. The **material** is everything prepared from a
track: its events, instruments and recordings. It never changes, and several
performances can share it. A **performance** is one playing of it: the voices, the
settings that controls move, and the state of every compressor, filter and reverb.

A performance can start at any frame. It is made off the audio thread, and then nothing
heard before that frame sounds in it. Every setting is where it would be there, also
within a move, and every note has the takes that it would have had.

- **Pause** releases the notes that are held and stops the score. What is already sounding
  dies away, reverb included, and no setting moves.
- **Resume** goes on from the same frame. The notes that are held there start again from
  their beginning, in the order in which they first started. Then the score goes on.
- **A performance that starts within the score** does the same with the notes held there,
  so a seek and a pause at one place bring back the same notes.

A note comes back if it started before that frame and the score still holds it after that
frame, unless another note has cut it or its recordings have all run out. It is the same
note as before, with the same takes and the same noise.

## 2. The signal path

```text
notes → voices → instrument → group → music bus ─┐
                                                  ├→ output
effects → voices ───────────────→ effects bus ───┘
```

- **Voice:** one sounding note, with its own oscillators or samples, formants, filter
  and envelope.
- **Instrument:** its notes added together, then optional drive, level and pan.
  Drive is for synthesized instruments. It comes after the notes are summed, as
  it would in an amplifier. Recorded guitar already carries the sound of its own
  amplifier and gets none.
- **Group:** several instruments sharing drive, compression and reverb. This is
  where a wall of sound is made.
- **Music bus:** compression, saturation and a softened top end. This makes the
  music dense and distant.
- **Effects bus:** level only. It has none of the music's processing.

There is no compressor or limiter across the final output, because it would
blunt the effects. The music bus instead has a fixed ceiling that leaves room
above it for effects. A plain safety clamp guards the output, and a render
reports if it was ever reached.

While one track fades out under another, or under itself after a seek, all music together
stays under the highest ceiling of the performances that sound, so effects keep their
room then too. It is a plain limit on their sum, and changes nothing while one
performance sounds alone.

Voices come from two fixed pools. When music runs out, it takes the quietest
note already fading, then the oldest. When effects run out, the new one is
skipped.

Each fading note is judged by itself, by the highest level it has played in
about the last 25 ms, after its formants, filter and drive and at its current envelope,
and at the level of its instrument at that frame.
In a note's first 25 ms this is an estimate, because the note has not shown its
level yet. The estimate accounts for the formants and the filter, with its cutoff as the score will
move it, but may still misjudge some notes. A note that a pause released in that time, or that
came back after one, is judged by the highest level it has played so far instead.

A note that a mono instrument or a choke cuts (section 3) counts as fading from the frame of
the cut, and the cut is part of its current envelope. If it is cut in its first
25 ms, the estimate leaves out what it would only have played after the cut had
freed its voice.

## 3. Instrument files

Instruments are TOML. The signal path is fixed: sources, formants, filter, envelope,
drive. There is no patch-cable graph. Idou had one and it took over the project.

### Fields

These can be read today:

| Table | Field | Value | When absent |
| --- | --- | --- | --- |
| top level | `mode` | `"poly"` or `"mono"` | `"poly"` |
| | `drive` | 0 to 1 | 0 |
| | `level` | 0 to 1 | 1 |
| | `pan` | -1 to 1 | 0 |
| `[[oscillator]]` | `waveform` | `"sine"`, `"saw"` or `"square"` | required |
| | `footage` | above zero | 8 |
| | `detune_cents` | any number | 0 |
| | `level` | 0 to 1 | 1 |
| | `pan` | -1 to 1 | 0 |
| `[[noise]]` | `color` | `"white"` or `"pink"` | required |
| | `level` | 0 to 1 | 1 |
| `[[sample]]` | `key` | a note name, or a whole number from 0 to 127 | required |
| | `takes` | a list of WAV files | required |
| | `follow_pitch` | `true` or `false` | `false` |
| | `keys` | the lowest and highest key, each written as `key` is | every key if `follow_pitch` is true, otherwise only `key` |
| | `velocity` | the lowest and highest velocity, whole numbers from 0 to 127 | `[0, 127]` |
| | `lanes` | a list of pan positions, -1 to 1 | `[0.0]` |
| | `level` | 0 to 1 | 1 |
| | `loop` | a loop | the sample plays once |
| a loop | `start_ms` | zero or more | required |
| | `end_ms` | zero or more, after `start_ms` | required |
| | `crossfade_ms` | from zero to the shorter of `start_ms` and the loop | 0 |
| `[[formant]]` | `hz` | 20 to 20000 | required |
| | `q` | 0.1 to 100 | required |
| | `gain` | 0 to 8 | 1 |
| `[filter]` | `kind` | `"ladder"` | required |
| | `cutoff_hz` | 20 to 20000 | required |
| | `resonance` | 0 to 1 | 0 |
| | `envelope` | an envelope | see below |
| | `envelope_octaves` | any number | 0 |
| | `velocity_octaves` | any number | 0 |
| `[envelope]` | `attack_ms` | zero or more | required |
| | `decay_ms` | zero or more | required |
| | `sustain` | 0 to 1 | required |
| | `release_ms` | zero or more | required |
| `[controls]` | a controller, `cc0` to `cc127` | a control | no controls |
| a control | `setting` | `"filter.cutoff_hz"` or `"level"` | required |
| | `from`, `to` | what the setting can be | required |

- An instrument needs at least one source, an `[[oscillator]]`, a `[[noise]]` or a
  `[[sample]]`, and an `[envelope]`. Formants and the filter are optional, and are not
  sources.
- A `"poly"` instrument plays its notes over each other. A `"mono"` one plays one
  note at a time: when a note starts, every other note of the instrument is cut,
  held or not. A cut note fades to nothing in a straight line over 5 ms, on top of
  its own envelopes and before the drive, and does not come back when the new note
  ends. Of several notes that start at one frame, only the last sounds.
- A note with no source cuts nothing, and nor does an effect that is
  skipped. Two channels with the same mono instrument do not cut each other, and
  neither do two effects, or music and effects.
- Formants are resonances that stay in place while the melody moves. Each is a band-pass
  filter over the sum of a note's sources: a steady tone at `hz` comes through at
  `gain`, and a higher `q` lets less through beside it. The note is then the sum of what
  they let through, before the filter, the envelope and the drive, and nothing of the
  sound from before them is left. A note ends when it would without them, even if they
  would still ring.
- A filter's `envelope` has the same four fields, all required. It can be left
  out only when `envelope_octaves` is zero.
- A note name is a letter from A to G, an optional `#` or `b`, and an octave. C3
  is middle C, key 60. Key 0 is C-2 and key 127 is G8.
- A sample plays for each note whose key is in `keys` and whose velocity is in
  `velocity`. Each is a list of exactly two values, both included, with the lower
  first. They can be equal. Ranges choose which samples play and nothing else.
- With `follow_pitch` a sample is transposed by the distance from `key`, which does
  not have to be in `keys`. Without it the sample sounds as recorded on every key it
  covers.
- Every sample that covers a note plays, together with the oscillators and noise.
  Oscillators and noise are sources for every note. In an instrument without them, a
  note that no sample covers has no source: it takes no voice and no take. An effect
  like that is refused.
- A sample keeps its place in its takes for each key, and moves on only when it plays
  there.
- `lanes` and `takes` cannot be empty. Each take is a path relative to the
  instrument file. A file named more than once is read and held once.
- A `loop` applies to each take of its sample. When a held note reaches `end_ms` it
  goes on from `start_ms`, and what comes after `end_ms` is never heard. It goes round
  until the note has been released and has faded out, so a note can last longer than its
  recording.
- `crossfade_ms` is the last part of the loop, in which it fades at equal power into
  what comes just before `start_ms`. That suits a sound that changes, such as a chord. A
  loop of exact cycles of a steady tone needs none: at equal power it would grow louder
  in the middle. A crossfade of two loud parts can go beyond full level, and is mixed
  like any other sound.
- The times of a loop are times in the recording, before any transposition. In each
  take they are rounded to the nearest sample, with half a sample going later. There
  the loop must be at least one sample long, and must not end after the recording. An
  error in this names the field and the WAV file.
- A take is a mono RIFF WAV file of 16-bit integers, 24-bit integers or 32-bit
  float, at 1 to 384000 Hz. It has at most 2^26 samples, about 23 minutes at 48
  kHz.
- A control lets the score move a setting of the instrument. The controller's value 0
  asks for `from`, 127 for `to`, and those between for values at equal steps, which for
  the cutoff are equal musical distances. The ends can be equal, and `to` can be the
  lower.
- The setting has its own value from the file until the first change of its controller.
  From the frame of each change it takes 50 ms to move, in a straight line or for the
  cutoff in octaves, from where it is to the value asked for. A change during a move
  starts from where the setting is by then.
- A control moves the whole instrument on its channel: notes that sound, notes that fade
  and notes to come. The filter's envelope and velocity move the cutoff from there, and
  the level comes after the drive. An effect always plays with the values in the file.
- Two controllers cannot move one setting, and the cutoff needs a `[filter]`. A
  controller is written in its plain form, so `cc074` is an unknown field.
- Every number must be finite, and a whole number can stand for a decimal. A key or
  a velocity must be a whole number, so `80.0` is refused.
  `footage` and `detune_cents` must together give a finite pitch above zero at
  every key.
- Any other field or table is an error, so a misspelling is never ignored.
- Errors name the file and the field, with entries in a list counted from one:
  `bass.toml: oscillator 2: waveform: is required`. Broken TOML gives its line. An
  error in a take also names the WAV file.
- Limits that depend on the sample rate are checked when rendering. The cutoff and the
  `hz` of a formant, for example, must be below half the rate.

### Drone

```toml
[[oscillator]]
waveform = "saw"
footage = 16
detune_cents = -4.0
level = 0.5
pan = -0.6

[[oscillator]]
waveform = "saw"
footage = 16
detune_cents = 5.0
level = 0.5
pan = 0.6

[[noise]]
color = "pink"
level = 0.08

[filter]
kind = "ladder"
cutoff_hz = 240
resonance = 0.35

[envelope]
attack_ms = 4000
decay_ms = 0
sustain = 1.0
release_ms = 9000

[controls]
cc74 = { setting = "filter.cutoff_hz", from = 120, to = 2400 }
```

Here the score can open the filter over three minutes, with a slow run of changes of
controller 74.

### Sequence bass

```toml
mode = "mono"

[[oscillator]]
waveform = "square"
footage = 16
level = 0.8

[filter]
kind = "ladder"
cutoff_hz = 180
resonance = 0.5
envelope_octaves = 3.0
velocity_octaves = 1.0
envelope = { attack_ms = 1, decay_ms = 160, sustain = 0.0, release_ms = 60 }

[envelope]
attack_ms = 1
decay_ms = 220
sustain = 0.4
release_ms = 60
```

### Pad and choir

A pad has slow envelopes and wide detuned oscillators. A choir is a pad with
`[[formant]]` entries, the fixed resonances that give Alternatim's choir its vowels:

```toml
[[oscillator]]
waveform = "saw"
footage = 8
detune_cents = -7.0
level = 0.4
pan = -0.7

[[oscillator]]
waveform = "saw"
footage = 8
detune_cents = 6.0
level = 0.4
pan = 0.7

[[formant]]
hz = 420
q = 4.2
gain = 2.1

[[formant]]
hz = 820
q = 6.5
gain = 1.45

[[formant]]
hz = 2300
q = 8.0
gain = 0.65

[envelope]
attack_ms = 700
decay_ms = 0
sustain = 1.0
release_ms = 1600
```

### Guitar chords

Each recording is a complete chord, played through the amplifier and captured
by its microphones. Akous never builds a guitar chord out of single notes,
because the notes have to distort together.

One key plays one recorded chord of any shape. By convention the note name is
the chord's root and the octave selects the shape, so a score stays readable:

```toml
# A, with the fifth below the root
[[sample]]
key = "A1"
follow_pitch = false
lanes = [-1.0, -0.6, -0.2, 0.2, 0.6, 1.0]
takes = [
    "samples/a-low-fifth-1.wav",
    "samples/a-low-fifth-2.wav",
    "samples/a-low-fifth-3.wav",
    "samples/a-low-fifth-4.wav",
    "samples/a-low-fifth-5.wav",
    "samples/a-low-fifth-6.wav",
]

# A minor
[[sample]]
key = "A2"
follow_pitch = false
lanes = [-1.0, -0.6, -0.2, 0.2, 0.6, 1.0]
takes = [
    "samples/a-minor-1.wav",
    "samples/a-minor-2.wav",
    "samples/a-minor-3.wav",
    "samples/a-minor-4.wav",
    "samples/a-minor-5.wav",
    "samples/a-minor-6.wav",
]

[envelope]
attack_ms = 0
decay_ms = 0
sustain = 1.0
release_ms = 400
```

Until the recordings exist, a synthesized stand-in plays the same keys with
oscillators tuned to the chord and `drive` standing in for the amplifier.

`lanes` is the wall. It plays several separate performances at once, each at
its own pan position. Repeated notes rotate which take goes to which lane. With
one lane, takes simply alternate, which keeps fast picking from sounding like a
machine gun.

A sample can cover a range of keys and of velocities, so soft and hard playing can
have recordings of their own:

```toml
[[sample]]
key = "A1"
follow_pitch = true
keys = ["E1", "D2"]
velocity = [1, 80]
takes = ["samples/a-soft-1.wav", "samples/a-soft-2.wav"]
```

A loop lets a note be held for longer than its recording:

```toml
loop = { start_ms = 4200, end_ms = 13800, crossfade_ms = 900 }
```

### Drum kit

A kit maps keys to ordinary instruments, so any drum can also be an effect. With
C3 as middle C, these are the usual drum keys, with the kick on key 36:

```toml
[keys]
C1  = { instrument = "kick.toml" }
D1  = { instrument = "snare.toml", pan = 0.1 }
"F#1" = { instrument = "hat-closed.toml", choke = "hat" }
"A#1" = { instrument = "hat-open.toml", choke = "hat", level = 0.8 }
E1  = { instrument = "tom.toml", key = "G2" }
```

A channel of a track can name a kit where it names an instrument. A file with a
`keys` field at its top level is a kit, and `keys` is then its only field. Each entry
is named by its key, a note name or a whole number from 0 to 127 written plainly. All
of this can be read today:

| Field of an entry | Value | When absent |
| --- | --- | --- |
| `instrument` | path of an instrument file | required |
| `key` | the key that the instrument plays | the entry's own key |
| `level` | 0 to 1 | 1 |
| `pan` | -1 to 1 | 0 |
| `choke` | a name, not empty | no choke |

- A kit has at least one entry, and no two for one key, such as `C#1` and `Db1`. An
  entry cannot name another kit.
- Each entry is an instrument of its own, as if it had a channel to itself, even
  where two name one file. Its level and pan apply after those of the instrument, and
  then the sound goes to the group of the kit's channel, or to the music bus.
- A note goes to the entry for its key, and its note-off to the same entry. A note-off
  releases a drum like any note, so a drum that should ring on needs a long
  `release_ms`.
- A note on a key that the kit does not list is an error, so that no part goes missing
  silently. A note-off alone on such a key is dropped.
- A controller change on the kit's channel goes to every entry, and moves those whose
  instruments have a control for it.
- When a note starts on an entry with a `choke` name, every other note of the entries
  with that name is cut, earlier notes of the same entry included. The cut is that of a
  `"mono"` instrument, with the same rules, and an entry that is both cuts once. A name
  belongs to its kit and channel, so two channels with one kit do not cut each other.
- Paths are relative to the kit. An error names each file on the way:
  `wall.toml: channels.10.instrument: kit.toml: keys."F#1".instrument: hat.toml: ...`.

## 4. Tracks and effects

A track joins a score to its instruments and groups:

```toml
score = "first-wall.mid"

[channels]
1 = { instrument = "drone.toml", group = "wall" }
2 = { instrument = "chord.toml", group = "wall" }
3 = { instrument = "bass.toml" }
10 = { instrument = "kit.toml", group = "wall" }

[groups.wall]
drive = 0.3
compress = { threshold_db = -24, ratio = 4, attack_ms = 5, release_ms = 250 }
reverb = { amount = 0.35, decay_seconds = 4.5 }
```

These can be read today:

| Table | Field | Value | When absent |
| --- | --- | --- | --- |
| top level | `title` | text on one line, not only spaces | no title |
| | `about` | text on any number of lines, not only spaces | no text |
| | `score` | path of a MIDI file | required |
| | `tail_seconds` | 0 to 600 | 10 |
| `[channels]` | a MIDI channel, `1` to `16` | a table with `instrument` and `group` | at least one channel |
| a channel | `instrument` | path of an instrument file or a drum kit | required |
| | `group` | the name of a group in this file | no group |
| `[groups.NAME]` | `drive` | 0 to 1 | no drive |
| | `compress` | a compressor | no compression |
| | `reverb` | `{ amount, decay_seconds }` | no reverb |
| `[music]` | `compress` | a compressor | -18 dB, 4 to 1, 10 ms, 250 ms |
| | `saturation` | 0 to 1 | 0.3 |
| | `top_hz` | 20 to 20000 | 6000 |
| | `level` | 0 to 4 | 1 |
| | `ceiling` | 0 to 1 | 0.5 |

- `title` and `about` are for people to read, and change nothing about the sound. Neither
  can contain a control character, U+2028 or U+2029, except that the lines of `about` end
  in line feeds. A carriage return just before a line feed is dropped there.
- A compressor is `{ threshold_db, ratio, attack_ms, release_ms }`, all required:
  -100 to 0, at least 1, and two times of zero or more. A reverb needs both of its
  fields: 0 to 1, and 0.1 to 60.
- `tail_seconds` is how long the track goes on after its score ends, so that the
  last notes and the reverb can fade.
- `[music]` is the music bus of section 2. Its defaults are to be settled by
  listening (section 8).
- Paths are relative to the track file. Channels that give the same path, written the
  same way, share the instrument or kit, which is read once. So do the entries of kits,
  where the folder that the path starts from is the same too. The folder of a kit is
  that of its path as the track writes it.
- A channel is written in its plain form, so `01` is an unknown field.
- A note on a channel that the track does not list is an error, so that no part goes
  missing silently. Controller changes on such a channel are dropped.
- A `group` must be in the file. A group that no channel uses is allowed.
- Files are read as strictly as instrument files. An error in a file that the track
  names gives the field and then that file's whole message:
  `wall.toml: channels.3.instrument: bass.toml: oscillator 2: waveform: is required`.

`akous render TRACK OUTPUT` writes a track to a WAV file, at 48 kHz. The same files give
the same bytes each time. A track of more than an hour, with its tail, is refused. The
output is replaced only once it is complete, and it cannot be one of the files that the
track was loaded from.

### Effect files

An effect plays one note of an instrument, with small variations:

```toml
title = "Strike"
instruments = ["strike-1.toml", "strike-2.toml"]
key = "C3"
hold_ms = 400
pitch_variation_cents = 60
level_variation_db = 2
limit = 3
```

These can be read today:

| Field | Value | When absent |
| --- | --- | --- |
| `title` | as in a track file | no title |
| `instruments` | a list of instrument files, at least one | required |
| `key` | a note name, or a whole number from 0 to 127 | required |
| `hold_ms` | zero or more | required |
| `velocity` | a whole number from 0 to 127 | 127 |
| `level` | 0 to 1 | 1 |
| `pitch_variation_cents` | 0 to 1200 | 0 |
| `level_variation_db` | 0 to 60 | 0 |
| `limit` | a whole number, at least 1 | no limit of its own |

- Each time, one of the instruments plays, chosen at random. If there are two or more, it
  is never the one that played last. One that was skipped did not play.
- `hold_ms` is how long the note is held. Then its instrument's release begins. A note
  whose recordings run out before that ends with them.
- The pitch goes up or down by at most `pitch_variation_cents`. That moves oscillators and
  recordings, also those without `follow_pitch`, but no noise, formant or filter.
- `level_variation_db` only makes an effect quieter, by at most that much, so `level` is its
  loudest.
- At most `limit` notes of an effect sound at once. All effects together have 16 voices, unless
  a program asks for another number. A note sounds until its release has ended. One more is
  skipped, and those that sound go on.
- A note that a `"mono"` instrument cuts does not count for the limit from then on, but keeps its
  voice for the 5 ms in which it fades.
- The variations come from a seed and from how many effects were triggered before, so a
  render can be repeated exactly.
- Paths are relative to the effect file. An instrument that would have no source at this
  `key` and `velocity` is an error, and so are a drum kit and a path that is listed twice,
  written the same way.
- Files are read as strictly as instrument files. An error in an instrument gives its place in
  the list, counted from one, and then that file's whole message:
  `strike.toml: instruments 2: hat.toml: envelope: is required`.

`akous render --effect FILE@SECONDS TRACK OUTPUT` plays an effect over the track at that time.
The option can be given any number of times.

- The time follows the last `@`. It is a decimal number, zero or more, whose exact value is
  rounded to the nearest frame, the later of two that are equally near. It must then be one of
  the track's frames, and the output is as long as the track.
- Effects play at full level, in the centre, with 16 voices for all of them. Those at one frame
  start in the order in which they were given.
- A path that is given again, written the same way, is the same effect, so its limit, takes and
  variations go on.
- The command says how many effects were skipped, if any were. The output cannot be one of the
  files that an effect was loaded from.

## 5. What a game sees

```haskell
withAkous     ∷ Settings → (Akous → IO a) → IO a
loadTrack     ∷ FilePath → IO (Either LoadError Track)
prepareTrack  ∷ Akous → Track → IO (Either RenderError Prepared)
loadEffect    ∷ FilePath → IO (Either LoadError Effect)
prepareEffect ∷ Akous → Effect → IO (Either RenderError PreparedEffect)

play          ∷ Akous → Prepared → IO Accepted
pause         ∷ Akous → IO Accepted
resume        ∷ Akous → IO Accepted
stop          ∷ Akous → IO Accepted
seek          ∷ Akous → Double → IO Accepted
setMusicLevel ∷ Akous → Double → IO Accepted
trigger       ∷ Akous → PreparedEffect → Placement → IO Accepted
setEffectsLevel ∷ Akous → Double → IO Accepted
status        ∷ Akous → IO Status
```

`prepareTrack` does the slow work, at the rate of the sound card, so that `play` can start
a few milliseconds later. A prepared track can be played any number of times.

The other requests only join a queue and return. A worker in Haskell carries them out in order:
it makes the performance that a `play`, a `seek` or a `resume` after a stop needs, and hands
each one to the audio thread.

- `play` starts a track from its beginning, in place of what is playing. `seek` goes to a
  time in seconds and keeps playing, or stays paused or stopped.
- `stop` ends the music and goes back to the beginning of the track, which stays the current
  one. A `seek` then moves its position in silence, and `resume` plays from there.
- Music that is stopped, or that `play` or `seek` replaces, fades out over 50 ms. The new
  music starts at the same time.
- `setMusicLevel` is the volume of the music, from 0 to 1. It comes after the music bus and
  its ceiling, moves over 50 ms and stays for the tracks that follow.
- `status` says which prepared track is the current one, whether music is stopped, playing,
  paused or finished, where it is and how long it is. A track is finished once its tail has
  ended. Two prepared tracks are equal only if they come from the same call of `prepareTrack`.
- `preparedSeconds` gives the length of a prepared track before it is played, and
  `trackInstruments` the instrument files and kits that a track's channels name. A loaded
  effect has its title, its files and the instrument files that it names in the same way.
- A request is either accepted or refused without any effect. It is refused when the queue is
  full, and after `withAkous` has ended.

Effects are apart from the music in all of this:

- `prepareEffect` does the slow work for an effect, as `prepareTrack` does for a track. An
  effect can be triggered any number of times.
- `trigger` starts an effect with the next block of sound. It never waits for a request about
  the music, and has a queue of its own, for 64 of them. It is refused when that is full. One
  that is accepted can still be skipped, because of a limit. `status` counts those.
- So that no call goes on for long, a trigger or a request is also refused after other threads
  took every place before it, and 64 or more of theirs were accepted meanwhile. That hardly
  ever happens.
- Effects sound whatever the music does, also while it is paused, stopped or replaced. What
  is asked of the music changes no effect.
- `setEffectsLevel` is the volume of all effects, from 0 to 1, and moves over 50 ms.

`Placement` holds level and pan for now and is where spatial audio will go.
Without a sound card, `withAkous` still runs, every call works silently, music keeps its
time, and `status` says why. A game can also ask for silence, as its own tests should.
Load errors name the file and the field.

### The command-line player

`akous play [FOLDER]` opens a player in the terminal, for the tracks in a folder, or in
`portfolio` if none is given. It follows Alternatim's player, which the owner likes: the
same panes, the same keys and the same behaviour.

```text
╭Tracks──────────────────╮╭Track details─────────────────────────╮
│› First wall            ││› Title  First wall                   │
│  ▶ Caves               ││  Level  100%                         │
│                        ││  Length  2:05                        │
│                        ││  File  first-wall/first-wall.toml    │
╰────────────────────────╯╰──────────────────────────────────────╯
Playing · First wall  ·  Repeat off
0:42   ██████████████████░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░   −1:24
↑↓/j/k Move   ←/h Back   →/l Open   Esc Tracks   Enter Toggle/Play
Space Play/Pause   s Stop   r/F −/+10s   p Restart   R Repeat
−/+ Level   f Effects   q Quit
```

| Key | Action |
| --- | --- |
| `j` `k`, `↓` `↑` | Move down or up in the pane in use |
| `l`, `→` | Open a folder, or go to a track's details |
| `h`, `←` | Close a folder, or go back to the tracks |
| `Esc` | Go back to the tracks |
| `Enter` | Open or close a folder, or play a track |
| `Space` | Pause or go on, also after a stop. A finished track plays again, and without a current track the highlighted one plays |
| `s` | Stop, and go back to the beginning |
| `r`, `F` | Go back or forward 10 seconds, also when paused or stopped |
| `p` | Play the current track from its beginning |
| `R` | Repeat the track when it finishes, or not |
| `-`, `+` | In the details, with Level highlighted, change it by 5 percentage points |
| `f` | Open or close the effects panel |
| `1` to `9` | With the panel open, play one of the first nine effects |
| `q`, `Ctrl-C` | Quit |

- `Enter` reads the track's files again, so an edited instrument is heard at once. What is
  playing goes on until the new performance is ready.
- An error in a track's files is shown in the player, and what is playing goes on. A long
  one wraps over as many lines as it needs, and the panes give up rows for it, down to 5.
- With Details in use and a text taller than the pane, up and down move through the text
  first, and then on to the next detail.
- A level lasts for the session and belongs to its track. Unlike in Alternatim it is heard
  while it is changed.
- The list has the tracks directly in the folder that was opened, and the folders directly
  in it that hold tracks at any depth. A folder with several tracks is a heading that opens
  to show them, and one with a single track is shown as that track.
- A track file can have a `title`, and an `about` text for its details. Without a title its
  file name is used.
- The effects panel opens below the track details, as in Alternatim, with the effect files at any
  depth in the folder that was opened, in the order of their names.
  - In it `Enter` plays the highlighted effect, `l` goes to its details and `h` or `Esc` goes
    back, and from the list closes the panel. The other keys do what they do elsewhere.
  - The panel has half of the rows there, but at most 10. When a notice or a problem needs more
    lines, the track details give up theirs first, down to 5, and then the panel does. Where
    there are not 5 for each, the panel takes the place of the track details.
  - The sign beside an effect is `●` for 180 ms after it was triggered, `○` when it is ready, `·`
    until it is loaded, and `!` if it has an error, which its details show.
  - The status line says when one was refused or skipped, and that one was not ready yet. It
    tells one thing, in this order: what a key or the music gave last, then the track that is
    being loaded, then what the last search of the folder could not read, then the state. A key
    that plays, pauses or stops takes away the first or the third, whichever is shown. So what a
    search could not read waits, and is never lost before it was told. It also goes when a later
    search can read all, and a notice about an effect goes when it is not true any more.
  - Opening the panel reads all effects again, in the background. Until one is ready its earlier
    version plays. If the panel is opened again meanwhile, only what the last search finds counts.
  - Until then it also has its earlier title, so the list always says what plays. The rows are in
    the order of the titles that they show, and the numbers go with the rows. The highlighted
    effect stays highlighted wherever its row goes.
  - An effect whose files say what they said before goes on as it was, with its limit, its last
    instrument and its takes. One that has changed begins anew. If one was broken or away, or was
    changed back, it goes on if it still sounds. Nothing else is held of what is not in the list.
  - Its Level belongs to the session, like that of a track, and counts from the next time.

## 6. Recordings

- Record at 48 kHz and 24-bit, dry. Store as WAV in this repository, by the
  owner's decision of 22 December 2026.
- Store one mono file per performance. When two microphones are used, blend
  them first and keep the originals outside the repository.
- Samples are held in memory. A 15-second chord with six mono takes needs about
  17 MB, so the number of long chords is worth watching.

## 7. Order of work

1. **First listen.** The core, polyphonic oscillators and samples, groups, and
   both buses. Render one WAV: the wall, with a sharp pick strike over it. This
   tests the central idea of V-8 before anything else is built on it.
2. **Files and scores.** Instrument, kit and track files, and MIDI.
3. **The player.** Live output, and the command-line player of section 5.
4. **Effects.** Effect files, variations and limits, triggered over live music.

A two-minute portfolio piece grows alongside: drone, sequence, slow drums, then
the wall. It is [First wall](../../portfolio/first-wall/first-wall.toml).

Automated checks render to memory. They cover timing, pitch, held and released
notes, identical output at different block sizes, voice limits, and effects
passing through untouched by the music's processing. The owner judges the sound.

## 8. To settle by listening

- How hard the music bus compresses, and how much top end it loses.
- How far the music's ceiling sits below full level.
- Whether six lanes are needed, or fewer give the same weight.
