#ifndef AKOUS_CORE_H
#define AKOUS_CORE_H

#include <stddef.h>
#include <stdint.h>

typedef struct AkousCore AkousCore;

/* Preparation takes place off the render thread. Inputs are validated by the
 * caller. Set instruments and events exactly once, then call akous_prepare.
 * A zero return from a preparation function means allocation failed.
 * The caller must destroy the core even after partial preparation. */
AkousCore *akous_create(unsigned rate, size_t voice_count, uint64_t seed,
                        size_t instrument_count, size_t event_count);
void akous_destroy(AkousCore *core);

int akous_instrument(AkousCore *core, size_t index, size_t oscillators,
                     size_t noises, double drive, double level, double pan);
int akous_oscillator(AkousCore *core, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan);
void akous_noise(AkousCore *core, size_t instrument, size_t index,
                 int pink, double level);
void akous_envelope(AkousCore *core, size_t instrument, int filter,
                    double attack, double decay, double sustain, double release);
void akous_filter(AkousCore *core, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves);
/* Events are in frame/list order. note_id is the note-on's unique positive ID,
 * or zero for an unmatched note-off. */
void akous_event(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity);
int akous_prepare(AkousCore *core);

/* Interleaved stereo. The core owns all of its prepared data and mutable state. */
void akous_render(AkousCore *core, size_t frames, float *output);

#endif
