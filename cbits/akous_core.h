#ifndef AKOUS_CORE_H
#define AKOUS_CORE_H

#include <stddef.h>
#include <stdint.h>

typedef struct AkousCore AkousCore;

/* Preparation takes place off the render thread. Inputs are validated by the
 * caller. Set instruments, events, triggers and levels exactly once, and groups
 * and bus processors at most once, then call akous_prepare.
 * A zero return from a preparation function means allocation failed.
 * The caller must destroy the core even after partial preparation. */
AkousCore *akous_create(unsigned rate, uint64_t seed,
                        size_t voice_count, size_t effect_voice_count,
                        size_t music_instrument_count, size_t effect_instrument_count,
                        size_t group_count, size_t event_count, size_t trigger_count);
void akous_destroy(AkousCore *core);

/* Instruments are indexed with those of the music first, then the effects'. A
 * note that starts on a mono instrument cuts its other notes. */
int akous_instrument(AkousCore *core, size_t index, size_t oscillators,
                     size_t noises, size_t samples, int mono,
                     double drive, double level, double pan);
int akous_oscillator(AkousCore *core, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan);
void akous_noise(AkousCore *core, size_t instrument, size_t index,
                 int pink, double level);
/* A sample that does not follow pitch is played only by its own key. Set its
 * lanes, numbered from zero like its takes, and then the takes. The audio is
 * mono, not empty, and copied. */
int akous_sample(AkousCore *core, size_t instrument, size_t index, unsigned key,
                 int follow, double level, size_t lanes, size_t takes);
void akous_lane(AkousCore *core, size_t instrument, size_t sample, size_t index, double pan);
int akous_take(AkousCore *core, size_t instrument, size_t sample, size_t index,
               unsigned rate, const float *audio, size_t length);
/* Envelope, compressor and hold times are in frames. */
void akous_envelope(AkousCore *core, size_t instrument, int filter,
                    double attack, double decay, double sustain, double release);
void akous_filter(AkousCore *core, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves);
/* Events are in frame/list order. note_id is one more than the index of the
 * note-on, or zero for an unmatched note-off. */
void akous_event(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity);
/* Triggers are in frame/list order. The instrument is counted among the
 * effects' own. */
void akous_trigger(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                   unsigned key, unsigned velocity, double level, double pan, double hold);

/* A processor that is not set leaves its signal unchanged. A music instrument
 * joins a group numbered from one, or by default none. Groups are otherwise
 * indexed from zero. */
void akous_join_group(AkousCore *core, size_t instrument, size_t group);
void akous_group_drive(AkousCore *core, size_t group, double amount);
void akous_group_compressor(AkousCore *core, size_t group, double threshold_db,
                            double ratio, double attack, double release);
int akous_group_reverb(AkousCore *core, size_t group, double amount, double decay_seconds);
void akous_music_compressor(AkousCore *core, double threshold_db, double ratio,
                            double attack, double release);
void akous_music_softener(AkousCore *core, double cutoff);
/* A saturation of zero leaves the music unchanged. */
void akous_levels(AkousCore *core, double saturation, double music_level,
                  double music_ceiling, double effects_level);

int akous_prepare(AkousCore *core);

/* Interleaved stereo. The core owns all of its prepared data and mutable state. */
void akous_render(AkousCore *core, size_t frames, float *output);

/* What has happened so far: whether any output was clamped to full scale, and
 * how many effects found no free voice. */
int akous_clamped(const AkousCore *core);
uint64_t akous_skipped(const AkousCore *core);

#endif
