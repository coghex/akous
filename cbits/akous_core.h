#ifndef AKOUS_CORE_H
#define AKOUS_CORE_H

#include <stddef.h>
#include <stdint.h>

typedef struct AkousCore AkousCore;

/* Preparation takes place off the render thread. Inputs are validated by the
 * caller. Set instruments, events, triggers, changes and levels exactly once, and groups
 * and bus processors at most once, then call akous_prepare.
 * A zero return from a preparation function means allocation failed.
 * The caller must destroy the core even after partial preparation. */
AkousCore *akous_create(unsigned rate, uint64_t seed,
                        size_t voice_count, size_t effect_voice_count,
                        size_t music_instrument_count, size_t effect_instrument_count,
                        size_t group_count, size_t event_count, size_t trigger_count,
                        size_t change_count);
void akous_destroy(AkousCore *core);

/* Instruments are indexed with those of the music first, then the effects'. A
 * note cuts the others of every instrument with the same cut group, or none if it is
 * zero. A group is one more than the index of an instrument in it, and music and
 * effects cannot share one. */
int akous_instrument(AkousCore *core, size_t index, size_t oscillators,
                     size_t noises, size_t samples, size_t formants, size_t cut_group,
                     double drive, double level, double pan);
/* Once an instrument of the music is set, a level and pan that apply after its own. */
void akous_place(AkousCore *core, size_t instrument, double level, double pan);
int akous_oscillator(AkousCore *core, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan);
void akous_noise(AkousCore *core, size_t instrument, size_t index,
                 int pink, double level);
/* A sample is played by the notes whose key and velocity are both in its ranges,
 * which include their ends. If it follows pitch it is transposed by the distance
 * from key, which may be outside the range. Set its lanes, numbered from zero like
 * its takes, and then the takes. The audio is mono, not empty, and copied. A take
 * that loops gives its loop as Loop in akous_sample.h describes it, and any other
 * gives zeros. */
int akous_sample(AkousCore *core, size_t instrument, size_t index, unsigned key,
                 int follow, unsigned lowest_key, unsigned highest_key,
                 unsigned lowest_velocity, unsigned highest_velocity,
                 double level, size_t lanes, size_t takes);
void akous_lane(AkousCore *core, size_t instrument, size_t sample, size_t index, double pan);
int akous_take(AkousCore *core, size_t instrument, size_t sample, size_t index,
               unsigned rate, const float *audio, size_t length,
               size_t loop_start, size_t loop_end, size_t loop_crossfade);
/* Formants filter the sum of a note's sources, side by side, and what they give is added.
 * The frequency is below half the rate. */
void akous_formant(AkousCore *core, size_t instrument, size_t index,
                   double hz, double q, double gain);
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
/* From its frame, a change moves a setting of an instrument of the music to a value, in
 * 50 ms: the level in a straight line and the cutoff in octaves. The value is one that
 * the setting itself could have, and only an instrument with a filter has a cutoff.
 * Changes are in frame/list order, and come after the instrument that they move. */
enum { AKOUS_CUTOFF, AKOUS_LEVEL };
void akous_change(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                  int setting, double value);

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

/* What a setting of an instrument was in the last frame rendered. */
double akous_setting(const AkousCore *core, size_t instrument, int setting);

/* What has happened so far: whether any output was clamped to full scale, and
 * how many effects found no free voice. */
int akous_clamped(const AkousCore *core);
uint64_t akous_skipped(const AkousCore *core);

#endif
