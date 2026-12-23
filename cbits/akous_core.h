#ifndef AKOUS_CORE_H
#define AKOUS_CORE_H

#include <stddef.h>
#include <stdint.h>

/* What sounds is made of three parts.
 *
 * A material is everything prepared from a piece of music: its events, instruments,
 * recordings, changes of settings and the takes that each note plays, and how its groups
 * and bus are set up. akous_prepare completes it. From then on it never changes, and any
 * number of performances can share it, on any threads.
 *
 * A performance is one playing of a material: its voices, the values of its settings, and
 * the state of its compressors, softener and reverbs. Its material must outlive it. Only
 * one thread at a time may use a performance.
 *
 * Effects are played over a performance, and belong to neither. They have instruments and
 * voices of their own, and only one thread at a time may use them.
 *
 * The render thread may call akous_block, akous_render, akous_pause, akous_resume, the
 * functions of a line and those that only read. None of these allocates. Everything else
 * allocates or takes long, and belongs on another thread. Inputs are validated by the
 * caller. */
typedef struct AkousInstruments AkousInstruments;
typedef struct AkousMaterial AkousMaterial;
typedef struct AkousPerformance AkousPerformance;
typedef struct AkousEffects AkousEffects;

/* Set the instruments, events, changes and levels of a material exactly once, and its
 * groups and bus processors at most once, then call akous_prepare. A zero or null return
 * from a preparation function means allocation failed. The caller must destroy the material
 * even after partial preparation. */
AkousMaterial *akous_material_create(unsigned rate, uint64_t seed, size_t instrument_count,
                                     size_t group_count, size_t event_count,
                                     size_t change_count);
void akous_material_destroy(AkousMaterial *material);

/* The same for effects: set their instruments and triggers, then call
 * akous_effects_prepare. */
AkousEffects *akous_effects_create(unsigned rate, uint64_t seed, size_t voice_count,
                                   size_t instrument_count, size_t trigger_count, double level);
void akous_effects_destroy(AkousEffects *effects);

/* The instruments to set, which belong to the material or the effects. */
AkousInstruments *akous_material_instruments(AkousMaterial *material);
AkousInstruments *akous_effects_instruments(AkousEffects *effects);

/* A note cuts the others of every instrument with the same cut group, or none if it is
 * zero. A group is one more than the index of an instrument in it. */
int akous_instrument(AkousInstruments *set, size_t index, size_t oscillators,
                     size_t noises, size_t samples, size_t formants, size_t cut_group,
                     double drive, double level, double pan);
/* Once an instrument is set, a level and pan that apply after its own. */
void akous_place(AkousInstruments *set, size_t instrument, double level, double pan);
int akous_oscillator(AkousInstruments *set, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan);
void akous_noise(AkousInstruments *set, size_t instrument, size_t index,
                 int pink, double level);
/* A sample is played by the notes whose key and velocity are both in its ranges,
 * which include their ends. If it follows pitch it is transposed by the distance
 * from key, which may be outside the range. Set its lanes, numbered from zero like
 * its takes, and then the takes. The audio is mono, not empty, and copied. A take
 * that loops gives its loop as Loop in akous_sample.h describes it, and any other
 * gives zeros. */
int akous_sample(AkousInstruments *set, size_t instrument, size_t index, unsigned key,
                 int follow, unsigned lowest_key, unsigned highest_key,
                 unsigned lowest_velocity, unsigned highest_velocity,
                 double level, size_t lanes, size_t takes);
void akous_lane(AkousInstruments *set, size_t instrument, size_t sample, size_t index, double pan);
int akous_take(AkousInstruments *set, size_t instrument, size_t sample, size_t index,
               unsigned rate, const float *audio, size_t length,
               size_t loop_start, size_t loop_end, size_t loop_crossfade);
/* Formants filter the sum of a note's sources, side by side, and what they give is added.
 * The frequency is below half the rate. */
void akous_formant(AkousInstruments *set, size_t instrument, size_t index,
                   double hz, double q, double gain);
/* Envelope, compressor and hold times are in frames. */
void akous_envelope(AkousInstruments *set, size_t instrument, int filter,
                    double attack, double decay, double sustain, double release);
void akous_filter(AkousInstruments *set, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves);
/* Events are in frame/list order. note_id is one more than the index of the
 * note-on, or zero for an unmatched note-off. */
void akous_event(AkousMaterial *material, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity);
/* Triggers are in frame/list order. Their frames are counted from the first that is
 * rendered, whatever the music does. */
void akous_trigger(AkousEffects *effects, size_t index, uint64_t frame, size_t instrument,
                   unsigned key, unsigned velocity, double level, double pan, double hold);
/* From its frame, a change moves a setting of an instrument of the music to a value, in
 * 50 ms: the level in a straight line and the cutoff in octaves. The value is one that
 * the setting itself could have, and only an instrument with a filter has a cutoff.
 * Changes are in frame/list order, and come after the instrument that they move. */
enum { AKOUS_CUTOFF, AKOUS_LEVEL };
void akous_change(AkousMaterial *material, size_t index, uint64_t frame, size_t instrument,
                  int setting, double value);

/* A processor that is not set leaves its signal unchanged. A music instrument
 * joins a group numbered from one, or by default none. Groups are otherwise
 * indexed from zero. */
void akous_join_group(AkousMaterial *material, size_t instrument, size_t group);
void akous_group_drive(AkousMaterial *material, size_t group, double amount);
void akous_group_compressor(AkousMaterial *material, size_t group, double threshold_db,
                            double ratio, double attack, double release);
void akous_group_reverb(AkousMaterial *material, size_t group, double amount,
                        double decay_seconds);
void akous_music_compressor(AkousMaterial *material, double threshold_db, double ratio,
                            double attack, double release);
void akous_music_softener(AkousMaterial *material, double cutoff);
/* A saturation of zero leaves the music unchanged. */
void akous_music_levels(AkousMaterial *material, double saturation, double level,
                        double ceiling);

int akous_prepare(AkousMaterial *material);
int akous_effects_prepare(AkousEffects *effects);

/* A performance that goes on from a frame of the score, or waits there, paused. Nothing
 * from before that frame sounds, and each setting has the value that it has there. Null if
 * allocation fails. The time that this takes grows with the number of events and changes. */
AkousPerformance *akous_performance_create(const AkousMaterial *material, size_t voice_count,
                                           uint64_t frame, int playing);
void akous_performance_destroy(AkousPerformance *performance);

/* Release every note that is held, and stop the score before its next frame. What sounds
 * dies away, and the settings stay at their values at that next frame. Pausing what is
 * paused changes nothing.
 *
 * Pausing and resuming take effect at the next frame rendered, and are complete when they
 * return. Their time is bounded by the number of voices and instruments. */
void akous_pause(AkousPerformance *performance);

/* Go on from the next frame of the score. The notes that the score holds there start again
 * from their beginning, in the order of the score, or the last of them if there are more
 * than voices. A note comes back if it started before that frame, its note-off comes after
 * it, no note that starts by then cuts it, and something in it could still sound. It has
 * the noise and the takes that it always has. Resuming what plays changes nothing. */
void akous_resume(AkousPerformance *performance);

/* The next frame of the score. After the last that can be counted, UINT64_MAX, it stays
 * there: the events there are performed once, no setting moves, and what sounds goes on. */
uint64_t akous_position(const AkousPerformance *performance);

/* A gain that goes to a value in a straight line over 50 ms. With the length of that in
 * frames, not rounded, as N, it is from + (to - from) k / N at the kth frame, counted from
 * zero, and exactly to from the first whole k that is N or more. */
typedef struct {
    double from, to, length;
    uint64_t gone;
} AkousLine;
/* One that stays at a value. */
AkousLine akous_line(unsigned rate, double value);
/* From the next frame, go to a value from where the line is by then. */
void akous_line_go(AkousLine *line, double to);
/* Whether it has come to its value. */
int akous_line_over(const AkousLine *line);

/* A performance and its gain. One whose gain has come to zero is not rendered any more. */
typedef struct {
    AkousPerformance *performance;
    AkousLine gain;
} AkousPart;

/* The next block of output, which is interleaved stereo. This is the only function that
 * makes any. It adds the performances, each after its own gain, and limits the sum of each
 * channel to the highest ceiling of those that it adds. Then come the level of all music,
 * the effects, which may be null, and the safety clamp. The performances have one rate.
 * Returns whether any of the output had to be clamped to full scale. */
int akous_block(AkousPart *parts, size_t part_count, AkousLine *level, AkousEffects *effects,
                size_t frames, float *output);

/* A block of one performance alone, at a gain and a level of one. */
int akous_render(AkousPerformance *performance, AkousEffects *effects, size_t frames,
                 float *output);

/* What a setting of an instrument was in the last frame rendered. After a performance is
 * made, paused or resumed, it is already what it will be in the next. */
double akous_setting(const AkousPerformance *performance, size_t instrument, int setting);

/* How many effects have found no free voice so far. */
uint64_t akous_skipped(const AkousEffects *effects);

#endif
