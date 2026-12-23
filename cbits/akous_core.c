#include "akous_core.h"
#include "akous_formant.h"
#include "akous_mix.h"
#include "akous_sample.h"
#include "akous_setting.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#define PI 3.14159265358979323846
#define TABLE_SIZE 4096
#define TABLE_LEVELS 11
#define KEY_COUNT 128
/* A note's level is the highest of its last 25 ms, half a cycle of the lowest
 * audible tone, and of up to one span of 5 ms more. */
#define OPENING_SPANS 5
#define SPANS (OPENING_SPANS + 1)

typedef struct {
    double attack, decay, sustain, release;
} Envelope;

typedef struct {
    double increment;
    const double *table;
} Pitch;

typedef struct {
    int waveform;
    double left, right;
    Pitch pitches[KEY_COUNT];
} Oscillator;

typedef struct {
    int pink;
    double level;
} Noise;

typedef struct {
    double state[7];
} PinkState;

/* Both ends are included. */
typedef struct {
    unsigned lowest, highest;
} Range;

typedef struct {
    int follow;
    unsigned key;
    Range keys, velocities;
    double level;
    size_t lane_count, take_count;
    double (*lanes)[2];
    Take *takes;
    /* The take that starts each key's next note. */
    size_t turns[KEY_COUNT];
} Sample;

typedef struct {
    size_t oscillator_count, noise_count, sample_count, formant_count;
    size_t cut_group;
    Oscillator *oscillators;
    Noise *noises;
    Sample *samples;
    Formant *formants;
    Envelope amplitude, filter_envelope;
    double drive, resonance, envelope_octaves, velocity_octaves;
    Setting level, cutoff;
    /* The gains of its pan, and those of its place. */
    double pan[2], place[2];
    /* These follow the level and the cutoff. */
    double left, right, filter_gain;
    size_t group;
    double sum_left, sum_right;
    /* Used in preparation: the last note to start in the cut group that is numbered
     * after this instrument, or zero. */
    uint64_t last_note;
} Instrument;

typedef struct {
    double drive;
    int compressed, reverberant;
    Compressor compressor;
    Reverb reverb;
    double sum_left, sum_right;
} Group;

typedef struct {
    int compressed, softened;
    Compressor compressor;
    Softener softener;
    double saturation, level, ceiling;
} MusicBus;

typedef struct {
    uint64_t frame, note_id;
    size_t instrument;
    int note_on;
    unsigned key, velocity;
    /* For a note-on: the frames until its note-off and until it is cut, if ever,
     * and its highest level in its opening before the envelope, if either comes
     * by then. */
    uint64_t held, uncut;
    double opening[2];
} Event;

typedef struct {
    uint64_t frame;
    size_t instrument;
    unsigned key, velocity;
    double left, right, hold;
} Trigger;

typedef struct {
    Playback playback;
    double left, right;
} Lane;

typedef struct {
    uint64_t note_id, start, release_start, cut_start, random;
    int releasing, cut;
    unsigned key;
    size_t instrument;
    double velocity, release_level, filter_release_level;
    double *phases;
    PinkState *pink;
    Lane *lanes;
    size_t lane_count;
    /* The left and right of each formant. */
    Resonance (*formants)[2];
    double ladder_left[4], ladder_right[4];
    /* Peaks of its latest spans on each side, before the envelope. */
    double heard[SPANS][2];
    double opening[2];
    /* Used by effects only. */
    double left, right, hold;
} Voice;

typedef struct {
    Voice *voices;
    size_t count;
} Pool;

struct AkousCore {
    unsigned rate;
    uint64_t seed, frame;
    uint64_t span;
    /* The 5 ms that a cut takes, in frames and not rounded. */
    double cut_length;
    /* The 50 ms that a setting takes to move, in the same way. */
    double move_length;
    size_t instrument_count, music_instrument_count, group_count;
    size_t event_count, next_event, trigger_count, next_trigger;
    Instrument *instruments;
    Group *groups;
    Event *events;
    Trigger *triggers;
    Change *changes;
    Pool music, effects;
    MusicBus bus;
    double effects_level;
    uint64_t skipped;
    int clamped;
    double *saw_tables, *square_tables, *kernel;
};

static void balance(double level, double pan, double *left, double *right)
{
    *left = level * (1.0 - fmax(0.0, pan));
    *right = level * (1.0 + fmin(0.0, pan));
}

/*
 * Each table contains only harmonics up to its power-of-two limit. Choosing
 * the highest safe table below Nyquist prevents folding the discontinuities
 * of saw and square waves into the audible range. Linear interpolation
 * between the densely spaced samples suppresses table imaging.
 */
static double *make_tables(int square)
{
    double *tables = calloc(TABLE_LEVELS * TABLE_SIZE, sizeof(double));
    double sum[TABLE_SIZE] = {0};
    if (!tables)
        return NULL;
    unsigned limit = 1;
    unsigned level = 0;
    for (unsigned h = 1; level < TABLE_LEVELS; ++h) {
        if (!square || h % 2 != 0) {
            double step = 2.0 * PI * h / TABLE_SIZE;
            double s = sin(step), c = cos(step);
            double sine = 0.0, cosine = 1.0;
            double amplitude = (square ? 4.0 : -2.0) / (PI * h);
            for (size_t i = 0; i < TABLE_SIZE; ++i) {
                sum[i] += amplitude * sine;
                double next = sine * c + cosine * s;
                cosine = cosine * c - sine * s;
                sine = next;
            }
        }
        if (h == limit) {
            memcpy(tables + level * TABLE_SIZE, sum, sizeof(sum));
            ++level;
            limit *= 2;
        }
    }
    return tables;
}

AkousCore *akous_create(unsigned rate, uint64_t seed,
                        size_t voice_count, size_t effect_voice_count,
                        size_t music_instrument_count, size_t effect_instrument_count,
                        size_t group_count, size_t event_count, size_t trigger_count,
                        size_t change_count)
{
    AkousCore *core = calloc(1, sizeof(*core));
    if (!core)
        return NULL;
    core->rate = rate;
    core->span = rate / 200 + (rate % 200 != 0);
    core->cut_length = rate / 200.0;
    core->move_length = rate / 20.0;
    core->seed = seed;
    core->music.count = voice_count;
    core->effects.count = effect_voice_count;
    core->music_instrument_count = music_instrument_count;
    core->instrument_count = music_instrument_count + effect_instrument_count;
    core->group_count = group_count;
    core->event_count = event_count;
    core->trigger_count = trigger_count;
    core->music.voices = calloc(voice_count, sizeof(Voice));
    core->effects.voices = calloc(effect_voice_count, sizeof(Voice));
    core->instruments = calloc(core->instrument_count, sizeof(Instrument));
    core->groups = calloc(group_count, sizeof(Group));
    core->events = calloc(event_count, sizeof(Event));
    core->triggers = calloc(trigger_count, sizeof(Trigger));
    core->changes = calloc(change_count, sizeof(Change));
    if (!core->music.voices || !core->effects.voices
        || (core->instrument_count && !core->instruments)
        || (group_count && !core->groups)
        || (event_count && !core->events)
        || (trigger_count && !core->triggers)
        || (change_count && !core->changes)) {
        akous_destroy(core);
        return NULL;
    }
    return core;
}

static void free_samples(Instrument *instrument)
{
    if (instrument->samples) {
        for (size_t i = 0; i < instrument->sample_count; ++i) {
            Sample *sample = &instrument->samples[i];
            if (sample->takes) {
                for (size_t t = 0; t < sample->take_count; ++t)
                    akous_take_release(&sample->takes[t]);
            }
            free(sample->takes);
            free(sample->lanes);
        }
    }
    free(instrument->samples);
}

static void free_pool(Pool *pool)
{
    if (pool->voices) {
        for (size_t i = 0; i < pool->count; ++i) {
            free(pool->voices[i].phases);
            free(pool->voices[i].pink);
            free(pool->voices[i].lanes);
            free(pool->voices[i].formants);
        }
    }
    free(pool->voices);
}

void akous_destroy(AkousCore *core)
{
    if (!core)
        return;
    if (core->instruments) {
        for (size_t i = 0; i < core->instrument_count; ++i) {
            free(core->instruments[i].oscillators);
            free(core->instruments[i].noises);
            free(core->instruments[i].formants);
            free_samples(&core->instruments[i]);
        }
    }
    if (core->groups) {
        for (size_t i = 0; i < core->group_count; ++i)
            akous_reverb_release(&core->groups[i].reverb);
    }
    free_pool(&core->music);
    free_pool(&core->effects);
    free(core->instruments);
    free(core->groups);
    free(core->events);
    free(core->triggers);
    free(core->changes);
    free(core->saw_tables);
    free(core->square_tables);
    free(core->kernel);
    free(core);
}

static void apply_level(Instrument *patch)
{
    patch->left = patch->level.value * patch->pan[0] * patch->place[0];
    patch->right = patch->level.value * patch->pan[1] * patch->place[1];
}

int akous_instrument(AkousCore *core, size_t index, size_t oscillators,
                     size_t noises, size_t samples, size_t formants, size_t cut_group,
                     double drive, double level, double pan)
{
    Instrument *instrument = &core->instruments[index];
    instrument->oscillator_count = oscillators;
    instrument->noise_count = noises;
    instrument->sample_count = samples;
    instrument->formant_count = formants;
    instrument->oscillators = calloc(oscillators, sizeof(Oscillator));
    instrument->noises = calloc(noises, sizeof(Noise));
    instrument->samples = calloc(samples, sizeof(Sample));
    instrument->formants = calloc(formants, sizeof(Formant));
    instrument->cut_group = cut_group;
    instrument->drive = drive;
    akous_setting_prepare(&instrument->level, level, 0);
    balance(1.0, pan, &instrument->pan[0], &instrument->pan[1]);
    instrument->place[0] = instrument->place[1] = 1.0;
    apply_level(instrument);
    return (!oscillators || instrument->oscillators) && (!noises || instrument->noises)
        && (!samples || instrument->samples) && (!formants || instrument->formants);
}

void akous_place(AkousCore *core, size_t instrument, double level, double pan)
{
    Instrument *patch = &core->instruments[instrument];
    balance(level, pan, &patch->place[0], &patch->place[1]);
    apply_level(patch);
}

int akous_oscillator(AkousCore *core, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan)
{
    Instrument *patch = &core->instruments[instrument];
    Oscillator *oscillator = &patch->oscillators[index];
    oscillator->waveform = waveform;
    balance(level, pan, &oscillator->left, &oscillator->right);
    const double *tables = NULL;
    if (waveform != 0) {
        double **bank = waveform == 1 ? &core->saw_tables : &core->square_tables;
        if (!*bank)
            *bank = make_tables(waveform == 2);
        if (!*bank)
            return 0;
        tables = *bank;
    }
    for (unsigned key = 0; key < KEY_COUNT; ++key) {
        Pitch *pitch = &oscillator->pitches[key];
        double frequency = 440.0 * exp2(((double)key - 69.0) / 12.0
                              + detune / 1200.0 + 3.0 - log2(footage));
        pitch->increment = frequency / core->rate;
        if (pitch->increment >= 0.5 || waveform == 0)
            continue;
        unsigned table = 0;
        while (table + 1 < TABLE_LEVELS
               && pitch->increment * (1u << (table + 1)) < 0.5)
            ++table;
        pitch->table = tables + table * TABLE_SIZE;
    }
    return 1;
}

void akous_noise(AkousCore *core, size_t instrument, size_t index,
                 int pink, double level)
{
    Instrument *patch = &core->instruments[instrument];
    patch->noises[index] = (Noise){pink, level};
}

int akous_sample(AkousCore *core, size_t instrument, size_t index, unsigned key,
                 int follow, unsigned lowest_key, unsigned highest_key,
                 unsigned lowest_velocity, unsigned highest_velocity,
                 double level, size_t lanes, size_t takes)
{
    Sample *sample = &core->instruments[instrument].samples[index];
    sample->key = key;
    sample->follow = follow;
    sample->keys = (Range){lowest_key, highest_key};
    sample->velocities = (Range){lowest_velocity, highest_velocity};
    sample->level = level;
    sample->lane_count = lanes;
    sample->take_count = takes;
    sample->lanes = calloc(lanes, sizeof(*sample->lanes));
    sample->takes = calloc(takes, sizeof(Take));
    return sample->lanes && sample->takes;
}

void akous_lane(AkousCore *core, size_t instrument, size_t sample, size_t index, double pan)
{
    Sample *owner = &core->instruments[instrument].samples[sample];
    balance(owner->level, pan, &owner->lanes[index][0], &owner->lanes[index][1]);
}

int akous_take(AkousCore *core, size_t instrument, size_t sample, size_t index,
               unsigned rate, const float *audio, size_t length,
               size_t loop_start, size_t loop_end, size_t loop_crossfade)
{
    Sample *owner = &core->instruments[instrument].samples[sample];
    if (!core->kernel)
        core->kernel = akous_kernel_create();
    return core->kernel
        && akous_take_prepare(&owner->takes[index], core->kernel, core->rate, rate, audio,
                              length, (Loop){loop_start, loop_end, loop_crossfade},
                              owner->follow ? KEY_COUNT - 1 - (int)owner->key : 0);
}

void akous_formant(AkousCore *core, size_t instrument, size_t index,
                   double hz, double q, double gain)
{
    akous_formant_prepare(&core->instruments[instrument].formants[index], hz, q, gain, core->rate);
}

void akous_envelope(AkousCore *core, size_t instrument, int filter,
                    double attack, double decay, double sustain, double release)
{
    Envelope envelope = {attack, decay, sustain, release};
    Instrument *patch = &core->instruments[instrument];
    if (filter)
        patch->filter_envelope = envelope;
    else
        patch->amplitude = envelope;
}

static double filter_gain(double cutoff, unsigned rate)
{
    double g = tan(PI * cutoff / rate);
    return g / (1.0 + g);
}

static void apply_cutoff(const AkousCore *core, Instrument *patch)
{
    patch->filter_gain = filter_gain(patch->cutoff.value, core->rate);
}

void akous_filter(AkousCore *core, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves)
{
    Instrument *patch = &core->instruments[instrument];
    akous_setting_prepare(&patch->cutoff, cutoff, 1);
    /* The linear ladder self-oscillates at feedback 4. Leave damping even
     * at the highest valid resonance so a held note reaches steady state. */
    patch->resonance = resonance * 3.8;
    patch->envelope_octaves = envelope_octaves;
    patch->velocity_octaves = velocity_octaves;
    apply_cutoff(core, patch);
}

static Setting *setting_of(Instrument *patch, int setting)
{
    return setting == AKOUS_LEVEL ? &patch->level : &patch->cutoff;
}

void akous_change(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                  int setting, double value)
{
    akous_setting_add(setting_of(&core->instruments[instrument], setting), core->changes,
                      index, frame, value);
}

/* Bring the settings of an instrument to the current frame. */
static void move_settings(const AkousCore *core, Instrument *patch)
{
    if (akous_setting_move(&patch->level, core->changes, core->move_length, core->frame))
        apply_level(patch);
    if (akous_setting_move(&patch->cutoff, core->changes, core->move_length, core->frame))
        apply_cutoff(core, patch);
}

void akous_event(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity)
{
    core->events[index] = (Event){.frame = frame, .note_id = note_id, .instrument = instrument,
                                  .note_on = note_on, .key = key, .velocity = velocity,
                                  .held = UINT64_MAX, .uncut = UINT64_MAX};
}

void akous_trigger(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                   unsigned key, unsigned velocity, double level, double pan, double hold)
{
    Trigger *trigger = &core->triggers[index];
    trigger->frame = frame;
    trigger->instrument = core->music_instrument_count + instrument;
    trigger->key = key;
    trigger->velocity = velocity;
    trigger->hold = hold;
    balance(level, pan, &trigger->left, &trigger->right);
}

void akous_join_group(AkousCore *core, size_t instrument, size_t group)
{
    core->instruments[instrument].group = group;
}

void akous_group_drive(AkousCore *core, size_t group, double amount)
{
    core->groups[group].drive = amount;
}

void akous_group_compressor(AkousCore *core, size_t group, double threshold_db,
                            double ratio, double attack, double release)
{
    core->groups[group].compressed = 1;
    akous_compressor_prepare(&core->groups[group].compressor, core->rate,
                             threshold_db, ratio, attack, release);
}

int akous_group_reverb(AkousCore *core, size_t group, double amount, double decay_seconds)
{
    core->groups[group].reverberant = 1;
    return akous_reverb_prepare(&core->groups[group].reverb, core->rate, amount, decay_seconds);
}

void akous_music_compressor(AkousCore *core, double threshold_db, double ratio,
                            double attack, double release)
{
    core->bus.compressed = 1;
    akous_compressor_prepare(&core->bus.compressor, core->rate,
                             threshold_db, ratio, attack, release);
}

void akous_music_softener(AkousCore *core, double cutoff)
{
    core->bus.softened = 1;
    akous_softener_prepare(&core->bus.softener, core->rate, cutoff);
}

void akous_levels(AkousCore *core, double saturation, double music_level,
                  double music_ceiling, double effects_level)
{
    /* Round down to a sample value, so that converting the output to float
     * cannot carry it above the ceiling. */
    float ceiling = (float)music_ceiling;
    if (ceiling > music_ceiling)
        ceiling = nextafterf(ceiling, 0.0f);
    core->bus.saturation = saturation;
    core->bus.level = music_level;
    core->bus.ceiling = ceiling;
    core->effects_level = effects_level;
}

/* Give each voice room for any instrument from first up to, not including, end.
 * With no instruments at all the array may be null, so only index it here. */
static int prepare_pool(AkousCore *core, Pool *pool, size_t first, size_t end)
{
    size_t oscillators = 0, noises = 0, lanes = 0, formants = 0;
    for (size_t i = first; i < end; ++i) {
        const Instrument *patch = &core->instruments[i];
        if (patch->oscillator_count > oscillators)
            oscillators = patch->oscillator_count;
        if (patch->noise_count > noises)
            noises = patch->noise_count;
        if (patch->formant_count > formants)
            formants = patch->formant_count;
        size_t total = 0;
        for (size_t s = 0; s < patch->sample_count; ++s)
            total += patch->samples[s].lane_count;
        if (total > lanes)
            lanes = total;
    }
    for (size_t i = 0; i < pool->count; ++i) {
        Voice *voice = &pool->voices[i];
        voice->phases = calloc(oscillators, sizeof(double));
        voice->pink = calloc(noises, sizeof(PinkState));
        voice->lanes = calloc(lanes, sizeof(Lane));
        voice->formants = calloc(formants, sizeof(*voice->formants));
        if ((oscillators && !voice->phases) || (noises && !voice->pink)
            || (lanes && !voice->lanes) || (formants && !voice->formants))
            return 0;
    }
    return 1;
}

static double held_level(Envelope envelope, double age)
{
    if (age < envelope.attack)
        return age / envelope.attack;
    age -= envelope.attack;
    if (age < envelope.decay)
        return 1.0 + (envelope.sustain - 1.0) * age / envelope.decay;
    return envelope.sustain;
}

static double envelope_level(Envelope envelope, const Voice *voice,
                             uint64_t frame, double release_level)
{
    if (!voice->releasing)
        return held_level(envelope, (double)(frame - voice->start));
    double elapsed = (double)(frame - voice->release_start);
    if (elapsed >= envelope.release)
        return 0.0;
    return release_level * (1.0 - elapsed / envelope.release);
}

static double cut_level(const AkousCore *core, const Voice *voice)
{
    if (!voice->cut)
        return 1.0;
    return 1.0 - (double)(core->frame - voice->cut_start) / core->cut_length;
}

static double amplitude(const AkousCore *core, const Voice *voice)
{
    return envelope_level(core->instruments[voice->instrument].amplitude,
                          voice, core->frame, voice->release_level)
        * voice->velocity * cut_level(core, voice);
}

static int within(Range range, unsigned value)
{
    return value >= range.lowest && value <= range.highest;
}

static int sample_plays(const Sample *sample, unsigned key, unsigned velocity)
{
    return within(sample->keys, key) && within(sample->velocities, velocity);
}

static int synthesizes(const Instrument *patch)
{
    return patch->oscillator_count || patch->noise_count;
}

/* Whether a note has any source at all. One without takes no voice. */
static int has_source(const Instrument *patch, unsigned key, unsigned velocity)
{
    if (synthesizes(patch))
        return 1;
    for (size_t i = 0; i < patch->sample_count; ++i) {
        if (sample_plays(&patch->samples[i], key, velocity))
            return 1;
    }
    return 0;
}

static int lane_sounds(const AkousCore *core, const Voice *voice, const Lane *lane)
{
    return core->frame - voice->start < lane->playback.end;
}

/* Oscillators, noise and loops never end by themselves, but every lane may have. */
static int exhausted(const AkousCore *core, const Voice *voice)
{
    if (synthesizes(&core->instruments[voice->instrument]))
        return 0;
    for (size_t i = 0; i < voice->lane_count; ++i) {
        if (lane_sounds(core, voice, &voice->lanes[i]))
            return 0;
    }
    return 1;
}

/* The highest level a note has played lately, before its envelope. */
static void latest_peak(const Voice *voice, double *left, double *right)
{
    *left = *right = 0.0;
    for (size_t i = 0; i < SPANS; ++i) {
        *left = fmax(*left, voice->heard[i][0]);
        *right = fmax(*right, voice->heard[i][1]);
    }
}

/* Each fading note is judged by itself, by the highest level it has played in
 * about the last 25 ms, after its formants, filter and drive and at its current envelope
 * and cut, on the louder side. A sudden drop therefore takes up to 30 ms to be
 * noticed. In its first 25 ms a note has not shown its level yet, and is judged
 * by the highest it will play in that time, found in advance. This is an estimate:
 * it misjudges a note whose loudest part there is hidden by its envelope. Other
 * notes sharing its drive, group and music bus are left out: they change what a
 * note adds from moment to moment. */
static double loudness(const AkousCore *core, const Voice *voice)
{
    const Instrument *patch = &core->instruments[voice->instrument];
    double left = voice->opening[0], right = voice->opening[1];
    if (core->frame - voice->start >= OPENING_SPANS * core->span)
        latest_peak(voice, &left, &right);
    double level = amplitude(core, voice);
    return fmax(akous_drive(left * level, patch->drive) * patch->left,
                akous_drive(right * level, patch->drive) * patch->right);
}

/* Keep the highest levels of the latest spans of the note. */
static void listen(const AkousCore *core, Voice *voice, double left, double right)
{
    uint64_t age = core->frame - voice->start;
    double *peaks = voice->heard[age / core->span % SPANS];
    if (age % core->span == 0)
        peaks[0] = peaks[1] = 0.0;
    peaks[0] = fmax(peaks[0], fabs(left));
    peaks[1] = fmax(peaks[1], fabs(right));
}

/* Music always gets a voice, taken from another note if need be. */
static Voice *choose_voice(AkousCore *core)
{
    Voice *oldest = &core->music.voices[0];
    Voice *quietest = NULL;
    double quiet_level = 0.0;
    for (size_t i = 0; i < core->music.count; ++i) {
        Voice *voice = &core->music.voices[i];
        if (!voice->note_id)
            return voice;
        if (voice->note_id < oldest->note_id)
            oldest = voice;
        if (voice->releasing || voice->cut) {
            double level = loudness(core, voice);
            if (!quietest || level < quiet_level
                || (level == quiet_level && voice->note_id < quietest->note_id)) {
                quietest = voice;
                quiet_level = level;
            }
        }
    }
    return quietest ? quietest : oldest;
}

/* SplitMix64 finalizer, also used to decorrelate the per-note initial states. */
static uint64_t mix64(uint64_t z)
{
    z = (z ^ (z >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
    z = (z ^ (z >> 27)) * UINT64_C(0x94d049bb133111eb);
    return z ^ (z >> 31);
}

static double white_noise(Voice *voice)
{
    voice->random += UINT64_C(0x9e3779b97f4a7c15);
    uint64_t z = mix64(voice->random);
    return (double)(z >> 11) * 0x1p-52 - 1.0;
}

/* Each lane plays the take after its neighbour's, and each note that the sample
 * plays on a key starts one take further on. */
static void start_lanes(Voice *voice, Sample *sample, unsigned velocity)
{
    if (!sample_plays(sample, voice->key, velocity))
        return;
    int semitones = sample->follow ? (int)voice->key - (int)sample->key : 0;
    size_t *turn = &sample->turns[voice->key];
    for (size_t i = 0; i < sample->lane_count; ++i) {
        const Take *take = &sample->takes[(*turn + i) % sample->take_count];
        voice->lanes[voice->lane_count++] = (Lane){akous_play(take, semitones),
                                                   sample->lanes[i][0], sample->lanes[i][1]};
    }
    *turn = (*turn + 1) % sample->take_count;
}

static void start_voice(AkousCore *core, Voice *voice, uint64_t note_id,
                        size_t instrument, unsigned key, unsigned velocity)
{
    voice->note_id = note_id;
    voice->start = core->frame;
    voice->releasing = 0;
    voice->cut = 0;
    voice->instrument = instrument;
    voice->key = key;
    voice->velocity = velocity / 127.0;
    voice->random = mix64(core->seed ^ (note_id * UINT64_C(0xd1b54a32d192ed03)));
    Instrument *patch = &core->instruments[instrument];
    if (patch->oscillator_count)
        memset(voice->phases, 0, patch->oscillator_count * sizeof(double));
    if (patch->noise_count)
        memset(voice->pink, 0, patch->noise_count * sizeof(PinkState));
    if (patch->formant_count)
        memset(voice->formants, 0, patch->formant_count * sizeof(*voice->formants));
    voice->lane_count = 0;
    for (size_t i = 0; i < patch->sample_count; ++i)
        start_lanes(voice, &patch->samples[i], velocity);
    memset(voice->heard, 0, sizeof(voice->heard));
    memset(voice->ladder_left, 0, sizeof(voice->ladder_left));
    memset(voice->ladder_right, 0, sizeof(voice->ladder_right));
}

static void release_voice(AkousCore *core, Voice *voice)
{
    Instrument *patch = &core->instruments[voice->instrument];
    double age = (double)(core->frame - voice->start);
    voice->release_level = held_level(patch->amplitude, age);
    voice->filter_release_level = held_level(patch->filter_envelope, age);
    voice->release_start = core->frame;
    voice->releasing = 1;
    if (patch->amplitude.release == 0.0)
        voice->note_id = 0;
}

static void end_note(AkousCore *core, uint64_t note_id)
{
    if (note_id == 0)
        return;
    for (size_t i = 0; i < core->music.count; ++i) {
        Voice *voice = &core->music.voices[i];
        if (voice->note_id == note_id && !voice->releasing) {
            release_voice(core, voice);
            return;
        }
    }
}

/* Fade a note out in 5 ms, on top of its envelopes, which go on. A note already
 * cut is left to its first cut, and one that has not sounded yet ends at once. */
static void cut_voice(const AkousCore *core, Voice *voice)
{
    if (voice->start == core->frame) {
        voice->note_id = 0;
    } else if (!voice->cut) {
        voice->cut = 1;
        voice->cut_start = core->frame;
    }
}

/* Whether a note that starts on an instrument cuts the one that a voice plays. */
static int cuts(const AkousCore *core, size_t instrument, const Voice *voice)
{
    size_t group = core->instruments[instrument].cut_group;
    return group && core->instruments[voice->instrument].cut_group == group;
}

/* Make way for a note that is about to start. */
static void cut_others(const AkousCore *core, Pool *pool, size_t instrument)
{
    for (size_t i = 0; i < pool->count; ++i) {
        Voice *voice = &pool->voices[i];
        if (voice->note_id && cuts(core, instrument, voice))
            cut_voice(core, voice);
    }
}

/* Whether an effect that starts now would free this voice at once. */
static int gives_way(const AkousCore *core, const Voice *voice, size_t instrument)
{
    return cuts(core, instrument, voice) && voice->start == core->frame;
}

/* An effect's ID comes from its place in the list, in a range music never
 * uses, so its noise does not depend on the score or on skipped effects. */
static void start_effect(AkousCore *core, size_t index)
{
    const Trigger *trigger = &core->triggers[index];
    if (!has_source(&core->instruments[trigger->instrument], trigger->key, trigger->velocity))
        return;
    for (size_t i = 0; i < core->effects.count; ++i) {
        Voice *voice = &core->effects.voices[i];
        if (voice->note_id && !gives_way(core, voice, trigger->instrument))
            continue;
        cut_others(core, &core->effects, trigger->instrument);
        start_voice(core, voice, (UINT64_C(1) << 63) | (index + 1),
                    trigger->instrument, trigger->key, trigger->velocity);
        voice->left = trigger->left;
        voice->right = trigger->right;
        voice->hold = trigger->hold;
        if (voice->hold <= 0.0)
            release_voice(core, voice);
        return;
    }
    ++core->skipped;
}

static void free_finished(AkousCore *core, Pool *pool)
{
    for (size_t i = 0; i < pool->count; ++i) {
        Voice *voice = &pool->voices[i];
        if (!voice->note_id)
            continue;
        if (exhausted(core, voice)
            || (voice->cut && (double)(core->frame - voice->cut_start) >= core->cut_length)
            || (voice->releasing
                && (double)(core->frame - voice->release_start)
                   >= core->instruments[voice->instrument].amplitude.release))
            voice->note_id = 0;
    }
}

static double oscillator_sample(const Oscillator *oscillator, unsigned key, double *phase)
{
    Pitch pitch = oscillator->pitches[key];
    if (pitch.increment >= 0.5)
        return 0.0;
    double sample;
    if (oscillator->waveform == 0) {
        sample = sin(2.0 * PI * *phase);
    } else {
        double position = *phase * TABLE_SIZE;
        size_t index = (size_t)position;
        double fraction = position - index;
        double a = pitch.table[index];
        double b = pitch.table[(index + 1) % TABLE_SIZE];
        sample = a + fraction * (b - a);
    }
    *phase += pitch.increment;
    *phase -= floor(*phase);
    return sample;
}

/* Parallel one-pole approximation to a pink (1/f power) noise spectrum. */
static double pink_noise(PinkState *pink, double white)
{
    double *s = pink->state;
    s[0] = 0.99886 * s[0] + white * 0.0555179;
    s[1] = 0.99332 * s[1] + white * 0.0750759;
    s[2] = 0.96900 * s[2] + white * 0.1538520;
    s[3] = 0.86650 * s[3] + white * 0.3104856;
    s[4] = 0.55000 * s[4] + white * 0.5329522;
    s[5] = -0.7616 * s[5] - white * 0.0168980;
    double result = s[0] + s[1] + s[2] + s[3] + s[4] + s[5] + s[6] + white * 0.5362;
    s[6] = white * 0.115926;
    return result * 0.11;
}

/* Four trapezoidal-integrator low-pass stages with zero-delay resonance feedback. */
static double ladder(double input, double *state, double g, double resonance)
{
    double g2 = g * g;
    double feedback_state = (1.0 - g)
        * (g2 * g * state[0] + g2 * state[1] + g * state[2] + state[3]);
    double value = (input - resonance * feedback_state) / (1.0 + resonance * g2 * g2);
    for (size_t i = 0; i < 4; ++i) {
        double v = (value - state[i]) * g;
        value = v + state[i];
        state[i] = value + v;
    }
    return value;
}

/* What all the formants of a note let through together. */
static void resonate(const Instrument *patch, Voice *voice, double *left, double *right)
{
    double sum_left = 0.0, sum_right = 0.0;
    for (size_t i = 0; i < patch->formant_count; ++i) {
        sum_left += akous_formant_next(&patch->formants[i], &voice->formants[i][0], *left);
        sum_right += akous_formant_next(&patch->formants[i], &voice->formants[i][1], *right);
    }
    *left = sum_left;
    *right = sum_right;
}

static void voice_sample(AkousCore *core, Voice *voice, double *out_left, double *out_right)
{
    Instrument *patch = &core->instruments[voice->instrument];
    double left = 0.0, right = 0.0;
    for (size_t i = 0; i < patch->oscillator_count; ++i) {
        const Oscillator *oscillator = &patch->oscillators[i];
        double sample = oscillator_sample(oscillator, voice->key, &voice->phases[i]);
        left += sample * oscillator->left;
        right += sample * oscillator->right;
    }
    for (size_t i = 0; i < patch->noise_count; ++i) {
        double sample = white_noise(voice);
        if (patch->noises[i].pink)
            sample = pink_noise(&voice->pink[i], sample);
        sample *= patch->noises[i].level;
        left += sample;
        right += sample;
    }
    for (size_t i = 0; i < voice->lane_count; ++i) {
        const Lane *lane = &voice->lanes[i];
        if (!lane_sounds(core, voice, lane))
            continue;
        double sample = akous_playback_read(&lane->playback, core->kernel,
                                            core->frame - voice->start);
        left += sample * lane->left;
        right += sample * lane->right;
    }
    if (patch->formant_count)
        resonate(patch, voice, &left, &right);
    if (patch->cutoff.value > 0.0) {
        double g = patch->filter_gain;
        if (patch->envelope_octaves != 0.0 || patch->velocity_octaves != 0.0) {
            double env = envelope_level(patch->filter_envelope, voice, core->frame,
                                        voice->filter_release_level);
            double octaves = patch->envelope_octaves * env
                           + patch->velocity_octaves * voice->velocity;
            double cutoff = patch->cutoff.value * exp2(octaves);
            cutoff = fmax(20.0, fmin(cutoff, fmin(20000.0, core->rate * 0.49)));
            g = filter_gain(cutoff, core->rate);
        }
        left = ladder(left, voice->ladder_left, g, patch->resonance);
        right = ladder(right, voice->ladder_right, g, patch->resonance);
    }
    listen(core, voice, left, right);
    double level = amplitude(core, voice);
    *out_left = left * level;
    *out_right = right * level;
}

/* Find how long each note is held, and how long until the next to start in its cut
 * group cuts it. */
static void prepare_ends(AkousCore *core)
{
    for (size_t i = 0; i < core->event_count; ++i) {
        const Event *event = &core->events[i];
        const Instrument *patch = &core->instruments[event->instrument];
        if (!event->note_on) {
            if (event->note_id) {
                Event *on = &core->events[event->note_id - 1];
                on->held = event->frame - on->frame;
            }
        } else if (patch->cut_group && has_source(patch, event->key, event->velocity)) {
            uint64_t *last = &core->instruments[patch->cut_group - 1].last_note;
            if (*last) {
                Event *previous = &core->events[*last - 1];
                previous->uncut = event->frame - previous->frame;
            }
            *last = event->note_id;
        }
    }
}

/* Play the opening of every note that fades within it, to find the level the
 * note will be judged by. Every note takes its turn, so that each of these has
 * the takes it will have when played, and plays at its own frame, so that the cutoff
 * moves as it will. */
static void prepare_openings(AkousCore *core)
{
    Voice *voice = &core->music.voices[0];
    uint64_t length = OPENING_SPANS * core->span;
    for (size_t i = 0; i < core->event_count; ++i) {
        Event *event = &core->events[i];
        Instrument *patch = &core->instruments[event->instrument];
        if (!event->note_on || !has_source(patch, event->key, event->velocity))
            continue;
        core->frame = event->frame;
        start_voice(core, voice, event->note_id, event->instrument, event->key, event->velocity);
        if (event->held >= length && event->uncut >= length)
            continue;
        move_settings(core, patch);
        /* The next note may start before this opening ends. */
        const Instrument before = *patch;
        for (uint64_t age = 0; age < length; ++age, ++core->frame) {
            double left, right;
            move_settings(core, patch);
            if (age == event->held)
                release_voice(core, voice);
            if (age == event->uncut)
                cut_voice(core, voice);
            free_finished(core, &core->music);
            if (!voice->note_id)
                break;
            voice_sample(core, voice, &left, &right);
        }
        *patch = before;
        latest_peak(voice, &event->opening[0], &event->opening[1]);
    }
    core->frame = 0;
    voice->note_id = 0;
    for (size_t i = 0; i < core->music_instrument_count; ++i) {
        Instrument *patch = &core->instruments[i];
        for (size_t s = 0; s < patch->sample_count; ++s)
            memset(patch->samples[s].turns, 0, sizeof(patch->samples[s].turns));
        akous_setting_rewind(&patch->level);
        akous_setting_rewind(&patch->cutoff);
        apply_level(patch);
        apply_cutoff(core, patch);
    }
}

int akous_prepare(AkousCore *core)
{
    if (!prepare_pool(core, &core->music, 0, core->music_instrument_count)
        || !prepare_pool(core, &core->effects, core->music_instrument_count,
                         core->instrument_count))
        return 0;
    prepare_ends(core);
    prepare_openings(core);
    return 1;
}

/* Drive, level and pan, for the sum of a music instrument's notes or for a
 * single effect. */
static void finish_instrument(const Instrument *patch, double *left, double *right)
{
    if (patch->drive > 0.0) {
        *left = akous_drive(*left, patch->drive);
        *right = akous_drive(*right, patch->drive);
    }
    *left *= patch->left;
    *right *= patch->right;
}

static void mix_music(AkousCore *core, double *out_left, double *out_right)
{
    double left = 0.0, right = 0.0;
    for (size_t i = 0; i < core->music.count; ++i) {
        Voice *voice = &core->music.voices[i];
        if (!voice->note_id)
            continue;
        Instrument *patch = &core->instruments[voice->instrument];
        double l, r;
        voice_sample(core, voice, &l, &r);
        patch->sum_left += l;
        patch->sum_right += r;
    }
    for (size_t i = 0; i < core->music_instrument_count; ++i) {
        Instrument *patch = &core->instruments[i];
        finish_instrument(patch, &patch->sum_left, &patch->sum_right);
        if (patch->group) {
            core->groups[patch->group - 1].sum_left += patch->sum_left;
            core->groups[patch->group - 1].sum_right += patch->sum_right;
        } else {
            left += patch->sum_left;
            right += patch->sum_right;
        }
        patch->sum_left = 0.0;
        patch->sum_right = 0.0;
    }
    for (size_t i = 0; i < core->group_count; ++i) {
        Group *group = &core->groups[i];
        if (group->drive > 0.0) {
            group->sum_left = akous_drive(group->sum_left, group->drive);
            group->sum_right = akous_drive(group->sum_right, group->drive);
        }
        if (group->compressed)
            akous_compress(&group->compressor, &group->sum_left, &group->sum_right);
        if (group->reverberant)
            akous_reverberate(&group->reverb, &group->sum_left, &group->sum_right);
        left += group->sum_left;
        right += group->sum_right;
        group->sum_left = 0.0;
        group->sum_right = 0.0;
    }
    MusicBus *bus = &core->bus;
    if (bus->compressed)
        akous_compress(&bus->compressor, &left, &right);
    if (bus->saturation > 0.0) {
        left = akous_drive(left, bus->saturation);
        right = akous_drive(right, bus->saturation);
    }
    if (bus->softened)
        akous_soften(&bus->softener, &left, &right);
    *out_left = fmax(-bus->ceiling, fmin(left * bus->level, bus->ceiling));
    *out_right = fmax(-bus->ceiling, fmin(right * bus->level, bus->ceiling));
}

static void mix_effects(AkousCore *core, double *out_left, double *out_right)
{
    double left = 0.0, right = 0.0;
    for (size_t i = 0; i < core->effects.count; ++i) {
        Voice *voice = &core->effects.voices[i];
        if (!voice->note_id)
            continue;
        double l, r;
        voice_sample(core, voice, &l, &r);
        finish_instrument(&core->instruments[voice->instrument], &l, &r);
        left += l * voice->left;
        right += r * voice->right;
    }
    *out_left = left * core->effects_level;
    *out_right = right * core->effects_level;
}

static float clamp_output(AkousCore *core, double sample)
{
    if (sample >= -1.0 && sample <= 1.0)
        return (float)sample;
    core->clamped = 1;
    return sample > 0.0 ? 1.0f : -1.0f;
}

void akous_render(AkousCore *core, size_t frames, float *output)
{
    for (size_t f = 0; f < frames; ++f, ++core->frame) {
        for (size_t i = 0; i < core->music_instrument_count; ++i)
            move_settings(core, &core->instruments[i]);
        free_finished(core, &core->music);
        while (core->next_event < core->event_count
               && core->events[core->next_event].frame == core->frame) {
            const Event *event = &core->events[core->next_event++];
            if (!event->note_on)
                end_note(core, event->note_id);
            else if (has_source(&core->instruments[event->instrument],
                                event->key, event->velocity)) {
                cut_others(core, &core->music, event->instrument);
                Voice *voice = choose_voice(core);
                start_voice(core, voice, event->note_id,
                            event->instrument, event->key, event->velocity);
                memcpy(voice->opening, event->opening, sizeof(voice->opening));
            }
        }
        /* Release before freeing, so a voice whose time is up can be reused
         * by a trigger at this same frame. */
        for (size_t i = 0; i < core->effects.count; ++i) {
            Voice *voice = &core->effects.voices[i];
            if (voice->note_id && !voice->releasing
                && (double)(core->frame - voice->start) >= voice->hold)
                release_voice(core, voice);
        }
        free_finished(core, &core->effects);
        while (core->next_trigger < core->trigger_count
               && core->triggers[core->next_trigger].frame == core->frame)
            start_effect(core, core->next_trigger++);

        double music_left, music_right, effects_left, effects_right;
        mix_music(core, &music_left, &music_right);
        mix_effects(core, &effects_left, &effects_right);
        output[2 * f] = clamp_output(core, music_left + effects_left);
        output[2 * f + 1] = clamp_output(core, music_right + effects_right);
    }
}

double akous_setting(const AkousCore *core, size_t instrument, int setting)
{
    return setting_of(&core->instruments[instrument], setting)->value;
}

int akous_clamped(const AkousCore *core)
{
    return core->clamped;
}

uint64_t akous_skipped(const AkousCore *core)
{
    return core->skipped;
}
