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
/* Above any number of a trigger, and in no ID of a note in music. */
#define EFFECT_NOTE (UINT64_C(1) << 63)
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
    /* Null for a sine. */
    const double *tables;
    double footage, detune;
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
    int filtered;
    Setting level, cutoff;
    /* The gains of its pan, and those of its place. */
    double pan[2], place[2];
    size_t group;
    /* The number of samples of the instruments before it. */
    size_t first_sample;
} Instrument;

struct AkousInstruments {
    unsigned rate;
    uint64_t span;
    /* The 5 ms that a cut takes, in frames and not rounded. */
    double cut_length;
    /* The most by which a note is moved up or down. */
    double cents;
    size_t count;
    Instrument *instruments;
    double *saw_tables, *square_tables, *kernel;
};

/* In a material the processors are at rest, and a performance works with copies. */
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
    /* For a note-on: where its takes are in the turns of the material, the frames until
     * its note-off and until it is cut, if ever, and its highest level in its opening
     * before the envelope, if either comes by then. */
    size_t turns;
    uint64_t held, uncut;
    double opening[2];
    /* The last frame before its note-off and its cut, or zero if either is at zero. */
    uint64_t last;
} Event;

struct AkousMaterial {
    AkousInstruments set;
    uint64_t seed;
    /* The 50 ms that a setting takes to move, in frames and not rounded. */
    double move_length;
    size_t group_count, event_count;
    Group *groups;
    Event *events;
    Change *changes;
    MusicBus bus;
    /* For each note in turn, the take that each sample it plays starts with. */
    size_t *turns;
    /* A tree over the events. Leaf i, at reach_leaves + i, holds the last frame at which
     * the note of event i comes back, or zero if it has none. Each node above, n, holds the higher
     * of nodes 2n and 2n + 1. */
    uint64_t *reach;
    size_t reach_leaves;
};

typedef struct {
    Playback playback;
    double left, right;
} Lane;

/* An oscillator in a note. */
typedef struct {
    double phase;
    Pitch pitch;
} Tone;

/* An instrument in use. */
typedef struct {
    Movement level, cutoff;
    /* These follow the level and the cutoff. */
    double left, right, filter_gain;
    double sum_left, sum_right;
} Player;

/* What a number of voices keep for each source and formant, with room in each voice for
 * any of some instruments. */
typedef struct {
    size_t tone_count, pink_count, lane_count, formant_count;
    Tone *tones;
    PinkState *pink;
    Lane *lanes;
    /* The left and right of each formant. */
    Resonance (*formants)[2];
} Room;

typedef struct {
    /* The order counts the notes that an ensemble starts. */
    uint64_t note_id, order, start, release_start, cut_start, random;
    /* The age at which its sources have all run out. */
    uint64_t end;
    int releasing, cut;
    /* A pause released it, or it came back after one, so its opening level, which was made
     * for the score, does not fit it. */
    int unforeseen;
    /* What it plays. The cue is that of an effect, and null in music. */
    const AkousInstruments *set;
    const Instrument *patch;
    const Player *player;
    const AkousCue *cue;
    size_t instrument;
    double velocity, release_level, filter_release_level;
    /* Its part of a room. */
    Tone *tones;
    PinkState *pink;
    Lane *lanes;
    Resonance (*formants)[2];
    size_t lane_count;
    double ladder_left[4], ladder_right[4];
    /* Peaks of its latest spans on each side, before the envelope. */
    double heard[SPANS][2];
    double opening[2];
    /* Used by effects only. */
    double left, right, hold;
} Voice;

/* Voices that share a clock. Its frames are those rendered so far, and what sounds
 * follows them. */
typedef struct {
    uint64_t seed;
    Voice *voices;
    size_t voice_count;
    uint64_t frame, started;
} Ensemble;

/* A note about to start. The turns are those of the samples that it plays, as take_turns
 * gives them. */
typedef struct {
    uint64_t note_id;
    const AkousInstruments *set;
    const Player *players;
    const AkousCue *cue;
    size_t instrument;
    unsigned key, velocity;
    double cents;
    const size_t *turns;
} Note;

struct AkousPerformance {
    const AkousMaterial *material;
    Ensemble ensemble;
    Player *players;
    Room room;
    Group *groups;
    MusicBus bus;
    /* The next frame of the score, and its next event. */
    uint64_t position;
    size_t next_event;
    int paused;
    /* Room to list the notes that come back. */
    uint64_t *returning;
};

struct AkousEffect {
    AkousInstruments set;
    /* These stay where they begin. */
    Player *players;
    unsigned key, velocity;
    double hold, level, decibels;
    size_t limit;
};

struct AkousCue {
    const AkousEffect *effect;
    /* One more than the index of the instrument that played last, or zero. */
    size_t last;
    /* The take that starts the next note of each sample on each key. */
    size_t (*places)[KEY_COUNT];
    /* Room for the takes of one note, and for every voice of the pool. */
    size_t *turns;
    Room room;
    size_t sample_count, voice_count;
};

struct AkousEffects {
    Ensemble ensemble;
    AkousLine level;
    uint64_t skipped;
};

/* Zeroed memory for a number of things in each of a number of places, and never null unless
 * that fails. */
static void *obtain(size_t places, size_t each, size_t size)
{
    if (each && places > SIZE_MAX / each)
        return NULL;
    size_t count = places * each;
    return calloc(count ? count : 1, size);
}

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

static int create_instruments(AkousInstruments *set, unsigned rate, size_t count)
{
    set->rate = rate;
    set->span = rate / 200 + (rate % 200 != 0);
    set->cut_length = rate / 200.0;
    set->count = count;
    set->instruments = calloc(count, sizeof(Instrument));
    return !count || set->instruments;
}

AkousMaterial *akous_material_create(unsigned rate, uint64_t seed, size_t instrument_count,
                                     size_t group_count, size_t event_count,
                                     size_t change_count)
{
    AkousMaterial *material = calloc(1, sizeof(*material));
    if (!material)
        return NULL;
    material->seed = seed;
    material->move_length = rate / 20.0;
    material->group_count = group_count;
    material->event_count = event_count;
    material->groups = calloc(group_count, sizeof(Group));
    material->events = calloc(event_count, sizeof(Event));
    material->changes = calloc(change_count, sizeof(Change));
    if (!create_instruments(&material->set, rate, instrument_count)
        || (group_count && !material->groups)
        || (event_count && !material->events)
        || (change_count && !material->changes)) {
        akous_material_destroy(material);
        return NULL;
    }
    return material;
}

AkousEffect *akous_effect_create(unsigned rate, size_t instrument_count, unsigned key,
                                 unsigned velocity, double hold, double level, double cents,
                                 double decibels, size_t limit)
{
    AkousEffect *effect = calloc(1, sizeof(*effect));
    if (!effect)
        return NULL;
    effect->key = key;
    effect->velocity = velocity;
    effect->hold = hold;
    effect->level = level;
    effect->set.cents = cents;
    effect->decibels = decibels;
    effect->limit = limit;
    if (!create_instruments(&effect->set, rate, instrument_count)) {
        akous_effect_destroy(effect);
        return NULL;
    }
    return effect;
}

AkousInstruments *akous_material_instruments(AkousMaterial *material)
{
    return &material->set;
}

AkousInstruments *akous_effect_instruments(AkousEffect *effect)
{
    return &effect->set;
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

static void free_instruments(AkousInstruments *set)
{
    if (set->instruments) {
        for (size_t i = 0; i < set->count; ++i) {
            free(set->instruments[i].oscillators);
            free(set->instruments[i].noises);
            free(set->instruments[i].formants);
            free_samples(&set->instruments[i]);
        }
    }
    free(set->instruments);
    free(set->saw_tables);
    free(set->square_tables);
    free(set->kernel);
}

static void free_room(Room *room)
{
    free(room->tones);
    free(room->pink);
    free(room->lanes);
    free(room->formants);
}

void akous_material_destroy(AkousMaterial *material)
{
    if (!material)
        return;
    free_instruments(&material->set);
    free(material->groups);
    free(material->events);
    free(material->changes);
    free(material->turns);
    free(material->reach);
    free(material);
}

void akous_performance_destroy(AkousPerformance *performance)
{
    if (!performance)
        return;
    if (performance->groups) {
        for (size_t i = 0; i < performance->material->group_count; ++i)
            akous_reverb_release(&performance->groups[i].reverb);
    }
    free(performance->ensemble.voices);
    free(performance->players);
    free_room(&performance->room);
    free(performance->groups);
    free(performance->returning);
    free(performance);
}

void akous_effect_destroy(AkousEffect *effect)
{
    if (!effect)
        return;
    free_instruments(&effect->set);
    free(effect->players);
    free(effect);
}

void akous_cue_destroy(AkousCue *cue)
{
    if (!cue)
        return;
    free(cue->places);
    free(cue->turns);
    free_room(&cue->room);
    free(cue);
}

void akous_effects_destroy(AkousEffects *effects)
{
    if (!effects)
        return;
    free(effects->ensemble.voices);
    free(effects);
}

int akous_instrument(AkousInstruments *set, size_t index, size_t oscillators,
                     size_t noises, size_t samples, size_t formants, size_t cut_group,
                     double drive, double level, double pan)
{
    Instrument *instrument = &set->instruments[index];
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
    return (!oscillators || instrument->oscillators) && (!noises || instrument->noises)
        && (!samples || instrument->samples) && (!formants || instrument->formants);
}

void akous_place(AkousInstruments *set, size_t instrument, double level, double pan)
{
    Instrument *patch = &set->instruments[instrument];
    balance(level, pan, &patch->place[0], &patch->place[1]);
}

/* The pitch of an oscillator on a key, which can lie beyond both ends of the keyboard, and
 * some cents from there, with the most harmonics that stay below half the rate. Every
 * pitch is worked out here, so that equal ones are equal to the bit. */
static Pitch pitch_on(const Oscillator *oscillator, unsigned rate, int key, double cents)
{
    double frequency = 440.0 * exp2(((double)key - 69.0) / 12.0
                          + (oscillator->detune + cents) / 1200.0 + 3.0 - log2(oscillator->footage));
    double increment = frequency / rate;
    Pitch pitch = {increment, NULL};
    if (increment >= 0.5 || !oscillator->tables)
        return pitch;
    unsigned table = 0;
    while (table + 1 < TABLE_LEVELS && increment * (1u << (table + 1)) < 0.5)
        ++table;
    pitch.table = oscillator->tables + table * TABLE_SIZE;
    return pitch;
}

int akous_oscillator(AkousInstruments *set, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan)
{
    Instrument *patch = &set->instruments[instrument];
    Oscillator *oscillator = &patch->oscillators[index];
    oscillator->waveform = waveform;
    balance(level, pan, &oscillator->left, &oscillator->right);
    oscillator->footage = footage;
    oscillator->detune = detune;
    if (waveform != 0) {
        double **bank = waveform == 1 ? &set->saw_tables : &set->square_tables;
        if (!*bank)
            *bank = make_tables(waveform == 2);
        if (!*bank)
            return 0;
        oscillator->tables = *bank;
    }
    for (int key = 0; key < KEY_COUNT; ++key)
        oscillator->pitches[key] = pitch_on(oscillator, set->rate, key, 0.0);
    return 1;
}

void akous_noise(AkousInstruments *set, size_t instrument, size_t index,
                 int pink, double level)
{
    Instrument *patch = &set->instruments[instrument];
    patch->noises[index] = (Noise){pink, level};
}

int akous_sample(AkousInstruments *set, size_t instrument, size_t index, unsigned key,
                 int follow, unsigned lowest_key, unsigned highest_key,
                 unsigned lowest_velocity, unsigned highest_velocity,
                 double level, size_t lanes, size_t takes)
{
    Sample *sample = &set->instruments[instrument].samples[index];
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

void akous_lane(AkousInstruments *set, size_t instrument, size_t sample, size_t index, double pan)
{
    Sample *owner = &set->instruments[instrument].samples[sample];
    balance(owner->level, pan, &owner->lanes[index][0], &owner->lanes[index][1]);
}

int akous_take(AkousInstruments *set, size_t instrument, size_t sample, size_t index,
               unsigned rate, const float *audio, size_t length,
               size_t loop_start, size_t loop_end, size_t loop_crossfade)
{
    Sample *owner = &set->instruments[instrument].samples[sample];
    Transposition highest = {owner->follow ? KEY_COUNT - 1 - (int)owner->key : 0, set->cents};
    if (!set->kernel)
        set->kernel = akous_kernel_create();
    return set->kernel
        && akous_take_prepare(&owner->takes[index], set->kernel, set->rate, rate, audio,
                              length, (Loop){loop_start, loop_end, loop_crossfade}, highest);
}

void akous_formant(AkousInstruments *set, size_t instrument, size_t index,
                   double hz, double q, double gain)
{
    akous_formant_prepare(&set->instruments[instrument].formants[index], hz, q, gain, set->rate);
}

void akous_envelope(AkousInstruments *set, size_t instrument, int filter,
                    double attack, double decay, double sustain, double release)
{
    Envelope envelope = {attack, decay, sustain, release};
    Instrument *patch = &set->instruments[instrument];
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

void akous_filter(AkousInstruments *set, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves)
{
    Instrument *patch = &set->instruments[instrument];
    akous_setting_prepare(&patch->cutoff, cutoff, 1);
    /* The linear ladder self-oscillates at feedback 4. Leave damping even
     * at the highest valid resonance so a held note reaches steady state. */
    patch->resonance = resonance * 3.8;
    patch->envelope_octaves = envelope_octaves;
    patch->velocity_octaves = velocity_octaves;
    patch->filtered = 1;
}

void akous_change(AkousMaterial *material, size_t index, uint64_t frame, size_t instrument,
                  int setting, double value)
{
    Instrument *patch = &material->set.instruments[instrument];
    akous_setting_add(setting == AKOUS_LEVEL ? &patch->level : &patch->cutoff,
                      material->changes, index, frame, value);
}

void akous_event(AkousMaterial *material, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity)
{
    material->events[index] = (Event){.frame = frame, .note_id = note_id, .instrument = instrument,
                                  .note_on = note_on, .key = key, .velocity = velocity,
                                  .held = UINT64_MAX, .uncut = UINT64_MAX, .last = UINT64_MAX};
}

void akous_join_group(AkousMaterial *material, size_t instrument, size_t group)
{
    material->set.instruments[instrument].group = group;
}

void akous_group_drive(AkousMaterial *material, size_t group, double amount)
{
    material->groups[group].drive = amount;
}

void akous_group_compressor(AkousMaterial *material, size_t group, double threshold_db,
                            double ratio, double attack, double release)
{
    material->groups[group].compressed = 1;
    akous_compressor_prepare(&material->groups[group].compressor, material->set.rate,
                             threshold_db, ratio, attack, release);
}

void akous_group_reverb(AkousMaterial *material, size_t group, double amount, double decay_seconds)
{
    material->groups[group].reverberant = 1;
    akous_reverb_prepare(&material->groups[group].reverb, material->set.rate, amount,
                         decay_seconds);
}

void akous_music_compressor(AkousMaterial *material, double threshold_db, double ratio,
                            double attack, double release)
{
    material->bus.compressed = 1;
    akous_compressor_prepare(&material->bus.compressor, material->set.rate,
                             threshold_db, ratio, attack, release);
}

void akous_music_softener(AkousMaterial *material, double cutoff)
{
    material->bus.softened = 1;
    akous_softener_prepare(&material->bus.softener, material->set.rate, cutoff);
}

void akous_music_levels(AkousMaterial *material, double saturation, double level,
                        double ceiling)
{
    /* Round down to a sample value, so that converting the output to float
     * cannot carry it above the ceiling. */
    float rounded = (float)ceiling;
    if (rounded > ceiling)
        rounded = nextafterf(rounded, 0.0f);
    material->bus.saturation = saturation;
    material->bus.level = level;
    material->bus.ceiling = rounded;
}

static void apply_level(const Instrument *patch, Player *player)
{
    player->left = player->level.value * patch->pan[0] * patch->place[0];
    player->right = player->level.value * patch->pan[1] * patch->place[1];
}

static void apply_cutoff(const AkousInstruments *set, Player *player)
{
    player->filter_gain = filter_gain(player->cutoff.value, set->rate);
}

/* The instruments of a set, each at the settings that it has before any change. */
static Player *create_players(const AkousInstruments *set)
{
    Player *players = obtain(set->count, 1, sizeof(Player));
    for (size_t i = 0; players && i < set->count; ++i) {
        const Instrument *patch = &set->instruments[i];
        players[i].level = akous_setting_begin(&patch->level);
        players[i].cutoff = akous_setting_begin(&patch->cutoff);
        apply_level(patch, &players[i]);
        apply_cutoff(set, &players[i]);
    }
    return players;
}

static void raise(size_t *highest, size_t count)
{
    if (count > *highest)
        *highest = count;
}

static int create_room(Room *room, const AkousInstruments *set, size_t voice_count)
{
    for (size_t i = 0; i < set->count; ++i) {
        const Instrument *patch = &set->instruments[i];
        size_t lanes = 0;
        for (size_t s = 0; s < patch->sample_count; ++s)
            lanes += patch->samples[s].lane_count;
        raise(&room->tone_count, patch->oscillator_count);
        raise(&room->pink_count, patch->noise_count);
        raise(&room->lane_count, lanes);
        raise(&room->formant_count, patch->formant_count);
    }
    room->tones = obtain(voice_count, room->tone_count, sizeof(Tone));
    room->pink = obtain(voice_count, room->pink_count, sizeof(PinkState));
    room->lanes = obtain(voice_count, room->lane_count, sizeof(Lane));
    room->formants = obtain(voice_count, room->formant_count, sizeof(*room->formants));
    return room->tones && room->pink && room->lanes && room->formants;
}

/* Give a voice the part of a room that has its number. */
static void move_in(const Ensemble *ensemble, Voice *voice, const Room *room)
{
    size_t number = (size_t)(voice - ensemble->voices);
    voice->tones = room->tones + number * room->tone_count;
    voice->pink = room->pink + number * room->pink_count;
    voice->lanes = room->lanes + number * room->lane_count;
    voice->formants = room->formants + number * room->formant_count;
}

static int create_voices(Ensemble *ensemble, uint64_t seed, size_t voice_count)
{
    ensemble->seed = seed;
    ensemble->voice_count = voice_count;
    ensemble->voices = calloc(voice_count, sizeof(Voice));
    return ensemble->voices != NULL;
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

static double cut_level(const Ensemble *ensemble, const Voice *voice)
{
    if (!voice->cut)
        return 1.0;
    return 1.0 - (double)(ensemble->frame - voice->cut_start) / voice->set->cut_length;
}

static double amplitude(const Ensemble *ensemble, const Voice *voice)
{
    return envelope_level(voice->patch->amplitude, voice, ensemble->frame, voice->release_level)
        * voice->velocity * cut_level(ensemble, voice);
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

static int lane_sounds(const Ensemble *ensemble, const Voice *voice, const Lane *lane)
{
    return ensemble->frame - voice->start < lane->playback.end;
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
 * it misjudges a note whose loudest part there is hidden by its envelope. It does not
 * fit a note that a pause released in that time or that came back after one, which is
 * judged by the highest level it has played so far instead. Other notes sharing its
 * drive, group and music bus are left out: they change what a note adds from moment to
 * moment. */
static double loudness(const Ensemble *ensemble, const Voice *voice)
{
    const Instrument *patch = voice->patch;
    const Player *player = voice->player;
    double left = voice->opening[0], right = voice->opening[1];
    if (voice->unforeseen || ensemble->frame - voice->start >= OPENING_SPANS * voice->set->span)
        latest_peak(voice, &left, &right);
    double level = amplitude(ensemble, voice);
    return fmax(akous_drive(left * level, patch->drive) * player->left,
                akous_drive(right * level, patch->drive) * player->right);
}

/* Keep the highest levels of the latest spans of the note. */
static void listen(const Ensemble *ensemble, Voice *voice, double left, double right)
{
    uint64_t age = ensemble->frame - voice->start;
    double *peaks = voice->heard[age / voice->set->span % SPANS];
    if (age % voice->set->span == 0)
        peaks[0] = peaks[1] = 0.0;
    peaks[0] = fmax(peaks[0], fabs(left));
    peaks[1] = fmax(peaks[1], fabs(right));
}

/* Music always gets a voice, taken from another note if need be. Notes are as old as the
 * order in which they were started. */
static Voice *choose_voice(Ensemble *ensemble)
{
    Voice *oldest = &ensemble->voices[0];
    Voice *quietest = NULL;
    double quiet_level = 0.0;
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (!voice->note_id)
            return voice;
        if (voice->order < oldest->order)
            oldest = voice;
        if (voice->releasing || voice->cut) {
            double level = loudness(ensemble, voice);
            if (!quietest || level < quiet_level
                || (level == quiet_level && voice->order < quietest->order)) {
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

/* Where the noise of a note begins. */
static uint64_t random_of(uint64_t seed, uint64_t note_id)
{
    return mix64(seed ^ (note_id * UINT64_C(0xd1b54a32d192ed03)));
}

static double white_noise(Voice *voice)
{
    voice->random += UINT64_C(0x9e3779b97f4a7c15);
    uint64_t z = mix64(voice->random);
    return (double)(z >> 11) * 0x1p-52 - 1.0;
}

/* The take that each sample a note plays starts with, in the order of the samples, given
 * the places of an instrument's samples on every key. Each note that a sample plays on a
 * key moves it on by one there. Returns how many samples play. */
static size_t take_turns(const Instrument *patch, unsigned key, unsigned velocity,
                         size_t (*places)[KEY_COUNT], size_t *turns)
{
    size_t count = 0;
    for (size_t i = 0; i < patch->sample_count; ++i) {
        const Sample *sample = &patch->samples[i];
        if (!sample_plays(sample, key, velocity))
            continue;
        size_t *place = &places[patch->first_sample + i][key];
        turns[count++] = *place;
        *place = (*place + 1) % sample->take_count;
    }
    return count;
}

/* Number the samples of all instruments, and return how many there are. */
static size_t number_samples(AkousInstruments *set)
{
    size_t count = 0;
    for (size_t i = 0; i < set->count; ++i) {
        set->instruments[i].first_sample = count;
        count += set->instruments[i].sample_count;
    }
    return count;
}

/* Each lane plays the take after its neighbour's. */
static void start_lanes(Voice *voice, const Sample *sample, size_t turn, const Note *note)
{
    Transposition by = {sample->follow ? (int)note->key - (int)sample->key : 0, note->cents};
    for (size_t i = 0; i < sample->lane_count; ++i) {
        const Take *take = &sample->takes[(turn + i) % sample->take_count];
        Playback playback = akous_play(take, by);
        voice->lanes[voice->lane_count++] = (Lane){playback, sample->lanes[i][0],
                                                   sample->lanes[i][1]};
        if (playback.end > voice->end)
            voice->end = playback.end;
    }
}

/* The pitch of an oscillator in a note. What moves it chooses the table again, so that
 * it aliases no more than any other note there. Whole semitones of the cents move the key,
 * and the remainder is exact, so one moved by whole semitones alone is exactly at the pitch
 * of another key. */
static Pitch pitch_of(const Oscillator *oscillator, const Note *note)
{
    if (note->cents == 0.0)
        return oscillator->pitches[note->key];
    double rest = fmod(note->cents, 100.0);
    int semitones = (int)((note->cents - rest) / 100.0);
    return pitch_on(oscillator, note->set->rate, (int)note->key + semitones, rest);
}

static void start_voice(Ensemble *ensemble, Voice *voice, const Note *note)
{
    const Instrument *patch = &note->set->instruments[note->instrument];
    voice->note_id = note->note_id;
    voice->order = ++ensemble->started;
    voice->start = ensemble->frame;
    voice->releasing = 0;
    voice->cut = 0;
    voice->unforeseen = 0;
    voice->set = note->set;
    voice->patch = patch;
    voice->player = &note->players[note->instrument];
    voice->cue = note->cue;
    voice->instrument = note->instrument;
    voice->velocity = note->velocity / 127.0;
    voice->random = random_of(ensemble->seed, note->note_id);
    /* Oscillators, noise and loops never end by themselves. */
    voice->end = synthesizes(patch) ? UINT64_MAX : 0;
    for (size_t i = 0; i < patch->oscillator_count; ++i)
        voice->tones[i] = (Tone){0.0, pitch_of(&patch->oscillators[i], note)};
    if (patch->noise_count)
        memset(voice->pink, 0, patch->noise_count * sizeof(PinkState));
    if (patch->formant_count)
        memset(voice->formants, 0, patch->formant_count * sizeof(*voice->formants));
    voice->lane_count = 0;
    const size_t *turns = note->turns;
    for (size_t i = 0; i < patch->sample_count; ++i) {
        if (sample_plays(&patch->samples[i], note->key, note->velocity))
            start_lanes(voice, &patch->samples[i], *turns++, note);
    }
    memset(voice->heard, 0, sizeof(voice->heard));
    memset(voice->ladder_left, 0, sizeof(voice->ladder_left));
    memset(voice->ladder_right, 0, sizeof(voice->ladder_right));
}

static void release_voice(Ensemble *ensemble, Voice *voice)
{
    const Instrument *patch = voice->patch;
    double age = (double)(ensemble->frame - voice->start);
    voice->release_level = held_level(patch->amplitude, age);
    voice->filter_release_level = held_level(patch->filter_envelope, age);
    voice->release_start = ensemble->frame;
    voice->releasing = 1;
    if (patch->amplitude.release == 0.0)
        voice->note_id = 0;
}

static void end_note(Ensemble *ensemble, uint64_t note_id)
{
    if (note_id == 0)
        return;
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (voice->note_id == note_id && !voice->releasing) {
            release_voice(ensemble, voice);
            return;
        }
    }
}

/* Fade a note out in 5 ms, on top of its envelopes, which go on. A note already
 * cut is left to its first cut, and one that has not sounded yet ends at once. */
static void cut_voice(const Ensemble *ensemble, Voice *voice)
{
    if (voice->start == ensemble->frame) {
        voice->note_id = 0;
    } else if (!voice->cut) {
        voice->cut = 1;
        voice->cut_start = ensemble->frame;
    }
}

/* Whether a note that is about to start cuts the one that a voice plays. Effects cut only
 * notes of their own. */
static int cuts(const Note *note, const Voice *voice)
{
    size_t group = note->set->instruments[note->instrument].cut_group;
    return group && voice->cue == note->cue && voice->patch->cut_group == group;
}

/* Make way for a note that is about to start. */
static void cut_others(Ensemble *ensemble, const Note *note)
{
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (voice->note_id && cuts(note, voice))
            cut_voice(ensemble, voice);
    }
}

static void free_finished(Ensemble *ensemble)
{
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (!voice->note_id)
            continue;
        if (ensemble->frame - voice->start >= voice->end
            || (voice->cut
                && (double)(ensemble->frame - voice->cut_start) >= voice->set->cut_length)
            || (voice->releasing
                && (double)(ensemble->frame - voice->release_start)
                   >= voice->patch->amplitude.release))
            voice->note_id = 0;
    }
}

static double oscillator_sample(const Oscillator *oscillator, Tone *tone)
{
    Pitch pitch = tone->pitch;
    double *phase = &tone->phase;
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

static void voice_sample(const Ensemble *ensemble, Voice *voice, double *out_left,
                         double *out_right)
{
    const Instrument *patch = voice->patch;
    const Player *player = voice->player;
    double left = 0.0, right = 0.0;
    for (size_t i = 0; i < patch->oscillator_count; ++i) {
        const Oscillator *oscillator = &patch->oscillators[i];
        double sample = oscillator_sample(oscillator, &voice->tones[i]);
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
        if (!lane_sounds(ensemble, voice, lane))
            continue;
        double sample = akous_playback_read(&lane->playback, voice->set->kernel,
                                            ensemble->frame - voice->start);
        left += sample * lane->left;
        right += sample * lane->right;
    }
    if (patch->formant_count)
        resonate(patch, voice, &left, &right);
    if (patch->filtered) {
        double g = player->filter_gain;
        if (patch->envelope_octaves != 0.0 || patch->velocity_octaves != 0.0) {
            double env = envelope_level(patch->filter_envelope, voice, ensemble->frame,
                                        voice->filter_release_level);
            double octaves = patch->envelope_octaves * env
                           + patch->velocity_octaves * voice->velocity;
            double cutoff = player->cutoff.value * exp2(octaves);
            cutoff = fmax(20.0, fmin(cutoff, fmin(20000.0, voice->set->rate * 0.49)));
            g = filter_gain(cutoff, voice->set->rate);
        }
        left = ladder(left, voice->ladder_left, g, patch->resonance);
        right = ladder(right, voice->ladder_right, g, patch->resonance);
    }
    listen(ensemble, voice, left, right);
    double level = amplitude(ensemble, voice);
    *out_left = left * level;
    *out_right = right * level;
}

/* The score stays at the last frame that can be counted. */
static void go_on(AkousPerformance *performance)
{
    if (performance->position < UINT64_MAX)
        ++performance->position;
}

/* Bring the settings of an instrument to the next frame of the score. */
static void move_settings(AkousPerformance *performance, size_t instrument)
{
    const AkousMaterial *material = performance->material;
    const Instrument *patch = &material->set.instruments[instrument];
    Player *player = &performance->players[instrument];
    if (akous_setting_move(&patch->level, &player->level, material->changes,
                           material->move_length, performance->position))
        apply_level(patch, player);
    if (akous_setting_move(&patch->cutoff, &player->cutoff, material->changes,
                           material->move_length, performance->position))
        apply_cutoff(&material->set, player);
}

/* Everything up to the next frame that does not come from the events there. */
static void begin_frame(AkousPerformance *performance)
{
    for (size_t i = 0; i < performance->material->set.count; ++i)
        move_settings(performance, i);
    free_finished(&performance->ensemble);
}

static Voice *start_note(AkousPerformance *performance, const Event *event)
{
    const AkousMaterial *material = performance->material;
    Ensemble *ensemble = &performance->ensemble;
    Note note = {.note_id = event->note_id, .set = &material->set, .players = performance->players,
                 .instrument = event->instrument, .key = event->key, .velocity = event->velocity,
                 .turns = material->turns + event->turns};
    cut_others(ensemble, &note);
    Voice *voice = choose_voice(ensemble);
    start_voice(ensemble, voice, &note);
    memcpy(voice->opening, event->opening, sizeof(voice->opening));
    return voice;
}

static void perform_events(AkousPerformance *performance)
{
    const AkousMaterial *material = performance->material;
    while (performance->next_event < material->event_count
           && material->events[performance->next_event].frame == performance->position) {
        const Event *event = &material->events[performance->next_event++];
        if (!event->note_on)
            end_note(&performance->ensemble, event->note_id);
        else if (has_source(&material->set.instruments[event->instrument],
                            event->key, event->velocity))
            start_note(performance, event);
    }
}

/* The last note among the events before one, counted from zero, that comes back at a
 * frame. Zero if none does. It takes two steps at most for each level of the tree, and
 * so never more than two for each bit of an index. */
static uint64_t last_to_return(const AkousMaterial *material, size_t before, uint64_t frame)
{
    const uint64_t *reach = material->reach;
    size_t node = material->reach_leaves + before;
    /* Go up until the node just before this one holds such a note. */
    while (node > 1 && (!(node & 1) || reach[node - 1] < frame))
        node /= 2;
    if (node <= 1)
        return 0;
    --node;
    while (node < material->reach_leaves)
        node = 2 * node + (reach[2 * node + 1] >= frame);
    return node - material->reach_leaves + 1;
}

/* Start the notes that come back, in the order of the score. They are looked for from the
 * last one back, so that those without a voice cost nothing. */
static void bring_back(AkousPerformance *performance)
{
    const AkousMaterial *material = performance->material;
    size_t count = 0, before = performance->next_event;
    while (count < performance->ensemble.voice_count) {
        uint64_t note_id = last_to_return(material, before, performance->position);
        if (!note_id)
            break;
        performance->returning[count++] = note_id;
        before = note_id - 1;
    }
    while (count) {
        uint64_t note_id = performance->returning[--count];
        start_note(performance, &material->events[note_id - 1])->unforeseen = 1;
    }
}

void akous_pause(AkousPerformance *performance)
{
    Ensemble *ensemble = &performance->ensemble;
    if (performance->paused)
        return;
    performance->paused = 1;
    begin_frame(performance);
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (!voice->note_id || voice->releasing)
            continue;
        /* One that came back and has not sounded yet ends at once. */
        if (voice->start == ensemble->frame) {
            voice->note_id = 0;
        } else {
            voice->unforeseen = 1;
            release_voice(ensemble, voice);
        }
    }
}

void akous_resume(AkousPerformance *performance)
{
    if (!performance->paused)
        return;
    performance->paused = 0;
    begin_frame(performance);
    bring_back(performance);
}

uint64_t akous_position(const AkousPerformance *performance)
{
    return performance->position;
}

/* At the beginning of the score, paused. */
static AkousPerformance *create_performance(const AkousMaterial *material, size_t voice_count)
{
    AkousPerformance *performance = calloc(1, sizeof(*performance));
    if (!performance)
        return NULL;
    performance->material = material;
    performance->paused = 1;
    performance->bus = material->bus;
    performance->groups = calloc(material->group_count, sizeof(Group));
    performance->returning = calloc(voice_count, sizeof(uint64_t));
    performance->players = create_players(&material->set);
    int ready = (!material->group_count || performance->groups) && performance->returning
        && performance->players && create_voices(&performance->ensemble, material->seed, voice_count)
        && create_room(&performance->room, &material->set, voice_count);
    for (size_t i = 0; ready && i < voice_count; ++i)
        move_in(&performance->ensemble, &performance->ensemble.voices[i], &performance->room);
    for (size_t i = 0; ready && i < material->group_count; ++i) {
        Group *group = &performance->groups[i];
        *group = material->groups[i];
        ready = !group->reverberant || akous_reverb_open(&group->reverb);
    }
    if (!ready) {
        akous_performance_destroy(performance);
        return NULL;
    }
    return performance;
}

AkousPerformance *akous_performance_create(const AkousMaterial *material, size_t voice_count,
                                           uint64_t frame, int playing)
{
    AkousPerformance *performance = create_performance(material, voice_count);
    if (!performance)
        return NULL;
    performance->position = frame;
    while (performance->next_event < material->event_count
           && material->events[performance->next_event].frame < frame)
        ++performance->next_event;
    begin_frame(performance);
    if (playing)
        akous_resume(performance);
    return performance;
}

/* Give each note its takes, in the order of the score. */
static int prepare_turns(AkousMaterial *material)
{
    size_t samples = number_samples(&material->set), total = 0;
    for (size_t i = 0; i < material->event_count; ++i) {
        if (material->events[i].note_on)
            total += material->set.instruments[material->events[i].instrument].sample_count;
    }
    /* One more of each than is needed, so that neither is null when none are. */
    size_t (*places)[KEY_COUNT] = calloc(samples + 1, sizeof(*places));
    material->turns = calloc(total + 1, sizeof(size_t));
    int ready = places && material->turns;
    size_t next = 0;
    for (size_t i = 0; ready && i < material->event_count; ++i) {
        Event *event = &material->events[i];
        if (!event->note_on)
            continue;
        event->turns = next;
        next += take_turns(&material->set.instruments[event->instrument], event->key,
                           event->velocity, places, material->turns + next);
    }
    free(places);
    return ready;
}

/* Note that a note ends at a frame. */
static void end_before(Event *on, uint64_t frame)
{
    uint64_t last = frame ? frame - 1 : 0;
    if (last < on->last)
        on->last = last;
}

/* Find how long each note is held, and how long until the next to start in its cut
 * group cuts it. */
static int prepare_ends(AkousMaterial *material)
{
    /* The last note to start in each cut group so far, or zero. */
    uint64_t *last_notes = calloc(material->set.count, sizeof(uint64_t));
    if (material->set.count && !last_notes)
        return 0;
    for (size_t i = 0; i < material->event_count; ++i) {
        const Event *event = &material->events[i];
        const Instrument *patch = &material->set.instruments[event->instrument];
        if (!event->note_on) {
            if (event->note_id) {
                Event *on = &material->events[event->note_id - 1];
                on->held = event->frame - on->frame;
                end_before(on, event->frame);
            }
        } else if (patch->cut_group && has_source(patch, event->key, event->velocity)) {
            uint64_t *last = &last_notes[patch->cut_group - 1];
            if (*last) {
                Event *previous = &material->events[*last - 1];
                previous->uncut = event->frame - previous->frame;
                end_before(previous, event->frame);
            }
            *last = event->note_id;
        }
    }
    free(last_notes);
    return 1;
}

/* Play the opening of a note that has just started, to find the level it will be judged
 * by if it fades within it. It plays at its own frame, so that the cutoff moves as it
 * will. */
static void prepare_opening(AkousPerformance *performance, Event *event)
{
    Ensemble *ensemble = &performance->ensemble;
    Voice *voice = &ensemble->voices[0];
    Player *player = &performance->players[event->instrument];
    uint64_t length = OPENING_SPANS * performance->material->set.span;
    move_settings(performance, event->instrument);
    /* The next note may start before this opening ends. */
    const Player before = *player;
    for (uint64_t age = 0; age < length; ++age, ++ensemble->frame, go_on(performance)) {
        double left, right;
        move_settings(performance, event->instrument);
        if (age == event->held)
            release_voice(ensemble, voice);
        if (age == event->uncut)
            cut_voice(ensemble, voice);
        free_finished(ensemble);
        if (!voice->note_id)
            break;
        voice_sample(ensemble, voice, &left, &right);
    }
    *player = before;
    latest_peak(voice, &event->opening[0], &event->opening[1]);
}

/* The last frame at which a note comes back, given the age at which its sources have all
 * run out. If that is no later than the note's own frame, it never does. */
static uint64_t reach_of(const Event *event, uint64_t end)
{
    /* No age reaches the highest end, not even from frame zero. */
    if (end == UINT64_MAX || end - 1 > UINT64_MAX - event->frame)
        return event->last;
    uint64_t sounds = event->frame + (end - 1);
    return sounds < event->last ? sounds : event->last;
}

/* Start every note by itself, to find what depends on how it plays. */
static int prepare_notes(AkousMaterial *material)
{
    AkousPerformance *performance = create_performance(material, 1);
    material->reach_leaves = 1;
    while (material->reach_leaves <= material->event_count)
        material->reach_leaves *= 2;
    material->reach = calloc(2 * material->reach_leaves, sizeof(uint64_t));
    if (!performance || !material->reach) {
        akous_performance_destroy(performance);
        return 0;
    }
    Ensemble *ensemble = &performance->ensemble;
    uint64_t length = OPENING_SPANS * material->set.span;
    for (size_t i = 0; i < material->event_count; ++i) {
        Event *event = &material->events[i];
        if (!event->note_on || !has_source(&material->set.instruments[event->instrument],
                                           event->key, event->velocity))
            continue;
        ensemble->frame = performance->position = event->frame;
        ensemble->voices[0].note_id = 0;
        const Voice *voice = start_note(performance, event);
        material->reach[material->reach_leaves + i] = reach_of(event, voice->end);
        if (event->held < length || event->uncut < length)
            prepare_opening(performance, event);
    }
    for (size_t node = material->reach_leaves - 1; node; --node) {
        uint64_t left = material->reach[2 * node], right = material->reach[2 * node + 1];
        material->reach[node] = left > right ? left : right;
    }
    akous_performance_destroy(performance);
    return 1;
}

int akous_prepare(AkousMaterial *material)
{
    return prepare_turns(material) && prepare_ends(material) && prepare_notes(material);
}

/* Drive, level and pan, for the sum of a music instrument's notes or for a
 * single effect. */
static void finish_instrument(const Instrument *patch, const Player *player,
                              double *left, double *right)
{
    if (patch->drive > 0.0) {
        *left = akous_drive(*left, patch->drive);
        *right = akous_drive(*right, patch->drive);
    }
    *left *= player->left;
    *right *= player->right;
}

/* Decaying state would otherwise reach subnormal numbers, which are slow enough on some
 * processors to make a paused track miss its deadline. A score that plays is left alone,
 * so that nothing here can change what it sounds like. */
static void settle_ladder(double *state)
{
    for (size_t i = 0; i < 4; ++i) {
        if (fabs(state[i]) < 1e-100)
            state[i] = 0.0;
    }
}

static void mix_music(AkousPerformance *performance, double *out_left, double *out_right)
{
    const AkousMaterial *material = performance->material;
    Ensemble *ensemble = &performance->ensemble;
    double left = 0.0, right = 0.0;
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (!voice->note_id)
            continue;
        Player *player = &performance->players[voice->instrument];
        double l, r;
        voice_sample(ensemble, voice, &l, &r);
        if (performance->paused) {
            settle_ladder(voice->ladder_left);
            settle_ladder(voice->ladder_right);
        }
        player->sum_left += l;
        player->sum_right += r;
    }
    for (size_t i = 0; i < material->set.count; ++i) {
        const Instrument *patch = &material->set.instruments[i];
        Player *player = &performance->players[i];
        finish_instrument(patch, player, &player->sum_left, &player->sum_right);
        if (patch->group) {
            performance->groups[patch->group - 1].sum_left += player->sum_left;
            performance->groups[patch->group - 1].sum_right += player->sum_right;
        } else {
            left += player->sum_left;
            right += player->sum_right;
        }
        player->sum_left = 0.0;
        player->sum_right = 0.0;
    }
    for (size_t i = 0; i < material->group_count; ++i) {
        Group *group = &performance->groups[i];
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
    MusicBus *bus = &performance->bus;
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

static void next_music(AkousPerformance *performance, double *left, double *right)
{
    begin_frame(performance);
    if (!performance->paused)
        perform_events(performance);
    mix_music(performance, left, right);
    ++performance->ensemble.frame;
    if (!performance->paused)
        go_on(performance);
}

int akous_effect_prepare(AkousEffect *effect)
{
    number_samples(&effect->set);
    effect->players = create_players(&effect->set);
    return effect->players != NULL;
}

AkousCue *akous_cue_create(const AkousEffects *effects, const AkousEffect *effect)
{
    const AkousInstruments *set = &effect->set;
    AkousCue *cue = calloc(1, sizeof(*cue));
    if (!cue)
        return NULL;
    size_t samples = 0;
    for (size_t i = 0; i < set->count; ++i)
        samples += set->instruments[i].sample_count;
    cue->effect = effect;
    cue->sample_count = samples;
    cue->voice_count = effects->ensemble.voice_count;
    cue->places = obtain(samples, 1, sizeof(*cue->places));
    cue->turns = obtain(samples, 1, sizeof(size_t));
    if (!create_room(&cue->room, set, effects->ensemble.voice_count) || !cue->places || !cue->turns) {
        akous_cue_destroy(cue);
        return NULL;
    }
    return cue;
}

AkousEffects *akous_effects_create(uint64_t seed, size_t voice_count, double level)
{
    AkousEffects *effects = calloc(1, sizeof(*effects));
    if (!effects)
        return NULL;
    /* A line without any length is at its value at once. */
    effects->level = (AkousLine){level, level, 0.0, 0};
    if (!create_voices(&effects->ensemble, seed, voice_count)) {
        akous_effects_destroy(effects);
        return NULL;
    }
    return effects;
}

/* The ways in which a trigger varies. Each has numbers of its own, apart from the noise. */
enum { VARY_INSTRUMENT = 1, VARY_PITCH, VARY_LEVEL };

static uint64_t variation(uint64_t random, uint64_t way)
{
    return mix64(random ^ (way * UINT64_C(0xa0761d6478bd642f)));
}

/* From zero to just below one. */
static double fraction(uint64_t random)
{
    return (double)(random >> 11) * 0x1p-53;
}

/* Any instrument but the one that played last, if there is another. */
static size_t choose_instrument(const AkousCue *cue, uint64_t random)
{
    size_t count = cue->effect->set.count;
    if (!cue->last || count == 1)
        return random % count;
    size_t chosen = random % (count - 1);
    return chosen + (chosen + 1 >= cue->last);
}

void akous_trigger(AkousEffects *effects, AkousCue *cue, uint64_t number, double level, double pan)
{
    const AkousEffect *effect = cue->effect;
    Ensemble *ensemble = &effects->ensemble;
    uint64_t note_id = EFFECT_NOTE | number;
    uint64_t random = random_of(ensemble->seed, note_id);
    size_t instrument = choose_instrument(cue, variation(random, VARY_INSTRUMENT));
    double cents = effect->set.cents * (2.0 * fraction(variation(random, VARY_PITCH)) - 1.0);
    double decibels = -effect->decibels * fraction(variation(random, VARY_LEVEL));
    Note note = {.note_id = note_id, .set = &effect->set, .players = effect->players, .cue = cue,
                 .instrument = instrument, .key = effect->key, .velocity = effect->velocity,
                 .cents = cents, .turns = cue->turns};
    Voice *chosen = NULL;
    size_t sounding = 0;
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        /* One that it cuts before it was ever heard gives its voice at once. */
        if (!voice->note_id || (cuts(&note, voice) && voice->start == ensemble->frame)) {
            if (!chosen)
                chosen = voice;
        } else if (voice->cue == cue && !voice->cut && !cuts(&note, voice)) {
            ++sounding;
        }
    }
    if (!chosen || (effect->limit && sounding >= effect->limit)) {
        ++effects->skipped;
        return;
    }
    cut_others(ensemble, &note);
    take_turns(&effect->set.instruments[instrument], effect->key, effect->velocity, cue->places,
               cue->turns);
    move_in(ensemble, chosen, &cue->room);
    start_voice(ensemble, chosen, &note);
    cue->last = instrument + 1;
    balance(level * effect->level * pow(10.0, decibels / 20.0), pan, &chosen->left, &chosen->right);
    chosen->hold = effect->hold;
    if (chosen->hold <= 0.0)
        release_voice(ensemble, chosen);
}

int akous_cue_sounds(const AkousEffects *effects, const AkousCue *cue)
{
    for (size_t i = 0; i < effects->ensemble.voice_count; ++i) {
        const Voice *voice = &effects->ensemble.voices[i];
        if (voice->note_id && voice->cue == cue)
            return 1;
    }
    return 0;
}

uint64_t akous_effect_note(const AkousEffects *effects, size_t voice)
{
    uint64_t note_id = effects->ensemble.voices[voice].note_id;
    return note_id ? note_id ^ EFFECT_NOTE : 0;
}

static size_t instruments_memory(const AkousInstruments *set)
{
    size_t tables = TABLE_LEVELS * TABLE_SIZE * sizeof(double);
    size_t bytes = set->count * sizeof(Instrument) + (set->saw_tables ? tables : 0)
        + (set->square_tables ? tables : 0) + (set->kernel ? akous_kernel_memory() : 0);
    for (size_t i = 0; i < set->count; ++i) {
        const Instrument *patch = &set->instruments[i];
        bytes += patch->oscillator_count * sizeof(Oscillator) + patch->noise_count * sizeof(Noise)
            + patch->sample_count * sizeof(Sample) + patch->formant_count * sizeof(Formant);
        for (size_t s = 0; s < patch->sample_count; ++s) {
            const Sample *sample = &patch->samples[s];
            bytes += sample->lane_count * sizeof(*sample->lanes);
            for (size_t t = 0; t < sample->take_count; ++t)
                bytes += sizeof(Take) + akous_take_memory(&sample->takes[t]);
        }
    }
    return bytes;
}

size_t akous_cue_memory(const AkousCue *cue)
{
    const Room *room = &cue->room;
    return sizeof(AkousEffect) + sizeof(AkousCue) + instruments_memory(&cue->effect->set)
        + cue->effect->set.count * sizeof(Player)
        + cue->sample_count * (sizeof(*cue->places) + sizeof(size_t))
        + cue->voice_count * (room->tone_count * sizeof(Tone) + room->pink_count * sizeof(PinkState)
                              + room->lane_count * sizeof(Lane)
                              + room->formant_count * sizeof(*room->formants));
}

AkousLine akous_line(unsigned rate, double value)
{
    return (AkousLine){value, value, rate / 20.0, 0};
}

int akous_line_over(const AkousLine *line)
{
    return (double)line->gone >= line->length;
}

int akous_line_moves(const AkousLine *line)
{
    return line->from != line->to && !akous_line_over(line);
}

static double line_value(const AkousLine *line)
{
    if (akous_line_over(line))
        return line->to;
    return line->from + (line->to - line->from) * (double)line->gone / line->length;
}

void akous_line_go(AkousLine *line, double to)
{
    line->from = line_value(line);
    line->to = to;
    line->gone = 0;
}

static double next_of_line(AkousLine *line)
{
    double value = line_value(line);
    ++line->gone;
    return value;
}

static void next_effects(AkousEffects *effects, double *out_left, double *out_right)
{
    Ensemble *ensemble = &effects->ensemble;
    double left = 0.0, right = 0.0, level = next_of_line(&effects->level);
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (!voice->note_id)
            continue;
        double l, r;
        voice_sample(ensemble, voice, &l, &r);
        finish_instrument(voice->patch, voice->player, &l, &r);
        left += l * voice->left;
        right += r * voice->right;
    }
    ++ensemble->frame;
    /* What ends by the next frame ends now, so that a trigger there can have its voice. */
    for (size_t i = 0; i < ensemble->voice_count; ++i) {
        Voice *voice = &ensemble->voices[i];
        if (voice->note_id && !voice->releasing
            && (double)(ensemble->frame - voice->start) >= voice->hold)
            release_voice(ensemble, voice);
    }
    free_finished(ensemble);
    *out_left = left * level;
    *out_right = right * level;
}

static float clamp_output(double sample, int *clamped)
{
    if (sample >= -1.0 && sample <= 1.0)
        return (float)sample;
    *clamped = 1;
    return sample > 0.0 ? 1.0f : -1.0f;
}

/* Leaves a value within the limit as it is, to the bit. */
static double limited(double value, double limit)
{
    return value > limit ? limit : value < -limit ? -limit : value;
}

/* The next frame of all music. */
static void next_parts(AkousPart *parts, size_t part_count, double *out_left, double *out_right)
{
    /* Adding to these changes nothing, not even the sign of a zero. */
    double left = -0.0, right = -0.0, ceiling = 0.0;
    for (size_t i = 0; i < part_count; ++i) {
        AkousPart *part = &parts[i];
        if (part->gain.to == 0.0 && akous_line_over(&part->gain))
            continue;
        double l, r, gain = next_of_line(&part->gain);
        next_music(part->performance, &l, &r);
        left += l * gain;
        right += r * gain;
        ceiling = fmax(ceiling, part->performance->bus.ceiling);
    }
    *out_left = limited(left, ceiling);
    *out_right = limited(right, ceiling);
}

int akous_block(AkousPart *parts, size_t part_count, AkousLine *level, AkousEffects *effects,
                size_t frames, float *output)
{
    int clamped = 0;
    for (size_t f = 0; f < frames; ++f) {
        double music_left, music_right, effects_left = 0.0, effects_right = 0.0;
        double gain = next_of_line(level);
        next_parts(parts, part_count, &music_left, &music_right);
        if (effects)
            next_effects(effects, &effects_left, &effects_right);
        output[2 * f] = clamp_output(music_left * gain + effects_left, &clamped);
        output[2 * f + 1] = clamp_output(music_right * gain + effects_right, &clamped);
    }
    return clamped;
}

int akous_render(AkousPerformance *performance, AkousEffects *effects, size_t frames,
                 float *output)
{
    unsigned rate = performance->material->set.rate;
    AkousPart part = {performance, akous_line(rate, 1.0)};
    AkousLine level = akous_line(rate, 1.0);
    return akous_block(&part, 1, &level, effects, frames, output);
}

double akous_setting(const AkousPerformance *performance, size_t instrument, int setting)
{
    const Player *player = &performance->players[instrument];
    return setting == AKOUS_LEVEL ? player->level.value : player->cutoff.value;
}

void akous_effects_level(AkousEffects *effects, unsigned rate, double level)
{
    AkousLine line = akous_line(rate, line_value(&effects->level));
    akous_line_go(&line, level);
    effects->level = line;
}

int akous_effects_level_moves(const AkousEffects *effects)
{
    return akous_line_moves(&effects->level);
}

uint64_t akous_skipped(const AkousEffects *effects)
{
    return effects->skipped;
}
