#include "akous_core.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#define PI 3.14159265358979323846
#define TABLE_SIZE 4096
#define TABLE_LEVELS 11
#define KEY_COUNT 128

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

typedef struct {
    size_t oscillator_count, noise_count;
    Oscillator *oscillators;
    Noise *noises;
    Envelope amplitude, filter_envelope;
    double drive, level, left, right, source_gain;
    double cutoff, resonance, envelope_octaves, velocity_octaves, filter_gain;
    double sum_left, sum_right;
} Instrument;

typedef struct {
    uint64_t frame, note_id;
    size_t instrument;
    int note_on;
    unsigned key, velocity;
} Event;

typedef struct {
    uint64_t note_id, start, release_start, random;
    int releasing;
    unsigned key;
    size_t instrument;
    double velocity, release_level, filter_release_level;
    double *phases;
    PinkState *pink;
    double ladder_left[4], ladder_right[4];
} Voice;

struct AkousCore {
    unsigned rate;
    uint64_t seed, frame;
    size_t voice_count, instrument_count, event_count, next_event;
    Instrument *instruments;
    Event *events;
    Voice *voices;
    double *saw_tables, *square_tables;
    size_t max_oscillators, max_noises;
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

AkousCore *akous_create(unsigned rate, size_t voice_count, uint64_t seed,
                        size_t instrument_count, size_t event_count)
{
    AkousCore *core = calloc(1, sizeof(*core));
    if (!core)
        return NULL;
    core->rate = rate;
    core->seed = seed;
    core->voice_count = voice_count;
    core->instrument_count = instrument_count;
    core->event_count = event_count;
    core->voices = calloc(voice_count, sizeof(Voice));
    core->instruments = calloc(instrument_count, sizeof(Instrument));
    core->events = calloc(event_count, sizeof(Event));
    if (!core->voices || (instrument_count && !core->instruments)
        || (event_count && !core->events)) {
        akous_destroy(core);
        return NULL;
    }
    return core;
}

void akous_destroy(AkousCore *core)
{
    if (!core)
        return;
    if (core->instruments) {
        for (size_t i = 0; i < core->instrument_count; ++i) {
            free(core->instruments[i].oscillators);
            free(core->instruments[i].noises);
        }
    }
    if (core->voices) {
        for (size_t i = 0; i < core->voice_count; ++i) {
            free(core->voices[i].phases);
            free(core->voices[i].pink);
        }
    }
    free(core->voices);
    free(core->instruments);
    free(core->events);
    free(core->saw_tables);
    free(core->square_tables);
    free(core);
}

int akous_instrument(AkousCore *core, size_t index, size_t oscillators,
                     size_t noises, double drive, double level, double pan)
{
    Instrument *instrument = &core->instruments[index];
    instrument->oscillator_count = oscillators;
    instrument->noise_count = noises;
    instrument->oscillators = calloc(oscillators, sizeof(Oscillator));
    instrument->noises = calloc(noises, sizeof(Noise));
    instrument->drive = drive;
    instrument->level = level;
    balance(level, pan, &instrument->left, &instrument->right);
    if (oscillators > core->max_oscillators)
        core->max_oscillators = oscillators;
    if (noises > core->max_noises)
        core->max_noises = noises;
    return (!oscillators || instrument->oscillators) && (!noises || instrument->noises);
}

int akous_oscillator(AkousCore *core, size_t instrument, size_t index,
                     int waveform, double footage, double detune,
                     double level, double pan)
{
    Instrument *patch = &core->instruments[instrument];
    Oscillator *oscillator = &patch->oscillators[index];
    patch->source_gain += level;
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
    patch->source_gain += level;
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

void akous_filter(AkousCore *core, size_t instrument, double cutoff,
                  double resonance, double envelope_octaves, double velocity_octaves)
{
    Instrument *patch = &core->instruments[instrument];
    patch->cutoff = cutoff;
    /* The linear ladder self-oscillates at feedback 4. Leave damping even
     * at the highest valid resonance so a held note reaches steady state. */
    patch->resonance = resonance * 3.8;
    patch->envelope_octaves = envelope_octaves;
    patch->velocity_octaves = velocity_octaves;
    patch->filter_gain = filter_gain(cutoff, core->rate);
}

void akous_event(AkousCore *core, size_t index, uint64_t frame, size_t instrument,
                 uint64_t note_id, int note_on, unsigned key, unsigned velocity)
{
    core->events[index] = (Event){frame, note_id, instrument, note_on, key, velocity};
}

int akous_prepare(AkousCore *core)
{
    for (size_t i = 0; i < core->voice_count; ++i) {
        Voice *voice = &core->voices[i];
        voice->phases = calloc(core->max_oscillators, sizeof(double));
        voice->pink = calloc(core->max_noises, sizeof(PinkState));
        if ((core->max_oscillators && !voice->phases)
            || (core->max_noises && !voice->pink))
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

static double amplitude(const AkousCore *core, const Voice *voice)
{
    return envelope_level(core->instruments[voice->instrument].amplitude,
                          voice, core->frame, voice->release_level) * voice->velocity;
}

static Voice *choose_voice(AkousCore *core)
{
    Voice *oldest = &core->voices[0];
    Voice *quietest = NULL;
    double quiet_level = 0.0;
    for (size_t i = 0; i < core->voice_count; ++i) {
        Voice *voice = &core->voices[i];
        if (!voice->note_id)
            return voice;
        if (voice->note_id < oldest->note_id)
            oldest = voice;
        if (voice->releasing) {
            /* Estimate loudness from the current envelope, velocity and
             * prepared source and patch gains, without phase dependence. */
            const Instrument *patch = &core->instruments[voice->instrument];
            double level = amplitude(core, voice) * patch->level * patch->source_gain;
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

static void start_note(AkousCore *core, const Event *event)
{
    Voice *voice = choose_voice(core);
    voice->note_id = event->note_id;
    voice->start = core->frame;
    voice->releasing = 0;
    voice->instrument = event->instrument;
    voice->key = event->key;
    voice->velocity = event->velocity / 127.0;
    voice->random = mix64(core->seed ^ (event->note_id * UINT64_C(0xd1b54a32d192ed03)));
    Instrument *patch = &core->instruments[voice->instrument];
    if (patch->oscillator_count)
        memset(voice->phases, 0, patch->oscillator_count * sizeof(double));
    if (patch->noise_count)
        memset(voice->pink, 0, patch->noise_count * sizeof(PinkState));
    memset(voice->ladder_left, 0, sizeof(voice->ladder_left));
    memset(voice->ladder_right, 0, sizeof(voice->ladder_right));
}

static void end_note(AkousCore *core, uint64_t note_id)
{
    if (note_id == 0)
        return;
    for (size_t i = 0; i < core->voice_count; ++i) {
        Voice *voice = &core->voices[i];
        if (voice->note_id != note_id || voice->releasing)
            continue;
        Instrument *patch = &core->instruments[voice->instrument];
        double age = (double)(core->frame - voice->start);
        voice->release_level = held_level(patch->amplitude, age);
        voice->filter_release_level = held_level(patch->filter_envelope, age);
        voice->release_start = core->frame;
        voice->releasing = 1;
        if (patch->amplitude.release == 0.0)
            voice->note_id = 0;
        return;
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

static void mix_voice(AkousCore *core, Voice *voice)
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
    if (patch->cutoff > 0.0) {
        double g = patch->filter_gain;
        if (patch->envelope_octaves != 0.0 || patch->velocity_octaves != 0.0) {
            double env = envelope_level(patch->filter_envelope, voice, core->frame,
                                        voice->filter_release_level);
            double octaves = patch->envelope_octaves * env
                           + patch->velocity_octaves * voice->velocity;
            double cutoff = patch->cutoff * exp2(octaves);
            cutoff = fmax(20.0, fmin(cutoff, fmin(20000.0, core->rate * 0.49)));
            g = filter_gain(cutoff, core->rate);
        }
        left = ladder(left, voice->ladder_left, g, patch->resonance);
        right = ladder(right, voice->ladder_right, g, patch->resonance);
    }
    double level = amplitude(core, voice);
    patch->sum_left += left * level;
    patch->sum_right += right * level;
}

static double drive(double input, double amount)
{
    return input + amount * (tanh(input * (1.0 + 9.0 * amount)) - input);
}

void akous_render(AkousCore *core, size_t frames, float *output)
{
    for (size_t f = 0; f < frames; ++f, ++core->frame) {
        for (size_t i = 0; i < core->voice_count; ++i) {
            Voice *voice = &core->voices[i];
            if (voice->note_id && voice->releasing
                && (double)(core->frame - voice->release_start)
                   >= core->instruments[voice->instrument].amplitude.release)
                voice->note_id = 0;
        }
        while (core->next_event < core->event_count
               && core->events[core->next_event].frame == core->frame) {
            const Event *event = &core->events[core->next_event++];
            if (event->note_on)
                start_note(core, event);
            else
                end_note(core, event->note_id);
        }
        for (size_t i = 0; i < core->voice_count; ++i) {
            if (core->voices[i].note_id)
                mix_voice(core, &core->voices[i]);
        }
        double left = 0.0, right = 0.0;
        for (size_t i = 0; i < core->instrument_count; ++i) {
            Instrument *patch = &core->instruments[i];
            if (patch->drive > 0.0) {
                patch->sum_left = drive(patch->sum_left, patch->drive);
                patch->sum_right = drive(patch->sum_right, patch->drive);
            }
            left += patch->sum_left * patch->left;
            right += patch->sum_right * patch->right;
            patch->sum_left = 0.0;
            patch->sum_right = 0.0;
        }
        output[2 * f] = (float)left;
        output[2 * f + 1] = (float)right;
    }
}
