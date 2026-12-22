#include "akous_sample.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#define PI 3.14159265358979323846

/* A sinc of 16 zero crossings each side under a Kaiser window. It is flat to
 * 0.77 of the Nyquist frequency and 60 dB down at it, so neither images nor
 * aliases are heard. Linear interpolation between steps adds less than that. */
#define KERNEL_REACH 16
#define KERNEL_STEPS 512
#define KERNEL_CUTOFF 0.886
#define KERNEL_BETA 5.65

/* The modified Bessel function of the first kind, of order zero. */
static double bessel(double x)
{
    double sum = 1.0, term = 1.0;
    for (int i = 1; term > sum * 1e-17; ++i) {
        term *= (x / (2.0 * i)) * (x / (2.0 * i));
        sum += term;
    }
    return sum;
}

double *akous_kernel_create(void)
{
    /* The last two entries stay zero, for reads at the very edge. */
    size_t edge = KERNEL_REACH * KERNEL_STEPS;
    double *kernel = calloc(edge + 2, sizeof(double));
    if (!kernel)
        return NULL;
    kernel[0] = KERNEL_CUTOFF;
    for (size_t i = 1; i < edge; ++i) {
        double t = (double)i / KERNEL_STEPS;
        double x = t / KERNEL_REACH;
        kernel[i] = sin(PI * KERNEL_CUTOFF * t) / (PI * t)
            * bessel(KERNEL_BETA * sqrt(1.0 - x * x)) / bessel(KERNEL_BETA);
    }
    return kernel;
}

/* The audio around a position. Reading faster than one input frame at a time
 * stretches the filter by the same factor, to remove what would alias. */
static double interpolate(const double *kernel, const float *audio, size_t length,
                          double position, double increment)
{
    double stretch = fmax(1.0, increment);
    double reach = KERNEL_REACH * stretch;
    double first = fmax(0.0, ceil(position - reach));
    double last = fmin((double)(length - 1), floor(position + reach));
    double sum = 0.0;
    for (double k = first; k <= last; k += 1.0) {
        double step = fabs(position - k) / stretch * KERNEL_STEPS;
        size_t index = (size_t)step;
        double fraction = step - index;
        sum += audio[(size_t)k]
            * (kernel[index] + fraction * (kernel[index + 1] - kernel[index]));
    }
    return sum / stretch;
}

static double transposition(int semitones)
{
    return exp2(semitones / 12.0);
}

/* Beyond any age that could be reached, but small enough to play ten octaves
 * down without overflow. */
#define LONGEST (UINT64_C(1) << 53)

static void measure(Take *take, unsigned rate, unsigned recorded_rate, size_t length)
{
    uint64_t seconds = length / recorded_rate;
    uint64_t rest = (uint64_t)(length % recorded_rate) * rate;
    take->recorded_rate = recorded_rate;
    take->whole = seconds < LONGEST / rate ? seconds * rate + rest / recorded_rate : LONGEST;
    take->rest = rest % recorded_rate;
}

/* The first whole frame at or after the end. Whole octaves are the only
 * transpositions with a rational ratio, and their end is exact. Any other is at
 * most one frame out, for an end below 2^51 frames. */
static uint64_t end_of(const Take *take, int semitones)
{
    if (semitones % 12 == 0) {
        int octaves = semitones / 12;
        unsigned down = octaves < 0 ? -octaves : 0, up = octaves > 0 ? octaves : 0;
        uint64_t rest = (take->rest << down) + take->recorded_rate - 1;
        uint64_t frames = (take->whole << down) + rest / take->recorded_rate;
        return (frames + (UINT64_C(1) << up) - 1) >> up;
    }
    double duration = (double)take->whole + (double)take->rest / take->recorded_rate;
    return (uint64_t)ceil(duration / transposition(semitones));
}

static void add_level(Take *take, float *audio, size_t length)
{
    float peak = 0.0f;
    for (size_t i = 0; i < length; ++i)
        peak = fmaxf(peak, fabsf(audio[i]));
    take->levels[take->level_count] = audio;
    take->lengths[take->level_count] = length;
    take->peaks[take->level_count++] = peak;
}

int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       int highest)
{
    take->speed = (double)recorded_rate / rate;
    measure(take, rate, recorded_rate, length);
    float *copy = malloc(length * sizeof(float));
    if (!copy)
        return 0;
    memcpy(copy, audio, length * sizeof(float));
    add_level(take, copy, length);
    for (double speed = take->speed * transposition(highest); speed >= 2.0 && length > 1
         && take->level_count < TAKE_LEVELS; speed /= 2.0) {
        const float *previous = take->levels[take->level_count - 1];
        size_t half = length / 2 + length % 2;
        float *level = malloc(half * sizeof(float));
        if (!level)
            return 0;
        for (size_t i = 0; i < half; ++i)
            level[i] = (float)interpolate(kernel, previous, length, 2.0 * i, 2.0);
        add_level(take, level, half);
        length = half;
    }
    return 1;
}

void akous_take_release(Take *take)
{
    for (size_t i = 0; i < take->level_count; ++i)
        free(take->levels[i]);
    take->level_count = 0;
}

Playback akous_play(const Take *take, int semitones)
{
    double increment = take->speed * transposition(semitones);
    size_t level = 0;
    while (increment >= 2.0 && level + 1 < take->level_count) {
        increment /= 2.0;
        ++level;
    }
    return (Playback){take->levels[level], take->lengths[level], take->peaks[level],
                      increment, end_of(take, semitones)};
}

double akous_playback_read(const Playback *playback, const double *kernel, uint64_t age)
{
    double position = (double)age * playback->increment;
    /* As recorded, sample for sample. */
    if (playback->increment == 1.0)
        return position < playback->length ? playback->audio[(size_t)position] : 0.0;
    return interpolate(kernel, playback->audio, playback->length, position,
                       playback->increment);
}
