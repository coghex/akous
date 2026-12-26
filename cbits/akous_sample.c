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
/* The last two entries stay zero, for reads at the very edge. */
#define KERNEL_SIZE (KERNEL_REACH * KERNEL_STEPS + 2)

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
    size_t edge = KERNEL_REACH * KERNEL_STEPS;
    double *kernel = calloc(KERNEL_SIZE, sizeof(double));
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

size_t akous_kernel_memory(void)
{
    return KERNEL_SIZE * sizeof(double);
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

/* The furthest that interpolation reaches, since it never reads faster than two
 * input frames at a time from a take that loops. */
#define LOOP_REACH (2 * KERNEL_REACH)

/* The length of a copy that repeats from a place on: far enough for a whole period
 * with all that interpolation reaches on both sides of it. */
static size_t looped_length(size_t repeats_from, size_t period)
{
    return repeats_from + period + 2 * LOOP_REACH;
}

/* The place in a copy that holds what an endless one has at a position. Whole
 * periods are taken away exactly, so the error is only that of the position. */
static double wrap(double position, size_t length, size_t period)
{
    if (!period || position < (double)(length - LOOP_REACH))
        return position;
    uint64_t whole = (uint64_t)position;
    uint64_t first = length - LOOP_REACH - period;
    return (double)(first + (whole - first) % period) + (position - (double)whole);
}

static double ratio(Transposition by)
{
    /* Added up first, so that those that make whole octaves together give exactly that. */
    return exp2((100.0 * by.semitones + by.cents) / 1200.0);
}

/* Beyond any age that could be reached. */
#define LONGEST (UINT64_C(1) << 53)

static void measure(Take *take, unsigned rate, unsigned recorded_rate, size_t length)
{
    uint64_t seconds = length / recorded_rate;
    uint64_t rest = (uint64_t)(length % recorded_rate) * rate;
    take->recorded_rate = recorded_rate;
    take->whole = seconds < LONGEST / rate ? seconds * rate + rest / recorded_rate : LONGEST;
    take->rest = rest % recorded_rate;
}

/* The first whole frame at or after the end, or the highest if there is no room for that.
 * Whole octaves are the only transpositions with a rational ratio, and their end is
 * exact. Any other is at most one frame out, for an end below 2^51 frames. */
static uint64_t end_of(const Take *take, Transposition by)
{
    int octaves;
    if (frexp(ratio(by), &octaves) == 0.5) {
        --octaves;
        unsigned down = octaves < 0 ? -octaves : 0, up = octaves > 0 ? octaves : 0;
        if (take->whole >= UINT64_MAX >> down)
            return UINT64_MAX;
        uint64_t rest = (take->rest << down) + take->recorded_rate - 1;
        uint64_t frames = (take->whole << down) + rest / take->recorded_rate;
        return (frames + (UINT64_C(1) << up) - 1) >> up;
    }
    double duration = (double)take->whole + (double)take->rest / take->recorded_rate;
    double end = ceil(duration / ratio(by));
    return end < 0x1p64 ? (uint64_t)end : UINT64_MAX;
}

/* Fade the end of a loop into what comes before its start, at equal power, and go
 * round once more for as long as the copy lasts. */
static void close_loop(float *copy, size_t length, const float *audio, Loop loop)
{
    size_t fade = loop.end - loop.crossfade;
    for (size_t n = 0; n < loop.crossfade; ++n) {
        double t = (double)n / (double)loop.crossfade * PI / 2.0;
        double out = audio[fade + n] * cos(t);
        double in = audio[loop.start - loop.crossfade + n] * sin(t);
        copy[fade + n] = (float)(out + in);
    }
    for (size_t k = loop.end; k < length; ++k)
        copy[k] = copy[k - (loop.end - loop.start)];
}

int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       Loop loop, Transposition highest)
{
    size_t period = loop.end - loop.start;
    take->speed = (double)recorded_rate / rate;
    measure(take, rate, recorded_rate, length);
    if (period)
        length = looped_length(loop.start, period);
    float *copy = malloc(length * sizeof(float));
    if (!copy)
        return 0;
    memcpy(copy, audio, (period ? loop.end : length) * sizeof(float));
    if (period)
        close_loop(copy, length, audio, loop);
    take->levels[0] = copy;
    take->lengths[0] = length;
    take->periods[0] = period;
    take->level_count = 1;
    for (double speed = take->speed * ratio(highest); speed >= 2.0 && length > 1
         && take->level_count < TAKE_LEVELS; speed /= 2.0) {
        const float *previous = take->levels[take->level_count - 1];
        size_t half = length / 2 + length % 2, half_period = 0;
        if (period) {
            /* The first sample made only from what repeats. */
            size_t from = (length - period - LOOP_REACH + 1) / 2;
            half_period = period % 2 ? period : period / 2;
            half = looped_length(from, half_period);
        }
        float *level = malloc(half * sizeof(float));
        if (!level)
            return 0;
        for (size_t i = 0; i < half; ++i)
            level[i] = (float)interpolate(kernel, previous, length,
                                          wrap(2.0 * i, length, period), 2.0);
        take->levels[take->level_count] = level;
        take->periods[take->level_count] = half_period;
        take->lengths[take->level_count++] = half;
        length = half;
        period = half_period;
    }
    return 1;
}

void akous_take_release(Take *take)
{
    for (size_t i = 0; i < take->level_count; ++i)
        free(take->levels[i]);
    take->level_count = 0;
}

size_t akous_take_memory(const Take *take)
{
    size_t samples = 0;
    for (size_t i = 0; i < take->level_count; ++i)
        samples += take->lengths[i];
    return samples * sizeof(float);
}

Playback akous_play(const Take *take, Transposition by)
{
    double increment = take->speed * ratio(by);
    size_t level = 0;
    while (increment >= 2.0 && level + 1 < take->level_count) {
        increment /= 2.0;
        ++level;
    }
    size_t period = take->periods[level];
    return (Playback){take->levels[level], take->lengths[level], period, increment,
                      period ? UINT64_MAX : end_of(take, by)};
}

double akous_playback_place(const Playback *playback, uint64_t age)
{
    return wrap((double)age * playback->increment, playback->length, playback->period);
}

double akous_playback_read(const Playback *playback, const double *kernel, uint64_t age)
{
    double position = akous_playback_place(playback, age);
    /* As recorded, sample for sample. */
    if (playback->increment == 1.0)
        return position < playback->length ? playback->audio[(size_t)position] : 0.0;
    return interpolate(kernel, playback->audio, playback->length, position,
                       playback->increment);
}
