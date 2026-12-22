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

int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       double fastest)
{
    take->speed = (double)recorded_rate / rate;
    take->duration = (double)length * rate / recorded_rate;
    take->levels[0] = malloc(length * sizeof(float));
    if (!take->levels[0])
        return 0;
    memcpy(take->levels[0], audio, length * sizeof(float));
    take->lengths[0] = length;
    take->level_count = 1;
    for (double speed = take->speed * fastest; speed >= 2.0 && length > 1
         && take->level_count < TAKE_LEVELS; speed /= 2.0) {
        const float *previous = take->levels[take->level_count - 1];
        size_t half = length / 2 + length % 2;
        float *level = malloc(half * sizeof(float));
        if (!level)
            return 0;
        for (size_t i = 0; i < half; ++i)
            level[i] = (float)interpolate(kernel, previous, length, 2.0 * i, 2.0);
        take->levels[take->level_count] = level;
        take->lengths[take->level_count++] = half;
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

Playback akous_play(const Take *take, double transposition)
{
    double increment = take->speed * transposition;
    size_t level = 0;
    while (increment >= 2.0 && level + 1 < take->level_count) {
        increment /= 2.0;
        ++level;
    }
    return (Playback){take->levels[level], take->lengths[level], increment,
                      take->duration / transposition};
}

double akous_playback_read(const Playback *playback, const double *kernel, double age)
{
    double position = age * playback->increment;
    /* As recorded, sample for sample. */
    if (playback->increment == 1.0)
        return position < playback->length ? playback->audio[(size_t)position] : 0.0;
    return interpolate(kernel, playback->audio, playback->length, position,
                       playback->increment);
}
