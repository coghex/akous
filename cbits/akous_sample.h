#ifndef AKOUS_SAMPLE_H
#define AKOUS_SAMPLE_H

#include <stddef.h>

/* Reads recorded audio at any speed. Each frame read depends only on its age,
 * so the result cannot depend on block size. */

/* The interpolation filter shared by every take. Null if allocation fails. */
double *akous_kernel_create(void);

/* One recorded performance, with copies at half the rate, a quarter and so on.
 * Playing it faster reads a slower copy, so the work for a frame is bounded. */
#define TAKE_LEVELS 48
typedef struct {
    float *levels[TAKE_LEVELS];
    size_t lengths[TAKE_LEVELS], level_count;
    /* The highest level in each twentieth of a second. */
    float *peaks;
    size_t peak_count, peak_length;
    /* The duration in frames, and the whole frames that it takes up. */
    double speed, duration, frames;
} Take;

/* Copies the audio. It will be played at up to the fastest transposition, a
 * factor of its recorded pitch. Returns zero if allocation fails, and the take
 * must be released even then. */
int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       double fastest);
void akous_take_release(Take *take);

/* A take being played. It has run out at the age, in frames, given by end. */
typedef struct {
    const float *audio, *peaks;
    size_t length, peak_count;
    double increment, peak_increment, end;
} Playback;

Playback akous_play(const Take *take, double transposition);
double akous_playback_read(const Playback *playback, const double *kernel, double age);
/* The highest level recorded around an age before the end. */
double akous_playback_peak(const Playback *playback, double age);

#endif
