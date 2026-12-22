#ifndef AKOUS_SAMPLE_H
#define AKOUS_SAMPLE_H

#include <stddef.h>
#include <stdint.h>

/* Reads recorded audio at any speed. Each frame read depends only on its age,
 * so the result cannot depend on block size. */

/* The interpolation filter shared by every take. Null if allocation fails. */
double *akous_kernel_create(void);

/* One recorded performance, with copies at half the rate, a quarter and so on.
 * Playing it faster reads a slower copy, so the work for a frame is bounded. */
#define TAKE_LEVELS 48
typedef struct {
    float *levels[TAKE_LEVELS];
    /* The highest value in each copy. */
    float peaks[TAKE_LEVELS];
    size_t lengths[TAKE_LEVELS], level_count;
    double speed;
    /* The exact duration is whole + rest / recorded_rate output frames. */
    uint64_t whole, rest;
    unsigned recorded_rate;
} Take;

/* Copies the audio. It will be transposed up by at most highest semitones.
 * Returns zero if allocation fails, and the take must be released even then. */
int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       int highest);
void akous_take_release(Take *take);

/* A take being played. It has run out at the age, in frames, given by end. */
typedef struct {
    const float *audio;
    size_t length;
    float peak;
    double increment;
    uint64_t end;
} Playback;

/* Transposed by a number of semitones, up to 127 either way. */
Playback akous_play(const Take *take, int semitones);
double akous_playback_read(const Playback *playback, const double *kernel, uint64_t age);

#endif
