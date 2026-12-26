#ifndef AKOUS_SAMPLE_H
#define AKOUS_SAMPLE_H

#include <stddef.h>
#include <stdint.h>

/* Reads recorded audio at any speed. Each frame read depends only on its age,
 * so the result cannot depend on block size. */

/* The interpolation filter shared by every take. Null if allocation fails. */
double *akous_kernel_create(void);
size_t akous_kernel_memory(void);

/* Where a take loops, in its own samples: start < end, and the crossfade before the
 * end is no longer than start or the loop. An end of zero is no loop. */
typedef struct {
    size_t start, end, crossfade;
} Loop;

/* One recorded performance, with copies at half the rate, a quarter and so on.
 * Playing it faster reads a slower copy, so the work for a frame is bounded.
 *
 * A looped take stands for an endless recording. Each copy of that repeats after a
 * whole number of its own samples, its period, and holds one period and a little
 * more. A period is zero without a loop. An odd one cannot be halved, so then the next
 * copy holds as long a period. */
#define TAKE_LEVELS 48
typedef struct {
    float *levels[TAKE_LEVELS];
    size_t lengths[TAKE_LEVELS], periods[TAKE_LEVELS], level_count;
    double speed;
    /* The exact duration is whole + rest / recorded_rate output frames. */
    uint64_t whole, rest;
    unsigned recorded_rate;
} Take;

/* How far a take is transposed: a number of semitones, up to 127 either way, and then
 * cents, up to 1200 either way. */
typedef struct {
    int semitones;
    double cents;
} Transposition;

/* Copies the audio. It will be transposed up by at most the highest.
 * Returns zero if allocation fails, and the take must be released even then. */
int akous_take_prepare(Take *take, const double *kernel, unsigned rate,
                       unsigned recorded_rate, const float *audio, size_t length,
                       Loop loop, Transposition highest);
void akous_take_release(Take *take);
/* How many bytes its copies of the audio take. */
size_t akous_take_memory(const Take *take);

/* A take being played. It has run out at the age, in frames, given by end, which
 * no age reaches if it loops. */
typedef struct {
    const float *audio;
    size_t length, period;
    double increment;
    uint64_t end;
} Playback;

Playback akous_play(const Take *take, Transposition by);
/* The place in the audio that is read at an age. */
double akous_playback_place(const Playback *playback, uint64_t age);
double akous_playback_read(const Playback *playback, const double *kernel, uint64_t age);

#endif
