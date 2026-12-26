#include "akous_sample.h"

#include <math.h>
#include <stdlib.h>

/* Reads a take of the core directly at any ages, without rendering what comes
 * before them. The cents are the most by which it is prepared to be moved. Gives the place and the value read at each, the speed of the copy that
 * was read, and the samples held by all copies. Returns zero if allocation fails. */
int test_read(unsigned rate, unsigned recorded_rate, const float *audio, size_t length,
              size_t loop_start, size_t loop_end, size_t loop_crossfade,
              int highest, int semitones, double cents, size_t count, const uint64_t *ages,
              double *places, double *values, double *increment, uint64_t *held);

int test_read(unsigned rate, unsigned recorded_rate, const float *audio, size_t length,
              size_t loop_start, size_t loop_end, size_t loop_crossfade,
              int highest, int semitones, double cents, size_t count, const uint64_t *ages,
              double *places, double *values, double *increment, uint64_t *held)
{
    double *kernel = akous_kernel_create();
    Take take = {.level_count = 0};
    int ready = kernel && akous_take_prepare(&take, kernel, rate, recorded_rate, audio, length,
                                             (Loop){loop_start, loop_end, loop_crossfade},
                                             (Transposition){highest, fabs(cents)});
    if (ready) {
        Playback playback = akous_play(&take, (Transposition){semitones, cents});
        for (size_t i = 0; i < count; ++i) {
            places[i] = akous_playback_place(&playback, ages[i]);
            values[i] = akous_playback_read(&playback, kernel, ages[i]);
        }
        *increment = playback.increment;
        *held = 0;
        for (size_t i = 0; i < take.level_count; ++i)
            *held += take.lengths[i];
    }
    akous_take_release(&take);
    free(kernel);
    return ready;
}
