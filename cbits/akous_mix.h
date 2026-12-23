#ifndef AKOUS_MIX_H
#define AKOUS_MIX_H

#include <stddef.h>

/* The processors shared by instruments, groups and the music bus. Each works
 * on one stereo frame at a time, so its result cannot depend on block size.
 *
 * A processor is at rest once it is prepared. A copy of it from then can be used in its
 * place, and any number of copies at once. */

double akous_drive(double input, double amount);

/* Feed-forward and stereo-linked. The level is the highest peak of the last
 * 25 ms, long enough to hold steady through a half cycle of any audible tone.
 * The gain reduction then follows it with the attack and release times. */
#define PEAK_BINS 16
typedef struct {
    double threshold, threshold_level, slope, attack, release;
    size_t bin_length, bin_fill, bin;
    double bins[PEAK_BINS], peak;
    double reduction;
} Compressor;

/* Attack and release are time constants in frames. */
void akous_compressor_prepare(Compressor *compressor, unsigned rate, double threshold_db,
                              double ratio, double attack, double release);
void akous_compress(Compressor *compressor, double *left, double *right);

/* Second-order Butterworth low-pass. */
typedef struct {
    double a1, a2, a3;
    double left[2], right[2];
} Softener;

void akous_softener_prepare(Softener *softener, unsigned rate, double cutoff);
void akous_soften(Softener *softener, double *left, double *right);

/* Feedback delay network. An amount of zero is dry and one is only reverb. */
#define REVERB_LINES 16
typedef struct {
    /* Null until the reverb is opened. */
    double *memory;
    double *lines[REVERB_LINES];
    size_t lengths[REVERB_LINES], positions[REVERB_LINES];
    double gains[REVERB_LINES];
    double input_gain, amount;
} Reverb;

void akous_reverb_prepare(Reverb *reverb, unsigned rate, double amount, double decay_seconds);
/* Allocates the delay lines, which a copy needs for itself before it is used. Returns
 * zero if that fails. */
int akous_reverb_open(Reverb *reverb);
void akous_reverb_release(Reverb *reverb);
void akous_reverberate(Reverb *reverb, double *left, double *right);

#endif
