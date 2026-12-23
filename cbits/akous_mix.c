#include "akous_mix.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

#define PI 3.14159265358979323846

/* Decaying state would otherwise reach subnormal numbers, which are slow
 * enough on some processors to make an idle mixer miss its deadline. */
static double settle(double value)
{
    return fabs(value) < 1e-30 ? 0.0 : value;
}

double akous_drive(double input, double amount)
{
    return input + amount * (tanh(input * (1.0 + 9.0 * amount)) - input);
}

static double smoothing(double frames)
{
    return frames > 0.0 ? -expm1(-1.0 / frames) : 1.0;
}

void akous_compressor_prepare(Compressor *compressor, unsigned rate, double threshold_db,
                              double ratio, double attack, double release)
{
    memset(compressor, 0, sizeof(*compressor));
    compressor->threshold = threshold_db;
    compressor->threshold_level = pow(10.0, threshold_db / 20.0);
    compressor->slope = 1.0 - 1.0 / ratio;
    compressor->attack = smoothing(attack);
    compressor->release = smoothing(release);
    /* The bin being filled is partial, so the others span the whole window. */
    compressor->bin_length = (size_t)ceil(rate * 0.025 / (PEAK_BINS - 1));
}

static double held_peak(Compressor *compressor, double level)
{
    if (compressor->bin_fill == compressor->bin_length) {
        compressor->bin_fill = 0;
        compressor->bin = (compressor->bin + 1) % PEAK_BINS;
        compressor->bins[compressor->bin] = 0.0;
        compressor->peak = 0.0;
        for (size_t i = 0; i < PEAK_BINS; ++i)
            compressor->peak = fmax(compressor->peak, compressor->bins[i]);
    }
    ++compressor->bin_fill;
    double *bin = &compressor->bins[compressor->bin];
    *bin = fmax(*bin, level);
    compressor->peak = fmax(compressor->peak, level);
    return compressor->peak;
}

void akous_compress(Compressor *compressor, double *left, double *right)
{
    double peak = held_peak(compressor, fmax(fabs(*left), fabs(*right)));
    double target = 0.0;
    if (peak > compressor->threshold_level)
        target = (20.0 * log10(peak) - compressor->threshold) * compressor->slope;
    double rate = target > compressor->reduction ? compressor->attack : compressor->release;
    compressor->reduction = settle(compressor->reduction
                                   + rate * (target - compressor->reduction));
    if (compressor->reduction == 0.0)
        return;
    double gain = pow(10.0, compressor->reduction / -20.0);
    *left *= gain;
    *right *= gain;
}

void akous_softener_prepare(Softener *softener, unsigned rate, double cutoff)
{
    memset(softener, 0, sizeof(*softener));
    double g = tan(PI * cutoff / rate);
    softener->a1 = 1.0 / (1.0 + g * (g + sqrt(2.0)));
    softener->a2 = g * softener->a1;
    softener->a3 = g * softener->a2;
}

/* Trapezoidal state-variable filter, stable for any cutoff below Nyquist. */
static double soften_channel(const Softener *softener, double *state, double input)
{
    double v3 = input - state[1];
    double band = softener->a1 * state[0] + softener->a2 * v3;
    double low = state[1] + softener->a2 * state[0] + softener->a3 * v3;
    state[0] = settle(2.0 * band - state[0]);
    state[1] = settle(2.0 * low - state[1]);
    return low;
}

void akous_soften(Softener *softener, double *left, double *right)
{
    *left = soften_channel(softener, softener->left, *left);
    *right = soften_channel(softener, softener->right, *right);
}

static size_t next_prime(size_t n)
{
    for (;; ++n) {
        int prime = n >= 2;
        for (size_t d = 2; prime && d <= n / d; ++d)
            prime = n % d != 0;
        if (prime)
            return n;
    }
}

void akous_reverb_prepare(Reverb *reverb, unsigned rate, double amount, double decay_seconds)
{
    /* Roughly geometric. Prime lengths in frames keep echoes from coinciding. */
    static const double milliseconds[REVERB_LINES] = {
        23.1, 25.3, 27.4, 29.8, 32.3, 34.9, 37.9, 41.1,
        44.5, 48.2, 52.3, 56.7, 61.4, 66.6, 72.1, 78.2
    };
    /* A short decay needs a small room, or it would end after a few echoes. */
    double scale = fmin(1.0, decay_seconds / 0.8);
    /* Shares of energy lost and kept in a trip, each computed directly: either
     * can be too small to find by subtracting the other from one. */
    double lost = 0.0, kept = 0.0;
    size_t length = 1;
    memset(reverb, 0, sizeof(*reverb));
    reverb->amount = amount;
    for (size_t i = 0; i < REVERB_LINES; ++i) {
        size_t wanted = (size_t)(milliseconds[i] * scale * rate / 1000.0);
        length = next_prime(wanted > length ? wanted : length + 1);
        reverb->lengths[i] = length;
        /* Each trip through a line loses its share of 60 dB. */
        double decibels = 60.0 * length / (decay_seconds * rate);
        reverb->gains[i] = pow(10.0, decibels / -20.0);
        lost -= expm1(-decibels * log(10.0) / 10.0) / REVERB_LINES;
        kept += reverb->gains[i] * reverb->gains[i] / REVERB_LINES;
    }
    /* Each channel feeds half the lines. Balancing the energy fed in against
     * the energy lost makes the reverb of a broad sound about as loud as it. */
    reverb->input_gain = sqrt(lost / kept / (REVERB_LINES / 2));
}

int akous_reverb_open(Reverb *reverb)
{
    size_t total = 0;
    for (size_t i = 0; i < REVERB_LINES; ++i)
        total += reverb->lengths[i];
    reverb->memory = calloc(total, sizeof(double));
    if (!reverb->memory)
        return 0;
    double *line = reverb->memory;
    for (size_t i = 0; i < REVERB_LINES; ++i) {
        reverb->lines[i] = line;
        line += reverb->lengths[i];
    }
    return 1;
}

void akous_reverb_release(Reverb *reverb)
{
    free(reverb->memory);
    reverb->memory = NULL;
}

void akous_reverberate(Reverb *reverb, double *left, double *right)
{
    static const double input_signs[REVERB_LINES] =
        {1, 1, -1, 1, 1, -1, -1, -1, 1, -1, 1, 1, -1, 1, 1, -1};
    static const double output_signs[REVERB_LINES] =
        {1, -1, 1, 1, -1, 1, 1, -1, -1, 1, 1, 1, 1, 1, -1, -1};
    double x[REVERB_LINES];
    double wet[2] = {0.0, 0.0};
    for (size_t i = 0; i < REVERB_LINES; ++i) {
        x[i] = reverb->lines[i][reverb->positions[i]] * reverb->gains[i];
        wet[i % 2] += output_signs[i] * x[i];
    }
    /* An orthogonal mix, so only the line gains lose energy. */
    for (size_t half = 1; half < REVERB_LINES; half *= 2) {
        for (size_t i = 0; i < REVERB_LINES; ++i) {
            if (i & half)
                continue;
            double a = x[i], b = x[i + half];
            x[i] = a + b;
            x[i + half] = a - b;
        }
    }
    const double input[2] = {*left * reverb->input_gain, *right * reverb->input_gain};
    for (size_t i = 0; i < REVERB_LINES; ++i) {
        /* Returning to a different line spreads the resonances apart. */
        double feedback = x[(i * 5 + 3) % REVERB_LINES] * 0.25;
        reverb->lines[i][reverb->positions[i]] =
            settle(feedback + input_signs[i] * input[i % 2]);
        if (++reverb->positions[i] == reverb->lengths[i])
            reverb->positions[i] = 0;
    }
    *left += reverb->amount * (wet[0] - *left);
    *right += reverb->amount * (wet[1] - *right);
}
