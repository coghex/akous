#include "akous_formant.h"

#include <math.h>

#define PI 3.14159265358979323846

/*
 * A state-variable filter with trapezoidal integrators. In exact arithmetic it is
 *
 *     band = s0 + g (input - k band - low)      s0 = 2 band - s0
 *     low  = s1 + g band                        s1 = 2 low - s1
 *
 * with g = tan(pi hz / rate) and k = 1 / q, and gives gain k band.
 *
 * Above a quarter of the rate g would grow without limit, and k would be lost beside
 * it. A filter there is one as far below half the rate as this is above zero, with every
 * other sample of its input and output negated. Negating the states after each
 * sample instead does the same, so g is never above one. The distance to half the
 * rate is exact.
 *
 * The states change by small steps, not through coefficients near one, so a very low
 * frequency keeps its accuracy.
 *
 * It cannot run away. Without input, s0^2 / a + s1^2 / coefficient changes at each
 * sample by -4 (damping - coefficient) band^2, where a = step / (1 - step damping). This
 * holds for the coefficients as they are after rounding, not only for exact ones: g is
 * at most one and k at least 0.01, so damping stays above coefficient, and step damping
 * is below one. What is left is the rounding of the states themselves, which adds less
 * than one part in 2^48 of their size at each sample.
 */
void akous_formant_prepare(Formant *formant, double hz, double q, double gain, unsigned rate)
{
    int mirrored = hz > rate / 4.0;
    double g = tan(PI * (mirrored ? rate / 2.0 - hz : hz) / rate);
    double k = 1.0 / q;
    formant->coefficient = g;
    formant->damping = g + k;
    formant->step = g / (1.0 + g * formant->damping);
    formant->level = gain * k;
    formant->turn = mirrored ? -1.0 : 1.0;
}

/* Decaying state would otherwise reach subnormal numbers, which are slow enough on some
 * processors to make held notes miss their deadline. */
static double settle(double value)
{
    return fabs(value) < 1e-100 ? 0.0 : value;
}

double akous_formant_next(const Formant *formant, Resonance *resonance, double input)
{
    double *s = resonance->state;
    double step = formant->step * (input - s[1] - formant->damping * s[0]);
    double band = s[0] + step;
    s[0] = settle(formant->turn * (band + step));
    s[1] = settle(formant->turn * (s[1] + 2.0 * formant->coefficient * band));
    return formant->level * band;
}
