#include "akous_formant.h"

#include <stddef.h>

/* Gives a formant of the core one sample after another, starting at rest, and nothing
 * comes before or after it. */
void test_ring(unsigned rate, double hz, double q, double gain,
               size_t count, const double *input, double *output);

void test_ring(unsigned rate, double hz, double q, double gain,
               size_t count, const double *input, double *output)
{
    Formant formant;
    Resonance resonance = {{0.0, 0.0}};
    akous_formant_prepare(&formant, hz, q, gain, rate);
    for (size_t i = 0; i < count; ++i)
        output[i] = akous_formant_next(&formant, &resonance, input[i]);
}
