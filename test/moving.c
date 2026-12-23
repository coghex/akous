#include "akous_core.h"

/* Renders an instrument with a filter and no notes, a frame at a time, while changes move
 * its settings, and gives both settings at each of some frames, which are in order.
 * Returns zero if allocation fails. */
int test_settings(unsigned rate, double cutoff, double level,
                  size_t changes, const uint64_t *frames, const int *settings, const double *values,
                  size_t count, const uint64_t *wanted, double *cutoffs, double *levels);

int test_settings(unsigned rate, double cutoff, double level,
                  size_t changes, const uint64_t *frames, const int *settings, const double *values,
                  size_t count, const uint64_t *wanted, double *cutoffs, double *levels)
{
    AkousCore *core = akous_create(rate, 0, 1, 1, 1, 0, 0, 0, 0, changes);
    if (!core)
        return 0;
    int ready = akous_instrument(core, 0, 0, 0, 0, 0, 0, 0.0, level, 0.0);
    akous_envelope(core, 0, 0, 0.0, 0.0, 1.0, 0.0);
    akous_filter(core, 0, cutoff, 0.0, 0.0, 0.0);
    for (size_t i = 0; i < changes; ++i)
        akous_change(core, i, frames[i], 0, settings[i], values[i]);
    akous_levels(core, 0.0, 1.0, 1.0, 1.0);
    ready = ready && akous_prepare(core);
    uint64_t frame = 0;
    for (size_t i = 0; ready && i < count; ++i) {
        for (; frame <= wanted[i]; ++frame) {
            float output[2];
            akous_render(core, 1, output);
        }
        cutoffs[i] = akous_setting(core, 0, AKOUS_CUTOFF);
        levels[i] = akous_setting(core, 0, AKOUS_LEVEL);
    }
    akous_destroy(core);
    return ready;
}
