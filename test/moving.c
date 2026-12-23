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
    AkousMaterial *material = akous_material_create(rate, 0, 1, 0, 0, changes);
    AkousEffects *effects = akous_effects_create(rate, 0, 1, 0, 0, 1.0);
    AkousPerformance *performance = NULL;
    int ready = material && effects;
    if (ready) {
        AkousInstruments *set = akous_material_instruments(material);
        ready = akous_instrument(set, 0, 0, 0, 0, 0, 0, 0.0, level, 0.0);
        akous_envelope(set, 0, 0, 0.0, 0.0, 1.0, 0.0);
        akous_filter(set, 0, cutoff, 0.0, 0.0, 0.0);
        for (size_t i = 0; i < changes; ++i)
            akous_change(material, i, frames[i], 0, settings[i], values[i]);
        akous_music_levels(material, 0.0, 1.0, 1.0);
        ready = ready && akous_prepare(material) && akous_effects_prepare(effects);
    }
    if (ready)
        performance = akous_performance_create(material, 1, 0, 1);
    uint64_t frame = 0;
    for (size_t i = 0; performance && i < count; ++i) {
        for (; frame <= wanted[i]; ++frame) {
            float output[2];
            akous_render(performance, effects, 1, output);
        }
        cutoffs[i] = akous_setting(performance, 0, AKOUS_CUTOFF);
        levels[i] = akous_setting(performance, 0, AKOUS_LEVEL);
    }
    ready = performance != NULL;
    akous_performance_destroy(performance);
    akous_effects_destroy(effects);
    akous_material_destroy(material);
    return ready;
}
