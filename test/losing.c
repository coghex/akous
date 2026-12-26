/* A trigger that loses every place in the queue to others, while the audio thread carries them
 * out as fast as they come. No threads can be made to do that, so this has an engine of its
 * own, compiled so that something can happen before each exchange. */
#include <stdatomic.h>
#include <stddef.h>
#include <stdint.h>

static void before_exchange(void);
/* It can be a macro already. What it stands for is a function of the compiler, with the same
 * arguments. */
static inline int exchange(_Atomic uint64_t *place, uint64_t *expected, uint64_t desired)
{
    return atomic_compare_exchange_strong(place, expected, desired);
}
#undef atomic_compare_exchange_strong_explicit
#define atomic_compare_exchange_strong_explicit(place, expected, desired, success, failure) \
    (before_exchange(), exchange(place, expected, desired))

#define akous_engine_size losing_size
#define akous_engine_limit losing_limit
#define akous_engine_prepare losing_prepare
#define akous_engine_send losing_send
#define akous_engine_trigger losing_trigger
#define akous_engine_effects losing_effects
#define akous_engine_collect losing_collect
#define akous_engine_carried losing_carried
#define akous_engine_report losing_report
#define akous_engine_render losing_render
#define akous_engine_render_at losing_render_at
#define akous_engine_idle_until losing_idle_until
#include "akous_engine.c"

#include "orchestra.h"

#include <stdio.h>
#include <stdlib.h>

#define VOICES 5
#define MOST 4000

typedef struct {
    AkousEngine *engine;
    AkousEffects *voices;
    AkousEffect *effect;
    AkousCue *cue;
    AkousCall call;
    float output[2 * MOST];
    size_t frames;
} Stage;

/* The one whose exchanges are lost, how often, and after how many the queue is drained. */
static Stage *losing;
static size_t lost, drain;

static void open_stage(Stage *stage)
{
    stage->voices = akous_effects_create(3, VOICES, 1);
    /* With all that varies. */
    stage->effect = prepare_effect((Sound){.value = 0.05, .rich = 1, .key = 64, .hold = 9, .release = 7,
                                           .cents = 700, .decibels = 9});
    stage->engine = malloc(akous_engine_size(VOICES));
    stage->cue = stage->voices ? akous_cue_create(stage->voices, stage->effect) : NULL;
    if (!stage->engine || !stage->cue)
        abort();
    akous_engine_prepare(stage->engine, 48000, stage->voices, VOICES);
    stage->call = (AkousCall){stage->cue, 1, 0, 0};
    stage->frames = 0;
}

static void close_stage(Stage *stage)
{
    akous_effects_destroy(stage->voices);
    akous_cue_destroy(stage->cue);
    akous_effect_destroy(stage->effect);
    free(stage->engine);
}

static void go_on(Stage *stage, size_t frames)
{
    if (stage->frames + frames > MOST)
        abort();
    akous_engine_render(stage->engine, frames, stage->output + 2 * stage->frames);
    stage->frames += frames;
}

/* Another caller takes the place first, and now and then the queue is drained. */
static void other(Stage *stage, size_t number)
{
    uint64_t given = akous_engine_trigger(stage->engine, &stage->call);
    EXPECT(given == number, "number %llu is given instead of %zu", (unsigned long long)given, number);
    if (number % drain == 0)
        go_on(stage, 3);
}

static void before_exchange(void)
{
    Stage *stage = losing;
    /* Without a bound it would go on. */
    if (!stage || lost == 4 * AKOUS_TRIES)
        return;
    losing = NULL;
    other(stage, ++lost);
    losing = stage;
}

void check_loser(void)
{
    static const size_t drains[] = {1, 7, 63};
    Stage *stage = malloc(sizeof(*stage)), *alone = malloc(sizeof(*alone));
    if (!stage || !alone)
        abort();
    for (size_t i = 0; i < sizeof(drains) / sizeof(*drains); ++i) {
        drain = drains[i];
        lost = 0;
        open_stage(stage);
        open_stage(alone);
        losing = stage;
        uint64_t number = akous_engine_trigger(stage->engine, &stage->call);
        losing = NULL;
        EXPECT(!number && lost == AKOUS_TRIES, "number %llu after %zu are lost",
               (unsigned long long)number, lost);
        /* The same without the one that was refused, and then some more in both. */
        for (size_t k = 1; k <= lost; ++k)
            other(alone, k);
        for (size_t k = lost + 1; k <= lost + 20; ++k) {
            other(stage, k);
            other(alone, k);
        }
        go_on(stage, 100);
        go_on(alone, 100);
        EXPECT(stage->frames == alone->frames
                   && !memcmp(stage->output, alone->output, 2 * stage->frames * sizeof(float)),
               "the others sound different, drained after %zu", drain);
        uint64_t playing[VOICES];
        size_t count;
        EXPECT(akous_engine_effects(stage->engine, playing, &count) == lost + 20 && !count,
               "not all were carried out");
        EXPECT(akous_skipped(stage->voices) == akous_skipped(alone->voices), "not as many are skipped");

        /* A full queue takes fewer tries than that. */
        for (size_t k = 0; k < AKOUS_TRIGGERS; ++k) {
            number = akous_engine_trigger(stage->engine, &stage->call);
            EXPECT(number == lost + 21 + k, "%zu wait, and the next is %llu", k, (unsigned long long)number);
        }
        EXPECT(!akous_engine_trigger(stage->engine, &stage->call), "a full queue takes another");
        close_stage(stage);
        close_stage(alone);
    }
    free(stage);
    free(alone);
}
