#include "akous_sample.h"
#include "orchestra.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

/* Checks of effects that are prepared, started and freed while others play. They work on the
 * core directly, as those of places.c do. */

/* The name of a check, counted from zero, or null after the last. */
const char *test_effect_name(size_t index);
/* Runs a check. Gives what went wrong first, or null if nothing did. */
const char *test_effect(size_t index);

/* A level on both sides, or noise with everything that needs room in a voice. */
typedef struct {
    double value;
    int rich, mono;
    unsigned key;
    double hold, release, cents, decibels;
    size_t limit;
} Sound;

typedef struct {
    AkousEffect *effect;
    AkousCue *cue;
} Made;

static AkousEffect *prepare_effect(Sound sound)
{
    static const float audio[] = {0.5f, -0.25f, 1, 0.125f, -1, 0.75f, 0, 0.5f};
    float level[500];
    for (size_t i = 0; i < 500; ++i)
        level[i] = 1;
    AkousEffect *effect = akous_effect_create(RATE, 2, sound.key, 127, sound.hold, 1, sound.cents,
                                              sound.decibels, sound.limit);
    if (!effect)
        abort();
    AkousInstruments *set = akous_effect_instruments(effect);
    for (size_t i = 0; i < 2; ++i) {
        size_t rich = sound.rich ? 3 + i : 0;
        if (!akous_instrument(set, i, rich, rich, 1, rich, sound.mono ? i + 1 : 0, 0, sound.value, 0)
            || !akous_sample(set, i, 0, 60, sound.rich, 0, 127, 0, 127, 1, 1 + rich, 1))
            abort();
        for (size_t lane = 0; lane < 1 + rich; ++lane)
            akous_lane(set, i, 0, lane, sound.rich ? 0.3 : 0);
        if (!(sound.rich ? akous_take(set, i, 0, 0, RATE, audio, 8, 1, 7, 1)
                         : akous_take(set, i, 0, 0, RATE, level, 500, 0, 500, 0)))
            abort();
        for (size_t n = 0; n < rich; ++n) {
            if (!akous_oscillator(set, i, n, (int)n % 3, 8, (double)n, 0.2, 0.1))
                abort();
            akous_noise(set, i, n, n % 2, 0.1);
            akous_formant(set, i, n, 300 + 200 * (double)n, 4, 1);
        }
        akous_envelope(set, i, 0, 0, 0, 1, sound.release);
        if (sound.rich) {
            akous_envelope(set, i, 1, 10, 100, 0.2, 50);
            akous_filter(set, i, 900, 0.3, 1, 1);
        }
    }
    if (!akous_effect_prepare(effect))
        abort();
    return effect;
}

static Made make(const AkousEffects *effects, Sound sound)
{
    Made made = {prepare_effect(sound), NULL};
    made.cue = akous_cue_create(effects, made.effect);
    if (!made.cue)
        abort();
    return made;
}

static void unmake(Made made)
{
    akous_cue_destroy(made.cue);
    akous_effect_destroy(made.effect);
}

/* Silence, with a pool of voices for effects. */
typedef struct {
    AkousMaterial *material;
    AkousPerformance *performance;
    AkousEffects *effects;
} Stage;

static Stage open_stage(size_t voices)
{
    Score score = {0};
    Stage stage = {.material = prepare(&plain, &score, BARE), .effects = akous_effects_create(7, voices, 1)};
    stage.performance = akous_performance_create(stage.material, 1, 0, 1);
    if (!stage.performance || !stage.effects)
        abort();
    free_score(&score);
    return stage;
}

static void close_stage(Stage stage)
{
    akous_effects_destroy(stage.effects);
    akous_performance_destroy(stage.performance);
    akous_material_destroy(stage.material);
}

static void go(Stage stage, size_t frames, float *output)
{
    akous_render(stage.performance, stage.effects, frames, output);
}

/* Whether a cue sounds just before and just after the frame where its note should end. */
static void expect_end(Stage stage, Made made, size_t frames, const char *what)
{
    float *output = obtain(2 * frames * sizeof(float));
    EXPECT(akous_cue_sounds(stage.effects, made.cue), "%s does not sound at its start", what);
    go(stage, frames - 1, output);
    EXPECT(akous_cue_sounds(stage.effects, made.cue), "%s ends too soon", what);
    go(stage, 1, output);
    EXPECT(!akous_cue_sounds(stage.effects, made.cue), "%s still sounds", what);
    EXPECT(output[0] != 0, "%s is not heard in its last frame", what);
    free(output);
}

static void check_in_use(void)
{
    Stage stage = open_stage(2);
    Made held = make(stage.effects, (Sound){.value = 0.25, .key = 60, .hold = 100});
    Made released = make(stage.effects, (Sound){.value = 0.25, .key = 60, .hold = 100, .release = 50});
    Made cut = make(stage.effects, (Sound){.value = 0.25, .mono = 1, .key = 60, .hold = 1e9, .release = 50});
    float output[2 * 400];
    EXPECT(!akous_cue_sounds(stage.effects, held.cue), "a cue sounds that was never triggered");
    akous_trigger(stage.effects, held.cue, 1, 1, 0);
    EXPECT(!akous_cue_sounds(stage.effects, released.cue), "another cue sounds as well");
    expect_end(stage, held, 100, "a held note");
    akous_trigger(stage.effects, released.cue, 2, 1, 0);
    expect_end(stage, released, 150, "a note in its release");
    /* A skipped one is not in use. */
    akous_trigger(stage.effects, cut.cue, 3, 1, 0);
    akous_trigger(stage.effects, held.cue, 4, 1, 0);
    akous_trigger(stage.effects, released.cue, 5, 1, 0);
    EXPECT(akous_skipped(stage.effects) == 1 && !akous_cue_sounds(stage.effects, released.cue),
           "a skipped cue is in use");
    go(stage, 400, output);
    EXPECT(!akous_cue_sounds(stage.effects, held.cue) && akous_cue_sounds(stage.effects, cut.cue),
           "the wrong cue is in use");
    unmake(held);
    unmake(released);
    close_stage(stage);
    unmake(cut);
}

/* What fades after a cut is still in use. */
static void check_cut_in_use(void)
{
    Stage stage = open_stage(3);
    float output[2 * 41];
    Made made = make(stage.effects, (Sound){.value = 0.25, .mono = 1, .key = 60, .hold = 20});
    akous_trigger(stage.effects, made.cue, 1, 1, 0);
    go(stage, 10, output);
    /* The instruments take turns, so the third trigger cuts the first note. */
    akous_trigger(stage.effects, made.cue, 2, 1, 0);
    go(stage, 5, output);
    akous_trigger(stage.effects, made.cue, 3, 1, 0);
    EXPECT(akous_skipped(stage.effects) == 0, "a voice is missing");
    go(stage, 19, output);
    EXPECT(akous_cue_sounds(stage.effects, made.cue), "the last note has ended too soon");
    go(stage, 1, output);
    EXPECT(!akous_cue_sounds(stage.effects, made.cue), "a note does not end");
    close_stage(stage);
    unmake(made);
}

/* Freed memory is written over, or found by a sanitizer, so that using it would be heard. */
static void check_freed(void)
{
    enum { FRAMES = 3000 };
    static float outputs[2][2 * FRAMES];
    const Sound rich = {.value = 0.2, .rich = 1, .key = 64, .hold = 500, .release = 200, .cents = 700, .decibels = 6};
    for (int others = 0; others < 2; ++others) {
        Stage stage = open_stage(8);
        Made stays = make(stage.effects, rich), passing = {0};
        uint64_t number = 0;
        for (size_t frame = 0; frame < FRAMES; frame += 50) {
            /* Every other number is left to the passing effects, which are silent. */
            ++number;
            if (frame % 400 == 0)
                akous_trigger(stage.effects, stays.cue, number, 1, 0);
            ++number;
            if (others && !passing.cue) {
                /* Smaller and larger than the one that stays. */
                Sound sound = {.rich = frame % 200 == 0, .key = 60, .hold = 80, .release = 30};
                passing = make(stage.effects, sound);
                akous_trigger(stage.effects, passing.cue, number, 1, 0);
            } else if (passing.cue && !akous_cue_sounds(stage.effects, passing.cue)) {
                unmake(passing);
                passing = (Made){0};
            }
            go(stage, 50, outputs[others] + 2 * frame);
        }
        EXPECT(akous_skipped(stage.effects) == 0, "a voice is missing");
        close_stage(stage);
        unmake(stays);
        if (passing.cue)
            unmake(passing);
    }
    int heard = 0;
    for (size_t i = 0; i < 2 * FRAMES; ++i)
        heard |= outputs[0][i] != 0;
    EXPECT(heard && memcmp(outputs[0], outputs[1], sizeof(outputs[0])) == 0,
           "an effect that others were freed beside sounds different");
}

/* Two pools play one effect in turn, each as it would alone. */
static void check_shared_effect(void)
{
    enum { FRAMES = 2000 };
    static float alone[2 * FRAMES], together[2][2 * FRAMES];
    AkousEffect *effect = prepare_effect((Sound){.value = 0.2, .rich = 1, .mono = 1, .key = 64, .hold = 300,
                                                 .release = 90, .cents = 500, .decibels = 9, .limit = 2});
    for (int pools = 1; pools < 3; ++pools) {
        Stage stages[2];
        AkousCue *cues[2];
        for (int i = 0; i < pools; ++i) {
            stages[i] = open_stage(3);
            cues[i] = akous_cue_create(stages[i].effects, effect);
            if (!cues[i])
                abort();
        }
        for (size_t frame = 0; frame < FRAMES; frame += 100) {
            for (int i = 0; i < pools; ++i) {
                /* The second is ahead by some triggers, that sound nowhere else. */
                akous_trigger(stages[i].effects, cues[i], 1 + frame / 100, 1, 0);
                go(stages[i], 100, (pools == 1 ? alone : together[i]) + 2 * frame);
                if (i && frame == 0)
                    akous_trigger(stages[i].effects, cues[i], 77, 1, 0);
            }
        }
        for (int i = 0; i < pools; ++i) {
            close_stage(stages[i]);
            akous_cue_destroy(cues[i]);
        }
    }
    EXPECT(memcmp(alone, together[0], sizeof(alone)) == 0, "one pool changes what another plays");
    EXPECT(memcmp(alone, together[1], sizeof(alone)) != 0, "a trigger changes nothing");
    akous_effect_destroy(effect);
}

/* A recording at 1 Hz lasts longer than can be counted at the highest rate, moved down. */
static void check_longest(void)
{
    const size_t length = 1 << 22;
    float *audio = obtain(length * sizeof(float));
    for (size_t i = 0; i < length; ++i)
        audio[i] = 0.5f;
    AkousEffect *effect = akous_effect_create(UINT32_MAX, 1, 0, 127, 1e18, 1, 1200, 0, 0);
    if (!effect)
        abort();
    AkousInstruments *set = akous_effect_instruments(effect);
    if (!akous_instrument(set, 0, 0, 0, 1, 0, 0, 0, 1, 0)
        || !akous_sample(set, 0, 0, 127, 1, 0, 127, 0, 127, 1, 1, 1))
        abort();
    akous_lane(set, 0, 0, 0, 0);
    if (!akous_take(set, 0, 0, 0, 1, audio, length, 0, 0, 0))
        abort();
    akous_envelope(set, 0, 0, 0, 0, 1, 0);
    AkousEffects *effects = akous_effects_create(1, 40, 1);
    AkousCue *cue = effects && akous_effect_prepare(effect) ? akous_cue_create(effects, effect) : NULL;
    Score score = {0};
    AkousMaterial *material = prepare(&plain, &score, BARE);
    AkousPerformance *performance = akous_performance_create(material, 1, 0, 1);
    if (!cue || !performance)
        abort();
    float output[2 * 10];
    for (uint64_t number = 1; number <= 40; ++number)
        akous_trigger(effects, cue, number, 0.02, 0);
    akous_render(performance, effects, 10, output);
    /* The start of the recording is only half of what the interpolation reaches. */
    EXPECT(akous_skipped(effects) == 0 && akous_cue_sounds(effects, cue) && output[18] > 0.1f,
           "one that lasts for ever is not heard: %g", output[18]);
    size_t playing = 0;
    while (akous_skipped(effects) == 0 && playing < 41) {
        akous_trigger(effects, cue, 41, 0.02, 0);
        ++playing;
    }
    EXPECT(playing == 1, "%zu of those that last for ever have ended", playing - 1);
    akous_performance_destroy(performance);
    akous_material_destroy(material);
    akous_effects_destroy(effects);
    akous_cue_destroy(cue);
    akous_effect_destroy(effect);
    free(audio);
}

/* Semitones and cents that make whole octaves together, in every way there is. */
static void check_octaves(void)
{
    static const struct {
        unsigned rate, recorded;
        size_t length;
    } takes[] = {{48000, 24000, 1000}, {48000, 44100, 1001}, {44100, 96000, 7777}, {UINT32_MAX, 1, 2097151},
                 /* This ends a four-billionth of a frame after a whole one. */
                 {4290559666, 4294967291, 4200812}};
    size_t tried = 0;
    float *audio = obtain(4200812 * sizeof(float));
    double *kernel = akous_kernel_create();
    if (!kernel)
        abort();
    for (size_t i = 0; i < sizeof(takes) / sizeof(*takes); ++i) {
        Take take;
        if (!akous_take_prepare(&take, kernel, takes[i].rate, takes[i].recorded, audio, takes[i].length,
                                (Loop){0}, (Transposition){127, 1200}))
            abort();
        for (int semitones = -127; semitones <= 127; ++semitones) {
            for (int octaves = -11; octaves <= 11; ++octaves) {
                int cents = 1200 * octaves - 100 * semitones;
                if (cents < -1200 || cents > 1200)
                    continue;
                ++tried;
                Playback playback = akous_play(&take, (Transposition){semitones, cents});
                double speed = ldexp((double)takes[i].recorded / takes[i].rate, octaves);
                while (speed >= 2.0)
                    speed /= 2.0;
                EXPECT(playback.increment == speed, "%d semitones and %d cents read at %.17g, not %.17g",
                       semitones, cents, playback.increment, speed);
                /* The whole frames and the rest apart, since together they have no room
                 * beside eleven octaves. */
                uint64_t down = octaves < 0 ? UINT64_C(1) << -octaves : 1, up = octaves > 0 ? UINT64_C(1) << octaves : 1;
                uint64_t all = (uint64_t)takes[i].length * takes[i].rate, over = takes[i].recorded;
                uint64_t end = (all / over * down + (all % over * down + over - 1) / over + up - 1) / up;
                EXPECT(playback.end == end, "%d semitones and %d cents end at %llu, not %llu", semitones,
                       cents, (unsigned long long)playback.end, (unsigned long long)end);
            }
        }
        akous_take_release(&take);
    }
    EXPECT(tried > 1000, "only %zu were tried", tried);
    /* One second more, and eleven octaves down there is no room for its end. */
    Take take;
    if (!akous_take_prepare(&take, kernel, UINT32_MAX, 1, audio, 2097152, (Loop){0}, (Transposition){0, 0}))
        abort();
    EXPECT(akous_play(&take, (Transposition){-127, -500}).end == UINT64_MAX, "the longest ends too soon");
    EXPECT(akous_play(&take, (Transposition){-120, 0}).end == UINT64_C(1) << 63, "ten octaves down are not exact");
    akous_take_release(&take);
    free(kernel);
    free(audio);
}

static const struct {
    const char *name;
    void (*run)(void);
} checks[] = {
    {"are in use until their last note has ended, and not when skipped", check_in_use},
    {"are in use while a note that was cut fades", check_cut_in_use},
    {"are prepared, played and freed while others go on", check_freed},
    {"stay as they were prepared, so that two can play them", check_shared_effect},
    {"play a recording that lasts longer than can be counted", check_longest},
    {"read and end a recording exactly wherever semitones and cents make whole octaves", check_octaves},
};

const char *test_effect_name(size_t index)
{
    return index < sizeof(checks) / sizeof(*checks) ? checks[index].name : NULL;
}

const char *test_effect(size_t index)
{
    problem[0] = 0;
    checks[index].run();
    return problem[0] ? problem : NULL;
}
