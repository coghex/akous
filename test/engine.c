/* For what POSIX adds to C11. */
#define _DEFAULT_SOURCE
#include "akous_engine.h"
#include "orchestra.h"

#include <fenv.h>
#include <math.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

/* Checks of the engine, without a sound card or Haskell. They can also be built with the
 * sanitizers of a C compiler.
 *
 * Most of them send requests to an engine and to a model of it at once, and compare every
 * frame and every report. The model follows the words of the issue one frame at a time. It
 * plays its own performances, each alone with akous_render, and adds them up itself. It has
 * voices for effects of its own too, which play nothing but them. */

const char *test_engine_name(size_t index);
const char *test_engine(size_t index);

#define VOICES 8
#define EFFECT_VOICES 3
#define EFFECTS 4
#define NO_FADE UINT64_MAX

typedef struct {
    AkousMaterial *material;
    uint64_t length;
    double ceiling;
} Tune;

typedef struct {
    int kind;
    const Tune *tune;
    uint64_t number, frame;
    double level;
    uint64_t time;
} Ask;

typedef struct {
    Playing playing;
    double ceiling;
    uint64_t fade;
    int current;
} Sounding;

/* An effect with a cue for the engine and one for the model. */
typedef struct {
    AkousEffect *effect;
    AkousCue *cue, *own;
} Effected;

typedef struct {
    size_t effect;
    AkousCall call;
} Called;

typedef struct {
    unsigned rate;
    AkousEngine *engine;

    /* What the sender knows, which is what the worker in Haskell does. */
    const Tune *tune;
    int stopped;
    uint64_t place, number;
    size_t made, freed;
    AkousPerformance *performances[AKOUS_PERFORMANCES];
    /* Whether requests have a time, which is a frame here, and the most that it is ahead. */
    int timed;
    uint64_t ahead, seed;

    /* The model. */
    Ask asks[AKOUS_REQUESTS];
    size_t ask_count;
    Sounding sounding[2 * AKOUS_PERFORMANCES];
    size_t sounding_count;
    const Tune *track;
    int state;
    uint64_t frame, position, carried;
    double from, to;
    uint64_t moved;

    /* Effects. The calls are those that wait, and each has its place in what is sent. */
    AkousEffects *voices, *own_voices;
    AkousMaterial *nothing;
    AkousPerformance *silence;
    Effected effects[EFFECTS];
    Called called[AKOUS_TRIGGERS];
    AkousCall sent[2 * AKOUS_TRIGGERS];
    size_t called_count, struck, full;
    uint64_t triggered;
    double effects_from, effects_to;
    uint64_t effects_moved;

    /* What was heard. */
    double highest;
    size_t alone, together, most;
} Rig;

static double fade_frames(const Rig *rig)
{
    return rig->rate * 0.05;
}

static Rig *rig_at(unsigned rate)
{
    Rig *rig = obtain(sizeof(Rig));
    rig->rate = rate;
    rig->engine = obtain(akous_engine_size(EFFECT_VOICES));
    rig->voices = akous_effects_create(9, EFFECT_VOICES, 1);
    rig->own_voices = akous_effects_create(9, EFFECT_VOICES, 1);
    if (!rig->voices || !rig->own_voices)
        abort();
    akous_engine_prepare(rig->engine, rate, rig->voices, EFFECT_VOICES);
    rig->from = rig->to = rig->effects_from = rig->effects_to = 1.0;
    return rig;
}

static void free_one(Rig *rig, AkousPerformance *performance)
{
    size_t found = 0;
    for (size_t i = 0; i < AKOUS_PERFORMANCES; ++i) {
        if (rig->performances[i] == performance) {
            rig->performances[i] = NULL;
            ++found;
        }
    }
    EXPECT(found == 1, "a performance came back %zu times", found);
    if (found == 1) {
        akous_performance_destroy(performance);
        ++rig->freed;
    }
}

static void collect(Rig *rig)
{
    for (AkousPerformance *back; (back = akous_engine_collect(rig->engine));)
        free_one(rig, back);
}

static void end_rig(Rig *rig)
{
    for (size_t i = 0; i < AKOUS_PERFORMANCES; ++i) {
        if (rig->performances[i])
            free_one(rig, rig->performances[i]);
    }
    EXPECT(rig->made == rig->freed, "%zu performances were made and %zu freed", rig->made,
           rig->freed);
    for (size_t i = 0; i < rig->sounding_count; ++i)
        end(&rig->sounding[i].playing);
    akous_effects_destroy(rig->voices);
    akous_effects_destroy(rig->own_voices);
    for (size_t i = 0; i < EFFECTS; ++i) {
        akous_cue_destroy(rig->effects[i].cue);
        akous_cue_destroy(rig->effects[i].own);
        akous_effect_destroy(rig->effects[i].effect);
    }
    akous_performance_destroy(rig->silence);
    akous_material_destroy(rig->nothing);
    free(rig->engine);
    free(rig);
}

static int room(const Rig *rig)
{
    return rig->made - rig->freed < AKOUS_PERFORMANCES;
}

static AkousPerformance *make(Rig *rig, uint64_t frame)
{
    AkousPerformance *made = akous_performance_create(rig->tune->material, VOICES, frame, 0);
    EXPECT(made != NULL && room(rig), "no room for a performance");
    for (size_t i = 0; i < AKOUS_PERFORMANCES; ++i) {
        if (!rig->performances[i]) {
            rig->performances[i] = made;
            break;
        }
    }
    ++rig->made;
    return made;
}

/* Send a request to both. Returns zero if the engine's queue is full. */
static int ask(Rig *rig, int kind, const Tune *tune, uint64_t frame, double level)
{
    AkousPerformance *performance = NULL;
    if (kind == AKOUS_PLAY) {
        rig->tune = tune;
        rig->stopped = 0;
        frame = tune->length;
        if (tune->length)
            performance = make(rig, 0);
    } else if (rig->tune && kind == AKOUS_STOP) {
        rig->stopped = 1;
        rig->place = 0;
    } else if (rig->tune && kind == AKOUS_SEEK && rig->stopped) {
        rig->place = frame < rig->tune->length ? frame : rig->tune->length;
    } else if (rig->tune && kind == AKOUS_SEEK && frame < rig->tune->length) {
        performance = make(rig, frame);
    } else if (rig->tune && kind == AKOUS_RESUME && rig->stopped) {
        rig->stopped = 0;
        if (rig->tune->length)
            performance = make(rig, rig->place < rig->tune->length ? rig->place : 0);
    }
    uint64_t time = rig->timed ? rig->frame + draw(&rig->seed, rig->ahead) : 0;
    if (!akous_engine_send(rig->engine, rig->number + 1, kind, performance, frame, level, time))
        return 0;
    rig->asks[rig->ask_count++] = (Ask){kind, tune, ++rig->number, frame, level, time};
    return 1;
}

static void add_effect(Rig *rig, size_t index, Sound sound)
{
    AkousEffect *effect = prepare_effect(sound);
    rig->effects[index] = (Effected){effect, akous_cue_create(rig->voices, effect),
                                     akous_cue_create(rig->own_voices, effect)};
    if (!rig->effects[index].cue || !rig->effects[index].own)
        abort();
    if (!rig->silence) {
        Score score = {0};
        rig->nothing = prepare(&plain, &score, BARE);
        rig->silence = akous_performance_create(rig->nothing, 1, 0, 1);
        if (!rig->silence)
            abort();
    }
}

/* A long one, one that cuts itself, one with a limit that uses every part of a voice, and a
 * short one. */
static void add_effects(Rig *rig)
{
    add_effect(rig, 0, (Sound){.value = 0.02, .key = 60, .hold = 900, .release = 333, .decibels = 6});
    add_effect(rig, 1, (Sound){.value = 0.03, .mono = 1, .key = 60, .hold = 500, .release = 90});
    add_effect(rig, 2, (Sound){.value = 0.05, .rich = 1, .key = 64, .hold = 200, .release = 77,
                               .cents = 700, .decibels = 9, .limit = 1});
    add_effect(rig, 3, (Sound){.value = 0.04, .key = 60, .hold = 11});
}

/* Trigger in both, at a time that may be one to come. Returns zero if the queue is full. */
static int strike_at(Rig *rig, size_t effect, double level, double pan, uint64_t time)
{
    /* Twice as many as can wait, so none that is in use is written over. */
    AkousCall *call = &rig->sent[(rig->triggered + rig->called_count + 1) % (2 * AKOUS_TRIGGERS)];
    AkousCall wanted = {rig->effects[effect].cue, level, pan, time};
    if (rig->called_count == AKOUS_TRIGGERS) {
        AkousCall extra = wanted;
        EXPECT(!akous_engine_trigger(rig->engine, &extra), "a full queue took a trigger");
        ++rig->full;
        return 0;
    }
    *call = wanted;
    uint64_t number = akous_engine_trigger(rig->engine, call);
    EXPECT(number == rig->triggered + rig->called_count + 1, "trigger %llu got number %llu",
           (unsigned long long)(rig->triggered + rig->called_count + 1), (unsigned long long)number);
    rig->called[rig->called_count++] = (Called){effect, wanted};
    return 1;
}

static int strike(Rig *rig, size_t effect, double level, double pan)
{
    return strike_at(rig, effect, level, pan,
                     rig->timed ? rig->frame + draw(&rig->seed, rig->ahead) : 0);
}

static void model_strikes(Rig *rig)
{
    size_t taken = 0;
    while (taken < rig->called_count && (!rig->timed || rig->called[taken].call.time <= rig->frame)) {
        const Called *called = &rig->called[taken++];
        akous_trigger(rig->own_voices, rig->effects[called->effect].own, ++rig->triggered,
                      called->call.level, called->call.pan);
    }
    rig->called_count -= taken;
    memmove(rig->called, rig->called + taken, rig->called_count * sizeof(Called));
}

/* Whether any effect sounds in the model. */
static int effects_sound(const Rig *rig)
{
    int sounds = 0;
    for (size_t i = 0; i < EFFECTS; ++i)
        sounds = sounds || (rig->effects[i].own && akous_cue_sounds(rig->own_voices, rig->effects[i].own));
    return sounds;
}

static int is_over(const Rig *rig, const Sounding *one)
{
    return one->fade != NO_FADE && (double)(rig->frame - one->fade) >= fade_frames(rig);
}

static void forget_over(Rig *rig)
{
    size_t kept = 0;
    for (size_t i = 0; i < rig->sounding_count; ++i) {
        if (is_over(rig, &rig->sounding[i]))
            end(&rig->sounding[i].playing);
        else
            rig->sounding[kept++] = rig->sounding[i];
    }
    rig->sounding_count = kept;
}

static size_t sounding_now(const Rig *rig)
{
    size_t count = 0;
    for (size_t i = 0; i < rig->sounding_count; ++i)
        count += !is_over(rig, &rig->sounding[i]);
    return count;
}

static Sounding *current_of(Rig *rig)
{
    for (size_t i = 0; i < rig->sounding_count; ++i) {
        if (rig->sounding[i].current)
            return &rig->sounding[i];
    }
    return NULL;
}

static void fade_out(Rig *rig, Sounding *one)
{
    if (one && one->fade == NO_FADE)
        one->fade = rig->frame;
}

/* What was current goes on fading beside whatever comes now. */
static void leave(Rig *rig)
{
    Sounding *current = current_of(rig);
    fade_out(rig, current);
    if (current)
        current->current = 0;
}

static void enter(Rig *rig, uint64_t frame, int playing)
{
    leave(rig);
    rig->position = frame;
    rig->state = playing ? AKOUS_PLAYING : AKOUS_PAUSED;
    if (!rig->track->length) {
        rig->state = AKOUS_FINISHED;
        return;
    }
    rig->sounding[rig->sounding_count++] = (Sounding){
        begin(rig->track->material, VOICES, frame, playing), rig->track->ceiling, NO_FADE, 1};
}

static double level_between(const Rig *rig, double from, double to, uint64_t moved)
{
    double k = (double)(rig->frame - moved);
    return k >= fade_frames(rig) ? to : from + (to - from) * k / fade_frames(rig);
}

static int level_moves(const Rig *rig, double from, double to, uint64_t moved)
{
    return from != to && (double)(rig->frame - moved) < fade_frames(rig);
}

static double level_now(const Rig *rig)
{
    return level_between(rig, rig->from, rig->to, rig->moved);
}

static double effects_level_now(const Rig *rig)
{
    return level_between(rig, rig->effects_from, rig->effects_to, rig->effects_moved);
}

/* Returns zero if the request has to wait. */
static int model_takes(Rig *rig, const Ask *wanted)
{
    uint64_t length = rig->track ? rig->track->length : 0;
    int to_end = wanted->frame >= length;
    size_t fading = 0;
    for (size_t i = 0; i < rig->sounding_count; ++i)
        fading += !rig->sounding[i].current;
    int leaves = wanted->kind == AKOUS_PLAY || wanted->kind == AKOUS_STOP
        || (wanted->kind == AKOUS_SEEK && !to_end);
    if (leaves && current_of(rig) && fading == 4)
        return 0;
    if (wanted->kind == AKOUS_PLAY) {
        rig->track = wanted->tune;
        enter(rig, 0, 1);
    } else if (wanted->kind == AKOUS_SET_LEVEL) {
        rig->from = level_now(rig);
        rig->to = wanted->level;
        rig->moved = rig->frame;
    } else if (wanted->kind == AKOUS_SET_EFFECTS_LEVEL) {
        rig->effects_from = effects_level_now(rig);
        rig->effects_to = wanted->level;
        rig->effects_moved = rig->frame;
    } else if (!rig->track) {
        return 1;
    } else if (wanted->kind == AKOUS_PAUSE && rig->state == AKOUS_PLAYING) {
        rig->state = AKOUS_PAUSED;
        akous_pause(current_of(rig)->playing.performance);
    } else if (wanted->kind == AKOUS_RESUME && rig->state == AKOUS_PAUSED) {
        rig->state = AKOUS_PLAYING;
        akous_resume(current_of(rig)->playing.performance);
    } else if (wanted->kind == AKOUS_RESUME && rig->state == AKOUS_STOPPED) {
        enter(rig, rig->position == length ? 0 : rig->position, 1);
    } else if (wanted->kind == AKOUS_STOP) {
        leave(rig);
        rig->state = AKOUS_STOPPED;
        rig->position = 0;
    } else if (wanted->kind == AKOUS_SEEK && rig->state == AKOUS_STOPPED) {
        rig->position = to_end ? length : wanted->frame;
    } else if (wanted->kind == AKOUS_SEEK && to_end) {
        fade_out(rig, current_of(rig));
        rig->state = AKOUS_FINISHED;
        rig->position = length;
    } else if (wanted->kind == AKOUS_SEEK) {
        enter(rig, wanted->frame, rig->state != AKOUS_PAUSED);
    }
    return 1;
}

static void model_takes_all(Rig *rig)
{
    size_t taken = 0;
    forget_over(rig);
    while (taken < rig->ask_count && (!rig->timed || rig->asks[taken].time <= rig->frame)
           && model_takes(rig, &rig->asks[taken]))
        rig->carried = rig->asks[taken++].number;
    rig->ask_count -= taken;
    memmove(rig->asks, rig->asks + taken, rig->ask_count * sizeof(Ask));
}

static double within(double value, double limit)
{
    return fmax(-limit, fmin(value, limit));
}

/* The next frame of the model. Returns whether it must be equal bit for bit. */
static int model_frame(Rig *rig, float *output)
{
    double sum[2] = {0, 0}, ceiling = 0, level = level_now(rig);
    size_t count = 0;
    int exact = level == 1.0;
    float last[2] = {0, 0};
    for (size_t i = 0; i < rig->sounding_count; ++i) {
        Sounding *one = &rig->sounding[i];
        if (is_over(rig, one))
            continue;
        double gain = one->fade == NO_FADE ? 1.0
            : 1.0 - (double)(rig->frame - one->fade) / fade_frames(rig);
        exact = exact && one->fade == NO_FADE;
        akous_render(one->playing.performance, one->playing.effects, 1, last);
        sum[0] += last[0] * gain;
        sum[1] += last[1] * gain;
        ceiling = fmax(ceiling, one->ceiling);
        ++count;
    }
    for (int side = 0; side < 2; ++side) {
        output[side] = !count ? 0.0f : exact && count == 1 ? last[side]
            : (float)(within(sum[side], ceiling) * level);
        rig->highest = fmax(rig->highest, fabs(output[side]));
        EXPECT(fabs(output[side]) <= ceiling, "the model is above the ceiling");
    }
    int silent = !effects_sound(rig);
    double effects_level = effects_level_now(rig);
    if (rig->silence) {
        float effects[2];
        akous_render(rig->silence, rig->own_voices, 1, effects);
        for (int side = 0; side < 2 && !silent; ++side)
            output[side] = (float)within((count ? output[side] : 0) + effects[side] * effects_level, 1);
        rig->struck += !silent;
    }
    rig->alone += count == 1 && exact;
    rig->together += count > 1;
    rig->most = count > rig->most ? count : rig->most;
    ++rig->frame;
    if (rig->state == AKOUS_PLAYING && ++rig->position == rig->track->length) {
        rig->state = AKOUS_FINISHED;
        fade_out(rig, current_of(rig));
    }
    return silent ? exact && count <= 1 : !count && effects_level == 1.0;
}

/* What the engine says about effects, against the model. */
static void expect_effects(Rig *rig, const AkousReport *report, const char *what)
{
    uint64_t playing[EFFECT_VOICES];
    size_t count, wanted = 0;
    uint64_t triggered = akous_engine_effects(rig->engine, playing, &count);
    for (size_t i = 0; i < EFFECT_VOICES; ++i) {
        uint64_t note = akous_effect_note(rig->own_voices, i);
        if (!note)
            continue;
        ++wanted;
        size_t found = 0;
        for (size_t k = 0; k < count; ++k)
            found += playing[k] == note;
        EXPECT(found == 1, "%s: trigger %llu is in use %zu times", what, (unsigned long long)note, found);
    }
    EXPECT(triggered == rig->triggered && count == wanted,
           "%s: trigger %llu is the last, not %llu, and %zu sound, not %zu", what,
           (unsigned long long)triggered, (unsigned long long)rig->triggered, count, wanted);
    EXPECT(report->skipped == akous_skipped(rig->own_voices), "%s: %llu are skipped, not %llu", what,
           (unsigned long long)report->skipped, (unsigned long long)akous_skipped(rig->own_voices));
}

static void expect_report(Rig *rig, const char *what)
{
    AkousReport report;
    akous_engine_report(rig->engine, &report);
    uint64_t length = rig->track ? rig->track->length : 0;
    EXPECT(report.carried == rig->carried && report.state == (uint64_t)rig->state
               && report.position == rig->position && report.length == length,
           "%s, frame %llu: the report is number %llu, state %llu, %llu of %llu and should be "
           "number %llu, state %d, %llu of %llu", what, (unsigned long long)rig->frame,
           (unsigned long long)report.carried, (unsigned long long)report.state,
           (unsigned long long)report.position, (unsigned long long)report.length,
           (unsigned long long)rig->carried, rig->state, (unsigned long long)rig->position,
           (unsigned long long)length);
    expect_effects(rig, &report, what);
}

/* Render one block with both, and compare. What comes back is not collected. */
static void block(Rig *rig, size_t frames, const char *what)
{
    float *output = obtain(2 * frames * sizeof(float));
    uint64_t start = rig->frame;
    if (rig->timed)
        akous_engine_render_at(rig->engine, rig->frame, frames, output);
    else
        akous_engine_render(rig->engine, frames, output);
    model_takes_all(rig);
    model_strikes(rig);
    EXPECT(akous_engine_carried(rig->engine) == rig->carried, "%s: %llu are carried out, not %llu",
           what, (unsigned long long)akous_engine_carried(rig->engine),
           (unsigned long long)rig->carried);
    for (size_t i = 0; i < frames && !problem[0]; ++i) {
        float wanted[2];
        int exact = model_frame(rig, wanted);
        for (int side = 0; side < 2; ++side) {
            float got = output[2 * i + (size_t)side];
            EXPECT(exact ? memcmp(&got, &wanted[side], sizeof(float)) == 0
                         : fabs((double)got - wanted[side]) <= 1e-6,
                   "%s, block at %llu, frame %zu, side %d: %.9g and should be %.9g%s", what,
                   (unsigned long long)start, i, side, got, wanted[side], exact ? " exactly" : "");
        }
    }
    free(output);
    expect_report(rig, what);
    int idle = rig->state != AKOUS_PLAYING && !effects_sound(rig)
        && !level_moves(rig, rig->from, rig->to, rig->moved)
        && !level_moves(rig, rig->effects_from, rig->effects_to, rig->effects_moved);
    /* Without a time a request has that of zero. */
    uint64_t next = rig->ask_count ? rig->asks[0].time : UINT64_MAX;
    if (rig->called_count && rig->called[0].call.time < next)
        next = rig->called[0].call.time;
    for (size_t i = 0; i < rig->sounding_count; ++i)
        idle = idle && (rig->sounding[i].fade == NO_FADE || is_over(rig, &rig->sounding[i]));
    EXPECT(akous_engine_idle_until(rig->engine) == (idle ? next : 0),
           "%s, frame %llu: idle until %llu", what, (unsigned long long)rig->frame,
           (unsigned long long)akous_engine_idle_until(rig->engine));
}

static void run(Rig *rig, size_t frames, const char *what)
{
    block(rig, frames, what);
    collect(rig);
}

#define PLAY(tune) ask(rig, AKOUS_PLAY, tune, 0, 0)
#define DO(kind) ask(rig, AKOUS_##kind, NULL, 0, 0)
#define SEEK(frame) ask(rig, AKOUS_SEEK, NULL, frame, 0)
#define LEVEL(level) ask(rig, AKOUS_SET_LEVEL, NULL, 0, level)
#define EFFECTS_LEVEL(level) ask(rig, AKOUS_SET_EFFECTS_LEVEL, NULL, 0, level)

/* Notes all the time, some of them held over the end, and one that starts and one that ends
 * exactly there. The seventh and eighth instruments end at once or play on short takes. */
static Tune tune_of(uint64_t seed, const Orchestra *orchestra, int mix, unsigned rate,
                    uint64_t length)
{
    static const double ceilings[] = {1, 1, 0.5, 0.4, 0.7};
    Score score = {0};
    for (uint64_t start = 0; start < length + 300; start += 1 + draw(&seed, 250))
        add_note(&score, start, start + 1 + draw(&seed, 1500), draw(&seed, orchestra->count),
                 48 + (unsigned)draw(&seed, 30), 60 + (unsigned)draw(&seed, 68));
    add_note(&score, length, length + 200, 0, 70, 120);
    add_note(&score, length > 600 ? length - 600 : 0, length, 2, 64, 120);
    add_note(&score, length / 2, NEVER, 0, 50, 110);
    add_move(&score, length / 3, 0, AKOUS_CUTOFF, 2000);
    add_move(&score, length / 2, 1, AKOUS_LEVEL, 0.9);
    sort_score(&score);
    Tune tune = {prepare_at(orchestra, &score, mix, rate), length, 0};
    /* As it is rounded for the output, but never upwards. */
    float ceiling = (float)ceilings[mix];
    tune.ceiling = ceiling > ceilings[mix] ? nextafterf(ceiling, 0) : ceiling;
    free_score(&score);
    return tune;
}

/* Two that differ in everything, two loud ones with different ceilings, and one without
 * any length. */
enum { FIRST, SECOND, FORTE, FORTISSIMO, EMPTY, TUNES };
static void tunes_at(unsigned rate, Tune *tunes)
{
    tunes[FIRST] = tune_of(1, &rich, MIXED, rate, 5000);
    tunes[SECOND] = tune_of(2, &plain, BARE, rate, 3333);
    tunes[FORTE] = tune_of(3, &plain, LOUD, rate, 4000);
    tunes[FORTISSIMO] = tune_of(4, &plain, LOUDER, rate, 2600);
    tunes[EMPTY] = tune_of(5, &plain, MIXED, rate, 0);
}

static void free_tunes(Tune *tunes)
{
    for (size_t i = 0; i < TUNES; ++i)
        akous_material_destroy(tunes[i].material);
}

/* Any requests in any order, at any time, in blocks of any size. At 44101 Hz, and at 8010,
 * the 50 ms are not a whole number of frames. */
static void random_scripts(unsigned rate, uint64_t seed, int rounds, int timed)
{
    Tune tunes[TUNES];
    tunes_at(rate, tunes);
    size_t alone = 0, together = 0, most = 0, waited = 0, struck = 0, full = 0;
    uint64_t skipped = 0, own_seed = seed + 1000;
    for (int round = 0; round < rounds && !problem[0]; ++round) {
        Rig *rig = rig_at(rate);
        rig->timed = timed;
        rig->ahead = 2000;
        rig->seed = seed;
        add_effects(rig);
        for (int blocks = 0; blocks < 60 && !problem[0]; ++blocks) {
            for (uint64_t asks = draw(&seed, 3) ? draw(&seed, 2) : draw(&seed, 8); asks; --asks) {
                uint64_t length = rig->tune ? rig->tune->length : 100;
                uint64_t place = draw(&seed, 6) ? draw(&seed, length + 1)
                    : draw(&seed, 2) ? length : length + draw(&seed, 3) * (NEVER / 3);
                if (!room(rig))
                    break;
                switch (draw(&seed, 8)) {
                case 0: case 1: PLAY(&tunes[draw(&seed, TUNES)]); break;
                case 2: DO(PAUSE); break;
                case 3: DO(RESUME); break;
                case 4: DO(STOP); break;
                case 5: LEVEL((double)draw(&seed, 5) / 4); break;
                case 6: if (draw(&seed, 4)) SEEK(place); else DO(NOTHING); break;
                default: SEEK(place); break;
                }
            }
            /* Mostly a few, and now and then more than can wait. */
            uint64_t strikes = draw(&own_seed, 40) ? draw(&own_seed, 3) : 70;
            for (; strikes; --strikes)
                strike(rig, draw(&own_seed, EFFECTS), (double)draw(&own_seed, 5) / 4,
                       (double)draw(&own_seed, 5) / 2 - 1);
            if (!draw(&own_seed, 9))
                EFFECTS_LEVEL((double)draw(&own_seed, 5) / 4);
            /* Now and then what comes back lies there for a while. */
            block(rig, 1 + draw(&seed, draw(&seed, 2) ? 100 : 1500), "at random");
            waited += rig->ask_count > 0;
            if (draw(&seed, 4))
                collect(rig);
        }
        alone += rig->alone;
        together += rig->together;
        most = rig->most > most ? rig->most : most;
        struck += rig->struck;
        full += rig->full;
        skipped += akous_skipped(rig->own_voices);
        end_rig(rig);
    }
    free_tunes(tunes);
    EXPECT(struck > 10000 && full > 3 && skipped > 50,
           "effects sound in %zu frames, %zu are refused and %llu skipped", struck, full,
           (unsigned long long)skipped);
    EXPECT(alone > 1000 && together > 1000 && most == 5 && waited > 5,
           "%zu frames alone, %zu together, %zu at once at most, %zu waits", alone, together, most,
           waited);
}

static void check_random(void) { random_scripts(RATE, 11, 60, 0); }
static void check_random_whole(void) { random_scripts(44100, 12, 12, 0); }
static void check_random_part(void) { random_scripts(44101, 13, 12, 0); }
static void check_random_times(void) { random_scripts(RATE, 14, 60, 1); }

/* Every cell of the table, with the outcome written out here: the state, and the position
 * right after a block of ten frames. The track has 3333 frames. */
static void check_table(void)
{
    enum { N = AKOUS_NO_TRACK, S = AKOUS_STOPPED, P = AKOUS_PLAYING, W = AKOUS_PAUSED,
           F = AKOUS_FINISHED };
    static const int kinds[] = {AKOUS_PLAY, AKOUS_PAUSE, AKOUS_RESUME, AKOUS_STOP, AKOUS_SEEK,
                                AKOUS_NOTHING};
    /* For each state before, which is at 1000 unless it is finished, and each request. */
    static const struct { int state; uint64_t position; } after[5][6] = {
        {{P, 10}, {N, 0}, {N, 0}, {N, 0}, {N, 0}, {N, 0}},
        {{P, 10}, {S, 1000}, {P, 1010}, {S, 0}, {S, 2000}, {S, 1000}},
        {{P, 10}, {W, 1000}, {P, 1010}, {S, 0}, {P, 2010}, {P, 1010}},
        {{P, 10}, {W, 1000}, {P, 1010}, {S, 0}, {W, 2000}, {W, 1000}},
        {{P, 10}, {F, 3333}, {F, 3333}, {S, 0}, {P, 2010}, {F, 3333}},
    };
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    for (int before = 0; before < 5; ++before) {
        for (size_t request = 0; request < 6; ++request) {
            for (int faded = 0; faded < 2; ++faded) {
                Rig *rig = rig_at(RATE);
                if (before != N)
                    PLAY(&tunes[SECOND]);
                if (before == S)
                    DO(STOP);
                if (before == W)
                    DO(PAUSE);
                if (before != N)
                    SEEK(before == F ? 3333 : 1000);
                run(rig, before == P ? 1 : 7, "a state");
                if (before == P)
                    SEEK(1000);
                /* Whether what came before still fades makes no difference to the state. */
                if (faded && before != P)
                    run(rig, 1000, "a state later");
                EXPECT(rig->state == before, "state %d was not reached", before);
                for (int twice = 0; twice < 2; ++twice) {
                    ask(rig, kinds[request], &tunes[SECOND], 2000, 0);
                    run(rig, twice ? 700 : 10, "a cell");
                    if (twice)
                        continue;
                    AkousReport found;
                    akous_engine_report(rig->engine, &found);
                    EXPECT(found.state == (uint64_t)after[before][request].state
                               && found.position == after[before][request].position
                               && found.length == (before == N && kinds[request] != AKOUS_PLAY ? 0 : 3333),
                           "request %zu in state %d leads to %llu at %llu", request, before,
                           (unsigned long long)found.state, (unsigned long long)found.position);
                }
                end_rig(rig);
            }
        }
    }
    free_tunes(tunes);
}

/* A held tone of one value, so that every frame is known without playing anything. */
static const Patch held_patches[] = {
    {-1, -1, 0, {0, 0, 1, 100000}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {100}, {0, 100, 0}, 0.5f}}},
    {-1, -1, 0, {0, 0, 1, 0}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {100}, {0, 100, 0}, 0.25f}}},
};
static const Orchestra held = {held_patches, 2};

/* Every value of the next frames, by the frame counted from the first of them. */
static void expect_values(Rig *rig, size_t frames, double (*value)(double), const char *what)
{
    float *output = obtain(2 * frames * sizeof(float));
    akous_engine_render(rig->engine, frames, output);
    for (size_t k = 0; k < frames; ++k)
        EXPECT(fabs(output[2 * k] - value((double)k)) <= 1e-6 && output[2 * k] == output[2 * k + 1],
               "%s: frame %zu is %.9g and should be %.9g", what, k, output[2 * k], value((double)k));
    free(output);
    collect(rig);
}

/* At 8010 Hz the 50 ms are 400.5 frames. */
static double part_of(double k) { return k < 400.5 ? k / 400.5 : 1; }
static double nothing(double k) { return 0 * k; }
static double full(double k) { return 0.5 + 0 * k; }
static double goes(double k) { return 0.5 * (1 - part_of(k)); }
static double quieter(double k) { return 0.5 * (1 - 0.75 * part_of(k)); }
static double louder(double k)
{
    double from = 1 - 0.75 * 100 / 400.5;
    return 0.5 * (from + (1 - from) * part_of(k));
}
static double both(double k) { return 0.5 + 0.5 * (1 - part_of(k)); }
static double ends(double k) { return k < 150 ? 0.5 : 0.75 * (1 - part_of(k - 150)); }

static void check_formulas(void)
{
    Score score = {0};
    add_note(&score, 0, NEVER, 0, 60, 127);
    /* It starts exactly at the end. */
    add_note(&score, 5000, NEVER, 1, 60, 127);
    sort_score(&score);
    Tune tune = {prepare(&held, &score, FULL), 5000, 1};
    Rig *rig = rig_at(RATE);
    expect_values(rig, 10, nothing, "before anything");
    PLAY(&tune);
    expect_values(rig, 500, full, "unfaded");
    LEVEL(0.25);
    expect_values(rig, 100, quieter, "a level that goes down");
    LEVEL(1);
    expect_values(rig, 900, louder, "a level that turns back");
    SEEK(100);
    expect_values(rig, 900, both, "two that sound");
    DO(STOP);
    expect_values(rig, 900, goes, "a stop");
    SEEK(4850);
    expect_values(rig, 900, nothing, "a seek after a stop");
    DO(RESUME);
    expect_values(rig, 900, ends, "an end with a note that starts there");
    end_rig(rig);
    akous_material_destroy(tune.material);
    free_score(&score);
}

/* The level of effects moves by the same formula, for those that sound and those to come, and
 * is apart from that of the music. */
static void check_effects_level(void)
{
    Score score = {0};
    add_note(&score, 0, NEVER, 0, 60, 127);
    sort_score(&score);
    Tune tune = {prepare(&held, &score, FULL), 100000, 1};
    for (int music = 0; music < 2; ++music) {
        Rig *rig = rig_at(RATE);
        /* The music and the effect are 0.5 each, and the other level is zero. */
        add_effect(rig, 0, (Sound){.value = 0.5, .key = 60, .hold = 1e9});
        if (music) {
            PLAY(&tune);
            LEVEL(0);
        } else {
            strike(rig, 0, 1, 0);
        }
        float output[2 * 900];
        akous_engine_render(rig->engine, 900, output);
        if (music)
            EFFECTS_LEVEL(1);
        else
            EFFECTS_LEVEL(0.25);
        if (!music) {
            expect_values(rig, 100, quieter, "a level of effects that goes down");
            EFFECTS_LEVEL(1);
            expect_values(rig, 900, louder, "a level of effects that turns back");
            LEVEL(0.25);
            expect_values(rig, 900, full, "effects while the music's level moves");
            EFFECTS_LEVEL(0);
            expect_values(rig, 900, goes, "a level of effects that goes to zero");
            strike(rig, 0, 1, 0);
            expect_values(rig, 100, nothing, "an effect to come at a level of zero");
            EXPECT(akous_effect_note(rig->voices, 1) == 2, "the second did not start");
        } else {
            LEVEL(1);
            akous_engine_render(rig->engine, 900, output);
            EFFECTS_LEVEL(0);
            expect_values(rig, 900, full, "music while the level of effects moves");
        }
        end_rig(rig);
    }
    akous_material_destroy(tune.material);
    free_score(&score);
}

/* 64 wait and no more, and each that is carried out makes room for one, in the same block for
 * those that are there already. A request that waits for a fade holds none of them up. */
static void check_trigger_queue(void)
{
    Rig *rig = rig_at(RATE);
    add_effects(rig);
    rig->timed = 1;
    rig->ahead = 1;
    for (uint64_t i = 0; i < AKOUS_TRIGGERS; ++i)
        EXPECT(strike_at(rig, 3, 1, 0, 20 * i), "trigger %llu found no room", (unsigned long long)i);
    EXPECT(!strike_at(rig, 0, 1, 0, 0), "a 65th found room");
    for (uint64_t i = 1; i <= 100; ++i) {
        run(rig, 20, "one after another");
        EXPECT(rig->called_count == AKOUS_TRIGGERS - 1, "%zu wait", rig->called_count);
        EXPECT(strike_at(rig, 3, 1, 0, 20 * (AKOUS_TRIGGERS - 1 + i)), "no room again");
        EXPECT(!strike_at(rig, 3, 1, 0, 0), "too much room");
    }
    /* One that is not due holds up those behind it, as their order demands. */
    for (int i = 0; i < AKOUS_TRIGGERS; ++i)
        run(rig, 20, "the last of them");
    EXPECT(rig->called_count == 0, "%zu are left", rig->called_count);
    strike_at(rig, 3, 1, 0, rig->frame + 100);
    strike_at(rig, 3, 0.5, 0, 0);
    run(rig, 100, "before the first is due");
    EXPECT(rig->called_count == 2, "one was early");
    run(rig, 100, "both");
    EXPECT(rig->called_count == 0, "one is late");
    end_rig(rig);

    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    rig = rig_at(RATE);
    add_effects(rig);
    PLAY(&tunes[FIRST]);
    run(rig, 700, "music");
    for (uint64_t i = 0; i < 5; ++i)
        SEEK(1000 + 100 * i);
    run(rig, 10, "a crowd");
    EXPECT(rig->ask_count == 1, "no request waits");
    while (DO(NOTHING)) {}
    strike(rig, 0, 1, 0);
    run(rig, 1, "a trigger behind a full queue of requests");
    EXPECT(rig->called_count == 0 && effects_sound(rig) && rig->ask_count == AKOUS_REQUESTS,
           "it waited for the music");
    run(rig, 2000, "after it");
    end_rig(rig);
    free_tunes(tunes);
}

/* Triggers at once from several threads, while one renders and nothing else waits for anything.
 * Every sound lasts one frame and has one value. So their sum counts them, on the left those
 * of half of the threads and on the right those of the others. */
enum { STRIKERS = 4, STRIKES = 20000, CALLS = 3 };
typedef struct {
    AkousEngine *engine;
    AkousCue *cue;
    int side;
    uint64_t *numbers;
    size_t accepted, refused, bad;
} Striker;

static int in_use(const AkousEngine *engine, uint64_t number)
{
    uint64_t playing[EFFECT_VOICES + AKOUS_TRIGGERS];
    size_t count;
    int found = number > akous_engine_effects(engine, playing, &count);
    for (size_t i = 0; i < count; ++i)
        found = found || playing[i] == number;
    return found;
}

static void *strike_all(void *argument)
{
    Striker *striker = argument;
    AkousCall calls[CALLS];
    uint64_t used[CALLS] = {0};
    uint64_t last = 0;
    while (striker->accepted < STRIKES) {
        size_t place = 0;
        while (place < CALLS && used[place] && in_use(striker->engine, used[place]))
            ++place;
        if (place == CALLS)
            continue;
        /* What is in use no more is written over, so that using it would be noticed. */
        calls[place] = (AkousCall){NULL, 1, 0, UINT64_MAX};
        calls[place] = (AkousCall){striker->cue, 1, striker->side ? 1 : -1, 0};
        uint64_t number = akous_engine_trigger(striker->engine, &calls[place]);
        used[place] = number;
        if (!number) {
            ++striker->refused;
            continue;
        }
        striker->bad += number <= last;
        last = number;
        striker->numbers[striker->accepted++] = number;
    }
    /* The calls are in this function. */
    for (size_t place = 0; place < CALLS; ++place) {
        while (used[place] && in_use(striker->engine, used[place])) {}
    }
    return NULL;
}

static void check_strikers(void)
{
    enum { ROOM = EFFECT_VOICES + AKOUS_TRIGGERS, ALL = STRIKERS * STRIKES };
    AkousEffects *voices = akous_effects_create(1, ROOM, 1);
    AkousEngine *engine = obtain(akous_engine_size(ROOM));
    AkousEffect *effect = prepare_effect((Sound){.value = 0.0078125, .key = 60, .hold = 1});
    AkousCue *cue = voices ? akous_cue_create(voices, effect) : NULL;
    if (!cue)
        abort();
    akous_engine_prepare(engine, RATE, voices, ROOM);
    Striker strikers[STRIKERS];
    pthread_t threads[STRIKERS];
    for (int i = 0; i < STRIKERS; ++i) {
        strikers[i] = (Striker){engine, cue, i % 2, obtain(STRIKES * sizeof(uint64_t)), 0, 0, 0};
        if (pthread_create(&threads[i], NULL, strike_all, &strikers[i]))
            abort();
    }
    double sums[2] = {0, 0};
    uint64_t playing[ROOM], seed = 3;
    size_t count;
    AkousReport report = {0};
    while (akous_engine_effects(engine, playing, &count) < ALL || count) {
        float output[2 * 3];
        size_t frames = draw(&seed, 4);
        akous_engine_render(engine, frames, output);
        for (size_t i = 0; i < 2 * frames; ++i)
            sums[i % 2] += output[i];
    }
    unsigned char *seen = obtain(ALL + 1);
    for (int i = 0; i < STRIKERS; ++i) {
        pthread_join(threads[i], NULL);
        EXPECT(!strikers[i].bad, "thread %d has numbers that do not rise", i);
        /* Each has at most a few that wait, so there is always room, and none of them loses so
         * many numbers to the others that it gives up. */
        EXPECT(!strikers[i].refused, "thread %d was refused %zu times", i, strikers[i].refused);
        for (size_t k = 0; k < STRIKES; ++k) {
            uint64_t number = strikers[i].numbers[k];
            EXPECT(number <= ALL && !seen[number], "number %llu is given twice or too high", (unsigned long long)number);
            if (number <= ALL)
                seen[number] = 1;
        }
        free(strikers[i].numbers);
    }
    akous_engine_report(engine, &report);
    for (int side = 0; side < 2; ++side)
        EXPECT(sums[side] == 0.0078125 * ALL / 2, "%g sound on side %d, not %d", sums[side] / 0.0078125,
               side, ALL / 2);
    EXPECT(report.skipped == 0, "%llu are skipped", (unsigned long long)report.skipped);
    free(seen);
    akous_effects_destroy(voices);
    akous_cue_destroy(cue);
    akous_effect_destroy(effect);
    free(engine);
}

/* Another thread never sees that a trigger has been carried out without seeing it sound. Each
 * one here sounds until the next has been carried out, and 5 ms longer. */
typedef struct {
    AkousEngine *engine;
    atomic_int over;
    atomic_size_t seen;
    size_t missing;
} Watcher;

static void *watch_effects(void *argument)
{
    Watcher *watcher = argument;
    while (!atomic_load(&watcher->over)) {
        uint64_t playing[EFFECT_VOICES], again[EFFECT_VOICES];
        size_t count, count_again, found = 0;
        uint64_t last = akous_engine_effects(watcher->engine, playing, &count);
        if (!last || akous_engine_effects(watcher->engine, again, &count_again) != last)
            continue;
        for (size_t i = 0; i < count; ++i)
            found += playing[i] == last;
        atomic_fetch_add(&watcher->seen, 1);
        watcher->missing += !found;
    }
    return NULL;
}

static void check_watcher(void)
{
    Rig *rig = rig_at(RATE);
    add_effect(rig, 0, (Sound){.value = 0.02, .mono = 1, .key = 60, .hold = 1e9});
    Watcher watcher = {.engine = rig->engine};
    atomic_init(&watcher.over, 0);
    atomic_init(&watcher.seen, 0);
    pthread_t thread;
    if (pthread_create(&thread, NULL, watch_effects, &watcher))
        abort();
    AkousCall call = {rig->effects[0].cue, 1, 0, 0};
    float output[2 * 300];
    /* However late the other thread starts. */
    for (int i = 0; i < 60000 || atomic_load(&watcher.seen) < 1000; ++i) {
        akous_engine_trigger(rig->engine, &call);
        akous_engine_render(rig->engine, 300, output);
    }
    atomic_store(&watcher.over, 1);
    pthread_join(thread, NULL);
    EXPECT(!watcher.missing, "%zu of %zu were not seen", watcher.missing, atomic_load(&watcher.seen));
    EXPECT(!akous_skipped(rig->voices), "some are skipped");
    end_rig(rig);
}

/* A thread that alone fills the queue all the time gets every number in turn. If it left one
 * out, none after that would ever be carried out. */
enum { FILLS = 300000 };
typedef struct {
    AkousEngine *engine;
    AkousCall call;
    uint64_t last, wrong;
    atomic_int over;
} Filler;

static void *fill(void *argument)
{
    Filler *filler = argument;
    while (filler->last < FILLS && !filler->wrong) {
        uint64_t number = akous_engine_trigger(filler->engine, &filler->call);
        if (number && number != filler->last + 1)
            filler->wrong = number;
        else if (number)
            filler->last = number;
    }
    atomic_store(&filler->over, 1);
    return NULL;
}

static void check_filler(void)
{
    Rig *rig = rig_at(RATE);
    add_effect(rig, 0, (Sound){.value = 0.02, .key = 60, .hold = 1});
    Filler filler = {.engine = rig->engine, .call = {rig->effects[0].cue, 1, 0, 0}};
    atomic_init(&filler.over, 0);
    pthread_t thread;
    if (pthread_create(&thread, NULL, fill, &filler))
        abort();
    float output[2];
    while (!atomic_load(&filler.over))
        akous_engine_render(rig->engine, 1, output);
    pthread_join(thread, NULL);
    EXPECT(!filler.wrong, "%llu came after %llu", (unsigned long long)filler.wrong,
           (unsigned long long)filler.last);
    end_rig(rig);
}

/* An output that leaves out the frames in which the engine is idle, and one that renders all of
 * them, a while after one of the levels began to move. What follows must be the same. */
static void check_idle_levels(void)
{
    static const unsigned rates[] = {48000, 44101, 8010};
    Tune tunes[TUNES];
    for (size_t r = 0; r < sizeof(rates) / sizeof(*rates); ++r) {
        tunes_at(rates[r], tunes);
        for (int music = 0; music < 2; ++music) {
            for (size_t before = 0; before < rates[r] / 15; before += 97) {
                float output[2][2 * 5000];
                size_t left_out = 0;
                for (int all = 0; all < 2; ++all) {
                    Rig *rig = rig_at(rates[r]);
                    float *out = output[all];
                    add_effects(rig);
                    if (music)
                        LEVEL(0.25);
                    else
                        EFFECTS_LEVEL(0.25);
                    akous_engine_render(rig->engine, before, out);
                    for (size_t frame = 0; frame < rates[r] / 10; ++frame) {
                        if (all || !akous_engine_idle_until(rig->engine))
                            akous_engine_render(rig->engine, 1, out);
                        else
                            ++left_out;
                    }
                    if (music)
                        PLAY(&tunes[FIRST]);
                    strike(rig, 0, 1, 0);
                    akous_engine_render(rig->engine, 5000, out);
                    end_rig(rig);
                }
                EXPECT(!memcmp(output[0], output[1], sizeof(output[0])),
                       "%zu frames after the %s level at %u Hz, idle frames matter", before,
                       music ? "music's" : "effects'", rates[r]);
                /* Up to 50 ms, and no frame more. */
                size_t ramp = (rates[r] + 19) / 20, due = rates[r] / 10 - (before < ramp ? ramp - before : 0);
                EXPECT(left_out == due, "%zu frames are left out, not %zu", left_out, due);
            }
        }
        free_tunes(tunes);
    }
}

/* The same requests at the same frames, in blocks of some sizes. */
static void script(Tune *tunes, unsigned rate, size_t size)
{
    enum { PLAYS = -1 };
    static const struct { uint64_t at; int kind; uint64_t value; } steps[] = {
        {0, PLAYS, FORTE}, {500, AKOUS_SEEK, 1500}, {520, AKOUS_SEEK, 300},
        /* Within the first 50 ms of the current one. */
        {530, AKOUS_STOP, 0}, {531, AKOUS_RESUME, 0}, {900, AKOUS_PAUSE, 0},
        /* A paused one that fades, and one that goes on paused. */
        {1300, AKOUS_SEEK, 2000}, {1500, AKOUS_RESUME, 0}, {1700, PLAYS, FORTISSIMO},
        {1800, AKOUS_SET_LEVEL, 1}, {1900, AKOUS_SET_LEVEL, 4}, {1950, PLAYS, FIRST},
        /* To the end while it plays, while it fades there, and while it is paused. */
        {3000, AKOUS_SEEK, 5000}, {3010, AKOUS_SEEK, NEVER}, {3020, PLAYS, SECOND},
        {3100, AKOUS_PAUSE, 0}, {3200, AKOUS_SEEK, 3333}, {3210, AKOUS_STOP, 0},
        {9000, PLAYS, SECOND}, {9100, AKOUS_SEEK, 3000}, {9200, AKOUS_PAUSE, 0},
        {9900, AKOUS_RESUME, 0}, {16000, AKOUS_NOTHING, 0},
    };
    Rig *rig = rig_at(rate);
    /* From before the music until after it. */
    static const uint64_t strikes[] = {0, 1, 510, 531, 950, 951, 1720, 3015, 3100, 9150, 12000};
    size_t next_strike = 0;
    add_effects(rig);
    for (size_t i = 0; i < sizeof(steps) / sizeof(*steps); ++i) {
        /* A problem stops the model. */
        while (rig->frame < steps[i].at && !problem[0]) {
            uint64_t left = steps[i].at - rig->frame;
            if (next_strike < sizeof(strikes) / sizeof(*strikes)) {
                if (strikes[next_strike] == rig->frame) {
                    for (size_t effect = 0; effect < EFFECTS; ++effect)
                        strike(rig, (next_strike + effect) % EFFECTS, 1, 0.5);
                    ++next_strike;
                }
                if (next_strike < sizeof(strikes) / sizeof(*strikes) && strikes[next_strike] - rig->frame < left)
                    left = strikes[next_strike] - rig->frame;
            }
            run(rig, left < size ? (size_t)left : size, "a script");
        }
        if (steps[i].kind == PLAYS)
            PLAY(&tunes[steps[i].value]);
        else
            ask(rig, steps[i].kind, NULL, steps[i].value, (double)steps[i].value / 4);
    }
    EXPECT(rig->state == AKOUS_FINISHED && sounding_now(rig) == 0, "the script is not over");
    EXPECT(rig->triggered == EFFECTS * sizeof(strikes) / sizeof(*strikes) && akous_skipped(rig->own_voices) > 5,
           "the script has %llu triggers", (unsigned long long)rig->triggered);
    end_rig(rig);
}

static void scripts_at(unsigned rate)
{
    static const size_t sizes[] = {1, 7, 64, 4096};
    Tune tunes[TUNES];
    tunes_at(rate, tunes);
    for (size_t i = 0; i < 4; ++i)
        script(tunes, rate, sizes[i]);
    free_tunes(tunes);
}

static void check_blocks(void) { scripts_at(RATE); }
static void check_blocks_whole(void) { scripts_at(44100); }
static void check_blocks_part(void) { scripts_at(44101); }

/* A whole track is what akous_render plays, up to its end, and then a fade of it. */
static void check_whole(void)
{
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    for (size_t t = 0; t < TUNES; ++t) {
        size_t length = (size_t)tunes[t].length, frames = length + 600;
        Rig *rig = rig_at(RATE);
        PLAY(&tunes[t]);
        float *output = obtain(2 * frames * sizeof(float));
        akous_engine_render(rig->engine, frames, output);
        Playing alone = begin(tunes[t].material, VOICES, 0, 1);
        float *wanted = next(&alone, frames);
        int late = 0;
        EXPECT(!length || memcmp(output, wanted, 2 * length * sizeof(float)) == 0,
               "track %zu is not what is rendered", t);
        for (size_t i = 2 * length; i < 2 * frames; ++i) {
            double gain = length ? 1 - part_of((double)(i / 2 - length)) : 0;
            EXPECT(fabs(output[i] - wanted[i] * gain) <= 1e-6, "track %zu ends wrongly at %zu", t, i / 2);
            late += fabs(output[i]) > 0.001;
        }
        EXPECT(late > 100 || !length, "track %zu has nothing left at its end", t);
        AkousReport found;
        akous_engine_report(rig->engine, &found);
        EXPECT(found.state == AKOUS_FINISHED && found.position == length && found.length == length,
               "track %zu is not finished", t);
        free(output);
        free(wanted);
        end(&alone);
        collect(rig);
        EXPECT(rig->freed == rig->made, "track %zu is not given back once it has faded", t);
        end_rig(rig);
    }
    free_tunes(tunes);
}

/* A track that comes to its end while four others fade, and what may come then: nothing, or
 * a request within its own fade or after it. */
static void check_crowded_end(void)
{
    static const int kinds[] = {AKOUS_NOTHING, AKOUS_PLAY, AKOUS_STOP, AKOUS_SEEK, AKOUS_PAUSE,
                                AKOUS_RESUME};
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    for (size_t k = 0; k < 6; ++k) {
        for (int later = 0; later < 3; ++later) {
            Rig *rig = rig_at(RATE);
            PLAY(&tunes[FORTE]);
            run(rig, 300, "before the crowd");
            for (uint64_t i = 0; i < 4; ++i)
                SEEK(3950 + 5 * i);
            run(rig, 10, "the crowd");
            EXPECT(sounding_now(rig) == 5 && rig->state == AKOUS_PLAYING, "there is no crowd");
            run(rig, 100, "the end in the crowd");
            EXPECT(sounding_now(rig) == 5 && rig->state == AKOUS_FINISHED, "no end in the crowd");
            /* While all others still fade, once only its own fade is left, and after it. */
            if (later)
                run(rig, later == 1 ? 310 : 600, "later");
            EXPECT(sounding_now(rig) == (later == 0 ? 5 : later == 1 ? 1 : 0), "not so crowded");
            ask(rig, kinds[k], &tunes[FORTISSIMO], 700, 0);
            for (int i = 0; i < 12; ++i)
                run(rig, 100, "after the crowd");
            end_rig(rig);
        }
    }
    free_tunes(tunes);
}

/* Six seeks and more in one block. Four fade at once, and the others wait for them. */
static void check_waiting(void)
{
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    Rig *rig = rig_at(RATE);
    PLAY(&tunes[FIRST]);
    run(rig, 700, "alone");
    for (uint64_t i = 0; i < 6; ++i)
        SEEK(1000 + 100 * i);
    LEVEL(0.5);
    run(rig, 400, "six seeks");
    EXPECT(rig->most == 5 && rig->ask_count == 3, "%zu sound and %zu wait", rig->most, rig->ask_count);
    /* The fades end 401 frames after they began, and only the block after that has room. */
    run(rig, 1, "the last frame of four fades");
    EXPECT(rig->ask_count == 3, "a request did not wait for room");
    run(rig, 300, "two more seeks");
    EXPECT(rig->ask_count == 0 && sounding_now(rig) == 3, "the others were not taken");
    run(rig, 900, "one is left");
    end_rig(rig);

    /* The queue is full while the one at its head waits, and takes one again after that. */
    rig = rig_at(RATE);
    PLAY(&tunes[FIRST]);
    for (uint64_t i = 0; i < 5; ++i)
        SEEK(1000 + 100 * i);
    run(rig, 10, "a crowd");
    size_t sent = 1;
    while (ask(rig, AKOUS_SET_LEVEL, NULL, 0, 1) && sent < 200)
        ++sent;
    EXPECT(sent == AKOUS_REQUESTS && rig->ask_count == AKOUS_REQUESTS,
           "%zu requests fit into the queue", sent);
    for (int i = 0; i < 3; ++i) {
        run(rig, 100, "a full queue");
        EXPECT(!DO(NOTHING), "a full queue took a request");
    }
    run(rig, 200, "until there is room");
    EXPECT(!DO(STOP) && rig->ask_count == AKOUS_REQUESTS, "a full queue took a request");
    rig->stopped = 0;
    run(rig, 1, "with room");
    EXPECT(rig->ask_count == 0 && DO(NOTHING), "the queue did not empty");
    run(rig, 900, "after it");
    end_rig(rig);
    free_tunes(tunes);
}

/* Loud performances that overlap would go beyond the ceiling and beyond full scale. */
static void check_ceiling(void)
{
    static const size_t pairs[][2] = {{FORTE, FORTE}, {FORTISSIMO, FORTISSIMO},
                                      {FORTE, FORTISSIMO}, {FORTISSIMO, FORTE}};
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    for (size_t i = 0; i < 4; ++i) {
        for (int count = 1; count < 5; count += 3) {
            Rig *rig = rig_at(RATE);
            double ceiling = fmax(tunes[pairs[i][0]].ceiling, tunes[pairs[i][1]].ceiling);
            PLAY(&tunes[pairs[i][0]]);
            run(rig, 700, "a loud one");
            rig->highest = 0;
            for (int more = 0; more < count; ++more)
                PLAY(&tunes[pairs[i][1]]);
            if (count == 1)
                SEEK(1000);
            run(rig, 300, "loud ones together");
            EXPECT(rig->highest == ceiling, "%d after %zu come to %g, and the ceiling is %g",
                   count, i, rig->highest, ceiling);
            run(rig, 600, "the loud one that is left");
            end_rig(rig);
        }
    }
    free_tunes(tunes);
}

/* While nothing is collected the engine goes on, for longer than all fades, and loses
 * nothing. */
static void check_uncollected(void)
{
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    Rig *rig = rig_at(RATE);
    PLAY(&tunes[FIRST]);
    block(rig, 100, "the first");
    for (uint64_t i = 0; room(rig); ++i)
        SEEK(300 * i);
    for (int i = 0; i < 20; ++i)
        block(rig, 100, "uncollected");
    DO(STOP);
    for (int i = 0; i < 20; ++i)
        block(rig, 100, "all over");
    EXPECT(rig->freed == 0, "something was collected");
    collect(rig);
    EXPECT(rig->freed == AKOUS_PERFORMANCES, "%zu of %d came back", rig->freed, AKOUS_PERFORMANCES);
    DO(RESUME);
    run(rig, 500, "going on");
    end_rig(rig);
    free_tunes(tunes);
}

/* A long release of a filtered recording that has long ended in silence, and of formants and
 * reverbs. Everything a paused track remembers dies away, and none of it comes to numbers so
 * small that a processor is slow with them, which it reports as an underflow. */
static const Patch lingering_patches[] = {
    {-1, -1, 0, {0, 0, 1, 1e9}, 40, 0, 0, 0, 0.3, 1, 0, 1,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {300}, {200, 201, 0}, 0}}},
    {-1, -1, 0, {0, 0, 1, 1e9}, 900, 0, 0, 700, 0, 1, 0, 2,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {200}, {0}, 0},
      {61, 0, {0, 127}, {0, 127}, 1, 1, RATE, {4000000}, {0}, 1e-45f}}},
};
static const Orchestra lingering = {lingering_patches, 2};

static double block_seconds(Rig *rig, float *output, size_t frames)
{
    struct timespec before, after;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID, &before);
    akous_engine_render(rig->engine, frames, output);
    clock_gettime(CLOCK_THREAD_CPUTIME_ID, &after);
    return (double)(after.tv_sec - before.tv_sec) + 1e-9 * (double)(after.tv_nsec - before.tv_nsec);
}

static void check_quiet(void)
{
    Score score = {0};
    for (unsigned i = 0; i < 6; ++i)
        add_note(&score, 10 * i, NEVER, i % 2, 60, 120);
    sort_score(&score);
    Tune tune = {prepare(&lingering, &score, MIXED), 100000, 0.5};
    Rig *rig = rig_at(RATE);
    float *output = obtain(2 * 80 * sizeof(float));
    double early = 1, late = 1;
    PLAY(&tune);
    for (int i = 0; i < 100; ++i)
        akous_engine_render(rig->engine, 80, output);
    DO(PAUSE);
    for (int i = 0; i < 50; ++i)
        early = fmin(early, block_seconds(rig, output, 80));
    /* A minute. */
    for (int i = 0; i < 6000; ++i) {
        akous_engine_render(rig->engine, 80, output);
        if (i % 1000 == 999) {
            feclearexcept(FE_ALL_EXCEPT);
            akous_engine_render(rig->engine, 80, output);
            EXPECT(!fetestexcept(FE_UNDERFLOW), "there are very small numbers after %d blocks", i);
        }
    }
    for (int i = 0; i < 50; ++i)
        late = fmin(late, block_seconds(rig, output, 80));
    EXPECT(late < 3 * early, "a block takes %g s, and %g s a minute after a pause", early, late);
    free(output);
    end_rig(rig);
    akous_material_destroy(tune.material);
    free_score(&score);
}

/* One thread renders, another sends and collects, and a third reads the reports. */
typedef struct {
    Rig *rig;
    const Tune *tunes;
    atomic_int over;
    atomic_ulong bad;
} Shared;

static void *render_all(void *argument)
{
    Shared *shared = argument;
    float output[2 * 200];
    uint64_t seed = 5;
    while (!atomic_load(&shared->over)) {
        size_t frames = 1 + draw(&seed, 200);
        akous_engine_render(shared->rig->engine, frames, output);
        for (size_t i = 0; i < 2 * frames; ++i) {
            if (!(fabsf(output[i]) <= 0.7f))
                atomic_fetch_add(&shared->bad, 1);
        }
    }
    return NULL;
}

static void *read_all(void *argument)
{
    Shared *shared = argument;
    AkousReport before = {0}, found;
    while (!atomic_load(&shared->over)) {
        akous_engine_report(shared->rig->engine, &found);
        int known = found.state == AKOUS_NO_TRACK && !found.length;
        for (size_t i = 0; i < TUNES; ++i)
            known = known || (found.state && found.length == shared->tunes[i].length);
        if (!known || found.position > found.length || found.carried < before.carried
            || (found.state == AKOUS_FINISHED && found.position != found.length))
            atomic_fetch_add(&shared->bad, 1);
        before = found;
    }
    return NULL;
}

static void check_threads(void)
{
    Tune tunes[TUNES];
    tunes_at(RATE, tunes);
    /* A bare one can be louder than the check allows. */
    akous_material_destroy(tunes[SECOND].material);
    tunes[SECOND] = tune_of(2, &plain, MIXED, RATE, 3333);
    Rig *rig = rig_at(RATE);
    Shared shared = {.rig = rig, .tunes = tunes};
    pthread_t threads[2];
    uint64_t seed = 21;
    if (pthread_create(&threads[0], NULL, render_all, &shared)
        || pthread_create(&threads[1], NULL, read_all, &shared))
        abort();
    /* Half a second, or for as long as a busy machine needs. */
    static const struct timespec moment = {0, 100000};
    for (int i = 0; i < 5000 || (rig->made < 200 && i < 60000); ++i) {
        nanosleep(&moment, NULL);
        collect(rig);
        rig->ask_count = 0;
        if (!room(rig))
            continue;
        switch (draw(&seed, 6)) {
        case 0: PLAY(&tunes[draw(&seed, TUNES)]); break;
        case 1: SEEK(draw(&seed, 5200)); break;
        case 2: DO(STOP); break;
        case 3: DO(PAUSE); break;
        case 4: DO(RESUME); break;
        default: LEVEL((double)draw(&seed, 3) / 2); break;
        }
    }
    atomic_store(&shared.over, 1);
    pthread_join(threads[0], NULL);
    pthread_join(threads[1], NULL);
    EXPECT(!atomic_load(&shared.bad), "%lu reports or values are wrong", atomic_load(&shared.bad));
    EXPECT(rig->made >= 200, "only %zu performances", rig->made);
    end_rig(rig);
    free_tunes(tunes);
}

static const struct {
    const char *name;
    void (*run)(void);
} checks[] = {
    {"does what the table says for each request in each state, twice in a row too", check_table},
    {"fades, moves the level and ends by the formulas", check_formulas},
    {"plays a whole track as render does, and fades it out from its end", check_whole},
    {"does the same in blocks of any size", check_blocks},
    {"does so at 44100 Hz", check_blocks_whole},
    {"does so at 44101 Hz", check_blocks_part},
    {"lets a track end by itself while four others fade", check_crowded_end},
    {"lets four fade at most, and the request after that wait with all behind it", check_waiting},
    {"keeps all music under the highest ceiling", check_ceiling},
    {"carries out any requests at any time", check_random},
    {"does so at 44100 Hz too", check_random_whole},
    {"does so at 44101 Hz too", check_random_part},
    {"takes no request before its time, nor any behind it", check_random_times},
    {"goes on while nothing is collected", check_uncollected},
    {"moves the level of effects by the formulas, apart from the music's", check_effects_level},
    {"lets 64 triggers wait, whatever the requests wait for", check_trigger_queue},
    {"leaves a level time to move before it is idle", check_idle_levels},
    {"refuses a trigger that loses every place to others, and then nothing is changed", check_loser},
    {"loses and doubles no trigger of several threads at once", check_strikers},
    {"gives a thread that fills the queue every number in turn", check_filler},
    {"shows an effect that sounds before it says that its trigger is carried out", check_watcher},
    {"takes no longer once a paused track has died away", check_quiet},
    {"works with a thread that sends, one that renders and one that reads", check_threads},
};

const char *test_engine_name(size_t index)
{
    return index < sizeof(checks) / sizeof(*checks) ? checks[index].name : NULL;
}

const char *test_engine(size_t index)
{
    problem[0] = 0;
    checks[index].run();
    return problem[0] ? problem : NULL;
}
