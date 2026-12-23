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
 * plays its own performances, each alone with akous_render, and adds them up itself. */

const char *test_engine_name(size_t index);
const char *test_engine(size_t index);

#define VOICES 8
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
    rig->engine = obtain(akous_engine_size());
    akous_engine_prepare(rig->engine, rate);
    rig->from = rig->to = 1.0;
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

static double level_now(const Rig *rig)
{
    double k = (double)(rig->frame - rig->moved);
    return k >= fade_frames(rig) ? rig->to
                                 : rig->from + (rig->to - rig->from) * k / fade_frames(rig);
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
    rig->alone += count == 1 && exact;
    rig->together += count > 1;
    rig->most = count > rig->most ? count : rig->most;
    ++rig->frame;
    if (rig->state == AKOUS_PLAYING && ++rig->position == rig->track->length) {
        rig->state = AKOUS_FINISHED;
        fade_out(rig, current_of(rig));
    }
    return exact && count <= 1;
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
    int idle = rig->state != AKOUS_PLAYING;
    /* Without a time a request has that of zero. */
    uint64_t next = rig->ask_count ? rig->asks[0].time : UINT64_MAX;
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
    size_t alone = 0, together = 0, most = 0, waited = 0;
    for (int round = 0; round < rounds && !problem[0]; ++round) {
        Rig *rig = rig_at(rate);
        rig->timed = timed;
        rig->ahead = 2000;
        rig->seed = seed;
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
            /* Now and then what comes back lies there for a while. */
            block(rig, 1 + draw(&seed, draw(&seed, 2) ? 100 : 1500), "at random");
            waited += rig->ask_count > 0;
            if (draw(&seed, 4))
                collect(rig);
        }
        alone += rig->alone;
        together += rig->together;
        most = rig->most > most ? rig->most : most;
        end_rig(rig);
    }
    free_tunes(tunes);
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
    for (size_t i = 0; i < sizeof(steps) / sizeof(*steps); ++i) {
        /* A problem stops the model. */
        while (rig->frame < steps[i].at && !problem[0]) {
            uint64_t left = steps[i].at - rig->frame;
            run(rig, left < size ? (size_t)left : size, "a script");
        }
        if (steps[i].kind == PLAYS)
            PLAY(&tunes[steps[i].value]);
        else
            ask(rig, steps[i].kind, NULL, steps[i].value, (double)steps[i].value / 4);
    }
    EXPECT(rig->state == AKOUS_FINISHED && sounding_now(rig) == 0, "the script is not over");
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
