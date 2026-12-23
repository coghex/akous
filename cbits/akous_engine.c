#include "akous_engine.h"

#include <stdatomic.h>
#include <string.h>

/* Reports go round in these. A reader is only disturbed if three more come while it reads
 * one, so it never waits for a writer that is held up. */
#define REPORTS 4

typedef struct {
    _Atomic uint64_t carried, state, position, length;
} Entry;

typedef struct {
    uint64_t number;
    int kind;
    AkousPerformance *performance;
    uint64_t frame;
    double level;
    uint64_t time;
} Request;

struct AkousEngine {
    unsigned rate;

    /* The audio thread's own. The current part comes first, and then those that fade. The
     * current one has no performance if music is stopped, or finished and faded out. */
    AkousPart parts[1 + AKOUS_FADING];
    size_t fading;
    int state;
    /* The position is that of a stopped track. */
    uint64_t length, position;
    AkousLine level;

    /* Both queues count what was put in and taken out since the start. */
    Request requests[AKOUS_REQUESTS];
    _Atomic uint64_t sent, taken;
    /* The number of the last request that was taken out. */
    _Atomic uint64_t carried;
    AkousPerformance *returned[AKOUS_PERFORMANCES];
    _Atomic uint64_t given, collected;

    Entry reports[REPORTS];
    _Atomic uint64_t reported;
};

size_t akous_engine_size(void)
{
    return sizeof(AkousEngine);
}

size_t akous_engine_limit(void)
{
    return AKOUS_PERFORMANCES;
}

void akous_engine_prepare(AkousEngine *engine, unsigned rate)
{
    memset(engine, 0, sizeof(*engine));
    engine->rate = rate;
    engine->state = AKOUS_NO_TRACK;
    engine->level = akous_line(rate, 1.0);
    atomic_init(&engine->sent, 0);
    atomic_init(&engine->taken, 0);
    atomic_init(&engine->carried, 0);
    atomic_init(&engine->given, 0);
    atomic_init(&engine->collected, 0);
    for (size_t i = 0; i < REPORTS; ++i) {
        Entry *entry = &engine->reports[i];
        atomic_init(&entry->carried, 0);
        atomic_init(&entry->state, AKOUS_NO_TRACK);
        atomic_init(&entry->position, 0);
        atomic_init(&entry->length, 0);
    }
    atomic_init(&engine->reported, 0);
}

int akous_engine_send(AkousEngine *engine, uint64_t number, int kind,
                      AkousPerformance *performance, uint64_t frame, double level,
                      uint64_t time)
{
    uint64_t sent = atomic_load_explicit(&engine->sent, memory_order_relaxed);
    if (sent - atomic_load_explicit(&engine->taken, memory_order_acquire) == AKOUS_REQUESTS)
        return 0;
    engine->requests[sent % AKOUS_REQUESTS] = (Request){number, kind, performance, frame, level, time};
    atomic_store_explicit(&engine->sent, sent + 1, memory_order_release);
    return 1;
}

AkousPerformance *akous_engine_collect(AkousEngine *engine)
{
    uint64_t collected = atomic_load_explicit(&engine->collected, memory_order_relaxed);
    if (collected == atomic_load_explicit(&engine->given, memory_order_acquire))
        return NULL;
    AkousPerformance *performance = engine->returned[collected % AKOUS_PERFORMANCES];
    atomic_store_explicit(&engine->collected, collected + 1, memory_order_release);
    return performance;
}

/* There is always room, because the sender sends no more performances than fit. */
static void give_back(AkousEngine *engine, AkousPerformance *performance)
{
    uint64_t given = atomic_load_explicit(&engine->given, memory_order_relaxed);
    engine->returned[given % AKOUS_PERFORMANCES] = performance;
    atomic_store_explicit(&engine->given, given + 1, memory_order_release);
}

uint64_t akous_engine_carried(const AkousEngine *engine)
{
    return atomic_load_explicit(&engine->carried, memory_order_acquire);
}

/* Each value is stored after the number of the report before, and loaded before the number
 * is looked at again. So a reader that finds a value of a later report also finds that
 * report's number, or the one before it. */
static void report(AkousEngine *engine)
{
    uint64_t number = atomic_load_explicit(&engine->reported, memory_order_relaxed) + 1;
    Entry *entry = &engine->reports[number % REPORTS];
    uint64_t position = engine->length;
    if (engine->state == AKOUS_STOPPED)
        position = engine->position;
    else if (engine->state == AKOUS_PLAYING || engine->state == AKOUS_PAUSED)
        position = akous_position(engine->parts[0].performance);
    atomic_store_explicit(&entry->carried, akous_engine_carried(engine), memory_order_release);
    atomic_store_explicit(&entry->state, (uint64_t)engine->state, memory_order_release);
    atomic_store_explicit(&entry->position, position, memory_order_release);
    atomic_store_explicit(&entry->length, engine->length, memory_order_release);
    atomic_store_explicit(&engine->reported, number, memory_order_release);
}

void akous_engine_report(const AkousEngine *engine, AkousReport *found)
{
    uint64_t number = atomic_load_explicit(&engine->reported, memory_order_acquire);
    for (;;) {
        const Entry *entry = &engine->reports[number % REPORTS];
        found->carried = atomic_load_explicit(&entry->carried, memory_order_acquire);
        found->state = atomic_load_explicit(&entry->state, memory_order_acquire);
        found->position = atomic_load_explicit(&entry->position, memory_order_acquire);
        found->length = atomic_load_explicit(&entry->length, memory_order_acquire);
        uint64_t latest = atomic_load_explicit(&engine->reported, memory_order_acquire);
        if (latest - number < REPORTS - 1) {
            found->number = number;
            return;
        }
        number = latest;
    }
}

static int faded(const AkousPart *part)
{
    return part->gain.to == 0.0 && akous_line_over(&part->gain);
}

/* Give back what has faded out, which makes room for more. */
static void clear_faded(AkousEngine *engine)
{
    AkousPart *current = &engine->parts[0];
    if (current->performance && faded(current)) {
        give_back(engine, current->performance);
        current->performance = NULL;
    }
    size_t kept = 0;
    for (size_t i = 1; i <= engine->fading; ++i) {
        if (faded(&engine->parts[i]))
            give_back(engine, engine->parts[i].performance);
        else
            engine->parts[1 + kept++] = engine->parts[i];
    }
    engine->fading = kept;
}

/* The track is at its end. What sounds fades out, but stays the current one. */
static void finish(AkousEngine *engine)
{
    if (engine->state != AKOUS_FINISHED)
        akous_line_go(&engine->parts[0].gain, 0.0);
    engine->state = AKOUS_FINISHED;
}

/* Make way for another current performance, or for none. If this one fades already, it goes
 * on with that. */
static void replace(AkousEngine *engine, AkousPerformance *performance)
{
    AkousPart *current = &engine->parts[0];
    if (current->performance) {
        if (engine->state != AKOUS_FINISHED)
            akous_line_go(&current->gain, 0.0);
        engine->parts[1 + engine->fading++] = *current;
    }
    *current = (AkousPart){performance, akous_line(engine->rate, 1.0)};
}

/* Go on with a performance that waits, in place of what there was. Without one the track
 * has no length, and is over. */
static void start(AkousEngine *engine, AkousPerformance *performance)
{
    replace(engine, performance);
    engine->state = performance ? AKOUS_PLAYING : AKOUS_FINISHED;
    if (performance)
        akous_resume(performance);
}

static int ends(const AkousEngine *engine, const Request *request)
{
    return request->frame >= engine->length;
}

static void seek(AkousEngine *engine, const Request *request)
{
    if (engine->state == AKOUS_NO_TRACK)
        return;
    if (engine->state == AKOUS_STOPPED)
        engine->position = ends(engine, request) ? engine->length : request->frame;
    else if (ends(engine, request))
        finish(engine);
    else if (engine->state == AKOUS_PAUSED)
        replace(engine, request->performance);
    else
        start(engine, request->performance);
}

/* Whether a request makes one more performance fade besides the current one. */
static int needs_room(const AkousEngine *engine, const Request *request)
{
    int replaces = request->kind == AKOUS_PLAY || request->kind == AKOUS_STOP
        || (request->kind == AKOUS_SEEK && !ends(engine, request));
    return replaces && engine->parts[0].performance;
}

static void carry_out(AkousEngine *engine, const Request *request)
{
    switch (request->kind) {
    case AKOUS_PLAY:
        start(engine, request->performance);
        engine->length = request->frame;
        break;
    case AKOUS_PAUSE:
        if (engine->state == AKOUS_PLAYING) {
            engine->state = AKOUS_PAUSED;
            akous_pause(engine->parts[0].performance);
        }
        break;
    case AKOUS_RESUME:
        if (engine->state == AKOUS_PAUSED) {
            engine->state = AKOUS_PLAYING;
            akous_resume(engine->parts[0].performance);
        } else if (engine->state == AKOUS_STOPPED) {
            start(engine, request->performance);
        }
        break;
    case AKOUS_STOP:
        if (engine->state != AKOUS_NO_TRACK) {
            replace(engine, NULL);
            engine->state = AKOUS_STOPPED;
            engine->position = 0;
        }
        break;
    case AKOUS_SEEK:
        seek(engine, request);
        break;
    case AKOUS_SET_LEVEL:
        akous_line_go(&engine->level, request->level);
        break;
    default:
        break;
    }
}

static void take_requests(AkousEngine *engine, uint64_t time)
{
    uint64_t taken = atomic_load_explicit(&engine->taken, memory_order_relaxed);
    uint64_t sent = atomic_load_explicit(&engine->sent, memory_order_acquire);
    for (; taken != sent; ++taken) {
        const Request *request = &engine->requests[taken % AKOUS_REQUESTS];
        if (request->time > time
            || (engine->fading == AKOUS_FADING && needs_room(engine, request)))
            break;
        carry_out(engine, request);
        atomic_store_explicit(&engine->carried, request->number, memory_order_release);
        atomic_store_explicit(&engine->taken, taken + 1, memory_order_release);
    }
}

void akous_engine_render(AkousEngine *engine, size_t frames, float *output)
{
    akous_engine_render_at(engine, UINT64_MAX, frames, output);
}

void akous_engine_render_at(AkousEngine *engine, uint64_t time, size_t frames, float *output)
{
    take_requests(engine, time);
    while (frames) {
        size_t count = frames;
        int playing = engine->state == AKOUS_PLAYING;
        if (playing) {
            uint64_t left = engine->length - akous_position(engine->parts[0].performance);
            if (left < count)
                count = (size_t)left;
        }
        int none = !engine->parts[0].performance;
        akous_block(engine->parts + none, 1 + engine->fading - (size_t)none, &engine->level,
                    NULL, count, output);
        output += 2 * count;
        frames -= count;
        if (playing && akous_position(engine->parts[0].performance) == engine->length)
            finish(engine);
    }
    /* In this order, so that the report is out before anything that it lets go of is. */
    report(engine);
    clear_faded(engine);
}

uint64_t akous_engine_idle_until(const AkousEngine *engine)
{
    uint64_t taken = atomic_load_explicit(&engine->taken, memory_order_relaxed);
    int fades = engine->fading
        || (engine->state == AKOUS_FINISHED && engine->parts[0].performance);
    if (engine->state == AKOUS_PLAYING || fades)
        return 0;
    if (taken == atomic_load_explicit(&engine->sent, memory_order_acquire))
        return UINT64_MAX;
    return engine->requests[taken % AKOUS_REQUESTS].time;
}
