/* For what POSIX adds to C11, and for miniaudio. */
#define _DEFAULT_SOURCE
#define MINIAUDIO_IMPLEMENTATION
#include "akous_cards.h"

#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

#define SECOND UINT64_C(1000000000)
/* How often the thread looks at the clock, or at the sound card. */
#define NAP (SECOND / 100)
#define BLOCK 512

struct AkousOutput {
    unsigned rate, patience;
    uint64_t (*clock)(void);
    /* When it was started. Its thread may only come to run later. */
    uint64_t begun;
    /* Whether the device is open. Only the thread changes it once that runs. */
    int card;
    ma_device device;
    _Atomic(AkousEngine *) engine;
    /* When the sound card last asked for frames. */
    _Atomic uint64_t asked;

    pthread_t thread;
    int started;
    atomic_int closing;
    float unheard[2 * BLOCK];

    /* The text does not change once it is there. */
    atomic_int has_problem;
    char problem[200];
};

size_t akous_output_size(void)
{
    return sizeof(AkousOutput);
}

/* In nanoseconds. It stands still while the computer sleeps, as a sound card does. */
uint64_t akous_now(void)
{
    struct timespec time;
#ifdef __APPLE__
    clock_gettime(CLOCK_UPTIME_RAW, &time);
#else
    clock_gettime(CLOCK_MONOTONIC, &time);
#endif
    return (uint64_t)time.tv_sec * SECOND + (uint64_t)time.tv_nsec;
}

static void nap(void)
{
    struct timespec time = {0, (long)NAP};
    nanosleep(&time, NULL);
}

static void set_problem(AkousOutput *output, const char *what, const char *why)
{
    snprintf(output->problem, sizeof(output->problem), "%s: %s", what, why);
    atomic_store_explicit(&output->has_problem, 1, memory_order_release);
}

/* On the audio thread. miniaudio has filled the frames with silence. */
static void ask(ma_device *device, void *frames, const void *input, ma_uint32 count)
{
    AkousOutput *output = device->pUserData;
    AkousEngine *engine = atomic_load_explicit(&output->engine, memory_order_acquire);
    (void)input;
    if (engine)
        akous_engine_render(engine, count, frames);
    atomic_store_explicit(&output->asked, output->clock(), memory_order_release);
}

static ma_result open_card(AkousOutput *output, const AkousCards *cards)
{
    ma_device_config config = ma_device_config_init(ma_device_type_playback);
    config.playback.format = ma_format_f32;
    config.playback.channels = 2;
    /* The sound card's own. */
    config.sampleRate = 0;
    config.dataCallback = ask;
    config.pUserData = output;
    /* The engine works in blocks of any size, keeps clear of subnormal numbers by itself, and
     * never goes beyond full scale. */
    config.noFixedSizedCallback = MA_TRUE;
    config.noDisableDenormals = MA_TRUE;
    config.noClip = MA_TRUE;
    ma_result result = ma_device_init_ex(cards->backends, cards->count, cards->config, &config,
                                         &output->device);
    if (result != MA_SUCCESS)
        return result;
    result = ma_device_start(&output->device);
    if (result != MA_SUCCESS)
        ma_device_uninit(&output->device);
    return result;
}

void akous_output_open(AkousOutput *output, int wanted, const AkousCards *cards)
{
#ifdef __APPLE__
    static const ma_backend backends[] = {ma_backend_coreaudio};
#else
    static const ma_backend backends[] = {ma_backend_pulseaudio, ma_backend_alsa};
#endif
    /* Long enough for a change to another sound card, which can take seconds. */
    static const AkousCards usual = {backends, sizeof(backends) / sizeof(backends[0]), NULL, 5000, NULL};
    memset(output, 0, sizeof(*output));
    atomic_init(&output->engine, NULL);
    output->clock = cards && cards->clock ? cards->clock : akous_now;
    atomic_init(&output->asked, output->clock());
    atomic_init(&output->closing, 0);
    atomic_init(&output->has_problem, 0);
    output->rate = AKOUS_SILENT_RATE;
    if (!wanted)
        return;
    if (!cards)
        cards = &usual;
    ma_result result = open_card(output, cards);
    if (result == MA_SUCCESS) {
        output->card = 1;
        output->rate = output->device.sampleRate;
        output->patience = cards->patience;
    } else {
        set_problem(output, "no sound card could be opened", ma_result_description(result));
    }
}

unsigned akous_output_rate(const AkousOutput *output)
{
    return output->rate;
}

const char *akous_output_problem(const AkousOutput *output)
{
    return atomic_load_explicit(&output->has_problem, memory_order_acquire) ? output->problem
                                                                            : NULL;
}

static int closing(const AkousOutput *output)
{
    return atomic_load_explicit(&output->closing, memory_order_acquire);
}

/* Return when the sound card has gone, or the output closes. miniaudio stops a device that
 * fails, but on some systems it says nothing when the last one is taken away, and the
 * device only asks for no more. Naps are counted rather than the time, for after a sleep of
 * the computer the sound card needs a moment too. */
static void watch_card(AkousOutput *output)
{
    uint64_t asked = 0;
    for (unsigned naps = 0; !closing(output); ++naps) {
        uint64_t latest = atomic_load_explicit(&output->asked, memory_order_acquire);
        if (latest != asked)
            naps = 0;
        asked = latest;
        if (ma_device_get_state(&output->device) != ma_device_state_started
            || naps * (NAP / 1000000) > output->patience)
            return;
        nap();
    }
}

/* The first frame that is not before a time, at a rate and from a start. */
static uint64_t frame_at(uint64_t time, uint64_t start, uint64_t rate)
{
    uint64_t elapsed = time > start ? time - start : 0;
    return elapsed / SECOND * rate + (elapsed % SECOND * rate + SECOND - 1) / SECOND;
}

/* Ask for frames as the time for them comes, from a time on. It may be long after that time,
 * when a sound card has gone, the machine is busy or the program was suspended. Music that
 * played then goes on by all of it, and a request only counts from when it was made. */
static void keep_time(AkousOutput *output, uint64_t start)
{
    AkousEngine *engine = atomic_load_explicit(&output->engine, memory_order_acquire);
    uint64_t rate = output->rate, done = 0;
    while (!closing(output)) {
        uint64_t due = frame_at(output->clock(), start, rate);
        while (done < due && !closing(output)) {
            /* Or a long time without music would take long to make up for. */
            uint64_t next = frame_at(akous_engine_idle_until(engine), start, rate);
            if (next > done) {
                done = next < due ? next : due;
                continue;
            }
            size_t count = due - done < BLOCK ? (size_t)(due - done) : BLOCK;
            uint64_t time = start + done / rate * SECOND + done % rate * SECOND / rate;
            akous_engine_render_at(engine, time, count, output->unheard);
            done += count;
        }
        nap();
    }
}

static void *run(void *argument)
{
    AkousOutput *output = argument;
    uint64_t start = output->begun;
    if (output->card) {
        watch_card(output);
        if (closing(output))
            return NULL;
        ma_device_uninit(&output->device);
        output->card = 0;
        set_problem(output, "the sound card has gone", "there is no other");
        start = atomic_load_explicit(&output->asked, memory_order_acquire);
    }
    keep_time(output, start);
    return NULL;
}

int akous_output_start(AkousOutput *output, AkousEngine *engine)
{
    sigset_t all, before;
    output->begun = output->clock();
    atomic_store_explicit(&output->engine, engine, memory_order_release);
    /* Signals are for the program's own threads. */
    sigfillset(&all);
    pthread_sigmask(SIG_SETMASK, &all, &before);
    output->started = pthread_create(&output->thread, NULL, run, output) == 0;
    pthread_sigmask(SIG_SETMASK, &before, NULL);
    return output->started;
}

void akous_output_close(AkousOutput *output)
{
    atomic_store_explicit(&output->closing, 1, memory_order_release);
    if (output->started)
        pthread_join(output->thread, NULL);
    output->started = 0;
    if (output->card)
        ma_device_uninit(&output->device);
    output->card = 0;
}
