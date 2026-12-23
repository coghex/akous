#define _DEFAULT_SOURCE
#include "akous_cards.h"

#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

/* A sound card that is not there. miniaudio works with it as with any other, down to the
 * conversion of rates, but nothing looks for a real one and nothing is played. */
typedef struct {
    AkousCards cards;
    ma_context_config config;
    atomic_int rate, fault, playing;
    /* What it was given, up to its room. */
    float *heard;
    size_t room;
    atomic_size_t count;
} Card;

/* It cannot be started, it stops with an error, or it asks for no more and says nothing. */
enum { NO_FAULT, WONT_START, BREAKS, FALLS_SILENT };

/* A clock that only goes on when a test moves it, so that a slow machine changes nothing.
 * While it is held, the output waits for the time, as in a program that is suspended. */
uint64_t test_clock(void);
void test_clock_move(uint64_t nanoseconds);
void test_clock_hold(int hold);

/* It starts at some time that is not zero. */
static _Atomic uint64_t clock_time = 5000000000;
static atomic_int clock_held;

uint64_t test_clock(void)
{
    return atomic_load(&clock_time);
}

void test_clock_move(uint64_t nanoseconds)
{
    atomic_fetch_add(&clock_time, nanoseconds);
}

void test_clock_hold(int hold)
{
    atomic_store(&clock_held, hold);
}

static uint64_t output_clock(void)
{
    static const struct timespec moment = {0, 1000000};
    while (atomic_load(&clock_held))
        nanosleep(&moment, NULL);
    return test_clock();
}

/* How to look for a sound card without finding any: by miniaudio's null backend alone, which
 * plays to nothing, and which must have been left out. */
const AkousCards *test_no_cards(void);
/* The same with the clock above. */
const AkousCards *test_no_cards_or_time(void);

Card *test_card_create(int rate, int fault, int patience, size_t room);
/* Before it is opened: the output has the clock above. */
void test_card_stop_time(Card *card);
void test_card_destroy(Card *card);
const AkousCards *test_card_cards(const Card *card);
void test_card_change(Card *card, int rate);
void test_card_fault(Card *card, int fault);
/* Whether it has not been closed. */
int test_card_open(Card *card);
/* The frames that it was given so far, at whichever rate it had then. */
size_t test_card_count(Card *card);
const float *test_card_heard(const Card *card);

const AkousCards *test_no_cards(void)
{
    static const ma_backend backends[] = {ma_backend_null};
    static const AkousCards cards = {backends, 1, NULL, 1000, NULL};
    return &cards;
}

const AkousCards *test_no_cards_or_time(void)
{
    static const ma_backend backends[] = {ma_backend_null};
    static const AkousCards cards = {backends, 1, NULL, 1000, output_clock};
    return &cards;
}

static void describe(const Card *card, ma_device_descriptor *descriptor)
{
    descriptor->format = ma_format_f32;
    descriptor->channels = 2;
    descriptor->sampleRate = (ma_uint32)atomic_load(&card->rate);
    ma_channel_map_init_standard(ma_standard_channel_map_default, descriptor->channelMap,
                                 MA_MAX_CHANNELS, 2);
    descriptor->periodSizeInFrames = descriptor->sampleRate / 100;
    descriptor->periodCount = 2;
}

static ma_result open_device(ma_device *device, const ma_device_config *config,
                             ma_device_descriptor *playback, ma_device_descriptor *capture)
{
    Card *card = device->pContext->pUserData;
    (void)config;
    (void)capture;
    describe(card, playback);
    atomic_store(&card->playing, 1);
    return MA_SUCCESS;
}

static ma_result close_device(ma_device *device)
{
    Card *card = device->pContext->pUserData;
    atomic_store(&card->playing, 0);
    return MA_SUCCESS;
}

static ma_result start_device(ma_device *device)
{
    Card *card = device->pContext->pUserData;
    return atomic_load(&card->fault) == WONT_START ? MA_FAILED_TO_START_BACKEND_DEVICE : MA_SUCCESS;
}

/* Ten times as fast as a real one. */
static ma_result play_device(ma_device *device)
{
    static const struct timespec moment = {0, 1000000};
    Card *card = device->pContext->pUserData;
    int rate = atomic_load(&card->rate);
    while (ma_device_get_state(device) == ma_device_state_started) {
        int fault = atomic_load(&card->fault), latest = atomic_load(&card->rate);
        if (fault == BREAKS)
            return MA_IO_ERROR;
        nanosleep(&moment, NULL);
        if (fault == FALLS_SILENT)
            continue;
        if (latest != rate) {
            /* As the backends do it when the system's default output changes. */
            ma_device_descriptor descriptor;
            memset(&descriptor, 0, sizeof(descriptor));
            describe(card, &descriptor);
            if (ma_device_post_init(device, ma_device_type_playback, &descriptor, NULL) != MA_SUCCESS)
                abort();
            rate = latest;
        }
        size_t count = atomic_load(&card->count), frames = (size_t)rate / 100;
        float output[2 * 480];
        ma_device_handle_backend_data_callback(device, output, NULL, (ma_uint32)frames);
        if (count + frames <= card->room)
            memcpy(card->heard + 2 * count, output, 2 * frames * sizeof(float));
        atomic_store(&card->count, count + frames);
    }
    return MA_SUCCESS;
}

static ma_result open_context(ma_context *context, const ma_context_config *config,
                              ma_backend_callbacks *callbacks)
{
    (void)context;
    *callbacks = config->custom;
    return MA_SUCCESS;
}

Card *test_card_create(int rate, int fault, int patience, size_t room)
{
    static const ma_backend backends[] = {ma_backend_custom};
    Card *card = calloc(1, sizeof(*card));
    if (!card)
        abort();
    card->heard = calloc(room, 2 * sizeof(float));
    if (!card->heard)
        abort();
    card->room = room;
    atomic_store(&card->rate, rate);
    atomic_store(&card->fault, fault);
    card->config = ma_context_config_init();
    card->config.pUserData = card;
    card->config.custom.onContextInit = open_context;
    card->config.custom.onDeviceInit = open_device;
    card->config.custom.onDeviceUninit = close_device;
    card->config.custom.onDeviceStart = start_device;
    card->config.custom.onDeviceDataLoop = play_device;
    card->cards = (AkousCards){backends, 1, &card->config, (unsigned)patience, NULL};
    return card;
}

void test_card_stop_time(Card *card)
{
    card->cards.clock = output_clock;
}

void test_card_destroy(Card *card)
{
    free(card->heard);
    free(card);
}

const AkousCards *test_card_cards(const Card *card)
{
    return &card->cards;
}

void test_card_change(Card *card, int rate)
{
    atomic_store(&card->rate, rate);
}

void test_card_fault(Card *card, int fault)
{
    atomic_store(&card->fault, fault);
}

int test_card_open(Card *card)
{
    return atomic_load(&card->playing);
}

size_t test_card_count(Card *card)
{
    return atomic_load(&card->count);
}

const float *test_card_heard(const Card *card)
{
    return card->heard;
}
