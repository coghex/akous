#include "orchestra.h"

#include <math.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

char problem[400];

void fail(const char *format, ...)
{
    va_list values;
    if (problem[0])
        return;
    va_start(values, format);
    vsnprintf(problem, sizeof(problem), format, values);
    va_end(values);
}

void *obtain(size_t size)
{
    void *memory = calloc(1, size ? size : 1);
    if (!memory)
        abort();
    return memory;
}

uint64_t draw(uint64_t *seed, uint64_t limit)
{
    uint64_t z = *seed += UINT64_C(0x9e3779b97f4a7c15);
    z = (z ^ (z >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
    z = (z ^ (z >> 27)) * UINT64_C(0x94d049bb133111eb);
    return (z ^ (z >> 31)) % limit;
}

/* Instruments 1 and 7 cut each other, and so do 2 and 3. A note of 7 below key 60 has no
 * source. Instrument 6 ends at once when it is released. The plain ones are all sines, for
 * the tables of other waveforms take most of the time to prepare a score. */
#define ALL {0, 127}
static const Patch plain_patches[] = {
    {0, -1, 0, {30, 100, 0.6, 90}, 700, 1.5, 0.5, 0, 0, 0.7, -0.3, 0, {{0}}},
    {0, -1, 2, {5, 0, 1, 60}, 0, 0, 0, 0, 0.2, 0.5, 0, 0, {{0}}},
    {0, -1, 3, {0, 300, 0.3, 120}, 0, 0, 0, 0, 0, 0.8, 0.5, 0, {{0}}},
    {-1, -1, 3, {0, 0, 1, 130}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, ALL, ALL, 2, 1, RATE, {700}, {0}, 0}}},
    {-1, -1, 0, {10, 0, 1, 80}, 0, 0, 0, 900, 0, 1, 0.1, 1,
     {{62, 1, ALL, ALL, 1, 1, 6000, {500}, {0}, 0}}},
    {-1, -1, 0, {0, 50, 0.8, 130}, 1200, 0, 0, 0, 0.1, 1, 0, 1,
     {{64, 1, ALL, ALL, 1, 1, 9000, {420}, {100, 400, 50}, 0}}},
    {0, -1, 0, {0, 0, 1, 0}, 0, 0, 0, 0, 0, 0.6, 0, 0, {{0}}},
    {-1, -1, 2, {0, 0, 1, 40}, 0, 0, 0, 0, 0, 1, -0.6, 1,
     {{60, 0, {60, 127}, ALL, 1, 1, RATE, {333}, {0}, 0}}},
};
static const Patch rich_patches[] = {
    {1, 1, 0, {30, 100, 0.6, 90}, 700, 1.5, 0.5, 0, 0, 0.7, -0.3, 0, {{0}}},
    {0, -1, 2, {5, 0, 1, 60}, 0, 0, 0, 0, 0.2, 0.5, 0, 0, {{0}}},
    {-1, 0, 3, {0, 300, 0.3, 120}, 0, 0, 0, 1100, 0, 0.8, 0.5, 0, {{0}}},
    {-1, -1, 3, {0, 0, 1, 130}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, ALL, ALL, 2, 3, RATE, {700, 150, 400}, {0}, 0}}},
    {-1, -1, 0, {10, 0, 1, 80}, 0, 0, 0, 900, 0, 1, 0.1, 2,
     {{62, 1, ALL, {0, 90}, 1, 3, 6000, {500, 90, 260}, {0}, 0},
      {62, 1, {50, 64}, {40, 127}, 2, 2, RATE, {300, 640}, {0}, 0}}},
    {-1, -1, 0, {0, 50, 0.8, 130}, 1200, 0, 0, 0, 0.1, 1, 0, 1,
     {{64, 1, ALL, ALL, 2, 3, 9000, {420, 500, 450}, {100, 400, 50}, 0}}},
    {0, -1, 0, {0, 0, 1, 0}, 0, 0, 0, 0, 0, 0.6, 0, 1,
     {{60, 0, ALL, ALL, 1, 2, RATE, {200, 100}, {0}, 0}}},
    {-1, -1, 2, {0, 0, 1, 40}, 0, 0, 0, 0, 0, 1, -0.6, 1,
     {{60, 0, {60, 127}, ALL, 1, 2, RATE, {333, 50}, {0}, 0}}},
};
const Orchestra plain = {plain_patches, 8}, rich = {rich_patches, 8};

void add_item(Score *score, Item item)
{
    if (score->count == score->room) {
        score->room = 2 * score->room + 16;
        score->items = realloc(score->items, score->room * sizeof(Item));
        if (!score->items)
            abort();
    }
    score->items[score->count++] = item;
}

void add_note(Score *score, uint64_t start, uint64_t off, size_t instrument,
              unsigned key, unsigned velocity)
{
    size_t note = score->count;
    add_item(score, (Item){start, instrument, note, 1, key, velocity});
    if (off != NEVER)
        add_item(score, (Item){off, instrument, note, 0, key, 0});
}

void add_move(Score *score, uint64_t frame, size_t instrument, int setting, double value)
{
    score->moves[score->move_count++] = (Move){frame, instrument, setting, value};
}

void sort_score(Score *score)
{
    for (size_t i = 1; i < score->count; ++i) {
        Item item = score->items[i];
        size_t j = i;
        for (; j && score->items[j - 1].frame > item.frame; --j)
            score->items[j] = score->items[j - 1];
        score->items[j] = item;
    }
    for (size_t i = 1; i < score->move_count; ++i) {
        Move move = score->moves[i];
        size_t j = i;
        for (; j && score->moves[j - 1].frame > move.frame; --j)
            score->moves[j] = score->moves[j - 1];
        score->moves[j] = move;
    }
}

void free_score(Score *score)
{
    free(score->items);
}

static int covers(const Recorded *sample, unsigned key, unsigned velocity)
{
    return key >= sample->keys[0] && key <= sample->keys[1]
        && velocity >= sample->velocities[0] && velocity <= sample->velocities[1];
}

int has_a_source(const Patch *patch, unsigned key, unsigned velocity)
{
    int any = patch->waveform >= 0 || patch->noise >= 0;
    for (size_t s = 0; s < patch->sample_count; ++s)
        any = any || covers(&patch->samples[s], key, velocity);
    return any;
}

/* Whether something in a note could still sound after some frames. */
static int could_sound(const Patch *patch, const Score *score, size_t item, uint64_t age)
{
    const Item *note = &score->items[item];
    if (patch->waveform >= 0 || patch->noise >= 0)
        return 1;
    for (size_t s = 0; s < patch->sample_count; ++s) {
        const Recorded *sample = &patch->samples[s];
        if (!covers(sample, note->key, note->velocity))
            continue;
        if (sample->loop[1])
            return 1;
        size_t earlier = 0;
        for (size_t i = 0; i < item; ++i) {
            const Item *other = &score->items[i];
            earlier += other->on && other->instrument == note->instrument
                && other->key == note->key && covers(sample, other->key, other->velocity);
        }
        double speed = sample->follow ? exp2(((double)note->key - sample->key) / 12.0) : 1.0;
        for (size_t lane = 0; lane < sample->lanes; ++lane) {
            double length = sample->lengths[(earlier + lane) % sample->takes];
            if ((double)age < length * RATE / sample->rate / speed)
                return 1;
        }
    }
    return 0;
}

int comes_back(const Orchestra *orchestra, const Score *score, size_t item, uint64_t frame)
{
    const Item *note = &score->items[item];
    const Patch *patch = &orchestra->patches[note->instrument];
    if (!note->on || !has_a_source(patch, note->key, note->velocity) || note->frame >= frame)
        return 0;
    for (size_t i = item + 1; i < score->count && score->items[i].frame <= frame; ++i) {
        const Item *later = &score->items[i];
        const Patch *other = &orchestra->patches[later->instrument];
        if (!later->on && later->note == note->note)
            return 0;
        if (later->on && patch->cut_group && other->cut_group == patch->cut_group
            && has_a_source(other, later->key, later->velocity))
            return 0;
    }
    return could_sound(patch, score, item, frame - note->frame);
}

static void check(int ready)
{
    if (!ready)
        abort();
}

static void set_instrument(AkousInstruments *set, size_t index, const Patch *patch)
{
    check(akous_instrument(set, index, patch->waveform >= 0, patch->noise >= 0,
                           patch->sample_count, patch->formant > 0, patch->cut_group,
                           patch->drive, patch->level, patch->pan));
    if (patch->waveform >= 0)
        check(akous_oscillator(set, index, 0, patch->waveform, 8, 3, 0.8, 0.2));
    if (patch->noise >= 0)
        akous_noise(set, index, 0, patch->noise, 0.4);
    if (patch->formant > 0)
        akous_formant(set, index, 0, patch->formant, 4, 1.5);
    akous_envelope(set, index, 0, patch->envelope[0], patch->envelope[1],
                   patch->envelope[2], patch->envelope[3]);
    if (patch->cutoff > 0) {
        akous_envelope(set, index, 1, 40, 200, 0.2, 70);
        akous_filter(set, index, patch->cutoff, 0.4, patch->envelope_octaves,
                     patch->velocity_octaves);
    }
    for (size_t s = 0; s < patch->sample_count; ++s) {
        const Recorded *sample = &patch->samples[s];
        check(akous_sample(set, index, s, sample->key, sample->follow,
                           sample->keys[0], sample->keys[1], sample->velocities[0],
                           sample->velocities[1], 1, sample->lanes, sample->takes));
        for (size_t lane = 0; lane < sample->lanes; ++lane)
            akous_lane(set, index, s, lane, lane ? 0.7 : -0.4 * (sample->lanes > 1));
        for (size_t t = 0; t < sample->takes; ++t) {
            float *audio = obtain(sample->lengths[t] * sizeof(float));
            uint64_t seed = 100 * index + 10 * s + t;
            for (size_t i = 0; i < sample->lengths[t]; ++i)
                audio[i] = sample->constant != 0.0f ? sample->constant
                    : 0.2f + 0.3f * (float)sin((double)i * (0.05 + 0.03 * (double)t))
                      + (float)draw(&seed, 1000) / 5000.0f;
            check(akous_take(set, index, s, t, sample->rate, audio, sample->lengths[t],
                             sample->loop[0], sample->loop[1], sample->loop[2]));
            free(audio);
        }
    }
}

AkousMaterial *prepare(const Orchestra *orchestra, const Score *score, int mix)
{
    return prepare_at(orchestra, score, mix, RATE);
}

AkousMaterial *prepare_at(const Orchestra *orchestra, const Score *score, int mix, unsigned rate)
{
    AkousMaterial *material = akous_material_create(rate, 7, orchestra->count, 2, score->count,
                                                    score->move_count);
    check(material != NULL);
    for (size_t i = 0; i < orchestra->count; ++i)
        set_instrument(akous_material_instruments(material), i, &orchestra->patches[i]);
    /* The note-on of each number, or zero. */
    size_t numbers = 0;
    for (size_t i = 0; i < score->count; ++i)
        numbers = score->items[i].note >= numbers ? score->items[i].note + 1 : numbers;
    uint64_t *ids = obtain(numbers * sizeof(uint64_t));
    for (size_t i = 0; i < score->count; ++i) {
        const Item *item = &score->items[i];
        if (item->on)
            ids[item->note] = i + 1;
        akous_event(material, i, item->frame, item->instrument, ids[item->note], item->on,
                    item->key, item->velocity);
    }
    free(ids);
    for (size_t i = 0; i < score->move_count; ++i)
        akous_change(material, i, score->moves[i].frame, score->moves[i].instrument,
                     score->moves[i].setting, score->moves[i].value);
    if (mix >= MIXED) {
        for (size_t i = 0; i < orchestra->count; ++i)
            akous_join_group(material, i, i % 3);
        akous_group_drive(material, 0, 0.3);
        akous_group_compressor(material, 0, -24, 4, 40, 2000);
        akous_group_reverb(material, 0, 0.35, 1.5);
        akous_group_reverb(material, 1, 0.6, 0.2);
        akous_music_compressor(material, -18, 4, 80, 2000);
        akous_music_softener(material, 3000);
        akous_music_levels(material, 0.3, mix == MIXED ? 1 : 4,
                           mix == MIXED ? 0.5 : mix == LOUD ? 0.4 : 0.7);
    } else if (mix == FULL) {
        akous_music_levels(material, 0, 1, 1);
    } else {
        /* Exact, and far from the ceiling. */
        akous_music_levels(material, 0, 0.03125, 1);
    }
    check(akous_prepare(material));
    return material;
}

Playing begin(const AkousMaterial *material, size_t voices, uint64_t frame, int playing)
{
    Playing made = {akous_performance_create(material, voices, frame, playing),
                    akous_effects_create(RATE, 0, 1, 0, 0, 1), 0};
    check(made.performance && made.effects && akous_effects_prepare(made.effects));
    return made;
}

void end(Playing *playing)
{
    akous_performance_destroy(playing->performance);
    akous_effects_destroy(playing->effects);
}

float *next(Playing *playing, size_t frames)
{
    float *output = obtain(2 * frames * sizeof(float));
    playing->clamped |= akous_render(playing->performance, playing->effects, frames, output);
    return output;
}

void skip(Playing *playing, size_t frames)
{
    free(next(playing, frames));
}
