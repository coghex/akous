#include "orchestra.h"

#include <math.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Checks of performances that start anywhere, pause and resume. They work on the core
 * directly, and need nothing else, so that they can also be built with the sanitizers
 * of a C compiler. */

/* The name of a check, counted from zero, or null after the last. */
const char *test_place_name(size_t index);
/* Runs a check. Gives what went wrong first, or null if nothing did. */
const char *test_place(size_t index);
/* The rendering that Places.hs describes, by a performance made paused at its start. */
int test_place_render(size_t frames, float *output);

/* Bit for bit. Frees both. */
static int same(float *actual, float *expected, size_t frames, const char *format, ...)
{
    char what[200];
    va_list values;
    va_start(values, format);
    vsnprintf(what, sizeof(what), format, values);
    va_end(values);
    int equal = 1;
    for (size_t i = 0; equal && i < 2 * frames; ++i) {
        equal = memcmp(&actual[i], &expected[i], sizeof(float)) == 0;
        EXPECT(equal, "%s: frame %zu is %.9g and should be %.9g", what, i / 2, actual[i],
               expected[i]);
    }
    free(actual);
    free(expected);
    return equal;
}

static int silent(const float *output, size_t frames)
{
    for (size_t i = 0; i < 2 * frames; ++i) {
        if (output[i] != 0.0f)
            return 0;
    }
    return 1;
}

/* Longer than any release or cut. */
#define TAIL 200
#define VOICES 64
/* The frames of a note's opening, and those of a move, rounded up. */
#define OPENING 205
#define MOVE 401

static Score random_score(const Orchestra *orchestra, uint64_t *seed, size_t notes,
                          uint64_t span, size_t moves)
{
    static const unsigned keys[] = {58, 60, 62, 65};
    Score score = {0};
    for (size_t i = 0; i < notes; ++i) {
        uint64_t start = 20 + draw(seed, span);
        uint64_t off = draw(seed, 6) ? start + draw(seed, 1200) : NEVER;
        size_t instrument = draw(seed, orchestra->count);
        unsigned key = keys[draw(seed, 4)];
        add_note(&score, start, off, instrument, key, 1 + (unsigned)draw(seed, 127));
    }
    for (size_t i = 0; i < moves; ++i) {
        uint64_t frame = draw(seed, span);
        switch (draw(seed, 4)) {
        case 0: add_move(&score, frame, 0, AKOUS_CUTOFF, 100.0 + (double)draw(seed, 2000)); break;
        case 1: add_move(&score, frame, 5, AKOUS_CUTOFF, 100.0 + (double)draw(seed, 2000)); break;
        case 2: add_move(&score, frame, 1, AKOUS_LEVEL, (double)draw(seed, 11) / 10); break;
        default: add_move(&score, frame, 4, AKOUS_LEVEL, (double)draw(seed, 11) / 10);
        }
    }
    sort_score(&score);
    return score;
}

/* The score written by hand for a performance that starts at a place. */
static Score by_hand_from(const Orchestra *orchestra, const Score *score, uint64_t place)
{
    Score hand = {0};
    char *there = obtain(score->count);
    for (size_t i = 0; i < score->count; ++i) {
        Item item = score->items[i];
        if (comes_back(orchestra, score, i, place)) {
            there[item.note] = 1;
            item.frame = 0;
            add_item(&hand, item);
        }
    }
    for (size_t i = 0; i < score->count; ++i) {
        Item item = score->items[i];
        if (item.frame < place)
            continue;
        if (item.on)
            there[item.note] = 1;
        if (there[item.note]) {
            item.frame -= place;
            add_item(&hand, item);
        }
    }
    free(there);
    return hand;
}

/* The score written by hand for a performance that pauses at a place. A note that comes
 * back has a number of its own. */
static Score by_hand_across(const Orchestra *orchestra, const Score *score, uint64_t place,
                            uint64_t wait)
{
    Score hand = {0};
    size_t numbers = score->count;
    /* What a note-off after the pause ends: nothing, the note, or the one that came back. */
    char *there = obtain(numbers);
    size_t i = 0;
    for (; i < score->count && score->items[i].frame < place; ++i)
        add_item(&hand, score->items[i]);
    size_t before = i;
    for (i = 0; i < before; ++i) {
        Item item = score->items[i];
        int ended = 0;
        for (size_t j = i + 1; j < before; ++j)
            ended = ended || (!score->items[j].on && score->items[j].note == item.note);
        if (item.on && !ended) {
            item.on = 0;
            item.frame = place;
            add_item(&hand, item);
        }
    }
    for (i = 0; i < before; ++i) {
        Item item = score->items[i];
        if (comes_back(orchestra, score, i, place)) {
            there[item.note] = 2;
            item.note += numbers;
            item.frame = place + wait;
            add_item(&hand, item);
        }
    }
    for (i = before; i < score->count; ++i) {
        Item item = score->items[i];
        if (item.on)
            there[item.note] = 1;
        if (!there[item.note])
            continue;
        item.note += there[item.note] == 2 ? numbers : 0;
        item.frame += wait;
        add_item(&hand, item);
    }
    free(there);
    return hand;
}

/* Places before the first note, after the last event, and at, just before and just after each
 * event, which are also the frames of the cuts. */
static uint64_t place_of(const Score *score, size_t index)
{
    uint64_t last = score->items[score->count - 1].frame;
    const uint64_t others[] = {0, 1, last + 2, last + 300};
    if (index < 4)
        return others[index];
    return score->items[(index - 4) / 3].frame + (index - 4) % 3 - 1;
}

static size_t places_of(const Score *score)
{
    return 4 + 3 * score->count;
}

static void check_start_by_hand(void)
{
    uint64_t seed = 1;
    for (int round = 0; round < 6; ++round) {
        Score score = random_score(&plain, &seed, 24, 2500, 0);
        AkousMaterial *material = prepare(&plain, &score, BARE);
        for (size_t p = 0; p < places_of(&score); ++p) {
            uint64_t place = place_of(&score, p);
            Score hand = by_hand_from(&plain, &score, place);
            AkousMaterial *written = prepare(&plain, &hand, BARE);
            Playing here = begin(material, VOICES, place, 1), there = begin(written, VOICES, 0, 1);
            EXPECT(akous_position(here.performance) == place, "a wrong place");
            same(next(&here, 700), next(&there, 700), 700, "round %d from %llu", round,
                 (unsigned long long)place);
            EXPECT(akous_position(here.performance) == place + 700, "a wrong place after 700");
            EXPECT(!here.clamped, "clamped");
            end(&here);
            end(&there);
            akous_material_destroy(written);
            free_score(&hand);
        }
        akous_material_destroy(material);
        free_score(&score);
    }
}

static void pause_by_hand(int mix, uint64_t seed, size_t step)
{
    static const uint64_t waits[] = {1, 30, 1500};
    for (int round = 0; round < 3; ++round) {
        Score score = random_score(&plain, &seed, 20, 1500, 0);
        AkousMaterial *material = prepare(&plain, &score, mix);
        for (size_t p = (size_t)round % step; p < places_of(&score); p += step) {
            /* So that each kind of place meets each wait. */
            size_t turn = p / step + p / step / 3 + (size_t)round;
            uint64_t place = place_of(&score, p), wait = waits[turn % 3];
            Score hand = by_hand_across(&plain, &score, place, wait);
            AkousMaterial *written = prepare(&plain, &hand, mix);
            Playing here = begin(material, VOICES, 0, 1), there = begin(written, VOICES, 0, 1);
            size_t total = place + wait + 500;
            float *output = obtain(2 * total * sizeof(float));
            akous_render(here.performance, here.effects, place, output);
            akous_pause(here.performance);
            akous_render(here.performance, here.effects, wait, output + 2 * place);
            EXPECT(akous_position(here.performance) == place, "the place moved in a pause");
            akous_resume(here.performance);
            akous_render(here.performance, here.effects, 500, output + 2 * (place + wait));
            same(output, next(&there, total), total, "round %d paused at %llu for %llu", round,
                 (unsigned long long)place, (unsigned long long)wait);
            end(&here);
            end(&there);
            akous_material_destroy(written);
            free_score(&hand);
        }
        akous_material_destroy(material);
        free_score(&score);
    }
}

static void check_pause_by_hand(void)
{
    pause_by_hand(BARE, 2, 1);
}

static void check_pause_by_hand_mixed(void)
{
    pause_by_hand(MIXED, 3, 2);
}

/* A cut that a pause of one frame falls into, with the note-off of the cut note after it. */
static void check_pause_in_cut(void)
{
    for (uint64_t off = 111; off < 160; off += 4) {
        Score score = {0};
        add_note(&score, 20, off, 1, 60, 100);
        add_note(&score, 100, 400, 1, 65, 90);
        sort_score(&score);
        AkousMaterial *material = prepare(&plain, &score, BARE);
        Score hand = by_hand_across(&plain, &score, 110, 1);
        AkousMaterial *written = prepare(&plain, &hand, BARE);
        Playing here = begin(material, VOICES, 0, 1), there = begin(written, VOICES, 0, 1);
        skip(&here, 110);
        akous_pause(here.performance);
        skip(&here, 1);
        akous_resume(here.performance);
        skip(&there, 111);
        same(next(&here, 600), next(&there, 600), 600, "a note-off at %llu",
             (unsigned long long)off);
        end(&here);
        end(&there);
        akous_material_destroy(material);
        akous_material_destroy(written);
        free_score(&score);
        free_score(&hand);
    }
}

static void check_pause_like_start(void)
{
    uint64_t seed = 4;
    size_t moving = 0, looping = 0, opening = 0;
    for (int round = 0; round < 150; ++round) {
        Score score = random_score(&rich, &seed, 24, 1500, 8);
        AkousMaterial *material = prepare(&rich, &score, BARE);
        for (int times = 0; times < 2; ++times) {
            uint64_t place = draw(&seed, 1800);
            for (size_t i = 0; i < score.move_count; ++i)
                moving += place > score.moves[i].frame && place < score.moves[i].frame + MOVE;
            for (size_t i = 0; i < score.count; ++i) {
                const Item *item = &score.items[i];
                if (comes_back(&rich, &score, i, place)) {
                    looping += item->instrument == 5 && place > item->frame + 450;
                    opening += place < item->frame + OPENING;
                }
            }
            Playing paused = begin(material, VOICES, 0, 1);
            Playing started = begin(material, VOICES, place, 1);
            skip(&paused, place);
            akous_pause(paused.performance);
            skip(&paused, TAIL);
            akous_resume(paused.performance);
            same(next(&paused, 800), next(&started, 800), 800, "round %d at %llu", round,
                 (unsigned long long)place);
            end(&paused);
            end(&started);
        }
        akous_material_destroy(material);
        free_score(&score);
    }
    EXPECT(moving > 20 && looping > 20 && opening > 20,
           "only %zu places in a move, %zu in a loop, %zu in an opening", moving, looping, opening);
}

/* The last note, held for good, gives at any place what it gave when it started. Others that
 * ended long before it have moved its samples on by some takes. */
static void single_note(size_t instrument, size_t earlier)
{
    const uint64_t start = 2040;
    Score score = {0};
    for (size_t i = 0; i < earlier; ++i)
        add_note(&score, 10 + 100 * i, 50 + 100 * i, instrument, 60, 100);
    add_note(&score, start, NEVER, instrument, 60, 100);
    AkousMaterial *material = prepare(&rich, &score, BARE);
    for (uint64_t place = start + 1; place < start + 660; place += 47) {
        if (!comes_back(&rich, &score, 2 * earlier, place))
            continue;
        Playing whole = begin(material, VOICES, 0, 1), here = begin(material, VOICES, place, 1);
        skip(&whole, start);
        float *expected = next(&whole, 900), *again = obtain(1800 * sizeof(float));
        memcpy(again, expected, 1800 * sizeof(float));
        EXPECT(!silent(expected, 50), "instrument %zu is silent", instrument);
        same(next(&here, 900), expected, 900, "instrument %zu after %zu from %llu",
             instrument, earlier, (unsigned long long)place);
        end(&here);
        /* Paused there once, and then twice more at the same place. */
        Playing paused = begin(material, VOICES, 0, 1);
        skip(&paused, place);
        for (int times = 0; times < 3; ++times) {
            akous_pause(paused.performance);
            skip(&paused, TAIL);
            akous_resume(paused.performance);
            if (times < 2)
                akous_pause(paused.performance);
            if (times < 2)
                akous_resume(paused.performance);
        }
        same(next(&paused, 900), again, 900, "instrument %zu paused at %llu", instrument,
             (unsigned long long)place);
        end(&paused);
        end(&whole);
    }
    akous_material_destroy(material);
    free_score(&score);
}

static void check_single_note(void)
{
    for (size_t instrument = 0; instrument < rich.count; ++instrument) {
        for (size_t earlier = 0; earlier < 3; ++earlier)
            single_note(instrument, earlier);
    }
}

/* Notes that start once all is silent do not show where the performance started, or how
 * often it paused. */
static void check_later_notes(void)
{
    uint64_t seed = 5;
    size_t late = 0;
    for (int round = 0; round < 60; ++round) {
        Score score = random_score(&rich, &seed, 24, 1200, 12);
        /* Only recordings that run out are held for good. */
        Score both = {0};
        for (size_t i = 0; i < score.count; ++i) {
            Item item = score.items[i];
            size_t j = 0;
            while (j < score.count && (score.items[j].on || score.items[j].note != item.note))
                ++j;
            add_item(&both, item);
            if (item.on && j == score.count && item.instrument != 3 && item.instrument != 4
                && item.instrument != 7)
                add_item(&both, (Item){item.frame + 300, item.instrument, item.note, 0,
                                       item.key, 0});
        }
        uint64_t second = 4500;
        for (size_t i = 0; i < 24; ++i) {
            static const unsigned keys[] = {58, 60, 62, 65};
            uint64_t start = second + (i ? draw(&seed, 1000) : 0);
            size_t note = 1000 + i, instrument = draw(&seed, rich.count);
            unsigned key = keys[draw(&seed, 4)], velocity = 1 + (unsigned)draw(&seed, 127);
            /* The first has a source and shows itself. */
            add_item(&both, (Item){start, i ? instrument : 4, note, 1, key, velocity});
            add_item(&both, (Item){start + draw(&seed, 900), i ? instrument : 4, note, 0, key, 0});
        }
        for (size_t i = 0; i < 4; ++i)
            add_move(&both, 4300 + 200 * i, i % 2 ? 0 : 1, i % 2 ? AKOUS_CUTOFF : AKOUS_LEVEL,
                     i % 2 ? 300.0 * (double)i : 0.3 * (double)i);
        for (size_t i = 0; i < score.move_count; ++i)
            both.moves[both.move_count++] = score.moves[i];
        sort_score(&both);
        AkousMaterial *material = prepare(&rich, &both, BARE);
        /* After every first note has started, or among them. */
        uint64_t place = draw(&seed, 2) ? 1220 + draw(&seed, 700) : 100 + draw(&seed, 1100);
        for (size_t i = 0; i < both.count; ++i)
            late += comes_back(&rich, &both, i, place) && both.items[i].instrument == 4;
        for (int way = 0; way < 3; ++way) {
            Playing whole = begin(material, VOICES, 0, 1);
            Playing here = begin(material, VOICES, way ? 0 : place, 1);
            for (int times = 0; times < 3 * way; times += way) {
                uint64_t until = place + 150 * (uint64_t)times;
                skip(&here, until - akous_position(here.performance));
                akous_pause(here.performance);
                skip(&here, TAIL);
                akous_resume(here.performance);
            }
            skip(&whole, second - 20);
            skip(&here, second - 20 - akous_position(here.performance));
            float *before[2] = {next(&whole, 20), next(&here, 20)};
            EXPECT(silent(before[0], 20) && silent(before[1], 20), "round %d still sounds", round);
            free(before[0]);
            free(before[1]);
            float *expected = next(&whole, 2000);
            EXPECT(!silent(expected, 60), "round %d is silent", round);
            same(next(&here, 2000), expected, 2000, "round %d from %llu, way %d", round,
                 (unsigned long long)place, way);
            end(&whole);
            end(&here);
        }
        akous_material_destroy(material);
        free_score(&score);
        free_score(&both);
    }
    EXPECT(late > 10, "only %zu recordings run out later", late);
}

/* Whether anything is heard at the start of a performance from a place, and after a pause
 * there, which must agree. */
static int returns(const Score *score, uint64_t place, size_t voices)
{
    AkousMaterial *material = prepare(&rich, score, BARE);
    Playing here = begin(material, voices, place, 1), paused = begin(material, voices, 0, 1);
    skip(&paused, place);
    akous_pause(paused.performance);
    skip(&paused, TAIL);
    akous_resume(paused.performance);
    float *output = next(&here, 8), *again = next(&paused, 8);
    int heard = !silent(output, 8);
    EXPECT(heard == !silent(again, 8), "a pause and a start differ at %llu",
           (unsigned long long)place);
    free(output);
    free(again);
    end(&here);
    end(&paused);
    akous_material_destroy(material);
    return heard;
}

static void expect_return(int expected, const char *what, uint64_t place, size_t voices,
                          size_t count, const Item *items)
{
    Score score = {0};
    for (size_t i = 0; i < count; ++i)
        add_item(&score, items[i]);
    EXPECT(returns(&score, place, voices) == expected, "%s", what);
    free_score(&score);
}

#define NOTES(...) sizeof((Item[]){__VA_ARGS__}) / sizeof(Item), (Item[]){__VA_ARGS__}
#define ON(frame, instrument, note, key) {frame, instrument, note, 1, key, 100}
#define SOFT(frame, instrument, note, key) {frame, instrument, note, 1, key, 80}
#define OFF(frame, instrument, note, key) {frame, instrument, note, 0, key, 0}

/* Instrument 3 has takes of 700, 150 and 400 frames on two lanes, and 6 has an oscillator
 * too. Instrument 7 has takes of 333 and 50 frames, on keys from 60. It and the sine of 1
 * cut each other. A soft note of 4 has takes of 500, 90 and 260 samples at 6000 Hz on key 62,
 * beside others that end sooner. */
static void check_conditions(void)
{
    expect_return(1, "a held note", 300, 8, NOTES(ON(100, 2, 0, 60)));
    expect_return(0, "a note-off at the place", 300, 8,
                  NOTES(ON(100, 2, 0, 60), OFF(300, 2, 0, 60)));
    expect_return(1, "a note-off just after", 300, 8,
                  NOTES(ON(100, 2, 0, 60), OFF(301, 2, 0, 60)));
    expect_return(0, "a note-off just before", 300, 8,
                  NOTES(ON(100, 2, 0, 60), OFF(299, 2, 0, 60)));
    expect_return(0, "a note-off at the first frame of all", 300, 8,
                  NOTES(ON(0, 2, 0, 60), OFF(0, 2, 0, 60)));
    expect_return(0, "a cut at the first frame of all", 300, 8,
                  NOTES(ON(0, 1, 0, 60), ON(0, 7, 1, 60), OFF(0, 7, 1, 60)));
    expect_return(0, "a note not yet started", 300, 8, NOTES(ON(308, 2, 0, 60)));
    expect_return(0, "a note without a source", 300, 8, NOTES(ON(100, 7, 0, 59)));
    expect_return(0, "a recording that ran out just before", 433, 8, NOTES(ON(100, 7, 0, 60)));
    expect_return(1, "the last frame of a recording", 432, 8, NOTES(ON(100, 7, 0, 60)));
    expect_return(1, "a tone whose recording ran out", 433, 8, NOTES(ON(100, 6, 0, 60)));
    expect_return(1, "a loop", 4000, 8, NOTES(ON(100, 5, 0, 60)));
    /* The first lane has the take of 400 frames, and the second that of 700. */
    expect_return(1, "one lane left", 1100, 8,
                  NOTES(ON(10, 3, 0, 61), ON(20, 3, 1, 61), ON(500, 3, 2, 61)));
    /* The takes of 700 and 150 frames, and then of 150 and 400. */
    expect_return(0, "both lanes gone", 1200, 8, NOTES(ON(500, 3, 0, 61)));
    /* A take of 50 frames, before one of 333 and after another. */
    expect_return(0, "a short take before a long one", 200, 8,
                  NOTES(ON(10, 7, 0, 60), OFF(11, 7, 0, 60), ON(100, 7, 1, 60), OFF(900, 7, 1, 60),
                        ON(700, 7, 2, 60)));
    expect_return(1, "a long take before a short one", 200, 8,
                  NOTES(ON(100, 7, 0, 60), ON(700, 7, 1, 60)));
    /* The take of 500 samples at 6000 Hz is 667.5 frames, and half that an octave up. */
    expect_return(1, "the end at the recorded pitch", 767, 8, NOTES(SOFT(100, 4, 0, 62)));
    expect_return(0, "past the end at the recorded pitch", 768, 8, NOTES(SOFT(100, 4, 0, 62)));
    expect_return(1, "the end an octave up", 433, 8, NOTES(SOFT(100, 4, 0, 74)));
    expect_return(0, "past the end an octave up", 434, 8, NOTES(SOFT(100, 4, 0, 74)));
    expect_return(1, "the end an octave down", 1434, 8, NOTES(SOFT(100, 4, 0, 50)));
    expect_return(0, "past the end an octave down", 1435, 8, NOTES(SOFT(100, 4, 0, 50)));
    expect_return(1, "a note that lost its voice", 900, 1,
                  NOTES(ON(100, 2, 0, 60), ON(200, 0, 1, 60), OFF(700, 0, 1, 60)));
    /* A note of no source cuts nothing, and the place of a note far away is kept. */
    expect_return(1, "a note cut by one without a source", 300, 8,
                  NOTES(ON(100, 1, 0, 60), ON(200, 7, 1, 59), OFF(210, 7, 1, 59)));
    expect_return(0, "a cut note after what cut it", 300, 8,
                  NOTES(ON(100, 1, 0, 60), ON(200, 7, 1, 60), OFF(210, 7, 1, 60)));

    /* The cut comes at 300. Before it only the first note is there, and from it on only
     * the second. */
    Score score = {0}, first = {0}, second = {0};
    add_note(&score, 100, 900, 1, 60, 100);
    add_note(&score, 300, 800, 7, 62, 100);
    add_note(&first, 0, 601, 1, 60, 100);
    add_note(&first, 1, 501, 7, 62, 100);
    add_note(&second, 0, 500, 7, 62, 100);
    Score *scores[] = {&score, &first, &second};
    AkousMaterial *made[3];
    for (size_t i = 0; i < 3; ++i) {
        sort_score(scores[i]);
        made[i] = prepare(&rich, scores[i], BARE);
    }
    for (size_t i = 1; i < 3; ++i) {
        Playing here = begin(made[0], 8, 298 + i, 1), there = begin(made[i], 8, 0, 1);
        same(next(&here, 700), next(&there, 700), 700, "a cut %s", i == 1 ? "just after" : "there");
        end(&here);
        end(&there);
    }
    for (size_t i = 0; i < 3; ++i) {
        akous_material_destroy(made[i]);
        free_score(scores[i]);
    }

    /* Far beyond the end of the score, and as far as frames go. */
    Score far = {0};
    add_note(&far, 0, NEVER, 2, 60, 100);
    add_note(&far, 5, NEVER, 0, 60, 100);
    add_note(&far, UINT64_C(1) << 62, UINT64_C(1) << 63, 5, 62, 100);
    /* The end of this recording is beyond the last frame. */
    add_note(&far, NEVER - 100, NEVER, 7, 60, 100);
    AkousMaterial *material = prepare(&rich, &far, BARE);
    static const uint64_t places[] = {UINT64_C(1) << 40, NEVER - 600};
    for (size_t i = 0; i < 2; ++i) {
        Score hand = by_hand_from(&rich, &far, places[i]);
        EXPECT(hand.count == (i ? 3 : 5), "the far score is wrong");
        Playing here = begin(material, 8, places[i], 1), there = begin(material, 8, 1000, 1);
        same(next(&here, 400), next(&there, 400), 400, "far away");
        end(&here);
        end(&there);
        free_score(&hand);
    }
    Playing there = begin(material, 8, NEVER, 1);
    float *both = next(&there, 1);
    EXPECT(!silent(both, 1), "the last place is silent");
    free(both);
    end(&there);
    /* With one voice, only the last recording is heard. */
    Playing late = begin(material, 1, NEVER - 50, 1), whole = begin(material, 1, NEVER - 101, 1);
    skip(&whole, 1);
    same(next(&late, 40), next(&whole, 40), 40, "a recording at the last place");
    end(&late);
    end(&whole);
    akous_material_destroy(material);
    free_score(&far);

    /* A note held for good from the first frame comes back at the last. */
    Score good = {0};
    add_note(&good, 0, NEVER, 2, 60, 100);
    material = prepare(&rich, &good, BARE);
    Playing last = begin(material, 1, NEVER, 1);
    float *held = next(&last, 1);
    EXPECT(!silent(held, 1), "a note held for good is lost at the last place");
    free(held);
    end(&last);
    akous_material_destroy(material);
    free_score(&good);
}

/* Scores in which no note has a recording: there is none at all, or none is played. */
static void check_no_recordings(void)
{
    const Orchestra orchestras[] = {{plain.patches, 3}, plain};
    for (size_t i = 0; i < 2; ++i) {
        Score score = {0};
        add_note(&score, 20, 300, 0, 60, 100);
        add_note(&score, 50, NEVER, 2, 62, 90);
        add_note(&score, 200, 400, 1, 65, 80);
        sort_score(&score);
        Score hand = by_hand_from(&orchestras[i], &score, 100);
        AkousMaterial *material = prepare(&orchestras[i], &score, BARE);
        AkousMaterial *written = prepare(&orchestras[i], &hand, BARE);
        Playing here = begin(material, 8, 100, 1), there = begin(written, 8, 0, 1);
        same(next(&here, 600), next(&there, 600), 600, "without recordings, way %zu", i);
        end(&here);
        end(&there);
        akous_material_destroy(material);
        akous_material_destroy(written);
        free_score(&score);
        free_score(&hand);
    }
}

/* A score with notes from its first frame to an end, and a note-off, a cut and a new note
 * there. */
static Score score_until(uint64_t last)
{
    Score score = {0};
    /* A note-off even at the frame that add_note takes for none. */
    add_item(&score, (Item){0, 2, 100, 1, 60, 100});
    add_item(&score, (Item){last, 2, 100, 0, 60, 0});
    add_note(&score, 0, NEVER, 1, 60, 100);
    add_note(&score, 0, NEVER, 5, 62, 100);
    /* This cuts the second, and does not come back itself. */
    add_item(&score, (Item){last, 7, 101, 1, 62, 100});
    add_item(&score, (Item){last, 7, 101, 0, 62, 0});
    add_note(&score, last, NEVER, 0, 65, 100);
    sort_score(&score);
    return score;
}

/* The last frame that can be counted is as good as any other, but the score stays there. */
static void check_last_frame(void)
{
    Score far = score_until(NEVER), near = score_until(2000);
    AkousMaterial *materials[] = {prepare(&rich, &far, BARE), prepare(&rich, &near, BARE)};
    for (uint64_t before = 0; before < 40; before += 13) {
        Playing at_end = begin(materials[0], 8, NEVER - before, 1);
        Playing there = begin(materials[1], 8, 2000 - before, 1);
        for (int times = 0; times < 3; ++times) {
            same(next(&at_end, 60), next(&there, 60), 60, "%llu before the last frame, %d pauses",
                 (unsigned long long)before, times);
            EXPECT(akous_position(at_end.performance) == NEVER, "the score left its last frame");
            akous_pause(at_end.performance);
            akous_pause(there.performance);
            same(next(&at_end, TAIL), next(&there, TAIL), TAIL, "pause %d at the last frame",
                 times);
            akous_resume(at_end.performance);
            akous_resume(there.performance);
        }
        end(&at_end);
        end(&there);
    }
    akous_material_destroy(materials[0]);
    akous_material_destroy(materials[1]);
    free_score(&near);

    /* A move that the end interrupts stays where it is there. */
    add_move(&far, NEVER - 100, 1, AKOUS_LEVEL, 0);
    AkousMaterial *moving = prepare(&rich, &far, BARE);
    Playing started = begin(moving, 8, NEVER, 0), passing = begin(moving, 8, NEVER - 50, 1);
    double level = akous_setting(started.performance, 1, AKOUS_LEVEL);
    skip(&passing, 600);
    EXPECT(level > 0 && level < 0.5, "the level does not move before the end");
    EXPECT(akous_setting(passing.performance, 1, AKOUS_LEVEL) == level,
           "a setting moves on after the last frame");
    end(&started);
    end(&passing);
    akous_material_destroy(moving);
    free_score(&far);
}

static void check_settings(void)
{
    uint64_t seed = 6;
    for (int round = 0; round < 8; ++round) {
        Score score = random_score(&rich, &seed, 1, 1500, 14);
        AkousMaterial *material = prepare(&rich, &score, BARE);
        double (*values)[2] = obtain(2400 * sizeof(*values));
        Playing whole = begin(material, 1, 0, 1);
        for (size_t f = 0; f < 2400; ++f) {
            skip(&whole, 1);
            values[f][0] = akous_setting(whole.performance, 0, AKOUS_CUTOFF);
            values[f][1] = akous_setting(whole.performance, 1, AKOUS_LEVEL);
        }
        end(&whole);
#define SETTINGS(playing, f, what) \
    EXPECT(akous_setting((playing).performance, 0, AKOUS_CUTOFF) == values[f][0] \
           && akous_setting((playing).performance, 1, AKOUS_LEVEL) == values[f][1], \
           "round %d from %llu: the settings %s at %zu are wrong", round, \
           (unsigned long long)place, what, (size_t)(f))
        for (uint64_t place = 0; place < 1950; place += 61) {
            Playing here = begin(material, 1, place, 1);
            SETTINGS(here, place, "of a start");
            Playing waiting = begin(material, 1, place, 0);
            SETTINGS(waiting, place, "of a start made paused");
            end(&waiting);
            for (size_t f = place; f < place + 420; ++f) {
                skip(&here, 1);
                SETTINGS(here, f, "after a start");
            }
            end(&here);
            Playing paused = begin(material, 1, place / 2, 1);
            skip(&paused, place - place / 2);
            akous_pause(paused.performance);
            SETTINGS(paused, place, "of a pause");
            for (int f = 0; f < 30; ++f) {
                skip(&paused, 1);
                SETTINGS(paused, place, "in a pause");
            }
            akous_resume(paused.performance);
            for (size_t f = place; f < place + 30; ++f) {
                skip(&paused, 1);
                SETTINGS(paused, f, "after a pause");
            }
            end(&paused);
        }
#undef SETTINGS
        free(values);
        akous_material_destroy(material);
        free_score(&score);
    }
}

/* Render frames that begin at a place and pause twice, in blocks of a size. */
typedef struct {
    const AkousMaterial *material;
    uint64_t place;
    int pauses;
    size_t block;
    float *output;
} Part;

#define PART 3000

static void *perform_part(void *argument)
{
    Part *part = argument;
    Playing playing = begin(part->material, 12, part->place, 1);
    part->output = obtain(2 * PART * sizeof(float));
    static const size_t stops[] = {700, 712, 1500, 1900, PART};
    size_t frame = 0;
    for (size_t s = 0; s < 5; ++s) {
        while (frame < stops[s]) {
            size_t frames = stops[s] - frame < part->block ? stops[s] - frame : part->block;
            akous_render(playing.performance, playing.effects, frames, part->output + 2 * frame);
            frame += frames;
        }
        if (part->pauses && s < 4)
            (s % 2 ? akous_resume : akous_pause)(playing.performance);
    }
    end(&playing);
    return NULL;
}

static void check_blocks(void)
{
    uint64_t seed = 7;
    static const size_t blocks[] = {1, 7, 64, 4096};
    for (int round = 0; round < 6; ++round) {
        Score score = random_score(&rich, &seed, 40, 2000, 8);
        AkousMaterial *material = prepare(&rich, &score, round % 2 ? MIXED : BARE);
        Part parts[4];
        for (size_t i = 0; i < 4; ++i) {
            parts[i] = (Part){material, 300, 1, blocks[i], NULL};
            perform_part(&parts[i]);
        }
        for (size_t i = 0; i < 3; ++i) {
            float *whole = obtain(2 * PART * sizeof(float));
            memcpy(whole, parts[3].output, 2 * PART * sizeof(float));
            same(parts[i].output, whole, PART, "blocks of %zu", blocks[i]);
        }
        free(parts[3].output);
        akous_material_destroy(material);
        free_score(&score);
    }
}

static void check_shared(void)
{
    uint64_t seed = 8;
    for (int round = 0; round < 6; ++round) {
        Score score = random_score(&rich, &seed, 40, 2500, 8);
        AkousMaterial *material = prepare(&rich, &score, MIXED);
        Part alone[2] = {{material, 0, 0, 64, NULL}, {material, 900, 1, 64, NULL}};
        perform_part(&alone[0]);
        perform_part(&alone[1]);

        /* In turn, in blocks of different lengths. The second pauses as it did alone. */
        Playing turns[2] = {begin(material, 12, 0, 1), begin(material, 12, 900, 1)};
        float *outputs[2] = {obtain(2 * PART * sizeof(float)), obtain(2 * PART * sizeof(float))};
        size_t frames[2] = {0, 0}, stop = 0;
        static const size_t stops[] = {700, 712, 1500, 1900, PART};
        while (frames[0] < PART || frames[1] < PART) {
            for (size_t i = 0; i < 2; ++i) {
                size_t limit = i ? stops[stop] : PART, block = 1 + draw(&seed, i ? 90 : 230);
                if (block > limit - frames[i])
                    block = limit - frames[i];
                akous_render(turns[i].performance, turns[i].effects, block,
                             outputs[i] + 2 * frames[i]);
                frames[i] += block;
            }
            if (frames[1] == stops[stop] && stop < 4)
                (stop++ % 2 ? akous_resume : akous_pause)(turns[1].performance);
        }
        end(&turns[0]);
        end(&turns[1]);

        /* At once. */
        Part threads[2] = {alone[0], alone[1]};
        pthread_t ids[2];
        for (size_t i = 0; i < 2; ++i) {
            if (pthread_create(&ids[i], NULL, perform_part, &threads[i]))
                abort();
        }
        for (size_t i = 0; i < 2; ++i)
            pthread_join(ids[i], NULL);
        for (size_t i = 0; i < 2; ++i) {
            float *copy = obtain(2 * PART * sizeof(float));
            memcpy(copy, alone[i].output, 2 * PART * sizeof(float));
            same(outputs[i], alone[i].output, PART, "performance %zu in turn", i);
            same(threads[i].output, copy, PART, "performance %zu on a thread", i);
        }
        akous_material_destroy(material);
        free_score(&score);
    }
}

static void check_repeated(void)
{
    uint64_t seed = 9;
    for (int round = 0; round < 12; ++round) {
        Score score = random_score(&rich, &seed, 24, 1500, 10);
        AkousMaterial *material = prepare(&rich, &score, BARE);
        uint64_t place = 200 + draw(&seed, 1200);
        Playing waiting = begin(material, 16, place, 0), at_once = begin(material, 16, place, 1);
        double cutoff = akous_setting(at_once.performance, 0, AKOUS_CUTOFF);
        for (int i = 0; i < 3; ++i) {
            if (i)
                akous_pause(waiting.performance);
            float *output = next(&waiting, 100);
            EXPECT(silent(output, 100), "a performance made paused sounds");
            free(output);
            EXPECT(akous_position(waiting.performance) == place, "it does not wait at its place");
            EXPECT(akous_setting(waiting.performance, 0, AKOUS_CUTOFF) == cutoff,
                   "its settings move");
        }
        akous_resume(waiting.performance);
        /* Resuming what plays, and again after some frames. */
        for (int i = 0; i < 3; ++i) {
            akous_resume(waiting.performance);
            same(next(&waiting, 150), next(&at_once, 150), 150, "resumed %d times", i + 2);
        }
        /* One pause against several. */
        for (int i = 0; i < 4; ++i) {
            akous_pause(waiting.performance);
            if (!i)
                akous_pause(at_once.performance);
            same(next(&waiting, 9), next(&at_once, 9), 9, "paused %d times", i + 1);
        }
        akous_resume(waiting.performance);
        akous_resume(at_once.performance);
        same(next(&waiting, 500), next(&at_once, 500), 500, "after several pauses");
        end(&waiting);
        end(&at_once);

        /* What came back and has not sounded yet leaves nothing behind. */
        Playing hasty = begin(material, 16, place, 1);
        akous_pause(hasty.performance);
        akous_resume(hasty.performance);
        akous_pause(hasty.performance);
        float *output = next(&hasty, 50);
        EXPECT(silent(output, 50), "a pause before the first frame sounds");
        free(output);
        akous_resume(hasty.performance);
        Playing fresh = begin(material, 16, place, 1);
        same(next(&hasty, 500), next(&fresh, 500), 500, "after hasty pauses");
        end(&hasty);
        end(&fresh);
        akous_material_destroy(material);
        free_score(&score);
    }
}

/* Recordings of one value each, that loop for ever, so that a voice gives its value
 * times its velocity, envelope and cut. */
#define STEADY(value, group, release, level) \
    {-1, -1, group, {0, 0, 1, release}, 0, 0, 0, 0, 0, level, 0, 1, \
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {100}, {0, 100, 0}, value}}}
static const Patch steady_patches[] = {
    STEADY(0.5f, 0, 600, 1), STEADY(0.25f, 0, 600, 1), STEADY(0.5f, 0, 250, 0.5),
    STEADY(0.5f, 4, 400, 0.75),
};
static const Orchestra steady = {steady_patches, 4};

/* The voices as the issue describes them, for the steady instruments. */
typedef struct {
    int used, fading, cut;
    size_t item;
    uint64_t order, start, released, cut_at;
} Sung;

typedef struct {
    const Score *score;
    Sung voices[4];
    size_t count;
    uint64_t frame, place, started;
    size_t event, stolen;
    int paused;
} Choir;

static double sung_level(const Choir *choir, const Sung *voice)
{
    const Item *item = &choir->score->items[voice->item];
    const Patch *patch = &steady_patches[item->instrument];
    double level = item->velocity / 127.0;
    if (voice->fading)
        level *= 1.0 - (double)(choir->frame - voice->released) / patch->envelope[3];
    if (voice->cut)
        level *= 1.0 - (double)(choir->frame - voice->cut_at) / (RATE / 200.0);
    return patch->samples[0].constant * level * patch->level;
}

static void sing(Choir *choir, size_t item)
{
    size_t group = steady_patches[choir->score->items[item].instrument].cut_group;
    Sung *chosen = NULL, *oldest = NULL, *quietest = NULL;
    for (size_t i = 0; i < choir->count; ++i) {
        Sung *voice = &choir->voices[i];
        if (voice->used && group
            && steady_patches[choir->score->items[voice->item].instrument].cut_group == group) {
            if (voice->start == choir->frame) {
                voice->used = 0;
            } else if (!voice->cut) {
                voice->cut = 1;
                voice->cut_at = choir->frame;
            }
        }
    }
    for (size_t i = 0; i < choir->count; ++i) {
        Sung *voice = &choir->voices[i];
        if (!voice->used) {
            chosen = voice;
            continue;
        }
        if (!oldest || voice->order < oldest->order)
            oldest = voice;
        if (!voice->fading && !voice->cut)
            continue;
        double level = sung_level(choir, voice), least = quietest ? sung_level(choir, quietest) : 0;
        if (!quietest || level < least || (level == least && voice->order < quietest->order))
            quietest = voice;
    }
    if (!chosen) {
        chosen = quietest ? quietest : oldest;
        ++choir->stolen;
    }
    *chosen = (Sung){.used = 1, .item = item, .order = ++choir->started, .start = choir->frame};
}

static void free_sung(Choir *choir)
{
    for (size_t i = 0; i < choir->count; ++i) {
        Sung *voice = &choir->voices[i];
        double release = voice->used
            ? steady_patches[choir->score->items[voice->item].instrument].envelope[3] : 0;
        if ((voice->fading && (double)(choir->frame - voice->released) >= release)
            || (voice->cut && (double)(choir->frame - voice->cut_at) >= RATE / 200.0))
            voice->used = 0;
    }
}

static void pause_choir(Choir *choir)
{
    choir->paused = 1;
    for (size_t i = 0; i < choir->count; ++i) {
        Sung *voice = &choir->voices[i];
        if (voice->used && !voice->fading) {
            voice->fading = 1;
            voice->released = choir->frame;
        }
    }
}

static void resume_choir(Choir *choir)
{
    choir->paused = 0;
    free_sung(choir);
    size_t back = 0;
    for (size_t i = 0; i < choir->score->count; ++i)
        back += comes_back(&steady, choir->score, i, choir->place);
    for (size_t i = 0; i < choir->score->count; ++i) {
        if (comes_back(&steady, choir->score, i, choir->place) && back-- <= choir->count)
            sing(choir, i);
    }
}

static double next_sung(Choir *choir)
{
    const Score *score = choir->score;
    free_sung(choir);
    for (; !choir->paused && choir->event < score->count
         && score->items[choir->event].frame == choir->place; ++choir->event) {
        if (score->items[choir->event].on)
            sing(choir, choir->event);
        for (size_t i = 0; i < choir->count; ++i) {
            Sung *voice = &choir->voices[i];
            if (!score->items[choir->event].on && voice->used && !voice->fading
                && score->items[voice->item].note == score->items[choir->event].note) {
                voice->fading = 1;
                voice->released = choir->frame;
            }
        }
    }
    double sum = 0;
    for (size_t i = 0; i < choir->count; ++i)
        sum += choir->voices[i].used ? sung_level(choir, &choir->voices[i]) : 0;
    ++choir->frame;
    choir->place += !choir->paused;
    return sum;
}

static void check_voices(void)
{
    uint64_t seed = 10;
    size_t stolen = 0;
    for (int round = 0; round < 80; ++round) {
        Score score = {0};
        for (size_t i = 0; i < 40; ++i) {
            uint64_t start = draw(&seed, 1600);
            /* Few velocities, so that some notes are equally loud. */
            add_note(&score, start, draw(&seed, 5) ? start + draw(&seed, 700) : NEVER,
                     draw(&seed, 4), 60, 40 * (1 + (unsigned)draw(&seed, 3)));
        }
        sort_score(&score);
        AkousMaterial *material = prepare(&steady, &score, BARE);
        size_t voices = 1 + draw(&seed, 4);
        Playing playing = begin(material, voices, 0, 1);
        Choir choir = {.score = &score, .count = voices};
        /* Every fourth without a pause. */
        uint64_t turn = round % 4 ? 1 + draw(&seed, 400) : NEVER;
        for (uint64_t frame = 0; frame < 2400; ++frame) {
            if (frame == turn) {
                if (choir.paused) {
                    akous_resume(playing.performance);
                    resume_choir(&choir);
                    turn += 1 + draw(&seed, 500);
                } else {
                    akous_pause(playing.performance);
                    pause_choir(&choir);
                    turn += 1 + draw(&seed, 60);
                }
            }
            float *output = next(&playing, 1);
            double expected = 0.03125 * next_sung(&choir);
            EXPECT(fabs(output[0] - expected) < 1e-7 && output[0] == output[1],
                   "round %d, %zu voices, frame %llu is %g and should be %g", round, voices,
                   (unsigned long long)frame, output[0], expected);
            free(output);
        }
        stolen += choir.stolen;
        end(&playing);
        akous_material_destroy(material);
        free_score(&score);
    }
    EXPECT(stolen > 1000, "only %zu voices were taken", stolen);
}

/* The value that a steady performance with two voices gives in one frame, times 32. */
static double level_now(Playing *playing)
{
    float *output = next(playing, 1);
    double level = output[0] * 32.0;
    free(output);
    return level;
}

static void expect_level(Playing *playing, double expected, const char *what)
{
    double level = level_now(playing);
    EXPECT(fabs(level - expected) < 1e-5, "%s: %g and not %g", what, level, expected);
}

static const Patch opening_patches[] = {
    STEADY(0.8f, 0, 100000, 1), STEADY(0.1f, 0, 100000, 1),
    {-1, -1, 0, {0, 0, 1, 100000}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {100}, {0, 100, 0}, 0.3f}}},
    /* This one runs out after 300 frames. */
    {-1, -1, 0, {0, 0, 1, 100000}, 0, 0, 0, 0, 0, 1, 0, 1,
     {{60, 0, {0, 127}, {0, 127}, 1, 1, RATE, {300}, {0, 0, 0}, 0.5f}}},
};
static const Orchestra openings = {opening_patches, 4};

/* Notes that fade at no level at all are equally quiet, and the first to have started in
 * the performance gives way. Once their levels rise, it is heard which are left. */
static void check_ties(void)
{
    Score score = {0};
    for (size_t instrument = 0; instrument < 4; ++instrument) {
        add_move(&score, 0, instrument, AKOUS_LEVEL, 0);
        add_move(&score, 1100, instrument, AKOUS_LEVEL, 1);
    }
    add_note(&score, 900, 960, 0, 60, 127);
    add_note(&score, 910, NEVER, 1, 60, 127);
    add_note(&score, 970, NEVER, 2, 60, 127);
    sort_score(&score);
    AkousMaterial *material = prepare(&openings, &score, BARE);
    Playing playing = begin(material, 3, 0, 1);
    skip(&playing, 950);
    akous_pause(playing.performance);
    skip(&playing, 5);
    /* The tail of the first gives way to the return of the second, and then the tail of
     * the second to the third. */
    akous_resume(playing.performance);
    skip(&playing, 1650);
    expect_level(&playing, 0.8 * (1 - 1640e-5) + 0.1 + 0.3, "notes that were equally quiet");
    end(&playing);
    akous_material_destroy(material);
    free_score(&score);
}

static void check_openings(void)
{
    /* A quiet note fades, and a loud one is released by a pause in its first 25 ms. When
     * the loud one comes back, it takes the voice of the quiet one. */
    Score score = {0};
    add_note(&score, 0, 500, 1, 60, 127);
    add_note(&score, 550, 900, 0, 60, 127);
    sort_score(&score);
    AkousMaterial *material = prepare(&openings, &score, BARE);
    Playing playing = begin(material, 2, 0, 1);
    skip(&playing, 600);
    akous_pause(playing.performance);
    skip(&playing, 1);
    akous_resume(playing.performance);
    expect_level(&playing, 0.8 + 0.8 * (1 - 1e-5), "a loud note that a pause released");
    end(&playing);
    akous_material_destroy(material);
    free_score(&score);

    /* The recording of a loud one runs out just as the score goes on, so what comes back
     * has its voice, and the quiet one keeps its own. */
    score = (Score){0};
    add_note(&score, 0, 100, 1, 60, 127);
    add_note(&score, 50, NEVER, 3, 60, 127);
    sort_score(&score);
    material = prepare(&openings, &score, BARE);
    playing = begin(material, 2, 0, 1);
    skip(&playing, 345);
    akous_pause(playing.performance);
    skip(&playing, 5);
    akous_resume(playing.performance);
    expect_level(&playing, 0.1 * (1 - 250e-5) + 0.5, "a recording that ended at the resume");
    end(&playing);
    akous_material_destroy(material);
    free_score(&score);

    /* The loud one comes back, and is released again within 25 ms of that. The next note
     * takes the voice of a quieter one that fades. */
    score = (Score){0};
    add_note(&score, 0, 1000, 0, 60, 127);
    add_note(&score, 940, 1020, 2, 60, 127);
    add_note(&score, 1050, NEVER, 1, 60, 127);
    sort_score(&score);
    material = prepare(&openings, &score, BARE);
    playing = begin(material, 2, 950, 1);
    skip(&playing, 100);
    expect_level(&playing, 0.8 * (1 - 50e-5) + 0.1, "a loud note that came back");
    end(&playing);
    akous_material_destroy(material);
    free_score(&score);
}

/* A note that is loud only after its first 100 frames has an estimate that says so. A
 * pause that releases it before then has it judged by the quiet part, and a later note in
 * the same voice is judged by the estimate again. */
static void check_heard_so_far(void)
{
    float audio[2][300];
    for (size_t i = 0; i < 300; ++i) {
        audio[0][i] = i < 100 ? 0.05f : 0.9f;
        audio[1][i] = 0.3f;
    }
    AkousMaterial *material = akous_material_create(RATE, 0, 2, 0, 9, 0);
    if (!material)
        abort();
    AkousInstruments *set = akous_material_instruments(material);
    for (size_t i = 0; i < 2; ++i) {
        if (!akous_instrument(set, i, 0, 0, 1, 0, 0, 0, 1, 0)
            || !akous_sample(set, i, 0, 60, 0, 0, 127, 0, 127, 1, 1, 1))
            abort();
        akous_lane(set, i, 0, 0, 0);
        if (!akous_take(set, i, 0, 0, RATE, audio[i], 300, i ? 0 : 200, 300, 0))
            abort();
        akous_envelope(set, i, 0, 0, 0, 1, 1000);
    }
    akous_event(material, 0, 0, 1, 1, 1, 60, 127);
    akous_event(material, 1, 300, 1, 1, 0, 60, 0);
    akous_event(material, 2, 320, 0, 3, 1, 60, 127);
    akous_event(material, 3, 480, 0, 3, 0, 60, 0);
    /* The medium one fades, and then the other, whose loud part is still to come. */
    akous_event(material, 4, 2100, 1, 5, 1, 60, 127);
    akous_event(material, 5, 2110, 1, 5, 0, 60, 0);
    akous_event(material, 6, 2140, 0, 7, 1, 60, 127);
    akous_event(material, 7, 2170, 0, 7, 0, 60, 0);
    akous_event(material, 8, 2200, 1, 9, 1, 60, 127);
    akous_music_levels(material, 0, 0.03125, 1);
    if (!akous_prepare(material))
        abort();
    Playing playing = begin(material, 2, 0, 1);
    skip(&playing, 370);
    akous_pause(playing.performance);
    skip(&playing, 1);
    akous_resume(playing.performance);
    /* The tail of the medium note stays, beside the start of the one that came back. */
    expect_level(&playing, 0.3 * (1 - 71e-3) + 0.05, "a note judged by what it has played");
    end(&playing);

    /* Both voices have had notes that came back when the next ones start. */
    playing = begin(material, 2, 410, 0);
    for (int i = 0; i < 2; ++i) {
        akous_resume(playing.performance);
        skip(&playing, 1);
        akous_pause(playing.performance);
        skip(&playing, 1);
    }
    akous_resume(playing.performance);
    skip(&playing, 2200 - akous_position(playing.performance));
    expect_level(&playing, 0.05 * (1 - 30e-3) + 0.3, "a note judged by the estimate");
    end(&playing);
    akous_material_destroy(material);
}

static void check_effects(void)
{
    static const Item notes[] = {{30, 2, 0, 1, 60, 100}, {60, 5, 1, 1, 62, 100}};
    for (int music = 0; music < 2; ++music) {
        static float outputs[2][2 * 3000];
        Score score = {0};
        for (size_t i = 0; music && i < 2; ++i)
            add_item(&score, notes[i]);
        AkousMaterial *material = prepare(&rich, &score, BARE);
        AkousPerformance *performance = akous_performance_create(material, 8, 0, 1);
        AkousEffects *effects = akous_effects_create(3, 4, 0.5);
        if (!performance || !effects)
            abort();
        static const struct { unsigned key; double hold; } sounds[] = {{60, 600}, {67, 100}, {55, 100}};
        AkousEffect *made[3];
        AkousCue *cues[3];
        for (size_t i = 0; i < 3; ++i) {
            made[i] = akous_effect_create(RATE, 1, sounds[i].key, 100, sounds[i].hold, 1, 0, 0, 0);
            AkousInstruments *set = made[i] ? akous_effect_instruments(made[i]) : NULL;
            if (!set || !akous_instrument(set, 0, 1, 1, 0, 0, 0, 0.2, 0.4, 0.2)
                || !akous_oscillator(set, 0, 0, 1, 8, 0, 0.5, 0))
                abort();
            akous_noise(set, 0, 0, 0, 0.3);
            akous_envelope(set, 0, 0, 10, 0, 1, 300);
            if (!akous_effect_prepare(made[i]) || !(cues[i] = akous_cue_create(effects, made[i])))
                abort();
        }
        /* One before the pause, one in it and one after it. */
        akous_render(performance, effects, 350, outputs[music]);
        akous_trigger(effects, cues[0], 1, 1, 0);
        akous_render(performance, effects, 50, outputs[music] + 700);
        akous_pause(performance);
        akous_render(performance, effects, 500, outputs[music] + 800);
        akous_trigger(effects, cues[1], 2, 1, 0);
        akous_render(performance, effects, 1100, outputs[music] + 1800);
        akous_resume(performance);
        akous_render(performance, effects, 100, outputs[music] + 4000);
        akous_trigger(effects, cues[2], 3, 1, 0);
        akous_render(performance, effects, 900, outputs[music] + 4200);
        if (music) {
            EXPECT(memcmp(outputs[0] + 800, outputs[1] + 800, 400) != 0, "the music has no tail");
            EXPECT(memcmp(outputs[0] + 1200, outputs[1] + 1200, 2800 * sizeof(float)) == 0,
                   "the effects in a pause differ");
            EXPECT(!silent(outputs[1] + 1200, 1) && !silent(outputs[1] + 2 * 1050, 100),
                   "an effect in a pause is silent");
            /* The third is heard as well, with the music that came back. */
            Playing back = begin(material, 8, 400, 1);
            float *alone = next(&back, 1000);
            for (size_t i = 0; i < 2000; ++i)
                EXPECT(fabs(outputs[1][4000 + i] - outputs[0][4000 + i] - alone[i]) < 1e-6,
                       "the effects after a pause differ");
            free(alone);
            end(&back);
        }
        akous_performance_destroy(performance);
        akous_effects_destroy(effects);
        for (size_t i = 0; i < 3; ++i) {
            akous_cue_destroy(cues[i]);
            akous_effect_destroy(made[i]);
        }
        akous_material_destroy(material);
        free_score(&score);
    }
}

/* Many held notes, and among them and after them long runs that were cut or ran out. */
static void check_many(void)
{
    const size_t mixed = 170000, tail = 30000;
    static const size_t staying[] = {0, 5, 6};
    uint64_t seed = 11, place = 4000;
    Score score = {0}, last = {0};
    size_t held = 0, back = 0;
    for (size_t i = 0; i < mixed + tail; ++i) {
        int stays = i < mixed ? i % 5000 < 3000 : i % 997 == 0;
        /* Those of instrument 1 cut each other, and those of 4 last less than 900 frames. */
        size_t instrument = stays ? staying[draw(&seed, 3)] : i / 100 % 2 ? 1 : 4;
        unsigned key = 58 + (unsigned)draw(&seed, 8);
        held += (size_t)stays;
        add_item(&score, (Item){i * 2500 / (mixed + tail), instrument, i, 1, key,
                                1 + (unsigned)draw(&seed, 127)});
    }
    /* Only the last note of instrument 1 is left. */
    size_t *list = obtain(VOICES * sizeof(size_t));
    size_t seen = 0;
    for (size_t i = score.count; i-- && back < VOICES;) {
        size_t instrument = score.items[i].instrument;
        if (instrument != 4 && (instrument != 1 || !seen++))
            list[back++] = i;
    }
    EXPECT(held >= 100000 && back == VOICES && list[VOICES - 1] < mixed,
           "the score holds %zu notes", held);
    for (size_t i = back; i--;) {
        Item item = score.items[list[i]];
        item.frame = 0;
        add_item(&last, item);
    }
    AkousMaterial *material = prepare(&plain, &score, BARE);
    AkousMaterial *written = prepare(&plain, &last, BARE);
    Playing started = begin(material, VOICES, place, 1), there = begin(written, VOICES, 0, 1);
    float *expected = next(&there, 400), *again = obtain(800 * sizeof(float));
    memcpy(again, expected, 800 * sizeof(float));
    same(next(&started, 400), expected, 400, "the last notes of many");
    end(&started);
    end(&there);
    /* Played through some of the notes, and then on from where all are held. */
    Playing paused = begin(material, VOICES, 2300, 1);
    skip(&paused, place - 2300);
    akous_pause(paused.performance);
    skip(&paused, TAIL);
    akous_resume(paused.performance);
    same(next(&paused, 400), again, 400, "the last notes of many after a pause");
    end(&paused);
    akous_material_destroy(material);
    akous_material_destroy(written);
    free(list);
    free_score(&score);
    free_score(&last);
}

static void check_one_voice(void)
{
    Score score = {0}, last = {0};
    add_note(&score, 10, NEVER, 0, 60, 100);
    add_note(&score, 20, NEVER, 5, 62, 100);
    add_note(&score, 30, NEVER, 6, 65, 100);
    add_item(&last, (Item){0, 6, 0, 1, 65, 100});
    AkousMaterial *material = prepare(&plain, &score, BARE);
    AkousMaterial *written = prepare(&plain, &last, BARE);
    Playing here = begin(material, 1, 100, 1), there = begin(written, 1, 0, 1);
    same(next(&here, 300), next(&there, 300), 300, "one voice");
    end(&here);
    end(&there);
    akous_material_destroy(material);
    akous_material_destroy(written);
    free_score(&score);
    free_score(&last);
}

static const struct {
    const char *name;
    void (*run)(void);
} checks[] = {
    {"starts as a score written by hand would", check_start_by_hand},
    {"pauses and resumes as a score written by hand would", check_pause_by_hand},
    {"does so through groups, reverbs and the music bus", check_pause_by_hand_mixed},
    {"releases a note that is being cut", check_pause_in_cut},
    {"resumes as it starts at the same place", check_pause_like_start},
    {"plays a note that comes back as it first played it", check_single_note},
    {"plays later notes as if it had never stopped", check_later_notes},
    {"brings back the notes that the score holds, and no others", check_conditions},
    {"plays music without recordings", check_no_recordings},
    {"stays at the last frame that can be counted", check_last_frame},
    {"has each setting where the score has it", check_settings},
    {"does not depend on the block size", check_blocks},
    {"shares its material with others, in turn and at once", check_shared},
    {"waits when made paused, and ignores a second pause or resume", check_repeated},
    {"takes voices by the rule, across pauses", check_voices},
    {"judges notes from around a pause by what they have played", check_openings},
    {"does not judge them by what they would have played", check_heard_so_far},
    {"takes the oldest of equally quiet notes, counted by when they started", check_ties},
    {"leaves effects alone", check_effects},
    {"brings back the last of a great many notes", check_many},
    {"brings back the last note to a single voice", check_one_voice},
};

const char *test_place_name(size_t index)
{
    return index < sizeof(checks) / sizeof(*checks) ? checks[index].name : NULL;
}

const char *test_place(size_t index)
{
    problem[0] = 0;
    checks[index].run();
    return problem[0] ? problem : NULL;
}

int test_place_render(size_t frames, float *output)
{
    AkousMaterial *material = akous_material_create(48000, 9, 1, 0, 3, 0);
    AkousEffects *effects = akous_effects_create(9, 1, 1);
    AkousPerformance *performance = NULL;
    int ready = material && effects;
    if (ready) {
        AkousInstruments *set = akous_material_instruments(material);
        ready = akous_instrument(set, 0, 1, 1, 0, 0, 0, 0.2, 0.9, 0.1)
            && akous_oscillator(set, 0, 0, 1, 8, 4, 0.7, -0.5);
        akous_noise(set, 0, 0, 1, 0.25);
        akous_envelope(set, 0, 0, 240, 480, 0.75, 960);
        akous_event(material, 0, 0, 0, 1, 1, 57, 100);
        akous_event(material, 1, 700, 0, 2, 1, 64, 90);
        akous_event(material, 2, 1500, 0, 1, 0, 57, 0);
        akous_music_levels(material, 0, 0.5, 1);
        ready = ready && akous_prepare(material);
    }
    if (ready)
        performance = akous_performance_create(material, 8, 0, 0);
    if (performance) {
        akous_resume(performance);
        akous_render(performance, effects, frames, output);
    }
    ready = performance != NULL;
    akous_performance_destroy(performance);
    akous_effects_destroy(effects);
    akous_material_destroy(material);
    return ready;
}
