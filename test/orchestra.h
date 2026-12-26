#ifndef ORCHESTRA_H
#define ORCHESTRA_H

#include "akous_core.h"

/* What the checks in places.c and engine.c play: instruments, scores and performances of
 * them. All times are in frames. Running out of memory aborts. */

/* What went wrong first in the check that runs, or nothing. Only its own thread fails it. */
extern char problem[400];
void fail(const char *format, ...);
#define EXPECT(condition, ...) do { if (!(condition)) fail(__VA_ARGS__); } while (0)

#define NEVER UINT64_MAX
#define RATE 8010

typedef struct {
    unsigned key;
    int follow;
    unsigned keys[2], velocities[2];
    size_t lanes, takes;
    unsigned rate;
    size_t lengths[3];
    /* Start, end and crossfade, or zeros. */
    size_t loop[3];
    /* Every value of the recording, or zero for one that changes all the time. */
    float constant;
} Recorded;

/* An instrument with no waveform or noise has -1 there, and no filter or formant 0. */
typedef struct {
    int waveform, noise;
    size_t cut_group;
    double envelope[4];
    double cutoff, envelope_octaves, velocity_octaves;
    double formant, drive, level, pan;
    size_t sample_count;
    Recorded samples[2];
} Patch;

typedef struct {
    const Patch *patches;
    size_t count;
} Orchestra;

/* Plain: no noise, and one take in each sample. Rich has both, and its cutoff of
 * instrument 0 and levels of 1 and 4 are made to be moved. */
extern const Orchestra plain, rich;

/* Notes are paired with their note-offs by a number, which is any. */
typedef struct {
    uint64_t frame;
    size_t instrument, note;
    int on;
    unsigned key, velocity;
} Item;

typedef struct {
    uint64_t frame;
    size_t instrument;
    int setting;
    double value;
} Move;

typedef struct {
    Item *items;
    size_t count, room;
    Move moves[64];
    size_t move_count;
} Score;

void add_item(Score *score, Item item);
/* A note with a number of its own, and its note-off unless that is never. */
void add_note(Score *score, uint64_t start, uint64_t off, size_t instrument,
              unsigned key, unsigned velocity);
void add_move(Score *score, uint64_t frame, size_t instrument, int setting, double value);
/* Put the items and the moves in order of frame, keeping the order of those at one frame. */
void sort_score(Score *score);
void free_score(Score *score);

/* Whether an item is a note that comes back at a frame, worked out from the issue's
 * words by looking at every other item. */
int comes_back(const Orchestra *orchestra, const Score *score, size_t item, uint64_t frame);
int has_a_source(const Patch *patch, unsigned key, unsigned velocity);

/* How the music is mixed: with nothing in the way, quietly or at full level, or with groups
 * that drive, compress and have reverbs, and the default music bus. The loud ones are the same at four times the
 * level, with a ceiling of 0.4 or 0.7 in place of 0.5. */
enum { BARE, FULL, MIXED, LOUD, LOUDER };
AkousMaterial *prepare(const Orchestra *orchestra, const Score *score, int mix);
AkousMaterial *prepare_at(const Orchestra *orchestra, const Score *score, int mix, unsigned rate);

/* A performance, with effects that never sound. */
typedef struct {
    AkousPerformance *performance;
    AkousEffects *effects;
    int clamped;
} Playing;

Playing begin(const AkousMaterial *material, size_t voices, uint64_t frame, int playing);
void end(Playing *playing);
/* The next frames, in storage that the caller frees. */
float *next(Playing *playing, size_t frames);
void skip(Playing *playing, size_t frames);
void *obtain(size_t size);

/* An effect of two instruments, which are a level on both sides, or noise with everything that
 * needs room in a voice. */
typedef struct {
    double value;
    int rich, mono;
    unsigned key;
    double hold, release, cents, decibels;
    size_t limit;
} Sound;
AkousEffect *prepare_effect(Sound sound);

/* In losing.c. */
void check_loser(void);

/* The numbers from a seed. Each call gives the next, below a limit. */
uint64_t draw(uint64_t *seed, uint64_t limit);

#endif
