#ifndef AKOUS_SETTING_H
#define AKOUS_SETTING_H

#include <stddef.h>
#include <stdint.h>

/* The value at a part of the way, from zero to one, between two others: in a straight
 * line, or in octaves if it is geometric, and then both must be above zero. It is
 * exactly from at zero and to at one, and rounding never carries it beyond either. */
double akous_between(double from, double to, int geometric, double part);

/* A value that changes move. From the frame of a change it goes as akous_between does
 * from where it was to the change's value. It has the old value at that frame, and
 * exactly the new one once the length of a move has passed. A change during a move
 * starts from where the value is by then. */
typedef struct {
    uint64_t frame;
    double value;
    /* One more than the index of the setting's next change, or zero. */
    size_t next;
} Change;

typedef struct {
    double value;
    double own, from, to;
    uint64_t begun;
    int geometric, moving;
    /* Changes, counted like Change.next: the first and last of all, and the next to come. */
    size_t first, last, next;
} Setting;

void akous_setting_prepare(Setting *setting, double value, int geometric);

/* Changes are added in order of frame. Only the last at each frame is kept. */
void akous_setting_add(Setting *setting, Change *changes, size_t index,
                       uint64_t frame, double value);

/* Bring the value to a frame, which is never before that of the last call. The length of
 * a move is in frames and need not be whole. Returns zero if the value has not moved. */
int akous_setting_move(Setting *setting, const Change *changes, double length, uint64_t frame);

/* Go back to before the first change. */
void akous_setting_rewind(Setting *setting);

#endif
