#include "akous_setting.h"

#include <math.h>

double akous_between(double from, double to, int geometric, double part)
{
    if (part >= 1.0)
        return to;
    double value = geometric ? from * pow(to / from, part) : from + (to - from) * part;
    return fmax(fmin(from, to), fmin(value, fmax(from, to)));
}

void akous_setting_prepare(Setting *setting, double value, int geometric)
{
    *setting = (Setting){.own = value, .geometric = geometric};
}

void akous_setting_add(Setting *setting, Change *changes, size_t index,
                       uint64_t frame, double value)
{
    if (setting->last && changes[setting->last - 1].frame == frame) {
        changes[setting->last - 1].value = value;
        return;
    }
    changes[index] = (Change){.frame = frame, .value = value};
    if (setting->last)
        changes[setting->last - 1].next = index + 1;
    else
        setting->first = index + 1;
    setting->last = index + 1;
}

Movement akous_setting_begin(const Setting *setting)
{
    return (Movement){.value = setting->own, .next = setting->first};
}

/* Worked out from the start of the move each time, so that nothing adds up. */
static void follow(const Setting *setting, Movement *movement, double length, uint64_t frame)
{
    double elapsed = (double)(frame - movement->begun);
    movement->value = akous_between(movement->from, movement->to, setting->geometric,
                                    elapsed / length);
    movement->moving = elapsed < length;
}

int akous_setting_move(const Setting *setting, Movement *movement, const Change *changes,
                       double length, uint64_t frame)
{
    int moved = movement->moving;
    while (movement->next && changes[movement->next - 1].frame <= frame) {
        const Change *change = &changes[movement->next - 1];
        if (movement->moving)
            follow(setting, movement, length, change->frame);
        movement->from = movement->value;
        movement->to = change->value;
        movement->begun = change->frame;
        movement->moving = moved = 1;
        movement->next = change->next;
    }
    if (movement->moving)
        follow(setting, movement, length, frame);
    return moved;
}
