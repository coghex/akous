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
    *setting = (Setting){.value = value, .own = value, .geometric = geometric};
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
        setting->first = setting->next = index + 1;
    setting->last = index + 1;
}

/* Worked out from the start of the move each time, so that nothing adds up. */
static void follow(Setting *setting, double length, uint64_t frame)
{
    double elapsed = (double)(frame - setting->begun);
    setting->value = akous_between(setting->from, setting->to, setting->geometric,
                                   elapsed / length);
    setting->moving = elapsed < length;
}

int akous_setting_move(Setting *setting, const Change *changes, double length, uint64_t frame)
{
    int moved = setting->moving;
    while (setting->next && changes[setting->next - 1].frame <= frame) {
        const Change *change = &changes[setting->next - 1];
        if (setting->moving)
            follow(setting, length, change->frame);
        setting->from = setting->value;
        setting->to = change->value;
        setting->begun = change->frame;
        setting->moving = moved = 1;
        setting->next = change->next;
    }
    if (setting->moving)
        follow(setting, length, frame);
    return moved;
}

void akous_setting_rewind(Setting *setting)
{
    setting->value = setting->own;
    setting->moving = 0;
    setting->next = setting->first;
}
