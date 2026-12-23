#ifndef AKOUS_FORMANT_H
#define AKOUS_FORMANT_H

/* A band-pass filter that lets a steady tone at its own frequency through at its gain,
 * and less of what lies beside it for a higher q. */
typedef struct {
    double coefficient, damping, step, level, turn;
} Formant;

/* What a formant remembers of one signal. It is at rest when all zero. */
typedef struct {
    double state[2];
} Resonance;

/* The frequency is above zero and below half the rate, q is above zero, and the gain
 * is not negative. */
void akous_formant_prepare(Formant *formant, double hz, double q, double gain, unsigned rate);

/* Take the next sample of a signal and give the next of what comes through. */
double akous_formant_next(const Formant *formant, Resonance *resonance, double input);

#endif
