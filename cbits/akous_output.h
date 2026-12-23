#ifndef AKOUS_OUTPUT_H
#define AKOUS_OUTPUT_H

#include "akous_engine.h"

/* Where the engine's frames go: to the sound card, or nowhere. Without a sound card they are
 * still asked for in step with the clock, so music keeps its time. Whichever it is, one
 * thread at a time asks for them. */
typedef struct AkousOutput AkousOutput;

/* How to look for a sound card, as akous_cards.h describes it. Null is the usual way. */
typedef struct AkousCards AkousCards;

/* The clock, in nanoseconds, for the time of a request. */
uint64_t akous_now(void);

/* The rate without a sound card. */
#define AKOUS_SILENT_RATE 48000

size_t akous_output_size(void);

/* Open the default sound card at its own rate, or silence if none is wanted or none can be
 * opened. The memory has the size above and is aligned for any type. */
void akous_output_open(AkousOutput *output, int wanted, const AkousCards *cards);

/* The rate that the engine must have. It stays the same whatever becomes of the output. */
unsigned akous_output_rate(const AkousOutput *output);

/* From now on, ask an engine for frames. Call it once. Returns zero if there is no thread to
 * be had. */
int akous_output_start(AkousOutput *output, AkousEngine *engine);

/* Close the sound card, or stop the clock. When it returns, nothing uses the engine or the
 * output any more. */
void akous_output_close(AkousOutput *output);

/* Why there is no sound card though one was wanted, in one line, or null. Any thread may
 * ask, from when the output is open and for as long as its memory is there. */
const char *akous_output_problem(const AkousOutput *output);

#endif
