#ifndef AKOUS_CARDS_H
#define AKOUS_CARDS_H

#include "akous_miniaudio.h"
#include "akous_output.h"

/* The backends of miniaudio to try, in order, and the configuration of its context, which
 * may be null. A sound card that asks for nothing for longer than the patience, in
 * milliseconds, has gone. The clock takes the place of akous_now, unless it is null. */
struct AkousCards {
    const ma_backend *backends;
    ma_uint32 count;
    const ma_context_config *config;
    unsigned patience;
    uint64_t (*clock)(void);
};

#endif
