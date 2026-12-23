#ifndef AKOUS_MINIAUDIO_H
#define AKOUS_MINIAUDIO_H

/* miniaudio opens the sound card and does nothing else. miniaudio/miniaudio.h is version
 * 0.11.26, unchanged, with its license beside it. It comes from
 * https://github.com/mackron/miniaudio, tag 0.11.26, and its SHA-256 is
 * 6b376c7fbb1352ba1e0e432ab66069b335ea9405e45cb6c30b97ef0f3c9c3e0e.
 *
 * Only what playback needs is compiled. Every file that uses miniaudio includes it from
 * here, for the choices below change its types.
 *
 * Its null backend is left out: it opens without any sound card. The custom one lets a test
 * stand in for a sound card. */
#define MA_ENABLE_ONLY_SPECIFIC_BACKENDS
#define MA_ENABLE_COREAUDIO
#define MA_ENABLE_PULSEAUDIO
#define MA_ENABLE_ALSA
#define MA_ENABLE_CUSTOM
#define MA_NO_DECODING
#define MA_NO_ENCODING
#define MA_NO_GENERATION
#define MA_NO_RESOURCE_MANAGER
#define MA_NO_NODE_GRAPH
#define MA_NO_ENGINE

/* No warnings from here on, which is miniaudio alone. */
#pragma GCC system_header
#include "miniaudio/miniaudio.h"

#endif
