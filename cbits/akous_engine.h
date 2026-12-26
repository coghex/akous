#ifndef AKOUS_ENGINE_H
#define AKOUS_ENGINE_H

#include "akous_core.h"

/* Plays music and effects live. One thread, the sender, puts requests about the music in a
 * queue of fixed size. Another, the audio thread, carries them out in order and makes the
 * output. It gives performances that it needs no more back through a second queue, and the
 * sender destroys them. Neither ever waits for the other, and the audio thread allocates and
 * frees nothing.
 *
 * Effects are apart from that. Any thread can trigger one, through a queue that is only for
 * this. Whoever does keeps what the trigger needs, and is told when the audio thread needs it
 * no more.
 *
 * The engine knows nothing about sound cards. */
typedef struct AkousEngine AkousEngine;

/* There is no track until the first is played. From then on there always is a current one. */
enum { AKOUS_NO_TRACK, AKOUS_STOPPED, AKOUS_PLAYING, AKOUS_PAUSED, AKOUS_FINISHED };

/* What each request does depends on what those before it have left:
 *
 *            no track   stopped         playing        paused        finished
 *   PLAY     playing from the beginning, whatever there was
 *   PAUSE    nothing    nothing         paused         nothing       nothing
 *   RESUME   nothing    playing         nothing        playing       nothing
 *   STOP     nothing    stopped at the beginning, whatever there was
 *   SEEK     nothing    stopped there   playing there  paused there  playing there
 *
 * A seek to the end or beyond finishes a track that is not stopped. A stopped track has no
 * performance, and only a position. It plays from there, or from the beginning if that is
 * the end. A track without any length is finished as soon as it plays. SET_LEVEL changes
 * the level of all music, SET_EFFECTS_LEVEL that of all effects, and NOTHING does nothing. */
enum { AKOUS_NOTHING, AKOUS_PLAY, AKOUS_PAUSE, AKOUS_RESUME, AKOUS_STOP, AKOUS_SEEK, AKOUS_SET_LEVEL,
       AKOUS_SET_EFFECTS_LEVEL };

/* How many requests the queue holds. */
#define AKOUS_REQUESTS 64
/* How many performances fade besides the current one. A request that needs one more waits,
 * and those after it wait behind it. */
#define AKOUS_FADING 4
/* The most performances that the engine can have been sent, and not yet have given back to
 * be collected. It is more than can sound, so that waiting for one always ends. */
#define AKOUS_PERFORMANCES 8
/* How many triggers can wait. */
#define AKOUS_TRIGGERS 64
/* How many numbers one call tries to get for a trigger. */
#define AKOUS_TRIES (4 * AKOUS_TRIGGERS)

/* What the audio thread has come to, at the end of a block. */
typedef struct {
    /* The number of the last request that it had carried out then. */
    uint64_t carried;
    uint64_t state;
    /* In frames, and both zero while there is no track. */
    uint64_t position, length;
    /* How many effects have been skipped so far. */
    uint64_t skipped;
    /* That of the report itself, which rises with every block. */
    uint64_t number;
} AkousReport;

/* A trigger of an effect, with its level and pan, which are in their ranges, and the time when
 * it is made. */
typedef struct {
    AkousCue *cue;
    double level, pan;
    uint64_t time;
} AkousCall;

/* For a number of voices for effects. */
size_t akous_engine_size(size_t effect_voices);
/* AKOUS_PERFORMANCES, for Haskell. */
size_t akous_engine_limit(void);
/* Set up an engine in memory of that size, aligned for any type. It has no other memory, so
 * nothing needs to be done before that is freed. The performances are still the sender's
 * then, wherever they are, and it destroys them once the audio thread has ended.
 *
 * The effects are the voices, of that number and at a level of one, that the engine plays
 * effects with. They must stay until the audio thread has ended. */
void akous_engine_prepare(AkousEngine *engine, unsigned rate, AkousEffects *effects,
                          size_t effect_voices);

/* For the sender: put a request in the queue. Returns zero if that is full. Numbers rise
 * from one request to the next, and the first is above zero.
 *
 * What starts or moves a track that is not stopped comes with a performance that waits,
 * paused, where the track goes on. That is a PLAY or a SEEK, or a RESUME after a STOP, but
 * not a SEEK to the end or beyond, nor any of a track without length. The frame is the place
 * that a SEEK asks for, or the length of the track to PLAY. The level, for SET_LEVEL, is
 * from 0 to 1, and so it is for SET_EFFECTS_LEVEL. The time is when it is sent, by the clock
 * of akous_engine_render_at. */
int akous_engine_send(AkousEngine *engine, uint64_t number, int kind,
                      AkousPerformance *performance, uint64_t frame, double level,
                      uint64_t time);
/* For the sender: a performance to destroy, or null if there is none now. */
AkousPerformance *akous_engine_collect(AkousEngine *engine);

/* For any thread, and several at once: put a trigger in the queue for them. Returns its number,
 * which counts the triggers from one, or zero if the queue is full. Triggers are carried out
 * in the order of their numbers, each at the start of a block. None waits for a request about
 * the music, nor for another thread that is in the middle of this.
 *
 * A call can lose each number that it tries to get to another one. It ends after AKOUS_TRIES
 * of them, and returns zero as if the queue were full. At least AKOUS_TRIES - AKOUS_TRIGGERS
 * other triggers have then been accepted since it began.
 *
 * The call, and the cue with its effect, must stay as they are for as long as
 * akous_engine_effects says that they are in use. */
uint64_t akous_engine_trigger(AkousEngine *engine, const AkousCall *call);
/* For any thread: which triggers are in use. Those are all with a number above the one that
 * this returns, which is that of the last trigger carried out, and those that a voice still
 * plays. The numbers of these are written to an array with room for one of each voice, and
 * how many they are to the count. A trigger that is not in use will never be again. */
uint64_t akous_engine_effects(const AkousEngine *engine, uint64_t *playing, size_t *count);

/* For any thread, at any time. */
void akous_engine_report(const AkousEngine *engine, AkousReport *report);
/* The same, for the number of the last request that is carried out. It rises at once, and
 * not at the end of the block like that of a report. */
uint64_t akous_engine_carried(const AkousEngine *engine);

/* For the audio thread: carry out the requests and triggers that are there, and give the next
 * frames of interleaved stereo.
 *
 * Music that is stopped or replaced, or that comes to its end, goes on as it was for 50 ms
 * and fades out in them. */
void akous_engine_render(AkousEngine *engine, size_t frames, float *output);
/* The same for frames that belong to a time that may have passed. Requests from after that
 * time are left for later, with all behind them, and so are triggers. */
void akous_engine_render_at(AkousEngine *engine, uint64_t time, size_t frames, float *output);
/* For the audio thread: until when nothing happens, which is the time of the next request or
 * trigger, or UINT64_MAX if none waits. Frames before that would change nothing that anybody
 * can see, and can be left out if nobody hears them. It is zero while something plays or fades,
 * while an effect sounds, and while either level moves. Only what dies away in paused music
 * stands still in the frames that are left out. */
uint64_t akous_engine_idle_until(const AkousEngine *engine);

#endif
