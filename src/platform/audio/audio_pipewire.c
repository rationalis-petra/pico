#include "platform/signals.h"
#include "platform/audio.h"
#include "platform/memory/allocator.h"

#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include <pipewire/pipewire.h>
#include <spa/param/audio/format-utils.h>
#include <spa/pod/builder.h>
#include <spa/utils/result.h>

/* -------------------------------------------------------------------------
 * Helpers: Result / Option / String constructors
 * ------------------------------------------------------------------------- */

static AudioStatus status_ok(void) {
    return (AudioStatus){ .sort = Ok, .error = AudioErrorUnavailable };
}

static AudioStatus status_err(AudioError err) {
    return (AudioStatus){ .sort = Err, .error = err };
}

#define MAKE_RESULT(TYPE, RPrefix,PREFIX) \
    static RPrefix##Result PREFIX##_ok(TYPE val) { \
        RPrefix##Result r = {.sort = Ok, .val = val};   \
        return r; \
    } \
    static RPrefix##Result PREFIX##_err(AudioError err) { \
        RPrefix##Result r = {.sort = Err, .error = err};  \
        return r; \
    }

MAKE_RESULT(AudioDeviceSlice, AudioDevices, audio_devices);
MAKE_RESULT(AudioConfigSpace, AudioConfigSpace, audio_config_space);
MAKE_RESULT(IStreamOpen, IStreamOpen, istream_open);
MAKE_RESULT(OStreamOpen, OStreamOpen, ostream_open);
MAKE_RESULT(AudioEvents, AudioEvents, audio_events)
MAKE_RESULT(AudioTiming, AudioTiming, audio_timing)
MAKE_RESULT(uint32_t, AudioFrames, audio_frames)

// TODO: use the time header to get the time, rather than unix clock_gettime.
static uint64_t now_monotonic_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

// TODO: add hash function to string header.
static uint64_t hash_str_u64(const char *s) {
    uint64_t h = 14695981039346656037ULL;
    if (!s) return 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; ++p) {
        h ^= (uint64_t)(*p);
        h *= 1099511628211ULL;
    }
    return h ? h : 1ULL;
}

static size_t format_frame_bytes(AudioFormat fmt, uint32_t channels) {
    size_t sample_sz = 0;
    switch (fmt) {
        case FormatF32: sample_sz = sizeof(float); break;
        case FormatI16: sample_sz = sizeof(int16_t); break;
        case FormatI32: sample_sz = sizeof(int32_t); break;
        default:
            panic(mv_string("Invalid audio format"));
    }
    return sample_sz * (size_t)(channels ? channels : 1);
}

static enum spa_audio_format to_spa_format(AudioFormat fmt) {
    switch (fmt) {
        case FormatF32: return SPA_AUDIO_FORMAT_F32;
        case FormatI16: return SPA_AUDIO_FORMAT_S16;
        case FormatI32: return SPA_AUDIO_FORMAT_S32;
        default:        return SPA_AUDIO_FORMAT_F32;
    }
}

static AudioFormat from_spa_format(enum spa_audio_format fmt) {
    switch (fmt) {
        case SPA_AUDIO_FORMAT_S16: return FormatI16;
        case SPA_AUDIO_FORMAT_S32: return FormatI32;
        case SPA_AUDIO_FORMAT_F32:
        default:                   return FormatF32;
    }
}

static AudioFormatMask from_spa_format_mask(enum spa_audio_format fmt) {
    switch (fmt) {
        case SPA_AUDIO_FORMAT_S16: return FormatMaskI16;
        case SPA_AUDIO_FORMAT_S32: return FormatMaskI32;
        case SPA_AUDIO_FORMAT_F32: return FormatMaskF32;
        default:                   return 0;
    }
}

/* -------------------------------------------------------------------------
 * Lock-Free SPSC Frame Ring Buffer
 * ------------------------------------------------------------------------- */

typedef struct FrameRing {
    uint8_t *buffer;
    uint32_t capacity_frames; /* Power of two recommended; works for any > 0 */
    size_t frame_bytes;
    _Atomic uint64_t head; /* Write cursor (in frames) */
    _Atomic uint64_t tail; /* Read cursor (in frames) */
    _Atomic uint64_t total_written;
    _Atomic uint64_t total_read;
} FrameRing;

static bool ring_init(FrameRing *r, Allocator* a, uint32_t cap_frames, size_t frame_bytes) {
    if (cap_frames == 0 || frame_bytes == 0) return false;
    size_t bytes = cap_frames * frame_bytes;
    uint8_t *mem = mem_alloc(bytes, a);
    if (!mem) return false;
    memset(mem, 0, bytes);
    *r = (FrameRing) {
        .buffer = mem,
        .capacity_frames = cap_frames,
        .frame_bytes = frame_bytes,
    };
    atomic_init(&r->head, 0);
    atomic_init(&r->tail, 0);
    atomic_init(&r->total_written, 0);
    atomic_init(&r->total_read, 0);
    return true;
}

static void ring_destroy(FrameRing* r, Allocator* a) {
    if (r->buffer) {
        mem_free(r, a);
    }
    r->buffer = NULL;
    r->capacity_frames = 0;
}

static uint32_t ring_write_avail(const FrameRing* r) {
    uint64_t h = atomic_load_explicit(&r->head, memory_order_relaxed);
    uint64_t t = atomic_load_explicit(&r->tail, memory_order_acquire);
    uint64_t used = h - t;
    uint64_t cap = r->capacity_frames;
    return (used >= cap) ? 0 : (uint32_t)(cap - used);
}

static uint32_t ring_read_avail(const FrameRing* r) {
    uint64_t h = atomic_load_explicit(&r->head, memory_order_acquire);
    uint64_t t = atomic_load_explicit(&r->tail, memory_order_relaxed);
    uint64_t used = h - t;
    return (uint32_t)used;
}

/* Contiguous writable span up to `max_frames` */
static uint32_t ring_begin_write(const FrameRing *r, uint32_t max_frames, uint8_t **out_ptr) {
    uint32_t avail = ring_write_avail(r);
    uint32_t want = (max_frames < avail) ? max_frames : avail;
    if (want == 0) {
        *out_ptr = NULL;
        return 0;
    }
    uint64_t h = atomic_load_explicit(&r->head, memory_order_relaxed);
    uint32_t idx = (uint32_t)(h % r->capacity_frames);
    uint32_t contig = r->capacity_frames - idx;
    uint32_t n = (want < contig) ? want : contig;
    *out_ptr = r->buffer + ((size_t)idx * r->frame_bytes);
    return n;
}

static void ring_commit_write(FrameRing *r, uint32_t frames) {
    uint64_t h = atomic_load_explicit(&r->head, memory_order_relaxed);
    atomic_store_explicit(&r->head, h + frames, memory_order_release);
    atomic_fetch_add_explicit(&r->total_written, frames, memory_order_relaxed);
}

/* Contiguous readable span up to `max_frames` */
static uint32_t ring_begin_read(const FrameRing *r, uint32_t max_frames, const uint8_t **out_ptr) {
    uint32_t avail = ring_read_avail(r);
    uint32_t want = (max_frames < avail) ? max_frames : avail;
    if (want == 0) {
        *out_ptr = NULL;
        return 0;
    }
    uint64_t t = atomic_load_explicit(&r->tail, memory_order_relaxed);
    uint32_t idx = (uint32_t)(t % r->capacity_frames);
    uint32_t contig = r->capacity_frames - idx;
    uint32_t n = (want < contig) ? want : contig;
    *out_ptr = r->buffer + ((size_t)idx * r->frame_bytes);
    return n;
}

static void ring_commit_read(FrameRing *r, uint32_t frames) {
    uint64_t t = atomic_load_explicit(&r->tail, memory_order_relaxed);
    atomic_store_explicit(&r->tail, t + frames, memory_order_release);
    atomic_fetch_add_explicit(&r->total_read, frames, memory_order_relaxed);
}

/* Producer helper for input (RT thread): drops oldest frames on overrun */
static void ring_push_overwrite(FrameRing *r, const uint8_t *src, uint32_t frames,
                                _Atomic uint64_t *overrun_events,
                                _Atomic uint64_t *overrun_frames) {
    if (frames == 0 || r->capacity_frames == 0) return;
    if (frames > r->capacity_frames) {
        uint32_t excess = frames - r->capacity_frames;
        src += (size_t)excess * r->frame_bytes;
        frames = r->capacity_frames;
        atomic_fetch_add_explicit(overrun_events, 1, memory_order_relaxed);
        atomic_fetch_add_explicit(overrun_frames, excess, memory_order_relaxed);
    }

    uint32_t avail = ring_write_avail(r);
    if (frames > avail) {
        uint32_t drop = frames - avail;
        uint64_t t = atomic_load_explicit(&r->tail, memory_order_relaxed);
        atomic_store_explicit(&r->tail, t + drop, memory_order_release);
        atomic_fetch_add_explicit(overrun_events, 1, memory_order_relaxed);
        atomic_fetch_add_explicit(overrun_frames, drop, memory_order_relaxed);
    }

    uint32_t rem = frames;
    while (rem > 0) {
        uint8_t *dst = NULL;
        uint32_t n = ring_begin_write(r, rem, &dst);
        if (n == 0) break;
        memcpy(dst, src, (size_t)n * r->frame_bytes);
        ring_commit_write(r, n);
        src += (size_t)n * r->frame_bytes;
        rem -= n;
    }
}

/* Consumer helper for output (RT thread): fills silence on underrun */
static void ring_pop_or_silence(FrameRing *r, uint8_t *dst, uint32_t frames,
                                  _Atomic uint64_t *underrun_events,
                                  _Atomic uint64_t *underrun_frames) {
    if (frames == 0 || r->capacity_frames == 0) return;
    uint32_t rem = frames;
    uint32_t got_total = 0;

    while (rem > 0) {
        const uint8_t *src = NULL;
        uint32_t n = ring_begin_read(r, rem, &src);
        if (n == 0) break;
        memcpy(dst, src, (size_t)n * r->frame_bytes);
        ring_commit_read(r, n);
        dst += (size_t)n * r->frame_bytes;
        rem -= n;
        got_total += n;
    }

    if (rem > 0) {
        memset(dst, 0, (size_t)rem * r->frame_bytes);
        if (got_total > 0 || atomic_load_explicit(&r->total_written, memory_order_acquire) > 0) {
            atomic_fetch_add_explicit(underrun_events, 1, memory_order_relaxed);
            atomic_fetch_add_explicit(underrun_frames, rem, memory_order_relaxed);
        }
    }
}

/* -------------------------------------------------------------------------
 * Internal Stream & System State
 * ------------------------------------------------------------------------- */

#define MAX_LINKED_STREAMS 16

typedef struct PwAudioStream {
    AudioDirection direction;
    uint32_t target_node_id; /* PW_ID_ANY for virtual default */
    AudioConfig config;
    FrameRing ring;

    struct pw_thread_loop *loop;
    struct pw_context *context;
    struct pw_core *core;
    struct pw_stream *stream;
    struct spa_hook stream_listener;

    pthread_mutex_t state_mtx;
    bool running;
    bool stream_ready;

    /* Atomic telemetry & events */
    _Atomic uint64_t underrun_events;
    _Atomic uint64_t underrun_frames;
    _Atomic uint64_t overrun_events;
    _Atomic uint64_t overrun_frames;
    _Atomic uint32_t pending_event_flags;
    _Atomic uint64_t rt_samples_processed;
    _Atomic uint64_t last_bus_ns;
    _Atomic int64_t  last_delay_frames;

    /* Optional updated config on route/format change */
    pthread_mutex_t event_mtx;
    bool has_new_config;
    AudioConfig new_config;

    /* Link group tracking */
    struct PwAudioStream *link_peers[MAX_LINKED_STREAMS];
    size_t link_count;
} PwAudioStream;

struct AudioIStream {
    PwAudioStream base;
};

struct AudioOStream {
    PwAudioStream base;
};

typedef struct PwAudioSystem {
    Allocator* gpa;
    bool initialized;
    pthread_mutex_t mtx;
} PwAudioSystem;

static PwAudioSystem g_audio = { .initialized = false };

static PwAudioStream* stream_base_from_handle(AudioStream s) {
    return (s.direction == AudioSource) ? &s.istream->base : &s.ostream->base;
}

static void record_event_flag(PwAudioStream* stream, AudioEventFlags flag) {
    atomic_fetch_or_explicit(&stream->pending_event_flags, (uint32_t)flag, memory_order_release);
}

/* -------------------------------------------------------------------------
 * PipeWire Stream Callbacks (RT / Graph Thread)
 * ------------------------------------------------------------------------- */

static void on_stream_state_changed(void *userdata, enum pw_stream_state old,
                                    enum pw_stream_state state, const char *error) {
    (void)old;
    PwAudioStream* stream = userdata;
    if (state == PW_STREAM_STATE_STREAMING) {
        pthread_mutex_lock(&stream->state_mtx);
        stream->stream_ready = true;
        pthread_mutex_unlock(&stream->state_mtx);
    } else if (state == PW_STREAM_STATE_ERROR) {
        (void)error;
        record_event_flag(stream, AudioInterrupted);
    }
}

/**
 * 
 */
static void on_stream_param_changed(void *userdata, uint32_t id, const struct spa_pod *param) {
    PwAudioStream* stream = userdata;
    if (!param || id != SPA_PARAM_Format) return;

    struct spa_audio_info info = {};
    if (spa_format_audio_parse(param, &info) < 0) return;
    if (info.media_subtype != SPA_MEDIA_SUBTYPE_raw) return;

    AudioFormat fmt = from_spa_format(info.info.raw.format);
    uint32_t rate = info.info.raw.rate ? info.info.raw.rate : stream->config.sample_rate;
    uint32_t ch   = info.info.raw.channels ? info.info.raw.channels : stream->config.channels;

    pthread_mutex_lock(&stream->event_mtx);
    if (fmt != stream->config.format || rate != stream->config.sample_rate || ch != stream->config.channels) {
        stream->new_config = stream->config;
        stream->new_config.format = fmt;
        stream->new_config.sample_rate = rate;
        stream->new_config.channels = ch;
        stream->has_new_config = true;
        record_event_flag(stream, AudioRouteChanged);
    }
    pthread_mutex_unlock(&stream->event_mtx);
}

static void update_stream_timing_from_pw(PwAudioStream* stream) {
    if (!stream->stream) return;
    struct pw_time pwt;
    memset(&pwt, 0, sizeof(pwt));
    if (pw_stream_get_time_n(stream->stream, &pwt, sizeof(pwt)) == 0) {
        uint64_t bus_ns = (pwt.now != 0) ? (uint64_t)pwt.now : now_monotonic_ns();
        atomic_store_explicit(&stream->last_bus_ns, bus_ns, memory_order_release);
        int64_t delay_f = 0;
        if (pwt.rate.denom > 0 && stream->config.sample_rate > 0) {
            delay_f = (int64_t)(((double)pwt.delay * (double)pwt.rate.num * (double)stream->config.sample_rate) /
                                (double)pwt.rate.denom);
        }
        atomic_store_explicit(&stream->last_delay_frames, delay_f, memory_order_release);
    } else {
        atomic_store_explicit(&stream->last_bus_ns, now_monotonic_ns(), memory_order_release);
    }
}

static void on_stream_process(void *userdata) {
    PwAudioStream* stream = userdata;
    struct pw_buffer *pw_buf = pw_stream_dequeue_buffer(stream->stream);
    if (!pw_buf) return;

    struct spa_buffer *spa_buf = pw_buf->buffer;
    if (!spa_buf || spa_buf->n_datas == 0 || !spa_buf->datas[0].data) {
        pw_stream_queue_buffer(stream->stream, pw_buf);
        return;
    }

    struct spa_data *d = &spa_buf->datas[0];
    size_t fbytes = format_frame_bytes(stream->config.format, stream->config.channels);
    if (fbytes == 0) fbytes = sizeof(float);

    update_stream_timing_from_pw(stream);

    if (stream->direction == AudioSink) {
        uint32_t max_frames = d->maxsize / (uint32_t)fbytes;
        uint32_t req_frames = (pw_buf->requested > 0 && (uint32_t)pw_buf->requested < max_frames)
                                  ? (uint32_t)pw_buf->requested
                                  : max_frames;
        if (req_frames == 0) req_frames = max_frames;

        ring_pop_or_silence(&stream->ring, (uint8_t *)d->data, req_frames,
                              &stream->underrun_events, &stream->underrun_frames);

        d->chunk->offset = 0;
        d->chunk->stride = (int32_t)fbytes;
        d->chunk->size   = req_frames * (uint32_t)fbytes;
        atomic_fetch_add_explicit(&stream->rt_samples_processed, req_frames, memory_order_relaxed);
    } else {
        uint32_t avail_frames = d->chunk ? (d->chunk->size / (uint32_t)fbytes) : 0;
        if (avail_frames > 0) {
            const uint8_t *src = (const uint8_t *)d->data + (d->chunk ? d->chunk->offset : 0);
            ring_push_overwrite(&stream->ring, src, avail_frames,
                                &stream->overrun_events, &stream->overrun_frames);
            atomic_fetch_add_explicit(&stream->rt_samples_processed, avail_frames, memory_order_relaxed);
        }
    }

    pw_stream_queue_buffer(stream->stream, pw_buf);
}

static const struct pw_stream_events g_stream_events = {
    .version = PW_VERSION_STREAM_EVENTS,
    .state_changed = on_stream_state_changed,
    .param_changed = on_stream_param_changed,
    .process = on_stream_process,
};

/* -------------------------------------------------------------------------
 * System Init / Teardown
 * ------------------------------------------------------------------------- */

AudioStatus init_audio_system(Allocator *a) {
    if (!a) {
        return status_err(AudioErrorInvalidConfig);
    }
    if (!g_audio.initialized) {
        pthread_mutex_init(&g_audio.mtx, NULL);
    }
    pthread_mutex_lock(&g_audio.mtx);
    pw_init(NULL, NULL);
    g_audio.gpa = a;
    g_audio.initialized = true;
    pthread_mutex_unlock(&g_audio.mtx);
    return status_ok();
}

void teardown_audio_system(void) {
    if (!g_audio.initialized) return;
    pthread_mutex_lock(&g_audio.mtx);
    pw_deinit();
    g_audio.gpa = NULL;
    g_audio.initialized = false;
    pthread_mutex_unlock(&g_audio.mtx);
    pthread_mutex_destroy(&g_audio.mtx);
}

/* -------------------------------------------------------------------------
 * Device Enumeration (includes virtual default device)
 * ------------------------------------------------------------------------- */

typedef struct {
    struct pw_main_loop* loop;
    struct pw_core*      core;
    struct pw_context*   context;
    struct pw_registry*  registry;
    struct spa_hook reg_listener;
    int sync_seq;
    bool done;
    Allocator* gpa;
    AudioDeviceInfo *items;
    size_t count;
    size_t cap;
    bool has_default_sink;
    bool has_default_source;
} EnumCtx;

static bool enum_push_device(EnumCtx *ctx, AudioDevice dev, uint64_t sync_id,
                             const char *name, bool is_default) {
    if (ctx->count == ctx->cap) {
        size_t next_cap = ctx->cap ? ctx->cap * 2 : 8;
        AudioDeviceInfo *next = mem_alloc(next_cap * sizeof(AudioDeviceInfo), ctx->gpa);
        if (!next) return false;
        if (ctx->items && ctx->count > 0) {
            memcpy(next, ctx->items, ctx->count * sizeof(AudioDeviceInfo));
            mem_free(ctx->items, ctx->gpa);
        }
        ctx->items = next;
        ctx->cap = next_cap;
    }

    String str_name = mk_string(name ? name : "Audio Device", ctx->gpa);
    AudioDeviceInfo info = {
        .device = dev,
        .sync_id = (U64Option){ .type = (sync_id != 0) ? Some : None, .val = sync_id },
        .name = str_name,
        .is_default = is_default,
    };
    memcpy(&ctx->items[ctx->count], &info, sizeof(info));
    ctx->count++;
    return true;
}

static void on_registry_global(void *data, uint32_t id, uint32_t permissions,
                               const char *type, uint32_t version,
                               const struct spa_dict *props) {
    (void)permissions;
    (void)version;
    EnumCtx *ctx = (EnumCtx *)data;
    if (!type || !props || strcmp(type, PW_TYPE_INTERFACE_Node) != 0) return;

    const char *media_class = spa_dict_lookup(props, PW_KEY_MEDIA_CLASS);
    if (!media_class) return;

    bool is_sink   = (strstr(media_class, "Audio/Sink") != NULL);
    bool is_source = (strstr(media_class, "Audio/Source") != NULL) ||
                     (strstr(media_class, "Audio/Duplex") != NULL);
    if (!is_sink && !is_source) return;

    const char *desc = spa_dict_lookup(props, PW_KEY_NODE_DESCRIPTION);
    const char *nick = spa_dict_lookup(props, PW_KEY_NODE_NICK);
    const char *name = spa_dict_lookup(props, PW_KEY_NODE_NAME);
    const char *label = desc ? desc : (nick ? nick : (name ? name : "PipeWire Node"));

    const char *group = spa_dict_lookup(props, PW_KEY_NODE_GROUP);
    const char *serial = spa_dict_lookup(props, PW_KEY_OBJECT_SERIAL);
    uint64_t sync_id = group ? hash_str_u64(group) : hash_str_u64(serial ? serial : name);

    if (is_sink) {
        AudioDevice dev = {
            .direction = AudioSink,
            .out_device = (AudioOutputDeviceId){ .id = id },
        };
        enum_push_device(ctx, dev, sync_id, label, false);
    }
    if (is_source) {
        AudioDevice dev = {
            .direction = AudioSource,
            .in_device = (AudioInputDeviceId){ .id = id },
        };
        enum_push_device(ctx, dev, sync_id, label, false);
    }
}

static void on_core_done(void *data, uint32_t id, int seq) {
    EnumCtx *ctx = (EnumCtx *)data;
    if (id == PW_ID_CORE && seq == ctx->sync_seq) {
        ctx->done = true;
        pw_main_loop_quit(ctx->loop);
    }
}

static const struct pw_registry_events g_reg_events = {
    .version = PW_VERSION_REGISTRY_EVENTS,
    .global = on_registry_global,
};

static const struct pw_core_events g_core_events = {
    .version = PW_VERSION_CORE_EVENTS,
    .done = on_core_done,
};

AudioDevicesResult get_audio_devices(Allocator *a) {
    if (!g_audio.initialized || !a) {
        return audio_devices_err(AudioErrorState);
    }

    EnumCtx ctx;
    memset(&ctx, 0, sizeof(ctx));
    ctx.gpa = a;

    ctx.loop = pw_main_loop_new(NULL);
    if (!ctx.loop) return audio_devices_err(AudioErrorNoMem);

    ctx.context = pw_context_new(pw_main_loop_get_loop(ctx.loop), NULL, 0);
    if (!ctx.context) {
        pw_main_loop_destroy(ctx.loop);
        return audio_devices_err(AudioErrorOS);
    }

    ctx.core = pw_context_connect(ctx.context, NULL, 0);
    if (!ctx.core) {
        pw_context_destroy(ctx.context);
        pw_main_loop_destroy(ctx.loop);
        return audio_devices_err(AudioErrorUnavailable);
    }

    struct spa_hook core_listener;
    memset(&core_listener, 0, sizeof(core_listener));
    pw_core_add_listener(ctx.core, &core_listener, &g_core_events, &ctx);

    ctx.registry = pw_core_get_registry(ctx.core, PW_VERSION_REGISTRY, 0);
    if (!ctx.registry) {
        pw_core_disconnect(ctx.core);
        pw_context_destroy(ctx.context);
        pw_main_loop_destroy(ctx.loop);
        return audio_devices_err(AudioErrorOS);
    }

    pw_registry_add_listener(ctx.registry, &ctx.reg_listener, &g_reg_events, &ctx);
    ctx.sync_seq = pw_core_sync(ctx.core, PW_ID_CORE, 0);

    if (!ctx.done) {
        pw_main_loop_run(ctx.loop);
    }

    spa_hook_remove(&ctx.reg_listener);
    spa_hook_remove(&core_listener);
    pw_proxy_destroy((struct pw_proxy *)ctx.registry);
    pw_core_disconnect(ctx.core);
    pw_context_destroy(ctx.context);
    pw_main_loop_destroy(ctx.loop);

    /* Always expose virtual default sink & source for PipeWire */
    AudioDevice def_out = { .direction = AudioSink, .out_device = { .id = PW_ID_ANY } };
    AudioDevice def_in  = { .direction = AudioSource, .in_device = { .id = PW_ID_ANY } };
    if (!enum_push_device(&ctx, def_out, 0, "Default Output (PipeWire)", true) ||
        !enum_push_device(&ctx, def_in,  0, "Default Input (PipeWire)",  true)) {
        return audio_devices_err(AudioErrorNoMem);
    }

    AudioDeviceSlice slice = {
        .data = ctx.items,
        .len = ctx.count,
    };
    return audio_devices_ok(slice);
}

/* -------------------------------------------------------------------------
 * Configuration Space Negotiation
 * ------------------------------------------------------------------------- */

static uint32_t clamp_u32(uint32_t v, uint32_t lo, uint32_t hi) {
    if (lo > hi) return lo;
    if (v < lo) return lo;
    if (v > hi) return hi;
    return v;
}

AudioConfigSpaceResult get_audio_space(AudioDevice device, AudioConstraints constraints) {
    (void)device;
    AudioConfigSpace space = {
        .formats = (AudioFormatMask)(FormatMaskF32 | FormatMaskI16 | FormatMaskI32),
        .sample_range = (AudioRange){ .min = 8000, .max = 192000 },
        .channels = (AudioRange){ .min = 1, .max = 8 },
        .period_frames = (AudioRange){ .min = 64, .max = 8192 },
        .buffer_frames = (AudioRange){ .min = 128, .max = 32768 },
    };

    if (constraints.formats != 0) {
        space.formats = (AudioFormatMask)(space.formats & constraints.formats);
        if (space.formats == 0) {
            return audio_config_space_err(AudioErrorInvalidConfig);
        }
    }

    if (constraints.sample_range.type == Some) {
        uint32_t lo = clamp_u32(constraints.sample_range.val.min, space.sample_range.min, space.sample_range.max);
        uint32_t hi = clamp_u32(constraints.sample_range.val.max, space.sample_range.min, space.sample_range.max);
        if (lo > hi) return audio_config_space_err(AudioErrorInvalidConfig);
        space.sample_range = (AudioRange){ .min = lo, .max = hi };
    }

    if (constraints.channels.type == Some) {
        uint32_t lo = clamp_u32(constraints.channels.val.min, space.channels.min, space.channels.max);
        uint32_t hi = clamp_u32(constraints.channels.val.max, space.channels.min, space.channels.max);
        if (lo > hi) return audio_config_space_err(AudioErrorInvalidConfig);
        space.channels = (AudioRange){ .min = lo, .max = hi };
    }

    if (constraints.period_frames.type == Some) {
        uint32_t lo = clamp_u32(constraints.period_frames.val.min, space.period_frames.min, space.period_frames.max);
        uint32_t hi = clamp_u32(constraints.period_frames.val.max, space.period_frames.min, space.period_frames.max);
        if (lo > hi) return audio_config_space_err(AudioErrorInvalidConfig);
        space.period_frames = (AudioRange){ .min = lo, .max = hi };
    }

    if (constraints.buffer_frames.type == Some) {
        uint32_t lo = clamp_u32(constraints.buffer_frames.val.min, space.buffer_frames.min, space.buffer_frames.max);
        uint32_t hi = clamp_u32(constraints.buffer_frames.val.max, space.buffer_frames.min, space.buffer_frames.max);
        if (lo > hi) return audio_config_space_err(AudioErrorInvalidConfig);
        space.buffer_frames = (AudioRange){ .min = lo, .max = hi };
    }

    return audio_config_space_ok(space);
}

static AudioFormat pick_format_in_space(AudioConfigSpace space, AudioFormat desired) {
    AudioFormatMask dmask = from_spa_format_mask(to_spa_format(desired));
    if (dmask & space.formats) return desired;
    if (space.formats & FormatMaskF32) return FormatF32;
    if (space.formats & FormatMaskI16) return FormatI16;
    return FormatI32;
}

static AudioConfig resolve_config(AudioConfigSpace space, AudioConfig desired) {
    AudioConfig out = desired;
    out.format = pick_format_in_space(space, desired.format);
    out.sample_rate = clamp_u32(
        desired.sample_rate ? desired.sample_rate : 48000,
        space.sample_range.min, space.sample_range.max);
    out.channels = clamp_u32(
        desired.channels ? desired.channels : 2,
        space.channels.min, space.channels.max);
    out.period_frames = clamp_u32(
        desired.period_frames ? desired.period_frames : 256,
        space.period_frames.min, space.period_frames.max);
    out.buffer_frames = clamp_u32(
        desired.buffer_frames ? desired.buffer_frames : (out.period_frames * 4),
        space.buffer_frames.min, space.buffer_frames.max);
    if (out.buffer_frames < out.period_frames) {
        out.buffer_frames = out.period_frames;
    }
    if (out.ring_frames == 0) {
        out.ring_frames = out.buffer_frames * 2;
        if (out.ring_frames < 4096) out.ring_frames = 4096;
    }
    return out;
}

/* -------------------------------------------------------------------------
 * Stream Open / Close / Start / Stop / Link / Unlink
 * ------------------------------------------------------------------------- */

static AudioError open_pw_stream_base(PwAudioStream* stream,
                                     AudioDirection dir,
                                     uint32_t node_id,
                                     AudioConfigSpace space,
                                     AudioConfig desired) {
    if (!g_audio.initialized) {
        return AudioErrorState;
    }
    if (space.formats == 0) {
        return AudioErrorInvalidConfig;
    }

    *stream = (PwAudioStream) {
        .direction = dir,
        .target_node_id = node_id ? node_id : PW_ID_ANY,
        .config = resolve_config(space, desired),
    };

    size_t fbytes = format_frame_bytes(stream->config.format, stream->config.channels);
    if (!ring_init(&stream->ring, g_audio.gpa, stream->config.ring_frames, fbytes)) {
        return AudioErrorNoMem;
    }

    pthread_mutex_init(&stream->state_mtx, NULL);
    pthread_mutex_init(&stream->event_mtx, NULL);
    atomic_init(&stream->underrun_events, 0);
    atomic_init(&stream->underrun_frames, 0);
    atomic_init(&stream->overrun_events, 0);
    atomic_init(&stream->overrun_frames, 0);
    atomic_init(&stream->pending_event_flags, 0);
    atomic_init(&stream->rt_samples_processed, 0);
    atomic_init(&stream->last_bus_ns, now_monotonic_ns());
    atomic_init(&stream->last_delay_frames, 0);

    stream->loop = pw_thread_loop_new("stdlib-pw-audio", NULL);
    if (!stream->loop) {
        ring_destroy(&stream->ring, g_audio.gpa);
        return AudioErrorOS;
    }

    pw_thread_loop_lock(stream->loop);
    stream->context = pw_context_new(pw_thread_loop_get_loop(stream->loop), NULL, 0);
    if (!stream->context) {
        pw_thread_loop_unlock(stream->loop);
        pw_thread_loop_destroy(stream->loop);
        ring_destroy(&stream->ring, g_audio.gpa);
        return AudioErrorOS;
    }

    stream->core = pw_context_connect(stream->context, NULL, 0);
    if (!stream->core) {
        pw_context_destroy(stream->context);
        pw_thread_loop_unlock(stream->loop);
        pw_thread_loop_destroy(stream->loop);
        ring_destroy(&stream->ring, g_audio.gpa);
        return AudioErrorUnavailable;
    }

    char latency_buf[64];
    snprintf(latency_buf, sizeof(latency_buf), "%u/%u", stream->config.period_frames, stream->config.sample_rate);

    struct pw_properties *props = pw_properties_new(
        PW_KEY_MEDIA_TYPE, "Audio",
        PW_KEY_MEDIA_CATEGORY, (dir == AudioSink) ? "Playback" : "Capture",
        PW_KEY_MEDIA_ROLE, "Game",
        PW_KEY_NODE_LATENCY, latency_buf,
        NULL);

    if (stream->target_node_id != PW_ID_ANY) {
        char target_buf[32];
        snprintf(target_buf, sizeof(target_buf), "%u", stream->target_node_id);
        pw_properties_set(props, PW_KEY_TARGET_OBJECT, target_buf);
    }

    stream->stream = pw_stream_new(stream->core, (dir == AudioSink) ? "stdlib-sink" : "stdlib-source", props);
    if (!stream->stream) {
        pw_core_disconnect(stream->core);
        pw_context_destroy(stream->context);
        pw_thread_loop_unlock(stream->loop);
        pw_thread_loop_destroy(stream->loop);
        ring_destroy(&stream->ring, g_audio.gpa);
        return AudioErrorOS;
    }

    pw_stream_add_listener(stream->stream, &stream->stream_listener, &g_stream_events, stream);

    uint8_t pod_buf[1024];
    struct spa_pod_builder pod_builder = SPA_POD_BUILDER_INIT(pod_buf, sizeof(pod_buf));
    struct spa_audio_info_raw raw_info = {
        .format = to_spa_format(stream->config.format),
        .rate = stream->config.sample_rate,
        .channels = stream->config.channels,
    };
    const struct spa_pod *params[1];
    params[0] = spa_format_audio_raw_build(&pod_builder, SPA_PARAM_EnumFormat, &raw_info);

    enum pw_stream_flags flags = (enum pw_stream_flags)(
        PW_STREAM_FLAG_AUTOCONNECT |
        PW_STREAM_FLAG_MAP_BUFFERS |
        PW_STREAM_FLAG_RT_PROCESS);

    int res = pw_stream_connect(
        stream->stream,
        (dir == AudioSink) ? PW_DIRECTION_OUTPUT : PW_DIRECTION_INPUT,
        PW_ID_ANY,
        flags,
        params,
        1);

    pw_thread_loop_unlock(stream->loop);

    if (res < 0) {
        audio_stream_close((AudioStream){
            .direction = dir,
            .istream = (AudioIStream*)stream,
        });
        return AudioErrorUnavailable;
    }

    if (pw_thread_loop_start(stream->loop) < 0) {
        audio_stream_close((AudioStream){
            .direction = dir,
            .istream = (AudioIStream *)stream,
        });
        return AudioErrorOS;
    }

    return AudioErrorUnavailable; /* Unused on success */
}

IStreamOpenResult audio_istream_open(AudioInputDeviceId device, AudioConfigSpace space, AudioConfig desired) {
    if (!g_audio.initialized) {
        return istream_open_err(AudioErrorState);
    }
    AudioIStream* s = mem_alloc(sizeof(AudioIStream), g_audio.gpa);
    if (!s) return istream_open_err(AudioErrorNoMem);

    AudioError err = open_pw_stream_base(&s->base, AudioSource, device.id, space, desired);
    if (err != AudioErrorUnavailable && s->base.loop == NULL) {
        mem_free(s, g_audio.gpa);
        return istream_open_err(err);
    }

    return istream_open_ok((IStreamOpen){
        .stream = s,
        .config = s->base.config,
    });
}

OStreamOpenResult audio_ostream_open(AudioOutputDeviceId device, AudioConfigSpace space, AudioConfig desired) {
    if (!g_audio.initialized) {
        return ostream_open_err(AudioErrorState);
    }
    AudioOStream *s = mem_alloc(sizeof(AudioOStream), g_audio.gpa);
    if (!s) return ostream_open_err(AudioErrorNoMem);

    AudioError err = open_pw_stream_base(&s->base, AudioSink, device.id, space, desired);
    if (err != AudioErrorUnavailable && s->base.loop == NULL) {
        mem_free(s, g_audio.gpa);
        return ostream_open_err(err);
    }

    return ostream_open_ok((OStreamOpen){
        .stream = s,
        .config = s->base.config,
    });
}

void audio_stream_close(AudioStream stream_handle) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return;

    audio_stream_unlink(stream_handle);

    if (stream->loop) {
        pw_thread_loop_stop(stream->loop);
        pw_thread_loop_lock(stream->loop);
        if (stream->stream) {
            pw_stream_disconnect(stream->stream);
            spa_hook_remove(&stream->stream_listener);
            pw_stream_destroy(stream->stream);
            stream->stream = NULL;
        }
        if (stream->core) {
            pw_core_disconnect(stream->core);
            stream->core = NULL;
        }
        if (stream->context) {
            pw_context_destroy(stream->context);
            stream->context = NULL;
        }
        pw_thread_loop_unlock(stream->loop);
        pw_thread_loop_destroy(stream->loop);
        stream->loop = NULL;
    }

    ring_destroy(&stream->ring, g_audio.gpa);
    pthread_mutex_destroy(&stream->state_mtx);
    pthread_mutex_destroy(&stream->event_mtx);

    // The union is just to get different types out; same underlying
    // representation so we can choose arbitrarily.
    void* data = stream_handle.istream;
    mem_free(data, g_audio.gpa);
}

static AudioStatus set_single_stream_active(PwAudioStream* stream, bool active) {
    if (!stream || !stream->stream || !stream->loop) return status_err(AudioErrorState);

    pthread_mutex_lock(&stream->state_mtx);
    if (stream->running == active) {
        pthread_mutex_unlock(&stream->state_mtx);
        return status_ok();
    }
    pthread_mutex_unlock(&stream->state_mtx);

    pw_thread_loop_lock(stream->loop);
    int res = pw_stream_set_active(stream->stream, active);
    pw_thread_loop_unlock(stream->loop);

    if (res < 0) return status_err(AudioErrorOS);

    pthread_mutex_lock(&stream->state_mtx);
    stream->running = active;
    pthread_mutex_unlock(&stream->state_mtx);
    return status_ok();
}

AudioStatus audio_stream_start(AudioStream stream_handle) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return status_err(AudioErrorState);

    AudioStatus st = set_single_stream_active(stream, true);
    if (st.sort != Ok) return st;

    for (size_t i = 0; i < stream->link_count; ++i) {
        PwAudioStream* peer = stream->link_peers[i];
        if (peer && peer != stream) {
            AudioStatus pst = set_single_stream_active(peer, true);
            if (pst.sort != Ok) return pst;
        }
    }
    return status_ok();
}

AudioStatus audio_stream_stop(AudioStream stream_handle) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return status_err(AudioErrorState);

    AudioStatus st = set_single_stream_active(stream, false);
    if (st.sort != Ok) return st;

    for (size_t i = 0; i < stream->link_count; ++i) {
        PwAudioStream* peer = stream->link_peers[i];
        if (peer && peer != stream) {
            AudioStatus pst = set_single_stream_active(peer, false);
            if (pst.sort != Ok) return pst;
        }
    }
    return status_ok();
}

AudioStatus audio_stream_link(AudioStreamSlice slice) {
    if (!slice.data || slice.len < 2 || slice.len > MAX_LINKED_STREAMS) {
        return status_err(AudioErrorInvalidConfig);
    }

    for (size_t i = 0; i < slice.len; ++i) {
        PwAudioStream* a = stream_base_from_handle(slice.data[i]);
        if (!a) return status_err(AudioErrorState);
        a->link_count = 0;
        for (size_t j = 0; j < slice.len; ++j) {
            if (i == j) continue;
            PwAudioStream* p = stream_base_from_handle(slice.data[j]);
            if (!p) return status_err(AudioErrorState);
            a->link_peers[a->link_count++] = p;
        }
    }
    return status_ok();
}

AudioStatus audio_stream_unlink(AudioStream stream) {
    PwAudioStream* target = stream_base_from_handle(stream);
    if (!target) return status_err(AudioErrorState);

    if (target->link_count == 0) {
        return status_ok();
    }

    if (target->link_count == 1) {
        /* Removing from a pair also unlinks the remaining peer */
        PwAudioStream* other = target->link_peers[0];
        if (other) {
            other->link_count = 0;
        }
    } else {
        for (size_t i = 0; i < target->link_count; ++i) {
            PwAudioStream* peer = target->link_peers[i];
            if (!peer) continue;
            size_t write_idx = 0;
            for (size_t k = 0; k < peer->link_count; ++k) {
                if (peer->link_peers[k] != target) {
                    peer->link_peers[write_idx++] = peer->link_peers[k];
                }
            }
            peer->link_count = write_idx;
        }
    }

    target->link_count = 0;
    return status_ok();
}

/* -------------------------------------------------------------------------
 * Timing, Events, Wait & Polling Data Transfer
 * ------------------------------------------------------------------------- */

static AudioXRuns snapshot_xruns(const PwAudioStream* stream) {
    return (AudioXRuns){
        .underrun_events = atomic_load_explicit(&stream->underrun_events, memory_order_acquire),
        .underrun_frames = atomic_load_explicit(&stream->underrun_frames, memory_order_acquire),
        .overrun_events  = atomic_load_explicit(&stream->overrun_events, memory_order_acquire),
        .overrun_frames  = atomic_load_explicit(&stream->overrun_frames, memory_order_acquire),
    };
}

AudioTimingResult audio_stream_timing(AudioStream stream_handle) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return audio_timing_err(AudioErrorState);

    uint64_t samples = atomic_load_explicit(&stream->rt_samples_processed, memory_order_acquire);
    uint64_t bus_ns  = atomic_load_explicit(&stream->last_bus_ns, memory_order_acquire);
    int64_t  delay_f = atomic_load_explicit(&stream->last_delay_frames, memory_order_acquire);

    return audio_timing_ok((AudioTiming){
        .bus_ns = bus_ns,
        .sample_counter = samples,
        .delay_frames = delay_f,
        .sample_rate = stream->config.sample_rate,
        .bus_exact = (bus_ns != 0),
    });
}

AudioEventsResult poll_audio_stream_events(AudioStream stream_handle) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return audio_events_err(AudioErrorState);

    uint32_t flags = atomic_exchange_explicit(&stream->pending_event_flags, 0, memory_order_acq_rel);
    AudioConfigOption opt_cfg = { .type = None };

    pthread_mutex_lock(&stream->event_mtx);
    if (stream->has_new_config) {
        opt_cfg.type = Some;
        opt_cfg.val = stream->new_config;
        stream->config = stream->new_config;
        stream->has_new_config = false;
    }
    pthread_mutex_unlock(&stream->event_mtx);

    return audio_events_ok((AudioEvents){
        .xruns = snapshot_xruns(stream),
        .flags = (AudioEventFlags)flags,
        .new_config = opt_cfg,
    });
}

static uint32_t current_ready_frames(const PwAudioStream* stream) {
    return (stream->direction == AudioSource)
               ? ring_read_avail(&stream->ring)
               : ring_write_avail(&stream->ring);
}

AudioFramesResult audio_stream_wait(AudioStream stream_handle, uint32_t min_frames, U64Option timeout_ns) {
    PwAudioStream* stream = stream_base_from_handle(stream_handle);
    if (!stream) return audio_frames_err(AudioErrorState);

    uint32_t ready = current_ready_frames(stream);
    if (ready >= min_frames || (timeout_ns.type != None && timeout_ns.val == 0)) {
        return audio_frames_ok(ready);
    }

    uint64_t deadline = (timeout_ns.type == None)
                            ? UINT64_MAX
                            : (now_monotonic_ns() + timeout_ns.val);

    struct timespec sleep_ts = { .tv_sec = 0, .tv_nsec = 500000L }; /* 0.5 ms poll interval */
    while (true) {
        ready = current_ready_frames(stream);
        if (ready >= min_frames) {
            return audio_frames_ok(ready);
        }
        uint64_t now = now_monotonic_ns();
        if (now >= deadline) {
            return audio_frames_ok(ready);
        }
        uint64_t rem = deadline - now;
        struct timespec step = sleep_ts;
        if (rem < 500000ULL) {
            step.tv_nsec = (long)rem;
        }
        nanosleep(&step, NULL);
    }
}

AudioFramesResult audio_write_avail(AudioOStream *stream) {
    if (!stream) return audio_frames_err(AudioErrorState);
    return audio_frames_ok(ring_write_avail(&stream->base.ring));
}

AudioWriteSpanOption audio_begin_write(AudioOStream *stream, uint32_t max_frames) {
    AudioWriteSpanOption opt = { .type = None };
    if (!stream || max_frames == 0) return opt;

    uint8_t *ptr = NULL;
    uint32_t n = ring_begin_write(&stream->base.ring, max_frames, &ptr);
    if (n == 0 || !ptr) return opt;

    AudioWriteSpan span = {
        .frame_count = n,
        .channels = stream->base.config.channels,
        .xruns = snapshot_xruns(&stream->base),
        .format = stream->base.config.format,
        .samples = { .raw = ptr },
    };
    opt.type = Some;
    opt.val = span;
    return opt;
}

AudioStatus audio_commit_write(AudioOStream *stream, uint32_t frames) {
    if (!stream) return status_err(AudioErrorState);
    uint32_t avail = ring_write_avail(&stream->base.ring);
    if (frames > avail) return status_err(AudioErrorInvalidConfig);
    ring_commit_write(&stream->base.ring, frames);
    return status_ok();
}

AudioFramesResult audio_read_avail(AudioIStream *stream) {
    if (!stream) return audio_frames_err(AudioErrorState);
    return audio_frames_ok(ring_read_avail(&stream->base.ring));
}

AudioReadSpanOption audio_begin_read(AudioIStream *stream, uint32_t max_frames) {
    AudioReadSpanOption opt = { .type = None };
    if (!stream || max_frames == 0) return opt;

    const uint8_t *ptr = NULL;
    uint32_t n = ring_begin_read(&stream->base.ring, max_frames, &ptr);
    if (n == 0 || !ptr) return opt;

    AudioReadSpan span = {
        .frame_count = n,
        .channels = stream->base.config.channels,
        .xruns = snapshot_xruns(&stream->base),
        .format = stream->base.config.format,
        .samples = { .raw = ptr },
    };
    opt.type = Some;
    opt.val = span;
    return opt;
}

AudioStatus audio_commit_read(AudioIStream *stream, uint32_t frames) {
    if (!stream) return status_err(AudioErrorState);
    uint32_t avail = ring_read_avail(&stream->base.ring);
    if (frames > avail) return status_err(AudioErrorInvalidConfig);
    ring_commit_read(&stream->base.ring, frames);
    return status_ok();
}
