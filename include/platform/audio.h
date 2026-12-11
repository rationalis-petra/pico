#ifndef __PLATFORM_AUDIO_H
#define __PLATFORM_AUDIO_H

#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>

#include "data/slice.h"
#include "data/result.h"
#include "data/option.h"


/* Errors
 * =============
 */

typedef enum : uint8_t {
    AudioErrorUnavailable,
    AudioErrorNoDevice,
    AudioErrorInvalidConfig,
    AudioErrorLinkIncompatible,
    AudioErrorDeviceLost,
    AudioErrorState,
    AudioErrorNoMem,
    AudioErrorOS,
} AudioError;

typedef struct {
    Result_t sort;
    AudioError error;
} AudioStatus;

#define AUDIO_RESULT_TYPE(type, prefix) typedef struct {Result_t sort; union {type val; AudioError error;};} prefix##Result;

/**
 * Initialize the audio system. The provided memory allocator is used for
 * internal allocations, including memory for objects exposed via opaque
 * handles, such as streams and devices. 
 * The allocator must live until teardown_audio_system returns, as
 * this will have freed all internal memory.
 */
AudioStatus init_audio_system(Allocator* a);
void teardown_audio_system(void);

/** List, Configure and Open Devices
 * =================================
 * Note that the API will list one device that supports both capture and
 * playback as two separate devices with the same sync_id. This means that a
 * direction can always be inferred when opening a device.
 */

typedef struct {uint32_t id;} AudioInputDeviceId;
typedef struct {uint32_t id;} AudioOutputDeviceId;

typedef enum : uint8_t {
    AudioSource,
    AudioSink,
} AudioDirection;

typedef struct {
    AudioDirection direction;
    union {
        AudioInputDeviceId  in_device;
        AudioOutputDeviceId out_device;
    };
} AudioDevice;

/**
 * Provides information about the device. The audio device may be a physical
 * device, or a logical device exposed by a platform like Android or linux's
 * pipewire. Such platforms may have default input/output devices (these will
 * have is_default = true) to represent the users' current preferred
 * input/output device. However, when running in embedded environments, it is
 * unlikely that there will be either default or logical devices.
 */
typedef struct  {
    const AudioDevice device;
    const U64Option   sync_id;
    const String      name;
    const bool        is_default;
} AudioDeviceInfo;
SLICE_TYPE(AudioDeviceInfo, AudioDevice);
AUDIO_RESULT_TYPE(AudioDeviceSlice, AudioDevices);

typedef enum : uint8_t {
    FormatF32,
    FormatI16,
    FormatI32,
} AudioFormat;

typedef struct {
    uint32_t  min;
    uint32_t  max;
} AudioRange;

typedef struct {
    uint32_t  min;
    uint32_t  max;
} AudioConstraint;
OPTION_TYPE(AudioConstraint, AudioConstraint);

typedef enum {
    FormatMaskF32 = 1 << 0,
    FormatMaskI16 = 1 << 1,
    FormatMaskI32 = 1 << 2,
} AudioFormatMask;

typedef struct {
    AudioFormatMask formats;
    AudioConstraintOption sample_range;
    AudioConstraintOption channels;
    AudioConstraintOption period_frames;
    AudioConstraintOption buffer_frames;
} AudioConstraints;

static const AudioConstraints empty_constraint = {
    /* The default 0-initialization gives us exactly the values we want: no
     * constraints on formats, and all other values default to None
     */
};

typedef struct {
    AudioFormatMask formats;
    AudioRange sample_range;
    AudioRange channels;
    AudioRange period_frames;
    AudioRange buffer_frames;
} AudioConfigSpace;

typedef struct {
    AudioFormat format;
    uint32_t sample_rate;
    uint32_t channels;
    uint32_t period_frames;
    uint32_t buffer_frames;
    uint32_t ring_frames;
} AudioConfig;
OPTION_TYPE(AudioConfig, AudioConfig)


/**
 * Get the list of currently available audio devices. Memory for the names and
 * slice is allocated from the provided allocator, and is considered owned by
 * the caller.
 */
AudioDevicesResult get_audio_devices(Allocator* a);

/**
 * Narrow an audio space given
 * a) The device
 * b) A set of constarints
 */
AUDIO_RESULT_TYPE(AudioConfigSpace, AudioConfigSpace);
AudioConfigSpaceResult get_audio_space(AudioDevice device, AudioConstraints constraints);

/** Stream Lifecycle:
 * open, close, start, stop & linking
 * =========================================================
 */

typedef struct AudioIStream AudioIStream;
typedef struct AudioOStream AudioOStream;
/**
 * Open a stream, providing the desired configuration together with a space that
 * expresses the constraints on that config. The API will attempt to pick out a
 * config that is within the provided configuration space while being as close
 * to the desired configuration as possible, then lock in that configuration by
 * opening a new audio stream. 
 */
typedef struct {
    AudioIStream* stream;
    AudioConfig config;
} IStreamOpen;
AUDIO_RESULT_TYPE(IStreamOpen, IStreamOpen);
IStreamOpenResult audio_istream_open(AudioInputDeviceId device, AudioConfigSpace space, AudioConfig desired);

typedef struct {
    AudioOStream* stream;
    AudioConfig config;
} OStreamOpen;
AUDIO_RESULT_TYPE(OStreamOpen, OStreamOpen);
OStreamOpenResult audio_ostream_open(AudioOutputDeviceId device, AudioConfigSpace space, AudioConfig desired);

typedef struct {
    AudioDirection direction;
    union {
        AudioIStream* istream;
        AudioOStream* ostream;
    };
} AudioStream;
SLICE_TYPE(AudioStream, AudioStream);

void audio_stream_close(AudioStream stream);

/**
 * Start the provided audio stream. Note that if the stream is linked in a group
 * (see below), then all members of the group will be started. This is a no-op
 * on streams that have already started. 
 */
AudioStatus audio_stream_start(AudioStream stream);

/**
 * Stop the provided audio stream. Note that if the stream is linked in a group
 * (see below), then all members of the group will be stopped. This is a no-op
 * on streams that have already been stopped (or are not yet started). 
 */
AudioStatus audio_stream_stop(AudioStream stream);

/** Link 2 or more streams into a coordinated start/stop/clock group.
 *  They can have different directionality (input vs output).
 */
AudioStatus audio_stream_link(AudioStreamSlice slice);

/** Remove a single stream from the linked group it currently belongs to.
 * If removing a stream from a pair, then the other stream will automatically
 * also be unlinked, as it is also effectively no longer in a group. Unlinking a
 * stream that is in no group is a no-op.
 */
AudioStatus audio_stream_unlink(AudioStream stream);

/** Process Data
 * ==============
 * Read, Write, Synchronize & Measure Timing
 */

/**
 * Audio events mostly only occur with virtual
 */
typedef enum : uint8_t {
    AudioRouteChanged = 1 << 0,
    AudioInterrupted  = 1 << 1,
    AudioResumed      = 1 << 2,
} AudioEventFlags;

/**
 * Information about the cumulative overruns and underruns on a stream.
 * When underruns (or overruns) occus:
 * • When an input stream (audio source) overruns, it drops the oldest samples
 *   first, incermenting overrun_events and overrun_frames appropriately.
 * • When an output stream (audio sink) underruns, the backend outputs silence,
 *   incrementing underrun_events and underrun_frames appropriately.
 */
typedef struct {
    uint64_t underrun_events;
    uint64_t underrun_frames;
    uint64_t overrun_events;
    uint64_t overrun_frames;
} AudioXRuns;

/**
 * Returned by poll_audio_stream_events, and describes the set of events that
 * have occurred on an audio stream.
 * This includes:
 * • A cumulative count of underrun/overrun events.
 * • A set of events (as a flag) that have occurred since the last time events
 *   were polled
 * • An updated configuration, if something has happened (like the device
 *   switching out) that caused the configuration to change.
 */
typedef struct {
    AudioXRuns xruns;
    AudioEventFlags flags;
    AudioConfigOption new_config;
} AudioEvents;
AUDIO_RESULT_TYPE(AudioEvents, AudioEvents);

typedef struct {
    uint32_t    frame_count;
    uint32_t    channels;
    AudioXRuns xruns;
    AudioFormat format;
    union {
        float   *f32;
        int16_t *i16;
        int32_t *i32;
        void    *raw;
    } samples;
} AudioWriteSpan;
OPTION_TYPE(AudioWriteSpan, AudioWriteSpan);

typedef struct {
    uint32_t    frame_count;
    uint32_t    channels;
    AudioXRuns xruns;
    AudioFormat format;
    union {
        const float   *f32;
        const int16_t *i16;
        const int32_t *i32;
        const void    *raw;
    } samples;
} AudioReadSpan;
OPTION_TYPE(AudioReadSpan, AudioReadSpan);

typedef struct {
    uint64_t bus_ns;
    uint64_t sample_counter;
    int64_t  delay_frames;
    uint32_t sample_rate;
    bool     bus_exact;
} AudioTiming;
AUDIO_RESULT_TYPE(AudioTiming, AudioTiming);

AudioTimingResult audio_stream_timing(AudioStream stream);

/**
 * Return a both the cumulative overrun events, and a bitmask of events which
 * have occurred since the last time this function was called. 
 */
AudioEventsResult poll_audio_stream_events(AudioStream stream);

/**
 * Wait until either min_frames are accumulated, or timeout is reaced. Return
 * the number of accumulated frames, allowing for checking if less than
 * min_frames has elapsed.
 * 
 * A timeout of 0 will immediately return with however many frames happen to be
 * available, and a timeout of None is treated as unbounded.
 */
AUDIO_RESULT_TYPE(uint32_t, AudioFrames);
AudioFramesResult audio_stream_wait(AudioStream stream, uint32_t min_frames, U64Option timeout_ns);


AudioFramesResult    audio_write_avail(AudioOStream *stream);
AudioWriteSpanOption audio_begin_write(AudioOStream *stream, uint32_t max_frames);
AudioStatus          audio_commit_write(AudioOStream *stream, uint32_t frames);

AudioFramesResult    audio_read_avail(AudioIStream *stream);
AudioReadSpanOption  audio_begin_read(AudioIStream *stream, uint32_t max_frames);
AudioStatus          audio_commit_read(AudioIStream *stream, uint32_t frames);

#endif
