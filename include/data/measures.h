#ifndef __DATA_MEASURES_H
#define __DATA_MEASURES_H

#include <stdint.h>

typedef enum {
    NanoSeconds,
    MicroSeconds,
    MilliSeconds,
    Seconds,
} TimeUnit;

typedef struct {
    uint64_t time_sec;
    uint64_t time_ns;
} CpuTime;

#endif
