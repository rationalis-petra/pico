#ifndef __PLATFORM_TIME_TIME_H
#define __PLATFORM_TIME_TIME_H

#include "data/measures.h"
#include <stdint.h>

double time_to_double(CpuTime time, TimeUnit unit);

CpuTime time_diff(CpuTime start, CpuTime end);

CpuTime query_performance_timer();

CpuTime query_mono_timer();

CpuTime query_realtime();

#endif
