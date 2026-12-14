#ifndef __PLATFORM_CONCURRENCY_THREAD_H
#define __PLATFORM_CONCURRENCY_THREAD_H

#include <stdint.h>
#include "data/measures.h"

/**
 * =========================================
 *      Thread lifecycle and Management
 * =========================================
 */

typedef struct {uint64_t id;} Thread;
typedef void *(*ThreadFn)(void* arg);
// TODO: also provide stack-size as argument??
Thread create_thread(ThreadFn fn, void* args);
Thread current_thread(void);

// void thread_yield();
// TODO: what is out_ret??
void thread_join(Thread thread, void** out_ret);
void thread_detach(Thread thread);
void thread_yield(void);
/** Sleep *current thread* for *at least* time. */
void thread_sleep_for(CpuTime time);

// TODO: What is thread affinity? Investigate
// TODO: investigate ways to set thread priority (important for audio!!)



#endif
