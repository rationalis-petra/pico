#include "platform/signals.h"
#include "platform/machine_info.h"
#include "platform/concurrency/thread.h"

#if OS_FAMILY == UNIX

#include <unistd.h>
#include <pthread.h>

//typedef struct {uint64_t id;} Thread;
//typedef void *(*ThreadFn)(void* arg);
// TODO: also provide stack-size as argument??
Thread create_thread(ThreadFn fn, void* arg) {
    // Note: 
    // TODO: add assertion that sizeof(pthread_t) < sizefo(Thread)
    pthread_t thread;
    pthread_attr_t attributes = {};
    pthread_create(&thread, &attributes, fn, arg);
    return (Thread){.id = thread};
}

Thread current_thread(void) {
    return (Thread) {
        .id = pthread_self(),
    };
}

// void thread_yield();
// TODO: what is out_ret??
void thread_join(Thread thread, void** out_ret) {
    pthread_t pthread = thread.id;
    int result = pthread_join(pthread, NULL);
    if (result != 0) {
        panic(mv_string("TODO: handle failure of pthread_join"));
    }
}

void thread_detach(Thread thread) {
    pthread_t pthread = thread.id;
    int result = pthread_detach(pthread);
    if (result != 0) {
        panic(mv_string("TODO: handle failure of pthread_detach"));
    }
}

void thread_yield(void);

/** Sleep *current thread* for *at least* time. */
void thread_sleep_for(CpuTime time) {
    uint64_t microseconds = (time.time_ns * 1000) + time.time_sec / 1000000;
    usleep(microseconds);
}

#endif
