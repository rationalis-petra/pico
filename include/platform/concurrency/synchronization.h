#ifndef __PLATFORM_CONCURRENCY_SYNCHRONIZATION_H
#define __PLATFORM_CONCURRENCY_SYNCHRONIZATION_H

#include <stdint.h>
#include <stdbool.h>

#include "platform/memory/allocator.h"
#include "data/measures.h"

/**
 * ==============================================
 *           High Level Synchronization
 * ==============================================
 */

/**
 * Initialize internal state of the high level internal synchronization system.
 * Unnecessary for using low level primitives (atomics + futexes). Needed for
 * condition variables, mutexes and semaphores. 
 */
void init_sync(Allocator* a);
void deinit_sync();

typedef enum {
    WaitWoken,
    WaitTimedout,
} WaitResult;


/**
 * Mutex (Mutual Exculsion Lock)
 */
typedef struct {uint64_t id;} Mutex;

Mutex create_mutex();
void destroy_mutex(Mutex mutex);

void mutex_lock(Mutex mutex);
void mutex_trylock(Mutex mutex);
void mutex_lock_timed(Mutex mutex, CpuTime timeout_ns);
void mutex_unlock(Mutex mutex);


/**
 * Condivion Variables
 */

typedef struct {uint64_t id;} CondVar;

CondVar create_condvar(); 
void destroy_condvar(CondVar);

void condvar_wait(CondVar, Mutex mtx);
void condvar_wait_timed(CondVar, Mutex mtx, uint64_t timeout_ns);
void condvar_signal(CondVar cv);
void condvar_broadcast(CondVar cv);


/**
 * Semaphore:
 *
 * A Semaphore is a structure backed by a variable, which is initialized once to
 * an integer value (default zero). This represents a sort of 'permit to run'
 * amount.
 *
 * When a thread calls acquire(), it attempts to acquire a 'permit' from the
 * semaphore, it will check the permit count. If it is 0, then it will go to
 * sleep, otherwise it will (atomically) decrement the counter and continue.
 *
 * When calling release() on a semaphore, the counter will be (atomically)
 * incremented, and any threads waiting on the semaphore will be woken.
 *
 * Note:
 * Based on the semantics of the semaphore, there is no guaranteed/specified
 * order in which threads may acquire the semaphore. In particular, because the
 * semaphore is FIRST acquired before threads are woken, a non-sleeping thread
 * may come in and acquire the semaphore, then a thread is woken, tries to
 * acquire a permit, but the count is now 0, so it goes to sleep again.
 */
typedef struct {uint64_t id;} Semaphore;
Semaphore create_semaphore(uint32_t initial_value);
void destroy_semaphore(Semaphore semaphore);

/**
 * Acquire the semaphore. Go to sleep and wait on the semaphore if it is 0.
 */ 
void semaphore_acquire(Semaphore semaphore);

/**
 * Try to acquire the semaphore, returning true on success. If the thread would
 * have had to go to sleep to acquire the semaphore, instead fail and return
 * false.
 */ 
bool semaphore_try_acquire(Semaphore semaphore);

/**
 * Like semaphore_acquire, but if the thread goes to sleep, it does so with a
 * timeout. The returned result will be `WaitWoken` if the semaphore was
 * released and the thread acquired it, or `WaitTimeout` otherwise.
 */
WaitResult semaphore_acquire_timed(Semaphore semaphore, CpuTime timeout);

/**
 * Release a semaphore, incrementing the counter by 1 atomically and waking any
 * threads currently sleeping on it.
 */
void semaphore_release(Semaphore semaphore);

/**
 * Return the (current) count on the semaphore.
 */
uint32_t semaphore_value(Semaphore semaphore);

#endif
