#ifndef __PLATFORM_CONCURRENCY_PRIM_SYNC_H
#define __PLATFORM_CONCURRENCY_PRIM_SYNC_H

#include <stdint.h>
#include "data/option.h"

/**
 * ====================================
 *      Synchronization Primitives
 * ====================================
 *
 * All major platforms currently expose futexes as a synchronization primitive,
 * so we do as well. Note: on linux, only 32-bit is supported directly, so
 * 64-bit is emulated on top of that. 
 *
 */

typedef enum : uint8_t {
    Woken,
    Timeout,
    Changed,
    Error,
} PrimWaitResult;

/**
 * The system either creates queue of threads and associates it with addr, or
 * finds an extant queue already associated with the address.
 * Atomically compare expected with *addr:
 * • *addr != expected
 *   returns immediately with WaitResult 'Changed'
 * • *addr == expected
 *   enqueues the calling thread onto that address's wait queue and puts the
 *   thread to sleep until woken, timed out, or interrupted
 * From here, the thread will sleep until either the timeout is reaced (if
 * provided) or some variant of futex_wake_* is called. When returning in these
 * ways, it well return 'Timeout' or 'Woken', respectively.
 */
PrimWaitResult futex_wait_u32(uint32_t* addr, uint32_t expected, U64Option timeout);

/**
 * Finds the wait queue for =addr= and wakes either n, 1 or all threads waiting
 * on the queue, making them runnable. 
 * 
 * TODO: should return an error code.
 */
void futex_wake_n_u32(uint32_t* addr, size_t n);
void futex_wake_one_u32(uint32_t* addr);
void futex_wake_all_u32(uint32_t* addr);

PrimWaitResult futex_wait_u64(uint64_t* addr, uint64_t expected, uint64_t timeout);
void futex_wake_n_u64(uint64_t* addr, size_t n);
void futex_wake_one_u64(uint64_t* addr);
void futex_wake_all_u64(uint64_t* addr);

/**
 * ====================================
 *           Atomic Primitives
 * ====================================
 */

/**
 * Memory Order 
 * -------------
 * 
 * • Relaxed: Guarantes atomicity and single modification order for that
 *   specific atomic variable, but imposes NO ordering relative to reads or
 *   writes on other memory locations. Compilers and CPUs can freely reorder
 *   surrounding memory operations across it. 
 * • Acquire: Applies to loads (and read portions of 'Read-Modify-Write'
 *   operations). No memory operations on the current thread that appear *after*
 *   the read are visible.
 * • Release: Applies to stores (and write portions of 'Read-Modify-Write'). No
 *   memory operations on the current thread that appear before the release store
 *   in program order can be reordered after it.
 * • Acquire-Release: Combines both require and release semantics. 
 * • Sequentially Consistent: Applies to all operations (reads + writes).
 *   Provides acquire-release semantics, plus an additional *golbal* constraint
 *   across *all threads*: for all memory operations that are sequentially
 *   consistent, there exists a total order such that the execution semantics of
 *   the program are consistent with these memory reads/writes having happened
 *   in that total order.
 *
 * Note: not all platforms support all memory orders. If a platform does not,
 * then a strictly stronger memory order is used. If even that is not supported,
 * then 
 */
typedef enum {
    Relaxed,
    Acquire,
    Release,
    Acquire_Release,
    Sequential_Consistency,
} MemoryOrder;

/**
 * Fences
 * ------
 * The fence function imposes the memory ordreing constraint on all operations
 * occurring *after* the fence with respect to all operations occurring *before*
 * the fence.
 */
void atomic_therad_fence(MemoryOrder order);

#define ATOMICS(Type, prefix)                                 \
    Type atomic_load_##prefix(Type* dest, MemoryOrder order); \
    Type atomic_store_##prefix(Type* dest, MemoryOrder order); \
    Type atomic_exchange_##prefix(Type* dest, MemoryOrder order); \
    Type atomic_fetch_add##prefix(Type* dest, Type val, MemoryOrder order); \
    Type atomic_fetch_sub##prefix(Type* dest, Type val, MemoryOrder order); \
    Type atomic_fetch_and##prefix(Type* dest, Type val, MemoryOrder order); \
    Type atomic_fetch_or##prefix(Type* dest, Type val, MemoryOrder order); \
    Type atomic_fetch_xor##prefix(Type* dest, Type val, MemoryOrder order); \

ATOMICS(int8_t,   i8);
ATOMICS(int16_t,  i16);
ATOMICS(int32_t,  i32);
ATOMICS(int64_t,  i64);
ATOMICS(uint8_t,  u8);
ATOMICS(uint16_t, u16);
ATOMICS(uint32_t, u32);
ATOMICS(uint64_t, u64);

#define SIMPLE_ATOMICS(Type, prefix)                          \
    Type atomic_load_##prefix(Type* dest, MemoryOrder order); \
    Type atomic_store_##prefix(Type* dest, MemoryOrder order); \
    Type atomic_exchange_##prefix(Type* dest, MemoryOrder order); \

SIMPLE_ATOMICS(bool, bool);
SIMPLE_ATOMICS(void*, addr);

/**
 * When *dest == *expected, atomically write desired indo *dst, enforcing the
 * memory ordering specified by success, and return true.
 * 
 * When *dest != *expected, do NOT modify *dst, and instead write the observed
 * value of *dst back into *expecte, enforcing the memory ordereing specified by
 * failure_order (on the read of *dst). Return false.
 * 
 * Will perform slightly worse on ARM/RISC hardware, performs just as good as
 * the weak variant on AMD64 hardware.
 */
bool atomic_compare_and_swap_strong_ptr(uint64_t *dest,
                                        uint64_t *expected,
                                        uint64_t *desired,
                                        MemoryOrder success,
                                        MemoryOrder failure);

/**
 * Very similiar to atomic_compare_and_swap_strong_ptr, execpt when
 * *dest == *expected, it MAY (but is not guaranteed to) atomically write
 * desired indo *dst, enforcing the memory ordering specified by success, and
 * return true. However, it may instead take the *dest != *expected path,
 * not updating *dest and returning false.
 * 
 * When *dest != *expected, do NOT modify *dst, and instead write the observed
 * value of *dst back into *expecte, enforcing the memory ordereing specified by
 * failure_order (on the read of *dst). Return false.
 * 
 * Will perform better worse on ARM/RISC hardware, performs just as good as
 * the strog variant on AMD64 hardware.
 */
bool atomic_compare_and_swap_weak_ptr(uint64_t *dest,
                                      uint64_t *expected,
                                      uint64_t *desired,
                                      MemoryOrder success,
                                      MemoryOrder failure);


#endif
