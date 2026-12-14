#include <string.h>

#include "platform/machine_info.h"
#include "platform/signals.h"
#include "platform/memory/allocator.h"
#include "platform/concurrency/synchronization.h"


#if OS_FAMILY == UNIX
#include <unistd.h>
#include <pthread.h>

typedef struct {
    pthread_mutex_t mutex;
    bool in_use;
} MutexCell;

typedef struct  MutexBlock MutexBlock;
struct MutexBlock {
    MutexCell* mutexes;
    size_t next_avail;
    MutexBlock* next_block;
};

typedef struct { 
    MutexBlock* begin;
    MutexBlock* end;
    Allocator* gpa;
} SyncLibState;

static SyncLibState state = {};

#define BLOCK_SIZE 128
MutexBlock* new_block(Allocator* a) {
    MutexBlock* block = mem_alloc(sizeof(MutexBlock), a);
    *block = (MutexBlock) {
        .mutexes = mem_alloc(sizeof(MutexCell) * BLOCK_SIZE, a),
        .next_avail = 0,
        .next_block = NULL,
    };
    memset(block->mutexes, 0, sizeof(MutexCell) * BLOCK_SIZE);
    return block;
}

void init_sync(Allocator* a) {
    // Multiple inits are idempotent.
    // TODO: make thread safe?
    if (state.gpa) {
        return;
    }
    
    MutexBlock* block = new_block(a);
    state = (SyncLibState) {
        .begin = block,
        .end = block,
        .gpa = a,
    };
}

void deinit_sync() {
    MutexBlock* block = state.begin;
    while (block) {
        MutexBlock* next = block->next_block;
        mem_free(block, state.gpa);
        block = next;
    }
    state = (SyncLibState) {};
}

MutexBlock* find_next_available_block(MutexBlock* candidate, MutexBlock* start) {
    if (candidate->next_avail < BLOCK_SIZE) return candidate;

    MutexBlock* block = start;
    while (block) {
        if (block->next_avail < BLOCK_SIZE) break;
        block = block->next_block;
    }
    return block;
}

Mutex create_mutex() {
    if (!state.gpa) {
        panic(mv_string("Failed to initialize synchronization system."));
    }
    // Look for a block with a free mutex
    MutexBlock* block = find_next_available_block(state.end, state.begin);
    if (block == NULL) {
        block = new_block(state.gpa);
        state.end->next_block = block;
        state.end = block;
    }
    // There is a block with a free mutex: allocate it
    MutexCell* cell = &block->mutexes[block->next_avail];
    block->next_avail++;
    cell->in_use = true;

    return (Mutex){(uint64_t)&cell->mutex};
}

void destroy_mutex(Mutex mutex) {
    panic(mv_string("TODO: implement destroy_mutex"));
}

void mutex_lock(Mutex mutex) {
    pthread_mutex_t* mutex_ptr= (pthread_mutex_t*)mutex.id;
    pthread_mutex_lock(mutex_ptr);
}

void mutex_unlock(Mutex mutex) {
    pthread_mutex_t* mutex_ptr= (pthread_mutex_t*)mutex.id;
    pthread_mutex_unlock(mutex_ptr);
}

#elif OS_FAMILY == WINDOWS
#include <stdbool.h>
#include "windows.h"

void mutex_init(Mutex* mutex) {
    *mutex = CreateMutex(NULL, false, NULL);
}

void mutex_destroy(Mutex* mutex) {
    CloseHandle(*mutex);
}

void mutex_lock(Mutex* mutex) {
    WaitForSingleObject(*mutex, INFINITE);
}

void mutex_unlock(Mutex* mutex) {
    ReleaseMutex(*mutex);
}

void sleep_for(Microseconds time) {
    Sleep(time.us / 1000);
}

#else 
#error "Do not support threads for this operating system."
#endif
