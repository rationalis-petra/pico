#ifndef __PICO_STDLIB_PLATFORM_CONCURRENCY_H
#define __PICO_STDLIB_PLATFORM_CONCURRENCY_H

#include "platform/memory/region.h"

#include "data/stream.h"
#include "pico/values/modular.h"


// Concurrency Submodules
void add_thread_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_prim_concurrency_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_synchronization_module(Assembler* ass, Module* platform, RegionAllocator* region);

#endif
