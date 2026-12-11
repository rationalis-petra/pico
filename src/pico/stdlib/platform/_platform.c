#include "pico/stdlib/platform/submodules.h"
#include "pico/stdlib/platform/platform.h"


void add_platform_module(Assembler* ass, Package* base, Allocator* default_allocator, RegionAllocator* region) {
    Allocator ra = ra_to_gpa(region);
    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(0, &ra),
    };
    ReExports re_exports = (ReExports) {
        .clauses = mk_import_clause_array(0, &ra),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, &ra),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(mv_string("platform")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* module = mk_module(header, base, NULL);
    delete_module_header(header);

void add_gpu_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_platform_memory_module(Assembler* ass, Module* platform, Allocator* default_allocator, RegionAllocator* region);
void add_thread_module(Assembler* ass, Module* platform, RegionAllocator* region);

// IO (terminal, filesystem)
// commented out modules are yet to be implemented
void add_process_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_terminal_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_filesystem_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_network_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_time_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_audio_module(Assembler* ass, Module* platform, RegionAllocator* region);
void add_window_module(Assembler* ass, Module* platform, RegionAllocator* region);

    RegionAllocator* subregion = make_subregion(region);

    // User insteraction
    // We put these here because, e.g. the 'window' type is needed by the 'gpu'
    // module.
    add_terminal_module(ass, module, subregion);
    reset_subregion(subregion);
#ifdef AUDIO_SYSTEM
    add_audio_module(ass, module, subregion);
    reset_subregion(subregion);
#endif
#ifdef WINDOW_SYSTEM
    add_window_module(ass, module, subregion);
    reset_subregion(subregion);
#endif

    /* Compute - related */
    add_platform_memory_module(ass, module, default_allocator, subregion);
    reset_subregion(subregion);
#ifdef USE_VULKAN
    add_gpu_module(ass, module, subregion);
    release_subregion(subregion);
#endif
    add_thread_module(ass, module, subregion);
    reset_subregion(subregion);

    // System resources/interaction
    add_time_module(ass, module, subregion);
    reset_subregion(subregion);
    add_process_module(ass, module, subregion);
    reset_subregion(subregion);
    add_filesystem_module(ass, module, subregion);
    reset_subregion(subregion);
    add_network_module(ass, module, subregion);
    reset_subregion(subregion);

}
