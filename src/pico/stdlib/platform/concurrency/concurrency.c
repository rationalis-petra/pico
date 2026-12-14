#include "pico/stdlib/platform/submodules.h"
#include "pico/stdlib/platform/concurrency.h"

void add_concurrency_module(Assembler* ass, Module* platform, RegionAllocator* region) {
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
        .name = string_to_name(mv_string("concurrency")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* concurrency = mk_module(header, get_package(platform), platform);
    delete_module_header(header);

    RegionAllocator* subregion = make_subregion(region);

    add_thread_module(ass, concurrency, region);
    reset_subregion(subregion);
    add_prim_concurrency_module(ass, concurrency, region);
    reset_subregion(subregion);
    add_synchronization_module(ass, concurrency, region);
    reset_subregion(subregion);

    release_subregion(subregion);
}
