#include "pico/stdlib/platform/concurrency.h"

void add_synchronization_module(Assembler* ass, Module* concurrency, RegionAllocator* region) {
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
        .name = string_to_name(mv_string("synchronization")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    mk_module(header, get_package(concurrency), concurrency);
    delete_module_header(header);
}
