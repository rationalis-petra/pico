#include "platform/signals.h"

#include "components/pretty/string_printer.h"

#include "pico/stdlib/helpers.h"
#include "pico/stdlib/data/submodules.h"

void add_pointer_module(Target target, Module *data, RegionAllocator* region) {
    Allocator ra = ra_to_gpa(region);

    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(3, &ra),
    };
    add_import_all(&imports.clauses, &ra, 2, "lang", "relic");
    add_import_all(&imports.clauses, &ra, 1, "num");
    add_import_all(&imports.clauses, &ra, 2, "core", "prim");
    add_import_all(&imports.clauses, &ra, 2, "abs", "lifetime");
    add_import_all(&imports.clauses, &ra, 1, "platform");

    ReExports re_exports = (ReExports) {
        .clauses = mk_import_clause_array(0, &ra),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, &ra),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(mv_string("pointer")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* module = mk_module(header, get_package(data), data);

    PiErrorPoint pi_point;
    if (catch_error(pi_point)) {
        //panic(doc_to_str(pi_point.error.message, 120, a));
        panic(mv_string("pi error in ptr.c"));
    }

    ErrorPoint point;
    if (catch_error(point)) {
        panic(doc_to_str(point.error_message, 120, &ra));
    }

    const char* get_fn = "(def get all [A] proc [(p (Ptr A))] (address.load {A} (unname p)))";
    compile_toplevel(get_fn, module, target, &point, &pi_point, region);

    const char* carat_fn = "(def ^ get)";
    compile_toplevel(carat_fn, module, target, &point, &pi_point, region);

    const char* set_fn = "(def set all [A] proc [(p (Ptr A)) (val A)] (address.store (unname p) val))";
    compile_toplevel(set_fn, module, target, &point, &pi_point, region);

    const char* null_fn = "(def null all [A] (name (Ptr A) (address.num-to-address 0)))";
    compile_toplevel(null_fn, module, target, &point, &pi_point, region);

    // Zoom: (zoom <field> <pointer>) => (name (field-type <field> (type-of pointer)) (address.inc (unname pointer) (offset-of <field> pointer)))

    const char *new_fn = 
        "(def new all [A] proc [(v A)] seq\n"
        "  [let! p (name (Ptr A) (memory.alloc (size-of A)))]\n"
        "  (set p v)\n"
        "  p)";
    compile_toplevel(new_fn, module,target,  &point, &pi_point, region);

    const char *de_init_fn = 
        "(def de-init all [A] proc [(p (Ptr A))]\n"
        "  (memory.free (unname p)))\n";
    compile_toplevel(de_init_fn, module,target,  &point, &pi_point, region);

    const char *local_fn =
        "(def local all [A] proc [(v A)] \n"
        "      [preserve-dyn-memory] seq\n"
        "  [let! p (name (Ptr A) (dyn-alloc (size-of A)))]\n"
        "  (set p v)\n"
        "  p)";
    compile_toplevel(local_fn, module,target,  &point, &pi_point, region);

    const char *delete_fn = 
        "(def delete-ptr instance [A] {(del (Delete A))} (Delete (Ptr A))\n"
        "  [.delete proc [ptr] seq (del.delete (get ptr)) (memory.free (unname ptr))])";
    compile_toplevel(delete_fn, module,target,  &point, &pi_point, region);
}
