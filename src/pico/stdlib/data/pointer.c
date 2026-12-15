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
    add_import_all(&imports.clauses, &ra, 1, "data");
    add_import_all(&imports.clauses, &ra, 2, "abs", "lifetime");
    add_import_all(&imports.clauses, &ra, 2, "meta", "gen");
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

    // Zoom: (zoom <field> <pointer>) => 
    //   (name (Ptr (type-of (. <field> ^pointer)))
    //         (address.inc (unname pointer) (offset-of <field> (type-of ^pointer))))
    const char *zoom_macro = 
        "(def zoom macro proc [terms] labels\n"
        "  (seq \n"
        "    (when (u64.!= terms.len 3) (go-to error \"zoom requires 2 terms: field and pointer\"))\n"
        "    [let! field (list.elt 1 terms)]\n"
        "    [let! pointer (list.elt 2 terms)]\n"
        "    [let! wrange (get-terms-range terms)]\n"
        "    [let! struct-type Syntax:node wrange :expr \n"
        "                 (list.list (capture type-of) \n"
        "                            (Syntax:node wrange :expr (list.list (capture get) pointer)))]\n"
        "    [let! field-type Syntax:node wrange :expr \n"
        "                 (list.list (capture type-of) \n"
        "                            (Syntax:node wrange :expr (list.list (capture .) field (Syntax:node wrange :expr (list.list (capture get) pointer)))))]\n"
        "    (:ok (Syntax:node wrange :expr\n"
        "      (list.list \n"
        "        (capture name)\n"
        //       (Ptr (field-type <field> (type-of ^pointer)))
        "        (Syntax:node wrange :expr\n"
        "          (list.list (capture Ptr) field-type))\n"
        //       (address.inc (unname pointer) (offset-of <field> (type-of ^pointer)))
        "        (Syntax:node wrange :expr\n" 
        "          (list.list\n"
        "            (capture address.inc)\n"
        "            (Syntax:node wrange :expr \n"
        "               (list.list (capture unname) pointer))\n"
        "            (Syntax:node wrange :expr \n"
        "              (list.list (capture offset-of) field struct-type))))))))\n"
        "  [error [message] (:error (struct [.message message] [.range (get-terms-range terms)]))])";
    compile_toplevel(zoom_macro, module,target,  &point, &pi_point, region);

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
