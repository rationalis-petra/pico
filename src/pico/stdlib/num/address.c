#include <inttypes.h>
#include "platform/signals.h"

#include "components/pretty/string_printer.h"

#include "pico/codegen/codegen.h"
#include "pico/stdlib/num/submodules.h"
#include "pico/stdlib/helpers.h"

static PiType* mk_binop_type(PiAllocator* pia, PrimType a1, PrimType a2, PrimType r) {
    return mk_proc_type(pia, 2, mk_prim_type(pia, a1), mk_prim_type(pia, a2), mk_prim_type(pia, r));
}

static void build_comp_fn(Assembler* ass, UnaryOp op, LocationSize sz, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RDX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
    build_binary_op(Cmp, reg(RAX, sz), reg(RDX, sz), ass, a, point);

    // TODO (BUG): most ops only work on sz_8 - the fact that the assembler
    // didn't complain is an issue!!
    build_unary_op(op, reg(RAX, sz_64), ass, a, point);
    build_binary_op(And, reg(RAX, sz_64), imm32(0xff), ass, a, point);
    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
}

void add_address_module(Assembler *ass, Target target, Module *num, RegionAllocator* region) {
    Allocator a = ra_to_gpa(region);
    PiAllocator pico_allocator = convert_to_pallocator(&a);
    PiAllocator* pia = &pico_allocator;

    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(10, &a),
    };
    add_import_all(&imports.clauses, &a, 2, "lang", "relic");
    add_import_all(&imports.clauses, &a, 2, "abs", "equality");
    add_import_all(&imports.clauses, &a, 2, "abs", "order");
    add_import_all(&imports.clauses, &a, 2, "abs", "numeric");
    add_import_all(&imports.clauses, &a, 2, "abs", "show");
    add_import_all(&imports.clauses, &a, 2, "abs", "lifetime");

    ImportValueArray address_values = mk_import_value_array(4, &a);
    const char* address_value_names[] = {
        "load", "store", "address-to-num", "num-to-address",
    };
    for (size_t i = 0; i < 4; i++) {
        Name value_name = string_to_name(mv_string((char*)address_value_names[i]));
        push_import_value((ImportValue) {
            .should_rename = false,
            .from = value_name,
            .to = value_name,
        }, &address_values);
    }
    PathSegmentArray address_path = mk_path_segment_array(3, &a);
    push_path_segment(seg_name("core"), &address_path);
    push_path_segment(seg_name("prim"), &address_path);
    push_path_segment(seg_name("address"), &address_path);
    push_import_clause((ImportClause) {
        .type = ImportComplex,
        .path = address_path,
        .import_values = true,
        .values = address_values,
    }, &imports.clauses);
    add_import(&imports.clauses, &a, 3, "core", "prim", "address");
    add_import(&imports.clauses, &a, 3, "core", "prim", "u64");
    add_import_all(&imports.clauses, &a, 1, "core");
    ReExports re_exports = (ReExports) {
        .clauses = mk_import_clause_array(0, &a),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, &a),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(mv_string("address")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* module = mk_module(header, get_package(num), num);
    Name name;

    PiType* typep;
    ErrorPoint point;
    if (catch_error(point)) {
        panic(doc_to_str(point.error_message, 120, &a));
    }

    PrimType prim = Address;

    Segments fn_segments = (Segments) {.data = mk_u8_array(0, &a)};
    Segments prepped;

    // Type Change
    typep = mk_binop_type(pia, prim, prim, Bool);

    build_comp_fn(ass, SetB, sz_64, &a, &point);
    name = string_to_name(mv_string("<"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetBE, sz_64, &a, &point);
    name = string_to_name(mv_string("<="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetA, sz_64, &a, &point);
    name = string_to_name(mv_string(">"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetAE, sz_64, &a, &point);
    name = string_to_name(mv_string(">="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetE, sz_64, &a, &point);
    name = string_to_name(mv_string("="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetNE, sz_64, &a, &point);
    name = string_to_name(mv_string("!="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    PiErrorPoint pi_point;
    if (catch_error(pi_point)) {
        panic(mv_string("pico error in pico/stdlib/num/address.c"));
    }

    String show_instance =
        mv_string("(def show-address instance (Show Address) [.show address.to-string])");
    compile_str_toplevel(show_instance, module, target, &point, &pi_point, region);

    String eq_instance =
        mv_string("(def eq-address instance (Eq Address) [.= =] [.!= !=])");
    compile_str_toplevel(eq_instance, module, target, &point, &pi_point, region);

    String ord_instance = 
        mv_string("(def ord-address instance (Ord Address) [.< <] [.<= <=] [.> >] [.>= >=])");
    compile_str_toplevel(ord_instance, module, target, &point, &pi_point, region);

    String inc = mv_string("(def inc proc [(addr Address) (num U64)] (address.num-to-address (u64.+ (address.address-to-num addr) num)))");
    compile_str_toplevel(inc, module, target, &point, &pi_point, region);

    String dec = mv_string("(def dec proc [(addr Address) (num U64)] (address.num-to-address (u64.- (address.address-to-num addr) num)))");
    compile_str_toplevel(dec, module, target, &point, &pi_point, region);

    String load = mv_string("(def load all [A] proc [(addr Address)] address.load {A} addr)");
    compile_str_toplevel(load, module, target, &point, &pi_point, region);

    String store = mv_string("(def store all [A] proc [(addr Address) (x A)] address.store {A} addr x)");
    compile_str_toplevel(store, module, target, &point, &pi_point, region);

    String num_to_address = mv_string("(def num-to-address address.num-to-address)");
    compile_str_toplevel(num_to_address, module, target, &point, &pi_point, region);

    String address_to_num = mv_string("(def address-to-num address.address-to-num)");
    compile_str_toplevel(address_to_num, module, target, &point, &pi_point, region);

    /** TODO: add a tag/compiler attribute to designate this as a no-op copy */
    String copy_instance = 
        mv_string("(def copy-address instance (Copy Address) [.copy proc [x] x])");
    compile_str_toplevel(copy_instance, module, target, &point, &pi_point, region);

    /** TODO: add a tag/compiler attribute to designate this as a no-op delete */
    String delete_instance =
        mv_string("(def delete-address instance (Delete Address) [.delete proc [x] :unit])");
    compile_str_toplevel(delete_instance, module, target, &point, &pi_point, region);
}

