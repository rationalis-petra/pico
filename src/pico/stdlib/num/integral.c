#include <inttypes.h>
#include "platform/signals.h"

#include "components/pretty/string_printer.h"

#include "pico/codegen/codegen.h"
#include "pico/stdlib/num/submodules.h"
#include "pico/stdlib/helpers.h"

static PiType* mk_binop_type(PiAllocator* pia, PrimType a1, PrimType a2, PrimType r) {
    return mk_proc_type(pia, 2, mk_prim_type(pia, a1), mk_prim_type(pia, a2), mk_prim_type(pia, r));
}

static PiType* mk_unop_type(PiAllocator* pia, PrimType arg, PrimType r) {
    return mk_proc_type(pia, 1, mk_prim_type(pia, arg), mk_prim_type(pia, r));
}

static void build_binary_fn(Assembler* ass, BinaryOp op, LocationSize sz, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RDX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
    build_binary_op(op, reg(RAX, sz), reg(RDX, sz), ass, a, point);
    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
}

static void build_shift_fn(Assembler* ass, UnaryOp op, LocationSize sz, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RDX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(op, reg(RDX, sz), ass, a, point);
    build_unary_op(Push, reg(RDX, sz_64), ass, a, point);
    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
}

static void build_unary_fn(Assembler* ass,  UnaryOp op, LocationSize sz, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
    build_unary_op(op, reg(RAX, sz), ass, a, point);
    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
}

static void build_not_fn(Assembler* ass, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
    build_binary_op(Xor, reg(RAX, sz_64), imm8(1), ass, a, point);
    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
}

static void build_special_binary_fn(Assembler* ass, UnaryOp op, Regname out, LocationSize sz, Allocator* a, ErrorPoint* point) {
    build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RDI, sz_64), ass, a, point);

    switch (sz) {
    case sz_64:
    case sz_32:
        build_unary_op(Pop, reg(RAX , sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz), imm32(0), ass, a, point);
        break;
    case sz_16:
        build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz), imm16(0), ass, a, point);
        break;
    case sz_8:
        build_binary_op(Mov, reg(RDX, sz), imm8(0), ass, a, point);
        build_unary_op(Pop, reg(RSI, sz_64), ass, a, point);
        // 8-bit division actually divides by the 16-bit ax register, so we zero
        // out the uppder bits just in case
        build_binary_op(MovZx, reg(RAX, sz_64), reg(RSI, sz_8), ass, a, point);
        break;
    }
    build_unary_op(op, reg(RDI, sz), ass, a, point);

    if (sz == sz_8) {
        build_binary_op(Mov, reg(RDX, sz), reg(out, sz), ass, a, point);
        build_unary_op(Push, reg(RDX, sz_64), ass, a, point);
    } else {
        build_unary_op(Push, reg(out, sz_64), ass, a, point);
    }
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
    build_nullary_op(Ret, ass, a, point);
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

void add_integral_module(LocationSize sz, bool is_signed,
                         Assembler *ass, Target target, Module *num,
                         RegionAllocator* region) {
    Allocator a = ra_to_gpa(region);
    PiAllocator pico_allocator = convert_to_pallocator(&a);
    PiAllocator* pia = &pico_allocator;

    char* lower_names[2][4] = {
        {"u8", "u16", "u32", "u64"},
        {"i8", "i16", "i32", "i64"},
    };
    char* upper_names[2][4] = {
        {"U8", "U16", "U32", "U64"},
        {"I8", "I16", "I32", "I64"},
    };
    String name_lower = mv_string(lower_names[is_signed][sz]);
    String name_upper = mv_string(upper_names[is_signed][sz]);

    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(8, &a),
    };
    add_import_all(&imports.clauses, &a, 2, "lang", "relic");
    add_import_all(&imports.clauses, &a, 1, "core");
    add_import_all(&imports.clauses, &a, 2, "abs", "equality");
    add_import_all(&imports.clauses, &a, 2, "abs", "order");
    add_import_all(&imports.clauses, &a, 2, "abs", "numeric");
    add_import_all(&imports.clauses, &a, 2, "abs", "show");
    add_import_all(&imports.clauses, &a, 2, "abs", "lifetime");

    add_import_all(&imports.clauses, &a, 3, "core", "prim", lower_names[is_signed][sz]);
    ReExports re_exports = (ReExports) {
        .clauses = mk_import_clause_array(0, &a),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, &a),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(name_lower),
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

    PrimType prims[2][4] = {
        {UInt_8, UInt_16, UInt_32, UInt_64},
        {Int_8, Int_16, Int_32, Int_64},
    };
    PrimType prim = prims[is_signed][sz];

    Segments fn_segments = (Segments) {.data = mk_u8_array(0, &a)};
    Segments prepped;

    if (sz > sz_16) {
        typep = mk_unop_type(pia, prim, prim);
        build_unary_fn(ass, BSwap, sz, &a, &point);
        name = string_to_name(mv_string("byte-swap"));
        fn_segments.code = get_instructions(ass);
        prepped = prep_target(module, fn_segments, ass, NULL);
        add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
        clear_assembler(ass);
    }

    build_binary_fn(ass, And, sz, &a, &point);
    typep = mk_binop_type(pia, prim, prim, prim);
    name = string_to_name(mv_string("and"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_binary_fn(ass, Or, sz, &a, &point);
    typep = mk_binop_type(pia, prim, prim, prim);
    name = string_to_name(mv_string("or"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    // TODO: set out to AH if size == 8
    Regname out = sz == sz_8 ? AH : RDX;
    build_special_binary_fn(ass, is_signed ? IDiv : Div, out, sz, &a, &point);
    name = string_to_name(mv_string("mod"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    // Type Change
    typep = mk_binop_type(pia, UInt_8, prim, prim);

    build_shift_fn(ass, SHLCL, sz, &a, &point);
    name = string_to_name(mv_string("shl"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_shift_fn(ass, SHRCL, sz, &a, &point);
    name = string_to_name(mv_string("shr"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    // Type Change
    typep = mk_binop_type(pia, prim, prim, Bool);

    build_comp_fn(ass, is_signed ? SetL : SetB, sz, &a, &point);
    name = string_to_name(mv_string("<"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, is_signed ? SetLE : SetBE, sz, &a, &point);
    name = string_to_name(mv_string("<="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, is_signed ? SetG : SetA, sz, &a, &point);
    name = string_to_name(mv_string(">"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, is_signed ? SetGE : SetAE, sz, &a, &point);
    name = string_to_name(mv_string(">="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetE, sz, &a, &point);
    name = string_to_name(mv_string("="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetNE, sz, &a, &point);
    name = string_to_name(mv_string("!="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    PiErrorPoint pi_point;
    if (catch_error(pi_point)) {
        panic(mv_string("pico error in pico/stdlib/num/integral.c"));
    }

    String show_instance = string_ncat(&a, 5,
                mv_string("(def show-"),
                name_lower,
                mv_string(" instance (Show "),
                name_upper,
                mv_string(")  \n  [.show to-string])"));
    compile_str_toplevel(show_instance, module, target, &point, &pi_point, region);

    String eq_instance = string_ncat(&a, 5, 
                mv_string("(def eq-"),
                name_lower,
                mv_string(" instance (Eq "),
                name_upper,
                mv_string(")  [.= =] [.!= !=])"));
    compile_str_toplevel(eq_instance, module, target, &point, &pi_point, region);

    String ord_instance = string_ncat(&a, 5, 
                mv_string("(def ord-"),
                name_lower,
                mv_string(" instance (Ord "),
                name_upper,
                mv_string(")  [.< <] [.<= <=] [.> >] [.>= >=])"));
    compile_str_toplevel(ord_instance, module, target, &point, &pi_point, region);

    String monoid_instance = string_ncat(&a, 5, 
                mv_string("(def monoid-"),
                name_lower,
                mv_string(" instance (Monoid "),
                name_upper,
                mv_string(")  [.+ +] [.zero 0])"));
    compile_str_toplevel(monoid_instance, module, target, &point, &pi_point, region);

    String group_instance = string_ncat(&a, 5, 
                mv_string("(def group-"),
                name_lower,
                mv_string(" instance (Group "),
                name_upper,
                mv_string(")  [.- -])"));
    compile_str_toplevel(group_instance, module, target, &point, &pi_point, region);

    String ring_instance = string_ncat(&a, 5, 
                mv_string("(def ring-"),
                name_lower,
                mv_string(" instance (Ring "),
                name_upper,
                mv_string(") [.* *] [.one 1])"));
    compile_str_toplevel(ring_instance, module, target, &point, &pi_point, region);

    String num_instance = string_ncat(&a, 5, 
                mv_string("(def num-"),
                name_lower,
                mv_string(" instance (Num "),
                name_upper,
                mv_string(") [./ /])"));
    compile_str_toplevel(num_instance, module, target, &point, &pi_point, region);

    /** TODO: add a tag/compiler attribute to designate this as a no-op copy */
    String copy_instance = string_ncat(&a, 5, 
                mv_string("(def copy-"),
                name_lower,
                mv_string(" instance (Copy "),
                name_upper,
                mv_string(")  [.copy proc [x] x])"));
    compile_str_toplevel(copy_instance, module, target, &point, &pi_point, region);

    /** TODO: add a tag/compiler attribute to designate this as a no-op delete */
    String delete_instance = string_ncat(&a, 5, 
                mv_string("(def delete-"),
                name_lower,
                mv_string(" instance (Delete "),
                name_upper,
                mv_string(")  [.delete proc [x] :unit])"));
    compile_str_toplevel(delete_instance, module, target, &point, &pi_point, region);
}

void add_bool_module(Assembler *ass, Target target, Module *num, RegionAllocator* region) {
    Allocator ra = ra_to_gpa(region);
    Allocator* a = &ra;
    PiAllocator pico_allocator = convert_to_pallocator(a);
    PiAllocator* pia = &pico_allocator;

    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(0, a),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, a),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(mv_string("bool")),
        .imports = imports,
        .exports = exports,
    };
    Module* module = mk_module(header, get_package(num), num);
    Name name;

    PiType* typep;
    ErrorPoint point;
    if (catch_error(point)) {
        panic(doc_to_str(point.error_message, 120, a));
    }

    Segments fn_segments = (Segments) {.data = mk_u8_array(0, a)};
    Segments prepped;

    typep = mk_binop_type(pia, Bool, Bool, Bool);

    build_comp_fn(ass, SetE, sz_8, a, &point);
    name = string_to_name(mv_string("="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_comp_fn(ass, SetNE, sz_8, a, &point);
    name = string_to_name(mv_string("!="));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_binary_fn(ass, And, sz_8, a, &point);
    name = string_to_name(mv_string("and"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    build_binary_fn(ass, Or, sz_8, a, &point);
    name = string_to_name(mv_string("or"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_unop_type(pia, Bool, Bool);
    build_not_fn(ass, a, &point);
    name = string_to_name(mv_string("not"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);
}

