#include <stdarg.h>
#include "platform/machine_info.h"
#include "platform/signals.h"
#include "platform/memory/static.h"

#include "data/string.h"
#include "data/result.h"

#include "pico/data/client/meta/list_impl.h"
#include "pico/data/symbol_array.h"
#include "pico/data/rename_array.h"
#include "components/pretty/standard_types.h"
#include "components/pretty/string_printer.h"
#include "pico/typecheck/unify.h"
#include "pico/values/types.h"
#include "pico/values/values.h"

PICO_LIST_COMMON_IMPL(Dimension, dim, Dim);

struct UVarGenerator {
    uint64_t counter;
};

static PiType* type_app_internal(PiType family, PtrArray args, SymPtrAssoc* subst, SymbolArray* shadowed, PiAllocator* pia, Allocator* a);

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wunused-parameter"
void symbol_nod(Symbol s, Allocator a) { }
#pragma GCC diagnostic pop

void delete_pi_type_p(PiType* t, PiAllocator* pia) {
    delete_pi_type(*t, pia);
    call_free(t, pia);
}

void delete_enum_variant_p(AddrPiList* t, PiAllocator* pia) {
    for (size_t i = 0; i < t->len; i++)
        delete_pi_type_p(t->data[i], pia);
    sdelete_addr_list(*t);
    call_free(t, pia);
}

void delete_pi_type(PiType t, PiAllocator* pia) {
    switch(t.sort) {
    case TProc: {
        delete_pi_type_p(t.proc.ret, pia);
        for (size_t i = 0; i < t.proc.implicits.len; i++)
            delete_pi_type_p(t.proc.implicits.data[i], pia);
        sdelete_addr_list(t.proc.implicits);
        for (size_t i = 0; i < t.proc.args.len; i++)
            delete_pi_type_p(t.proc.args.data[i], pia);
        sdelete_addr_list(t.proc.args);
        break;
    }
    case TTile: {
        delete_pi_type_p(t.tile.element, pia);
        sdelete_dim_list(t.tile.dimensions);
        break;
    }
    case TStruct: {
        for (size_t i = 0; i < t.structure.fields.len; i++)
            delete_pi_type_p(t.structure.fields.data[i].val, pia);
        sdelete_sym_addr_piamap(t.structure.fields);
        break;
    }
    case TFlags: {
        sdelete_sym_list(t.flags.flag_values);
        break;
    }
    case TEnum: {
        for (size_t i = 0; i < t.enumeration.variants.len; i++)
            delete_enum_variant_p(t.enumeration.variants.data[i].val, pia);
        sdelete_sym_addr_piamap(t.enumeration.variants);
        break;
    }
    case TReset: {
        delete_pi_type_p(t.reset.in, pia);
        delete_pi_type_p(t.reset.out, pia);
        break;
    }
    case TResumeMark: {
        panic(mv_string("delete_pi_type not implemented for sort: Resume Mark."));
    }
    case TDynamic: {
        delete_pi_type_p(t.dynamic, pia);
        break;
    }
    case TNamed: {
        delete_pi_type_p(t.named.type, pia);
        if (t.named.args) {
            for (size_t i = 0; i < t.named.args->len; i++)
                delete_pi_type_p(t.named.args->data[i], pia);
            sdelete_addr_list(*t.named.args);
            call_free(t.named.args, pia);
        }
        break;
    }
    case TDistinct: {
        delete_pi_type_p(t.distinct.type, pia);
        if (t.distinct.args) {
            for (size_t i = 0; i < t.distinct.args->len; i++)
                delete_pi_type_p(t.distinct.args->data[i], pia);
            sdelete_addr_list(*t.distinct.args);
            call_free(t.distinct.args, pia);
        }
        break;
    }
    case TTrait: {
        sdelete_sym_list(t.trait.vars);
        for (size_t i = 0; i < t.trait.implicit_fields.len; i++)
            delete_pi_type_p(t.trait.implicit_fields.data[i].val, pia);
        sdelete_sym_addr_piamap(t.trait.implicit_fields);
        for (size_t i = 0; i < t.trait.fields.len; i++)
            delete_pi_type_p(t.trait.fields.data[i].val, pia);
        sdelete_sym_addr_piamap(t.trait.fields);
        break;
    }
    case TTraitInstance: {
        sdelete_sym_list(t.instance.over);
        for (size_t i = 0; i < t.instance.implicits.len; i++)
            delete_pi_type_p(t.instance.implicits.data[i], pia);
        sdelete_addr_list(t.instance.implicits);
        for (size_t i = 0; i < t.instance.args.len; i++)
            delete_pi_type_p(t.instance.args.data[i], pia);
        sdelete_addr_list(t.instance.args);

        for (size_t i = 0; i < t.instance.implicit_fields.len; i++)
            delete_pi_type_p(t.instance.implicit_fields.data[i].val, pia);
        sdelete_sym_addr_piamap(t.instance.implicit_fields);
        for (size_t i = 0; i < t.instance.fields.len; i++)
            delete_pi_type_p(t.instance.fields.data[i].val, pia);
        sdelete_sym_addr_piamap(t.instance.fields);
        break;
    }
    case TCType: {
        delete_c_type(t.c_type, pia);
        break;
    }

    case TAll:
    case TFam: {
        for (size_t i = 0; i < t.binder.vars.len; i++) {
            delete_pi_type_p(t.binder.vars.data[i].val, pia);
        }
        sdelete_sym_addr_piamap(t.binder.vars);
        delete_pi_type_p(t.binder.body, pia);
        break;
    }
    case TSealed: {
        sdelete_sym_list(t.sealed.vars);
        for (size_t i = 0; i < t.sealed.implicits.len; i++)
            delete_pi_type_p(t.sealed.implicits.data[i], pia);
        sdelete_addr_list(t.sealed.implicits);
        delete_pi_type_p(t.sealed.body, pia);
        break;
    }

    case TCApp: {
        delete_pi_type_p(t.app.fam, pia);
        for (size_t i = 0; i < t.app.args.len; i++) {
            delete_pi_type_p(t.app.args.data[i], pia);
        }
        sdelete_addr_list(t.app.args);
        break;
    }
    case TVar: {
        // Do nothing; 
        break;
    }

    case TUVar:
        panic(mv_string("UVars should not be deleted, but rather freed via region or similar allocators"));
        break;
    case TPrim: break;

    case TType: break;
    case TConstraint: break;
    case TKind:
        delete_pi_type_p(t.kind.body, pia);
        for (size_t i = 0; i < t.kind.params.len; i++) {
            delete_pi_type_p(t.kind.params.data[i], pia);
        }
        sdelete_addr_list(t.kind.params);
        break;
    case TSort: break;
    }
}

PiType* copy_pi_type_p(PiType* t, PiAllocator* a)  {
    PiType* out = call_alloc(sizeof(PiType), a);
    *out = copy_pi_type(*t, a);
    return out;
}


#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wunused-parameter"
Symbol symbol_id(Symbol s, PiAllocator* a) {
    return s;
}
#pragma GCC diagnostic pop

void* copy_enum_variant(void* v, PiAllocator* pia) {
    AddrPiList* out = call_alloc(sizeof(AddrPiList), pia);
    *out = copy_addr_list(*(AddrPiList*)v, (void*(*)(void*, PiAllocator*))&copy_pi_type_p, pia);
    return out;
}

PiType copy_pi_type(PiType t, PiAllocator* pia) {
    typedef void* (*TyCopier)(void*, PiAllocator*);

    PiType out;
    out.sort = t.sort;
    switch(t.sort) {
    case TProc:
        out.proc.ret = copy_pi_type_p(t.proc.ret, pia);
        out.proc.implicits = copy_addr_list(t.proc.implicits,  (TyCopier)copy_pi_type_p, pia);
        out.proc.args = copy_addr_list(t.proc.args, (TyCopier)copy_pi_type_p, pia);
        break;
    case TTile: {
        out.tile.element = copy_pi_type_p(t.tile.element, pia); 
        out.tile.dimensions = scopy_dim_list(t.tile.dimensions, pia);
        break;
    }
    case TStruct:
        out.structure.packed = t.structure.packed;
        out.structure.fields = copy_sym_addr_piamap(t.structure.fields, symbol_id, (TyCopier)copy_pi_type_p, pia);
        break;
    case TEnum:
        out.enumeration.tag_size = t.enumeration.tag_size,
        out.enumeration.variants = copy_sym_addr_piamap(t.enumeration.variants, symbol_id, (TyCopier)copy_enum_variant, pia);
        break;
    case TFlags:
        out.flags.flag_size = t.flags.flag_size;
        out.flags.flag_values = scopy_sym_list(t.flags.flag_values, pia);
        break;
    case TReset:
        out.reset.in = copy_pi_type_p(t.reset.in, pia);
        out.reset.out = copy_pi_type_p(t.reset.out, pia);
        break;
    case TDynamic:
        out.dynamic = copy_pi_type_p(t.dynamic, pia);
        break;
    case TTrait:
        out.trait.id = t.trait.id;
        out.trait.name = t.trait.name;
        out.trait.vars = scopy_sym_list(t.trait.vars, pia);
        out.trait.implicit_fields = copy_sym_addr_piamap(t.trait.implicit_fields, symbol_id, (TyCopier)copy_pi_type_p, pia);
        out.trait.fields = copy_sym_addr_piamap(t.trait.fields, symbol_id, (TyCopier)copy_pi_type_p, pia);
        break;
    case TTraitInstance:
        out.instance.instance_of = t.instance.instance_of;
        out.instance.name = t.instance.name;
        out.instance.over = scopy_sym_list(t.instance.over, pia);
        out.instance.implicits = copy_addr_list(t.instance.implicits,  (TyCopier)copy_pi_type_p, pia);
        out.instance.args = copy_addr_list(t.instance.args,  (TyCopier)copy_pi_type_p, pia);
        out.instance.implicit_fields = copy_sym_addr_piamap(t.instance.implicit_fields, symbol_id, (TyCopier)copy_pi_type_p, pia);
        out.instance.fields = copy_sym_addr_piamap(t.instance.fields, symbol_id, (TyCopier)copy_pi_type_p, pia);
        break;
    case TCType:
        out.c_type = copy_c_type(t.c_type, pia);
        break;
    case TResumeMark:
        break;
    case TNamed:
        out.named.name = t.named.name;
        out.named.type = copy_pi_type_p(t.named.type, pia);
        if (t.named.args) {
            out.named.args = call_alloc(sizeof(AddrPiList), pia);
            *out.named.args = copy_addr_list(*t.named.args,  (TyCopier)copy_pi_type_p, pia);
        } else {
            out.named.args = NULL;
        }
        break;
    case TDistinct:
        out.distinct.type = copy_pi_type_p(t.distinct.type, pia);
        out.distinct.name = t.distinct.name;
        out.distinct.id = t.distinct.id;
        out.distinct.source_module = t.distinct.source_module;
        if (t.distinct.args) {
            out.distinct.args = call_alloc(sizeof(AddrPiList), pia);
            *out.distinct.args = copy_addr_list(*t.distinct.args,  (TyCopier)copy_pi_type_p, pia);
        } else {
            out.distinct.args = NULL;
        }
        break;
    case TVar:
        out.var = t.var;
        break;
    case TSealed: {
        out.sealed.vars = scopy_sym_list(t.sealed.vars, pia);
        out.sealed.implicits = copy_addr_list(t.sealed.implicits,  (TyCopier)copy_pi_type_p, pia);
        out.sealed.body = copy_pi_type_p(t.sealed.body, pia);
        break;
    }
    case TAll:
    case TFam: {
        out.binder.vars = copy_sym_addr_piamap(t.binder.vars, symbol_id, (TyCopier)copy_pi_type_p, pia);
        out.binder.body = copy_pi_type_p(t.binder.body, pia);
        break;
    }
    case TCApp:
        out.app.fam = copy_pi_type_p(t.app.fam, pia);
        out.app.args = copy_addr_list(t.app.args,  (TyCopier)copy_pi_type_p, pia);
        break;

    case TUVar:
        // TODO (BUG): pi_type_subst copies the type before doing a
        //   substitution, and substitution happens as part of unification, 
        //   in particular, when a uvar is instantiated, the substititions are
        //   propagated in. This can lead to a uvar being copied, cutting a logical
        //   like we wish to be there. This part of the logic (in uvar_subst,
        //   towards the end) should be replaced by something that does
        //   appropriate analysis. Then the copy below may be uncommented.
        //   out.uvar = copy_uvar(t.uvar, pia);
        out.uvar = t.uvar; 
        break;
    case TPrim:
        out.prim = t.prim;
        break;
    case TType:
    case TConstraint:
        break;
    case TKind:
        out.kind.params = copy_addr_list(t.kind.params, (TyCopier)copy_pi_type_p, pia);
        out.kind.body = copy_pi_type_p(t.kind.body, pia);
        break;
    case TSort:
      break;
    }

    return out;
}

Document* pretty_pi_value(void* val, PiType* type, PrettyValParams params, Allocator* a) {
    Document* out = NULL;
    switch (type->sort) {
    case TPrim: {
        switch (type->prim) {
        case Unit:  {
            out = mk_str_doc(mv_string(":unit"), a);
            break;
        }
        case Bool:  {
            uint8_t* uival = (uint8_t*) val;
            if (*uival == 0) {
                out = mk_str_doc(mv_string(":false"), a);
            } else {
                out = mk_str_doc(mv_string(":true"), a);
            }
            break;
        }
        case Address: {
            void** addr = (void**) val;
            out = pretty_ptr(*addr, a);
            break;
        }
        case Int_64: {
            int64_t* ival = (int64_t*) val;
            out = pretty_i64(*ival, a);
            break;
        }
        case Int_32: {
            int32_t* ival = (int32_t*) val;
            out =  pretty_i32(*ival, a);
            break;
        }
        case Int_16: {
            int16_t* ival = (int16_t*) val;
            out =  pretty_i16(*ival, a);
            break;
        }
        case Int_8: {
            int8_t* ival = (int8_t*) val;
            out =  pretty_i8(*ival, a);
            break;
        }
        case UInt_64: {
            uint64_t* uival = (uint64_t*) val;
            out =  pretty_u64(*uival, a);
            break;
        }
        case UInt_32: {
            uint32_t* uival = (uint32_t*) val;
            out =  pretty_u32(*uival, a);
            break;
        }
        case UInt_16: {
            uint16_t* uival = (uint16_t*) val;
            out =  pretty_u16(*uival, a);
            break;
        }
        case UInt_8: {
            uint8_t* uival = (uint8_t*) val;
            out =  pretty_u8(*uival, a);
            break;
        }
        case Float_32: {
            float32_t* fval = (float32_t*) val;
            out =  pretty_f32(*fval, a);
            break;
        }
        case Float_64: {
            float64_t* fval = (float64_t*) val;
            out =  pretty_f64(*fval, a);
            break;
        }
        case TFormer:  {
            TermFormer* pformer = (TermFormer*) val;
            out = pretty_former(*pformer, a);
            break;
        }
        case TMacro:  {
            void** addr = (void**) val;
            PtrArray nodes = mk_ptr_array(2, a);
            push_ptr(mk_str_doc(mv_string("macro"), a), &nodes);
            push_ptr(pretty_ptr(*addr, a), &nodes);
            out = mk_paren_doc("#<", ">", mv_sep_doc(nodes, a), a);
            break;
        }
        default: {
            out = mk_str_doc(mv_string("Error printing value: unrecognized primitive"), a);
            break;
        }
        }
        break;
    }
    case TProc: {
        void** addr = (void**) val;
        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mk_str_doc(mv_string("proc"), a), &nodes);
        push_ptr(pretty_ptr(*addr, a), &nodes);
        out = mk_paren_doc("#<", ">", mv_sep_doc(nodes, a), a);
        break;
    }
    case TTile: {
        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mk_str_doc(mv_string("tile"), a), &nodes);
        U64Array dims = mk_zero_index(type->tile.dimensions.len, a);
        for (size_t i = 0; i < type->tile.dimensions.len; i++) {
            if (type->tile.dimensions.data[i].is_uvar) {
                panic(mv_string("Cannot print array when type has undefined ."));
            }
            dims.data[i] = type->tile.dimensions.data[i].val;
        }

        U64Array index = mk_zero_index(dims.len, a);
        PtrArray array_stack = mk_ptr_array(dims.len, a);
        for (size_t i = 0; i < dims.len; i++) {
            PtrArray* arr = mem_alloc(sizeof(PtrArray), a);
            *arr = mk_ptr_array(dims.data[i], a);
            push_ptr(arr, &array_stack);
        }
        PiType* elt_type = type->tile.element;
        size_t elt_offset = pi_size_align(pi_size_of(*elt_type), pi_align_of(*elt_type));
        while (index_less(index, dims)) {
            size_t base = index_offset(index, dims);
            size_t inner_len = dims.data[dims.len - 1];
            PtrArray* inner_nodes = array_stack.data[array_stack.len - 1];
            for (size_t i = 0; i < inner_len; i++) {
                size_t index = base + i;
                push_ptr(pretty_pi_value(val + (index * elt_offset), elt_type, params, a), inner_nodes);
            }
            index.data[dims.len - 1] = inner_len;

            index.data[dims.len - 1]++;
            for (size_t i = 0; i < dims.len; i++) {
                size_t level = dims.len - (i + 1);
                if (index.data[level] >= dims.data[level]) {

                    // If we are not at the top, then we need to push ourselves
                    // into the array above us
                    if (level > 0) {
                        push_ptr(mv_group_doc(mk_paren_doc("[", "]", mv_sep_doc(*inner_nodes, a), a), a), array_stack.data[level - 1]);
                        inner_nodes = array_stack.data[level - 1];

                        PtrArray* arr = mem_alloc(sizeof(PtrArray), a);
                        *arr = mk_ptr_array(dims.data[i], a);
                        array_stack.data[level] = arr;
                        index.data[level] = 0;
                    }

                    size_t new_level = level == 0 ? level : level - 1;
                    index.data[new_level]++;
                } else {
                    break;
                }
            }
        }
        PtrArray* array_nodes = array_stack.data[0];
        push_ptr(mk_paren_doc("[", "]", mv_sep_doc(*array_nodes, a), a), &nodes);
        out = mk_paren_doc("(",")", mv_sep_doc(nodes, a), a);
        break;
    }
    case TUVar:
        out = mk_str_doc(mv_string("Can't print value of type ? (unification variable)"), a);
        break;
    case TStruct: {
        size_t current_offset = 0;

        PtrArray nodes = mk_ptr_array(1 + type->structure.fields.len, a);
        push_ptr(mv_str_doc((mk_string("struct", a)), a), &nodes);
        for (size_t i = 0; i < type->structure.fields.len; i++) {
            PtrArray fd_nodes = mk_ptr_array(2, a);
            Document* fname = mk_str_doc(symbol_to_string(type->structure.fields.data[i].key, a), a);
            PiType* ftype = type->structure.fields.data[i].val;

            // TODO (BUG): will segfault if the pointer isn't appropriately aligned.
            if (!type->structure.packed) {
                current_offset = pi_size_align(current_offset, pi_align_of(*ftype));
            }

            Document* arg = pretty_pi_value(val + current_offset, ftype, params, a);

            push_ptr(fname, &fd_nodes);
            push_ptr(arg,   &fd_nodes);
            Document* fd_doc = mv_group_doc(mk_paren_doc("[.", "]", mv_sep_doc(fd_nodes, a), a), a);

            push_ptr(fd_doc, &nodes);
            current_offset += pi_size_of(*ftype);
        }

        out = mk_paren_doc("(",")", mv_sep_doc(nodes, a), a);
        break;
    }
    case TEnum: {
        uint64_t tagidx = *(uint64_t*)val;

        if (tagidx >= type->enumeration.variants.len) {
            out = mk_str_doc(mv_string("Enum value has bad tag"), a);
        } else {
            PtrArray variant_types = *(PtrArray*)type->enumeration.variants.data[tagidx].val;

            // Symbol 
            Symbol tagname = type->enumeration.variants.data[tagidx].key;
            if (variant_types.len == 0) {
                PtrArray nodes = mk_ptr_array(2, a);
                push_ptr(mk_str_doc( mv_string(":"), a), &nodes); 
                push_ptr(mk_str_doc( symbol_to_string(tagname, a), a), &nodes); 
                out = mv_cat_doc(nodes, a);
            } else {
                PtrArray nodes = mk_ptr_array(1 + variant_types.len, a);
                push_ptr(mk_str_doc( symbol_to_string(tagname, a), a), &nodes); 

                size_t current_offset = sizeof(uint64_t); // Start after current tag
                for (size_t i = 0; i < variant_types.len; i++) {
                    PiType* ftype = variant_types.data[i];
                    current_offset = pi_size_align(current_offset, pi_align_of(*ftype));
                    Document* arg = pretty_pi_value(val + current_offset, ftype, params, a);
                    push_ptr(arg, &nodes);
                    current_offset += pi_size_of(*ftype);
                }
                out = mk_paren_doc("[:", "]", mv_sep_doc(nodes, a), a);
            }
        }
        break;
    }
    case TFlags: {
        uint64_t flagval = *(uint64_t*) val;
        PtrArray nodes = mk_ptr_array(4, a);
        push_ptr(mv_str_doc((mk_string("flags", a)), a), &nodes);
        uint64_t bit = 1;
        for (size_t i = 0; i < type->flags.flag_values.len; i++) {
            if (flagval & (bit << i)) {
                push_ptr(mk_str_doc(view_symbol_string(type->flags.flag_values.data[i]), a), &nodes);
            }
        }
        out = mk_paren_doc("(", ")", mv_sep_doc(nodes, a), a);
        break;
    }
    case TReset: {
        out = mk_str_doc(mv_string("#reset-point"), a);
        break;
    }
    case TResumeMark: {
        out = mk_str_doc(mv_string("#resue-mark"), a);
        break;
    }
    case TDynamic: {
        uint64_t dvar = *(uint64_t*)val;
        PtrArray nodes = mk_ptr_array(5, a);
        push_ptr(mk_str_doc(mv_string("(dynamic #"), a), &nodes);
        push_ptr(pretty_u64(dvar, a), &nodes);
        push_ptr(mk_str_doc(mv_string(": "), a), &nodes);
        push_ptr(pretty_pi_value(get_dynamic_val(dvar), type->dynamic, params, a), &nodes);
        push_ptr(mk_str_doc(mv_string(")"), a), &nodes);
        out = mv_cat_doc(nodes, a);
        break;
    }
    case TTraitInstance: {
        void* data = *(void**)val;
        PtrArray nodes = mk_ptr_array(5 + type->instance.implicit_fields.len + type->instance.fields.len, a);
        push_ptr(mk_str_doc(mv_string("(instance <TYPE>"), a), &nodes);
        for (size_t i = 0; i < type->instance.fields.len; i++) {
            SymAddrPiCell cell = type->instance.fields.data[i];
            PtrArray lcl_nodes = mk_ptr_array(2, a);
            push_ptr(mk_str_doc(symbol_to_string(cell.key, a), a), &lcl_nodes);
            push_ptr(pretty_pi_value(data, (PiType*)cell.val, params, a), &lcl_nodes);

            data += pi_size_of(*(PiType*)cell.val);
            push_ptr(mk_paren_doc("{.", "}", mv_sep_doc(lcl_nodes, a), a), &nodes);
        }
        for (size_t i = 0; i < type->instance.fields.len; i++) {
            SymAddrPiCell cell = type->instance.fields.data[i];
            PtrArray lcl_nodes = mk_ptr_array(2, a);
            push_ptr(mk_str_doc(symbol_to_string(cell.key, a), a), &lcl_nodes);
            push_ptr(pretty_pi_value(data, (PiType*)cell.val, params, a), &lcl_nodes);

            data += pi_size_of(*(PiType*)cell.val);
            push_ptr(mk_paren_doc("[.", "]", mv_sep_doc(lcl_nodes, a), a), &nodes);
        }
        push_ptr(mk_str_doc(mv_string(")"), a), &nodes);
        out = mv_cat_doc(nodes, a);
        break;
    }
    case TCType: {
        out = pretty_cval(&type->c_type, val, a);
        break;
    }
    case TVar: {
        out = mk_str_doc(symbol_to_string(type->var, a), a);
        break;
    }
    case TAll: {
        void** addr = (void**) val;
        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mk_str_doc(mv_string("all"), a), &nodes);
        push_ptr(pretty_ptr(*addr, a), &nodes);
        out = mk_paren_doc("#<", ">", mv_sep_doc(nodes, a), a);
        break;
    }
    case TSealed: {
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mk_str_doc(mv_string("(sealed "), a), &nodes);

        /* PtrArray impls = mk_ptr_array(type->sealed.implicits.len, a); */
        /* for (size_t i = 0; i < type->sealed.implicits.len; i++) { */
        /*     push_ptr(mk_str_doc(symbol_to_string(type->sealed.implicits.data[i], a), a), &impls); */
        /* } */
        /* push_ptr(mk_paren_doc("{", "}", mv_hsep_doc(impls, a), a), &nodes); */

        size_t offset = 0;
        PtrArray args = mk_ptr_array(type->sealed.vars.len, a);
        for (size_t i = 0; i < type->sealed.vars.len; i++) {
            void** pval = (void**)(val + offset);
            push_ptr(pretty_ptr(*pval, a), &args);
            offset += REGISTER_SIZE;
        }
        push_ptr(mk_paren_doc("[", "]", mv_hsep_doc(args, a), a), &nodes);
        push_ptr(pretty_pi_value(val + offset, type->sealed.body, params, a), &nodes);

        out = mv_sep_doc(nodes, a);
        break;
    }
    case TFam: {
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mk_str_doc(mv_string("(Fam"), a), &nodes);

        PtrArray args = mk_ptr_array(type->binder.vars.len, a);
        for (size_t i = 0; i < type->binder.vars.len; i++) {
            // Only annotate if type is complex kind
            PiType* vtype = type->binder.vars.data[i].val;
            Document* sym = mk_str_doc(symbol_to_string(type->binder.vars.data[i].key, a), a);
            if (vtype->sort == TKind) {
              PtrArray pnodes = mk_ptr_array(2, a);
              push_ptr(sym, &pnodes);
              push_ptr(pretty_type(vtype, params.type, a), &pnodes);
              push_ptr(mv_group_doc(mk_paren_doc("(", ")", mv_hsep_doc(pnodes, a), a), a), &args);
            } else {
              push_ptr(sym, &args);
            }
        }
        push_ptr(mk_paren_doc("[", "]", mv_hsep_doc(args, a), a), &nodes);
        push_ptr(pretty_type(type->binder.body, params.type, a), &nodes);

        out = mv_sep_doc(nodes, a);
        break;
    }
    case TCApp: {
        PtrArray nodes = mk_ptr_array(3 + type->app.args.len, a);
        push_ptr(mk_str_doc(mv_string("("), a), &nodes);
        push_ptr(pretty_type(type->app.fam, default_ptp, a), &nodes);
        for (size_t i = 0; i < type->app.args.len; i++) {
            push_ptr(pretty_type(type->app.args.data[i], params.type, a), &nodes);
        }
        push_ptr(mk_str_doc(mv_string(")"), a), &nodes);
        out = mv_sep_doc(nodes, a);
        break;
    }
    case TNamed: {
        out = pretty_pi_value(val, type->named.type, params, a);
        break;
    }
    case TDistinct:  {
        out = pretty_pi_value(val, type->distinct.type, params, a);
        break;
    }
    case TTrait:  {
        // trait #id (vars...) [.field ty1] ...
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mk_str_doc(mv_string("Trait"), a), &nodes);
        push_ptr(pretty_u64(type->trait.id, a), &nodes);

        PtrArray vars = mk_ptr_array(type->trait.vars.len, a);
        for (size_t i = 0; i < type->trait.vars.len; i++) {
            push_ptr(mk_str_doc(symbol_to_string(type->trait.vars.data[i], a), a), &vars);
        }
        push_ptr(mk_paren_doc("[", "]", mv_sep_doc(vars, a), a), &nodes);

        PtrArray field_nodes = mk_ptr_array(type->trait.implicit_fields.len + type->trait.fields.len, a);
        for (size_t i = 0; i < type->trait.fields.len; i++) {
            PtrArray field = mk_ptr_array(4, a);
            SymAddrPiCell cell = type->trait.fields.data[i];
            push_ptr(mk_str_doc(mv_string("."), a), &field);
            push_ptr(mk_str_doc(symbol_to_string(cell.key, a), a), &field);
            push_ptr(mk_str_doc(mv_string(" "), a), &field);
            // TODO: make this pretty value?
            push_ptr(pretty_type(cell.val, params.type, a), &field);

            push_ptr(mk_paren_doc("{", "}", mv_sep_doc(field, a), a), &field_nodes);
        }

        for (size_t i = 0; i < type->trait.fields.len; i++) {
            PtrArray field = mk_ptr_array(4, a);
            SymAddrPiCell cell = type->trait.fields.data[i];
            push_ptr(mk_str_doc(mv_string("."), a), &field);
            push_ptr(mk_str_doc(symbol_to_string(cell.key, a), a), &field);
            push_ptr(mk_str_doc(mv_string(" "), a), &field);
            push_ptr(pretty_type(cell.val, params.type, a), &field);

            push_ptr(mk_paren_doc("[", "]", mv_sep_doc(field, a), a), &field_nodes);
        }
        push_ptr(mv_nest_doc(2, mv_group_doc(mv_sep_doc(field_nodes, a), a), a), &nodes);

        out = mv_sep_doc(nodes, a);
        break;
    }
    case TType:
    case TConstraint: 
    case TKind: 
    case TSort: {
        PiType** ptype = (PiType**) val;
        out = pretty_type(*ptype, params.type, a);
        break;
    }

    }
    if (out == NULL) {
        PtrArray vals = mk_ptr_array(2, a);
        push_ptr(mk_str_doc(mv_string("Error printing value: it's type has unrecognised sort:"), a), &vals);
        // TODO: pretty int (default enum size?): 
        push_ptr(pretty_i32(type->sort, a), &vals);
        out = mv_sep_doc(vals, a);
    }
    return out;
}


Document* pretty_type_internal(PiType* type, PrettyTypeParams ctx, Allocator* a) {
    bool should_wrap = ctx.should_wrap;
    bool show_named = ctx.show_named;
    ctx.should_wrap = true;
    ctx.show_named = false;

    DocStyle cstyle = scolour(colour(209, 118, 219), dstyle);
    DocStyle vstyle = scolour(colour(38, 181, 43), dstyle);
    DocStyle pstyle = scolour(colour(52, 216, 235), dstyle);
    DocStyle field_style = scolour(colour(149, 187, 191), dstyle);

    Document* out = NULL;
    switch (type->sort) {
    case TPrim:
        switch (type->prim) {
        case Int_64: 
            out = mk_cstr_doc("I64", a);
            break;
        case Int_32: 
            out = mk_cstr_doc("I32", a);
            break;
        case Int_16: 
            out = mk_cstr_doc("I16", a);
            break;
        case Int_8: 
            out = mk_cstr_doc("I8", a);
            break;
        case UInt_64: 
            out = mk_cstr_doc("U64", a);
            break;
        case UInt_32: 
            out = mk_cstr_doc("U32", a);
            break;
        case UInt_16: 
            out = mk_cstr_doc("U16", a);
            break;
        case UInt_8: 
            out = mk_cstr_doc("U8", a);
            break;
        case Float_32:
            out = mk_cstr_doc("F32", a);
            break;
        case Float_64: 
            out = mk_cstr_doc("F64", a);
            break;
        case Unit: 
            out = mk_cstr_doc("Unit", a);
            break;
        case Bool: 
            out = mk_cstr_doc("Bool", a);
            break;
        case Address: 
            out = mk_cstr_doc("Address", a);
            break;
        case TFormer: 
            out = mk_cstr_doc("Former", a);
            break;
        case TMacro: 
            out = mk_cstr_doc("Macro", a);
            break;
        }
        if (out == NULL) panic(mv_string("Invalid type provided to pretty_type."));
        out = mv_style_doc(pstyle, out, a);
        break;

    case TProc: {
        PtrArray head_nodes = mk_ptr_array(4, a);
        push_ptr(mv_style_doc(cstyle, mv_str_doc((mk_string("Proc", a)), a), a), &head_nodes);
        if (type->proc.implicits.len != 0) {
            PtrArray arg_nodes = mk_ptr_array(type->proc.implicits.len, a);
            for (size_t i = 0; i < type->proc.implicits.len; i++) {
                push_ptr(pretty_type_internal(type->proc.implicits.data[i], ctx, a), &arg_nodes);
            }
            push_ptr(mv_nest_doc(2, mv_group_doc(mk_paren_doc("{", "}", mv_sep_doc(arg_nodes, a), a), a), a), &head_nodes);
        }

        PtrArray arg_nodes = mk_ptr_array(type->proc.args.len, a);
        for (size_t i = 0; i < type->proc.args.len; i++) {
            push_ptr(pretty_type_internal(type->proc.args.data[i], ctx, a), &arg_nodes);
        }
        push_ptr(mv_nest_doc(2, mv_group_doc(mk_paren_doc("[", "]", mv_sep_doc(arg_nodes, a), a), a), a), &head_nodes);

        PtrArray nodes = mk_ptr_array(4, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
        push_ptr(mv_nest_doc(2, pretty_type_internal(type->proc.ret, ctx, a), a), &nodes);

        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TTile: {
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mv_style_doc(cstyle, mv_str_doc((mk_string("Tile", a)), a), a), &nodes);

        PtrArray dim_nodes = mk_ptr_array(type->tile.dimensions.len, a);
        for (size_t i = 0; i < type->tile.dimensions.len; i++) {
            Dimension dim = type->tile.dimensions.data[i];
            if (dim.is_uvar) {
                push_ptr(mk_cstr_doc("?", a), &dim_nodes);
            } else {
                push_ptr(pretty_u64(dim.val, a), &dim_nodes);
            }
        }
        push_ptr(mv_nest_doc(2, mv_group_doc(mk_paren_doc("[", "]", mv_sep_doc(dim_nodes, a), a), a), a), &nodes);

        push_ptr(pretty_type_internal(type->tile.element, ctx, a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TUVar:
        out = mk_paren_doc("<", ">", pretty_uvar_type(type->uvar, a), a);
        break;
    case TStruct: {
        PtrArray head_nodes = mk_ptr_array(2, a);
        push_ptr(mv_style_doc(cstyle, mv_str_doc((mk_string("Struct", a)), a), a), &head_nodes);
        if (type->structure.packed) {
            push_ptr(mv_str_doc((mk_string("packed", a)), a), &head_nodes);
        }

        ctx.should_wrap = false;
        PtrArray fields = mk_ptr_array( type->structure.fields.len, a);
        for (size_t i = 0; i < type->structure.fields.len; i++) {
            PtrArray fd_nodes = mk_ptr_array(2, a);
            Document* fname = mv_style_doc(field_style, mk_str_doc(symbol_to_string(type->structure.fields.data[i].key, a), a), a);
            Document* arg = mv_nest_doc(2, pretty_type_internal(type->structure.fields.data[i].val, ctx, a), a);

            push_ptr(fname, &fd_nodes);
            push_ptr(arg,   &fd_nodes);
            Document* fd_doc = mv_group_doc(mk_paren_doc("[.", "]", mv_sep_doc(fd_nodes, a), a), a);

            push_ptr(fd_doc, &fields);
        }

        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
        push_ptr(mv_nest_doc(2, mv_sep_doc(fields, a), a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TEnum: {
        PtrArray head_nodes = mk_ptr_array(1 + type->enumeration.variants.len, a);
        push_ptr(mv_style_doc(cstyle, mv_str_doc((mk_string("Enum", a)), a), a), &head_nodes);
        push_ptr(pretty_u8(type->enumeration.tag_size, a), &head_nodes);

        PtrArray variants = mk_ptr_array(1 + type->enumeration.variants.len, a);
        for (size_t i = 0; i < type->enumeration.variants.len; i++) {
            PtrArray var_nodes = mk_ptr_array(2, a);
            PtrArray name_nodes= mk_ptr_array(2, a);
            push_ptr(mv_cstr_doc(":", a), &name_nodes);
            push_ptr(mk_str_doc(view_symbol_string(type->enumeration.variants.data[i].key), a), &name_nodes);
            Document* fname = mv_style_doc(field_style, mv_cat_doc(name_nodes, a), a);

            PtrArray* types = type->enumeration.variants.data[i].val;
            PtrArray ty_nodes = mk_ptr_array(types->len, a);
            for (size_t j = 0; j < types->len; j++) {
                Document* arg = pretty_type_internal((PiType*)types->data[j], ctx, a);
                push_ptr(arg, &ty_nodes);
            }

            push_ptr(fname, &var_nodes);
            Document* var_doc;
            if (ty_nodes.len != 0) {
                Document* ptypes = mv_nest_doc(2, mv_sep_doc(ty_nodes, a), a);
                push_ptr(ptypes, &var_nodes);
                var_doc = mv_group_doc(mk_paren_doc("[", "]",mv_sep_doc(var_nodes, a), a), a);
            } else {
                var_doc = mv_sep_doc(var_nodes, a);
            }

            push_ptr(var_doc, &variants);
        }

        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
        push_ptr(mv_nest_doc(2, mv_sep_doc(variants, a), a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TFlags: {
        PtrArray nodes = mk_ptr_array(4, a);
        push_ptr(mv_str_doc((mk_string("Flags", a)), a), &nodes);
        for (size_t i = 0; i < type->flags.flag_values.len; i++) {
            push_ptr(mk_str_doc(view_symbol_string(type->flags.flag_values.data[i]), a), &nodes);
        }
        out = mk_paren_doc("(", ")", mv_sep_doc(nodes, a), a);
        break;
    }
    case TReset: {
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mk_str_doc(mv_string("Reset"), a), &nodes);
        push_ptr(pretty_type_internal(type->reset.in, ctx, a), &nodes);
        push_ptr(pretty_type_internal(type->reset.out, ctx, a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TResumeMark: {
        out = mk_str_doc(mv_string("pretty_type_internal unimplemented for Resume Mark"), a);
        break;
    }
    case TDynamic: {
        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Dynamic"), a), a), &nodes);
        ctx.should_wrap = false;
        push_ptr(pretty_type_internal(type->dynamic, ctx, a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TNamed:  {
        if (show_named) {
            PtrArray nodes = mk_ptr_array(2, a);
            PtrArray name_group = mk_ptr_array(5, a);
            push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Named" ), a), a), &name_group);

            if (type->named.args) {
                PtrArray args = mk_ptr_array(type->named.args->len + 1, a);
                push_ptr(mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->named.name, a), a), a),
                         &args);
                for (size_t i = 0; i < type->named.args->len; i++) {
                    push_ptr(mv_nest_doc(2, pretty_type_internal(type->named.args->data[i], ctx, a), a), &args);
                }
                Document* inner = mk_paren_doc("(", ")", mv_sep_doc(args, a), a);
                push_ptr(mv_nest_doc(2, mv_group_doc(inner, a), a), &name_group);
            } else {
                Document* inner = mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->named.name, a), a), a);
                push_ptr(mv_nest_doc(2, inner, a), &name_group);
            }

            ctx.should_wrap = false;
            push_ptr(mv_group_doc(mv_hsep_doc(name_group, a), a), &nodes);
            push_ptr(mv_nest_doc(2, pretty_type_internal(type->named.type, ctx, a), a), &nodes);
            out = mv_sep_doc(nodes, a);
            if (should_wrap) {
                out = mk_paren_doc("(", ")", out, a);
            }
        } else {
            Document* base = mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->named.name, a), a), a);

            if (type->named.args) {
                PtrArray args = mk_ptr_array(type->named.args->len + 1, a);
                push_ptr(base, &args);
                for (size_t i = 0; i < type->named.args->len; i++) {
                    push_ptr(mv_nest_doc(2, pretty_type_internal(type->named.args->data[i], ctx, a), a), &args);
                }
                out = mv_sep_doc(args, a);
                if (should_wrap) out = mk_paren_doc("(", ")", out, a);
            } else {
                out = base;
            }
        }
        break;
    }
    case TDistinct:  {
        // Opaque types whose innter types are named should print as name-only!
        if (!show_named || type->distinct.source_module) {
            Document* base = mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->distinct.name, a), a), a);

            if (type->distinct.args) {
                PtrArray args = mk_ptr_array(type->distinct.args->len + 1, a);
                push_ptr(base, &args);
                for (size_t i = 0; i < type->distinct.args->len; i++) {
                    push_ptr(mv_nest_doc(2, pretty_type_internal(type->distinct.args->data[i], ctx, a), a), &args);
                }
                out = mv_sep_doc(args, a);
                if (should_wrap) out = mk_paren_doc("(", ")", out, a);
            } else {
                out = base;
            }
        } else {
            // 'Default' path
            PtrArray nodes = mk_ptr_array(6, a);
            if (type->distinct.source_module) {
                push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Opaque" ), a), a), &nodes);
            } else {
                push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Distinct" ), a), a), &nodes);
            }

            push_ptr(mk_str_doc(view_symbol_string(type->distinct.name), a), &nodes);
            if (type->distinct.args) {
                PtrArray args = mk_ptr_array(type->distinct.args->len, a);
                for (size_t i = 0; i < type->distinct.args->len; i++) {
                    push_ptr(pretty_type_internal(type->distinct.args->data[i], ctx, a), &args);
                }
                push_ptr(mk_paren_doc("(", ")", mv_sep_doc(args, a), a), &nodes);
            }
            push_ptr(mk_str_doc(mv_string(" " ), a), &nodes);
            ctx.should_wrap = false;
            push_ptr(pretty_type_internal(type->distinct.type, ctx, a), &nodes);
            out = mv_sep_doc(nodes, a);
            if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        }
        break;
    }
    case TTrait:  {
        PtrArray head_nodes = mk_ptr_array(3, a);
        push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Trait" ), a), a), &head_nodes);
        push_ptr(mk_str_doc(view_symbol_string(type->trait.name), a), &head_nodes);

        PtrArray vars = mk_ptr_array(type->trait.vars.len, a);
        for (size_t i = 0; i < type->trait.vars.len; i++) {
            push_ptr(mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->trait.vars.data[i], a), a), a), &vars);
        }
        push_ptr(mk_paren_doc("[", "]", mv_sep_doc(vars, a), a), &head_nodes);

        PtrArray field_nodes = mk_ptr_array(type->trait.implicit_fields.len + type->trait.fields.len, a);
        for (size_t i = 0; i < type->trait.implicit_fields.len; i++) {
            PtrArray fd_nodes = mk_ptr_array(2, a);
            Document* fname = mv_style_doc(field_style, mk_str_doc(symbol_to_string(type->trait.implicit_fields.data[i].key, a), a), a);
            Document* arg = pretty_type_internal(type->trait.implicit_fields.data[i].val, ctx, a);

            push_ptr(fname, &fd_nodes);
            push_ptr(arg,   &fd_nodes);
            Document* fd_doc = mk_paren_doc("{.", "}", mv_sep_doc(fd_nodes, a), a);

            push_ptr(mv_group_doc(fd_doc, a), &field_nodes);
        }
        for (size_t i = 0; i < type->trait.fields.len; i++) {
            PtrArray fd_nodes = mk_ptr_array(2, a);
            Document* fname = mv_style_doc(field_style, mk_str_doc(symbol_to_string(type->trait.fields.data[i].key, a), a), a);
            Document* arg = pretty_type_internal(type->trait.fields.data[i].val, ctx, a);

            push_ptr(fname, &fd_nodes);
            push_ptr(arg,   &fd_nodes);
            Document* fd_doc = mk_paren_doc("[.", "]", mv_sep_doc(fd_nodes, a), a);

            push_ptr(mv_group_doc(fd_doc, a), &field_nodes);
        }
        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
        push_ptr(mv_nest_doc(2, mv_sep_doc(field_nodes, a), a), &nodes);
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TTraitInstance: {
        if (show_named) {
            PtrArray head_nodes = mk_ptr_array(2, a);
            push_ptr(mv_style_doc(field_style, mk_str_doc(mv_string("Instance" ), a), a), &head_nodes);
            push_ptr(pretty_u64(type->instance.instance_of, a), &head_nodes);

            PtrArray nodes = mk_ptr_array(1 + type->instance.implicit_fields.len + type->instance.fields.len, a);
            push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
            for (size_t i = 0; i < type->instance.implicit_fields.len; i++) {
                PtrArray fd_nodes = mk_ptr_array(2, a);
                Document* fname = mv_style_doc(field_style, mk_str_doc(symbol_to_string(type->instance.implicit_fields.data[i].key, a), a), a);
                Document* arg = pretty_type_internal(type->instance.implicit_fields.data[i].val, ctx, a);

                push_ptr(fname, &fd_nodes);
                push_ptr(arg,   &fd_nodes);
                Document* fd_doc = mk_paren_doc("[.", "]", mv_sep_doc(fd_nodes, a), a);

                push_ptr(mv_nest_doc(2, mv_group_doc(fd_doc, a), a), &nodes);
            }
            for (size_t i = 0; i < type->instance.fields.len; i++) {
                PtrArray fd_nodes = mk_ptr_array(2, a);
                Document* fname = mv_style_doc(field_style, mk_str_doc(symbol_to_string(type->instance.fields.data[i].key, a), a), a);
                Document* arg = pretty_type_internal(type->instance.fields.data[i].val, ctx, a);

                push_ptr(fname, &fd_nodes);
                push_ptr(arg,   &fd_nodes);
                Document* fd_doc = mk_paren_doc("[.", "]", mv_sep_doc(fd_nodes, a), a);

                push_ptr(mv_nest_doc(2, mv_group_doc(fd_doc, a), a), &nodes);
            }
            out = mv_sep_doc(nodes, a);
            if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        } else {
            PtrArray nodes = mk_ptr_array(1 + type->instance.args.len, a);
            push_ptr(mk_str_doc(view_symbol_string(type->instance.name), a), &nodes);

            for (size_t i = 0; i < type->instance.args.len; i++) {
                push_ptr(pretty_type_internal(type->instance.args.data[i], ctx, a), &nodes);
            }

            out = mv_sep_doc(nodes, a);
            if (should_wrap && nodes.len > 1) out = mk_paren_doc("(", ")", out, a);
        }

        break;
    }
    case TCType: {
        out = pretty_ctype(&type->c_type, a);
        break;
    }
    case TVar: {
        out = mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->var, a), a), a);
        break;
    }
    case TAll: {
        PtrArray head_nodes = mk_ptr_array(2, a);
        push_ptr(mv_style_doc(cstyle, mv_str_doc((mk_string("All", a)), a), a), &head_nodes);
        PtrArray args = mk_ptr_array(type->binder.vars.len, a);
        for (size_t i = 0; i < type->binder.vars.len; i++) {
            PiType* vtype = type->binder.vars.data[i].val;
            Document* sym = mk_str_doc(symbol_to_string(type->binder.vars.data[i].key, a), a);
            if (vtype->sort == TKind) {
              PtrArray pnodes = mk_ptr_array(2, a);
              push_ptr(sym, &pnodes);
              push_ptr(pretty_type_internal(vtype, ctx, a), &pnodes);
              push_ptr(mv_group_doc(mk_paren_doc("(", ")", mv_hsep_doc(pnodes, a), a), a), &args);
            } else {
              push_ptr(sym, &args);
            }
        }
        push_ptr(mv_nest_doc(2, mv_group_doc(mk_paren_doc("[", "]", mv_hsep_doc(args, a), a), a), a), &head_nodes);

        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);

        ctx.should_wrap = false;
        push_ptr(mv_nest_doc(2, pretty_type_internal(type->binder.body, ctx, a), a), &nodes);

        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TSealed: {
        PtrArray head_nodes = mk_ptr_array(4, a);
        push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Sealed" ), a), a), &head_nodes);
        PtrArray types = mk_ptr_array(type->sealed.vars.len, a);
        for (size_t i = 0; i < type->sealed.vars.len; i++) {
            push_ptr(mv_style_doc(vstyle, mk_str_doc(symbol_to_string(type->sealed.vars.data[i], a), a), a), &types);
        }
        Document* ty_args = mk_paren_doc("[", "]", mv_hsep_doc(types, a), a);
        push_ptr(mv_nest_doc(2, mv_group_doc(ty_args, a), a), &head_nodes);

        PtrArray implicits = mk_ptr_array(type->sealed.implicits.len, a);
        for (size_t i = 0; i < type->sealed.implicits.len; i++) {
            push_ptr(pretty_type_internal(type->sealed.implicits.data[i], ctx, a), &implicits);
        }
        if (implicits.len > 0) {
            Document* impl_args = mk_paren_doc("{", "}", mv_hsep_doc(implicits, a), a);
            push_ptr(mv_nest_doc(2, mv_group_doc(impl_args, a), a), &head_nodes);
        }

        PtrArray nodes = mk_ptr_array(2, a);
        push_ptr(mv_group_doc(mv_sep_doc(head_nodes, a), a), &nodes);
        ctx.should_wrap = false;
        push_ptr(mv_nest_doc(2, pretty_type_internal(type->sealed.body, ctx, a), a), &nodes);

        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TCApp: {
        PtrArray nodes = mk_ptr_array(type->app.args.len + 1, a);
        push_ptr(pretty_type_internal(type->app.fam, ctx, a), &nodes);
        for (size_t i = 0; i < type->app.args.len; i++) {
            push_ptr(pretty_type_internal(type->app.args.data[i], ctx, a), &nodes);
        }
        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TFam: {
        PtrArray nodes = mk_ptr_array(2, a);
        PtrArray head_group = mk_ptr_array(2, a);
        push_ptr(mv_style_doc(cstyle, mk_str_doc(mv_string("Family" ), a), a), &head_group);
        PtrArray vars = mk_ptr_array(type->binder.vars.len, a);
        for (size_t i = 0; i < type->binder.vars.len; i++) {
            PiType* vtype = type->binder.vars.data[i].val;
            Document* sym = mk_str_doc(symbol_to_string(type->binder.vars.data[i].key, a), a);
            if (vtype->sort == TKind) {
              PtrArray pnodes = mk_ptr_array(2, a);
              push_ptr(sym, &pnodes);
              push_ptr(pretty_type_internal(vtype, ctx, a), &pnodes);
              push_ptr(mv_group_doc(mk_paren_doc("(", ")", mv_hsep_doc(pnodes, a), a), a), &vars);
            } else {
              push_ptr(sym, &vars);
            }
        }
        push_ptr(mk_paren_doc("[", "]", mv_sep_doc(vars, a), a), &head_group);
        push_ptr(mv_group_doc(mv_sep_doc(head_group, a), a), &nodes);

        ctx.should_wrap = false;
        push_ptr(mv_nest_doc(2, pretty_type_internal(type->binder.body, ctx, a), a), &nodes);

        out = mv_sep_doc(nodes, a);
        if (should_wrap) out = mk_paren_doc("(", ")", out, a);
        break;
    }
    case TType:
        out = mv_style_doc(cstyle, mk_str_doc(mv_string("Type"), a), a);
        break;
    case TConstraint:
        out = mv_style_doc(cstyle, mk_str_doc(mv_string("Constraint"), a), a);
        break;
    case TKind: {
        PtrArray nodes = mk_ptr_array(3, a);
        push_ptr(mv_style_doc(cstyle, mk_cstr_doc("Kind", a), a), &nodes);
        PtrArray arg_nodes = mk_ptr_array(type->kind.params.len, a);
        for (size_t i = 0; i < type->kind.params.len; i++) {
            push_ptr(pretty_type_internal(type->kind.params.data[i], ctx, a), &arg_nodes);
        }
        push_ptr(mk_paren_doc("[", "]", mv_sep_doc(arg_nodes, a), a), &nodes);
        push_ptr(pretty_type_internal(type->kind.body, ctx, a), &nodes);
        out = mv_sep_doc(nodes, a);
        break;
    }
    case TSort:
        out = mv_style_doc(cstyle, mk_str_doc(mv_string("Sort"), a), a);
        break;
    }
    if (out == NULL) {
        out = mk_str_doc(mv_string("Error printing type: unrecognised sort."), a);
    }
    return mv_group_doc(out, a);
}

Document* pretty_type(PiType* type, PrettyTypeParams params, Allocator* a) {
    Document* pretty_type = pretty_type_internal(type, params, a);

    DocStyle default_style = scolour(colour(220, 220, 220), dstyle);
    return mv_style_doc(default_style, pretty_type, a);
}


bool is_kind(PiType type) { return (type.sort == TType) |(type.sort == TConstraint) | (type.sort == TKind); }
bool is_sort(PiType type) { return type.sort == TSort; }
bool is_sort_or_kind(PiType type) { return (type.sort == TSort) | (type.sort == TType) |(type.sort == TConstraint) | (type.sort == TKind); }

size_t pi_size_align(size_t size, size_t align) {
    size_t rem = size % align;
    size_t pad = rem == 0 ? 0 : align - rem;
    return size + pad;
}

size_t pi_stack_align(size_t in) {
    return pi_size_align(in, 8);
}

size_t pi_stack_size_of(PiType type) {
    return pi_stack_align(pi_size_of(type));
}

// TODO: replace the size/align of functions with one which returns both!
Result_t pi_maybe_stack_size_of(PiType type, size_t* out) {
    Result_t res = pi_maybe_size_of(type, out);
    if (res != Ok) return res;
    *out = pi_stack_align(*out);
    return Ok;
}

size_t pi_size_of(PiType type) {
    size_t out = 0;
    Result_t result = pi_maybe_size_of(type, &out);
    if (result == Err) {
        panic(mv_string("pi_size_of called with invalid type!"));
    }
    return out;
}

Result_t pi_maybe_size_of(PiType type, size_t* out) {
    switch (type.sort) {
    case TPrim:
        switch (type.prim) {
        case Unit:
            *out = 0;
            return Ok;
        case Bool:
            *out = sizeof(uint8_t);
            return Ok;
        case Address:
        case Int_64:
        case UInt_64:
        case Float_64:
            *out = sizeof(int64_t);
            return Ok;
        case Int_32:
        case UInt_32:
        case Float_32:
            *out = sizeof(int32_t);
            return Ok;
        case Int_16:
        case UInt_16:
            *out = sizeof(int16_t);
            return Ok;
        case Int_8:
        case UInt_8:
            *out = sizeof(int8_t);
            return Ok;
        case TFormer:
            *out = sizeof(TermFormer);
            return Ok;
        case TMacro:
            *out = ADDRESS_SIZE;
            return Ok;
        default:
            panic(mv_string("pi-maybe-size-of: unrecognized primitive."));
        }
        break;
    case TProc:
        *out = ADDRESS_SIZE;
        return Ok;
    case TTile: {
        size_t align = 1;
        size_t size = 1;
        Result_t res = pi_maybe_size_of(*(PiType*)type.tile.element, &size);
        if (res != Ok) return res;
        res = pi_maybe_align_of(*(PiType*)type.tile.element, &align);
        if (res != Ok) return res;
        *out = pi_size_align(size, align);
        size_t total_len = 1;
        for (size_t i = 0; i < type.tile.dimensions.len; i++) {
            Dimension dim = type.tile.dimensions.data[i]; 
            if (dim.is_uvar) {
                panic(mv_string("Cannot get size of array: dimensions are not resolved."));
            } else {
                total_len *= dim.val;
            }
        }
        *out = *out * total_len;
        return Ok;
    }
    case TStruct: {
        size_t align = 1;
        size_t total = 0; 
        for (size_t i = 0; i < type.structure.fields.len; i++) {
            size_t tmp_align;
            Result_t res = pi_maybe_align_of(*(PiType*)type.structure.fields.data[i].val, &tmp_align);
            if (res != Ok) return res;
            if (!type.structure.packed) {
                align = align > tmp_align ? align : tmp_align;
                total = pi_size_align(total, tmp_align);
            }
            size_t field_size;
            res = pi_maybe_size_of(*(PiType*)type.structure.fields.data[i].val, &field_size);
            if (res != Ok) return res;
            total += field_size;
        }
        if (!type.structure.packed) {
            *out = pi_size_align(total, align);
        } else {
            *out = total;
        }
        return Ok;
    }
    case TEnum: {
        size_t max = 0; 
        size_t align = type.enumeration.tag_size / 8;
        size_t tag_size = type.enumeration.tag_size / 8;
        for (size_t i = 0; i < type.enumeration.variants.len; i++) {
            size_t total = tag_size;
            PtrArray types = *(PtrArray*)type.enumeration.variants.data[i].val;
            for (size_t i = 0; i < types.len; i++) {
                size_t var_align;
                Result_t res = pi_maybe_align_of(*(PiType*)types.data[i], &var_align);
                if (res != Ok) return res;
                align = align > var_align ? align : var_align;

                size_t field_size;
                res = pi_maybe_size_of(*(PiType*)types.data[i], &field_size);
                if (res != Ok) return res;

                // For empty fields, DO NOT modify total
                if (field_size == 0) continue;

                total = pi_size_align(total, var_align);
                total += field_size;
            }

            if (total > max) {
                max = total;
            }
        }

        // Add 1 for tag!
        *out = pi_size_align(max, align);
        return Ok;
    }
    case TFlags: {
        *out = type.flags.flag_size / 8;
        return Ok;
    }

    case TReset:
    case TResumeMark: 
    case TDynamic:
        *out = ADDRESS_SIZE;
        return Ok;
    case TNamed:
        return pi_maybe_size_of(*type.named.type, out);
    case TDistinct:
        return pi_maybe_size_of(*type.distinct.type, out);
    case TTrait:
        panic(mv_string("pi_maybe_size_of not implemented for sort: Trait."));
    case TTraitInstance:
        *out = ADDRESS_SIZE;
        return Ok;
    case TCType:
        *out = c_size_of(type.c_type);
        return Ok;
    case TVar:
        return Err;
    case TAll:
        *out = ADDRESS_SIZE;
        return Ok;
    case TSealed: {
        size_t total = (REGISTER_SIZE * type.sealed.vars.len) + (ADDRESS_SIZE * type.sealed.implicits.len); 
        size_t align = 8;
        {
            size_t tmp_align;
            Result_t res = pi_maybe_align_of(*type.sealed.body, &tmp_align);
            if (res != Ok) return res;
            total = pi_size_align(total, tmp_align);
            align = align > tmp_align ? align : tmp_align;
            size_t body_size;
            res = pi_maybe_size_of(*type.sealed.body, &body_size);
            if (res != Ok) return res;
            total += body_size;
        }
        *out = pi_size_align(total, align);
        return Ok;
    }
    case TCApp:
        return Err;
    case TFam:
        return Err;

    // All types are represented with pointers at runtime
    case TType: 
    case TConstraint: 
    case TKind: 
    case TSort:
        *out = sizeof(PiType*);
        return Ok;
    case TUVar:
        return Err;
    }

    // If we haven't returned at this point, then the tag is invalid
    // (or pi_maybe_size_of doesn't support this type yet).
    panic(mv_string("pi_maybe_size_of received invalid type."));
}

size_t pi_align_of(PiType type) {
    size_t out = 0;
    Result_t result = pi_maybe_align_of(type, &out);
    if (result == Err) {
        panic(mv_string("pi_align_of called with invalid type!"));
    }
    return out;
}

Result_t pi_instance_size_of(PiType type, size_t* out) {
  size_t align = 1;
  size_t total = 0; 
  for (size_t i = 0; i < type.instance.implicit_fields.len; i++) {
    size_t tmp_align;
    Result_t res = pi_maybe_align_of(*(PiType*)type.instance.implicit_fields.data[i].val, &tmp_align);
    if (res != Ok) goto invalid_type;
    align = align > tmp_align ? align : tmp_align;
    total = pi_size_align(total, tmp_align);
    size_t field_size;
    res = pi_maybe_size_of(*(PiType*)type.instance.implicit_fields.data[i].val, &field_size);
    if (res != Ok) goto invalid_type;
    total += field_size;
  }
  for (size_t i = 0; i < type.instance.fields.len; i++) {
    size_t tmp_align;
    Result_t res = pi_maybe_align_of(*(PiType*)type.instance.fields.data[i].val, &tmp_align);
    if (res != Ok) goto invalid_type;
    align = align > tmp_align ? align : tmp_align;
    total = pi_size_align(total, tmp_align);
    size_t field_size;
    res = pi_maybe_size_of(*(PiType*)type.instance.fields.data[i].val, &field_size);
    if (res != Ok) goto invalid_type;
    total += field_size;
  }

  *out = total;
  return Ok;

 invalid_type:
  return Err;
}

Result_t pi_maybe_align_of(PiType type, size_t* out) {
    switch (type.sort) {
    case TPrim:
        switch (type.prim) {
        case Unit:
            *out = 0;
            return Ok;
        case Bool:
            *out = sizeof(uint8_t);
            return Ok;
        case Address:
        case Int_64:
        case UInt_64:
        case Float_64:
            *out = sizeof(int64_t);
            return Ok;
        case Int_32:
        case UInt_32:
        case Float_32:
            *out = sizeof(int32_t);
            return Ok;
        case Int_16:
        case UInt_16:
            *out = sizeof(int16_t);
            return Ok;
        case Int_8:
        case UInt_8:
            *out = sizeof(int8_t);
            return Ok;
        case TFormer:
            *out = sizeof(TermFormer);
            return Ok;
        default:
            panic(mv_string("pi_maybe_align_of received invalid primitive"));
        }
        return sizeof(uint64_t);
    case TProc:
        *out = sizeof(uint64_t);
        return Ok;
    case TTile:
        return pi_maybe_align_of(*type.tile.element, out);
    case TStruct: {
        // TODO (INVESTIGATE BUG): determine how we calculate alignment of
        //   packed struct? is it minimum of all fields?
        if (type.structure.packed) {
            *out = type.structure.fields.len == 0 ? 0 : 1;
            return Ok;
        }
        size_t align = 1; 
        for (size_t i = 0; i < type.structure.fields.len; i++) {
            size_t field_align;
            Result_t res = pi_maybe_align_of(*(PiType*)type.structure.fields.data[i].val, &field_align);
            if (res != Ok) return res;
            // align = max(align, field_align)
            align = align > field_align ? align : field_align;
        }
        *out = align;
        return Ok;
    }
    case TEnum: {
        // Note: this will set it to max, maybe we should shrink the tag size (16 bits? variable bits?)
        size_t align = 8; 
        for (size_t i = 0; i < type.enumeration.variants.len; i++) {
            PtrArray types = *(PtrArray*)type.enumeration.variants.data[i].val;
            for (size_t j = 0; j < types.len; j++) {
                size_t field_align;
                Result_t res = pi_maybe_align_of(*(PiType*)types.data[j], &field_align);
                if (res != Ok) return res;
                // align = max(align, field_align)
                align = field_align > align ? field_align : align;
            }
        }
        *out = align;
        return Ok;
    }
    case TFlags: {
        *out = type.flags.flag_size / 8;
        return Ok;
    }

    case TReset:
    case TResumeMark: 
    case TDynamic:
        *out = ADDRESS_ALIGN;
        return Ok;
    case TNamed:
        return pi_maybe_align_of(*type.named.type, out);
    case TDistinct:
        return pi_maybe_align_of(*type.distinct.type, out);
    case TTrait:
        return Err;
    case TTraitInstance:
        *out = ADDRESS_ALIGN;
        return Ok;
    case TCType:
        *out = c_align_of(type.c_type);
        break;
    case TVar:
        return Err;
    case TSealed: {
        size_t align = ADDRESS_ALIGN;
        size_t inner = 0;
        Result_t ret = pi_maybe_align_of(*type.sealed.body, &inner);
        *out = (align > inner) ? align : inner;
        return ret;
    }
    case TAll:
        *out = sizeof(void*);
        return Ok;
    case TFam:
        return Err;
    case TCApp:
        return Err;
    case TType: 
    case TConstraint: 
    case TKind: 
    case TSort: 
        *out = sizeof(PiType*);
        return Ok;
    case TUVar:
        return Err;
    }
    panic(mv_string("pi_maye_align_of received invalid type."));
}


uint64_t total_arr_len(DimPiList dim) {
    uint64_t total = 1;
    for (size_t i = 0; i < dim.len; i++) {
        if (dim.data[i].is_uvar) {
            panic(mv_string("pi_maye_align_of received invalid type."));
        } else {
            total *= dim.data[i].val;
        }
    }
    return total;
}

// TODO (UB): make this thread safe
// Note: this counter starts at 1 as 0 is a reserved value,
// which means 'not unique/no ID'
static uint64_t id_counter = 1;
uint64_t distinct_id() { return id_counter++; }

bool is_wider(PiType *narrow, PiType *wide) {
    // is_wider only works for primitives, return false otherwise
    if (narrow->sort != TPrim || wide->sort != TPrim)
        return false;
    PrimType n = narrow->prim;
    PrimType w = wide->prim;

    // Float hierarchy is simple
    if (n == Float_32 && w == Float_32) return true;
    if (n == Float_32 && w == Float_64) return true;
    if (n == Float_64 && w == Float_64) return true;

    // A bool can widen to any int.
    if (n == Bool && w <= UInt_64) return true;

    // If n and w are either both signed, or both unsigned, 
    // then widening is a matter of if n <= w
    if (Int_8 <= n && n <= Int_64 && Int_8 <= w && w <= Int_64)
        return n <= w;
    if (UInt_8 <= n && n <= UInt_64 && UInt_8 <= w && w <= UInt_64)
        return n <= w;

    // if n is unsigned and w is signed, then we need the bottom two 
    // bits of w to be strictly greater than the bottom bits of n
    if (UInt_8 <= n && n <= UInt_64 && Int_8 <= w && w <= Int_64)
        return (n & 0b11) < (w & 0b11);

    // Default to false
    return false;
}

bool is_narrower(PiType *wide, PiType *narrow) {
    // is_narrower only works for primitives, return false otherwise
    if (narrow->sort != TPrim || wide->sort != TPrim)
        return false;
    PrimType n = narrow->prim;
    PrimType w = wide->prim;

    // Float hierarchy is simple - 
    if (n == Float_32 && w == Float_64) return true;

    // Any int can narrow to a bool
    if (n == Bool && w <= UInt_64) return true;

    // Any int can narrow to a float
    if ((n == Float_32 || n == Float_64) && w <= UInt_64) return true;

    // If n and w are either both signed, or both unsigned, 
    // then narrowing is a matter of if n <= w
    if (Int_8 <= n && n <= Int_64 && Int_8 <= w && w <= Int_64)
        return n < w;
    if (UInt_8 <= n && n <= UInt_64 && UInt_8 <= w && w <= UInt_64)
        return n < w;

    // If n is unsigned and w is signed, then any cast is a narrow,
    // as we always loose sign information
    if (UInt_8 <= n && n <= UInt_64 && Int_8 <= w && w <= Int_64)
        return true;

    // If n is signed and w is unsigned, then a cast is a narrow
    // if size(n) <= size(w)
    if (Int_8 <= n && n <= Int_64 && UInt_8 <= w && w <= UInt_64)
        return (n & 0b11) <= (w & 0b11);


    // Default to false
    return false;
}

PiType* unname_type(PiType *ty, void* curr_module, PiAllocator* pia, Allocator* a) {
    bool unwrapping = true;
    while (unwrapping) {
        if (ty->sort == TNamed) {
            SymPtrAssoc binds = mk_sym_ptr_assoc(1, a);
            sym_ptr_bind(ty->named.name, ty, &binds);
            ty = pi_type_subst(ty->named.type, binds, NULL, pia, a);
        } else if (ty->sort == TUVar) {
            PiType* maybe_ty = try_get_uvar(ty->uvar);
            unwrapping = maybe_ty ? true : false;
            if (unwrapping) ty = maybe_ty;
        } else {
            unwrapping = false;
        }
    }
    return ty;
}

PiType* unwrap_type(PiType *ty, void* curr_module, PiAllocator* pia, Allocator* a) {
    bool unwrapping = true;
    while (unwrapping) {
        if (ty->sort == TDistinct &&
            (ty->distinct.source_module == NULL || ty->distinct.source_module == curr_module)) {
            ty = ty->distinct.type;
        } else if (ty->sort == TNamed) {
            SymPtrAssoc binds = mk_sym_ptr_assoc(1, a);
            sym_ptr_bind(ty->named.name, ty, &binds);
            ty = pi_type_subst(ty->named.type, binds, NULL, pia, a);
        } else if (ty->sort == TUVar) {
            PiType* maybe_ty = try_get_uvar(ty->uvar);
            unwrapping = maybe_ty ? true : false;
            if (unwrapping) ty = maybe_ty;
        } else {
            unwrapping = false;
        }
    }
    return ty;
}

PiType* strip_type(PiType *ty) {
    bool unwrapping = true;
    while (unwrapping) {
        if (ty->sort == TDistinct) {
            ty = ty->distinct.type;
        } else if (ty->sort == TNamed) {
            ty = ty->named.type;
        } else if (ty->sort == TUVar) {
            PiType* maybe_ty = try_get_uvar(ty->uvar);
            unwrapping = maybe_ty ? true : false;
            if (unwrapping) ty = maybe_ty;
        } else {
            unwrapping = false;
        }
    }
    return ty;
}

void type_app_subst(PiType* body, SymPtrAssoc* subst, SymbolArray* shadowed, PiAllocator* pia, Logger* logger, Allocator* a) {
    switch (body->sort) {
    case TPrim: break;
    case TProc: 
        for (size_t i = 0; i < body->proc.implicits.len; i++) {
            type_app_subst(body->proc.implicits.data[i], subst, shadowed, pia, logger, a);
        }
        for (size_t i = 0; i < body->proc.args.len; i++) {
            type_app_subst(body->proc.args.data[i], subst, shadowed, pia, logger, a);
        }
        type_app_subst(body->proc.ret, subst, shadowed, pia, logger, a);
        break;
    case TTile: 
        type_app_subst(body->tile.element, subst, shadowed, pia, logger, a);
        break;
    case TStruct:
        for (size_t i = 0; i < body->structure.fields.len; i++) {
            type_app_subst(body->structure.fields.data[i].val, subst, shadowed, pia, logger, a);
        }
        break;
    case TEnum:
        for (size_t i = 0; i < body->enumeration.variants.len; i++) {
            AddrPiList* variant = body->enumeration.variants.data[i].val;
            for (size_t j = 0; j < variant->len; j++) {
                type_app_subst(variant->data[j], subst, shadowed, pia, logger, a);
            }
        }
        break;
    case TFlags:
        break;
    case TReset:
        type_app_subst(body->reset.in, subst, shadowed, pia, logger, a);
        type_app_subst(body->reset.out, subst, shadowed, pia, logger, a);
        break;
    case TResumeMark:
        panic(mv_string("not implemetned type-app for ResumeMark"));
        break;
    case TDynamic:
        type_app_subst(body->dynamic, subst, shadowed, pia, logger, a);
        break;
    case TNamed:
        push_symbol(body->named.name, shadowed);
        type_app_subst(body->named.type, subst, shadowed, pia, logger, a);
        shadowed->len--;
        if (body->named.args) {
            for (size_t i = 0; i < body->named.args->len; i++) {
                type_app_subst(body->named.args->data[i], subst, shadowed, pia, logger, a);
            }
        }
        break;
    case TDistinct:
        type_app_subst(body->distinct.type, subst, shadowed, pia, logger, a);
        if (body->distinct.args) {
            for (size_t i = 0; i < body->distinct.args->len; i++) {
                type_app_subst(body->distinct.args->data[i], subst, shadowed, pia, logger, a);
            }
        }
        break;
    case TTrait:
        // TODO (BUG): ensure to shadow trait variables here.
        for (size_t i = 0; i < body->trait.implicit_fields.len; i++) {
            type_app_subst(body->trait.implicit_fields.data[i].val, subst, shadowed, pia, logger, a);
        }
        for (size_t i = 0; i < body->trait.fields.len; i++) {
            type_app_subst(body->trait.fields.data[i].val, subst, shadowed, pia, logger, a);
        }
        break;
    case TTraitInstance: // note: not a "real" type in the theory
        for (size_t i = 0; i < body->instance.over.len; i++) {
            push_symbol(body->instance.over.data[i], shadowed);
        }
        for (size_t i = 0; i < body->instance.args.len; i++) {
            type_app_subst(body->instance.args.data[i], subst, shadowed, pia, logger, a);
        }
        for (size_t i = 0; i < body->instance.implicits.len; i++) {
            type_app_subst(body->instance.implicits.data[i], subst, shadowed, pia, logger, a);
        }
        for (size_t i = 0; i < body->instance.implicit_fields.len; i++) {
            type_app_subst(body->instance.implicit_fields.data[i].val, subst, shadowed, pia, logger, a);
        }
        for (size_t i = 0; i < body->instance.fields.len; i++) {
            type_app_subst(body->instance.fields.data[i].val, subst, shadowed, pia, logger, a);
        }
        shadowed->len -= body->instance.over.len;
        break;

    // Quantified Types
    case TVar: {
        // TODO (BUG): In situations where the type is to be deleted later, we will
        //             need to copy here to ensure that all types are unique!
        if (find_symbol(body->var, *shadowed) == shadowed->len) {
            PiType** val = (PiType**)sym_ptr_alookup(body->var, *subst);
            if (val) {*body = **val;}
        }
        break;
    }
    case TAll:
        for (size_t i = 0; i < body->binder.vars.len; i++) {
            push_symbol(body->binder.vars.data[i].key, shadowed);
        }
        type_app_subst(body->binder.body, subst, shadowed, pia, logger, a);

        shadowed->len -= body->binder.vars.len;
        break;
    case TSealed: {
        for (size_t i = 0; i < body->sealed.vars.len; i++) {
            push_symbol(body->sealed.vars.data[i], shadowed);
        }
        for (size_t i = 0; i < body->sealed.implicits.len; i++) {
            PiType* implicit = body->sealed.implicits.data[i];
            type_app_subst(implicit, subst, shadowed, pia, logger, a);
        }
        type_app_subst(body->sealed.body, subst, shadowed, pia, logger, a);

        shadowed->len -= body->sealed.vars.len;
        break;
    }

    // Used by Sytem-Fω (type constructors)
    case TCApp:
        type_app_subst(body->app.fam, subst, shadowed, pia, logger, a);
        PtrArray args = mk_ptr_array(body->app.args.len, a);
        for (size_t i = 0; i < body->app.args.len; i++) {
            type_app_subst(body->app.args.data[i], subst, shadowed, pia, logger, a);
            push_ptr(body->app.args.data[i], &args);
        }
        *body = *type_app_internal(*body->app.fam, args, subst, shadowed, pia, a);
        break;
    case TFam:
        for (size_t i = 0; i < body->binder.vars.len; i++) {
            SymAddrPiCell cell = body->binder.vars.data[i];
            push_symbol(cell.key, shadowed);
        }
        type_app_subst(body->binder.body, subst, shadowed, pia, logger, a);
        shadowed->len -= body->binder.vars.len;
        break;

    case TUVar:
        // TODO: should determine what needs to be done here as part of unify.c refactor.
        //       if unify.c no longer has a comment at the top detailing a
        //       refactor plan, this comment can safely be deleted.
        break;

    case TType:
    case TConstraint:
    case TKind:
    case TSort:
        break;
    default: {
        Allocator a = convert_to_callocator(pia);
        PtrArray nodes = mk_ptr_array(4, &a);
        push_ptr(mv_str_doc(mv_string("Unrecognized type to type-app:"), &a), &nodes);
        push_ptr(pretty_type(body, default_ptp,&a), &nodes);
        Document* message = mk_sep_doc(nodes, &a);
        panic(doc_to_str(message, 120, &a));
        break;
    }
    }
}

static PiType* type_app_internal(PiType family, PtrArray args, SymPtrAssoc* subst, SymbolArray* shadowed, PiAllocator* pia, Allocator* a) {
    if (family.sort == TTrait) {
        if (family.trait.vars.len != args.len) {
            panic(mv_string("Invalid type_app!"));
        }
        
        for (size_t i = 0; i < args.len; i++) {
            Symbol var = family.trait.vars.data[i];
            PiType* tipe = args.data[i];
            sym_ptr_bind(var, tipe, subst);
        }

        SymAddrPiAMap new_implicit_fields = mk_sym_addr_piamap(family.trait.fields.len, pia);
        for (size_t i = 0; i < family.trait.implicit_fields.len; i++) {
            SymAddrPiCell cell = family.trait.implicit_fields.data[i];
            PiType* new_type = copy_pi_type_p(cell.val, pia);
            type_app_subst (new_type, subst, shadowed, pia, NULL, a);
            sym_addr_insert(cell.key, new_type, &new_implicit_fields);
        }
        SymAddrPiAMap new_fields = mk_sym_addr_piamap(family.trait.fields.len, pia);
        for (size_t i = 0; i < family.trait.fields.len; i++) {
            SymAddrPiCell cell = family.trait.fields.data[i];
            PiType* new_type = copy_pi_type_p(cell.val, pia);
            type_app_subst (new_type, subst, shadowed, pia, NULL, a);
            sym_addr_insert(cell.key, new_type, &new_fields);
        }

        AddrPiList saved_args = mk_addr_list(args.len, pia);
        saved_args.len = args.len;
        for (size_t i = 0; i < args.len; i++) {
            saved_args.data[i] = copy_pi_type_p(args.data[i], pia);
        }

        PiType* out_ty = call_alloc(sizeof(PiType), pia);
        *out_ty = (PiType) {
          .sort = TTraitInstance, .instance.instance_of = family.trait.id,
          .instance.name = family.trait.name,
          // Note: over and implicits are left null, as that type of instance
          //     can only be produced by an (instance ...) form, so regluar
          //     type apps will always produce an instance with empty
          //     over/implicits
          .instance.over = {
            .len = 0,
            .data = call_alloc(0, pia),
            .gpa = *pia
          },
          .instance.implicits = {
            .len = 0,
            .data = call_alloc(0, pia),
            .gpa = *pia
          },
          .instance.args = saved_args,
          .instance.implicit_fields = new_implicit_fields,
          .instance.fields = new_fields,
        };
        return out_ty;
    } else if (family.sort == TNamed) {
        // TODO (BUG LOGIC): if this type names a family, do we need to check
        //   the kind check kind of said family? (to ensure correct number of args)
        PiType* new_type = call_alloc(sizeof(PiType), pia);
        *new_type = family;
        new_type->named.type = type_app(*family.named.type, args, pia, a);

        new_type->named.args = call_alloc(sizeof(AddrPiList), pia);
        AddrPiList* arr = new_type->named.args;
        *arr = mk_addr_list(args.len, pia);
        arr->len = args.len;
        for (size_t i = 0; i < args.len; i++) {
            arr->data[i] = copy_pi_type_p(args.data[i], pia);
        }
        return new_type;
    } else if (family.sort == TDistinct) {
        // TODO (BUG LOGIC): check kind of family?
        PiType* new_type = call_alloc(sizeof(PiType), pia);
        *new_type = family;
        new_type->distinct.type = type_app(*family.distinct.type, args, pia, a);
        new_type->distinct.id = family.distinct.id;
        new_type->distinct.source_module = family.distinct.source_module;
        new_type->distinct.args = call_alloc(sizeof(AddrPiList), pia);

        *new_type->distinct.args = mk_addr_list(args.len, pia);
        new_type->distinct.args->len = args.len;
        for (size_t i = 0; i < args.len; i++) {
            new_type->distinct.args->data[i] = copy_pi_type_p(args.data[i], pia);
        };
        return new_type;
    } else if (family.sort == TVar) {
        PiType* new_type = call_alloc(sizeof(PiType), pia);
        PiType* new_fam = call_alloc(sizeof(PiType), pia);
        *new_fam = copy_pi_type(family, pia);
        *new_type = (PiType) {
            .sort = TCApp,
            .app.fam = new_fam,
        };
        new_type->app.args = mk_addr_list(args.len, pia);
        new_type->app.args.len = args.len;
        for (size_t i = 0; i < args.len; i++) {
            new_type->app.args.data[i] = copy_pi_type_p(args.data[i], pia);
        };
        return new_type;
    } else if (family.sort == TUVar) {
        PiType* new_type = call_alloc(sizeof(PiType), pia);
        PiType* new_fam = call_alloc(sizeof(PiType), pia);
        *new_fam = family;
        *new_type = (PiType) {
            .sort = TCApp,
            .app.fam = new_fam,
        };
        new_type->app.args = mk_addr_list(args.len, pia);
        new_type->app.args.len = args.len;
        for (size_t i = 0; i < args.len; i++) {
            new_type->app.args.data[i] = copy_pi_type_p(args.data[i], pia);
        };
        return new_type;
    } else {
        if (family.sort != TFam || family.binder.vars.len != args.len) {
            panic(mv_string("Invalid type_app!"));
        }

        for (size_t i = 0; i < args.len; i++) {
            Symbol var = family.binder.vars.data[i].key;
            PiType* tipe = args.data[i];
            sym_ptr_bind(var, tipe, subst);
        }

        PiType* new_type = copy_pi_type_p(family.binder.body, pia);
        type_app_subst (new_type, subst, shadowed, pia, NULL, a);
        return new_type;
    }
}

PiType* type_app(PiType family, PtrArray args, PiAllocator* pia, Allocator* a) {
    SymbolArray shadowed = mk_symbol_array(8, a);
    SymPtrAssoc subst = mk_sym_ptr_assoc(8, a);
    PiType* out = type_app_internal(family, args, &subst, &shadowed, pia, a);
    sdelete_sym_ptr_assoc(subst);
    sdelete_symbol_array(shadowed);
    return out;
}

PiType* pi_type_subst(PiType* type, SymPtrAssoc binds, Logger* logger, PiAllocator* pia, Allocator* a) {
    PiType* new_type = copy_pi_type_p(type, pia);
    SymbolArray shadowed = mk_symbol_array(8, a);
    SymPtrAssoc subst = scopy_sym_ptr_assoc(binds, a);
    type_app_subst(new_type, &subst, &shadowed, pia, logger, a);
    sdelete_sym_ptr_assoc(subst);
    sdelete_symbol_array(shadowed);
    return new_type;
}

bool pi_type_eql_i(PiType* lhs, PiType* rhs, RenameArray* array) {
    if (lhs->sort != rhs->sort) return false;

    switch (lhs->sort) {
    case TPrim:
        return lhs->prim == rhs->prim;
        break;
    case TProc:
        if (lhs->proc.implicits.len != rhs->proc.implicits.len) return false;
        for (size_t i = 0; i < lhs->proc.implicits.len; i++) {
            if (!pi_type_eql_i(lhs->proc.implicits.data[i], rhs->proc.implicits.data[i], array)) return false;
        }

        if (lhs->proc.args.len != rhs->proc.args.len) return false;
        for (size_t i = 0; i < lhs->proc.args.len; i++) {
            if (!pi_type_eql_i(lhs->proc.args.data[i], rhs->proc.args.data[i], array)) return false;
        }
        return pi_type_eql_i(lhs->proc.ret, rhs->proc.ret, array);
        break;
    case TTile:
        if (lhs->tile.dimensions.len != rhs->tile.dimensions.len) return false;
        for (size_t i = 0; i < lhs->tile.dimensions.len; i++) {
            Dimension lhd = lhs->tile.dimensions.data[i];
            Dimension rhd = rhs->tile.dimensions.data[i];
            if (lhd.is_uvar != rhd.is_uvar) return false;
            if (lhd.is_uvar) {
                // TODO (BUG): do proper structural equality here
                return lhd.uvar.target == rhd.uvar.target;
            } else {
                return lhd.val == rhd.val;
            }
        }

        return pi_type_eql_i(lhs->tile.element, rhs->tile.element, array);
        break;
    case TStruct:
        if (lhs->structure.fields.len != rhs->structure.fields.len) return false;
        if (lhs->structure.packed != rhs->structure.packed) return false;

        for (size_t i = 0; i < lhs->structure.fields.len; i++) {
            SymAddrPiCell lhcell = lhs->structure.fields.data[i];
            SymAddrPiCell rhcell = lhs->structure.fields.data[i];
            if (!symbol_eq(lhcell.key, rhcell.key) ||
                !pi_type_eql_i(lhcell.val, rhcell.val, array)) 
                return false;
        }
        return true;
        break;
    case TEnum:
        if (lhs->enumeration.variants.len != rhs->enumeration.variants.len) return false;
        if (lhs->enumeration.tag_size != rhs->enumeration.tag_size) return false;

        for (size_t i = 0; i < lhs->enumeration.variants.len; i++) {
            SymAddrPiCell lhcell = lhs->enumeration.variants.data[i];
            SymAddrPiCell rhcell = lhs->enumeration.variants.data[i];
            if (!symbol_eq(lhcell.key, rhcell.key)) 
                return false;
            PtrArray* lhvars = lhcell.val;
            PtrArray* rhvars = rhcell.val;
            if (lhvars->len != rhvars->len) return false;
            for (size_t j = 0; j < lhvars->len; j++) {
                if (!pi_type_eql_i(lhvars->data[j], rhvars->data[j], array)) return false;
            }
        }
        return true;
        break;
    case TFlags:
        if (lhs->flags.flag_values.len != rhs->flags.flag_values.len) return false;
        if (lhs->flags.flag_size != rhs->flags.flag_size) return false;
        for (size_t i = 0; i < lhs->flags.flag_values.len; i++) {
            Symbol lhsym = lhs->flags.flag_values.data[i];
            Symbol rhsym = lhs->flags.flag_values.data[i];
            if (!symbol_eq(lhsym, rhsym)) 
                return false;
        }
        return true;
        break;
    case TReset:
        panic(mv_string("pi_type_eql_i not implemented for resets"));
    case TResumeMark:
        panic(mv_string("pi_type_eql_i not implemented for resume marks"));
    case TDynamic:
        panic(mv_string("pi_type_eql_i not implemented for dynamics"));

    case TNamed: {
        Rename rn = (Rename) {
            .l_name = lhs->named.name,
            .r_name = rhs->named.name,
        };
        push_rename(rn, array);
        bool out = pi_type_eql_i(lhs->named.type, rhs->named.type, array);
        array->len--;
        return out;
        break;
    }
        // 'Special'
    case TDistinct:
        if (lhs->distinct.source_module != rhs->distinct.source_module)
            return false;
        if (lhs->distinct.id != rhs->distinct.id)
            return false;
        if (!pi_type_eql_i(lhs->distinct.type, rhs->distinct.type, array))
            return false;
        if (!lhs->distinct.args != !rhs->distinct.args)
            return false;
        if (lhs->distinct.args) {
            if (lhs->distinct.args->len != rhs->distinct.args->len)
                return false;
            for (size_t i = 0; i < lhs->distinct.args->len; i++) {
                if (!pi_type_eql_i(lhs->distinct.args->data[i], rhs->distinct.args->data[i], array))
                    return false;
            }
        }
        return true;
    case TTrait:
        return lhs->trait.id == rhs->trait.id;

    // note: not a "real" type in the theory
    case TTraitInstance: {
        if (lhs->instance.instance_of != rhs->instance.instance_of) return false;

        if (lhs->instance.over.len != rhs->instance.over.len)
            return false;

        for (size_t i = 0; i < lhs->instance.over.len; i++) {
            // TODO (BUG): Compare the kinds of the binder vars! 
            Rename rn = (Rename) {
                .l_name = lhs->binder.vars.data[i].key,
                .r_name = rhs->binder.vars.data[i].key,
            };
            push_rename(rn, array);
        }
        if (lhs->instance.implicits.len != rhs->instance.implicits.len) return false;
        for (size_t i = 0; i < lhs->instance.implicits.len; i++) {
            if (!pi_type_eql_i(lhs->instance.implicits.data[i], rhs->instance.implicits.data[i], array))
                return false;
        }

        if (lhs->instance.args.len != rhs->instance.args.len) return false;
        for (size_t i = 0; i < lhs->instance.args.len; i++) {
            if (!pi_type_eql_i(lhs->instance.args.data[i], rhs->instance.args.data[i], array))
                return false;
        }
        array->len -= lhs->instance.over.len;
        return true;
    }

        // Quantified Types
    case TVar: // note: not a "real" type in the theory
        for (size_t i = 0; i < array->len; i++) {
            if (symbol_eq(array->data[i].l_name, lhs->var)
                && symbol_eq(array->data[i].r_name, rhs->var))
                return true;
            if (symbol_eq(array->data[i].l_name, lhs->var))
                return false;
            if (symbol_eq(array->data[i].r_name, rhs->var))
                return false;
        }
        // Neither are renamed, so we can just compare directly 
        if (symbol_eq(lhs->var, rhs->var)) return true;
        return false;
    case TAll:
        if (lhs->binder.vars.len != rhs->binder.vars.len)
            return false;

        for (size_t i = 0; i < lhs->binder.vars.len; i++) {
            Rename rn = (Rename) {
                // TODO (BUG): Compare the kinds of the binder vars?
                .l_name = lhs->binder.vars.data[i].key,
                .r_name = rhs->binder.vars.data[i].key,
            };
            push_rename(rn, array);
        }
        bool out = pi_type_eql_i(lhs->binder.body, rhs->binder.body, array);
        array->len -= lhs->sealed.vars.len;
        return out;
        break;
    case TSealed: {
        if (lhs->sealed.vars.len != rhs->sealed.vars.len)
            return false;

        for (size_t i = 0; i < lhs->sealed.vars.len; i++) {
            Rename rn = (Rename) {
                .l_name = lhs->sealed.vars.data[i],
                .r_name = rhs->sealed.vars.data[i],
            };
            push_rename(rn, array);
        }

        if (lhs->sealed.implicits.len != rhs->sealed.implicits.len) {
            array->len -= lhs->sealed.vars.len;
            return false;
        }

        for (size_t i = 0; i < lhs->sealed.implicits.len; i++) {
            if (!pi_type_eql_i(lhs->sealed.implicits.data[i], rhs->sealed.implicits.data[i], array)) {
                array->len -= lhs->sealed.vars.len;
                return false;
            }
        }

        bool out = pi_type_eql_i(lhs->sealed.body, rhs->sealed.body, array);
        array->len -= lhs->sealed.vars.len;
        return out;
        break;
    }

        // Used by Sytem-Fω (type constructors)
    case TCApp:
        panic(mv_string("pi_type_eql_i not implemented for type applications"));
    case TFam: {
        if (lhs->binder.vars.len != rhs->binder.vars.len)
            return false;

        for (size_t i = 0; i < lhs->binder.vars.len; i++) {
            Rename rn = (Rename) {
                // TODO (BUG): Compare the kinds of the binder vars?
                .l_name = lhs->binder.vars.data[i].key,
                .r_name = rhs->binder.vars.data[i].key,
            };
            push_rename(rn, array);
        }
        bool out = pi_type_eql_i(lhs->binder.body, rhs->binder.body, array);
        array->len -= lhs->sealed.vars.len;
        return out;
        break;
    }

        // Kinds (higher kinds not supported)
    case TType:
        return true;
    case TConstraint:
        return true;
    case TKind:
        if (lhs->kind.params.len != rhs->kind.params.len) 
            return false;
         
        for (size_t i = 0; i < lhs->kind.params.len; i++) {
            if (!pi_type_eql_i(lhs->kind.params.data[i], rhs->kind.params.data[i], array))
                return false;
        }
        return true;
    default:
        panic(mv_string("pi_type_eql_i provided invalid sort!"));
    }
}

bool pi_type_eql(PiType* lhs, PiType* rhs, Allocator* a) {
    RenameArray array = mk_rename_array(2, a);
    bool out = pi_type_eql_i(lhs, rhs, &array);
    sdelete_rename_array(array);
    return out;
}

bool pi_value_eql(PiType *type, void *lhs, void *rhs, Allocator* a) {
    switch (type->sort) {
    case TPrim:
        switch (type->prim) {
        case Unit:
            return true;
        case Bool:  {
            uint8_t* uilhs = (uint8_t*) lhs;
            uint8_t* uirhs = (uint8_t*) rhs;
            return *uilhs == *uirhs;
        }
        case Address: {
            void** addrlhs = (void**) lhs;
            void** addrrhs = (void**) rhs;
            return *addrlhs == *addrrhs;
        }
        case Int_64: {
            int64_t* intlhs = (int64_t*) lhs;
            int64_t* intrhs = (int64_t*) rhs;
            return *intlhs == *intrhs;
        }
        case Int_32: {
            int32_t* intlhs = (int32_t*) lhs;
            int32_t* intrhs = (int32_t*) rhs;
            return *intlhs == *intrhs;
        }
        case Int_16: {
            int16_t* intlhs = (int16_t*) lhs;
            int16_t* intrhs = (int16_t*) rhs;
            return *intlhs == *intrhs;
        }
        case Int_8: {
            int8_t* intlhs = (int8_t*) lhs;
            int8_t* intrhs = (int8_t*) rhs;
            return *intlhs == *intrhs;
        }
        case UInt_64: {
            uint64_t* intlhs = (uint64_t*) lhs;
            uint64_t* intrhs = (uint64_t*) rhs;
            return *intlhs == *intrhs;
        }
        case UInt_32: {
            uint32_t* intlhs = (uint32_t*) lhs;
            uint32_t* intrhs = (uint32_t*) rhs;
            return *intlhs == *intrhs;
        }
        case UInt_16: {
            uint16_t* intlhs = (uint16_t*) lhs;
            uint16_t* intrhs = (uint16_t*) rhs;
            return *intlhs == *intrhs;
        }
        case UInt_8: {
            uint8_t* intlhs = (uint8_t*) lhs;
            uint8_t* intrhs = (uint8_t*) rhs;
            return *intlhs == *intrhs;
        }
        case Float_32: {
            float32_t* flhs = (float32_t*) lhs;
            float32_t* frhs = (float32_t*) rhs;
            return *flhs == *frhs;
        }
        case Float_64: {
            float64_t* flhs = (float64_t*) lhs;
            float64_t* frhs = (float64_t*) rhs;
            return *flhs == *frhs;
        }
        case TFormer:  {
            TermFormer* lformer = (TermFormer*) lhs;
            TermFormer* rformer = (TermFormer*) rhs;
            return *lformer == *rformer;
        }
        case TMacro:  {
            void** addrlhs = (void**) lhs;
            void** addrrhs = (void**) rhs;
            return *addrlhs == *addrrhs;
        }
        }
        break;
    case TTile: {
        size_t len = 1; 
        for (size_t i = 0; i < type->tile.dimensions.len; i++) {
            if (type->tile.dimensions.data[i].is_uvar) {
                panic(mv_string("Cannot compare values of Array type with undecided dimension."));
            }
            len *= type->tile.dimensions.data[i].val;
        }
        PiType* elt_ty = type->tile.element;
        size_t elt_offset = pi_size_align(pi_size_of(*elt_ty), pi_align_of(*elt_ty));
        for (size_t i = 0; i < len; i++) {
            size_t offset = elt_offset * i;
            if (!pi_value_eql(elt_ty, lhs + offset, rhs + offset, a)) {
                return false;
            }
        }
        return true;
    } 
    case TProc: {
        void** addrlhs = (void**) lhs;
        void** addrrhs = (void**) rhs;
        return *addrlhs == *addrrhs;
    }
    case TUVar:
        panic(mv_string("Can't compare values of type UVar!"));
    case TStruct: {
        size_t offset = 0;
        for (size_t i = 0; i < type->structure.fields.len; i++) {
            PiType* ty = type->structure.fields.data[i].val;
            if (!type->structure.packed) {
                offset = pi_size_align(offset, pi_align_of(*ty));
            }
            if (!pi_value_eql(ty, lhs + offset, rhs + offset, a)) {
                return false;
            }
            offset += pi_size_of(*ty);
        }
        return true;
    }
    case TEnum: {
        size_t offset = type->enumeration.tag_size / 8;
        uint64_t tag = 0;
        switch (type->enumeration.tag_size) {
        case 8: {
            uint8_t lhs_tag = *(uint8_t*)lhs;
            uint8_t rhs_tag = *(uint8_t*)rhs;
            if (lhs_tag != rhs_tag) return false;
            tag = lhs_tag;
            break;
        }
        case 16:{
            uint16_t lhs_tag = *(uint16_t*)lhs;
            uint16_t rhs_tag = *(uint16_t*)rhs;
            if (lhs_tag != rhs_tag) return false;
            tag = lhs_tag;
            break;
        }
        case 32: {
            uint32_t lhs_tag = *(uint32_t*)lhs;
            uint32_t rhs_tag = *(uint32_t*)rhs;
            if (lhs_tag != rhs_tag) return false;
            tag = lhs_tag;
            break;
        }
        case 64: {
            uint64_t lhs_tag = *(uint64_t*)lhs;
            uint64_t rhs_tag = *(uint64_t*)rhs;
            if (lhs_tag != rhs_tag) return false;
            tag = lhs_tag;
            break;
        }
        default:
            panic(mv_string("Invalid enum tag-size"));
        }

        PtrArray* types = type->enumeration.variants.data[tag].val;
        for (size_t i = 0; i < types->len; i++) {
            PiType* ty = types->data[i];
            offset = pi_size_align(offset, pi_align_of(*ty));
            if (!pi_value_eql(ty, lhs + offset, rhs + offset, a)) {
                return false;
            }
            offset += pi_size_of(*ty);
        }
        return true;
    }
    case TFlags: {
        switch (type->flags.flag_size) {
        case 8: {
            uint8_t lhs_tag = *(uint8_t*)lhs;
            uint8_t rhs_tag = *(uint8_t*)rhs;
            return lhs_tag == rhs_tag;
        }
        case 16:{
            uint16_t lhs_tag = *(uint16_t*)lhs;
            uint16_t rhs_tag = *(uint16_t*)rhs;
            return lhs_tag == rhs_tag;
        }
        case 32: {
            uint32_t lhs_tag = *(uint32_t*)lhs;
            uint32_t rhs_tag = *(uint32_t*)rhs;
            return lhs_tag == rhs_tag;
        }
        case 64: {
            uint64_t lhs_tag = *(uint64_t*)lhs;
            uint64_t rhs_tag = *(uint64_t*)rhs;
            return lhs_tag == rhs_tag;
        }
        default:
            panic(mv_string("Invalid enum tag-size"));
        }
    }
    case TReset: {
        panic(mv_string("Not implemented: comparing values of type reset"));
    }
    case TResumeMark: {
        panic(mv_string("Not implemented: comparing values of type resume-mark"));
    }
    case TDynamic: {
        panic(mv_string("Not implemented: comparing values of type dynamic"));
    }
    case TTraitInstance: {
        panic(mv_string("Not implemented: comparing values of type trait-instance"));
    }
    case TCType: {
        panic(mv_string("Not implemented: comparing values of type c-type"));
    }
    case TVar: {
        panic(mv_string("Not implemented: comparing values of type t-var"));
    }
    case TAll:
        panic(mv_string("Not implemented: comparing values of type All"));
    case TSealed: {
        size_t offset = 0;
        for (size_t i = 0; i < type->sealed.vars.len; i++) {
            uint64_t lhs_tinfo = *(uint64_t*)(lhs + offset);
            uint64_t rhs_tinfo = *(uint64_t*)(rhs + offset);
            if (lhs_tinfo != rhs_tinfo) return false;
            offset += REGISTER_SIZE;
        }

        return pi_value_eql(type->sealed.body, lhs + offset, rhs + offset, a);
    }
    case TFam: {
        panic(mv_string("Not implemented: comparing values of type Family"));
    }
    case TCApp: {
        panic(mv_string("Not implemented: comparing values of type app"));
    }
    case TNamed: {
        return pi_value_eql(type->named.type, lhs, rhs, a);
    }
    case TDistinct:  {
        return pi_value_eql(type->distinct.type, lhs, rhs, a);
    }
    case TTrait:  {
        panic(mv_string("Not implemented: comparing values of type trait"));
    }
    case TType:
    case TConstraint:
    case TKind: 
    case TSort: {
        return pi_type_eql(*(PiType**)lhs, *(PiType**)rhs, a);
    }

    }
    panic(mv_string("Invalid type provided to pi_value_eql"));
}

bool is_variable_for_recur(PiType *ty, SymbolArray vars, SymbolArray shadowed) {
    switch (ty->sort) {
    case TPrim: return false;
    case TVar: {
        for (size_t i = 0; i < vars.len; i++) {
            if (symbol_cmp(ty->var, vars.data[i]) == 0) return true;
        }
        return false;
    }
    case TProc:
        return false;
    case TTile:
        // TODO: update me when dimension can vary 
        return is_variable_for_recur(ty->tile.element, vars, shadowed);
    case TStruct:
        for (size_t i = 0; i < ty->structure.fields.len; i++) {
            if (is_variable_for_recur(ty->structure.fields.data[i].val, vars, shadowed))
                return true;
        }
        return false;
    case TEnum:
        for (size_t i = 0; i < ty->enumeration.variants.len; i++) {
            PtrArray arr = *(PtrArray*)ty->enumeration.variants.data[i].val;
            for (size_t j = 0; j < arr.len; j++) {
                if (is_variable_for_recur(arr.data[j], vars, shadowed))
                    return true;
            }
        }
        return false;
    case TFlags:
    case TReset:
    case TResumeMark:
    case TDynamic:
        return false;
    case TNamed:
        push_symbol(ty->named.name, &shadowed);
        return is_variable_for_recur(ty->named.type, vars, shadowed);
    case TDistinct:
        return is_variable_for_recur(ty->distinct.type, vars, shadowed);
    case TTrait:
        panic(mv_string("not implemented is_variable_for for trait"));
    case TTraitInstance:
        // Traits are passed around by reference, therefore have constant size.
        return false;
    case TCType:
        return false;
    case TAll:
        // 'All' (big lambdas) are just functions, and therefore have constant size.
        return false;
    case TSealed:
        for (size_t i = 0; i < ty->sealed.vars.len; i++) {
            push_symbol(ty->sealed.vars.data[i], &shadowed);
        }
        for (size_t i = 0; i < ty->sealed.implicits.len; i++) {
            if (is_variable_for_recur(ty->sealed.implicits.data[i], vars, shadowed)) return true;
        }
        return is_variable_for_recur(ty->sealed.body, vars, shadowed);
    case TCApp:
        /* TODO: re-add this when supporting generalized higher kinds
        for (size_t i = 0; i < ty->app.args.len; i++) {
            if (is_variable_for_recur(ty->app.args.data[i], vars, shadowed)) return true;
        }
        */
        return is_variable_for_recur(ty->app.fam, vars, shadowed);
    case TFam:
        // TODO: shadow
        panic(mv_string("not implemented is_variable_for for family"));
    case TSort:
    case TType:
    case TKind:
    case TConstraint:
        return false;
    case TUVar:
        // We expect this to be called in only one circumstance: when squashing
        // types is determining whether to substitute. 
        // TODO: when the uvars no longer have substitutions, make this panic!
        return false;

    }
    panic(mv_string("not implemented is_variable_for for this sort"));
}

bool is_variable_for(PiType *ty, SymbolArray vars) {
    Symbol static_mem[20];
    Allocator sta = mk_static_allocator(static_mem, sizeof(static_mem));
    SymbolArray shadowed = mk_symbol_array(16, &sta);
    return is_variable_for_recur(ty, vars, shadowed);
}

PiType* mk_prim_type(PiAllocator* pia, PrimType t) {
    PiType* prim = call_alloc(sizeof(PiType), pia);
    *prim = (PiType) {
      .sort = TPrim,
      .prim = t,
    };
    return prim;
}

PiType* mk_dynamic_type(PiAllocator* a, PiType* t) {
    PiType* dyn = call_alloc(sizeof(PiType), a);
    *dyn = (PiType){.sort = TDynamic, .dynamic = t};
    return dyn;
}

PiType* mk_tile_type(PiAllocator *pia, size_t ndims, ...) {
    va_list args;
    va_start(args, ndims);
    
    DimPiList dims = mk_dim_list(ndims, pia);
    for (size_t i = 0; i < ndims ; i++) {
        Dimension dim = {
            .is_uvar = false,
            .val = va_arg(args, uint64_t),
        };
        push_dim(dim, &dims);
    }

    PiType* element = va_arg(args, PiType*);
    va_end(args);

    PiType* proc = call_alloc(sizeof(PiType), pia);
    *proc = (PiType) {
        .sort = TTile,
        .tile.dimensions = dims,
        .tile.element = element,
    };
    return proc;
}

PiType* mk_proc_type(PiAllocator* pia, size_t nargs, ...) {
    va_list args;
    va_start(args, nargs);
    
    AddrPiList ty_args = mk_addr_list(nargs, pia);
    for (size_t i = 0; i < nargs ; i++) {
        PiType* arg = va_arg(args, PiType*);
        push_addr(arg, &ty_args);
    }

    PiType* ret = va_arg(args, PiType*);
    va_end(args);

    PiType* proc = call_alloc(sizeof(PiType), pia);
    *proc = (PiType) {
        .sort = TProc,
        .proc.implicits = mk_addr_list(0, pia),
        .proc.args = ty_args,
        .proc.ret = ret
    };
    return proc;
}

PiType* mk_proc_impl_type(PiAllocator* pia, size_t nimpls, size_t nargs, ...) {
    va_list args;
    va_start(args, nargs);
    
    AddrPiList ty_impls = mk_addr_list(nimpls, pia);
    for (size_t i = 0; i < nimpls ; i++) {
        PiType* arg = va_arg(args, PiType*);
        push_addr(arg, &ty_impls);
    }
    AddrPiList ty_args = mk_addr_list(nimpls, pia);
    for (size_t i = 0; i < nargs ; i++) {
        PiType* arg = va_arg(args, PiType*);
        push_addr(arg, &ty_args);
    }

    PiType* ret = va_arg(args, PiType*);
    va_end(args);

    PiType* proc = call_alloc(sizeof(PiType), pia);
    *proc = (PiType) {
        .sort = TProc,
        .proc.implicits = ty_impls,
        .proc.args = ty_args,
        .proc.ret = ret
    };
    return proc;
}

PiType* mk_struct_packed_type(PiAllocator* pia, bool packed, size_t nfields, ...) {
    va_list args;
    va_start(args, nfields);
    
    SymAddrPiAMap fields = mk_sym_addr_piamap(nfields, pia);
    for (size_t i = 0; i < nfields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        PiType* arg = va_arg(args, PiType*);
        sym_addr_insert(name, arg, &fields);
    }
    va_end(args);

    PiType* structure = call_alloc(sizeof(PiType), pia);
    *structure = (PiType) {
        .sort = TStruct,
        .structure.fields = fields,
        .structure.packed = packed,
    };
    return structure;
}

PiType* mk_struct_type(PiAllocator* pia, size_t nfields, ...) {
    va_list args;
    va_start(args, nfields);
    
    SymAddrPiAMap fields = mk_sym_addr_piamap(nfields, pia);
    for (size_t i = 0; i < nfields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        PiType* arg = va_arg(args, PiType*);
        sym_addr_insert(name, arg, &fields);
    }
    va_end(args);

    PiType* structure = call_alloc(sizeof(PiType), pia);
    *structure = (PiType) {
        .sort = TStruct,
        .structure.fields = fields,
        .structure.packed = false,
    };
    return structure;
}

/**
 * Sample usage: mk_trait_type(a, 1, "A", 2
 *   "val", mk_var_type(a, "A"),
 *   "mon", mk_proc_type(a, 2, mk_var_type(a, "A"), mk_var_type(a, "A"), mk_var_type(a, "A")))
 */
PiType* mk_trait_type(PiAllocator* pia, size_t nvars, ...) {
    va_list args;
    va_start(args, nvars);

    SymbolPiList vars = mk_sym_list(nvars, pia);
    for (size_t i = 0; i < nvars ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        push_sym(name, &vars);
    }

    size_t nimplicit_fields = va_arg(args, int);
    SymAddrPiAMap implicit_fields = mk_sym_addr_piamap(nimplicit_fields, pia);
    for (size_t i = 0; i < nimplicit_fields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        PiType* arg = va_arg(args, PiType*);
        sym_addr_insert(name, arg, &implicit_fields);
    }
    
    size_t nfields = va_arg(args, int);
    SymAddrPiAMap fields = mk_sym_addr_piamap(nfields, pia);
    for (size_t i = 0; i < nfields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        PiType* arg = va_arg(args, PiType*);
        sym_addr_insert(name, arg, &fields);
    }

    va_end(args);

    PiType* trait = call_alloc(sizeof(PiType), pia);
    *trait = (PiType) {
        .sort = TTrait,
        .trait.id = distinct_id(),
        .trait.vars = vars,
        .trait.implicit_fields = implicit_fields,
        .trait.fields = fields,
    };
    return trait;
}

PiType* mk_enum_type(PiAllocator* pia, size_t nfields, ...) {
    va_list args;
    va_start(args, nfields);
    
    SymAddrPiAMap fields = mk_sym_addr_piamap(nfields, pia);
    for (size_t i = 0; i < nfields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        int nargs = va_arg(args, int);
        AddrPiList variant_args = mk_addr_list(nargs, pia);
        for (int j = 0; j < nargs; j++) {
            PiType* arg = va_arg(args, PiType*);
            push_addr(arg, &variant_args);
        }
        AddrPiList* heap_variant_args = call_alloc(sizeof(AddrPiList), pia);
        *heap_variant_args = variant_args;
        sym_addr_insert(name, heap_variant_args, &fields);

    }
    va_end(args);

    PiType* enumeration = call_alloc(sizeof(PiType), pia);
    *enumeration = (PiType) {
      .sort = TEnum,
      .enumeration.tag_size = 64,
      .enumeration.variants = fields,
    };
    return enumeration;
}

PiType* mk_sz_enum_type(PiAllocator *pia, uint8_t tagsize, size_t nfields, ...) {
    va_list args;
    va_start(args, nfields);
    
    SymAddrPiAMap fields = mk_sym_addr_piamap(nfields, pia);
    for (size_t i = 0; i < nfields ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        int nargs = va_arg(args, int);
        AddrPiList variant_args = mk_addr_list(nargs, pia);
        for (int j = 0; j < nargs; j++) {
            PiType* arg = va_arg(args, PiType*);
            push_addr(arg, &variant_args);
        }
        AddrPiList* heap_variant_args = call_alloc(sizeof(AddrPiList), pia);
        *heap_variant_args = variant_args;
        sym_addr_insert(name, heap_variant_args, &fields);

    }
    va_end(args);

    PiType* enumeration = call_alloc(sizeof(PiType), pia);
    *enumeration = (PiType) {
      .sort = TEnum,
      .enumeration.tag_size = tagsize,
      .enumeration.variants = fields,
    };
    return enumeration;
}

PiType* mk_flags_type(PiAllocator* pia, size_t nflags, ...) {
    va_list args;
    va_start(args, nflags);
    
    SymbolPiList flags = mk_sym_list(nflags, pia);
    for (size_t i = 0; i < nflags ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        push_sym(name, &flags);
    }
    va_end(args);

    PiType* flag_type = call_alloc(sizeof(PiType), pia);
    *flag_type = (PiType) {
      .sort = TFlags,
      .flags.flag_size = 64,
      .flags.flag_values = flags,
    };
    return flag_type;
}

PiType *mk_sz_flags_type(PiAllocator *pia, uint8_t tagsize, size_t nflags, ...) {
    va_list args;
    va_start(args, nflags);
    
    SymbolPiList flags = mk_sym_list(nflags, pia);
    for (size_t i = 0; i < nflags ; i++) {
        Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
        push_sym(name, &flags);
    }
    va_end(args);

    PiType* flag_type = call_alloc(sizeof(PiType), pia);
    *flag_type = (PiType) {
      .sort = TFlags,
      .flags.flag_size = tagsize,
      .flags.flag_values = flags,
    };
    return flag_type;
}

PiType *mk_named_type(PiAllocator* pia, const char *name, PiType *inner) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TNamed,
        .named.name = string_to_symbol(mv_string(name)),
        .named.type = inner,
        .named.args = NULL,
    };
    return out;
}

PiType* mk_distinct_type(PiAllocator* pia, const char* name, PiType* inner) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out =(PiType) {
        .sort = TDistinct,
        .distinct.type = inner,
        .distinct.id = distinct_id(),
        .distinct.name = string_to_symbol(mv_string(name)),
        .distinct.source_module = NULL,
        .distinct.args = NULL,
    };
    return out;
}

PiType* mk_opaque_type(PiAllocator* pia, const char* name, void* module, PiType* inner) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TDistinct,
        .distinct.type = inner,
        .distinct.id = distinct_id(),
        .distinct.name = string_to_symbol(mv_string(name)),
        .distinct.source_module = module,
        .distinct.args = NULL,
    };
    return out;
}

PiType* mk_var_type(PiAllocator* pia, const char *name) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TVar,
        .var = string_to_symbol(mv_string(name)),
    };
    return out;
}

PiType* mk_all_type(PiAllocator* pia, size_t nsymbols, ...) {
    va_list args;
    va_start(args, nsymbols);

    SymAddrPiAMap params = mk_sym_addr_piamap(nsymbols, pia);
    for (size_t i = 0; i < nsymbols; i++) {
        Symbol sym = string_to_symbol(mv_string(va_arg(args, char*)));
        PiType* kind = call_alloc(sizeof(PiType), pia);
        *kind = (PiType){.sort = TType};
        sym_addr_insert(sym, kind, &params);
    }

    PiType* body = va_arg(args, PiType*);
    va_end(args);

    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TAll,
        .binder.vars = params,
        .binder.body = body,
    };
    return out;
}

PiType* mk_sealed_type(PiAllocator* pia, size_t nsymbols, ...) {
    va_list args;
    va_start(args, nsymbols);

    SymbolPiList vars = mk_sym_list(nsymbols, pia);
    for (size_t i = 0; i < nsymbols; i++) {
        push_sym(string_to_symbol(mv_string(va_arg(args, char*))), &vars);
    }

    size_t nimplicits = va_arg(args, int);

    AddrPiList implicits = mk_addr_list(nimplicits, pia);
    for (size_t i = 0; i < nimplicits; i++) {
        push_addr(va_arg(args, void*), &implicits);
    }

    PiType* body = va_arg(args, PiType*);
    va_end(args);

    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TSealed,
        .sealed.vars = vars,
        .sealed.implicits = implicits,
        .sealed.body = body,
    };
    return out;
}

PiType* mk_type_family(PiAllocator* pia, size_t nargs, ...) {
    va_list args;
    va_start(args, nargs);

    SymAddrPiAMap params = mk_sym_addr_piamap(nargs, pia);
    for (size_t i = 0; i < nargs; i++) {
      Symbol name = string_to_symbol(mv_string(va_arg(args, char*)));
      PiType* kind = va_arg(args, PiType*);
      sym_addr_insert(name, kind, &params);
    }

    PiType* body = va_arg(args, PiType*);
    va_end(args);

    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {
        .sort = TFam,
        .binder.vars = params,
        .binder.body = body,
    };
    return out;
}

PiType* mk_type_kind(PiAllocator* pia, size_t nargs, ...) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    AddrPiList params = mk_addr_list(nargs, pia);

    va_list args;
    va_start(args, nargs);
    for (size_t i = 0; i < nargs; i++) {
        push_addr(va_arg(args, void*), &params);
    }

    PiType* body = va_arg(args, PiType*);
    va_end(args);

    *out = (PiType) {
        .sort = TKind,
        .kind.params = params,
        .kind.body = body,
    };
    return out;
}

PiType* mk_type_type(PiAllocator* pia) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {.sort = TType};
    return out;
}

PiType* mk_type_constraint(PiAllocator* pia) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {.sort = TConstraint};
    return out;
}

PiType* mk_type_sort(PiAllocator* pia) {
    PiType* out = call_alloc(sizeof(PiType), pia);
    *out = (PiType) {.sort = TSort};
    return out;
}

PiType* unwind_type(PiType *ty) {
    bool unwrapping = true;
    while (unwrapping) {
        if (ty->sort == TDistinct && ty->distinct.source_module == NULL) {
            ty = ty->distinct.type;
        } else if (ty->sort == TNamed) {
            ty = ty->named.type;
        } else {
            unwrapping = false;
        }
    }
    return ty;
}

PiType* mk_type_app(PiAllocator* pia, PiType* fam, ...) {
    PiType* lhs = unwind_type(fam);
    Allocator a = convert_to_callocator(pia);

    va_list args;
    va_start(args, fam);

    size_t num_args;
    if (lhs->sort == TFam) {
        num_args = lhs->binder.vars.len;
    } else if (lhs->sort == TTrait) {
        num_args = lhs->trait.vars.len;
    } else {
        panic(mv_string("Bad arg to mk_type_app"));
    }
    PtrArray fam_args = mk_ptr_array(num_args, &a);
    for (size_t i = 0; i < num_args; i++) {
        PiType* ptr = va_arg(args, PiType*);
        push_ptr(ptr, &fam_args);
    }
    va_end(args);

    PiType* out = type_app(*fam, fam_args, pia, &a);
    sdelete_ptr_array(fam_args);
    return out;
}

PiType* mk_slice_type(PiAllocator* pia) {
    return mk_named_type(pia, "Slice",
                         mk_type_family(pia, 1, "A", mk_type_type(pia),
                                        mk_struct_type(pia, 2,
                                                       "addr", mk_prim_type(pia, Address),
                                                       "len", mk_prim_type(pia, UInt_64))));
}

PiType* mk_string_type(PiAllocator* pia) {
    return mk_named_type(pia, "String",
                         mk_type_app(pia, mk_slice_type(pia), mk_prim_type(pia, UInt_8)));
}
