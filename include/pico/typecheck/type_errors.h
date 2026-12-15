#ifndef __PICO_TYPECHECK_TYPE_ERRORS_H
#define __PICO_TYPECHECK_TYPE_ERRORS_H

#include "pico/typecheck/typecheck.h"
#include "pico/typecheck/unify.h"


// ---------------------------------------------------------------------- 
//
//                              Typecheck/ing  
//
// ----------------------------------------------------------------------

typedef enum {
    URNone,
    URCheck,
} UnifyReason_t;

typedef struct {
    PiType *expected;
    PiType *actual;
    Range range;
} UReasonCheck;

typedef struct {
    UnifyReason_t type;
    union {
        UReasonCheck check;
    };
} UnifyReason;

// After unification, checkif typecheck was successful
void check_result_out(UnifyResult out, Range range, UnifyReason reason, Allocator* a, PiErrorPoint* point);

// Variable
_Noreturn void type_error_unexpected_module(SynRef syn, Module* module, TypeCheckContext ctx);
_Noreturn void type_error_unknown_var(SynRef syn, TypeCheckContext ctx);

// Declarations
_Noreturn void type_error_invalid_declaration(Symbol type, SynRef arg, TypeCheckContext ctx);

// Import
_Noreturn void type_error_invalid_import(ImportClause clause, Name bad, bool exists, Range range, TypeCheckContext ctx);

// Procedure
_Noreturn void type_error_expecting_instance_arg(size_t implicit_idx, SynRef proc, TypeCheckContext ctx);
_Noreturn void type_error_proc_incorrect_num_implicits(SynRef proc, PiType* type, TypeCheckContext ctx);
_Noreturn void type_error_proc_incorrect_num_args(SynRef proc, PiType* type, TypeCheckContext ctx);

// All
_Noreturn void type_error_all_incorrect_num_vars(SynRef all, PiType* type, TypeCheckContext ctx);

// Application and All Application
typedef enum {InvTypes, InvImplicits, InvValues} InvalidArgType;

_Noreturn void type_error_invalid_application_target(PiType* type, SynRef app, TypeCheckContext ctx);
_Noreturn void type_error_incorrect_num_args(PiType* type, SynRef app, InvalidArgType args_type, TypeCheckContext ctx);
_Noreturn void type_error_incorrect_num_args_all_noproc(PiType* type, SynRef app, bool is_implicit_args, TypeCheckContext ctx);
_Noreturn void type_error_all_app_couldnt_deduce_types(size_t arg_idx, SynRef app, TypeCheckContext ctx);
_Noreturn void type_error_app_not_family(PiType* type, SynRef app, TypeCheckContext ctx);

// Sealing
_Noreturn void type_error_invalid_seal_type(PiType* type, SynRef seal, TypeCheckContext ctx);
_Noreturn void type_error_incorrect_num_seal_args(PiType* type, SynRef seal, TypeCheckContext ctx);

// Unealing
_Noreturn void type_error_invalid_unseal_type(PiType* type, SynRef unseal, TypeCheckContext ctx);
_Noreturn void type_error_incorrect_num_unseal_binds(PiType* type, SynRef unseal, TypeCheckContext ctx);

// Constructor / Variant / Flag
_Noreturn void type_error_invalid_constructor_type(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_invalid_variant_type(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_incorrect_num_variant_args(PiType* type, SynRef variant, size_t variant_idx, TypeCheckContext ctx);
_Noreturn void type_error_missing_variant_tag(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_missing_flag(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_flag_has_args(PiType* type, SynRef variant, TypeCheckContext ctx);

// Flag Operations
_Noreturn void type_error_flags_not_flag(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_flags_empty_not_flag(PiType* type, SynRef variant, TypeCheckContext ctx);

// Match 
_Noreturn void type_error_match_invalid_type(PiType* type, SynRef variant, TypeCheckContext ctx);
_Noreturn void type_error_match_duplicate_tag(PiType* type, SynRef match, size_t variant_idx, TypeCheckContext ctx);
_Noreturn void type_error_match_incorrect_tag(PiType* type, SynRef match, size_t variant_idx, TypeCheckContext ctx);
_Noreturn void type_error_match_num_binds(PiType* type, SynRef match, size_t variant_idx, TypeCheckContext ctx);
_Noreturn void type_error_match_missing_variants(PiType* type, SynRef match, U8Array used_variants, TypeCheckContext ctx);

// Struct
_Noreturn void type_error_struct_invalid_type(PiType* type, SynRef strct, TypeCheckContext ctx);
_Noreturn void type_error_struct_missing_fields(PiType* type, SynRef strct, SymbolArray missing_fields, TypeCheckContext ctx);
_Noreturn void type_error_struct_dupliate_field(PiType* type, SynRef strct, TypeCheckContext ctx);
_Noreturn void type_error_struct_extra_fields(PiType* type, SynRef strct, SymbolArray extra_fields, TypeCheckContext ctx);

// Projector
_Noreturn void type_error_proj_invalid_type(PiType* type, SynRef proj, TypeCheckContext ctx);
_Noreturn void type_error_proj_missing_field(PiType* type, SynRef proj, TypeCheckContext ctx);

// Instance
_Noreturn void type_error_instance_invalid_type(PiType* type, Range range, TypeCheckContext ctx);
_Noreturn void type_error_instance_wrong_nfields(Range range, size_t expected, size_t actual, TypeCheckContext ctx);
_Noreturn void type_error_instance_missing_field(Range range, Symbol name, TypeCheckContext ctx);

// Instance Resolution
_Noreturn void type_error_instance_not_found(SynRef syn, PiType* instance, TypeCheckContext ctx);
_Noreturn void type_error_ambiguous_instance(SynRef syn, PiType* instance, InstSrcArray sources, TypeCheckContext ctx);

// Type Cast
_Noreturn void type_error_name_must_use_named_type(SynRef named, PiType* type, TypeCheckContext ctx);

// Type Formers
_Noreturn void type_error_family_must_have_args(SynRef family, TypeCheckContext ctx);
_Noreturn void type_error_kind_must_have_args(SynRef kind, TypeCheckContext ctx);
_Noreturn void type_error_named_must_have_type(SynRef named, PiType* type, TypeCheckContext ctx);
_Noreturn void type_error_distinct_must_have_type(SynRef named, TypeCheckContext ctx);
_Noreturn void type_error_opaque_must_have_type(SynRef named, TypeCheckContext ctx);
_Noreturn void type_error_trait_param_not_type(SynRef trait, size_t idx, TypeCheckContext ctx);

#endif

