#ifndef __PICO_VALUES_VALUES_H
#define __PICO_VALUES_VALUES_H

#include <stdint.h>

#include "data/meta/slice_header.h"
#include "data/array.h"
#include "data/string.h"
#include "data/option.h"
#include "components/pretty/document.h"

typedef uint64_t Name;
typedef U64Array NameArray;
SLICE_TYPE(Name, Name)
#define mk_name_array(sz, alloc) mk_u64_array(sz, alloc)
#define push_name(name, arr) push_u64(name, arr)
#define scopy_name_array(arr, alloc) scopy_u64_array(arr, alloc)
#define sdelete_name_array(arr) sdelete_u64_array(arr)
#define find_name(name, arr) find_u64(name, arr)

typedef struct {
    Name name;
    uint64_t did;
} Symbol;

OPTION_TYPE(Name, Name);
bool name_option_eq(NameOption lhs, NameOption rhs);

// Forward declarations of environment.h (to avoid circular includes!)
typedef struct env_capture env_capture;

// Symbol table
String symbol_to_string(Symbol symbol, Allocator* a);
String view_symbol_string(Symbol symbol);
Symbol string_to_symbol(String string);
Symbol string_to_unique_symbol(String string);

Name string_to_name(String string);
String name_to_string(Name name, Allocator* a);
String view_name_string(Name name);

void init_symbols(Allocator* a);
void clear_symbols();

bool symbol_eq(Symbol lhs, Symbol rhs);
int64_t symbol_cmp(Symbol lhs, Symbol rhs);

// Useful for container methods
void delete_symbol(Symbol s);
Symbol copy_symbol(Symbol s, Allocator* a);
void delete_name(Name n);
Name copy_name(Name n, Allocator* a);

// Tools for iterating over arrays in C
U64Array mk_zero_index(uint64_t , Allocator* a);
bool index_less(U64Array index, U64Array dims);
size_t index_offset(U64Array index, U64Array dims);
void inc_index(U64Array index, U64Array dims);

// Dynamic Variables
void init_dynamic_vars(Allocator* a);
void clear_dynamic_vars();

void thread_init_dynamic_vars();
void thread_clear_dynamic_vars();

uint64_t mk_dynamic_var(size_t size, void* default_val);
void delete_dynamic_var(uint64_t var);
void* get_dynamic_val(uint64_t dvar);
void set_dynamic_val(uint64_t dvar, void* new_val, size_t size);
void* get_dynamic_memory();



typedef enum TermFormer {
    // Top Level Former
    FDefine,
    FDeclare,
    FImport,

    // Term Formers: value construction/destruction
    FAll,
    FProcedure,
    FMacro,
    FApplication,
    FSeal,
    FUnseal,
    FTile,
    FTileElt,
    FWithLoop,
    FStructure,
    FProjector,
    FVariant,
    FFlags,
    FFlagsIntersect,
    FFlagsEmpty,
    FMatch,
    FInstance,

    // Dynamic Binding
    FDynamic,
    FDynamicUse,
    FDynamicLet,
    FDynamicSet,

    // Term Formers: Control flow + binding
    FLet,
    FIf,
    FCond,
    FLabels,
    FGoTo,
    FWithReset,
    FResetTo,
    FSequence,
    FModule,

    // Special Term formers, usually manipulating types
    // or being pseudo-functions
    FIs,
    FInTo,
    FOutOf,
    FName,
    FUnName,
    FWiden,
    FNarrow,
    FSizeOf,
    FAlignOf,
    FOffsetOf,
    FDynAlloc,

    // Type formers
    FTileType,
    FProcType,
    FStructType,
    FEnumType,
    FFlagsType,
    FResetType,
    FDynamicType,
    FNamedType,
    FDistinctType,
    FOpaqueType,
    FTraitType,
    FAllType,
    FSealedType,
    FFamily,
    FKind,

    // The C type former is somewhat special, as it
    // is more explicit about taking in a *value* in the form of a c-type.
    // It may be part of the furture, moving towards a more 'dependent-types'
    // style typechecker.
    FLiftCType,

    // Temporary formers: TODO (STRUCTURE): delegate to macros.
    FReinterpretNative,
    FReinterpretRelic,
    FConvertNative,
    FConvertRelic,

    // Formers for the meta module
    FTypeOf,
    FTypeField,
    FQuote,
    FCapture,

    // Formers for the debug module
    FDescribe,

    // Development/Debugging Terms
    FDevAnnotation,
} TermFormer;

Document* pretty_former(TermFormer op, Allocator* a);

#endif
