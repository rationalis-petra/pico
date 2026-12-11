#ifndef __PICO_VALUES_MODULAR_H
#define __PICO_VALUES_MODULAR_H

#include "data/meta/array_header.h"
#include "data/meta/amap_header.h"
#include "data/result.h"

#include "components/assembler/assembler.h"

#include "pico/data/u64_name_amap.h"
#include "pico/data/client/allocator.h"
#include "pico/data/client/list.h"

#include "pico/codegen/link_data.h"
#include "pico/syntax/header.h"
#include "pico/values/values.h"
#include "pico/values/types.h"

/* Packages and modules. These exist at runtime and are used by environments. 
 * Care must be taken to ensure that code behaves 'correctly' when values are
 * redefined. 
 */

typedef struct Package Package;
typedef struct Module  Module;
typedef struct {
    void* value;
    bool is_module;
    PiType type;
    PtrArray* declarations;
} ModuleEntry;

typedef struct {
    uint64_t id;
    SymbolPiList over;
    AddrPiList dependencies;
    AddrPiList args;
    Name src_sym;
    Module* src;
} InstanceSrc;

ARRAY_HEADER(InstanceSrc, inst_src, InstSrc)

typedef struct {
    U8Array data;
    U8Array code;
} Segments;

/**
 * Declarations and Modules
 * ------------------------
 * A declaration is simply some kind of data we want to attach to a symbol
 * in a module. At the moment, the only supported declaration is a 'type'
 * declaration, which serves to report an error if a value (when defined) has a
 * type that does not match what was declared.
 *
 * Future intended declarations include:
 * - Documentation strings
 * - Custom data that is accessible by macros/metaprogramming tools
 * - Optimisation hints, such as 'inline yes/no/auto'
 * - Optimisation aggressiveness, i.e. 'speed n'
 * - Memory safetychecks, either 'unsafe' (no checks), 
 *   'enforced' (borrow checker) or 'auto' (gc/refcount integration)
 */

typedef enum {
    DeclType,
} DeclSort;

typedef struct {
    DeclSort sort;
    union {
        PiType* type;
    };
} ModuleDecl;

//     Package Interface
// -----------------------------------------------------------------------------
Package* mk_package(Name name, PiAllocator pico_allocator);
void delete_package(Package* package);

void add_dependency(Package* package, Package* dep);
Result add_module(Name name, Module* module, Package* package);
Result remove_module(Package* package, Name symbol); 

Name package_name(Package* package);
Module* package_root_module(Package* package);
Module* get_module(Name Name, Package* package);

// Module Interface
// -----------------------------------------------------------------------------
Module* mk_module(ModuleHeader header, Package* pkg_parent, Module* parent);
void delete_module(Module* module);

/**
 * Add a value definition in to the module's namespace. Must be prepped (see above)
 */
Result add_def(Module* module, Name name, PiType type, const void* data, Segments segments, LinkData* links); 

/**
 * Add a module definition in to the module's namespace. 
 */
Result add_module_def(Module* module, Name name, Module* child);

/**
 * Remove a (module or value) definition from the module's namespace. 
 */
Result remove_def(Module* module, Name name); 

/**
 *  Get the instantiation of an instance, given a set of types, and a set of
 *  dependent instances. May create a new instance, or return a cached instance,
 *  if one already exists.  
 *  If there is a significant error (e.g. the symbol does not exist), then the
 *  function will return NULL.
 */
void* get_instantiation(Module* module, Name name, SymPtrAssoc type_binds, U64Array type_encodings, PtrArray instances); 

/**
 * Add a declaration into the module's namespace. New declarations will override
 * old ones.
 */
Result add_decl(Module* module, Name name, ModuleDecl decl); 

/**
 * Add an import clause into a module's namespace
 * Note: The import clause will be copied, so the caller is still responsible
 *       for cleaning up its copy of the clause.
 */
void add_import_clause(ImportClause clause, Module* module);

/**
 * Refresh the re-exported symbols in this module
 */
void refresh_re_exports(Module* module, ErrorPoint* point, Allocator* a);

/**
 * Check that all modules that the module claims to export are actually
 * exported. If a module is missing some exported definitions, will return with
 * result = Err and not_implemented, otherwise result=Ok and the array remains
 * unpopulated.
 */
typedef struct {
    Result_t result;
    NameArray not_implemented;
} CheckExportResult;
CheckExportResult check_exports(Module* module, Allocator* a);

typedef struct {
    NameArray names;
    U64NameAMap renames;
} NameSource;
AMAP_HEADER(Module*, NameSource, name_source, NameSource)
typedef struct {
    NameArray self_exports;
    NameSourceAMap re_exports;
} ModuleExports;
ModuleExports view_module_exports(Module* module);
NameArray get_defined_symbols(Module* module, Allocator* a);

/** Get a definition as an external module, i.e. 'getting' a non-exported
    symbol will result in failure */
ModuleEntry* get_def_external(Name name, Module* module);

/** Get a definition as an internal module, i.e. 'getting' a non-exported
    symbol will be ok */
ModuleEntry* get_def_internal(Name Name, Module* module);

/**
 * The environment
 */
PtrArray get_exported_instances(Module* module, Allocator* a);
PtrArray get_defined_instances(Module* module, Allocator* a);

Name module_name(Module* module);
Package* get_package(Module* module);
Module* get_parent(Module* module);
Imports get_imports(Module* module);
Exports get_exports(Module* module);

/**
 * Compiler Interface 
 * ==============================
 *
 * The following functions provide limited access to the internals of a module
 * for compilation/evaluation purposes. 
 *
 */

/**
 * Definitions and codegen 
 * ========================
 * Codegen is relatively simple: given an expression e.g. (+ 2 3) and an
 * assembler, generate use the assembler to generate the code that corresponds
 * to the expression, e.g. "mov 2, rax; add rax, 3; push rax". Complexity is introduced because:
 * • Expressions may contain data such as strings. If the result is defined,
 *   these may need to be copied into the defining module. 
 * • Expressions may contain (or be) procedures, again, meaning that if defined
 *   then the procedure code needs to be copied by the defining module.
 * • Finally, an expression may define a trait instance that has implicit parameters.
 *   This is the most complex, as future type-generation phases may generate
 *   new values (a new instance/closure?). 
 * 
 * To accommodate this, code generation has two copyable targets as follows: 
 * • There is a 'eval segment' assembler, which is the entry-point to the experssion.
 * • There is a 'code-segment' assembler, where output of procedure code within the
 *   expression is put.
 * 
 * In order to facilitate copying of both code and data to new addresses,
 * internal (absolute) pointers must be updated, and so link information has to
 * be maintained.
 * 
 * As both the code and data are effectively byte-arrays, there are 4 pieces of
 * link data: 
 * | Matches chunks (addresses) in the | To indices in the | Name     |
 * |-----------------------------------|-------------------|----------|
 * | Eval Segment                      | Code Segment      | ec_links |
 * | Eval Segment                      | Data Segment      | ed_links |
 * | Code Segment                      | Code Segment      | cc_links |
 * | Code Segment                      | Data Segment      | cd_links |
 * | Data Segment                      | Code Segment      | N/A      |
 * | Data Segment                      | Data Segment      | N/A      |
 * 
 * Note that the data segment is only for strings, so cannot have any links to
 * other segments.
 * 
 * Finally, there are the 'external links', which are used to indicate locations
 * in the code segment which are addresses of specific symbols (values). These
 * locations need updating if the symbol is redefined.
 * 
 */

/**
 * If we are going to define the result of evaluating (target), then it must be prepped
 * so that the code and data segments are owned by the module.
 * This needs to be done BEFORE evaluation
 */
Segments prep_target(Module* module, Segments in_segments, Assembler* target, LinkData* links);

#endif
