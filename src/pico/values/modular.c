#include <inttypes.h>
#include <stdio.h>
#include <string.h>

#include "platform/machine_info.h"
#include "platform/signals.h"
#include "platform/memory/arena.h"
#include "platform/memory/executable.h"

#include "data/num.h"
#include "data/array.h"
#include "data/meta/array_impl.h"
#include "data/meta/amap_header.h"
#include "data/meta/amap_impl.h"

#include "pico/codegen/codegen.h"
#include "pico/values/values.h"
#include "pico/values/modular.h"
#include "pico/values/modular_build.h"
#include "pico/syntax/header.h"
#include "pico/data/sym_sarr_amap.h"
#include "pico/data/name_ptr_amap.h"
#include "pico/eval/call.h"

/* Module and package implementation details
 * Modules
 * • The module table maps symbols to entries, which contain: 
 *   • The address of the value
 *   • The type of the value
 *   • An array of pointers to all addresses where this term is referenced
 */

typedef struct Instances Instances;
typedef struct {
  void* value;
  bool is_module;
  PiType type;
  PtrArray* declarations;

  U64Array code_starts;
  U8Array* code_segment;

  U64Array data_starts;
  U8Array* data_segment;

  // For parametric instances, need to keep track of specific instantiations. 
  Instances* instances;

  // TODO (UB) if a value (e.g. proc) from a module is evaluated, it will give
  // an address. If the original definition is then deleted, the address will
  // now be dangling. This is an issue if the address has been stored somewhere! 
  // This may end up needing to be exposed to the user?
  SymSArrAMap* backlinks;
} ModuleEntryInternal;

typedef struct {
  uint64_t* types;
  void** implicits;
  void* value;
} InstantiatedInstance;

ARRAY_HEADER(InstantiatedInstance, inst, Inst)
ARRAY_COMMON_IMPL(InstantiatedInstance, inst, Inst)
AMAP_IMPL(Module*, NameSource, name_source, NameSource)

struct Instances {
  uint64_t instance_offset;

  InstArray instantiations;

  uint64_t num_types;
  uint64_t num_implicits;

  ClosureLinkArray* closures;
};

typedef struct {
  uint64_t timestamp;
  Module* module;
} StampedModule;
ARRAY_HEADER(StampedModule, stamped_module, StampedModule)
ARRAY_COMMON_IMPL(StampedModule, stamped_module, StampedModule)

typedef struct {
  StampedModuleArray targets;
  NameSourceAMap re_exports;
} ReExportData;

ARRAY_COMMON_IMPL(InstanceSrc, inst_src, InstSrc)
AMAP_HEADER(Name, ModuleEntryInternal, entry, Entry)
AMAP_IMPL(Name, ModuleEntryInternal, entry, Entry)

struct Package {
  Name name;
  Module* root_module;
  AddrPiList dependencies;
  PiAllocator gpa;
};

struct Module {
  EntryAMap entries;
  // The list of names that are exported from this module.
  NameArray self_exports;
  ReExportData* re_exports;
  size_t timestamp;

  ModuleHeader header;
  Package* lexical_parent_package;
  Module* lexical_parent_module;

  // The module owns all values defined within it, using memory allocated by
  // its' allocator. When the module is deleted, this will be used to free all
  // values (except functions, which are freed via the executable allocator) 
  PiAllocator pico_allocator;
  Allocator allocator;

  // RWX memory is kept separate from regular values, for storing assembled function code
  Allocator executable_allocator; 
};

// Helper forward declarations
void delete_module_entry(ModuleEntryInternal entry, Module* module);
void update_timestamp(Module* module);


// -----------------------------------------------------------------------------
//   Package Implementation
// -----------------------------------------------------------------------------
Package* mk_package(Name name, PiAllocator pico_allocator) {
    Package* package = call_alloc(sizeof(Package), &pico_allocator);
    Allocator a = convert_to_callocator(&pico_allocator);

    String root_str = string_cat(mv_string("root-for-"), view_name_string(name), &a);
    Name root_name = string_to_name(root_str);
    mem_free(root_str.bytes, &a);

    // Setup for root module;
    ModuleHeader header = (ModuleHeader) {
        .name = root_name,
        .imports = (Imports) {.clauses = mk_import_clause_array(8, &a),},
        .re_exports = (ReExports) {.clauses = mk_import_clause_array(8, &a),},
        .exports = (Exports) {
            .export_all = true,
            .clauses = mk_export_clause_array(0, &a),
        },
    };

    *package = (Package) {
        .name = name,
        .gpa = pico_allocator,
    };

    Module* root = call_alloc(sizeof(Module), &pico_allocator);
    *root = (Module) {.pico_allocator = pico_allocator};
    root->allocator = convert_to_callocator(&root->pico_allocator);
    root->entries = mk_entry_amap(32, &root->allocator);
    root->timestamp = 0;
    root->self_exports = mk_name_array(32, &root->allocator);
    root->re_exports = NULL;
    root->header = copy_module_header(header, &root->allocator),
    root->lexical_parent_package = package;
    root->executable_allocator = mk_executable_allocator(&root->allocator);
    delete_module_header(header);

    package->root_module = root;
    package->dependencies = mk_addr_list(4, &package->gpa);
    return package;
}

void delete_package(Package* package) {
    PiAllocator pia = package->root_module->pico_allocator;
    sdelete_addr_list(package->dependencies);
    delete_module(package->root_module);
    call_free(package, &pia);
}

void add_dependency(Package *package, Package *dep) {
    push_addr(dep, &package->dependencies);
}

Result add_module(Name name, Module* module, Package* package) {
    return add_module_def(package->root_module, name, module); 
}

Result remove_module(Package* package, Name name) {
    Module* root = package->root_module;
    typedef void(*Deleter)(ModuleEntryInternal, void*);
    entry_remove(name, (Deleter)delete_module_entry, root, &root->entries);
    return (Result) {.type = Ok};
}

Name package_name(Package *package) {
    return package->name;
}

void add_import_clause(ImportClause clause, Module *module) {
    // Check if the clause already exists.
    // This saves us from redundantly traversing a module when loading the environment. 
    ImportClauseArray imclauses = module->header.imports.clauses;
    for (size_t i = 0; i < module->header.imports.clauses.len; i++) {
        if (imclause_eq(clause, imclauses.data[i])) return;
    } 
    clause = copy_import_clause(clause, &module->allocator);
    push_import_clause(clause, &module->header.imports.clauses);
}

void refresh_re_exports(Module* module, ErrorPoint* point, Allocator* a) {
  if (module->re_exports == NULL) return;

  StampedModuleArray targets = module->re_exports->targets;
  bool should_refresh = false;
  if (targets.data == NULL) {
    targets = mk_stamped_module_array(module->header.re_exports.clauses.len, &module->allocator);
    should_refresh = true;
  }
  for (size_t i = 0; i < targets.len; i++) {
    should_refresh |= targets.data[i].timestamp != targets.data[i].module->timestamp; 
  }
  if (!should_refresh) return;


  ImportClauseArray clauses = module->header.re_exports.clauses;
  NamePtrAMap origins = mk_name_ptr_amap(32, &module->allocator);
  U64NameAMap rename = mk_u64_name_amap(32, &module->allocator);
  for (size_t i = 0; i < clauses.len; i++) {
    ImportClause clause = clauses.data[i];
    PtrArray sources = get_import_sources(clause, module, point, a);
    for (size_t j = 0; j < sources.len; j++) {
      Module* module = sources.data[j];
      StampedModule sm = {.module = module, .timestamp = module->timestamp};
      push_stamped_module(sm, &targets);
    }
    sdelete_ptr_array(sources);

    ImportData data = {
      .origins = &origins,
      .rename = &rename,
    };
    incorporate_import_clause(clause, data, module, point, a);
  }
  module->re_exports->targets = targets;

  NameSourceAMap* source_map = &module->re_exports->re_exports;
  for (size_t i = 0; i < source_map->len; i++) {
    sdelete_name_array(source_map->data[i].val.names);
    if (source_map->data[i].val.renames.data)
      sdelete_u64_name_amap(source_map->data[i].val.renames);
  }
  source_map->len = 0;
  for (size_t i = 0; i < origins.len; i++) {
    NamePtrCell cell = origins.data[i];
    Module* source_module = cell.val;
    Name name = cell.key;
    Name* alt_name = u64_name_lookup(i, rename);

    size_t idx = 0;
    if (name_source_find(&idx, source_module, *source_map)) {
      NameSource* source = &source_map->data[idx].val;
      push_name(name, &source->names);
      if (alt_name) {
        if (source->renames.data) {
          u64_name_insert(source->names.len, *alt_name, &source->renames);
        } else {
          source->renames = mk_u64_name_amap(8, &module->allocator);
          u64_name_insert(source->names.len, *alt_name, &source->renames);
        }
      }
    } else {
      NameArray names = mk_name_array(8, &module->allocator);
      push_name(name, &names);
      NameSource source = {.names = names};
      if (alt_name) {
          source.renames = mk_u64_name_amap(8, &module->allocator);
          u64_name_insert(source.names.len, *alt_name, &source.renames);
      }
      name_source_insert(source_module, source, source_map);
    }
  }
  sdelete_name_ptr_amap(origins);
  sdelete_u64_name_amap(rename);
}

CheckExportResult check_exports(Module* module, Allocator* a) {
    ExportClauseArray exports = module->header.exports.clauses;
    NameArray arr = {};
    for (size_t i = 0; i < exports.len; i++) {
        ExportClause clause = exports.data[i];
        switch (clause.type) {
        case ExportAll:
            break;
        case ExportName:
        case ExportNameAs: {
            ModuleEntryInternal* entry = entry_lookup(clause.name, module->entries);
            if (!entry) {
                if (arr.data == NULL) {
                    arr = mk_name_array(8, a);
                }
                push_name(clause.name, &arr);
            }
            break;
        }
        }
    }
    if (arr.data == NULL) {
        return (CheckExportResult) {.result = Ok};
    } else {
        return (CheckExportResult) {.result = Err, .not_implemented = arr};
    }
}

/** TODO: Update with internal/external variants */
Module* get_module(Name name, Package* package) {
    ModuleEntry* entry = get_def_internal(name, package->root_module);
    if (entry && entry->is_module) {
        return entry->value;
    } else {
        return NULL;
    }
}

Module* package_root_module(Package* package) {
    return package->root_module;
}

// -----------------------------------------------------------------------------
// Module Implementation
// -----------------------------------------------------------------------------

// Forward declaration of utility functions
void update_function(uint8_t* val, NamePtrAMap new_vals, SymSArrAMap links);

Module* mk_module(ModuleHeader header, Package* pkg_parent, Module* parent) {
    PiAllocator pico_allocator = pkg_parent->gpa;

    Module* module = call_alloc(sizeof(Module), &pico_allocator);
    *module = (Module) {.pico_allocator = pico_allocator};
    module->allocator = convert_to_callocator(&module->pico_allocator);
    module->entries = mk_entry_amap(32, &module->allocator);
    module->timestamp = 0;
    module->self_exports = mk_name_array(32, &module->allocator);
    module->re_exports = NULL;
    module->header = copy_module_header(header, &module->allocator);
    module->lexical_parent_package = pkg_parent;
    module->lexical_parent_module = parent ? parent : package_root_module(pkg_parent);
    module->executable_allocator = mk_executable_allocator(&module->allocator);

    if (header.re_exports.clauses.len > 0) {
      module->re_exports = mem_alloc(sizeof(ReExportData), &module->allocator);
      *module->re_exports = (ReExportData) {
        .re_exports = mk_name_source_amap(header.re_exports.clauses.len, &module->allocator),
      };
    }

    if (parent) {
        add_module_def(parent, header.name, module);
    } else {
        add_module(header.name, module, pkg_parent);
    }
    return module;
}

void delete_decl(ModuleDecl decl, PiAllocator* pia) {
    switch (decl.sort) {
    case DeclType:
        delete_pi_type_p(decl.type, pia);
    }
}

void delete_decl_p(ModuleDecl* decl, PiAllocator* pia) {
    delete_decl(*decl, pia);
    call_free(decl, pia);
}

// Helper
void delete_instantiation(InstantiatedInstance instance, Module* module) {
    mem_free(instance.types, &module->allocator);
    mem_free(instance.implicits, &module->allocator);
    call_free(*(void**)instance.value, &module->pico_allocator);
    call_free(instance.value, &module->pico_allocator);
}

// Helper
void delete_module_entry(ModuleEntryInternal entry, Module* module) {
    if (entry.is_module) {
        delete_module(entry.value);
    } else {
        if (is_sort_or_kind(entry.type)) {
            delete_pi_type_p(entry.value, &module->pico_allocator);
        } else if (entry.type.sort == TTraitInstance) {
          if (entry.type.instance.over.len == 0) {
            call_free(*(void**)entry.value, &module->pico_allocator);
            call_free(entry.value, &module->pico_allocator);
          } else {
            Instances* instances = entry.instances;
            for (size_t i = 0; i < instances->closures->len; i++) {
                delete_closure_link(instances->closures->data[i], &module->pico_allocator);
            }
            sdelete_closure_link_array(*instances->closures);
            mem_free(instances->closures, &module->allocator);
            for (size_t i = 0; i < instances->instantiations.len; i++) {
                delete_instantiation(instances->instantiations.data[i], module);
            }
            sdelete_inst_array(instances->instantiations);
            mem_free(instances, &module->allocator);
          }
        } else {
            call_free(entry.value, &module->pico_allocator);
        }
        delete_pi_type(entry.type, &module->pico_allocator);
    }

    if (entry.declarations) {
        for (size_t i = 0; i < entry.declarations->len; i++) {
            delete_decl_p(entry.declarations->data[i], &module->pico_allocator);
        }
        sdelete_ptr_array(*entry.declarations);
        call_free(entry.declarations, &module->pico_allocator);
        entry.declarations = NULL;
    }

    if (entry.backlinks) {
        delete_sym_sarr_amap(*entry.backlinks,
                             delete_symbol,
                             sdelete_size_array);
        sdelete_u64_array(entry.code_starts);
        sdelete_u64_array(entry.data_starts);
        call_free(entry.backlinks, &module->pico_allocator);
    }
    if (entry.code_segment) {
        sdelete_u8_array(*entry.code_segment);
        call_free(entry.code_segment, &module->pico_allocator);
    }
    if (entry.data_segment) {
        sdelete_u8_array(*entry.data_segment);
        call_free(entry.data_segment, &module->pico_allocator);
    }
}

void delete_module(Module* module) {
    for (size_t i = 0; i < module->entries.len; i++) {
        ModuleEntryInternal entry = module->entries.data[i].val;
        delete_module_entry(entry, module);
    };
    sdelete_entry_amap(module->entries);
    sdelete_name_array(module->self_exports);
    if (module->re_exports) {
      if (module->re_exports->targets.data)
        sdelete_stamped_module_array(module->re_exports->targets);

      NameSourceAMap source_map = module->re_exports->re_exports;
      for (size_t i = 0; i < source_map.len; i++) {
        NameSource source = source_map.data[i].val;
        sdelete_name_array(source.names);
        if (source.renames.data)
          sdelete_u64_name_amap(source_map.data[i].val.renames);
      }
      sdelete_name_source_amap(source_map);
      mem_free(module->re_exports, &module->allocator);
    }
    delete_module_header(module->header);

    release_executable_allocator(module->executable_allocator);
    call_free(module, &module->pico_allocator);
}

Segments prep_target(Module* module, Segments in_segments, Assembler* target, LinkData* links) {
    Segments out;
    if (in_segments.data.len != 0) {
        out.data = scopy_u8_array(in_segments.data, &module->allocator);
    } else {
        out.data = in_segments.data;
    }

    if (in_segments.code.len != 0) {
        out.code = scopy_u8_array(in_segments.code, &module->executable_allocator);
    } else {
        out.code = in_segments.code;
    }

    // Overwrite all links to data with new addresses
    if (in_segments.data.len != 0 && links) {
        U8Array executable = get_instructions(target);
        for (size_t i = 0; i < links->ed_links.len; i++) {
            LinkMetaData link = links->ed_links.data[i];
            uint8_t* address_ptr = (executable.data + link.source_offset);
            set_unaligned_ptr(address_ptr, out.data.data + link.dest_offset);
        }
        for (size_t i = 0; i < links->cd_links.len; i++) {
            LinkMetaData link = links->cd_links.data[i];
            uint8_t* address_ptr = (out.code.data + link.source_offset);
            set_unaligned_ptr(address_ptr, out.data.data + link.dest_offset);
        }

        for (size_t i = 0; i < links->dd_links.len; i++) {
            LinkMetaData link = links->dd_links.data[i];
            uint8_t* address_ptr = (out.data.data + link.source_offset);
            set_unaligned_ptr(address_ptr, out.data.data + link.dest_offset);
        }
    }

    // Overrite all links to code with new addresses
    if (in_segments.code.len != 0 && links) {
        U8Array executable = get_instructions(target);
        for (size_t i = 0; i < links->ec_links.len; i++) {
            LinkMetaData link = links->ec_links.data[i];
            uint8_t* address_ptr = (executable.data + link.source_offset);
            set_unaligned_ptr(address_ptr, out.code.data + link.dest_offset);
        }
        for (size_t i = 0; i < links->cc_links.len; i++) {
            LinkMetaData link = links->cc_links.data[i];
            uint8_t* address_ptr = (out.code.data + link.source_offset);
            set_unaligned_ptr(address_ptr, out.code.data + link.dest_offset);
        }
    }
    return out;
}

Result add_def(Module* module, Name name, PiType type, const void* data, Segments segments, LinkData* links) {
    ModuleEntryInternal* old_entry = entry_lookup(name, module->entries);
    
    ModuleEntryInternal entry = (ModuleEntryInternal) {};
    PtrArray* declarations = NULL;
    if (old_entry) {
        declarations = old_entry->declarations;
        old_entry->declarations = NULL;
        if (old_entry->is_module) {
            panic(mv_string("TODO: when replacing the defintion of a module, old references must be deleted/cleaned-up/replaced/etc."));
        }
        delete_module_entry(*old_entry, module);
    } else {
      if (module->header.exports.export_all) {
        push_name(name, &module->self_exports);
      } else {
        ExportClauseArray clauses = module->header.exports.clauses;
        for (size_t i = 0; i < clauses.len; i++) {
          ExportClause clause = clauses.data[i]; 
          if (clause.type == ExportName && clause.name == name) {
            push_name(name, &module->self_exports);
          }
        }
      }
    }
    entry.declarations = declarations;
    entry.is_module = false;
    size_t size = pi_size_of(type);

    if (is_sort_or_kind(type)) {
        PiType* t_val = *(PiType**)data; 
        entry.value = copy_pi_type_p(t_val, &module->pico_allocator);
    } else {
        if (type.sort == TTraitInstance) {
          if (type.instance.over.len == 0) {
            // Regular instance
            // TODO: add pi_instance_size to the types file.
            size_t instance_size;
            if (pi_instance_size_of(type, &instance_size) != Ok) {
                return (Result) {
                    .type = Err,
                    .error_message = mv_string("Attempting to create instance whose size is polymorphic and cannot be determined."),
                };
            }
            void* new_memory = call_alloc(instance_size, &module->pico_allocator);
            memcpy(new_memory, *(void**)data, instance_size);

            entry.value = call_alloc(size, &module->pico_allocator);
            memcpy(entry.value, &new_memory, ADDRESS_SIZE);
          } else {
            // Effectively a function
            Instances* instances = mem_alloc(sizeof(Instances), &module->allocator);

            ClosureLinkArray* closures = mem_alloc(sizeof(ClosureLinkArray), &module->allocator);
            *closures = scopy_closure_link_array(links->closure_links, &module->allocator);
            for (size_t i = 0; i < closures->len; i++) {
                closures->data[i] = copy_closure_link(closures->data[i], &module->pico_allocator);
            }
            *instances = (Instances) {
              .instantiations = mk_inst_array(4, &module->allocator),

              .num_types = type.instance.over.len,
              .num_implicits = type.instance.implicits.len,

              .closures = closures,
            };
            entry.instances = instances;
          }
        } else {
            entry.value = call_alloc(size, &module->pico_allocator);
            memcpy(entry.value, data, size);
        }

        if (segments.code.len != 0) {
            entry.code_segment = call_alloc(sizeof(U8Array), &module->pico_allocator);
            *entry.code_segment = segments.code;
        }
        if (segments.data.len != 0) {
            entry.data_segment = call_alloc(sizeof(U8Array), &module->pico_allocator);
            *entry.data_segment = segments.data;
        }
    }

    if (links) {
        // TODO (possible bug)
        // perhaps 'backlinks' of an entry need to be renamed/reworked so we can
        // distinguish between code segment, executable segment and value?
        entry.backlinks = call_alloc(sizeof(SymSArrAMap), &module->pico_allocator);
        *(entry.backlinks) = copy_sym_sarr_amap(links->external_code_links,
                                                copy_symbol,
                                                scopy_size_array,
                                                &module->allocator);

        entry.code_starts = scopy_u64_array(links->code_starts, &module->allocator);
        entry.data_starts = scopy_u64_array(links->data_starts, &module->allocator);
        if (segments.code.len != 0) {
            // Move this to the code segment bit?
            // swap out self-references
            NamePtrAMap self_ref = mk_name_ptr_amap(1, &module->allocator);
            name_ptr_insert(name, entry.value, &self_ref);
            update_function(entry.code_segment->data, self_ref, links->external_code_links);
            sdelete_name_ptr_amap(self_ref);
        }
    } else {
        entry.backlinks = NULL;
    }

    entry.type = copy_pi_type(type, &module->pico_allocator);

    // Free a previous definition (if it exists!)
    entry_insert(name, entry, &module->entries);

    update_timestamp(module);
    Result out;
    out.type = Ok;
    return out;
}

ModuleDecl copy_decl(ModuleDecl decl, Allocator *a) {
    ModuleDecl out = (ModuleDecl) {.sort = decl.sort};
    PiAllocator pia = convert_to_pallocator(a);
    switch (decl.sort) {
    case DeclType:
        out.type = copy_pi_type_p(decl.type, &pia);
        break;
    }
    return out;
}

Result add_decl(Module *module, Name name, ModuleDecl decl) {
    ModuleEntryInternal entry = (ModuleEntryInternal) {};
    ModuleEntryInternal* old_entry = entry_lookup(name, module->entries);
    if (old_entry) { entry = *old_entry; }
    else {
      /** TODO: I feel that we shouldn't export definitions that are PURE
          declarations? Perhaps we need some means of signifying that a
          definition is not implemented (do we want to error etc.)? */
      if (module->header.exports.export_all) {
        push_name(name, &module->self_exports);
      } else {
        ExportClauseArray clauses = module->header.exports.clauses;
        for (size_t i = 0; i < clauses.len; i++) {
          ExportClause clause = clauses.data[i]; 
          if (clause.type == ExportName && clause.name == name) {
            push_name(name, &module->self_exports);
          }
        }
      }
    }
    PtrArray* declarations = entry.declarations;
    if (!declarations) {
        declarations = mem_alloc(sizeof(PtrArray), &module->allocator);
        *declarations = mk_ptr_array( 1, &module->allocator);
    }

    bool found_decl = false;
    for (size_t i = 0; i < declarations->len; i++) {
        if (((ModuleDecl*)declarations->data[i])->sort == decl.sort) {
            delete_decl(*(ModuleDecl*)declarations->data[i], &module->pico_allocator);
            *(ModuleDecl*)declarations->data[i] = copy_decl(decl, &module->allocator);

            found_decl = true;
        }
    }

    if (!found_decl) {
        ModuleDecl* declaration = mem_alloc(sizeof(ModuleDecl), &module->allocator);
        *declaration = copy_decl(decl, &module->allocator);
        push_ptr(declaration, declarations);
    }

    entry.declarations = declarations;
    entry_insert(name, entry, &module->entries);

    update_timestamp(module);
    Result out;
    out.type = Ok;
    return out;
}

Result add_module_def(Module* module, Name name, Module* child) {
    ModuleEntryInternal entry = (ModuleEntryInternal) {
        .value = child,
        .is_module = true,
        .backlinks = NULL,
        .code_segment = NULL,
        .data_segment = NULL,
    };

    // Free a previous definition (if it exists!)
    // TODO BUG UB: possibly throw here?
    ModuleEntryInternal* old_entry = entry_lookup(name, module->entries);
    if (old_entry) {
        delete_module_entry(*old_entry, module);
    } else {
      if (module->header.exports.export_all) {
        push_name(name, &module->self_exports);
      } else {
        ExportClauseArray clauses = module->header.exports.clauses;
        for (size_t i = 0; i < clauses.len; i++) {
          ExportClause clause = clauses.data[i]; 
          if (clause.type == ExportName && clause.name == name) {
            push_name(name, &module->self_exports);
          }
        }
      }
    }

    entry_insert(name, entry, &module->entries);

    update_timestamp(module);
    return (Result) {.type = Ok};
}

void update_timestamp(Module* module) {
  module->timestamp++;
  if (module->lexical_parent_module)
    update_timestamp(module->lexical_parent_module);
}

void* get_instantiation(Module *module, Name name, SymPtrAssoc type_binds, U64Array type_encodings, PtrArray implicits) {
    ModuleEntryInternal* entry = entry_lookup(name, module->entries);
    if (!entry) return NULL;
    if (!entry->instances) return NULL; 

    /**
     * Check if a pre-existing instance exists
     */
    Instances existing_instances = *entry->instances;
    for (size_t i = 0; i < existing_instances.instantiations.len; i++) {
      InstantiatedInstance instance = existing_instances.instantiations.data[i];

      // Check if implicits match (do this first because its more likely to fail
      // early).
      for (size_t j = 0; j < existing_instances.num_implicits; j++) {
        if (instance.implicits[j] != implicits.data[j]) goto next_instance;
      }
      // Check if types match.
      // TODO: We check on the encodings, but use the types later! Is there some
      //       way of: adjusting the implementation so types are not required?
      //       If not then we may run into issues as different types with the
      //       same encoding get 'squashed' together?
      for (size_t j = 0; j < existing_instances.num_types; j++) {
        if (instance.types[j] != type_encodings.data[j]) goto next_instance;
      }

      // both types and instances match; return this instance!
      return instance.value;

    next_instance:
      continue;
    }

    /**
     * There is no pre-existing instance, so
     * • Generate closures (functions) which wrap any polymorphic and implicit
     *   parameters from the instance
     * • Patch the executable memory of the instance with the new function pointers
     * • Do a foreign call into the executable
     */
    Allocator exec = mk_executable_allocator(&module->allocator);
    Assembler* assembler = mk_assembler(current_cpu_feature_flags(), &exec);

    ClosureGenData data = {
        .links = *existing_instances.closures,
        .code_segment = *entry->code_segment,
        .type_binds = type_binds,
        .type_encodings = type_encodings,
        .implicits = implicits,
    };
    InstanceClosures generated_closures = generate_instance_closures(assembler, data, &module->allocator);
    U8Array instance_instrs = get_instructions(assembler);
    for (size_t i = 0; i < generated_closures.closure_starts.len; i++) {
        uint64_t start = generated_closures.closure_starts.data[i];
        uint64_t defsite = entry->instances->closures->data[i].defsite;

        uint8_t* callsite = entry->code_segment->data + defsite;
        set_unaligned_ptr(callsite, instance_instrs.data + start);
    }
    
    // Run the expression
    ArenaAllocator* size_arena = make_arena_allocator(1024, &module->allocator);
    Allocator size_alloc = aa_to_gpa(size_arena);
    PiAllocator size_pia = convert_to_pallocator(&size_alloc);
    PiType instance_type_source = entry->type;
    instance_type_source.instance.over.len = 0;
    PiType* instance_type = pi_type_subst(&instance_type_source, type_binds, NULL, &size_pia, &size_alloc);
    size_t instance_size;
    Result_t size_result = pi_instance_size_of(*instance_type, &instance_size);
    delete_arena_allocator(size_arena);
    if (size_result != Ok) {
        // TODO: allow error reporting here
        panic(mv_string("(TODO - make me a proper error): Attempting to create instance whose size is polymorphic and cannot be determined."));
    }

    void* instance = call_instance_fn(
        entry->code_segment->data + existing_instances.instance_offset,
        type_encodings,
        implicits,
        instance_size,
        &module->pico_allocator,
        &module->allocator);

    InstantiatedInstance new_instance = {
        .value = instance,
        .types = call_alloc(sizeof(uint64_t) * type_encodings.len, &module->pico_allocator),
        .implicits = call_alloc(sizeof(void*) * implicits.len, &module->pico_allocator),
    };
    memcpy(new_instance.types, type_encodings.data, sizeof(uint64_t) * type_encodings.len);
    memcpy(new_instance.implicits, implicits.data, sizeof(void*) * implicits.len);
    
    push_inst(new_instance, &entry->instances->instantiations);
    sdelete_u64_array(generated_closures.closure_starts);
    release_executable_allocator(exec);
    return instance;
}

ModuleEntry* get_def_internal(Name name, Module* module) {
    Module* root = module->lexical_parent_package->root_module;
    if (module != root) {
        return (ModuleEntry*)entry_lookup(name, module->entries);
    } else {
        ModuleEntry* e = (ModuleEntry*)entry_lookup(name, module->entries);
        if (e) return e;

        // Root module should also return definitions available in 
        //   imported packages...
        Package* package = module->lexical_parent_package;
        for (size_t i = 0; i < package->dependencies.len; i++) {
            Package* dep = package->dependencies.data[i];
            ModuleEntry* e = (ModuleEntry*)entry_lookup(name, dep->root_module->entries);
            if (e) return e;
        }
        return NULL;
    }
}

ModuleEntry* get_def_external(Name name, Module* module) {
    ModuleEntry* entry = (ModuleEntry*)get_def_internal(name, module);
    if (entry != NULL) {
      /** TODO (performance): should cache if definition is exported in the module def? */
      if (module->header.exports.export_all) return entry;
      ExportClauseArray clauses = module->header.exports.clauses;
      for (size_t i = 0; i < clauses.len; i++) {
        ExportClause clause = clauses.data[i]; 
        if (clause.type == ExportName && name == clause.name) {
          return entry;
        }
      }
      return NULL;
    } else if (module->re_exports) {
      /** Entry is NULL, but we need to check in the renamed exports before
          completely giving up! */
      NameSourceAMap sources = module->re_exports->re_exports;
      for (size_t i = 0; i < sources.len; i++) {
        NameArray names = sources.data[i].val.names;
        for (size_t j = 0; j < names.len; j++) {
          if (names.data[j] == name) {
            Name* rename = u64_name_lookup(j, sources.data[i].val.renames);
            if (rename) {
              return get_def_external(*rename, sources.data[i].key);
            } else {
              return get_def_external(name, sources.data[i].key);
            }
          }
        }
      }
      return NULL;
    } else {
      return NULL;
    }
}

Name module_name(Module* module) {
    return module->header.name;
}

NameArray get_defined_symbols(Module* module, Allocator* a) {
    NameArray symbols = mk_name_array(module->entries.len, a);
    for (size_t i = 0; i < module->entries.len; i++) {
        push_name(module->entries.data[i].key, &symbols);
    };
    return symbols;
}

ModuleExports view_module_exports(Module* module) {
    return (ModuleExports) {
      .self_exports = module->self_exports,
      .re_exports = module->re_exports
                    ? module->re_exports->re_exports
                    : (NameSourceAMap){},
    };
}

PtrArray get_instances_internal(bool exported, Module* module, Allocator* a) {
    PtrArray instances = mk_ptr_array(module->entries.len, a);
    for (size_t i = 0; i < module->entries.len; i++) {
        /** TODO (BUG) if `exported` is true, make sure to not include internal
            instances (i.e. non-exported definitions)! */
        ModuleEntryInternal m_entry = module->entries.data[i].val;
        if (m_entry.type.sort == TTraitInstance) {
            InstanceSrc* entry = mem_alloc(sizeof(InstanceSrc), a);
            *entry = (InstanceSrc) {
                .id = m_entry.type.instance.instance_of,
                .over = m_entry.type.instance.over,
                .dependencies = m_entry.type.instance.implicits,
                .args = m_entry.type.instance.args,
                .src_sym = module->entries.data[i].key,
                .src = module,
            };

            push_ptr(entry, &instances);
        }
    };
    if (module->re_exports == NULL || !exported) return instances;

    /** TODO: performance: nested loops O(n^2), can be faster! */
    NameSourceAMap source_map = module->re_exports->re_exports;
    for (size_t i = 0; i < source_map.len; i++) {
        Module* target = source_map.data[i].key;
        NameSource source = source_map.data[i].val;
        for (size_t j = 0; j < source.names.len; j++) {
            Name name = source.names.data[j];
            ModuleEntryInternal* m_entry = (ModuleEntryInternal*)get_def_external(name, target);
            if (m_entry && !m_entry->is_module && m_entry->type.sort == TTraitInstance) {
                InstanceSrc* entry = mem_alloc(sizeof(InstanceSrc), a);
                *entry = (InstanceSrc) {
                    .id = m_entry->type.instance.instance_of,
                    .over = m_entry->type.instance.over,
                    .dependencies = m_entry->type.instance.implicits,
                    .args = m_entry->type.instance.args,
                    .src_sym = name,
                    .src = module,
                };

                push_ptr(entry, &instances);
            }
        }
    }
    return instances;
}

PtrArray get_defined_instances(Module* module, Allocator* a) {
    return get_instances_internal(false, module, a);
}

PtrArray get_exported_instances(Module* module, Allocator* a) {
    return get_instances_internal(true, module, a);
}

Package* get_package(Module* module) {
    return module->lexical_parent_package;
}

Module* get_parent(Module* module) {
    return module->lexical_parent_module;
}

Imports get_imports(Module* module) {
    return module->header.imports;
}

Exports get_exports(Module* module) {
    return module->header.exports;
}


//------------------------------------------------------------------------------
// Implementation internals.
//------------------------------------------------------------------------------

void update_function(uint8_t* val, NamePtrAMap new_vals, SymSArrAMap links) {
    for (size_t i = 0; i < new_vals.len; i++) {
        Symbol sym = (Symbol){.name =(new_vals.data[i].key), .did = 0};
        uint64_t new_loc = (uint64_t)new_vals.data[i].val;
        uint8_t* src = (uint8_t*)&new_loc;

        SizeArray* szarr = sym_sarr_lookup(sym, links);
        if (szarr) {
            for (size_t j = 0; j < szarr->len; j++) {
                size_t offset = szarr->data[j];
                for (size_t k = 0; k < sizeof(uint64_t); k++) {
                    val[offset + k] = src[k];
                }
            }
        }
    }
}

/**
 * Implementation of the 'Modular Build' interface/header, see 
 * pico/values/modular_build.h for full specification/intended behaviour.
 */


typedef enum {
  ValueComponent,
  CodeComponent,
  DataComponent,
  InstanceComponent,
} ComponentIndex;

/**
 * cascade_iterator is, in a sense, the bulk of the index increment logic. The
 * goal of 'cascade' is to advande the iterator until the next valid entry (or
 * to the end of the module, whichever comes first.
 */
void cascade_iterator(ModuleIndex* index, Module* module) {
  bool running = true;
  size_t entry_index = index->entry;
  ComponentIndex component_index = index->component;
  size_t value_index = index->value;

  while (running) {
    if (entry_index == module->entries.len) {
      goto end_loop;
    }
    ModuleEntryInternal entry = module->entries.data[entry_index].val;

    switch (component_index) {
    case ValueComponent:
      goto cascade_val;
    case CodeComponent:
      goto cascade_code;
    case DataComponent:
      goto cascade_data;
    case InstanceComponent:
      goto cascade_instance;
    default:
      panic(mv_string("Invalid Module Index"));
    }

  cascade_val:
    if (value_index >= 1) {
      value_index = 0;
      component_index = CodeComponent;
      goto cascade_code;
    }
    goto end_loop;

  cascade_code:
    if (value_index >= entry.code_starts.len) {
      value_index = 0;
      component_index = DataComponent;
      goto cascade_data;
    }
    goto end_loop;

  cascade_data:
    if (value_index >= entry.data_starts.len) {
      value_index = 0;
      component_index = InstanceComponent;
      goto cascade_instance;
    }
    goto end_loop;

  cascade_instance:
    if (!entry.instances || (entry.instances->instantiations.len == value_index)) {
      entry_index++;
      value_index = 0;
      component_index = ValueComponent;
      goto continue_loop;
    } 
    goto end_loop;

  end_loop:
    running = false;

  continue_loop:
    continue;
  }

  *index = (ModuleIndex) {
    .entry = entry_index,
    .component = component_index,
    .value = value_index,
  };
}

ModuleIndex start_iterating(Module* module) {
  ModuleIndex start = {
    .entry = 0,
    .component = 0,
    .value = 0,
  };
  cascade_iterator(&start, module);
  return start;
}

bool next_iterator(ModuleIndex* index, ModuleFragment* fragment, Module* module, BuildErrorPoint* point, Allocator* a) {
    size_t entry_index = index->entry;
    //ComponentIndex component_index = index->component;
    //size_t value_index = index->value;
    if (entry_index == module->entries.len) {
        return false;
    }

    ModuleEntryInternal entry = module->entries.data[entry_index].val;
    ComponentIndex component_index = index->component;

    /**
     * TODO: add component for the value itself...
     */

    switch (component_index) {
    case ValueComponent: {
        if (entry.value == NULL) {
            Name name = module->entries.data[entry_index].key;
            PtrArray nodes = mk_ptr_array(3, a);

            push_ptr(mv_cstr_doc("Symbol", a), &nodes);
            push_ptr(mk_paren_doc("'", "'", mv_str_doc(view_name_string(name), a), a), &nodes);
            push_ptr(mv_cstr_doc("is declared in module", a), &nodes);
            push_ptr(mv_cstr_doc("<TODO: add module name>", a), &nodes);
            push_ptr(mv_cstr_doc("but is lacking definition", a), &nodes);

            BuildError err = {
                .message = mv_hsep_doc(nodes, a),
                .module = module,
                .definition = name,
            };
            throw_build_error(point, err);
        }

        if (entry.is_module) {
            *fragment = (ModuleFragment) {
                .type = ModuleFragment_t,
                .module = entry.value,
            };
        } else {
            size_t size = pi_size_of(entry.type);
            U8Array frag_data = {
                .data = entry.value,
                .len = size,
                .size = size,
            };
            *fragment = (ModuleFragment) {
                .type = DataFragment_t,
                .data = frag_data,
            };
        }
        break;
    }
    case CodeComponent: {
        size_t fn_start = entry.code_starts.data[index->value];
        size_t fn_end = (entry.code_starts.len == index->value + 1)
            ? entry.code_segment->len
            : (entry.code_starts.data[index->value + 1]);
        U8Array frag_data = {
            .data = entry.code_segment->data + fn_start,
            .len = fn_end - fn_start,
            .size = fn_end - fn_start,
        };
        *fragment = (ModuleFragment) {
            .type = CodeFragment_t,
            .data = frag_data,
        };
        break;
    }
    case DataComponent: {
        size_t data_start = entry.data_starts.data[index->value];
        size_t data_end = (entry.data_starts.len == index->value + 1)
            ? entry.data_segment->len
            : (entry.data_starts.data[index->value + 1]);
        U8Array frag_data = {
            .data = entry.data_segment->data + data_start,
            .len = data_end - data_start,
            .size = data_end - data_start,
        };
        *fragment = (ModuleFragment) {
            .type = DataFragment_t,
            .data = frag_data,
        };
        break;
    }
    case InstanceComponent:
        // TODO: setup instance...
        break;
    default:
      panic(mv_string("Invalid Module Index"));
    }

    index->value++;
    cascade_iterator(index, module);
    return true;
}
