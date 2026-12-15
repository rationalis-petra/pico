#include "platform/signals.h"

#include "pico/stdlib/stdlib.h"
#include "pico/stdlib/helpers.h"
#include "pico/stdlib/meta/meta.h"

#include "test_pico/helper.h"
#include "test_pico/stdlib/stdlib.h"
#include "test_pico/stdlib/components.h"

void run_pico_stdlib_tests(TestLog* log, Target target, Allocator* a) {
    // Setup
    Package* base = NULL;
    Module* module = NULL;
    Module* old_current = NULL;
    Environment* env = NULL;
    if (suite_setup(log)) {
        base = get_base_package();

        Imports imports = (Imports) {
            .clauses = mk_import_clause_array(12, a),
        };
        add_import_all(&imports.clauses, a, 1, "prelude");
        add_import_all(&imports.clauses, a, 1, "core");
        add_import_all(&imports.clauses, a, 1, "num");
        add_import_all(&imports.clauses, a, 1, "data");
        add_import_all(&imports.clauses, a, 1, "meta");
        add_import_all(&imports.clauses, a, 1, "platform");
        add_import_all(&imports.clauses, a, 2, "platform", "memory");
        add_import(&imports.clauses, a, 1, "abs");

        add_import_flags(&imports.clauses, a, ImportInstances, 2, seg_name("data"), seg_wild());

        ReExports re_exports = (ReExports) {
            .clauses = mk_import_clause_array(0, a),
        };
        Exports exports = (Exports) {
            .export_all = true,
            .clauses = mk_export_clause_array(0, a),
        };
        ModuleHeader header = (ModuleHeader) {
            .name = string_to_name(mv_string("pipeline-test-module")),
            .imports = imports,
            .re_exports = re_exports,
            .exports = exports,
        };
        ErrorPoint point;
        if (catch_error(point)) {
            panic(mv_string("Error in tests: test_pico/stdlib/stdlib.c"));
        }

        module = mk_module(header, base, NULL);
        env = env_from_module(module, &point, a);
        old_current = get_std_current_module();
        set_std_current_module(module);
        delete_module_header(header);
    }

    RegionAllocator* region = make_region_allocator(16384, true, a);
    if (suite_start(log, mv_string("core"))) {
        RegionAllocator* subregion = make_subregion(region);
        if (suite_start(log, mv_string("kernel"))) {
            run_pico_stdlib_core_kernel_tests(log, module, env, target, subregion);
            suite_end(log);
            reset_subregion(subregion);
        }
        if (suite_start(log, mv_string("prim"))) {
            run_pico_stdlib_core_prim_tests(log, module, env, target, subregion);
            suite_end(log);
            reset_subregion(subregion);
        }
        suite_end(log);
        release_subregion(subregion);
    }

    if (suite_start(log, mv_string("meta"))) {
        if (suite_start(log, mv_string("gen"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_meta_gen_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("refl"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_meta_refl_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        suite_end(log);
    }

    if (suite_start(log, mv_string("extra"))) {
        RegionAllocator* subregion = make_subregion(region);
        run_pico_stdlib_extra_tests(log, module, env, target, subregion);
        suite_end(log);
        release_subregion(subregion);
    }

    if (suite_start(log, mv_string("abs"))) {
        if (suite_start(log, mv_string("numeric"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_abs_numeric_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("order"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_abs_order_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        suite_end(log);
    }

    if (suite_start(log, mv_string("data"))) {
        if (suite_start(log, mv_string("string"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_data_string_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("pair"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_data_pair_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("either"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_data_either_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("list"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_data_list_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        if (suite_start(log, mv_string("pointer"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_data_ptr_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        suite_end(log);
    }

    if (suite_start(log, mv_string("platform"))) {
        if (suite_start(log, mv_string("network"))) {
            RegionAllocator* subregion = make_subregion(region);
            run_pico_stdlib_platform_network_tests(log, module, env, target, subregion);
            suite_end(log);
            release_subregion(subregion);
        }
        suite_end(log);
    }

    delete_region_allocator(region);
    if (suite_teardown(log)) {
        set_std_current_module(old_current);
        delete_env(env, a);
        remove_module(base, string_to_name(mv_string("pipeline-test-module")));
    }
}
