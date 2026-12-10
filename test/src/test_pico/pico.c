#include "platform/memory/executable.h"
#include "platform/memory/std_allocator.h"
#include "components/assembler/assembler.h"

#include "pico/codegen/codegen.h"
#include "pico/stdlib/stdlib.h"
#include "pico/stdlib/meta/meta.h"

#include "test_pico/parse/parse.h"
#include "test_pico/stdlib/stdlib.h"
#include "test_pico/eval/eval.h"
#include "test_pico/typecheck.h"

#include "test_pico/pico.h"


static int initialized = 0;
void run_pico_tests(TestLog* log, Allocator* a) {
    Allocator* stdalloc = get_std_allocator();

    RegionAllocator* region;
    Allocator exec = {};
    Target target = {};
    Package* base = NULL;
    if (suite_setup(log)) {
        region = make_region_allocator(16384, true, stdalloc);
        exec =  mk_executable_allocator(stdalloc);;
        base = get_base_package();
        if (initialized == 0) {
            RegionAllocator* subregion = make_subregion(region); 
            Assembler* ass_base = mk_assembler(current_cpu_feature_flags(), &exec);
            PiAllocator module_allocator = convert_to_pallocator(stdalloc);

            base = base_package_core_only(ass_base, stdalloc, &module_allocator, subregion);

            delete_assembler(ass_base);
            release_subregion(subregion);
            initialized++;
        }

        target = (Target) {
            .target = mk_assembler(current_cpu_feature_flags(), &exec),
            .code_aux = mk_assembler(current_cpu_feature_flags(), &exec),
            .data_aux = mem_alloc(sizeof(U8Array), a),
        };
        *target.data_aux = mk_u8_array(256, a);

        Module* module = get_module(string_to_name(mv_string("user")), base);

        set_std_current_module(module);
        set_current_package(base);
    }

    if (suite_start(log, mv_string("parse"))) {
        RegionAllocator* subregion = {};
        if (suite_setup(log)) {
            subregion = make_subregion(region);
        }
        run_pico_parse_tests(log, subregion);
        release_subregion(subregion);
        suite_end(log);
    }

    if (suite_start(log, mv_string("typecheck"))) {
        RegionAllocator* subregion = {};
        if (suite_setup(log)) {
            subregion = make_subregion(region);
        }
        run_pico_typecheck_tests(log, target, subregion);
        release_subregion(subregion);
        suite_end(log);
    }

    if (suite_start(log, mv_string("eval"))) {
        RegionAllocator* subregion = {};
        if (suite_setup(log)) {
            subregion = make_subregion(region);
        }
        run_pico_eval_tests(log, target, subregion);
        release_subregion(subregion);
        suite_end(log);
    }

    if (suite_setup(log) && initialized <= 1) {
        RegionAllocator* subregion = make_subregion(region); 
        Assembler* ass_base = mk_assembler(current_cpu_feature_flags(), &exec);
        PiAllocator module_allocator = convert_to_pallocator(stdalloc);

        base_package_fillout_stdlib(base, ass_base, stdalloc, &module_allocator, subregion);

        delete_assembler(ass_base);
        release_subregion(subregion);
        initialized++;
    }

    if (suite_start(log, mv_string("stdlib"))) {
        run_pico_stdlib_tests(log, target, stdalloc);
        suite_end(log);
    }

    if (suite_teardown(log)) {
        sdelete_u8_array(*target.data_aux);
        mem_free(target.data_aux, a);
        release_executable_allocator(exec);
    }
}
