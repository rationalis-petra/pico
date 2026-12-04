#include "atlas/eval/target.h"
#include "test_atlas/test_atlas.h"

static AtlasTarget make_pico_target(String filename, StringSlice file_dependencies, DependencyArray dependencies) {
    return (AtlasTarget) {
        .type = TPico,
        .pico = {
            .path = mv_string("src"),
            .filename = filename,
            .file_dependencies = file_dependencies,
            .target_dependencies = dependencies,
        },
    };
}

void run_atlas_tests(TestLog* log, Allocator* a) {
    TargetMap* map = mk_target_map(a);
    String submodule_names[] = {mv_string("qoi.rl")};
    StringSlice loader_submodules = {.len = 1, .data = submodule_names};

    if (suite_start(log, mv_string("atlas-targets"))) {
        if (test_start(log, mv_string("intern-identical-dependency-free-target"))) {
            DependencyArray dependencies = {0};
            AtlasTarget first_target = make_pico_target(mv_string("loaders.rl"), loader_submodules, dependencies);
            AtlasTarget second_target = make_pico_target(mv_string("loaders.rl"), loader_submodules, dependencies);
            TargetRef first = target_to_ref(first_target, map);
            TargetRef second = target_to_ref(second_target, map);

            if (first.ref == second.ref) {
                test_pass(log);
            } else {
                test_fail(log);
            }
        }

        if (test_start(log, mv_string("compare-all-target-dependencies"))) {
            DependencyArray first_dependencies = mk_dep_array(2, a);
            push_dep((TargetRef){.ref = 4}, &first_dependencies);
            push_dep((TargetRef){.ref = 9}, &first_dependencies);
            DependencyArray same_dependencies = mk_dep_array(2, a);
            push_dep((TargetRef){.ref = 4}, &same_dependencies);
            push_dep((TargetRef){.ref = 9}, &same_dependencies);
            DependencyArray different_dependencies = mk_dep_array(2, a);
            push_dep((TargetRef){.ref = 4}, &different_dependencies);
            push_dep((TargetRef){.ref = 10}, &different_dependencies);

            AtlasTarget first = make_pico_target(mv_string("loader.rl"), (StringSlice){0}, first_dependencies);
            AtlasTarget same = make_pico_target(mv_string("loader.rl"), (StringSlice){0}, same_dependencies);
            AtlasTarget different = make_pico_target(mv_string("loader.rl"), (StringSlice){0}, different_dependencies);

            if (target_eq(first, same) && !target_eq(first, different)) {
                test_pass(log);
            } else {
                test_fail(log);
            }
            sdelete_dep_array(first_dependencies);
            sdelete_dep_array(same_dependencies);
            sdelete_dep_array(different_dependencies);
        }

        if (test_start(log, mv_string("reuse-shared-module-in-dependency-diamond"))) {
            DependencyArray loader_dependencies = {0};
            AtlasTarget loader = make_pico_target(mv_string("loaders.rl"), loader_submodules, loader_dependencies);
            TargetRef loader_ref = target_to_ref(loader, map);

            DependencyArray render_dependencies = mk_dep_array(1, a);
            push_dep(loader_ref, &render_dependencies);
            AtlasTarget render = make_pico_target(mv_string("render.rl"), (StringSlice){0}, render_dependencies);
            TargetRef render_ref = target_to_ref(render, map);

            DependencyArray main_dependencies = mk_dep_array(2, a);
            push_dep(render_ref, &main_dependencies);
            push_dep(target_to_ref(loader, map), &main_dependencies);
            AtlasTarget main = make_pico_target(mv_string("main.rl"), (StringSlice){0}, main_dependencies);
            TargetRef main_ref = target_to_ref(main, map);

            Module* marker = (Module*)map;
            set_target_module(loader_ref, marker, map);
            AtlasTarget stored_main = deref_target(main_ref, map);
            AtlasTarget stored_render = deref_target(stored_main.pico.target_dependencies.data[0], map);
            TargetRef indirect_loader = stored_render.pico.target_dependencies.data[0];
            TargetRef direct_loader = stored_main.pico.target_dependencies.data[1];

            if (indirect_loader.ref == direct_loader.ref
                && target_module(indirect_loader, map) == marker
                && target_module(direct_loader, map) == marker) {
                test_pass(log);
            } else {
                test_fail(log);
            }

            sdelete_dep_array(render_dependencies);
            sdelete_dep_array(main_dependencies);
        }

        suite_end(log);
    }

    delete_target_map(map);
}