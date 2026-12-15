#include "pico/stdlib/platform/submodules.h"

#include "test_pico/helper.h"

void run_pico_stdlib_data_ptr_tests(TestLog *log, Module* module, Environment* env, Target target, RegionAllocator* region) {
    TestContext context = (TestContext) {
        .env = env,
        .region = region,
        .log = log,
        .target = target,
    };
    //Allocator ra = ra_to_gpa(region);
    //PiAllocator pregion = convert_to_pallocator(&ra);

    if (suite_setup(log)) {
        RUN("(def ptr-1 (pointer.new {I64} 0))");
        RUN("(def ptr-sct (pointer.new {(Struct [.x I64] [.y I64])} (struct [.x 0] [.y 0])))");
    }
    if (test_start(log, mv_string("ptr-get-eq-set"))) {
        int64_t expected = 7;
        TEST_EQ("(seq (pointer.set ptr-1 7) (pointer.get ptr-1))");
    }

    if (test_start(log, mv_string("ptr-zoom"))) {
        int64_t expected = -3;
        TEST_EQ("(seq (pointer.set ptr-sct (struct [.x 12] [.y -3])) (pointer.get (pointer.zoom y ptr-sct)))");
    }

    // Free the data associated with the lists generated durin the test
    if (suite_teardown(log)) {
        RUN("(pointer.de-init ptr-1)");
        RUN("(pointer.de-init ptr-sct)");
    }
}
