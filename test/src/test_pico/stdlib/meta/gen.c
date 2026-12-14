#include "test_pico/helper.h"

void run_pico_stdlib_meta_gen_tests(TestLog *log, Module* module, Environment* env, Target target, RegionAllocator* region) {
    TestContext context = (TestContext) {
        .env = env,
        .region = region,
        .log = log,
        .target = target,
    };
    Allocator a = ra_to_gpa(region);
    PiAllocator pia = convert_to_pallocator(&a);

    // -----------------------------------------------------
    // 
    //      Macros
    // 
    // -----------------------------------------------------

    if (test_start(log, mv_string("macro-id"))) {
        // We write it like this to avoid relying on the list module.
        // The list module is tested independently.
        RUN("(def ID macro proc [x] (:ok (list.elt 1 x)))");

        int64_t expected = 177;
        TEST_EQ("(ID 177)");
    }

    if (test_start(log, mv_string("type-of"))) {
        PiType* expected =
            mk_struct_type(&pia, 2, 
                           "x", mk_prim_type(&pia, UInt_64),
                           "y", mk_prim_type(&pia, Int_64));
        TEST_EQ("(gen.type-of (struct (Struct [.x U64] [.y I64]) [.x 3] [.y 0]))");
    }

    if (test_start(log, mv_string("type-field"))) {
        PiType* expected = mk_prim_type(&pia, Int_64);
        TEST_EQ("(gen.type-field y (Struct [.x U64] [.y I64]))");
    }
}
