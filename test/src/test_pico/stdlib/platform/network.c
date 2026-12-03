#include "pico/stdlib/platform/submodules.h"

#include "test_pico/helper.h"

void run_pico_stdlib_platform_network_tests(TestLog *log, Module* module, Environment* env, Target target, RegionAllocator* region) {
    TestContext context = (TestContext) {
        .env = env,
        .region = region,
        .log = log,
        .target = target,
    };
    //Allocator ra = ra_to_gpa(region);
    //PiAllocator pregion = convert_to_pallocator(&ra);

    if (suite_setup(log)) {
        RUN("(network.init)");
    }

    // Free the data associated with the lists generated durin the test
    if (suite_teardown(log)) {
        RUN("(network.de-init)");
    }
}
