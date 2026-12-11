#include "platform/signals.h"
#include "platform/audio.h"
#include "platform/memory/std_allocator.h"

#include "components/pretty/string_printer.h"

#include "pico/values/ctypes.h"
#include "pico/codegen/codegen.h"
#include "pico/stdlib/platform/submodules.h"
#include "pico/stdlib/core/kernel.h"

static AudioStatus relic_init_audio_system() {
    Allocator* a = get_std_allocator();
    return init_audio_system(a);
}

static void build_init_audio_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0,
                                 mk_result_ctype(pia, (CType){.sort = CSVoid},
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(relic_init_audio_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_teardown_audio_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0, (CType){.sort = CSVoid});

    convert_c_fn(teardown_audio_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static AudioDevicesResult relic_get_audio_devices(PiAllocator* pia) {
    Allocator a = convert_to_callocator(pia);
    return get_audio_devices(&a);
}

static void build_get_audio_devices_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "allocator", mk_allocator_ctype(pia),
                                 mk_result_ctype(pia, mk_slice_ctype(pia),
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(relic_get_audio_devices, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_refine_audio_space_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType device = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                            "out", mk_primint_ctype((CPrimInt){CInt, Unsigned})));
    CType range = mk_struct_ctype(pia, 2,
                                  "min", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "max", mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType space = mk_struct_ctype(pia, 5,
                                  "formats", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate", range,
                                  "channels", range,
                                  "period_frames", range,
                                  "buffer_frames", range);
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "device", device,
                                 "constraint", space,
                                 mk_result_ctype(pia, space,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(refine_audio_space, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_istream_open_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType device = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                            "out", mk_primint_ctype((CPrimInt){CInt, Unsigned})));
    CType range = mk_struct_ctype(pia, 2,
                                  "min", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "max", mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType space = mk_struct_ctype(pia, 5,
                                  "formats", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate", range,
                                  "channels", range,
                                  "period_frames", range,
                                  "buffer_frames", range);
    CType config = mk_struct_ctype(pia, 6,
                                  "formats",       mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate",   mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "channels",      mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "period_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "buffer_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "ring_frames",   mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType stream_open = mk_struct_ctype(pia, 2,
                                        "stream", mk_voidptr_ctype(pia),
                                        "config", config);
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "device", device,
                                 "space",  space,
                                 "config", config,
                                 mk_result_ctype(pia, stream_open,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_istream_open, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_ostream_open_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType device = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                            "out", mk_primint_ctype((CPrimInt){CInt, Unsigned})));
    CType range = mk_struct_ctype(pia, 2,
                                  "min", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "max", mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType space = mk_struct_ctype(pia, 5,
                                  "formats", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate", range,
                                  "channels", range,
                                  "period_frames", range,
                                  "buffer_frames", range);
    CType config = mk_struct_ctype(pia, 6,
                                  "formats",       mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate",   mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "channels",      mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "period_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "buffer_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "ring_frames",   mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType stream_open = mk_struct_ctype(pia, 2,
                                        "stream", mk_voidptr_ctype(pia),
                                        "config", config);
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "device", device,
                                 "space",  space,
                                 "config", config,
                                 mk_result_ctype(pia, stream_open,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_ostream_open, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_poll_audio_stream_events_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType stream = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_voidptr_ctype(pia),
                                                            "out", mk_voidptr_ctype(pia)));
    CType config = mk_struct_ctype(pia, 6,
                                  "formats",       mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                  "sample_rate",   mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "channels",      mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "period_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "buffer_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                  "ring_frames",   mk_primint_ctype((CPrimInt){CInt, Unsigned}));
    CType xruns = mk_struct_ctype(pia, 4,
                                  "underrun_events", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "underrun_frames", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_events",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_frames",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}));
    CType events = mk_struct_ctype(pia, 3,
                                   "xruns", xruns,
                                   "flags", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "new_config", mk_option_ctype(pia, config));
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "stream", stream,
                                 mk_result_ctype(pia, events,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(poll_audio_stream_events, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_stream_timing_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType stream = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_voidptr_ctype(pia),
                                                            "out", mk_voidptr_ctype(pia)));
    CType timing = mk_struct_ctype(pia, 5,
                                   "bus_ns",         mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                   "sample_counter", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                   "delay_frames",   mk_primint_ctype((CPrimInt){CLongLong, Signed}),
                                   "sample_rate",    mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                   "bus_exact",      mk_primint_ctype((CPrimInt){CChar, Unsigned}));
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "stream", stream,
                                 mk_result_ctype(pia, timing,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(poll_audio_stream_events, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_stream_wait_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType stream = mk_struct_ctype(pia, 2,
                                   "direction", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                   "device", mk_union_ctype(pia, 2, 
                                                            "in", mk_voidptr_ctype(pia),
                                                            "out", mk_voidptr_ctype(pia)));
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "stream", stream,
                                 "min_frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "timeout_ns", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_result_ctype(pia,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_stream_wait, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_write_avail_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "stream", mk_voidptr_ctype(pia),
                                 mk_result_ctype(pia,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_write_avail, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_begin_write_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType xruns = mk_struct_ctype(pia, 4,
                                  "underrun_events", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "underrun_frames", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_events",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_frames",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}));
    CType data = mk_struct_ctype(pia, 2,
                                 "format",  mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 "samples", mk_union_ctype(pia, 3, 
                                                           "f32", mk_voidptr_ctype(pia),
                                                           "i16", mk_voidptr_ctype(pia),
                                                           "i32", mk_voidptr_ctype(pia)));
    CType span = mk_struct_ctype(pia, 4,
                                 "frame_count", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "channels", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "xruns", xruns,
                                 "samples", data);
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "stream", mk_voidptr_ctype(pia),
                                 "frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 mk_option_ctype(pia, span));

    convert_c_fn(audio_begin_write, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_commit_write_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "stream", mk_voidptr_ctype(pia),
                                 "frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 mk_result_ctype(pia, (CType){.sort = CSVoid}, mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_commit_write, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_read_avail_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "stream", mk_voidptr_ctype(pia),
                                 mk_result_ctype(pia,
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                                 mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_read_avail, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_begin_read_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType xruns = mk_struct_ctype(pia, 4,
                                  "underrun_events", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "underrun_frames", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_events",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                  "overrun_frames",  mk_primint_ctype((CPrimInt){CLongLong, Unsigned}));
    CType data = mk_struct_ctype(pia, 2,
                                 "format",  mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 "samples", mk_union_ctype(pia, 3, 
                                                           "f32", mk_voidptr_ctype(pia),
                                                           "i16", mk_voidptr_ctype(pia),
                                                           "i32", mk_voidptr_ctype(pia)));
    CType span = mk_struct_ctype(pia, 4,
                                 "frame_count", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "channels", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "xruns", xruns,
                                 "samples", data);
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "stream", mk_voidptr_ctype(pia),
                                 "frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 mk_option_ctype(pia, span));

    convert_c_fn(audio_begin_read, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_audio_commit_read_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "stream", mk_voidptr_ctype(pia),
                                 "frames", mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 mk_result_ctype(pia, (CType){.sort = CSVoid}, mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(audio_commit_read, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void add_audio_module(Assembler *ass, Module *platform, RegionAllocator* region) {
    Allocator ra = ra_to_gpa(region);
    PiAllocator pico_region = convert_to_pallocator(&ra);
    PiAllocator* pia = &pico_region;

    Imports imports = (Imports) {
        .clauses = mk_import_clause_array(0, &ra),
    };
    ReExports re_exports = (ReExports) {
        .clauses = mk_import_clause_array(0, &ra),
    };
    Exports exports = (Exports) {
        .export_all = true,
        .clauses = mk_export_clause_array(0, &ra),
    };
    ModuleHeader header = (ModuleHeader) {
        .name = string_to_name(mv_string("audio")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* module = mk_module(header, get_package(platform), platform);
    Name name;

    ModuleEntry* e;
    PiType type;
    PiType* typep;
    ErrorPoint point;
    if (catch_error(point)) {
        panic(doc_to_str(point.error_message, 120, &ra));
    }

    Segments prepped;
    Segments fn_segments = {.data = mk_u8_array(0, &ra),};
    Segments null_segments = (Segments) {
        .code = mk_u8_array(0, &ra),
        .data = mk_u8_array(0, &ra),
    };

    /*
     * ====================================
     *   Errors and System Lifecycle
     * ====================================
     */

    typep = mk_named_type(pia, "AudioError",
                          mk_sz_enum_type(pia, 32, 8,
                                         "unavailable", 0,
                                         "no-device", 0,
                                         "invalid-config", 0,
                                         "link-incompatible", 0,
                                         "device-lost", 0,
                                         "state", 0,
                                         "no-mem", 0,
                                         "os", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioError"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_error_ty = e->value;

    typep = mk_named_type(pia, "AudioStatus",
                          mk_type_app(pia, get_result_type(), mk_prim_type(pia, Unit), audio_error_ty));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioStatus"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_status_ty = e->value;

    typep = mk_proc_type(pia, 0, audio_status_ty);
    build_init_audio_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("init"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 0, mk_prim_type(pia, Unit));
    build_teardown_audio_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("deinit"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    /*
     * ====================================
     *   List, Configure and Open Devices
     * ====================================
     */

    typep = mk_opaque_type(pia, "AudioInputDevice", module, mk_prim_type(pia, UInt_32));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioInputDevice"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* input_device_ty = e->value;

    typep = mk_opaque_type(pia, "AudioOutputDevice", module, mk_prim_type(pia, UInt_32));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioOutputDevice"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* output_device_ty = e->value;

    typep = mk_named_type(pia, "AudioDevice",
                          mk_sz_enum_type(pia, 8, 2,
                                          "input", 1, input_device_ty,
                                          "output", 1, output_device_ty));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioDevice"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_device_ty = e->value;

    typep = mk_named_type(pia, "AudioFormatMask",
                          mk_sz_flags_type(pia, 8, 3, "f32", "i16", "i32"));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioFormatMask"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_format_mask_ty = e->value;

    typep = mk_named_type(pia, "AudioRange",
                          mk_struct_type(pia, 2,
                                         "min", mk_prim_type(pia, UInt_32),
                                         "max", mk_prim_type(pia, UInt_32)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioRange"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_range_ty = e->value;

    typep = mk_named_type(pia, "AudioConfigSpace",
                          mk_struct_type(pia, 5,
                                         "formats",       audio_format_mask_ty,
                                         "sample_range",  audio_range_ty,
                                         "channels",      audio_range_ty,
                                         "period_frames", audio_range_ty,
                                         "buffer_farmes", audio_range_ty));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioConfigSpace"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_space_ty = e->value;

    type = *audio_space_ty;
    name = string_to_name(mv_string("unconstrained-space"));
    add_def(module, name, type, &unconstrained_space, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    typep = mk_named_type(pia, "AudioFormat",
                          mk_sz_enum_type(pia, 8, 3,
                                          "f32", 0,
                                          "i16", 0,
                                          "i32", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioFormat"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_format_ty = e->value;

    typep = mk_named_type(pia, "AudioConfig",
                          mk_struct_type(pia, 6,
                                         "format",        audio_format_ty,
                                         "sample-rate",   mk_prim_type(pia, UInt_32),
                                         "channels",      mk_prim_type(pia, UInt_32),
                                         "period-frames", mk_prim_type(pia, UInt_32),
                                         "buffer-farmes", mk_prim_type(pia, UInt_32),
                                         "ring-farmes",   mk_prim_type(pia, UInt_32)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioConfig"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_config_ty = e->value;

    typep = mk_proc_type(pia, 1,
                         get_allocator_type(),
                         mk_type_app(pia, get_result_type(), 
                                     mk_type_app(pia, get_slice_type(), audio_device_ty),
                                     audio_error_ty));
    build_get_audio_devices_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("get-audio-devices"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         audio_device_ty,
                         audio_space_ty,
                         mk_type_app(pia, get_result_type(), audio_space_ty, audio_error_ty));
    build_refine_audio_space_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("refine-audio-space"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    /*
     * ====================================
     *   Audio Stream lifecycle
     * ====================================
     */

    typep = mk_opaque_type(pia, "AudioIStream", module, mk_prim_type(pia, Address));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioIStream"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_istream_ty = e->value;

    typep = mk_opaque_type(pia, "AudioOStream", module, mk_prim_type(pia, Address));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioOStream"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_ostream_ty = e->value;

    typep = mk_sz_enum_type(pia, 8, 2,
                            "istream", 1, audio_istream_ty,
                            "ostream", 1, audio_ostream_ty);
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioStream"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_stream_ty = e->value;

    typep = mk_proc_type(pia, 3,
                         audio_device_ty,
                         audio_space_ty,
                         audio_config_ty,
                         mk_type_app(pia, 
                                     get_result_type(), 
                                     mk_struct_type(pia, 2,
                                                    "stream", audio_istream_ty,
                                                    "config", audio_config_ty),
                                     audio_error_ty));
    build_audio_istream_open_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("open-istream"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 3,
                         audio_device_ty,
                         audio_space_ty,
                         audio_config_ty,
                         mk_type_app(pia, 
                                     get_result_type(), 
                                     mk_struct_type(pia, 2,
                                                    "stream", audio_ostream_ty,
                                                    "config", audio_config_ty),
                                     audio_error_ty));
    build_audio_ostream_open_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("open-ostream"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    /*
     * ====================================
     *   Audio Stream Processing
     * ====================================
     */

    typep = mk_named_type(pia, "EventFlags",
                          mk_sz_flags_type(pia, 8, 3, "route-changed", "interrupted", "resumed"));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("EventFlags"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_event_flags_ty = e->value;

    typep = mk_named_type(pia, "XRuns",
                          mk_struct_type(pia, 4, 
                                         "underrun-events", mk_prim_type(pia, UInt_64),
                                         "underrun-frames", mk_prim_type(pia, UInt_64),  
                                         "overrun-events",  mk_prim_type(pia, UInt_64),
                                         "overrun-frames",  mk_prim_type(pia, UInt_64)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("XRuns"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_xruns_ty = e->value;

    typep = mk_named_type(pia, "Events",
                          mk_struct_type(pia, 3, 
                                         "xruns", audio_xruns_ty,
                                         "flags", audio_event_flags_ty,  
                                         "new-config", mk_type_app(pia, get_maybe_type(), audio_config_ty)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Events"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_events_ty = e->value;

    typep = mk_proc_type(pia, 1,
                         audio_stream_ty,
                         mk_type_app(pia, 
                                     get_result_type(), 
                                     audio_events_ty,
                                     audio_error_ty));
    build_poll_audio_stream_events_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("poll-events"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_named_type(pia, "AudioTiming",
                          mk_struct_type(pia, 5, 
                                         "bus-ns", mk_prim_type(pia, UInt_64),
                                         "sample-counter", mk_prim_type(pia, UInt_64),  
                                         "delay-frames",  mk_prim_type(pia, Int_64),
                                         "sample-rate",  mk_prim_type(pia, UInt_32),
                                         "bus-exact",  mk_prim_type(pia, Bool)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("AudioTiming"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_timing_ty = e->value;

    typep = mk_proc_type(pia, 1,
                         audio_stream_ty,
                         mk_type_app(pia, get_result_type(), audio_timing_ty, audio_error_ty));
    build_audio_stream_timing_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("timing"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_named_type(pia, "WriteSpan",
                          mk_struct_type(pia, 4, 
                                         "frame-count", mk_prim_type(pia, UInt_32),
                                         "channels", mk_prim_type(pia, UInt_32),
                                         "xruns", audio_xruns_ty,
                                         "samples", mk_sz_enum_type(pia, 8, 3,
                                                                 "f32", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Float_32)),
                                                                 "i16", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Int_16)),
                                                                 "i32", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Int_32)))));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("WriteSpan"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_write_span_ty = e->value;
    typep = mk_named_type(pia, "ReadSpan",
                          mk_struct_type(pia, 4, 
                                         "frame-count", mk_prim_type(pia, UInt_32),
                                         "channels", mk_prim_type(pia, UInt_32),
                                         "xruns", audio_xruns_ty,
                                         "samples", mk_sz_enum_type(pia, 8, 3,
                                                                 "f32", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Float_32)),
                                                                 "i16", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Int_16)),
                                                                 "i32", 1, mk_type_app(pia, get_ptr_type(), mk_prim_type(pia, Int_32)))));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("ReadSpan"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* audio_read_span_ty = e->value;


    typep = mk_proc_type(pia, 3,
                         audio_stream_ty,
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, UInt_64),
                         mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), audio_error_ty));
    build_audio_stream_wait_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("wait"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1,
                         audio_ostream_ty,
                         mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), audio_error_ty));
    build_audio_write_avail_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("available-write-frames"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         audio_ostream_ty,
                         mk_prim_type(pia, UInt_32),
                         mk_type_app(pia, get_maybe_type(), audio_write_span_ty));
    build_audio_begin_write_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("begin-write"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         audio_istream_ty,
                         mk_prim_type(pia, UInt_32),
                         audio_status_ty);
    build_audio_commit_write_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("commit-write"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1,
                         audio_istream_ty,
                         mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), audio_error_ty));
    build_audio_read_avail_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("available-read-frames"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         audio_istream_ty,
                         mk_prim_type(pia, UInt_32),
                         mk_type_app(pia, get_maybe_type(), audio_read_span_ty));
    build_audio_begin_read_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("begin-read"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         audio_istream_ty,
                         mk_prim_type(pia, UInt_32),
                         audio_status_ty);
    build_audio_commit_read_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("commit-read"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);
}
