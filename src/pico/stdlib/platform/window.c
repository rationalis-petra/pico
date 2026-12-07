#include "platform/signals.h"
#include "platform/window/window.h"
#include "platform/memory/std_allocator.h"

#include "components/pretty/string_printer.h"

#include "pico/data/client/allocator.h"
#include "pico/values/ctypes.h"
#include "pico/codegen/codegen.h"
#include "pico/stdlib/core/kernel.h"
#include "pico/stdlib/platform/submodules.h"

#ifdef WINDOW_SYSTEM

static PiType* window_ty;
PiType* get_window_ty() { return window_ty; };
static PiType* window_message_ty;
static PiType* pixel_ty;
static PiType* framebuffer_ty;
static PiType* keystate_ty;
static PiType* keymap_ty;
static PiType* raw_key_ty;
static PiType* key_ty;
static PiType* cursor_mode_ty;

static void relic_set_cursor_mode(PlWindow* window, uint32_t mode) {
    if (mode <= WindowCursorCaptured) {
        pl_set_cursor_mode(window, (WindowCursorMode)mode);
    }
}

Result_t relic_init_window_system() {
    Allocator* stdalloc = get_std_allocator();
    return pl_init_window_system(stdalloc) ? Err : Ok;
}

void build_init_window_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0, mk_result_ctype(pia, (CType){.sort = CSVoid}, (CType){.sort = CSVoid}));

    convert_c_fn(relic_init_window_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void build_deinit_window_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0, (CType){.sort = CSVoid});

    convert_c_fn(pl_teardown_window_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void build_create_window_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 3, "name", mk_string_ctype(pia),
                                       "width", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unspecified}),
                                       "height", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unspecified}),
                                    mk_voidptr_ctype(pia));

    convert_c_fn(pl_create_window, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void build_destroy_window_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1, "window", mk_voidptr_ctype(pia), (CType){.sort = CSVoid});

    convert_c_fn(pl_destroy_window, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void build_window_should_close_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1, "window", mk_voidptr_ctype(pia),
                                 mk_primint_ctype((CPrimInt){.prim = CChar, .is_signed = Unsigned}));

    convert_c_fn(pl_window_should_close, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

WinMessageSlice relic_poll_events(PlWindow* window) {
    PiAllocator pia = get_std_current_allocator();
    Allocator a = convert_to_callocator(&pia);
    return pl_poll_events(window, &a);
}

void build_poll_events_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1, "window", mk_voidptr_ctype(pia), mk_slice_ctype(pia));

    convert_c_fn(relic_poll_events, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_acquire_framebuffer_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType px_slice = mk_struct_ctype(pia, 2,
                                     "data", mk_voidptr_ctype(pia),
                                     "memsize", mk_primint_ctype((CPrimInt){.prim = CLongLong, .is_signed = Unsigned}));
    CType fb = mk_struct_ctype(pia, 4,
                               "pixels", px_slice,
                               "width", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "height", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "stride", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}));
    CType fbo = mk_struct_ctype(pia, 2,
                               "type", mk_primint_ctype((CPrimInt){.prim = CLongLong, .is_signed = Unsigned}),
                               "framebuffer", fb);
    CType fn_ctype = mk_fn_ctype(pia, 1, "window", mk_voidptr_ctype(pia),
                                 fbo);

    convert_c_fn(acquire_framebuffer, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_present_framebuffer_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType px_slice = mk_struct_ctype(pia, 2,
                                     "data", mk_voidptr_ctype(pia),
                                     "memsize", mk_primint_ctype((CPrimInt){.prim = CLongLong, .is_signed = Unsigned}));
    CType fb = mk_struct_ctype(pia, 4,
                               "pixels", px_slice,
                               "width", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "height", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "stride", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}));
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "framebuffer", fb,
                                 "window", mk_voidptr_ctype(pia),
                                 (CType){.sort = CSVoid});

    convert_c_fn(present_framebuffer, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}
           
void build_create_keystate_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1, "keymap", mk_voidptr_ctype(pia), mk_voidptr_ctype(pia));

    convert_c_fn(create_keyboard_state, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_destroy_keystate_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
  CType fn_ctype = mk_fn_ctype(pia, 1, "keystate",
                               mk_voidptr_ctype(pia),
                               (CType){.sort = CSVoid});

    convert_c_fn(destroy_keyboard_state, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_update_keystate_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
  CType fn_ctype = mk_fn_ctype(pia, 4,
                               "key", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "modifiers", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "pressed", mk_primint_ctype((CPrimInt){.prim = CChar, .is_signed = Unsigned}),
                               "keystate", mk_voidptr_ctype(pia),
                               (CType){.sort = CSVoid});

    convert_c_fn(update_keystate_key, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_update_keystate_mod_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
  CType fn_ctype = mk_fn_ctype(pia, 5,
                               "pressed", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "latched", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "locked", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "group", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "keystate", mk_voidptr_ctype(pia),
                               (CType){.sort = CSVoid});

    convert_c_fn(update_keystate_modifiers, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void build_get_key_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
  CType fn_ctype = mk_fn_ctype(pia, 2,
                               "key", mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}),
                               "keystate", mk_voidptr_ctype(pia),
                               mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned}));

    convert_c_fn(get_key, &fn_ctype, type, ass, a, point);

    delete_c_type(fn_ctype, pia);
}

void add_window_module(Assembler *ass, Module *platform, RegionAllocator* region) {
    Allocator ra = ra_to_gpa(region);
    PiAllocator pico_allocator = convert_to_pallocator(&ra);
    PiAllocator* pia = &pico_allocator;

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
        .name = string_to_name(mv_string("window")),
        .imports = imports,
        .re_exports = re_exports,
        .exports = exports,
    };
    Module* module = mk_module(header, get_package(platform), platform);
    delete_module_header(header);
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

    // The window type is simple an opaque pointer (address)
    typep = mk_opaque_type(pia, "Window", module, mk_prim_type(pia, Address));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Window"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    window_ty = e->value;

    typep = mk_opaque_type(pia, "KeyMap", module, mk_prim_type(pia, Address));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("KeyMap"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    keymap_ty = e->value;

    typep = mk_opaque_type(pia, "KeyState", module, mk_prim_type(pia, Address));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("KeyState"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    keystate_ty = e->value;

    // Message Type
    typep = mk_named_type(
        pia, "RawKey",
        mk_sz_enum_type(
            pia, 32, 77, "a", 0, "b", 0, "c", 0, "d", 0, "e", 0, "f", 0, "g", 0,
            "h", 0, "i", 0, "j", 0, "k", 0, "l", 0, "m", 0, "n", 0, "o", 0, "p",
            0, "q", 0, "r", 0, "s", 0, "t", 0, "u", 0, "v", 0, "w", 0, "x", 0,
            "y", 0, "z", 0,

            "one", 0, "two", 0, "three", 0, "four", 0, "five", 0, "six", 0,
            "seven", 0, "eight", 0, "nine", 0, "zero", 0,

            "exclamation", 0, "at", 0, "hash", 0, "dollar", 0, "percent", 0,
            "caret", 0, "ampersand", 0, "asterisk", 0, "lparen", 0, "rparen", 0,
            "minus", 0, "plus", 0, "divide", 0,

            "lbrace", 0, "rbrace", 0, "colon", 0, "semicolon", 0, "comma", 0,
            "dot", 0, "query", 0,

            "space", 0, "enter", 0, "tab", 0,

            "capslock", 0, "numlock", 0, "lshift", 0, "rshift", 0, "lctrl", 0,
            "rctrl", 0, "lalt", 0, "ralt", 0, "lmeta", 0, "rmeta", 0,

            "esc", 0, "pgup", 0, "pgdown", 0, "home", 0, "end", 0, "insert",
            0, "delete", 0, "backspace", 0));

    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("RawKey"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    raw_key_ty = e->value;

    typep = mk_named_type(pia, "CursorMode",
        mk_sz_enum_type(pia, 32, 3,
                        "normal", 0,
                        "confined", 0,
                        "captured", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("CursorMode"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    cursor_mode_ty = e->value;


    typep = mk_named_type(pia, "Key", mk_sz_enum_type(
        pia, 32, 86, "a", 0, "b", 0, "c", 0, "d", 0, "e", 0, "f", 0, "g", 0, "h", 0,
        "i", 0, "j", 0, "k", 0, "l", 0, "m", 0, "n", 0, "o", 0, "p", 0, "q", 0,
        "r", 0, "s", 0, "t", 0, "u", 0, "v", 0, "w", 0, "x", 0, "y", 0, "z", 0,

        "A", 0, "B", 0, "C", 0, "D", 0, "E", 0, "F", 0, "G", 0, "H", 0,
        "I", 0, "J", 0, "K", 0, "L", 0, "M", 0, "N", 0, "O", 0, "P", 0, "Q", 0,
        "R", 0, "S", 0, "T", 0, "U", 0, "V", 0, "W", 0, "X", 0, "Y", 0, "Z", 0,

        "one", 0, "two", 0, "three", 0, "four", 0, "five", 0, "six", 0, "seven",
        0, "eight", 0, "nine", 0, "zero", 0,

        "exclamation", 0, "at", 0, "hash",
        0, "dollar", 0, "percent", 0, "caret", 0, "ampersand", 0, "asterisk", 0,
        "lparen", 0, "rparen", 0, "minus", 0, "plus", 0, "divide", 0,

        "rbrace", 0, "lbrace", 0, "colon", 0, "semicolon", 0, "comma", 0, "dot", 
        0, "query", 0,

        "space", 0, "shift", 0, "enter", 0, "backspace", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Key"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    key_ty = e->value;


    typep = mk_named_type(pia, "WindowMessage",
        mk_enum_type(pia, 7,
                     "resize", 2, mk_prim_type(pia, UInt_32), mk_prim_type(pia, UInt_32),
                     "key-event", 3, raw_key_ty, mk_prim_type(pia, UInt_32), mk_prim_type(pia, Bool),
                     "modifier-key-event", 4, mk_prim_type(pia, UInt_32), mk_prim_type(pia, UInt_32), mk_prim_type(pia, UInt_32), mk_prim_type(pia, UInt_32),
                     "keymap", 1, keymap_ty,
                     "pointer-move", 4, mk_prim_type(pia, Float_32), mk_prim_type(pia, Float_32), mk_prim_type(pia, Float_32), mk_prim_type(pia, Float_32),
                     "pointer-button", 2, mk_prim_type(pia, UInt_32), mk_prim_type(pia, Bool),
                     "pointer-delta", 2, mk_prim_type(pia, Float_32), mk_prim_type(pia, Float_32)));

    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("WindowMessage"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    window_message_ty = e->value;

    typep = mk_proc_type(pia, 0, mk_type_app(pia, get_result_type(), mk_prim_type(pia, Unit), mk_prim_type(pia, Unit)));
    build_init_window_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("init"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2,
                         copy_pi_type_p(window_ty, pia),
                         copy_pi_type_p(cursor_mode_ty, pia),
                         mk_prim_type(pia, Unit));
    CType mode_ctype = mk_primint_ctype((CPrimInt){.prim = CInt, .is_signed = Unsigned});
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "window", mk_voidptr_ctype(pia),
                                 "mode", mode_ctype,
                                 (CType){.sort = CSVoid});
    convert_c_fn(relic_set_cursor_mode, &fn_ctype, typep, ass, &ra, &point);
    delete_c_type(fn_ctype, pia);
    name = string_to_name(mv_string("set-cursor-mode"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 0, mk_prim_type(pia, Unit));
    build_deinit_window_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("de-init"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 3, mk_string_type(pia), mk_prim_type(pia, Int_32), mk_prim_type(pia, Int_32), copy_pi_type_p(window_ty, pia));
    build_create_window_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("create-window"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, copy_pi_type_p(window_ty, pia), mk_prim_type(pia, Unit));
    build_destroy_window_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("destroy-window"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, copy_pi_type_p(window_ty, pia), mk_prim_type(pia, Bool));
    build_window_should_close_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("should-close"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1,  copy_pi_type_p(window_ty, pia), mk_type_app(pia, get_slice_type(), window_message_ty));
    build_poll_events_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("poll-events"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_named_type(pia, "Pixel",
        mk_struct_type(pia, 4,
                     "b", mk_prim_type(pia, UInt_8), 
                     "g", mk_prim_type(pia, UInt_8),
                     "r", mk_prim_type(pia, UInt_8),
                     "a", mk_prim_type(pia, UInt_8)));

    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Pixel"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    pixel_ty = e->value;

    typep = mk_named_type(pia, "FrameBuffer",
        mk_struct_type(pia, 4,
                     "pixels", mk_type_app(pia, get_slice_type(), pixel_ty), 
                     "width", mk_prim_type(pia, UInt_32),
                     "height", mk_prim_type(pia, UInt_32),
                     "stride", mk_prim_type(pia, UInt_32)));

    name = string_to_name(mv_string("FrameBuffer"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    framebuffer_ty = e->value;

    typep = mk_proc_type(pia, 1,  copy_pi_type_p(window_ty, pia), mk_type_app(pia, get_maybe_type(), framebuffer_ty));
    build_acquire_framebuffer_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("acquire-framebuffer"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, framebuffer_ty, window_ty, mk_prim_type(pia, Unit));
    build_present_framebuffer_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("present-framebuffer"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, keymap_ty, keystate_ty);
    build_create_keystate_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("create-keystate"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, keystate_ty, mk_prim_type(pia, Unit));
    build_destroy_keystate_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("destroy-keystate"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4,
                         raw_key_ty,
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, Bool),
                         keystate_ty,
                         mk_prim_type(pia, Unit));
    build_update_keystate_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("update-keystate"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 5,
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, UInt_32),
                         keystate_ty,
                         mk_prim_type(pia, Unit));
    build_update_keystate_mod_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("update-keystate-modifier"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, raw_key_ty, keystate_ty, key_ty);
    build_get_key_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("get-key"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    sdelete_u8_array(fn_segments.data);
    sdelete_u8_array(null_segments.data);
    sdelete_u8_array(null_segments.code);
}

#endif
