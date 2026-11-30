#include "platform/signals.h"
#include "platform/network/network.h"
#include "platform/memory/std_allocator.h"

#include "components/pretty/string_printer.h"

#include "pico/values/ctypes.h"
#include "pico/codegen/codegen.h"
#include "pico/stdlib/platform/submodules.h"
#include "pico/stdlib/core/kernel.h"

static CType mk_buffer_ctype(PiAllocator* pia) {
    return mk_struct_ctype(pia, 2,
                           "data", mk_voidptr_ctype(pia),
                           "len", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}));
}

static CType mk_net_address_ctype(PiAllocator* pia) {
    CType ipv4 = mk_array_ctype(pia, 4, mk_primint_ctype((CPrimInt){CChar, Unsigned}));
    CType ipv6 = mk_array_ctype(pia, 16, mk_primint_ctype((CPrimInt){CChar, Unsigned}));
    CType address = mk_struct_ctype(pia, 2,
                                    "family", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                    "address", mk_union_ctype(pia, 2, "ipv4", ipv4, "ipv6", ipv6));
    return mk_struct_ctype(pia, 2,
                           "port", mk_primint_ctype((CPrimInt){CShort, Unsigned}),
                           "address", address);
}

static CType mk_multicast_group_ctype(PiAllocator* pia) {
    return mk_struct_ctype(pia, 2,
                           "group", mk_net_address_ctype(pia),
                           "interface", mk_net_address_ctype(pia));
}

static CType mk_net_address_result_ctype(PiAllocator* pia) {
    return mk_result_ctype(pia, mk_net_address_ctype(pia), mk_primint_ctype((CPrimInt){CInt, Unsigned}));
}

static CType mk_net_status_ctype(PiAllocator* pia) {
    return mk_result_ctype(pia, (CType){.sort = CSVoid}, mk_primint_ctype((CPrimInt){CInt, Unsigned}));
}

static NetStatus relic_init_network_system() {
    Allocator* stdalloc = get_std_allocator();
    return init_network_system(stdalloc);
}

static void build_init_network_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0, mk_net_status_ctype(pia));

    convert_c_fn(relic_init_network_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_deinit_network_system_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 0, (CType){.sort = CSVoid});

    convert_c_fn(teardown_network_system, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_open_socket_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType opt_ctype = mk_struct_ctype(pia, 7,
                                      "reuse_addr", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                      "reuse_port", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                      "reuse_broadcast", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                      "tcp_nodelay", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                      "ipv6_only", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                      "recv_buf_bytes", mk_option_ctype(pia, mk_primint_ctype((CPrimInt){CInt, Unsigned})),
                                      "send_buf_bytes", mk_option_ctype(pia, mk_primint_ctype((CPrimInt){CInt, Unsigned})));
                              
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "family", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 "protocol", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 "options", opt_ctype,
                                 mk_result_ctype(pia, (CType){.sort = CSVoid}, mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(open_socket, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_close_socket_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(close_socket, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_bind_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "address", mk_net_address_ctype(pia),
                                 mk_net_status_ctype(pia));

    convert_c_fn(socket_bind, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_listen_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "backlog", mk_primint_ctype((CPrimInt){CInt, Signed}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(socket_listen, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_local_address_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_address_result_ctype(pia));

    convert_c_fn(socket_local_address, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_peer_address_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_address_result_ctype(pia));

    convert_c_fn(socket_peer_address, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_send_buffer_size_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_result_ctype(pia, mk_primint_ctype((CPrimInt){CInt, Unsigned}), mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(socket_send_buffer_size, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_socket_receive_buffer_size_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_result_ctype(pia, mk_primint_ctype((CPrimInt){CInt, Unsigned}), mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(socket_receive_buffer_size, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_query_mtu_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "dest", mk_net_address_ctype(pia),
                                 mk_result_ctype(pia, mk_primint_ctype((CPrimInt){CInt, Unsigned}), mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(query_mtu, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_multicast_join_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "group", mk_multicast_group_ctype(pia),
                                 mk_net_status_ctype(pia));

    convert_c_fn(multicast_join, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_multicast_leave_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "group", mk_multicast_group_ctype(pia),
                                 mk_net_status_ctype(pia));

    convert_c_fn(multicast_leave, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_multicast_set_hops_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "hops", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(multicast_set_hops, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_multicast_set_loopback_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "hops", mk_primint_ctype((CPrimInt){CChar, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(multicast_set_loopback, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_multicast_set_interface_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 2,
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "interface", mk_net_address_ctype(pia),
                                 mk_net_status_ctype(pia));

    convert_c_fn(multicast_set_interface, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_create_completion_ring_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType opts = mk_struct_ctype(pia, 1,
                             "queue_depth", mk_primint_ctype((CPrimInt){CInt, Unsigned}));

    CType fn_ctype = mk_fn_ctype(
        pia, 1, "opts", opts,
        mk_result_ctype(pia, mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                        mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(create_completion_ring, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_destroy_completion_ring_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "ring", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(destroy_completion_ring, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_flush_completion_ring_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 1,
                                 "ring", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(flush_completion_ring, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_accept_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_accept, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_connect_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 4,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "address", mk_net_address_ctype(pia),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_connect, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_send_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 4,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "buffer", mk_buffer_ctype(pia),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_send, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_receive_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 4,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "buffer", mk_buffer_ctype(pia),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_receive, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_send_to_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 5,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "buffer", mk_buffer_ctype(pia),
                                 "dest",   mk_net_address_ctype(pia),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_send_to, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_receive_from_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 4,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "buffer", mk_buffer_ctype(pia),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_receive_from, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_submit_cancel_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 3,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "socket", mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "data",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 mk_net_status_ctype(pia));

    convert_c_fn(submit_cancel, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

static void build_completion_ring_wait_fn(PiType* type, Assembler* ass, PiAllocator* pia, Allocator* a, ErrorPoint* point) {
    CType fn_ctype = mk_fn_ctype(pia, 4,
                                 "ring",   mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                 "buffer", mk_buffer_ctype(pia),
                                 "min_completions",   mk_primint_ctype((CPrimInt){CInt, Unsigned}),
                                 "timeout_ms",        mk_primint_ctype((CPrimInt){CInt, Signed}),
                                 mk_result_ctype(pia, mk_primint_ctype((CPrimInt){CLongLong, Unsigned}),
                                                            mk_primint_ctype((CPrimInt){CInt, Unsigned})));

    convert_c_fn(completion_ring_wait, &fn_ctype, type, ass, a, point); 

    delete_c_type(fn_ctype, pia);
}

void add_network_module(Assembler *ass, Module *platform, RegionAllocator* region) {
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
        .name = string_to_name(mv_string("network")),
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

    typep = mk_opaque_type(pia, "Socket", module, mk_prim_type(pia, UInt_64));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Socket"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* socket_ty = e->value;

    typep = mk_named_type(pia, "NetFamily",
                          mk_sz_enum_type(pia, 8, 2,
                                       "ipv4", 0,
                                       "ipv6", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("NetFamily"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* net_family_ty = e->value;

    typep = mk_named_type(pia, "NetProtocol",
                          mk_sz_enum_type(pia, 8, 2,
                                       "udp", 0,
                                       "tcp", 0));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("NetProtocol"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* net_protocol_ty = e->value;

    typep = mk_named_type(pia, "NetAddress",
                          mk_struct_type(pia, 2,
                                         "port", mk_prim_type(pia, UInt_16),
                                         "address", mk_sz_enum_type(pia, 8, 2,
                                                                    "ipv4", 1, mk_tile_type(pia, 1, 4, mk_prim_type(pia, UInt_8)),
                                                                    "ipv6", 1, mk_tile_type(pia, 1, 16, mk_prim_type(pia, UInt_8)))));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("NetAddress"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* net_address_ty = e->value;

    typep = mk_named_type(pia, "MulticastGroup",
                          mk_struct_type(pia, 2,
                                         "group", net_address_ty,
                                         "interface", net_address_ty));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("MulticastGroup"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* multicast_group_ty = e->value;

    typep = mk_named_type(pia, "SocketOptions",
                          mk_struct_type(pia, 7,
                                         "reuse-address",   mk_prim_type(pia, Bool),
                                         "reuse-port",      mk_prim_type(pia, Bool),
                                         "reuse-broadcast", mk_prim_type(pia, Bool),
                                         "tcp-nodelay",     mk_prim_type(pia, Bool),
                                         "ipv6-only",       mk_prim_type(pia, Bool),
                                         "receive-buffer-bytes", mk_type_app(pia, get_maybe_type(), mk_prim_type(pia, UInt_32)),
                                         "send-buffer-bytes",    mk_type_app(pia, get_maybe_type(), mk_prim_type(pia, UInt_32))));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("SocketOptions"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* socket_options_ty = e->value;

    /**
     * Compleation Ring Types
     */
    typep = mk_opaque_type(pia, "CompletionRing", module, mk_prim_type(pia, UInt_64));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("CompletionRing"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* ring_ty = e->value;

    typep = mk_opaque_type(pia, "Task", module, mk_prim_type(pia, UInt_64));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Task"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* task_ty = e->value;

    typep = mk_named_type(pia, "RingOptions",
                          mk_struct_type(pia, 1,
                                         "queue_depth",   mk_prim_type(pia, UInt_32)));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("RingOptions"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* ring_options_ty = e->value;

    /**
     * Error & Result Types
     */
    typep = mk_named_type(pia, "NetError",
                          mk_sz_enum_type(pia, 32, 19,
                                       "invalid-argument", 0,
                                       "unsupported", 0,
                                       "no-memory", 0,
                                       "queue-full", 0,
                                       "cancelled", 0,
                                       "connection-refused", 0,
                                       "connection-reset", 0,
                                       "connection-aborted", 0,
                                       "not-connected", 0,
                                       "already-connected", 0,
                                       "address-in-use", 0,
                                       "address-not-available", 0,
                                       "network-unreachable", 0,
                                       "host-unreachable", 0,
                                       "host-unreachable", 0,
                                       "timed-out", 0,
                                       "end-of-file", 0,
                                       "closed", 0,
                                       "os", 0));

    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("NetError"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* net_err_ty = e->value;

    typep = mk_type_app(pia, get_result_type(), mk_prim_type(pia, Unit), net_err_ty);
    name = string_to_name(mv_string("NetStatus"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* net_status_ty = e->value;

    PiType* comp_payload =
        mk_sz_enum_type(pia, 8, 7, 
                        "accept",        2, socket_ty, net_address_ty,
                        "send",          1, mk_prim_type(pia, UInt_64),
                        "receive",       1, mk_prim_type(pia, UInt_64),
                        "send_to",       1, mk_prim_type(pia, UInt_64),
                        "receive_from",  2, mk_prim_type(pia, UInt_64), net_address_ty,
                        "cancelled", 0,
                        "error", 1, net_err_ty);

    typep = mk_named_type(pia, "Completion",
                          mk_struct_type(pia, 3,
                                         "task",        task_ty,
                                         "user_data",   mk_prim_type(pia, UInt_64),
                                         "result", comp_payload));
    type = (PiType) {.sort = TType};
    name = string_to_name(mv_string("Completion"));
    add_def(module, name, type, &typep, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);
    PiType* completion_ty = e->value;

    /** Constants */
    uint64_t val = 20;
    type = (PiType) {.sort = TPrim, .prim = UInt_64};
    name = string_to_name(mv_string("ipv4-header-size"));
    add_def(module, name, type, &val, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    val = 40;
    type = (PiType) {.sort = TPrim, .prim = UInt_64};
    name = string_to_name(mv_string("ipv6-base-header-size"));
    add_def(module, name, type, &val, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    val = 8;
    type = (PiType) {.sort = TPrim, .prim = UInt_64};
    name = string_to_name(mv_string("udp-header-size"));
    add_def(module, name, type, &val, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    val = 20;
    type = (PiType) {.sort = TPrim, .prim = UInt_64};
    name = string_to_name(mv_string("tcp-min-header-size"));
    add_def(module, name, type, &val, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    val = 60;
    type = (PiType) {.sort = TPrim, .prim = UInt_64};
    name = string_to_name(mv_string("tcp-max-header-size"));
    add_def(module, name, type, &val, null_segments, NULL);
    clear_assembler(ass);
    e = get_def_internal(name, module);

    /** Procedures */
    typep = mk_proc_type(pia, 0, net_status_ty);
    build_init_network_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("init"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 0, mk_prim_type(pia, Unit));
    build_deinit_network_system_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("de-init"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 3,
                         net_family_ty,
                         net_protocol_ty,
                         socket_options_ty,
                         mk_type_app(pia, get_result_type(), mk_prim_type(pia, Unit), net_err_ty));
    build_open_socket_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("open-socket"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, socket_ty, net_status_ty);
    build_close_socket_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("close-socket"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, net_address_ty, net_status_ty);
    build_socket_bind_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-bind"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, mk_prim_type(pia, Int_32), net_status_ty);
    build_socket_listen_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-listen"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, socket_ty, mk_type_app(pia, get_result_type(), net_address_ty, net_err_ty));
    build_socket_local_address_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-local-address"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, socket_ty, mk_type_app(pia, get_result_type(), net_address_ty, net_err_ty));
    build_socket_peer_address_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-peer-address"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, socket_ty, mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), net_err_ty));
    build_socket_send_buffer_size_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-send-buffer-size"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, socket_ty, mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), net_err_ty));
    build_socket_receive_buffer_size_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("socket-receive-buffer-size"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, net_address_ty, mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_32), net_err_ty));
    build_query_mtu_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("query-mtu"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, multicast_group_ty, net_status_ty);
    build_multicast_join_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("multicast-join"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, multicast_group_ty, net_status_ty);
    build_multicast_leave_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("multicast-leave"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, mk_prim_type(pia, UInt_8), net_status_ty);
    build_multicast_set_hops_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("multicast-set-hops"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, mk_prim_type(pia, Bool), net_status_ty);
    build_multicast_set_loopback_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("multicast-set-loopback"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 2, socket_ty, net_address_ty, net_status_ty);
    build_multicast_set_interface_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("multicast-set-interface"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, ring_options_ty, mk_type_app(pia, get_result_type(), ring_ty, net_err_ty));
    build_create_completion_ring_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("create-completion-ring"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, ring_ty, net_status_ty);
    build_destroy_completion_ring_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("destroy-completion-ring"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 1, ring_ty, net_status_ty);
    build_flush_completion_ring_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("flush-ring"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 3, ring_ty, socket_ty, mk_prim_type(pia, UInt_64), net_status_ty);
    build_submit_accept_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-accept"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4, ring_ty, socket_ty, net_address_ty, mk_prim_type(pia, UInt_64), net_status_ty);
    build_submit_connect_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-connect"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4,
                     ring_ty,
                     socket_ty,
                     mk_type_app(pia, get_slice_type(), mk_prim_type(pia, UInt_8)),
                     mk_prim_type(pia, UInt_64),
                     net_status_ty);
    build_submit_send_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-send"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4,
                     ring_ty,
                     socket_ty,
                     mk_type_app(pia, get_slice_type(), mk_prim_type(pia, UInt_8)),
                     mk_prim_type(pia, UInt_64),
                     net_status_ty);
    build_submit_receive_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-receive"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 5,
                     ring_ty,
                     socket_ty,
                     mk_type_app(pia, get_slice_type(), mk_prim_type(pia, UInt_8)),
                     net_address_ty,
                     mk_prim_type(pia, UInt_64),
                     net_status_ty);
    build_submit_send_to_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-sendto"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4,
                     ring_ty,
                     socket_ty,
                     mk_type_app(pia, get_slice_type(), mk_prim_type(pia, UInt_8)),
                     mk_prim_type(pia, UInt_64),
                     net_status_ty);
    build_submit_receive_from_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-receive-from"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 3, socket_ty, task_ty, mk_prim_type(pia, UInt_64), net_status_ty);
    build_submit_cancel_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("submit-cancel"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);

    typep = mk_proc_type(pia, 4,
                         ring_ty,
                         mk_type_app(pia, get_slice_type(), completion_ty, net_err_ty),
                         mk_prim_type(pia, UInt_32),
                         mk_prim_type(pia, Int_32),
                         mk_type_app(pia, get_result_type(), mk_prim_type(pia, UInt_64), net_err_ty));
    build_completion_ring_wait_fn(typep, ass, pia, &ra, &point);
    name = string_to_name(mv_string("completion-ring-wait"));
    fn_segments.code = get_instructions(ass);
    prepped = prep_target(module, fn_segments, ass, NULL);
    add_def(module, name, *typep, &prepped.code.data, prepped, NULL);
    clear_assembler(ass);
}
