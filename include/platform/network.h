#ifndef __PLATFORM_NETWORK_NETWORK_H
#define __PLATFORM_NETWORK_NETWORK_H

#include "data/slice.h"
#include "data/result.h"
#include "data/option.h"
#include <stdint.h>

/**
 *  Core Handles
 */

typedef uint64_t Socket;
typedef uint64_t Ring;
typedef uint64_t Task;

typedef enum : uint8_t {
    FamilyIPv4,
    FamilyIPv6,
} NetFamily;

typedef enum : uint8_t {
    ProtocolUDP,
    ProtocolTCP,
} NetProtocol;

typedef struct {
    uint8_t octets[4];
} IPv4Address;

typedef struct {
    uint8_t octets[16];
} IPv6Address;

typedef struct {
    uint16_t port;
    NetFamily sort;
    union {
        IPv4Address ipv4;
        IPv6Address ipv6;
    };
} NetAddress;

/**
 *  Error Codes
 */
typedef enum : uint32_t {
    NetInvalidArgument,
    NetUnsupported,
    NetNoMemory,
    NetQueueFull,
    NetCancelled,
    NetConnectionRefused,
    NetConnectionReset,
    NetConnectionAborted,
    NetNotConnected,
    NetAlreadyConnected,
    NetAddressInUse,
    NetAddressNotAvailable,
    NetNetworkUnreachable,
    NetHostUnreachable,
    NetTimedOut,
    NetEOF,
    NetClosed,
    NetOS,
} NetErrorCode;

typedef struct  {
    Result_t sort;
    NetErrorCode error;
} NetStatus;

typedef struct {
    Result_t sort;
    union {
        Socket socket;
        NetErrorCode error;
    };
} SocketResult;

typedef struct {
    Result_t sort;
    union {
        NetAddress address;
        NetErrorCode error;
    };
} AddressResult;

typedef struct {
    bool     reuse_addr;
    bool     reuse_port;     /* Best-effort / platform-dependent */
    bool     broadcast;      /* Required on UDP sockets before sending broadcast packets */
    bool     tcp_nodelay;    /* TCP only */
    bool     ipv6_only;      /* Dual-stack control */
    U32Option recv_buf_bytes;
    U32Option send_buf_bytes;
} SocketOptions;

typedef struct {
    Result_t sort;
    union {
        uint32_t value;
        NetErrorCode error;
    };
} U32Result;

/** 
 * Socket Lifecycle
 */

NetStatus init_network_system(Allocator* a);
void teardown_network_system(void);

SocketResult open_socket(NetFamily family, NetProtocol protocol, SocketOptions opts);
NetStatus close_socket(Socket sock); /* Cancels/invalidates pending ops on sock */

NetStatus socket_bind(Socket sock, NetAddress addr);
NetStatus socket_listen(Socket sock, int32_t backlog);
AddressResult socket_local_address(Socket sock);
AddressResult socket_peer_address(Socket sock);

U32Result socket_send_buffer_size(Socket sock);
U32Result socket_receive_buffer_size(Socket sock);
U32Result query_mtu(Socket sock, NetAddress dest);

/**
 * Multicast Membership & Socket Controls 
 */

typedef struct {
    NetAddress group;     /* IPv4 multicast (224.0.0.0/4) or IPv6 multicast (ff00::/8) */
    NetAddress interface; /* Local interface addr, or zeroed/unspecified for OS default */
} MulticastGroup;

/* Join or leave a multicast group on a UDP socket. */
NetStatus multicast_join(Socket sock, MulticastGroup mcast);
NetStatus multicast_leave(Socket sock, MulticastGroup mcast);

/* Optional multicast sender/loopback tuning (all return NetStatus).
 * `hops` (TTL on IPv4, hop limit on IPv6): 0 = local/default, >0 = hop count. */
NetStatus multicast_set_hops(Socket sock, uint8_t hops);
NetStatus multicast_set_loopback(Socket sock, bool enabled);
NetStatus multicast_set_interface(Socket sock, NetAddress interface);


/**
 * Completion Ring & In-Flight Operation Submission
 */
typedef struct {
    Result_t sort;
    union {
        Ring ring;
        NetErrorCode error;
    };
} CompletionRingResult;

typedef struct {
    Result_t sort;
    union {
        Task task;
        NetErrorCode error;
    };
} SubmitResult;

typedef struct {
    uint32_t queue_depth; /* Hint for SQ/CQ sizing; 0 = implementation default */
} RingOptions;

CompletionRingResult create_completion_ring(RingOptions opts);
NetStatus destroy_completion_ring(Ring ring);

/* Flush queued submissions to the OS (optional if `net_ring_wait` also flushes). */
NetStatus flush_completion_ring(Ring ring);

/* Async operations:
 * Each returns a tagged `net_submit_result` containing `op_id` on success.
 * `user_data` is echoed back verbatim in the completion event. */

SubmitResult submit_accept (Ring ring, Socket listener, uint64_t user_data);

SubmitResult submit_connect(Ring ring, Socket sock, NetAddress remote, uint64_t user_data);

SubmitResult submit_send(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data);

SubmitResult submit_receive(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data);

/* Supports unicast and IPv4 broadcast destinations (when `broadcast` is enabled). */
SubmitResult submit_send_to(Ring ring, Socket sock, U8Slice buffer, NetAddress dest, uint64_t user_data);

SubmitResult submit_receive_from(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data);

/* Request cancellation of an in-flight operation; completion arrives as
 * NET_COMP_CANCELLED or its normal outcome if already finished. */
SubmitResult submit_cancel(Ring ring, Task target_task, uint64_t user_data);

/**
 * Completion Events
 */
typedef enum : uint8_t {
    CAccept,
    CConnect,
    CSend,
    CReceive,
    CSendTo,
    CReceiveFrom,
    CCancelled,
    CError,
} CompletionSort;

typedef struct {
    Task task;
    uint64_t user_data;
    CompletionSort sort;
    union {
        struct {
            Socket client_sock;
            NetAddress peer_addr;
        } accept;

        /* NET_COMP_CONNECT has no extra payload on success */

        struct {
            size_t bytes_sent;
        } send;

        struct {
            size_t bytes_read; /* 0 on clean peer EOF for stream sockets */
        } recv;

        struct {
            size_t bytes_sent;
        } sendto;

        struct {
            size_t bytes_read;
            NetAddress sender_addr;
        } recvfrom;

        /* NET_COMP_CANCELLED has no extra payload */

        NetErrorCode error;
    };
} NetCompletion;

/* Pop completed operations into caller-provided `out_comps` array.
 * `min_completions`: minimum to wait for (0 = non-blocking drain).
 * `timeout_ms`: -1 = infinite, 0 = non-blocking, >0 = wait ms.
 * Writes count to `out_count`. Returns NET_OK unless ring/args themselves fail. */

SLICE_TYPE(NetCompletion, Completion);
typedef struct {
    Result_t sort;
    union {
        size_t count;
        NetErrorCode error;
    };
} CountResult;

CountResult completion_ring_wait(
    Ring ring,
    CompletionSlice out_buffer,
    uint32_t min_completions,
    int32_t timeout_ms
);

#endif
