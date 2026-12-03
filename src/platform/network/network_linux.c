#include "platform/machine_info.h"
#if OS_FAMILY == UNIX

#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <linux/io_uring.h>
#include <net/if.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <pthread.h>
#include <stdatomic.h>
#include <sys/mman.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/syscall.h>
#include <unistd.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "platform/memory/allocator.h"
#include "platform/signals.h"
#include "platform/network.h"

#define MAX_SOCKETS 65536u
#define MAX_RINGS   1024u

OPTION_TYPE(Socket, Socket)


/**
 * Syscall Helpers
 */

static int sys_io_uring_setup(unsigned entries, struct io_uring_params *p) {
    return (int)syscall(__NR_io_uring_setup, entries, p);
}

static int sys_io_uring_enter(unsigned int fd, unsigned int to_submit,
                              unsigned int min_complete, unsigned int flags,
                              sigset_t *sig) {
    return (int)syscall(__NR_io_uring_enter, fd, to_submit, min_complete, flags, sig, _NSIG / 8);
}



/**
 * Global Networking State
 */
typedef struct {
    pthread_mutex_t lock;
    bool            in_use;
    uint32_t        gen;
    int             fd;
    NetFamily       family;
    NetProtocol     protocol;
} SocketSlot;

/* Per-task metadata kept until completion is popped */
typedef struct {
    bool                    active;
    Task                    task_id;
    uint64_t                user_data;
    CompletionSort          sort;
    Socket                  sock_id;
    struct sockaddr_storage addr_storage;
    socklen_t               addr_len;
    struct iovec            iov;
    struct msghdr           msg;
} InflightTask;

typedef struct {
    pthread_mutex_t lock;
    bool            in_use;
    uint32_t        gen;
    int             ring_fd;

    /* SQ mmap pointers */
    void           *sq_ring_ptr;
    size_t          sq_ring_size;
    unsigned       *sq_head;
    unsigned       *sq_tail;
    unsigned       *sq_mask;
    unsigned       *sq_array;
    struct io_uring_sqe *sqes;
    size_t          sqes_size;
    unsigned        sq_entries;
    unsigned        sq_staged; /* SQEs written into ring, not yet submitted via io_uring_enter */

    /* CQ mmap pointers */
    void           *cq_ring_ptr;
    size_t          cq_ring_size;
    unsigned       *cq_head;
    unsigned       *cq_tail;
    unsigned       *cq_mask;
    struct io_uring_cqe *cqes;

    /* In-flight op table */
    InflightTask*   tasks;
    uint32_t        ops_cap;
    _Atomic uint64_t next_op_id;
} RingSlot;

static SocketSlot g_socks[MAX_SOCKETS];
static RingSlot   g_rings[MAX_RINGS];
static pthread_mutex_t g_table_lock = PTHREAD_MUTEX_INITIALIZER;
static _Atomic bool g_initialized = false;
static Allocator* gpa;


NetStatus init_network_system(Allocator* a) {
    pthread_mutex_lock(&g_table_lock);
    if (!atomic_load(&g_initialized)) {
        gpa = a;
        for (uint32_t i = 0; i < MAX_SOCKETS; i++) {
            pthread_mutex_init(&g_socks[i].lock, NULL);
            g_socks[i].fd = -1;
            g_socks[i].gen = 1;
        }
        for (uint32_t i = 0; i < MAX_RINGS; i++) {
            pthread_mutex_init(&g_rings[i].lock, NULL);
            g_rings[i].ring_fd = -1;
            g_rings[i].gen = 1;
            atomic_init(&g_rings[i].next_op_id, 1);
        }
        atomic_store(&g_initialized, true);
    }
    pthread_mutex_unlock(&g_table_lock);
    return (NetStatus){.sort = Ok};
}

void teardown_network_system(void) {
    pthread_mutex_lock(&g_table_lock);
    if (!atomic_load(&g_initialized)) {
        pthread_mutex_unlock(&g_table_lock);
        return;
    }
    for (uint32_t i = 0; i < MAX_SOCKETS; i++) {
        pthread_mutex_lock(&g_socks[i].lock);
        if (g_socks[i].in_use && g_socks[i].fd >= 0) {
            close(g_socks[i].fd);
            g_socks[i].fd = -1;
            g_socks[i].in_use = false;
            g_socks[i].gen++;
        }
        pthread_mutex_unlock(&g_socks[i].lock);
    }
    for (uint32_t i = 0; i < MAX_RINGS; i++) {
        pthread_mutex_lock(&g_rings[i].lock);
        if (g_rings[i].in_use) {
            if (g_rings[i].sqes) munmap(g_rings[i].sqes, g_rings[i].sqes_size);
            if (g_rings[i].sq_ring_ptr) munmap(g_rings[i].sq_ring_ptr, g_rings[i].sq_ring_size);
            if (g_rings[i].cq_ring_ptr && g_rings[i].cq_ring_ptr != g_rings[i].sq_ring_ptr) {
                munmap(g_rings[i].cq_ring_ptr, g_rings[i].cq_ring_size);
            }
            if (g_rings[i].ring_fd >= 0) close(g_rings[i].ring_fd);
            mem_free(g_rings[i].tasks, gpa);
            g_rings[i].ring_fd = -1;
            g_rings[i].in_use = false;
            g_rings[i].gen++;
        }
        pthread_mutex_unlock(&g_rings[i].lock);
    }
    atomic_store(&g_initialized, false);
    pthread_mutex_unlock(&g_table_lock);
}

static NetErrorCode map_errno(int err) {
    if (err < 0) {
        err = -err; /* io_uring CQEs return negated errno */
    }
    switch (err) {
        case 0:
        panic(mv_string("Ok but expected error!"));
        case EINVAL:
            return NetInvalidArgument;
        case EAFNOSUPPORT:
        case EPROTONOSUPPORT:
        case ENOPROTOOPT:
        case EOPNOTSUPP:
            return NetUnsupported;
        case ENOMEM:
        case ENOBUFS:
            return NetNoMemory;
        case ECANCELED:
            return NetCancelled;
        case ECONNREFUSED:
            return NetConnectionRefused;
        case ECONNRESET:
            return NetConnectionReset;
        case ECONNABORTED:
        case EPIPE:
            return NetConnectionAborted;
        case ENOTCONN:
            return NetNotConnected;
        case EISCONN:
            return NetAlreadyConnected;
        case EADDRINUSE:
            return NetAddressInUse;
        case EADDRNOTAVAIL:
            return NetAddressNotAvailable;
        case ENETUNREACH:
        case ENETDOWN:
            return NetNetworkUnreachable;
        case EHOSTUNREACH:
        case EHOSTDOWN:
            return NetHostUnreachable;
        case ETIMEDOUT:
            return NetTimedOut;
        case EBADF:
            return NetClosed;
        default:
            // TODO: pass on operating system error??
            return NetOS;
    }
}

static NetStatus make_error(NetErrorCode error) {
    return (NetStatus){.sort = Err, .error = error} ;
}

static uint64_t make_handle(uint32_t gen, uint32_t slot) {
    // TODO check if we ever compare a handle to 0. If so, change to:
    // return ((uint64_t)gen << 32) | (uint64_t)(slot + 1u);
    return ((uint64_t)gen << 32) | (uint64_t)slot;
}


/*
 * Address Conversion
 * ------------------
 */

static bool net_addr_to_sockaddr(NetAddress src, struct sockaddr_storage *dst, socklen_t *out_len) {
    if (!dst || !out_len) return false;
    *dst = (struct sockaddr_storage){};

    if (src.sort == FamilyIPv4) {
        struct sockaddr_in *in = (struct sockaddr_in *)dst;
        in->sin_family = AF_INET;
        in->sin_port   = htons(src.port);
        memcpy(&in->sin_addr.s_addr, src.ipv4.octets, 4);
        *out_len = sizeof(*in);
        return true;
    }
    if (src.sort == FamilyIPv4) {
        struct sockaddr_in6 *in6 = (struct sockaddr_in6 *)dst;
        in6->sin6_family = AF_INET6;
        in6->sin6_port   = htons(src.port);
        memcpy(in6->sin6_addr.s6_addr, src.ipv6.octets, 16);
        *out_len = sizeof(*in6);
        return true;
    }
    return false;
}

static bool sockaddr_to_net_addr(const struct sockaddr_storage *src, NetAddress *dst) {
    if (!src || !dst) return false;
    memset(dst, 0, sizeof(*dst));

    if (src->ss_family == AF_INET) {
        const struct sockaddr_in *in = (const struct sockaddr_in *)src;
        dst->sort = FamilyIPv4;
        dst->port = ntohs(in->sin_port);
        memcpy(dst->ipv4.octets, &in->sin_addr.s_addr, 4);
        return true;
    }
    if (src->ss_family == AF_INET6) {
        const struct sockaddr_in6 *in6 = (const struct sockaddr_in6 *)src;
        dst->sort = FamilyIPv6;
        dst->port = ntohs(in6->sin6_port);
        memcpy(dst->ipv6.octets, in6->sin6_addr.s6_addr, 16);
        return true;
    }
    return false;
}

static bool unpack_handle(uint64_t handle, uint32_t max_slots, uint32_t *out_gen, uint32_t *out_slot) {
    uint32_t gen  = (uint32_t)(handle >> 32);
    uint32_t low  = (uint32_t)(handle & 0xFFFFFFFFu);
    // TODO: check low not 0 if we add the + 1 to make_handle not invalid handle
    if (low > max_slots) return false;
    *out_gen  = gen;
    // TODO: as above; change to low - 1 if we add the + 1 to make_handle
    *out_slot = low;
    return true;
}

static SocketSlot* acquire_socket(Socket id) {
    uint32_t gen = 0, slot = 0;
    if (!unpack_handle(id, MAX_SOCKETS, &gen, &slot)) return NULL;
    SocketSlot *s = &g_socks[slot];
    pthread_mutex_lock(&s->lock);
    if (!s->in_use || s->gen != gen) {
        pthread_mutex_unlock(&s->lock);
        return NULL;
    }
    return s;
}

static RingSlot* acquire_ring(Ring id) {
    uint32_t gen = 0, slot = 0;
    if (!unpack_handle(id, MAX_RINGS, &gen, &slot)) return NULL;
    RingSlot *r = &g_rings[slot];
    pthread_mutex_lock(&r->lock);
    if (!r->in_use || r->gen != gen) {
        pthread_mutex_unlock(&r->lock);
        return NULL;
    }
    return r;
}


SocketResult open_socket(NetFamily family, NetProtocol protocol, SocketOptions opts) {
    int domain = (family == FamilyIPv4) ? AF_INET :
                 (family == FamilyIPv6) ? AF_INET6 : -1;
    int type = (protocol == ProtocolTCP) ? SOCK_STREAM :
               (protocol == ProtocolUDP) ? SOCK_DGRAM : -1;

    if (domain < 0 || type < 0) {
        return (SocketResult) {
            .sort = Err, .error = NetInvalidArgument,
        };
    }

    int fd = socket(domain, type | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) {
        return (SocketResult) {
            .sort = Err, .error = map_errno(errno),
        };
    }
    
    int one = 1;
    if (opts.reuse_addr) {
        setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof(one));
    }
    if (opts.reuse_port) {
        setsockopt(fd, SOL_SOCKET, SO_REUSEPORT, &one, sizeof(one));
    }
    if (opts.broadcast && protocol == ProtocolUDP && family == FamilyIPv4) {
        if (setsockopt(fd, SOL_SOCKET, SO_BROADCAST, &one, sizeof(one)) != 0) {
            int e = errno;
            close(fd);
            return (SocketResult) {
                .sort = Err, .error = map_errno(e),
            };
        }
    }
    if (opts.tcp_nodelay && protocol == ProtocolTCP) {
        setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof(one));
    }
    if (family == FamilyIPv6) {
        int v6only = opts.ipv6_only ? 1 : 0;
        setsockopt(fd, IPPROTO_IPV6, IPV6_V6ONLY, &v6only, sizeof(v6only));
    }
    if (opts.recv_buf_bytes.type == Some) {
        if (opts.recv_buf_bytes.val == 0) {
            close(fd);
            return (SocketResult){.sort = Err, .error = NetInvalidArgument};
        }
        int rcv = (int)opts.recv_buf_bytes.val;
        setsockopt(fd, SOL_SOCKET, SO_RCVBUF, &rcv, sizeof(rcv));
    }
    if (opts.send_buf_bytes.type == Some) {
        if (opts.send_buf_bytes.val == 0) {
            close(fd);
            return (SocketResult){.sort = Err, .error = NetInvalidArgument};
        }
        int snd = (int)opts.send_buf_bytes.val;
        setsockopt(fd, SOL_SOCKET, SO_SNDBUF, &snd, sizeof(snd));
    }

    pthread_mutex_lock(&g_table_lock);
    uint32_t found = MAX_SOCKETS;
    for (uint32_t i = 0; i < MAX_SOCKETS; i++) {
        if (!g_socks[i].in_use) {
            found = i;
            break;
        }
    }
    if (found == MAX_SOCKETS) {
        pthread_mutex_unlock(&g_table_lock);
        close(fd);
        return (SocketResult) {
            .sort = Err, .error = NetNoMemory,
        };
    }

    SocketSlot *s = &g_socks[found];
    pthread_mutex_lock(&s->lock);
    s->in_use = true;
    s->fd     = fd;
    s->family = family;
    s->protocol  = protocol;
    uint32_t gen = s->gen;
    pthread_mutex_unlock(&s->lock);
    pthread_mutex_unlock(&g_table_lock);

    return (SocketResult) {
        .sort = Ok,
        .socket = make_handle(gen, found) 
    };
}

NetStatus close_socket(Socket sock) {
    SocketSlot* s = acquire_socket(sock);
    if (!s) return make_error(NetInvalidArgument);

    int rc = 0;
    if (s->fd >= 0) {
        if (close(s->fd) != 0) rc = errno;
        s->fd = -1;
    }
    s->in_use = false;
    s->gen++;
    pthread_mutex_unlock(&s->lock);

    return rc == 0 
        ? (NetStatus){.sort = Ok}
        : make_error(map_errno(rc));
}

NetStatus socket_bind(Socket sock, NetAddress addr) {
    SocketSlot* s = acquire_socket(sock);
    if (!s) return make_error(NetInvalidArgument);

    struct sockaddr_storage ss;
    socklen_t len = 0;
    if (!net_addr_to_sockaddr(addr, &ss, &len)) {
        pthread_mutex_unlock(&s->lock);
        return make_error(NetInvalidArgument);
    }

    int rc = bind(s->fd, (const struct sockaddr *)&ss, len);
    int e = errno;
    pthread_mutex_unlock(&s->lock);
    return (rc == 0)
        ? (NetStatus){.sort = Ok}
        : make_error(map_errno(e));
}

NetStatus socket_listen(Socket sock, int32_t backlog) {
    SocketSlot* s = acquire_socket(sock);
    if (!s || s->protocol == ProtocolUDP)
        return make_error(NetInvalidArgument);

    int bl = (backlog <= 0) ? SOMAXCONN : backlog;
    int rc = listen(s->fd, bl);
    int e = errno;
    pthread_mutex_unlock(&s->lock);
    return (rc == 0)
        ? (NetStatus){.sort = Ok}
        : make_error(map_errno(e));
}

AddressResult socket_local_address(Socket sock) {
    SocketSlot* s = acquire_socket(sock);
    if (!s)
        return (AddressResult){.sort = Err, .error = NetInvalidArgument};

    struct sockaddr_storage ss;
    socklen_t len = sizeof(ss);
    int rc = getsockname(s->fd, (struct sockaddr *)&ss, &len);
    int e = errno;
    pthread_mutex_unlock(&s->lock);
    if (rc != 0)
        return (AddressResult){.sort = Err, .error = map_errno(e)};
    NetAddress out_addr;
    return sockaddr_to_net_addr(&ss, &out_addr) 
        ? (AddressResult){.sort = Ok, .address = out_addr}
        : (AddressResult){.sort = Err, .error = NetOS};
}

AddressResult socket_peer_address(Socket sock) {
    SocketSlot* s = acquire_socket(sock);
    if (!s)
        return (AddressResult){.sort = Err, .error = NetInvalidArgument};

    struct sockaddr_storage ss;
    socklen_t len = sizeof(ss);
    int rc = getpeername(s->fd, (struct sockaddr *)&ss, &len);
    int e = errno;
    pthread_mutex_unlock(&s->lock);
    if (rc != 0)
        return (AddressResult){.sort = Err, .error = map_errno(e)};

    NetAddress out_addr;
    return sockaddr_to_net_addr(&ss, &out_addr)
        ? (AddressResult){.sort = Ok, .address = out_addr}
        : (AddressResult){.sort = Err, .error = NetOS};
}

static U32Result getsockopt_u32(Socket socket, int level, int optname) {
    SocketSlot* s = acquire_socket(socket);
    if (!s)
        return (U32Result){.sort = Err, .error = NetInvalidArgument};

    int val = 0;
    socklen_t len = sizeof(val);
    if (getsockopt(s->fd, level, optname, &val, &len) != 0) {
        int e = errno;
        pthread_mutex_unlock(&s->lock);
        return (U32Result) {
            .sort = Err, .error = map_errno(e),
        };
    }

    if (val < 0) {
        return (U32Result) {
            .sort = Err, .error = NetOS,
        };
    }

    return (U32Result) {
        .sort = Ok, .value = (uint32_t)val,
    };
}

U32Result socket_send_buffer_size(Socket sock) {
    return getsockopt_u32(sock, SOL_SOCKET, SO_SNDBUF);
}

U32Result socket_receive_buffer_size(Socket sock) {
    return getsockopt_u32(sock, SOL_SOCKET, SO_RCVBUF);
}
/* Fallback helper: query interface MTU via SIOCGIFMTU on a temporary socket. */
static U32Result query_if_mtu_by_name(const char *ifname) {
    if (!ifname || ifname[0] == '\0') {
        return (U32Result) {
            .sort = Err, .error = NetInvalidArgument,
        };
    }

    int s = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC, 0);
    if (s < 0) {
        return (U32Result) {
            .sort = Err, .error = map_errno(errno),
        };
    }

    struct ifreq ifr;
    memset(&ifr, 0, sizeof(ifr));
    snprintf(ifr.ifr_name, sizeof(ifr.ifr_name), "%s", ifname);

    if (ioctl(s, SIOCGIFMTU, &ifr) != 0) {
        int e = errno;
        close(s);
        return (U32Result) {
            .sort = Err, .error = map_errno(e),
        };
    }

    close(s);
    if (ifr.ifr_mtu <= 0) {
        return (U32Result) {.sort = Err, .error = NetOS,};
    }
    return (U32Result) {
        .sort = Ok, .value = (uint32_t)ifr.ifr_mtu,
    };
}

U32Result query_mtu(Socket sock, NetAddress dest) {
    SocketSlot* s = acquire_socket(sock);
    if (!s) 
        return (U32Result) {.sort = Err, .error = NetInvalidArgument,};

    if (s->family != dest.sort) {
        pthread_mutex_unlock(&s->lock);
        return (U32Result) {.sort = Err, .error = NetInvalidArgument,};
    }

    struct sockaddr_storage target;
    socklen_t target_len = 0;
    if (!net_addr_to_sockaddr(dest, &target, &target_len)) {
        pthread_mutex_unlock(&s->lock);
        return (U32Result) {.sort = Err, .error = NetInvalidArgument,};
    }

    /* Probe via a temporary connected socket of the same domain/type so Linux
     * resolves route/PMTU for `dest` without mutating `sock`'s connection state. */
    int domain = (dest.sort == FamilyIPv4) ? AF_INET : AF_INET6;
    int type = (s->protocol == ProtocolTCP) ? SOCK_STREAM : SOCK_DGRAM;
    int probe = socket(domain, type | SOCK_CLOEXEC, 0);
    if (probe < 0) {
        int e = errno;
        pthread_mutex_unlock(&s->lock);
        return (U32Result) {
            .sort = Err, .error = map_errno(e),
        };
    }

    if (dest.sort == FamilyIPv4) {
        int pmtud = IP_PMTUDISC_WANT;
        setsockopt(probe, IPPROTO_IP, IP_MTU_DISCOVER, &pmtud, sizeof(pmtud));
    } else {
        int pmtud = IPV6_PMTUDISC_WANT;
        setsockopt(probe, IPPROTO_IPV6, IPV6_MTU_DISCOVER, &pmtud, sizeof(pmtud));
    }

    if (connect(probe, (const struct sockaddr *)&target, target_len) != 0) {
        int e = errno;
        close(probe);
        pthread_mutex_unlock(&s->lock);
        return (U32Result) {
            .sort = Err, .error = map_errno(e),
        };
    }

    int mtu = 0;
    socklen_t opt_len = sizeof(mtu);
    int rc = -1;
    if (dest.sort == FamilyIPv4) {
        rc = getsockopt(probe, IPPROTO_IP, IP_MTU, &mtu, &opt_len);
    } else {
        rc = getsockopt(probe, IPPROTO_IPV6, IPV6_MTU, &mtu, &opt_len);
    }

    int sock_err = errno;
    close(probe);

    pthread_mutex_unlock(&s->lock);
    if (rc == 0 && mtu > 0) {
        return (U32Result) {
            .sort = Ok, .value = (uint32_t)mtu,
        };
    }

    /* Fallback to default interface MTU if IP_MTU/IPV6_MTU isn't populated yet. */
    char ifname[IF_NAMESIZE];
    if (if_indextoname(1, ifname) != NULL) {
        U32Result if_res = query_if_mtu_by_name(ifname);
        if (if_res.sort == Ok) {
            pthread_mutex_unlock(&s->lock);
            return if_res;
        }
    }

    return (U32Result) {
        .sort = Err, .error = map_errno(sock_err),
    };
}

/* 
 * Multicast Membership & Controls (IPv4 & IPv6)
 */

static bool addr_is_zero_v4(const IPv4Address *v4) {
    return v4->octets[0] == 0 && v4->octets[1] == 0 &&
           v4->octets[2] == 0 && v4->octets[3] == 0;
}

static bool addr_is_zero_v6(const IPv6Address *v6) {
    for (size_t i = 0; i < 16; ++i) {
        if (v6->octets[i] != 0) return false;
    }
    return true;
}

static NetStatus mcast_group_op(Socket sock, const MulticastGroup mcast, bool join) {
    SocketSlot* s = acquire_socket(sock);
    if (!s) 
        return make_error(NetInvalidArgument);

    if (s->protocol != ProtocolUDP || mcast.group.sort != s->family) {
        pthread_mutex_unlock(&s->lock);
        return make_error(NetInvalidArgument);
    }

    if (s->family == FamilyIPv4) {
        struct ip_mreq mreq;
        memset(&mreq, 0, sizeof(mreq));
        memcpy(&mreq.imr_multiaddr.s_addr, mcast.group.ipv4.octets, 4);

        if (mcast.interface.sort == FamilyIPv4 && !addr_is_zero_v4(&mcast.interface.ipv4)) {
            memcpy(&mreq.imr_interface.s_addr, mcast.interface.ipv4.octets, 4);
        } else {
            mreq.imr_interface.s_addr = htonl(INADDR_ANY);
        }

        int opt = join ? IP_ADD_MEMBERSHIP : IP_DROP_MEMBERSHIP;
        if (setsockopt(s->fd, IPPROTO_IP, opt, &mreq, sizeof(mreq)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }

    if (s->family == FamilyIPv6) {
        struct ipv6_mreq mreq6;
        memset(&mreq6, 0, sizeof(mreq6));
        memcpy(mreq6.ipv6mr_multiaddr.s6_addr, mcast.group.ipv6.octets, 16);
        mreq6.ipv6mr_interface = 0; /* 0 lets OS choose default multicast interface */

        int opt = join ? IPV6_JOIN_GROUP : IPV6_LEAVE_GROUP;
        if (setsockopt(s->fd, IPPROTO_IPV6, opt, &mreq6, sizeof(mreq6)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }

    pthread_mutex_unlock(&s->lock);
    return make_error(NetInvalidArgument);
}

NetStatus multicast_join(Socket sock, MulticastGroup mcast) {
    return mcast_group_op(sock, mcast, true);
}

NetStatus multicast_leave(Socket sock, MulticastGroup mcast) {
    return mcast_group_op(sock, mcast, false);
}

/* Optional multicast sender/loopback tuning (all return net_error).
 * `hops` (TTL on IPv4, hop limit on IPv6): 0 = local/default, >0 = hop count. */
NetStatus multicast_set_hops(Socket socket, uint8_t hops) {
    SocketSlot* s = acquire_socket(socket);
    if (!s) {
        return make_error(NetInvalidArgument);
    }
    if (s->family == FamilyIPv4) {
        int ttl = (hops == 0) ? 1 : (int)hops;
        if (setsockopt(s->fd, IPPROTO_IP, IP_MULTICAST_TTL, &ttl, sizeof(ttl)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
            pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }
    if (s->family == FamilyIPv6) {
        int h = (hops == 0) ? 1 : (int)hops;
        if (setsockopt(s->fd, IPPROTO_IPV6, IPV6_MULTICAST_HOPS, &h, sizeof(h)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }
    pthread_mutex_unlock(&s->lock);
    return make_error(NetInvalidArgument);
}

NetStatus multicast_set_loopback(Socket socket, bool enabled) {
    SocketSlot* s = acquire_socket(socket);
    if (!s) return make_error(NetInvalidArgument);
    int val = enabled ? 1 : 0;
    if (s->family == FamilyIPv4) {
        if (setsockopt(s->fd, IPPROTO_IP, IP_MULTICAST_LOOP, &val, sizeof(val)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }
    if (s->family == FamilyIPv6) {
        unsigned int uval = enabled ? 1u : 0u;
        if (setsockopt(s->fd, IPPROTO_IPV6, IPV6_MULTICAST_LOOP, &uval, sizeof(uval)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        pthread_mutex_unlock(&s->lock);
        return (NetStatus){.sort = Ok};
    }
    pthread_mutex_unlock(&s->lock);
    return make_error(NetInvalidArgument);
}

NetStatus multicast_set_interface(Socket socket, NetAddress interface) {
    SocketSlot* s = acquire_socket(socket);
    if (!s) return make_error(NetInvalidArgument);

    if (interface.sort == FamilyIPv4) {
        struct in_addr if_addr;
        memset(&if_addr, 0, sizeof(if_addr));
        if (!addr_is_zero_v4(&interface.ipv4)) {
            memcpy(&if_addr.s_addr, interface.ipv4.octets, 4);
        } else {
            if_addr.s_addr = htonl(INADDR_ANY);
        }
        if (setsockopt(s->fd, IPPROTO_IP, IP_MULTICAST_IF, &if_addr, sizeof(if_addr)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        return (NetStatus){.sort = Ok};
    }
    if (interface.sort == FamilyIPv6) {
        unsigned int if_index = 0;
        if (!addr_is_zero_v6(&interface.ipv6)) {
            /* If caller passed a link-local/scoped IPv6 address, resolve via if_nametoindex if needed;
             * 0 leaves OS default interface when unspecified. */
            if_index = 0;
        }
        if (setsockopt(s->fd, IPPROTO_IPV6, IPV6_MULTICAST_IF, &if_index, sizeof(if_index)) != 0) {
            int e = errno;
            pthread_mutex_unlock(&s->lock);
            return make_error(map_errno(e));
        }
        return (NetStatus){.sort = Ok};
    }
    pthread_mutex_unlock(&s->lock);
    return make_error(NetInvalidArgument);
}

/*
 * Completion Ring & In-Flight Operation Submission
 */

static unsigned next_pow2(unsigned v) {
    if (v <= 2) return 2;
    v--;
    v |= v >> 1;
    v |= v >> 2;
    v |= v >> 4;
    v |= v >> 8;
    v |= v >> 16;
    return v + 1;
}

CompletionRingResult create_completion_ring(RingOptions opts) {
    unsigned entries = (opts.queue_depth > 0) ? next_pow2(opts.queue_depth) : 256u;
    struct io_uring_params p;
    memset(&p, 0, sizeof(p));

    int ring_fd = sys_io_uring_setup(entries, &p);
    if (ring_fd < 0) {
        return (CompletionRingResult) {
            .sort = Err, .error = map_errno(errno),
        };
    }

    size_t sq_size = p.sq_off.array + p.sq_entries * sizeof(unsigned);
    size_t cq_size = p.cq_off.cqes + p.cq_entries * sizeof(struct io_uring_cqe);
    size_t sqes_size = p.sq_entries * sizeof(struct io_uring_sqe);

    void *sq_ptr = mmap(NULL, sq_size, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE,
                        ring_fd, IORING_OFF_SQ_RING);
    if (sq_ptr == MAP_FAILED) {
        int e = errno;
        close(ring_fd);
        return (CompletionRingResult) {
            .sort = Err, .error = map_errno(e),
        };
    }

    void *cq_ptr = MAP_FAILED;
    if (p.features & IORING_FEAT_SINGLE_MMAP) {
        cq_ptr = sq_ptr;
    } else {
        cq_ptr = mmap(NULL, cq_size, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE,
                      ring_fd, IORING_OFF_CQ_RING);
        if (cq_ptr == MAP_FAILED) {
            int e = errno;
            munmap(sq_ptr, sq_size);
            close(ring_fd);
            return (CompletionRingResult) {
                .sort = Err, .error = map_errno(e),
            };
        }
    }

    struct io_uring_sqe *sqes = mmap(NULL, sqes_size, PROT_READ | PROT_WRITE,
                                     MAP_SHARED | MAP_POPULATE, ring_fd, IORING_OFF_SQES);
    if (sqes == MAP_FAILED) {
        int e = errno;
        if (cq_ptr != sq_ptr) munmap(cq_ptr, cq_size);
        munmap(sq_ptr, sq_size);
        close(ring_fd);
        return (CompletionRingResult) {
            .sort = Err, .error = map_errno(e),
        };
    }

    uint32_t ops_cap = p.sq_entries * 2u;
    InflightTask* tasks = mem_alloc(ops_cap * sizeof(InflightTask), gpa);
    if (!tasks) {
        munmap(sqes, sqes_size);
        if (cq_ptr != sq_ptr) munmap(cq_ptr, cq_size);
        munmap(sq_ptr, sq_size);
        close(ring_fd);
        return (CompletionRingResult) {
            .sort = Err, .error = NetNoMemory,
        };
    }
    memset(tasks, 0, ops_cap * sizeof(InflightTask));

    pthread_mutex_lock(&g_table_lock);
    uint32_t found = MAX_RINGS;
    for (uint32_t i = 0; i < MAX_RINGS; i++) {
        if (!g_rings[i].in_use) {
            found = i;
            break;
        }
    }
    if (found == MAX_RINGS) {
        pthread_mutex_unlock(&g_table_lock);
        mem_free(tasks, gpa);
        munmap(sqes, sqes_size);
        if (cq_ptr != sq_ptr) munmap(cq_ptr, cq_size);
        munmap(sq_ptr, sq_size);
        close(ring_fd);
        return (CompletionRingResult) {
            .sort = Err, .error = NetNoMemory,
        };
    }

    RingSlot *r = &g_rings[found];
    pthread_mutex_lock(&r->lock);
    r->in_use       = true;
    r->ring_fd      = ring_fd;
    r->sq_ring_ptr  = sq_ptr;
    r->sq_ring_size = sq_size;
    r->sq_head      = (unsigned *)((void *)sq_ptr + p.sq_off.head);
    r->sq_tail      = (unsigned *)((void *)sq_ptr + p.sq_off.tail);
    r->sq_mask      = (unsigned *)((void *)sq_ptr + p.sq_off.ring_mask);
    r->sq_array     = (unsigned *)((void *)sq_ptr + p.sq_off.array);
    r->sqes         = sqes;
    r->sqes_size    = sqes_size;
    r->sq_entries   = p.sq_entries;
    r->sq_staged    = 0;

    r->cq_ring_ptr  = cq_ptr;
    r->cq_ring_size = cq_size;
    r->cq_head      = (unsigned *)((void *)cq_ptr + p.cq_off.head);
    r->cq_tail      = (unsigned *)((void *)cq_ptr + p.cq_off.tail);
    r->cq_mask      = (unsigned *)((void *)cq_ptr + p.cq_off.ring_mask);
    r->cqes         = (struct io_uring_cqe *)((void *)cq_ptr + p.cq_off.cqes);

    r->tasks        = tasks;
    r->ops_cap      = ops_cap;
    uint32_t gen    = r->gen;
    pthread_mutex_unlock(&r->lock);
    pthread_mutex_unlock(&g_table_lock);

    return (CompletionRingResult) {
        .sort = Ok,
        .ring = make_handle(gen, found),
    };
}

NetStatus destroy_completion_ring(Ring ring) {
    RingSlot* r = acquire_ring(ring);
    if (!r) return make_error(NetInvalidArgument);

    if (r->sqes) munmap(r->sqes, r->sqes_size);
    if (r->sq_ring_ptr) munmap(r->sq_ring_ptr, r->sq_ring_size);
    if (r->cq_ring_ptr && r->cq_ring_ptr != r->sq_ring_ptr) {
        munmap(r->cq_ring_ptr, r->cq_ring_size);
    }
    if (r->ring_fd >= 0) close(r->ring_fd);
    mem_free(r->tasks, gpa);
    memset(&r->tasks, 0, sizeof(*r->tasks));
    r->ring_fd = -1;
    r->in_use = false;
    r->gen++;
    pthread_mutex_unlock(&r->lock);
    return (NetStatus){.sort = Ok};
}

static NetStatus flush_locked(RingSlot* r, unsigned min_complete, unsigned extra_flags) {
    unsigned to_submit = r->sq_staged;
    if (to_submit == 0 && min_complete == 0) {
        return (NetStatus){.sort = Ok};
    }
    int ret = sys_io_uring_enter((unsigned)r->ring_fd, to_submit, min_complete, extra_flags, NULL);
    if (ret < 0) {
        int e = errno;
        if (e == EINTR) return (NetStatus){.sort = Ok};
        return (NetStatus){.sort = Ok, .error = map_errno(e)};
    }
    if (to_submit > 0) {
        r->sq_staged = (to_submit > (unsigned)ret) ? (to_submit - (unsigned)ret) : 0;
    }
    return (NetStatus){.sort = Ok};
}

NetStatus flush_completion_ring(Ring ring) {
    RingSlot* r = acquire_ring(ring);
    if (!r) return make_error(NetInvalidArgument);
    NetStatus status = flush_locked(r, 0, 0);
    pthread_mutex_unlock(&r->lock);
    return status;
}

/* =========================================================================
 * Async Submission Operations
 * ========================================================================= */

static InflightTask* alloc_op(RingSlot *r, CompletionSort sort, Socket socket,
                             uint64_t user_data, uint32_t *out_idx) {
    for (uint32_t i = 0; i < r->ops_cap; i++) {
        if (!r->tasks[i].active) {
            memset(&r->tasks[i], 0, sizeof(r->tasks[i]));
            r->tasks[i].active    = true;
            r->tasks[i].task_id   = atomic_fetch_add_explicit(&r->next_op_id, 1, memory_order_relaxed);
            r->tasks[i].user_data = user_data;
            r->tasks[i].sort      = sort;
            r->tasks[i].sock_id   = socket;
            *out_idx = i;
            return &r->tasks[i];
        }
    }
    return NULL;
}

static struct io_uring_sqe* get_sqe(RingSlot *r) {
    unsigned tail = *r->sq_tail;
    unsigned head = atomic_load_explicit((_Atomic unsigned *)r->sq_head, memory_order_acquire);
    if (tail - head >= r->sq_entries) {
        return NULL; /* SQ full */
    }
    unsigned idx = tail & *r->sq_mask;
    struct io_uring_sqe *sqe = &r->sqes[idx];
    memset(sqe, 0, sizeof(*sqe));
    r->sq_array[idx] = idx;
    r->sq_staged++;
    atomic_store_explicit((_Atomic unsigned *)r->sq_tail, tail + 1, memory_order_release);
    return sqe;
}

static SubmitResult submit_fail(NetErrorCode code) {
    return (SubmitResult) {
        .sort = Ok,
        .error = code,
    };
}

static SubmitResult submit_ok(Task task) {
    return (SubmitResult) {
        .sort = Ok,
        .task = task,
    };
}

SubmitResult submit_accept (Ring ring, Socket listener, uint64_t user_data) {
    SocketSlot* s = acquire_socket(listener);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot *r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CAccept, listener, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    struct io_uring_sqe* sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    task->addr_len = sizeof(task->addr_storage);
    sqe->opcode    = IORING_OP_ACCEPT;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)&task->addr_storage;
    sqe->addr2     = (uint64_t)(uintptr_t)&task->addr_len;
    sqe->accept_flags = SOCK_NONBLOCK | SOCK_CLOEXEC;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

SubmitResult submit_connect(Ring ring, Socket sock, NetAddress remote, uint64_t user_data) {
    SocketSlot* s = acquire_socket(sock);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot *r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CConnect, sock, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    if (!net_addr_to_sockaddr(remote, &task->addr_storage, &task->addr_len)) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetInvalidArgument);
    }

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_CONNECT;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)&task->addr_storage;
    sqe->off       = (uint64_t)task->addr_len;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

SubmitResult submit_send(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data) {
    if (!buffer.data && buffer.len > 0) return submit_fail(NetInvalidArgument);

    SocketSlot* s = acquire_socket(sock);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot *r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CSend, sock, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_SEND;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)buffer.data;
    sqe->len       = (uint32_t)buffer.len;
    sqe->msg_flags = MSG_NOSIGNAL;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

SubmitResult submit_receive(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data) {
    if (!buffer.data && buffer.len > 0) return submit_fail(NetInvalidArgument);

    SocketSlot* s = acquire_socket(sock);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot *r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CReceive, sock, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_RECV;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)buffer.data;
    sqe->len       = (uint32_t)buffer.len;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

SubmitResult submit_send_to(Ring ring, Socket sock, U8Slice buffer, NetAddress dest, uint64_t user_data) {
    if (!buffer.data && buffer.len > 0) return submit_fail(NetInvalidArgument);

    SocketSlot* s = acquire_socket(sock);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot *r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CSendTo, sock, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    if (!net_addr_to_sockaddr(dest, &task->addr_storage, &task->addr_len)) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    task->iov.iov_base    = (void *)(uintptr_t)buffer.data;
    task->iov.iov_len     = buffer.len;
    task->msg.msg_name    = &task->addr_storage;
    task->msg.msg_namelen = task->addr_len;
    task->msg.msg_iov     = &task->iov;
    task->msg.msg_iovlen  = 1;

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_SENDMSG;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)&task->msg;
    sqe->msg_flags = MSG_NOSIGNAL;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

SubmitResult submit_receive_from(Ring ring, Socket sock, U8Slice buffer, uint64_t user_data) {
    if (!buffer.data && buffer.len > 0) return submit_fail(NetInvalidArgument);

    SocketSlot* s = acquire_socket(sock);
    if (!s) return submit_fail(NetInvalidArgument);
    int fd = s->fd;
    pthread_mutex_unlock(&s->lock);

    RingSlot* r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t op_idx = 0;
    InflightTask* task = alloc_op(r, CReceiveFrom, sock, user_data, &op_idx);
    if (!task) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    task->addr_len        = sizeof(task->addr_storage);
    task->iov.iov_base    = buffer.data;
    task->iov.iov_len     = buffer.len;
    task->msg.msg_name    = &task->addr_storage;
    task->msg.msg_namelen = task->addr_len;
    task->msg.msg_iov     = &task->iov;
    task->msg.msg_iovlen  = 1;

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        task->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_RECVMSG;
    sqe->fd        = fd;
    sqe->addr      = (uint64_t)(uintptr_t)&task->msg;
    sqe->user_data = (uint64_t)op_idx;

    Task task_id = task->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

/* Request cancellation of an in-flight operation; completion arrives as
 * NET_COMP_CANCELLED or its normal outcome if already finished. */
SubmitResult submit_cancel(Ring ring, Task target_task, uint64_t user_data) {
    RingSlot* r = acquire_ring(ring);
    if (!r) return submit_fail(NetInvalidArgument);

    uint32_t target_idx = UINT32_MAX;
    for (uint32_t i = 0; i < r->ops_cap; i++) {
        if (r->tasks[i].active && r->tasks[i].task_id == target_task) {
            target_idx = i;
            break;
        }
    }
    if (target_idx == UINT32_MAX) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetInvalidArgument);
    }

    uint32_t cancel_op_idx = 0;
    InflightTask* ctask = alloc_op(r, CCancelled, r->tasks[target_idx].sock_id, user_data, &cancel_op_idx);
    if (!ctask) {
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    struct io_uring_sqe *sqe = get_sqe(r);
    if (!sqe) {
        ctask->active = false;
        pthread_mutex_unlock(&r->lock);
        return submit_fail(NetQueueFull);
    }

    sqe->opcode    = IORING_OP_ASYNC_CANCEL;
    sqe->addr      = (uint64_t)target_idx;
    sqe->user_data = (uint64_t)cancel_op_idx;

    Task task_id = ctask->task_id;
    pthread_mutex_unlock(&r->lock);
    return submit_ok(task_id);
}

/*
 * Completion Polling / Waiting
 */

static SocketOption register_accepted_fd(int client_fd, NetFamily family, NetProtocol proto) {
    pthread_mutex_lock(&g_table_lock);
    uint32_t found = MAX_SOCKETS;
    for (uint32_t i = 0; i < MAX_SOCKETS; i++) {
        if (!g_socks[i].in_use) {
            found = i;
            break;
        }
    }
    if (found == MAX_SOCKETS) {
        pthread_mutex_unlock(&g_table_lock);
        close(client_fd);
        return (SocketOption){.type = None};
    }

    SocketSlot* s = &g_socks[found];
    pthread_mutex_lock(&s->lock);
    s->in_use   = true;
    s->fd       = client_fd;
    s->family   = family;
    s->protocol = proto;
    uint32_t gen = s->gen;
    pthread_mutex_unlock(&s->lock);
    pthread_mutex_unlock(&g_table_lock);

    return (SocketOption){.type = Some, .val = make_handle(gen, found)};
}

CountResult completion_ring_wait(
    Ring ring,
    CompletionSlice out_buffer,
    uint32_t min_completions,
    int32_t timeout_ms) {
    if (!out_buffer.data || out_buffer.len == 0) {
        return (CountResult) {.sort = Err, .error = NetInvalidArgument};
    }

    RingSlot* r = acquire_ring(ring);
    if (!r) return (CountResult) {.sort = Err, .error = NetInvalidArgument};

    /* If a positive timeout is requested, use IORING_ENTER_EXT_ARG on modern kernels
     * or flush/enter with min_complete. For simplicity, flush submissions first. */
    unsigned wait_nr = (timeout_ms == 0) ? 0u :
                       (min_completions > 0 ? min_completions : 1u);
    unsigned enter_flags = (wait_nr > 0) ? IORING_ENTER_GETEVENTS : 0u;

    NetStatus fstatus = flush_locked(r, wait_nr, enter_flags);
    if (fstatus.sort != Ok) {
        pthread_mutex_unlock(&r->lock);
        return (CountResult) {.sort = Err, .error = fstatus.error};
    }

    unsigned head = atomic_load_explicit((_Atomic unsigned *)r->cq_head, memory_order_acquire);
    unsigned tail = atomic_load_explicit((_Atomic unsigned *)r->cq_tail, memory_order_acquire);
    size_t produced = 0;

    while (head != tail && produced < out_buffer.len) {
        const struct io_uring_cqe *cqe = &r->cqes[head & *r->cq_mask];
        uint32_t op_idx = (uint32_t)cqe->user_data;

        if (op_idx < r->ops_cap && r->tasks[op_idx].active) {
            InflightTask *task = &r->tasks[op_idx];
            NetCompletion comp;
            memset(&comp, 0, sizeof(comp));
            comp.task      = task->task_id;
            comp.user_data = task->user_data;

            if (cqe->res < 0) {
                int os_err = -cqe->res;
                if (os_err == ECANCELED) {
                    comp.sort = CCancelled;
                } else {
                    comp.sort = CError;
                    comp.error = map_errno(os_err);
                }
            } else {
                comp.sort = task->sort;
                switch (task->sort) {
                    case CAccept: {
                        NetFamily fam = (task->addr_storage.ss_family == AF_INET6)
                            ? FamilyIPv6 : FamilyIPv4;
                        SocketOption client_sock = register_accepted_fd(cqe->res, fam, ProtocolTCP); 
                        if (client_sock.type == None) {
                            comp.sort = CError;
                            comp.error = NetNoMemory;
                        }
                        comp.accept.client_sock = client_sock.val;
                        sockaddr_to_net_addr(&task->addr_storage, &comp.accept.peer_addr);
                        break;
                    }
                    case CConnect:
                        break;
                    case CSend:
                        comp.send.bytes_sent = (size_t)cqe->res;
                        break;
                    case CReceive:
                        comp.recv.bytes_read = (size_t)cqe->res;
                        break;
                    case CSendTo:
                        comp.sendto.bytes_sent = (size_t)cqe->res;
                        break;
                    case CReceiveFrom:
                        comp.recvfrom.bytes_read = (size_t)cqe->res;
                        sockaddr_to_net_addr(&task->addr_storage, &comp.recvfrom.sender_addr);
                        break;
                    case CCancelled:
                    case CError:
                        break;
                }
            }

            task->active = false;
            out_buffer.data[produced++] = comp;
        }

        head++;
        atomic_store_explicit((_Atomic unsigned *)r->cq_head, head, memory_order_release);
        tail = atomic_load_explicit((_Atomic unsigned *)r->cq_tail, memory_order_acquire);
    }

    pthread_mutex_unlock(&r->lock);
    return (CountResult){.sort = Ok, .count = produced};
}

#endif
