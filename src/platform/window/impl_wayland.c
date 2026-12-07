#include "platform/machine_info.h"

#if defined(WINDOW_SYSTEM) && (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 2)
#include <string.h> // for memset, TODO: remove?

#include "platform/window/window.h"
#include "platform/signals.h"
#include "platform/window/internal.h"
#include "platform/window/xkb_translate.h"
#include "platform/window/xdg-shell-protocol.h"

#include <unistd.h>
#include <fcntl.h> // for O_ constants
#include <sys/mman.h>
#include <sys/stat.h>
#include <linux/input.h>

// for more info, it may be good to read
//   • /usr/include/wayland-client-protocol.h
//   • /usr/include/wayland-client-core.h
//   • https://wayland-book.com/seat/keyboard.html
#include <wayland-client.h>
#include <wayland-cursor.h>
#include <xkbcommon/xkbcommon.h>
#include <xkbcommon/xkbcommon-keysyms.h>
#include "platform/window/pointer-constraints-unstable-v1-client-protocol.h"
#include "platform/window/relative-pointer-unstable-v1-client-protocol.h"


// GLOBAL DATA FOR OUR FUNCTIONS (CALLBACKS)
// ---------------------------------------- 
// The allocator for the window system
static Allocator* wsa = NULL;

// The array of currently created/extant windows
static PtrArray windows = {};

// X Keyboard Library
// ----------------------------------------
// X keyboard library global context
//   useful reference here:
//     • https://github.com/xkbcommon/libxkbcommon/blob/master/doc/quick-guide.md
//     • https://xkbcommon.org/doc/current/group__keysyms.html
static struct xkb_context* xkb_context = NULL; 
static struct xkb_keymap* xkb_keymap = NULL;


// GLOBAL WAYLAND DATA
// ---------------------------------------- 
// The wayland display represents the "connection" between this application
// and the wayland display
static struct wl_display* wl_display;

// The wayland registry represents the "mailbox" that allows the server to send
// messages to this application
static struct wl_registry* wl_registry;

static struct wl_compositor* wl_compositor;

static struct wl_shm* wl_sharer;

static struct xdg_wm_base* xdg_shell; // ??

// A seat is a group of keyboards, pointer and touch devices. This
// object is published as a global during start up, or when such a
// device is hot plugged.
struct wl_seat* seat;

// TODO (BUG)
// There technically may be more than one keyboard plugged in. We should
// gracefully handle this scenario.
static struct wl_keyboard* kb;
// TODO (MAYBE BUG) Investigate multiple pointers on wayland
static struct wl_pointer* pointer;
static struct zwp_pointer_constraints_v1* pointer_constraints;
static struct zwp_relative_pointer_manager_v1* relative_pointer_manager;
static struct wl_cursor_theme* cursor_theme;
static struct wl_cursor* default_cursor;

// ---------------------------------------- 

// The xdg surface configure event is sent by wayland whenever the window's configuration
// changes.
void xdg_surface_conf(void *data, struct xdg_surface* xdg_surface, uint32_t serial) {
    PlWindow* window = data;

    xdg_surface_ack_configure(xdg_surface, serial);
    window->configured = true;
}

// callback
void shell_ping(void* data, struct xdg_wm_base* sh, uint32_t ser) {
	xdg_wm_base_pong(sh, ser);
}

// callback: toplevel window configuration changes This includes
// - When a window is resized  
// - When a window is minimised or maximised
// - ...
void xdg_toplevel_conf(void *data, struct xdg_toplevel *top, int32_t width, int32_t height, struct wl_array* states) {
    // TODO: check that a resize actually happened.
    // TODO: check width, height >= 0
    PlWindow* window = data;
    if (window->width != (uint32_t)width || window->height != (uint32_t)height) {
        window->width = width;
        window->height = height;

        WinMessage message = (WinMessage) {
            .type = WindowResized,
            .dims.width = width,
            .dims.height = height,
        };

        window->width = width;
        window->height = height;

        push_wm(message, &window->messages);
    }
}

void xdg_toplevel_close(void *data, struct xdg_toplevel *top) {
    PlWindow* win = data;
    win->should_close = true;
}

/**
 * Keyboard Listener
 * 
 */

void kb_map(void* data, struct wl_keyboard* kb, uint32_t format, int32_t fd, uint32_t size) {
    // set xkb keymap...
    if (format != WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1)
        panic(mv_string("Wayland keyboard keymap format!"));

    char *map_shm = mmap(NULL, size, PROT_READ, MAP_PRIVATE, fd, 0);
    if (map_shm == MAP_FAILED)
        panic(mv_string("Window: mapping of fd failed in kb_map (wayland callback) failed."));

    xkb_keymap = xkb_keymap_new_from_string(xkb_context, map_shm,
                                        XKB_KEYMAP_FORMAT_TEXT_V1,
                                        XKB_KEYMAP_COMPILE_NO_FLAGS);
    munmap(map_shm, size);
    close(fd);


    PtrArray* windows = data;
    PlWindow* window = windows->data[0];
    WinMessage message = (WinMessage) {
        .type = KeymapChanged,
        .keymap = (KeyMap*)xkb_keymap,
    };
    push_wm(message, &window->messages);
}

void kb_enter(void* data, struct wl_keyboard* kb, uint32_t ser, struct wl_surface* srfc, struct wl_array* keys) {
	
}

void kb_leave(void* data, struct wl_keyboard* kb, uint32_t ser, struct wl_surface* srfc) {
	
}

void kb_key(void *data, struct wl_keyboard *kb, uint32_t ser,
            uint32_t depressed, uint32_t key, uint32_t stat) {
    RawKey outkey = scancode_to_rawkey(key);

    if (outkey != UINT32_MAX) {
        PtrArray* windows = data;

        // TODO: select currently active window!!!
        PlWindow* window = windows->data[0];
        WinMessage message = (WinMessage) {
            .type = KeyEvent,
            .key_event.key_id = outkey,
            .key_event.modifier_key_mask = 0,
            .key_event.key_pressed = stat,
        };
        push_wm(message, &window->messages);
    }
}

void kb_mod(void *data, struct wl_keyboard *kb, uint32_t serial,
            uint32_t depressed, uint32_t latched, uint32_t locked,
            uint32_t group) {


    PtrArray* windows = data;

    // TODO: select currently active window!!!
    PlWindow* window = windows->data[0];
    WinMessage message = (WinMessage) {
        .type = ModifierKeyEvent,
        .mod_event.depressed = depressed,
        .mod_event.latched = latched,
        .mod_event.locked = locked,
        .mod_event.group = group,
    };
    push_wm(message, &window->messages);
	
}

void kb_rep(void* data, struct wl_keyboard* kb, int32_t rate, int32_t del) {
	
}

// Stubs for now, implement these later.

static struct wl_keyboard_listener kb_listener = {
	.keymap = kb_map,
	.enter = kb_enter,
	.leave = kb_leave,
	.key = kb_key,
	.modifiers = kb_mod,
	.repeat_info = kb_rep
};

/**
 * Pointer Listener
 * 
 */

static void on_pointer_enter(void* data, struct wl_pointer* p, uint32_t serial, struct wl_surface* surface, wl_fixed_t sx, wl_fixed_t sy) {
    PtrArray* windows = data;
    PlWindow* window = windows->data[0];
    window->pointer_enter_serial = serial;
    if (window->cursor_mode != WindowCursorCaptured && default_cursor && window->cursor_surface) {
        struct wl_cursor_image* image = default_cursor->images[0];
        struct wl_buffer* buffer = wl_cursor_image_get_buffer(image);
        wl_surface_attach(window->cursor_surface, buffer, 0, 0);
        wl_surface_damage(window->cursor_surface, 0, 0, image->width, image->height);
        wl_surface_commit(window->cursor_surface);
        wl_pointer_set_cursor(p, serial, window->cursor_surface,
                              image->hotspot_x, image->hotspot_y);
    } else if (window->cursor_mode == WindowCursorCaptured) {
        wl_pointer_set_cursor(p, serial, NULL, 0, 0);
    }
    WinMessage message = (WinMessage) {
        .type = PointerMove,
        .pointer_move.new_pos.x = wl_fixed_to_double(sx),
        .pointer_move.new_pos.y = wl_fixed_to_double(sy),
        .pointer_move.center_pos.x = wl_fixed_to_double(sx) - (float)window->width * 0.5f,
        .pointer_move.center_pos.y = wl_fixed_to_double(sy) - (float)window->height * 0.5f,
    };
    push_wm(message, &window->messages);
}

static void on_pointer_leave(void* data, struct wl_pointer* p, uint32_t serial, struct wl_surface* surface) {
    PtrArray* windows = data;
    PlWindow* window = windows->data[0];
    window->pointer_enter_serial = 0;
}

static void on_pointer_motion(void* data, struct wl_pointer* p, uint32_t time, wl_fixed_t sx, wl_fixed_t sy) {
    PtrArray* windows = data;

    // TODO: select currently active window!!!
    PlWindow* window = windows->data[0];

    if (window->cursor_mode == WindowCursorCaptured) return;

    WinMessage message = (WinMessage) {
        .type = PointerMove,
        .pointer_move.new_pos.x = wl_fixed_to_double(sx),
        .pointer_move.new_pos.y = wl_fixed_to_double(sy),
        .pointer_move.center_pos.x = wl_fixed_to_double(sx) - (float)window->width * 0.5f,
        .pointer_move.center_pos.y = wl_fixed_to_double(sy) - (float)window->height * 0.5f,
    };

    push_wm(message, &window->messages);
}

static void on_relative_motion(void* data, struct zwp_relative_pointer_v1* relative,
                               uint32_t time_hi, uint32_t time_lo,
                               wl_fixed_t dx, wl_fixed_t dy,
                               wl_fixed_t dx_unaccelerated, wl_fixed_t dy_unaccelerated) {
    PlWindow* window = data;
    if (window->cursor_mode != WindowCursorCaptured) return;
    WinMessage message = (WinMessage) {
        .type = PointerDelta,
        .pointer_delta.dx = (float)wl_fixed_to_double(dx_unaccelerated),
        .pointer_delta.dy = (float)wl_fixed_to_double(dy_unaccelerated),
    };
    push_wm(message, &window->messages);
}

static const struct zwp_relative_pointer_v1_listener relative_pointer_listener = {
    .relative_motion = on_relative_motion,
};

static void on_pointer_button(void* data, struct wl_pointer* p, uint32_t s, uint32_t t, uint32_t b, uint32_t st) {
    PtrArray* windows = data;
    PlWindow* window = windows->data[0];
    uint32_t button = b == BTN_LEFT ? 0 : b == BTN_RIGHT ? 1 : b == BTN_MIDDLE ? 2 : UINT32_MAX;
    if (button == UINT32_MAX) return;

    WinMessage message = (WinMessage) {
        .type = PointerButton,
        .pointer_button.button = button,
        .pointer_button.pressed = st == WL_POINTER_BUTTON_STATE_PRESSED,
    };
    push_wm(message, &window->messages);
}
static void on_pointer_frame(void* data, struct wl_pointer* p) {};

static void on_pointer_axis(void* data, struct wl_pointer* p, uint32_t t, uint32_t a, wl_fixed_t v) {};
static void on_pointer_axis_source(void* data, struct wl_pointer* p, uint32_t s) {};
static void on_pointer_axis_stop(void* data, struct wl_pointer* p, uint32_t t, uint32_t a) {};
static void on_pointer_axis_discrete(void* data, struct wl_pointer* p, uint32_t a, int32_t d2) {};

static struct wl_pointer_listener pointer_listener = {
    .enter = on_pointer_enter,
    .leave = on_pointer_leave,
    .motion = on_pointer_motion,
    .button = on_pointer_button,
    .frame = on_pointer_frame,
    .axis = on_pointer_axis,
    .axis_source = on_pointer_axis_source,
    .axis_stop = on_pointer_axis_stop,
    .axis_discrete = on_pointer_axis_discrete,
};

void seat_capabilities(void* data, struct wl_seat* seat, uint32_t cap) {
	if (cap & WL_SEAT_CAPABILITY_KEYBOARD && !kb) {
		kb = wl_seat_get_keyboard(seat);
		wl_keyboard_add_listener(kb, &kb_listener, data);
	}
	if (cap & WL_SEAT_CAPABILITY_POINTER && !pointer) {
		pointer = wl_seat_get_pointer(seat);
		wl_pointer_add_listener(pointer, &pointer_listener, data);
	}
}

void seat_name(void* data, struct wl_seat* seat, const char* name) {
		
}

static struct xdg_surface_listener xdg_listener = (struct xdg_surface_listener) {
    .configure = xdg_surface_conf,
};

static struct xdg_toplevel_listener toplevel_listener = (struct xdg_toplevel_listener) {
    .configure = xdg_toplevel_conf,
    .close = xdg_toplevel_close,
};

struct xdg_wm_base_listener shell_listener = {
	.ping = shell_ping
};

struct wl_seat_listener seat_listener = {
	.capabilities = seat_capabilities,
    .name = seat_name,
};

void reg_glob_rem(void *data, struct wl_registry *reg, uint32_t name) {
    // TODO? remove 
}

// what globals we need (consistent between server and client)
void reg_glob(void *data, struct wl_registry *reg, uint32_t name, const char *intf, uint32_t v) {
    String resource_name = mv_string(intf);

    // We need the compositor, which is what we grab surfaces (windows) from:
    if (string_cmp(resource_name, mv_string(wl_compositor_interface.name)) == 0) {
        wl_compositor = wl_registry_bind(reg, name, &wl_compositor_interface, 4); // 4 = version 4
    } else if (string_cmp(resource_name, mv_string(wl_shm_interface.name)) == 0) {
		wl_sharer = wl_registry_bind(reg, name, &wl_shm_interface, 1);
    } else if (string_cmp(resource_name, mv_string(xdg_wm_base_interface.name)) == 0) {
		xdg_shell = wl_registry_bind(reg, name, &xdg_wm_base_interface, 1);
		xdg_wm_base_add_listener(xdg_shell, &shell_listener, 0);
	} else if (!strcmp(intf, wl_seat_interface.name)) {
		seat = wl_registry_bind(reg, name, &wl_seat_interface, 1);
		wl_seat_add_listener(seat, &seat_listener, data);
    } else if (!strcmp(intf, zwp_pointer_constraints_v1_interface.name)) {
        pointer_constraints = wl_registry_bind(reg, name,
            &zwp_pointer_constraints_v1_interface, 1);
    } else if (!strcmp(intf, zwp_relative_pointer_manager_v1_interface.name)) {
        relative_pointer_manager = wl_registry_bind(reg, name,
            &zwp_relative_pointer_manager_v1_interface, 1);
	}
}

static struct wl_registry_listener wl_listener = (struct wl_registry_listener) {
    .global = reg_glob,
    .global_remove = reg_glob_rem,
};

struct wl_display *get_wl_display() {
    return wl_display;
}

static void win_buffer_release(void* data, struct wl_buffer* wl_buffer) {
    WinBuffer* buf = (WinBuffer*)data;
    buf->busy = false;
}

static const struct wl_buffer_listener buffer_listener = {
    .release = win_buffer_release,
};

static bool create_win_buffer(PlWindow* win, WinBuffer* buf, uint32_t width, uint32_t height) {
    uint32_t stride_bytes = width * sizeof(uint32_t);
    size_t size = (size_t)stride_bytes * height;

    /* 1. Create an anonymous shared memory file descriptor */
    // 
    int fd = memfd_create("wayland_shm_buffer", MFD_CLOEXEC);
    if (fd < 0) return false;

    if (ftruncate(fd, size) < 0) {
        close(fd);
        return false;
    }

    /* 2. Map memory into caller's address space */
    uint32_t* pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (pixels == MAP_FAILED) {
        close(fd);
        return false;
    }

    /* 3. Create Wayland SHM pool and buffer wrapper */
    struct wl_shm_pool* pool = wl_shm_create_pool(wl_sharer, fd, size);
    struct wl_buffer* wl_buf = wl_shm_pool_create_buffer(
        pool,
        0,                  /* Offset */
        width,
        height,
        stride_bytes,       /* Stride in bytes */
        WL_SHM_FORMAT_XRGB8888
    );
    wl_shm_pool_destroy(pool);

    *buf = (WinBuffer) {
        .wl_buf = wl_buf,
        .pixels = pixels,
        .memsize = size,
        .width = width,
        .height = height,
        .busy = false,
        .fd = fd,
    };

    /* Listen for release events from compositor */
    wl_buffer_add_listener(wl_buf, &buffer_listener, buf);
    return true;
}

static void destroy_win_buffer(WinBuffer* buf) {
    if (buf->wl_buf) {
        wl_buffer_destroy(buf->wl_buf);
        buf->wl_buf = NULL;
    }
    if (buf->pixels) {
        munmap(buf->pixels, buf->memsize);
        buf->pixels = NULL;
    }
    if (buf->fd > 0) {
        close(buf->fd);
    };
    *buf = (WinBuffer){};
}

int pl_init_window_system(Allocator* a) {
    wsa = a;
    wl_display = wl_display_connect(NULL);
    if (!wl_display) return 1;
    xkb_context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (!xkb_context) return 1;

    windows = mk_ptr_array(1, wsa);

    wl_registry = wl_display_get_registry(wl_display);
    wl_registry_add_listener(wl_registry, &wl_listener, &windows);

    wl_display_roundtrip(wl_display); // tell the server that we are looking for data
    cursor_theme = wl_cursor_theme_load(NULL, 24, wl_sharer);
    if (cursor_theme) default_cursor = wl_cursor_theme_get_cursor(cursor_theme, "left_ptr");
    return 0;
}

void pl_teardown_window_system() {
    if (cursor_theme) wl_cursor_theme_destroy(cursor_theme);
    if (relative_pointer_manager) zwp_relative_pointer_manager_v1_destroy(relative_pointer_manager);
    if (pointer_constraints) zwp_pointer_constraints_v1_destroy(pointer_constraints);
    wl_display_disconnect(wl_display);
}

PlWindow* pl_create_window(String name, int width, int height) {
    PlWindow* window = mem_alloc(sizeof(PlWindow), wsa);
    *window = (PlWindow) {
        .width = width,
        .height = height,
        .name = name,
        .should_close = false,
        .cursor_mode = WindowCursorNormal,
        .cursor_surface = wl_compositor_create_surface(wl_compositor),
        .messages = mk_wm_array(8, wsa),
    };

    struct wl_surface* surface = wl_compositor_create_surface(wl_compositor);
    window->surface = surface;
    // TODO (BUG) : check to ensure surface was created

    struct xdg_surface* xsurface = xdg_wm_base_get_xdg_surface(xdg_shell, surface);
    window->xdg_surface = xsurface;
    xdg_surface_add_listener(xsurface, &xdg_listener, window);

    struct xdg_toplevel* top = xdg_surface_get_toplevel(xsurface);
    window->toplevel = top;
    xdg_toplevel_add_listener(top, &toplevel_listener, window);

    // TODO (INVESTIGATE BUG): check the encoding used by wayland - if not
    // UTF-8, convert!
    char* c_name = to_c_string(name, wsa);
    xdg_toplevel_set_title(top, c_name);
    mem_free(c_name, wsa);

    /* Trigger initial layout calculation on compositor */
    wl_surface_commit(surface);

    /* Flush requests to the socket so the compositor receives the commit immediately */
    wl_display_flush(wl_display);

    while (!window->configured)  {
        // When the window is not configured, we use the (blocking) 
        // roundtrip() function. 
        wl_display_roundtrip(wl_display);
    }

    push_ptr(window, &windows);
    return window;
}

void pl_destroy_window(PlWindow *window) {
    pl_set_cursor_mode(window, WindowCursorNormal);
    if (window->relative_pointer) zwp_relative_pointer_v1_destroy(window->relative_pointer);
    if (window->locked_pointer) zwp_locked_pointer_v1_destroy(window->locked_pointer);
    if (window->confined_pointer) zwp_confined_pointer_v1_destroy(window->confined_pointer);
    if (window->cursor_surface) wl_surface_destroy(window->cursor_surface);
    for (size_t i = 0; i < 2; i++) {
        destroy_win_buffer(&window->render.buffers[i]);
    }

    // TODO (BUG INVESTIGATE): we may be leaking the shared memory in window->pixles!
    xdg_toplevel_destroy(window->toplevel);
    xdg_surface_destroy(window->xdg_surface);
    wl_surface_destroy(window->surface);

    sdelete_wm_array(window->messages);
    mem_free(window, wsa);
}

bool pl_window_should_close(PlWindow *window) {
    return window->should_close;
}

void pl_set_cursor_mode(PlWindow* window, WindowCursorMode mode) {
    if (!window || window->cursor_mode == mode) return;
    WindowCursorMode requested_mode = mode;
    if ((mode == WindowCursorConfined && !pointer_constraints) ||
        (mode == WindowCursorCaptured && (!pointer_constraints || !relative_pointer_manager))) {
        mode = WindowCursorNormal;
    }

    if (window->relative_pointer) {
        zwp_relative_pointer_v1_destroy(window->relative_pointer);
        window->relative_pointer = NULL;
    }
    if (window->locked_pointer) {
        zwp_locked_pointer_v1_destroy(window->locked_pointer);
        window->locked_pointer = NULL;
    }
    if (window->confined_pointer) {
        zwp_confined_pointer_v1_destroy(window->confined_pointer);
        window->confined_pointer = NULL;
    }

    window->cursor_mode = requested_mode;
    if (pointer && window->pointer_enter_serial) {
        if (mode == WindowCursorCaptured) {
            wl_pointer_set_cursor(pointer, window->pointer_enter_serial, NULL, 0, 0);
        } else if (default_cursor && window->cursor_surface) {
            struct wl_cursor_image* image = default_cursor->images[0];
            wl_surface_attach(window->cursor_surface,
                wl_cursor_image_get_buffer(image), 0, 0);
            wl_surface_damage(window->cursor_surface, 0, 0, image->width, image->height);
            wl_surface_commit(window->cursor_surface);
            wl_pointer_set_cursor(pointer, window->pointer_enter_serial,
                window->cursor_surface, image->hotspot_x, image->hotspot_y);
        }
    }

    if (!pointer_constraints || !pointer) return;
    if (mode == WindowCursorConfined) {
        window->confined_pointer = zwp_pointer_constraints_v1_confine_pointer(
            pointer_constraints, window->surface, pointer, NULL,
            ZWP_POINTER_CONSTRAINTS_V1_LIFETIME_PERSISTENT);
    } else if (mode == WindowCursorCaptured) {
        window->locked_pointer = zwp_pointer_constraints_v1_lock_pointer(
            pointer_constraints, window->surface, pointer, NULL,
            ZWP_POINTER_CONSTRAINTS_V1_LIFETIME_PERSISTENT);
        if (relative_pointer_manager) {
            window->relative_pointer = zwp_relative_pointer_manager_v1_get_relative_pointer(
                relative_pointer_manager, pointer);
            zwp_relative_pointer_v1_add_listener(window->relative_pointer,
                &relative_pointer_listener, window);
        }
    }
    wl_surface_commit(window->surface);
    wl_display_flush(wl_display);
}

WinMessageSlice pl_poll_events(PlWindow* window, Allocator* a) {
    wl_display_dispatch_pending(wl_display);
    WinMessageArray out = scopy_wm_array(window->messages, a);
    window->messages.len = 0;
    return (WinMessageSlice){.data = out.data, .len = out.len};
}

FrameBufferOption acquire_framebuffer(PlWindow* window) {
    if (!window || window->width == 0 || window->height == 0 ||
        window->render.claimed_by_hedron || window->render.claimed_by_cpu ||
        !window->configured) {
        return (FrameBufferOption){.type = None};
    }

    uint32_t w = window->width;
    uint32_t h = window->height;

    wl_display_dispatch_pending(wl_display);

    /* Ping-pong to the next backbuffer. */
    uint32_t idx = (window->render.current_buffer + 1) % 2;
    WinBuffer* buf = &window->render.buffers[idx];

    while (buf->busy) {
        if (wl_display_dispatch(wl_display) < 0) {
            return (FrameBufferOption){.type = None};
        }
    }

    /* Resize buffer if window dimensions changed */
    bool size_changed = (buf->width != w) | (buf->height != h);
    if (!buf->pixels || size_changed) {
        size_t required_bytes = w * h * sizeof(uint32_t);
        if (buf->memsize < required_bytes) {
            // Need to recreate buffer with larger allocation
            destroy_win_buffer(buf);
            if (!create_win_buffer(window, buf, w, h)) {
                return (FrameBufferOption){.type = None};
            }
        } else {
            /* 
             * Capacity is sufficient (e.g. window shrank)!
             * Just destroy the old wl_buffer handle and create a new one 
             * with the updated (smaller) width and height.
             */
            if (buf->wl_buf) {
                wl_buffer_destroy(buf->wl_buf);
            }

            struct wl_shm_pool* pool = wl_shm_create_pool(wl_sharer, buf->fd, buf->memsize);
            buf->wl_buf = wl_shm_pool_create_buffer(
                pool,
                0,                  /* Offset */
                w,                  /* New width */
                h,                  /* New height */
                w * sizeof(uint32_t),/* Stride in bytes */
                WL_SHM_FORMAT_XRGB8888
            );
            wl_shm_pool_destroy(pool);
            wl_buffer_add_listener(buf->wl_buf, &buffer_listener, buf);

            buf->width = w;
            buf->height = h;
        }
    }

    /* Populate user view */
    window->render.current_buffer = idx;
    window->render.claimed_by_cpu = true;
    return (FrameBufferOption) {
        .type = Some,
        .val = {
            .pixels = buf->pixels,
            .width  = w,
            .height = h,
            .stride = w, /* Stride in pixels */
        },
    };
}

void present_framebuffer(FrameBuffer frame, PlWindow* window) {
    if (!window || !frame.pixels) {
        return;
    }

    WinBuffer* buf = &window->render.buffers[window->render.current_buffer];

    /* Mark buffer busy until compositor sends release event */
    buf->busy = true;

    /* Attach, damage (mark whole area dirty), and commit */
    wl_surface_attach(window->surface, buf->wl_buf, 0, 0);
    wl_surface_damage_buffer(
        window->surface,
        0, 0,
        (int32_t)frame.width,
        (int32_t)frame.height
    );
    wl_surface_commit(window->surface);

    /* Flush out queued protocol requests to the Wayland socket */
    wl_display_flush(wl_display);
    window->render.claimed_by_cpu = false;
}

KeyboardState* create_keyboard_state(KeyMap* map) {
    struct xkb_keymap* keymap = (void*)map;
    struct xkb_state* state = xkb_state_new(keymap);
    if (!state)
        panic(mv_string("Failed to create xkb state"));
    return (KeyboardState*)state;
}

void destroy_keyboard_state(KeyboardState* state) {
    struct xkb_state* xstate = (void*)state;
    xkb_state_unref(xstate);
}

KeyMap* get_keymap() {
    return (KeyMap*) xkb_keymap;
}

void update_keystate_key(RawKey raw, uint32_t modifier_mask, bool is_pressed, KeyboardState* state) {
    struct xkb_state* kstate = (void*)state;

    xkb_keycode_t keycode = rawkey_to_scancode(raw) + 8;

    // TODO (Investigate): check for if the 'changed' should be used anywhere?
    //enum xkb_state_component changed;
    if (is_pressed) {
        xkb_state_update_key(kstate, keycode, XKB_KEY_DOWN);
    } else {
        xkb_state_update_key(kstate, keycode, XKB_KEY_UP);
    }

}

void update_keystate_modifiers(uint32_t depressed, uint32_t latched, uint32_t locked, uint32_t group, KeyboardState* state) {
    struct xkb_state* kstate = (void*)state;
    xkb_state_update_mask(kstate, depressed, latched, locked, 0, 0, group);
}

Key get_key(RawKey raw, KeyboardState* state) {
    struct xkb_state* kstate = (void*)state;
    uint32_t keycode = rawkey_to_scancode(raw) + 8;
    xkb_keysym_t keysym = xkb_state_key_get_one_sym(kstate, keycode);
    return translate_xkb_keycode(keysym);
}

#endif
