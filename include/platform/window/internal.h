#include "data/meta/array_header.h"
#include "data/string.h"

#include "platform/machine_info.h"
#include "platform/window/window.h"

ARRAY_HEADER(WinMessage, wm, WinMessage)

#ifndef WINDOW_SYSTEM
// Not using a window system!
struct PlWindow {};

#elif (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 1)
#include <X11/Xlib.h>

Display* get_x11_display();

typedef struct {
    bool claimed_by_hedron;
    bool claimed_by_cpu;
} WindowRenderData;

struct PlWindow {
    Window x11_window;
    uint32_t width;
    uint32_t height;

    WindowRenderData render;

    // Internal state (used by us!)
    bool should_close;
    WindowCursorMode cursor_mode;
    bool ignore_warp;
    Cursor invisible_cursor;
};

#elif (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 2)
#include <wayland-client.h>

struct wl_display* get_wl_display();
struct zwp_locked_pointer_v1;
struct zwp_confined_pointer_v1;
struct zwp_relative_pointer_v1;
struct wl_cursor;
struct wl_cursor_theme;

typedef struct {
    struct wl_buffer* wl_buf;
    uint32_t* pixels;
    size_t memsize;
    size_t width;
    size_t height;
    bool busy;
    int fd;
} WinBuffer;

typedef struct {
    bool claimed_by_hedron;
    bool claimed_by_cpu;
    uint32_t current_buffer;
    WinBuffer buffers[2];
} WindowRenderData;

struct PlWindow {
    struct wl_surface* surface; // Window surface (from compositor)
    struct xdg_toplevel* toplevel; // This represents the window, and allows us
                                   // to do things like interact with header
                                   // bars (if they exist) etc.
    struct xdg_surface* xdg_surface; // ??

    String name;
    uint32_t width;
    uint32_t height;

    WindowRenderData render;

    // Internal state (used by us!)
    bool configured;
    bool should_close;
    WindowCursorMode cursor_mode;
    bool ignore_warp;
    uint32_t pointer_enter_serial;
    struct zwp_locked_pointer_v1* locked_pointer;
    struct zwp_confined_pointer_v1* confined_pointer;
    struct zwp_relative_pointer_v1* relative_pointer;
    struct wl_surface* cursor_surface;
    WinMessageArray messages;
};

#elif OS_FAMILY == WINDOWS

#include <windows.h>

typedef struct {
    bool claimed_by_hedron;
    bool claimed_by_cpu;
    uint32_t* pixels;
    size_t memsize;
} WindowRenderData;

struct PlWindow {
    HWND impl;
    bool should_close;
    WinMessageArray messages;

    uint32_t width;
    uint32_t height;
    WindowCursorMode cursor_mode;
    bool ignore_warp;
    bool cursor_hidden;

    WindowRenderData render;
};

#else
#error "Unrecognized OS"
#endif
