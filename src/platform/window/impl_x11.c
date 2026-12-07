#include "platform/machine_info.h"

#if defined(WINDOW_SYSTEM) && (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 1)

// TODO: investigate whehter to use XCB over xlib?

#include "platform/window/window.h"
#include "platform/window/internal.h"
#include "platform/signals.h"
#include "platform/window/xkb_translate.h"

#include "data/stringify.h"

#include <X11/Xlib.h>
#include <X11/XKBlib.h>
#include <unistd.h>

static Allocator* wsa;

static Display* x11_display = NULL;

static bool initialized = false;

Atom WM_DELETE_WINDOW;

// Internal
// ------------

Display* get_x11_display() {
    return x11_display;
}

static Cursor create_invisible_cursor(Window window) {
    static char empty_bits[] = {0};
    Pixmap bitmap = XCreateBitmapFromData(x11_display, window, empty_bits, 1, 1);
    XColor black = {0};
    Cursor cursor = XCreatePixmapCursor(x11_display, bitmap, bitmap, &black, &black, 0, 0);
    XFreePixmap(x11_display, bitmap);
    return cursor;
}

// External
// ------------

int pl_init_window_system(Allocator* a) {
    wsa = a;
    x11_display = XOpenDisplay(NULL);

    if (x11_display == NULL) {
        return 1;
    }

	WM_DELETE_WINDOW = XInternAtom(x11_display, "WM_DELETE_WINDOW", False);
    return 0;
}

void pl_teardown_window_system() {
    XCloseDisplay(x11_display);
}

PlWindow* pl_create_window(String name, int width, int height) {
    PlWindow* win = mem_alloc(sizeof(PlWindow), wsa);
    if (win == NULL) return win;

    int blackColour = BlackPixel(x11_display, DefaultScreen(x11_display));

    Window xwin = XCreateSimpleWindow(x11_display, DefaultRootWindow(x11_display), 0, 0, width, height, 0, blackColour, blackColour);
	XSetWMProtocols(x11_display, xwin, &WM_DELETE_WINDOW, 1);

    XMapWindow(x11_display, xwin);
    XSelectInput(x11_display, xwin, KeyPressMask | ButtonPressMask | ButtonReleaseMask |
                 PointerMotionMask | StructureNotifyMask);
    XMapRaised(x11_display, xwin);
    XFlush(x11_display);

    *win = (PlWindow) {
        .x11_window = xwin,
        .width = width,
        .height = height,
        .should_close = false,
        .cursor_mode = WindowCursorNormal,
    };
    win->invisible_cursor = create_invisible_cursor(xwin);
    
    return win;
}

void pl_destroy_window(PlWindow *window) {
    pl_set_cursor_mode(window, WindowCursorNormal);
    XUngrabPointer(x11_display, CurrentTime);
    if (window->invisible_cursor) XFreeCursor(x11_display, window->invisible_cursor);
   XUnmapWindow(x11_display, window->x11_window);
   XDestroyWindow(x11_display, window->x11_window);
   XFlush(x11_display);
   mem_free(window, wsa);
}

bool pl_window_should_close(PlWindow *window) {
    return window->should_close;
}

void pl_set_cursor_mode(PlWindow* window, WindowCursorMode mode) {
    if (!window || window->cursor_mode == mode) return;
    XUngrabPointer(x11_display, CurrentTime);
    window->ignore_warp = false;

    if (mode == WindowCursorNormal) {
        XUndefineCursor(x11_display, window->x11_window);
    } else {
        Cursor cursor = mode == WindowCursorCaptured ? window->invisible_cursor : None;
        int result = XGrabPointer(x11_display, window->x11_window, True,
            ButtonPressMask | ButtonReleaseMask | PointerMotionMask,
            GrabModeAsync, GrabModeAsync, window->x11_window, cursor, CurrentTime);
        if (result != GrabSuccess) {
            window->cursor_mode = WindowCursorNormal;
            return;
        }
        if (mode == WindowCursorCaptured) {
            XDefineCursor(x11_display, window->x11_window, window->invisible_cursor);
            int center_x = (int)(window->width / 2);
            int center_y = (int)(window->height / 2);
            window->ignore_warp = true;
            XWarpPointer(x11_display, None, window->x11_window, 0, 0, 0, 0, center_x, center_y);
        }
    }
    window->cursor_mode = mode;
    XFlush(x11_display);
}

#include <stdio.h>
WinMessageSlice pl_poll_events(PlWindow* window, Allocator* a) {
    WinMessageArray out = mk_wm_array(8, a);
    XEvent event;
    if (!initialized) {
        initialized = true;
        // 1. Initialize the XKB extension
        int xkb_major = XkbMajorVersion;
        int xkb_minor = XkbMinorVersion;
        int xkb_opcode, xkb_event, xkb_error;

        if (XkbQueryExtension(x11_display, &xkb_opcode, &xkb_event, &xkb_error, &xkb_major, &xkb_minor)) {
            // 2. Fetch the initial keymap description
            XkbDescPtr xkb_desc = XkbGetMap(x11_display, XkbAllMapComponentsMask, XkbUseCoreKbd);
    
            if (xkb_desc) {
                // 3. Manually trigger your internal event so it matches Wayland's startup behavior
                WinMessage message = (WinMessage) {
                    .type = KeymapChanged,
                    .keymap = (KeyMap*)xkb_desc,
                };
                push_wm(message, &out);
        
                // Clean up description if your internal event copies what it needs
                XkbFreeKeyboard(xkb_desc, XkbAllComponentsMask, True);
            }
        }
    }
    
    while (XCheckWindowEvent(x11_display, window->x11_window,
                             ButtonPressMask | ButtonReleaseMask | PointerMotionMask |
                             StructureNotifyMask, &event)) {
        switch (event.type) {
        case DestroyNotify:
            window->should_close = true;
            break;
        case ButtonPress:
        case ButtonRelease: {
            uint32_t button = event.xbutton.button == Button1 ? 0 :
                              event.xbutton.button == Button3 ? 1 :
                              event.xbutton.button == Button2 ? 2 :
                              event.xbutton.button - 1;
            WinMessage message = (WinMessage) {
                .type = PointerButton,
                .pointer_button.button = button,
                .pointer_button.pressed = event.type == ButtonPress,
            };
            push_wm(message, &out);
            break;
        }
        case MotionNotify: {
            if (window->cursor_mode == WindowCursorCaptured) {
                int center_x = (int)(window->width / 2);
                int center_y = (int)(window->height / 2);
                if (window->ignore_warp && event.xmotion.x == center_x && event.xmotion.y == center_y) {
                    window->ignore_warp = false;
                    break;
                }
                int dx = event.xmotion.x - center_x;
                int dy = event.xmotion.y - center_y;
                if (dx != 0 || dy != 0) {
                    WinMessage message = (WinMessage) {
                        .type = PointerDelta,
                        .pointer_delta.dx = (float)dx,
                        .pointer_delta.dy = (float)dy,
                    };
                    push_wm(message, &out);
                }
                window->ignore_warp = true;
                XWarpPointer(x11_display, None, window->x11_window, 0, 0, 0, 0, center_x, center_y);
                break;
            }
            WinMessage message = (WinMessage) {
                .type = PointerMove,
                .pointer_move.new_pos.x = event.xmotion.x,
                .pointer_move.new_pos.y = event.xmotion.y,
                .pointer_move.center_pos.x = (float)event.xmotion.x - (float)window->width * 0.5f,
                .pointer_move.center_pos.y = (float)event.xmotion.y - (float)window->height * 0.5f,
            };
            push_wm(message, &out);
            break;
        }
        case ConfigureNotify: {
            uint32_t width = event.xconfigure.width;
            uint32_t height = event.xconfigure.height;
            if (window->height != height || window->width != width) {
                WinMessage message = (WinMessage) {
                    .type = WindowResized,
                    .dims.width = width,
                    .dims.height = height,
                };
                push_wm(message, &out);
                window->width = width;
                window->height = height;
            }
            break;
        }

        // The following events are ones that we have determined can be safely
        // ignored, i.e. they do not need to be acted on AND are not exposed in
        // Relic's windowing library
        case ReparentNotify:
        case MapNotify:
            break;
        default: {
            String message = string_cat(mv_string("unknown X11 event received with type: "), string_int(event.type, a), a);
            panic(message);
        }
        }
    }

    while (XPending(x11_display) > 0) {
        XEvent event;
        XNextEvent(x11_display, &event);

        // TODO: for multiple windows, need to associate X window with platform window  
        //   pointer, which we retrieve with the call below:

        /*
        PlWindow* pl_window;
        if (XFindContext(x11_display,
                         event.xany.window,
                         x11.context,
                         (XPointer*) &pl_window) != 0) {
            return;
        }
        */
        switch (event.type) {
        case KeyPress:
        case KeyRelease: {
            WinMessage message = {
                .type = KeyEvent,
                .key_event.key_id = scancode_to_rawkey(event.xkey.keycode - 8),
                .key_event.modifier_key_mask = 0,
                .key_event.key_pressed = event.type == KeyPress,
            };
            push_wm(message, &out);
            break;
        }

        // This is an event for a window that has already been destroyed
        case ClientMessage: {
            if ((Atom)event.xclient.data.l[0] == WM_DELETE_WINDOW) {
                window->should_close = 1;
            }
            break;
        }
        default: {
            printf("unprocessed event with type: %d\n", event.type);
        }
        }
    }
    WinMessageSlice return_val = {
        .data = out.data,
        .len = out.len,
    };
    return return_val;
}

// Key handling: 
struct KeyboardState {
    uint8_t keys[256];
};


KeyboardState* create_keyboard_state(KeyMap *keymap) {
    KeyboardState* keystate = mem_alloc(sizeof(KeyboardState), wsa);
    for (size_t i = 0; i < 256; i++) {
        keystate->keys[i] = 0;
    }
    return keystate;
}

void destroy_keyboard_state(KeyboardState* state) {
    mem_free(state, wsa);
}

void update_keystate_key(RawKey raw, uint32_t modifier_mask, bool is_pressed, KeyboardState *state) {
    state->keys[raw] = is_pressed;
}
void update_keystate_modifiers(uint32_t depressed, uint32_t latched, uint32_t locked, uint32_t group, KeyboardState *state) {
    // TODO: implement me!
}

Key get_key(RawKey raw, KeyboardState* state) {
    //KeyboardState* kstate = (void*)state;
    // TODO: get shift state from keyboard...
    KeyCode keycode = rawkey_to_scancode(raw) + 8;
    KeySym keysym = XkbKeycodeToKeysym(x11_display, keycode, 0, 0);
    return translate_xkb_keycode(keysym);
}

#endif
