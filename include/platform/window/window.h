#ifndef __PLATFORM_WINDOW_WINDOW_H
#define __PLATFORM_WINDOW_WINDOW_H

#include "data/meta/slice_header.h"
#include "data/string.h"
#include "data/option.h"

#include "platform/window/keycodes.h"

typedef struct PlWindow PlWindow;

// Initialize the window system
// returns zero on success, exit code on failure
int pl_init_window_system(Allocator* a);
void pl_teardown_window_system();

PlWindow* pl_create_window(String name, int width, int height);
void pl_destroy_window(PlWindow* window);

bool pl_window_should_close(PlWindow* window);

typedef enum {
    WindowCursorNormal,
    WindowCursorConfined,
    WindowCursorCaptured,
} WindowCursorMode;

// Normal leaves the pointer unchanged; Confined keeps it in the client area;
// Captured hides and locks it while reporting unbounded pointer-delta events.
void pl_set_cursor_mode(PlWindow* window, WindowCursorMode mode);

typedef enum : uint64_t {
    WindowResized,
    KeyEvent,
    ModifierKeyEvent,
    KeymapChanged,
    PointerMove,
    PointerButton,
    PointerDelta,
} MessageType;

typedef struct {
    // Relative to top-left of the client window.
    float x;
    float y;
} PointerPos;

typedef struct {
    RawKey key_id;
    uint32_t modifier_key_mask;
    bool key_pressed;
} KeyEventData;

typedef struct {
    uint32_t depressed;
    uint32_t latched;
    uint32_t locked;
    uint32_t group;
} ModifierKeyEventData;

typedef struct {
    uint32_t width;
    uint32_t height;
} WindowDimensions;

typedef struct {
    PointerPos new_pos;
    PointerPos center_pos;
} PointerMoveEvent;

typedef struct {
    uint32_t button;
    bool pressed;
} PointerButtonEvent;

typedef struct {
    float dx;
    float dy;
} PointerDeltaEvent;

typedef struct KeyMap KeyMap;
typedef struct KeyboardState KeyboardState;

typedef struct {
    MessageType type;
    union {
        WindowDimensions dims;
        KeyEventData key_event;
        ModifierKeyEventData mod_event;
        KeyMap* keymap;
        PointerMoveEvent pointer_move;
        PointerButtonEvent pointer_button;
        PointerDeltaEvent pointer_delta;
    };
} WinMessage;

SLICE_TYPE(WinMessage, WinMessage);

// TODO (IMPROVEMENT):
//  - separate window events from regular events?
//  - add window ID to window events?
WinMessageSlice pl_poll_events(PlWindow* window, Allocator* a);

typedef struct {
    uint32_t* pixels;
    uint64_t memsize;
    uint32_t width;
    uint32_t height;
    uint32_t stride;
} FrameBuffer;

typedef struct {
    uint32_t x;
    uint32_t y;
    uint32_t width;
    uint32_t height;
} DamageRect;

OPTION_TYPE(FrameBuffer, FrameBuffer)

/**
 * Used when CPU rendering to windows. 
 */
FrameBufferOption acquire_framebuffer(PlWindow* window);
void present_framebuffer(FrameBuffer frame, PlWindow* window);

/**
 * Human interaction.
 */
// TODO: cursor visibility, cursor locking

KeyboardState* create_keyboard_state(KeyMap* keymap);
void destroy_keyboard_state(KeyboardState*);

void update_keystate_key(RawKey raw, uint32_t modifier_mask, bool is_pressed, KeyboardState* state);
void update_keystate_modifiers(uint32_t depressed, uint32_t latched, uint32_t locked, uint32_t group, KeyboardState* state);

// TODO: query keystate for whether a key is pressed.

// TODO: what about multiple unicocde characters?
Key get_key(RawKey raw, KeyboardState* state);



#endif
