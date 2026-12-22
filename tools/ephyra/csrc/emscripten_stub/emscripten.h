/*
 * This file is part of AtomVM.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

/*
 * Stand-in for the Emscripten headers, so that emscripten_shim.c can compile
 * the emscripten platform for the host. Only emscripten_fetch has a behavior,
 * defined in emscripten_shim.c. Everything that needs a browser does nothing.
 */

#ifndef _EPHYRA_EMSCRIPTEN_STUB_H_
#define _EPHYRA_EMSCRIPTEN_STUB_H_

#include <pthread.h>
#include <stdint.h>

#define EMSCRIPTEN_KEEPALIVE
#define EM_ASM(...) ((void) 0)
// Only used to check that XMLHttpRequest exists
#define EM_ASM_INT(...) 1

static inline double emscripten_get_now(void)
{
    return 0.0;
}

// emscripten/fetch.h
#define EMSCRIPTEN_FETCH_LOAD_TO_MEMORY 1
#define EMSCRIPTEN_FETCH_SYNCHRONOUS 64

typedef struct
{
    char requestMethod[32];
    uint32_t attributes;
} emscripten_fetch_attr_t;

typedef struct
{
    const char *url;
    const char *data;
    uint64_t numBytes;
    unsigned short status;
} emscripten_fetch_t;

void emscripten_fetch_attr_init(emscripten_fetch_attr_t *attr);
emscripten_fetch_t *emscripten_fetch(emscripten_fetch_attr_t *attr, const char *url);
int emscripten_fetch_close(emscripten_fetch_t *fetch);

// emscripten/promise.h
typedef struct _em_promise *em_promise_t;

typedef enum
{
    EM_PROMISE_FULFILL,
    EM_PROMISE_REJECT
} em_promise_result_t;

static inline em_promise_t emscripten_promise_create(void)
{
    return NULL;
}

static inline void emscripten_promise_destroy(em_promise_t promise)
{
    (void) promise;
}

// emscripten/threading.h
#define emscripten_main_runtime_thread_id() pthread_self()
#define emscripten_dispatch_to_thread(...) ((void) 0)

// emscripten/html5.h
enum
{
    EMSCRIPTEN_EVENT_BATTERYCHARGINGCHANGE,
    EMSCRIPTEN_EVENT_BATTERYLEVELCHANGE,
    EMSCRIPTEN_EVENT_BEFOREUNLOAD,
    EMSCRIPTEN_EVENT_BLUR,
    EMSCRIPTEN_EVENT_CLICK,
    EMSCRIPTEN_EVENT_DBLCLICK,
    EMSCRIPTEN_EVENT_DEVICEMOTION,
    EMSCRIPTEN_EVENT_DEVICEORIENTATION,
    EMSCRIPTEN_EVENT_FOCUS,
    EMSCRIPTEN_EVENT_FOCUSIN,
    EMSCRIPTEN_EVENT_FOCUSOUT,
    EMSCRIPTEN_EVENT_FULLSCREENCHANGE,
    EMSCRIPTEN_EVENT_GAMEPADCONNECTED,
    EMSCRIPTEN_EVENT_GAMEPADDISCONNECTED,
    EMSCRIPTEN_EVENT_KEYDOWN,
    EMSCRIPTEN_EVENT_KEYPRESS,
    EMSCRIPTEN_EVENT_KEYUP,
    EMSCRIPTEN_EVENT_MOUSEDOWN,
    EMSCRIPTEN_EVENT_MOUSEENTER,
    EMSCRIPTEN_EVENT_MOUSELEAVE,
    EMSCRIPTEN_EVENT_MOUSEMOVE,
    EMSCRIPTEN_EVENT_MOUSEOUT,
    EMSCRIPTEN_EVENT_MOUSEOVER,
    EMSCRIPTEN_EVENT_MOUSEUP,
    EMSCRIPTEN_EVENT_ORIENTATIONCHANGE,
    EMSCRIPTEN_EVENT_POINTERLOCKCHANGE,
    EMSCRIPTEN_EVENT_POINTERLOCKERROR,
    EMSCRIPTEN_EVENT_RESIZE,
    EMSCRIPTEN_EVENT_SCROLL,
    EMSCRIPTEN_EVENT_TOUCHCANCEL,
    EMSCRIPTEN_EVENT_TOUCHEND,
    EMSCRIPTEN_EVENT_TOUCHMOVE,
    EMSCRIPTEN_EVENT_TOUCHSTART,
    EMSCRIPTEN_EVENT_VISIBILITYCHANGE,
    EMSCRIPTEN_EVENT_WHEEL
};

#define emscripten_set_batterychargingchange_callback_on_thread(...) ((void) 0)
#define emscripten_set_batterylevelchange_callback_on_thread(...) ((void) 0)
#define emscripten_set_beforeunload_callback_on_thread(...) ((void) 0)
#define emscripten_set_blur_callback_on_thread(...) ((void) 0)
#define emscripten_set_click_callback_on_thread(...) ((void) 0)
#define emscripten_set_dblclick_callback_on_thread(...) ((void) 0)
#define emscripten_set_devicemotion_callback_on_thread(...) ((void) 0)
#define emscripten_set_deviceorientation_callback_on_thread(...) ((void) 0)
#define emscripten_set_focus_callback_on_thread(...) ((void) 0)
#define emscripten_set_focusin_callback_on_thread(...) ((void) 0)
#define emscripten_set_focusout_callback_on_thread(...) ((void) 0)
#define emscripten_set_fullscreenchange_callback_on_thread(...) ((void) 0)
#define emscripten_set_gamepadconnected_callback_on_thread(...) ((void) 0)
#define emscripten_set_gamepaddisconnected_callback_on_thread(...) ((void) 0)
#define emscripten_set_keydown_callback_on_thread(...) ((void) 0)
#define emscripten_set_keypress_callback_on_thread(...) ((void) 0)
#define emscripten_set_keyup_callback_on_thread(...) ((void) 0)
#define emscripten_set_mousedown_callback_on_thread(...) ((void) 0)
#define emscripten_set_mouseenter_callback_on_thread(...) ((void) 0)
#define emscripten_set_mouseleave_callback_on_thread(...) ((void) 0)
#define emscripten_set_mousemove_callback_on_thread(...) ((void) 0)
#define emscripten_set_mouseout_callback_on_thread(...) ((void) 0)
#define emscripten_set_mouseover_callback_on_thread(...) ((void) 0)
#define emscripten_set_mouseup_callback_on_thread(...) ((void) 0)
#define emscripten_set_orientationchange_callback_on_thread(...) ((void) 0)
#define emscripten_set_pointerlockchange_callback_on_thread(...) ((void) 0)
#define emscripten_set_pointerlockerror_callback_on_thread(...) ((void) 0)
#define emscripten_set_resize_callback_on_thread(...) ((void) 0)
#define emscripten_set_scroll_callback_on_thread(...) ((void) 0)
#define emscripten_set_touchcancel_callback_on_thread(...) ((void) 0)
#define emscripten_set_touchend_callback_on_thread(...) ((void) 0)
#define emscripten_set_touchmove_callback_on_thread(...) ((void) 0)
#define emscripten_set_touchstart_callback_on_thread(...) ((void) 0)
#define emscripten_set_visibilitychange_callback_on_thread(...) ((void) 0)
#define emscripten_set_wheel_callback_on_thread(...) ((void) 0)

#endif
