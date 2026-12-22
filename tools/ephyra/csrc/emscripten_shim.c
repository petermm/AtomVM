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
 * Host build of the emscripten platform's module loading, for Ephyra.
 *
 * sys.c and main.c are compiled as they are, against the headers in
 * emscripten_stub. The rest of the runtime is the generic_unix one, so the
 * sys_* functions of the emscripten platform get another name, and they are
 * only called by the emscripten main.c.
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include <emscripten/fetch.h>

#define sys_get_next_tracked_object_key emscripten_sys_get_next_tracked_object_key
#define sys_promise_resolve_int_and_destroy emscripten_sys_promise_resolve_int_and_destroy
#define sys_promise_resolve_str_and_destroy emscripten_sys_promise_resolve_str_and_destroy
#define sys_remove_tracked_object emscripten_sys_remove_tracked_object
#define sys_init_platform emscripten_sys_init_platform
#define sys_stop_select_thread emscripten_sys_stop_select_thread
#define sys_free_platform emscripten_sys_free_platform
#define sys_signal emscripten_sys_signal
#define sys_enqueue_emscripten_cast_message emscripten_sys_enqueue_emscripten_cast_message
#define sys_enqueue_emscripten_call_message emscripten_sys_enqueue_emscripten_call_message
#define sys_enqueue_emscripten_htmlevent_message emscripten_sys_enqueue_emscripten_htmlevent_message
#define sys_enqueue_emscripten_unregister_htmlevent_message emscripten_sys_enqueue_emscripten_unregister_htmlevent_message
#define sys_enqueue_emscripten_tracked_answer_message emscripten_sys_enqueue_emscripten_tracked_answer_message
#define sys_poll_events emscripten_sys_poll_events
#define sys_listener_destroy emscripten_sys_listener_destroy
#define sys_register_select_event emscripten_sys_register_select_event
#define sys_unregister_select_event emscripten_sys_unregister_select_event
#define sys_time emscripten_sys_time
#define sys_monotonic_time emscripten_sys_monotonic_time
#define sys_monotonic_time_u64 emscripten_sys_monotonic_time_u64
#define sys_monotonic_time_ms_to_u64 emscripten_sys_monotonic_time_ms_to_u64
#define sys_monotonic_time_u64_to_ms emscripten_sys_monotonic_time_u64_to_ms
#define sys_open_avm_from_file emscripten_sys_open_avm_from_file
#define sys_load_module_from_file emscripten_sys_load_module_from_file
#define sys_create_port emscripten_sys_create_port
#define sys_get_info emscripten_sys_get_info
#define sys_mbedtls_entropy_func emscripten_sys_mbedtls_entropy_func
#define sys_mbedtls_get_entropy_context_lock emscripten_sys_mbedtls_get_entropy_context_lock
#define sys_mbedtls_entropy_context_unlock emscripten_sys_mbedtls_entropy_context_unlock
#define sys_mbedtls_get_ctr_drbg_context_lock emscripten_sys_mbedtls_get_ctr_drbg_context_lock
#define sys_mbedtls_ctr_drbg_context_unlock emscripten_sys_mbedtls_ctr_drbg_context_unlock

#include "platforms/emscripten/src/lib/sys.c"

#define main avm_shim_emscripten_platform_main
#include "platforms/emscripten/src/main.c"
#undef main

// Result of the next downloads. Status 0 is for emscripten_fetch returning
// NULL, as it does for synchronous requests on the main thread.
static _Thread_local struct
{
    unsigned short status;
    const uint8_t *data;
    size_t len;
} fetch_result;

// sys.c defines no websocket support, it only registers the resource type
const ErlNifResourceTypeInit websocket_resource_type_init = { 0 };

void emscripten_fetch_attr_init(emscripten_fetch_attr_t *attr)
{
    memset(attr, 0, sizeof(*attr));
}

emscripten_fetch_t *emscripten_fetch(emscripten_fetch_attr_t *attr, const char *url)
{
    (void) attr;
    if (fetch_result.status == 0) {
        return NULL;
    }
    emscripten_fetch_t *fetch = malloc(sizeof(emscripten_fetch_t));
    // Exact allocation, so that reads past the end are detected
    char *data = malloc(fetch_result.len);
    if (IS_NULL_PTR(fetch) || IS_NULL_PTR(data)) {
        abort();
    }
    memcpy(data, fetch_result.data, fetch_result.len);
    fetch->url = url;
    fetch->data = data;
    fetch->numBytes = fetch_result.len;
    fetch->status = fetch_result.status;
    return fetch;
}

int emscripten_fetch_close(emscripten_fetch_t *fetch)
{
    // The data has the same lifetime as the fetch
    free((void *) fetch->data);
    free(fetch);
    return 0;
}

void avm_shim_emscripten_set_fetch(uint16_t status, const uint8_t *data, size_t len)
{
    fetch_result.status = status;
    fetch_result.data = data;
    fetch_result.len = len;
}

// Returns whether the module was loaded. The data of the module is never
// released, as atoms may reference it.
bool avm_shim_emscripten_load_module(void *glb, const char *path)
{
    Module *mod = sys_load_module_from_file((GlobalContext *) glb, path);
    if (IS_NULL_PTR(mod)) {
        return false;
    }
    module_destroy(mod);
    return true;
}

// Runs the VM as `AtomVM path`. Not thread safe, main.c has static state.
int avm_shim_emscripten_main(const char *path)
{
    char *argv[] = { "AtomVM", (char *) path, NULL };
    return avm_shim_emscripten_platform_main(2, argv);
}
