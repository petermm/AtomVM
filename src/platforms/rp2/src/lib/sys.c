/*
 * This file is part of AtomVM.
 *
 * Copyright 2022 Paul Guyot <pguyot@kallisys.net>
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

#include <sys.h>

// C11
#include <stdio.h>
#include <time.h>

// Pico SDK
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"

#include <hardware/clocks.h>
#include <pico/multicore.h>
#include <pico/time.h>
#include <pico/unique_id.h>
#include <pico/util/queue.h>
#include <pico/version.h>
#include <sys/time.h>

#ifdef LIB_PICO_CYW43_ARCH
#include <pico/cyw43_arch.h>
#endif

#ifdef AVM_USB_CDC_PORT_DRIVER_ENABLED
#include <device/dcd.h>
#include <hardware/irq.h>
#ifndef __riscv
#include <hardware/structs/scb.h>
#endif
#include <hardware/timer.h>
#include <tusb.h>
#endif

#pragma GCC diagnostic pop

#ifdef LIB_PICO_CYW43_ARCH
#include <otp_socket.h>
#endif

#include <mbedtls/platform_time.h>

// libAtomVM
#include <avmpack.h>
#include <defaultatoms.h>
#include <memory.h>
#include <utils.h>

#ifdef HAVE_PLATFORM_ATOMIC_H
#include "platform_atomic.h"
#ifndef AVM_NO_SMP
critical_section_t atomic_cas_section;
#endif
#else
#if defined(HAVE_ATOMIC)
#include <stdatomic.h>
#endif
#endif

#include "rp2_sys.h"

// #define ENABLE_TRACE
#include "trace.h"

// Platform uses listeners
#include "listeners.h"

struct PortDriverDefListItem *port_driver_list;
struct NifCollectionDefListItem *nif_collection_list;

#ifdef AVM_USB_PORT_DRIVERS_ENABLED
/*
 * TinyUSB device task.
 *
 * TinyUSB's RP2040 port expects tud_task() to run on the core handling the
 * USBCTRL interrupt. Like the Pico SDK's stdio_usb, the device stack is
 * initialized on core 0 at boot and tud_task() runs in a low priority
 * interrupt on core 0, triggered whenever TinyUSB queues an event (see
 * tud_event_hook_cb). This interrupt is the one of a hardware alarm, only
 * enabled on core 0, so either core can trigger it by forcing it.
 *
 * Port drivers call TinyUSB APIs from any core with the TinyUSB mutex held.
 * If the mutex is busy when the task runs, the task is triggered again when
 * the mutex is released.
 *
 * TinyUSB's RP2040 device driver does not protect endpoint state between
 * API calls and its USBCTRL interrupt handler, as it assumes both run on
 * the same core. So the USBCTRL interrupt handler also runs with the
 * TinyUSB mutex held, waiting for the other core to release it if
 * required (see usbctrl_irq_handler).
 */
static mutex_t s_tinyusb_mutex;
static bool s_usb_inited;
static uint s_usb_task_alarm;
static volatile bool s_usb_task_needed;
static irq_handler_t s_usb_shared_handler;

static irq_handler_t *usb_irq_vector(void)
{
#ifdef __riscv
    irq_handler_t *vectors = (irq_handler_t *) (riscv_read_csr(RVCSR_MTVEC_OFFSET) & ~0x3u);
#else
    irq_handler_t *vectors = (irq_handler_t *) scb_hw->vtor;
#endif
    return &vectors[VTABLE_FIRST_IRQ + USBCTRL_IRQ];
}

static void usb_task_trigger(void)
{
    hw_set_bits(&timer_hw->intf, 1u << s_usb_task_alarm);
}

static void usb_task_irq_handler(void)
{
    hw_clear_bits(&timer_hw->intf, 1u << s_usb_task_alarm);
    // Set before trying the mutex, so that a holder releasing it after we
    // failed to take it triggers the task again (see usb_unlock)
    s_usb_task_needed = true;
    if (mutex_try_enter(&s_tinyusb_mutex, NULL)) {
        s_usb_task_needed = false;
        tud_task();
        mutex_exit(&s_tinyusb_mutex);
    }
}

static void usb_unlock(void)
{
    mutex_exit(&s_tinyusb_mutex);
    if (s_usb_task_needed) {
        usb_task_trigger();
    }
}

static void usbctrl_irq_handler(void)
{
    uint32_t owner;
    bool acquired = mutex_try_enter(&s_tinyusb_mutex, &owner);
    // If the code interrupted on this core holds the mutex, proceed as
    // TinyUSB expects. If the other core holds it, wait: TinyUSB API calls
    // done with the mutex held never wait for this core.
    if (!acquired && owner != (uint32_t) lock_get_caller_owner_id()) {
        mutex_enter_blocking(&s_tinyusb_mutex);
        acquired = true;
    }
    dcd_int_handler(0);
    if (acquired) {
        usb_unlock();
    }
}

// Called by TinyUSB when an event is queued, from any core: schedule the
// USB task.
void tud_event_hook_cb(uint8_t rhport, uint32_t eventid, bool in_isr)
{
    UNUSED(rhport);
    UNUSED(eventid);
    UNUSED(in_isr);
    if (s_usb_inited) {
        usb_task_trigger();
    }
}

static void usb_init(void)
{
    mutex_init(&s_tinyusb_mutex);
    s_usb_task_needed = false;

    // The alarm itself is not armed: its interrupt is only forced
    s_usb_task_alarm = (uint) hardware_alarm_claim_unused(true);
    uint irq = hardware_alarm_get_irq_num(s_usb_task_alarm);
    irq_set_exclusive_handler(irq, usb_task_irq_handler);
    irq_set_priority(irq, PICO_LOWEST_IRQ_PRIORITY);
    irq_set_enabled(irq, true);
    s_usb_inited = true;

    tusb_init();

    // tusb_init installed TinyUSB's handler as a shared handler, whose
    // function is not public: replace the whole vector table entry, in the
    // RAM vector table shared by both cores.
    irq_set_enabled(USBCTRL_IRQ, false);
    s_usb_shared_handler = *usb_irq_vector();
    *usb_irq_vector() = usbctrl_irq_handler;
    irq_set_enabled(USBCTRL_IRQ, true);
}

void sys_tinyusb_deinit(void)
{
    // After VM shutdown, restore the shared vector so TinyUSB can remove
    // its own handler. Do not let pico_low_power restart USB before reboot.
    irq_set_enabled(USBCTRL_IRQ, false);
    irq_set_enabled(hardware_alarm_get_irq_num(s_usb_task_alarm), false);
    s_usb_inited = false;
    *usb_irq_vector() = s_usb_shared_handler;
    tud_deinit(0);
}
#endif

void sys_init_platform(GlobalContext *glb)
{
    struct RP2PlatformData *platform = malloc(sizeof(struct RP2PlatformData));
    if (IS_NULL_PTR(platform) || UNLIKELY(!queue_init(&platform->event_queue, sizeof(queue_t *), EVENT_QUEUE_LEN))) {
        AVM_ABORT();
    }
    glb->platform_data = platform;
#ifndef AVM_NO_SMP
    mutex_init(&platform->event_poll_mutex);
    cond_init(&platform->event_poll_cond);
#endif

#ifdef HAVE_PLATFORM_ATOMIC_H
    atomic_init();
#endif

#ifdef AVM_USB_PORT_DRIVERS_ENABLED
    // sys_init_platform runs on core 0, before schedulers are started
    usb_init();
#endif

#ifdef LIB_PICO_CYW43_ARCH
    cyw43_arch_init();
    otp_socket_init(glb);
#endif

#ifndef AVM_NO_SMP
    platform->entropy_mutex = smp_mutex_create();
    if (IS_NULL_PTR(platform->entropy_mutex)) {
        AVM_ABORT();
    }
    platform->random_mutex = smp_mutex_create();
    if (IS_NULL_PTR(platform->random_mutex)) {
        AVM_ABORT();
    }
#endif

    platform->entropy_is_initialized = false;
    platform->random_is_initialized = false;
}

void sys_free_platform(GlobalContext *glb)
{
#ifdef LIB_PICO_CYW43_ARCH
    cyw43_arch_deinit();
#endif

    struct RP2PlatformData *platform = glb->platform_data;
    queue_free(&platform->event_queue);

    if (platform->random_is_initialized) {
        mbedtls_ctr_drbg_free(&platform->random_ctx);
    }

    if (platform->entropy_is_initialized) {
        mbedtls_entropy_free(&platform->entropy_ctx);
    }

#ifndef AVM_NO_SMP
    smp_mutex_destroy(platform->entropy_mutex);
    smp_mutex_destroy(platform->random_mutex);
#endif

    free(platform);

#ifdef HAVE_PLATFORM_ATOMIC_H
    atomic_free();
#endif
}

bool sys_try_post_listener_event_from_isr(GlobalContext *glb, listener_event_t listener_queue, const void *event)
{
    struct RP2PlatformData *platform = glb->platform_data;
    if (UNLIKELY(!queue_try_add(listener_queue, event))) {
        fprintf(stderr, "Lost event from ISR as listener queue is full. System is overloaded or EVENT_QUEUE_LEN is too low\n");
        return false;
    }

#ifndef AVM_NO_SMP
    uint32_t owner;
    bool acquired_mutex = mutex_try_enter(&platform->event_poll_mutex, &owner);
    // We're from an ISR, so we cannot wait for the interrupted code (running
    // on the same core as we do) to release the mutex.
    if (!acquired_mutex) {
        // If this core is not the owner, wait for the other core to release
        // the mutex.
        // TODO: implement queue_try_remove_wait_timeout_ms in Pico SDK to
        // simplify this logic
        uint32_t caller = (uint32_t) lock_get_caller_owner_id(); // same cast exists in mutex_try_enter
        if (caller != owner) {
            mutex_enter_blocking(&platform->event_poll_mutex);
            acquired_mutex = true;
        }
    }
#endif
    if (UNLIKELY(!queue_try_add(&platform->event_queue, &listener_queue))) {
#ifndef AVM_NO_SMP
        if (acquired_mutex) {
            mutex_exit(&platform->event_poll_mutex);
        }
#endif
        fprintf(stderr, "Lost event from ISR as global event queue is full. System is overloaded or EVENT_QUEUE_LEN is too low\n");
        return false;
    }
#ifndef AVM_NO_SMP
    if (acquired_mutex) {
        mutex_exit(&platform->event_poll_mutex);
    }
#endif

#ifndef AVM_NO_SMP
    sys_signal(glb);
#endif

    return true;
}

void sys_poll_events(GlobalContext *glb, int timeout_ms)
{
    struct RP2PlatformData *platform = glb->platform_data;
#ifndef AVM_NO_SMP
    if (timeout_ms != 0) {
        mutex_enter_blocking(&platform->event_poll_mutex);
        if (queue_is_empty(&platform->event_queue)) {
            if (timeout_ms > 0) {
                cond_wait_timeout_ms(&platform->event_poll_cond, &platform->event_poll_mutex, timeout_ms);
            } else {
                cond_wait(&platform->event_poll_cond, &platform->event_poll_mutex);
            }
        }
        mutex_exit(&platform->event_poll_mutex);
    }
#else
    UNUSED(timeout_ms);
#endif
    queue_t *event = NULL;
    while (queue_try_remove(&platform->event_queue, &event)) {
        struct ListHead *listeners = synclist_wrlock(&glb->listeners);
        if (!process_listener_handler(glb, event, listeners, NULL, NULL)) {
            TRACE("sys: handler not found for: %p\n", (void *) event);
        }
        synclist_unlock(&glb->listeners);
    }
}

#ifndef AVM_NO_SMP
void sys_signal(GlobalContext *glb)
{
    struct RP2PlatformData *platform = glb->platform_data;
    cond_signal(&platform->event_poll_cond);
}
#endif

void sys_register_select_event(GlobalContext *global, ErlNifEvent event, bool is_write)
{
    UNUSED(global);
    UNUSED(event);
    UNUSED(is_write);
}

void sys_unregister_select_event(GlobalContext *global, ErlNifEvent event, bool is_write)
{
    UNUSED(global);
    UNUSED(event);
    UNUSED(is_write);
}

void sys_time(struct timespec *t)
{
    struct timeval tv;
    gettimeofday(&tv, NULL);
    t->tv_sec = tv.tv_sec;
    t->tv_nsec = tv.tv_usec * 1000;
}

void sys_monotonic_time(struct timespec *t)
{
    absolute_time_t now = get_absolute_time();
    uint64_t usec = to_us_since_boot(now);
    t->tv_nsec = (usec % 1000000) * 1000;
    t->tv_sec = (usec / 1000000);
}

uint64_t sys_monotonic_time_u64()
{
    absolute_time_t now = get_absolute_time();
    return to_us_since_boot(now);
}

uint64_t sys_monotonic_time_ms_to_u64(uint64_t ms)
{
    return ms * 1000;
}

uint64_t sys_monotonic_time_u64_to_ms(uint64_t t)
{
    return t / 1000;
}

mbedtls_ms_time_t mbedtls_ms_time(void)
{
    return sys_monotonic_time_u64_to_ms(sys_monotonic_time_u64());
}

enum OpenAVMResult sys_open_avm_from_file(
    GlobalContext *global, const char *path, struct AVMPackData **data)
{
    UNUSED(global);
    UNUSED(path);
    UNUSED(data);

    // TODO
    return AVM_OPEN_NOT_SUPPORTED;
}

Module *sys_load_module_from_file(GlobalContext *global, const char *path)
{
    UNUSED(global);
    UNUSED(path);

    // No file support on pico.
    return NULL;
}

Context *sys_create_port(GlobalContext *glb, const char *port_name, term opts)
{
    for (struct PortDriverDefListItem *item = port_driver_list; item != NULL; item = item->next) {
        if (strcmp(port_name, item->def->port_driver_name) == 0) {
            return item->def->port_driver_create_port_cb(glb, opts);
        }
    }

    return NULL;
}

term sys_get_info(Context *ctx, term key)
{
    GlobalContext *glb = ctx->global;
    if (!globalcontext_is_term_equal_to_atom_string(glb, key, ATOM_STR("\xD", "rp2_chip_info"))) {
        return UNDEFINED_ATOM;
    }
    pico_unique_board_id_t id;
    pico_get_unique_board_id(&id);
    size_t needed = term_map_size_in_terms(7) + BOXED_INT_SIZE + term_binary_heap_size(sizeof(id.id))
        + term_binary_heap_size(sizeof(PICO_BOARD) - 1) + term_binary_heap_size(sizeof(PICO_SDK_VERSION_STRING) - 1);
    if (memory_ensure_free(ctx, needed) != MEMORY_GC_OK) {
        return OUT_OF_MEMORY_ATOM;
    }
#if PICO_RP2040
    term model = globalcontext_make_atom(glb, ATOM_STR("\x6", "rp2040"));
    uint revision = rp2040_chip_version();
#else
    term model = globalcontext_make_atom(glb, ATOM_STR("\x6", "rp2350"));
    uint revision = rp2350_chip_version();
#endif
    Heap *heap = &ctx->heap;
    term info = term_alloc_map(7, heap);
    term_set_map_assoc(info, 0, globalcontext_make_atom(glb, ATOM_STR("\x5", "board")), term_from_literal_binary(PICO_BOARD, sizeof(PICO_BOARD) - 1, heap, glb));
    term_set_map_assoc(info, 1, globalcontext_make_atom(glb, ATOM_STR("\x8", "board_id")), term_from_literal_binary(id.id, sizeof(id.id), heap, glb));
    term_set_map_assoc(info, 2, globalcontext_make_atom(glb, ATOM_STR("\x8", "clock_hz")), term_make_maybe_boxed_int64(clock_get_hz(clk_sys), heap));
    term_set_map_assoc(info, 3, globalcontext_make_atom(glb, ATOM_STR("\xA", "flash_size")), term_from_int(PICO_FLASH_SIZE_BYTES));
    term_set_map_assoc(info, 4, globalcontext_make_atom(glb, ATOM_STR("\x5", "model")), model);
    term_set_map_assoc(info, 5, globalcontext_make_atom(glb, ATOM_STR("\x8", "revision")), term_from_int(revision));
    term_set_map_assoc(info, 6, globalcontext_make_atom(glb, ATOM_STR("\xB", "sdk_version")), term_from_literal_binary(PICO_SDK_VERSION_STRING, sizeof(PICO_SDK_VERSION_STRING) - 1, heap, glb));
    return info;
}

void port_driver_init_all(GlobalContext *global)
{
    for (struct PortDriverDefListItem *item = port_driver_list; item != NULL; item = item->next) {
        if (item->def->port_driver_init_cb) {
            item->def->port_driver_init_cb(global);
        }
    }
}

void port_driver_destroy_all(GlobalContext *global)
{
    for (struct PortDriverDefListItem *item = port_driver_list; item != NULL; item = item->next) {
        if (item->def->port_driver_destroy_cb) {
            item->def->port_driver_destroy_cb(global);
        }
    }
}

void nif_collection_init_all(GlobalContext *global)
{
    for (struct NifCollectionDefListItem *item = nif_collection_list; item != NULL; item = item->next) {
        if (item->def->nif_collection_init_cb) {
            item->def->nif_collection_init_cb(global);
        }
    }
}

void nif_collection_destroy_all(GlobalContext *global)
{
    for (struct NifCollectionDefListItem *item = nif_collection_list; item != NULL; item = item->next) {
        if (item->def->nif_collection_destroy_cb) {
            item->def->nif_collection_destroy_cb(global);
        }
    }
}

const struct Nif *nif_collection_resolve_nif(const char *name)
{
    for (struct NifCollectionDefListItem *item = nif_collection_list; item != NULL; item = item->next) {
        const struct Nif *res = item->def->nif_collection_resolve_nif_cb(name);
        if (res) {
            return res;
        }
    }

    return NULL;
}

static void event_listener_add_to_polling_set(struct EventListener *listener, GlobalContext *glb)
{
    UNUSED(listener);
    UNUSED(glb);
}

static void listener_event_remove_from_polling_set(listener_event_t event, GlobalContext *glb)
{
    UNUSED(event);
    UNUSED(glb);
}

static bool event_listener_is_event(EventListener *listener, listener_event_t event)
{
    return listener->queue == event;
}

void sys_register_listener(GlobalContext *global, struct EventListener *listener)
{
    struct ListHead *listeners = synclist_wrlock(&global->listeners);
#ifndef AVM_NO_SMP
    sys_signal(global);
#endif
    list_append(listeners, &listener->listeners_list_head);
    synclist_unlock(&global->listeners);
}

void sys_unregister_listener(GlobalContext *global, struct EventListener *listener)
{
    struct ListHead *dummy = synclist_wrlock(&global->listeners);
    UNUSED(dummy);
#ifndef AVM_NO_SMP
    sys_signal(global);
#endif
    list_remove(&listener->listeners_list_head);
    synclist_unlock(&global->listeners);
}

void sys_unregister_listener_from_event(GlobalContext *global, listener_event_t event)
{
    struct ListHead *list = synclist_wrlock(&global->listeners);
#ifndef AVM_NO_SMP
    sys_signal(global);
#endif
    struct ListHead *item;
    LIST_FOR_EACH (item, list) {
        struct EventListener *listener = GET_LIST_ENTRY(item, struct EventListener, listeners_list_head);
        if (event_listener_is_event(listener, event)) {
            list_remove(&listener->listeners_list_head);
            break;
        }
    }
    synclist_unlock(&global->listeners);
}

#ifdef AVM_USB_PORT_DRIVERS_ENABLED
void sys_tinyusb_lock(GlobalContext *global)
{
    // Also needed without SMP, to exclude the USB task interrupt
    UNUSED(global);
    mutex_enter_blocking(&s_tinyusb_mutex);
}

void sys_tinyusb_unlock(GlobalContext *global)
{
    UNUSED(global);
    usb_unlock();
}
#endif

// TODO: enable mbedtls threading support by defining MBEDTLS_THREADING_ALT
// and remove this function.
int sys_mbedtls_entropy_func(void *entropy, unsigned char *buf, size_t size)
{
#ifndef MBEDTLS_THREADING_C
    struct RP2PlatformData *platform
        = CONTAINER_OF(entropy, struct RP2PlatformData, entropy_ctx);
    SMP_MUTEX_LOCK(platform->entropy_mutex);
    int result = mbedtls_entropy_func(entropy, buf, size);
    SMP_MUTEX_UNLOCK(platform->entropy_mutex);

    return result;
#else
    return mbedtls_entropy_func(entropy, buf, size);
#endif
}

mbedtls_entropy_context *sys_mbedtls_get_entropy_context_lock(GlobalContext *global)
{
    struct RP2PlatformData *platform = global->platform_data;

    SMP_MUTEX_LOCK(platform->entropy_mutex);

    if (!platform->entropy_is_initialized) {
        mbedtls_entropy_init(&platform->entropy_ctx);
        platform->entropy_is_initialized = true;
    }

    return &platform->entropy_ctx;
}

void sys_mbedtls_entropy_context_unlock(GlobalContext *global)
{
    struct RP2PlatformData *platform = global->platform_data;
    SMP_MUTEX_UNLOCK(platform->entropy_mutex);
}

mbedtls_ctr_drbg_context *sys_mbedtls_get_ctr_drbg_context_lock(GlobalContext *global)
{
    struct RP2PlatformData *platform = global->platform_data;

    SMP_MUTEX_LOCK(platform->random_mutex);

    if (!platform->random_is_initialized) {
        mbedtls_ctr_drbg_init(&platform->random_ctx);

        mbedtls_entropy_context *entropy_ctx = sys_mbedtls_get_entropy_context_lock(global);
        // Safe to unlock it now, sys_mbedtls_entropy_func will lock it again later
        sys_mbedtls_entropy_context_unlock(global);

        const char *seed = "AtomVM RP2 Mbed-TLS initial seed.";
        int seed_len = strlen(seed);
        int seed_err = mbedtls_ctr_drbg_seed(&platform->random_ctx, sys_mbedtls_entropy_func,
            entropy_ctx, (const unsigned char *) seed, seed_len);
        if (UNLIKELY(seed_err != 0)) {
            abort();
        }
        platform->random_is_initialized = true;
    }

    return &platform->random_ctx;
}

void sys_mbedtls_ctr_drbg_context_unlock(GlobalContext *global)
{
    struct RP2PlatformData *platform = global->platform_data;
    SMP_MUTEX_UNLOCK(platform->random_mutex);
}

#ifndef AVM_NO_JIT
ModuleNativeEntryPoint sys_map_native_code(const uint8_t *code, size_t code_size)
{
    UNUSED(code_size);
    // We need to set the Thumb bit
    return (ModuleNativeEntryPoint) ((uintptr_t) code | 1);
}

void sys_release_native_code(ModuleNativeEntryPoint entry_point)
{
    // Native code points into flash; nothing to free
    UNUSED(entry_point);
}
#endif
