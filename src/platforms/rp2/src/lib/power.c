/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "context.h"
#include "defaultatoms.h"
#include "globalcontext.h"
#include "memory.h"
#include "nifs.h"
#include "rp2_sys.h"
#include "scheduler.h"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
#include <hardware/gpio.h>
#include <hardware/watchdog.h>
#if PICO_RP2040
#include <hardware/structs/vreg_and_chip_reset.h>
#endif
#include <pico/low_power.h>
#include <pico/multicore.h>
#include <pico/stdio.h>
#pragma GCC diagnostic pop

enum WakeSource
{
    NoWake,
    TimerWake,
    GpioWake,
    Restart
};

struct WakePin
{
    uint8_t pin;
    bool edge;
    bool high;
};

struct SleepRequest
{
    enum WakeSource source;
    uint32_t delay_ms;
    uint pin_count;
#if PICO_RP2040
    struct WakePin pins[NUM_BANK0_GPIOS];
#else
    struct WakePin pins[count_of(powman_hw->pwrup)];
#endif
};

static struct SleepRequest request;
static enum WakeSource wake_source;
static uint wake_pin = NUM_BANK0_GPIOS;
static bool watchdog_reset;
auto_init_mutex(power_lock);

struct PersistentData
{
    uint32_t size;
    uint32_t checksum;
    uint8_t bytes[4096];
};

#if PICO_RP2040
// The SDK uses watchdog scratch 4-7 for reboot. Consume our marker once, before starting the VM.
#define WAKE_MAGIC 0x41564D00u
static struct PersistentData __uninitialized_ram(retained);

// Capture masked dormant events before pico_low_power acknowledges the first
// GPIO and restores the clocks. Each pin occupies four bits in INTS.
extern void __real_rosc_set_dormant(void);
void __wrap_rosc_set_dormant(void)
{
    __real_rosc_set_dormant();
    if (request.pin_count == 1) {
        wake_pin = request.pins[0].pin;
    } else if (request.pin_count > 1) {
        uint32_t pending[4];
        for (uint i = 0; i < count_of(pending); i++) {
            pending[i] = io_bank0_hw->dormant_wake_irq_ctrl.ints[i];
        }
        for (uint i = 0; i < request.pin_count; i++) {
            uint pin = request.pins[i].pin;
            if (pending[pin / 8] & (0xFu << (4 * (pin % 8)))) {
                if (wake_pin != NUM_BANK0_GPIOS) {
                    wake_pin = NUM_BANK0_GPIOS;
                    break;
                }
                wake_pin = pin;
            }
        }
    }
}

#ifndef AVM_USB_PORT_DRIVERS_ENABLED
// Dormant restores USB before returning. Don't wait for a host connection
// (potentially forever) just to reboot. Normal boot still honors the USB wait.
extern bool __real_stdio_usb_init(void);
bool __wrap_stdio_usb_init(void)
{
    return request.source == NoWake && __real_stdio_usb_init();
}
#endif
#else
static struct PersistentData __persistent_data(retained);
#endif

// CRC-32 without the final inversion, so an empty binary has a nonzero checksum.
uint32_t rp2_checksum(const uint8_t *bytes, size_t size)
{
    uint32_t crc = UINT32_MAX;
    for (size_t i = 0; i < size; i++) {
        crc ^= bytes[i];
        for (int bit = 0; bit < 8; bit++) {
            crc = (crc >> 1) ^ ((crc & 1) ? 0xEDB88320u : 0);
        }
    }
    return crc;
}

void rp2_power_init(void)
{
    // watchdog_enable overwrites scratch[4], even after a software reboot.
    watchdog_reset = watchdog_enable_caused_reboot();
#if PICO_RP2040
    uint32_t marker = watchdog_hw->scratch[0];
    watchdog_hw->scratch[0] = 0;
    if (watchdog_hw->reason & WATCHDOG_REASON_FORCE_BITS) {
        if (marker == (WAKE_MAGIC | TimerWake)) {
            wake_source = TimerWake;
        } else if ((marker & ~0xFCu) == (WAKE_MAGIC | GpioWake)) {
            wake_source = GpioWake;
            wake_pin = (marker & 0xFCu) >> 2;
        }
    }
#else
    if (powman_hw->chip_reset & POWMAN_CHIP_RESET_HAD_SWCORE_PD_BITS) {
        // LAST_SWCORE_PWRUP bits 1-4 are PWRUP0-3, bit 6 is the alarm.
        uint32_t slots = (powman_hw->last_swcore_pwrup & 0x1Eu) >> 1;
        if (powman_hw->last_swcore_pwrup & (1u << 6)) {
            wake_source = TimerWake;
        } else if (slots) {
            wake_source = GpioWake;
            // The SDK disables the slots on boot but leaves SOURCE intact.
            if ((slots & (slots - 1)) == 0) {
                wake_pin = powman_hw->pwrup[__builtin_ctz(slots)] & POWMAN_PWRUP0_SOURCE_BITS;
            }
        }
    }
#endif
    if (wake_source == NoWake || retained.size > sizeof(retained.bytes) || retained.checksum != rp2_checksum(retained.bytes, retained.size)) {
        retained.size = UINT32_MAX;
    }
}

static term nif_persistent_set_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    if (!term_is_binary(argv[0]) || term_binary_size(argv[0]) > sizeof(retained.bytes)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    mutex_enter_blocking(&power_lock);
    retained.size = term_binary_size(argv[0]);
    memcpy(retained.bytes, term_binary_data(argv[0]), retained.size);
    retained.checksum = rp2_checksum(retained.bytes, retained.size);
    mutex_exit(&power_lock);
    return OK_ATOM;
}

static term nif_persistent_get_binary(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    mutex_enter_blocking(&power_lock);
    if (retained.size > sizeof(retained.bytes)) {
        mutex_exit(&power_lock);
        return UNDEFINED_ATOM;
    }
    if (UNLIKELY(memory_ensure_free(ctx, term_binary_heap_size(retained.size)) != MEMORY_GC_OK)) {
        mutex_exit(&power_lock);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term binary = term_from_literal_binary(retained.bytes, retained.size, &ctx->heap, ctx->global);
    mutex_exit(&power_lock);
    return binary;
}

static term nif_sleep_get_wakeup_cause(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    switch (wake_source) {
        case TimerWake:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x12", "sleep_wakeup_timer"));
        case GpioWake:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x11", "sleep_wakeup_gpio"));
        default:
            return UNDEFINED_ATOM;
    }
}

static term nif_sleep_get_wakeup_pin(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    return wake_source == GpioWake && wake_pin < NUM_BANK0_GPIOS ? term_from_int(wake_pin) : UNDEFINED_ATOM;
}

static term nif_reset_reason(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    GlobalContext *glb = ctx->global;
    if (wake_source != NoWake) {
        return globalcontext_make_atom(glb, ATOM_STR("\xA", "deep_sleep"));
    }
    if (watchdog_reset) {
        return globalcontext_make_atom(glb, ATOM_STR("\x8", "watchdog"));
    }
    if (watchdog_caused_reboot()) {
        return globalcontext_make_atom(glb, ATOM_STR("\x8", "software"));
    }
#if PICO_RP2040
    uint32_t reset = vreg_and_chip_reset_hw->chip_reset;
    bool external = reset & VREG_AND_CHIP_RESET_CHIP_RESET_HAD_RUN_BITS;
    bool power_on = reset & VREG_AND_CHIP_RESET_CHIP_RESET_HAD_POR_BITS;
#else
    uint32_t reset = powman_hw->chip_reset;
    bool external = reset & POWMAN_CHIP_RESET_HAD_RUN_LOW_BITS;
    bool power_on = reset & POWMAN_CHIP_RESET_HAD_POR_BITS;
    if (reset & POWMAN_CHIP_RESET_HAD_BOR_BITS) {
        return globalcontext_make_atom(glb, ATOM_STR("\x8", "brownout"));
    }
#endif
    if (external) {
        return globalcontext_make_atom(glb, ATOM_STR("\x8", "external"));
    }
    if (power_on) {
        return globalcontext_make_atom(glb, ATOM_STR("\x8", "power_on"));
    }
    return globalcontext_make_atom(glb, ATOM_STR("\x7", "unknown"));
}

static term nif_watchdog_enable(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
#if PICO_RP2040
    // RP2040-E1: the counter decrements twice per microsecond.
    const uint max_ms = WATCHDOG_LOAD_BITS / 2000;
#else
    const uint max_ms = WATCHDOG_LOAD_BITS / 1000;
#endif
    if (!term_is_integer(argv[0]) || term_to_int(argv[0]) <= 0 || (uint) term_to_int(argv[0]) > max_ms) {
        RAISE_ERROR(BADARG_ATOM);
    }
    mutex_enter_blocking(&power_lock);
    if (request.source == NoWake) {
        watchdog_enable(term_to_int(argv[0]), true);
    }
    mutex_exit(&power_lock);
    return OK_ATOM;
}

static term nif_watchdog_update(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    mutex_enter_blocking(&power_lock);
    watchdog_update();
    mutex_exit(&power_lock);
    return OK_ATOM;
}

static term nif_watchdog_disable(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    mutex_enter_blocking(&power_lock);
    watchdog_disable();
    mutex_exit(&power_lock);
    return OK_ATOM;
}

static term request_shutdown(Context *ctx, struct SleepRequest action)
{
    // Either scheduler may request shutdown. Core 0 acts after VM teardown.
    mutex_enter_blocking(&power_lock);
    if (request.source == NoWake) {
        watchdog_disable();
        request = action;
    }
    mutex_exit(&power_lock);
    scheduler_stop_all(ctx->global);
    context_update_flags(ctx, ~NoFlags, Trap);
    return term_invalid_term();
}

static term nif_restart(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    return request_shutdown(ctx, (struct SleepRequest){ .source = Restart });
}

static bool add_wake_source(GlobalContext *global, struct SleepRequest *sleep, term arg)
{
    if (term_is_int64(arg)) {
        int64_t ms = term_to_int64(arg);
#if PICO_RP2040
        const int minimum = PICO_LOW_POWER_MIN_DORMANT_TIME_MS;
#else
        const int minimum = PICO_LOW_POWER_MIN_PSTATE_TIME_MS;
#endif
        if (sleep->delay_ms || ms < minimum || ms > UINT32_MAX) {
            return false;
        }
        sleep->delay_ms = ms;
        return true;
    }
    if (!term_is_tuple(arg) || term_get_tuple_arity(arg) != 3 || sleep->pin_count == count_of(sleep->pins)
        || !globalcontext_is_term_equal_to_atom_string(global, term_get_tuple_element(arg, 0), ATOM_STR("\x4", "gpio"))) {
        return false;
    }
    term pin = term_get_tuple_element(arg, 1);
    term trigger = term_get_tuple_element(arg, 2);
    if (!term_is_integer(pin) || (uint) term_to_int(pin) >= NUM_BANK0_GPIOS) {
        return false;
    }
    for (uint i = 0; i < sleep->pin_count; i++) {
        if (sleep->pins[i].pin == term_to_int(pin)) {
            return false;
        }
    }
    bool rising = globalcontext_is_term_equal_to_atom_string(global, trigger, ATOM_STR("\x6", "rising"));
    bool falling = globalcontext_is_term_equal_to_atom_string(global, trigger, ATOM_STR("\x7", "falling"));
    bool high = globalcontext_is_term_equal_to_atom_string(global, trigger, ATOM_STR("\x4", "high"));
    if (!rising && !falling && !high && !globalcontext_is_term_equal_to_atom_string(global, trigger, ATOM_STR("\x3", "low"))) {
        return false;
    }
    sleep->pins[sleep->pin_count++] = (struct WakePin){ .pin = term_to_int(pin), .edge = rising || falling, .high = rising || high };
    return true;
}

static term nif_deep_sleep(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    struct SleepRequest sleep = { 0 };
    term arg = argv[0];
    if (term_is_nonempty_list(arg)) {
        while (term_is_nonempty_list(arg)) {
            if (!add_wake_source(ctx->global, &sleep, term_get_list_head(arg))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            arg = term_get_list_tail(arg);
        }
        if (!term_is_nil(arg)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    } else if (!add_wake_source(ctx->global, &sleep, arg)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    sleep.source = sleep.delay_ms ? TimerWake : GpioWake;
    return request_shutdown(ctx, sleep);
}

static void reboot_board(void)
{
    watchdog_reboot(0, 0, 0);
    while (true) {
        tight_loop_contents();
    }
}

void rp2_apply_power_request(void)
{
    if (request.source == NoWake) {
        return;
    }
#ifndef AVM_NO_SMP
    multicore_reset_core1();
#endif
#ifdef AVM_USB_PORT_DRIVERS_ENABLED
    sys_tinyusb_deinit();
#endif
    if (request.source == Restart) {
        reboot_board();
    }
    // The GPIO-only SDK entry points arm the first pin themselves (POWMAN slot 0).
    for (uint i = 0; i < request.pin_count; i++) {
        struct WakePin pin = request.pins[i];
        gpio_init(pin.pin);
        if (i == 0 && !request.delay_ms) {
            continue;
        }
#if PICO_RP2040
        uint32_t event = pin.edge ? (pin.high ? GPIO_IRQ_EDGE_RISE : GPIO_IRQ_EDGE_FALL)
                                  : (pin.high ? GPIO_IRQ_LEVEL_HIGH : GPIO_IRQ_LEVEL_LOW);
        gpio_set_dormant_irq_enabled(pin.pin, event, true);
#else
        powman_enable_gpio_wakeup(i, pin.pin, pin.edge, pin.high);
#endif
    }
    struct WakePin first = request.pins[0];
#if PICO_RP2040
    int rc;
    if (request.delay_ms) {
        low_power_start_aon_timer();
        absolute_time_t deadline = aon_timer_make_timeout_time_ms(request.delay_ms);
        rc = low_power_dormant_until_aon_timer(deadline, DORMANT_CLOCK_SOURCE_DEFAULT, NULL);
        // The SDK disarms the RTC before returning. An early wake was a GPIO.
        if (rc == PICO_OK && request.pin_count && absolute_time_diff_us(aon_timer_get_absolute_time(), deadline) > 0) {
            request.source = GpioWake;
        }
    } else {
        rc = low_power_dormant_until_gpio_pin_state(first.pin, first.edge, first.high, DORMANT_CLOCK_SOURCE_ROSC, NULL);
    }
    if (rc == PICO_OK) {
        // Low byte: two bits for the cause, six for the GPIO or sentinel.
        watchdog_hw->scratch[0] = WAKE_MAGIC | request.source | (request.source == GpioWake ? wake_pin << 2 : 0);
    }
#else
    // NULL selects the power domains backing .persistent_data.
    int rc = request.source == TimerWake
        ? low_power_pstate_for_ms(request.delay_ms, NULL, NULL)
        : low_power_pstate_until_gpio_pin_state(first.pin, first.edge, first.high, NULL, NULL);
#endif
    // Pstate never returns on success. A failed entry must not be reported as a wake.
    if (rc != PICO_OK) {
        fprintf(stderr, "Deep sleep failed: %d\n", rc);
    }
    reboot_board();
}

static const struct Nif *power_get_nif(const char *name)
{
    static const struct Nif enable = { .base.type = NIFFunctionType, .nif_ptr = nif_watchdog_enable };
    static const struct Nif update = { .base.type = NIFFunctionType, .nif_ptr = nif_watchdog_update };
    static const struct Nif disable = { .base.type = NIFFunctionType, .nif_ptr = nif_watchdog_disable };
    static const struct Nif restart = { .base.type = NIFFunctionType, .nif_ptr = nif_restart };
    static const struct Nif deep_sleep = { .base.type = NIFFunctionType, .nif_ptr = nif_deep_sleep };
    static const struct Nif wakeup = { .base.type = NIFFunctionType, .nif_ptr = nif_sleep_get_wakeup_cause };
    static const struct Nif pin = { .base.type = NIFFunctionType, .nif_ptr = nif_sleep_get_wakeup_pin };
    static const struct Nif reset = { .base.type = NIFFunctionType, .nif_ptr = nif_reset_reason };
    static const struct Nif get = { .base.type = NIFFunctionType, .nif_ptr = nif_persistent_get_binary };
    static const struct Nif set = { .base.type = NIFFunctionType, .nif_ptr = nif_persistent_set_binary };
    if (strcmp(name, "pico:watchdog_enable/1") == 0) {
        return &enable;
    }
    if (strcmp(name, "pico:watchdog_update/0") == 0) {
        return &update;
    }
    if (strcmp(name, "pico:watchdog_disable/0") == 0) {
        return &disable;
    }
    if (strcmp(name, "pico:restart/0") == 0) {
        return &restart;
    }
    if (strcmp(name, "pico:deep_sleep/1") == 0) {
        return &deep_sleep;
    }
    if (strcmp(name, "pico:sleep_get_wakeup_cause/0") == 0) {
        return &wakeup;
    }
    if (strcmp(name, "pico:sleep_get_wakeup_pin/0") == 0) {
        return &pin;
    }
    if (strcmp(name, "pico:reset_reason/0") == 0) {
        return &reset;
    }
    if (strcmp(name, "pico:persistent_get_binary/0") == 0) {
        return &get;
    }
    if (strcmp(name, "pico:persistent_set_binary/1") == 0) {
        return &set;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(power, NULL, NULL, power_get_nif)
