/*
 * This file is part of AtomVM.
 *
 * Copyright 2023 Paul Guyot <pguyot@kallisys.net>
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

#include "gpiodriver.h"

#include <stdbool.h>
#include <string.h>

#include <hardware/gpio.h>
#include <pico/mutex.h>
#ifdef AVM_RP2_GPIO_IRQ
#include "globalcontext.h"
#include "memory.h"
#include <hardware/irq.h>
#include <pico/critical_section.h>
#endif
#ifdef LIB_PICO_CYW43_ARCH
#include <pico/cyw43_arch.h>
#endif

#include "defaultatoms.h"
#include "interop.h"
#include "rp2_sys.h"
#include "trace.h"

#define WL_ATOM globalcontext_make_atom(ctx->global, ATOM_STR("\x2", "wl"))

static const struct Nif *gpio_nif_get_nif(const char *nifname);

// Keep the SIO output latch low in open-drain mode. Only change output enable.
auto_init_mutex(gpio_lock);
static bool open_drain[NUM_BANK0_GPIOS];
static uint64_t claimed_pins;

bool rp2_gpio_mask(term list, uint64_t *mask)
{
    *mask = 0;
    while (term_is_nonempty_list(list)) {
        term pin = term_get_list_head(list);
        list = term_get_list_tail(list);
        if (pin == UNDEFINED_ATOM) {
            continue;
        }
        if (!term_is_integer(pin) || (uint) term_to_int(pin) >= NUM_BANK0_GPIOS) {
            return false;
        }
        uint64_t bit = 1ull << term_to_int(pin);
        if (*mask & bit) {
            return false;
        }
        *mask |= bit;
    }
    return term_is_nil(list);
}

// Serialize the mux check and reservation with raw GPIO configuration. A
// claim also covers pins with no mux function (e.g. analog inputs).
bool rp2_gpio_claim(uint64_t pins)
{
    mutex_enter_blocking(&gpio_lock);
    bool available = !(claimed_pins & pins);
    for (uint64_t bits = pins; bits && available; bits &= bits - 1) {
        available = gpio_get_function(__builtin_ctzll(bits)) == GPIO_FUNC_NULL;
    }
    if (available) {
        claimed_pins |= pins;
    }
    mutex_exit(&gpio_lock);
    return available;
}

void rp2_gpio_release(uint64_t pins)
{
    mutex_enter_blocking(&gpio_lock);
    claimed_pins &= ~pins;
    mutex_exit(&gpio_lock);
}

void rp2_gpio_mux(uint64_t pins, uint function)
{
    for (; pins; pins &= pins - 1) {
        uint pin = __builtin_ctzll(pins);
        gpio_set_function(pin, function);
        if (function == GPIO_FUNC_I2C) {
            gpio_pull_up(pin);
        }
    }
}

void rp2_gpio_close(uint64_t pins)
{
    for (uint64_t bits = pins; bits; bits &= bits - 1) {
        gpio_deinit(__builtin_ctzll(bits));
    }
    rp2_gpio_release(pins);
}

static bool lock_unclaimed(uint pin)
{
    mutex_enter_blocking(&gpio_lock);
    if (claimed_pins & (1ull << pin)) {
        mutex_exit(&gpio_lock);
        return false;
    }
    return true;
}

static const AtomStringIntPair gpio_function_table[] = {
    { ATOM_STR("\x3", "spi"), GPIO_FUNC_SPI },
    { ATOM_STR("\x4", "uart"), GPIO_FUNC_UART },
    { ATOM_STR("\x3", "i2c"), GPIO_FUNC_I2C },
    { ATOM_STR("\x3", "pwm"), GPIO_FUNC_PWM },
    { ATOM_STR("\x3", "sio"), GPIO_FUNC_SIO },
    { ATOM_STR("\x4", "pio0"), GPIO_FUNC_PIO0 },
    { ATOM_STR("\x4", "pio1"), GPIO_FUNC_PIO1 },
#if PICO_RP2350
    { ATOM_STR("\x4", "pio2"), GPIO_FUNC_PIO2 },
#endif
    SELECT_INT_DEFAULT(-1)
};

enum
{
    OpenDrain = 2
};

static const AtomStringIntPair pin_mode_table[] = {
    { ATOM_STR("\x5", "input"), GPIO_IN },
    { ATOM_STR("\x6", "output"), GPIO_OUT },
    { ATOM_STR("\x9", "output_od"), OpenDrain },
    SELECT_INT_DEFAULT(-1)
};

enum
{
    AtomVMRP2GPIOFloating = 0,
    AtomVMRP2GPIOPullUp = 1,
    AtomVMRP2GPIOPullDown = 2,
};

static const AtomStringIntPair pull_mode_table[] = {
    { ATOM_STR("\x2", "up"), AtomVMRP2GPIOPullUp },
    { ATOM_STR("\x4", "down"), AtomVMRP2GPIOPullDown },
    { ATOM_STR("\x7", "up_down"), AtomVMRP2GPIOPullUp | AtomVMRP2GPIOPullDown },
    { ATOM_STR("\x8", "floating"), AtomVMRP2GPIOFloating },
    SELECT_INT_DEFAULT(-1)
};

enum gpio_pin_level
{
    AtomVMRP2GPIOInvalid = -1,
    AtomVMRP2GPIOLow = 0,
    AtomVMRP2GPIOHigh = 1
};

static const AtomStringIntPair pin_level_table[] = {
    { ATOM_STR("\x3", "low"), AtomVMRP2GPIOLow },
    { ATOM_STR("\x4", "high"), AtomVMRP2GPIOHigh },
    SELECT_INT_DEFAULT(AtomVMRP2GPIOInvalid)
};

#ifdef AVM_RP2_GPIO_IRQ
static const AtomStringIntPair triggers[] = {
    { ATOM_STR("\x4", "none"), 0 },
    { ATOM_STR("\x6", "rising"), GPIO_IRQ_EDGE_RISE },
    { ATOM_STR("\x7", "falling"), GPIO_IRQ_EDGE_FALL },
    { ATOM_STR("\x4", "both"), GPIO_IRQ_EDGE_RISE | GPIO_IRQ_EDGE_FALL },
    { ATOM_STR("\x4", "high"), GPIO_IRQ_LEVEL_HIGH | GPIO_IRQ_EDGE_RISE },
    { ATOM_STR("\x3", "low"), GPIO_IRQ_LEVEL_LOW | GPIO_IRQ_EDGE_FALL },
    SELECT_INT_DEFAULT(-1)
};

struct GPIOEvent
{
    uint64_t monitor;
    int32_t driver;
    uint pin;
};

static struct
{
    GlobalContext *global;
    critical_section_t lock;
    queue_t queue;
    EventListener listener;
    struct GPIOEvent subscriptions[NUM_BANK0_GPIOS];
} interrupts;

static void gpio_irq(uint pin, uint32_t events)
{
    critical_section_enter_blocking(&interrupts.lock);
    struct GPIOEvent event = interrupts.subscriptions[pin];
    // A held level would continuously retrigger. Leave its edge armed.
    uint32_t levels = events & (GPIO_IRQ_LEVEL_LOW | GPIO_IRQ_LEVEL_HIGH);
    if (levels) {
        gpio_set_irq_enabled(pin, levels, false);
    }
    critical_section_exit(&interrupts.lock);
    if (event.monitor) {
        sys_try_post_listener_event_from_isr(interrupts.global, &interrupts.queue, &event);
    }
}

static EventListener *gpio_events(GlobalContext *global, EventListener *listener)
{
    struct GPIOEvent event;
    while (queue_try_remove(listener->queue, &event)) {
        // The GPIO process drops queued events from obsolete subscriptions.
        BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE, heap);
        term msg = term_alloc_tuple(2, &heap);
        term_put_tuple_element(msg, 0, term_from_ref_ticks(event.monitor, &heap));
        term_put_tuple_element(msg, 1, term_from_int(event.pin));
        globalcontext_send_message(global, event.driver, msg);
        END_WITH_STACK_HEAP(heap, global);
    }
    return listener;
}

static void gpio_irq_init(GlobalContext *global)
{
    interrupts.global = global;
    critical_section_init(&interrupts.lock);
    if (!queue_init(&interrupts.queue, sizeof(struct GPIOEvent), EVENT_QUEUE_LEN)) {
        AVM_ABORT();
    }
    interrupts.listener.handler = gpio_events;
    interrupts.listener.queue = &interrupts.queue;
    sys_register_listener(global, &interrupts.listener);
    gpio_set_irq_callback(gpio_irq);
    irq_set_enabled(IO_IRQ_BANK0, true);
}

static void configure_irq(uint pin, uint32_t mask, int32_t driver, uint64_t monitor)
{
    // NIFs may run on either scheduler. Only core 0 has the SDK callback.
    io_rw_32 *enable = &get_core_irq_ctrl(0)->inte[pin / 8];
    uint shift = 4 * (pin % 8);
    critical_section_enter_blocking(&interrupts.lock);
    if (interrupts.subscriptions[pin].monitor || mask) {
        hw_clear_bits(enable, 0xfu << shift);
        gpio_acknowledge_irq(pin, GPIO_IRQ_EDGE_RISE | GPIO_IRQ_EDGE_FALL);
        interrupts.subscriptions[pin] = (struct GPIOEvent){ mask ? monitor : 0, driver, pin };
        hw_set_bits(enable, mask << shift);
    }
    critical_section_exit(&interrupts.lock);
}

static void gpio_irq_destroy(GlobalContext *global)
{
    for (uint pin = 0; pin < NUM_BANK0_GPIOS; pin++) {
        configure_irq(pin, 0, 0, 0);
    }
    gpio_set_irq_callback(NULL);
    sys_unregister_listener(global, &interrupts.listener);
    queue_free(&interrupts.queue);
    critical_section_deinit(&interrupts.lock);
}

static term nif_configure_interrupt(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_atom);
    VALIDATE_VALUE(argv[2], term_is_local_reference);
    uint pin = term_to_int(argv[0]);
    int mask = interop_atom_term_select_int(triggers, argv[1], ctx->global);
    if (pin >= NUM_BANK0_GPIOS || mask < 0) {
        RAISE_ERROR(BADARG_ATOM);
    }
#ifdef LIB_PICO_CYW43_ARCH
    if (pin == CYW43_PIN_WL_HOST_WAKE) {
        RAISE_ERROR(BADARG_ATOM);
    }
#endif
    configure_irq(pin, mask, ctx->process_id, term_to_ref_ticks(argv[2]));
    return OK_ATOM;
}
#endif

static term nif_gpio_init(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    uint pin = term_to_int(argv[0]);
    if (UNLIKELY(pin >= NUM_BANK0_GPIOS)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (!lock_unclaimed(pin)) {
        return ERROR_ATOM;
    }
    open_drain[pin] = false;
    gpio_init(pin);
    mutex_exit(&gpio_lock);
    return OK_ATOM;
}

static term nif_gpio_deinit(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    uint gpio_num = term_to_int(argv[0]);
    if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (!lock_unclaimed(gpio_num)) {
        return ERROR_ATOM;
    }
#ifdef AVM_RP2_GPIO_IRQ
    configure_irq(gpio_num, 0, 0, 0);
#endif
    open_drain[gpio_num] = false;
    gpio_deinit(gpio_num);
    mutex_exit(&gpio_lock);
    return OK_ATOM;
}

static term nif_gpio_set_function(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    uint gpio_num = term_to_int(argv[0]);
    if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int func = interop_atom_term_select_int(gpio_function_table, argv[1], ctx->global);
    if (UNLIKELY(func < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (!lock_unclaimed(gpio_num)) {
        return ERROR_ATOM;
    }
    gpio_set_function(gpio_num, (gpio_function_t) func);
    mutex_exit(&gpio_lock);
    return OK_ATOM;
}

static term nif_gpio_set_pin_mode(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    uint gpio_num = term_to_int(argv[0]);
    if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int mode = interop_atom_term_select_int(pin_mode_table, argv[1], ctx->global);
    if (UNLIKELY(mode < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (!lock_unclaimed(gpio_num)) {
        return ERROR_ATOM;
    }
    open_drain[gpio_num] = mode == OpenDrain;
    gpio_set_dir(gpio_num, mode == GPIO_OUT);
    if (mode == OpenDrain) {
        gpio_put(gpio_num, false);
    }
    mutex_exit(&gpio_lock);
    return OK_ATOM;
}

static term nif_gpio_set_drive_strength(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_integer);
    uint pin = term_to_int(argv[0]);
    if (pin >= NUM_BANK0_GPIOS) {
        RAISE_ERROR(BADARG_ATOM);
    }
    enum gpio_drive_strength drive;
    switch (term_to_int(argv[1])) {
        case 2:
            drive = GPIO_DRIVE_STRENGTH_2MA;
            break;
        case 4:
            drive = GPIO_DRIVE_STRENGTH_4MA;
            break;
        case 8:
            drive = GPIO_DRIVE_STRENGTH_8MA;
            break;
        case 12:
            drive = GPIO_DRIVE_STRENGTH_12MA;
            break;
        default:
            RAISE_ERROR(BADARG_ATOM);
    }
    gpio_set_drive_strength(pin, drive);
    return OK_ATOM;
}

static term nif_gpio_set_slew_rate(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_atom);
    uint pin = term_to_int(argv[0]);
    if (pin >= NUM_BANK0_GPIOS) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (globalcontext_is_term_equal_to_atom_string(ctx->global, argv[1], ATOM_STR("\x4", "fast"))) {
        gpio_set_slew_rate(pin, GPIO_SLEW_RATE_FAST);
    } else if (globalcontext_is_term_equal_to_atom_string(ctx->global, argv[1], ATOM_STR("\x4", "slow"))) {
        gpio_set_slew_rate(pin, GPIO_SLEW_RATE_SLOW);
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }
    return OK_ATOM;
}

static term nif_gpio_set_pin_pull(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    uint gpio_num = term_to_int(argv[0]);
    if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int pull_mode = interop_atom_term_select_int(pull_mode_table, argv[1], ctx->global);
    if (UNLIKELY(pull_mode < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    gpio_set_pulls(gpio_num, pull_mode & AtomVMRP2GPIOPullUp, pull_mode & AtomVMRP2GPIOPullDown);
    return OK_ATOM;
}

static term nif_gpio_digital_write(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term gpio_pin = argv[0];
    term level_term = argv[1];

    int level;
    if (term_is_integer(level_term)) {
        level = term_to_int32(level_term);
        if (UNLIKELY((level != 0) && (level != 1))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    } else {
        level = interop_atom_term_select_int(pin_level_table, level_term, ctx->global);
        if (UNLIKELY(level < 0)) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }

    uint gpio_num;
    if (term_is_integer(gpio_pin)) {
        gpio_num = (uint) term_to_int32(gpio_pin);
        if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        if (!lock_unclaimed(gpio_num)) {
            return ERROR_ATOM;
        }
        if (open_drain[gpio_num]) {
            gpio_set_dir(gpio_num, !level);
        } else {
            gpio_put(gpio_num, level);
        }
        mutex_exit(&gpio_lock);
#ifdef LIB_PICO_CYW43_ARCH
    } else if (term_is_tuple(gpio_pin)) {
        term gpio_bank_atom = term_get_tuple_element(gpio_pin, 0);
        VALIDATE_VALUE(gpio_bank_atom, term_is_atom);
        if (UNLIKELY(gpio_bank_atom != WL_ATOM)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        term pin_term = term_get_tuple_element(gpio_pin, 1);
        VALIDATE_VALUE(pin_term, term_is_integer);
        gpio_num = (uint) term_to_int32(pin_term);
        if (UNLIKELY((gpio_num == -1) || (gpio_num > 1))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        cyw43_arch_gpio_put(gpio_num, level);
#endif
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    return OK_ATOM;
}

static term nif_gpio_digital_read(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    term gpio_pin = argv[0];
    uint gpio_num;
    bool level;

    if (term_is_integer(gpio_pin)) {
        gpio_num = (uint) term_to_int32(gpio_pin);
        if (UNLIKELY(gpio_num >= NUM_BANK0_GPIOS)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        level = gpio_get(gpio_num);
#ifdef LIB_PICO_CYW43_ARCH
    } else if (term_is_tuple(gpio_pin)) {
        term gpio_bank_atom = term_get_tuple_element(gpio_pin, 0);
        VALIDATE_VALUE(gpio_bank_atom, term_is_atom);
        if (UNLIKELY(gpio_bank_atom != WL_ATOM)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        term pin_term = term_get_tuple_element(gpio_pin, 1);
        VALIDATE_VALUE(pin_term, term_is_integer);
        gpio_num = (uint) term_to_int32(pin_term);
        if (UNLIKELY(gpio_num != 2)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        level = cyw43_arch_gpio_get(gpio_num);
#endif
    } else {
        RAISE_ERROR(BADARG_ATOM);
    }

    return level ? globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "high")) : globalcontext_make_atom(ctx->global, ATOM_STR("\x3", "low"));
}

static const struct Nif gpio_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_init
};

static const struct Nif gpio_deinit_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_deinit
};

static const struct Nif gpio_set_function_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_set_function
};

static const struct Nif gpio_set_pin_mode_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_set_pin_mode
};

static const struct Nif gpio_set_pin_pull_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_set_pin_pull
};

static const struct Nif gpio_digital_write_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_digital_write
};

static const struct Nif gpio_digital_read_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_gpio_digital_read
};

const struct Nif *gpio_nif_get_nif(const char *nifname)
{
    if (strcmp("gpio:set_drive_strength/2", nifname) == 0) {
        static const struct Nif drive = { .base.type = NIFFunctionType, .nif_ptr = nif_gpio_set_drive_strength };
        return &drive;
    }
    if (strcmp("gpio:set_slew_rate/2", nifname) == 0) {
        static const struct Nif slew = { .base.type = NIFFunctionType, .nif_ptr = nif_gpio_set_slew_rate };
        return &slew;
    }
#ifdef AVM_RP2_GPIO_IRQ
    if (strcmp("gpio:configure_interrupt/3", nifname) == 0) {
        static const struct Nif configure = { .base.type = NIFFunctionType, .nif_ptr = nif_configure_interrupt };
        return &configure;
    }
#endif
    if (strcmp("gpio:init/1", nifname) == 0 || strcmp("Elixir.GPIO:init/1", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_init_nif;
    }
    if (strcmp("gpio:deinit/1", nifname) == 0 || strcmp("Elixir.GPIO:deinit/1", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_deinit_nif;
    }
    if (strcmp("gpio:set_function/2", nifname) == 0 || strcmp("Elixir.GPIO:set_function/2", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_set_function_nif;
    }
    if (strcmp("gpio:set_pin_mode/2", nifname) == 0 || strcmp("Elixir.GPIO:set_pin_mode/2", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_set_pin_mode_nif;
    }
    if (strcmp("gpio:set_pin_pull/2", nifname) == 0 || strcmp("Elixir.GPIO:set_pin_pull/2", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_set_pin_pull_nif;
    }
    if (strcmp("gpio:digital_write/2", nifname) == 0 || strcmp("Elixir.GPIO:digital_write/2", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_digital_write_nif;
    }
    if (strcmp("gpio:digital_read/1", nifname) == 0 || strcmp("Elixir.GPIO:digital_read/1", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &gpio_digital_read_nif;
    }
    return NULL;
}

#ifdef AVM_RP2_GPIO_IRQ
REGISTER_NIF_COLLECTION(gpio, gpio_irq_init, gpio_irq_destroy, gpio_nif_get_nif)
#else
REGISTER_NIF_COLLECTION(gpio, NULL, NULL, gpio_nif_get_nif)
#endif
