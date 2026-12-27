/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include <hardware/gpio.h>
#include <hardware/irq.h>
#include <hardware/uart.h>
#include <pico/critical_section.h>

#include "context.h"
#include "defaultatoms.h"
#include "erl_nif.h"
#include "erl_nif_priv.h"
#include "globalcontext.h"
#include "gpiodriver.h"
#include "interop.h"
#include "memory.h"
#include "nifs.h"
#include "rp2_sys.h"
#include "term.h"

// #define ENABLE_TRACE
#include "trace.h"

#define RX_BUFFER_SIZE 256

static ErlNifResourceType *uart_resource_type;

struct UARTReceiver
{
    int32_t waiter;
    int32_t writer;
    size_t count;
    uint8_t bytes[RX_BUFFER_SIZE];
};

struct UARTResource
{
    uint64_t pins;
    uart_inst_t *uart_inst;
    struct UARTReceiver *rx;
};

static struct
{
    GlobalContext *global;
    critical_section_t lock;
    struct UARTResource *owners[NUM_UARTS];
    bool installed[NUM_UARTS];
    queue_t queue;
    EventListener listener;
} serial;

static void drain_fifo(uart_inst_t *inst, struct UARTReceiver *rx)
{
    while (rx->count < RX_BUFFER_SIZE && uart_is_readable(inst)) {
        rx->bytes[rx->count++] = uart_get_hw(inst)->dr;
    }
}

static void uart_irq(uint index)
{
    int32_t waiter = INVALID_PROCESS_ID;
    critical_section_enter_blocking(&serial.lock);
    struct UARTResource *owner = serial.owners[index];
    if (owner && owner->rx) {
        struct UARTReceiver *rx = owner->rx;
        drain_fifo(owner->uart_inst, rx);
        if (rx->writer != INVALID_PROCESS_ID && uart_is_writable(owner->uart_inst)) {
            waiter = rx->writer;
            rx->writer = INVALID_PROCESS_ID;
        }
        // Both directions notify the same high-level UART server.
        if (rx->count && rx->waiter != INVALID_PROCESS_ID) {
            waiter = rx->waiter;
            rx->waiter = INVALID_PROCESS_ID;
        }
        uart_set_irqs_enabled(owner->uart_inst, rx->count < RX_BUFFER_SIZE, rx->writer != INVALID_PROCESS_ID);
    }
    critical_section_exit(&serial.lock);
    if (waiter != INVALID_PROCESS_ID) {
        sys_try_post_listener_event_from_isr(serial.global, &serial.queue, &waiter);
    }
}

static void uart0_irq(void)
{
    uart_irq(0);
}

static void uart1_irq(void)
{
    uart_irq(1);
}

static const irq_handler_t handlers[NUM_UARTS] = { uart0_irq, uart1_irq };

static EventListener *uart_events(GlobalContext *global, EventListener *listener)
{
    int32_t waiter;
    while (queue_try_remove(listener->queue, &waiter)) {
        globalcontext_send_message(global, waiter, globalcontext_make_atom(global, ATOM_STR("\xA", "uart_ready")));
    }
    return listener;
}

static bool close_uart(struct UARTResource *resource)
{
    critical_section_enter_blocking(&serial.lock);
    uart_inst_t *inst = resource->uart_inst;
    struct UARTReceiver *rx = resource->rx;
    if (inst) {
        if (rx) {
            uart_set_irqs_enabled(inst, false, false);
        }
        uart_deinit(inst);
        serial.owners[uart_get_index(inst)] = NULL;
        resource->uart_inst = NULL;
        resource->rx = NULL;
    }
    critical_section_exit(&serial.lock);
    if (inst) {
        rp2_gpio_close(resource->pins);
    }
    free(rx);
    return inst != NULL;
}

static term create_pair(Context *ctx, term term1, term term2)
{
    term ret = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(ret, 0, term1);
    term_put_tuple_element(ret, 1, term2);
    return ret;
}

static bool get_uart_resource(Context *ctx, term resource_term, struct UARTResource **rsrc_obj)
{
    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), resource_term, uart_resource_type, &rsrc_obj_ptr))) {
        return false;
    }
    *rsrc_obj = (struct UARTResource *) rsrc_obj_ptr;
    return true;
}

static term nif_uart_init(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_integer);

    uint peripheral = term_to_int(argv[0]);
    if (UNLIKELY(peripheral >= NUM_UARTS)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int baudrate_val = term_to_int(argv[1]);
    if (UNLIKELY(baudrate_val <= 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint baudrate = (uint) baudrate_val;
    uart_inst_t *inst = uart_get_instance((uint) peripheral);
    uint64_t pins = 0;
    if (argc == 3 && (!rp2_gpio_mask(argv[2], &pins) || __builtin_popcountll(pins) < 2)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_RESOURCE_SIZE + 2 * TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    struct UARTResource *rsrc_obj = enif_alloc_resource(uart_resource_type, sizeof(struct UARTResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    *rsrc_obj = (struct UARTResource){ 0 };
    if (!rp2_gpio_claim(pins)) {
        enif_release_resource(rsrc_obj);
        return create_pair(ctx, ERROR_ATOM, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "busy")));
    }
    critical_section_enter_blocking(&serial.lock);
    if (serial.owners[peripheral] || uart_is_enabled(inst)) {
        critical_section_exit(&serial.lock);
        rp2_gpio_release(pins);
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(BADARG_ATOM);
    }
    serial.owners[peripheral] = rsrc_obj;
    rsrc_obj->pins = pins;
    rsrc_obj->uart_inst = inst;
    critical_section_exit(&serial.lock);
    uint actual_baudrate = uart_init(inst, baudrate);
    rp2_gpio_mux(pins, GPIO_FUNC_UART);
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj);

    term inner = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(inner, 0, term_from_int28((int32_t) actual_baudrate));
    term_put_tuple_element(inner, 1, obj);

    return create_pair(ctx, OK_ATOM, inner);
}

static term nif_uart_deinit(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (!close_uart(rsrc_obj)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    return OK_ATOM;
}

static term nif_uart_enable_rx(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    struct UARTResource *resource;
    if (!get_uart_resource(ctx, argv[0], &resource)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct UARTReceiver *rx = calloc(1, sizeof(struct UARTReceiver));
    if (!rx) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    critical_section_enter_blocking(&serial.lock);
    uart_inst_t *inst = resource->uart_inst;
    if (!inst || resource->rx || !serial.installed[uart_get_index(inst)]) {
        critical_section_exit(&serial.lock);
        free(rx);
        RAISE_ERROR(BADARG_ATOM);
    }
    resource->rx = rx;
    uart_set_irqs_enabled(inst, true, false);
    critical_section_exit(&serial.lock);
    return OK_ATOM;
}

static term nif_uart_read_buffer(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    struct UARTResource *resource;
    if (!get_uart_resource(ctx, argv[0], &resource) || (argv[1] != TRUE_ATOM && argv[1] != FALSE_ATOM)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    bool wait = argv[1] == TRUE_ATOM;
    uint8_t bytes[RX_BUFFER_SIZE];
    critical_section_enter_blocking(&serial.lock);
    struct UARTReceiver *rx = resource->rx;
    if (!rx) {
        critical_section_exit(&serial.lock);
        RAISE_ERROR(BADARG_ATOM);
    }
    // Include bytes below the interrupt threshold and arm the waiter atomically.
    drain_fifo(resource->uart_inst, rx);
    size_t count = rx->count;
    rx->waiter = !count && wait ? ctx->process_id : INVALID_PROCESS_ID;
    memcpy(bytes, rx->bytes, count);
    rx->count = 0;
    if (count == RX_BUFFER_SIZE) {
        uart_set_irqs_enabled(resource->uart_inst, true, rx->writer != INVALID_PROCESS_ID);
    }
    critical_section_exit(&serial.lock);
    if (!count && wait) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "wait"));
    }
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2) + term_binary_heap_size(count)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (!count) {
        return create_pair(ctx, ERROR_ATOM, TIMEOUT_ATOM);
    }
    return create_pair(ctx, OK_ATOM, term_from_literal_binary(bytes, count, &ctx->heap, ctx->global));
}

static term nif_uart_set_baudrate(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);

    int baudrate_val = term_to_int(argv[1]);
    if (UNLIKELY(baudrate_val <= 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint baudrate = (uint) baudrate_val;
    uint actual = uart_set_baudrate(rsrc_obj->uart_inst, baudrate);

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return create_pair(ctx, OK_ATOM, term_from_int28((int32_t) actual));
}

static const AtomStringIntPair parity_table[] = {
    { ATOM_STR("\x4", "none"), UART_PARITY_NONE },
    { ATOM_STR("\x4", "even"), UART_PARITY_EVEN },
    { ATOM_STR("\x3", "odd"), UART_PARITY_ODD },
    SELECT_INT_DEFAULT(-1)
};

static term nif_uart_set_format(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);
    VALIDATE_VALUE(argv[2], term_is_integer);
    VALIDATE_VALUE(argv[3], term_is_atom);

    int data_bits = term_to_int(argv[1]);
    int stop_bits = term_to_int(argv[2]);
    if (data_bits < 5 || data_bits > 8) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (stop_bits != 1 && stop_bits != 2) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int parity = interop_atom_term_select_int(parity_table, argv[3], ctx->global);
    if (UNLIKELY(parity < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    uart_set_format(rsrc_obj->uart_inst, (uint) data_bits, (uint) stop_bits, (uart_parity_t) parity);

    return OK_ATOM;
}

static term nif_uart_set_hw_flow(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_atom);
    VALIDATE_VALUE(argv[2], term_is_atom);

    bool cts = (argv[1] == TRUE_ATOM);
    bool rts = (argv[2] == TRUE_ATOM);

    uart_set_hw_flow(rsrc_obj->uart_inst, cts, rts);

    return OK_ATOM;
}

static term nif_uart_write_available(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    struct UARTResource *resource;
    VALIDATE_VALUE(argv[1], term_is_binary);
    VALIDATE_VALUE(argv[2], term_is_integer);
    size_t offset = term_to_int(argv[2]);
    size_t len = term_binary_size(argv[1]);
    if (!get_uart_resource(ctx, argv[0], &resource) || offset >= len) {
        RAISE_ERROR(BADARG_ATOM);
    }
    const uint8_t *data = (const uint8_t *) term_binary_data(argv[1]);
    critical_section_enter_blocking(&serial.lock);
    struct UARTReceiver *rx = resource->rx;
    if (!rx) {
        critical_section_exit(&serial.lock);
        RAISE_ERROR(BADARG_ATOM);
    }
    // Limit time under the IRQ lock to one FIFO. Never wait for CTS here.
    size_t sent = 0;
    while (sent < 32 && offset + sent < len && uart_is_writable(resource->uart_inst)) {
        uart_get_hw(resource->uart_inst)->dr = data[offset + sent++];
    }
    rx->writer = sent ? INVALID_PROCESS_ID : ctx->process_id;
    uart_set_irqs_enabled(resource->uart_inst, rx->count < RX_BUFFER_SIZE, !sent);
    critical_section_exit(&serial.lock);
    return term_from_int(sent);
}

static term nif_uart_write_blocking(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_binary);

    const uint8_t *data = (const uint8_t *) term_binary_data(argv[1]);
    size_t len = term_binary_size(argv[1]);

    uart_write_blocking(rsrc_obj->uart_inst, data, len);

    return OK_ATOM;
}

static term nif_uart_is_readable(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    bool readable = uart_is_readable(rsrc_obj->uart_inst);
    return readable ? TRUE_ATOM : FALSE_ATOM;
}

static term nif_uart_read_blocking(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);

    avm_int_t count = term_to_int(argv[1]);
    if (UNLIKELY(count < 0 || count > UINT16_MAX)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(memory_ensure_free_opt(ctx, TUPLE_SIZE(2) + term_binary_heap_size(count), MEMORY_NO_GC) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term data = term_create_uninitialized_binary(count, &ctx->heap, ctx->global);
    uint8_t *buf = (uint8_t *) term_binary_data(data);

    uart_read_blocking(rsrc_obj->uart_inst, buf, (size_t) count);

    return create_pair(ctx, OK_ATOM, data);
}

static term nif_uart_is_writable(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    bool writable = uart_is_writable(rsrc_obj->uart_inst);
    return writable ? TRUE_ATOM : FALSE_ATOM;
}

static term nif_uart_tx_wait_blocking(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    uart_tx_wait_blocking(rsrc_obj->uart_inst);

    return OK_ATOM;
}

static term nif_uart_set_fifo_enabled(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_atom);

    bool enabled = (argv[1] == TRUE_ATOM);
    uart_set_fifo_enabled(rsrc_obj->uart_inst, enabled);

    return OK_ATOM;
}

static term nif_uart_set_break(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_atom);

    bool en = (argv[1] == TRUE_ATOM);
    uart_set_break(rsrc_obj->uart_inst, en);

    return OK_ATOM;
}

static term nif_uart_putc_raw(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);

    int c_val = term_to_int(argv[1]);
    if (UNLIKELY(c_val < 0 || c_val > 255)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    char c = (char) c_val;
    uart_putc_raw(rsrc_obj->uart_inst, c);

    return OK_ATOM;
}

static term nif_uart_putc(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);

    int c_val = term_to_int(argv[1]);
    if (UNLIKELY(c_val < 0 || c_val > 255)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    char c = (char) c_val;
    uart_putc(rsrc_obj->uart_inst, c);

    return OK_ATOM;
}

static term nif_uart_puts(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_binary);

    size_t len = term_binary_size(argv[1]);
    const char *data = term_binary_data(argv[1]);
    for (size_t i = 0; i < len; i++) {
        uart_putc(rsrc_obj->uart_inst, data[i]);
    }

    return OK_ATOM;
}

static term nif_uart_getc(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    char c = uart_getc(rsrc_obj->uart_inst);

    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return create_pair(ctx, OK_ATOM, term_from_int11((int16_t) (uint8_t) c));
}

static term nif_uart_is_readable_within_us(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    struct UARTResource *rsrc_obj;
    if (UNLIKELY(!get_uart_resource(ctx, argv[0], &rsrc_obj))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (IS_NULL_PTR(rsrc_obj->uart_inst)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(argv[1], term_is_integer);

    int us_val = term_to_int(argv[1]);
    if (UNLIKELY(us_val < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint32_t us = (uint32_t) us_val;
    bool readable = uart_is_readable_within_us(rsrc_obj->uart_inst, us);
    return readable ? TRUE_ATOM : FALSE_ATOM;
}

static void uart_resource_dtor(ErlNifEnv *caller_env, void *obj)
{
    UNUSED(caller_env);
    struct UARTResource *rsrc_obj = (struct UARTResource *) obj;
    if (!IS_NULL_PTR(rsrc_obj->uart_inst)) {
        close_uart(rsrc_obj);
    }
}

static const ErlNifResourceTypeInit UARTResourceTypeInit = {
    .members = 1,
    .dtor = uart_resource_dtor,
};

//
// NIF structs
//
static const struct Nif uart_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_init
};
static const struct Nif uart_enable_rx_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_enable_rx
};
static const struct Nif uart_read_buffer_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_read_buffer
};
static const struct Nif uart_deinit_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_deinit
};
static const struct Nif uart_set_baudrate_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_set_baudrate
};
static const struct Nif uart_set_format_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_set_format
};
static const struct Nif uart_set_hw_flow_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_set_hw_flow
};
static const struct Nif uart_write_available_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_write_available
};
static const struct Nif uart_write_blocking_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_write_blocking
};
static const struct Nif uart_is_readable_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_is_readable
};
static const struct Nif uart_read_blocking_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_read_blocking
};
static const struct Nif uart_is_writable_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_is_writable
};
static const struct Nif uart_tx_wait_blocking_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_tx_wait_blocking
};
static const struct Nif uart_set_fifo_enabled_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_set_fifo_enabled
};
static const struct Nif uart_set_break_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_set_break
};
static const struct Nif uart_putc_raw_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_putc_raw
};
static const struct Nif uart_putc_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_putc
};
static const struct Nif uart_puts_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_puts
};
static const struct Nif uart_getc_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_getc
};
static const struct Nif uart_is_readable_within_us_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_uart_is_readable_within_us
};

static void uart_nif_init(GlobalContext *global)
{
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, global);
    uart_resource_type = enif_init_resource_type(&env, "uart_resource", &UARTResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
    serial.global = global;
    critical_section_init(&serial.lock);
    if (!queue_init(&serial.queue, sizeof(int32_t), EVENT_QUEUE_LEN)) {
        AVM_ABORT();
    }
    serial.listener.handler = uart_events;
    serial.listener.queue = &serial.queue;
    sys_register_listener(global, &serial.listener);
    // NIFs can migrate between schedulers. Keep IRQ delivery on core 0.
    for (uint i = 0; i < NUM_UARTS; i++) {
        uart_inst_t *inst = uart_get_instance(i);
        uint irq = UART_IRQ_NUM(inst);
        serial.installed[i] = !uart_is_enabled(inst) && !irq_has_handler(irq);
        if (serial.installed[i]) {
            irq_set_exclusive_handler(irq, handlers[i]);
            irq_set_enabled(irq, true);
        }
    }
}

static void uart_nif_destroy(GlobalContext *global)
{
    for (uint i = 0; i < NUM_UARTS; i++) {
        if (serial.owners[i]) {
            close_uart(serial.owners[i]);
        }
        if (serial.installed[i]) {
            uint irq = UART_IRQ_NUM(uart_get_instance(i));
            irq_set_enabled(irq, false);
            irq_remove_handler(irq, handlers[i]);
        }
    }
    sys_unregister_listener(global, &serial.listener);
    queue_free(&serial.queue);
    critical_section_deinit(&serial.lock);
}

static const struct Nif *uart_nif_get_nif(const char *nifname)
{
    if (strncmp("uart:", nifname, 5) != 0) {
        return NULL;
    }
    const char *rest = nifname + 5;
    if (strcmp("enable_rx/1", rest) == 0) {
        return &uart_enable_rx_nif;
    }
    if (strcmp("read_buffer/2", rest) == 0) {
        return &uart_read_buffer_nif;
    }
    if (strcmp("init/2", rest) == 0 || strcmp("init/3", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_init_nif;
    }
    if (strcmp("deinit/1", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_deinit_nif;
    }
    if (strcmp("set_baudrate/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_set_baudrate_nif;
    }
    if (strcmp("set_format/4", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_set_format_nif;
    }
    if (strcmp("set_hw_flow/3", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_set_hw_flow_nif;
    }
    if (strcmp("write_available/3", rest) == 0) {
        return &uart_write_available_nif;
    }
    if (strcmp("write_blocking/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_write_blocking_nif;
    }
    if (strcmp("is_readable/1", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_is_readable_nif;
    }
    if (strcmp("read_blocking/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_read_blocking_nif;
    }
    if (strcmp("is_writable/1", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_is_writable_nif;
    }
    if (strcmp("tx_wait_blocking/1", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_tx_wait_blocking_nif;
    }
    if (strcmp("set_fifo_enabled/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_set_fifo_enabled_nif;
    }
    if (strcmp("set_break/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_set_break_nif;
    }
    if (strcmp("putc_raw/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_putc_raw_nif;
    }
    if (strcmp("putc/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_putc_nif;
    }
    if (strcmp("puts/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_puts_nif;
    }
    if (strcmp("getc/1", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_getc_nif;
    }
    if (strcmp("is_readable_within_us/2", rest) == 0) {
        TRACE("Resolved uart nif %s ...\n", nifname);
        return &uart_is_readable_within_us_nif;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(uart, uart_nif_init, uart_nif_destroy, uart_nif_get_nif)
