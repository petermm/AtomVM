/*
 * This file is part of AtomVM.
 * Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "context.h"
#include "defaultatoms.h"
#include "erl_nif_priv.h"
#include "gpiodriver.h"
#include "nifs.h"
#include "refc_binary.h"
#include "rp2_sys.h"

#include <hardware/clocks.h>
#include <hardware/dma.h>
#include <hardware/irq.h>
#include <hardware/pio.h>
#include <pico/mutex.h>
#include <pico/time.h>

static ErlNifResourceType *sm_type;
static ErlNifResourceType *transfer_type;
auto_init_mutex(pio_lock);

struct Machine
{
    PIO pio;
    uint sm, offset, length, hz;
    uint64_t pins;
    uint64_t idle_high;
    enum pio_fifo_join join;
    bool enabled;
    struct Transfer *writer;
    struct Transfer *rx;
    ErlNifPid reader;
    ErlNifMonitor monitor;
};

static GlobalContext *pio_global;
static bool rx_pending;
static bool irq_installed[NUM_PIOS];
static struct Machine *armed[NUM_PIOS][NUM_PIO_STATE_MACHINES];

struct Transfer
{
    struct Machine *machine;
    int tx, snapshot, rx;
    struct RefcBinary *buffer;
    volatile uint32_t debug;
    absolute_time_t deadline, idle_until;
    uint32_t idle_us;
    bool prefill, stall, latching;
    uint32_t words[];
};

static term pair(Context *ctx, term tag, term value)
{
    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, tag);
    term_put_tuple_element(result, 1, value);
    return result;
}

#define PIO_ATOM(len, name) globalcontext_make_atom(ctx->global, ATOM_STR(len, name))
#define PIO_ERROR(len, name) pair(ctx, ERROR_ATOM, PIO_ATOM(len, name))

// Only core 0 handles IRQ1. Never touch resources or consume FIFO data in
// the ISR: a close or rearm can race with an interrupt on the other core.
static void rx_irq(void)
{
    for (uint i = 0; i < NUM_PIOS; i++) {
        if (irq_installed[i]) {
            PIO p = pio_get_instance(i);
            uint ready = p->ints1 & ((1u << NUM_PIO_STATE_MACHINES) - 1);
            hw_clear_bits(&p->inte1, ready);
        }
    }
    // Keep the wakeup independent of the bounded RP2 listener queue.
    __atomic_store_n(&rx_pending, true, __ATOMIC_RELEASE);
#ifndef AVM_NO_SMP
    sys_signal(pio_global);
#endif
}

static void disarm(struct Machine *m)
{
    pio_set_irqn_source_enabled(m->pio, 1, pio_get_rx_fifo_not_empty_interrupt_source(m->sm), false);
    armed[pio_get_index(m->pio)][m->sm] = NULL;
    m->reader = INVALID_PROCESS_ID;
}

// Called with pio_lock and a separate live reference (NIF argument, DMA
// transfer or message). Dropping the arm cannot run the destructor here.
static void cancel_reader(struct Machine *m)
{
    if (m->reader != INVALID_PROCESS_ID) {
        ErlNifEnv env;
        erl_nif_env_partial_init_from_globalcontext(&env, pio_global);
        disarm(m);
        enif_demonitor_process(&env, m, &m->monitor);
        enif_release_resource(m);
    }
}

static void reader_down(ErlNifEnv *env, void *obj, ErlNifPid *pid, ErlNifMonitor *mon)
{
    UNUSED(env);
    struct Machine *m = obj;
    mutex_enter_blocking(&pio_lock);
    bool current = m->reader == *pid && enif_compare_monitors(mon, &m->monitor) == 0;
    if (current) {
        disarm(m);
    }
    mutex_exit(&pio_lock);
    if (current) {
        enif_release_resource(m);
    }
}

void rp2_pio_dispatch(GlobalContext *global)
{
    if (!__atomic_load_n(&rx_pending, __ATOMIC_ACQUIRE)) {
        return;
    }
    // One scheduler drains all armed slots. An IRQ during this scan requests
    // another pass; an IRQ before the clear is covered by this pass.
    __atomic_store_n(&rx_pending, false, __ATOMIC_RELEASE);
    for (uint i = 0; i < NUM_PIOS; i++) {
        for (uint sm = 0; sm < NUM_PIO_STATE_MACHINES; sm++) {
            mutex_enter_blocking(&pio_lock);
            struct Machine *m = armed[i][sm];
            if (!m || pio_sm_is_rx_fifo_empty(m->pio, sm)) {
                if (m) {
                    // A stale IRQ may have masked a newly armed empty slot.
                    pio_set_irqn_source_enabled(m->pio, 1, pio_get_rx_fifo_not_empty_interrupt_source(sm), true);
                }
                mutex_exit(&pio_lock);
                continue;
            }
            ErlNifPid reader = m->reader;
            BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3) + TERM_BOXED_REFERENCE_RESOURCE_SIZE + BOXED_INT64_SIZE, heap);
            term msg = term_alloc_tuple(3, &heap);
            term_put_tuple_element(msg, 0, globalcontext_make_atom(global, ATOM_STR("\x3", "pio")));
            term_put_tuple_element(msg, 1, term_from_resource(m, &heap));
            term_put_tuple_element(msg, 2, term_make_maybe_boxed_int64(pio_sm_get(m->pio, sm), &heap));
            cancel_reader(m);
            globalcontext_send_message(global, reader, msg);
            mutex_exit(&pio_lock);
            END_WITH_STACK_HEAP(heap, global);
        }
    }
}

static void end_read(struct Machine *m)
{
    struct Transfer *t = m->rx;
    if (t) {
        dma_channel_cleanup(t->rx);
        dma_channel_unclaim(t->rx);
        free(t->buffer);
        t->buffer = NULL;
        m->rx = NULL;
    }
}

static void restart_machine(struct Machine *m)
{
    // A failed TX resets both FIFOs. Stop RX before changing the DREQ.
    end_read(m);
    cancel_reader(m);
    m->enabled = false;
    pio_sm_set_enabled(m->pio, m->sm, false);
    pio_sm_clear_fifos(m->pio, m->sm);
    pio_sm_restart(m->pio, m->sm);
    pio_sm_clkdiv_restart(m->pio, m->sm);
    pio_sm_exec(m->pio, m->sm, pio_encode_jmp(m->offset));
    if (m->idle_high) {
        pio_sm_set_pins_with_mask64(m->pio, m->sm, m->idle_high, m->idle_high);
    }
}

static void end_transfer(struct Machine *m, bool abort)
{
    struct Transfer *t = m->writer;
    dma_channel_cleanup(t->tx);
    dma_channel_unclaim(t->tx);
    if (t->snapshot >= 0) {
        dma_channel_cleanup(t->snapshot);
        dma_channel_unclaim(t->snapshot);
    }
    if (abort) {
        restart_machine(m);
    }
    m->writer = NULL;
}

// The waiting process owns the transfer resource. If it dies, DMA must
// stop before the staging buffer can be collected, even for a shared SM.
static void destroy_transfer(ErlNifEnv *env, void *obj)
{
    UNUSED(env);
    struct Transfer *t = obj;
    struct Machine *m = t->machine;
    if (!m) {
        return;
    }
    mutex_enter_blocking(&pio_lock);
    if (m->writer == t) {
        end_transfer(m, true);
    } else if (m->rx == t) {
        end_read(m);
    }
    mutex_exit(&pio_lock);
    enif_release_resource(m);
}

static void close_machine(struct Machine *m)
{
    if (!m->pio) {
        return;
    }
    end_read(m);
    cancel_reader(m);
    if (m->writer) {
        end_transfer(m, true);
    }
    pio_sm_set_enabled(m->pio, m->sm, false);
    rp2_gpio_close(m->pins);
    // Removal needs only the length, not the caller's original code binary.
    pio_program_t program = { .length = m->length, .origin = -1 };
    pio_remove_program_and_unclaim_sm(&program, m->pio, m->sm, m->offset);
    m->pio = NULL;
}

static void destroy_machine(ErlNifEnv *env, void *obj)
{
    UNUSED(env);
    mutex_enter_blocking(&pio_lock);
    close_machine(obj);
    mutex_exit(&pio_lock);
}

static bool add_pins(uint64_t *pins, uint base, uint count)
{
    if (base >= NUM_BANK0_GPIOS || count > NUM_BANK0_GPIOS - base) {
        return false;
    }
    *pins |= ((1ull << count) - 1) << base;
    return true;
}

static term open_machine(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE + TUPLE_SIZE(2), argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // The normalized tuple is an internal interface, but callers can still
    // invoke the NIF directly. Validate every field before touching hardware.
    enum
    {
        Hz,
        Start,
        End,
        Bits,
        Optional,
        Dirs,
        Side,
        Out,
        OutN,
        Set,
        SetN,
        In,
        Jmp,
        InRight,
        Push,
        OutRight,
        Pull,
        Join,
        Enabled,
        IdleHigh,
        Fields
    };
    uint v[Fields];
    if (!term_is_binary(argv[0]) || !term_is_tuple(argv[1]) || term_get_tuple_arity(argv[1]) != Fields
        || !term_is_uint64(argv[2]) || !term_is_uint64(argv[3])) {
        return pair(ctx, ERROR_ATOM, BADARG_ATOM);
    }
    for (uint i = 0; i < Fields; i++) {
        term field = term_get_tuple_element(argv[1], i);
        if (!term_is_uint32(field)) {
            return pair(ctx, ERROR_ATOM, BADARG_ATOM);
        }
        v[i] = term_to_uint32(field);
    }
    uint64_t outputs = term_to_uint64(argv[2]);
    // Relative WAIT instructions can use other pins besides IN_BASE.
    uint64_t pins = outputs | term_to_uint64(argv[3]);
    uint16_t words[PIO_INSTRUCTION_COUNT];
    size_t bytes = term_binary_size(argv[0]);
    uint sys = clock_get_hz(clk_sys);
    if (!bytes || bytes > sizeof(words) || bytes % 2 || v[Start] > v[End] || v[End] >= bytes / 2
        || !v[Hz] || v[Hz] > sys || v[Bits] > 5 || v[Optional] > 1 || v[Bits] + v[Optional] > 5 || (!v[Bits] && v[Optional])
        || v[Dirs] > 1 || v[OutN] > 32 || v[SetN] > 5 || v[InRight] > 1 || v[OutRight] > 1
        || v[Push] > 32 || v[Pull] > 32 || v[Join] > PIO_FIFO_JOIN_RX || v[Enabled] > 1 || v[IdleHigh] > 1
        || pins >> NUM_BANK0_GPIOS || !add_pins(&pins, v[Side], v[Bits]) || !add_pins(&pins, v[Out], v[OutN])
        || !add_pins(&pins, v[Set], v[SetN]) || (v[In] != 255 && !add_pins(&pins, v[In], 1))
        || (v[Jmp] != 255 && !add_pins(&pins, v[Jmp], 1))) {
        return pair(ctx, ERROR_ATOM, BADARG_ATOM);
    }
    memcpy(words, term_binary_data(argv[0]), bytes);
    for (uint i = 0; i < bytes / 2; i++) {
        if (((words[i] >> 13) == 0 && (words[i] & 31) >= bytes / 2)
            || ((words[i] & 0xe060) == 0x2000 && !add_pins(&pins, words[i] & 31, 1))) {
            return pair(ctx, ERROR_ATOM, BADARG_ATOM);
        }
    }
    uint first = pins ? __builtin_ctzll(pins) : 0;
    uint last = pins ? 63 - __builtin_clzll(pins) : 0;
    uint64_t div = ((uint64_t) sys * 256 + v[Hz] / 2) / v[Hz];
    if (div > 65536u * 256 || (first < 16 && last >= 32)) {
        return pair(ctx, ERROR_ATOM, BADARG_ATOM);
    }

    pio_sm_config config = pio_get_default_sm_config();
    // A divider of 65536 is encoded as zero.
    sm_config_set_clkdiv_int_frac8(&config, (uint16_t) (div >> 8), div & 255);
    sm_config_set_fifo_join(&config, v[Join]);
    sm_config_set_in_shift(&config, v[InRight], v[Push] != 0, v[Push]);
    sm_config_set_out_shift(&config, v[OutRight], v[Pull] != 0, v[Pull]);
    if (v[Bits]) {
        sm_config_set_sideset(&config, v[Bits] + v[Optional], v[Optional], v[Dirs]);
        sm_config_set_sideset_pins(&config, v[Side]);
    }
    if (v[OutN]) {
        sm_config_set_out_pins(&config, v[Out], v[OutN]);
    }
    if (v[SetN]) {
        sm_config_set_set_pins(&config, v[Set], v[SetN]);
    }
    if (v[In] != 255) {
        sm_config_set_in_pins(&config, v[In]);
    }
    if (v[Jmp] != 255) {
        sm_config_set_jmp_pin(&config, v[Jmp]);
    }

    struct Machine *m = enif_alloc_resource(sm_type, sizeof(*m));
    if (!m) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    *m = (struct Machine){ .length = bytes / 2, .join = v[Join], .enabled = v[Enabled], .hz = (uint64_t) sys * 256 / div, .reader = INVALID_PROCESS_ID };
    pio_program_t program = { .instructions = words, .length = m->length, .origin = -1 };
    mutex_enter_blocking(&pio_lock);
    bool busy = !rp2_gpio_claim(pins);
    if (!busy && pio_claim_free_sm_and_add_program_for_gpio_range(&program, &m->pio, &m->sm, &m->offset, first, last - first + 1, true)) {
        sm_config_set_wrap(&config, m->offset + v[Start], m->offset + v[End]);
        if (pio_sm_init(m->pio, m->sm, m->offset, &config) != PICO_OK) {
            close_machine(m);
        } else {
            m->pins = pins;
            m->idle_high = v[IdleHigh] ? outputs : 0;
            pio_sm_set_pins_with_mask64(m->pio, m->sm, m->idle_high, pins);
            pio_sm_set_pindirs_with_mask64(m->pio, m->sm, outputs, pins);
            for (uint i = first; i <= last; i++) {
                if (pins & (1ull << i)) {
                    pio_gpio_init(m->pio, i);
                }
            }
            pio_sm_set_enabled(m->pio, m->sm, m->enabled);
        }
    }
    if (!busy && !m->pio) {
        rp2_gpio_release(pins);
    }
    mutex_exit(&pio_lock);
    term result = m->pio ? pair(ctx, OK_ATOM, term_from_resource(m, &ctx->heap)) : (busy ? PIO_ERROR("\x4", "busy") : PIO_ERROR("\x6", "no_pio"));
    enif_release_resource(m);
    return result;
}

static term command(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TUPLE_SIZE(7) + BOXED_INT64_SIZE, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    void *obj;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sm_type, &obj)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Machine *m = obj;
    term op = argv[1];
    term result = OK_ATOM;
    mutex_enter_blocking(&pio_lock);
    PIO p = m->pio;
    uint sm = m->sm;
    if (!p) {
        result = PIO_ERROR("\x6", "closed");
    } else if (op == PIO_ATOM("\x4", "once")) {
        uint i = pio_get_index(p);
        if (m->join == PIO_FIFO_JOIN_TX) {
            result = PIO_ERROR("\x8", "disabled");
        } else if (m->rx || m->reader != INVALID_PROCESS_ID || !irq_installed[i]) {
            result = PIO_ERROR("\x4", "busy");
        } else if (enif_monitor_process(erl_nif_env_from_context(ctx), m, &ctx->process_id, &m->monitor) != 0) {
            result = pair(ctx, ERROR_ATOM, OUT_OF_MEMORY_ATOM);
        } else {
            enif_keep_resource(m);
            m->reader = ctx->process_id;
            armed[i][sm] = m;
            // Level-triggered, including words queued before this call.
            pio_set_irqn_source_enabled(p, 1, pio_get_rx_fifo_not_empty_interrupt_source(sm), true);
        }
    } else if (op == FALSE_ATOM) {
        if (m->reader != INVALID_PROCESS_ID && m->reader != ctx->process_id) {
            result = PIO_ERROR("\x4", "busy");
        } else {
            cancel_reader(m);
        }
    } else if (term_is_uint32(op)) {
        if (m->join == PIO_FIFO_JOIN_RX) {
            result = PIO_ERROR("\x8", "disabled");
        } else if (m->writer) {
            result = PIO_ERROR("\x4", "busy");
        } else if (pio_sm_is_tx_fifo_full(p, sm)) {
            result = PIO_ERROR("\x4", "full");
        } else {
            pio_sm_put(p, sm, term_to_uint32(op));
        }
    } else if (op == PIO_ATOM("\x3", "get")) {
        if (m->join == PIO_FIFO_JOIN_TX) {
            result = PIO_ERROR("\x8", "disabled");
        } else if (m->rx || m->reader != INVALID_PROCESS_ID) {
            result = PIO_ERROR("\x4", "busy");
        } else if (pio_sm_is_rx_fifo_empty(p, sm)) {
            result = PIO_ERROR("\x5", "empty");
        } else {
            result = pair(ctx, OK_ATOM, term_make_maybe_boxed_int64(pio_sm_get(p, sm), &ctx->heap));
        }
    } else if (op == PIO_ATOM("\x4", "info")) {
        result = term_alloc_tuple(7, &ctx->heap);
        term_put_tuple_element(result, 0, term_from_int(pio_get_index(p)));
        term_put_tuple_element(result, 1, term_from_int(sm));
        term_put_tuple_element(result, 2, term_from_int(m->offset));
        term_put_tuple_element(result, 3, term_make_maybe_boxed_int64(m->hz, &ctx->heap));
        term_put_tuple_element(result, 4, m->enabled ? TRUE_ATOM : FALSE_ATOM);
        term_put_tuple_element(result, 5, term_from_int(pio_sm_get_tx_fifo_level(p, sm)));
        term_put_tuple_element(result, 6, term_from_int(pio_sm_get_rx_fifo_level(p, sm)));
    } else if (op == PIO_ATOM("\x5", "close")) {
        close_machine(m);
    } else if (m->writer || m->rx) {
        result = PIO_ERROR("\x4", "busy");
    } else if (op == PIO_ATOM("\x7", "restart")) {
        restart_machine(m);
    } else if (op == PIO_ATOM("\x6", "enable") || op == PIO_ATOM("\x7", "disable")) {
        m->enabled = op == PIO_ATOM("\x6", "enable");
        pio_sm_set_enabled(p, sm, m->enabled);
    } else {
        result = pair(ctx, ERROR_ATOM, BADARG_ATOM);
    }
    mutex_exit(&pio_lock);
    return result;
}

static term start_read(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE + TUPLE_SIZE(2), argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    void *obj;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sm_type, &obj)
        || !term_is_uint32(argv[1]) || !term_is_uint32(argv[2])) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Machine *m = obj;
    uint32_t count = term_to_uint32(argv[1]);
    // RP2350 reserves the upper four count bits for the transfer mode.
    if (count > 0x0FFFFFFF) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Transfer *t = enif_alloc_resource(transfer_type, sizeof(*t));
    if (!t) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    *t = (struct Transfer){ .deadline = make_timeout_time_ms(term_to_uint32(argv[2])) };
    mutex_enter_blocking(&pio_lock);
    term result;
    if (!m->pio) {
        result = PIO_ERROR("\x6", "closed");
    } else if (m->rx || m->reader != INVALID_PROCESS_ID) {
        result = PIO_ERROR("\x4", "busy");
    } else if (m->join == PIO_FIFO_JOIN_TX || !m->enabled) {
        result = PIO_ERROR("\x8", "disabled");
    } else if (!count) {
        result = pair(ctx, OK_ATOM, term_create_uninitialized_binary(0, &ctx->heap, ctx->global));
    } else if (time_reached(t->deadline)) {
        result = PIO_ERROR("\x7", "timeout");
    } else if ((t->rx = dma_claim_unused_channel(false)) < 0) {
        result = PIO_ERROR("\x6", "no_dma");
    } else if (!(t->buffer = refc_binary_create_refc(count * sizeof(uint32_t)))) {
        dma_channel_unclaim(t->rx);
        mutex_exit(&pio_lock);
        enif_release_resource(t);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    } else {
        enif_keep_resource(m);
        t->machine = m;
        m->rx = t;
        dma_channel_config_t config = dma_channel_get_default_config(t->rx);
        channel_config_set_read_increment(&config, false);
        channel_config_set_write_increment(&config, true);
        channel_config_set_dreq(&config, pio_get_dreq(m->pio, m->sm, false));
        dma_channel_configure(t->rx, &config, t->buffer->data, &m->pio->rxf[m->sm], count, true);
        result = pair(ctx, OK_ATOM, term_from_resource(t, &ctx->heap));
    }
    mutex_exit(&pio_lock);
    enif_release_resource(t);
    return result;
}

static term poll_read(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) + TERM_BOXED_REFC_BINARY_SIZE, argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    void *obj;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], transfer_type, &obj)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Transfer *t = obj;
    struct Machine *m = t->machine;
    mutex_enter_blocking(&pio_lock);
    if (m->rx != t) {
        mutex_exit(&pio_lock);
        return PIO_ERROR("\x6", "closed");
    }
    bool busy = dma_channel_is_busy(t->rx);
    bool failed = dma_channel_hw_addr(t->rx)->ctrl_trig & DMA_CH0_CTRL_TRIG_AHB_ERROR_BITS;
    if (failed || time_reached(t->deadline)) {
        end_read(m);
        mutex_exit(&pio_lock);
        return failed ? PIO_ERROR("\x3", "dma") : PIO_ERROR("\x7", "timeout");
    }
    if (busy) {
        mutex_exit(&pio_lock);
        return PIO_ATOM("\x4", "wait");
    }
    // Only a complete, immutable buffer can be handed to the Erlang heap.
    struct RefcBinary *buffer = t->buffer;
    t->buffer = NULL;
    end_read(m);
    mutex_exit(&pio_lock);
    return pair(ctx, OK_ATOM, term_from_refc_binary(buffer, &ctx->heap, ctx->global));
}

static term start_write(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE + TUPLE_SIZE(2), argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    void *obj;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sm_type, &obj) || !term_is_binary(argv[1])
        || !term_is_uint32(argv[2]) || term_to_uint32(argv[2]) > 3 || !term_is_uint32(argv[3]) || !term_is_uint32(argv[4])) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Machine *m = obj;
    size_t bytes = term_binary_size(argv[1]);
    uint mode = term_to_uint32(argv[2]);
    // Bit 0 requests continuity and bit 1 requests a fresh terminal stall.
    // Both require detecting intermediate stalls, even with a late poll.
    if (bytes % 4 || bytes > UINT32_MAX / 4 || (!(mode & 2) && term_to_uint32(argv[3]))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Transfer *t = enif_alloc_resource(transfer_type, sizeof(*t) + bytes);
    if (!t) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    *t = (struct Transfer){ .snapshot = -1, .stall = mode & 2, .prefill = mode != 0, .idle_us = term_to_uint32(argv[3]), .deadline = make_timeout_time_ms(term_to_uint32(argv[4])) };
    if (bytes) {
        memcpy(t->words, term_binary_data(argv[1]), bytes);
    }
    mutex_enter_blocking(&pio_lock);
    term result;
    if (!m->pio) {
        result = PIO_ERROR("\x6", "closed");
    } else if (m->writer || (t->prefill && !pio_sm_is_tx_fifo_empty(m->pio, m->sm))) {
        result = PIO_ERROR("\x4", "busy");
    } else if (m->join == PIO_FIFO_JOIN_RX || !m->enabled) {
        result = PIO_ERROR("\x8", "disabled");
    } else if (!bytes) {
        result = OK_ATOM;
    } else if (time_reached(t->deadline)) {
        result = PIO_ERROR("\x7", "timeout");
    } else if ((t->tx = dma_claim_unused_channel(false)) < 0) {
        result = PIO_ERROR("\x6", "no_dma");
    } else if (t->prefill && bytes > 4 * sizeof(uint32_t) && (t->snapshot = dma_claim_unused_channel(false)) < 0) {
        dma_channel_unclaim(t->tx);
        result = PIO_ERROR("\x6", "no_dma");
    } else {
        enif_keep_resource(m);
        t->machine = m;
        m->writer = t;
        if (t->prefill) {
            pio_sm_set_enabled(m->pio, m->sm, false);
        }
        dma_channel_config_t config = dma_channel_get_default_config(t->tx);
        channel_config_set_dreq(&config, pio_get_dreq(m->pio, m->sm, true));
        // For frames larger than a FIFO, sample sticky TXSTALL immediately
        // at DMA completion, before the tail drains. A later scheduler poll
        // alone cannot distinguish an underrun from the final idle stall.
        if (t->snapshot >= 0) {
            dma_channel_config_t sample = dma_channel_get_default_config(t->snapshot);
            dma_channel_configure(t->snapshot, &sample, &t->debug, &m->pio->fdebug, 1, false);
            channel_config_set_chain_to(&config, t->snapshot);
        }
        dma_channel_configure(t->tx, &config, &m->pio->txf[m->sm], t->words, bytes / 4, true);
        result = pair(ctx, OK_ATOM, term_from_resource(t, &ctx->heap));
    }
    mutex_exit(&pio_lock);
    enif_release_resource(t);
    return result;
}

static term poll_write(Context *ctx, int argc, term argv[])
{
    if (memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    void *obj;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], transfer_type, &obj)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Transfer *t = obj;
    struct Machine *m = t->machine;
    mutex_enter_blocking(&pio_lock);
    if (m->writer != t) {
        mutex_exit(&pio_lock);
        return PIO_ERROR("\x6", "closed");
    }
    uint32_t mask = 1u << (PIO_FDEBUG_TXSTALL_LSB + m->sm);
    term wait = PIO_ATOM("\x4", "wait");
    term result = wait;
    bool busy = dma_channel_is_busy(t->tx) || (t->snapshot >= 0 && dma_channel_is_busy(t->snapshot));
    uint32_t errors = dma_channel_hw_addr(t->tx)->ctrl_trig;
    if (t->snapshot >= 0) {
        errors |= dma_channel_hw_addr(t->snapshot)->ctrl_trig;
    }
    if (errors & DMA_CH0_CTRL_TRIG_AHB_ERROR_BITS) {
        result = PIO_ERROR("\x3", "dma");
    } else if (time_reached(t->deadline)) {
        result = PIO_ERROR("\x7", "timeout");
    } else if (t->prefill) {
        if (!busy || pio_sm_is_tx_fifo_full(m->pio, m->sm)) {
            // Clear the previous frame's stall only once data is present.
            m->pio->fdebug = mask;
            if (!busy) {
                t->debug = 0;
            }
            t->prefill = false;
            pio_sm_set_enabled(m->pio, m->sm, true);
        }
    } else if (!busy) {
        if (t->debug & mask) {
            result = PIO_ERROR("\x8", "underrun");
        } else if (t->latching) {
            if (time_reached(t->idle_until)) {
                result = OK_ATOM;
            }
        } else if (!t->stall || (pio_sm_is_tx_fifo_empty(m->pio, m->sm) && (m->pio->fdebug & mask))) {
            if (!t->idle_us) {
                result = OK_ATOM;
            } else {
                t->idle_until = make_timeout_time_us(t->idle_us);
                t->latching = true;
            }
        }
    }
    if (result != wait) {
        end_transfer(m, result != OK_ATOM);
    }
    mutex_exit(&pio_lock);
    return result;
}

static void init_pio(GlobalContext *global)
{
    static const ErlNifResourceTypeInit type = { .members = 3, .dtor = destroy_machine, .down = reader_down };
    static const ErlNifResourceTypeInit transfer = { .members = 1, .dtor = destroy_transfer };
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, global);
    sm_type = enif_init_resource_type(&env, "pio_sm", &type, ERL_NIF_RT_CREATE, NULL);
    transfer_type = enif_init_resource_type(&env, "pio_transfer", &transfer, ERL_NIF_RT_CREATE, NULL);
    pio_global = global;
    rx_pending = false;
    for (uint i = 0; i < NUM_PIOS; i++) {
        PIO p = pio_get_instance(i);
        uint irq = pio_get_irq_num(p, 1);
        irq_installed[i] = !irq_has_handler(irq) && !p->inte1 && !p->intf1;
        if (irq_installed[i]) {
            irq_set_exclusive_handler(irq, rx_irq);
            irq_set_enabled(irq, true);
        }
    }
}

static void destroy_pio(GlobalContext *global)
{
    UNUSED(global);
    for (uint i = 0; i < NUM_PIOS; i++) {
        if (!irq_installed[i]) {
            continue;
        }
        uint irq = pio_get_irq_num(pio_get_instance(i), 1);
        irq_set_enabled(irq, false);
        irq_remove_handler(irq, rx_irq);
        irq_installed[i] = false;
        for (uint sm = 0; sm < NUM_PIO_STATE_MACHINES; sm++) {
            struct Machine *m = armed[i][sm];
            if (m) {
                enif_keep_resource(m);
                cancel_reader(m);
                enif_release_resource(m);
            }
        }
    }
}

static const struct Nif *get_pio_nif(const char *name)
{
    static const struct Nif open = { .base.type = NIFFunctionType, .nif_ptr = open_machine };
    static const struct Nif cmd = { .base.type = NIFFunctionType, .nif_ptr = command };
    static const struct Nif rx_start = { .base.type = NIFFunctionType, .nif_ptr = start_read };
    static const struct Nif rx_poll = { .base.type = NIFFunctionType, .nif_ptr = poll_read };
    static const struct Nif start = { .base.type = NIFFunctionType, .nif_ptr = start_write };
    static const struct Nif poll = { .base.type = NIFFunctionType, .nif_ptr = poll_write };
    if (!strcmp(name, "pio:start_read/3")) {
        return &rx_start;
    }
    if (!strcmp(name, "pio:poll_read/1")) {
        return &rx_poll;
    }
    if (!strcmp(name, "pio:start_write/5")) {
        return &start;
    }
    if (!strcmp(name, "pio:poll_write/1")) {
        return &poll;
    }
    if (!strcmp(name, "pio:open_nif/4")) {
        return &open;
    }
    if (!strcmp(name, "pio:command/2")) {
        return &cmd;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(pio, init_pio, destroy_pio, get_pio_nif)
