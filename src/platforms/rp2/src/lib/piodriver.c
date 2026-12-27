/*
 * This file is part of AtomVM.
 * Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "context.h"
#include "defaultatoms.h"
#include "erl_nif_priv.h"
#include "nifs.h"
#include "rp2_sys.h"

#include <hardware/clocks.h>
#include <hardware/pio.h>
#include <pico/mutex.h>

static ErlNifResourceType *sm_type;
auto_init_mutex(pio_lock);
static uint64_t claimed_pins;

struct Machine
{
    PIO pio;
    uint sm, offset, length, hz;
    uint64_t pins;
    enum pio_fifo_join join;
    bool enabled;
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

static void close_machine(struct Machine *m)
{
    if (!m->pio) {
        return;
    }
    pio_sm_set_enabled(m->pio, m->sm, false);
    for (uint i = 0; i < NUM_BANK0_GPIOS; i++) {
        if ((m->pins & (1ull << i)) && gpio_get_function(i) == pio_get_funcsel(m->pio)) {
            gpio_deinit(i);
        }
    }
    claimed_pins &= ~m->pins;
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
        Fields
    };
    uint v[Fields];
    if (!term_is_binary(argv[0]) || !term_is_tuple(argv[1]) || term_get_tuple_arity(argv[1]) != Fields || !term_is_uint64(argv[2])) {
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
    uint64_t pins = outputs;
    uint16_t words[PIO_INSTRUCTION_COUNT];
    size_t bytes = term_binary_size(argv[0]);
    uint sys = clock_get_hz(clk_sys);
    if (!bytes || bytes > sizeof(words) || bytes % 2 || v[Start] > v[End] || v[End] >= bytes / 2
        || !v[Hz] || v[Hz] > sys || v[Bits] > 5 || v[Optional] > 1 || v[Bits] + v[Optional] > 5 || (!v[Bits] && v[Optional])
        || v[Dirs] > 1 || v[OutN] > 32 || v[SetN] > 5 || v[InRight] > 1 || v[OutRight] > 1
        || v[Push] > 32 || v[Pull] > 32 || v[Join] > PIO_FIFO_JOIN_RX || v[Enabled] > 1
        || outputs >> NUM_BANK0_GPIOS || !add_pins(&pins, v[Side], v[Bits]) || !add_pins(&pins, v[Out], v[OutN])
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
    *m = (struct Machine){ .length = bytes / 2, .join = v[Join], .enabled = v[Enabled], .hz = (uint64_t) sys * 256 / div };
    pio_program_t program = { .instructions = words, .length = m->length, .origin = -1 };
    mutex_enter_blocking(&pio_lock);
    bool busy = (claimed_pins & pins) != 0;
    for (uint i = first; i <= last && !busy; i++) {
        if (pins & (1ull << i)) {
            busy = gpio_get_function(i) != GPIO_FUNC_NULL;
        }
    }
    if (!busy && pio_claim_free_sm_and_add_program_for_gpio_range(&program, &m->pio, &m->sm, &m->offset, first, last - first + 1, true)) {
        sm_config_set_wrap(&config, m->offset + v[Start], m->offset + v[End]);
        if (pio_sm_init(m->pio, m->sm, m->offset, &config) != PICO_OK) {
            close_machine(m);
        } else {
            claimed_pins |= pins;
            m->pins = pins;
            pio_sm_set_pins_with_mask64(m->pio, m->sm, 0, pins);
            pio_sm_set_pindirs_with_mask64(m->pio, m->sm, outputs, pins);
            for (uint i = first; i <= last; i++) {
                if (pins & (1ull << i)) {
                    pio_gpio_init(m->pio, i);
                }
            }
            pio_sm_set_enabled(m->pio, m->sm, m->enabled);
        }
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
    } else if (term_is_uint32(op)) {
        if (m->join == PIO_FIFO_JOIN_RX) {
            result = PIO_ERROR("\x8", "disabled");
        } else if (pio_sm_is_tx_fifo_full(p, sm)) {
            result = PIO_ERROR("\x4", "full");
        } else {
            pio_sm_put(p, sm, term_to_uint32(op));
        }
    } else if (op == PIO_ATOM("\x3", "get")) {
        if (m->join == PIO_FIFO_JOIN_TX) {
            result = PIO_ERROR("\x8", "disabled");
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
    } else if (op == PIO_ATOM("\x7", "restart")) {
        m->enabled = false;
        pio_sm_set_enabled(p, sm, false);
        pio_sm_clear_fifos(p, sm);
        pio_sm_restart(p, sm);
        pio_sm_clkdiv_restart(p, sm);
        pio_sm_exec(p, sm, pio_encode_jmp(m->offset));
    } else if (op == PIO_ATOM("\x6", "enable") || op == PIO_ATOM("\x7", "disable")) {
        m->enabled = op == PIO_ATOM("\x6", "enable");
        pio_sm_set_enabled(p, sm, m->enabled);
    } else {
        result = pair(ctx, ERROR_ATOM, BADARG_ATOM);
    }
    mutex_exit(&pio_lock);
    return result;
}

static void init_pio(GlobalContext *global)
{
    static const ErlNifResourceTypeInit type = { .members = 1, .dtor = destroy_machine };
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, global);
    sm_type = enif_init_resource_type(&env, "pio_sm", &type, ERL_NIF_RT_CREATE, NULL);
}

static const struct Nif *get_pio_nif(const char *name)
{
    static const struct Nif open = { .base.type = NIFFunctionType, .nif_ptr = open_machine };
    static const struct Nif cmd = { .base.type = NIFFunctionType, .nif_ptr = command };
    if (!strcmp(name, "pio:open_nif/3")) {
        return &open;
    }
    if (!strcmp(name, "pio:command/2")) {
        return &cmd;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(pio, init_pio, NULL, get_pio_nif)
