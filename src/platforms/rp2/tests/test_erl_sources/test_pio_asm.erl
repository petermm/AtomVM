%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(test_pio_asm).
-export([start/0]).

start() ->
    {ok, #{code := <<16#9FA0:16/little, 16#F724:16/little, 16#6601:16/little, 16#0042:16/little>>}} = uart(
        5, 1
    ),
    {ok, #{
        code :=
            <<16#9FA0:16/little, 16#F728:16/little, 16#6601:16/little, 16#0042:16/little,
                16#BF42:16/little>>
    }} = uart(9, 2),
    {error, {1, bad_frame}} = uart(4, 1),
    {error, {1, bad_frame}} = uart(10, 2),
    {error, {1, bad_frame}} = uart(8, 3),
    %% Reference words from Pico SDK 2.3.1 pioasm -o hex.
    {ok, #{
        code := WS2812 =
            <<16#6321:16/little, 16#1223:16/little, 16#1200:16/little, 16#A242:16/little>>,
        wrap := {0, 3},
        side_set := {1, required, pins}
    }} = pio_asm:assemble([
        {side_set, 1},
        wrap_target,
        {label, loop},
        {{out, x, 1}, 0, 3},
        {{jmp, not_x, zero}, 1, 2},
        {{jmp, loop}, 1, 2},
        {label, zero},
        {nop, 0, 2},
        wrap
    ]),
    {ok, #{
        code := WS2812, wrap := {0, 3}, side_set := {1, required, pins}, bit_clock_hz := 8000000
    }} =
        bit_program(375, 875, 750, 500),
    %% One cycle high, sixteen more for a one, two cycles low.
    {ok, #{code := <<16#6121:16/little, 16#1023:16/little, 16#1F00:16/little, 16#AF42:16/little>>}} =
        bit_program(100, 1800, 1700, 200),
    {error, {1, timing}} = bit_program(100, 1900, 1800, 200),
    {error, {2, bad_pulse}} = bit_program(0, 1250, 750, 500),
    {error, {3, timing}} = bit_program(375, 875, 750, 501),
    {error, {3, timing}} = bit_program(750, 500, 375, 875),
    {ok, #{
        bit_clock_hz := 400000, code := <<16#6021:16/little, 16#A109:16/little, 16#A001:16/little>>
    }} =
        pio_program:compile([
            pio_program:repeat_forever([
                pio_program:read_output_bit(),
                pio_program:if_bit_zero(pulse(5000, 5000)),
                pio_program:if_bit_one([
                    pio_program:set_output_pins(low),
                    pio_program:wait_microseconds(5),
                    pio_program:set_output_pins(high),
                    pio_program:wait_microseconds(5)
                ])
            ])
        ]),
    %% A 40 ns high and 1 us low share a 25 MHz clock (1 and 25 cycles).
    {ok, #{clock_hz := 25000000, code := <<16#E01F:16/little, 16#F800:16/little>>}} =
        pio_program:compile([
            pio_program:repeat_forever([
                pio_program:set_output_pins(high),
                pio_program:wait_nanoseconds(40),
                pio_program:set_output_pins(low),
                pio_program:wait_microseconds(1)
            ])
        ]),
    {ok, #{code := Code, wrap := {1, 10}}} = pio_asm:assemble([
        {wait, 1, gpio, 13},
        wrap_target,
        {wait, 0, irq, {rel, 3}},
        {in, pins, 32},
        {out, pindirs, 5},
        {push, iffull, noblock},
        pull,
        {mov, x, invert, osr},
        {mov, pins, reverse, y},
        {irq, wait, {rel, 2}},
        {irq, clear, 7},
        {set, y, 31},
        wrap,
        {jmp, x_dec, 0}
    ]),
    [
        16#208D,
        16#2053,
        16#4000,
        16#6085,
        16#8040,
        16#80A0,
        16#A02F,
        16#A012,
        16#C032,
        16#C047,
        16#E05F,
        16#0040
    ] = [W || <<W:16/little>> <= Code],
    {ok, _} = pio_asm:assemble([{side_set, 1}, {nop, 1, 15}]),
    {error, {2, bad_delay}} = pio_asm:assemble([{side_set, 1}, {nop, 1, 16}]),
    {error, {2, bad_side_set}} = pio_asm:assemble([{side_set, 1}, nop]),
    {error, {1, unknown_label}} = pio_asm:assemble([{jmp, unknown}]),
    {error, {2, duplicate_label}} = pio_asm:assemble([{label, a}, {label, a}, nop]),
    {error, {1, bad_target}} = pio_asm:assemble([{jmp, 1}]),
    {error, {1, bad_instruction}} = pio_asm:assemble([{set, pins, 32}]),
    {ok, _} = pio_asm:assemble(lists:duplicate(32, nop)),
    {error, {33, too_long}} = pio_asm:assemble(lists:duplicate(33, nop)),
    {ok, _} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:set_output_pins(high),
            pio_program:wait_milliseconds(500),
            pio_program:set_output_pins(low),
            pio_program:wait_milliseconds(500)
        ])
    ]),
    {error, {1, bad_repeat}} = pio_program:compile([
        pio_program:repeat(33, [pio_program:set_output_pins(low)])
    ]),
    {error, {2, bad_duration}} = pio_program:compile([
        pio_program:set_output_pins(high), pio_program:wait_microseconds(0)
    ]),
    {error, {2, timing}} = pio_program:compile([
        pio_program:repeat(2, [pio_program:set_output_pins(low), pio_program:wait_microseconds(1)])
    ]),
    {error, {32, too_long}} = pio_program:compile(
        lists:duplicate(32, pio_program:set_output_pins(high))
    ),
    ok.

uart(Bits, Stops) ->
    Period = pio_program:wait_bit_periods(1),
    pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_word(),
            pio_program:set_output_pins(low),
            Period,
            pio_program:repeat(Bits, [pio_program:shift_output_bit(), Period]),
            pio_program:set_output_pins(high),
            pio_program:wait_bit_periods(Stops)
        ])
    ]).

bit_program(H0, L0, H1, L1) ->
    pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_bit(),
            pio_program:if_bit_zero(pulse(H0, L0)),
            pio_program:if_bit_one(pulse(H1, L1))
        ])
    ]).

pulse(High, Low) ->
    [
        pio_program:set_output_pins(high),
        pio_program:wait_nanoseconds(High),
        pio_program:set_output_pins(low),
        pio_program:wait_nanoseconds(Low)
    ].
