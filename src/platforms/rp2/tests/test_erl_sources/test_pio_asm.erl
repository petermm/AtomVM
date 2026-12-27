%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(test_pio_asm).
-export([start/0]).

start() ->
    %% Reference words from Pico SDK 2.3.1 pioasm -o hex.
    {ok, #{
        code := <<16#6321:16/little, 16#1223:16/little, 16#1200:16/little, 16#A242:16/little>>,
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
    ok.
