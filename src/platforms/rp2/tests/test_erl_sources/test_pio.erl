%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(test_pio).
-export([start/0]).

start() ->
    {ok, Echo} = pio_asm:assemble([pull, {mov, isr, osr}, push, {jmp, 0}]),
    Opts = #{clock_hz => 1000000},
    {error, badarg} = pio:open(Echo#{version => 1}, Opts),
    {error, badarg} = pio:open(Echo#{code => <<1>>}, Opts),
    {error, badarg} = pio:open(Echo, Opts#{clock_hz => 1}),
    {ok, SM} = pio:open(Echo, Opts),
    #{offset := Offset, enabled := false, clock_hz := 1000000} = pio:info(SM),
    true = Offset > 0,
    {error, empty} = pio:get(SM),
    Words = [16#FE012345, 0, 16#80000000, 16#FFFFFFFF],
    lists:foreach(fun(W) -> ok = pio:put(SM, W) end, Words),
    {error, full} = pio:put(SM, 1),
    ok = pio:enable(SM),
    timer:sleep(2),
    ok = pio:disable(SM),
    lists:foreach(fun(W) -> {ok, W} = pio:get(SM) end, Words),
    ok = pio:put(SM, 42),
    ok = pio:restart(SM),
    #{enabled := false, tx_level := 0} = pio:info(SM),
    ok = pio:close(SM),
    {error, closed} = pio:enable(SM),
    {ok, Pins} = pio_asm:assemble([
        {set, pins, 1}, nop, {in, pins, 1}, push, {set, pins, 0}, nop, {in, pins, 1}, push, pull
    ]),
    Mapping = Opts#{
        set_pins => {6, 1}, in_base => 6, outputs => [{6, 1}], in_shift => {left, manual}
    },
    {ok, A} = pio:open(Pins, Mapping),
    {error, busy} = pio:open(Pins, Mapping),
    ok = pio:enable(A),
    timer:sleep(2),
    {ok, 1} = pio:get(A),
    {ok, 0} = pio:get(A),
    ok = pio:close(A),
    {ok, B} = pio:open(Pins, Mapping#{fifo_join => tx}),
    {error, disabled} = pio:get(B),
    ok = pio:close(B),
    Machines = exhaust(Echo, Opts, []),
    true = length(Machines) >= 4,
    lists:foreach(fun(M) -> ok = pio:close(M) end, Machines),
    {ok, C} = pio:open(Echo, Opts#{fifo_join => rx}),
    {error, disabled} = pio:put(C, 1),
    ok = pio:close(C),
    test_frames(Echo, Opts#{enabled => true}).

test_frames(Echo, Opts) ->
    {ok, SM} = pio:open(Echo, Opts),
    ok = pio:write(SM, <<16#12345678:32/little>>, #{}),
    timer:sleep(2),
    {ok, 16#12345678} = pio:get(SM),
    Bytes = <<16#96, 16#3D>>,
    ok = pio:write(SM, pio:pack_bytes(Bytes, msb_first), #{}),
    ok = pio:write(SM, pio:pack_bytes(Bytes, lsb_first), #{}),
    timer:sleep(2),
    {ok, 16#96000000} = pio:get(SM),
    {ok, 16#3D000000} = pio:get(SM),
    {ok, 16#96} = pio:get(SM),
    {ok, 16#3D} = pio:get(SM),
    ok = pio:close(SM),
    %% The first PULL stalls before the frame. Once the word is consumed
    %% there is no second PULL: neither the old stall nor empty TX suffices.
    {ok, Stuck} = pio_asm:assemble([pull, {wait, 1, irq, 0}]),
    {ok, Blocked} = pio:open(Stuck, Opts),
    {error, timeout} = pio:write(Blocked, <<0:32>>, #{completion => tx_stall, timeout_ms => 10}),
    #{enabled := false, tx_level := 0} = pio:info(Blocked),
    ok = pio:close(Blocked),
    ok.

exhaust(P, O, Acc) when length(Acc) =< 12 ->
    case pio:open(P, O) of
        {ok, M} -> exhaust(P, O, [M | Acc]);
        {error, no_pio} -> Acc
    end.
