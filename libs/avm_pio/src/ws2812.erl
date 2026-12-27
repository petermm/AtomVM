%% This file is part of AtomVM.
%% PIO program adapted from pico-examples and Paul Guyot's AtomVM WS2812 driver.
%% Copyright (c) 2020 Raspberry Pi (Trading) Ltd.
%% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: BSD-3-Clause

%% @doc WS2812 RGB strips on RP2. Requires AVM_RP2_PIO.
-module(ws2812).
-export([init/1, write/2, deinit/1]).
-export_type([color/0, ws2812_resource/0]).
-type color() :: {0..255, 0..255, 0..255}.
-type ws2812_resource() :: pio:sm().

-spec init(non_neg_integer()) -> {ok, ws2812_resource()} | {error, atom()}.
init(Pin) ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_bit(),
            pio_program:if_bit_zero([
                pio_program:set_output_pins(high),
                pio_program:wait_nanoseconds(375),
                pio_program:set_output_pins(low),
                pio_program:wait_nanoseconds(875)
            ]),
            pio_program:if_bit_one([
                pio_program:set_output_pins(high),
                pio_program:wait_nanoseconds(750),
                pio_program:set_output_pins(low),
                pio_program:wait_nanoseconds(500)
            ])
        ])
    ]),
    pio_program:start(Program, #{output => Pin, bits_per_word => 24}).

-spec write(ws2812_resource(), [color()]) -> ok | {error, atom()}.
write(SM, Colors) ->
    Frame = pack(Colors, <<>>),
    pio:write(SM, Frame, #{
        continuous => true,
        completion => tx_stall,
        idle_us => 300,
        timeout_ms => 100 + (byte_size(Frame) * 30 div 4000)
    }).

pack([], Frame) ->
    Frame;
pack([{R, G, B} | Rest], Frame) when
    is_integer(R),
    R >= 0,
    R =< 255,
    is_integer(G),
    G >= 0,
    G =< 255,
    is_integer(B),
    B >= 0,
    B =< 255
->
    pack(Rest, <<Frame/binary, 0, B, R, G>>);
pack(_, _) ->
    error(badarg).

-spec deinit(ws2812_resource()) -> ok | {error, atom()}.
deinit(SM) -> pio:close(SM).
