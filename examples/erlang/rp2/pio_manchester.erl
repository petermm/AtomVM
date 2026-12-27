%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% Probe GPIO6 for 0x96 0x3D at 100 kbit/s, most significant bit first.
-module(pio_manchester).
-export([start/0]).

start() ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_bit(),
            pio_program:if_bit_zero([
                pio_program:set_output_pins(high),
                pio_program:wait_microseconds(5),
                pio_program:set_output_pins(low),
                pio_program:wait_microseconds(5)
            ]),
            pio_program:if_bit_one([
                pio_program:set_output_pins(low),
                pio_program:wait_microseconds(5),
                pio_program:set_output_pins(high),
                pio_program:wait_microseconds(5)
            ])
        ])
    ]),
    {ok, SM} = pio_program:start(Program, #{output => 6, bits_per_word => 8}),
    Words = pio:pack_bytes(<<16#96, 16#3D>>, msb_first),
    ok = pio:write(SM, Words, #{continuous => true, completion => tx_stall}),
    pio:close(SM).
