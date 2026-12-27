%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% Build with AVM_RP2_PIO enabled. Probe GPIO6 for a 12.5 MHz square wave.
-module(pio_square_wave).
-export([start/0]).

start() ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:set_output_pins(high),
            pio_program:wait_nanoseconds(40),
            pio_program:set_output_pins(low),
            pio_program:wait_nanoseconds(40)
        ])
    ]),
    {ok, SM} = pio_program:start(Program, #{output => 6}),
    timer:sleep(10000),
    pio:close(SM).
