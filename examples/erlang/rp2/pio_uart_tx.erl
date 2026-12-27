%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% Connect GPIO6 to a 3.3 V UART receiver at 115200 baud, 8N1.
-module(pio_uart_tx).
-export([start/0]).

start() ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_word(),
            pio_program:set_output_pins(low),
            pio_program:wait_bit_periods(1),
            pio_program:repeat(8, [
                pio_program:shift_output_bit(),
                pio_program:wait_bit_periods(1)
            ]),
            pio_program:set_output_pins(high),
            pio_program:wait_bit_periods(1)
        ])
    ]),
    {ok, SM} = pio_program:start(Program, #{
        output => 6, baud_rate => 115200, bit_order => lsb_first, idle_level => high
    }),
    ok = pio:put(SM, $A),
    ok = pio:put(SM, $V),
    timer:sleep(1),
    pio:close(SM).
