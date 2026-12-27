%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% Connect a driven button to GPIO5 and a quadrature encoder to GPIO6/7.
%% Use external pull resistors for passive contacts.
-module(pio_changes).
-export([start/0]).

start() ->
    Button = monitor_pins([button], #{button => 5}),
    Encoder = monitor_pins([a, b], #{a => 6, b => 7}),
    poll(Button, Encoder).

monitor_pins(Names, Wiring) ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([pio_program:capture_input_change(Names)])
    ]),
    {ok, SM} = pio_program:start(Program, #{input => Wiring}),
    SM.

poll(Button, Encoder) ->
    case {pio:get(Button), pio:get(Encoder)} of
        {{error, empty}, {error, empty}} -> timer:sleep(1);
        {B, E} -> io:format("button: ~p encoder: ~p~n", [B, E])
    end,
    poll(Button, Encoder).
