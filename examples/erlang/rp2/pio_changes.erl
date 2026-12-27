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
    listen(Button, Encoder).

monitor_pins(Names, Wiring) ->
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([pio_program:capture_input_change(Names)])
    ]),
    {ok, SM} = pio_program:start(Program, #{input => Wiring}),
    ok = pio:set_active(SM, once),
    SM.

listen(Button, Encoder) ->
    receive
        {pio, Button, Level} ->
            io:format("button: ~p~n", [Level]),
            ok = pio:set_active(Button, once);
        {pio, Encoder, State} ->
            io:format("encoder: ~p~n", [State]),
            ok = pio:set_active(Encoder, once)
    end,
    listen(Button, Encoder).
