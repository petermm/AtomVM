%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_uart).
-export([start/0]).

start() ->
    % Keep an unconnected RX pin at the UART idle level.
    ok = gpio:set_pin_pull(5, up),
    UART = uart:open("UART1", [{tx, 4}, {rx, 5}]),
    {error, timeout} = uart:read(UART),
    {error, timeout} = uart:read(UART, 0),
    Start = erlang:monotonic_time(millisecond),
    {error, timeout} = uart:read(UART, 20),
    true = erlang:monotonic_time(millisecond) - Start >= 19,
    ok = uart:set_active(UART, once),
    {error, active} = uart:read(UART),
    Parent = self(),
    spawn_link(fun() -> Parent ! uart:set_active(UART, false) end),
    receive
        {error, not_owner} -> ok
    after 500 -> error(timeout)
    end,
    ok = uart:set_active(UART, true),
    {error, active} = uart:read(UART, 10),
    ok = uart:set_active(UART, false),
    {error, timeout} = uart:read(UART),
    ok = uart:write(UART, <<>>),
    ok = uart:write(UART, [<<0>>, lists:seq(1, 64), <<255>>]),
    ok = uart:close(UART),
    ok = gpio:deinit(4),
    ok = gpio:deinit(5).
