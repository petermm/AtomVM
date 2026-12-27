%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_gpio_irq).
-export([start/0]).

start() ->
    GPIO = gpio:start(),
    ok = gpio:init(2),
    ok = gpio:set_pin_mode(2, output),
    {error, badarg} = gpio:set_int(GPIO, 2, invalid),
    {error, badarg} = gpio:set_int(GPIO, -1, both),
    ok = gpio:set_int(GPIO, 2, rising),
    ok = gpio:digital_write(2, high),
    expect_interrupt(),
    ok = gpio:set_int(GPIO, 2, high),
    expect_interrupt(),
    ok = gpio:set_int(GPIO, 2, falling, self()),
    ok = gpio:digital_write(2, low),
    expect_interrupt(),
    ok = gpio:remove_int(GPIO, 2),
    ok = gpio:digital_write(2, high),
    ok = gpio:digital_write(2, low),
    receive
        {gpio_interrupt, 2} -> error(unexpected_interrupt)
    after 10 -> ok
    end,
    ok = gpio:close(GPIO),
    gpio:deinit(2).

expect_interrupt() ->
    receive
        {gpio_interrupt, 2} -> ok
    after 100 -> error(missing_interrupt)
    end.
