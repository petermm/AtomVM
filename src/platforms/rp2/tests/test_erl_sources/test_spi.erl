%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_spi).
-export([start/0]).

start() ->
    Config = [
        {bus_config, [{sclk, 18}, {mosi, 19}, {miso, 16}]},
        {device_config, [{device, [{cs, 17}]}]}
    ],
    ok = gpio:init(17),
    {error, busy} = spi:open(Config),
    ok = gpio:deinit(17),
    Bus = spi:open(Config),
    error = gpio:set_function(18, uart),
    error = gpio:digital_write(17, low),
    error = gpio:deinit(19),
    {error, badarg} = spi:write(Bus, device, #{write_data => invalid}),
    high = gpio:digital_read(17),
    ok = spi:write(Bus, device, #{write_data => <<42>>}),
    Data = list_to_binary(lists:seq(0, 127)),
    ok = spi:write(Bus, device, #{write_data => Data}),
    {ok, Reply} = spi:write_read(Bus, device, #{write_data => Data, read_bits => 512}),
    64 = byte_size(Reply),
    high = gpio:digital_read(17),
    ok = spi:close(Bus),
    ok = spi:close(spi:open(Config)).
