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
    Bus = spi:open([
        {bus_config, [{sclk, 18}, {mosi, 19}, {miso, 16}]},
        {device_config, [{device, [{cs, 17}]}]}
    ]),
    {error, badarg} = spi:write(Bus, device, #{write_data => invalid}),
    high = gpio:digital_read(17),
    ok = spi:write(Bus, device, #{write_data => <<42>>}),
    Data = list_to_binary(lists:seq(0, 127)),
    ok = spi:write(Bus, device, #{write_data => Data}),
    {ok, Reply} = spi:write_read(Bus, device, #{write_data => Data, read_bits => 512}),
    64 = byte_size(Reply),
    high = gpio:digital_read(17),
    ok = spi:close(Bus).
