%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% One externally powered DS18B20: VDD to 3.3 V, GND to ground,
%% DQ to GPIO6 with a 4.7 kOhm pull-up to 3.3 V.
-module(pio_ds18b20).
-export([start/0]).

start() ->
    {ok, Bus} = onewire:init(6),
    try
        % Convert T
        command(Bus, 16#44),
        % 12-bit conversion takes up to 750 ms
        timer:sleep(800),
        case check(onewire:read_bit(Bus)) of
            1 -> ok;
            0 -> throw(conversion_timeout)
        end,
        % Read Scratchpad
        command(Bus, 16#BE),
        Scratchpad = read_bytes(Bus, 9, <<>>),
        case {Scratchpad, onewire:crc8(Scratchpad)} of
            {<<0:72>>, _} ->
                throw(stuck_low);
            {<<Raw:16/little-signed, _/binary>>, 0} ->
                io:format("~s C~n", [float_to_list(Raw / 16, [{decimals, 4}, compact])]);
            _ ->
                throw(bad_crc)
        end
    catch
        throw:Reason ->
            io:format("DS18B20 error: ~p~n", [Reason]),
            {error, Reason}
    after
        onewire:deinit(Bus)
    end.

command(Bus, Command) ->
    check(onewire:reset(Bus)),
    % Skip ROM: only one sensor
    check(onewire:write_byte(Bus, 16#CC)),
    check(onewire:write_byte(Bus, Command)).

read_bytes(_, 0, Bytes) ->
    Bytes;
read_bytes(Bus, N, Bytes) ->
    Byte = check(onewire:read_byte(Bus)),
    read_bytes(Bus, N - 1, <<Bytes/binary, Byte>>).

check(ok) -> ok;
check({ok, Value}) -> Value;
check({error, Reason}) -> throw(Reason).
