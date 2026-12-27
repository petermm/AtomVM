%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_adc).
-export([start/0]).

start() ->
    % GPIO26 and GPIO40 are mutually exclusive across the two package sizes.
    {Pin, Raw} =
        try pico:adc_read(26) of
            Value ->
                badarg(40),
                {26, Value}
        catch
            error:badarg -> {40, pico:adc_read(40)}
        end,
    true = is_integer(Raw) andalso Raw >= 0 andalso Raw =< 4095,
    true = is_float(pico:adc_temperature()),
    MV = pico:adc_read_mv(Pin),
    true = is_integer(MV) andalso MV >= 0 andalso MV =< 3300,
    VSYS = pico:adc_vsys(),
    true = VSYS =:= undefined orelse (is_integer(VSYS) andalso VSYS >= 0 andalso VSYS =< 9900),
    lists:foreach(fun badarg/1, [invalid, -1, 0, 25, 30, 39, 48, 4294967322]),
    lists:foreach(
        fun(Rate) -> raises(badarg, fun() -> pico:adc_stream_start(Pin, Rate) end) end,
        [invalid, -1, 999, 500001, 4294968296]
    ),
    raises(badarg, fun() -> pico:adc_stream_start(25, 1000) end),
    raises(badarg, fun() -> pico:adc_stream_read(make_ref(), 1) end),
    raises(badarg, fun() -> pico:adc_stream_stop(invalid) end),
    ok = gpio:init(Pin),
    raises(busy, fun() -> pico:adc_read(Pin) end),
    {error, busy} = pico:adc_stream_start(Pin, 1000),
    ok = gpio:deinit(Pin),
    {ok, S} = pico:adc_stream_start(Pin, 1000),
    error = gpio:init(Pin),
    wait = pico:adc_stream_read(S, 256),
    {error, busy} = pico:adc_stream_start(Pin + 1, 1000),
    raises(busy, fun() -> pico:adc_read(Pin) end),
    raises(busy, fun() -> pico:adc_temperature() end),
    case VSYS of
        undefined -> ok;
        _ -> raises(busy, fun() -> pico:adc_vsys() end)
    end,
    raises(badarg, fun() -> pico:adc_stream_read(S, 0) end),
    raises(badarg, fun() -> pico:adc_stream_read(S, 257) end),
    timer:sleep(25),
    {ok, Data} = pico:adc_stream_read(S, 16),
    32 = byte_size(Data),
    samples(Data),
    ok = pico:adc_stream_stop(S),
    {error, closed} = pico:adc_stream_read(S, 1),
    % Six chunks of 200 samples cross the 1024-sample ring boundary.
    {ok, Ring} = pico:adc_stream_start(Pin, 10000),
    read_chunks(Ring, 6),
    ok = pico:adc_stream_stop(Ring),
    {ok, Next} = pico:adc_stream_start(Pin, 500000),
    ok = pico:adc_stream_stop(S),
    timer:sleep(10),
    {error, overflow} = pico:adc_stream_read(Next, 1),
    ok = pico:adc_stream_stop(Next),
    abandon_stream(Pin),
    erlang:garbage_collect(),
    true = is_integer(pico:adc_read(Pin)),
    ok.

abandon_stream(Pin) ->
    {ok, _} = pico:adc_stream_start(Pin, 1000),
    ok.

read_chunks(_, 0) ->
    ok;
read_chunks(S, N) ->
    timer:sleep(22),
    {ok, Chunk} = pico:adc_stream_read(S, 200),
    400 = byte_size(Chunk),
    samples(Chunk),
    read_chunks(S, N - 1).

samples(<<>>) -> ok;
samples(<<Sample:16/little, Rest/binary>>) when Sample =< 4095 -> samples(Rest).

badarg(Pin) ->
    raises(badarg, fun() -> pico:adc_read(Pin) end).

raises(Reason, Fun) ->
    try Fun() of
        _ -> error({expected, Reason})
    catch
        error:Reason -> ok
    end.
