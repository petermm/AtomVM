%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_power).
-export([start/0]).

start() ->
    undefined = pico:sleep_get_wakeup_cause(),
    undefined = pico:sleep_get_wakeup_pin(),
    Reason = pico:reset_reason(),
    true = lists:member(Reason, [
        power_on, external, watchdog, software, brownout, unknown
    ]),
    Max =
        case erlang:system_info(rp2_chip_info) of
            #{model := rp2040} -> 8388;
            #{model := rp2350} -> 16777
        end,
    lists:foreach(fun(T) -> badarg(fun() -> pico:watchdog_enable(T) end) end, [
        0, -1, Max + 1, infinity
    ]),
    ok = pico:watchdog_enable(Max),
    ok = pico:watchdog_update(),
    ok = pico:watchdog_disable(),
    Reason = pico:reset_reason(),
    undefined = pico:persistent_get_binary(),
    ok = pico:persistent_set_binary(<<>>),
    <<>> = pico:persistent_get_binary(),
    Full = <<42, (binary:copy(<<0>>, 4094))/binary, 17>>,
    ok = pico:persistent_set_binary(Full),
    badarg(fun() -> pico:persistent_set_binary(<<Full/binary, 1>>) end),
    badarg(fun() -> pico:persistent_set_binary([]) end),
    Full = pico:persistent_get_binary(),
    ok = pico:persistent_set_binary(<<5, 6>>),
    <<5, 6>> = pico:persistent_get_binary(),
    lists:foreach(
        fun(Wake) -> badarg(fun() -> pico:deep_sleep(Wake) end) end,
        [
            -1,
            0,
            9,
            4294967296,
            {gpio, -1, low},
            {gpio, 48, high},
            {gpio, 2, both},
            {gpio, 1},
            {pin, 1, rising},
            [],
            [2000, 3000],
            [{gpio, 1, high}, 2000, {gpio, 1, falling}],
            [2000, {gpio, 1, both}],
            [{gpio, 1, rising} | 2000]
        ]
    ),
    case erlang:system_info(rp2_chip_info) of
        #{model := rp2350} ->
            badarg(fun() -> pico:deep_sleep([{gpio, N, high} || N <- lists:seq(0, 4)]) end);
        #{model := rp2040} ->
            badarg(fun() -> pico:deep_sleep([1999, {gpio, 1, rising}]) end)
    end.

badarg(Fun) ->
    try Fun() of
        _ -> error(expected_badarg)
    catch
        error:badarg -> ok
    end.
