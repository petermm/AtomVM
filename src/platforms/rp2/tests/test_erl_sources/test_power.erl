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
    true = lists:member(pico:reset_reason(), [
        power_on, external, watchdog, software, brownout, unknown
    ]),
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
            {pin, 1, rising}
        ]
    ).

badarg(Fun) ->
    try Fun() of
        _ -> error(expected_badarg)
    catch
        error:badarg -> ok
    end.
