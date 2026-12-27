%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_pwm).
-export([start/0, loopback/0]).

start() ->
    lists:foreach(
        fun({Pin, Hz, Duty}) ->
            try pico:pwm_start(Pin, Hz, Duty) of
                _ -> error(expected_badarg)
            catch
                error:badarg -> ok
            end
        end,
        [{-1, 500, 20}, {2, 0, 50}, {2, 1, 50}, {2, 500, -1}, {2, 500, 101}]
    ),
    badarg(fun() -> pico:pwm_set_frequency(2, 0) end),
    badarg(fun() -> pico:pwm_set_frequency(2, 1) end),
    badarg(fun() -> pico:pwm_count_start(2) end),
    badarg(fun() -> pico:pwm_count_read(-1) end),
    badarg(fun() -> pico:pwm_count_stop(49) end),
    error = pico:pwm_set_frequency(2, 500),
    ok = pico:pwm_start(2, 1000, 25),
    error = pico:pwm_count_start(3),
    error = pico:pwm_set_frequency(18, 500),
    error = pico:pwm_start(18, 1000, 75),
    error = pico:pwm_stop(18),
    error = pico:pwm_start(3, 500, 75),
    ok = pico:pwm_start(3, 1000, 75),
    timer:sleep(5),
    ok = pico:pwm_set_duty(2, 0),
    ok = pico:pwm_set_duty(3, 100),
    error = pico:pwm_set_frequency(2, 500),
    ok = pico:pwm_set_frequency(3, 1000),
    error = pico:pwm_count_stop(3),
    timer:sleep(3),
    low = gpio:digital_read(2),
    high = gpio:digital_read(3),
    ok = pico:pwm_stop(2),
    error = pico:pwm_set_duty(2, 50),
    ok = pico:pwm_set_frequency(3, 500),
    timer:sleep(3),
    high = gpio:digital_read(3),
    error = pico:pwm_start(2, 1000, 50),
    ok = pico:pwm_start(2, 500, 50),
    ok = pico:pwm_stop(2),
    ok = pico:pwm_stop(3),
    ok = pico:pwm_count_start(3),
    error = pico:pwm_count_start(3),
    error = pico:pwm_count_start(19),
    error = pico:pwm_count_read(19),
    error = pico:pwm_count_stop(19),
    error = pico:pwm_start(2, 500, 50),
    error = pico:pwm_start(3, 500, 50),
    error = pico:pwm_set_frequency(3, 500),
    error = pico:pwm_set_duty(3, 50),
    error = pico:pwm_stop(3),
    Count = pico:pwm_count_read(3),
    true = is_integer(Count) andalso Count >= 0 andalso Count =< 65535,
    ok = pico:pwm_count_stop(3),
    error = pico:pwm_count_read(3),
    error = pico:pwm_count_stop(3),
    ok = pico:pwm_count_start(3),
    ok = pico:pwm_count_stop(3),
    ok = pico:pwm_start(2, 50, 5),
    ok = pico:pwm_stop(2).

badarg(Fun) ->
    try Fun() of
        _ -> error(expected_badarg)
    catch
        error:badarg -> ok
    end.

%% Run separately with GPIO2 wired to GPIO5.
loopback() ->
    ok = gpio:init(2),
    ok = gpio:set_pin_mode(2, output),
    ok = gpio:digital_write(2, low),
    ok = pico:pwm_count_start(5),
    0 = pico:pwm_count_read(5),
    ok = gpio:digital_write(2, high),
    1 = pico:pwm_count_read(5),
    ok = gpio:digital_write(2, low),
    1 = pico:pwm_count_read(5),
    ok = gpio:digital_write(2, high),
    2 = pico:pwm_count_read(5),
    ok = pico:pwm_count_stop(5),
    ok = gpio:deinit(2).
