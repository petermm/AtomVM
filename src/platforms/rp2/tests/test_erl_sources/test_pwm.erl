%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_pwm).
-export([start/0]).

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
    ok = pico:pwm_start(2, 1000, 25),
    error = pico:pwm_start(18, 1000, 75),
    error = pico:pwm_stop(18),
    error = pico:pwm_start(3, 500, 75),
    ok = pico:pwm_start(3, 1000, 75),
    timer:sleep(5),
    ok = pico:pwm_set_duty(2, 0),
    ok = pico:pwm_set_duty(3, 100),
    timer:sleep(3),
    low = gpio:digital_read(2),
    high = gpio:digital_read(3),
    ok = pico:pwm_stop(2),
    error = pico:pwm_set_duty(2, 50),
    high = gpio:digital_read(3),
    ok = pico:pwm_stop(3),
    ok = pico:pwm_start(2, 50, 5),
    ok = pico:pwm_stop(2).
