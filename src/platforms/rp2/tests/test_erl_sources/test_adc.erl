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
    lists:foreach(fun badarg/1, [invalid, -1, 0, 25, 30, 39, 48, 4294967322]).

badarg(Pin) ->
    try pico:adc_read(Pin) of
        _ -> error(expected_badarg)
    catch
        error:badarg -> ok
    end.
