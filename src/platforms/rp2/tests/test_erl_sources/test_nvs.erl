%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_nvs).
-export([start/0]).

start() ->
    ok = pico:nvs_erase_all(test_nvs),
    ok = pico:nvs_erase_all(test_other),
    {error, not_found} = pico:nvs_fetch_binary(test_nvs, key),
    <<42>> = pico:nvs_get_binary(test_nvs, key, <<42>>),
    ok = pico:nvs_put_binary(test_other, key, <<>>),
    ok = pico:nvs_put_binary(test_nvs, second, <<1, 0, 255>>),
    % Cross both erase sectors and replace values of different lengths.
    lists:foreach(
        fun(I) ->
            Value = <<I, 0:I/unit:8>>,
            ok = pico:nvs_put_binary(test_nvs, key, Value),
            {ok, Value} = pico:nvs_fetch_binary(test_nvs, key)
        end,
        lists:seq(1, 10)
    ),
    {error, no_space} = pico:nvs_put_binary(test_nvs, key, binary:copy(<<0>>, 981)),
    <<10, 0:80>> = pico:nvs_get_binary(test_nvs, key),
    <<1, 0, 255>> = pico:nvs_get_binary(test_nvs, second),
    ok = pico:nvs_erase_all(test_nvs),
    undefined = pico:nvs_get_binary(test_nvs, second),
    undefined = pico:nvs_get_binary(test_nvs, key),
    <<>> = pico:nvs_get_binary(test_other, key),
    ok = pico:nvs_erase_key(test_other, key),
    undefined = pico:nvs_get_binary(test_other, key),
    ok.
