%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_rp2_info).
-export([start/0]).

start() ->
    #{
        model := Model,
        revision := Rev,
        board_id := <<_:64>> = Id,
        board := Board,
        clock_hz := Hz,
        flash_size := Bytes,
        sdk_version := SDK
    } = erlang:system_info(rp2_chip_info),
    true = Model =:= rp2040 orelse Model =:= rp2350,
    true = is_integer(Rev) andalso Rev >= 0,
    true = byte_size(Board) > 0 andalso byte_size(SDK) > 0,
    true = is_integer(Hz) andalso Hz > 0,
    true = is_integer(Bytes) andalso Bytes > 16#180000,
    #{board_id := Id} = erlang:system_info(rp2_chip_info),
    undefined = erlang:system_info(rp2_unknown_key),
    ok.
