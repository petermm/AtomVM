%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_i2c).
-export([start/0]).

start() ->
    Bus = i2c:open([{sda, 8}, {scl, 9}]),
    ok = i2c:recover(Bus),
    ok = gpio:set_pin_pull(8, down),
    {error, timeout} = i2c:recover(Bus),
    ok = gpio:set_pin_pull(8, up),
    ok = i2c:recover(Bus),
    Parent = self(),
    Owner = spawn_link(fun() ->
        ok = i2c:begin_transmission(Bus, 42),
        ok = i2c:write_byte(Bus, 1),
        Parent ! ready,
        receive
            stop -> ok
        end
    end),
    receive
        ready -> ok
    after 500 -> error(timeout)
    end,
    Busy = {error, {einprogress, Owner}},
    Busy = i2c:write_byte(Bus, 2),
    Busy = i2c:write_bytes(Bus, <<3>>),
    Busy = i2c:end_transmission(Bus),
    Owner ! stop,
    ok = acquire(Bus, 50),
    {error, transaction_already_in_progress} = i2c:recover(Bus),
    ok = i2c:close(Bus).

acquire(Bus, Retries) ->
    case i2c:begin_transmission(Bus, 43) of
        {error, {einprogress, _}} when Retries > 0 ->
            timer:sleep(1),
            acquire(Bus, Retries - 1);
        Result ->
            Result
    end.
