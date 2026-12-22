%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_relink).

-export([start/0]).

start() ->
    ok = test_relink(),
    ok = test_relink_after_both_unlink(),
    0.

%% The second link/1 is called before the other process acknowledges unlink/1
test_relink() ->
    Pid = spawn_opt(fun loop/0, []),
    true = link(Pid),
    true = unlink(Pid),
    true = link(Pid),
    ok = assert_linked(Pid).

test_relink_after_both_unlink() ->
    Pid = spawn_opt(fun loop/0, []),
    true = link(Pid),
    Pid ! {unlink, self()},
    true = unlink(Pid),
    ok = sync(Pid),
    true = link(Pid),
    ok = assert_linked(Pid).

assert_linked(Pid) ->
    ok = sync(Pid),
    false = process_flag(trap_exit, true),
    Pid ! die,
    ok =
        receive
            {'EXIT', Pid, died} -> ok
        after 5000 -> timeout
        end,
    true = process_flag(trap_exit, false),
    ok.

sync(Pid) ->
    Pid ! {sync, self()},
    receive
        {synced, Pid} -> ok
    after 5000 -> timeout
    end.

loop() ->
    receive
        {unlink, Pid} ->
            true = unlink(Pid),
            loop();
        {sync, Pid} ->
            Pid ! {synced, self()},
            loop();
        die ->
            exit(died)
    end.
