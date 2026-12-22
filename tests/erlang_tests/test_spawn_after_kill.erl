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

-module(test_spawn_after_kill).

-export([start/0]).

-define(PARENTS, 6).
-define(ROUNDS, 1000).

%% With the JIT, a process spawned while another one was being killed could get
%% the memory of the killed process and run its code. This depends on timing, so
%% several processes kill and spawn at the same time.
start() ->
    Self = self(),
    Parents = [
        spawn_opt(fun() -> Self ! {self(), kill_and_spawn(?ROUNDS)} end, [monitor])
     || _ <- lists_seq(?PARENTS)
    ],
    ok = wait_parents(Parents),
    0.

lists_seq(0) -> [];
lists_seq(N) -> [N | lists_seq(N - 1)].

wait_parents([]) ->
    ok;
wait_parents([{Pid, Monitor} | Tail]) ->
    ok =
        receive
            {Pid, Result} -> Result;
            {'DOWN', Monitor, process, Pid, Reason} -> {error, Reason}
        end,
    wait_parents(Tail).

kill_and_spawn(0) ->
    ok;
kill_and_spawn(N) ->
    Killed = spawn_opt(fun busy_loop/0, []),
    exit(Killed, kill),
    Self = self(),
    Ref = make_ref(),
    {Pid, Monitor} = spawn_opt(fun() -> answer(Self, Ref) end, [monitor]),
    Pid ! {Ref, question},
    ok =
        receive
            {Ref, answer} -> ok
        after 60000 -> timeout
        end,
    normal =
        receive
            {'DOWN', Monitor, process, Pid, Reason} -> Reason
        after 60000 -> timeout
        end,
    kill_and_spawn(N - 1).

%% Handle signals in the middle of a function
busy_loop() ->
    receive
        never -> ok
    after 0 -> busy_loop()
    end.

answer(Parent, Ref) ->
    receive
        {Ref, question} -> Parent ! {Ref, answer}
    end.
