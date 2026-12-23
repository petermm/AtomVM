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

-module(test_spawn_connection_lost).

-export([start/0, run/1]).

%% A lost connection signals all processes, including those that another
%% scheduler is creating: they must not run before they are initialized.
start() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            Loops = [
                {fun lose_connection/1, 'a@host', 1000},
                {fun lose_connection/1, 'b@host', 1000},
                {fun spawn_fun/1, undefined, 5000},
                {fun spawn_mfa/1, undefined, 5000},
                {fun open_echo_port/1, undefined, 1000}
            ],
            Monitors = [
                spawn_opt(fun() -> loop(Fun, Arg, Count) end, [monitor])
             || {Fun, Arg, Count} <- Loops
            ],
            ok = wait_normal(Monitors);
        "BEAM" ->
            ok
    end,
    0.

loop(_Fun, _Arg, 0) ->
    ok;
loop(Fun, Arg, Count) ->
    ok = Fun(Arg),
    loop(Fun, Arg, Count - 1).

lose_connection(Node) ->
    wait_normal([spawn_opt(fun() -> connect(Node) end, [monitor])]).

connect(Node) ->
    try erlang:setnode(Node, self(), {0, 1}) of
        _Handle -> ok
    catch
        % The previous connection is not removed yet
        error:badarg -> connect(Node)
    end.

spawn_fun(_) ->
    wait_normal([spawn_opt(fun() -> ok end, [monitor])]).

spawn_mfa(_) ->
    wait_normal([spawn_opt(?MODULE, run, [ok], [monitor])]).

run(ok) ->
    ok.

open_echo_port(_) ->
    Port = open_port({spawn, "echo"}, []),
    Port ! {self(), hello},
    receive
        hello -> ok
    end,
    Port ! {self(), close},
    receive
        {Port, closed} -> ok
    end.

wait_normal([]) ->
    ok;
wait_normal([{Pid, Ref} | T]) ->
    receive
        {'DOWN', Ref, process, Pid, normal} -> wait_normal(T);
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    after 60000 -> timeout
    end.
