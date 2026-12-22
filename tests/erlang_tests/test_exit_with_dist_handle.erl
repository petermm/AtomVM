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

-module(test_exit_with_dist_handle).

-export([start/0]).

%% More than what fits in the free space of the heap of a process
-define(COUNT, 60).

%% A process was garbage collected while it was exiting, with the lock of the
%% processes table. This could destroy a connection that monitored a process,
%% which requires the same lock.
start() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            Monitored = spawn_opt(fun wait_stop/0, []),
            ok = test_exit_when_linked(Monitored),
            ok = test_exit_when_monitored(Monitored),
            Monitored ! stop,
            0;
        "BEAM" ->
            0
    end.

test_exit_when_linked(Monitored) ->
    Linked = spawn_linked(?COUNT),
    Holder = spawn_holder(Monitored, Linked, 1),
    Monitor = monitor(process, Holder),
    ok = kill(Holder, [Monitor]),
    stop_all(Linked).

test_exit_when_monitored(Monitored) ->
    Holder = spawn_holder(Monitored, [], 2),
    kill(Holder, monitor_times(Holder, ?COUNT)).

kill(Holder, Monitors) ->
    exit(Holder, kill),
    wait_down(Holder, Monitors).

wait_down(_Holder, []) ->
    ok;
wait_down(Holder, [Monitor | Tail]) ->
    killed =
        receive
            {'DOWN', Monitor, process, Holder, Reason} -> Reason
        after 60000 -> timeout
        end,
    wait_down(Holder, Tail).

%% Returns a process with the only reference to a lost connection that monitored
%% a process
spawn_holder(Monitored, Linked, Creation) ->
    Self = self(),
    {Controller, ControllerMonitor} = spawn_opt(
        fun() -> connection(Self, Monitored, Creation) end, [monitor]
    ),
    ok = wait_ready(Controller),
    Holder = spawn_opt(
        fun() ->
            link_all(Linked),
            Ready = {self(), ready},
            {monitored_by, [_Connection]} = process_info(Monitored, monitored_by),
            %% The handle is now garbage, and must not be collected before the
            %% process exits: do not allocate memory or return from here
            Self ! Ready,
            receive
                stop -> ok
            end
        end,
        []
    ),
    ok = wait_ready(Holder),
    Controller ! stop,
    normal =
        receive
            {'DOWN', ControllerMonitor, process, Controller, Reason} -> Reason
        after 60000 -> timeout
        end,
    %% The controller releases its handle after 'DOWN' is sent
    receive
    after 100 -> ok
    end,
    Holder.

connection(Parent, Monitored, Creation) ->
    Handle = erlang:setnode('other@host', self(), {0, Creation}),
    Node = <<119, 10, "other@host">>,
    From = binary_to_term(<<131, 88, Node/binary, 5:32, 0:32, Creation:32>>),
    Ref = binary_to_term(<<131, 90, 3:16, Node/binary, Creation:32, 1:32, 2:32, 3:32>>),
    %% The other node monitors the process: MONITOR_P
    Packet = term_to_binary({19, From, Monitored, Ref}),
    ok = erlang:dist_ctrl_put_data(Handle, <<112, Packet/binary>>),
    Parent ! {self(), ready},
    wait_stop().

wait_ready(Pid) ->
    receive
        {Pid, ready} -> ok
    after 60000 -> timeout
    end.

wait_stop() ->
    receive
        stop -> ok
    end.

spawn_linked(0) ->
    [];
spawn_linked(N) ->
    Pid = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            wait_stop()
        end,
        []
    ),
    [Pid | spawn_linked(N - 1)].

link_all([]) ->
    ok;
link_all([Pid | Tail]) ->
    true = link(Pid),
    link_all(Tail).

stop_all([]) ->
    ok;
stop_all([Pid | Tail]) ->
    Pid ! stop,
    stop_all(Tail).

monitor_times(_Pid, 0) -> [];
monitor_times(Pid, N) -> [monitor(process, Pid) | monitor_times(Pid, N - 1)].
