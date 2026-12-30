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

-module(test_dist_monitor_order).

-export([start/0]).

start() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            Online = erlang:system_info(schedulers_online),
            case Online of
                1 ->
                    test_monitored_by();
                _ ->
                    erlang:system_flag(schedulers_online, 1),
                    try
                        test_monitored_by()
                    after
                        erlang:system_flag(schedulers_online, Online)
                    end
            end;
        "BEAM" ->
            %% The synthetic distribution controller uses AtomVM's setnode/3.
            ok
    end,
    0.

test_monitored_by() ->
    Handle = erlang:setnode('other@host', self(), {0, 1}),
    Node = <<119, 10, "other@host">>,
    From = binary_to_term(<<131, 88, Node/binary, 5:32, 0:32, 1:32>>),
    Ref = binary_to_term(<<131, 90, 3:16, Node/binary, 1:32, 1:32, 2:32, 3:32>>),
    Target = spawn_opt(
        fun() ->
            receive
                stop -> ok
            end
        end,
        []
    ),
    true = register(monitored, Target),
    Monitor = term_to_binary({19, From, monitored, Ref}),
    Demonitor = term_to_binary({20, From, monitored, Ref}),
    Parent = self(),
    Helper = spawn_opt(
        fun() ->
            receive
                remove -> ok
            end,
            ok = erlang:dist_ctrl_put_data(Handle, <<112, Demonitor/binary>>),
            Parent ! removed
        end,
        []
    ),
    ok = erlang:dist_ctrl_put_data(Handle, <<112, Monitor/binary>>),
    %% On one scheduler the helper runs when process_info traps. The query
    %% moves Target behind Helper, so it receives MONITOR_P, the query and
    %% DEMONITOR_P in that order before it processes any of them.
    Helper ! remove,
    Before = process_info(Target, monitored_by),
    receive
        removed -> ok
    after 5000 -> error(timeout)
    end,
    {monitored_by, []} = process_info(Target, monitored_by),
    Target ! stop,
    {monitored_by, [Handle]} = Before,
    ok.
