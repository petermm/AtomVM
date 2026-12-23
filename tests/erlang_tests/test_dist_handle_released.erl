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

-module(test_dist_handle_released).

-export([start/0]).

%% A connection with another node lasts until its controller terminates, even if
%% nothing has a reference to the handle that setnode/3 returned. Otherwise links
%% with the processes of the other node were not broken.
start() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            ok = test_link_when_handle_is_released();
        "BEAM" ->
            ok
    end,
    0.

test_link_when_handle_is_released() ->
    Self = self(),
    Linked = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            Self ! {self(), ready},
            receive
                {'EXIT', From, Reason} -> Self ! {self(), node(From), Reason}
            end
        end,
        []
    ),
    %% Until it traps exits, the process would be terminated by noconnection
    ok =
        receive
            {Linked, ready} -> ok
        after 60000 -> timeout
        end,
    Controller = spawn_opt(
        fun() ->
            ok = connect(Linked),
            true = erlang:garbage_collect(),
            Self ! {self(), connected},
            receive
                stop -> ok
            end
        end,
        []
    ),
    ok =
        receive
            {Controller, connected} -> ok
        after 60000 -> timeout
        end,
    Controller ! stop,
    receive
        {Linked, 'other@host', noconnection} -> ok
    after 10000 -> timeout
    end.

connect(Linked) ->
    Creation = 1,
    Handle = erlang:setnode('other@host', self(), {0, Creation}),
    From = binary_to_term(<<131, 88, 119, 10, "other@host", 5:32, 0:32, Creation:32>>),
    %% A process of the other node links to the process: LINK
    Packet = term_to_binary({1, From, Linked}),
    ok = erlang:dist_ctrl_put_data(Handle, <<112, Packet/binary>>).
