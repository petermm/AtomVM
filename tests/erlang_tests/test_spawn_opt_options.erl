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

-module(test_spawn_opt_options).

-export([start/0, f/0]).

start() ->
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{min_heap_size, -1}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{max_heap_size, -1}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [bad_option]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{bad_option, true}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{link, true}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{monitor, true}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{monitor, [bad_option]}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{priority, bad}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{priority, 100}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{fullsweep_after, -1}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{min_bin_vheap_size, -1}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{message_queue_data, bad}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{async_dist, bad}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{atomvm_heap_growth, bad}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [monitor | bad]) end),
    assert_badarg(fun() ->
        spawn_opt(?MODULE, f, [], [{min_heap_size, 200}, {max_heap_size, 100}])
    end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], not_a_list) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [1]) end),
    Before = length(processes()),
    BadRequest = {not_a_handle, make_ref(), self(), self(), []},
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{request, BadRequest}]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{request, BadRequest}, link]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{request, BadRequest}, monitor]) end),
    assert_badarg(fun() -> spawn_opt(?MODULE, f, [], [{request, not_a_tuple}]) end),
    assert_badarg(fun() ->
        spawn_opt(?MODULE, f, [], [{request, {not_a_handle, make_ref(), self(), self()}}])
    end),
    Before = length(processes()),
    Pid = spawn_opt(?MODULE, f, [], [link]),
    true = is_pid(Pid),
    {Pid2, Ref2} = spawn_opt(
        ?MODULE,
        f,
        [],
        [monitor, {min_heap_size, 0}, {max_heap_size, 1000}]
    ),
    true = is_pid(Pid2),
    true = is_reference(Ref2),
    {Pid3, Ref3} = spawn_opt(
        ?MODULE,
        f,
        [],
        [
            {monitor, [{alias, reply_demonitor}]},
            {priority, normal},
            {fullsweep_after, 0},
            {message_queue_data, off_heap},
            {async_dist, true},
            {min_bin_vheap_size, 0}
        ]
    ),
    true = is_pid(Pid3),
    true = is_reference(Ref3),
    case erlang:system_info(machine) of
        "ATOM" ->
            Pid4 = spawn_opt(?MODULE, f, [], [{atomvm_heap_growth, fibonacci}]),
            true = is_pid(Pid4),
            ok;
        _ ->
            ok
    end,
    0.

assert_badarg(Fun) ->
    try
        Fun(),
        error(no_throw)
    catch
        error:badarg -> ok
    end.

f() -> ok.
