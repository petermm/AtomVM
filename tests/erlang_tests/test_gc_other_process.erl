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

% Regression test for erlang:garbage_collect/1 on another process.
%
% The child keeps Pair in an x register while yielding inside loop/3. A GC
% signal processed with zero roots left Pair pointing into the freed heap
% fragment, and the allocations in loop/3 reused that fragment before Pair
% was read.

-module(test_gc_other_process).
-export([start/0]).

start() ->
    Parent = self(),
    Pid = spawn_opt(
        fun() ->
            Pair = {self(), Parent},
            Parent ! {ready, self()},
            loop(200000, Pair, nil)
        end,
        []
    ),
    receive
        {ready, Pid} -> ok
    end,
    true = erlang:garbage_collect(Pid),
    receive
        {done, Pid} -> 0;
        Other -> {unexpected, Other}
    after 10000 ->
        timeout
    end.

loop(0, Pair, _) ->
    {Self, Parent} = Pair,
    Self = self(),
    Parent ! {done, Self},
    0;
loop(N, Pair, _) ->
    %% Allocate a term every iteration to trigger GCs while Pair is live in
    %% an x register.
    loop(N - 1, Pair, {N}).
