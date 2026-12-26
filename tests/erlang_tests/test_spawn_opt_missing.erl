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

-module(test_spawn_opt_missing).

-export([start/0, f/0]).

start() ->
    case erlang:system_info(machine) of
        "ATOM" ->
            Before = length(processes()),
            undefined = spawn_opt(no_such_module_for_spawn_opt, f, [], []),
            Before = length(processes()),
            undefined = spawn_opt(?MODULE, no_such_function, [], []),
            Before = length(processes()),
            undefined = spawn_opt(?MODULE, f, [extra], []),
            Before = length(processes()),
            badarg =
                try
                    spawn_opt(?MODULE, f, [x | bad], []),
                    no_error
                catch
                    error:badarg -> badarg
                end,
            Before = length(processes()),
            ok;
        _ ->
            ok
    end,
    0.

f() -> ok.
