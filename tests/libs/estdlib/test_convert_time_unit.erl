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

-module(test_convert_time_unit).

-export([test/0]).

test() ->
    1 = erlang:convert_time_unit(id(1000), id(millisecond), id(second)),
    1 = erlang:convert_time_unit(id(1500), id(millisecond), id(second)),
    0 = erlang:convert_time_unit(id(999), id(millisecond), id(second)),
    0 = erlang:convert_time_unit(id(0), id(second), id(nanosecond)),
    1000000 = erlang:convert_time_unit(id(1), id(second), id(microsecond)),
    1000000000 = erlang:convert_time_unit(id(1), id(second), id(nanosecond)),
    1 = erlang:convert_time_unit(id(1000000000), id(nanosecond), id(second)),
    1 = erlang:convert_time_unit(id(1000000000), id(native), id(second)),
    1000000000 = erlang:convert_time_unit(id(1), id(second), id(native)),
    1500 = erlang:convert_time_unit(id(1500), id(millisecond), id(millisecond)),

    % Results round toward negative infinity, not toward zero.
    -1 = erlang:convert_time_unit(id(-1), id(millisecond), id(second)),
    -2 = erlang:convert_time_unit(id(-1500), id(millisecond), id(second)),
    -1000 = erlang:convert_time_unit(id(-1), id(second), id(millisecond)),

    % perf_counter follows the native rate on this platform.
    1 = erlang:convert_time_unit(id(1000000000), id(perf_counter), id(second)),

    % Integer units are frequencies (units per second).
    1 = erlang:convert_time_unit(id(3), id(2), id(second)),
    2 = erlang:convert_time_unit(id(1), id(second), id(2)),
    4000 = erlang:convert_time_unit(id(2), id(1), id(2000)),

    ok = expect(
        fun() -> erlang:convert_time_unit(id(1.5), id(second), id(millisecond)) end, badarg
    ),
    ok = expect(fun() -> erlang:convert_time_unit(id(1), id(bad), id(second)) end, badarg),
    ok = expect(fun() -> erlang:convert_time_unit(id(1), id(second), id(bad)) end, badarg),
    ok = expect(fun() -> erlang:convert_time_unit(id(1), id(0), id(second)) end, badarg),
    ok = expect(fun() -> erlang:convert_time_unit(id(1), id(second), id(-1000)) end, badarg),
    ok.

expect(F, Expect) ->
    try
        F(),
        fail
    catch
        _:E when E == Expect ->
            ok
    end.

id(X) -> X.
