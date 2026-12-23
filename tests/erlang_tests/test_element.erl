%
% This file is part of AtomVM.
%
% Copyright 2018 Davide Bettio <davide@uninstall.it>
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

-module(test_element).

-export([start/0, f/2, g/1]).

start() ->
    ok = test_out_of_range(),
    f({1, hello}, g(0)) + f({1, 2, world}, g(2)) + f({4}, g(0)).

f(X, N) ->
    element(N, X).

test_out_of_range() ->
    % The last ones have the same low 32 bits as 1, 2 and 1
    ok = out_of_range([0, -1, 3, (1 bsl 32) + 1, (1 bsl 32) + 2, 1 - (1 bsl 32)]).

out_of_range([]) ->
    ok;
out_of_range([N | T]) ->
    ok =
        try ?MODULE:f({a, b}, N) of
            Result -> {unexpected_result, N, Result}
        catch
            error:badarg -> ok
        end,
    out_of_range(T).

g(0) ->
    1;
g(N) ->
    g(N - 1) * N.
