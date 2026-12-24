%
% This file is part of AtomVM.
%
% Copyright 2019 Fred Dushin <fred@dushin.net>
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

-module(test_apply).

-export([start/0, add/2]).

start() ->
    ok = test_badarity(),
    NoModule = try_apply(list_to_atom("foo"), list_to_atom("bar")),
    NoFunction = try_apply(?MODULE, no_such_function),
    Initial = NoModule + NoFunction,
    do_apply({?MODULE, add}, {erlang, list_to_integer}, ["1", "2", "3", "4", "5"], Initial).

do_apply(_, _, [], Sum) ->
    Sum;
do_apply({M1, F1} = MF1, {M2, F2} = MF2, [H | T], Sum) ->
    NewSum = M1:F1(M2:F2(H), Sum),
    do_apply(MF1, MF2, T, NewSum).

add(A, B) ->
    A + B.

test_badarity() ->
    Captured = {boxed, self(), list_to_binary([1, 2, 3])},
    Local = fun(X) -> {Captured, X} end,
    % The arity is checked before looking for the function
    Funs = [
        Local, fun erlang:abs/1, erlang:make_fun(?MODULE, missing, 1), fun missing_module:missing/1
    ],
    [ok = test_badarity(Fun, Captured) || Fun <- Funs],
    % These must not run
    [
        {badarity, {Fun, [Captured]}} = reason(fun() -> Fun(Captured) end)
     || Fun <- [fun erlang:self/0, fun erlang:make_ref/0]
    ],
    Missing = erlang:make_fun(?MODULE, missing, 0),
    undef = reason(fun() -> Missing() end),
    % The number of arguments that are in registers is limited to 16
    {badarity, {Local, [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, Captured]}} =
        reason(fun() ->
            Local(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, Captured)
        end),
    {badarity, {Local, [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, Captured]}} =
        reason(fun() ->
            Local(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, Captured)
        end),
    ok.

test_badarity(Fun, Captured) ->
    {badarity, {Fun, []}} = reason(fun() -> Fun() end),
    Reason = reason(fun() -> Fun(7, {nested, Captured}) end),
    true = erlang:garbage_collect(),
    {badarity, {Fun, [7, {nested, Captured}]}} = Reason,
    ok.

reason(Fun) ->
    try Fun() of
        Result -> {no_error, Result}
    catch
        error:Reason -> Reason
    end.

try_apply(M, F) ->
    try
        M:F(),
        0
    catch
        _Class:_Reason -> 1
    end.
