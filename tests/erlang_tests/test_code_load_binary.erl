%
% This file is part of AtomVM.
%
% Copyright 2023 Davide Bettio <davide@uninstall.it>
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

-module(test_code_load_binary).

-export([start/0]).

-include("code_load/export_test_module_data.hrl").

export_test_module_data() ->
    ?EXPORT_TEST_MODULE_DATA.

start() ->
    Bin = export_test_module_data(),
    {error, _} = code:ensure_loaded(export_test_module),
    ok = test_invalid_binaries(),
    {error, _} = code:ensure_loaded(export_test_module),
    % LocT is optional: beam_lib:strip/1 removes it
    {module, export_test_module} = code:load_binary(
        export_test_module, "export_test_module.beam", rename_chunks([<<"LocT">>], Bin)
    ),
    {module, export_test_module} = code:ensure_loaded(export_test_module),
    ok = test_stacktrace(),
    export_test_module:exported_func(4).

test_invalid_binaries() ->
    GzipHeader = <<16#1F, 16#8B, 8, 0, 0, 0, 0, 0, 0, 16#FF, 0, 0, 0, 0, 0, 0>>,
    test_invalid_binaries([
        <<>>,
        <<"FOR1">>,
        <<"FOR1", 0, 0, 0, 4>>,
        GzipHeader,
        binary:copy(<<"not a beam file">>, 8)
    ]).

rename_chunks(Names, Bin) ->
    map_chunks(
        fun(Name, Data) ->
            case lists:member(Name, Names) of
                true -> {<<"Xxxx">>, Data};
                false -> {Name, Data}
            end
        end,
        Bin
    ).

map_chunks(Fun, <<Header:12/binary, Chunks/binary>>) ->
    iolist_to_binary([Header | map_chunks0(Fun, Chunks)]).

map_chunks0(_Fun, <<>>) ->
    [];
map_chunks0(Fun, <<Name:4/binary, Size:32, Rest/binary>>) ->
    PaddingSize = (4 - Size rem 4) rem 4,
    <<Data:Size/binary, _Padding:PaddingSize/binary, Tail/binary>> = Rest,
    {NewName, NewData} = Fun(Name, Data),
    [chunk(NewName, NewData) | map_chunks0(Fun, Tail)].

chunk(Name, Data) ->
    Size = byte_size(Data),
    [Name, <<Size:32>>, Data, binary:copy(<<0>>, (4 - Size rem 4) rem 4)].

test_stacktrace() ->
    try
        export_test_module:exported_func(not_a_number),
        fail
    catch
        error:badarith:Stacktrace ->
            % undefined when stacktraces are disabled
            true = is_list(Stacktrace) orelse Stacktrace =:= undefined,
            ok
    end.

test_invalid_binaries([]) ->
    ok;
test_invalid_binaries([InvalidBin | Tail]) ->
    {error, badfile} = code:load_binary(
        export_test_module, "export_test_module.beam", InvalidBin
    ),
    test_invalid_binaries(Tail).
