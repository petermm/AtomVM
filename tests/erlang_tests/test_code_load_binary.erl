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
    ok = test_malformed_chunks(Bin),
    ok = test_malformed_tables(Bin),
    ok =
        case erlang:system_info(machine) of
            % OTP crashes when the code has invalid labels
            "BEAM" -> ok;
            _ -> test_malformed_code(Bin)
        end,
    ok = test_malformed_literals(Bin),
    ok = test_malformed_native_code(Bin),
    {error, _} = code:ensure_loaded(export_test_module),
    % LocT is optional: beam_lib:strip/1 removes it
    {module, export_test_module} = code:load_binary(
        export_test_module, "export_test_module.beam", rename_chunks([<<"LocT">>], Bin)
    ),
    {module, export_test_module} = code:ensure_loaded(export_test_module),
    ok = test_stacktrace(),
    24 = export_test_module:exported_func(4),
    ok = test_sub_binary(Bin),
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

test_malformed_chunks(Bin) ->
    <<"FOR1", FormSize:32, "BEAM", FirstName:4/binary, FirstSize:32, Rest/binary>> = Bin,
    % in the first chunk: what precedes the end of a chunk can be a valid file
    TruncatedSize = 20 + FirstSize div 2,
    <<Truncated:TruncatedSize/binary, _/binary>> = Bin,
    <<_:8/binary, TruncatedRest/binary>> = Truncated,
    WithFirstSize = fun(Size) ->
        <<"FOR1", FormSize:32, "BEAM", FirstName/binary, Size:32, Rest/binary>>
    end,
    Bin = WithFirstSize(FirstSize),
    test_invalid_binaries([
        % no chunks
        <<"FOR1", 4:32, "BEAM">>,
        % not all the chunks are in the buffer
        Truncated,
        % same, but the size in the header matches the buffer
        <<"FOR1", (TruncatedSize - 8):32, TruncatedRest/binary>>,
        % chunk that ends after the end of the file
        WithFirstSize(FormSize),
        % chunk sizes that are negative, or wrap, as 32 bit integers
        WithFirstSize(16#80000000),
        WithFirstSize(16#FFFFFFF0),
        WithFirstSize(16#FFFFFFFF),
        % missing chunks
        rename_chunks([<<"AtU8">>], Bin),
        rename_chunks([<<"ImpT">>], Bin),
        rename_chunks([<<"ExpT">>], Bin),
        rename_chunks([<<"Code">>, <<"avmN">>], Bin)
    ]).

test_malformed_tables(Bin) ->
    IncrementCount = fun(<<Count:32, Entries/binary>>) -> <<(Count + 1):32, Entries/binary>> end,
    test_invalid_binaries([
        % count is negative when atom lengths are encoded as compact terms
        patch_chunk(
            <<"AtU8">>,
            fun(<<Count:32/signed, Atoms/binary>>) ->
                NewCount =
                    case Count < 0 of
                        true -> Count - 1;
                        false -> Count + 1
                    end,
                <<NewCount:32, Atoms/binary>>
            end,
            Bin
        ),
        patch_chunk(
            <<"AtU8">>, fun(<<_:32, Atoms/binary>>) -> <<16#80000000:32, Atoms/binary>> end, Bin
        ),
        patch_chunk(<<"ImpT">>, IncrementCount, Bin),
        patch_chunk(<<"ExpT">>, IncrementCount, Bin),
        % count that wraps when multiplied by the size of an entry
        patch_chunk(<<"ImpT">>, fun(<<_:32, T/binary>>) -> <<16#40000000:32, T/binary>> end, Bin),
        patch_chunk(
            <<"ImpT">>, fun(<<C:32, _:32, T/binary>>) -> <<C:32, 16#FFFF:32, T/binary>> end, Bin
        ),
        patch_chunk(
            <<"ImpT">>,
            fun(<<C:32, M:32, _:32, T/binary>>) -> <<C:32, M:32, 16#FFFF:32, T/binary>> end,
            Bin
        ),
        patch_chunk(
            <<"ExpT">>, fun(<<C:32, _:32, T/binary>>) -> <<C:32, 16#FFFF:32, T/binary>> end, Bin
        ),
        % FunT with a missing entry
        append_chunk(<<"FunT">>, <<1:32>>, Bin)
    ]),
    case erlang:system_info(machine) of
        "BEAM" ->
            % OTP ignores LocT when loading
            ok;
        _ ->
            test_invalid_binaries([patch_chunk(<<"LocT">>, IncrementCount, Bin)])
    end.

test_malformed_code(Bin) ->
    PatchLabel = fun(<<Header:20/binary, 1, 16#10, Code/binary>>) ->
        <<Header/binary, 1, 16#F0, Code/binary>>
    end,
    case patch_chunk(<<"Code">>, PatchLabel, Bin) of
        Bin ->
            % Code is removed from modules with precompiled native code
            ok;
        LabelBin ->
            PatchExport = fun(<<C:32, F:32, A:32, _:32, T/binary>>) ->
                <<C:32, F:32, A:32, 16#FFFF:32, T/binary>>
            end,
            test_invalid_binaries([LabelBin, patch_chunk(<<"ExpT">>, PatchExport, Bin)])
    end.

test_malformed_literals(Bin) ->
    test_invalid_binaries([
        append_chunk(<<"LitT">>, Data, Bin)
     || Data <- [
            <<0:16>>,
            % uncompressed: no count, missing literal, truncated literal, wrapping count and size
            <<0:32>>,
            <<0:32, 1:32>>,
            <<0:32, 1:32, 3:32, 131, 106>>,
            <<0:32, 16#40000000:32, 2:32, 131, 106>>,
            <<0:32, 1:32, 16#FFFFFFFC:32, 131, 106>>,
            % compressed
            <<100:32, "not compressed">>
        ]
    ]).

test_malformed_native_code(Bin) ->
    BaseNoCode = rename_chunks([<<"Code">>, <<"avmN">>], Bin),
    test_invalid_binaries([
        append_chunk(<<"avmN">>, Data, BaseNoCode)
     || Data <- [
            % truncated headers
            <<1, 2, 3>>,
            <<0:64>>,
            % info_size larger than chunk
            <<16:32, 0:32, 1:16, 0:16, 0:32>>,
            % architectures_count overflowing info_size
            <<12:32, 0:32, 1:16, 100:16, 0:32>>,
            % architecture entry with out-of-bounds offset
            <<20:32, 0:32, 1:16, 1:16, 1:16, 1:16, 16#FFFF:32>>
        ]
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

patch_chunk(ChunkName, PatchFun, Bin) ->
    map_chunks(
        fun
            (Name, Data) when Name =:= ChunkName -> {Name, PatchFun(Data)};
            (Name, Data) -> {Name, Data}
        end,
        Bin
    ).

append_chunk(Name, Data, <<"FOR1", _FormSize:32, FormData/binary>>) ->
    NewFormData = iolist_to_binary([FormData, chunk(Name, Data)]),
    <<"FOR1", (byte_size(NewFormData)):32, NewFormData/binary>>.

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

test_sub_binary(Bin) ->
    Padded = <<"prefix", Bin/binary>>,
    Sub = binary:part(Padded, 6, byte_size(Bin)),
    {module, export_test_module} = code:load_binary(
        export_test_module, "sub_binary.beam", Sub
    ),
    ok = test_stacktrace(),
    24 = export_test_module:exported_func(4),
    ok.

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
