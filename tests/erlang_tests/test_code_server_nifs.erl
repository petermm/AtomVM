%
% This file is part of AtomVM.
%
% Copyright 2025 Paul Guyot <pguyot@kallisys.net>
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

-module(test_code_server_nifs).

-export([start/0, test_literals/0]).

start() ->
    ok = test_is_loaded(),
    case erlang:system_info(machine) of
        "BEAM" ->
            ok;
        "ATOM" ->
            ok = test_resume(),
            case erlang:system_info(emu_flavor) of
                jit ->
                    ok = test_atom_resolver(),
                    ok = test_literal_resolver(),
                    ok = test_type_resolver(),
                    ok = test_import_resolver(),
                    ok = test_code_chunk(),
                    ok = test_set_native_code(),
                    ok = test_jit_stream_mmap_bounds(),
                    ok = test_error_cases();
                emu ->
                    ok
            end
    end,
    0.

%% Test code_server:is_loaded/1
test_is_loaded() ->
    M = code_server:is_loaded(?MODULE),
    % On BEAM, this undocumented function returns {file, _Path}, not true
    true = M =/= false,
    false = code_server:is_loaded(non_existent_module_12345),
    case erlang:system_info(machine) of
        "ATOM" ->
            ok = test_is_loaded_atom();
        _ ->
            ok
    end.

test_is_loaded_atom() ->
    ok = expect_badarg(fun() -> code_server:is_loaded(123) end),
    ok = expect_badarg(fun() -> code_server:is_loaded(<<"not_an_atom">>) end),
    % A query must not load a module available in an AVM pack.
    Beam = set_native_beam(<<"is_loaded_mod">>),
    Name = <<"is_loaded_mod.beam">>,
    NameLen = byte_size(Name),
    Padding = (4 - ((NameLen + 1) rem 4)) rem 4,
    PaddedNameLen = NameLen + 1 + Padding,
    SectionSize = 12 + PaddedNameLen + byte_size(Beam),
    Section = <<SectionSize:32, 2:32, 0:32, Name/binary, 0, 0:(Padding * 8), Beam/binary>>,
    Header = <<"#!/usr/bin/env AtomVM\n", 0, 0>>,
    End = <<0:32, 0:32, 0:32, "end", 0>>,
    ok = atomvm:add_avm_pack_binary(<<Header/binary, Section/binary, End/binary>>, []),
    false = code_server:is_loaded(is_loaded_mod),
    false = erlang:module_loaded(is_loaded_mod),
    ok.

%% Test code_server:resume/2
test_resume() ->
    ok = expect_badarg(fun() -> code_server:resume(123, ok) end),
    ok = expect_badarg(fun() -> code_server:resume(make_ref(), ok) end),
    ExternalPid = binary_to_term(
        <<131, 88, 119, 10, "other@host", 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0>>
    ),
    ok = expect_badarg(fun() -> code_server:resume(ExternalPid, ok) end),
    {DeadPid, DeadRef} = spawn_opt(fun() -> ok end, [monitor]),
    ok =
        receive
            {'DOWN', DeadRef, process, DeadPid, normal} -> ok
        after 5000 -> timeout
        end,
    ok = expect_badarg(fun() -> code_server:resume(DeadPid, ok) end),
    Parent = self(),
    % Resuming an untrapped process installs nothing and does not disturb it.
    {OkPid, OkRef} = spawn_opt(
        fun() ->
            Parent ! {ready, self()},
            receive
                finish -> ok
            after 5000 -> timeout
            end
        end,
        [monitor]
    ),
    ok =
        receive
            {ready, OkPid} -> ok
        after 5000 -> timeout
        end,
    true = code_server:resume(OkPid, ok),
    OkPid ! finish,
    ok =
        receive
            {'DOWN', OkRef, process, OkPid, normal} -> ok
        after 5000 -> timeout
        end,
    true = code_server:resume(self(), ok),
    receive
    after 10 -> ok
    end,
    % A non-ok result raises that reason in the target process.
    {ErrorPid, ErrorRef} = spawn_opt(
        fun() ->
            try
                Parent ! {ready, self()},
                receive
                    never -> ok
                after 5000 -> timeout
                end
            catch
                error:resume_error -> caught
            end
        end,
        [monitor]
    ),
    ok =
        receive
            {ready, ErrorPid} -> ok
        after 5000 -> timeout
        end,
    true = code_server:resume(ErrorPid, resume_error),
    ok =
        receive
            {'DOWN', ErrorRef, process, ErrorPid, normal} -> ok
        after 5000 -> timeout
        end,
    % A resume exception raised before entering receive must be caught.
    caught =
        try
            true = code_server:resume(self(), resume_error),
            receive
                never -> unexpected
            after 1 -> missed
            end
        catch
            error:resume_error -> caught
        end,
    ok.

%% Test code_server:atom_resolver/2
test_atom_resolver() ->
    % The first atom (index 1) should be the module name
    ModuleName = code_server:atom_resolver(?MODULE, 1),
    true = is_atom(ModuleName),
    ?MODULE = ModuleName,

    % Test some other atoms that should exist in this module
    Atom2 = code_server:atom_resolver(?MODULE, 2),
    true = is_atom(Atom2),
    start = Atom2,
    ok = test_atom_resolver_bounds(),
    ok.

test_atom_resolver_bounds() ->
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, 0) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, -1) end),
    % An unboxed index on 64-bit must not wrap to a 32-bit int.
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, 1 bsl 32) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, (1 bsl 32) + 1) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, 1 bsl 100) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, an_atom) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(?MODULE, 1.0) end),
    ok = test_atom_resolver_limits(),
    ok.

test_atom_resolver_limits() ->
    Beam = resolver_atom_beam(),
    {module, resolver_atom_mod} = code:load_binary(resolver_atom_mod, "", Beam),
    resolver_atom_mod = code_server:atom_resolver(resolver_atom_mod, 1),
    alpha = code_server:atom_resolver(resolver_atom_mod, 2),
    beta = code_server:atom_resolver(resolver_atom_mod, 3),
    ok = expect_badarg(fun() -> code_server:atom_resolver(resolver_atom_mod, 0) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(resolver_atom_mod, 4) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(resolver_atom_mod, -1) end),
    ok = expect_badarg(fun() -> code_server:atom_resolver(resolver_atom_mod, 1 bsl 32) end),
    ok.

%% Test code_server:code_chunk/1
test_code_chunk() ->
    Beam = resolver_code_beam(),
    {module, resolver_code_mod} = code:load_binary(resolver_code_mod, "", Beam),
    <<0:160, 3:8>> = code_server:code_chunk(resolver_code_mod),
    ok = expect_badarg(fun() -> code_server:code_chunk(non_existent_module_12345) end),
    ok = expect_badarg(fun() -> code_server:code_chunk(123) end),
    % This module is precompiled with native code and has no Code chunk.
    ok = expect_badarg(fun() -> code_server:code_chunk(?MODULE) end),
    ok.

%% Test code_server:set_native_code/3
test_set_native_code() ->
    {module, set_native_mod} = code:load_binary(
        set_native_mod, "", set_native_beam(<<"set_native_mod">>)
    ),
    {module, set_native_two} = code:load_binary(
        set_native_two, "", set_native_beam(<<"set_native_two">>)
    ),
    {module, set_native_three} = code:load_binary(
        set_native_three, "", set_native_beam(<<"set_native_three">>)
    ),
    false = code_server:is_loaded(set_native_mod),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(non_existent_set_native_mod, 1, jit_stream_mmap:new(64))
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(123, 1, jit_stream_mmap:new(64))
    end),
    Stream0 = jit_stream_mmap:new(64),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, an_atom, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, 1.0, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, -1, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, 1 bsl 32, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, (1 bsl 32) + 1, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, 1 bsl 100, Stream0)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, 1, not_a_stream)
    end),
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_mod, 1, 123)
    end),
    % Rejected calls do not consume the stream.
    Stream0 = jit_stream_mmap:flush(Stream0),
    % Publishing takes ownership of the stream.
    ok = code_server:set_native_code(set_native_mod, 1, Stream0),
    true = code_server:is_loaded(set_native_mod),
    ok = expect_badarg(fun() -> jit_stream_mmap:flush(Stream0) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:append(Stream0, <<"a">>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:replace(Stream0, 0, <<"a">>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(Stream0, 0, 1) end),
    % A consumed stream is rejected for a module without native code.
    ok = expect_badarg(fun() ->
        code_server:set_native_code(set_native_two, 1, Stream0)
    end),
    % Calling again for a module that already has native code returns ok
    % without taking ownership of the stream or checking the stream argument.
    Stream1 = jit_stream_mmap:new(64),
    ok = code_server:set_native_code(set_native_mod, 2, Stream1),
    Stream1 = jit_stream_mmap:flush(Stream1),
    ok = code_server:set_native_code(set_native_mod, 1, not_a_stream),
    % Labels counts 0 and 2^32-1 fit the 32-bit field.
    Stream2 = jit_stream_mmap:new(64),
    ok = code_server:set_native_code(set_native_two, 0, Stream2),
    ok = expect_badarg(fun() -> jit_stream_mmap:flush(Stream2) end),
    Stream3 = jit_stream_mmap:new(64),
    ok = code_server:set_native_code(set_native_three, 16#FFFFFFFF, Stream3),
    ok = expect_badarg(fun() -> jit_stream_mmap:flush(Stream3) end),
    ok.

test_jit_stream_mmap_bounds() ->
    ok = expect_badarg(fun() -> jit_stream_mmap:new(-1) end),
    S = jit_stream_mmap:new(16),
    S = jit_stream_mmap:append(S, <<"abcd">>),
    ok = expect_badarg(fun() -> jit_stream_mmap:append(S, <<0:136>>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:replace(S, -1, <<"x">>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:replace(S, 3, <<"xy">>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:replace(S, 5, <<>>) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(S, 0, 0) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(S, -1, 1) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(S, 0, -1) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(S, 3, 2) end),
    ok = expect_badarg(fun() -> jit_stream_mmap:read(S, 5, 1) end),
    <<"abcd">> = jit_stream_mmap:read(S, 0, 4),
    ok.

set_native_beam(Name) ->
    NameLen = byte_size(Name),
    Atoms = <<2:32, NameLen:8, Name/binary, 1:8, "f">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>}
    ]).

%% Test code_server:literal_resolver/2
test_literal_resolver() ->
    try
        Literal0 = code_server:literal_resolver(?MODULE, 0),
        Literal1 = code_server:literal_resolver(?MODULE, 1),
        true = Literal0 =/= Literal1,
        ok
    catch
        % If there are no literals, that's also acceptable
        error:badarg -> ok
    end,
    ok = test_literal_resolver_bounds(),
    ok.

test_literal_resolver_bounds() ->
    {module, resolver_nolit_mod} = code:load_binary(
        resolver_nolit_mod, "", resolver_nolit_beam()
    ),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_nolit_mod, 0) end),
    {module, resolver_literal_mod} = code:load_binary(
        resolver_literal_mod, "", resolver_literal_beam([])
    ),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, 0) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, -1) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, 1 bsl 32) end),
    {module, resolver_literal_mod} = code:load_binary(
        resolver_literal_mod,
        "",
        resolver_literal_beam([ok, {a, 1}, <<"bin">>])
    ),
    ok = code_server:literal_resolver(resolver_literal_mod, 0),
    {a, 1} = code_server:literal_resolver(resolver_literal_mod, 1),
    <<"bin">> = code_server:literal_resolver(resolver_literal_mod, 2),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, 3) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, -1) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, 1 bsl 32) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, an_atom) end),
    ok = expect_badarg(fun() -> code_server:literal_resolver(resolver_literal_mod, 1.5) end),
    % An empty literal entry is invalid term data, not an index error.
    {module, resolver_literal_mod} = code:load_binary(
        resolver_literal_mod, "", resolver_literal_beam_data([<<>>])
    ),
    ok = expect_error(
        fun() -> code_server:literal_resolver(resolver_literal_mod, 0) end,
        out_of_memory
    ),
    ok.

%% Test code_server:type_resolver/2
test_type_resolver() ->
    any = code_server:type_resolver(?MODULE, 0),
    true = type_resolver_scan(1, false, false),
    ok = test_type_resolver_bounds(),
    ok.

type_resolver_scan(Index, FoundAtom, FoundInteger) ->
    case code_server:type_resolver(?MODULE, Index) of
        any -> FoundAtom andalso FoundInteger;
        t_atom -> type_resolver_scan(Index + 1, true, FoundInteger);
        {t_integer, _} -> type_resolver_scan(Index + 1, FoundAtom, true);
        _ -> type_resolver_scan(Index + 1, FoundAtom, FoundInteger)
    end.

test_type_resolver_bounds() ->
    Chunk = <<4:32, 3:32, 0:16, 1:16, 16#8002:16, 7:8>>,
    {module, resolver_type_mod} = code:load_binary(
        resolver_type_mod, "", resolver_type_beam(Chunk)
    ),
    any = code_server:type_resolver(resolver_type_mod, 0),
    t_atom = code_server:type_resolver(resolver_type_mod, 1),
    {t_bs_matchable, 8} = code_server:type_resolver(resolver_type_mod, 2),
    any = code_server:type_resolver(resolver_type_mod, 3),
    any = code_server:type_resolver(resolver_type_mod, -1),
    any = code_server:type_resolver(resolver_type_mod, 1 bsl 32),
    any = code_server:type_resolver(resolver_type_mod, (1 bsl 32) + 1),
    any = code_server:type_resolver(resolver_type_mod, -(1 bsl 32) + 1),
    ok = expect_badarg(fun() -> code_server:type_resolver(resolver_type_mod, 1 bsl 100) end),
    ok = expect_badarg(fun() -> code_server:type_resolver(resolver_type_mod, an_atom) end),
    ok = expect_badarg(fun() -> code_server:type_resolver(resolver_type_mod, 1.0) end),
    ok = expect_badarg(fun() -> code_server:type_resolver(123, 0) end),
    {module, resolver_type_none_mod} = code:load_binary(
        resolver_type_none_mod, "", resolver_type_none_beam()
    ),
    any = code_server:type_resolver(resolver_type_none_mod, 0),
    any = code_server:type_resolver(resolver_type_none_mod, (1 bsl 32) + 1),
    ok.

%% Test code_server:import_resolver/2
test_import_resolver() ->
    Imports = collect_imports(0, []),
    true = Imports =/= [],
    true = lists:member({code_server, import_resolver, 2}, Imports),
    % This test runs without estdlib, so lists:foreach/2 is not available
    [
        begin
            {Module, Function, Arity} = Import,
            true = is_atom(Module),
            true = is_atom(Function),
            true = is_integer(Arity),
            true = Arity >= 0
        end
     || Import <- Imports
    ],
    Count = length(Imports),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, Count) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, -1) end),
    % An unboxed index on 64-bit must not wrap to a 32-bit int.
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, 1 bsl 32) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, (1 bsl 32) + 1) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, 1 bsl 100) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, an_atom) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(?MODULE, 1.0) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(non_existent_module, 0) end),
    ok = expect_badarg(fun() -> code_server:import_resolver(123, 0) end),
    ok = test_import_arity(),
    ok.

test_import_arity() ->
    Beam = resolver_arity_beam(),
    {module, resolver_arity_mod} = code:load_binary(resolver_arity_mod, "", Beam),
    {m, f, 16#FFFFFFFF} = code_server:import_resolver(resolver_arity_mod, 0),
    ok.

%% A minimal BEAM module with one import whose arity does not fit in a
%% 28-bit unboxed integer on 32-bit targets.
resolver_arity_beam() ->
    Atoms = <<3:32, 18:8, "resolver_arity_mod", 1:8, "f", 1:8, "m">>,
    Imports = <<1:32, 3:32, 2:32, 16#FFFFFFFF:32>>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, Imports},
        {<<"ExpT">>, <<0:32>>}
    ]).

resolver_atom_beam() ->
    Atoms = <<3:32, 17:8, "resolver_atom_mod", 5:8, "alpha", 4:8, "beta">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>}
    ]).

resolver_nolit_beam() ->
    Atoms = <<1:32, 18:8, "resolver_nolit_mod">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>}
    ]).

resolver_literal_beam(Terms) ->
    resolver_literal_beam_data([term_to_binary(Term) || Term <- Terms]).

resolver_literal_beam_data(Entries) ->
    Atoms = <<1:32, 20:8, "resolver_literal_mod">>,
    Table = iolist_to_binary([
        <<(length(Entries)):32>>,
        [<<(byte_size(Entry)):32, Entry/binary>> || Entry <- Entries]
    ]),
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>},
        {<<"LitU">>, Table}
    ]).

resolver_code_beam() ->
    Atoms = <<1:32, 17:8, "resolver_code_mod">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>}
    ]).

resolver_type_beam(Chunk) ->
    Atoms = <<1:32, 17:8, "resolver_type_mod">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>},
        {<<"Type">>, Chunk}
    ]).

resolver_type_none_beam() ->
    Atoms = <<1:32, 22:8, "resolver_type_none_mod">>,
    beam_from_chunks([
        {<<"AtU8">>, Atoms},
        {<<"Code">>, <<0:160, 3:8>>},
        {<<"ImpT">>, <<0:32>>},
        {<<"ExpT">>, <<0:32>>}
    ]).

beam_from_chunks(Chunks) ->
    Body = iolist_to_binary([<<"BEAM">>, [iff_chunk(Name, Data) || {Name, Data} <- Chunks]]),
    <<"FOR1", (byte_size(Body)):32, Body/binary>>.

iff_chunk(Name, Data) ->
    Pad = (4 - (byte_size(Data) rem 4)) rem 4,
    [Name, <<(byte_size(Data)):32>>, Data, <<0:(Pad * 8)>>].

collect_imports(Index, Acc) ->
    try code_server:import_resolver(?MODULE, Index) of
        Import -> collect_imports(Index + 1, [Import | Acc])
    catch
        error:badarg -> lists:reverse(Acc)
    end.

expect_badarg(Fun) ->
    expect_error(Fun, badarg).

expect_error(Fun, Reason) ->
    try
        Fun(),
        error(should_have_failed)
    catch
        error:Reason -> ok
    end.

%% Test error cases
test_error_cases() ->
    % Test with invalid module
    try
        code_server:atom_resolver(non_existent_module, 1),
        error(should_have_failed)
    catch
        error:badarg -> ok
    end,

    try
        code_server:literal_resolver(non_existent_module, 0),
        error(should_have_failed)
    catch
        error:badarg -> ok
    end,

    try
        code_server:type_resolver(non_existent_module, 0),
        error(should_have_failed)
    catch
        error:badarg -> ok
    end,
    ok.

%% Function with literals for testing
test_literals() ->
    List = [1, 2, 3, atom, "string"],
    Tuple = {hello, world, 42, 3.14159},
    Map = #{key => value, number => 123},
    {List, Tuple, Map}.
