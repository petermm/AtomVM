%
% This file is part of AtomVM.
%
% Copyright 2026 Peter M <petermm@gmail.com>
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

-module(test_code_load_bad_lit).

-export([start/0]).

start() ->
    %% Minimal BEAM with a LitU chunk whose count claims one entry but has
    %% no entry data. Loading used to read past the chunk.
    BeamLitU = <<
        "FOR1",
        104:32,
        "BEAM",
        "AtU8",
        24:32,
        1:32,
        19:8,
        "test_bad_lit_module",
        "Code",
        21:32,
        0:160,
        3:8,
        0:24,
        "ImpT",
        4:32,
        0:32,
        "ExpT",
        4:32,
        0:32,
        "LitU",
        4:32,
        1:32
    >>,
    {error, badfile} = code:load_binary(test_bad_lit_module, "bad.beam", BeamLitU),
    %% The only atom is already interned. A late rejection must not pin
    %% a fresh copy of the BEAM after the caller drops it.
    erlang:garbage_collect(),
    Before = erlang:memory(binary),
    {error, badfile} = code:load_binary(test_bad_lit_module, "bad.beam", binary:copy(BeamLitU)),
    erlang:garbage_collect(),
    Before = erlang:memory(binary),
    %% Minimal BEAM with a LitT chunk shorter than its header.
    BeamLitT = <<
        "FOR1",
        104:32,
        "BEAM",
        "AtU8",
        24:32,
        1:32,
        19:8,
        "test_bad_lit_module",
        "Code",
        21:32,
        0:160,
        3:8,
        0:24,
        "ImpT",
        4:32,
        0:32,
        "ExpT",
        4:32,
        0:32,
        "LitT",
        2:32,
        0:16,
        0:16
    >>,
    {error, badfile} = code:load_binary(test_bad_litt_module, "bad.beam", BeamLitT),
    0.
