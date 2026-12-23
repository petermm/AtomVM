%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

-module(test_code_load_bad_line).

-export([start/0]).

start() ->
    %% Minimal BEAM with an AtU8, Code, ImpT, ExpT and a truncated Line chunk:
    %% num_refs = 1 but no line-ref bytes follow the 20-byte Line header.
    %% A constant literal keeps the loaded module's binary const-backed.
    Beam = <<
        "FOR1",
        16#0000007C:32,
        "BEAM",
        "AtU8",
        16#00000019:32,
        16#00000001:32,
        16#14,
        "test_bad_line_module",
        16#000000:24,
        "Code",
        16#00000015:32,
        16#00:160,
        16#03,
        16#000000:24,
        "ImpT",
        16#00000004:32,
        16#00000000:32,
        "ExpT",
        16#00000004:32,
        16#00000000:32,
        "Line",
        16#00000014:32,
        16#00:32,
        16#00:32,
        16#00:32,
        16#00000001:32,
        16#00:32
    >>,
    {module, test_bad_line_module} =
        code:load_binary(test_bad_line_module, "test_bad_line_module.beam", Beam),
    0.
