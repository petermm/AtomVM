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

-module(test_flat_size_empty_tuple).

-export([start/0]).

%% The empty tuple is a boxed arity-0 tuple in AtomVM and counts its header
%% word, like any other tuple (flat_size({a}) == 2 below).
start() ->
    1 = erts_debug:flat_size({}),
    3 = erts_debug:flat_size({{}}),
    0 = erts_debug:flat_size([]),
    3 = erts_debug:flat_size([{}]),
    2 = erts_debug:flat_size({a}),
    0.
