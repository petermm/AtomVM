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

-module(test_add_avm_pack_binary).

-export([start/0]).

-include("code_load/code_load_pack_data.hrl").

load_pack_data() ->
    ?CODE_LOAD_PACK_DATA.

start() ->
    Bin = load_pack_data(),
    ok = atomvm:add_avm_pack_binary(Bin, []),
    false = erlang:module_loaded(export_test_module),
    ok =
        try erlang:get_module_info(export_test_module) of
            _ -> unexpected
        catch
            error:badarg -> ok
        end,
    % Search the pack without loading its module, then list its contents.
    {error, _} = code:ensure_loaded(missing_pack_module),
    [false] = [Loaded || {<<"export_test_module">>, _, Loaded} <- code:all_available()],
    false = erlang:module_loaded(export_test_module),
    Result = export_test_module:exported_func(4),
    true = erlang:module_loaded(export_test_module),
    export_test_module = erlang:get_module_info(export_test_module, module),
    ok = atomvm:add_avm_pack_binary(Bin, []),
    [true] = [Loaded || {<<"export_test_module">>, _, Loaded} <- code:all_available()],
    Result.
