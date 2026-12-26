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

-module(test_add_avm_pack_file).

-export([start/0]).

-ifdef(AVM_DISABLE_JIT).
path() ->
    "code_load/code_load_pack.avm".

invalid_pack_path() ->
    "code_load/export_test_module.beam".
-else.
path() ->
    "../code_load/code_load_pack-" ++ atom_to_list(?AVM_JIT_TARGET_ARCH) ++ ".avm".

invalid_pack_path() ->
    "../code_load/" ++ atom_to_list(?AVM_JIT_TARGET_ARCH) ++ "/export_test_module.beam".
-endif.

start() ->
    AVM = path(),
    ok =
        try atomvm:add_avm_pack_file(AVM, [{name, 42}]) of
            _ -> unexpected_success
        catch
            error:badarg -> ok
        end,
    {error, cannot_open} = atomvm:add_avm_pack_file(AVM ++ ".missing", []),
    {error, invalid_avm} = atomvm:add_avm_pack_file(invalid_pack_path(), []),
    false = lists:member({<<"export_test_module">>, undefined, false}, code:all_available()),
    ok = atomvm:add_avm_pack_file(AVM, []),
    export_test_module:exported_func(4).
