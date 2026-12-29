%
% This file is part of AtomVM.
%
% Copyright 2024 Davide Bettio <davide@uninstall.it>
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

-module(test_dir).

-export([test/0]).

-include("etest.hrl").

test() ->
    {ok, Dir} = atomvm:posix_opendir("."),
    [eof | _Entries] = all_dir_entries(Dir, []),
    ok = atomvm:posix_closedir(Dir),
    {error, ebadf} = atomvm:posix_readdir(Dir),
    ok = atomvm:posix_closedir(Dir),
    ok = test_long_filename().

test_long_filename() ->
    DirPath = "/tmp/atomvm_dir_test." ++ integer_to_list(erlang:system_time(millisecond)),
    LongName = lists:duplicate(72, $a),
    FilePath = DirPath ++ "/" ++ LongName,
    ok = atomvm:posix_mkdir(DirPath, 8#755),
    {ok, Fd} = atomvm:posix_open(FilePath, [o_wronly, o_creat], 8#644),
    ok = atomvm:posix_close(Fd),
    {ok, Dir} = atomvm:posix_opendir(DirPath),
    [eof | Entries] = all_dir_entries(Dir, []),
    ok = atomvm:posix_closedir(Dir),
    LongBin = list_to_binary(LongName),
    true = lists:any(
        fun({dirent, _Inode, Name}) -> Name =:= LongBin end,
        Entries
    ),
    ok = atomvm:posix_unlink(FilePath),
    ok = atomvm:posix_rmdir(DirPath).

all_dir_entries(Dir, Acc) ->
    case atomvm:posix_readdir(Dir) of
        eof ->
            [eof | Acc];
        {ok, {dirent, Inode, Name} = Dirent} when is_integer(Inode) and is_binary(Name) ->
            all_dir_entries(Dir, [Dirent | Acc])
    end.
