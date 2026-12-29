%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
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

%% Compiles modules to native code for the tests, that write requests to its
%% standard input and read answers from its standard output. A request is a BEAM
%% file. The answer has, for each target of the command line, 1 and the file with
%% native code or 0 and the error, after its size.
-module(ephyra_jit).

-export([start/0]).

start() ->
    %% The standard output is for the answers, not for reports of failed compilations
    ok = logger:remove_handler(default),
    {Dir, Dwarf, Targets} =
        case init:get_plain_arguments() of
            [D, "dwarf" | Ts] -> {D, true, Ts};
            [D, "nodwarf" | Ts] -> {D, false, Ts};
            [D | Ts] -> {D, false, Ts}
        end,
    Port = open_port({fd, 0, 1}, [binary, eof, {packet, 4}]),
    ok = filelib:ensure_dir(filename:join(Dir, "file")),
    loop(Port, Dir, Dwarf, Targets),
    ok = file:del_dir_r(Dir),
    halt().

loop(Port, Dir, Dwarf, Targets) ->
    receive
        {Port, {data, Beam}} ->
            Path = filename:join(Dir, "module.beam"),
            ok = file:write_file(Path, Beam),
            Workers = [
                spawn_monitor(fun() ->
                    TargetDwarf = Dwarf andalso Target =/= "wasm32",
                    compile(Target, filename:join(Dir, Target), TargetDwarf, Path)
                end)
             || Target <- Targets
            ],
            port_command(Port, [answer(Worker) || Worker <- Workers]),
            loop(Port, Dir, Dwarf, Targets);
        {Port, eof} ->
            ok
    end.

compile(Target, Dir, Dwarf, Path) ->
    %% The compiler prints errors too
    group_leader(spawn_link(fun ignore_output/0), self()),
    Output = filename:join(Dir, filename:basename(Path)),
    ok = filelib:ensure_dir(Output),
    jit_precompile:compile(Target, Dir, Dwarf, Path),
    {ok, Native} = file:read_file(Output),
    exit({compiled, Native}).

answer({Pid, Monitor}) ->
    receive
        {'DOWN', Monitor, process, Pid, {compiled, Native}} ->
            [1, <<(byte_size(Native)):32>>, Native];
        {'DOWN', Monitor, process, Pid, Reason} ->
            Error = iolist_to_binary(io_lib:format("~0tP", [Reason, 60])),
            [0, <<(byte_size(Error)):32>>, Error]
    end.

ignore_output() ->
    receive
        {io_request, From, ReplyAs, _Request} ->
            From ! {io_reply, ReplyAs, ok},
            ignore_output()
    end.
