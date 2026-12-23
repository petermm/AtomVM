%
% This file is part of AtomVM.
%
% Copyright 2024 Paul Guyot <pguyot@kallisys.net>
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

-module(test_net_kernel).

-export([test/0, start/0]).

%% Generate unique node name for each test using line number
-define(OTP_SNAME, "otp_" ++ integer_to_list(?LINE)).

start() ->
    test().

test() ->
    Platform = erlang:system_info(machine),
    case has_command(Platform, "erl") andalso has_epmd(Platform) of
        true ->
            ok = ensure_epmd(Platform),
            ok = test_ping_from_beam(Platform),
            ok = test_fail_with_wrong_cookie(Platform),
            ok = test_rpc_from_beam(Platform),
            ok = test_rpc_loop_from_beam(Platform),
            ok = test_autoconnect_fail(),
            ok = test_autoconnect_to_beam(Platform),
            ok = test_reconnect_restarted_node(Platform),
            ok = test_groupleader(Platform),
            ok = test_link_remote_exit_remote(Platform),
            ok = test_link_remote_exit_local(Platform),
            ok = test_link_remote_to_dead(Platform),
            ok = test_link_lost_connection(Platform),
            ok = test_link_unreachable_node(),
            ok = test_pid_of_previous_instance(Platform),
            ok = test_monitor_unregistered_name(Platform),
            ok = test_exit_to_beam(Platform),
            ok = test_link_local_unlink_remote(Platform),
            ok = test_link_local_unlink_local(Platform),
            ok = test_alias_send_from_beam(Platform),
            ok = test_exit_from_beam(Platform),
            ok = test_is_alive(),
            ok = test_ping_with_avm_dist_opts(Platform),
            ok;
        false ->
            io:format("~s: skipped\n", [?MODULE]),
            ok
    end.

has_epmd(Platform) ->
    has_command(Platform, "epmd").

has_command("BEAM", Command) ->
    R = os:cmd("command -v " ++ Command),
    R =/= [];
has_command("ATOM", Command) ->
    {ok, _, Fd} = atomvm:subprocess("/bin/sh", ["sh", "-c", "command -v " ++ Command], undefined, [
        stdout
    ]),
    Result =
        case atomvm:posix_read(Fd, 200) of
            eof -> false;
            {ok, _Line} -> true
        end,
    ok = atomvm:posix_close(Fd),
    Result.

ensure_epmd("BEAM") ->
    _ = os:cmd("epmd -daemon"),
    ok;
ensure_epmd("ATOM") ->
    {ok, _, Fd} = atomvm:subprocess("/bin/sh", ["sh", "-c", "epmd -daemon"], undefined, [stdout]),
    ok = atomvm:posix_close(Fd),
    ok.

test_ping_from_beam(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    Result = execute_command(
        Platform,
        "erl -sname " ++ ?OTP_SNAME ++
            " -setcookie AtomVM -kernel net_setuptime 60 -eval \"R = net_adm:ping('" ++
            atom_to_list(Node) ++
            "'), erlang:display(R).\" -s init stop -noshell"
    ),
    "pong" ++ _ = Result,
    net_kernel:stop(),
    ok.

test_fail_with_wrong_cookie(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    Result = execute_command(
        Platform,
        "erl -sname " ++ ?OTP_SNAME ++
            " -setcookie Wrong -kernel net_setuptime 60 -eval \"R = net_adm:ping('" ++
            atom_to_list(Node) ++
            "'), erlang:display(R).\" -s init stop -noshell"
    ),
    "pang" ++ _ = Result,
    net_kernel:stop(),
    ok.

test_rpc_from_beam(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    Result = execute_command(
        Platform,
        "erl -sname " ++ ?OTP_SNAME ++
            " -setcookie AtomVM -kernel net_setuptime 60 -eval \"R = rpc:call('" ++
            atom_to_list(Node) ++
            "', erlang, system_info, [machine], 60000), erlang:display(R).\" -s init stop -noshell"
    ),
    true = Result =:= lists:flatten(io_lib:format("~p\r\n", [Platform])),
    net_kernel:stop(),
    ok.

test_rpc_loop_from_beam(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    Expected = lists:flatten(io_lib:format("~p\r\n", [Platform])),
    NodeStr = atom_to_list(Node),
    Eval = lists:flatten([
        "PingFun = fun PingFun(0) -> pang;"
        " PingFun(N) -> case net_adm:ping('",
        NodeStr,
        "') of pong -> pong;"
        " pang -> timer:sleep(200), PingFun(N - 1) end end,"
        "P = PingFun(150),"
        "io:format(\\\"ping=~p\\n\\\", [P]),"
        "pong = P,"
        "_ = catch rpc:call('",
        NodeStr,
        "', erlang, system_info, [machine], 60000),"
        "R = lists:foldl(fun(_X, Acc) ->"
        " R = rpc:call('",
        NodeStr,
        "', erlang, system_info, [machine], 60000),"
        " if Acc =:= R -> Acc;"
        " Acc =:= undefined -> R;"
        " true -> {mismatch, Acc, R} end"
        " end, undefined, lists:seq(1, 10)),"
        "erlang:display(R)."
    ]),
    Result = execute_command(
        Platform,
        "erl -sname " ++ ?OTP_SNAME ++
            " -setcookie AtomVM -kernel net_setuptime 60 -kernel net_ticktime 600 -eval \"" ++
            Eval ++
            "\" -s init stop -noshell"
    ),
    case Result of
        "ping=pong\r\n" ++ Expected ->
            ok;
        "ping=pong\n" ++ Expected ->
            ok;
        _ ->
            io:format(
                "test_rpc_loop_from_beam: unexpected Result = ~p (expected ping=pong + ~p)~n",
                [Result, Expected]
            ),
            error({result_mismatch, Result, Expected})
    end,
    net_kernel:stop(),
    ok.

test_autoconnect_fail() ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    [_, Host] = string:split(atom_to_list(Node), "@"),
    OTPNode = list_to_atom("otp@" ++ Host),
    {beam, OTPNode} ! {self(), ping},
    net_kernel:stop(),
    ok.

test_autoconnect_to_beam(Platform) ->
    OtpSname = ?OTP_SNAME,
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    Parent = self(),
    erlang:set_cookie('AtomVM'),
    {Pid, MonitorRef} = spawn_opt(
        fun() ->
            Command =
                "erl -sname " ++ OtpSname ++
                    " -setcookie AtomVM -kernel net_setuptime 60 -eval \""
                    "register(beam, self()),"
                    "io:put_chars(<<114,101,97,100,121,13,10>>),"
                    "F = fun(G) ->"
                    " receive"
                    "   {Caller, ping} -> Caller ! {self(), pong}, G(G);"
                    "   {Caller, net_adm_ping} -> Caller ! {self(), net_adm:ping('" ++
                    atom_to_list(Node) ++
                    "')}, G(G);"
                    "   {Caller, quit} -> Caller ! {self(), quit}"
                    "   after 5000 -> exit(timeout)"
                    " end "
                    "end, "
                    "F(F).\" -s init stop -noshell",
            Obj = subprocess(Platform, Command),
            "ready\r\n" = subprocess_line(Platform, Obj),
            Parent ! {self(), ready},
            [] = subprocess_loop(Platform, Obj)
        end,
        [link, monitor]
    ),
    ok =
        receive
            {Pid, ready} -> ok
        after 30000 -> timeout
        end,
    [_, Host] = string:split(atom_to_list(Node), "@"),
    OTPNode = list_to_atom(OtpSname ++ "@" ++ Host),
    {beam, OTPNode} ! {self(), ping},
    {ok, OTPPid} =
        receive
            {OTPPid0, pong} -> {ok, OTPPid0}
        after 30000 -> timeout
        end,
    OTPPid ! {self(), ping},
    ok =
        receive
            {OTPPid, pong} -> ok
        after 30000 -> timeout
        end,
    erlang:send({beam, OTPNode}, {self(), ping}),
    ok =
        receive
            {OTPPid, pong} -> ok
        after 30000 -> timeout
        end,
    OTPPid ! {self(), net_adm_ping},
    ok =
        receive
            {OTPPid, pong} -> ok
        after 30000 -> timeout
        end,
    % Ensure there is no leak
    {monitored_by, []} = process_info(whereis(net_kernel), monitored_by),
    erlang:send(OTPPid, {self(), quit}),
    ok =
        receive
            {OTPPid, quit} -> ok
        after 30000 -> timeout
        end,
    normal =
        receive
            {'DOWN', MonitorRef, process, Pid, Reason} -> Reason
        after 30000 -> timeout
        end,
    net_kernel:stop(),
    ok.

test_reconnect_restarted_node(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    erlang:set_cookie('AtomVM'),
    [_, Host] = string:split(atom_to_list(node()), "@"),
    OtpSname = ?OTP_SNAME,
    Remote = {beam, list_to_atom(OtpSname ++ "@" ++ Host)},
    Command =
        "erl -sname " ++ OtpSname ++
            " -setcookie AtomVM -noshell -eval \""
            "register(beam, self()),"
            "io:put_chars(<<114,101,97,100,121,13,10>>),"
            "F = fun(G) ->"
            " receive"
            "   {Caller, ping} -> Caller ! {self(), pong}, G(G);"
            "   halt -> erlang:halt()"
            "   after 20000 -> erlang:halt()"
            " end "
            "end, "
            "F(F).\"",
    RemotePid = ping_and_halt(Platform, Command, Remote, undefined),
    _ = ping_and_halt(Platform, Command, Remote, RemotePid),
    net_kernel:stop(),
    ok.

ping_and_halt(Platform, Command, Remote, PreviousPid) ->
    Obj = subprocess(Platform, Command),
    "ready\r\n" = subprocess_line(Platform, Obj),
    RemotePid = ping_until_pong(Remote, PreviousPid, 16),
    Remote ! halt,
    [] = subprocess_loop(Platform, Obj),
    RemotePid.

%% Messages are lost until this node finds out that the connection was lost. A tick, every 15 seconds,
%% also does it, so stop before.
ping_until_pong(_Remote, _PreviousPid, 0) ->
    exit(timeout);
ping_until_pong(Remote, PreviousPid, N) ->
    Remote ! {self(), ping},
    receive
        {RemotePid, pong} when RemotePid =/= PreviousPid -> RemotePid
    after 500 -> ping_until_pong(Remote, PreviousPid, N - 1)
    end.

start_apply_loop(Platform) ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    Node = node(),
    erlang:set_cookie('AtomVM'),
    register(atomvm, self()),
    Parent = self(),
    {Pid, MonitorRef} = spawn_opt(
        fun() ->
            Result = execute_command(
                Platform,
                "erl -sname " ++ ?OTP_SNAME ++
                    " -setcookie AtomVM -kernel net_setuptime 60 -eval \""
                    "pong = net_adm:ping('" ++ atom_to_list(Node) ++
                    "'), "
                    "{atomvm, '" ++ atom_to_list(Node) ++
                    "'} ! {beam, self()}, "
                    "F = fun(G) ->"
                    " receive"
                    "   {Caller, apply, M, F, A} -> Result = apply(M, F, A), Caller ! {self(), Result}, G(G);"
                    "   {Caller, spawn} -> Result = spawn(fun() -> G(G) end), Caller ! {self(), Result}, G(G);"
                    "   {Caller, exit, Reason} -> Caller ! {self(), exiting}, exit(Reason);"
                    "   {Caller, quit} -> Caller ! {self(), quit};"
                    "   {Caller, flush_exit} -> receive {'EXIT', Pid, Reason} -> Caller ! {self(), {exit, Pid, Reason}} after 5000 -> exit(timeout) end, G(G)"
                    "   after 5000 -> exit(timeout)"
                    " end "
                    "end, "
                    "F(F).\" -s init stop -noshell"
            ),
            Parent ! {io_result, Result}
        end,
        [link, monitor]
    ),
    BeamMainPid = start_apply_loop_io(),
    {BeamMainPid, Pid, MonitorRef}.

start_apply_loop_io() ->
    receive
        {beam, BeamMainPid0} ->
            BeamMainPid0;
        {io_result, []} ->
            start_apply_loop_io();
        {io_result, Result0} ->
            io:format("~s\n", [Result0]),
            start_apply_loop_io()
    after 30000 -> exit(timeout)
    end.

call_apply_loop(Pid, Message) ->
    Pid ! Message,
    receive
        {Pid, Result} ->
            Result;
        {io_result, Result1} ->
            io:format("~s\n", [Result1]),
            exit(timeout)
    after 30000 -> exit(timeout)
    end.

stop_apply_loop(BeamMainPid, Pid, MonitorRef) ->
    quit = call_apply_loop(BeamMainPid, {self(), quit}),
    normal =
        receive
            {'DOWN', MonitorRef, process, Pid, Reason} -> Reason
        after 30000 -> timeout
        end,
    net_kernel:stop(),
    unregister(atomvm),
    ok.

test_groupleader(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    Node = node(),
    ok = call_apply_loop(
        BeamMainPid, {self(), apply, rpc, call, [Node, io, format, ["hello group leader"]]}
    ),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    "hello group leader" =
        receive
            {io_result, IOResult} -> IOResult
        after 30000 -> timeout
        end,
    ok.

test_link_remote_exit_remote(Platform) ->
    Main = self(),
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    {LocalSpawnedPid, LocalSpawnedMonitor} = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            receive
                {'EXIT', ExitPid, Reason} -> Main ! {exit, ExitPid, Reason}
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, link, [LocalSpawnedPid]}),
    {links, [LocalSpawnedPid]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    {links, [SpawnedPid]} = process_info(LocalSpawnedPid, links),
    exiting = call_apply_loop(SpawnedPid, {self(), exit, some_reason}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    some_reason =
        receive
            {exit, SpawnedPid, ExitReason} -> ExitReason
        after 30000 -> timeout
        end,
    normal =
        receive
            {'DOWN', LocalSpawnedMonitor, process, LocalSpawnedPid, MonitorReason} -> MonitorReason
        after 30000 -> timeout
        end,
    ok.

test_link_remote_exit_local(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    {LocalSpawnedPid, LocalSpawnedMonitor} = spawn_opt(
        fun() ->
            receive
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, link, [LocalSpawnedPid]}),
    {links, [LocalSpawnedPid]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    {links, [SpawnedPid]} = process_info(LocalSpawnedPid, links),
    false = call_apply_loop(SpawnedPid, {self(), apply, erlang, process_flag, [trap_exit, true]}),
    true = exit(LocalSpawnedPid, some_reason),
    some_reason =
        receive
            {'DOWN', LocalSpawnedMonitor, process, LocalSpawnedPid, MonitorReason} -> MonitorReason
        after 30000 -> timeout
        end,
    {exit, LocalSpawnedPid, some_reason} = call_apply_loop(SpawnedPid, {self(), flush_exit}),
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_link_remote_to_dead(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    {DeadPid, DeadMonitor} = spawn_opt(fun() -> ok end, [monitor]),
    normal =
        receive
            {'DOWN', DeadMonitor, process, DeadPid, Reason} -> Reason
        after 30000 -> timeout
        end,
    false = call_apply_loop(SpawnedPid, {self(), apply, erlang, process_flag, [trap_exit, true]}),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, link, [DeadPid]}),
    {exit, DeadPid, noproc} = call_apply_loop(SpawnedPid, {self(), flush_exit}),
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_link_lost_connection(Platform) ->
    Main = self(),
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    %% Linked from this node and traps exits
    {TrapPid, TrapMonitor} = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            true = link(SpawnedPid),
            Main ! {self(), linked},
            receive
                {'EXIT', SpawnedPid, Reason} -> exit({trapped, Reason})
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    ok =
        receive
            {TrapPid, linked} -> ok
        after 30000 -> timeout
        end,
    %% Linked from the other node and does not trap exits
    {LinkedPid, LinkedMonitor} = spawn_opt(
        fun() ->
            receive
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, link, [LinkedPid]}),
    %% Terminate the other node without exit signals
    BeamMainPid ! {self(), apply, erlang, halt, []},
    {trapped, noconnection} =
        receive
            {'DOWN', TrapMonitor, process, TrapPid, TrapReason} -> TrapReason
        after 30000 -> timeout
        end,
    noconnection =
        receive
            {'DOWN', LinkedMonitor, process, LinkedPid, LinkedReason} -> LinkedReason
        after 30000 -> timeout
        end,
    normal =
        receive
            {'DOWN', MonitorRef, process, Pid, Reason} -> Reason
        after 30000 -> timeout
        end,
    net_kernel:stop(),
    unregister(atomvm),
    ok.

test_link_unreachable_node() ->
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    [_, Host] = string:split(atom_to_list(node()), "@"),
    GhostNode = list_to_binary("ghost@" ++ Host),
    [Ghost1, Ghost2] = [
        binary_to_term(
            <<131, 88, 119, (byte_size(GhostNode)), GhostNode/binary, Number:32, 0:32, 7:32>>
        )
     || Number <- [100, 101]
    ],
    %% The node is tried again after the first failure
    ok = link_unreachable(Ghost1, Ghost2),
    ok = link_unreachable(Ghost1, Ghost2),
    %% Unlike link/1, exit/2 does not tell
    true = exit(Ghost1, some_reason),
    net_kernel:stop(),
    true = exit(Ghost1, some_reason),
    ok.

link_unreachable(Ghost1, Ghost2) ->
    {TrapPid, TrapMonitor} = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            true = link(Ghost1),
            true = link(Ghost2),
            Reasons = [
                receive
                    {'EXIT', Ghost, Reason} -> Reason
                after 30000 -> timeout
                end
             || Ghost <- [Ghost1, Ghost2]
            ],
            exit({trapped, Reasons})
        end,
        [monitor]
    ),
    {LinkedPid, LinkedMonitor} = spawn_opt(
        fun() ->
            true = link(Ghost1),
            receive
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    {trapped, [noconnection, noconnection]} =
        receive
            {'DOWN', TrapMonitor, process, TrapPid, TrapReason} -> TrapReason
        end,
    noconnection =
        receive
            {'DOWN', LinkedMonitor, process, LinkedPid, LinkedReason} -> LinkedReason
        end,
    ok.

test_pid_of_previous_instance(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    %% Same process id as this process, with another creation
    PidBin = term_to_binary(self()),
    PrefixSize = byte_size(PidBin) - 4,
    <<Prefix:PrefixSize/binary, Creation:32>> = PidBin,
    OldPid = binary_to_term(<<Prefix/binary, (Creation + 1):32>>),
    false = OldPid =:= self(),
    false = call_apply_loop(SpawnedPid, {self(), apply, erlang, process_flag, [trap_exit, true]}),
    unexpected = call_apply_loop(SpawnedPid, {self(), apply, erlang, send, [OldPid, unexpected]}),
    Ref = call_apply_loop(SpawnedPid, {self(), apply, erlang, monitor, [process, OldPid]}),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, link, [OldPid]}),
    %% The connection is still up
    {exit, OldPid, noproc} = call_apply_loop(SpawnedPid, {self(), flush_exit}),
    {messages, [{'DOWN', Ref, process, OldPid, noproc}]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, messages]}
    ),
    ok =
        receive
            unexpected -> error
        after 0 -> ok
        end,
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_monitor_unregistered_name(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    Name = {not_registered, node()},
    Ref = call_apply_loop(SpawnedPid, {self(), apply, erlang, monitor, [process, Name]}),
    %% The answer comes before this request, on the same connection
    {messages, [{'DOWN', Ref, process, Name, noproc}]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, messages]}
    ),
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_exit_to_beam(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    Self = self(),
    %% Processes that do not trap exits ignore normal
    Target1 = call_apply_loop(BeamMainPid, {self(), spawn}),
    true = exit(Target1, normal),
    Target1 = call_apply_loop(Target1, {self(), apply, erlang, self, []}),
    {trapped, {shutdown, <<"reason">>}} = exit_linked(Target1, {shutdown, <<"reason">>}),
    %% The process is dead
    true = exit(Target1, ignored),
    %% Processes that trap exits get a message, except with kill
    Target2 = call_apply_loop(BeamMainPid, {self(), spawn}),
    false = call_apply_loop(Target2, {self(), apply, erlang, process_flag, [trap_exit, true]}),
    true = exit(Target2, normal),
    {exit, Self, normal} = call_apply_loop(Target2, {self(), flush_exit}),
    true = exit(Target2, {shutdown, <<"reason">>}),
    {exit, Self, {shutdown, <<"reason">>}} = call_apply_loop(Target2, {self(), flush_exit}),
    {trapped, killed} = exit_linked(Target2, kill),
    %% The connection is still up
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

%% Returns the reason that a process linked to the target gets
exit_linked(Target, Reason) ->
    {LinkedPid, LinkedMonitor} = spawn_opt(
        fun() ->
            process_flag(trap_exit, true),
            true = link(Target),
            true = exit(Target, Reason),
            receive
                {'EXIT', Target, TrappedReason} -> exit({trapped, TrappedReason})
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    wait_exit_reason(LinkedPid, LinkedMonitor).

test_link_local_unlink_remote(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    {LocalSpawnedPid, LocalSpawnedMonitor} = spawn_opt(
        fun() ->
            receive
                {Caller, link} ->
                    Result = link(SpawnedPid),
                    Caller ! {self(), Result}
            after 30000 -> exit(timeout)
            end,
            receive
                quit -> ok
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    {links, []} = process_info(LocalSpawnedPid, links),
    LocalSpawnedPid ! {self(), link},
    receive
        {LocalSpawnedPid, true} -> ok
    end,
    {links, [SpawnedPid]} = process_info(LocalSpawnedPid, links),
    {links, [LocalSpawnedPid]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    true = call_apply_loop(SpawnedPid, {self(), apply, erlang, unlink, [LocalSpawnedPid]}),
    {links, []} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    {links, []} = process_info(LocalSpawnedPid, links),
    LocalSpawnedPid ! quit,
    normal =
        receive
            {'DOWN', LocalSpawnedMonitor, process, LocalSpawnedPid, MonitorReason} -> MonitorReason
        after 30000 -> timeout
        end,
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_link_local_unlink_local(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    {LocalSpawnedPid, LocalSpawnedMonitor} = spawn_opt(
        fun() ->
            receive
                {LinkCaller, link} ->
                    LinkResult = link(SpawnedPid),
                    LinkCaller ! {self(), LinkResult}
            after 30000 -> exit(timeout)
            end,
            receive
                {UnlinkCaller, unlink} ->
                    UnlinkResult = unlink(SpawnedPid),
                    UnlinkCaller ! {self(), UnlinkResult}
            after 30000 -> exit(timeout)
            end,
            receive
                quit -> ok
            after 30000 -> exit(timeout)
            end
        end,
        [monitor]
    ),
    {links, []} = process_info(LocalSpawnedPid, links),
    LocalSpawnedPid ! {self(), link},
    receive
        {LocalSpawnedPid, true} -> ok
    end,
    {links, [SpawnedPid]} = process_info(LocalSpawnedPid, links),
    {links, [LocalSpawnedPid]} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    LocalSpawnedPid ! {self(), unlink},
    receive
        {LocalSpawnedPid, true} -> ok
    end,
    {links, []} = call_apply_loop(
        SpawnedPid, {self(), apply, erlang, process_info, [SpawnedPid, links]}
    ),
    {links, []} = process_info(LocalSpawnedPid, links),
    LocalSpawnedPid ! quit,
    normal =
        receive
            {'DOWN', LocalSpawnedMonitor, process, LocalSpawnedPid, MonitorReason} -> MonitorReason
        after 30000 -> timeout
        end,
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_exit_from_beam(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    SpawnedPid = call_apply_loop(BeamMainPid, {self(), spawn}),
    Exit = fun(Target, Reason) ->
        true = call_apply_loop(SpawnedPid, {self(), apply, erlang, exit, [Target, Reason]})
    end,
    %% Processes that do not trap exits ignore normal
    {Target1, Monitor1} = spawn_opt(fun() -> exit_target_loop(false) end, [monitor]),
    Exit(Target1, normal),
    [] = exit_target_messages(Target1),
    Exit(Target1, {shutdown, <<"reason">>}),
    {shutdown, <<"reason">>} = wait_exit_reason(Target1, Monitor1),
    %% The process is dead
    Exit(Target1, ignored),
    %% Processes that trap exits get a message, except with kill
    {Target2, Monitor2} = spawn_opt(fun() -> exit_target_loop(true) end, [monitor]),
    [] = exit_target_messages(Target2),
    Exit(Target2, normal),
    Exit(Target2, {shutdown, <<"reason">>}),
    [{'EXIT', SpawnedPid, normal}, {'EXIT', SpawnedPid, {shutdown, <<"reason">>}}] =
        exit_target_messages(Target2),
    Exit(Target2, kill),
    killed = wait_exit_reason(Target2, Monitor2),
    %% The connection is still up
    quit = call_apply_loop(SpawnedPid, {self(), quit}),
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

exit_target_loop(TrapExit) ->
    process_flag(trap_exit, TrapExit),
    exit_target_loop0([]).

exit_target_loop0(Messages) ->
    receive
        {From, messages} ->
            From ! {self(), lists:reverse(Messages)},
            exit_target_loop0([]);
        Message ->
            exit_target_loop0([Message | Messages])
    end.

exit_target_messages(Pid) ->
    Pid ! {self(), messages},
    receive
        {Pid, Messages} -> Messages
    after 30000 -> timeout
    end.

wait_exit_reason(Pid, Monitor) ->
    receive
        {'DOWN', Monitor, process, Pid, Reason} -> Reason
    after 30000 -> timeout
    end.

test_alias_send_from_beam(Platform) ->
    {BeamMainPid, Pid, MonitorRef} = start_apply_loop(Platform),
    Alias = alias(),
    {via_alias, Alias} = call_apply_loop(
        BeamMainPid, {self(), apply, erlang, send, [Alias, {via_alias, Alias}]}
    ),
    ok =
        receive
            {via_alias, Alias} -> ok
        after 30000 -> alias_message_timeout
        end,
    true = unalias(Alias),
    should_be_dropped = call_apply_loop(
        BeamMainPid, {self(), apply, erlang, send, [Alias, should_be_dropped]}
    ),
    %% The dropped send precedes this reply on the same connection, so `after 0` is
    %% race-free. Match only alias messages: a stale 'EXIT' may be queued on BEAM.
    ok =
        receive
            should_be_dropped -> unexpected_alias_message;
            {via_alias, _} = Unexpected -> {unexpected_alias_message, Unexpected}
        after 0 -> ok
        end,
    ok = stop_apply_loop(BeamMainPid, Pid, MonitorRef),
    ok.

test_is_alive() ->
    false = is_alive(),
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{name_domain => shortnames}),
    true = is_alive(),
    net_kernel:stop(),
    false = is_alive(),
    ok.

test_ping_with_avm_dist_opts("BEAM") ->
    ok;
test_ping_with_avm_dist_opts("ATOM" = Platform) ->
    DistListenMin = 9100,
    DistListenMax = 9110,
    %% Pre-bind the first port so the scanner must skip it
    {ok, BlockSock} = socket:open(inet, stream, tcp),
    ok = socket:bind(BlockSock, #{family => inet, port => DistListenMin, addr => {0, 0, 0, 0}}),
    ok = socket:listen(BlockSock),
    {ok, _NetKernelPid} = net_kernel:start(atomvm, #{
        name_domain => shortnames,
        avm_dist_opts => #{listen_port_min => DistListenMin, listen_port_max => DistListenMax}
    }),
    Node = node(),
    erlang:set_cookie(Node, 'AtomVM'),
    %% Verify the listening port skipped the blocked port
    [Name, Host] = string:split(atom_to_list(Node), "@"),
    {ok, HostAddr} = inet:getaddr(Host, inet),
    {port, Port, _Version} = retry_port_please(Name, HostAddr, 20),
    true = Port > DistListenMin,
    true = Port =< DistListenMax,
    %% Verify connectivity still works
    Result = execute_command(
        Platform,
        "erl -sname " ++ ?OTP_SNAME ++
            " -setcookie AtomVM -kernel net_setuptime 60 -eval \"R = net_adm:ping('" ++
            atom_to_list(Node) ++
            "'), erlang:display(R).\" -s init stop -noshell"
    ),
    "pong" ++ _ = Result,
    net_kernel:stop(),
    socket:close(BlockSock),
    ok.

subprocess("BEAM", Command) ->
    open_port({spawn_executable, "/bin/sh"}, [{args, ["-c", Command]}, {line, 256}, eof, in]);
subprocess("ATOM", Command) ->
    {ok, _, Fd} = atomvm:subprocess("/bin/sh", ["sh", "-c", Command], undefined, [stdout]),
    Fd.

subprocess_line("BEAM", Port) ->
    receive
        {Port, {data, {eol, Line}}} -> lists:flatten([Line, "\r\n"])
    after 30000 ->
        exit(timeout)
    end;
subprocess_line("ATOM", Fd) ->
    {ok, Line} = atomvm:posix_read(Fd, 10),
    binary_to_list(Line).

subprocess_loop("BEAM", Port) ->
    Result = beam_loop_read(Port, []),
    port_close(Port),
    Result;
subprocess_loop("ATOM", Fd) ->
    Result = atomvm_loop_read(Fd, []),
    ok = atomvm:posix_close(Fd),
    Result.

execute_command(Machine, Command) ->
    Obj = subprocess(Machine, Command),
    subprocess_loop(Machine, Obj).

atomvm_loop_read(Fd, Acc) ->
    case atomvm:posix_read(Fd, 10) of
        eof ->
            lists:flatten(lists:reverse(Acc));
        {error, eintr} ->
            % used with lldb ;-)
            atomvm_loop_read(Fd, Acc);
        {ok, Line} ->
            atomvm_loop_read(Fd, [binary_to_list(Line) | Acc])
    end.

beam_loop_read(Port, Acc) ->
    receive
        {Port, {data, {eol, Line}}} -> beam_loop_read(Port, ["\r\n", Line | Acc]);
        {Port, {data, {noeol, Line}}} -> beam_loop_read(Port, [Line | Acc]);
        {Port, eof} -> lists:flatten(lists:reverse(Acc))
    after 30000 ->
        exit(timeout)
    end.

retry_port_please(_Name, _HostAddr, 0) ->
    noport;
retry_port_please(Name, HostAddr, AttemptsLeft) ->
    case erl_epmd:port_please(Name, HostAddr) of
        {port, _Port, _Version} = Ok ->
            Ok;
        noport ->
            timer:sleep(100),
            retry_port_please(Name, HostAddr, AttemptsLeft - 1);
        Other ->
            Other
    end.
