%
% This file is part of AtomVM.
%
% Copyright 2027 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

%% @doc Dispatch GPIO pin operations to a native port or a local process.
%% A process implements the requests described in {@link gpio_hal} using
%% gen_server or gen_statem. A timeout does not cancel a pending write.
%% @end
-module(gpio_provider).

-export([call/2]).
-export_type([provider/0, handle/0]).

-type provider() :: pid() | atom().
-type handle() :: port() | provider().
-type request() ::
    {read, term()} | {set_direction, term(), term()} | {set_level, term(), gpio_hal:level()}.

%% @private
-spec call(handle(), request()) -> high | low | ok | error | {error, term()}.
call(Port, Request) when is_port(Port) ->
    port:call(Port, Request);
call(Name, Request) when is_atom(Name) ->
    case whereis(Name) of
        Pid when is_pid(Pid) -> call(Pid, Request);
        _ -> {error, noproc}
    end;
call(Pid, _Request) when Pid =:= self() ->
    {error, calling_self};
call(Pid, Request) when is_pid(Pid) ->
    try gen_server:call(Pid, Request, 5000) of
        Reply -> Reply
    catch
        exit:{Reason, {gen_server, call, _}} -> {error, Reason}
    end.
