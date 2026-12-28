%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-module(stm32_eth).
-export([init/0, start/0, link/0, send/1, recv/0]).

-spec start() -> ok | error.
start() -> erlang:nif_error(undefined).

-spec init() -> ok | error.
init() -> erlang:nif_error(undefined).

-spec link() -> boolean().
link() -> erlang:nif_error(undefined).

-spec send(binary()) -> ok | error.
send(_Frame) -> erlang:nif_error(undefined).

-spec recv() -> {ok, binary()} | empty | error.
recv() -> erlang:nif_error(undefined).
