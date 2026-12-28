%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-module(discovery_sockets).
-export([start/0]).

start() ->
    case stm32_eth:start() of
        error -> erlang:display(no_phy);
        ok ->
            ok = stm32_eth:start(),
            error = stm32_eth:recv(),
            wait_link(100),
            Options = [binary, {active, false}, {inet_backend, socket}],
            Address = {127,0,0,1},
            {ok, U} = gen_udp:open(4100, Options),
            {error, timeout} = gen_udp:recv(U, 0, 10),
            Payload = <<0, 255, 0:11752, 42>>,
            {error, _} = gen_udp:send(U, Address, 4100, <<Payload/binary, 1>>),
            ok = gen_udp:send(U, Address, 4100, Payload),
            {ok, {{10,0,2,15}, 4100, Payload}} = gen_udp:recv(U, 0, 1000),
            ok = gen_udp:close(U),
            erlang:display(udp_ok),
            {ok, Listener} = gen_tcp:listen(4101, Options),
            {ok, Client} = gen_tcp:connect(Address, 4101, Options),
            ok = gen_tcp:send(Client, <<"ping">>),
            {ok, Server} = gen_tcp:accept(Listener, 1000),
            {ok, <<"ping">>} = gen_tcp:recv(Server, 4, 1000),
            ok = gen_tcp:send(Server, <<"pong">>),
            {ok, <<"pong">>} = gen_tcp:recv(Client, 4, 1000),
            ok = gen_tcp:close(Client),
            {error, closed} = gen_tcp:recv(Server, 0, 1000),
            ok = gen_tcp:close(Server),
            ok = gen_tcp:close(Listener),
            erlang:display(tcp_ok)
    end.

wait_link(0) -> error(link_timeout);
wait_link(N) ->
    case stm32_eth:link() of
        true -> ok;
        false -> receive after 10 -> wait_link(N-1) end
    end.
