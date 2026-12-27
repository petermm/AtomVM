%
% Copyright 2026 Peter M <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_picow_network).
-export([start/0]).

start() ->
    Self = self(),
    {ok, _} = network:start([
        {sta, [
            {ssid, <<"Wokwi-GUEST">>},
            {got_ip, fun(IpInfo) -> Self ! {got_ip, IpInfo} end}
        ]},
        {sntp, [
            {host, "pool.ntp.org"},
            {synchronized, fun(Time) -> Self ! {sntp_sync, Time} end}
        ]}
    ]),
    try
        receive
            {got_ip, {IP, _, _}} when IP =/= {0, 0, 0, 0} ->
                io:format("PICO_SIMTEST got_ip ~p~n", [IP])
        after 60000 -> error(got_ip_timeout)
        end,
        {ok, [_ | _]} = net:getaddrinfo("example.com"),
        io:format("PICO_SIMTEST dns_ok~n"),
        receive
            {sntp_sync, {Seconds, _}} when Seconds > 1704067200 ->
                io:format("PICO_SIMTEST sntp ~p~n", [Seconds])
        after 180000 -> error(sntp_timeout)
        end
    after
        ok = network:stop()
    end,
    ok = network:wait_for_ap([{ssid, "AtomVM-test"}], 15000),
    io:format("PICO_SIMTEST ap_started~n"),
    ok = network:stop().
