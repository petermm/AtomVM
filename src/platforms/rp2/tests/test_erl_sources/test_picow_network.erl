%
% Copyright 2026 Peter M <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_picow_network).
-export([start/0]).

start() ->
    error = pico:wifi_get_power_management(),
    Self = self(),
    {ok, _} = network:start([
        {sta, [
            managed,
            {ssid, "previous"},
            {psk, "test-only"},
            {disconnected, fun() -> Self ! disconnected end},
            {got_ip, fun(IpInfo) -> Self ! {got_ip, IpInfo} end}
        ]},
        {sntp, [
            {host, "time.aws.com"},
            {synchronized, fun(Time) -> Self ! {sntp_sync, Time} end}
        ]}
    ]),
    try
        {error, badarg} = network:wifi_scan([{results, 17}]),
        {error, badarg} = network:wifi_scan([{dwell, 0}]),
        {ok, {Count, Networks}} = network:wifi_scan([{dwell, 100}]),
        true = Count >= length(Networks),
        [SSID | _] = [
            Name
         || #{ssid := Name, bssid := <<_:48>>, authmode := open, hidden := false} <- Networks,
            Name =:= <<"Wokwi-GUEST">>
        ],
        ok = network:sta_connect([{ssid, SSID}, {psk, ""}]),
        ok = wait_for_ip(),
        ok = pico:wifi_set_power_management(none),
        ok = pico:wifi_set_power_management(aggressive),
        ok = pico:wifi_set_power_management(performance),
        {ok, [_ | _]} = net:getaddrinfo("example.com"),
        io:format("PICO_SIMTEST dns_ok~n"),
        receive
            {sntp_sync, {Seconds, _}} when Seconds > 1704067200 ->
                io:format("PICO_SIMTEST sntp ~p~n", [Seconds])
        after 180000 -> error(sntp_timeout)
        end,
        ok = network:sta_disconnect(),
        receive
            disconnected -> ok
        after 5000 -> error(disconnect_timeout)
        end,
        disconnected = network:sta_status(),
        {ok, {_, [_ | _]}} = network:wifi_scan(),
        ok = network:sta_connect(),
        ok = wait_for_ip()
    after
        ok = stop_network()
    end,
    ok = test_saved_station(),
    ok = network:wait_for_ap([{ssid, "AtomVM-test"}], 15000),
    io:format("PICO_SIMTEST ap_started~n"),
    ok = stop_network(),
    {ok, _} = network:start([{sta, [managed, {scan_done, Self}]}]),
    ok = network:wifi_scan(),
    ok = stop_network(),
    receive
        {scan_results, {error, scan_canceled}} -> ok;
        {scan_results, {CountFound, _}} when is_integer(CountFound) -> ok
    after 5000 -> error(scan_shutdown_timeout)
    end.

stop_network() ->
    ok = network:stop(),
    undefined = whereis(network_port),
    error = pico:wifi_set_power_management(none),
    ok.

wait_for_ip() ->
    receive
        {got_ip, {IP, _, _}} when IP =/= {0, 0, 0, 0} ->
            io:format("PICO_SIMTEST got_ip ~p~n", [IP])
    after 60000 -> error(got_ip_timeout)
    end,
    connected = network:sta_status(),
    ok.

test_saved_station() ->
    {error, badarg} = pico:wifi_save_credentials(<<"Wokwi-GUEST">>, <<>>),
    {error, badarg} = pico:wifi_save_credentials(<<"bad", 0>>, open),
    case pico:wifi_connect_saved() of
        {error, not_supported} ->
            ok;
        {error, not_found} ->
            ok = pico:wifi_save_credentials(<<"Wokwi-GUEST">>, open),
            try
                {ok, _} = pico:wifi_connect_saved(),
                ok = stop_network()
            after
                ok = pico:wifi_forget_credentials()
            end,
            {error, not_found} = pico:wifi_connect_saved(),
            ok
    end.
