%% Use only on a disposable 64 MiB image: the probe writes sector 7.
-module(discovery_io).
-export([start/0]).

start() ->
    case stm32_sd:init() of
        error -> erlang:display(sd_absent);
        ok ->
            error = stm32_sd:read_block(131072),
            {ok, Original} = stm32_sd:read_block(7),
            <<First, _/binary>> = Original,
            Data = <<(First bxor 255), "SDIO", 0:4048, 42>>,
            ok = stm32_sd:write_block(7, Data),
            Result = stm32_sd:read_block(7),
            ok = stm32_sd:write_block(7, Original),
            {ok, Data} = Result,
            {ok, Original} = stm32_sd:read_block(7),
            erlang:display(sd_ok)
    end,
    case stm32_eth:init() of
        error ->
            false = stm32_eth:link(),
            erlang:display(phy_absent);
        ok ->
            empty = stm32_eth:recv(),
            false = stm32_eth:link(),
            erlang:display(link_down),
            ok = await_link(100),
            ok = stm32_eth:send(<<16#FFFFFFFFFFFF:48, 16#0253494D0407:48, 16#88B5:16, "ping", 0:336>>),
            {ok, <<16#0253494D0407:48, 16#020000000001:48, 16#88B5:16, "pong", 0:336>>} = receive_frame(500),
            erlang:display(ethernet_ok)
    end.

await_link(0) -> timeout;
await_link(N) ->
    case stm32_eth:link() of
        false -> await_link(N - 1);
        true -> ok
    end.

receive_frame(0) -> timeout;
receive_frame(N) ->
    case stm32_eth:recv() of
        empty -> receive_frame(N - 1);
        Result -> Result
    end.
