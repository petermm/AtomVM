%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(test_pio).
-export([start/0]).

start() ->
    {ok, Echo} = pio_asm:assemble([pull, {mov, isr, osr}, push, {jmp, 0}]),
    Opts = #{clock_hz => 1000000},
    {error, badarg} = pio:open(Echo#{version => 1}, Opts),
    {error, badarg} = pio:open(Echo#{code => <<1>>}, Opts),
    {error, badarg} = pio:open(Echo, Opts#{clock_hz => 1}),
    {ok, SM} = pio:open(Echo, Opts),
    #{offset := Offset, enabled := false, clock_hz := 1000000} = pio:info(SM),
    true = Offset > 0,
    {error, empty} = pio:get(SM),
    Words = [16#FE012345, 0, 16#80000000, 16#FFFFFFFF],
    lists:foreach(fun(W) -> ok = pio:put(SM, W) end, Words),
    {error, full} = pio:put(SM, 1),
    ok = pio:enable(SM),
    timer:sleep(2),
    ok = pio:disable(SM),
    lists:foreach(fun(W) -> {ok, W} = pio:get(SM) end, Words),
    ok = pio:put(SM, 42),
    ok = pio:restart(SM),
    #{enabled := false, tx_level := 0} = pio:info(SM),
    ok = pio:close(SM),
    {error, closed} = pio:enable(SM),
    {ok, Pins} = pio_asm:assemble([
        {set, pins, 1}, nop, {in, pins, 1}, push, {set, pins, 0}, nop, {in, pins, 1}, push, pull
    ]),
    Mapping = Opts#{
        set_pins => {6, 1}, in_base => 6, outputs => [{6, 1}], in_shift => {left, manual}
    },
    {ok, A} = pio:open(Pins, Mapping),
    {error, busy} = pio:open(Pins, Mapping),
    {error, busy} = spi:open([{bus_config, [{sclk, 6}, {mosi, 7}]}]),
    error = gpio:init(6),
    error = gpio:set_pin_mode(6, output),
    ok = pio:enable(A),
    timer:sleep(2),
    {ok, 1} = pio:get(A),
    {ok, 0} = pio:get(A),
    ok = pio:close(A),
    {ok, B} = pio:open(Pins, Mapping#{fifo_join => tx}),
    {error, disabled} = pio:get(B),
    {error, disabled} = pio:set_active(B, once),
    ok = pio:enable(B),
    {error, disabled} = pio:read(B, 1, #{}),
    ok = pio:close(B),
    Machines = exhaust(Echo, Opts, []),
    true = length(Machines) >= 4,
    lists:foreach(fun(M) -> ok = pio:close(M) end, Machines),
    {ok, C} = pio:open(Echo, Opts#{fifo_join => rx}),
    {error, disabled} = pio:put(C, 1),
    ok = pio:close(C),
    ok = test_active(Echo, Opts),
    ok = test_read(Echo, Opts),
    ok = test_program(),
    ok = test_outputs(),
    ok = test_inputs(),
    ok = test_parallel(),
    ok = test_changes(),
    ok = test_uart_tx(),
    ok = test_onewire(),
    test_frames(Echo, Opts#{enabled => true}).

test_onewire() ->
    16#A1 = onewire:crc8(<<"123456789">>),
    0 = onewire:crc8(<<16#50, 5, 16#4B, 16#46, 16#7F, 16#FF, 12, 16#10, 16#1C>>),
    {error, badarg} = onewire:init(-1),
    %% No sensor needed: a released bus follows either pull.
    ok = gpio:set_pin_pull(6, up),
    {ok, Bus} = onewire:init(6),
    {error, busy} = onewire:init(6),
    {error, no_presence} = onewire:reset(Bus),
    ok = onewire:write_bit(Bus, 0),
    high = gpio:digital_read(6),
    {ok, 1} = onewire:read_bit(Bus),
    ok = onewire:write_byte(Bus, 16#5A),
    {ok, 255} = onewire:read_byte(Bus),
    ok = onewire:deinit(Bus),
    {error, closed} = onewire:reset(Bus),
    ok = gpio:set_pin_pull(6, down),
    {ok, Low} = onewire:init(6),
    {error, stuck_low} = onewire:reset(Low),
    {ok, 0} = onewire:read_byte(Low),
    ok = pio:disable(Low),
    {error, timeout} = onewire:read_bit(Low),
    {error, closed} = onewire:write_bit(Low, 1),
    ok.

test_active(Echo, Opts) ->
    {ok, SM} = pio:open(Echo, Opts),
    ok = pio:set_active(SM, once),
    {error, busy} = pio:set_active(SM, once),
    {error, busy} = pio:get(SM),
    ok = pio:put(SM, 16#FEDCBA98),
    ok = pio:put(SM, 37),
    ok = pio:enable(SM),
    16#FEDCBA98 = receive_word(SM),
    timer:sleep(1),
    #{rx_level := 1} = pio:info(SM),
    ok = pio:set_active(SM, once),
    37 = receive_word(SM),
    ok = pio:set_active(SM, once),
    ok = pio:set_active(SM, false),
    ok = pio:put(SM, 42),
    timer:sleep(1),
    {ok, 42} = pio:get(SM),
    Parent = self(),
    {Pid, Ref} = spawn_opt(
        fun() ->
            ok = pio:set_active(SM, once),
            Parent ! armed,
            receive
                stop -> ok
            end
        end,
        [monitor]
    ),
    receive
        armed -> ok
    after 100 -> error(arm_timeout)
    end,
    {error, busy} = pio:set_active(SM, false),
    Pid ! stop,
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 100 -> error(down_timeout)
    end,
    timer:sleep(1),
    ok = pio:set_active(SM, once),
    ok = pio:restart(SM),
    ok = pio:set_active(SM, once),
    ok = pio:close(SM),
    {error, closed} = pio:set_active(SM, once),
    receive
        {pio, SM, _} -> error(extra_word)
    after 0 -> ok
    end.

receive_word(SM) ->
    receive
        {pio, SM, Word} -> Word
    after 100 -> error(rx_timeout)
    end.

test_read(Echo, Opts) ->
    {ok, SM} = pio:open(Echo, Opts),
    {error, disabled} = pio:read(SM, 1, #{}),
    ok = pio:enable(SM),
    {ok, <<>>} = pio:read(SM, 0, #{}),
    lists:foreach(
        fun({Count, Options}) ->
            try pio:read(SM, Count, Options) of
                _ -> error(expected_badarg)
            catch
                error:badarg -> ok
            end
        end,
        [{-1, #{}}, {16#10000000, #{}}, {1, #{timeout_ms => -1}}, {1, []}]
    ),
    ok = pio:set_active(SM, once),
    {error, busy} = pio:read(SM, 1, #{}),
    ok = pio:set_active(SM, false),
    {ok, Transfer} = pio:start_read(SM, 1, 1000),
    wait = pio:poll_read(Transfer),
    {error, busy} = pio:get(SM),
    {error, busy} = pio:set_active(SM, once),
    {error, busy} = pio:read(SM, 1, #{}),
    {error, busy} = pio:restart(SM),
    {error, busy} = pio:disable(SM),
    ok = pio:put(SM, 16#FE012345),
    timer:sleep(2),
    {ok, <<16#45, 16#23, 1, 16#FE>>} = pio:poll_read(Transfer),
    {error, closed} = pio:poll_read(Transfer),
    %% More words than both FIFOs combined: TX and RX must progress together.
    Frame = <<<<W:32/little>> || W <- lists:seq(1, 32)>>,
    Parent = self(),
    spawn(fun() -> Parent ! {written, pio:write(SM, Frame, #{})} end),
    {ok, Frame} = pio:read(SM, 32, #{}),
    receive
        {written, ok} -> ok
    after 1000 -> error(write_timeout)
    end,
    ok = pio:put(SM, 42),
    {error, timeout} = pio:read(SM, 2, #{timeout_ms => 10}),
    ok = pio:put(SM, 37),
    {ok, <<37:32/little>>} = pio:read(SM, 1, #{}),
    %% The transfer's last reference dies with its owner, not the shared SM.
    {Pid, Ref} = spawn_opt(fun() -> {ok, _} = pio:start_read(SM, 1, 1000) end, [monitor]),
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok
    after 1000 -> error(reader_exit_timeout)
    end,
    timer:sleep(1),
    {ok, Pending} = pio:start_read(SM, 1, 1000),
    ok = pio:close(SM),
    {error, closed} = pio:poll_read(Pending),
    {error, closed} = pio:read(SM, 1, #{}),
    ok.

test_uart_tx() ->
    Period = pio_program:wait_bit_periods(1),
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([
            pio_program:read_output_word(),
            pio_program:set_output_pins(low),
            Period,
            pio_program:repeat(8, [pio_program:shift_output_bit(), Period]),
            pio_program:set_output_pins(high),
            Period
        ])
    ]),
    Options = #{output => 6, baud_rate => 600},
    {error, badarg} = pio_program:start(Program, Options#{bit_order => msb_first}),
    {ok, SM} = pio_program:start(Program, Options),
    high = gpio:digital_read(6),
    %% A zero byte holds the line low for 15 ms. Restart during that frame.
    ok = pio:put(SM, 0),
    timer:sleep(5),
    low = gpio:digital_read(6),
    ok = pio:restart(SM),
    high = gpio:digital_read(6),
    pio:close(SM).

test_changes() ->
    {error, {1, bad_names}} = pio_program:compile([
        pio_program:repeat_forever([pio_program:capture_input_change([a, a])])
    ]),
    {ok, Program} = pio_program:compile([
        pio_program:repeat_forever([pio_program:capture_input_change([b, a])])
    ]),
    {error, badarg} = pio_program:start(Program, #{input => #{b => 7, a => 6}}),
    {ok, SM} = pio_program:start(Program, #{input => #{b => 6, a => 7}}),
    timer:sleep(1),
    ok = pio:set_active(SM, once),
    Initial = receive_word(SM),
    true = Initial >= 0 andalso Initial < 4,
    {error, empty} = pio:get(SM),
    pio:close(SM).

test_inputs() ->
    Sample = pio_program:sample_input_pin(data),
    Clocked = [
        pio_program:wait_for_input_pin(clock, low),
        pio_program:wait_for_input_pin(clock, high),
        Sample
    ],
    {ok, Reader} = pio_program:compile([pio_program:repeat_forever(Clocked)]),
    {error, {2, multiple_data_pins}} = pio_program:compile([
        Sample, pio_program:sample_input_pin(clock)
    ]),
    {error, {2, sampling_conflict}} = pio_program:compile([Sample, pio_program:wait_milliseconds(2)]),
    Pins = #{data => 7, clock => 6},
    Opts = #{input => Pins, bits_per_word => 8},
    {error, badarg} = pio_program:start(Reader, Opts#{input => #{data => 7}}),
    {error, badarg} = pio_program:start(Reader, Opts#{input => Pins#{clock => 7}}),
    {ok, R} = pio_program:start(Reader, Opts),
    {ok, Drive} = pio_program:compile([pio_program:set_output_pins(low)]),
    {error, busy} = pio_program:start(Drive, #{output => 6}),
    {error, busy} = pio_program:start(Drive, #{output => 7}),
    ok = pio:close(R),
    %% Drive both pins ourselves. The clock is below IN_BASE, so WAIT wraps.
    Nibble = lists:append([
        [
            pio_program:set_output_pins(#{clock => low, data => Bit}),
            pio_program:wait_for_input_pin(clock, low),
            pio_program:set_output_pins(#{clock => high, data => Bit}),
            pio_program:wait_for_input_pin(clock, high),
            Sample
        ]
     || Bit <- [high, low, high, high]
    ]),
    {ok, Loopback} = pio_program:compile([pio_program:repeat(2, Nibble)]),
    {ok, SM} = pio_program:start(Loopback, Opts#{output => Pins}),
    timer:sleep(2),
    {ok, 16#BB} = pio:get(SM),
    {error, empty} = pio:get(SM),
    ok = pio:close(SM),
    {ok, LSB} = pio_program:start(Loopback, Opts#{output => Pins, bit_order => lsb_first}),
    timer:sleep(2),
    {ok, Raw = 16#DD000000} = pio:get(LSB),
    16#DD = pio:unpack_word(Raw, 8, lsb_first),
    ok = pio:close(LSB),
    {ok, RX} = pio_program:start(Loopback, Opts#{output => Pins, bits_per_word => 1}),
    timer:sleep(2),
    #{rx_level := 8} = pio:info(RX),
    {error, disabled} = pio:put(RX, 0),
    {ok, <<1:32/little, 0:32/little, 1:32/little, 1:32/little>>} = pio:read(RX, 4, #{}),
    lists:foreach(fun(Bit) -> {ok, Bit} = pio:get(RX) end, [1, 0, 1, 1]),
    pio:close(RX).

test_parallel() ->
    Sample = pio_program:sample_input_pins([d0, d1]),
    {error, {1, bad_names}} = pio_program:compile([pio_program:sample_input_pins([d0, d0])]),
    {error, {2, sampling_conflict}} = pio_program:compile([Sample, pio_program:wait_milliseconds(2)]),
    {ok, Program} = pio_program:compile([
        pio_program:set_output_pins([low, high, low]),
        pio_program:wait_for_input_pin(clock, low),
        Sample,
        pio_program:set_output_pins([high, high, high]),
        pio_program:wait_for_input_pin(clock, high),
        Sample
    ]),
    Pins = #{clock => 6, d0 => 7, d1 => 8},
    Options = #{input => Pins, output => [6, 7, 8], bits_per_word => 4},
    {error, badarg} = pio_program:start(Program, Options#{bits_per_word => 3}),
    {error, badarg} = pio_program:start(Program, Options#{input => Pins#{d1 => 9}}),
    lists:foreach(
        fun({Order, Expected}) ->
            {ok, SM} = pio_program:start(Program, Options#{bit_order => Order}),
            timer:sleep(1),
            {ok, Word} = pio:get(SM),
            Expected = pio:unpack_word(Word, 4, Order),
            ok = pio:close(SM)
        end,
        [{msb_first, 7}, {lsb_first, 13}]
    ).

test_program() ->
    {ok, Pulses} = pio_program:compile([
        pio_program:repeat(10, [
            pio_program:set_output_pins(high),
            pio_program:wait_microseconds(20),
            pio_program:set_output_pins(low),
            pio_program:wait_microseconds(80)
        ])
    ]),
    {error, badarg} = pio_program:start(Pulses, #{}),
    {ok, SM} = pio_program:start(Pulses, #{output => 6}),
    timer:sleep(3),
    low = gpio:digital_read(6),
    ok = pio:close(SM),
    %% Read back the driven pin, so this needs no external trigger.
    {ok, Trigger} = pio_program:compile([
        pio_program:set_output_pins(high),
        pio_program:wait_for_input_pin(high),
        pio_program:wait_milliseconds(5),
        pio_program:set_output_pins(low)
    ]),
    {ok, T} = pio_program:start(Trigger, #{input => 6, output => 6}),
    timer:sleep(1),
    high = gpio:digital_read(6),
    timer:sleep(6),
    low = gpio:digital_read(6),
    ok = pio:close(T).

test_outputs() ->
    High = pio_program:set_output_pins(high),
    Pattern = pio_program:set_output_pins([high, low, low]),
    {error, {3, bad_width}} = pio_program:compile([
        Pattern, High, pio_program:set_output_pins([low, high])
    ]),
    {ok, All} = pio_program:compile([High]),
    lists:foreach(
        fun(Pins) -> {error, badarg} = pio_program:start(All, #{output => Pins}) end,
        [[], [6, 8], [7, 6], [6, 6], [6, 7, 8, 9, 10, 11]]
    ),
    Group = [6, 7, 8, 9, 10],
    {ok, A} = pio_program:start(All, #{output => Group}),
    timer:sleep(1),
    [high, high, high, high, high] = [gpio:digital_read(P) || P <- Group],
    ok = pio:close(A),
    {ok, Mixed} = pio_program:compile([High, Pattern, pio_program:wait_microseconds(10)]),
    {error, badarg} = pio_program:start(Mixed, #{output => 6}),
    {error, badarg} = pio_program:start(Mixed, #{output => Group}),
    {ok, B} = pio_program:start(Mixed, #{output => [6, 7, 8]}),
    timer:sleep(1),
    [high, low, low] = [gpio:digital_read(P) || P <- [6, 7, 8]],
    ok = pio:close(B),
    Red = pio_program:set_output_pins(#{red => high, yellow => low, green => low}),
    {error, {2, bad_names}} = pio_program:compile([
        Red, pio_program:set_output_pins(#{red => low, amber => high, green => low})
    ]),
    {ok, Named} = pio_program:compile([High, Red, pio_program:wait_milliseconds(5)]),
    Wiring = #{red => 8, yellow => 6, green => 7},
    {error, badarg} = pio_program:start(Named, #{output => Wiring#{red => 6}}),
    {error, badarg} = pio_program:start(Named, #{output => #{red => 8, yellow => 6}}),
    lists:foreach(
        fun(Pins) ->
            {ok, SM} = pio_program:start(Named, #{output => Pins}),
            timer:sleep(1),
            [high, low, low] = [
                gpio:digital_read(maps:get(Name, Pins))
             || Name <- [red, yellow, green]
            ],
            ok = pio:close(SM)
        end,
        [Wiring, Wiring#{red => 6, yellow => 8}]
    ).

test_frames(Echo, Opts) ->
    {ok, SM} = pio:open(Echo, Opts),
    ok = pio:write(SM, <<16#12345678:32/little>>, #{}),
    timer:sleep(2),
    {ok, 16#12345678} = pio:get(SM),
    Bytes = <<16#96, 16#3D>>,
    ok = pio:write(SM, pio:pack_bytes(Bytes, msb_first), #{}),
    ok = pio:write(SM, pio:pack_bytes(Bytes, lsb_first), #{}),
    timer:sleep(2),
    {ok, 16#96000000} = pio:get(SM),
    {ok, 16#3D000000} = pio:get(SM),
    {ok, 16#96} = pio:get(SM),
    {ok, 16#3D} = pio:get(SM),
    %% Use the echo program to observe packing without an external LED.
    lists:foreach(
        fun(Invalid) ->
            try ws2812:write(SM, [{1, 2, 3} | Invalid]) of
                _ -> error(expected_badarg)
            catch
                error:badarg -> ok
            end,
            {error, empty} = pio:get(SM)
        end,
        [[{1, 2, 256}], [{0, -1, 0}], [bad], improper]
    ),
    ok = ws2812:write(SM, [{16#12, 16#AB, 16#34}, {5, 6, 7}]),
    {ok, 16#AB123400} = pio:get(SM),
    {ok, 16#06050700} = pio:get(SM),
    ok = pio:close(SM),
    %% The first PULL stalls before the frame. Once the word is consumed
    %% there is no second PULL: neither the old stall nor empty TX suffices.
    {ok, Stuck} = pio_asm:assemble([pull, {wait, 1, irq, 0}]),
    {ok, Blocked} = pio:open(Stuck, Opts),
    {ok, Pending} = pio:start_read(Blocked, 1, 1000),
    {error, timeout} = pio:write(Blocked, <<0:32>>, #{completion => tx_stall, timeout_ms => 10}),
    {error, closed} = pio:poll_read(Pending),
    #{enabled := false, tx_level := 0} = pio:info(Blocked),
    ok = pio:close(Blocked),
    {ok, Leds} = ws2812:init(6),
    ok = ws2812:write(Leds, [{16#12, 16#AB, 16#34}, {5, 6, 7}]),
    ok = ws2812:write(Leds, [{255, 0, 0}]),
    ok = ws2812:write(Leds, lists:duplicate(20, {1, 2, 4})),
    ok = ws2812:deinit(Leds),
    {error, closed} = ws2812:write(Leds, [{1, 2, 3}]),
    ok.

exhaust(P, O, Acc) when length(Acc) =< 12 ->
    case pio:open(P, O) of
        {ok, M} -> exhaust(P, O, [M | Acc]);
        {error, no_pio} -> Acc
    end.
