%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% @doc Standard-speed 1-Wire on RP2. Use an external pull-up to 3.3 V.
%% Serialize transactions in one process. A timeout closes the bus.
-module(onewire).
-export([init/1, deinit/1, reset/1, read_bit/1, write_bit/2, read_byte/1, write_byte/2, crc8/1]).
-export_type([bus/0]).
-type bus() :: pio:sm().
-type failure() :: {error, atom()}.

-spec init(non_neg_integer()) -> {ok, bus()} | failure().
init(Pin) ->
    %% The output latch stays low. Both SET and OUT change only the direction.
    %% One command per pull: low nibble = bit count (0 means reset), then data.
    {ok, Program} = pio_asm:assemble([
        pull,
        {out, y, 4},
        {jmp, not_y, reset},
        {mov, osr, invert, osr},
        {jmp, y_dec, slot},
        %% At 1 MHz including instruction cycles: low at 0, release a one at 6,
        %% sample at 13, release a zero at 65, next falling edge at 70 us.
        {label, slot},
        {{set, pindirs, 1}, none, 5},
        {{out, pindirs, 1}, none, 6},
        {{in, pins, 1}, none, 31},
        {nop, none, 19},
        {{set, pindirs, 0}, none, 3},
        {jmp, y_dec, slot},
        {jmp, done},
        %% Hold low for 1 + 16*32 us. Sample presence 32+32+6 us after
        %% release, then check recovery after another 1+1+14*32 us.
        {label, reset},
        {set, x, 15},
        {set, pindirs, 1},
        {label, low},
        {{jmp, x_dec, low}, none, 31},
        {{set, pindirs, 0}, none, 31},
        {nop, none, 31},
        {nop, none, 5},
        {in, pins, 1},
        {set, x, 13},
        {label, recovery},
        {{jmp, x_dec, recovery}, none, 31},
        {in, pins, 1},
        {label, done},
        push
    ]),
    pio:open(Program, #{
        clock_hz => 1000000,
        set_pins => {Pin, 1},
        out_pins => {Pin, 1},
        in_base => Pin,
        enabled => true
    }).

-spec deinit(bus()) -> ok | failure().
deinit(Bus) -> pio:close(Bus).

-spec reset(bus()) -> ok | failure().
reset(Bus) ->
    case exchange(Bus, 0, 2) of
        {ok, 2} -> ok;
        {ok, 3} -> {error, no_presence};
        {ok, _} -> {error, stuck_low};
        Error -> Error
    end.

-spec read_bit(bus()) -> {ok, 0..1} | failure().
read_bit(Bus) -> transfer(Bus, 1, 1).

-spec write_bit(bus(), 0..1) -> ok | failure().
write_bit(Bus, Bit) when Bit =:= 0; Bit =:= 1 -> write(Bus, Bit, 1);
write_bit(_, _) -> error(badarg).

-spec read_byte(bus()) -> {ok, byte()} | failure().
read_byte(Bus) -> transfer(Bus, 255, 8).

-spec write_byte(bus(), byte()) -> ok | failure().
write_byte(Bus, Byte) when is_integer(Byte), Byte >= 0, Byte =< 255 -> write(Bus, Byte, 8);
write_byte(_, _) -> error(badarg).

write(Bus, Value, Bits) ->
    case transfer(Bus, Value, Bits) of
        {ok, _} -> ok;
        Error -> Error
    end.

transfer(Bus, Value, Bits) -> exchange(Bus, (Value bsl 4) bor Bits, Bits).

exchange(Bus, Command, Bits) ->
    case pio:put(Bus, Command) of
        ok -> receive_word(Bus, Bits, 10);
        Error -> Error
    end.

receive_word(Bus, Bits, Attempts) ->
    case pio:get(Bus) of
        {ok, Word} ->
            {ok, pio:unpack_word(Word, Bits, lsb_first)};
        {error, empty} when Attempts > 0 ->
            timer:sleep(1),
            receive_word(Bus, Bits, Attempts - 1);
        {error, empty} ->
            %% Never consume a late reply as the result of another command.
            deinit(Bus),
            {error, timeout};
        Error ->
            Error
    end.

%% @doc Dallas/Maxim CRC-8. A valid frame including its CRC has residue zero.
-spec crc8(binary()) -> byte().
crc8(Bytes) when is_binary(Bytes) -> crc8(Bytes, 0).

crc8(<<>>, CRC) -> CRC;
crc8(<<Byte, Rest/binary>>, CRC) -> crc8(Rest, crc_bits(Byte bxor CRC, 8)).

crc_bits(CRC, 0) -> CRC;
crc_bits(CRC, N) when CRC band 1 =:= 1 -> crc_bits((CRC bsr 1) bxor 16#8C, N - 1);
crc_bits(CRC, N) -> crc_bits(CRC bsr 1, N - 1).
