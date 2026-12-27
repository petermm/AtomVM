%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% @doc Runtime PIO v0 state machines. Requires AVM_RP2_PIO. Use trusted programs only.
-module(pio).
-export([open/2, enable/1, disable/1, restart/1, close/1, info/1, put/2, get/1]).
-export([set_active/2, read/3, write/3, pack_bytes/2, unpack_word/3]).
-export([open_nif/4, command/2, start_write/5, poll_write/1, start_read/3, poll_read/1]).
-export_type([sm/0]).
-opaque sm() :: reference().
-type result() :: ok | {error, atom()}.

-spec open(map(), map()) -> {ok, sm()} | {error, atom()}.
open(
    #{
        code := Code,
        version := 0,
        origin := auto,
        wrap := {Start, End},
        side_set := {Bits, Mode, Dest}
    },
    #{clock_hz := Hz} = Opts
) ->
    try
        {Out, OutN} = group(out_pins, Opts),
        {Set, SetN} = group(set_pins, Opts),
        {InRight, Push} = shift(maps:get(in_shift, Opts, {right, manual})),
        {OutRight, Pull} = shift(maps:get(out_shift, Opts, {right, manual})),
        Join =
            case maps:get(fifo_join, Opts, none) of
                none -> 0;
                tx -> 1;
                rx -> 2
            end,
        Side =
            case Bits of
                0 -> 0;
                _ -> maps:get(side_set_base, Opts)
            end,
        Outputs = pin_mask(maps:get(outputs, Opts, []), 0),
        Inputs = pin_mask(maps:get(inputs, Opts, []), 0),
        Config =
            {Hz, Start, End, Bits, flag(Mode, optional, required), flag(Dest, pindirs, pins), Side,
                Out, OutN, Set, SetN, pin(in_base, Opts), pin(jmp_pin, Opts), InRight, Push,
                OutRight, Pull, Join, flag(maps:get(enabled, Opts, false), true, false),
                flag(maps:get(idle_level, Opts, low), high, low)},
        ?MODULE:open_nif(Code, Config, Outputs, Inputs)
    catch
        error:out_of_memory -> error(out_of_memory);
        error:undefined -> error(undefined);
        error:_ -> {error, badarg}
    end;
open(_, _) ->
    {error, badarg}.

group(Key, Opts) ->
    case maps:find(Key, Opts) of
        error -> {0, 0};
        {ok, {Base, N}} when is_integer(N), N > 0 -> {Base, N}
    end.

pin(Key, Opts) ->
    case maps:find(Key, Opts) of
        error -> 255;
        {ok, P} when is_integer(P), P >= 0, P < 48 -> P
    end.

flag(A, A, _) -> 1;
flag(B, _, B) -> 0.

shift({Direction, manual}) ->
    {flag(Direction, right, left), 0};
shift({Direction, {auto, N}}) when is_integer(N), N > 0, N =< 32 ->
    {flag(Direction, right, left), N}.

pin_mask([], Mask) ->
    Mask;
pin_mask([{Base, N} | Rest], Mask) when
    is_integer(Base), Base >= 0, is_integer(N), N > 0, Base + N =< 48
->
    pin_mask(Rest, Mask bor (((1 bsl N) - 1) bsl Base)).

-spec enable(sm()) -> result().
enable(SM) -> ?MODULE:command(SM, enable).
-spec disable(sm()) -> result().
disable(SM) -> ?MODULE:command(SM, disable).
-spec restart(sm()) -> result().
restart(SM) -> ?MODULE:command(SM, restart).
-spec close(sm()) -> result().
close(SM) -> ?MODULE:command(SM, close).
-spec put(sm(), 0..16#FFFFFFFF) -> result().
put(SM, Word) when is_integer(Word), Word >= 0, Word =< 16#FFFFFFFF -> ?MODULE:command(SM, Word);
put(_, _) -> error(badarg).
-spec get(sm()) -> {ok, non_neg_integer()} | {error, atom()}.
get(SM) -> ?MODULE:command(SM, get).

%% @doc Deliver one raw RX word as {pio, SM, Word} to the calling process.
%% Only that process can cancel a pending receive. Already sent messages remain.
-spec set_active(sm(), once | false) -> result().
set_active(SM, Mode) when Mode =:= once; Mode =:= false -> ?MODULE:command(SM, Mode);
set_active(_, _) -> error(badarg).

%% @doc Extract a sampled value from a raw FIFO word using the sampling options.
-spec unpack_word(0..16#FFFFFFFF, 1..32, msb_first | lsb_first) -> non_neg_integer().
unpack_word(Word, Bits, Order) when
    is_integer(Word),
    Word >= 0,
    Word =< 16#FFFFFFFF,
    is_integer(Bits),
    Bits >= 1,
    Bits =< 32
->
    case Order of
        msb_first -> Word band ((1 bsl Bits) - 1);
        lsb_first -> Word bsr (32 - Bits);
        _ -> error(badarg)
    end;
unpack_word(_, _, _) ->
    error(badarg).

-spec info(sm()) -> map() | {error, atom()}.
info(SM) ->
    case ?MODULE:command(SM, info) of
        {Block, Index, Offset, Hz, Enabled, Tx, Rx} ->
            #{
                block => Block,
                sm => Index,
                offset => Offset,
                clock_hz => Hz,
                enabled => Enabled,
                tx_level => Tx,
                rx_level => Rx
            };
        Error ->
            Error
    end.

%% @doc Pack one byte per little-endian FIFO word for an eight-bit transmitter.
-spec pack_bytes(binary(), msb_first | lsb_first) -> binary().
pack_bytes(Bytes, msb_first) when is_binary(Bytes) -> <<<<0:24, B>> || <<B>> <= Bytes>>;
pack_bytes(Bytes, lsb_first) when is_binary(Bytes) -> <<<<B, 0:24>> || <<B>> <= Bytes>>;
pack_bytes(_, _) -> error(badarg).

%% @doc Receive WordCount raw little-endian 32-bit FIFO words by DMA.
%% timeout_ms (default 1000) covers the entire transfer, not each word.
-spec read(sm(), non_neg_integer(), map()) -> {ok, binary()} | {error, atom()}.
read(SM, WordCount, Options) when is_integer(WordCount), WordCount >= 0, is_map(Options) ->
    case ?MODULE:start_read(SM, WordCount, maps:get(timeout_ms, Options, 1000)) of
        {ok, Transfer} when is_reference(Transfer) -> wait_read(Transfer);
        Result -> Result
    end;
read(_, _, _) ->
    error(badarg).

wait_read(Transfer) ->
    case ?MODULE:poll_read(Transfer) of
        wait ->
            timer:sleep(1),
            wait_read(Transfer);
        Result ->
            Result
    end.

-spec write(sm(), binary(), map()) -> result().
write(SM, Words, Options) when is_binary(Words), byte_size(Words) rem 4 =:= 0, is_map(Options) ->
    Completion = maps:get(completion, Options, queued),
    Continuous = maps:get(continuous, Options, false),
    Idle = maps:get(idle_us, Options, 0),
    Timeout = maps:get(timeout_ms, Options, 1000),
    case {Completion, Continuous} of
        {queued, false} when Idle =:= 0 -> send_words(SM, Words, 0, Idle, Timeout);
        {queued, true} when Idle =:= 0 -> send_words(SM, Words, 1, Idle, Timeout);
        {tx_stall, false} -> send_words(SM, Words, 2, Idle, Timeout);
        {tx_stall, true} -> send_words(SM, Words, 3, Idle, Timeout);
        _ -> error(badarg)
    end;
write(_, _, _) ->
    error(badarg).

send_words(SM, Words, Mode, Idle, Timeout) ->
    case ?MODULE:start_write(SM, Words, Mode, Idle, Timeout) of
        {ok, Transfer} -> wait(Transfer);
        Result -> Result
    end.

wait(Transfer) ->
    case ?MODULE:poll_write(Transfer) of
        wait ->
            timer:sleep(1),
            wait(Transfer);
        Result ->
            Result
    end.

start_write(_, _, _, _, _) -> erlang:nif_error(undefined).
poll_write(_) -> erlang:nif_error(undefined).
start_read(_, _, _) -> erlang:nif_error(undefined).
poll_read(_) -> erlang:nif_error(undefined).
open_nif(_, _, _, _) -> erlang:nif_error(undefined).
command(_, _) -> erlang:nif_error(undefined).
