%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% @doc Assemble relocatable PIO v0 programs. Addresses are zero-based;
%% error positions count source items (including directives) from one.
-module(pio_asm).
-export([assemble/1]).

-spec assemble(list()) -> {ok, map()} | {error, {pos_integer(), atom()}}.
assemble(Items) ->
    try
        collect(Items, 1, 0, #{}, #{}, [])
    catch
        throw:{Index, Why} -> {error, {Index, Why}}
    end.

collect([], I, 0, _, _, _) ->
    throw({I, empty});
collect([], _, N, Labels, Meta, Ops) ->
    {Start, Pos} = maps:get(wrap_target, Meta, {0, 1}),
    {End, Last} = maps:get(wrap, Meta, {N - 1, 1}),
    Start =< End orelse throw({max(Pos, Last), bad_wrap}),
    Side = maps:get(side_set, Meta, {0, required, pins}),
    Code = [encode(Op, I, Side, Labels, N) || {I, Op} <- lists:reverse(Ops)],
    {ok, #{
        code => iolist_to_binary(Code),
        origin => auto,
        version => 0,
        wrap => {Start, End},
        side_set => Side
    }};
collect([{label, Name} | Rest], I, Pc, Labels, M, Ops) when is_atom(Name) ->
    maps:is_key(Name, Labels) andalso throw({I, duplicate_label}),
    collect(Rest, I + 1, Pc, Labels#{Name => Pc}, M, Ops);
collect([D | Rest], I, Pc, L, M, Ops) when D =:= wrap; D =:= wrap_target ->
    maps:is_key(D, M) andalso throw({I, duplicate_directive}),
    Addr =
        case D of
            wrap -> Pc - 1;
            wrap_target -> Pc
        end,
    collect(Rest, I + 1, Pc, L, M#{D => {Addr, I}}, Ops);
collect([{side_set, Bits} | Rest], I, Pc, L, M, Ops) ->
    collect([{side_set, Bits, required, pins} | Rest], I, Pc, L, M, Ops);
collect([{side_set, Bits, Mode, Dest} | Rest], I, Pc, L, M, Ops) ->
    Valid =
        is_integer(Bits) andalso Bits > 0 andalso
            ((Mode =:= required andalso Bits =< 5) orelse (Mode =:= optional andalso Bits =< 4)) andalso
            (Dest =:= pins orelse Dest =:= pindirs),
    Valid orelse throw({I, bad_side_set}),
    maps:is_key(side_set, M) andalso throw({I, duplicate_directive}),
    collect(Rest, I + 1, Pc, L, M#{side_set => {Bits, Mode, Dest}}, Ops);
collect([_ | _], I, 32, _, _, _) ->
    throw({I, too_long});
collect([Op | Rest], I, Pc, L, M, Ops) ->
    collect(Rest, I + 1, Pc + 1, L, M, [{I, Op} | Ops]);
collect(_, I, _, _, _, _) ->
    throw({I, bad_source}).

encode(Item, I, {Bits, Mode, _}, Labels, N) ->
    {Op, Side, Delay} =
        case Item of
            {Fifo, _, Block} when (Fifo =:= pull orelse Fifo =:= push), is_atom(Block) ->
                {Item, none, 0};
            {Instr, S, D} when is_tuple(Instr); Instr =:= nop; Instr =:= pull; Instr =:= push ->
                {Instr, S, D};
            _ ->
                {Item, none, 0}
        end,
    Shift =
        5 - Bits -
            case Mode of
                optional -> 1;
                required -> 0
            end,
    is_integer(Delay) andalso Delay >= 0 andalso Delay < (1 bsl Shift) orelse throw({I, bad_delay}),
    Field =
        case Side of
            none when Bits =:= 0; Mode =:= optional -> 0;
            V when Bits > 0, is_integer(V), V >= 0, V < (1 bsl Bits) ->
                (V bsl Shift) bor
                    case Mode of
                        optional -> 16;
                        required -> 0
                    end;
            _ ->
                throw({I, bad_side_set})
        end,
    try opcode(Op, Labels, N) of
        Word -> <<(Word bor ((Field bor Delay) bsl 8)):16/little>>
    catch
        throw:Reason -> throw({I, Reason});
        error:function_clause -> throw({I, bad_instruction})
    end.

opcode(nop, _, _) ->
    16#A042;
opcode({jmp, To}, L, N) ->
    opcode({jmp, always, To}, L, N);
opcode({jmp, Cond, To}, L, N) ->
    Target =
        case is_atom(To) of
            true -> maps:get(To, L, missing);
            false -> To
        end,
    Target =/= missing orelse throw(unknown_label),
    is_integer(Target) andalso Target >= 0 andalso Target < N orelse throw(bad_target),
    (index(Cond, [always, not_x, x_dec, not_y, y_dec, x_ne_y, pin, not_osre]) bsl 5) bor Target;
opcode({wait, Polarity, Source, P}, _, _) ->
    Pin =
        case Source of
            irq -> irq(P);
            _ -> imm(P)
        end,
    16#2000 bor (index(Polarity, [0, 1]) bsl 7) bor (index(Source, [gpio, pin, irq]) bsl 5) bor Pin;
opcode({in, Src, Count}, _, _) ->
    16#4000 bor (index(Src, [pins, x, y, null, 0, 0, isr, osr]) bsl 5) bor count(Count);
opcode({out, Dest, Count}, _, _) ->
    16#6000 bor (index(Dest, [pins, x, y, null, pindirs, pc, isr, exec]) bsl 5) bor count(Count);
opcode(push, _, _) ->
    16#8020;
opcode(pull, _, _) ->
    16#80A0;
opcode({push, Cond, Block}, _, _) ->
    16#8000 bor (index(Cond, [always, iffull]) bsl 6) bor (index(Block, [noblock, block]) bsl 5);
opcode({pull, Cond, Block}, _, _) ->
    16#8080 bor (index(Cond, [always, ifempty]) bsl 6) bor (index(Block, [noblock, block]) bsl 5);
opcode({mov, Dest, Src}, L, N) ->
    opcode({mov, Dest, copy, Src}, L, N);
opcode({mov, Dest, Op, Src}, _, _) ->
    16#A000 bor (index(Dest, [pins, x, y, 0, exec, pc, isr, osr]) bsl 5) bor
        (index(Op, [copy, invert, reverse]) bsl 3) bor
        index(Src, [pins, x, y, null, 0, status, isr, osr]);
opcode({irq, Op, Num}, _, _) ->
    16#C000 bor (index(Op, [set, wait, clear]) bsl 5) bor irq(Num);
opcode({set, Dest, Value}, _, _) ->
    16#E000 bor (index(Dest, [pins, x, y, 0, pindirs]) bsl 5) bor imm(Value).

index(V, [V | _]) when V =/= 0 -> 0;
index(0, [0, 1]) -> 0;
index(V, [_ | Tail]) -> 1 + index(V, Tail).

imm(V) when is_integer(V), V >= 0, V < 32 -> V.
count(V) when is_integer(V), V >= 1, V =< 32 -> V band 31.
irq({rel, V}) -> 16 bor irq_number(V);
irq(V) -> irq_number(V).
irq_number(V) when is_integer(V), V >= 0, V < 8 -> V.
