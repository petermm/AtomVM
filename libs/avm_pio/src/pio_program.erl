%% This file is part of AtomVM.
%% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

%% @doc Timed digital output and input triggers on RP2. Compile on the host
%% or device, then bind GPIO numbers on the device with start/2.
-module(pio_program).
-export([
    read_output_bit/0,
    read_output_word/0,
    shift_output_bit/0,
    wait_bit_periods/1,
    if_bit_zero/1,
    if_bit_one/1,
    set_output_pins/1,
    wait_nanoseconds/1,
    wait_microseconds/1,
    wait_milliseconds/1,
    wait_for_input_pin/1,
    wait_for_input_pin/2,
    sample_input_pin/1,
    sample_input_pins/1,
    capture_input_change/1,
    repeat/2,
    repeat_forever/1,
    compile/1,
    start/2
]).
-export_type([program/0, step/0]).

-type level() :: high | low.
-type levels() :: level() | [level(), ...] | #{atom() => level()}.
-type step() ::
    read_output_bit
    | read_output_word
    | shift_output_bit
    | {wait_bit_periods, 1..2}
    | {repeat, 1..32, [step()]}
    | {if_bit_zero | if_bit_one, [step()]}
    | {set_output_pins, levels()}
    | {wait_for_input_pin, level()}
    | {wait_for_input_pin, atom(), level()}
    | {sample_input_pins, [atom()]}
    | {capture_input_change, [atom()]}
    | {wait, pos_integer(), nanoseconds | microseconds | milliseconds}.
-type script() :: [step()] | [{repeat_forever, [step()]}].
-opaque program() ::
    #{
        input := boolean() | {[atom()], [atom()]},
        output := false | any | 1..5 | [atom()],
        instructions := list()
    }
    | #{
        code := binary(),
        input := boolean() | map() | {capture, [atom()]},
        output := false | any | 1..5,
        bit_clock_hz => pos_integer()
    }.

%% @doc Consume the next TX bit. Manchester holds its last level between bursts.
-spec read_output_bit() -> step().
read_output_bit() -> read_output_bit.

%% @doc Wait at idle high for the next UART frame's word.
-spec read_output_word() -> step().
read_output_word() -> read_output_word.

%% @doc Drive the next bit from the current word onto the output.
-spec shift_output_bit() -> step().
shift_output_bit() -> shift_output_bit.

%% @doc Hold for one bit period, or two for a double stop bit.
-spec wait_bit_periods(1..2) -> step().
wait_bit_periods(N) -> {wait_bit_periods, N}.

%% @doc Describe the two output phases for a zero.
-spec if_bit_zero([step()]) -> step().
if_bit_zero(Steps) -> {if_bit_zero, Steps}.

%% @doc Describe the two output phases for a one.
-spec if_bit_one([step()]) -> step().
if_bit_one(Steps) -> {if_bit_one, Steps}.

%% @doc Hold for whole nanoseconds. Ordinary steps require an exact clock divider.
-spec wait_nanoseconds(pos_integer()) -> step().
wait_nanoseconds(N) -> {wait, N, nanoseconds}.

%% @doc Drive all outputs alike, in ascending GPIO order, or by name.
-spec set_output_pins(levels()) -> step().
set_output_pins(Level) -> {set_output_pins, Level}.

%% @doc Hold the current output level for N microseconds.
-spec wait_microseconds(pos_integer()) -> step().
wait_microseconds(N) -> {wait, N, microseconds}.

%% @doc Hold the current output level for N milliseconds.
-spec wait_milliseconds(pos_integer()) -> step().
wait_milliseconds(N) -> {wait, N, milliseconds}.

%% @doc Wait for a level, not an edge. An already matching input passes immediately.
-spec wait_for_input_pin(level()) -> step().
wait_for_input_pin(Level) -> {wait_for_input_pin, Level}.

%% @doc Wait for a level on a named GPIO without shifting in a bit.
-spec wait_for_input_pin(atom(), level()) -> step().
wait_for_input_pin(Name, Level) -> {wait_for_input_pin, Name, Level}.

%% @doc Shift in one bit from the program's data pin, MSB first by default.
-spec sample_input_pin(atom()) -> step().
sample_input_pin(Name) -> sample_input_pins([Name]).

%% @doc Sample consecutive pins together. The first pin is bit zero of each sample.
-spec sample_input_pins([atom(), ...]) -> step().
sample_input_pins(Names) -> {sample_input_pins, Names}.

%% @doc Queue the initial state and changes of consecutive inputs, low bit first.
-spec capture_input_change([atom(), ...]) -> step().
capture_input_change(Names) -> {capture_input_change, Names}.

%% @doc Run the entire sequence N times, then hold the final output level.
-spec repeat(1..32, [step()]) -> {repeat, 1..32, [step()]}.
repeat(N, Steps) -> {repeat, N, Steps}.

%% @doc Loop the entire sequence without spending a cycle on a branch.
-spec repeat_forever([step()]) -> {repeat_forever, [step()]}.
repeat_forever(Steps) -> {repeat_forever, Steps}.

%% @doc A plain sequence runs once. Errors use one-based positions within the body.
-spec compile(script()) -> {ok, program()} | {error, {pos_integer(), atom()}}.
compile([
    {repeat_forever, [
        read_output_word,
        {set_output_pins, low},
        {wait_bit_periods, 1},
        {repeat, Bits, [shift_output_bit, {wait_bit_periods, 1}]},
        {set_output_pins, high},
        {wait_bit_periods, Stops}
    ]}
]) when is_integer(Bits), Bits >= 5, Bits =< 9, Stops =:= 1 orelse Stops =:= 2 ->
    %% PULL supplies the final stop period even when stalled. Optional side-set
    %% leaves only three delay bits, so a second period needs another instruction.
    Extra =
        case Stops of
            1 -> [];
            2 -> [{nop, 1, 7}]
        end,
    {ok, Program} = pio_asm:assemble([
        {side_set, 1, optional, pins},
        {pull, 1, 7},
        {{set, x, Bits - 1}, 0, 7},
        {label, data},
        {{out, pins, 1}, none, 6},
        {jmp, x_dec, data}
        | Extra
    ]),
    {ok, Program#{input => false, output => 1, frame => {uart, Bits, Stops}}};
compile([{repeat_forever, [read_output_word | _]}]) ->
    {error, {1, bad_frame}};
compile([{repeat_forever, [read_output_bit, {if_bit_zero, Zero}, {if_bit_one, One}]}]) ->
    case {pulse(Zero), pulse(One)} of
        {invalid, _} ->
            {error, {2, bad_pulse}};
        {_, invalid} ->
            {error, {3, bad_pulse}};
        {{high, H0, L0}, {high, H1, L1}} when H0 < H1, H0 + L0 =:= H1 + L1 ->
            bit_loop(H0, H1 - H0, L1);
        {{high, Half, Half}, {low, Half, Half}} ->
            manchester(Half);
        _ ->
            {error, {3, timing}}
    end;
compile([{repeat_forever, [{capture_input_change, Names}]}]) ->
    case valid_group(Names) of
        true ->
            %% PUSH clears ISR. Clear it explicitly on the unchanged path too.
            Read = {in, pins, length(Names)},
            {ok, Program} = pio_asm:assemble([
                Read,
                {mov, y, isr},
                push,
                wrap_target,
                {label, again},
                Read,
                {mov, x, isr},
                {jmp, x_ne_y, changed},
                {mov, isr, null},
                {jmp, again},
                {label, changed},
                {mov, y, x},
                push,
                wrap
            ]),
            {ok, Program#{input => {capture, Names}, output => false}};
        false ->
            {error, {1, bad_names}}
    end;
compile([{repeat_forever, Body}]) ->
    build(Body, forever);
compile([{repeat, N, Body}]) when is_integer(N), N >= 1, N =< 32 -> build(Body, N);
compile([{repeat, _, _}]) ->
    {error, {1, bad_repeat}};
compile(Body) ->
    build(Body, 1).

pulse([
    {set_output_pins, A},
    {wait, N, U},
    {set_output_pins, B},
    {wait, M, V}
]) when
    (A =:= high andalso B =:= low) orelse (A =:= low andalso B =:= high)
->
    case {nanoseconds(N, U), nanoseconds(M, V)} of
        {First, Second} when is_integer(First), is_integer(Second) -> {A, First, Second};
        _ -> invalid
    end;
pulse(_) ->
    invalid.

%% MOV writes only the low bit of X to the single OUT pin. Fetching the
%% next bit consumes the final cycle of the second half without a pin write.
manchester(Half) ->
    Tick = gcd(1000000000, Half),
    Cycles = Half div Tick,
    Scale =
        case Cycles of
            1 -> 2;
            _ -> 1
        end,
    N = Cycles * Scale,
    case N =< 32 of
        true ->
            {ok, Program} = pio_asm:assemble([
                {out, x, 1},
                {{mov, pins, invert, x}, none, N - 1},
                {{mov, pins, x}, none, N - 2}
            ]),
            {ok, Program#{
                input => false, output => 1, bit_clock_hz => (1000000000 div Tick) * Scale
            }};
        false ->
            {error, {1, timing}}
    end.

%% Both bits start high. The middle phase stays high only for a one.
%% The next OUT supplies the shared low tail, even when the FIFO stalls.
bit_loop(High, Middle, Low) ->
    Tick = gcd(1000000000, gcd(High, gcd(Middle, Low))),
    case max(High, max(Middle, Low)) =< 16 * Tick of
        false ->
            {error, {1, timing}};
        true ->
            Delay = Middle div Tick - 1,
            {ok, Program} = pio_asm:assemble([
                {side_set, 1},
                {label, bitloop},
                {{out, x, 1}, 0, Low div Tick - 1},
                {{jmp, not_x, zero}, 1, High div Tick - 1},
                {{jmp, bitloop}, 1, Delay},
                {label, zero},
                {nop, 0, Delay}
            ]),
            {ok, Program#{input => false, output => 1, bit_clock_hz => 1000000000 div Tick}}
    end.

gcd(A, 0) -> A;
gcd(A, B) -> gcd(B, A rem B).

build([], _) ->
    {error, {1, empty}};
build(Body, Times) ->
    %% X counts whole periods. Y and ISR are available for long holds.
    Prefix =
        case Times of
            forever -> [];
            1 -> [];
            _ -> [{set, x, Times - 1}]
        end,
    Tick = tick_ns(Body, 1000),
    try steps(Body, 1, Times, Prefix, false, false, Tick) of
        {Code, Input, Output} ->
            %% A finite program must not fall through the default hardware wrap.
            Final =
                case Times of
                    forever -> Code;
                    _ -> [{jmp, length(Code)} | Code]
                end,
            assemble(lists:reverse(Final), Input, Output, 1000000000 div Tick)
    catch
        throw:{I, Why} -> {error, {I, Why}}
    end.

%% Preserve the 1 MHz grid unless a finer resolution is required.
tick_ns([{wait, N, nanoseconds} | Rest], Tick) when is_integer(N), N > 0 ->
    tick_ns(Rest, gcd(Tick, N));
tick_ns([_ | Rest], Tick) ->
    tick_ns(Rest, Tick);
tick_ns(_, Tick) ->
    Tick.

%% Named WAIT offsets and SET masks depend on the wiring supplied at start/2.
assemble(Instructions, Input, Output, Clock) when is_tuple(Input); is_list(Output) ->
    {ok, #{input => Input, output => Output, instructions => Instructions, clock_hz => Clock}};
assemble(Instructions, Input, Output, Clock) ->
    case pio_asm:assemble(Instructions) of
        {ok, Program} -> {ok, Program#{input => Input, output => Output, clock_hz => Clock}};
        Error -> Error
    end.

steps([], _, _, Code, In, Out, _) ->
    {Code, In, Out};
steps([Step | Tail], I, Times, Code, In, Out, Tick) ->
    {Op, Duration, Rest, Next, Width} =
        case {Step, Tail} of
            {{set_output_pins, L}, [{wait, N, U} | More]} ->
                {Set, W} = output_step(L, Out, I),
                {Set, duration(N, U, I + 1, Tick), More, I + 2, W};
            {{set_output_pins, L}, _} ->
                {Set, W} = output_step(L, Out, I),
                {Set, untimed, Tail, I + 1, W};
            {{wait_for_input_pin, L}, _} ->
                {{wait, level(L, I), pin, 0}, untimed, Tail, I + 1, Out};
            {{wait_for_input_pin, Name, L}, _} when is_atom(Name) ->
                {{wait, level(L, I), pin, Name}, untimed, Tail, I + 1, Out};
            {{sample_input_pins, Group}, _} ->
                valid_group(Group) orelse throw({I, bad_names}),
                {{in, pins, length(Group)}, untimed, Tail, I + 1, Out};
            {{wait, N, U}, _} ->
                {nop, duration(N, U, I, Tick), Tail, I + 1, Out};
            _ ->
                throw({I, bad_step})
        end,
    %% JMP X-- takes one cycle even when the branch is not taken.
    Branch = is_integer(Times) andalso Times > 1 andalso Rest =:= [],
    Timed =
        case {Branch, Duration} of
            {_, untimed} -> [Op | Code];
            {true, 1} when Op =:= nop -> Code;
            {true, 1} -> throw({Next - 1, timing});
            {true, _} -> emit(Op, Duration - 1, Code);
            {false, _} -> emit(Op, Duration, Code)
        end,
    Result =
        case Branch of
            true -> [{jmp, x_dec, 1} | Timed];
            false -> Timed
        end,
    Limit =
        case Times of
            forever -> 32;
            _ -> 31
        end,
    length(Result) =< Limit orelse throw({I, too_long}),
    Input = input_step(Step, In, I),
    %% Long waits build their counter in the input shift register. Autopush
    %% would send counter bits to the caller or discard a partial sample.
    case Input of
        {_, [_ | _]} ->
            lists:member({mov, isr, y}, Result) andalso throw({I, sampling_conflict});
        _ ->
            ok
    end,
    steps(Rest, Next, Times, Result, Input, Width, Tick);
steps(_, I, _, _, _, _, _) ->
    throw({I, bad_step}).

input_step({wait_for_input_pin, _}, In, _) when is_boolean(In) -> true;
input_step({wait_for_input_pin, _}, _, I) -> throw({I, bad_names});
input_step({wait_for_input_pin, Name, _}, In, I) -> named_input([Name], false, In, I);
input_step({sample_input_pins, Group}, In, I) -> named_input(Group, true, In, I);
input_step(_, In, _) -> In.

valid_group(Names) ->
    is_list(Names) andalso length(Names) >= 1 andalso length(Names) =< 32 andalso
        lists:all(fun is_atom/1, Names) andalso length(lists:usort(Names)) =:= length(Names).

named_input(_, _, true, I) ->
    throw({I, bad_names});
named_input(Group, Read, false, I) ->
    named_input(Group, Read, {[], []}, I);
named_input(Group, Read, {Names, Sample}, I) ->
    (not Read orelse Sample =:= [] orelse Sample =:= Group) orelse throw({I, multiple_data_pins}),
    {
        lists:usort(Group ++ Names),
        case Read of
            true -> Group;
            false -> Sample
        end
    }.

%% SET only drives the configured pin count, so all five bits can be set
%% before start/2 binds a broadcast to a particular group.
output_step(Levels, Width, I) when is_map(Levels) ->
    (map_size(Levels) > 0 andalso map_size(Levels) =< 5) orelse throw({I, bad_width}),
    Names = output_names(Levels),
    (Names =/= invalid andalso (Width =:= false orelse Width =:= any orelse Width =:= Names)) orelse
        throw({I, bad_names}),
    Bits = maps:map(fun(_, L) -> level(L, I) end, Levels),
    {{set, pins, Bits}, Names};
output_step([_ | _] = Levels, Width, I) when length(Levels) =< 5 ->
    N = length(Levels),
    (Width =:= false orelse Width =:= any orelse Width =:= N) orelse throw({I, bad_width}),
    Mask = lists:foldr(fun(L, Acc) -> (Acc bsl 1) bor level(L, I) end, 0, Levels),
    {{set, pins, Mask}, N};
output_step(Levels, _, I) when is_list(Levels) -> throw({I, bad_width});
output_step(L, false, I) ->
    output_step(L, any, I);
output_step(L, Width, I) ->
    {{set, pins, 31 * level(L, I)}, Width}.

output_names(Map) ->
    Names = maps:keys(Map),
    case lists:all(fun(Name) -> is_atom(Name) end, Names) of
        true -> lists:sort(Names);
        false -> invalid
    end.

level(high, _) -> 1;
level(low, _) -> 0;
level(_, I) -> throw({I, bad_level}).

nanoseconds(N, milliseconds) when is_integer(N), N > 0 -> N * 1000000;
nanoseconds(N, microseconds) when is_integer(N), N > 0 -> N * 1000;
nanoseconds(N, nanoseconds) when is_integer(N), N > 0 -> N;
nanoseconds(_, _) -> invalid.

duration(N, U, I, Tick) ->
    case nanoseconds(N, U) of
        Ns when is_integer(Ns), Ns =< 33554432 * Tick -> Ns div Tick;
        _ -> throw({I, bad_duration})
    end.

%% Emit in reverse. Each instruction consumes one cycle plus up to 31 delay
%% cycles. For long holds the loop jumps to itself once per 32 cycles.
emit(Op, N, Acc) when N =< 32 -> [{Op, none, N - 1} | Acc];
emit(Op, N, Acc) when N =< 64 -> [{nop, none, N - 33}, {Op, none, 31} | Acc];
emit(Op, N, Acc) when N =< 1025 ->
    Loops = (N - 2) div 32,
    [
        {{jmp, y_dec, length(Acc) + 2}, none, 31},
        {set, y, Loops - 1},
        {Op, none, (N - 2) rem 32}
        | Acc
    ];
emit(Op, N, Acc) ->
    %% Build a 20-bit counter in the left-shifting ISR using four 5-bit
    %% immediates. Account for all nine setup instructions and the output.
    Y = (N - 10) div 32 - 1,
    Setup = [
        {set, y, Y bsr 15},
        {mov, isr, y},
        {set, y, (Y bsr 10) band 31},
        {in, y, 5},
        {set, y, (Y bsr 5) band 31},
        {in, y, 5},
        {set, y, Y band 31},
        {in, y, 5},
        {mov, y, isr}
    ],
    [
        {{jmp, y_dec, length(Acc) + 10}, none, 31}
        | lists:reverse(Setup, [{Op, none, (N - 10) rem 32} | Acc])
    ].

%% @doc Bind inputs and/or up to five consecutive outputs. Bit streams use one output.
-spec start(program(), #{
    input => non_neg_integer() | #{atom() => non_neg_integer()},
    output => non_neg_integer() | [non_neg_integer(), ...] | #{atom() => non_neg_integer()},
    bits_per_word => 1..32,
    bit_order => msb_first | lsb_first,
    baud_rate => pos_integer(),
    idle_level => high
}) ->
    {ok, pio:sm()} | {error, atom()}.
start(#{input := {capture, Names}} = Program, #{input := Wiring}) when
    is_map(Wiring), map_size(Wiring) =:= length(Names)
->
    N = length(Names),
    case input_base(Names, Wiring) of
        Base when is_integer(Base) ->
            pio:open(Program, #{
                clock_hz => 1000000,
                enabled => true,
                in_base => Base,
                inputs => [{Base, N}],
                in_shift => {left, manual},
                fifo_join => rx
            });
        invalid ->
            {error, badarg}
    end;
start(
    #{input := {Names, Sample}, instructions := Ops, output := Out, clock_hz := Clock},
    #{input := Wiring} = Pins
) when
    is_map(Wiring)
->
    GPIOs = maps:values(Wiring),
    Bits = maps:get(bits_per_word, Pins, 32),
    Base = input_base(Sample, Wiring),
    case
        is_integer(Base) andalso
            (Sample =:= [] orelse (is_integer(Bits) andalso Bits rem length(Sample) =:= 0)) andalso
            lists:sort(maps:keys(Wiring)) =:= Names andalso
            lists:all(fun(P) -> is_integer(P) andalso P >= 0 andalso P < 48 end, GPIOs) andalso
            length(lists:usort(GPIOs)) =:= length(Names)
    of
        false ->
            {error, badarg};
        true ->
            Input = #{in_base => Base, inputs => [{P, 1} || P <- GPIOs]},
            Config =
                case Sample of
                    [] ->
                        Input;
                    _ ->
                        Input#{
                            fifo_join => rx,
                            in_shift => {shift_direction(Pins), {auto, Bits}}
                        }
                end,
            case assemble([bind_input(Op, Wiring, Base) || Op <- Ops], Config, Out, Clock) of
                {ok, Bound} -> start(Bound, Pins);
                Error -> Error
            end
    end;
start(#{input := {_, _}}, _) ->
    {error, badarg};
start(#{output := Out} = Program, #{output := Wiring} = Pins) when
    is_map(Wiring), map_size(Wiring) =< 5
->
    Names = output_names(Wiring),
    case Names =/= invalid andalso (Out =:= any orelse Out =:= Names) of
        true ->
            Ordered = lists:keysort(2, maps:to_list(Wiring)),
            GPIOs = [Pin || {_, Pin} <- Ordered],
            case output_group(GPIOs) of
                invalid ->
                    {error, badarg};
                _ when Out =:= any -> start(Program, Pins#{output => GPIOs});
                _ ->
                    #{instructions := Ops, input := In, clock_hz := Clock} = Program,
                    case
                        assemble([bind_output(Op, Ordered) || Op <- Ops], In, length(GPIOs), Clock)
                    of
                        {ok, Bound} -> start(Bound, Pins#{output => GPIOs});
                        Error -> Error
                    end
            end;
        false ->
            {error, badarg}
    end;
start(#{instructions := _}, _) ->
    {error, badarg};
start(Program, #{output := [Pin]} = Pins) when is_integer(Pin) ->
    start(Program, Pins#{output => Pin});
start(#{frame := {uart, Bits, _}} = Program, #{output := Pin, baud_rate := Rate} = Options) when
    is_integer(Pin), is_integer(Rate), Rate > 0
->
    case
        {
            maps:get(bit_order, Options, lsb_first),
            maps:get(idle_level, Options, high),
            maps:get(bits_per_word, Options, Bits)
        }
    of
        {lsb_first, high, Bits} ->
            pio:open(Program, #{
                clock_hz => Rate * 8,
                out_pins => {Pin, 1},
                side_set_base => Pin,
                outputs => [{Pin, 1}],
                idle_level => high,
                fifo_join => tx,
                enabled => true
            });
        _ ->
            {error, badarg}
    end;
start(#{frame := {uart, _, _}}, _) ->
    {error, badarg};
start(#{bit_clock_hz := _}, #{output := [_ | _]}) ->
    {error, badarg};
start(#{bit_clock_hz := Clock} = Program, Pins) when is_map(Pins) ->
    #{clock_hz := Hz} = erlang:system_info(rp2_chip_info),
    Pin = maps:get(output, Pins, undefined),
    Bits = maps:get(bits_per_word, Pins, 32),
    Mapping =
        case Program of
            #{side_set := {0, _, _}} -> #{out_pins => {Pin, 1}};
            _ -> #{side_set_base => Pin}
        end,
    %% Require an exact 16.8 divider rather than rounding the requested rate.
    case Hz >= Clock andalso Hz =< Clock * 65536 andalso (Hz * 256) rem Clock =:= 0 of
        true ->
            pio:open(Program, Mapping#{
                clock_hz => Clock,
                outputs => [{Pin, 1}],
                out_shift => {shift_direction(Pins), {auto, Bits}},
                fifo_join => tx,
                enabled => true
            });
        false ->
            {error, inexact_clock}
    end;
start(#{input := In, output := Out, clock_hz := Clock} = Program, Pins) when is_map(Pins) ->
    #{clock_hz := Hz} = erlang:system_info(rp2_chip_info),
    case Hz rem Clock of
        0 ->
            Options = #{clock_hz => Clock, enabled => true, in_shift => {left, manual}},
            Input = maps:get(input, Pins, undefined),
            Output = maps:get(output, Pins, undefined),
            WithInput =
                case In of
                    true -> Options#{in_base => Input};
                    Config when is_map(Config) -> maps:merge(Options, Config);
                    false -> Options
                end,
            case output_group(Output) of
                _ when Out =:= false -> pio:open(Program, WithInput);
                {_, N} = Group when Out =:= any; Out =:= N ->
                    pio:open(Program, WithInput#{set_pins => Group, outputs => [Group]});
                _ ->
                    {error, badarg}
            end;
        _ ->
            {error, inexact_clock}
    end.

input_base([], Wiring) ->
    %% WAIT-only programs can use any of their pins as the base.
    case maps:values(Wiring) of
        [Base | _] -> Base;
        [] -> invalid
    end;
input_base([First | _] = Names, Wiring) ->
    Base = maps:get(First, Wiring, undefined),
    case
        is_integer(Base) andalso
            [maps:get(Name, Wiring, undefined) || Name <- Names] =:=
                lists:seq(Base, Base + length(Names) - 1)
    of
        true -> Base;
        false -> invalid
    end.

shift_direction(Pins) ->
    case maps:get(bit_order, Pins, msb_first) of
        msb_first -> left;
        lsb_first -> right;
        _ -> invalid
    end.

bind_input({wait, Level, pin, Name}, Wiring, Base) ->
    {wait, Level, pin, (maps:get(Name, Wiring) - Base) band 31};
bind_input(Op, _, _) ->
    Op.

bind_output({{set, pins, Bits}, none, Delay}, Ordered) ->
    {bind_output({set, pins, Bits}, Ordered), none, Delay};
bind_output({set, pins, Bits}, Ordered) when is_map(Bits) ->
    Mask = lists:foldr(fun({Name, _}, Acc) -> (Acc bsl 1) bor maps:get(Name, Bits) end, 0, Ordered),
    {set, pins, Mask};
bind_output(Op, _) ->
    Op.

output_group(Pin) when is_integer(Pin) -> {Pin, 1};
output_group([Base | _] = Pins) when is_integer(Base), Base >= 0, Base < 48, length(Pins) =< 5 ->
    N = length(Pins),
    case Pins =:= lists:seq(Base, Base + N - 1) of
        true -> {Base, N};
        false -> invalid
    end;
output_group(_) ->
    invalid.
