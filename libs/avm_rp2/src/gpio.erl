%
% This file is part of AtomVM.
%
% Copyright 2018-2023 Davide Bettio <davide@uninstall.it>
%
% Licensed under the Apache License, Version 2.0 (the "License");
% you may not use this file except in compliance with the License.
% You may obtain a copy of the License at
%
%    http://www.apache.org/licenses/LICENSE-2.0
%
% Unless required by applicable law or agreed to in writing, software
% distributed under the License is distributed on an "AS IS" BASIS,
% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
% See the License for the specific language governing permissions and
% limitations under the License.
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

%%-----------------------------------------------------------------------------
%% @doc GPIO driver module for RP2 (Pico)
%%
%% This module provides functions for interacting with micro-controller GPIO
%% (General Purpose Input and Output) pins on the RP2 platform.
%%
%% The port-based API (start/0, open/0, read/2, set_direction/3, set_level/3)
%% is implemented as a wrapper around NIFs. Interrupt messages require
%% firmware built with AVM_RP2_GPIO_IRQ=ON.
%% @end
%%-----------------------------------------------------------------------------
-module(gpio).

-behaviour(gpio_hal).

-export([configure_interrupt/3]).

-export([
    start/0,
    open/0,
    read/2,
    set_direction/3,
    set_level/3,
    set_int/3, set_int/4,
    remove_int/2,
    stop/0,
    close/1
]).
-export([
    init/1,
    deinit/1,
    set_function/2,
    set_pin_mode/2,
    set_pin_pull/2,
    set_drive_strength/2,
    set_slew_rate/2,
    digital_write/2,
    digital_read/1
]).

-type pin() :: non_neg_integer() | pin_tuple().
%% The pin definition for RP2040 is a non-negative integer. A tuple is used for the extra "WL" pins on the Pico-W.
-type pin_tuple() :: {wl, 0..2}.
%% The extra "WL" pins on Pico-W use bank `wl'.
-type gpio_function() :: spi | uart | i2c | pwm | sio | pio0 | pio1 | pio2.
%% GPIO function select values matching Pico SDK gpio_function_t.
-type direction() :: input | output | output_od.
%% The direction is used to set the mode of operation for a GPIO pin, either as an input, an output, or output with open drain.
-type pull() :: up | down | up_down | floating.
%% Internal resistor pull mode.
-type low_level() :: low | 0.
-type high_level() :: high | 1.
-type level() :: low_level() | high_level().
%% Valid pin levels can be atom or integer representation.
-type gpio() :: pid().
%% This is the pid returned by `gpio:start/0'. Unlike ESP32 and STM32, this
%% is not a real port but a process wrapping NIF calls.
-type trigger() :: none | rising | falling | both | low | high.
%% Event type that will trigger a `gpio_interrupt'.

%%-----------------------------------------------------------------------------
%% @returns Pid
%% @doc     Start the GPIO driver
%%
%%          Returns the pid of the active GPIO driver process, otherwise the GPIO
%%          driver process will be started and registered as `gpio'. The use of
%%          `gpio:open/0' or `gpio:start/0' is required before using any functions
%%          that require a GPIO pid as a parameter.
%% @end
%%-----------------------------------------------------------------------------
-spec start() -> gpio().
start() ->
    case whereis(gpio) of
        undefined ->
            open();
        GPIO ->
            GPIO
    end.

%%-----------------------------------------------------------------------------
%% @returns Pid
%% @doc     Start the GPIO driver
%%
%%          The GPIO driver process will be started and registered as `gpio'. If the
%%          process has already been started through `gpio:open/0' or
%%          `gpio:start/0' the command will fail.
%% @end
%%-----------------------------------------------------------------------------
-spec open() -> gpio().
open() ->
    Pid = spawn(fun() -> gpio_loop([]) end),
    register(gpio, Pid),
    Pid.

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from gpio:start/0
%% @returns ok | error | {error, Reason}
%% @doc     Stop the GPIO driver
%% @end
%%-----------------------------------------------------------------------------
-spec close(GPIO :: gpio()) -> ok | {error, Reason :: atom()} | error.
close(GPIO) ->
    call(GPIO, {close}).

call(GPIO, Request) ->
    Ref = make_ref(),
    GPIO ! {'$call', {self(), Ref}, Request},
    receive
        {Ref, Result} -> Result
    after 5000 ->
        {error, timeout}
    end.

%%-----------------------------------------------------------------------------
%% @returns ok | error | {error, Reason}
%% @doc     Stop the GPIO driver
%% @end
%%-----------------------------------------------------------------------------
-spec stop() -> ok | {error, Reason :: atom()} | error.
stop() ->
    case whereis(gpio) of
        undefined ->
            ok;
        Pid when is_pid(Pid) ->
            close(Pid)
    end.

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from gpio:start/0
%% @param   Pin number of the pin to read
%% @returns high | low | error | {error, Reason}
%% @doc     Read the digital state of a GPIO pin
%%
%%          Read if an input pin state is `high' or `low'.
%%          Warning: if the pin was not previously configured as an input using
%%          `gpio:set_direction/3' it will always read as low.
%% @end
%%-----------------------------------------------------------------------------
-spec read(GPIO :: gpio(), Pin :: pin()) -> high | low | {error, Reason :: atom()} | error.
read(_GPIO, Pin) ->
    digital_read(Pin).

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from `gpio:start/0'
%% @param   Pin number of the pin to configure
%% @param   Direction is `input', `output', or `output_od'
%% @returns ok | error | {error, Reason}
%% @doc     Set the operational mode of a pin
%%
%%          Pins can be used for input, output, or output with open drain.
%% @end
%%-----------------------------------------------------------------------------
-spec set_direction(GPIO :: gpio(), Pin :: pin(), Direction :: direction()) ->
    ok | {error, Reason :: atom()} | error.
set_direction(_GPIO, Pin, Direction) ->
    init(Pin),
    set_pin_mode(Pin, Direction).

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from `gpio:start/0'
%% @param   Pin number of the pin to write
%% @param   Level the desired output level to set
%% @returns ok | error | {error, Reason}
%% @doc     Set GPIO digital output level
%%
%%          Set a pin to `high' (1) or `low' (0).
%% @end
%%-----------------------------------------------------------------------------
-spec set_level(GPIO :: gpio(), Pin :: pin(), Level :: level()) ->
    ok | {error, Reason :: atom()} | error.
set_level(_GPIO, Pin, Level) ->
    digital_write(Pin, Level).

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from `gpio:start/0'
%% @param   Pin number of the pin to set the interrupt on
%% @param   Trigger is the state that will trigger an interrupt
%% @doc     Send `{gpio_interrupt, Pin}' to the caller on the selected trigger.
%%          `high' and `low' report an already active level once, then each
%%          transition into that level. `none' disables the interrupt.
%% @end
%%-----------------------------------------------------------------------------
-spec set_int(GPIO :: gpio(), Pin :: pin(), Trigger :: trigger()) ->
    ok | {error, atom()}.
set_int(GPIO, Pin, Trigger) ->
    set_int(GPIO, Pin, Trigger, self()).

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from `gpio:start/0'
%% @param   Pin number of the pin to set the interrupt on
%% @param   Trigger is the state that will trigger an interrupt
%% @param   Pid is the process that will receive the interrupt message
%% @doc     Send interrupts to Pid instead of the caller. A new subscription
%%          replaces the previous one for the same pin. The driver removes
%%          the subscription when Pid exits or the driver closes.
%% @end
%%-----------------------------------------------------------------------------
-spec set_int(GPIO :: gpio(), Pin :: pin(), Trigger :: trigger(), Pid :: pid()) ->
    ok | {error, atom()}.
set_int(GPIO, Pin, Trigger, Pid) when is_pid(Pid) ->
    call(GPIO, {interrupt, Pin, Trigger, Pid});
set_int(_, _, _, _) ->
    {error, badarg}.

%%-----------------------------------------------------------------------------
%% @param   GPIO pid that was returned from `gpio:start/0'
%% @param   Pin number of the pin to remove the interrupt
%% @doc     Disable interrupts for a pin.
%% @end
%%-----------------------------------------------------------------------------
-spec remove_int(GPIO :: gpio(), Pin :: pin()) -> ok | {error, atom()}.
remove_int(GPIO, Pin) ->
    set_int(GPIO, Pin, none).

%% @private
configure_interrupt(_Pin, _Trigger, _Ref) ->
    {error, not_supported}.

%%-----------------------------------------------------------------------------
%% @param   Pin number to initialize
%% @returns ok
%% @doc     Initialize a pin to be used as GPIO.
%%          This is required on RP2040.
%% @end
%%-----------------------------------------------------------------------------
-spec init(Pin :: pin()) -> ok | error.
init(_Pin) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin number to deinitialize
%% @returns ok
%% @doc     Reset a pin back to the NULL function.
%% @end
%%-----------------------------------------------------------------------------
-spec deinit(Pin :: pin()) -> ok | error.
deinit(_Pin) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin GPIO pin number
%% @param   Function the function to assign to the pin
%% @returns ok
%% @doc     Select the function for a GPIO pin.
%%
%%          Maps to `gpio_set_function()' in the Pico SDK. `pio2' requires RP2350.
%%          Common functions: `sio' (default GPIO), `i2c', `spi', `uart', `pwm'.
%% @end
%%-----------------------------------------------------------------------------
-spec set_function(Pin :: non_neg_integer(), Function :: gpio_function()) -> ok | error.
set_function(_Pin, _Function) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin number to set operational mode
%% @param   Direction is `input', `output', or `output_od'
%% @returns ok | error | {error, Reason}
%% @doc     Set the operational mode of a pin
%%
%%          Pins can be used for input, output, or output with open drain.
%% @end
%%-----------------------------------------------------------------------------
-spec set_pin_mode(Pin :: pin(), Direction :: direction()) ->
    ok | {error, Reason :: atom()} | error.
set_pin_mode(_Pin, _Mode) ->
    erlang:nif_error(undefined).

%% @doc Set the nominal pad drive strength in milliamps.
-spec set_drive_strength(non_neg_integer(), 2 | 4 | 8 | 12) -> ok.
set_drive_strength(_Pin, _Milliamps) ->
    erlang:nif_error(undefined).

%% @doc Set the pad slew rate. `slow' limits the output transition rate.
-spec set_slew_rate(non_neg_integer(), slow | fast) -> ok.
set_slew_rate(_Pin, _Rate) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin number to set internal resistor direction
%% @param   Pull is the internal resistor state
%% @returns ok | error
%% @doc     Set the internal resistor of a pin
%%
%%          Pins can be internally pulled `up', `down', `up_down' (pulled in
%%          both directions), or left `floating'.
%% @end
%%-----------------------------------------------------------------------------
-spec set_pin_pull(Pin :: pin(), Pull :: pull()) -> ok | error.
set_pin_pull(_Pin, _Pull) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin number of the pin to write
%% @param   Level the desired output level to set
%% @returns ok | error | {error, Reason}
%% @doc     Set GPIO digital output level
%%
%%          Set a pin to `high' (1) or `low' (0).
%%
%%          The LED pin on the Pico-W can be controlled on the extended pin `{wl, 0}', and does not
%%          require or accept `set_pin_mode' or `set_pin_pull' before use.
%% @end
%%-----------------------------------------------------------------------------
-spec digital_write(Pin :: pin(), Level :: level()) -> ok | {error, Reason :: atom()} | error.
digital_write(_Pin, _Level) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Pin number of the pin to read
%% @returns high | low | error | {error, Reason}
%% @doc     Read the digital state of a GPIO pin
%%
%%          Read if an input pin state is high or low.
%%          Warning: if the pin was not previously configured as an input using
%%          `gpio:set_pin_mode/2' it will always read as low.
%%
%%          The VBUS detect pin on the Pico-W can be read on the extended pin `{wl, 2}',
%%          and does not require or accept `set_pin_mode' or `set_pin_pull' before use.
%% @end
%%-----------------------------------------------------------------------------
-spec digital_read(Pin :: pin()) -> high | low | {error, Reason :: atom()} | error.
digital_read(_Pin) ->
    erlang:nif_error(undefined).

%% @private
gpio_loop(Subscriptions) ->
    receive
        {'$call', {From, Ref}, {interrupt, Pin, Trigger, Target}} when is_pid(Target) ->
            Monitor = monitor(process, Target),
            Result =
                try
                    gpio:configure_interrupt(Pin, Trigger, Monitor)
                catch
                    error:badarg -> {error, badarg}
                end,
            Next =
                case Result of
                    ok ->
                        case lists:keyfind(Pin, 1, Subscriptions) of
                            {_, Old, _} -> demonitor(Old, [flush]);
                            false -> ok
                        end,
                        Rest = lists:keydelete(Pin, 1, Subscriptions),
                        case Trigger of
                            none ->
                                demonitor(Monitor, [flush]),
                                Rest;
                            _ ->
                                [{Pin, Monitor, Target} | Rest]
                        end;
                    _ ->
                        demonitor(Monitor, [flush]),
                        Subscriptions
                end,
            From ! {Ref, Result},
            gpio_loop(Next);
        {Monitor, Pin} when is_reference(Monitor) ->
            case lists:keyfind(Pin, 1, Subscriptions) of
                {Pin, Monitor, Target} -> Target ! {gpio_interrupt, Pin};
                _ -> ok
            end,
            gpio_loop(Subscriptions);
        {'DOWN', Monitor, process, _, _} ->
            case lists:keyfind(Monitor, 2, Subscriptions) of
                {Pin, _, _} -> gpio:configure_interrupt(Pin, none, Monitor);
                false -> ok
            end,
            gpio_loop(lists:keydelete(Monitor, 2, Subscriptions));
        {'$call', {Pid, Ref}, {close}} ->
            lists:foreach(
                fun({Pin, M, _}) -> gpio:configure_interrupt(Pin, none, M) end, Subscriptions
            ),
            unregister(gpio),
            Pid ! {Ref, ok}
    end.
