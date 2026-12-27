%
% This file is part of AtomVM.
%
% Copyright 2022 Paul Guyot <pguyot@kallisys.net>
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
%% @doc PICO-specific APIs
%%
%% This module contains functions that are specific to the PICO platform.
%% @end
%%-----------------------------------------------------------------------------
-module(pico).

-export([
    adc_read/1,
    adc_read_mv/1,
    adc_temperature/0,
    adc_vsys/0,
    adc_stream_start/2,
    adc_stream_read/2,
    adc_stream_stop/1,
    pwm_start/3,
    pwm_set_duty/2,
    pwm_set_frequency/2,
    pwm_stop/1,
    pwm_count_start/1,
    pwm_count_read/1,
    pwm_count_stop/1,
    watchdog_enable/1,
    watchdog_update/0,
    watchdog_disable/0,
    restart/0,
    deep_sleep/1,
    sleep_get_wakeup_cause/0,
    sleep_get_wakeup_pin/0,
    reset_reason/0,
    persistent_set_binary/1,
    persistent_get_binary/0,
    nvs_fetch_binary/2,
    nvs_get_binary/2, nvs_get_binary/3,
    nvs_put_binary/3,
    nvs_erase_key/2,
    nvs_erase_all/1,
    rtc_set_datetime/1,
    wifi_save_credentials/2,
    wifi_connect_saved/0,
    wifi_forget_credentials/0,
    wifi_set_power_management/1,
    wifi_get_power_management/0,
    cyw43_arch_gpio_get/1,
    cyw43_arch_gpio_put/2
]).

%% @doc Start hardware PWM. Requires AVM_RP2_PWM=ON. Returns error if the
%% channel is busy or the other channel needs a different frequency.
%% Invalid pins, unachievable frequency ranges and invalid duties raise badarg.
-spec pwm_start(non_neg_integer(), pos_integer(), 0..100) -> ok | error.
pwm_start(_Pin, _FrequencyHz, _DutyPercent) ->
    erlang:nif_error(undefined).

%% @doc Change the duty percentage. Returns error if the pin is not running.
-spec pwm_set_duty(non_neg_integer(), 0..100) -> ok | error.
pwm_set_duty(_Pin, _DutyPercent) ->
    erlang:nif_error(undefined).

%% @doc Change frequency while keeping the requested duty percentage.
%% Returns error for an inactive pin or a change affecting another output.
-spec pwm_set_frequency(non_neg_integer(), pos_integer()) -> ok | error.
pwm_set_frequency(_Pin, _FrequencyHz) ->
    erlang:nif_error(undefined).

%% @doc Release a PWM pin. Returns error if the pin is not running.
-spec pwm_stop(non_neg_integer()) -> ok | error.
pwm_stop(_Pin) ->
    erlang:nif_error(undefined).

%% @doc Start counting rising edges from zero on a PWM channel B (odd) GPIO.
%% Requires AVM_RP2_PWM=ON. Invalid pins raise badarg. Returns error if the
%% pin or either channel of its PWM slice is busy.
-spec pwm_count_start(non_neg_integer()) -> ok | error.
pwm_count_start(_Pin) ->
    erlang:nif_error(undefined).

%% @doc Read the counter without waiting or resetting it. The count wraps
%% from 65535 to zero. Returns error if the counter is not running.
-spec pwm_count_read(non_neg_integer()) -> 0..65535 | error.
pwm_count_read(_Pin) ->
    erlang:nif_error(undefined).

%% @doc Release the input pin and slice. Returns error if not counting.
-spec pwm_count_stop(non_neg_integer()) -> ok | error.
pwm_count_stop(_Pin) ->
    erlang:nif_error(undefined).

%% @doc Sample an analog GPIO once. Requires AVM_RP2_ADC=ON. Use GPIO
%% numbers, not ADC channels. Invalid pins raise badarg. All one-shot ADC
%% measurements raise busy while a stream owns the converter.
-spec adc_read(26..29 | 40..47) -> 0..4095.
adc_read(_Pin) ->
    erlang:nif_error(undefined).

%% @doc Estimate the GPIO voltage in millivolts assuming a 3.3 V reference.
-spec adc_read_mv(26..29 | 40..47) -> 0..3300.
adc_read_mv(Pin) ->
    (pico:adc_read(Pin) * 3300 + 2048) div 4096.

%% @doc Estimate the chip temperature in degrees Celsius, not ambient temperature.
-spec adc_temperature() -> float().
adc_temperature() ->
    erlang:nif_error(undefined).

%% @doc Estimate VSYS in millivolts using the Pico's 3:1 divider, or return
%% undefined if the board does not define a VSYS input.
-spec adc_vsys() -> non_neg_integer() | undefined.
adc_vsys() ->
    erlang:nif_error(undefined).

%% @doc Continuously sample one unused analog GPIO at RateHz using two DMA
%% channels. Requires AVM_RP2_ADC=ON. Invalid rates, non-ADC GPIOs and the
%% shared wireless VSYS pin raise badarg.
-spec adc_stream_start(26..29 | 40..47, 1000..500000) ->
    {ok, reference()} | {error, busy | no_dma}.
adc_stream_start(_Pin, _RateHz) ->
    erlang:nif_error(undefined).

%% @doc Read Count unsigned 12-bit samples as little-endian 16-bit words.
%% Returns wait without consuming samples if a full chunk isn't available.
%% Overflow discards the backlog and resumes at the next sample.
-spec adc_stream_read(reference(), 1..256) ->
    {ok, binary()} | wait | {error, closed | overflow}.
adc_stream_read(_Stream, _Count) ->
    erlang:nif_error(undefined).

%% @doc Stop sampling and release the GPIO and DMA channels. Idempotent.
%% Collecting the last reference also stops the stream.
-spec adc_stream_stop(reference()) -> ok.
adc_stream_stop(_Stream) ->
    erlang:nif_error(undefined).

%% @doc Arm the board-wide watchdog, or replace its timeout in milliseconds.
%% Valid ranges are 1..8388 on RP2040 and 1..16777 on RP2350. Other values
%% raise badarg. The timer pauses during debugger halts. If no process
%% feeds it in time, the board resets without VM cleanup.
-spec watchdog_enable(1..16777) -> ok.
watchdog_enable(_TimeoutMs) ->
    erlang:nif_error(undefined).

%% @doc Reload the watchdog timeout. Does not start a disabled watchdog.
-spec watchdog_update() -> ok.
watchdog_update() ->
    erlang:nif_error(undefined).

%% @doc Stop the hardware watchdog. Deep sleep and restart also stop it.
-spec watchdog_disable() -> ok.
watchdog_disable() ->
    erlang:nif_error(undefined).

%% @doc Shut down AtomVM and reboot the board. The next reset reason is software.
-spec restart() -> no_return().
restart() ->
    erlang:nif_error(undefined).

-type wake_source() :: 1..4294967295 | {gpio, non_neg_integer(), rising | falling | high | low}.

%% @doc Shut down the whole VM and boot the application again on wake.
%% Pass milliseconds, a GPIO trigger, or a nonempty list of either in any order.
%% For example, `pico:deep_sleep([5000, {gpio, 15, falling}, {gpio, 16, rising}])'
%% wakes on either edge or after five seconds, whichever happens first.
%% Use at most one timer (minimum 2000 ms on RP2040, 10 ms on RP2350) and
%% distinct bank 0 pins (up to 30 on RP2040, 4 on RP2350). Provide a stable
%% input level on each wake pin. All processes and connections are lost.
%% RP2040 uses dormant mode and reboots on wake; RP2350 uses Pstate.
%% RP2040 rounds the timer up to whole seconds and reports timer wake if
%% the deadline has passed by the time the clocks are restored.
%% Invalid arguments raise badarg before shutdown. If sleep entry fails after
%% shutdown, the board reboots without reporting a deep-sleep wake.
-spec deep_sleep(wake_source() | nonempty_list(wake_source())) -> no_return().
deep_sleep(_Wake) ->
    erlang:nif_error(undefined).

%% @doc Return the wake source for this boot, or undefined on ordinary boots.
-spec sleep_get_wakeup_cause() -> undefined | sleep_wakeup_timer | sleep_wakeup_gpio.
sleep_get_wakeup_cause() ->
    erlang:nif_error(undefined).

%% @doc Return the bank 0 GPIO number that woke the board, or undefined on
%% ordinary boots, timer wakes or when no unique pin can be identified.
%% On RP2040 with multiple pins, hold level triggers until the board wakes:
%% unlike edges, levels are not latched. Reading the pin does not clear it.
-spec sleep_get_wakeup_pin() -> undefined | non_neg_integer().
sleep_get_wakeup_pin() ->
    erlang:nif_error(undefined).

%% @doc Return the last reset reason. RP2040 reports brownouts as power_on.
-spec reset_reason() -> deep_sleep | power_on | external | watchdog | software | brownout | unknown.
reset_reason() ->
    erlang:nif_error(undefined).

%% @doc Replace the binary retained across deep sleep. The maximum size is
%% 4096 bytes. Larger binaries and non-binary values raise badarg.
%% RP2350 retains SRAM0 when NVS or the flash-backed JIT is enabled.
%% Other RP2350 builds retain only XIP SRAM.
-spec persistent_set_binary(binary()) -> ok.
persistent_set_binary(_Data) ->
    erlang:nif_error(undefined).

%% @doc Return a copy of the retained binary, or undefined if unset, corrupt,
%% or lost on a reset other than a deep-sleep wake. No flash is written.
-spec persistent_get_binary() -> binary() | undefined.
persistent_get_binary() ->
    erlang:nif_error(undefined).

%% @doc Read a binary from flash. Requires AVM_RP2_NVS=PLAINTEXT or OTP.
%% Namespace and key are atoms of at most 255 UTF-8 bytes each.
-spec nvs_fetch_binary(atom(), atom()) -> {ok, binary()} | {error, atom()}.
nvs_fetch_binary(_Namespace, _Key) ->
    erlang:nif_error(undefined).

%% @doc Return undefined for a missing key. Throw other storage errors.
-spec nvs_get_binary(atom(), atom()) -> binary() | undefined.
nvs_get_binary(Namespace, Key) ->
    case pico:nvs_fetch_binary(Namespace, Key) of
        {ok, Value} -> Value;
        {error, not_found} -> undefined;
        {error, Reason} -> throw(Reason)
    end.

%% @doc Return Default only if the key is missing.
-spec nvs_get_binary(atom(), atom(), binary()) -> binary().
nvs_get_binary(Namespace, Key, Default) when is_binary(Default) ->
    case nvs_get_binary(Namespace, Key) of
        undefined -> Default;
        Value -> Value
    end.

%% @doc Store or replace a binary. All entries share 980 bytes, including
%% namespace and key bytes and four bytes per entry. Intended for settings.
-spec nvs_put_binary(atom(), atom(), binary()) -> ok | {error, atom()}.
nvs_put_binary(_Namespace, _Key, _Value) ->
    erlang:nif_error(undefined).

%% @doc Remove a key if present. Older snapshots may remain in flash.
-spec nvs_erase_key(atom(), atom()) -> ok | {error, atom()}.
nvs_erase_key(_Namespace, _Key) ->
    erlang:nif_error(undefined).

%% @doc Remove all keys in one namespace, leaving other namespaces intact.
-spec nvs_erase_all(atom()) -> ok | {error, atom()}.
nvs_erase_all(_Namespace) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   Datetime `calendar:datetime()' to set rtc clock.
%% @doc     Set the datetime on the RTC.
%%          The datetime can be obtained through bif erlang:localtime()
%% @end
%%-----------------------------------------------------------------------------
-spec rtc_set_datetime(Datetime :: calendar:datetime()) -> ok.
rtc_set_datetime(_Datetime) ->
    erlang:nif_error(undefined).

%% @doc Save one station profile in NVS. Use open only for an open network.
%% PLAINTEXT builds store the password unencrypted. Saving does not connect.
-spec wifi_save_credentials(binary(), binary() | open) -> ok | {error, atom()}.
wifi_save_credentials(SSID, open) ->
    save_profile(SSID, <<>>);
wifi_save_credentials(SSID, Psk) when is_binary(Psk), byte_size(Psk) >= 8 ->
    save_profile(SSID, Psk);
wifi_save_credentials(_, _) ->
    {error, badarg}.

save_profile(SSID, Psk) ->
    case valid_profile(SSID, Psk) of
        true ->
            try
                pico:nvs_put_binary(network, wifi, <<(byte_size(SSID)), SSID/binary, Psk/binary>>)
            catch
                error:undef -> {error, not_supported}
            end;
        false ->
            {error, badarg}
    end.

valid_profile(SSID, Psk) ->
    is_binary(SSID) andalso byte_size(SSID) >= 1 andalso byte_size(SSID) =< 32 andalso
        (Psk =:= <<>> orelse (byte_size(Psk) >= 8 andalso byte_size(Psk) =< 63)) andalso
        binary:match(SSID, <<0>>) =:= nomatch andalso binary:match(Psk, <<0>>) =:= nomatch.

%% @doc Start the network server with the saved station profile and wait for DHCP.
-spec wifi_connect_saved() -> {ok, tuple()} | {error, term()}.
wifi_connect_saved() ->
    try pico:nvs_fetch_binary(network, wifi) of
        {ok, <<Len, SSID:Len/binary, Psk/binary>>} ->
            case valid_profile(SSID, Psk) of
                false -> {error, corrupt};
                true when Psk =:= <<>> -> network:wait_for_sta([{ssid, SSID}]);
                true -> network:wait_for_sta([{ssid, SSID}, {psk, fun() -> Psk end}])
            end;
        {ok, _} ->
            {error, corrupt};
        {error, _} = Error ->
            Error
    catch
        error:undef -> {error, not_supported}
    end.

%% @doc Remove the saved profile. Does not disconnect or securely erase flash.
-spec wifi_forget_credentials() -> ok | {error, atom()}.
wifi_forget_credentials() ->
    try
        pico:nvs_erase_key(network, wifi)
    catch
        error:undef -> {error, not_supported}
    end.

-type wifi_power_mode() :: none | aggressive | performance.

%% @doc Select a CYW43 station power profile. Performance is the SDK default.
%% Returns error if the station is inactive or the driver reports a failure.
-spec wifi_set_power_management(wifi_power_mode()) -> ok | error.
wifi_set_power_management(_Mode) ->
    erlang:nif_error(undefined).

%% @doc Read the current power mode from the station radio, or error if unavailable.
-spec wifi_get_power_management() -> wifi_power_mode() | error.
wifi_get_power_management() ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   GPIO pin to read
%% @returns the level of the GPIO pin
%% @doc     Read a GPIO of the CYW43.
%%          This function is only available on Pico-W.
%% @end
%%-----------------------------------------------------------------------------
-spec cyw43_arch_gpio_get(GPIO :: 0..2) -> 0..1.
cyw43_arch_gpio_get(_GPIO) ->
    erlang:nif_error(undefined).

%%-----------------------------------------------------------------------------
%% @param   GPIO pin to write
%% @param   Level value to write
%% @doc     Write a GPIO of the CYW43.
%%          This function is only available on Pico-W. It is typically used to
%%          drive the on-board LED.
%% @end
%%-----------------------------------------------------------------------------
-spec cyw43_arch_gpio_put(GPIO :: 0..2, Level :: 0..1) -> ok.
cyw43_arch_gpio_put(_GPIO, _Level) ->
    erlang:nif_error(undefined).
