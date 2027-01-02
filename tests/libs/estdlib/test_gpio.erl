%
% This file is part of AtomVM.
%
% Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

-module(test_gpio).

-export([test/0, test_provider/0]).
-export([init/1, callback_mode/0, pin/3, terminate/3]).

test() ->
    case erlang:system_info(machine) == "ATOM" andalso atomvm:platform() of
        generic_unix ->
            ok = test_provider(),
            ok = test_missing_base_no_crash(),
            ok = test_set_pin_mode_error_propagates(),
            ok = test_roundtrip(),
            ok;
        pico ->
            ok = test_provider(),
            case whereis(gpio) of
                undefined ->
                    Driver = gpio:open(),
                    Driver ! {'$gen_call', bad_from, unknown},
                    Driver ! {'$gen_call', {not_a_pid, make_ref()}, unknown},
                    Driver = gpio:start(),
                    ok = gpio:stop(),
                    undefined = whereis(gpio),
                    ok = gpio:close(gpio:start());
                _ ->
                    ok
            end;
        Platform when Platform =:= esp32; Platform =:= stm32 ->
            test_provider();
        _ ->
            io:format("test_gpio: not supported on this platform, skipping~n"),
            ok
    end.

%% The same calls work on a state machine without opening a native GPIO driver.
test_provider() ->
    {ok, Pid} = gen_statem:start({local, test_panel}, ?MODULE, [], []),
    {error, input} = gpio:set_level(Pid, 3, high),
    ok = gpio:set_direction(test_panel, 3, output),
    ok = gpio:set_level(Pid, 3, 1),
    high = gpio:read(test_panel, 3),
    ok = gpio:set_level(test_panel, 3, low),
    low = gpio:read(Pid, 3),
    {error, bad_pin} = gpio:read(Pid, 4),
    ok = gen_statem:stop(Pid),
    {error, noproc} = gpio:read(test_panel, 3),
    {ok, Replacement} = gen_statem:start({local, test_panel}, ?MODULE, [], []),
    {error, noproc} = gpio:read(Pid, 3),
    low = gpio:read(test_panel, 3),
    ok = gen_statem:stop(Replacement),
    {error, calling_self} = gpio:read(self(), 3),
    Failed = spawn(fun() ->
        receive
            {'$gen_call', _, {read, 3}} -> exit({shutdown, bus_lost})
        end
    end),
    {error, {shutdown, bus_lost}} = gpio:read(Failed, 3),
    %% A provider's registration must never select the RP2 hardware NIFs.
    case whereis(gpio) of
        undefined ->
            {ok, Panel} = gen_statem:start({local, gpio}, ?MODULE, [], []),
            low = gpio:read(gpio, 3),
            {error, input} = gpio:set_level(Panel, 3, high),
            case erlang:function_exported(gpio, start, 0) of
                true ->
                    try gpio:start() of
                        _ -> error(provider_as_native_driver)
                    catch
                        error:name_conflict -> ok
                    end,
                    {error, name_conflict} = gpio:stop(),
                    low = gpio:read(Panel, 3);
                false ->
                    ok
            end,
            ok = gen_statem:stop(Panel);
        _ ->
            ok
    end.

callback_mode() -> state_functions.

init([]) -> {ok, pin, {input, low}}.

pin({call, From}, {set_direction, 3, Dir}, {_, Level}) ->
    {next_state, pin, {Dir, Level}, [{reply, From, ok}]};
pin({call, From}, {set_level, 3, _}, {input, _} = State) ->
    {next_state, pin, State, [{reply, From, {error, input}}]};
pin({call, From}, {set_level, 3, Value}, {output, _}) ->
    Level =
        case Value of
            1 -> high;
            0 -> low;
            Atom -> Atom
        end,
    {next_state, pin, {output, Level}, [{reply, From, ok}]};
pin({call, From}, {read, 3}, {_, Level} = State) ->
    {next_state, pin, State, [{reply, From, Level}]};
pin({call, From}, _, State) ->
    {next_state, pin, State, [{reply, From, {error, bad_pin}}]}.

terminate(_, _, _) -> ok.

%% A base that does not exist: every public function must return a clean error
%% tuple, never crash.
test_missing_base_no_crash() ->
    ok = gpio:set_sysfs_base("/tmp/atomvm_test_gpio_does_not_exist"),
    {error, _} = gpio:init(5),
    {error, _} = gpio:digital_read(5),
    {error, _} = gpio:digital_write(5, high),
    ok.

%% With a non-existent base, `init/1' fails to write <base>/export;
%% `set_pin_mode/2' must propagate that error rather than crash with a
%% `{badmatch, {error, _}}' on `ok = init(Pin)'.
test_set_pin_mode_error_propagates() ->
    ok = gpio:set_sysfs_base("/tmp/atomvm_test_gpio_does_not_exist"),
    {error, _} = gpio:set_pin_mode(5, output),
    ok.

%% Happy path against a fabricated sysfs tree.
test_roundtrip() ->
    Pin = 17,
    Base = "/tmp/atomvm_test_gpio_sysfs",
    ok = setup_fake_sysfs(Base, Pin),
    ok = gpio:set_sysfs_base(Base),
    ok = gpio:set_pin_mode(Pin, output),
    ok = gpio:digital_write(Pin, high),
    high = gpio:digital_read(Pin),
    ok = gpio:digital_write(Pin, low),
    low = gpio:digital_read(Pin),
    %% integer levels are accepted too
    ok = gpio:digital_write(Pin, 1),
    high = gpio:digital_read(Pin),
    ok = gpio:digital_write(Pin, 0),
    low = gpio:digital_read(Pin),
    ok.

%% Build <base>/{export,unexport} and <base>/gpio<Pin>/{direction,value} as
%% regular files so the driver can open them the way it would open the real
%% sysfs attributes.
setup_fake_sysfs(Base, Pin) ->
    _ = atomvm:posix_mkdir(Base, 8#755),
    ok = create_empty_file(Base ++ "/export"),
    ok = create_empty_file(Base ++ "/unexport"),
    PinDir = Base ++ "/gpio" ++ integer_to_list(Pin),
    _ = atomvm:posix_mkdir(PinDir, 8#755),
    ok = create_empty_file(PinDir ++ "/direction"),
    ok = create_empty_file(PinDir ++ "/value"),
    ok.

create_empty_file(Path) ->
    {ok, Fd} = atomvm:posix_open(Path, [o_wronly, o_creat, o_trunc], 8#644),
    ok = atomvm:posix_close(Fd),
    ok.
