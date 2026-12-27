%
% This file is part of AtomVM.
%
% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%

-module(test_gpio).
-export([start/0]).

start() ->
    ok = gpio:init(2),
    ok = gpio:set_drive_strength(2, 8),
    ok = gpio:set_slew_rate(2, fast),
    ok = gpio:set_pin_pull(2, up),
    ok = gpio:set_pin_mode(2, output_od),
    high = gpio:digital_read(2),
    ok = gpio:digital_write(2, low),
    low = gpio:digital_read(2),
    ok = gpio:digital_write(2, high),
    high = gpio:digital_read(2),
    % A released pin follows either pull. A push-pull high would not.
    ok = gpio:set_pin_pull(2, down),
    low = gpio:digital_read(2),
    ok = gpio:set_pin_mode(2, output),
    ok = gpio:digital_write(2, high),
    high = gpio:digital_read(2),
    ok = gpio:set_drive_strength(2, 4),
    ok = gpio:set_slew_rate(2, slow),
    gpio:deinit(2).
