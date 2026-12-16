%
% This file is part of AtomVM.
%
% Copyright 2026 Peter M <petermm@gmail.com>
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

-module(test_intn_regressions).

-export([start/0, id/1]).

start() ->
    ok = test_intn_division(),
    ok = test_intn_bnot(),
    ok = test_intn_bitwise(),
    ok = test_intn_shifts(),
    ok = test_intn_parse(),
    ok = test_float_to_bigint(),
    ok = test_utf32_decode(),
    ok = test_unaligned_bit_fields(),
    0.

test_intn_division() ->
    %% Large bigint dividend with a single 16-bit-limb divisor, exercising
    %% the single-limb division path and its remainder.
    Divisor = id(16#FFFF),
    Dividend = id((id(16#1FFFD) bsl id(64)) bor (id(16#FFFF0000) bsl id(32))),
    36893488143124070398 = id(id(Dividend) div Divisor),
    65534 = id(id(Dividend) rem Divisor),

    %% Divisor whose top 16-bit limb is already normalized (s == 0), forcing
    %% the remainder unnormalization path.
    Divisor2 = id(16#90000000),
    ExpectedQuotient = id(id(1) bsl id(70)),
    Dividend2 = id(id(ExpectedQuotient) * Divisor2 + id(16#8FFFFFFF)),
    ExpectedQuotient = id(id(Dividend2) div Divisor2),
    16#8FFFFFFF = id(id(Dividend2) rem Divisor2),
    ok.

test_intn_bnot() ->
    %% ~(2^64 - 1) == -2^64: the result needs one extra digit beyond the
    %% magnitude that previously truncated the carry.
    Max64 = id(16#FFFFFFFFFFFFFFFF),
    -16#10000000000000000 = id(bnot Max64),
    16#FFFFFFFFFFFFFFFE = id(bnot id(-Max64)),
    ok.

test_intn_bitwise() ->
    Max64 = id(16#FFFFFFFFFFFFFFFF),
    -16#10000000000000000 = id(id(-Max64) band id(-2)),
    -16#10000000000000000 = id(id(-2) bxor id(16#FFFFFFFFFFFFFFFE)),
    Min64 = id(-(id(1) bsl id(64))),
    -16#FFFFFFFFFFFFFFFF = id(id(Min64) bor id(1)),
    ok.

test_intn_shifts() ->
    %% -(2^64 - 1) >> 32 == -2^32 (negative arithmetic shift rounds down).
    Max64 = id(16#FFFFFFFFFFFFFFFF),
    -16#100000000 = id(id(-Max64) bsr id(32)),

    %% Larger negative value from the original property failure.
    Large = id(
        id(933524798) bor
            (id(2147483647) bsl id(32)) bor
            (id(16#FFFFFFFF) bsl id(64)) bor
            (id(16#FFFFFFFF) bsl id(96))
    ),
    Expected = id(-(id(1) bsl id(64))),
    Expected = id(id(-Large) bsr id(64)),

    %% Zero left shift beyond the integer width.
    0 = id(id(0) bsl id(300)),
    ok.

test_intn_parse() ->
    %% Sign-only and trailing-invalid inputs must be rejected cleanly.
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"-">>)) end),
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"+">>)) end),
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"-">>), id(16)) end),
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"-">>), id(8)) end),
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"1000000000000000000x">>)) end),
    ok = expect_badarg(fun() -> binary_to_integer(id(<<"1000000000000000G">>), id(16)) end),

    9223372036854775807 = binary_to_integer(id(<<"9223372036854775807">>)),
    -9223372036854775808 = binary_to_integer(id(<<"-9223372036854775808">>)),
    10000000000000000000 = binary_to_integer(id(<<"10000000000000000000">>)),

    %% A value whose int64 prefix is INT64_MIN but continues with another
    %% digit goes through intn_parse after the int64 fast path.
    -92233720368547758080 = binary_to_integer(id(<<"-92233720368547758080">>)),
    -16#80000000000000000 = binary_to_integer(id(<<"-80000000000000000">>), id(16)),
    ok.

test_float_to_bigint() ->
    Base = id(1.0e20),
    ExpectedBase = id(100000000000000000000),
    ExpectedBase = id(trunc(Base)),
    ExpectedBase = id(floor(Base)),
    ExpectedBase = id(ceil(Base)),
    ExpectedBase = id(round(Base)),
    NegExpectedBase = id(-ExpectedBase),
    NegExpectedBase = id(floor(id(-Base))),
    NegExpectedBase = id(ceil(id(-Base))),

    Large = id(id(Base) * id(4294967296.0) * id(4294967296.0)),
    ExpectedLarge = id(ExpectedBase * id(1 bsl 64)),
    ExpectedLarge = id(trunc(Large)),
    ExpectedLarge = id(floor(Large)),
    ExpectedLarge = id(ceil(Large)),
    ExpectedLarge = id(round(Large)),
    NegExpectedLarge = id(-ExpectedLarge),
    NegExpectedLarge = id(trunc(id(-Large))),
    ok.

test_utf32_decode() ->
    %% High-bit bytes used to trigger signed-shift overflow when rejected.
    ok = expect_badmatch(fun() -> decode_utf32_big(id(<<16#80, 0, 0, 0>>)) end),
    ok = expect_badmatch(fun() ->
        decode_utf32_big(id(<<16#F4, 16#FF, 16#FF, 16#FF>>))
    end),
    ok = expect_badmatch(fun() -> decode_utf32_little(id(<<0, 0, 0, 16#80>>)) end),
    ok = expect_badmatch(fun() ->
        decode_utf32_little(id(<<16#FF, 16#FF, 16#FF, 16#F4>>))
    end),
    NativeInvalid =
        case id(<<1:16/native>>) of
            <<1, 0>> -> id(<<0, 0, 0, 16#80>>);
            <<0, 1>> -> id(<<16#80, 0, 0, 0>>)
        end,
    ok = expect_badmatch(fun() -> decode_utf32_native(NativeInvalid) end),
    ok.

test_unaligned_bit_fields() ->
    B16 = id(<<16#AA, 16#12, 16#34, 16#55>>),
    <<16#AA:8, X16:16/big, _:8>> = B16,
    16#1234 = X16,
    B32 = id(<<16#A5, 0, 0, 0, 16#80>>),
    <<16#A5:8, X32:32/little>> = B32,
    16#80000000 = X32,
    V64 = id(16#0102030405060708),
    B64 = id(<<16#AA:8, V64:64/big>>),
    <<16#AA, 1, 2, 3, 4, 5, 6, 7, 8>> = B64,
    ok.

decode_utf32_big(Bin) ->
    <<Codepoint/utf32-big>> = Bin,
    Codepoint.

decode_utf32_little(Bin) ->
    <<Codepoint/utf32-little>> = Bin,
    Codepoint.

decode_utf32_native(Bin) ->
    <<Codepoint/utf32-native>> = Bin,
    Codepoint.

expect_badarg(Fun) ->
    try
        Result = Fun(),
        {unexpected_result, Result}
    catch
        error:badarg -> ok
    end.

expect_badmatch(Fun) ->
    try
        Result = Fun(),
        {unexpected_result, Result}
    catch
        error:{badmatch, _} -> ok
    end.

id(X) ->
    X.
