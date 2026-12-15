/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Peter M <petermm@gmail.com>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include <assert.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "intn.h"

#define SENTINEL UINT32_C(0xDEADBEEF)

static void test_intn_divu_does_not_overflow_signed_shifts(void)
{
    // Single-limb divisor where a quotient limb multiplied by the divisor
    // exceeds INT_MAX (old `q[j] * v[0]` in divmnu16).
    static const intn_digit_t dividend1[] = { 0, UINT32_C(0xFFFEFFFF) };
    static const intn_digit_t divisor1[] = { UINT32_C(0xFFFF) };
    intn_digit_t q[3] = { SENTINEL, SENTINEL, SENTINEL };
    intn_digit_t r[2] = { SENTINEL, SENTINEL };
    size_t r_len = 0;
    size_t q_len = intn_divu(dividend1, 2, divisor1, 1, q, r, &r_len);
    assert(q_len == 2);
    assert(q[0] == UINT32_C(0xFFFEFFFE));
    assert(q[1] == UINT32_C(0x0000FFFF));
    assert(r_len == 1);
    assert(r[0] == UINT32_C(0xFFFE));

    // Divisor with its top 16-bit limb already normalized (s == 0) so the
    // remainder unnormalization used to shift a 16-bit limb left by 16 in a
    // signed `int`.
    static const intn_digit_t dividend2[] = { UINT32_C(0x1FFFFFFF), 1 };
    static const intn_digit_t divisor2[] = { UINT32_C(0x90000000) };
    q_len = intn_divu(dividend2, 2, divisor2, 1, q, r, &r_len);
    assert(q_len == 1);
    assert(q[0] == 1);
    assert(r_len == 1);
    assert(r[0] == UINT32_C(0x8FFFFFFF));
}

static void test_intn_subu_and_add_longer_non_normalized_subtrahend(void)
{
    // |a| >= |b|, but b has more (zero-padded) limbs than a. intn_subu used to
    // read past the end of a.
    static const intn_digit_t a[] = { 5 };
    static const intn_digit_t b[] = { 1, 0 };
    intn_digit_t out[3] = { SENTINEL, SENTINEL, SENTINEL };
    size_t len = intn_subu(a, 1, b, 2, out);
    assert(len == 2);
    assert(out[0] == 4);
    assert(out[1] == 0);

    intn_integer_sign_t sign;
    len = intn_add(
        a, 1, IntNPositiveInteger, b, 2, IntNNegativeInteger, out, &sign);
    assert(len == 2);
    assert(sign == IntNPositiveInteger);
    assert(out[0] == 4);
    assert(out[1] == 0);
}

static void test_intn_bnot_handles_magnitude_that_needs_an_extra_digit(void)
{
    // ~0xFFFFFFFF == -0x100000000
    static const intn_digit_t input1[] = { UINT32_C(0xFFFFFFFF) };
    intn_digit_t out[4] = { SENTINEL, SENTINEL, SENTINEL, SENTINEL };
    intn_integer_sign_t sign;
    size_t len = intn_bnot(input1, 1, IntNPositiveInteger, out, &sign);
    assert(len == 2);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 0);
    assert(out[1] == 1);
    assert(out[2] == SENTINEL);

    // ~0xFFFFFFFFFFFFFFFF == -0x10000000000000000
    static const intn_digit_t input2[] = { UINT32_C(0xFFFFFFFF), UINT32_C(0xFFFFFFFF) };
    len = intn_bnot(input2, 2, IntNPositiveInteger, out, &sign);
    assert(len == 3);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 0);
    assert(out[1] == 0);
    assert(out[2] == 1);
    assert(out[3] == SENTINEL);

    // ~(-0xFFFFFFFF) == 0xFFFFFFFE
    for (size_t i = 0; i < sizeof(out) / sizeof(out[0]); i++) {
        out[i] = SENTINEL;
    }
    len = intn_bnot(input1, 1, IntNNegativeInteger, out, &sign);
    assert(len == 1);
    assert(sign == IntNPositiveInteger);
    assert(out[0] == UINT32_C(0xFFFFFFFE));
    assert(out[1] == SENTINEL);
}

static void test_intn_bitwise_operations_keep_sign_extension_digit(void)
{
    static const intn_digit_t one[] = { 1 };
    static const intn_digit_t two[] = { 2 };
    static const intn_digit_t max_neg[] = { UINT32_C(0xFFFFFFFF) };
    static const intn_digit_t big_pos[] = { UINT32_C(0xFFFFFFFE) };
    intn_digit_t out[4] = { SENTINEL, SENTINEL, SENTINEL, SENTINEL };
    intn_integer_sign_t sign;

    // -0xFFFFFFFF & -2 == -0x100000000
    size_t len = intn_band(
        max_neg, 1, IntNNegativeInteger, two, 1, IntNNegativeInteger, out, &sign);
    assert(len == 2);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 0);
    assert(out[1] == 1);

    // -2 ^ 0xFFFFFFFE == -0x100000000
    len = intn_bxor(
        two, 1, IntNNegativeInteger, big_pos, 1, IntNPositiveInteger, out, &sign);
    assert(len == 2);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 0);
    assert(out[1] == 1);

    // -2 | 1 == -1
    len = intn_bor(
        two, 1, IntNNegativeInteger, one, 1, IntNPositiveInteger, out, &sign);
    assert(len == 1);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 1);
}

static void test_intn_shift_edges(void)
{
    static const intn_digit_t zero[] = { 0, 0 };
    static const intn_digit_t non_normalized[] = { 1, 0 };
    static const intn_digit_t all_ones[] = { UINT32_C(0xFFFFFFFF), UINT32_C(0xFFFFFFFF) };
    static const intn_digit_t large[] = {
        UINT32_C(933524798), UINT32_C(2147483647), UINT32_C(0xFFFFFFFF), UINT32_C(0xFFFFFFFF)
    };
    intn_digit_t out[INTN_BSL_MAX_RES_LEN + 1];

    // Zero input used to index num[counted_digits - 1] out of bounds.
    for (size_t i = 0; i < sizeof(out) / sizeof(out[0]); i++) {
        out[i] = SENTINEL;
    }
    size_t len = intn_bsl(zero, 2, 5, out);
    assert(len == 1);
    assert(out[0] == 0);
    assert(out[1] == SENTINEL);

    for (size_t i = 0; i < sizeof(out) / sizeof(out[0]); i++) {
        out[i] = SENTINEL;
    }
    len = intn_bsr(zero, 2, IntNPositiveInteger, 5, out);
    assert(len == 1);
    assert(out[0] == 0);
    assert(out[1] == SENTINEL);

    // Shift by a whole digit must ignore unused trailing zero limbs.
    for (size_t i = 0; i < sizeof(out) / sizeof(out[0]); i++) {
        out[i] = SENTINEL;
    }
    len = intn_bsl(non_normalized, 2, 32, out);
    assert(len == 2);
    assert(out[0] == 0);
    assert(out[1] == 1);
    assert(out[2] == SENTINEL);

    // -(2^64 - 1) >> 32 == -2^32, whose magnitude needs two digits.
    len = intn_bsr(all_ones, 2, IntNNegativeInteger, 32, out);
    assert(len == 2);
    assert(out[0] == 0);
    assert(out[1] == 1);

    // Larger input from the original property failure.
    len = intn_bsr(large, 4, IntNNegativeInteger, 64, out);
    assert(len == 3);
    assert(out[0] == 0);
    assert(out[1] == 0);
    assert(out[2] == 1);
}

static void test_intn_parse_int64_min(void)
{
    static const char input[] = "-9223372036854775808";
    intn_digit_t out[INTN_MAX_RES_LEN];
    intn_integer_sign_t sign;
    int len = intn_parse(input, strlen(input), 10, out, &sign);
    assert(len == 2);
    assert(sign == IntNNegativeInteger);
    assert(out[0] == 0);
    assert(out[1] == UINT32_C(0x80000000));
}

static void test_int64_parse_ascii_buf_edges(void)
{
    int64_t value = 0;

    // Sign-only input used to read one byte past the buffer in base 10.
    assert(int64_parse_ascii_buf("-", 1, 10, BufToInt64NoOptions, &value) == -1);
    assert(int64_parse_ascii_buf("+", 1, 10, BufToInt64NoOptions, &value) == -1);
    assert(int64_parse_ascii_buf("-", 1, 16, BufToInt64NoOptions, &value) == -1);
    assert(int64_parse_ascii_buf("-", 1, 8, BufToInt64NoOptions, &value) == -1);

    // A single invalid character after the maximum optimized digit count
    // must still be reported as a format error.
    static const char dec_invalid[] = "1000000000000000000x";
    assert(int64_parse_ascii_buf(dec_invalid, strlen(dec_invalid), 10, BufToInt64NoOptions, &value)
        == -1);
    static const char hex_invalid[] = "1000000000000000G";
    assert(int64_parse_ascii_buf(hex_invalid, strlen(hex_invalid), 16, BufToInt64NoOptions, &value)
        == -1);

    static const char max_dec[] = "9223372036854775807";
    assert(int64_parse_ascii_buf(max_dec, strlen(max_dec), 10, BufToInt64NoOptions, &value)
        == (int) strlen(max_dec));
    assert(value == INT64_MAX);

    static const char min_dec[] = "-9223372036854775808";
    assert(int64_parse_ascii_buf(min_dec, strlen(min_dec), 10, BufToInt64NoOptions, &value)
        == (int) strlen(min_dec));
    assert(value == INT64_MIN);

    static const char overflow_dec[] = "9223372036854775808";
    assert(int64_parse_ascii_buf(
               overflow_dec, strlen(overflow_dec), 10, BufToInt64NoOptions, &value)
        == 18);
    assert(value == INT64_C(922337203685477580));

    static const char dec_extra_digit[] = "10000000000000000000";
    assert(int64_parse_ascii_buf(
               dec_extra_digit, strlen(dec_extra_digit), 10, BufToInt64NoOptions, &value)
        == 19);
    assert(value == INT64_C(1000000000000000000));
}

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_intn_divu_does_not_overflow_signed_shifts();
    test_intn_subu_and_add_longer_non_normalized_subtrahend();
    test_intn_bnot_handles_magnitude_that_needs_an_extra_digit();
    test_intn_bitwise_operations_keep_sign_extension_digit();
    test_intn_shift_edges();
    test_intn_parse_int64_min();
    test_int64_parse_ascii_buf_edges();

    return EXIT_SUCCESS;
}
