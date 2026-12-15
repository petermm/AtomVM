/*
 * This file is part of AtomVM.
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

/*
 * Plain-data entry points for the Rust Ephyra harness.
 *
 * AtomVM's headers expose many static inline functions, macros and internal
 * struct layouts. Rust should not mirror those; instead this shim includes
 * AtomVM's headers and forwards calls to the C implementation using only
 * pointers and scalar values.
 */

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "bitstring.h"
#include "intn.h"
#include "unicode.h"

void avm_shim_bitstring_copy_bits(
    uint8_t *dst, size_t bits_offset, const uint8_t *src, size_t bits_count)
{
    bitstring_copy_bits(dst, bits_offset, src, bits_count);
}

void avm_shim_bitstring_copy_bits_from(
    uint8_t *dst, const uint8_t *src, size_t src_offset, size_t bits_count)
{
    bitstring_copy_bits_from(dst, src, src_offset, bits_count);
}

void avm_shim_bitstring_copy_bits_incomplete_bytes(
    uint8_t *dst, size_t bits_offset, const uint8_t *src, size_t bits_count)
{
    bitstring_copy_bits_incomplete_bytes(dst, bits_offset, src, bits_count);
}

bool avm_shim_bitstring_extract_any_integer(const uint8_t *src, size_t offset, size_t n,
    int32_t bs_flags, uint64_t *out)
{
    union maybe_unsigned_int64 result;
    bool ok = bitstring_extract_any_integer(
        src, offset, (avm_int_t) n, (enum BitstringFlags) bs_flags, &result);
    if (ok) {
        *out = result.u;
    }
    return ok;
}

bool avm_shim_bitstring_insert_any_integer(
    uint8_t *dst, size_t offset, int64_t value, size_t n, int32_t bs_flags)
{
    return bitstring_insert_any_integer(
        dst, (avm_int_t) offset, (avm_int64_t) value, n, (enum BitstringFlags) bs_flags);
}

bool avm_shim_bitstring_utf8_encode(uint32_t c, uint8_t *buf, size_t *out_size)
{
    return bitstring_utf8_encode(c, buf, out_size);
}

bool avm_shim_bitstring_utf16_encode(
    uint32_t c, uint8_t *buf, int32_t bs_flags, size_t *out_size)
{
    return bitstring_utf16_encode(c, buf, (enum BitstringFlags) bs_flags, out_size);
}

bool avm_shim_bitstring_utf16_decode(const uint8_t *buf, size_t len, int32_t *c,
    size_t *out_size, int32_t bs_flags)
{
    return bitstring_utf16_decode(
        buf, len, c, out_size, (enum BitstringFlags) bs_flags);
}

bool avm_shim_bitstring_utf32_encode(uint32_t c, uint8_t *buf, int32_t bs_flags)
{
    return bitstring_utf32_encode(c, buf, (enum BitstringFlags) bs_flags);
}

bool avm_shim_bitstring_utf32_decode(
    const uint8_t *buf, size_t len, int32_t *c, int32_t bs_flags)
{
    return bitstring_utf32_decode(buf, len, c, (enum BitstringFlags) bs_flags);
}

int32_t avm_shim_unicode_utf8_decode(
    const uint8_t *buf, size_t len, uint32_t *c, size_t *out_size)
{
    return (int32_t) unicode_utf8_decode(buf, len, c, out_size);
}

bool avm_shim_unicode_is_valid_utf8_buf(const uint8_t *buf, size_t len)
{
    return unicode_is_valid_utf8_buf(buf, len);
}

size_t avm_shim_unicode_buf_utf8_len(const uint8_t *buf, size_t len)
{
    return unicode_buf_utf8_len(buf, len);
}

bool avm_shim_unicode_buf_is_ascii(const uint8_t *buf, size_t len)
{
    return unicode_buf_is_ascii(buf, len);
}

size_t avm_shim_unicode_latin1_buf_size_as_utf8(const uint8_t *buf, size_t len)
{
    return unicode_latin1_buf_size_as_utf8(buf, len);
}

int avm_shim_intn_cmpu(
    const uint32_t *a, size_t a_len, const uint32_t *b, size_t b_len)
{
    return intn_cmpu(a, a_len, b, b_len);
}

int avm_shim_intn_cmp(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign)
{
    return intn_cmp(
        a, a_len, (intn_integer_sign_t) a_sign, b, b_len, (intn_integer_sign_t) b_sign);
}

size_t avm_shim_intn_addu(const uint32_t *a, size_t a_len, const uint32_t *b, size_t b_len,
    uint32_t *out)
{
    return intn_addu(a, a_len, b, b_len, out);
}

size_t avm_shim_intn_add(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_add(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_subu(const uint32_t *a, size_t a_len, const uint32_t *b, size_t b_len,
    uint32_t *out)
{
    return intn_subu(a, a_len, b, b_len, out);
}

size_t avm_shim_intn_sub(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_sub(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

void avm_shim_intn_mulu(const uint32_t *a, size_t a_len, const uint32_t *b, size_t b_len,
    uint32_t *out)
{
    intn_mulu(a, a_len, b, b_len, out);
}

void avm_shim_intn_mul(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    intn_mul(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
}

size_t avm_shim_intn_divu(const uint32_t *a, size_t a_len, const uint32_t *b, size_t b_len,
    uint32_t *q_out, uint32_t *r_out, size_t *r_out_len)
{
    return intn_divu(a, a_len, b, b_len, q_out, r_out, r_out_len);
}

size_t avm_shim_intn_div(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *q_out, int32_t *q_sign,
    uint32_t *r_out, size_t *r_out_len)
{
    intn_integer_sign_t sign;
    size_t len = intn_div(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, q_out, &sign, r_out, r_out_len);
    *q_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_bor(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_bor(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_band(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_band(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_bxor(const uint32_t *a, size_t a_len, int32_t a_sign,
    const uint32_t *b, size_t b_len, int32_t b_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_bxor(a, a_len, (intn_integer_sign_t) a_sign, b, b_len,
        (intn_integer_sign_t) b_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_bnot(
    const uint32_t *a, size_t a_len, int32_t a_sign, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len
        = intn_bnot(a, a_len, (intn_integer_sign_t) a_sign, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_bsl(
    const uint32_t *a, size_t a_len, size_t n, uint32_t *out)
{
    return intn_bsl(a, a_len, n, out);
}

size_t avm_shim_intn_bsr(const uint32_t *a, size_t a_len, int32_t a_sign, size_t n,
    uint32_t *out)
{
    return intn_bsr(a, a_len, (intn_integer_sign_t) a_sign, n, out);
}

size_t avm_shim_intn_count_digits(const uint32_t *num, size_t num_len)
{
    return intn_count_digits(num, num_len);
}

double avm_shim_intn_to_double(const uint32_t *num, size_t num_len, int32_t sign)
{
    return intn_to_double(num, num_len, (intn_integer_sign_t) sign);
}

size_t avm_shim_intn_add_int64(int64_t a, int64_t b, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_add_int64(a, b, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

size_t avm_shim_intn_sub_int64(int64_t a, int64_t b, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    size_t len = intn_sub_int64(a, b, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

void avm_shim_intn_mul_int64(int64_t a, int64_t b, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    intn_mul_int64(a, b, out, &sign);
    *out_sign = (int32_t) sign;
}

int avm_shim_intn_from_integer_bytes(const uint8_t *in, size_t in_size, int32_t opts,
    uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    int len = intn_from_integer_bytes(
        in, in_size, (intn_from_integer_options_t) opts, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

int avm_shim_intn_to_integer_bytes(const uint32_t *in, size_t in_len, int32_t in_sign,
    int32_t opts, uint8_t *out, size_t out_len)
{
    return intn_to_integer_bytes(
        in, in_len, (intn_integer_sign_t) in_sign, (intn_from_integer_options_t) opts,
        out, out_len);
}

size_t avm_shim_intn_required_unsigned_integer_bytes(const uint32_t *in, size_t in_len)
{
    return intn_required_unsigned_integer_bytes(in, in_len);
}

int avm_shim_intn_parse(const char *buf, size_t buf_len, int base, uint32_t *out,
    int32_t *out_sign)
{
    intn_integer_sign_t sign;
    int len = intn_parse(buf, buf_len, base, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

int avm_shim_intn_to_string(const uint32_t *num, size_t len, int32_t sign, int base,
    char *buf, size_t buf_len)
{
    size_t string_len = 0;
    char *s = intn_to_string(num, len, (intn_integer_sign_t) sign, base, &string_len);
    if (s == NULL) {
        return -1;
    }
    int result;
    if (string_len + 1 > buf_len) {
        result = -2;
    } else {
        memcpy(buf, s, string_len);
        buf[string_len] = '\0';
        result = (int) string_len;
    }
    free(s);
    return result;
}
