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

/* Ephyra target corpus runner: input/output suite adapters over avm_shim.c.
 * Compiled on host (to produce expected outputs) and on target firmware
 * (to replay and compare). */
#include "avm_shim.c"

#define EPHYRA_PAD 4
#define EPHYRA_OUT_CAP 32768

typedef struct
{
    const uint8_t *p;
    const uint8_t *end;
} Reader;

typedef struct
{
    uint8_t *out;
    size_t cap;
    size_t pos;
} Writer;

static bool rd_raw(Reader *r, void *dst, size_t len)
{
    if (IS_NULL_PTR(r) || IS_NULL_PTR(dst) || (size_t) (r->end - r->p) < len) {
        return false;
    }
    memcpy(dst, r->p, len);
    r->p += len;
    return true;
}

static bool rd_u8(Reader *r, uint8_t *v)
{
    return rd_raw(r, v, 1);
}

static bool rd_u16(Reader *r, uint16_t *v)
{
    uint8_t b[2];
    if (!rd_raw(r, b, 2)) {
        return false;
    }
    *v = (uint16_t) ((uint16_t) b[0] | ((uint16_t) b[1] << 8));
    return true;
}

static bool rd_u32(Reader *r, uint32_t *v)
{
    uint8_t b[4];
    if (!rd_raw(r, b, 4)) {
        return false;
    }
    *v = (uint32_t) b[0] | ((uint32_t) b[1] << 8) | ((uint32_t) b[2] << 16)
        | ((uint32_t) b[3] << 24);
    return true;
}

static bool rd_i32(Reader *r, int32_t *v)
{
    uint32_t u;
    if (!rd_u32(r, &u)) {
        return false;
    }
    *v = (int32_t) u;
    return true;
}

static bool rd_u64(Reader *r, uint64_t *v)
{
    uint8_t b[8];
    if (!rd_raw(r, b, 8)) {
        return false;
    }
    uint64_t out = 0;
    for (int i = 0; i < 8; i++) {
        out |= (uint64_t) b[i] << (8 * i);
    }
    *v = out;
    return true;
}

static bool rd_i64(Reader *r, int64_t *v)
{
    uint64_t u;
    if (!rd_u64(r, &u)) {
        return false;
    }
    *v = (int64_t) u;
    return true;
}

static bool rd_bytes(Reader *r, const uint8_t **data, size_t *len)
{
    uint32_t n;
    if (!rd_u32(r, &n) || (size_t) (r->end - r->p) < (size_t) n) {
        return false;
    }
    *data = r->p;
    *len = n;
    r->p += n;
    return true;
}

static bool rd_u32_array(Reader *r, uint32_t *out, size_t cap, size_t *len)
{
    const uint8_t *data;
    size_t n;
    if (!rd_bytes(r, &data, &n) || (n % 4) != 0 || n / 4 > cap) {
        return false;
    }
    size_t count = n / 4;
    for (size_t i = 0; i < count; i++) {
        out[i] = (uint32_t) data[4 * i] | ((uint32_t) data[4 * i + 1] << 8)
            | ((uint32_t) data[4 * i + 2] << 16) | ((uint32_t) data[4 * i + 3] << 24);
    }
    *len = count;
    return true;
}

static bool wr_raw(Writer *w, const void *src, size_t len)
{
    if (IS_NULL_PTR(w) || len > w->cap - w->pos) {
        return false;
    }
    if (len != 0) {
        memcpy(w->out + w->pos, src, len);
    }
    w->pos += len;
    return true;
}

static uint64_t fnv1a_bytes(uint64_t h, const void *data, size_t len)
{
    const uint8_t *p = (const uint8_t *) data;
    for (size_t i = 0; i < len; i++) {
        h ^= p[i];
        h *= UINT64_C(1099511628211);
    }
    return h;
}

static uint64_t fnv1a_u64(uint64_t h, uint64_t v)
{
    uint8_t b[8];
    for (int i = 0; i < 8; i++) {
        b[i] = (uint8_t) (v >> (8 * i));
    }
    return fnv1a_bytes(h, b, 8);
}

static uint64_t fnv1a_init(void)
{
    return UINT64_C(14695981039346656037);
}

static bool wr_u8(Writer *w, uint8_t v)
{
    return wr_raw(w, &v, 1);
}

static bool wr_u32(Writer *w, uint32_t v)
{
    uint8_t b[4] = { (uint8_t) v, (uint8_t) (v >> 8), (uint8_t) (v >> 16), (uint8_t) (v >> 24) };
    return wr_raw(w, b, 4);
}

static bool wr_i32(Writer *w, int32_t v)
{
    return wr_u32(w, (uint32_t) v);
}

static bool wr_u64(Writer *w, uint64_t v)
{
    uint8_t b[8];
    for (int i = 0; i < 8; i++) {
        b[i] = (uint8_t) (v >> (8 * i));
    }
    return wr_raw(w, b, 8);
}

static bool wr_i64(Writer *w, int64_t v)
{
    return wr_u64(w, (uint64_t) v);
}

/* Canonical size_t: sentinel SIZE_MAX is always written as UINT64_MAX so
 * 32-bit target sentinels compare equal to 64-bit host sentinels. */
static bool wr_sizet(Writer *w, size_t v)
{
    return wr_u64(w, v == SIZE_MAX ? UINT64_MAX : (uint64_t) v);
}

static bool wr_u32_array(Writer *w, const uint32_t *arr, size_t len)
{
    for (size_t i = 0; i < len; i++) {
        if (!wr_u32(w, arr[i])) {
            return false;
        }
    }
    return true;
}

static bool wr_digits(Writer *w, const uint32_t *arr, size_t len)
{
    return wr_u64(w, (uint64_t) len) && wr_u32_array(w, arr, len);
}

/* ----------------------------------------------------------------------- */
/* bitstring                                                               */
/* ----------------------------------------------------------------------- */

static bool suite_bitstring_copy(Reader *r, Writer *w)
{
    uint8_t op;
    uint32_t offset, count;
    const uint8_t *src;
    const uint8_t *dst;
    size_t src_len, dst_len;
    if (!rd_u8(r, &op) || !rd_u32(r, &offset) || !rd_u32(r, &count)
        || !rd_bytes(r, &src, &src_len) || !rd_bytes(r, &dst, &dst_len)
        || dst_len + 2 * EPHYRA_PAD > 256) {
        return false;
    }
    uint8_t buf[256];
    memset(buf, 0x5A, sizeof(buf));
    memcpy(buf + EPHYRA_PAD, dst, dst_len);
    switch (op) {
        case 0:
            avm_shim_bitstring_copy_bits(buf + EPHYRA_PAD, offset, src, count);
            break;
        case 1:
            avm_shim_bitstring_copy_bits_from(buf + EPHYRA_PAD, src, offset, count);
            break;
        case 2:
            avm_shim_bitstring_copy_bits_incomplete_bytes(buf + EPHYRA_PAD, offset, src, count);
            break;
        default:
            return false;
    }
    return wr_raw(w, buf, EPHYRA_PAD + dst_len + EPHYRA_PAD);
}

static bool suite_bitstring_fields(Reader *r, Writer *w)
{
    uint8_t op;
    uint32_t offset, n;
    int64_t value;
    int32_t flags;
    const uint8_t *data;
    size_t data_len;
    if (!rd_u8(r, &op) || !rd_u32(r, &offset) || !rd_i64(r, &value) || !rd_u32(r, &n)
        || !rd_i32(r, &flags) || !rd_bytes(r, &data, &data_len)) {
        return false;
    }
    if (op == 0 || op == 2) {
        uint64_t out = UINT64_MAX;
        bool ok;
        if (op == 0) {
            ok = avm_shim_bitstring_extract_any_integer(data, offset, n, flags, &out);
        } else {
            ok = avm_shim_bitstring_extract_integer(data, data_len, offset, n, flags, &out);
        }
        return wr_u8(w, ok ? 1 : 0) && wr_u64(w, out);
    }
    if (data_len + 2 * EPHYRA_PAD > 256) {
        return false;
    }
    uint8_t buf[256];
    memset(buf, 0x5A, sizeof(buf));
    memcpy(buf + EPHYRA_PAD, data, data_len);
    bool ok;
    if (op == 1) {
        ok = avm_shim_bitstring_insert_any_integer(
            buf + EPHYRA_PAD, offset, value, n, flags);
    } else if (op == 3) {
        ok = avm_shim_bitstring_insert_integer(
            data, data_len, offset, value, n, flags, buf + EPHYRA_PAD);
    } else {
        return false;
    }
    return wr_u8(w, ok ? 1 : 0) && wr_raw(w, buf, EPHYRA_PAD + data_len + EPHYRA_PAD);
}

static bool suite_bitstring_utf_codepoint(Reader *r, Writer *w)
{
    uint8_t kind;
    uint32_t cp;
    int32_t flags;
    if (!rd_u8(r, &kind) || !rd_u32(r, &cp) || !rd_i32(r, &flags)) {
        return false;
    }
    if (kind == 0 || kind == 1) {
        uint8_t buf[8];
        memset(buf, 0xA5, sizeof(buf));
        size_t out_size = SIZE_MAX;
        bool ok = kind == 0 ? avm_shim_bitstring_utf8_encode(cp, buf, &out_size)
                            : avm_shim_bitstring_utf16_encode(cp, buf, flags, &out_size);
        size_t size_only = SIZE_MAX;
        bool ok2 = kind == 0 ? avm_shim_bitstring_utf8_encode(cp, NULL, &size_only)
                             : avm_shim_bitstring_utf16_encode(cp, NULL, flags, &size_only);
        size_t func_size = SIZE_MAX;
        bool ok3 = kind == 0 ? avm_shim_bitstring_utf8_size(cp, &func_size)
                             : avm_shim_bitstring_utf16_size(cp, &func_size);
        return wr_u8(w, ok ? 1 : 0) && wr_sizet(w, out_size) && wr_raw(w, buf, sizeof(buf))
            && wr_u8(w, ok2 ? 1 : 0) && wr_sizet(w, size_only) && wr_u8(w, ok3 ? 1 : 0)
            && wr_sizet(w, func_size);
    } else if (kind == 2) {
        uint8_t buf[8];
        memset(buf, 0xA5, sizeof(buf));
        bool ok = avm_shim_bitstring_utf32_encode(cp, buf, flags);
        return wr_u8(w, ok ? 1 : 0) && wr_raw(w, buf, sizeof(buf));
    }
    return false;
}

static bool suite_bitstring_utf_decode(Reader *r, Writer *w)
{
    uint8_t kind;
    int32_t flags;
    const uint8_t *data;
    size_t len;
    if (!rd_u8(r, &kind) || !rd_i32(r, &flags) || !rd_bytes(r, &data, &len)) {
        return false;
    }
    if (kind == 0) {
        int32_t c = -12345;
        size_t out_size = SIZE_MAX;
        bool ok = avm_shim_bitstring_utf16_decode(data, len, &c, &out_size, flags);
        return wr_u8(w, ok ? 1 : 0) && wr_i32(w, c) && wr_sizet(w, out_size);
    } else if (kind == 1) {
        int32_t c = INT32_MIN;
        bool ok = avm_shim_bitstring_utf32_decode(data, len, &c, flags);
        return wr_u8(w, ok ? 1 : 0) && wr_i32(w, c);
    }
    return false;
}

static bool suite_bitstring_insert_utf(Reader *r, Writer *w)
{
    uint8_t kind;
    uint32_t offset, cp;
    int32_t flags;
    const uint8_t *initial;
    size_t initial_len;
    if (!rd_u8(r, &kind) || !rd_u32(r, &offset) || !rd_u32(r, &cp) || !rd_i32(r, &flags)
        || !rd_bytes(r, &initial, &initial_len)
        || initial_len + 2 * EPHYRA_PAD > 256) {
        return false;
    }
    uint8_t buf[256];
    memset(buf, 0x5A, sizeof(buf));
    memcpy(buf + EPHYRA_PAD, initial, initial_len);
    size_t out_size = SIZE_MAX;
    bool ok;
    if (kind == 0) {
        ok = avm_shim_bitstring_insert_utf8(
            initial, initial_len, offset, cp, &out_size, buf + EPHYRA_PAD);
    } else if (kind == 1) {
        ok = avm_shim_bitstring_insert_utf16(
            initial, initial_len, offset, cp, flags, &out_size, buf + EPHYRA_PAD);
    } else if (kind == 2) {
        ok = avm_shim_bitstring_insert_utf32(
            initial, initial_len, offset, cp, flags, buf + EPHYRA_PAD);
    } else {
        return false;
    }
    return wr_u8(w, ok ? 1 : 0) && wr_sizet(w, out_size)
        && wr_raw(w, buf, EPHYRA_PAD + initial_len + EPHYRA_PAD);
}

static bool suite_bitstring_slice(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t data_len;
    uint32_t bit_len, offset, len_bits;
    if (!rd_bytes(r, &data, &data_len) || !rd_u32(r, &bit_len) || !rd_u32(r, &offset)
        || !rd_u32(r, &len_bits)) {
        return false;
    }
    uint8_t out[40];
    memset(out, 0xAA, sizeof(out));
    size_t out_size = SIZE_MAX;
    size_t out_bit_size = SIZE_MAX;
    bool ok = avm_shim_bitstring_slice(data, data_len, bit_len, offset, len_bits, out,
        sizeof(out), &out_size, &out_bit_size);
    if (ok && out_size > 0 && (len_bits % 8) != 0 && out_size <= sizeof(out)) {
        /* Trailing bits past the slice length are padding when shared. */
        uint8_t mask = (uint8_t) (0xFFu << (8 - (len_bits % 8)));
        out[out_size - 1] &= mask;
    }
    return wr_u8(w, ok ? 1 : 0) && wr_sizet(w, out_size) && wr_sizet(w, out_bit_size)
        && wr_raw(w, out, sizeof(out));
}

static bool suite_bitstring_float_fields(Reader *r, Writer *w)
{
    uint8_t kind;
    uint32_t width, offset;
    int32_t flags;
    uint64_t value_bits;
    const uint8_t *data;
    size_t data_len;
    if (!rd_u8(r, &kind) || !rd_u32(r, &width) || !rd_u32(r, &offset)
        || !rd_i32(r, &flags) || !rd_u64(r, &value_bits) || !rd_bytes(r, &data, &data_len)) {
        return false;
    }
    if (kind == 0) {
        double out = 123.25;
        bool ok = avm_shim_bitstring_extract_float(
            (int32_t) width, data, data_len, offset, (int32_t) width, flags, &out);
        uint64_t bits;
        memcpy(&bits, &out, sizeof(bits));
        return wr_u8(w, ok ? 1 : 0) && wr_u64(w, bits);
    } else if (kind == 1) {
        if (data_len + 2 * EPHYRA_PAD > 256) {
            return false;
        }
        double value;
        memcpy(&value, &value_bits, sizeof(value));
        uint8_t buf[256];
        memset(buf, 0x5A, sizeof(buf));
        memcpy(buf + EPHYRA_PAD, data, data_len);
        bool ok = avm_shim_bitstring_insert_float((int32_t) width, data, data_len, offset,
            value, flags, buf + EPHYRA_PAD);
        return wr_u8(w, ok ? 1 : 0)
            && wr_raw(w, buf, EPHYRA_PAD + data_len + EPHYRA_PAD);
    }
    return false;
}

static bool suite_bitstring_bigint_fields(Reader *r, Writer *w)
{
    uint8_t kind;
    uint32_t offset, n;
    int32_t flags, sign;
    uint32_t digits[32];
    size_t digits_len;
    const uint8_t *data;
    size_t data_len;
    if (!rd_u8(r, &kind) || !rd_u32(r, &offset) || !rd_u32(r, &n) || !rd_i32(r, &flags)
        || !rd_i32(r, &sign) || !rd_u32_array(r, digits, 32, &digits_len)
        || !rd_bytes(r, &data, &data_len)) {
        return false;
    }
    if (kind == 0) {
        if (data_len + 2 * EPHYRA_PAD > 256) {
            return false;
        }
        uint8_t buf[256];
        memset(buf, 0x5A, sizeof(buf));
        memcpy(buf + EPHYRA_PAD, data, data_len);
        bool ok = avm_shim_bitstring_insert_bigint(data, data_len, offset, digits, digits_len,
            sign, n, flags, buf + EPHYRA_PAD);
        return wr_u8(w, ok ? 1 : 0)
            && wr_raw(w, buf, EPHYRA_PAD + data_len + EPHYRA_PAD);
    } else if (kind == 1) {
        uint8_t out[33];
        memset(out, 0xAA, sizeof(out));
        size_t out_size = SIZE_MAX;
        bool ok = avm_shim_bitstring_extract_bigint_bytes(
            data, data_len, offset, n, flags, out, &out_size);
        return wr_u8(w, ok ? 1 : 0) && wr_sizet(w, out_size) && wr_raw(w, out, sizeof(out));
    }
    return false;
}

static bool suite_bitstring_match_utf(Reader *r, Writer *w)
{
    uint8_t kind;
    int32_t flags;
    uint32_t offset;
    const uint8_t *data;
    size_t len;
    if (!rd_u8(r, &kind) || !rd_i32(r, &flags) || !rd_u32(r, &offset)
        || !rd_bytes(r, &data, &len)) {
        return false;
    }
    if (kind == 0) {
        uint32_t cp = 0;
        size_t out_size = SIZE_MAX;
        bool ok = avm_shim_bitstring_match_utf8(data, len, offset, &cp, &out_size);
        return wr_u8(w, ok ? 1 : 0) && wr_u32(w, cp) && wr_sizet(w, out_size);
    } else if (kind == 1) {
        int32_t c = -12345;
        size_t out_size = SIZE_MAX;
        bool ok = avm_shim_bitstring_match_utf16(data, len, offset, &c, &out_size, flags);
        return wr_u8(w, ok ? 1 : 0) && wr_i32(w, c) && wr_sizet(w, out_size);
    } else if (kind == 2) {
        int32_t c = INT32_MIN;
        bool ok = avm_shim_bitstring_match_utf32(data, len, offset, &c, flags);
        return wr_u8(w, ok ? 1 : 0) && wr_i32(w, c);
    }
    return false;
}

static bool suite_bitstring_flags_opts(Reader *r, Writer *w)
{
    int32_t flags;
    if (!rd_i32(r, &flags)) {
        return false;
    }
    return wr_i32(w, avm_shim_bitstring_flags_to_intn_opts(flags));
}

/* ----------------------------------------------------------------------- */
/* unicode                                                                 */
/* ----------------------------------------------------------------------- */

static bool suite_unicode_codepoint(Reader *r, Writer *w)
{
    uint32_t cp;
    if (!rd_u32(r, &cp)) {
        return false;
    }
    return wr_u8(w, avm_shim_unicode_is_valid_codepoint(cp) ? 1 : 0);
}

static bool suite_unicode_utf8(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t len;
    if (!rd_bytes(r, &data, &len)) {
        return false;
    }
    bool valid = avm_shim_unicode_is_valid_utf8_buf(data, len);
    uint32_t cp = 0;
    size_t out_size = 0;
    int32_t raw = avm_shim_unicode_utf8_decode(data, len, &cp, &out_size);
    size_t utf8_len = avm_shim_unicode_buf_utf8_len(data, len);
    bool ascii = avm_shim_unicode_buf_is_ascii(data, len);
    size_t latin1_size = avm_shim_unicode_latin1_buf_size_as_utf8(data, len);
    return wr_u8(w, valid ? 1 : 0) && wr_i32(w, raw) && wr_u32(w, cp)
        && wr_u64(w, (uint64_t) out_size) && wr_u64(w, (uint64_t) utf8_len)
        && wr_u8(w, ascii ? 1 : 0) && wr_u64(w, (uint64_t) latin1_size);
}

/* ----------------------------------------------------------------------- */
/* atom                                                                    */
/* ----------------------------------------------------------------------- */

static bool suite_atom_string_to_c(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t len;
    uint32_t bufsize;
    if (!rd_bytes(r, &data, &len) || !rd_u32(r, &bufsize) || bufsize > 1024) {
        return false;
    }
    uint8_t out[1032];
    memset(out, 0xA5, sizeof(out));
    avm_shim_atom_string_to_c(data, len, (char *) out, bufsize);
    return wr_raw(w, out, (size_t) bufsize + 8);
}

static bool suite_atom_are_equals(Reader *r, Writer *w)
{
    const uint8_t *a;
    const uint8_t *b;
    size_t a_len, b_len;
    if (!rd_bytes(r, &a, &a_len) || !rd_bytes(r, &b, &b_len)) {
        return false;
    }
    return wr_i32(w, avm_shim_atom_are_equals(a, a_len, b, b_len));
}

static bool suite_atom_write_mfa(Reader *r, Writer *w)
{
    const uint8_t *module;
    const uint8_t *function;
    size_t module_len, function_len;
    uint32_t arity;
    if (!rd_bytes(r, &module, &module_len) || !rd_bytes(r, &function, &function_len)
        || !rd_u32(r, &arity)) {
        return false;
    }
    if (module_len + function_len + 14 > 600) {
        return false;
    }
    uint8_t out[600];
    memset(out, 0xA5, sizeof(out));
    avm_shim_atom_write_mfa((char *) out, sizeof(out), module, module_len, function,
        function_len, arity);
    size_t check_len = module_len + function_len + 16;
    if (check_len > sizeof(out)) {
        check_len = sizeof(out);
    }
    return wr_raw(w, out, check_len);
}

/* ----------------------------------------------------------------------- */
/* utils                                                                   */
/* ----------------------------------------------------------------------- */

static bool suite_utils_int_write(Reader *r, Writer *w)
{
    uint8_t kind;
    int64_t value;
    uint32_t base;
    if (!rd_u8(r, &kind) || !rd_i64(r, &value) || !rd_u32(r, &base)) {
        return false;
    }
    uint8_t out[80];
    memset(out, 0xAA, sizeof(out));
    size_t len;
    if (kind == 0) {
        len = avm_shim_int64_write_to_ascii_buf(value, base, (char *) out, sizeof(out));
    } else {
        return false;
    }
    return wr_sizet(w, len) && wr_raw(w, out, sizeof(out));
}

static bool suite_utils_int_parse(Reader *r, Writer *w)
{
    const uint8_t *buf;
    size_t len;
    uint32_t base;
    int32_t options;
    if (!rd_bytes(r, &buf, &len) || !rd_u32(r, &base) || !rd_i32(r, &options)) {
        return false;
    }
    int64_t value;
    const uint8_t init[8] = { 0xEF, 0xCD, 0xAB, 0x89, 0x67, 0x45, 0x23, 0x01 };
    memcpy(&value, init, sizeof(value));
    int32_t pos = avm_shim_int64_parse_ascii_buf(
        (const char *) buf, len, base, options, &value);
    return wr_i32(w, pos) && wr_i64(w, value);
}

static bool suite_utils_align(Reader *r, Writer *w)
{
    uint64_t n, align;
    if (!rd_u64(r, &n) || !rd_u64(r, &align)) {
        return false;
    }
    size_t ns = (size_t) n;
    size_t as = (size_t) align;
    size_t up = avm_shim_size_align_up(ns, as);
    size_t down = avm_shim_size_align_down(ns, as);
    bool pow2_ok = as != 0 && (as & (as - 1)) == 0;
    size_t up_pow2 = pow2_ok ? avm_shim_size_align_up_pow2(ns, as) : 0;
    return wr_u8(w, pow2_ok ? 1 : 0) && wr_u64(w, (uint64_t) up) && wr_u64(w, (uint64_t) down)
        && wr_u64(w, (uint64_t) up_pow2);
}

static bool suite_utils_shift(Reader *r, Writer *w)
{
    int64_t value;
    uint32_t shift;
    if (!rd_i64(r, &value) || !rd_u32(r, &shift)) {
        return false;
    }
    int32_t value32 = (int32_t) value;
    uint64_t u64_value = (uint64_t) value;
    uint32_t u32_value = (uint32_t) value32;
    uint64_t abs64 = avm_shim_int64_safe_unsigned_abs(value);
    uint32_t abs32 = avm_shim_int32_safe_unsigned_abs(value32);
    bool is_int32 = avm_shim_int64_is_int32(value);
    bool ov32_neg = avm_shim_uint32_does_overflow_int32(u32_value, true);
    bool ov32_pos = avm_shim_uint32_does_overflow_int32(u32_value, false);
    bool ov64_neg = avm_shim_uint64_does_overflow_int64(u64_value, true);
    bool ov64_pos = avm_shim_uint64_does_overflow_int64(u64_value, false);
    int32_t neg32 = avm_shim_int32_neg_unsigned(u32_value);
    int64_t neg64 = avm_shim_int64_neg_unsigned(u64_value);
    int32_t condneg32_f = avm_shim_int32_cond_neg_unsigned(u32_value, false);
    int32_t condneg32_t = avm_shim_int32_cond_neg_unsigned(u32_value, true);
    int64_t condneg64_f = avm_shim_int64_cond_neg_unsigned(u64_value, false);
    int64_t condneg64_t = avm_shim_int64_cond_neg_unsigned(u64_value, true);
    int64_t bsr64_safe = avm_shim_int64_bsr_safe(value, shift);
    int32_t bsr32_safe = avm_shim_int32_bsr_safe(value32, shift);
    bool has_bsr64 = shift < 64;
    int64_t bsr64 = has_bsr64 ? avm_shim_int64_bsr(value, shift) : 0;
    bool has_bsr32 = shift < 32;
    int32_t bsr32 = has_bsr32 ? avm_shim_int32_bsr(value32, shift) : 0;
    int64_t out64 = 0x1234;
    bool ov64 = avm_shim_int64_bsl_overflow(value, shift, &out64);
    int32_t out32 = 0x1234;
    bool ov32 = avm_shim_int32_bsl_overflow(value32, shift, &out32);
    return wr_u64(w, abs64) && wr_u32(w, abs32) && wr_u8(w, is_int32 ? 1 : 0)
        && wr_u8(w, ov32_neg ? 1 : 0) && wr_u8(w, ov32_pos ? 1 : 0)
        && wr_u8(w, ov64_neg ? 1 : 0) && wr_u8(w, ov64_pos ? 1 : 0)
        && wr_i32(w, neg32) && wr_i64(w, neg64) && wr_i32(w, condneg32_f)
        && wr_i32(w, condneg32_t) && wr_i64(w, condneg64_f) && wr_i64(w, condneg64_t)
        && wr_i64(w, bsr64_safe) && wr_i32(w, bsr32_safe) && wr_u8(w, has_bsr64 ? 1 : 0)
        && wr_i64(w, bsr64) && wr_u8(w, has_bsr32 ? 1 : 0) && wr_i32(w, bsr32)
        && wr_u8(w, ov64 ? 1 : 0) && wr_i64(w, out64) && wr_u8(w, ov32 ? 1 : 0)
        && wr_i32(w, out32);
}

/* ----------------------------------------------------------------------- */
/* intn                                                                    */
/* ----------------------------------------------------------------------- */

static bool read_binary_case(Reader *r, uint32_t *a, size_t *a_len, int32_t *a_sign,
    uint32_t *b, size_t *b_len, int32_t *b_sign)
{
    return rd_u32_array(r, a, 16, a_len) && rd_i32(r, a_sign)
        && rd_u32_array(r, b, 16, b_len) && rd_i32(r, b_sign);
}

static bool suite_intn_cmp(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign)) {
        return false;
    }
    int32_t cmpu = avm_shim_intn_cmpu(a, a_len, b, b_len);
    int32_t cmp = avm_shim_intn_cmp(a, a_len, a_sign, b, b_len, b_sign);
    return wr_i32(w, cmpu) && wr_i32(w, cmp);
}

static bool suite_intn_add(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign)) {
        return false;
    }
    size_t out_cap = (a_len > b_len ? a_len : b_len) + 1;
    if (out_cap > 32) {
        return false;
    }
    uint32_t addu[32], add[32];
    for (size_t i = 0; i < 32; i++) {
        addu[i] = 0xDEADBEEF;
        add[i] = 0xDEADBEEF;
    }
    size_t addu_len = avm_shim_intn_addu(a, a_len, b, b_len, addu);
    int32_t add_sign = 123;
    size_t add_len = avm_shim_intn_add(a, a_len, a_sign, b, b_len, b_sign, add, &add_sign);
    return wr_digits(w, addu, addu_len > out_cap ? out_cap : addu_len) && wr_digits(w, add, add_len > out_cap ? out_cap : add_len)
        && wr_i32(w, add_sign);
}

static bool suite_intn_sub(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign)) {
        return false;
    }
    size_t out_cap = (a_len > b_len ? a_len : b_len) + 1;
    if (out_cap > 32) {
        return false;
    }
    uint32_t subu[32], sub[32];
    for (size_t i = 0; i < 32; i++) {
        subu[i] = 0xDEADBEEF;
        sub[i] = 0xDEADBEEF;
    }
    bool have_subu = avm_shim_intn_cmpu(a, a_len, b, b_len) >= 0;
    size_t subu_len = 0;
    if (have_subu) {
        subu_len = avm_shim_intn_subu(a, a_len, b, b_len, subu);
    }
    int32_t sub_sign = 123;
    size_t sub_len = avm_shim_intn_sub(a, a_len, a_sign, b, b_len, b_sign, sub, &sub_sign);
    bool ok = wr_u8(w, have_subu ? 1 : 0);
    if (have_subu) {
        ok = ok && wr_digits(w, subu, subu_len > out_cap ? out_cap : subu_len);
    }
    return ok && wr_digits(w, sub, sub_len > out_cap ? out_cap : sub_len) && wr_i32(w, sub_sign);
}

static bool suite_intn_mul(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign)) {
        return false;
    }
    size_t out_cap = a_len + b_len;
    if (out_cap > 32) {
        return false;
    }
    uint32_t mulu[32], mul[32];
    for (size_t i = 0; i < 32; i++) {
        mulu[i] = 0xDEADBEEF;
        mul[i] = 0xDEADBEEF;
    }
    avm_shim_intn_mulu(a, a_len, b, b_len, mulu);
    int32_t mul_sign = 123;
    avm_shim_intn_mul(a, a_len, a_sign, b, b_len, b_sign, mul, &mul_sign);
    return wr_u32_array(w, mulu, out_cap) && wr_u32_array(w, mul, out_cap)
        && wr_i32(w, mul_sign);
}

static bool suite_intn_div(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign) || b_len == 0) {
        return false;
    }
    size_t q_cap = (a_len >= b_len ? a_len - b_len : 0) + 2;
    if (q_cap > 32 || b_len > 32) {
        return false;
    }
    uint32_t q[32], rem[32], q_only[32], qs[32], rs[32];
    for (size_t i = 0; i < 32; i++) {
        q[i] = q_only[i] = qs[i] = rs[i] = 0xDEADBEEF;
    }
    memset(rem, 0xEF, sizeof(rem));
    size_t r_len = SIZE_MAX;
    size_t q_len = avm_shim_intn_divu(a, a_len, b, b_len, q, rem, &r_len);
    size_t q_only_len = avm_shim_intn_divu(a, a_len, b, b_len, q_only, NULL, NULL);
    int32_t qs_sign = 123;
    size_t rs_len = SIZE_MAX;
    size_t qs_len = avm_shim_intn_div(a, a_len, a_sign, b, b_len, b_sign, qs, &qs_sign, rs, &rs_len);
    bool ok = wr_digits(w, q, q_len > q_cap ? q_cap : q_len)
        && wr_digits(w, rem, r_len > b_len ? b_len : r_len)
        && wr_digits(w, q_only, q_only_len > q_cap ? q_cap : q_only_len)
        && wr_digits(w, qs, qs_len > q_cap ? q_cap : qs_len) && wr_i32(w, qs_sign)
        && wr_digits(w, rs, rs_len > b_len ? b_len : rs_len);
    return ok;
}

static bool suite_intn_bitwise(Reader *r, Writer *w)
{
    uint32_t a[16], b[16];
    size_t a_len, b_len;
    int32_t a_sign, b_sign;
    if (!read_binary_case(r, a, &a_len, &a_sign, b, &b_len, &b_sign)) {
        return false;
    }
    size_t out_cap = (a_len > b_len ? a_len : b_len) + 1;
    if (out_cap > 32) {
        return false;
    }
    uint32_t out[32];
    int32_t sign;
    bool ok = true;
    for (int op = 0; op < 3 && ok; op++) {
        for (size_t i = 0; i < 32; i++) {
            out[i] = 0xDEADBEEF;
        }
        sign = 123;
        size_t len = op == 0 ? avm_shim_intn_bor(a, a_len, a_sign, b, b_len, b_sign, out, &sign)
                    : op == 1 ? avm_shim_intn_band(a, a_len, a_sign, b, b_len, b_sign, out, &sign)
                              : avm_shim_intn_bxor(a, a_len, a_sign, b, b_len, b_sign, out, &sign);
        ok = wr_digits(w, out, len > out_cap ? out_cap : len) && wr_i32(w, sign);
    }
    return ok;
}

static bool suite_intn_unary(Reader *r, Writer *w)
{
    uint32_t digits[16];
    size_t len;
    int32_t sign;
    uint32_t shift;
    if (!rd_u32_array(r, digits, 16, &len) || !rd_i32(r, &sign) || !rd_u32(r, &shift)) {
        return false;
    }
    size_t cap = len + 2;
    if (cap > 32) {
        return false;
    }
    uint32_t bnot_out[32];
    for (size_t i = 0; i < 32; i++) {
        bnot_out[i] = 0xDEADBEEF;
    }
    int32_t bnot_sign = 123;
    size_t bnot_len = avm_shim_intn_bnot(digits, len, sign, bnot_out, &bnot_sign);
    uint32_t bsl_out[16];
    for (size_t i = 0; i < 16; i++) {
        bsl_out[i] = 0xDEADBEEF;
    }
    size_t bsl_len = avm_shim_intn_bsl(digits, len, shift, bsl_out);
    uint32_t bsr_out[32];
    for (size_t i = 0; i < 32; i++) {
        bsr_out[i] = 0xDEADBEEF;
    }
    size_t bsr_len = avm_shim_intn_bsr(digits, len, sign, shift, bsr_out);
    return wr_digits(w, bnot_out, bnot_len > cap ? cap : bnot_len) && wr_i32(w, bnot_sign)
        && wr_u64(w, (uint64_t) bsl_len) && wr_u32_array(w, bsl_out, 16)
        && wr_digits(w, bsr_out, bsr_len > cap ? cap : bsr_len);
}

static bool suite_intn_count_double(Reader *r, Writer *w)
{
    uint32_t digits[16];
    size_t len;
    int32_t sign;
    if (!rd_u32_array(r, digits, 16, &len) || !rd_i32(r, &sign)) {
        return false;
    }
    size_t count1 = avm_shim_intn_count_digits(digits, len);
    uint32_t with_zero[17];
    for (size_t i = 0; i < len; i++) {
        with_zero[i] = digits[i];
    }
    with_zero[len] = 0;
    size_t count2 = avm_shim_intn_count_digits(with_zero, len + 1);
    double d = avm_shim_intn_to_double(digits, len, sign);
    uint64_t bits;
    memcpy(&bits, &d, sizeof(bits));
    return wr_u64(w, (uint64_t) count1) && wr_u64(w, (uint64_t) count2) && wr_u64(w, bits);
}

static bool suite_intn_from_bytes(Reader *r, Writer *w)
{
    const uint8_t *bytes;
    size_t len;
    uint32_t opts;
    if (!rd_bytes(r, &bytes, &len) || !rd_u32(r, &opts)) {
        return false;
    }
    uint32_t out[64];
    for (size_t i = 0; i < 64; i++) {
        out[i] = 0xDEADBEEF;
    }
    int32_t sign = 123;
    int32_t out_len = (int32_t) avm_shim_intn_from_integer_bytes(
        bytes, len, (int32_t) opts, out, &sign);
    bool ok = wr_i32(w, out_len) && wr_i32(w, sign);
    if (out_len > 0) {
        size_t n = (size_t) out_len;
        ok = ok && wr_u32_array(w, out, n > 64 ? 64 : n);
    }
    return ok;
}

static bool suite_intn_to_bytes(Reader *r, Writer *w)
{
    uint32_t digits[16];
    size_t len;
    int32_t sign;
    uint32_t opts, out_len;
    if (!rd_u32_array(r, digits, 16, &len) || !rd_i32(r, &sign) || !rd_u32(r, &opts)
        || !rd_u32(r, &out_len) || out_len > 128) {
        return false;
    }
    uint8_t out[128];
    memset(out, 0xB7, sizeof(out));
    int32_t result = avm_shim_intn_to_integer_bytes(
        digits, len, sign, (int32_t) opts, out, out_len);
    return wr_i32(w, result) && wr_raw(w, out, out_len);
}

static bool suite_intn_required_bytes(Reader *r, Writer *w)
{
    uint32_t digits[16];
    size_t len;
    int32_t sign;
    if (!rd_u32_array(r, digits, 16, &len) || !rd_i32(r, &sign)) {
        return false;
    }
    (void) sign;
    return wr_u64(w, (uint64_t) avm_shim_intn_required_unsigned_integer_bytes(digits, len));
}

static bool suite_intn_string(Reader *r, Writer *w)
{
    uint32_t digits[16];
    size_t len;
    int32_t sign;
    uint32_t base;
    if (!rd_u32_array(r, digits, 16, &len) || !rd_i32(r, &sign) || !rd_u32(r, &base)) {
        return false;
    }
    char buf[300];
    memset(buf, 0, sizeof(buf));
    int32_t slen = avm_shim_intn_to_string(digits, len, sign, (int32_t) base, buf, sizeof(buf));
    uint32_t parsed[64];
    for (size_t i = 0; i < 64; i++) {
        parsed[i] = 0xDEADBEEF;
    }
    int32_t parsed_sign = 123;
    int32_t parsed_len = -1;
    if (slen >= 0) {
        parsed_len = avm_shim_intn_parse(buf, (size_t) slen, (int32_t) base, parsed, &parsed_sign);
    }
    bool ok = wr_i32(w, slen);
    if (slen >= 0) {
        size_t n = (size_t) slen + 1;
        if (n > sizeof(buf)) {
            n = sizeof(buf);
        }
        ok = ok && wr_raw(w, buf, n);
    }
    ok = ok && wr_i32(w, parsed_len) && wr_i32(w, parsed_sign);
    if (parsed_len > 0) {
        size_t n = (size_t) parsed_len;
        ok = ok && wr_u32_array(w, parsed, n > 64 ? 64 : n);
    }
    return ok;
}

static bool suite_intn_from_double(Reader *r, Writer *w)
{
    uint64_t bits;
    if (!rd_u64(r, &bits)) {
        return false;
    }
    double value;
    memcpy(&value, &bits, sizeof(value));
    uint32_t out[20];
    for (size_t i = 0; i < 20; i++) {
        out[i] = 0xDEADBEEF;
    }
    int32_t sign = 123;
    int32_t len = (int32_t) avm_shim_intn_from_double(value, out, &sign);
    return wr_i32(w, len) && wr_i32(w, sign) && wr_u32_array(w, out, 20);
}

static bool suite_intn_value(Reader *r, Writer *w)
{
    int64_t value;
    if (!rd_i64(r, &value)) {
        return false;
    }
    uint32_t out4[4];
    for (size_t i = 0; i < 4; i++) {
        out4[i] = 0xDEADBEEF;
    }
    int32_t sign = 123;
    avm_shim_intn_from_int64(value, out4, &sign);
    bool ok = wr_u32_array(w, out4, 4) && wr_i32(w, sign);
    uint64_t magnitude = value < 0 ? ((uint64_t) (-(value + 1)) + 1) : (uint64_t) value;
    uint32_t normalized[2] = { (uint32_t) magnitude, (uint32_t) (magnitude >> 32) };
    size_t norm_len = normalized[1] != 0 ? 2 : (normalized[0] != 0 ? 1 : 0);
    int64_t to64 = avm_shim_intn_to_int64(out4, norm_len, sign);
    bool fits = avm_shim_intn_fits_int64(out4, norm_len, sign);
    ok = ok && wr_i64(w, to64) && wr_u8(w, fits ? 1 : 0);

    uint64_t unsigned_value = (uint64_t) value;
    uint32_t out4u[4];
    for (size_t i = 0; i < 4; i++) {
        out4u[i] = 0xDEADBEEF;
    }
    avm_shim_intn_from_uint64(unsigned_value, out4u);
    ok = ok && wr_u32_array(w, out4u, 4) && wr_u64(w, avm_shim_intn_to_uint64(out4u))
        && wr_u8(w, avm_shim_intn_is_uint64(out4u, 2) ? 1 : 0)
        && wr_u8(w, avm_shim_intn_is_uint64(out4u, 3) ? 1 : 0);
    uint32_t norm_u[2] = { (uint32_t) unsigned_value, (uint32_t) (unsigned_value >> 32) };
    size_t norm_u_len = norm_u[1] != 0 ? 2 : (norm_u[0] != 0 ? 1 : 0);
    ok = ok && wr_u8(w, avm_shim_intn_is_uint64(norm_u, norm_u_len) ? 1 : 0)
        && wr_u8(w, avm_shim_intn_fits_int64(norm_u, norm_u_len, 0) ? 1 : 0)
        && wr_u8(w, avm_shim_intn_fits_int64(norm_u, norm_u_len, 4) ? 1 : 0)
        && wr_i32(w, avm_shim_intn_negate_sign(0))
        && wr_i32(w, avm_shim_intn_negate_sign(4));
    uint32_t src[3] = { 0x11112222, 0x33334444, 0x55556666 };
    uint32_t copied[6];
    for (size_t i = 0; i < 6; i++) {
        copied[i] = 0xDEADBEEF;
    }
    avm_shim_intn_copy(src, 2, copied, 5);
    ok = ok && wr_u32_array(w, copied, 6);
    return ok;
}

static bool suite_intn_int64(Reader *r, Writer *w)
{
    int64_t a, b;
    if (!rd_i64(r, &a) || !rd_i64(r, &b)) {
        return false;
    }
    uint32_t add_out[32], sub_out[32], mul_out[4];
    for (size_t i = 0; i < 32; i++) {
        add_out[i] = 0xDEADBEEF;
        sub_out[i] = 0xDEADBEEF;
    }
    for (size_t i = 0; i < 4; i++) {
        mul_out[i] = 0xDEADBEEF;
    }
    int32_t add_sign = 123;
    size_t add_len = avm_shim_intn_add_int64(a, b, add_out, &add_sign);
    int32_t sub_sign = 123;
    size_t sub_len = avm_shim_intn_sub_int64(a, b, sub_out, &sub_sign);
    int32_t mul_sign = 123;
    avm_shim_intn_mul_int64(a, b, mul_out, &mul_sign);
    return wr_digits(w, add_out, add_len) && wr_i32(w, add_sign)
        && wr_digits(w, sub_out, sub_len) && wr_i32(w, sub_sign)
        && wr_u32_array(w, mul_out, 4) && wr_i32(w, mul_sign);
}

static bool suite_intn_required_digits(Reader *r, Writer *w)
{
    uint32_t size;
    if (!rd_u32(r, &size)) {
        return false;
    }
    return wr_u64(w,
        (uint64_t) avm_shim_intn_required_digits_for_unsigned_integer((size_t) size));
}

/* ----------------------------------------------------------------------- */
/* external term, term compare, avmpack, iff, valueshashtable, tempstack,   */
/* list, global atoms, atom table, module load, BIF registry               */
/* ----------------------------------------------------------------------- */

static bool suite_external_roundtrip(Reader *r, Writer *w)
{
    const uint8_t *desc;
    size_t desc_len;
    if (!rd_bytes(r, &desc, &desc_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_external_roundtrip(desc, desc_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_external_validate(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t len;
    if (!rd_bytes(r, &data, &len)) {
        return false;
    }
    size_t req_heap = SIZE_MAX;
    size_t req_stack = SIZE_MAX;
    size_t bytes_read = SIZE_MAX;
    bool valid = avm_shim_external_validate_raw(data, len, &req_heap, &req_stack, &bytes_read);
    bool wok = wr_u8(w, valid ? 1 : 0);
    if (valid) {
        wok = wok && wr_sizet(w, bytes_read);
    }
    return wok;
}

static bool suite_term_compare(Reader *r, Writer *w)
{
    const uint8_t *a;
    const uint8_t *b;
    size_t a_len, b_len;
    uint8_t exact;
    if (!rd_bytes(r, &a, &a_len) || !rd_bytes(r, &b, &b_len) || !rd_u8(r, &exact)) {
        return false;
    }
    void *glb = avm_shim_global_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    int32_t result = 0;
    bool ok = avm_shim_term_compare_desc(glb, a, a_len, b, b_len, exact != 0, &result);
    avm_shim_global_destroy(glb);
    return wr_u8(w, ok ? 1 : 0) && wr_i32(w, result);
}

static bool suite_avmpack(Reader *r, Writer *w)
{
    const uint8_t *pack;
    const uint8_t *query;
    size_t pack_len, query_len;
    uint32_t flag_mask, flag_value, capacity;
    if (!rd_bytes(r, &pack, &pack_len) || !rd_bytes(r, &query, &query_len)
        || !rd_u32(r, &flag_mask) || !rd_u32(r, &flag_value) || !rd_u32(r, &capacity)
        || capacity > 64) {
        return false;
    }
    uint32_t pack_size = (uint32_t) pack_len;
    bool is_valid = avm_shim_avmpack_is_valid(pack, pack_size);
    bool is_complete = avm_shim_avmpack_is_complete(pack, pack_len);
    uint32_t real_size = UINT32_MAX;
    bool compute_ok = avm_shim_avmpack_compute_size(pack, pack_size, &real_size);
    uint32_t off = UINT32_MAX, sz = UINT32_MAX;
    int32_t found_name = avm_shim_avmpack_find_by_name(pack, pack_size, query, query_len, &off, &sz);
    uint32_t off_flag = UINT32_MAX, sz_flag = UINT32_MAX, name_len = UINT32_MAX;
    char name_buf[512];
    memset(name_buf, 0, sizeof(name_buf));
    int32_t found_flag = avm_shim_avmpack_find_by_flag(pack, pack_size, flag_mask, flag_value,
        &off_flag, &sz_flag, name_buf, sizeof(name_buf), &name_len);
    uint32_t count = UINT32_MAX;
    uint32_t sec_off[64], sec_sz[64], flags_v[64], data_off[64], data_sz[64], name_lens[64];
    char names[4096];
    memset(names, 0, sizeof(names));
    bool fold_ok = avm_shim_avmpack_fold(pack, pack_size, capacity, &count, sec_off, sec_sz,
        flags_v, data_off, data_sz, name_lens, names, sizeof(names));
    bool ok = wr_u8(w, is_valid ? 1 : 0) && wr_u8(w, is_complete ? 1 : 0)
        && wr_u8(w, compute_ok ? 1 : 0) && wr_u32(w, real_size)
        && wr_i32(w, found_name) && wr_u32(w, off) && wr_u32(w, sz)
        && wr_i32(w, found_flag) && wr_u32(w, off_flag) && wr_u32(w, sz_flag)
        && wr_u32(w, name_len);
    if (ok && found_flag == 1 && name_len <= sizeof(name_buf)) {
        ok = wr_raw(w, name_buf, name_len);
    }
    ok = ok && wr_u8(w, fold_ok ? 1 : 0) && wr_u32(w, count);
    if (ok && fold_ok) {
        size_t name_pos = 0;
        for (uint32_t i = 0; i < count && i < capacity; i++) {
            if (name_lens[i] > sizeof(names) - name_pos) {
                return false;
            }
            ok = ok && wr_u32(w, sec_off[i]) && wr_u32(w, sec_sz[i]) && wr_u32(w, flags_v[i])
                && wr_u32(w, data_off[i]) && wr_u32(w, data_sz[i]) && wr_u32(w, name_lens[i])
                && wr_raw(w, names + name_pos, name_lens[i]);
            name_pos += name_lens[i];
            if (!ok) {
                break;
            }
        }
    }
    return ok;
}

static bool suite_iff(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t len;
    if (!rd_bytes(r, &data, &len)) {
        return false;
    }
    bool valid = avm_shim_iff_is_valid_beam(data, len);
    size_t offsets[12];
    size_t sizes[12];
    for (size_t i = 0; i < 12; i++) {
        offsets[i] = 0;
        sizes[i] = 0;
    }
    if (len >= 12 && memcmp(data, "FOR1", 4) == 0) {
        uint32_t iff_size = ((uint32_t) data[4] << 24) | ((uint32_t) data[5] << 16)
            | ((uint32_t) data[6] << 8) | (uint32_t) data[7];
        if (iff_size <= len) {
            (void) avm_shim_scan_iff(data, len, offsets, sizes);
        }
    }
    bool ok = wr_u8(w, valid ? 1 : 0);
    for (size_t i = 0; i < 12 && ok; i++) {
        ok = wr_sizet(w, offsets[i]) && wr_sizet(w, sizes[i]);
    }
    return ok;
}

static bool suite_valueshashtable(Reader *r, Writer *w)
{
    uint32_t default_value, op_count;
    if (!rd_u32(r, &default_value) || !rd_u32(r, &op_count) || op_count > 512) {
        return false;
    }
    void *table = avm_shim_valueshashtable_new();
    if (IS_NULL_PTR(table)) {
        return false;
    }
    bool ok = true;
    for (uint32_t i = 0; i < op_count && ok; i++) {
        uint8_t op;
        uint32_t key;
        if (!rd_u8(r, &op) || !rd_u32(r, &key)) {
            ok = false;
            break;
        }
        if (op == 0) {
            uint32_t value;
            if (!rd_u32(r, &value)) {
                ok = false;
                break;
            }
            int32_t res = avm_shim_valueshashtable_insert(table, (uintptr_t) key, (uintptr_t) value);
            ok = wr_i32(w, res);
        } else if (op == 1) {
            uintptr_t res = avm_shim_valueshashtable_get_value(
                table, (uintptr_t) key, (uintptr_t) default_value);
            ok = wr_u32(w, (uint32_t) res);
        } else if (op == 2) {
            int32_t res = avm_shim_valueshashtable_has_key(table, (uintptr_t) key);
            ok = wr_i32(w, res);
        } else {
            ok = false;
        }
    }
    avm_shim_valueshashtable_destroy(table);
    return ok;
}

static bool suite_tempstack(Reader *r, Writer *w)
{
    int64_t capacity;
    uint32_t op_count;
    if (!rd_i64(r, &capacity) || !rd_u32(r, &op_count) || op_count > 512) {
        return false;
    }
    void *stack = avm_shim_temp_stack_new(capacity);
    if (IS_NULL_PTR(stack)) {
        return false;
    }
    bool ok = wr_u8(w, avm_shim_temp_stack_is_empty(stack) ? 1 : 0);
    for (uint32_t i = 0; i < op_count && ok; i++) {
        uint8_t op;
        if (!rd_u8(r, &op)) {
            ok = false;
            break;
        }
        if (op == 0) {
            uint64_t value;
            if (!rd_u64(r, &value)) {
                ok = false;
                break;
            }
            // A TempStack stores term values; keep inputs within 32 bits so
            // host (64-bit term) and target (32-bit term) replay compare equal.
            value &= UINT64_C(0xFFFFFFFF);
            bool pushed = avm_shim_temp_stack_push(stack, value);
            ok = wr_u8(w, pushed ? 1 : 0)
                && wr_u8(w, avm_shim_temp_stack_is_empty(stack) ? 1 : 0);
        } else if (op == 1) {
            uint64_t value = avm_shim_temp_stack_pop(stack);
            ok = wr_u64(w, value)
                && wr_u8(w, avm_shim_temp_stack_is_empty(stack) ? 1 : 0);
        } else {
            ok = false;
        }
    }
    size_t drained = 0;
    while (ok && !avm_shim_temp_stack_is_empty(stack) && drained < 10000) {
        uint64_t value = avm_shim_temp_stack_pop(stack);
        ok = wr_u64(w, value) && wr_u8(w, avm_shim_temp_stack_is_empty(stack) ? 1 : 0);
        drained++;
    }
    ok = ok && wr_u8(w, avm_shim_temp_stack_is_empty(stack) ? 1 : 0);
    avm_shim_temp_stack_destroy(stack);
    return ok;
}

static bool write_list_snapshot(Writer *w, void *list, uint32_t capacity)
{
    uint64_t forward[130], backward[130];
    uint32_t forward_len = UINT32_MAX, backward_len = UINT32_MAX;
    bool is_empty = false;
    uint64_t first = UINT64_MAX, last = UINT64_MAX;
    bool ok = avm_shim_list_snapshot(list, forward, capacity, &forward_len, backward, capacity,
        &backward_len, &is_empty, &first, &last);
    if (!ok || !wr_u8(w, 1)) {
        return false;
    }
    uint64_t hf = fnv1a_init();
    for (uint32_t i = 0; i < forward_len; i++) {
        hf = fnv1a_u64(hf, forward[i]);
    }
    uint64_t hb = fnv1a_init();
    for (uint32_t i = 0; i < backward_len; i++) {
        hb = fnv1a_u64(hb, backward[i]);
    }
    return wr_u32(w, forward_len) && wr_u64(w, hf) && wr_u32(w, backward_len)
        && wr_u64(w, hb) && wr_u8(w, is_empty ? 1 : 0) && wr_u64(w, first)
        && wr_u64(w, last);
}

static bool suite_list(Reader *r, Writer *w)
{
    uint32_t node_count, op_count;
    if (!rd_u32(r, &node_count) || !rd_u32(r, &op_count) || node_count > 128 || op_count > 512) {
        return false;
    }
    void *list = avm_shim_list_new(node_count);
    if (IS_NULL_PTR(list)) {
        return false;
    }
    uint32_t capacity = (node_count + 1) > 1 ? node_count + 1 : 1;
    bool ok = write_list_snapshot(w, list, capacity);
    for (uint32_t i = 0; i < op_count && ok; i++) {
        uint8_t op;
        uint32_t a, b;
        if (!rd_u8(r, &op) || !rd_u32(r, &a) || !rd_u32(r, &b)) {
            ok = false;
            break;
        }
        bool applied = false;
        switch (op) {
            case 0:
                applied = avm_shim_list_prepend(list, a);
                break;
            case 1:
                applied = avm_shim_list_append(list, a);
                break;
            case 2:
                applied = avm_shim_list_remove(list, a);
                break;
            case 3:
                applied = avm_shim_list_insert_after(list, a, b);
                break;
            case 4:
                applied = avm_shim_list_insert_before(list, a, b);
                break;
            default:
                break;
        }
        ok = wr_u8(w, applied ? 1 : 0) && write_list_snapshot(w, list, capacity);
    }
    avm_shim_list_destroy(list);
    return ok;
}

static uint32_t normalize_global_atom_index(uint32_t dynamic_base, uint32_t index)
{
    if (index < (uint32_t) PLATFORM_ATOMS_BASE_INDEX) {
        return index;
    }
    return (uint32_t) PLATFORM_ATOMS_BASE_INDEX + (index - dynamic_base);
}

static bool suite_globalcontext_atoms(Reader *r, Writer *w)
{
    uint32_t insert_count, query_count;
    if (!rd_u32(r, &insert_count) || insert_count > 64) {
        return false;
    }
    void *glb = avm_shim_global_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    // Platform default atoms differ in number across targets. Insert one
    // sentinel atom to discover the dynamic atom base and normalize dynamic
    // indices relative to it, while keeping core default atoms (e.g. true,
    // false, undefined) verbatim.
    static const char sentinel[] = "ephyra_target_atom_base_sentinel_v1";
    uint32_t dynamic_base = UINT32_MAX;
    if (!avm_shim_global_insert_atom(glb, (const uint8_t *) sentinel,
            strlen(sentinel), true, &dynamic_base)) {
        avm_shim_global_destroy(glb);
        return false;
    }
    bool ok = true;
    for (int rep = 0; rep < 2 && ok; rep++) {
        uint32_t index = UINT32_MAX;
        const char *absent = "definitely_not_present_xyz";
        bool found = avm_shim_global_existing_atom(glb, (const uint8_t *) absent,
            strlen(absent), &index);
        ok = wr_u8(w, found ? 1 : 0) && wr_u32(w, index);
    }
    for (uint32_t i = 0; i < insert_count && ok; i++) {
        uint8_t copy;
        const uint8_t *bytes;
        size_t len;
        if (!rd_u8(r, &copy) || !rd_bytes(r, &bytes, &len)) {
            ok = false;
            break;
        }
        uint32_t index = UINT32_MAX;
        bool inserted = avm_shim_global_insert_atom(glb, bytes, len, copy != 0, &index);
        int32_t eq = avm_shim_global_is_atom_equal(glb, index, bytes, len);
        uint32_t index2 = UINT32_MAX;
        bool existing = avm_shim_global_existing_atom(glb, bytes, len, &index2);
        uint32_t norm_index = inserted
            ? normalize_global_atom_index(dynamic_base, index)
            : UINT32_MAX;
        uint32_t norm_index2 = existing
            ? normalize_global_atom_index(dynamic_base, index2)
            : UINT32_MAX;
        ok = wr_u8(w, inserted ? 1 : 0) && wr_u32(w, norm_index) && wr_i32(w, eq)
            && wr_u8(w, existing ? 1 : 0) && wr_u32(w, norm_index2);
    }
    if (!rd_u32(r, &query_count) || query_count > 64) {
        ok = false;
    }
    for (uint32_t i = 0; i < query_count && ok; i++) {
        const uint8_t *bytes;
        size_t len;
        if (!rd_bytes(r, &bytes, &len)) {
            ok = false;
            break;
        }
        uint32_t index = UINT32_MAX;
        bool existing = avm_shim_global_existing_atom(glb, bytes, len, &index);
        uint32_t norm_index = existing
            ? normalize_global_atom_index(dynamic_base, index)
            : UINT32_MAX;
        ok = wr_u8(w, existing ? 1 : 0) && wr_u32(w, norm_index);
    }
    avm_shim_global_destroy(glb);
    return ok;
}

static bool suite_atom_table(Reader *r, Writer *w)
{
    uint32_t atom_count;
    uint8_t copy;
    if (!rd_u32(r, &atom_count) || atom_count > 24 || !rd_u8(r, &copy)) {
        return false;
    }
    void *table = avm_shim_atom_table_new();
    if (IS_NULL_PTR(table)) {
        return false;
    }
    int opts = copy ? 1 : 0;
    bool ok = true;
    const uint8_t *atom_bytes[24];
    size_t atom_lens[24];
    for (uint32_t i = 0; i < atom_count && ok; i++) {
        if (!rd_bytes(r, &atom_bytes[i], &atom_lens[i])) {
            ok = false;
            break;
        }
        uint32_t index = UINT32_MAX;
        int32_t res = avm_shim_atom_table_ensure_atom(
            table, atom_bytes[i], atom_lens[i], opts, &index);
        ok = wr_i32(w, res) && wr_u32(w, index)
            && wr_sizet(w, avm_shim_atom_table_count(table));
    }
    if (ok) {
        uint32_t count = (uint32_t) avm_shim_atom_table_count(table);
        for (uint32_t i = 0; i < atom_count && ok; i++) {
            uint32_t index = UINT32_MAX;
            int32_t res = avm_shim_atom_table_ensure_atom(
                table, atom_bytes[i], atom_lens[i], 2, &index);
            ok = wr_i32(w, res) && wr_u32(w, index)
                && wr_sizet(w, avm_shim_atom_table_count(table));
        }
        const uint8_t missing[7] = { 0xFE, 0xFD, 0xFC, 0xFB, 0xFA, 0xF9, 0xF8 };
        uint32_t missing_idx = UINT32_MAX;
        ok = ok && wr_i32(w,
            avm_shim_atom_table_ensure_atom(table, missing, sizeof(missing), 2, &missing_idx));
        for (uint32_t i = 0; i < count && ok; i++) {
            for (uint32_t j = 0; j < count && ok; j++) {
                ok = wr_i32(w, avm_shim_atom_table_cmp(table, i, j));
            }
        }
        if (count > 0) {
            ok = ok && wr_i32(w, avm_shim_atom_table_cmp(table, count, 0))
                && wr_i32(w, avm_shim_atom_table_cmp(table, 0, count))
                && wr_i32(w, avm_shim_atom_table_cmp(table, count, count));
        }
        uint8_t *buf = malloc(4096);
        if (IS_NULL_PTR(buf)) {
            avm_shim_atom_table_destroy(table);
            return false;
        }
        for (uint32_t i = 0; i < count + 1 && ok; i++) {
            size_t out_len = SIZE_MAX;
            bool got = avm_shim_atom_table_get_atom_string(table, i, buf, 4096, &out_len);
            ok = wr_u8(w, got ? 1 : 0);
            if (got) {
                uint64_t h = fnv1a_bytes(fnv1a_init(), buf, out_len);
                ok = ok && wr_sizet(w, out_len) && wr_u64(w, h);
            }
        }
        if (ok) {
            ok = wr_u8(w, avm_shim_atom_table_get_atom_string(table, count, buf, 0, &(size_t){0}) ? 1 : 0);
        }
        for (uint32_t i = 0; i < count && ok; i++) {
            size_t out_len = SIZE_MAX;
            bool got = avm_shim_atom_table_get_ptr_and_len(table, i, buf, 4096, &out_len);
            ok = wr_u8(w, got ? 1 : 0);
            if (got) {
                uint64_t h = fnv1a_bytes(fnv1a_init(), buf, out_len);
                ok = ok && wr_sizet(w, out_len) && wr_u64(w, h);
            }
        }
        if (ok) {
            ok = wr_u8(w, avm_shim_atom_table_get_ptr_and_len(table, count, buf, 0, &(size_t){0}) ? 1 : 0);
        }
        for (uint32_t i = 0; i < count && ok; i++) {
            size_t out_len = 0;
            bool got = avm_shim_atom_table_get_atom_string(table, i, buf, 4096, &out_len);
            if (!got) {
                ok = false;
                break;
            }
            if (out_len > 255) {
                continue;
            }
            uint8_t atom_string[256];
            atom_string[0] = (uint8_t) out_len;
            if (out_len > 0) {
                memcpy(atom_string + 1, buf, out_len);
            }
            bool eq = avm_shim_atom_table_is_equal(table, i, atom_string);
            ok = wr_u8(w, eq ? 1 : 0);
            if (out_len < 255 && ok) {
                atom_string[0] = (uint8_t) (out_len + 1);
                memcpy(atom_string + 1, buf, out_len);
                atom_string[out_len + 1] = 0xAB;
                eq = avm_shim_atom_table_is_equal(table, i, atom_string);
                ok = wr_u8(w, eq ? 1 : 0);
            } else if (ok) {
                atom_string[1] = (uint8_t) (atom_string[1] ^ 0xFF);
                eq = avm_shim_atom_table_is_equal(table, i, atom_string);
                ok = wr_u8(w, eq ? 1 : 0);
            }
        }
        free(buf);
    }
    avm_shim_atom_table_destroy(table);
    return ok;
}

static bool suite_atom_table_batch(Reader *r, Writer *w)
{
    const uint8_t *encoded;
    size_t encoded_len;
    uint32_t atom_count;
    int32_t opts;
    if (!rd_bytes(r, &encoded, &encoded_len) || !rd_u32(r, &atom_count) || atom_count > 64
        || !rd_i32(r, &opts)) {
        return false;
    }
    void *table = avm_shim_atom_table_new();
    if (IS_NULL_PTR(table)) {
        return false;
    }
    uint32_t translate[64];
    bool ok = true;
    for (int round = 0; round < 2 && ok; round++) {
        for (uint32_t i = 0; i < 64; i++) {
            translate[i] = UINT32_MAX;
        }
        int32_t res = avm_shim_atom_table_ensure_atoms(
            table, encoded, atom_count, translate, opts);
        ok = wr_i32(w, res) && wr_u32(w, atom_count);
        for (uint32_t i = 0; i < atom_count && ok; i++) {
            ok = ok && wr_u32(w, translate[i]);
        }
        uint32_t count = (uint32_t) avm_shim_atom_table_count(table);
        ok = ok && wr_sizet(w, count);
        if (round == 0 && ok) {
            uint8_t *buf = malloc(4096);
            if (IS_NULL_PTR(buf)) {
                avm_shim_atom_table_destroy(table);
                return false;
            }
            for (uint32_t i = 0; i < count && ok; i++) {
                size_t len = SIZE_MAX;
                bool got = avm_shim_atom_table_get_atom_string(table, i, buf, 4096, &len);
                ok = wr_u8(w, got ? 1 : 0);
                if (got) {
                    uint64_t h = fnv1a_bytes(fnv1a_init(), buf, len);
                    ok = ok && wr_sizet(w, len) && wr_u64(w, h);
                }
            }
            free(buf);
        }
    }
    avm_shim_atom_table_destroy(table);
    return ok;
}

static bool suite_module_load(Reader *r, Writer *w)
{
    const uint8_t *beam;
    size_t beam_len;
    if (!rd_bytes(r, &beam, &beam_len)) {
        return false;
    }
    void *glb = avm_shim_global_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    uint8_t *out = malloc(8192);
    if (IS_NULL_PTR(out)) {
        avm_shim_global_destroy(glb);
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_module_load(glb, beam, beam_len, out, 8192, &out_len);
    avm_shim_global_destroy(glb);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 8192) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_module_type(Reader *r, Writer *w)
{
    const uint8_t *beam;
    size_t beam_len;
    uint32_t indices_count;
    if (!rd_bytes(r, &beam, &beam_len) || !rd_u32(r, &indices_count)
        || indices_count > 64) {
        return false;
    }
    int32_t indices[64];
    for (uint32_t i = 0; i < indices_count; i++) {
        if (!rd_i32(r, &indices[i])) {
            return false;
        }
    }
    uint8_t *out = malloc(8192);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_module_type_run(
        beam, beam_len, indices, indices_count, out, 8192, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 8192) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_module_literal(Reader *r, Writer *w)
{
    const uint8_t *beam;
    size_t beam_len;
    uint32_t indices_count;
    if (!rd_bytes(r, &beam, &beam_len) || !rd_u32(r, &indices_count)
        || indices_count > 64) {
        return false;
    }
    int32_t indices[64];
    for (uint32_t i = 0; i < indices_count; i++) {
        if (!rd_i32(r, &indices[i])) {
            return false;
        }
    }
    uint8_t *out = malloc(8192);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_module_literal_run(
        beam, beam_len, indices, indices_count, out, 8192, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 8192) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_module_line(Reader *r, Writer *w)
{
    const uint8_t *beam;
    size_t beam_len;
    uint32_t offsets_count;
    if (!rd_bytes(r, &beam, &beam_len) || !rd_u32(r, &offsets_count)
        || offsets_count > 64) {
        return false;
    }
    uint32_t offsets[64];
    for (uint32_t i = 0; i < offsets_count; i++) {
        if (!rd_u32(r, &offsets[i])) {
            return false;
        }
    }
    uint8_t *out = malloc(8192);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_module_line_run(
        beam, beam_len, offsets, offsets_count, out, 8192, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 8192) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_external_safe(Reader *r, Writer *w)
{
    const uint8_t *body;
    size_t body_len;
    uint8_t safe;
    if (!rd_bytes(r, &body, &body_len) || !rd_u8(r, &safe)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_external_safe_run(body, body_len, safe != 0, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_external_binary_roots(Reader *r, Writer *w)
{
    const uint8_t *data;
    size_t data_len;
    const uint8_t *extra;
    size_t extra_len;
    uint32_t offset;
    if (!rd_bytes(r, &data, &data_len) || !rd_u32(r, &offset)
        || !rd_bytes(r, &extra, &extra_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_external_binary_roots_run(
        data, data_len, offset, extra, extra_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_external_to_binary(Reader *r, Writer *w)
{
    const uint8_t *desc;
    size_t desc_len;
    if (!rd_bytes(r, &desc, &desc_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_external_to_binary_run(desc, desc_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_external_const_literal(Reader *r, Writer *w)
{
    const uint8_t *literal;
    size_t literal_len;
    if (!rd_bytes(r, &literal, &literal_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_external_const_literal_run(
        literal, literal_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_gc(Reader *r, Writer *w)
{
    const uint8_t *input;
    size_t input_len;
    if (!rd_bytes(r, &input, &input_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_memory_gc_run(input, input_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_term_reuse(Reader *r, Writer *w)
{
    const uint8_t *input;
    size_t input_len;
    if (!rd_bytes(r, &input, &input_len)) {
        return false;
    }
    uint8_t *out = malloc(16384);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_term_reuse_binary_run(input, input_len, out, 16384, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 16384) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_map(Reader *r, Writer *w)
{
    const uint8_t *input;
    size_t input_len;
    if (!rd_bytes(r, &input, &input_len)) {
        return false;
    }
    uint8_t *out = malloc(32768);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_map_run(input, input_len, out, 32768, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 32768) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_mailbox(Reader *r, Writer *w)
{
    const uint8_t *input;
    size_t input_len;
    if (!rd_bytes(r, &input, &input_len)) {
        return false;
    }
    uint8_t *out = malloc(65536);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_mailbox_run(input, input_len, out, 65536, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 65536) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_scheduler_timeout(Reader *r, Writer *w)
{
    const uint8_t *input;
    size_t input_len;
    if (!rd_bytes(r, &input, &input_len)) {
        return false;
    }
    uint8_t *out = malloc(4096);
    if (IS_NULL_PTR(out)) {
        return false;
    }
    size_t out_len = SIZE_MAX;
    bool ok = avm_shim_scheduler_timeout_run(input, input_len, out, 4096, &out_len);
    bool wok = wr_u8(w, ok ? 1 : 0);
    if (ok && out_len <= 4096) {
        wok = wok && wr_sizet(w, out_len) && wr_raw(w, out, out_len);
    }
    free(out);
    return wok;
}

static bool suite_bif_registry(Reader *r, Writer *w)
{
    const uint8_t *name;
    size_t name_len;
    if (!rd_bytes(r, &name, &name_len)) {
        return false;
    }
    bool has = avm_shim_bif_registry_has(name, name_len);
    return wr_u8(w, has ? 1 : 0);
}

/* ----------------------------------------------------------------------- */
/* dispatch and corpus                                                     */
/* ----------------------------------------------------------------------- */

typedef struct
{
    const char *name;
    bool (*run)(Reader *r, Writer *w);
} Suite;

static bool suite_module_run(Reader *r, Writer *w)
{
    const uint8_t *beam;
    const uint8_t *other_beam;
    size_t beam_len, other_len;
    if (!rd_bytes(r, &beam, &beam_len) || !rd_bytes(r, &other_beam, &other_len)) {
        return false;
    }
    size_t out_len = 0;
    if (!avm_shim_module_run(
            beam, beam_len, other_beam, other_len, w->out + w->pos, w->cap - w->pos, &out_len)) {
        return false;
    }
    w->pos += out_len;
    return true;
}

static const Suite SUITES[] = {
    { "bitstring_copy", suite_bitstring_copy },
    { "bitstring_fields", suite_bitstring_fields },
    { "bitstring_utf_codepoint", suite_bitstring_utf_codepoint },
    { "bitstring_utf_decode", suite_bitstring_utf_decode },
    { "bitstring_insert_utf", suite_bitstring_insert_utf },
    { "bitstring_slice", suite_bitstring_slice },
    { "bitstring_float_fields", suite_bitstring_float_fields },
    { "bitstring_bigint_fields", suite_bitstring_bigint_fields },
    { "bitstring_match_utf", suite_bitstring_match_utf },
    { "bitstring_flags_opts", suite_bitstring_flags_opts },
    { "unicode_codepoint", suite_unicode_codepoint },
    { "unicode_utf8", suite_unicode_utf8 },
    { "atom_string_to_c", suite_atom_string_to_c },
    { "atom_are_equals", suite_atom_are_equals },
    { "atom_write_mfa", suite_atom_write_mfa },
    { "utils_int_write", suite_utils_int_write },
    { "utils_int_parse", suite_utils_int_parse },
    { "utils_align", suite_utils_align },
    { "utils_shift", suite_utils_shift },
    { "intn_cmp", suite_intn_cmp },
    { "intn_add", suite_intn_add },
    { "intn_sub", suite_intn_sub },
    { "intn_mul", suite_intn_mul },
    { "intn_div", suite_intn_div },
    { "intn_bitwise", suite_intn_bitwise },
    { "intn_unary", suite_intn_unary },
    { "intn_count_double", suite_intn_count_double },
    { "intn_from_bytes", suite_intn_from_bytes },
    { "intn_to_bytes", suite_intn_to_bytes },
    { "intn_required_bytes", suite_intn_required_bytes },
    { "intn_string", suite_intn_string },
    { "intn_from_double", suite_intn_from_double },
    { "intn_value", suite_intn_value },
    { "intn_int64", suite_intn_int64 },
    { "intn_required_digits", suite_intn_required_digits },
    { "external_roundtrip", suite_external_roundtrip },
    { "external_validate", suite_external_validate },
    { "term_compare", suite_term_compare },
    { "avmpack", suite_avmpack },
    { "iff", suite_iff },
    { "valueshashtable", suite_valueshashtable },
    { "tempstack", suite_tempstack },
    { "list", suite_list },
    { "globalcontext_atoms", suite_globalcontext_atoms },
    { "atom_table", suite_atom_table },
    { "atom_table_batch", suite_atom_table_batch },
    { "module_load", suite_module_load },
    { "module_type", suite_module_type },
    { "module_literal", suite_module_literal },
    { "module_line", suite_module_line },
    { "external_safe", suite_external_safe },
    { "external_binary_roots", suite_external_binary_roots },
    { "external_to_binary", suite_external_to_binary },
    { "external_const_literal", suite_external_const_literal },
    { "gc", suite_gc },
    { "term_reuse", suite_term_reuse },
    { "map", suite_map },
    { "mailbox", suite_mailbox },
    { "scheduler_timeout", suite_scheduler_timeout },
    { "bif_registry", suite_bif_registry },
    { "module_run", suite_module_run },
};

static bool find_suite(const char *name, size_t name_len, bool (**run)(Reader *, Writer *))
{
    for (size_t i = 0; i < sizeof(SUITES) / sizeof(SUITES[0]); i++) {
        if (strlen(SUITES[i].name) == name_len && memcmp(SUITES[i].name, name, name_len) == 0) {
            *run = SUITES[i].run;
            return true;
        }
    }
    return false;
}

static bool run_case(bool (*run)(Reader *, Writer *), const uint8_t *input, size_t input_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    Reader r = { .p = input, .end = input + input_len };
    Writer w = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = run(&r, &w);
    if (!ok || r.p != r.end) {
        return false;
    }
    *out_len = w.pos;
    return true;
}

#ifdef EPHYRA_HOST_MAIN
static uint8_t *read_file_bytes(const char *path, size_t *len_out)
{
    FILE *f = fopen(path, "rb");
    if (!f) {
        return NULL;
    }
    fseek(f, 0, SEEK_END);
    long size = ftell(f);
    fseek(f, 0, SEEK_SET);
    if (size < 0) {
        fclose(f);
        return NULL;
    }
    uint8_t *buf = malloc((size_t) size == 0 ? 1 : (size_t) size);
    if (!buf) {
        fclose(f);
        return NULL;
    }
    if (size > 0 && fread(buf, 1, (size_t) size, f) != (size_t) size) {
        free(buf);
        fclose(f);
        return NULL;
    }
    fclose(f);
    *len_out = (size_t) size;
    return buf;
}

static bool put_u32_file(FILE *f, uint32_t v)
{
    uint8_t b[4] = { (uint8_t) v, (uint8_t) (v >> 8), (uint8_t) (v >> 16), (uint8_t) (v >> 24) };
    return fwrite(b, 1, 4, f) == 4;
}

int main(int argc, char **argv)
{
    if (argc != 3) {
        fprintf(stderr, "usage: %s input.evi output.evc\n", argv[0]);
        return 2;
    }
    size_t in_len = 0;
    uint8_t *in = read_file_bytes(argv[1], &in_len);
    if (!in) {
        fprintf(stderr, "cannot read %s\n", argv[1]);
        return 2;
    }
    Reader r = { .p = in, .end = in + in_len };
    uint8_t magic[4];
    uint32_t suite_count;
    if (!rd_raw(&r, magic, 4) || memcmp(magic, "EVI1", 4) != 0 || !rd_u32(&r, &suite_count)) {
        fprintf(stderr, "bad EVI1 header\n");
        return 2;
    }
    FILE *out = fopen(argv[2], "wb");
    if (!out) {
        fprintf(stderr, "cannot write %s\n", argv[2]);
        return 2;
    }
    fwrite("EVC1", 1, 4, out);
    put_u32_file(out, suite_count);
    uint8_t *out_buf = malloc(EPHYRA_OUT_CAP);
    if (IS_NULL_PTR(out_buf)) {
        fclose(out);
        free(in);
        return 2;
    }
    unsigned total = 0, failed = 0;
    for (uint32_t s = 0; s < suite_count; s++) {
        uint16_t name_len;
        if (!rd_u16(&r, &name_len) || (size_t) (r.end - r.p) < name_len) {
            fprintf(stderr, "bad suite name\n");
            return 2;
        }
        const char *name = (const char *) r.p;
        r.p += name_len;
        bool (*run)(Reader *, Writer *) = NULL;
        bool known = find_suite(name, name_len, &run);
        if (!known) {
            fprintf(stderr, "unknown host suite %.*s\n", (int) name_len, name);
            return 2;
        }
        uint32_t case_count;
        if (!rd_u32(&r, &case_count)) {
            return 2;
        }
        uint8_t name_len_le[2] = { (uint8_t) name_len, (uint8_t) (name_len >> 8) };
        fwrite(name_len_le, 1, 2, out);
        fwrite(name, 1, name_len, out);
        put_u32_file(out, case_count);
        for (uint32_t c = 0; c < case_count; c++) {
            const uint8_t *input;
            size_t input_len;
            if (!rd_bytes(&r, &input, &input_len)) {
                fprintf(stderr, "bad case input %.*s/%u\n", (int) name_len, name, (unsigned) c);
                return 2;
            }
            size_t out_len = 0;
            bool ok = run_case(run, input, input_len, out_buf, EPHYRA_OUT_CAP, &out_len);
            if (!ok) {
                fprintf(stderr, "host runner failed %.*s/%u (input %u bytes)\n", (int) name_len,
                    name, (unsigned) c, (unsigned) input_len);
                failed++;
                out_len = 0;
            }
            put_u32_file(out, (uint32_t) input_len);
            fwrite(input, 1, input_len, out);
            put_u32_file(out, (uint32_t) out_len);
            if (out_len) {
                fwrite(out_buf, 1, out_len, out);
            }
            total++;
        }
    }
    fclose(out);
    free(out_buf);
    free(in);
    fprintf(stderr, "host generated %u cases, %u failed\n", total, failed);
    return failed == 0 ? 0 : 1;
}
#endif

/* Target-side replay of an EVC1 corpus with output checking. */
int ephyra_replay_corpus(const uint8_t *corpus, size_t corpus_len)
{
    Reader r = { .p = corpus, .end = corpus + corpus_len };
    uint8_t magic[4];
    uint32_t suite_count;
    if (!rd_raw(&r, magic, 4) || memcmp(magic, "EVC1", 4) != 0 || !rd_u32(&r, &suite_count)) {
        printf("EPHYRA_RESULT FAIL bad header\n");
        return -1;
    }
    uint8_t *out_buf = malloc(EPHYRA_OUT_CAP);
    if (IS_NULL_PTR(out_buf)) {
        printf("EPHYRA_RESULT FAIL out of memory\n");
        return -1;
    }
    unsigned total = 0, passed = 0, failed = 0;
    for (uint32_t s = 0; s < suite_count; s++) {
        uint16_t name_len;
        if (!rd_u16(&r, &name_len) || (size_t) (r.end - r.p) < name_len || name_len >= 64) {
            printf("EPHYRA_RESULT FAIL bad suite name\n");
            return -1;
        }
        char name[64];
        memcpy(name, r.p, name_len);
        name[name_len] = '\0';
        r.p += name_len;
        bool (*run)(Reader *, Writer *) = NULL;
        if (!find_suite(name, name_len, &run)) {
            printf("EPHYRA_RESULT FAIL unknown suite %s\n", name);
            return -1;
        }
        uint32_t case_count;
        if (!rd_u32(&r, &case_count)) {
            return -1;
        }
        unsigned suite_passed = 0;
        for (uint32_t c = 0; c < case_count; c++) {
            const uint8_t *input;
            const uint8_t *expected;
            size_t input_len, expected_len;
            if (!rd_bytes(&r, &input, &input_len) || !rd_bytes(&r, &expected, &expected_len)) {
                printf("EPHYRA_RESULT FAIL truncated %s/%u\n", name, (unsigned) c);
                return -1;
            }
            size_t out_len = 0;
            bool ok = run_case(run, input, input_len, out_buf, EPHYRA_OUT_CAP, &out_len);
            total++;
            if (!ok) {
                printf("EPHYRA FAIL %s/%u runner returned false (input %u bytes expected %u)\n",
                    name, (unsigned) c, (unsigned) input_len, (unsigned) expected_len);
                failed++;
                continue;
            }
            if (out_len != expected_len || memcmp(out_buf, expected, expected_len) != 0) {
                size_t first = 0;
                while (first < out_len && first < expected_len
                    && out_buf[first] == expected[first]) {
                    first++;
                }
                printf("EPHYRA FAIL %s/%u expected_len=%u actual_len=%u first_diff=%u\n", name,
                    (unsigned) c, (unsigned) expected_len, (unsigned) out_len, (unsigned) first);
                size_t start = first > 4 ? first - 4 : 0;
                printf("  expected:");
                for (size_t i = start; i < start + 12 && i < expected_len; i++) {
                    printf(" %02x", expected[i]);
                }
                printf("\n  actual:  ");
                for (size_t i = start; i < start + 12 && i < out_len; i++) {
                    printf(" %02x", out_buf[i]);
                }
                printf("\n");
                failed++;
            } else {
                suite_passed++;
                passed++;
            }
        }
        printf("EPHYRA suite %s: %u/%u passed\n", name, suite_passed, (unsigned) case_count);
    }
    printf("EPHYRA_RESULT %s total=%u passed=%u failed=%u\n", failed == 0 ? "PASS" : "FAIL",
        total, passed, failed);
    free(out_buf);
    return (int) failed;
}

#ifdef EPHYRA_REPLAY_MAIN
int main(int argc, char **argv)
{
    if (argc != 2) {
        fprintf(stderr, "usage: %s <corpus.evc>\n", argv[0]);
        return 2;
    }
    FILE *f = fopen(argv[1], "rb");
    if (!f) {
        perror("fopen");
        return 2;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        fclose(f);
        return 2;
    }
    long size = ftell(f);
    if (size < 0 || fseek(f, 0, SEEK_SET) != 0) {
        fclose(f);
        return 2;
    }
    uint8_t *buf = malloc((size_t) size == 0 ? 1 : (size_t) size);
    if (!buf) {
        fclose(f);
        return 2;
    }
    if (size > 0 && fread(buf, 1, (size_t) size, f) != (size_t) size) {
        free(buf);
        fclose(f);
        return 2;
    }
    fclose(f);
    int failed = ephyra_replay_corpus(buf, (size_t) size);
    free(buf);
    return failed == 0 ? 0 : 1;
}
#endif
