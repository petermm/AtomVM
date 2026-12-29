/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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
#include <stdlib.h>
#include <string.h>

#include "bitstring.h"
#include "context.h"
#include "globalcontext.h"
#ifndef AVM_NO_JIT
#include "jit.h"
#include "module.h"
#endif
#include "memory.h"
#include "term.h"
#include "utils.h"

// A copy must touch exactly the destination bytes that hold the copied bits,
// and read exactly the source bytes that hold them. Both buffers are bracketed
// with guard bytes so an off-by-one byte is caught here rather than by a
// sanitizer on an unrelated allocation.
#define GUARD 0x5A

struct guarded
{
    uint8_t before[4];
    uint8_t data[16];
    uint8_t after[4];
};

static void guarded_init(struct guarded *g, uint8_t fill)
{
    memset(g->before, GUARD, sizeof(g->before));
    memset(g->data, fill, sizeof(g->data));
    memset(g->after, GUARD, sizeof(g->after));
}

static void guarded_check(const struct guarded *g)
{
    for (size_t i = 0; i < sizeof(g->before); i++) {
        assert(g->before[i] == GUARD);
    }
    for (size_t i = 0; i < sizeof(g->after); i++) {
        assert(g->after[i] == GUARD);
    }
}

// Reference implementation: copy bits_count bits from the start of src to
// bits_offset in dst, one bit at a time, touching nothing else.
static void reference_copy_bits(
    uint8_t *dst, size_t bits_offset, const uint8_t *src, size_t bits_count)
{
    for (size_t i = 0; i < bits_count; i++) {
        size_t dst_bit = bits_offset + i;
        uint8_t mask = (uint8_t) (1U << (7 - (dst_bit % 8)));
        if (src[i / 8] & (uint8_t) (1U << (7 - (i % 8)))) {
            dst[dst_bit / 8] |= mask;
        } else {
            dst[dst_bit / 8] &= (uint8_t) ~mask;
        }
    }
}

static void check_copy_bits(size_t bits_offset, size_t bits_count, uint8_t src_fill)
{
    struct guarded src;
    guarded_init(&src, src_fill);

    struct guarded got;
    struct guarded expected;
    // Two different fills, so a byte the copy must not touch differs from the
    // byte it would be overwritten with.
    guarded_init(&got, 0xC3);
    guarded_init(&expected, 0xC3);

    reference_copy_bits(expected.data, bits_offset, src.data, bits_count);
    bitstring_copy_bits(got.data, bits_offset, src.data, bits_count);

    // The bytes past the last copied bit must be untouched, and no guard byte
    // on either side of either buffer may have moved.
    assert(memcmp(got.data, expected.data, sizeof(got.data)) == 0);
    guarded_check(&got);
    guarded_check(&src);
}

void test_copy_bits_boundaries(void)
{
    // Exact byte boundaries at an unaligned destination: the last copied bit
    // completes the destination byte, so nothing past it may be read or written.
    check_copy_bits(1, 7, 0xFF);
    check_copy_bits(1, 7, 0x00);
    // The source is consumed to its last bit and must not be read past it.
    check_copy_bits(1, 8, 0xFF);
    check_copy_bits(1, 8, 0x00);
    // A zero-bit copy touches neither buffer.
    check_copy_bits(0, 0, 0xFF);
    check_copy_bits(1, 0, 0xFF);
    check_copy_bits(7, 0, 0xFF);

    // Sweep offsets and counts, aligned and unaligned, including whole bytes.
    for (size_t offset = 0; offset < 16; offset++) {
        for (size_t count = 0; count <= 64; count++) {
            check_copy_bits(offset, count, 0xFF);
            check_copy_bits(offset, count, 0x00);
            check_copy_bits(offset, count, 0xA5);
        }
    }
}

// Reference implementation: copy bits_count bits starting at bit src_offset of
// src to the start of dst, one bit at a time.
static void reference_copy_bits_from(
    uint8_t *dst, const uint8_t *src, size_t src_offset, size_t bits_count)
{
    for (size_t i = 0; i < bits_count; i++) {
        size_t src_bit = src_offset + i;
        if (src[src_bit / 8] & (uint8_t) (1U << (7 - (src_bit % 8)))) {
            dst[i / 8] |= (uint8_t) (1U << (7 - (i % 8)));
        }
    }
}

static void check_copy_bits_from(size_t src_offset, size_t bits_count, const uint8_t *pattern)
{
    struct guarded src;
    guarded_init(&src, 0);
    memcpy(src.data, pattern, sizeof(src.data));

    // bitstring_copy_bits_from requires a zeroed destination
    struct guarded got;
    struct guarded expected;
    guarded_init(&got, 0);
    guarded_init(&expected, 0);

    reference_copy_bits_from(expected.data, src.data, src_offset, bits_count);
    bitstring_copy_bits_from(got.data, src.data, src_offset, bits_count);

    assert(memcmp(got.data, expected.data, sizeof(got.data)) == 0);
    guarded_check(&got);
    guarded_check(&src);
}

void test_copy_bits_from_boundaries(void)
{
    static const uint8_t ones[16] = {
        0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
        0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF
    };
    // Distinct bytes, so a byte read from the wrong position shows
    static const uint8_t mixed[16] = {
        0x01, 0x23, 0x45, 0x67, 0x89, 0xAB, 0xCD, 0xEF,
        0xFE, 0xDC, 0xBA, 0x98, 0x76, 0x54, 0x32, 0x10
    };
    // Sweep offsets and counts, aligned and unaligned, including whole bytes,
    // up to the last bit of the source.
    for (size_t offset = 0; offset < 16; offset++) {
        for (size_t count = 0; offset + count <= 128 && count <= 72; count++) {
            check_copy_bits_from(offset, count, ones);
            check_copy_bits_from(offset, count, mixed);
        }
    }
}

// Copying into a destination sized to exactly the bits it holds, as a refc
// binary is: a byte of slack would hide a one-byte overrun.
void test_copy_bits_exact_allocation(void)
{
    for (size_t bits = 1; bits <= 24; bits++) {
        size_t bytes = (bits + 7) / 8;
        uint8_t *dst = calloc(bytes, 1);
        assert(dst != NULL);
        uint8_t src[4] = { 0xFF, 0xFF, 0xFF, 0xFF };
        // starting at bit 1 leaves the copy ending mid-byte or exactly on a
        // byte boundary depending on the count
        if (1 + bits <= bytes * 8) {
            bitstring_copy_bits(dst, 1, src, bits);
        }
        free(dst);
    }
}

void test_print_bitstring(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    // Reserve every term this function builds in one go: memory_ensure_free may
    // collect, and the terms below are plain C locals rather than roots, so a
    // second reservation would leave the earlier ones dangling.
    size_t heap_size = 3 * TERM_BOXED_SUB_BINARY_SIZE + 3 * term_binary_heap_size(1)
        + 2 * term_binary_heap_size(2) + term_binary_heap_size(0);
    assert(memory_ensure_free(ctx, heap_size) == MEMORY_GC_OK);

    // <<1:1>>: no complete byte, a single trailing bit
    term bin1 = term_create_empty_binary(1, &ctx->heap, glb);
    ((uint8_t *) term_binary_data(bin1))[0] = 0x80;
    term bits1 = term_alloc_sub_binary_bits(bin1, 0, 0, 1, &ctx->heap);
    char buf[64];
    int len = term_snprint(buf, sizeof(buf), bits1, glb);
    assert(len > 0);
    assert(strcmp(buf, "<<1:1>>") == 0);

    // <<255, 5:7>>: a complete byte followed by a partial one
    term bin2 = term_create_empty_binary(2, &ctx->heap, glb);
    ((uint8_t *) term_binary_data(bin2))[0] = 0xFF;
    ((uint8_t *) term_binary_data(bin2))[1] = (uint8_t) (5 << 1);
    term bits2 = term_alloc_sub_binary_bits(bin2, 0, 1, 7, &ctx->heap);
    len = term_snprint(buf, sizeof(buf), bits2, glb);
    assert(len == 11);
    assert(strcmp(buf, "<<255,5:7>>") == 0);
    assert(term_snprint(NULL, 0, bits2, glb) == len);
    memset(buf, 'x', sizeof(buf));
    assert(term_snprint(buf, 4, bits2, glb) == len);
    assert(strcmp(buf, "<<2") == 0);
    for (size_t i = 4; i < sizeof(buf); i++) {
        assert(buf[i] == 'x');
    }

    // a printable byte followed by trailing bits: OTP prints <<97,1:3>>, not
    // <<"a",1:3>>, so trailing bits defeat the printable-string form entirely
    term bin3 = term_create_empty_binary(2, &ctx->heap, glb);
    ((uint8_t *) term_binary_data(bin3))[0] = 'a';
    ((uint8_t *) term_binary_data(bin3))[1] = (uint8_t) (1 << 5);
    term bits3 = term_alloc_sub_binary_bits(bin3, 0, 1, 3, &ctx->heap);
    len = term_snprint(buf, sizeof(buf), bits3, glb);
    assert(len > 0);
    assert(strcmp(buf, "<<97,1:3>>") == 0);

    // a byte-aligned bitstring still prints as a plain binary, and a printable
    // one still prints as a quoted string
    term bin4 = term_create_empty_binary(1, &ctx->heap, glb);
    ((uint8_t *) term_binary_data(bin4))[0] = 0;
    len = term_snprint(buf, sizeof(buf), bin4, glb);
    assert(len > 0);
    assert(strcmp(buf, "<<0>>") == 0);

    term bin5 = term_create_empty_binary(1, &ctx->heap, glb);
    ((uint8_t *) term_binary_data(bin5))[0] = 42;
    len = term_snprint(buf, sizeof(buf), bin5, glb);
    assert(len > 0);
    assert(strcmp(buf, "<<\"*\">>") == 0);

    // the empty binary has no quoted form: OTP prints <<>>, not <<"">>
    term empty = term_create_empty_binary(0, &ctx->heap, glb);
    len = term_snprint(buf, sizeof(buf), empty, glb);
    assert(len > 0);
    assert(strcmp(buf, "<<>>") == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void check_slice_bits(term slice, const uint8_t *src, size_t offset, size_t len_bits)
{
    assert(term_bit_size(slice) == len_bits);
    uint8_t expected[256] = { 0 };
    reference_copy_bits_from(expected, src, offset, len_bits);
    uint8_t got[256] = { 0 };
    bitstring_copy_bits_from(got, (const uint8_t *) term_binary_data(slice), 0, len_bits);
    assert(memcmp(got, expected, sizeof(got)) == 0);
}

// A slice at a byte-aligned offset shares the source even when its length is
// not a whole number of bytes, under the same policy as a byte-aligned slice:
// copying would make every <<_:8, Rest/bits>> step copy the whole remainder.
void test_slice_shares_byte_aligned_bitstrings(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    const size_t size = 256;
    assert(memory_ensure_free(ctx, term_binary_heap_size(size)) == MEMORY_GC_OK);
    term bin = term_create_empty_binary(size, &ctx->heap, glb);
    assert(term_is_refc_binary(bin));
    uint8_t *data = (uint8_t *) term_binary_data(bin);
    for (size_t i = 0; i < size; i++) {
        data[i] = (uint8_t) (i * 37 + 11);
    }

    // Byte-aligned offset, trailing bits: a sub-binary of the source
    size_t heap_size = bitstring_slice_heap_size(bin, 8, 8 * 100 + 3);
    assert(heap_size == TERM_BOXED_SUB_BINARY_SIZE);
    assert(memory_ensure_free_with_roots(ctx, heap_size, 1, &bin, MEMORY_NO_SHRINK) == MEMORY_GC_OK);
    data = (uint8_t *) term_binary_data(bin);
    term *before = ctx->heap.heap_ptr;
    term slice = bitstring_slice(bin, 8, 8 * 100 + 3, &ctx->heap, glb);
    assert((size_t) (ctx->heap.heap_ptr - before) == heap_size);
    assert(term_is_sub_binary(slice));
    assert(term_get_sub_binary_ref(slice) == bin);
    assert(term_get_sub_binary_offset(slice) == 1);
    check_slice_bits(slice, data, 8, 8 * 100 + 3);

    // A byte-aligned slice of that slice still refers to the refc binary
    heap_size = bitstring_slice_heap_size(slice, 16, 8 * 50 + 3);
    assert(heap_size == TERM_BOXED_SUB_BINARY_SIZE);
    term roots[2] = { bin, slice };
    assert(memory_ensure_free_with_roots(ctx, heap_size, 2, roots, MEMORY_NO_SHRINK) == MEMORY_GC_OK);
    bin = roots[0];
    slice = roots[1];
    data = (uint8_t *) term_binary_data(bin);
    term nested = bitstring_slice(slice, 16, 8 * 50 + 3, &ctx->heap, glb);
    assert(term_is_sub_binary(nested));
    assert(term_get_sub_binary_ref(nested) == bin);
    assert(term_get_sub_binary_offset(nested) == 3);
    check_slice_bits(nested, data, 24, 8 * 50 + 3);

    // Below SUB_BINARY_MIN bytes, the bits are copied as for whole bytes
    heap_size = bitstring_slice_heap_size(bin, 8, 8 * (SUB_BINARY_MIN - 1) + 3);
    assert(memory_ensure_free_with_roots(ctx, heap_size, 1, &bin, MEMORY_NO_SHRINK) == MEMORY_GC_OK);
    data = (uint8_t *) term_binary_data(bin);
    before = ctx->heap.heap_ptr;
    term small = bitstring_slice(bin, 8, 8 * (SUB_BINARY_MIN - 1) + 3, &ctx->heap, glb);
    // the reservation is a worst case for a copy
    assert((size_t) (ctx->heap.heap_ptr - before) <= heap_size);
    assert(!term_is_sub_binary(small) || term_get_sub_binary_ref(small) != bin);
    check_slice_bits(small, data, 8, 8 * (SUB_BINARY_MIN - 1) + 3);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static int le_value_bit(const uint8_t *value, size_t nbytes, size_t k)
{
    if (k >= nbytes * 8) {
        return (value[nbytes - 1] >> 7) & 1;
    }
    return (value[k / 8] >> (k % 8)) & 1;
}

static int field_bit(const uint8_t *value, size_t nbytes, size_t n, size_t pos, bool little)
{
    if (!little) {
        return le_value_bit(value, nbytes, n - 1 - pos);
    }
    size_t whole = n / 8;
    size_t rem = n % 8;
    if (pos < whole * 8) {
        return le_value_bit(value, nbytes, (pos / 8) * 8 + (7 - pos % 8));
    }
    return le_value_bit(value, nbytes, whole * 8 + (rem - 1 - (pos - whole * 8)));
}

static void check_bigint(const uint8_t *value, size_t nbytes, size_t offset, size_t n, bool little)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    size_t size = (offset + n + 7) / 8;
    assert(memory_ensure_free(ctx, term_binary_heap_size(size)) == MEMORY_GC_OK);
    term bin = term_create_empty_binary(size, &ctx->heap, glb);
    assert(!term_is_invalid_term(bin));
    const uint8_t *data = (const uint8_t *) term_binary_data(bin);

    intn_digit_t digits[INTN_MAX_RES_LEN];
    intn_integer_sign_t sign;
    int count = intn_from_integer_bytes(value, nbytes, IntnLittleEndian | IntnSigned, digits, &sign);
    assert(count >= 0);

    enum BitstringFlags flags = little ? LittleEndianInteger : 0;
    assert(bitstring_insert_bigint(bin, offset, digits, (size_t) count, sign, n, flags));

    for (size_t bit = 0; bit < size * 8; bit++) {
        int expected = 0;
        if (bit >= offset && bit < offset + n) {
            expected = field_bit(value, nbytes, n, bit - offset, little);
        }
        assert(((data[bit / 8] >> (7 - bit % 8)) & 1) == expected);
    }

    if (n != 0) {
        assert(!bitstring_insert_bigint(bin, offset + 1, digits, (size_t) count, sign, size * 8 - offset, flags));
    }

    if (n <= INTN_MAX_UNSIGNED_BITS_SIZE) {
        for (int is_signed = 0; is_signed < 2; is_signed++) {
            uint8_t bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
            size_t bytes_size;
            enum BitstringFlags xflags = (enum BitstringFlags)(flags | (is_signed ? SignedInteger : 0));
            assert(bitstring_extract_bigint_bytes(bin, offset, n, xflags, bytes, &bytes_size));
            assert(bytes_size == (n + 7) / 8);

            intn_digit_t out[INTN_MAX_RES_LEN];
            intn_integer_sign_t out_sign;
            int out_count = intn_from_integer_bytes(bytes, bytes_size, bitstring_flags_to_intn_opts(xflags), out, &out_sign);
            assert(out_count >= 0);

            uint8_t expected[INTN_MAX_UNSIGNED_BITS_SIZE / 8 + 1] = { 0 };
            size_t expected_bytes = n / 8 + 1;
            for (size_t k = 0; k < n; k++) {
                if (le_value_bit(value, nbytes, k)) {
                    expected[k / 8] |= (uint8_t) (1 << (k % 8));
                }
            }
            if (is_signed && n != 0 && le_value_bit(value, nbytes, n - 1)) {
                for (size_t k = n; k < expected_bytes * 8; k++) {
                    expected[k / 8] |= (uint8_t) (1 << (k % 8));
                }
            }
            intn_digit_t expected_digits[INTN_MAX_RES_LEN];
            intn_integer_sign_t expected_sign;
            int expected_count = intn_from_integer_bytes(expected, expected_bytes,
                is_signed ? (IntnLittleEndian | IntnSigned) : IntnLittleEndian, expected_digits, &expected_sign);
            assert(expected_count >= 0);
            size_t c1 = intn_count_digits(out, (size_t) out_count);
            size_t c2 = intn_count_digits(expected_digits, (size_t) expected_count);
            assert(c1 == c2);
            if (c1 != 0) {
                assert(out_sign == expected_sign);
            }
            assert(memcmp(out, expected_digits, c1 * sizeof(intn_digit_t)) == 0);
        }
    } else {
        uint8_t bytes[INTN_MAX_UNSIGNED_BITS_SIZE / 8];
        size_t bytes_size;
        assert(!bitstring_extract_bigint_bytes(bin, offset, n, flags, bytes, &bytes_size));
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

void test_bigint_fields(void)
{
    static const struct
    {
        size_t len;
        uint8_t bytes[12];
    } patterns[] = {
        { 1, { 0x00 } },
        { 1, { 0x01 } },
        { 1, { 0xFF } }, // -1
        { 2, { 0xFF, 0x00 } }, // 255
        { 9, { 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF } }, // -1
        { 10, { 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x00 } }, // 2^72 - 1
        { 10, { 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x40, 0x00 } }, // 2^70
        { 10, { 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xC0, 0xFF } }, // -2^70
        { 12, { 0x39, 0x30, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x40, 0x00, 0x00, 0x00 } },
        { 9, { 0x15, 0x7C, 0x4A, 0x7F, 0xB9, 0x79, 0x37, 0x9E, 0x00 } }, // 2^63 .. 2^64
        { 12, { 0x15, 0x7C, 0x4A, 0x7F, 0xB9, 0x79, 0x37, 0x9E, 0xA5, 0x5A, 0xC3, 0xBC } },
    };
    static const size_t sizes[] = { 1, 7, 8, 9, 15, 16, 17, 63, 64, 65, 66, 71, 72, 73, 100, 127, 128, 129,
        200, 255, 256, 257, 300 };
    for (size_t p = 0; p < sizeof(patterns) / sizeof(patterns[0]); p++) {
        size_t nbytes = patterns[p].len;
        for (size_t offset = 0; offset < 10; offset++) {
            for (size_t i = 0; i < sizeof(sizes) / sizeof(sizes[0]); i++) {
                check_bigint(patterns[p].bytes, nbytes, offset, sizes[i], false);
                check_bigint(patterns[p].bytes, nbytes, offset, sizes[i], true);
            }
        }
    }
}

void test_f32_subnormal_float_bits(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    struct
    {
        uint32_t f32_bits;
        uint64_t double_bits;
    } extract_cases[] = {
        { 0x00000001, 0x36A0000000000000ULL }, // smallest positive subnormal
        { 0x004F0000, 0x3803C00000000000ULL },
        { 0x007FFFFF, 0x380FFFFFC0000000ULL }, // largest subnormal
        { 0x80000001, 0xB6A0000000000000ULL }, // negative smallest subnormal
        { 0x00800000, 0x3810000000000000ULL }, // smallest normal
    };
    for (size_t i = 0; i < sizeof(extract_cases) / sizeof(extract_cases[0]); i++) {
        assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
        term bin = term_create_empty_binary(4, &ctx->heap, glb);
        uint8_t *data = (uint8_t *) term_binary_data(bin);
        data[0] = (uint8_t) (extract_cases[i].f32_bits >> 24);
        data[1] = (uint8_t) (extract_cases[i].f32_bits >> 16);
        data[2] = (uint8_t) (extract_cases[i].f32_bits >> 8);
        data[3] = (uint8_t) extract_cases[i].f32_bits;

        avm_float_t value = 0;
        assert(bitstring_extract_f32(bin, 0, 32, BigEndianInteger, &value));
#if !defined(AVM_USE_SINGLE_PRECISION)
        union
        {
            avm_float_t f;
            uint64_t u;
        } got;
        memset(&got, 0, sizeof(got));
        got.f = value;
        assert(got.u == extract_cases[i].double_bits);
#else
        union
        {
            avm_float_t f;
            uint32_t u;
        } got;
        got.f = value;
        assert(got.u == extract_cases[i].f32_bits);
#endif
    }

#if !defined(AVM_USE_SINGLE_PRECISION)
    struct
    {
        uint64_t double_bits;
        uint32_t f32_bits;
    } insert_cases[] = {
        { 0x3690000000000000ULL, 0x00000000 }, // 2^-150 ties to even zero
        { 0x3690000000000001ULL, 0x00000001 }, // just above half min subnormal
        { 0x36A0000000000000ULL, 0x00000001 }, // min subnormal
        { 0x3803C00000000000ULL, 0x004F0000 },
    };
    for (size_t i = 0; i < sizeof(insert_cases) / sizeof(insert_cases[0]); i++) {
        assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
        term bin = term_create_empty_binary(4, &ctx->heap, glb);
        union
        {
            avm_float_t f;
            uint64_t u;
        } src;
        memset(&src, 0, sizeof(src));
        src.u = insert_cases[i].double_bits;
        assert(bitstring_insert_f32(bin, 0, src.f, BigEndianInteger));
        const uint8_t *data = (const uint8_t *) term_binary_data(bin);
        uint32_t got = ((uint32_t) data[0] << 24) | ((uint32_t) data[1] << 16)
            | ((uint32_t) data[2] << 8) | (uint32_t) data[3];
        assert(got == insert_cases[i].f32_bits);
    }
#endif

    assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
    term nan_bin = term_create_empty_binary(4, &ctx->heap, glb);
    memset((uint8_t *) term_binary_data(nan_bin), 0xFF, 4);
    avm_float_t value;
    assert(!bitstring_extract_f32(nan_bin, 0, 32, BigEndianInteger, &value));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_offset_past_end_rejected(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
    term bin = term_create_empty_binary(4, &ctx->heap, glb);
    memset((uint8_t *) term_binary_data(bin), 0xA5, 4);

    const size_t bad_offsets[] = { 33, 40, 96 };
    for (size_t i = 0; i < sizeof(bad_offsets) / sizeof(bad_offsets[0]); i++) {
        size_t off = bad_offsets[i];
        union maybe_unsigned_int64 int_val;
        avm_float_t float_val;
        uint32_t u32_val;
        int32_t i32_val;
        size_t out_size;
        assert(!bitstring_extract_integer(bin, off, 8, BigEndianInteger, &int_val));
        assert(!bitstring_extract_f32(bin, off, 32, BigEndianInteger, &float_val));
        assert(!bitstring_extract_f64(bin, off, 64, BigEndianInteger, &float_val));
        assert(!bitstring_insert_f32(bin, off, 1.0, BigEndianInteger));
        assert(!bitstring_insert_f64(bin, off, 1.0, BigEndianInteger));
        assert(!bitstring_match_utf8(bin, off, &u32_val, &out_size));
        assert(!bitstring_match_utf16(bin, off, &i32_val, &out_size, BigEndianInteger));
        assert(!bitstring_match_utf32(bin, off, &i32_val, BigEndianInteger));

        const uint8_t *data = (const uint8_t *) term_binary_data(bin);
        for (size_t j = 0; j < 4; j++) {
            assert(data[j] == 0xA5);
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

#ifndef AVM_NO_JIT
static void test_jit_bitstring_match_module_str(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
    term bin = term_from_literal_binary("abcd", 4, &ctx->heap, glb);

    static uint8_t str_chunk[] = { 'S', 't', 'r', 'T', 0, 0, 0, 4, 'a', 'b', 'c', 'd' };
    Module mod;
    memset(&mod, 0, sizeof(mod));
    mod.str_table = str_chunk;
    mod.str_table_len = 4;
    JITState jit_state = { .module = &mod };

    Module empty_mod;
    memset(&empty_mod, 0, sizeof(empty_mod));
    JITState empty_state = { .module = &empty_mod };

    assert(module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 0, 0, 16));
    assert(module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 8, 1, 16));
    assert(!module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 0, 1, 16));
    assert(module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 0, 0, 7));

    assert(!module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 0, 4, 16));
    assert(!module_native_interface.bitstring_match_module_str(ctx, &jit_state, bin, 0, 4, 7));
    assert(!module_native_interface.bitstring_match_module_str(ctx, &empty_state, bin, 0, 0, 8));
    assert(!module_native_interface.bitstring_match_module_str(ctx, &empty_state, bin, 0, 0, 7));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}
#endif

static void test_insert_integer_overwrites_nonzero(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, term_binary_heap_size(4)) == MEMORY_GC_OK);
    term bin = term_create_empty_binary(4, &ctx->heap, glb);
    uint8_t *data = (uint8_t *) term_binary_data(bin);

    // Big-endian unaligned overwrite across byte boundary (bits 3..12)
    memset(data, 0xFF, 4);
    static const uint8_t be_first[4] = { 0xF5, 0x2F, 0xFF, 0xFF };
    assert(bitstring_insert_integer(bin, 3, 0x2A5, 10, BigEndianInteger));
    assert(memcmp(data, be_first, 4) == 0);
    // Writing the same value a second time must be idempotent.
    assert(bitstring_insert_integer(bin, 3, 0x2A5, 10, BigEndianInteger));
    assert(memcmp(data, be_first, 4) == 0);

    static const uint8_t be_second[4] = { 0xEA, 0xD7, 0xFF, 0xFF };
    assert(bitstring_insert_integer(bin, 3, 0x15A, 10, BigEndianInteger));
    assert(memcmp(data, be_second, 4) == 0);

    static const uint8_t be_zero[4] = { 0xE0, 0x07, 0xFF, 0xFF };
    assert(bitstring_insert_integer(bin, 3, 0x000, 10, BigEndianInteger));
    assert(memcmp(data, be_zero, 4) == 0);

    // Little-endian unaligned overwrite across byte boundary (bits 5..16)
    memset(data, 0xFF, 4);
    static const uint8_t le_first[4] = { 0xFA, 0xD5, 0x7F, 0xFF };
    assert(bitstring_insert_integer(bin, 5, 0x0A5A, 12, LittleEndianInteger));
    assert(memcmp(data, le_first, 4) == 0);
    assert(bitstring_insert_integer(bin, 5, 0x0A5A, 12, LittleEndianInteger));
    assert(memcmp(data, le_first, 4) == 0);

    static const uint8_t le_zero[4] = { 0xF8, 0x00, 0x7F, 0xFF };
    assert(bitstring_insert_integer(bin, 5, 0x0000, 12, LittleEndianInteger));
    assert(memcmp(data, le_zero, 4) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_copy_bits_boundaries();
    test_copy_bits_from_boundaries();
    test_copy_bits_exact_allocation();
    test_print_bitstring();
    test_slice_shares_byte_aligned_bitstrings();
    test_f32_subnormal_float_bits();
    test_bigint_fields();
    test_offset_past_end_rejected();
    test_insert_integer_overwrites_nonzero();
#ifndef AVM_NO_JIT
    test_jit_bitstring_match_module_str();
#endif

    return EXIT_SUCCESS;
}
