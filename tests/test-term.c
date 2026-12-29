/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Davide Bettio <davide@uninstall.it>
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
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "bif.h"
#include "context.h"
#include "defaultatoms.h"
#include "external_term.h"
#include "globalcontext.h"
#include "intn.h"
#include "memory.h"
#include "module.h"
#include "term.h"
#include "utils.h"

// Enough room for all terms created by a single test function, so that no GC
// runs between term creation and the checks
#define TEST_HEAP_SIZE 256

enum
{
    IsIntegerOn32Bit = 1 << 0,
    IsIntegerOn64Bit = 1 << 1,
    IsPositive = 1 << 2,
    IsNegative = 1 << 3,
    IsUint8 = 1 << 4,
    IsInt32 = 1 << 5,
    IsUint32 = 1 << 6,
    IsInt64 = 1 << 7,
    IsUint64 = 1 << 8,
    IsBigint = 1 << 9
};

static bool flags_is_immediate(unsigned int flags)
{
#if TERM_BITS == 32
    return (flags & IsIntegerOn32Bit) != 0;
#elif TERM_BITS == 64
    return (flags & IsIntegerOn64Bit) != 0;
#else
#error "Unsupported TERM_BITS"
#endif
}

static void assert_integer_predicates(term t, unsigned int flags)
{
    bool is_immediate = flags_is_immediate(flags);
    bool is_positive = (flags & IsPositive) != 0;
    bool is_negative = (flags & IsNegative) != 0;

    assert(term_is_any_integer(t));
    assert(term_is_number(t));
    assert(term_is_int(t) == is_immediate);
    assert(term_is_boxed_integer(t) == !is_immediate);

    assert(term_is_non_neg_int(t) == (is_immediate && !is_negative));
    assert(term_is_pos_int(t) == (is_immediate && is_positive));
    assert(term_is_neg_int(t) == (is_immediate && is_negative));

    assert(term_is_pos_boxed_integer(t) == (!is_immediate && !is_negative));
    assert(term_is_neg_boxed_integer(t) == (!is_immediate && is_negative));
    if (!is_immediate) {
        assert(term_boxed_integer_sign(t)
            == (is_negative ? TermNegativeInteger : TermPositiveInteger));
    }

    assert(term_is_any_non_neg_integer(t) == !is_negative);
    assert(term_is_any_pos_integer(t) == is_positive);
    assert(term_is_any_neg_integer(t) == is_negative);

    assert(term_is_bigint(t) == ((flags & IsBigint) != 0));
}

static term make_bigint_term(
    Context *ctx, const intn_digit_t *digits, size_t len, term_integer_sign_t sign)
{
    size_t count = intn_count_digits(digits, len);
    size_t intn_data_size;
    size_t rounded_num_len;
    term_bigint_size_requirements(count, &intn_data_size, &rounded_num_len);

    term t = term_create_uninitialized_bigint(intn_data_size, sign, &ctx->heap);
    term_initialize_bigint(t, digits, count, rounded_num_len);
    return t;
}

static void test_int64_range_checks(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    enum MemoryGCResult res = memory_ensure_free(ctx, TEST_HEAP_SIZE);
    assert(res == MEMORY_GC_OK);

    static const struct
    {
        int64_t value;
        unsigned int flags;
    } cases[] = {
        { 0,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsUint8 | IsInt32 | IsUint32 | IsInt64
                | IsUint64 },
        { 1,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsPositive | IsUint8 | IsInt32 | IsUint32
                | IsInt64 | IsUint64 },
        { -1, IsIntegerOn32Bit | IsIntegerOn64Bit | IsNegative | IsInt32 | IsInt64 },
        { 42,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsPositive | IsUint8 | IsInt32 | IsUint32
                | IsInt64 | IsUint64 },
        { -42, IsIntegerOn32Bit | IsIntegerOn64Bit | IsNegative | IsInt32 | IsInt64 },
        { 255,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsPositive | IsUint8 | IsInt32 | IsUint32
                | IsInt64 | IsUint64 },
        { 256,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsPositive | IsInt32 | IsUint32 | IsInt64
                | IsUint64 },
        // 2^27 - 1 and -2^27: immediate boundary on 32-bit builds
        { 0x07FFFFFF,
            IsIntegerOn32Bit | IsIntegerOn64Bit | IsPositive | IsInt32 | IsUint32 | IsInt64
                | IsUint64 },
        { 0x08000000, IsIntegerOn64Bit | IsPositive | IsInt32 | IsUint32 | IsInt64 | IsUint64 },
        { -0x08000000, IsIntegerOn32Bit | IsIntegerOn64Bit | IsNegative | IsInt32 | IsInt64 },
        { -0x08000001, IsIntegerOn64Bit | IsNegative | IsInt32 | IsInt64 },
        { INT32_MAX, IsIntegerOn64Bit | IsPositive | IsInt32 | IsUint32 | IsInt64 | IsUint64 },
        { INT32_MIN, IsIntegerOn64Bit | IsNegative | IsInt32 | IsInt64 },
        { (int64_t) INT32_MAX + 1, IsIntegerOn64Bit | IsPositive | IsUint32 | IsInt64 | IsUint64 },
        { (int64_t) INT32_MIN - 1, IsIntegerOn64Bit | IsNegative | IsInt64 },
        { UINT32_MAX, IsIntegerOn64Bit | IsPositive | IsUint32 | IsInt64 | IsUint64 },
        { (int64_t) UINT32_MAX + 1, IsIntegerOn64Bit | IsPositive | IsInt64 | IsUint64 },
        // 2^59 - 1 and -2^59: immediate boundary on 64-bit builds
        { 0x07FFFFFFFFFFFFFF, IsIntegerOn64Bit | IsPositive | IsInt64 | IsUint64 },
        { 0x0800000000000000, IsPositive | IsInt64 | IsUint64 },
        { -0x0800000000000000, IsIntegerOn64Bit | IsNegative | IsInt64 },
        { -0x0800000000000001, IsNegative | IsInt64 },
        { INT64_MAX, IsPositive | IsInt64 | IsUint64 },
        { INT64_MIN, IsNegative | IsInt64 },
    };

    for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        int64_t value = cases[i].value;
        unsigned int flags = cases[i].flags;
        term t = term_make_maybe_boxed_int64(value, &ctx->heap);

        assert_integer_predicates(t, flags);

        if (flags_is_immediate(flags)) {
            assert(term_is_integer(t) == true);
            assert(term_to_int(t) == (avm_int_t) value);
        } else {
            assert(term_is_integer(t) == false);
        }
        if (flags & IsUint8) {
            assert(term_is_uint8(t) == true);
            assert(term_to_uint8(t) == (uint8_t) value);
        } else {
            assert(term_is_uint8(t) == false);
        }
        if (flags & IsInt32) {
            assert(term_is_int32(t) == true);
            assert(term_to_int32(t) == (int32_t) value);
        } else {
            assert(term_is_int32(t) == false);
        }
        if (flags & IsUint32) {
            assert(term_is_uint32(t) == true);
            assert(term_to_uint32(t) == (uint32_t) value);
        } else {
            assert(term_is_uint32(t) == false);
        }
        if (flags & IsInt64) {
            assert(term_is_int64(t) == true);
            assert(term_to_int64(t) == value);
        } else {
            assert(term_is_int64(t) == false);
        }
        if (flags & IsUint64) {
            assert(term_is_uint64(t) == true);
            assert(term_to_uint64(t) == (uint64_t) value);
        } else {
            assert(term_is_uint64(t) == false);
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_bigint_range_checks(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    enum MemoryGCResult res = memory_ensure_free(ctx, TEST_HEAP_SIZE);
    assert(res == MEMORY_GC_OK);

    static const struct
    {
        intn_digit_t digits[INTN_MAX_IN_LEN];
        size_t len;
        unsigned int flags;
        uint64_t uint64_value;
    } cases[] = {
        // 2^63
        { { 0x00000000, 0x80000000 }, 2, IsPositive | IsBigint | IsUint64, UINT64_C(1) << 63 },
        // 2^64 - 1
        { { 0xFFFFFFFF, 0xFFFFFFFF }, 2, IsPositive | IsBigint | IsUint64, UINT64_MAX },
        // 2^64: low 64 bits are 0
        { { 0x00000000, 0x00000000, 0x00000001 }, 3, IsPositive | IsBigint, 0 },
        // 2^64 + 7: low 64 bits are 7
        { { 0x00000007, 0x00000000, 0x00000001 }, 3, IsPositive | IsBigint, 0 },
        // 2^65 + 2^40
        { { 0x00000000, 0x00000100, 0x00000002 }, 3, IsPositive | IsBigint, 0 },
        // -(2^63 + 1)
        { { 0x00000001, 0x80000000 }, 2, IsNegative | IsBigint, 0 },
        // -(2^64)
        { { 0x00000000, 0x00000000, 0x00000001 }, 3, IsNegative | IsBigint, 0 },
        // 2^256 - 1: largest supported magnitude
        { { 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF, 0xFFFFFFFF,
              0xFFFFFFFF },
            8, IsPositive | IsBigint, 0 },
    };

    for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        unsigned int flags = cases[i].flags;
        term_integer_sign_t sign = (flags & IsNegative) ? TermNegativeInteger : TermPositiveInteger;
        term t = make_bigint_term(ctx, cases[i].digits, cases[i].len, sign);

        assert_integer_predicates(t, flags);

        assert(term_is_uint8(t) == false);
        assert(term_is_int32(t) == false);
        assert(term_is_uint32(t) == false);
        assert(term_is_int64(t) == false);
        if (flags & IsUint64) {
            assert(term_is_uint64(t) == true);
            assert(term_to_uint64(t) == cases[i].uint64_value);
        } else {
            assert(term_is_uint64(t) == false);
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

// Encoded size beyond INT_MAX with one shared binary: no large allocation
static void test_external_size_over_int_max(void)
{
#if SIZE_MAX > UINT32_MAX
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    const size_t bin_size = 1024 * 1024;
    const size_t arities[] = { 2048, 4096 };
    for (size_t i = 0; i < sizeof(arities) / sizeof(arities[0]); i++) {
        size_t arity = arities[i];
        enum MemoryGCResult res = memory_ensure_free(
            ctx, term_binary_heap_size(bin_size) + TUPLE_SIZE(arity));
        assert(res == MEMORY_GC_OK);
        term bin = term_create_uninitialized_binary(bin_size, &ctx->heap, glb);
        memset((void *) term_binary_data(bin), 0, bin_size);
        term t = term_alloc_tuple(arity, &ctx->heap);
        for (size_t j = 0; j < arity; j++) {
            term_put_tuple_element(t, j, bin);
        }

        size_t size;
        assert(external_term_compute_external_size_raw(t, &size, glb) == ExternalTermWriteOk);
        // LARGE_TUPLE_EXT header + arity * BINARY_EXT
        assert(size == 5 + arity * (5 + bin_size));
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
#endif
}

static void test_reference_compare(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, TEST_HEAP_SIZE) == MEMORY_GC_OK);

    const uint64_t ticks = UINT64_C(0x1122334455667788);
    term local_ref = term_from_ref_ticks(ticks, &ctx->heap);
    uint32_t words[2] = { (uint32_t) (ticks >> 32), (uint32_t) ticks };
    term external_ref = term_make_external_reference(
        NONODE_AT_NOHOST_ATOM, 2, words, 0, &ctx->heap);
    assert(term_compare(local_ref, external_ref, TermCompareExact, glb) == TermEquals);
    assert(term_compare(external_ref, local_ref, TermCompareExact, glb) == TermEquals);

    words[1]++;
    term external_ref_diff = term_make_external_reference(
        NONODE_AT_NOHOST_ATOM, 2, words, 0, &ctx->heap);
    assert(term_compare(local_ref, external_ref_diff, TermCompareExact, glb) == TermLessThan);
    assert(term_compare(external_ref_diff, local_ref, TermCompareExact, glb) == TermGreaterThan);

    RefData ref_data = { .ref_ticks = ticks, .process_id = 42 };
    term process_ref = term_from_ref_data(&ref_data, &ctx->heap);
    uint32_t process_words[3] = { (uint32_t) (ticks >> 32), (uint32_t) ticks, 42 };
    term external_process_ref = term_make_external_reference(
        NONODE_AT_NOHOST_ATOM, 3, process_words, 0, &ctx->heap);
    assert(term_compare(process_ref, external_process_ref, TermCompareExact, glb) == TermEquals);
    process_words[2]++;
    term external_process_ref_diff = term_make_external_reference(
        NONODE_AT_NOHOST_ATOM, 3, process_words, 0, &ctx->heap);
    assert(term_compare(process_ref, external_process_ref_diff, TermCompareExact, glb)
        == TermLessThan);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

struct FailingPrinter
{
    PrinterFun base;
    int fail_after;
    int calls;
};

static int failing_printer_print(PrinterFun *pf, const char *fmt, ...)
{
    UNUSED(fmt);
    struct FailingPrinter *fp = (struct FailingPrinter *) pf;
    if (fp->calls++ >= fp->fail_after) {
        return -1;
    }
    return 1;
}

static void assert_funprint_fails_at_every_call(term t, GlobalContext *glb)
{
    struct FailingPrinter count_fp = {
        .base = { .print = failing_printer_print },
        .fail_after = 1000,
        .calls = 0
    };
    int ok_ret = term_funprint(&count_fp.base, t, glb);
    assert(ok_ret > 0);
    int total_calls = count_fp.calls;
    assert(total_calls > 1);

    for (int i = 0; i < total_calls; i++) {
        struct FailingPrinter fp = {
            .base = { .print = failing_printer_print },
            .fail_after = i,
            .calls = 0
        };
        assert(term_funprint(&fp.base, t, glb) == -1);
    }
}

static void test_term_funprint_error_propagation(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, TEST_HEAP_SIZE) == MEMORY_GC_OK);

    term printable_bin = term_from_literal_binary("abc", 3, &ctx->heap, glb);
    assert_funprint_fails_at_every_call(printable_bin, glb);

    const uint8_t raw[3] = { 1, 2, 3 };
    term non_printable_bin = term_from_literal_binary(raw, 3, &ctx->heap, glb);
    assert_funprint_fails_at_every_call(non_printable_bin, glb);

    term tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple, 0, term_from_int(1));
    term_put_tuple_element(tuple, 1, term_from_int(2));
    assert_funprint_fails_at_every_call(tuple, glb);

    term list = term_list_prepend(term_from_int(2), term_nil(), &ctx->heap);
    list = term_list_prepend(term_from_int(1), list, &ctx->heap);
    assert_funprint_fails_at_every_call(list, glb);

    term map = term_alloc_map(2, &ctx->heap);
    term_set_map_assoc(map, 0, term_from_int(1), term_from_int(10));
    term_set_map_assoc(map, 1, term_from_int(2), term_from_int(20));
    assert_funprint_fails_at_every_call(map, glb);

    uint32_t words[2] = { 11, 22 };
    term ext_ref = term_make_external_reference(NONODE_AT_NOHOST_ATOM, 2, words, 0, &ctx->heap);
    assert_funprint_fails_at_every_call(ext_ref, glb);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_intn_edge_cases(void)
{
    size_t out_len = 0;
    char *s0 = intn_to_string(NULL, 0, IntNPositiveInteger, 10, &out_len);
    assert(s0 != NULL && strcmp(s0, "0") == 0);
    free(s0);

    const intn_digit_t zero = 0;
    char *s1 = intn_to_string(&zero, 1, IntNPositiveInteger, 10, &out_len);
    assert(s1 != NULL && strcmp(s1, "0") == 0);
    free(s1);

    char *s2 = intn_to_string(&zero, 1, IntNNegativeInteger, 10, &out_len);
    assert(s2 != NULL && strcmp(s2, "0") == 0);
    free(s2);

    const char *max256 = "115792089237316195423570985008687907853269984665640564039457584007913129639935";
    const char *over256 = "115792089237316195423570985008687907853269984665640564039457584007913129639936";
    const char *over260 = "1852673427797059126777135760139006525652319754650249024631321344126610074238976";
    intn_digit_t out[INTN_MAX_RES_LEN];
    intn_integer_sign_t sign;
    assert(intn_parse(max256, strlen(max256), 10, out, &sign) == 8);
    assert(intn_parse(over256, strlen(over256), 10, out, &sign) == -1);
    assert(intn_parse(over260, strlen(over260), 10, out, &sign) == -1);

    sign = IntNNegativeInteger;
    assert(intn_from_integer_bytes(NULL, 0, IntnUnsignedBigEndian, out, &sign) == 0);
    assert(sign == IntNPositiveInteger);

    uint8_t neg_one = 0xFF;
    assert(intn_from_integer_bytes(&neg_one, 1, IntnUnsignedBigEndian | IntnSigned, out, NULL) == 1);

    uint8_t u33_fit[33];
    memset(u33_fit, 0xFF, sizeof(u33_fit));
    u33_fit[0] = 0x00;
    assert(intn_from_integer_bytes(u33_fit, sizeof(u33_fit), IntnUnsignedBigEndian, out, &sign) == 8);

    uint8_t u33_over[33];
    memset(u33_over, 0x00, sizeof(u33_over));
    u33_over[0] = 0x01;
    assert(intn_from_integer_bytes(u33_over, sizeof(u33_over), IntnUnsignedBigEndian, out, &sign) == -1);

    uint8_t s33_fit[33];
    memset(s33_fit, 0x00, sizeof(s33_fit));
    s33_fit[0] = 0xFF;
    s33_fit[1] = 0x80;
    assert(intn_from_integer_bytes(s33_fit, sizeof(s33_fit), IntnUnsignedBigEndian | IntnSigned, out, &sign) == 8);
    assert(sign == IntNNegativeInteger);

    uint8_t s33_over[33];
    memset(s33_over, 0x00, sizeof(s33_over));
    s33_over[0] = 0xFF;
    assert(intn_from_integer_bytes(s33_over, sizeof(s33_over), IntnUnsignedBigEndian | IntnSigned, out, &sign) == -1);
}

static void test_term_alloc_refc_binary_oversize_preserves_heap(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(memory_ensure_free(ctx, 16) == MEMORY_GC_OK);
    term *before = ctx->heap.heap_ptr;
    term t = term_alloc_refc_binary(TERM_MAX_BINARY_SIZE + 1, false, &ctx->heap, glb);
    assert(term_is_invalid_term(t));
    assert(ctx->heap.heap_ptr == before);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_external_term_const_literal_invalid_no_fragment(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    assert(ctx->heap.root->next == NULL);
    const uint8_t bad_utf8_atom[] = { 131, 119, 1, 0xFF };
    term res = external_term_from_const_literal(bad_utf8_atom, sizeof(bad_utf8_atom), ctx);
    assert(term_is_invalid_term(res));
    assert(ctx->heap.root->next == NULL);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_intn_from_double_non_finite(void)
{
    intn_digit_t out[INTN_MAX_RES_LEN];
    intn_integer_sign_t sign;
    assert(intn_from_double(INFINITY, out, &sign) == -1);
    assert(intn_from_double(-INFINITY, out, &sign) == -1);
    assert(intn_from_double(NAN, out, &sign) == -1);
}

static void write_be32(uint8_t *dst, uint32_t value)
{
    dst[0] = (uint8_t) (value >> 24);
    dst[1] = (uint8_t) (value >> 16);
    dst[2] = (uint8_t) (value >> 8);
    dst[3] = (uint8_t) value;
}

static uint8_t *append_iff_chunk(
    uint8_t *pos, const char name[4], const uint8_t *data, size_t len)
{
    memcpy(pos, name, 4);
    pos += 4;
    write_be32(pos, (uint32_t) len);
    pos += 4;
    if (len > 0) {
        memcpy(pos, data, len);
        pos += len;
    }
    size_t pad = (4 - (len % 4)) % 4;
    if (pad > 0) {
        memset(pos, 0, pad);
        pos += pad;
    }
    return pos;
}

static uint8_t *build_minimal_beam_with_type(
    const uint8_t *type_data, size_t type_len, size_t *out_size)
{
    static const uint8_t atu8[] = {
        0, 0, 0, 1,
        13, 't', 'y', 'p', 'e', '_', 't', 'e', 's', 't', '_', 'm', 'o', 'd'
    };
    static const uint8_t code[] = {
        0, 0, 0, 16, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 3
    };
    static const uint8_t empty_table[] = { 0, 0, 0, 0 };

    size_t atu8_pad = (4 - (sizeof(atu8) % 4)) % 4;
    size_t code_pad = (4 - (sizeof(code) % 4)) % 4;
    size_t type_pad = (type_data != NULL) ? (4 - (type_len % 4)) % 4 : 0;

    size_t total_size = 12 + (8 + sizeof(atu8) + atu8_pad) + (8 + sizeof(code) + code_pad)
        + (8 + sizeof(empty_table)) + (8 + sizeof(empty_table));
    if (type_data != NULL) {
        total_size += 8 + type_len + type_pad;
    }

    uint8_t *buf = malloc(total_size);
    assert(buf != NULL);

    uint8_t *pos = buf;
    memcpy(pos, "FOR1", 4);
    pos += 4;
    write_be32(pos, (uint32_t) (total_size - 8));
    pos += 4;
    memcpy(pos, "BEAM", 4);
    pos += 4;

    pos = append_iff_chunk(pos, "AtU8", atu8, sizeof(atu8));
    pos = append_iff_chunk(pos, "Code", code, sizeof(code));
    pos = append_iff_chunk(pos, "ImpT", empty_table, sizeof(empty_table));
    pos = append_iff_chunk(pos, "ExpT", empty_table, sizeof(empty_table));
    if (type_data != NULL) {
        pos = append_iff_chunk(pos, "Type", type_data, type_len);
    }

    assert((size_t) (pos - buf) == total_size);
    *out_size = total_size;
    return buf;
}

static void assert_bs_matchable_unit(GlobalContext *glb, term t, avm_int_t expected_unit)
{
    term expected_tag = globalcontext_make_atom(glb, ATOM_STR("\xE", "t_bs_matchable"));
    assert(term_is_tuple(t));
    assert(term_get_tuple_arity(t) == 2);
    assert(term_get_tuple_element(t, 0) == expected_tag);
    assert(term_get_tuple_element(t, 1) == term_from_int(expected_unit));
}

static void test_module_type_chunk(void)
{
    // 1. Short header (< 8 bytes)
    {
        static const uint8_t type_data[] = { 0, 0, 0, 4 };
        size_t beam_size = 0;
        uint8_t *beam = build_minimal_beam_with_type(type_data, sizeof(type_data), &beam_size);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = context_new(glb);
        Module *mod = module_new_from_iff_binary(glb, beam, beam_size);
        assert(mod != NULL);

        term any_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "any"));
        assert(module_get_type_by_index(mod, 0, ctx) == any_atom);

        module_destroy(mod);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        free(beam);
    }

    // 2. Truncated entry payload (v4 integer with lower bound flag, only 2 of 8 bound bytes)
    {
        static const uint8_t type_data[] = {
            0, 0, 0, 4, 0, 0, 0, 1, 0x20, 0x20, 0, 0
        };
        size_t beam_size = 0;
        uint8_t *beam = build_minimal_beam_with_type(type_data, sizeof(type_data), &beam_size);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = context_new(glb);
        Module *mod = module_new_from_iff_binary(glb, beam, beam_size);
        assert(mod != NULL);

        term any_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "any"));
        assert(module_get_type_by_index(mod, 0, ctx) == any_atom);

        module_destroy(mod);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        free(beam);
    }

    // 3. Truncated entry table (claims 2 entries, only entry 0 present)
    {
        static const uint8_t type_data[] = {
            0, 0, 0, 4, 0, 0, 0, 2, 0x80, 0x02, 7
        };
        size_t beam_size = 0;
        uint8_t *beam = build_minimal_beam_with_type(type_data, sizeof(type_data), &beam_size);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = context_new(glb);
        Module *mod = module_new_from_iff_binary(glb, beam, beam_size);
        assert(mod != NULL);

        term any_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "any"));
        assert_bs_matchable_unit(glb, module_get_type_by_index(mod, 0, ctx), 8);
        assert(module_get_type_by_index(mod, 1, ctx) == any_atom);

        module_destroy(mod);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        free(beam);
    }

    // 4. Valid bitstring unit of 256 (stored as 255)
    {
        static const uint8_t type_data[] = {
            0, 0, 0, 4, 0, 0, 0, 1, 0x80, 0x02, 255
        };
        size_t beam_size = 0;
        uint8_t *beam = build_minimal_beam_with_type(type_data, sizeof(type_data), &beam_size);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = context_new(glb);
        Module *mod = module_new_from_iff_binary(glb, beam, beam_size);
        assert(mod != NULL);

        assert_bs_matchable_unit(glb, module_get_type_by_index(mod, 0, ctx), 256);

        module_destroy(mod);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        free(beam);
    }
}

#ifdef AVM_NO_EMU
static void test_module_label_code_offset_without_native_code(void)
{
    Module empty_mod;
    memset(&empty_mod, 0, sizeof(empty_mod));
    assert(module_label_code_offset(&empty_mod, 1) == 0);

    size_t beam_size = 0;
    uint8_t *beam = build_minimal_beam_with_type(NULL, 0, &beam_size);
    GlobalContext *glb = globalcontext_new();
    Module *mod = module_new_from_iff_binary(glb, beam, beam_size);
    assert(mod != NULL);
    assert(mod->native_code == NULL);
    assert(module_label_code_offset(mod, 1) == 0);

    module_destroy(mod);
    globalcontext_destroy(glb);
    free(beam);
}
#endif

static void test_intn_subu_shorter_minuend(void)
{
    intn_digit_t *a = malloc(sizeof(intn_digit_t));
    assert(a != NULL);
    a[0] = 5;
    const intn_digit_t b[3] = { 2, 0, 0 };
    intn_digit_t out[3] = { 0, 0, 0 };
    assert(intn_subu(a, 1, b, 3, out) == 3);
    assert(out[0] == 3);
    assert(out[1] == 0);
    assert(out[2] == 0);
    free(a);

    const intn_digit_t a_sent[3] = { 5, 0x12345678, 0x9ABCDEF0 };
    memset(out, 0, sizeof(out));
    assert(intn_subu(a_sent, 1, b, 3, out) == 3);
    assert(out[0] == 3);
    assert(out[1] == 0);
    assert(out[2] == 0);

    intn_digit_t *a2 = malloc(2 * sizeof(intn_digit_t));
    assert(a2 != NULL);
    a2[0] = 0;
    a2[1] = 1;
    const intn_digit_t b2[4] = { 1, 0, 0, 0 };
    intn_digit_t out2[4] = { 0, 0, 0, 0 };
    assert(intn_subu(a2, 2, b2, 4, out2) == 4);
    assert(out2[0] == 0xFFFFFFFF);
    assert(out2[1] == 0);
    assert(out2[2] == 0);
    assert(out2[3] == 0);
    free(a2);
}

static void test_intn_is_uint64(void)
{
    assert(intn_is_uint64(NULL, 0));
    const intn_digit_t zero[1] = { 0 };
    assert(intn_is_uint64(zero, 1));

    const intn_digit_t one[1] = { 1 };
    assert(intn_is_uint64(one, 1));
    const intn_digit_t max32[1] = { 0xFFFFFFFF };
    assert(intn_is_uint64(max32, 1));
    const intn_digit_t padded1[3] = { 42, 0, 0 };
    assert(intn_is_uint64(padded1, 3));

    const intn_digit_t max64[2] = { 0xFFFFFFFF, 0xFFFFFFFF };
    assert(intn_is_uint64(max64, 2));
    const intn_digit_t padded2[3] = { 0xFFFFFFFF, 0xFFFFFFFF, 0 };
    assert(intn_is_uint64(padded2, 3));

    const intn_digit_t pow64[3] = { 0, 0, 1 };
    assert(!intn_is_uint64(pow64, 3));
    const intn_digit_t over64[3] = { 0xFFFFFFFF, 0xFFFFFFFF, 1 };
    assert(!intn_is_uint64(over64, 3));
}

static void test_int64_parse_ascii_buf_trailing_invalid(void)
{
    int64_t val = 0;

    const char *dec_ok = "1000000000000000000";
    assert(int64_parse_ascii_buf(dec_ok, strlen(dec_ok), 10, BufToInt64NoOptions, &val) == 19);
    assert(val == INT64_C(1000000000000000000));

    const char *neg_dec_ok = "-9223372036854775808";
    assert(
        int64_parse_ascii_buf(neg_dec_ok, strlen(neg_dec_ok), 10, BufToInt64NoOptions, &val) == 20);
    assert(val == INT64_MIN);

    const char *hex_ok = "7FFFFFFFFFFFFFFF";
    assert(int64_parse_ascii_buf(hex_ok, strlen(hex_ok), 16, BufToInt64NoOptions, &val) == 16);
    assert(val == INT64_MAX);

#if INTPTR_MAX == INT64_MAX
    const char *dec_bad = "1000000000000000000x";
    assert(int64_parse_ascii_buf(dec_bad, strlen(dec_bad), 10, BufToInt64NoOptions, &val) == -1);

    const char *neg_dec_bad = "-9223372036854775808x";
    assert(int64_parse_ascii_buf(neg_dec_bad, strlen(neg_dec_bad), 10, BufToInt64NoOptions, &val)
        == -1);

    const char *hex_bad = "7FFFFFFFFFFFFFFFG";
    assert(int64_parse_ascii_buf(hex_bad, strlen(hex_bad), 16, BufToInt64NoOptions, &val) == -1);
#endif
}

static void test_unique_integer_boxed_heap_growth(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    glb->ref_ticks = (unsigned long long) MAX_NOT_BOXED_INT;

    // 1. unique_integer/0 with zero free heap words
    assert(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    assert(context_avail_free_memory(ctx) == 0);
    term t0 = bif_erlang_unique_integer_0(ctx);
    assert(!term_is_invalid_term(t0));
    assert(term_is_boxed_integer(t0));
    assert(term_to_int64(t0) == (int64_t) MAX_NOT_BOXED_INT + 1);
    assert(ctx->heap.heap_ptr <= ctx->heap.heap_end);

    // 2. unique_integer/1 with [] and zero free heap words
    assert(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    assert(context_avail_free_memory(ctx) == 0);
    term t1 = bif_erlang_unique_integer_1(ctx, 0, term_nil());
    assert(!term_is_invalid_term(t1));
    assert(term_is_boxed_integer(t1));
    assert(term_to_int64(t1) == (int64_t) MAX_NOT_BOXED_INT + 2);
    assert(ctx->heap.heap_ptr <= ctx->heap.heap_end);

    // 3. unique_integer/1 with live [positive] list, 1 free word, and a stack sentinel
    assert(memory_ensure_free_opt(ctx, 2, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    term opts = term_list_prepend(
        globalcontext_make_atom(glb, ATOM_STR("\x8", "positive")), term_nil(), &ctx->heap);
    assert(memory_ensure_free_with_roots(ctx, 2, 1, &opts, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    ctx->e--;
    *ctx->e = term_from_int(42);
    assert(context_avail_free_memory(ctx) == 1);
    term t2 = bif_erlang_unique_integer_1(ctx, 0, opts);
    assert(!term_is_invalid_term(t2));
    assert(term_is_boxed_integer(t2));
    assert(term_to_int64(t2) == (int64_t) MAX_NOT_BOXED_INT + 3);
    assert(ctx->heap.heap_ptr <= ctx->heap.heap_end);
    assert(*ctx->e == term_from_int(42));

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_external_term_from_binary_oom(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    static const uint8_t etf[] = { 131, 104, 4, 97, 1, 97, 2, 97, 3, 97, 4 };
    assert(memory_ensure_free(ctx, term_binary_heap_size(sizeof(etf))) == MEMORY_GC_OK);
    term bin = term_from_literal_binary(etf, sizeof(etf), &ctx->heap, glb);

    ctx->heap_growth_strategy = MinimumHeapGrowth;
    assert(memory_ensure_free_with_roots(ctx, 0, 1, &bin, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    ctx->has_max_heap_size = 1;
    ctx->max_heap_size = memory_heap_memory_size(&ctx->heap);

    ctx->exception_class = 0;
    ctx->exception_reason = term_invalid_term();
    size_t bytes_read = 0;
    term res = external_term_from_binary_with_roots(ctx, 0, 0, &bytes_read, 1, &bin);
    assert(term_is_invalid_term(res));
    assert(context_has_pending_exception(ctx));
    assert(context_exception_class(ctx) == ERROR_ATOM);
    assert(ctx->exception_reason == OUT_OF_MEMORY_ATOM);

    // Same valid binary decodes once heap growth is allowed again.
    ctx->has_max_heap_size = 0;
    ctx->exception_class = 0;
    ctx->exception_reason = term_invalid_term();
    res = external_term_from_binary_with_roots(ctx, 0, 0, &bytes_read, 1, &bin);
    assert(!term_is_invalid_term(res));
    assert(bytes_read == sizeof(etf));
    assert(term_is_tuple(res));
    assert(term_get_tuple_arity(res) == 4);
    for (int i = 0; i < 4; i++) {
        assert(term_get_tuple_element(res, i) == term_from_int(i + 1));
    }

    // Invalid ETF returns invalid term without setting out_of_memory.
    static const uint8_t bad_etf[] = { 131, 99 };
    assert(memory_ensure_free(ctx, term_binary_heap_size(sizeof(bad_etf))) == MEMORY_GC_OK);
    term bad_bin = term_from_literal_binary(bad_etf, sizeof(bad_etf), &ctx->heap, glb);
    ctx->exception_class = 0;
    ctx->exception_reason = term_invalid_term();
    res = external_term_from_binary_with_roots(ctx, 0, 0, &bytes_read, 1, &bad_bin);
    assert(term_is_invalid_term(res));
    assert(ctx->exception_class == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

static void test_external_term_to_binary_oom(void)
{
    GlobalContext *glb = globalcontext_new();
    Context *ctx = context_new(glb);

    ctx->heap_growth_strategy = MinimumHeapGrowth;
    assert(memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    ctx->has_max_heap_size = 1;
    ctx->max_heap_size = 0;

    // Under LeakSanitizer/leaks this catches the temporary buffer leaked on OOM.
    term res = external_term_to_binary(ctx, term_from_int(42));
    assert(term_is_invalid_term(res));

    ctx->has_max_heap_size = 0;
    res = external_term_to_binary(ctx, term_from_int(42));
    assert(!term_is_invalid_term(res));
    assert(term_is_binary(res));
    assert(term_binary_size(res) == 3);
    static const uint8_t expected[3] = { 131, 97, 42 };
    assert(memcmp(term_binary_data(res), expected, sizeof(expected)) == 0);

    context_destroy(ctx);
    globalcontext_destroy(glb);
}

int main(int argc, char **argv)
{
    UNUSED(argc);
    UNUSED(argv);

    test_int64_range_checks();
    test_bigint_range_checks();
    test_external_size_over_int_max();
    test_reference_compare();
    test_term_funprint_error_propagation();
    test_intn_edge_cases();
    test_intn_from_double_non_finite();
    test_term_alloc_refc_binary_oversize_preserves_heap();
    test_external_term_const_literal_invalid_no_fragment();
    test_module_type_chunk();
#ifdef AVM_NO_EMU
    test_module_label_code_offset_without_native_code();
#endif
    test_intn_subu_shorter_minuend();
    test_intn_is_uint64();
    test_int64_parse_ascii_buf_trailing_invalid();
    test_unique_integer_boxed_heap_growth();
    test_external_term_from_binary_oom();
    test_external_term_to_binary_oom();

    return EXIT_SUCCESS;
}
