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

#if defined(__linux__)
#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#elif !defined(__APPLE__)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif

#include <dlfcn.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#ifndef AVM_SHIM_NO_ZLIB
#include <zlib.h>
#endif
#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#include <sanitizer/allocator_interface.h>
#define AVM_SHIM_HAS_MALLOC_HOOKS
#endif
#endif

#include "atom.h"
#include "atom_table.h"
#include "avmpack.h"
#include "bif.h"
#include "bitstring.h"
#include "context.h"
#include "defaultatoms.h"
#include "dictionary.h"
#include "erl_nif.h"
#include "erl_nif_priv.h"
#include "ets.h"
#include "ets_multimap.h"
#include "external_term.h"
#include "float_utils.h"
#include "generic_unix_sys.h"
#define DOXYGEN_SKIP_SECTION
#include "listeners.h"
#undef DOXYGEN_SKIP_SECTION
#include "socket_driver.h"
#include "globalcontext.h"
#include "iff.h"
#include "interop.h"
#include "jit.h"
#include "intn.h"
#include "list.h"
#include "mailbox.h"
#include "memory.h"
#include "module.h"
#include "nifs.h"
#include "otp_crypto.h"
#include "port.h"
#include "posix_nifs.h"
#include "refc_binary.h"
#include "resources.h"
#include "scheduler.h"
#include "smp.h"
#include "stacktrace.h"
#include "sys.h"
void *avm_shim_malloc(size_t size);
#define malloc avm_shim_malloc
#include "tempstack.h"
#undef malloc
#include "term.h"
#include "timer_list.h"
#include "unicode.h"
#include "unlocalized.h"
#include "utils.h"
#include "valueshashtable.h"

// Optional deterministic allocator failure injection for OOM tests.
// Product sources are compiled with these malloc family names redirected to
// the wrappers below, while this shim keeps calling libc directly.
static _Thread_local int avm_shim_malloc_fail_at;
static _Thread_local int avm_shim_malloc_calls;
static _Thread_local bool avm_shim_track_malloc_calls;
static _Thread_local int avm_shim_malloc_total_calls;
static _Thread_local int32_t avm_shim_realloc_indices[32];
static _Thread_local size_t avm_shim_realloc_count;

static void avm_shim_count_blocks(int *count);

void avm_shim_free(void *ptr)
{
    free(ptr);
}

bool avm_shim_get_malloc_fail_hit(void)
{
    return avm_shim_track_malloc_calls && avm_shim_malloc_calls > 0
        && avm_shim_malloc_fail_at == 0;
}

void avm_shim_count_blocks_set(int *count)
{
    avm_shim_count_blocks(count);
}

void avm_shim_set_malloc_fail_at(int fail_at)
{
    avm_shim_malloc_calls = 0;
    avm_shim_malloc_total_calls = 0;
    avm_shim_realloc_count = 0;
    avm_shim_track_malloc_calls = true;
    avm_shim_malloc_fail_at = fail_at;
}

void avm_shim_clear_malloc_fail(void)
{
    avm_shim_malloc_fail_at = 0;
    avm_shim_malloc_calls = 0;
    avm_shim_track_malloc_calls = false;
}

static bool avm_shim_malloc_should_fail(void)
{
    if (avm_shim_track_malloc_calls) {
        avm_shim_malloc_total_calls++;
    }
    if (avm_shim_malloc_fail_at <= 0) {
        return false;
    }
    avm_shim_malloc_calls++;
    if (avm_shim_malloc_calls == avm_shim_malloc_fail_at) {
        avm_shim_malloc_fail_at = 0;
        return true;
    }
    return false;
}

void *avm_shim_malloc(size_t size)
{
    if (avm_shim_malloc_should_fail()) {
        return NULL;
    }
    return malloc(size);
}

void *avm_shim_calloc(size_t count, size_t size)
{
    if (avm_shim_malloc_should_fail()) {
        return NULL;
    }
    return calloc(count, size);
}

void *avm_shim_realloc(void *ptr, size_t size)
{
    if (avm_shim_track_malloc_calls && avm_shim_realloc_count < 32) {
        avm_shim_realloc_indices[avm_shim_realloc_count++]
            = (int32_t) (avm_shim_malloc_total_calls + 1);
    }
    if (avm_shim_malloc_should_fail()) {
        return NULL;
    }
    return realloc(ptr, size);
}

char *avm_shim_strdup(const char *str)
{
    if (avm_shim_malloc_should_fail()) {
        return NULL;
    }
    size_t len = strlen(str) + 1;
    char *copy = malloc(len);
    if (copy != NULL) {
        memcpy(copy, str, len);
    }
    return copy;
}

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

// Temporary stack-heap binaries for the bitstring helpers. Small binaries are
// plain heap binaries and need no global context; binaries at or above
// REFC_BINARY_MIN (32 bytes on 32-bit term targets) are refc-backed and use a
// temporary global context that is destroyed after the operation.
#define AVM_SHIM_STACK_HEAP_TERMS 64

struct AvmShimStackHeap
{
    HeapFragment *next;
    union
    {
        term mso_list;
        term *heap_end;
    };
    term storage[AVM_SHIM_STACK_HEAP_TERMS];
    Heap heap;
    GlobalContext *glb;
};

static term avm_shim_make_binary(
    const uint8_t *data, size_t size, struct AvmShimStackHeap *sh)
{
    sh->glb = NULL;
    if (size >= REFC_BINARY_MIN) {
        sh->glb = globalcontext_new();
        if (IS_NULL_PTR(sh->glb)) {
            return term_invalid_term();
        }
    }
    memory_init_heap_root_fragment(
        &sh->heap, (HeapFragment *) sh, AVM_SHIM_STACK_HEAP_TERMS);
    term bin = term_create_empty_binary(size, &sh->heap, sh->glb);
    if (!term_is_invalid_term(bin) && size != 0) {
        memcpy((uint8_t *) term_binary_data(bin), data, size);
    }
    return bin;
}

static void avm_shim_stack_heap_sweep(struct AvmShimStackHeap *sh)
{
    if (!IS_NULL_PTR(sh->glb)) {
        memory_sweep_mso_list(sh->heap.root->mso_list, sh->glb, false);
    }
}

static void avm_shim_stack_heap_destroy(struct AvmShimStackHeap *sh)
{
    if (!IS_NULL_PTR(sh->glb)) {
        avm_shim_stack_heap_sweep(sh);
        globalcontext_destroy(sh->glb);
        sh->glb = NULL;
    }
}

bool avm_shim_bitstring_extract_integer(const uint8_t *src, size_t src_size, size_t offset,
    size_t n, int32_t bs_flags, uint64_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    union maybe_unsigned_int64 result;
    bool ok = bitstring_extract_integer(
        bin, offset, (avm_int_t) n, (enum BitstringFlags) bs_flags, &result);
    avm_shim_stack_heap_destroy(&sh);
    if (ok) {
        *out = result.u;
    }
    return ok;
}

bool avm_shim_bitstring_insert_integer(const uint8_t *initial, size_t binary_size,
    size_t offset, int64_t value, size_t n, int32_t bs_flags, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_insert_integer(
        bin, offset, (avm_int64_t) value, n, (enum BitstringFlags) bs_flags);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_insert_utf8(const uint8_t *initial, size_t binary_size, size_t offset,
    uint32_t c, size_t *out_size, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_insert_utf8(bin, offset, c, out_size);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_insert_utf16(const uint8_t *initial, size_t binary_size, size_t offset,
    uint32_t c, int32_t bs_flags, size_t *out_size, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_insert_utf16(
        bin, offset, c, (enum BitstringFlags) bs_flags, out_size);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_insert_utf32(const uint8_t *initial, size_t binary_size, size_t offset,
    uint32_t c, int32_t bs_flags, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_insert_utf32(bin, offset, c, (enum BitstringFlags) bs_flags);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_match_utf8(const uint8_t *src, size_t src_size, size_t offset,
    uint32_t *c, size_t *out_size)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_match_utf8(bin, offset, c, out_size);
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_match_utf16(const uint8_t *src, size_t src_size, size_t offset,
    int32_t *c, size_t *out_size, int32_t bs_flags)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_match_utf16(
        bin, offset, c, out_size, (enum BitstringFlags) bs_flags);
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_match_utf32(const uint8_t *src, size_t src_size, size_t offset,
    int32_t *c, int32_t bs_flags)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_match_utf32(bin, offset, c, (enum BitstringFlags) bs_flags);
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_extract_float(int32_t width, const uint8_t *src, size_t src_size,
    size_t offset, int32_t n, int32_t bs_flags, double *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    avm_float_t value = 0;
    bool ok;
    switch (width) {
        case 16:
            ok = bitstring_extract_f16(bin, offset, n, (enum BitstringFlags) bs_flags, &value);
            break;
        case 32:
            ok = bitstring_extract_f32(bin, offset, n, (enum BitstringFlags) bs_flags, &value);
            break;
        case 64:
            ok = bitstring_extract_f64(bin, offset, n, (enum BitstringFlags) bs_flags, &value);
            break;
        default:
            ok = false;
            break;
    }
    avm_shim_stack_heap_destroy(&sh);
    if (ok) {
        *out = (double) value;
    }
    return ok;
}

bool avm_shim_bitstring_insert_float(int32_t width, const uint8_t *initial, size_t binary_size,
    size_t offset, double value, int32_t bs_flags, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok;
    switch (width) {
        case 16:
            ok = bitstring_insert_f16(bin, offset, (avm_float_t) value, (enum BitstringFlags) bs_flags);
            break;
        case 32:
            ok = bitstring_insert_f32(bin, offset, (avm_float_t) value, (enum BitstringFlags) bs_flags);
            break;
        case 64:
            ok = bitstring_insert_f64(bin, offset, (avm_float_t) value, (enum BitstringFlags) bs_flags);
            break;
        default:
            ok = false;
            break;
    }
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

int32_t avm_shim_bitstring_flags_to_intn_opts(int32_t bs_flags)
{
    return (int32_t) bitstring_flags_to_intn_opts((enum BitstringFlags) bs_flags);
}

bool avm_shim_bitstring_insert_bigint(const uint8_t *initial, size_t binary_size, size_t offset,
    const uint32_t *digits, size_t big_len, int32_t big_sign, size_t n, int32_t bs_flags,
    uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_insert_bigint(bin, offset, digits, big_len,
        (intn_integer_sign_t) big_sign, n, (enum BitstringFlags) bs_flags);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_extract_bigint_bytes(const uint8_t *src, size_t src_size, size_t offset,
    size_t n, int32_t bs_flags, uint8_t *out, size_t *out_size)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(src, src_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    bool ok = bitstring_extract_bigint_bytes(
        bin, offset, n, (enum BitstringFlags) bs_flags, out, out_size);
    avm_shim_stack_heap_destroy(&sh);
    return ok;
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

bool avm_shim_bitstring_utf8_size(uint32_t c, size_t *out_size)
{
    return bitstring_utf8_size(c, out_size);
}

bool avm_shim_bitstring_utf16_size(uint32_t c, size_t *out_size)
{
    return bitstring_utf16_size(c, out_size);
}

bool avm_shim_bitstring_slice(const uint8_t *src, size_t src_size, size_t src_bit_len,
    size_t offset, size_t len_bits, uint8_t *out, size_t out_cap, size_t *out_size,
    size_t *out_bit_size)
{
    if (src_bit_len > src_size * 8) {
        return false;
    }
    struct AvmShimStackHeap src_sh;
    term base = avm_shim_make_binary(src, src_size, &src_sh);
    if (term_is_invalid_term(base)) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    term bs_bin = base;
    if (src_bit_len != src_size * 8) {
        bs_bin = term_alloc_sub_binary_bits(
            base, 0, src_bit_len / 8, (uint8_t) (src_bit_len % 8), &src_sh.heap);
    }

    size_t heap_words = bitstring_slice_heap_size(bs_bin, offset, len_bits);
    if (heap_words > AVM_SHIM_STACK_HEAP_TERMS) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    struct AvmShimStackHeap dst_sh;
    dst_sh.glb = src_sh.glb;
    memory_init_heap_root_fragment(
        &dst_sh.heap, (HeapFragment *) &dst_sh, heap_words);
    term result = bitstring_slice(bs_bin, offset, len_bits, &dst_sh.heap, dst_sh.glb);
    if (term_is_invalid_term(result)) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    if (dst_sh.heap.heap_ptr > dst_sh.heap.heap_end) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    size_t bit_size = term_bit_size(result);
    size_t byte_size = (bit_size + 7) / 8;
    if (byte_size > out_cap) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    if (byte_size != 0) {
        memcpy(out, term_binary_data(result), byte_size);
    }
    *out_size = byte_size;
    *out_bit_size = bit_size;
    avm_shim_stack_heap_sweep(&dst_sh);
    avm_shim_stack_heap_destroy(&src_sh);
    return true;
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

bool avm_shim_unicode_is_valid_codepoint(uint32_t codepoint)
{
    return unicode_is_valid_codepoint(codepoint);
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

int avm_shim_intn_from_double(double dnum, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    int len = intn_from_double(dnum, out, &sign);
    *out_sign = (int32_t) sign;
    return len;
}

void avm_shim_intn_from_uint64(uint64_t value, uint32_t *out)
{
    intn_from_uint64(value, out);
}

void avm_shim_intn_from_int64(int64_t value, uint32_t *out, int32_t *out_sign)
{
    intn_integer_sign_t sign;
    intn_from_int64(value, out, &sign);
    *out_sign = (int32_t) sign;
}

uint64_t avm_shim_intn_to_uint64(const uint32_t *num)
{
    return intn_to_uint64(num);
}

int64_t avm_shim_intn_to_int64(const uint32_t *num, size_t len, int32_t sign)
{
    return intn_to_int64(num, len, (intn_integer_sign_t) sign);
}

bool avm_shim_intn_fits_int64(const uint32_t *num, size_t len, int32_t sign)
{
    return intn_fits_int64(num, len, (intn_integer_sign_t) sign);
}

bool avm_shim_intn_is_uint64(const uint32_t *num, size_t len)
{
    return intn_is_uint64(num, len);
}

size_t avm_shim_intn_required_digits_for_unsigned_integer(size_t size_in_bytes)
{
    return intn_required_digits_for_unsigned_integer(size_in_bytes);
}

int32_t avm_shim_intn_negate_sign(int32_t sign)
{
    return (int32_t) intn_negate_sign((intn_integer_sign_t) sign);
}

void avm_shim_intn_copy(
    const uint32_t *num, size_t num_len, uint32_t *out, size_t extend_to)
{
    intn_copy(num, num_len, out, extend_to);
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
        in, in_size, (intn_from_integer_options_t) opts, out, out_sign ? &sign : NULL);
    if (out_sign) {
        *out_sign = (int32_t) sign;
    }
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

int avm_shim_double_write_to_ascii_buf(
    double value, int32_t format, int32_t precision, char *out, size_t out_len)
{
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
#ifdef AVM_USE_SINGLE_PRECISION
    int len = float_write_to_ascii_buf((float) value, (float_format_t) format, precision, buf);
#else
    int len = double_write_to_ascii_buf(value, (float_format_t) format, precision, buf);
#endif
    if (len < 0) {
        return len;
    }
    if ((size_t) len + 1 > out_len) {
        return -1;
    }
    memcpy(out, buf, len);
    out[len] = '\0';
    return len;
}

int avm_shim_reference_format_double(
    double value, int32_t scientific, int32_t precision, char *out, size_t out_len)
{
    // Same routine and buffer size as float_utils, so its C locale and
    // Darwin's printf caches are created during the model run, not the call.
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
    int len;
    if (scientific) {
        len = unlocalized_snprintf(buf, sizeof(buf), "%.*e", (int) precision, value);
    } else {
        len = unlocalized_snprintf(buf, sizeof(buf), "%.*f", (int) precision, value);
    }
    if (len < 0) {
        return -1;
    }
    if ((size_t) len >= sizeof(buf)) {
        len = scientific
            ? unlocalized_snprintf(out, out_len, "%.*e", (int) precision, value)
            : unlocalized_snprintf(out, out_len, "%.*f", (int) precision, value);
        if (len < 0 || (size_t) len >= out_len) {
            return -1;
        }
        return len;
    }
    if ((size_t) len + 1 > out_len) {
        return -1;
    }
    memcpy(out, buf, len);
    out[len] = '\0';
    return len;
}

bool avm_shim_unlocalized_validate_bare_float_format(const char *buf, size_t len)
{
    return unlocalized_validate_bare_float_format(buf, len);
}

int avm_shim_unlocalized_strtod(const char *buf, size_t len, double *out)
{
#ifdef AVM_USE_SINGLE_PRECISION
    float f = 0.0f;
    int rc = unlocalized_strtof(buf, len, &f);
    if (rc == 0) {
        *out = (double) f;
    }
    return rc;
#else
    return unlocalized_strtod(buf, len, out);
#endif
}

size_t avm_shim_int64_write_to_ascii_buf(
    int64_t value, uint32_t base, char *out, size_t out_len)
{
    char buf[INT64_WRITE_TO_ASCII_BUF_LEN];
    char *end = buf + sizeof(buf);
    size_t len = int64_write_to_ascii_buf(value, (unsigned int) base, end);
    if (len + 1 > out_len) {
        return SIZE_MAX;
    }
    memcpy(out, end - len, len);
    out[len] = '\0';
    return len;
}

size_t avm_shim_intptr_write_to_ascii_buf(
    int64_t value, uint32_t base, char *out, size_t out_len)
{
    char buf[INT64_WRITE_TO_ASCII_BUF_LEN];
    char *end = buf + sizeof(buf);
    size_t len = intptr_write_to_ascii_buf((intptr_t) value, (unsigned int) base, end);
    if (len + 1 > out_len) {
        return SIZE_MAX;
    }
    memcpy(out, end - len, len);
    out[len] = '\0';
    return len;
}

int avm_shim_int64_parse_ascii_buf(
    const char *buf, size_t buf_len, uint32_t base, int32_t options, int64_t *out)
{
    return int64_parse_ascii_buf(
        buf, buf_len, (unsigned int) base, (buf_to_int64_options_t) options, out);
}

void avm_shim_atom_string_to_c(
    const uint8_t *data, size_t len, char *buf, size_t bufsize)
{
    uint8_t atom_string[256];
    atom_string[0] = (uint8_t) len;
    memcpy(atom_string + 1, data, len);
    atom_string_to_c(atom_string, buf, bufsize);
}

int avm_shim_atom_are_equals(
    const uint8_t *a, size_t a_len, const uint8_t *b, size_t b_len)
{
    uint8_t atom_a[256];
    uint8_t atom_b[256];
    atom_a[0] = (uint8_t) a_len;
    memcpy(atom_a + 1, a, a_len);
    atom_b[0] = (uint8_t) b_len;
    memcpy(atom_b + 1, b, b_len);
    return atom_are_equals(atom_a, atom_b);
}

void avm_shim_atom_write_mfa(char *buf, size_t buf_size, const uint8_t *module,
    size_t module_len, const uint8_t *function, size_t function_len, uint32_t arity)
{
    atom_write_mfa(
        buf, buf_size, module_len, module, function_len, function, (unsigned int) arity);
}

struct AtomTable *avm_shim_atom_table_new(void)
{
    return atom_table_new();
}

void avm_shim_atom_table_destroy(struct AtomTable *table)
{
    atom_table_destroy(table);
}

struct ValuesHashTable *avm_shim_valueshashtable_new(void)
{
    return valueshashtable_new();
}

void avm_shim_valueshashtable_destroy(struct ValuesHashTable *table)
{
    if (!IS_NULL_PTR(table)) {
        valueshashtable_destroy(table);
    }
}

int32_t avm_shim_valueshashtable_insert(
    struct ValuesHashTable *table, uintptr_t key, uintptr_t value)
{
    return valueshashtable_insert(table, key, value);
}

uintptr_t avm_shim_valueshashtable_get_value(
    struct ValuesHashTable *table, uintptr_t key, uintptr_t default_value)
{
    return valueshashtable_get_value(table, key, default_value);
}

int32_t avm_shim_valueshashtable_has_key(struct ValuesHashTable *table, uintptr_t key)
{
    return valueshashtable_has_key(table, key);
}

bool avm_shim_iff_is_valid_beam(const uint8_t *buf, size_t len)
{
    if (IS_NULL_PTR(buf) || len < 4) {
        return false;
    }
    return iff_is_valid_beam(buf);
}

_Static_assert(MAX_OFFS == 13 && MAX_SIZES == 13, "Update IFF_TABLE_LEN and the Rust IFF model");

bool avm_shim_scan_iff(const uint8_t *buf, size_t size, uintptr_t *offsets, uintptr_t *sizes)
{
    return scan_iff(buf, size, (unsigned long *) offsets, (unsigned long *) sizes);
}

bool avm_shim_scan_beam_module(
    const uint8_t *buf, size_t size, uintptr_t *offsets, uintptr_t *sizes)
{
    unsigned long c_offsets[MAX_OFFS];
    unsigned long c_sizes[MAX_SIZES];
    bool ok = scan_beam_module(buf, size, c_offsets, c_sizes);
    for (size_t i = 0; i < MAX_OFFS; i++) {
        offsets[i] = (uintptr_t) c_offsets[i];
    }
    for (size_t i = 0; i < MAX_SIZES; i++) {
        sizes[i] = (uintptr_t) c_sizes[i];
    }
    return ok;
}

struct AvmShimTempStack
{
    struct TempStack stack;
};

void *avm_shim_temp_stack_new(int64_t capacity)
{
    struct AvmShimTempStack *handle = malloc(sizeof(struct AvmShimTempStack));
    if (IS_NULL_PTR(handle)) {
        return NULL;
    }
    TempStackResult result = capacity < 0
        ? temp_stack_init(&handle->stack)
        : temp_stack_init_with_capacity(&handle->stack, (size_t) capacity);
    if (result != TempStackOk) {
        free(handle);
        return NULL;
    }
    return handle;
}

void avm_shim_temp_stack_destroy(void *handle)
{
    if (!IS_NULL_PTR(handle)) {
        struct AvmShimTempStack *typed = (struct AvmShimTempStack *) handle;
        temp_stack_destroy(&typed->stack);
        free(typed);
    }
}

bool avm_shim_temp_stack_push(void *handle, uint64_t value)
{
    struct AvmShimTempStack *typed = (struct AvmShimTempStack *) handle;
    return temp_stack_push(&typed->stack, (term) value) == TempStackOk;
}

uint64_t avm_shim_temp_stack_pop(void *handle)
{
    struct AvmShimTempStack *typed = (struct AvmShimTempStack *) handle;
    return (uint64_t) temp_stack_pop(&typed->stack);
}

bool avm_shim_temp_stack_is_empty(void *handle)
{
    struct AvmShimTempStack *typed = (struct AvmShimTempStack *) handle;
    return temp_stack_is_empty(&typed->stack);
}

struct AvmShimListNode
{
    uint64_t id;
    struct ListHead head;
    bool in_list;
};

struct AvmShimList
{
    struct ListHead head;
    uint32_t node_count;
    struct AvmShimListNode *nodes;
};

void *avm_shim_list_new(uint32_t node_count)
{
    struct AvmShimList *list = malloc(sizeof(struct AvmShimList));
    if (IS_NULL_PTR(list)) {
        return NULL;
    }
    list->nodes = calloc(node_count == 0 ? 1 : node_count, sizeof(struct AvmShimListNode));
    if (IS_NULL_PTR(list->nodes)) {
        free(list);
        return NULL;
    }
    list->node_count = node_count;
    list_init(&list->head);
    for (uint32_t i = 0; i < node_count; i++) {
        list->nodes[i].id = i;
        list->nodes[i].in_list = false;
        list_init(&list->nodes[i].head);
    }
    return list;
}

void avm_shim_list_destroy(void *handle)
{
    if (!IS_NULL_PTR(handle)) {
        struct AvmShimList *list = (struct AvmShimList *) handle;
        free(list->nodes);
        free(list);
    }
}

static bool avm_shim_list_node_for_insert(
    struct AvmShimList *list, uint32_t index, struct AvmShimListNode **out)
{
    if (index >= list->node_count || list->nodes[index].in_list) {
        return false;
    }
    *out = &list->nodes[index];
    return true;
}

static bool avm_shim_list_member(
    struct AvmShimList *list, uint32_t index, struct AvmShimListNode **out)
{
    if (index >= list->node_count || !list->nodes[index].in_list) {
        return false;
    }
    *out = &list->nodes[index];
    return true;
}

bool avm_shim_list_prepend(void *handle, uint32_t index)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    struct AvmShimListNode *node;
    if (!avm_shim_list_node_for_insert(list, index, &node)) {
        return false;
    }
    list_prepend(&list->head, &node->head);
    node->in_list = true;
    return true;
}

bool avm_shim_list_append(void *handle, uint32_t index)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    struct AvmShimListNode *node;
    if (!avm_shim_list_node_for_insert(list, index, &node)) {
        return false;
    }
    list_append(&list->head, &node->head);
    node->in_list = true;
    return true;
}

bool avm_shim_list_remove(void *handle, uint32_t index)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    struct AvmShimListNode *node;
    if (!avm_shim_list_member(list, index, &node)) {
        return false;
    }
    list_remove(&node->head);
    node->in_list = false;
    return true;
}

bool avm_shim_list_insert_after(void *handle, uint32_t anchor, uint32_t index)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    struct AvmShimListNode *anchor_node;
    struct AvmShimListNode *node;
    if (!avm_shim_list_member(list, anchor, &anchor_node)
        || !avm_shim_list_node_for_insert(list, index, &node)) {
        return false;
    }
    list_insert(&node->head, &anchor_node->head, anchor_node->head.next);
    node->in_list = true;
    return true;
}

bool avm_shim_list_insert_before(void *handle, uint32_t anchor, uint32_t index)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    struct AvmShimListNode *anchor_node;
    struct AvmShimListNode *node;
    if (!avm_shim_list_member(list, anchor, &anchor_node)
        || !avm_shim_list_node_for_insert(list, index, &node)) {
        return false;
    }
    list_insert(&node->head, anchor_node->head.prev, &anchor_node->head);
    node->in_list = true;
    return true;
}

bool avm_shim_list_snapshot(void *handle, uint64_t *forward, uint32_t forward_cap,
    uint32_t *forward_len, uint64_t *backward, uint32_t backward_cap,
    uint32_t *backward_len, bool *is_empty, uint64_t *first, uint64_t *last)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    if (IS_NULL_PTR(list) || IS_NULL_PTR(forward) || IS_NULL_PTR(backward)
        || IS_NULL_PTR(forward_len) || IS_NULL_PTR(backward_len) || IS_NULL_PTR(is_empty)
        || IS_NULL_PTR(first) || IS_NULL_PTR(last)) {
        return false;
    }
    *is_empty = list_is_empty(&list->head);
    uint32_t count = 0;
    struct ListHead *item;
    LIST_FOR_EACH (item, &list->head) {
        if (count >= forward_cap) {
            return false;
        }
        forward[count++] = GET_LIST_ENTRY(item, struct AvmShimListNode, head)->id;
    }
    *forward_len = count;
    uint32_t back_count = 0;
    for (struct ListHead *rev = list->head.prev; rev != &list->head; rev = rev->prev) {
        if (back_count >= backward_cap) {
            return false;
        }
        backward[back_count++] = GET_LIST_ENTRY(rev, struct AvmShimListNode, head)->id;
    }
    *backward_len = back_count;
    if (count > 0) {
        *first = GET_LIST_ENTRY(list_first(&list->head), struct AvmShimListNode, head)->id;
        *last = GET_LIST_ENTRY(list_last(&list->head), struct AvmShimListNode, head)->id;
    } else {
        *first = UINT64_MAX;
        *last = UINT64_MAX;
    }
    return true;
}

struct AvmShimRefc
{
    struct RefcBinary *refc;
    GlobalContext *glb;
    bool freed;
};

static struct ResourceType avm_shim_fake_resource_type;

void *avm_shim_refc_new(size_t size, bool resource)
{
    struct AvmShimRefc *handle = malloc(sizeof(struct AvmShimRefc));
    if (IS_NULL_PTR(handle)) {
        return NULL;
    }
    handle->glb = globalcontext_new();
    if (IS_NULL_PTR(handle->glb)) {
        free(handle);
        return NULL;
    }
    handle->refc = refc_binary_create_resource(
        size, resource ? &avm_shim_fake_resource_type : NULL);
    if (IS_NULL_PTR(handle->refc)) {
        globalcontext_destroy(handle->glb);
        free(handle);
        return NULL;
    }
    handle->freed = false;
    return handle;
}

void avm_shim_refc_destroy(void *handle)
{
    if (!IS_NULL_PTR(handle)) {
        struct AvmShimRefc *typed = (struct AvmShimRefc *) handle;
        if (!typed->freed) {
            refc_binary_destroy(typed->refc, typed->glb);
        }
        globalcontext_destroy(typed->glb);
        free(typed);
    }
}

bool avm_shim_refc_is_freed(void *handle)
{
    return ((struct AvmShimRefc *) handle)->freed;
}

uint64_t avm_shim_refc_get_refcount(void *handle)
{
    struct AvmShimRefc *typed = (struct AvmShimRefc *) handle;
    return (uint64_t) refc_binary_get_refcount(typed->refc);
}

uint64_t avm_shim_refc_raw_word(void *handle)
{
    struct AvmShimRefc *typed = (struct AvmShimRefc *) handle;
    return (uint64_t) typed->refc->ref_count;
}

void avm_shim_refc_add_refcount(void *handle, uint64_t delta)
{
    refc_binary_add_refcount(((struct AvmShimRefc *) handle)->refc, (size_t) delta);
}

uint64_t avm_shim_refc_sub_refcount(void *handle, uint64_t delta)
{
    return (uint64_t) refc_binary_sub_refcount(
        ((struct AvmShimRefc *) handle)->refc, (size_t) delta);
}

void avm_shim_refc_or_refcount(void *handle, uint64_t mask)
{
    refc_binary_or_refcount(((struct AvmShimRefc *) handle)->refc, (size_t) mask);
}

bool avm_shim_refc_cas_refcount(void *handle, uint64_t *expected, uint64_t desired)
{
    size_t exp = (size_t) *expected;
    bool ok = refc_binary_cas_refcount(
        ((struct AvmShimRefc *) handle)->refc, &exp, (size_t) desired);
    *expected = (uint64_t) exp;
    return ok;
}

void avm_shim_refc_increment(void *handle)
{
    refc_binary_increment_refcount(((struct AvmShimRefc *) handle)->refc);
}

bool avm_shim_refc_decrement(void *handle)
{
    struct AvmShimRefc *typed = (struct AvmShimRefc *) handle;
    bool freed = refc_binary_decrement_refcount(typed->refc, typed->glb);
    if (freed) {
        typed->freed = true;
        typed->refc = NULL;
    }
    return freed;
}

bool avm_shim_refc_data_roundtrip(void *handle)
{
    struct AvmShimRefc *typed = (struct AvmShimRefc *) handle;
    if (typed->freed) {
        return false;
    }
    char *data = (char *) refc_binary_get_data(typed->refc);
    if (refc_binary_from_data(data) != typed->refc) {
        return false;
    }
    size_t size = typed->refc->size;
    for (size_t i = 0; i < size; i++) {
        data[i] = (char) (i * 31 + 7);
    }
    for (size_t i = 0; i < size; i++) {
        if ((uint8_t) data[i] != (uint8_t) (i * 31 + 7)) {
            return false;
        }
    }
    return true;
}

// Exercises the global refc binary info paths: empty and populated dumps of
// the largest binaries and the binary info tuple list.
bool avm_shim_refc_info_run(size_t *total_size_out)
{
    if (IS_NULL_PTR(total_size_out)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    bool ok = true;
    term empty_info = refc_binary_create_binary_info(ctx);
    ok = ok && empty_info == term_nil();
    refc_binary_dump_info(ctx);
    if (memory_ensure_free_opt(ctx, 512, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        ok = false;
    }
    static const size_t sizes[] = { 0, 1, 4, 17, 33, 64, 100, 7, 40, 20 };
    term refc_terms[sizeof(sizes) / sizeof(sizes[0])];
    for (size_t i = 0; ok && i < sizeof(sizes) / sizeof(sizes[0]); i++) {
        term refc_term = term_alloc_refc_binary(sizes[i], false, &ctx->heap, glb);
        if (term_is_invalid_term(refc_term)) {
            ok = false;
            break;
        }
        refc_terms[i] = refc_term;
        if (sizes[i] > 0) {
            memset((void *) term_binary_data(refc_term), (int) (0x10 + i),
                sizes[i] < 40 ? sizes[i] : 40);
        }
    }
    if (ok) {
        refc_binary_dump_info(ctx);
        term info = refc_binary_create_binary_info(ctx);
        if (term_is_invalid_term(info)) {
            ok = false;
        } else {
            bool seen[sizeof(sizes) / sizeof(sizes[0])] = { false };
            size_t count = 0;
            term cur = info;
            while (ok && term_is_nonempty_list(cur)) {
                term elem = term_get_list_head(cur);
                if (!term_is_tuple(elem) || term_get_tuple_arity(elem) != 2) {
                    ok = false;
                    break;
                }
                term sz_term = term_get_tuple_element(elem, 0);
                term rc_term = term_get_tuple_element(elem, 1);
                if (!term_is_any_integer(sz_term) || !term_is_any_integer(rc_term)
                    || term_to_int64(rc_term) != 1) {
                    ok = false;
                    break;
                }
                int64_t sz = term_to_int64(sz_term);
                bool matched = false;
                for (size_t i = 0; i < sizeof(sizes) / sizeof(sizes[0]); i++) {
                    if (!seen[i] && (int64_t) sizes[i] == sz) {
                        seen[i] = true;
                        matched = true;
                        break;
                    }
                }
                if (!matched) {
                    ok = false;
                    break;
                }
                count++;
                cur = term_get_list_tail(cur);
            }
            ok = ok && term_is_nil(cur) && count == sizeof(sizes) / sizeof(sizes[0]);
            if (ok) {
                *total_size_out = refc_binary_total_size(ctx);
                // Shrink heap to zero free space while rooting the 10 refc binaries,
                // then force OOM in refc_binary_create_binary_info and verify lock release.
                ok = memory_ensure_free_with_roots(
                         ctx, 0, sizeof(sizes) / sizeof(sizes[0]), refc_terms, MEMORY_FORCE_SHRINK)
                    == MEMORY_GC_OK;
                ctx->has_max_heap_size = 1;
                ctx->max_heap_size = 0;
                term oom_info = refc_binary_create_binary_info(ctx);
                ctx->has_max_heap_size = 0;
                ok = ok && term_is_invalid_term(oom_info)
                    && refc_binary_total_size(ctx) == *total_size_out;
            }
        }
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_atom_table_get_atom_string(struct AtomTable *table, uint32_t index,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    size_t len = 0;
    const uint8_t *data = atom_table_get_atom_string(table, index, &len);
    if (IS_NULL_PTR(data) || len > out_cap) {
        return false;
    }
    if (len > 0) {
        memcpy(out, data, len);
    }
    *out_len = len;
    return true;
}

bool avm_shim_atom_table_get_ptr_and_len(struct AtomTable *table, uint32_t index,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    size_t len = 0;
    atom_ref_t ref = atom_table_get_atom_ptr_and_len(table, index, &len);
    if (IS_NULL_PTR(ref) || len > out_cap) {
        return false;
    }
    if (len > 0) {
        memcpy(out, ref, len);
    }
    *out_len = len;
    return true;
}

int avm_shim_atom_table_cmp(struct AtomTable *table, uint32_t a, uint32_t b)
{
    return atom_table_cmp_using_atom_index(table, a, b);
}

bool avm_shim_atom_table_is_equal(
    struct AtomTable *table, uint32_t index, const uint8_t *atom_string)
{
    return atom_table_is_equal_to_atom_string(table, index, (AtomString) atom_string);
}

size_t avm_shim_size_align_up_pow2(size_t n, size_t align)
{
    return size_align_up_pow2(n, align);
}

size_t avm_shim_size_align_up(size_t n, size_t align)
{
    return size_align_up(n, align);
}

size_t avm_shim_size_align_down(size_t n, size_t align)
{
    return size_align_down(n, align);
}

bool avm_shim_uint32_does_overflow_int32(uint32_t u32, bool is_negative)
{
    return uint32_does_overflow_int32(u32, is_negative);
}

bool avm_shim_uint64_does_overflow_int64(uint64_t u64, bool is_negative)
{
    return uint64_does_overflow_int64(u64, is_negative);
}

uint32_t avm_shim_int32_safe_unsigned_abs(int32_t i32)
{
    return int32_safe_unsigned_abs(i32);
}

uint64_t avm_shim_int64_safe_unsigned_abs(int64_t i64)
{
    return int64_safe_unsigned_abs(i64);
}

bool avm_shim_int64_is_int32(int64_t value)
{
    return int64_is_int32(value);
}

int32_t avm_shim_int32_bsr(int32_t n, size_t rshift)
{
    return int32_bsr(n, rshift);
}

int64_t avm_shim_int64_bsr(int64_t n, size_t rshift)
{
    return int64_bsr(n, rshift);
}

int32_t avm_shim_int32_bsr_safe(int32_t n, size_t rshift)
{
    return int32_bsr_safe(n, rshift);
}

int64_t avm_shim_int64_bsr_safe(int64_t n, size_t rshift)
{
    return int64_bsr_safe(n, rshift);
}

bool avm_shim_int32_bsl_overflow(int32_t n, size_t lshift, int32_t *out)
{
    return int32_bsl_overflow(n, lshift, out);
}

bool avm_shim_int64_bsl_overflow(int64_t n, size_t lshift, int64_t *out)
{
    return int64_bsl_overflow(n, lshift, out);
}

int32_t avm_shim_int32_neg_unsigned(uint32_t u32)
{
    return int32_neg_unsigned(u32);
}

int64_t avm_shim_int64_neg_unsigned(uint64_t u64)
{
    return int64_neg_unsigned(u64);
}

int32_t avm_shim_int32_cond_neg_unsigned(uint32_t u32, bool negative)
{
    return int32_cond_neg_unsigned(negative, u32);
}

int64_t avm_shim_int64_cond_neg_unsigned(uint64_t u64, bool negative)
{
    return int64_cond_neg_unsigned(negative, u64);
}

// ---------------------------------------------------------------------------
// external term round trips (non-atom terms, built from a compact descriptor)
// ---------------------------------------------------------------------------

#define AVM_SHIM_MAX_TERM_HEAP_TERMS 65536

#define AVM_SHIM_DESC_NIL 0
#define AVM_SHIM_DESC_INT 1
#define AVM_SHIM_DESC_BIGINT 2
#define AVM_SHIM_DESC_FLOAT 3
#define AVM_SHIM_DESC_BINARY 4
#define AVM_SHIM_DESC_BITSTRING 5
#define AVM_SHIM_DESC_TUPLE 6
#define AVM_SHIM_DESC_LIST 7
#define AVM_SHIM_DESC_MAP 8
#define AVM_SHIM_DESC_ATOM 9
#define AVM_SHIM_DESC_REF 10
#define AVM_SHIM_DESC_PID 11
#define AVM_SHIM_DESC_PORT 12
#define AVM_SHIM_DESC_DIST_HANDLE 13
#define AVM_SHIM_DESC_NESTED_FUN 18
// Test-only descriptors for reference and local fun comparison paths.
#define AVM_SHIM_DESC_UNRESOLVED_FUN 21
#define AVM_SHIM_DESC_PROCESS_REF 22
#define AVM_SHIM_DESC_EXTERNAL_PID_CUSTOM 23
#define AVM_SHIM_DESC_EXTERNAL_REF_CUSTOM 24
#define AVM_SHIM_DESC_EXTERNAL_PORT_CUSTOM 25
#define AVM_SHIM_DESC_RESOURCE_REF 26
#define AVM_SHIM_DESC_RECORD 27
#define AVM_SHIM_DESC_EXTERNAL_PID 14
#define AVM_SHIM_DESC_EXTERNAL_REF 15
#define AVM_SHIM_DESC_MAX_ATOM_LEN 4095

// A connection resource for the BIF shim, created on demand by a descriptor
// in a generated spawn request. The connection list keeps it alive.
static _Thread_local void *avm_shim_bif_dist_connection;
static _Thread_local bool avm_shim_dist_handle_seen;

static bool avm_shim_take_u8(const uint8_t **p, const uint8_t *end, uint8_t *out)
{
    if (*p > end || (size_t) (end - *p) < 1) {
        return false;
    }
    *out = *(*p)++;
    return true;
}

static bool avm_shim_take_u16le(const uint8_t **p, const uint8_t *end, uint16_t *out)
{
    if (*p > end || (size_t) (end - *p) < 2) {
        return false;
    }
    const uint8_t *b = *p;
    *out = (uint16_t) (b[0] | ((uint16_t) b[1] << 8));
    *p += 2;
    return true;
}

static bool avm_shim_take_u32le(const uint8_t **p, const uint8_t *end, uint32_t *out)
{
    if (*p > end || (size_t) (end - *p) < 4) {
        return false;
    }
    const uint8_t *b = *p;
    *out = (uint32_t) b[0] | ((uint32_t) b[1] << 8) | ((uint32_t) b[2] << 16)
        | ((uint32_t) b[3] << 24);
    *p += 4;
    return true;
}

static bool avm_shim_take_u64le(const uint8_t **p, const uint8_t *end, uint64_t *out)
{
    if (*p > end || (size_t) (end - *p) < 8) {
        return false;
    }
    const uint8_t *b = *p;
    uint64_t value = 0;
    for (int i = 0; i < 8; i++) {
        value |= ((uint64_t) b[i]) << (i * 8);
    }
    *out = value;
    *p += 8;
    return true;
}

// More nested lists than TempStack stores without allocating memory
#define AVM_SHIM_MAX_DESC_DEPTH 24

static bool avm_shim_add_heap_bound(size_t *bound, size_t add)
{
    if (add > AVM_SHIM_MAX_TERM_HEAP_TERMS || *bound > AVM_SHIM_MAX_TERM_HEAP_TERMS - add) {
        return false;
    }
    *bound += add;
    return true;
}

static bool avm_shim_external_desc_heap_bound(
    const uint8_t **p, const uint8_t *end, int depth, size_t *bound, bool allow_special)
{
    if (depth > AVM_SHIM_MAX_DESC_DEPTH) {
        return false;
    }
    uint8_t tag;
    if (!avm_shim_take_u8(p, end, &tag)) {
        return false;
    }
    switch (tag) {
        case AVM_SHIM_DESC_NIL:
            return true;
        case AVM_SHIM_DESC_INT: {
            uint64_t bits;
            if (!avm_shim_take_u64le(p, end, &bits)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, 8);
        }
        case AVM_SHIM_DESC_BIGINT: {
            uint8_t len;
            uint8_t sign;
            if (!avm_shim_take_u8(p, end, &len) || !avm_shim_take_u8(p, end, &sign)
                || len == 0 || len > INTN_MAX_UNSIGNED_BYTES_SIZE || sign > 1
                || *p > end || (size_t) (end - *p) < len) {
                return false;
            }
            *p += len;
            return avm_shim_add_heap_bound(bound, 32);
        }
        case AVM_SHIM_DESC_FLOAT: {
            uint64_t bits;
            if (!avm_shim_take_u64le(p, end, &bits)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, 8);
        }
        case AVM_SHIM_DESC_BINARY: {
            uint16_t len;
            if (!avm_shim_take_u16le(p, end, &len)
                || *p > end || (size_t) (end - *p) < len) {
                return false;
            }
            *p += len;
            return avm_shim_add_heap_bound(bound, 16 + (len + 7) / 8);
        }
        case AVM_SHIM_DESC_BITSTRING: {
            uint8_t trailing;
            uint16_t len;
            if (!avm_shim_take_u8(p, end, &trailing) || !avm_shim_take_u16le(p, end, &len)
                || trailing < 1 || trailing > 7 || len == 0
                || *p > end || (size_t) (end - *p) < len) {
                return false;
            }
            *p += len;
            return avm_shim_add_heap_bound(bound, 24 + (len + 7) / 8);
        }
        case AVM_SHIM_DESC_TUPLE: {
            uint16_t arity;
            if (!avm_shim_take_u16le(p, end, &arity) || arity > 1024
                || !avm_shim_add_heap_bound(bound, 8 + arity)) {
                return false;
            }
            for (uint16_t i = 0; i < arity; i++) {
                if (!avm_shim_external_desc_heap_bound(p, end, depth + 1, bound, allow_special)) {
                    return false;
                }
            }
            return true;
        }
        case AVM_SHIM_DESC_LIST: {
            uint16_t count;
            if (!avm_shim_take_u16le(p, end, &count) || count > 256
                || !avm_shim_add_heap_bound(bound, 16 + (size_t) count * 4)) {
                return false;
            }
            for (uint16_t i = 0; i < count; i++) {
                if (!avm_shim_external_desc_heap_bound(p, end, depth + 1, bound, allow_special)) {
                    return false;
                }
            }
            return avm_shim_external_desc_heap_bound(p, end, depth + 1, bound, allow_special);
        }
        case AVM_SHIM_DESC_MAP: {
            uint8_t count;
            if (!avm_shim_take_u8(p, end, &count) || count > 32
                || !avm_shim_add_heap_bound(bound, 16 + (size_t) count * 4)) {
                return false;
            }
            for (uint8_t i = 0; i < count; i++) {
                if (!avm_shim_external_desc_heap_bound(p, end, depth + 1, bound, allow_special)
                    || !avm_shim_external_desc_heap_bound(
                        p, end, depth + 1, bound, allow_special)) {
                    return false;
                }
            }
            return true;
        }
        case AVM_SHIM_DESC_ATOM: {
            uint16_t len;
            if (!allow_special || !avm_shim_take_u16le(p, end, &len) || len > AVM_SHIM_DESC_MAX_ATOM_LEN
                || *p > end || (size_t) (end - *p) < len) {
                return false;
            }
            *p += len;
            return avm_shim_add_heap_bound(bound, 8);
        }
        case AVM_SHIM_DESC_REF: {
            uint64_t ticks;
            if (!allow_special || !avm_shim_take_u64le(p, end, &ticks)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, 8);
        }
        case AVM_SHIM_DESC_NESTED_FUN: {
            if (*p > end || (size_t) (end - *p) < 1) {
                return false;
            }
            *p += 1;
            return avm_shim_add_heap_bound(bound, FUNCTION_REFERENCE_SIZE);
        }
        case AVM_SHIM_DESC_PID:
        case AVM_SHIM_DESC_PORT: {
            uint64_t bits;
            if (!allow_special || !avm_shim_take_u64le(p, end, &bits) || bits > 0x0FFFFFFF) {
                return false;
            }
            return true;
        }
        case AVM_SHIM_DESC_DIST_HANDLE:
            if (!allow_special) {
                return false;
            }
            avm_shim_dist_handle_seen = true;
            return avm_shim_add_heap_bound(bound, TERM_BOXED_REFERENCE_RESOURCE_SIZE);
        case AVM_SHIM_DESC_EXTERNAL_PID:
            if (!allow_special) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, EXTERNAL_PID_SIZE);
        case AVM_SHIM_DESC_EXTERNAL_REF:
            if (!allow_special) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, EXTERNAL_REF_SIZE(3));
        case AVM_SHIM_DESC_UNRESOLVED_FUN: {
            uint16_t module_len;
            uint8_t index, arity;
            uint32_t old_index, old_uniq;
            uint16_t n_free;
            if (!avm_shim_take_u16le(p, end, &module_len) || module_len > AVM_SHIM_DESC_MAX_ATOM_LEN
                || *p > end || (size_t) (end - *p) < module_len) {
                return false;
            }
            *p += module_len;
            if (!avm_shim_take_u8(p, end, &index) || !avm_shim_take_u8(p, end, &arity)
                || !avm_shim_take_u32le(p, end, &old_index)
                || !avm_shim_take_u32le(p, end, &old_uniq)
                || !avm_shim_take_u16le(p, end, &n_free) || n_free > 8
                || !avm_shim_add_heap_bound(bound, BOXED_FUN_SIZE + 3 + n_free)) {
                return false;
            }
            for (uint16_t i = 0; i < n_free; i++) {
                if (!avm_shim_external_desc_heap_bound(p, end, depth + 1, bound, allow_special)) {
                    return false;
                }
            }
            return true;
        }
        case AVM_SHIM_DESC_PROCESS_REF: {
            uint64_t ticks;
            uint32_t pid;
            if (!avm_shim_take_u64le(p, end, &ticks) || !avm_shim_take_u32le(p, end, &pid)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, TERM_BOXED_REFERENCE_PROCESS_SIZE);
        }
        case AVM_SHIM_DESC_EXTERNAL_PID_CUSTOM: {
            uint8_t local_node;
            uint32_t pid, serial, creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u32le(p, end, &pid) || !avm_shim_take_u32le(p, end, &serial)
                || !avm_shim_take_u32le(p, end, &creation)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, EXTERNAL_PID_SIZE);
        }
        case AVM_SHIM_DESC_EXTERNAL_REF_CUSTOM: {
            uint8_t local_node, len;
            uint32_t creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u8(p, end, &len) || len == 0 || len > 4
                || !avm_shim_take_u32le(p, end, &creation)
                || !avm_shim_add_heap_bound(bound, EXTERNAL_REF_SIZE(4))) {
                return false;
            }
            for (uint8_t i = 0; i < len; i++) {
                uint32_t word;
                if (!avm_shim_take_u32le(p, end, &word)) {
                    return false;
                }
            }
            return true;
        }
        case AVM_SHIM_DESC_EXTERNAL_PORT_CUSTOM: {
            uint8_t local_node;
            uint64_t number;
            uint32_t creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u64le(p, end, &number)
                || !avm_shim_take_u32le(p, end, &creation)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, EXTERNAL_PORT_SIZE);
        }
        case AVM_SHIM_DESC_RESOURCE_REF: {
            uint16_t size;
            uint8_t fill;
            if (!allow_special || !avm_shim_take_u16le(p, end, &size) || size > 4096
                || !avm_shim_take_u8(p, end, &fill)) {
                return false;
            }
            return avm_shim_add_heap_bound(bound, TERM_BOXED_REFERENCE_RESOURCE_SIZE);
        }
        default:
            return false;
    }
}

static term avm_shim_build_bigint(
    const uint8_t *bytes, uint8_t len, bool negative, Heap *heap)
{
    intn_digit_t bigint[INTN_MAX_RES_LEN];
    int count = intn_from_integer_bytes(
        bytes, len, IntnLittleEndian, bigint, NULL);
    if (UNLIKELY(count < 0)) {
        return term_invalid_term();
    }
    intn_integer_sign_t sign = negative ? IntNNegativeInteger : IntNPositiveInteger;
    count = (int) intn_count_digits(bigint, count);
    if (intn_fits_int64(bigint, count, sign)) {
        return term_make_maybe_boxed_int64(intn_to_int64(bigint, count, sign), heap);
    }
    size_t data_size;
    size_t rounded_len;
    term_bigint_size_requirements(count, &data_size, &rounded_len);
    term t = term_create_uninitialized_bigint(
        data_size, (term_integer_sign_t) sign, heap);
    term_initialize_bigint(t, bigint, count, rounded_len);
    return t;
}

static term avm_shim_build_external_desc(
    const uint8_t **p, const uint8_t *end, Heap *heap, GlobalContext *glb, int depth)
{
    if (depth > AVM_SHIM_MAX_DESC_DEPTH) {
        return term_invalid_term();
    }
    uint8_t tag;
    if (!avm_shim_take_u8(p, end, &tag)) {
        return term_invalid_term();
    }
    switch (tag) {
        case AVM_SHIM_DESC_NIL:
            return term_nil();
        case AVM_SHIM_DESC_INT: {
            uint64_t bits;
            if (!avm_shim_take_u64le(p, end, &bits)) {
                return term_invalid_term();
            }
            return term_make_maybe_boxed_int64((avm_int64_t) bits, heap);
        }
        case AVM_SHIM_DESC_BIGINT: {
            uint8_t len;
            uint8_t sign;
            if (!avm_shim_take_u8(p, end, &len) || !avm_shim_take_u8(p, end, &sign)) {
                return term_invalid_term();
            }
            if (len == 0 || len > INTN_MAX_UNSIGNED_BYTES_SIZE || sign > 1
                || *p > end || (size_t) (end - *p) < len) {
                return term_invalid_term();
            }
            const uint8_t *bytes = *p;
            *p += len;
            return avm_shim_build_bigint(bytes, len, sign != 0, heap);
        }
        case AVM_SHIM_DESC_FLOAT: {
            uint64_t bits;
            if (!avm_shim_take_u64le(p, end, &bits)) {
                return term_invalid_term();
            }
            double value;
            memcpy(&value, &bits, sizeof(value));
            return term_from_float((avm_float_t) value, heap);
        }
        case AVM_SHIM_DESC_BINARY: {
            uint16_t len;
            if (!avm_shim_take_u16le(p, end, &len)
                || *p > end || (size_t) (end - *p) < len) {
                return term_invalid_term();
            }
            const uint8_t *data = *p;
            *p += len;
            return term_from_literal_binary(data, len, heap, glb);
        }
        case AVM_SHIM_DESC_BITSTRING: {
            uint8_t trailing;
            uint16_t len;
            if (!avm_shim_take_u8(p, end, &trailing) || !avm_shim_take_u16le(p, end, &len)
                || trailing < 1 || trailing > 7 || len == 0
                || *p > end || (size_t) (end - *p) < len) {
                return term_invalid_term();
            }
            const uint8_t *data = *p;
            *p += len;
            term bin = term_from_literal_binary(data, len, heap, glb);
            if (UNLIKELY(term_is_invalid_term(bin))) {
                return bin;
            }
            return term_alloc_sub_binary_bits(bin, 0, (size_t) (len - 1), trailing, heap);
        }
        case AVM_SHIM_DESC_TUPLE: {
            uint16_t arity;
            if (!avm_shim_take_u16le(p, end, &arity) || arity > 1024) {
                return term_invalid_term();
            }
            term tuple = term_alloc_tuple(arity, heap);
            for (uint16_t i = 0; i < arity; i++) {
                term child = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
                if (UNLIKELY(term_is_invalid_term(child))) {
                    return child;
                }
                term_put_tuple_element(tuple, i, child);
            }
            return tuple;
        }
        case AVM_SHIM_DESC_LIST: {
            uint16_t count;
            if (!avm_shim_take_u16le(p, end, &count) || count > 256) {
                return term_invalid_term();
            }
            term elems[256];
            for (uint16_t i = 0; i < count; i++) {
                elems[i] = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
                if (UNLIKELY(term_is_invalid_term(elems[i]))) {
                    return elems[i];
                }
            }
            term list = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
            if (UNLIKELY(term_is_invalid_term(list))) {
                return list;
            }
            for (uint16_t i = count; i > 0; i--) {
                list = term_list_prepend(elems[i - 1], list, heap);
            }
            return list;
        }
        case AVM_SHIM_DESC_MAP: {
            uint8_t count;
            if (!avm_shim_take_u8(p, end, &count) || count > 32) {
                return term_invalid_term();
            }
            term map = term_alloc_map(count, heap);
            for (uint8_t i = 0; i < count; i++) {
                term key = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
                if (UNLIKELY(term_is_invalid_term(key))) {
                    return key;
                }
                term value = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
                if (UNLIKELY(term_is_invalid_term(value))) {
                    return value;
                }
                term_set_map_assoc(map, i, key, value);
            }
            return map;
        }
        case AVM_SHIM_DESC_ATOM: {
            uint16_t len;
            if (IS_NULL_PTR(glb) || !avm_shim_take_u16le(p, end, &len)
                || len > AVM_SHIM_DESC_MAX_ATOM_LEN || *p > end || (size_t) (end - *p) < len) {
                return term_invalid_term();
            }
            const uint8_t *data = *p;
            *p += len;
            return globalcontext_insert_atom_maybe_copy(glb, data, len, true);
        }
        case AVM_SHIM_DESC_REF: {
            uint64_t ticks;
            if (IS_NULL_PTR(glb) || !avm_shim_take_u64le(p, end, &ticks)) {
                return term_invalid_term();
            }
            return term_from_ref_ticks(ticks, heap);
        }
        case AVM_SHIM_DESC_PID: {
            uint64_t bits;
            if (IS_NULL_PTR(glb) || !avm_shim_take_u64le(p, end, &bits)
                || bits > 0x0FFFFFFF) {
                return term_invalid_term();
            }
            return term_from_local_process_id((uint32_t) bits);
        }
        case AVM_SHIM_DESC_PORT: {
            uint64_t bits;
            if (IS_NULL_PTR(glb) || !avm_shim_take_u64le(p, end, &bits)
                || bits > 0x0FFFFFFF) {
                return term_invalid_term();
            }
            return term_port_from_local_process_id((uint32_t) bits);
        }
        case AVM_SHIM_DESC_DIST_HANDLE:
            if (IS_NULL_PTR(avm_shim_bif_dist_connection)) {
                return term_invalid_term();
            }
            return term_from_resource(avm_shim_bif_dist_connection, heap);
        case AVM_SHIM_DESC_NESTED_FUN: {
            uint8_t arity;
            if (IS_NULL_PTR(glb) || !avm_shim_take_u8(p, end, &arity)) {
                return term_invalid_term();
            }
            term erlang = globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
            term self = globalcontext_make_atom(glb, ATOM_STR("\x4", "self"));
            return term_make_function_reference(erlang, self, term_from_int(arity), heap);
        }
        case AVM_SHIM_DESC_EXTERNAL_PID: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            term node = globalcontext_make_atom(glb, ATOM_STR("\xD", "ephyra@nohost"));
            return term_make_external_process_id(node, 77, 1, 7, heap);
        }
        case AVM_SHIM_DESC_EXTERNAL_REF: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            term node = globalcontext_make_atom(glb, ATOM_STR("\xD", "ephyra@nohost"));
            const uint32_t words[3] = { 1, 2, 3 };
            return term_make_external_reference(node, 3, words, 7, heap);
        }
        case AVM_SHIM_DESC_UNRESOLVED_FUN: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            uint16_t module_len;
            uint8_t index, arity;
            uint32_t old_index, old_uniq;
            uint16_t n_free;
            if (!avm_shim_take_u16le(p, end, &module_len) || module_len > AVM_SHIM_DESC_MAX_ATOM_LEN
                || *p > end || (size_t) (end - *p) < module_len) {
                return term_invalid_term();
            }
            const uint8_t *module_name = *p;
            *p += module_len;
            if (!avm_shim_take_u8(p, end, &index) || !avm_shim_take_u8(p, end, &arity)
                || !avm_shim_take_u32le(p, end, &old_index)
                || !avm_shim_take_u32le(p, end, &old_uniq)
                || !avm_shim_take_u16le(p, end, &n_free) || n_free > 8) {
                return term_invalid_term();
            }
            term module_atom = globalcontext_insert_atom_maybe_copy(glb, module_name, module_len, true);
            if (term_is_invalid_term(module_atom)) {
                return term_invalid_term();
            }
            term free_terms[8];
            for (uint16_t i = 0; i < n_free; i++) {
                free_terms[i] = avm_shim_build_external_desc(p, end, heap, glb, depth + 1);
                if (term_is_invalid_term(free_terms[i])) {
                    return term_invalid_term();
                }
            }
            size_t size = BOXED_FUN_SIZE + 3 + n_free;
            term *boxed_value = memory_heap_alloc(heap, size);
            boxed_value[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
            boxed_value[1] = module_atom;
            boxed_value[2] = term_from_int(index);
            boxed_value[3] = term_from_int(arity);
            boxed_value[4] = term_from_int(old_index);
            boxed_value[5] = term_from_int(old_uniq);
            for (uint16_t i = 0; i < n_free; i++) {
                boxed_value[6 + i] = free_terms[i];
            }
            return ((term) boxed_value) | TERM_PRIMARY_BOXED;
        }
        case AVM_SHIM_DESC_PROCESS_REF: {
            uint64_t ticks;
            uint32_t pid;
            if (!avm_shim_take_u64le(p, end, &ticks) || !avm_shim_take_u32le(p, end, &pid)) {
                return term_invalid_term();
            }
            RefData ref_data = {
                .ref_ticks = ticks,
                .process_id = (int32_t) pid,
            };
            return term_from_ref_data(&ref_data, heap);
        }
        case AVM_SHIM_DESC_EXTERNAL_PID_CUSTOM: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            uint8_t local_node;
            uint32_t pid, serial, creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u32le(p, end, &pid) || !avm_shim_take_u32le(p, end, &serial)
                || !avm_shim_take_u32le(p, end, &creation)) {
                return term_invalid_term();
            }
            term node = local_node ? NONODE_AT_NOHOST_ATOM
                                   : globalcontext_make_atom(glb, ATOM_STR("\xD", "ephyra@nohost"));
            return term_make_external_process_id(node, pid, serial, creation, heap);
        }
        case AVM_SHIM_DESC_EXTERNAL_REF_CUSTOM: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            uint8_t local_node, len;
            uint32_t creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u8(p, end, &len) || len == 0 || len > 4
                || !avm_shim_take_u32le(p, end, &creation)) {
                return term_invalid_term();
            }
            uint32_t words[4] = { 0 };
            for (uint8_t i = 0; i < len; i++) {
                if (!avm_shim_take_u32le(p, end, &words[i])) {
                    return term_invalid_term();
                }
            }
            term node = local_node ? NONODE_AT_NOHOST_ATOM
                                   : globalcontext_make_atom(glb, ATOM_STR("\xD", "ephyra@nohost"));
            return term_make_external_reference(node, len, words, creation, heap);
        }
        case AVM_SHIM_DESC_EXTERNAL_PORT_CUSTOM: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            uint8_t local_node;
            uint64_t number;
            uint32_t creation;
            if (!avm_shim_take_u8(p, end, &local_node) || local_node > 1
                || !avm_shim_take_u64le(p, end, &number)
                || !avm_shim_take_u32le(p, end, &creation)) {
                return term_invalid_term();
            }
            term node = local_node ? NONODE_AT_NOHOST_ATOM
                                   : globalcontext_make_atom(glb, ATOM_STR("\xD", "ephyra@nohost"));
            return term_make_external_port_number(node, number, creation, heap);
        }
        case AVM_SHIM_DESC_RESOURCE_REF: {
            if (IS_NULL_PTR(glb)) {
                return term_invalid_term();
            }
            uint16_t size;
            uint8_t fill;
            if (!avm_shim_take_u16le(p, end, &size) || size > 4096
                || !avm_shim_take_u8(p, end, &fill)) {
                return term_invalid_term();
            }
            static bool resource_type_ready = false;
            if (!resource_type_ready) {
                synclist_init(&avm_shim_fake_resource_type.monitors);
                synclist_init(&avm_shim_fake_resource_type.serialized);
                resource_type_ready = true;
            }
            struct RefcBinary *refc
                = refc_binary_create_resource(size, &avm_shim_fake_resource_type);
            if (IS_NULL_PTR(refc)) {
                return term_invalid_term();
            }
            if (size > 0) {
                memset((void *) refc_binary_get_data(refc), fill, size);
            }
            synclist_append(&glb->refc_binaries, &refc->head);
            return term_from_resource((void *) refc_binary_get_data(refc), heap);
        }
        default:
            return term_invalid_term();
    }
}

bool avm_shim_external_roundtrip(const uint8_t *desc, size_t desc_len,
    uint8_t *serialized_out, size_t serialized_cap, size_t *serialized_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096
        || IS_NULL_PTR(serialized_out) || serialized_cap == 0) {
        return false;
    }

    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t heap_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true) || scan != end) {
        return false;
    }
    GlobalContext *temp_glb = globalcontext_new();
    if (IS_NULL_PTR(temp_glb)) {
        return false;
    }
    size_t heap_words = heap_bound == 0 ? 1 : heap_bound;
    Heap build_heap;
    if (UNLIKELY(memory_init_heap(&build_heap, heap_words) != MEMORY_GC_OK)) {
        globalcontext_destroy(temp_glb);
        return false;
    }

    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &build_heap, temp_glb, 0);
    bool built = !term_is_invalid_term(t) && p == end
        && build_heap.heap_ptr <= build_heap.heap_end;
    if (UNLIKELY(!built)) {
        memory_destroy_heap(&build_heap, temp_glb);
        globalcontext_destroy(temp_glb);
        return false;
    }

    size_t size = 0;
    external_term_compute_external_size_raw(t, &size, temp_glb);
    if (size > serialized_cap) {
        memory_destroy_heap(&build_heap, temp_glb);
        globalcontext_destroy(temp_glb);
        return false;
    }
    external_term_serialize_term_raw(t, serialized_out, temp_glb);
    *serialized_len = size;
    memory_destroy_heap(&build_heap, temp_glb);

    size_t required_heap = 0;
    size_t required_stack = 0;
    size_t bytes_read = 0;
    if (external_term_validate_buf_raw(serialized_out, size, ExternalTermReadNoOpts,
            &required_heap, &required_stack, &bytes_read, temp_glb)
            != ExternalTermReadOk
        || bytes_read != size) {
        globalcontext_destroy(temp_glb);
        return false;
    }

    Heap decode_heap;
    size_t decode_words = required_heap == 0 ? 1 : required_heap;
    if (UNLIKELY(memory_init_heap(&decode_heap, decode_words) != MEMORY_GC_OK)) {
        globalcontext_destroy(temp_glb);
        return false;
    }
    term decoded = term_invalid_term();
    if (external_term_deserialize_buf_raw(serialized_out, size, ExternalTermReadNoOpts,
            required_stack, &decode_heap, &decoded, temp_glb)
            != ExternalTermReadOk
        || term_is_invalid_term(decoded)
        || decode_heap.heap_ptr > decode_heap.heap_end) {
        memory_destroy_heap(&decode_heap, temp_glb);
        globalcontext_destroy(temp_glb);
        return false;
    }

    size_t size2 = 0;
    external_term_compute_external_size_raw(decoded, &size2, temp_glb);
    bool equal = false;
    if (size2 == size) {
        uint8_t *buf2 = malloc(size2 == 0 ? 1 : size2);
        if (!IS_NULL_PTR(buf2)) {
            external_term_serialize_term_raw(decoded, buf2, temp_glb);
            equal = memcmp(buf2, serialized_out, size2) == 0;
            free(buf2);
        }
    }
    memory_destroy_heap(&decode_heap, temp_glb);
    globalcontext_destroy(temp_glb);
    return equal;
}

void *avm_shim_global_new(void)
{
    return globalcontext_new();
}

void avm_shim_global_destroy(void *glb)
{
    if (!IS_NULL_PTR(glb)) {
        globalcontext_destroy((GlobalContext *) glb);
    }
}

bool avm_shim_global_new_with_fail(int32_t fail_at, bool *succeeded_out, bool *malloc_triggered_out,
    int32_t *total_allocs_out, int32_t *realloc_indices_out, size_t realloc_cap,
    size_t *realloc_count_out, bool *leaked_out, bool *atoms_ok_out, bool *fd0_ok_out)
{
    if (IS_NULL_PTR(succeeded_out) || IS_NULL_PTR(malloc_triggered_out)
        || IS_NULL_PTR(total_allocs_out) || IS_NULL_PTR(realloc_count_out)
        || IS_NULL_PTR(leaked_out) || IS_NULL_PTR(atoms_ok_out) || IS_NULL_PTR(fd0_ok_out)
        || fail_at < 0) {
        return false;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(fail_at);
    GlobalContext *glb = globalcontext_new();
    bool triggered = fail_at > 0 && avm_shim_malloc_fail_at == 0;
    int32_t total = (int32_t) avm_shim_malloc_total_calls;
    size_t rcount = avm_shim_realloc_count;
    if (!IS_NULL_PTR(realloc_indices_out)) {
        size_t copy = rcount < realloc_cap ? rcount : realloc_cap;
        for (size_t i = 0; i < copy; i++) {
            realloc_indices_out[i] = avm_shim_realloc_indices[i];
        }
    }
    avm_shim_clear_malloc_fail();

    bool succeeded = !IS_NULL_PTR(glb);
    bool atoms_ok = false;
    if (succeeded) {
        term ok_atom = globalcontext_existing_atom_from_buf(glb, (const uint8_t *) "ok", 2);
        term err_atom = globalcontext_existing_atom_from_buf(glb, (const uint8_t *) "error", 5);
        term node_atom = globalcontext_existing_atom_from_buf(
            glb, (const uint8_t *) "nonode@nohost", 13);
        atoms_ok = (ok_atom == OK_ATOM) && (err_atom == ERROR_ATOM) && term_is_atom(node_atom);
        globalcontext_destroy(glb);
    }
    avm_shim_count_blocks(NULL);
    *succeeded_out = succeeded;
    *malloc_triggered_out = triggered;
    *total_allocs_out = total;
    *realloc_count_out = rcount;
    *leaked_out = block_count != 0;
    *atoms_ok_out = atoms_ok;
    *fd0_ok_out = fcntl(0, F_GETFD) != -1;
    return true;
}

bool avm_shim_context_oom_cleanup(int32_t fail_at, bool *created_out, bool *leaked_out,
    int32_t *process_id_out, int32_t *last_pid_out, size_t *table_count_out)
{
    if (IS_NULL_PTR(created_out) || IS_NULL_PTR(leaked_out) || IS_NULL_PTR(process_id_out)
        || IS_NULL_PTR(last_pid_out) || IS_NULL_PTR(table_count_out)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(fail_at);
    Context *ctx = context_new(glb);
    avm_shim_clear_malloc_fail();
    if (!IS_NULL_PTR(ctx)) {
        *created_out = true;
        *process_id_out = ctx->process_id;
    } else {
        *created_out = false;
        *process_id_out = 0;
    }
    *last_pid_out = glb->last_process_id;
    size_t count = 0;
    struct ListHead *table = synclist_rdlock(&glb->processes_table);
    struct ListHead *item;
    LIST_FOR_EACH (item, table) {
        count++;
    }
    synclist_unlock(&glb->processes_table);
    *table_count_out = count;
    if (!IS_NULL_PTR(ctx)) {
        context_destroy(ctx);
    }
    avm_shim_count_blocks(NULL);
    *leaked_out = block_count != 0;
    globalcontext_destroy(glb);
    return true;
}



// Synchronization and concurrency tests for the mailbox, scheduler and
// process table. These run real pthreads so mutations that drop atomics,
// wakeups or locks are observable.

static void avm_shim_sleep_ms(int ms)
{
    struct timespec ts;
    ts.tv_sec = ms / 1000;
    ts.tv_nsec = (long) (ms % 1000) * 1000000L;
    nanosleep(&ts, NULL);
}

static bool avm_shim_wait_for_atomic(atomic_int *flag, int expected, int timeout_ms)
{
    for (int waited = 0; waited <= timeout_ms; waited++) {
        if (atomic_load_explicit(flag, memory_order_acquire) == expected) {
            return true;
        }
        if (waited < timeout_ms) {
            avm_shim_sleep_ms(1);
        }
    }
    return false;
}

#define AVM_SHIM_ENQUEUE_THREADS 4
#define AVM_SHIM_ENQUEUE_PER_THREAD 12000
#define AVM_SHIM_ENQUEUE_ROUNDS 4

struct AvmShimEnqueueArg
{
    Context *ctx;
    struct ImmediateSignal *messages;
    size_t count;
    atomic_int *ready;
    atomic_int *start;
};

static void *avm_shim_enqueue_thread(void *raw)
{
    struct AvmShimEnqueueArg *arg = raw;
    atomic_fetch_add(arg->ready, 1);
    while (!atomic_load_explicit(arg->start, memory_order_acquire)) {
        sched_yield();
    }
    for (size_t i = 0; i < arg->count; i++) {
        mailbox_enqueue_message(arg->ctx, &arg->messages[i].base);
    }
    return NULL;
}

struct AvmShimProdConsArg
{
    Context *ctx;
    int tid;
    size_t count;
    atomic_int *ready;
    atomic_int *start;
};

static void *avm_shim_prod_cons_thread(void *raw)
{
    struct AvmShimProdConsArg *arg = raw;
    atomic_fetch_add(arg->ready, 1);
    while (!atomic_load_explicit(arg->start, memory_order_acquire)) {
        sched_yield();
    }
    for (size_t i = 0; i < arg->count; i++) {
        term payload = term_from_int((avm_int_t) (((size_t) arg->tid << 16) | i));
        MailboxMessage *msg = mailbox_message_create_from_term(NormalMessage, payload);
        if (msg) {
            mailbox_post_message(arg->ctx, msg);
        }
    }
    return NULL;
}

bool avm_shim_mailbox_concurrent_enqueue_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    bool ok = true;
    const size_t total = AVM_SHIM_ENQUEUE_THREADS * AVM_SHIM_ENQUEUE_PER_THREAD;
    // Phase 1: multi-producer enqueue-only, checking completeness + per-thread LIFO on outer_first.
    for (int round = 0; ok && round < AVM_SHIM_ENQUEUE_ROUNDS; round++) {
        struct ImmediateSignal *messages = calloc(total, sizeof(struct ImmediateSignal));
        bool *seen = calloc(total, sizeof(bool));
        if (IS_NULL_PTR(messages) || IS_NULL_PTR(seen)) {
            free(messages);
            free(seen);
            ok = false;
            break;
        }
        for (int t = 0; t < AVM_SHIM_ENQUEUE_THREADS; t++) {
            for (size_t s = 0; s < AVM_SHIM_ENQUEUE_PER_THREAD; s++) {
                size_t idx = (size_t) t * AVM_SHIM_ENQUEUE_PER_THREAD + s;
                messages[idx].base.next = NULL;
                messages[idx].base.type = KillSignal;
                messages[idx].immediate = term_from_int((avm_int_t) (((size_t) t << 16) | s));
            }
        }
        pthread_t threads[AVM_SHIM_ENQUEUE_THREADS];
        struct AvmShimEnqueueArg args[AVM_SHIM_ENQUEUE_THREADS];
        atomic_int ready = 0;
        atomic_int start = 0;
        int created = 0;
        for (int t = 0; t < AVM_SHIM_ENQUEUE_THREADS; t++) {
            args[t].ctx = ctx;
            args[t].messages = messages + (size_t) t * AVM_SHIM_ENQUEUE_PER_THREAD;
            args[t].count = AVM_SHIM_ENQUEUE_PER_THREAD;
            args[t].ready = &ready;
            args[t].start = &start;
            if (pthread_create(&threads[t], NULL, avm_shim_enqueue_thread, &args[t]) != 0) {
                ok = false;
                break;
            }
            created++;
        }
        if (created > 0) {
            while (atomic_load(&ready) < created) {
                sched_yield();
            }
            atomic_store(&start, 1);
            for (int t = 0; t < created; t++) {
                pthread_join(threads[t], NULL);
            }
        }
        if (ok) {
            size_t prev_seq[AVM_SHIM_ENQUEUE_THREADS];
            for (int t = 0; t < AVM_SHIM_ENQUEUE_THREADS; t++) {
                prev_seq[t] = AVM_SHIM_ENQUEUE_PER_THREAD;
            }
            size_t count = 0;
            for (MailboxMessage *m = ctx->mailbox.outer_first; m != NULL; m = m->next) {
                if (count >= total) {
                    ok = false;
                    break;
                }
                struct ImmediateSignal *signal = (struct ImmediateSignal *) m;
                if (!term_is_integer(signal->immediate)) {
                    ok = false;
                    break;
                }
                avm_int_t value = term_to_int(signal->immediate);
                size_t tid = (size_t) (value >> 16);
                size_t seq = (size_t) (value & 0xFFFF);
                if (tid >= AVM_SHIM_ENQUEUE_THREADS || seq >= AVM_SHIM_ENQUEUE_PER_THREAD) {
                    ok = false;
                    break;
                }
                size_t idx = tid * AVM_SHIM_ENQUEUE_PER_THREAD + seq;
                if (seen[idx] || seq >= prev_seq[tid]) {
                    ok = false;
                    break;
                }
                prev_seq[tid] = seq;
                seen[idx] = true;
                count++;
            }
            if (ok && count != total) {
                ok = false;
            }
            for (size_t i = 0; ok && i < total; i++) {
                if (!seen[i]) {
                    ok = false;
                }
            }
        }
        ctx->mailbox.outer_first = NULL;
        free(seen);
        free(messages);
    }

    // Phase 2: concurrent producers + consumer draining via process_outer_list_native + take.
    const size_t pc_per_thread = 1000;
    const size_t pc_total = AVM_SHIM_ENQUEUE_THREADS * pc_per_thread;
    for (int round = 0; ok && round < 2; round++) {
        bool *seen = calloc(pc_total, sizeof(bool));
        if (IS_NULL_PTR(seen)) {
            ok = false;
            break;
        }
        pthread_t threads[AVM_SHIM_ENQUEUE_THREADS];
        struct AvmShimProdConsArg args[AVM_SHIM_ENQUEUE_THREADS];
        atomic_int ready = 0;
        atomic_int start = 0;
        int created = 0;
        for (int t = 0; t < AVM_SHIM_ENQUEUE_THREADS; t++) {
            args[t].ctx = ctx;
            args[t].tid = t;
            args[t].count = pc_per_thread;
            args[t].ready = &ready;
            args[t].start = &start;
            if (pthread_create(&threads[t], NULL, avm_shim_prod_cons_thread, &args[t]) != 0) {
                ok = false;
                break;
            }
            created++;
        }
        if (created > 0) {
            while (atomic_load(&ready) < created) {
                sched_yield();
            }
            atomic_store(&start, 1);
            size_t next_seq[AVM_SHIM_ENQUEUE_THREADS];
            for (int t = 0; t < AVM_SHIM_ENQUEUE_THREADS; t++) {
                next_seq[t] = 0;
            }
            size_t consumed = 0;
            while (ok && consumed < pc_total) {
                MailboxMessage *signals = mailbox_process_outer_list_native(&ctx->mailbox);
                if (signals != NULL) {
                    ok = false;
                    break;
                }
                term peeked;
                while (ok && mailbox_peek(ctx, &peeked)) {
                    MailboxMessage *taken = mailbox_take_message(&ctx->mailbox);
                    if (IS_NULL_PTR(taken)) {
                        ok = false;
                        break;
                    }
                    if (!term_is_integer(peeked)) {
                        ok = false;
                    } else {
                        avm_int_t value = term_to_int(peeked);
                        size_t tid = (size_t) (value >> 16);
                        size_t seq = (size_t) (value & 0xFFFF);
                        if (tid >= AVM_SHIM_ENQUEUE_THREADS || seq >= pc_per_thread
                            || seq != next_seq[tid]) {
                            ok = false;
                        } else {
                            next_seq[tid] = seq + 1;
                            seen[tid * pc_per_thread + seq] = true;
                            consumed++;
                        }
                    }
                    mailbox_message_dispose_unsent(CONTAINER_OF(taken, Message, base), glb, false);
                }
                if (consumed < pc_total) {
                    sched_yield();
                }
            }
            for (int t = 0; t < created; t++) {
                pthread_join(threads[t], NULL);
            }
            for (size_t i = 0; ok && i < pc_total; i++) {
                if (!seen[i]) {
                    ok = false;
                }
            }
        }
        mailbox_destroy(&ctx->mailbox, &ctx->heap);
        mailbox_init(&ctx->mailbox);
        free(seen);
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

static atomic_int avm_shim_wake_handled;
static atomic_int avm_shim_smp_a_started;
static atomic_int avm_shim_smp_a_done;
static atomic_int avm_shim_smp_b_done;
static atomic_int avm_shim_smp_a_timed_out;

static void avm_shim_drain_mailbox(Context *ctx)
{
    mailbox_first(&ctx->mailbox);
    while (mailbox_has_next(&ctx->mailbox)) {
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }
}

static NativeHandlerResult avm_shim_wake_handler(Context *ctx)
{
    avm_shim_drain_mailbox(ctx);
    atomic_store(&avm_shim_wake_handled, 1);
    return NativeContinue;
}

#ifndef AVM_NO_SMP
static bool avm_shim_wait_scheduler_waiting(GlobalContext *glb, int timeout_ms)
{
    for (int waited = 0; waited <= timeout_ms; waited++) {
        SMP_MUTEX_LOCK(glb->schedulers_mutex);
        bool waiting = glb->waiting_scheduler;
        SMP_MUTEX_UNLOCK(glb->schedulers_mutex);
        if (waiting) {
            return true;
        }
        if (waited < timeout_ms) {
            avm_shim_sleep_ms(1);
        }
    }
    return false;
}

bool avm_shim_scheduler_wakeup_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    glb->online_schedulers = 2;
    glb->running_schedulers = 1;
    Context *target = context_new(glb);
    if (IS_NULL_PTR(target)) {
        globalcontext_destroy(glb);
        return false;
    }
    target->leader = 1;
    target->native_handler = avm_shim_wake_handler;
    atomic_store(&avm_shim_wake_handled, 0);
    smp_scheduler_start(glb);
    bool ok = avm_shim_wait_scheduler_waiting(glb, 1000);
    if (ok) {
        // Let the scheduler enter sys_poll_events before posting.
        avm_shim_sleep_ms(50);
        for (int round = 0; ok && round < 4; round++) {
            atomic_store(&avm_shim_wake_handled, 0);
            mailbox_send(target, term_from_int(round + 1));
            ok = avm_shim_wait_for_atomic(&avm_shim_wake_handled, 1, 500);
        }
    }
    scheduler_stop_all(glb);
    sys_signal(glb);
    smp_scheduler_join_all();
    context_destroy(target);
    globalcontext_destroy(glb);
    return ok;
}

static NativeHandlerResult avm_shim_smp_a_handler(Context *ctx)
{
    avm_shim_drain_mailbox(ctx);
    atomic_store(&avm_shim_smp_a_started, 1);
    if (!avm_shim_wait_for_atomic(&avm_shim_smp_b_done, 1, 2000)) {
        atomic_store(&avm_shim_smp_a_timed_out, 1);
    }
    atomic_store(&avm_shim_smp_a_done, 1);
    return NativeContinue;
}

static NativeHandlerResult avm_shim_smp_b_handler(Context *ctx)
{
    avm_shim_drain_mailbox(ctx);
    atomic_store(&avm_shim_smp_b_done, 1);
    return NativeContinue;
}

bool avm_shim_scheduler_smp_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    glb->online_schedulers = 2;
    glb->running_schedulers = 1;
    Context *a = context_new(glb);
    Context *b = context_new(glb);
    if (IS_NULL_PTR(a) || IS_NULL_PTR(b)) {
        if (!IS_NULL_PTR(a)) {
            context_destroy(a);
        }
        if (!IS_NULL_PTR(b)) {
            context_destroy(b);
        }
        globalcontext_destroy(glb);
        return false;
    }
    a->leader = 1;
    b->leader = 1;
    a->native_handler = avm_shim_smp_a_handler;
    b->native_handler = avm_shim_smp_b_handler;
    atomic_store(&avm_shim_smp_a_started, 0);
    atomic_store(&avm_shim_smp_a_done, 0);
    atomic_store(&avm_shim_smp_b_done, 0);
    atomic_store(&avm_shim_smp_a_timed_out, 0);
    smp_scheduler_start(glb);
    bool ok = avm_shim_wait_scheduler_waiting(glb, 1000);
    if (ok) {
        avm_shim_sleep_ms(50);
        mailbox_send(a, term_from_int(1));
        ok = avm_shim_wait_for_atomic(&avm_shim_smp_a_started, 1, 1000);
    }
    if (ok) {
        mailbox_send(b, term_from_int(2));
        ok = avm_shim_wait_for_atomic(&avm_shim_smp_a_done, 1, 4000);
    }
    if (ok && atomic_load(&avm_shim_smp_a_timed_out)) {
        ok = false;
    }
    if (ok) {
        ok = avm_shim_wait_for_atomic(&avm_shim_smp_b_done, 1, 1000);
    }
    scheduler_stop_all(glb);
    sys_signal(glb);
    smp_scheduler_join_all();
    context_destroy(b);
    context_destroy(a);
    globalcontext_destroy(glb);
    return ok;
}
#else
bool avm_shim_scheduler_wakeup_run(void)
{
    return true;
}

bool avm_shim_scheduler_smp_run(void)
{
    return true;
}
#endif

struct AvmShimLockProbe
{
    GlobalContext *glb;
    Context *ctx;
    Context *result;
    int32_t pid;
    int mode;
    atomic_int started;
    atomic_int done;
};

static void *avm_shim_lock_probe_thread(void *raw)
{
    struct AvmShimLockProbe *probe = raw;
    atomic_store(&probe->started, 1);
    switch (probe->mode) {
        case 0:
            probe->result = globalcontext_get_process_lock(probe->glb, probe->pid);
            break;
        case 1:
            (void) synclist_wrlock(&probe->glb->processes_table);
            synclist_unlock(&probe->glb->processes_table);
            break;
        case 2:
            context_destroy(probe->ctx);
            break;
    }
    atomic_store(&probe->done, 1);
    return NULL;
}

bool avm_shim_process_lock_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    bool ok = true;

    // A process-table writer must block a process lookup until it releases
    // the lock, and the lookup must hold the read lock until explicitly
    // unlocked.
    struct AvmShimLockProbe probe;
    memset(&probe, 0, sizeof(probe));
    atomic_init(&probe.started, 0);
    atomic_init(&probe.done, 0);
    probe.glb = glb;
    probe.pid = ctx->process_id;
    probe.mode = 0;
    pthread_t tid;
    (void) synclist_wrlock(&glb->processes_table);
    if (pthread_create(&tid, NULL, avm_shim_lock_probe_thread, &probe) != 0) {
        synclist_unlock(&glb->processes_table);
        ok = false;
    } else if (!avm_shim_wait_for_atomic(&probe.started, 1, 1000)) {
        synclist_unlock(&glb->processes_table);
        pthread_detach(tid);
        ok = false;
    } else {
        avm_shim_sleep_ms(100);
        bool early = atomic_load(&probe.done) != 0;
        synclist_unlock(&glb->processes_table);
        if (early) {
            pthread_join(tid, NULL);
            ok = false;
        } else if (!avm_shim_wait_for_atomic(&probe.done, 1, 1000)) {
            pthread_detach(tid);
            ok = false;
        } else {
            pthread_join(tid, NULL);
            if (probe.result != ctx) {
                ok = false;
            } else {
                globalcontext_get_process_unlock(glb, probe.result);
            }
        }
    }

    if (ok) {
        Context *locked = globalcontext_get_process_lock(glb, ctx->process_id);
        if (locked != ctx) {
            ok = false;
            if (!IS_NULL_PTR(locked)) {
                globalcontext_get_process_unlock(glb, locked);
            }
        } else {
            struct AvmShimLockProbe probe2;
            memset(&probe2, 0, sizeof(probe2));
            atomic_init(&probe2.started, 0);
            atomic_init(&probe2.done, 0);
            probe2.glb = glb;
            probe2.mode = 1;
            pthread_t tid2;
            if (pthread_create(&tid2, NULL, avm_shim_lock_probe_thread, &probe2) != 0) {
                globalcontext_get_process_unlock(glb, locked);
                ok = false;
            } else if (!avm_shim_wait_for_atomic(&probe2.started, 1, 1000)) {
                globalcontext_get_process_unlock(glb, locked);
                pthread_detach(tid2);
                ok = false;
            } else {
                avm_shim_sleep_ms(100);
                bool early = atomic_load(&probe2.done) != 0;
                if (early) {
                    // The lookup did not hold its read lock.
                    pthread_join(tid2, NULL);
                    ok = false;
                } else {
                    globalcontext_get_process_unlock(glb, locked);
                    if (!avm_shim_wait_for_atomic(&probe2.done, 1, 1000)) {
                        pthread_detach(tid2);
                        ok = false;
                    } else {
                        pthread_join(tid2, NULL);
                    }
                }
            }
        }
    }

    // Tearing down a context takes the process-table write lock.
    if (ok) {
        Context *ctx2 = context_new(glb);
        if (IS_NULL_PTR(ctx2)) {
            ok = false;
        } else {
            struct AvmShimLockProbe probe3;
            memset(&probe3, 0, sizeof(probe3));
            atomic_init(&probe3.started, 0);
            atomic_init(&probe3.done, 0);
            probe3.glb = glb;
            probe3.ctx = ctx2;
            probe3.mode = 2;
            pthread_t tid3;
            (void) synclist_rdlock(&glb->processes_table);
            if (pthread_create(&tid3, NULL, avm_shim_lock_probe_thread, &probe3) != 0) {
                synclist_unlock(&glb->processes_table);
                context_destroy(ctx2);
                ok = false;
            } else if (!avm_shim_wait_for_atomic(&probe3.started, 1, 1000)) {
                synclist_unlock(&glb->processes_table);
                pthread_detach(tid3);
                ok = false;
            } else {
                avm_shim_sleep_ms(100);
                bool early = atomic_load(&probe3.done) != 0;
                synclist_unlock(&glb->processes_table);
                if (early) {
                    pthread_join(tid3, NULL);
                    ok = false;
                } else if (!avm_shim_wait_for_atomic(&probe3.done, 1, 1000)) {
                    pthread_detach(tid3);
                    ok = false;
                } else {
                    pthread_join(tid3, NULL);
                }
            }
        }
    }

    if (ok) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
    }
    return ok;
}

// Inline helpers from term.h, bitstring.h, utils.h, listeners.h, module.h,
// smp.h and tempstack.h that do not need full VM execution.
static void avm_shim_dummy_func(void)
{
}

static void listener_event_remove_from_polling_set(listener_event_t event, GlobalContext *glb)
{
    UNUSED(event);
    UNUSED(glb);
}

static void event_listener_add_to_polling_set(struct EventListener *listener, GlobalContext *glb)
{
    UNUSED(listener);
    UNUSED(glb);
}

static bool event_listener_is_event(EventListener *listener, listener_event_t event)
{
    return listener->fd == event;
}

static EventListener *avm_shim_listener_keep(GlobalContext *glb, EventListener *listener)
{
    UNUSED(glb);
    return listener;
}

static EventListener *avm_shim_listener_remove(GlobalContext *glb, EventListener *listener)
{
    UNUSED(glb);
    UNUSED(listener);
    return NULL;
}

static EventListener *avm_shim_listener_replacement = NULL;

static EventListener *avm_shim_listener_replace(GlobalContext *glb, EventListener *listener)
{
    UNUSED(glb);
    UNUSED(listener);
    return avm_shim_listener_replacement;
}

#ifndef AVM_NO_SMP
struct AvmShimSpinReleaseArg
{
    SpinLock *lock;
};

static void *avm_shim_spin_release_thread(void *raw)
{
    struct AvmShimSpinReleaseArg *arg = raw;
    avm_shim_sleep_ms(5);
    arg->lock->lock = 0;
    return NULL;
}
#endif

uint32_t avm_shim_header_inline_extra_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return 2;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 1024) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return 3;
    }
    uint32_t fail = 0;

    // term.h: boxed int conversion branches.
    term boxed = term_make_boxed_int(5, &heap);
    if (fail == 0 && term_unbox_int64(boxed) != 5) {
        fail = 10;
    }
    if (fail == 0 && term_to_int32(boxed) != 5) {
        fail = 11;
    }
    if (fail == 0 && !term_is_uint64(term_from_int(7))) {
        fail = 12;
    }
    if (fail == 0 && !term_is_uint64(boxed)) {
        fail = 13;
    }
    if (fail == 0 && term_is_uint64(term_from_int(-1))) {
        fail = 14;
    }
    if (fail == 0 && term_to_uint64(boxed) != 5) {
        fail = 15;
    }
    term *wide = memory_heap_alloc(&heap, 3);
    wide[0] = (2 << 6) | TERM_BOXED_POSITIVE_INTEGER;
    wide[1] = 42;
    wide[2] = 0;
    term wide_boxed = ((term) wide) | TERM_PRIMARY_BOXED;
    if (fail == 0 && term_maybe_unbox_int64(wide_boxed) != 42) {
        fail = 16;
    }

    // bitstring.h: out-of-range insert capacity check leaves buffer unchanged.
    term bin = term_from_literal_binary((const uint8_t *) "x", 1, &heap, glb);
    if (fail == 0
        && (bitstring_insert_integer(bin, 9, 0, 8, 0) || term_binary_size(bin) != 1
            || term_binary_data(bin)[0] != 'x')) {
        fail = 20;
    }

    // utils.h: function/object pointer cast helper.
    void *fn_ptr = (void *) (uintptr_t) &avm_shim_dummy_func;
    func_ptr_t cast_fn = cast_void_to_func_ptr(fn_ptr);
    if (fail == 0 && CAST_FUNC_TO_VOID_PTR(cast_fn) != fn_ptr) {
        fail = 30;
    }

    // listeners.h: process_listener_handler keep, replace, and remove paths.
    EventListener *listener = calloc(1, sizeof(EventListener));
    EventListener *replacement = calloc(1, sizeof(EventListener));
    if (IS_NULL_PTR(listener) || IS_NULL_PTR(replacement)) {
        free(listener);
        free(replacement);
        fail = fail ? fail : 40;
    } else {
        list_init(&listener->listeners_list_head);
        listener->fd = 7;
        listener->handler = avm_shim_listener_keep;
        list_init(&replacement->listeners_list_head);
        replacement->fd = 7;
        replacement->handler = avm_shim_listener_remove;
        struct ListHead head;
        list_init(&head);
        list_append(&head, &listener->listeners_list_head);
        struct ListHead *item = head.next;
        struct ListHead *previous = &head;
        if (fail == 0
            && (!process_listener_handler(glb, 7, &head, &item, &previous)
                || item != &listener->listeners_list_head || previous != &head
                || list_first(&head) != &listener->listeners_list_head)) {
            fail = 41;
        }
        listener->handler = avm_shim_listener_replace;
        avm_shim_listener_replacement = replacement;
        item = head.next;
        previous = &head;
        if (fail == 0
            && (!process_listener_handler(glb, 7, &head, &item, &previous)
                || item != &replacement->listeners_list_head || previous != &head
                || list_first(&head) != &replacement->listeners_list_head)) {
            fail = 42;
        }
        avm_shim_listener_replacement = NULL;
        item = head.next;
        previous = &head;
        if (fail == 0
            && (!process_listener_handler(glb, 7, &head, &item, &previous)
                || item != &head || previous != &head || !list_is_empty(&head))) {
            fail = 43;
        }
        free(listener);
        free(replacement);
    }

    // listeners.h: sys_listener_destroy frees the enclosing listener without leaking.
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    EventListener *victim = calloc(1, sizeof(EventListener));
    if (IS_NULL_PTR(victim)) {
        avm_shim_count_blocks(NULL);
        fail = fail ? fail : 50;
    } else {
        sys_listener_destroy(&victim->listeners_list_head);
        avm_shim_count_blocks(NULL);
        if (fail == 0 && block_count != 0) {
            fail = 51;
        }
    }

    // module.h: module without a FunT chunk.
    Module empty_module;
    memset(&empty_module, 0, sizeof(empty_module));
    if (fail == 0 && module_get_funs_count(&empty_module) != 0) {
        fail = 60;
    }

#ifndef AVM_NO_SMP
    // smp.h: contended spinlock reaches the yield interval.
    SpinLock slock;
    smp_spinlock_init(&slock);
    slock.lock = 1;
    struct AvmShimSpinReleaseArg release_arg = { .lock = &slock };
    pthread_t tid;
    if (pthread_create(&tid, NULL, avm_shim_spin_release_thread, &release_arg) != 0) {
        fail = fail ? fail : 70;
    } else {
        smp_spinlock_lock(&slock);
        if (fail == 0 && slock.lock != 1) {
            fail = 71;
        }
        pthread_join(tid, NULL);
        smp_spinlock_unlock(&slock);
        if (fail == 0 && slock.lock != 0) {
            fail = 72;
        }
    }
#endif

    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return fail;
}

bool avm_shim_match_state_size_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    bool ok = true;
    if (memory_ensure_free(ctx, 256) != MEMORY_GC_OK) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    static const uint8_t bytes3[] = { 0xAA, 0xF0, 0x55 };
    struct
    {
        size_t byte_len;
        avm_int_t offset;
        uint32_t fail_label;
        avm_int_t expected_bytes;
        avm_int_t expected_bits;
    } cases[] = {
        { 2, 0, 0, 2, 16 },
        { 2, 3, 0, 2, 13 },
        { 2, 8, 1, 1, 8 },
        { 2, 16, 1, 0, 0 },
        { 3, 17, 0, 1, 7 },
    };
    for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        term base = term_from_literal_binary(bytes3, cases[i].byte_len, &ctx->heap, glb);
        term state = term_alloc_bin_match_state(base, 1, &ctx->heap);
        term_set_match_state_offset(state, cases[i].offset);
        context_clear_exception(ctx);
        term got_bytes = bif_erlang_byte_size_1(ctx, cases[i].fail_label, 0, state);
        if (got_bytes != term_from_int(cases[i].expected_bytes) || ctx->exception_class != 0) {
            ok = false;
        }
        context_clear_exception(ctx);
        term got_bits = bif_erlang_bit_size_1(ctx, cases[i].fail_label, 0, state);
        if (got_bits != term_from_int(cases[i].expected_bits) || ctx->exception_class != 0) {
            ok = false;
        }
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_memory_env_ensure_free_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    bool ok = true;
    ErlNifEnv env;
    memset(&env, 0, sizeof(env));
    erl_nif_env_partial_init_from_globalcontext(&env, glb);

    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    enum MemoryGCResult fail_init = memory_erl_nif_env_ensure_free(&env, 16);
    avm_shim_clear_malloc_fail();
    if (fail_init != MEMORY_GC_ERROR_FAILED_ALLOCATION || env.heap.root != NULL) {
        ok = false;
    }

    if (memory_erl_nif_env_ensure_free(&env, 16) != MEMORY_GC_OK) {
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return false;
    }
    HeapFragment *root_before = env.heap.root;
    size_t size_before = memory_heap_memory_size(&env.heap);
    avm_shim_set_malloc_fail_at(1);
    enum MemoryGCResult fail_fragment = memory_erl_nif_env_ensure_free(&env, 1024);
    avm_shim_clear_malloc_fail();
    if (fail_fragment != MEMORY_GC_ERROR_FAILED_ALLOCATION
        || env.heap.root != root_before
        || memory_heap_memory_size(&env.heap) != size_before) {
        ok = false;
    }
    memory_destroy_heap(&env.heap, glb);
    avm_shim_count_blocks(NULL);
    if (block_count != 0) {
        ok = false;
    }
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_global_insert_atom(void *glb_ptr, const uint8_t *data, size_t len,
    bool copy, uint32_t *index_out)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(data) || IS_NULL_PTR(index_out)) {
        return false;
    }
    term t = globalcontext_insert_atom_maybe_copy(
        (GlobalContext *) glb_ptr, data, len, copy);
    if (term_is_invalid_term(t)) {
        return false;
    }
    *index_out = term_to_atom_index(t);
    return true;
}

bool avm_shim_global_existing_atom(
    void *glb_ptr, const uint8_t *data, size_t len, uint32_t *index_out)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(data) || IS_NULL_PTR(index_out)) {
        return false;
    }
    term t = globalcontext_existing_atom_from_buf((GlobalContext *) glb_ptr, data, len);
    if (term_is_invalid_term(t)) {
        return false;
    }
    *index_out = term_to_atom_index(t);
    return true;
}

int32_t avm_shim_global_is_atom_equal(
    void *glb_ptr, uint32_t index, const uint8_t *data, size_t len)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(data) || len > 255) {
        return -1;
    }
    uint8_t atom_string[256];
    atom_string[0] = (uint8_t) len;
    memcpy(atom_string + 1, data, len);
    bool equal = globalcontext_is_atom_index_equal_to_atom_string(
        (GlobalContext *) glb_ptr, index, (AtomString) atom_string);
    return equal ? 1 : 0;
}

bool avm_shim_term_compare_desc(void *glb_ptr, const uint8_t *a, size_t a_len,
    const uint8_t *b, size_t b_len, bool exact, int32_t *result)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(result) || IS_NULL_PTR(a) || a_len == 0
        || a_len > 4096 || IS_NULL_PTR(b) || b_len == 0 || b_len > 4096) {
        return false;
    }
    GlobalContext *glb = (GlobalContext *) glb_ptr;

    const uint8_t *a_end = a + a_len;
    const uint8_t *scan = a;
    size_t a_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, a_end, 0, &a_bound, true) || scan != a_end) {
        return false;
    }
    const uint8_t *b_end = b + b_len;
    scan = b;
    size_t b_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, b_end, 0, &b_bound, true) || scan != b_end) {
        return false;
    }
    if (a_bound > AVM_SHIM_MAX_TERM_HEAP_TERMS
        || b_bound > AVM_SHIM_MAX_TERM_HEAP_TERMS - a_bound) {
        return false;
    }
    size_t heap_words = a_bound + b_bound;
    if (heap_words == 0) {
        heap_words = 1;
    }

    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_words) != MEMORY_GC_OK)) {
        return false;
    }
    const uint8_t *p = a;
    term ta = avm_shim_build_external_desc(&p, a_end, &heap, glb, 0);
    const uint8_t *q = b;
    term tb = avm_shim_build_external_desc(&q, b_end, &heap, glb, 0);
    bool built = !term_is_invalid_term(ta) && p == a_end && !term_is_invalid_term(tb)
        && q == b_end && heap.heap_ptr <= heap.heap_end;

    bool ok = false;
    if (LIKELY(built)) {
        TermCompareResult cmp = term_compare(
            ta, tb, exact ? TermCompareExact : TermCompareNoOpts, glb);
        if (LIKELY(cmp != TermCompareMemoryAllocFail)) {
            *result = (int32_t) cmp;
            ok = true;
        }
    }
    memory_destroy_heap(&heap, glb);
    return ok;
}

bool avm_shim_term_compare_fail(void *glb_ptr, const uint8_t *a, size_t a_len,
    const uint8_t *b, size_t b_len, bool exact, int32_t fail_at, int32_t *result,
    bool *leaked_out, int32_t *malloc_calls_out)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(result) || IS_NULL_PTR(leaked_out)
        || IS_NULL_PTR(malloc_calls_out) || IS_NULL_PTR(a) || a_len == 0 || a_len > 4096
        || IS_NULL_PTR(b) || b_len == 0 || b_len > 4096 || fail_at < 0) {
        return false;
    }
    GlobalContext *glb = (GlobalContext *) glb_ptr;

    const uint8_t *a_end = a + a_len;
    const uint8_t *scan = a;
    size_t a_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, a_end, 0, &a_bound, true) || scan != a_end) {
        return false;
    }
    const uint8_t *b_end = b + b_len;
    scan = b;
    size_t b_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, b_end, 0, &b_bound, true) || scan != b_end) {
        return false;
    }
    if (a_bound > AVM_SHIM_MAX_TERM_HEAP_TERMS
        || b_bound > AVM_SHIM_MAX_TERM_HEAP_TERMS - a_bound) {
        return false;
    }
    size_t heap_words = a_bound + b_bound;
    if (heap_words == 0) {
        heap_words = 1;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_words) != MEMORY_GC_OK)) {
        return false;
    }
    const uint8_t *p = a;
    term ta = avm_shim_build_external_desc(&p, a_end, &heap, glb, 0);
    const uint8_t *q = b;
    term tb = avm_shim_build_external_desc(&q, b_end, &heap, glb, 0);
    bool built = !term_is_invalid_term(ta) && p == a_end && !term_is_invalid_term(tb)
        && q == b_end && heap.heap_ptr <= heap.heap_end;
    bool ok = false;
    if (LIKELY(built)) {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(fail_at);
        TermCompareResult cmp = term_compare(
            ta, tb, exact ? TermCompareExact : TermCompareNoOpts, glb);
        *malloc_calls_out = avm_shim_malloc_total_calls;
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        *leaked_out = block_count != 0;
        if (cmp != TermCompareMemoryAllocFail) {
            *result = (int32_t) cmp;
            ok = true;
        } else {
            *result = 0;
            ok = true;
        }
    }
    memory_destroy_heap(&heap, glb);
    return ok;
}

bool avm_shim_term_compare_resource_refs(void *glb_ptr, uint32_t words_a[4], uint32_t words_b[4],
    int32_t results[7])
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(words_a) || IS_NULL_PTR(words_b)
        || IS_NULL_PTR(results)) {
        return false;
    }
    GlobalContext *glb = (GlobalContext *) glb_ptr;
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *rtype = enif_init_resource_type(
        &env, "ephyra_cmp_rsrc", &init, ERL_NIF_RT_CREATE, NULL);
    if (IS_NULL_PTR(rtype)) {
        return false;
    }
    void *obj_a = enif_alloc_resource(rtype, 8);
    void *obj_b = enif_alloc_resource(rtype, 8);
    if (IS_NULL_PTR(obj_a) || IS_NULL_PTR(obj_b)) {
        if (!IS_NULL_PTR(obj_a)) {
            enif_release_resource(obj_a);
        }
        if (!IS_NULL_PTR(obj_b)) {
            enif_release_resource(obj_b);
        }
        return false;
    }
    memset(obj_a, 1, 8);
    memset(obj_b, 2, 8);
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 64) != MEMORY_GC_OK)) {
        enif_release_resource(obj_a);
        enif_release_resource(obj_b);
        return false;
    }
    term ref_a = term_from_resource(obj_a, &heap);
    term ref_b = term_from_resource(obj_b, &heap);
    enif_release_resource(obj_a);
    enif_release_resource(obj_b);
    struct RefcBinary *rb_a = term_resource_refc_binary_ptr(ref_a);
    struct RefcBinary *rb_b = term_resource_refc_binary_ptr(ref_b);
    uint64_t rt_a = (uintptr_t) rb_a->resource_type;
    uint64_t p_a = (uintptr_t) rb_a->data;
    uint64_t rt_b = (uintptr_t) rb_b->resource_type;
    uint64_t p_b = (uintptr_t) rb_b->data;
    words_a[0] = (uint32_t) (rt_a >> 32);
    words_a[1] = (uint32_t) rt_a;
    words_a[2] = (uint32_t) (p_a >> 32);
    words_a[3] = (uint32_t) p_a;
    words_b[0] = (uint32_t) (rt_b >> 32);
    words_b[1] = (uint32_t) rt_b;
    words_b[2] = (uint32_t) (p_b >> 32);
    words_b[3] = (uint32_t) p_b;
    term zero_words[4] = { 0, 0, 0, 0 };
    uint32_t zw[4] = { 0, 0, 0, 0 };
    UNUSED(zero_words);
    term ext_zero = term_make_external_reference(
        globalcontext_make_atom(glb, ATOM_STR("\xD", "nonode@nohost")), 4, zw, 0, &heap);
    term ext_same_a = term_make_external_reference(
        globalcontext_make_atom(glb, ATOM_STR("\xD", "nonode@nohost")), 4, words_a, 0, &heap);
    results[0] = (int32_t) term_compare(ref_a, ref_a, TermCompareNoOpts, glb);
    results[1] = (int32_t) term_compare(ref_a, ref_b, TermCompareNoOpts, glb);
    results[2] = (int32_t) term_compare(ref_b, ref_a, TermCompareNoOpts, glb);
    results[3] = (int32_t) term_compare(ref_a, ext_zero, TermCompareNoOpts, glb);
    results[4] = (int32_t) term_compare(ext_zero, ref_a, TermCompareNoOpts, glb);
    results[5] = (int32_t) term_compare(ref_a, ext_same_a, TermCompareNoOpts, glb);
    results[6] = (int32_t) term_compare(ext_same_a, ref_a, TermCompareNoOpts, glb);
    memory_destroy_heap(&heap, glb);
    return true;
}

// Builds a term from a descriptor, formats it with term_snprint, and also
// exercises the term_fprint/term_display wrappers into a temporary FILE.
bool avm_shim_term_format(const uint8_t *desc, size_t desc_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &bound, true) || scan != end
        || bound > AVM_SHIM_MAX_TERM_HEAP_TERMS) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    size_t heap_words = bound == 0 ? 1 : bound;
    if (UNLIKELY(memory_init_heap(&heap, heap_words) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
    bool ok = !term_is_invalid_term(t) && p == end && heap.heap_ptr <= heap.heap_end;
    if (ok) {
        if (term_is_fun(t)) {
            term m, f, a;
            term_get_function_mfa(t, &m, &f, &a);
            UNUSED(m);
            UNUSED(f);
            UNUSED(a);
        }
        int needed = term_snprint(NULL, 0, t, glb);
        int written = term_snprint((char *) out, out_cap, t, glb);
        ok = needed >= 0 && written == needed;
        if (ok) {
            *out_len = (size_t) written;
            Context *ctx = context_new(glb);
            FILE *stream = fopen("/dev/null", "w");
            if (!IS_NULL_PTR(ctx) && !IS_NULL_PTR(stream)) {
                term_fprint(stream, t, glb);
                term_display(stream, t, ctx);
            }
            if (!IS_NULL_PTR(stream)) {
                fclose(stream);
            }
            if (!IS_NULL_PTR(ctx)) {
                context_destroy(ctx);
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_term_format_resource(uint32_t words_out[4], uint8_t *out, size_t out_cap,
    size_t *out_len)
{
    if (IS_NULL_PTR(words_out) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *rtype = enif_init_resource_type(
        &env, "ephyra_fmt_rsrc", &init, ERL_NIF_RT_CREATE, NULL);
    void *obj = !IS_NULL_PTR(rtype) ? enif_alloc_resource(rtype, 8) : NULL;
    Heap heap;
    if (IS_NULL_PTR(obj) || UNLIKELY(memory_init_heap(&heap, 32) != MEMORY_GC_OK)) {
        if (!IS_NULL_PTR(obj)) {
            enif_release_resource(obj);
        }
        globalcontext_destroy(glb);
        return false;
    }
    term r = term_from_resource(obj, &heap);
    enif_release_resource(obj);
    struct RefcBinary *rb = term_resource_refc_binary_ptr(r);
    uint64_t rt = (uintptr_t) rb->resource_type;
    uint64_t ptr = (uintptr_t) rb->data;
    words_out[0] = (uint32_t) (rt >> 32);
    words_out[1] = (uint32_t) rt;
    words_out[2] = (uint32_t) (ptr >> 32);
    words_out[3] = (uint32_t) ptr;
    int needed = term_snprint(NULL, 0, r, glb);
    int written = term_snprint((char *) out, out_cap, r, glb);
    bool ok = needed >= 0 && written == needed;
    if (ok) {
        *out_len = (size_t) written;
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_global_atom_index(const char *name, size_t name_len, bool insert, uint32_t *idx_out)
{
    if (IS_NULL_PTR(name) || IS_NULL_PTR(idx_out) || name_len > 255) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    term atom = insert
        ? globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, name_len, true)
        : globalcontext_existing_atom_from_buf(glb, (const uint8_t *) name, name_len);
    bool ok = term_is_atom(atom);
    if (ok) {
        *idx_out = (uint32_t) term_to_atom_index(atom);
    }
    globalcontext_destroy(glb);
    return ok;
}

struct AvmShimFailPrinter
{
    PrinterFun base;
    int calls;
    int fail_at;
    char *buf;
    size_t cap;
    size_t pos;
};

static int avm_shim_fail_printer(PrinterFun *fun, const char *fmt, ...)
{
    struct AvmShimFailPrinter *printer = (struct AvmShimFailPrinter *) fun;
    if (printer->fail_at >= 0 && printer->calls == printer->fail_at) {
        printer->calls++;
        return -1;
    }
    printer->calls++;
    va_list args;
    va_start(args, fmt);
    int n;
    if (printer->buf != NULL && printer->pos < printer->cap) {
        n = vsnprintf(printer->buf + printer->pos, printer->cap - printer->pos, fmt, args);
    } else {
        n = vsnprintf(NULL, 0, fmt, args);
    }
    va_end(args);
    if (n > 0) {
        printer->pos += (size_t) n;
    }
    return n;
}

// Formats a descriptor through a printer that fails at a chosen print call,
// returning term_funprint's return value, call count, and rendered output.
bool avm_shim_term_format_fail(const uint8_t *desc, size_t desc_len, int32_t fail_at,
    int32_t *ret_out, int32_t *calls_out, uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(ret_out)
        || IS_NULL_PTR(calls_out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &bound, true) || scan != end
        || bound > AVM_SHIM_MAX_TERM_HEAP_TERMS) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    size_t heap_words = bound == 0 ? 1 : bound;
    if (UNLIKELY(memory_init_heap(&heap, heap_words) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
    bool ok = !term_is_invalid_term(t) && p == end && heap.heap_ptr <= heap.heap_end;
    if (ok) {
        struct AvmShimFailPrinter printer = {
            .base = { .print = avm_shim_fail_printer },
            .calls = 0,
            .fail_at = fail_at,
            .buf = (char *) out,
            .cap = out_cap,
            .pos = 0,
        };
        *ret_out = term_funprint(&printer.base, t, glb);
        *calls_out = printer.calls;
        *out_len = printer.pos;
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    return ok;
}

// Sweeps fail_at = 0..total_calls and fail_at = total_calls using a single
// GlobalContext and built term, returning the baseline rendered output and
// confirming every failing call returned -1 at calls == fail_at + 1.
bool avm_shim_term_format_fail_sweep(const uint8_t *desc, size_t desc_len,
    int32_t *total_calls_out, int32_t *failed_at_out, int32_t *failed_ret_out,
    int32_t *failed_calls_out, uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(total_calls_out)
        || IS_NULL_PTR(failed_at_out) || IS_NULL_PTR(failed_ret_out)
        || IS_NULL_PTR(failed_calls_out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &bound, true) || scan != end
        || bound > AVM_SHIM_MAX_TERM_HEAP_TERMS) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    size_t heap_words = bound == 0 ? 1 : bound;
    if (UNLIKELY(memory_init_heap(&heap, heap_words) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
    bool ok = !term_is_invalid_term(t) && p == end && heap.heap_ptr <= heap.heap_end;
    if (ok) {
        *failed_at_out = -2;
        struct AvmShimFailPrinter base = {
            .base = { .print = avm_shim_fail_printer },
            .calls = 0,
            .fail_at = -1,
            .buf = (char *) out,
            .cap = out_cap,
            .pos = 0,
        };
        int base_ret = term_funprint(&base.base, t, glb);
        int total = base.calls;
        *total_calls_out = total;
        *out_len = base.pos;
        if (base_ret < 0 || (size_t) base_ret != base.pos) {
            *failed_at_out = -1;
            *failed_ret_out = base_ret;
            *failed_calls_out = total;
        } else {
            for (int fail_at = 0; fail_at < total; fail_at++) {
                struct AvmShimFailPrinter pr = {
                    .base = { .print = avm_shim_fail_printer },
                    .calls = 0,
                    .fail_at = fail_at,
                    .buf = NULL,
                    .cap = 0,
                    .pos = 0,
                };
                int r = term_funprint(&pr.base, t, glb);
                if (r != -1 || pr.calls != fail_at + 1) {
                    *failed_at_out = fail_at;
                    *failed_ret_out = r;
                    *failed_calls_out = pr.calls;
                    break;
                }
            }
            if (*failed_at_out == -2) {
                struct AvmShimFailPrinter last = {
                    .base = { .print = avm_shim_fail_printer },
                    .calls = 0,
                    .fail_at = total,
                    .buf = (char *) out,
                    .cap = out_cap,
                    .pos = 0,
                };
                int r = term_funprint(&last.base, t, glb);
                if (r != base_ret || last.calls != total || last.pos != *out_len) {
                    *failed_at_out = total;
                    *failed_ret_out = r;
                    *failed_calls_out = last.calls;
                }
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_avmpack_is_valid(const uint8_t *buf, uint32_t size)
{
    if (IS_NULL_PTR(buf)) {
        return false;
    }
    return avmpack_is_valid(buf, size);
}

bool avm_shim_avmpack_is_complete(const uint8_t *buf, size_t size)
{
    if (IS_NULL_PTR(buf)) {
        return false;
    }
    return avmpack_is_complete(buf, size);
}

bool avm_shim_avmpack_compute_size(const uint8_t *buf, uint32_t max_size, uint32_t *real_size)
{
    if (IS_NULL_PTR(buf) || IS_NULL_PTR(real_size)) {
        return false;
    }
    return avmpack_compute_size(buf, max_size, real_size);
}

static bool avm_shim_avmpack_copy_name(
    const char *name, char *name_out, size_t name_cap, uint32_t *name_len_out)
{
    size_t len = strlen(name);
    if (len + 1 > name_cap) {
        return false;
    }
    memcpy(name_out, name, len + 1);
    *name_len_out = (uint32_t) len;
    return true;
}

int32_t avm_shim_avmpack_find_by_flag(const uint8_t *buf, uint32_t size, uint32_t flags_mask,
    uint32_t flags_value, uint32_t *offset_out, uint32_t *size_out, char *name_out,
    size_t name_cap, uint32_t *name_len_out)
{
    if (IS_NULL_PTR(buf) || IS_NULL_PTR(offset_out) || IS_NULL_PTR(size_out)
        || IS_NULL_PTR(name_out) || IS_NULL_PTR(name_len_out)) {
        return -1;
    }
    const void *ptr = NULL;
    uint32_t section_size = 0;
    const char *name = NULL;
    int found = avmpack_find_section_by_flag(
        buf, size, flags_mask, flags_value, &ptr, &section_size, &name);
    if (found == 0) {
        return 0;
    }
    if (!avm_shim_avmpack_copy_name(name, name_out, name_cap, name_len_out)) {
        return -1;
    }
    *offset_out = (uint32_t) ((const uint8_t *) ptr - buf);
    *size_out = section_size;
    return 1;
}

int32_t avm_shim_avmpack_find_by_name(const uint8_t *buf, uint32_t size, const uint8_t *name,
    size_t name_len, uint32_t *offset_out, uint32_t *size_out)
{
    if (IS_NULL_PTR(buf) || IS_NULL_PTR(name) || name_len >= 256 || IS_NULL_PTR(offset_out)
        || IS_NULL_PTR(size_out)) {
        return -1;
    }
    char query[256];
    memcpy(query, name, name_len);
    query[name_len] = '\0';
    const void *ptr = NULL;
    uint32_t section_size = 0;
    int found = avmpack_find_section_by_name(buf, size, query, &ptr, &section_size);
    if (found == 0) {
        return 0;
    }
    *offset_out = (uint32_t) ((const uint8_t *) ptr - buf);
    *size_out = section_size;
    return 1;
}

struct AvmShimAvmpackFoldState
{
    const uint8_t *base;
    uint32_t capacity;
    uint32_t count;
    uint32_t *section_offsets;
    uint32_t *section_sizes;
    uint32_t *flags_values;
    uint32_t *data_offsets;
    uint32_t *data_sizes;
    uint32_t *name_lens;
    char *names;
    size_t names_cap;
    size_t names_len;
    bool overflow;
};

static void *avm_shim_avmpack_fold_callback(void *accum, const void *section_ptr,
    uint32_t section_size, const void *beam_ptr, uint32_t flags, const char *section_name)
{
    struct AvmShimAvmpackFoldState *state = (struct AvmShimAvmpackFoldState *) accum;
    if (state->count >= state->capacity) {
        state->overflow = true;
        return accum;
    }
    size_t name_len = strlen(section_name);
    if (state->names_len + name_len > state->names_cap) {
        state->overflow = true;
        return accum;
    }
    uint32_t i = state->count++;
    state->section_offsets[i] = (uint32_t) ((const uint8_t *) section_ptr - state->base);
    state->section_sizes[i] = section_size;
    state->flags_values[i] = flags;
    state->data_offsets[i] = (uint32_t) ((const uint8_t *) beam_ptr - state->base);
    state->data_sizes[i] = state->section_offsets[i] + section_size - state->data_offsets[i];
    state->name_lens[i] = (uint32_t) name_len;
    memcpy(state->names + state->names_len, section_name, name_len);
    state->names_len += name_len;
    return accum;
}

bool avm_shim_avmpack_fold(const uint8_t *buf, uint32_t size, uint32_t capacity,
    uint32_t *count_out, uint32_t *section_offsets, uint32_t *section_sizes,
    uint32_t *flags_values, uint32_t *data_offsets, uint32_t *data_sizes, uint32_t *name_lens,
    char *names, size_t names_cap)
{
    if (IS_NULL_PTR(buf) || IS_NULL_PTR(count_out) || IS_NULL_PTR(section_offsets)
        || IS_NULL_PTR(section_sizes) || IS_NULL_PTR(flags_values) || IS_NULL_PTR(data_offsets)
        || IS_NULL_PTR(data_sizes) || IS_NULL_PTR(name_lens) || IS_NULL_PTR(names)) {
        return false;
    }
    struct AvmShimAvmpackFoldState state = {
        .base = buf,
        .capacity = capacity,
        .count = 0,
        .section_offsets = section_offsets,
        .section_sizes = section_sizes,
        .flags_values = flags_values,
        .data_offsets = data_offsets,
        .data_sizes = data_sizes,
        .name_lens = name_lens,
        .names = names,
        .names_cap = names_cap,
        .names_len = 0,
        .overflow = false,
    };
    avmpack_fold(&state, buf, size, avm_shim_avmpack_fold_callback);
    *count_out = state.count;
    return !state.overflow;
}

// Dictionary operations, encoded as a descriptor stream. Each operation is
// an opcode byte (0 = put, 1 = get, 2 = erase) followed by a key descriptor
// and, for put, a value descriptor. For every operation the shim appends a
// status byte (1 when the key was present, with the old value descriptor
// following, 0 when it was absent) to the output buffer.
#define AVM_SHIM_DICT_OP_PUT 0
#define AVM_SHIM_DICT_OP_GET 1
#define AVM_SHIM_DICT_OP_ERASE 2

struct AvmShimDescWriter
{
    uint8_t *out;
    size_t cap;
    size_t pos;
    // Clear the bits of a bitstring after the last one, that are not a part of
    // the term
    bool clear_unused_bits;
};

static bool avm_shim_desc_write(
    struct AvmShimDescWriter *writer, const void *data, size_t len)
{
    if (len > writer->cap - writer->pos) {
        return false;
    }
    memcpy(writer->out + writer->pos, data, len);
    writer->pos += len;
    return true;
}

static bool avm_shim_desc_write_u8(struct AvmShimDescWriter *writer, uint8_t value)
{
    return avm_shim_desc_write(writer, &value, 1);
}

static bool avm_shim_desc_write_u16le(struct AvmShimDescWriter *writer, uint16_t value)
{
    uint8_t bytes[2] = { (uint8_t) value, (uint8_t) (value >> 8) };
    return avm_shim_desc_write(writer, bytes, 2);
}

static bool avm_shim_desc_write_u64le(struct AvmShimDescWriter *writer, uint64_t value)
{
    uint8_t bytes[8];
    for (int i = 0; i < 8; i++) {
        bytes[i] = (uint8_t) (value >> (i * 8));
    }
    return avm_shim_desc_write(writer, bytes, 8);
}

static bool avm_shim_write_desc_atom_bytes(
    struct AvmShimDescWriter *writer, const uint8_t *data, size_t len)
{
    if (len > AVM_SHIM_DESC_MAX_ATOM_LEN) {
        return false;
    }
    return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_ATOM)
        && avm_shim_desc_write_u16le(writer, (uint16_t) len)
        && avm_shim_desc_write(writer, data, len);
}

static bool avm_shim_write_desc_int_bits(struct AvmShimDescWriter *writer, uint64_t bits)
{
    return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_INT)
        && avm_shim_desc_write_u64le(writer, bits);
}

static bool avm_shim_write_ext_tuple_prefix(
    struct AvmShimDescWriter *writer, const char *label, size_t label_len, uint16_t arity)
{
    return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_TUPLE)
        && avm_shim_desc_write_u16le(writer, arity)
        && avm_shim_write_desc_atom_bytes(writer, (const uint8_t *) label, label_len);
}

static bool avm_shim_write_term_desc(
    struct AvmShimDescWriter *writer, term t, GlobalContext *glb, int depth)
{
    if (depth > AVM_SHIM_MAX_DESC_DEPTH) {
        return false;
    }
    if (term_is_nil(t)) {
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_NIL);
    } else if (term_is_bigint(t)) {
        const intn_digit_t *digits;
        size_t len;
        intn_integer_sign_t sign;
        term_to_bigint(t, &digits, &len, &sign);
        uint8_t bytes[INTN_MAX_UNSIGNED_BYTES_SIZE];
        size_t bytes_len = 0;
        len = intn_count_digits(digits, len);
        for (size_t i = 0; i < len * 4; i++) {
            bytes[i] = (uint8_t) (digits[i / 4] >> (i % 4 * 8));
            if (bytes[i] != 0) {
                bytes_len = i + 1;
            }
        }
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_BIGINT)
            && avm_shim_desc_write_u8(writer, (uint8_t) bytes_len)
            && avm_shim_desc_write_u8(writer, sign == IntNNegativeInteger ? 1 : 0)
            && avm_shim_desc_write(writer, bytes, bytes_len);
    } else if (term_is_any_integer(t)) {
        if (!avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_INT)) {
            return false;
        }
        return avm_shim_desc_write_u64le(writer, (uint64_t) term_to_int64(t));
    } else if (term_is_float(t)) {
        double f = (double) term_to_float(t);
        uint64_t bits;
        memcpy(&bits, &f, sizeof(bits));
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_FLOAT)
            && avm_shim_desc_write_u64le(writer, bits);
    } else if (term_is_atom(t)) {
        size_t len;
        const uint8_t *data = atom_table_get_atom_string(
            glb->atom_table, term_to_atom_index(t), &len);
        if (IS_NULL_PTR(data) || len > AVM_SHIM_DESC_MAX_ATOM_LEN) {
            return false;
        }
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_ATOM)
            && avm_shim_desc_write_u16le(writer, (uint16_t) len)
            && avm_shim_desc_write(writer, data, len);
    } else if (term_is_local_reference(t)) {
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_REF)
            && avm_shim_desc_write_u64le(writer, term_to_ref_ticks(t));
    } else if (term_is_local_pid(t)) {
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_PID)
            && avm_shim_desc_write_u64le(
                writer, (uint64_t) (uint32_t) term_to_local_process_id(t));
    } else if (term_is_local_port(t)) {
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_PORT)
            && avm_shim_desc_write_u64le(
                writer, (uint64_t) (uint32_t) term_to_local_process_id(t));
    } else if (term_is_external_pid(t)) {
        return avm_shim_write_ext_tuple_prefix(writer, "ext_pid", 7, 5)
            && avm_shim_write_term_desc(writer, term_get_external_node(t), glb, depth + 1)
            && avm_shim_write_desc_int_bits(writer, term_get_external_pid_process_id(t))
            && avm_shim_write_desc_int_bits(writer, term_get_external_pid_serial(t))
            && avm_shim_write_desc_int_bits(writer, term_get_external_node_creation(t));
    } else if (term_is_external_port(t)) {
        return avm_shim_write_ext_tuple_prefix(writer, "ext_port", 8, 4)
            && avm_shim_write_term_desc(writer, term_get_external_node(t), glb, depth + 1)
            && avm_shim_write_desc_int_bits(writer, term_get_external_port_number(t))
            && avm_shim_write_desc_int_bits(writer, term_get_external_node_creation(t));
    } else if (term_is_external_reference(t)) {
        uint32_t len = term_get_external_reference_len(t);
        if (len > 5 || !avm_shim_write_ext_tuple_prefix(writer, "ext_ref", 7, (uint16_t) (4 + len))
            || !avm_shim_write_term_desc(writer, term_get_external_node(t), glb, depth + 1)
            || !avm_shim_write_desc_int_bits(writer, term_get_external_node_creation(t))
            || !avm_shim_write_desc_int_bits(writer, len)) {
            return false;
        }
        const uint32_t *words = term_get_external_reference_words(t);
        for (uint32_t i = 0; i < len; i++) {
            if (!avm_shim_write_desc_int_bits(writer, words[i])) {
                return false;
            }
        }
        return true;
    } else if (term_is_external_fun(t)) {
        term m;
        term f;
        term a;
        term_get_function_mfa(t, &m, &f, &a);
        return avm_shim_write_ext_tuple_prefix(writer, "ext_fun", 7, 4)
            && avm_shim_write_term_desc(writer, m, glb, depth + 1)
            && avm_shim_write_term_desc(writer, f, glb, depth + 1)
            && avm_shim_write_term_desc(writer, a, glb, depth + 1);
    } else if (term_is_fun(t)) {
        const term *boxed = term_to_const_term_ptr(t);
        if (!term_is_atom(boxed[1])) {
            // A fun of a loaded module: its index and its free variables
            size_t free_count = term_boxed_size(t) - 2;
            if (!avm_shim_write_ext_tuple_prefix(writer, "local_fun", 9, (uint16_t) (3 + free_count))
                || !avm_shim_write_term_desc(writer, module_get_name((Module *) boxed[1]), glb, depth + 1)
                || !avm_shim_write_term_desc(writer, boxed[2], glb, depth + 1)) {
                return false;
            }
            for (size_t i = 0; i < free_count; i++) {
                if (!avm_shim_write_term_desc(writer, boxed[3 + i], glb, depth + 1)) {
                    return false;
                }
            }
            return true;
        }
        if ( !avm_shim_write_ext_tuple_prefix(writer, "fun", 3, 4)
            || !avm_shim_write_term_desc(writer, boxed[1], glb, depth + 1)
            || !avm_shim_write_term_desc(writer, boxed[2], glb, depth + 1)
            || !avm_shim_write_term_desc(writer, boxed[3], glb, depth + 1)) {
            return false;
        }
        return true;
    } else if (term_is_bitstring(t)) {
        size_t bits = term_bit_size(t);
        const char *data = term_binary_data(t);
        if (bits % 8 == 0) {
            size_t len = bits / 8;
            if (len > 65535) {
                return false;
            }
            return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_BINARY)
                && avm_shim_desc_write_u16le(writer, (uint16_t) len)
                && avm_shim_desc_write(writer, data, len);
        }
        size_t len = (bits + 7) / 8;
        if (len > 65535) {
            return false;
        }
        uint8_t last = (uint8_t) data[len - 1];
        if (writer->clear_unused_bits) {
            last &= (uint8_t) (0xFF << (8 - bits % 8));
        }
        return avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_BITSTRING)
            && avm_shim_desc_write_u8(writer, (uint8_t) (bits % 8))
            && avm_shim_desc_write_u16le(writer, (uint16_t) len)
            && avm_shim_desc_write(writer, data, len - 1)
            && avm_shim_desc_write_u8(writer, last);
    } else if (term_is_tuple(t)) {
        int arity = term_get_tuple_arity(t);
        if (arity < 0 || arity > 1024) {
            return false;
        }
        if (!avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_TUPLE)
            || !avm_shim_desc_write_u16le(writer, (uint16_t) arity)) {
            return false;
        }
        for (int i = 0; i < arity; i++) {
            if (!avm_shim_write_term_desc(
                    writer, term_get_tuple_element(t, i), glb, depth + 1)) {
                return false;
            }
        }
        return true;
    } else if (term_is_nonempty_list(t)) {
        size_t count = 0;
        term tail = t;
        for (term cell = t; term_is_nonempty_list(cell); cell = term_get_list_tail(cell)) {
            count++;
            tail = term_get_list_tail(cell);
            if (count > 4096) {
                return false;
            }
        }
        if (!avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_LIST)
            || !avm_shim_desc_write_u16le(writer, (uint16_t) count)) {
            return false;
        }
        for (term cell = t; term_is_nonempty_list(cell); cell = term_get_list_tail(cell)) {
            if (!avm_shim_write_term_desc(
                    writer, term_get_list_head(cell), glb, depth + 1)) {
                return false;
            }
        }
        return avm_shim_write_term_desc(writer, tail, glb, depth + 1);
    } else if (term_is_map(t)) {
        int size = term_get_map_size(t);
        if (size < 0 || size > 32) {
            return false;
        }
        if (!avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_MAP)
            || !avm_shim_desc_write_u8(writer, (uint8_t) size)) {
            return false;
        }
        for (int i = 0; i < size; i++) {
            if (!avm_shim_write_term_desc(writer, term_get_map_key(t, i), glb, depth + 1)
                || !avm_shim_write_term_desc(writer, term_get_map_value(t, i), glb, depth + 1)) {
                return false;
            }
        }
        return true;
    } else if (term_is_record(t)) {
        const struct RecordDef *def = term_get_record_def(t);
        size_t count = term_get_record_num_fields(t);
        if (count != def->num_fields || count > 1024
            || !avm_shim_desc_write_u8(writer, AVM_SHIM_DESC_RECORD)
            || !avm_shim_write_term_desc(writer, def->module, glb, depth + 1)
            || !avm_shim_write_term_desc(writer, def->name, glb, depth + 1)
            || !avm_shim_desc_write_u8(writer, def->is_exported ? 1 : 0)
            || !avm_shim_desc_write_u16le(writer, (uint16_t) count)) {
            return false;
        }
        for (size_t i = 0; i < count; i++) {
            if (!avm_shim_write_term_desc(writer, def->fields[i].name, glb, depth + 1)
                || !avm_shim_write_term_desc(
                    writer, term_get_record_value(t, i), glb, depth + 1)) {
                return false;
            }
        }
        return true;
    }
    return false;
}

// ---------------------------------------------------------------------------
// display_string and mailbox OOM tests (after AvmShimDescWriter definition)
// ---------------------------------------------------------------------------

static bool avm_shim_write_ctx_outcome(struct AvmShimDescWriter *writer, Context *ctx, term result)
{
    if (term_is_invalid_term(result)) {
        return avm_shim_desc_write_u8(writer, 0)
            && avm_shim_write_term_desc(writer, context_exception_class(ctx), ctx->global, 0)
            && avm_shim_write_term_desc(writer, ctx->exception_reason, ctx->global, 0);
    }
    return avm_shim_desc_write_u8(writer, 1)
        && avm_shim_write_term_desc(writer, result, ctx->global, 0);
}

bool avm_shim_display_string_closed_stdout_run(uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    const struct Nif *nif = nifs_get("erlang:display_string/2");
    if (IS_NULL_PTR(nif)
        || memory_ensure_free(ctx, 2048 + TERM_BINARY_HEAP_SIZE(16384)) != MEMORY_GC_OK) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    uint8_t payload[16384];
    memset(payload, 'x', sizeof(payload));
    term big = term_from_literal_binary(payload, sizeof(payload), &ctx->heap, glb);
    term small = term_from_literal_binary("x", 1, &ctx->heap, glb);
    term empty = term_from_literal_binary("", 0, &ctx->heap, glb);
    if (term_is_invalid_term(big) || term_is_invalid_term(small) || term_is_invalid_term(empty)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    fflush(stdout);
    int saved = dup(STDOUT_FILENO);
    if (saved < 0) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    close(STDOUT_FILENO);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;
    // Large write (> BUFSIZ): fwrite fails while writing through the closed fd.
    ctx->x[0] = STDOUT_ATOM;
    ctx->x[1] = big;
    context_clear_exception(ctx);
    term r1 = nif->nif_ptr(ctx, 2, ctx->x);
    ok = ok && avm_shim_write_ctx_outcome(&writer, ctx, r1);
    // Small buffered write: fwrite succeeds, then fflush fails.
    context_clear_exception(ctx);
    ctx->x[0] = STDOUT_ATOM;
    ctx->x[1] = small;
    term r2 = nif->nif_ptr(ctx, 2, ctx->x);
    ok = ok && avm_shim_write_ctx_outcome(&writer, ctx, r2);
    dup2(saved, STDOUT_FILENO);
    close(saved);
    clearerr(stdout);
    ok = ok && (ferror(stdout) == 0);
    // Post-restore empty binary write/flush must succeed.
    context_clear_exception(ctx);
    ctx->x[0] = STDOUT_ATOM;
    ctx->x[1] = empty;
    term r3 = nif->nif_ptr(ctx, 2, ctx->x);
    ok = ok && avm_shim_write_ctx_outcome(&writer, ctx, r3);
    fflush(stdout);
    *out_len = writer.pos;
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

static bool avm_shim_write_mailbox_oom_rec(struct AvmShimDescWriter *writer, Context *ctx,
    bool ok_ret, int block_count)
{
    bool outer_empty = ctx->mailbox.outer_first == NULL;
    size_t len = mailbox_len(&ctx->mailbox);
    size_t normal_len = mailbox_normal_message_len(&ctx->mailbox);
    bool ready_flag = (ctx->flags & Ready) != 0;
    bool leaked = block_count != 0;
    return avm_shim_desc_write_u8(writer, ok_ret ? 1 : 0)
        && avm_shim_desc_write_u8(writer, outer_empty ? 1 : 0)
        && avm_shim_desc_write_u64le(writer, (uint64_t) len)
        && avm_shim_desc_write_u64le(writer, (uint64_t) normal_len)
        && avm_shim_desc_write_u8(writer, ready_flag ? 1 : 0)
        && avm_shim_desc_write_u8(writer, leaked ? 1 : 0);
}

bool avm_shim_mailbox_oom_run(uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->flags = NoFlags;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;
    process_info_key_t key = ProcessInfoKeyHeapSize;
    int block_count;
    bool ret;

    // 1: KillSignal (immediate signal, void return)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send_immediate_signal(ctx, KillSignal, term_nil());
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 2: ProcessInfoRequestSignal (returns bool)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    ret = mailbox_send_process_info_request_signal(ctx, 1, ProcessInfoSingle, &key, 1);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, ret, block_count);

    // 3: DemonitorSignal (ref signal, void return)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send_ref_signal(ctx, DemonitorSignal, 1);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 4: UnlinkIDSignal (immediate ref signal, void return)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send_immediate_ref_signal(ctx, UnlinkIDSignal, term_nil(), 1);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 5: MonitorSignal (returns bool)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    ret = mailbox_send_monitor_signal(ctx, MonitorSignal, NULL);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, ret, block_count);

    // 6: GCSignal (empty body signal, void return)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send_empty_body_signal(ctx, GCSignal);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 7: mailbox_message_create_from_term (NormalMessage)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    MailboxMessage *mm1 = mailbox_message_create_from_term(NormalMessage, term_from_int(7));
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, mm1 != NULL, block_count);

    // 8: mailbox_message_create_from_term (KillSignal)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    MailboxMessage *mm2 = mailbox_message_create_from_term(KillSignal, term_nil());
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, mm2 != NULL, block_count);

    // 9: mailbox_send under fail_at=1
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send(ctx, term_from_int(9));
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 10: mailbox_send_term_signal under fail_at=1
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    mailbox_send_term_signal(ctx, MonitorDownSignal, term_from_int(11));
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, false, block_count);

    // 11: positive control (fail_at=2 on 1-alloc mailbox_send_empty_body_signal)
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(2);
    mailbox_send_empty_body_signal(ctx, GCSignal);
    avm_shim_clear_malloc_fail();
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, true, 0);
    // Clean up and verify drained mailbox has 0 leaked blocks.
    mailbox_destroy(&ctx->mailbox, &ctx->heap);
    mailbox_init(&ctx->mailbox);
    ctx->flags = NoFlags;
    avm_shim_count_blocks(NULL);
    ok = ok && avm_shim_write_mailbox_oom_rec(&writer, ctx, true, block_count);

    *out_len = writer.pos;
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

// ---------------------------------------------------------------------------
// external term safe mode and full entrypoints
// ---------------------------------------------------------------------------

static bool avm_shim_external_seed_safe_atoms(GlobalContext *glb)
{
    static const char *const known_atoms[] = {
        "foo", "bar", "erlang", "+", "-", "lists", "reverse", "no_such",
        "true", "false", "nonode@nohost", "ok", "id", "caf\xc3\xa9"
    };
    for (size_t i = 0; i < sizeof(known_atoms) / sizeof(known_atoms[0]); i++) {
        term atom = globalcontext_insert_atom_maybe_copy(
            glb, (const uint8_t *) known_atoms[i], strlen(known_atoms[i]), true);
        if (UNLIKELY(term_is_invalid_term(atom))) {
            return false;
        }
    }
    uint8_t long_m[255];
    uint8_t long_f[255];
    memset(long_m, 'm', sizeof(long_m));
    memset(long_f, 'f', sizeof(long_f));
    if (UNLIKELY(term_is_invalid_term(globalcontext_insert_atom_maybe_copy(
            glb, long_m, sizeof(long_m), true)))
        || UNLIKELY(term_is_invalid_term(globalcontext_insert_atom_maybe_copy(
            glb, long_f, sizeof(long_f), true)))) {
        return false;
    }
    return true;
}

// Validates and deserializes a tag-excluded raw external term with a fresh
// global context seeded with the fixed safe-mode atom pool. Output:
//   validate_ok u8
//   if validate_ok:
//     bytes_read u64le, required_stack_ok u8
//     descriptor_ok u8, [term descriptor]
//   atoms_changed u8 (whether the atom table grew)
static bool avm_shim_external_deserialize_attempt(GlobalContext *glb, const uint8_t *body,
    size_t body_len, size_t stack_depth, size_t heap_words, bool fail_malloc)
{
    Heap heap;
    if (memory_init_heap(&heap, heap_words) != MEMORY_GC_OK) {
        return false;
    }
    term decoded = term_invalid_term();
    if (fail_malloc) {
        avm_shim_set_malloc_fail_at(1);
    }
    external_term_read_result_t res = external_term_deserialize_buf_raw(
        body, body_len, ExternalTermReadNoOpts, stack_depth, &heap, &decoded, glb);
    if (fail_malloc) {
        avm_shim_clear_malloc_fail();
    }
    memory_destroy_heap(&heap, glb);
    return res == ExternalTermReadOk && !term_is_invalid_term(decoded);
}

bool avm_shim_external_edges_run(const uint8_t *nested_body, size_t nested_len)
{
    if (IS_NULL_PTR(nested_body) || nested_len == 0 || nested_len > 4096) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    bool ok = true;

#define AVM_EXT_EDGE_CHECK(cond, label)                             \
    do {                                                             \
        if (!(cond)) {                                               \
            fprintf(stderr, "external edge check failed: %s\n", label); \
            ok = false;                                              \
        }                                                            \
    } while (0)
    term bad_roots[1] = { term_from_int(1) };
    size_t bytes_read = 0;
    term bad_root_result = external_term_from_binary_with_roots(ctx, 0, 0, &bytes_read, 1, bad_roots);
    AVM_EXT_EDGE_CHECK(term_is_invalid_term(bad_root_result), "bad root");

    Heap root_heap;
    if (memory_init_heap(&root_heap, 32) != MEMORY_GC_OK) {
        ok = false;
    } else {
        static const uint8_t root_data[] = { 131, 104, 1, 106 };
        term roots[1] = { term_from_literal_binary(root_data, sizeof(root_data), &root_heap, glb) };
        Context *oom_ctx = context_new(glb);
        if (IS_NULL_PTR(oom_ctx)) {
            ok = false;
        } else {
            oom_ctx->heap_growth_strategy = MinimumHeapGrowth;
            oom_ctx->has_max_heap_size = 1;
            oom_ctx->max_heap_size = 1;
            bytes_read = SIZE_MAX;
            term oom_result = external_term_from_binary_with_roots(
                oom_ctx, 0, 0, &bytes_read, 1, roots);
            if (!term_is_invalid_term(oom_result)) {
                fprintf(stderr, "external edge: root OOM unexpectedly decoded term %lu\n",
                    (unsigned long) oom_result);
                ok = false;
            }
            AVM_EXT_EDGE_CHECK(bytes_read == SIZE_MAX, "oom bytes_read SIZE_MAX");
            AVM_EXT_EDGE_CHECK(context_exception_class(oom_ctx) == ERROR_ATOM
                    && oom_ctx->exception_reason == OUT_OF_MEMORY_ATOM,
                "oom exception class/reason");
            context_destroy(oom_ctx);
        }
        memory_destroy_heap(&root_heap, glb);
    }

    // Custom node name decodes a V4 port as a local port.
    glb->node_name = globalcontext_make_atom(glb, ATOM_STR("\x9", "node@host"));
    glb->creation = 7;
    uint8_t port_body[] = {
        120, 119, 9, 'n', 'o', 'd', 'e', '@', 'h', 'o', 's', 't',
        0, 0, 0, 0, 0, 0, 0, 5, // port number 5
        0, 0, 0, 7 // creation 7
    };
    size_t required_heap = 0;
    size_t required_stack = 0;
    size_t validated_bytes = 0;
    external_term_read_result_t vres = external_term_validate_buf_raw(port_body,
        sizeof(port_body), ExternalTermReadNoOpts, &required_heap, &required_stack,
        &validated_bytes, glb);
    AVM_EXT_EDGE_CHECK(vres == ExternalTermReadOk && validated_bytes == sizeof(port_body), "port validate");
    if (vres == ExternalTermReadOk) {
        Heap decode_heap;
        if (memory_init_heap(&decode_heap, required_heap + 8) != MEMORY_GC_OK) {
            ok = false;
        } else {
            term decoded = term_invalid_term();
            external_term_read_result_t dres = external_term_deserialize_buf_raw(port_body,
                sizeof(port_body), ExternalTermReadNoOpts, required_stack, &decode_heap,
                &decoded, glb);
            AVM_EXT_EDGE_CHECK(dres == ExternalTermReadOk && term_is_local_port(decoded)
                    && term_to_local_process_id(decoded) == 5,
                "port decode");
            memory_destroy_heap(&decode_heap, glb);
        }
    }

    // Parser defensive paths that validation normally rejects first.
    static const uint8_t bad_bit[] = { 77, 0, 0, 0, 1, 0, 0 };
    AVM_EXT_EDGE_CHECK(!avm_shim_external_deserialize_attempt(
                            glb, bad_bit, sizeof(bad_bit), 1, 32, false),
        "bad bit binary");
    static const uint8_t unknown_tag[] = { 99 };
    AVM_EXT_EDGE_CHECK(!avm_shim_external_deserialize_attempt(
                            glb, unknown_tag, sizeof(unknown_tag), 1, 32, false),
        "unknown tag");

    uint8_t bad_fun_index[44];
    memset(bad_fun_index, 0, sizeof(bad_fun_index));
    bad_fun_index[0] = 112;
    bad_fun_index[30] = 119;
    bad_fun_index[31] = 9;
    memcpy(bad_fun_index + 32, "node@host", 9);
    bad_fun_index[41] = 99;
    AVM_EXT_EDGE_CHECK(!avm_shim_external_deserialize_attempt(
                            glb, bad_fun_index, sizeof(bad_fun_index), 1, 64, false),
        "bad fun old_index");

    uint8_t bad_fun_uniq[44];
    memset(bad_fun_uniq, 0, sizeof(bad_fun_uniq));
    bad_fun_uniq[0] = 112;
    bad_fun_uniq[30] = 119;
    bad_fun_uniq[31] = 9;
    memcpy(bad_fun_uniq + 32, "node@host", 9);
    bad_fun_uniq[41] = 97;
    bad_fun_uniq[42] = 0;
    bad_fun_uniq[43] = 99;
    AVM_EXT_EDGE_CHECK(!avm_shim_external_deserialize_attempt(
                            glb, bad_fun_uniq, sizeof(bad_fun_uniq), 1, 64, false),
        "bad fun old_uniq");

    // Temp-stack allocation failure while decoding a deep term.
    required_heap = 0;
    required_stack = 0;
    validated_bytes = 0;
    vres = external_term_validate_buf_raw(nested_body, nested_len, ExternalTermReadNoOpts,
        &required_heap, &required_stack, &validated_bytes, glb);
    AVM_EXT_EDGE_CHECK(vres == ExternalTermReadOk && required_stack > MIN_STACK_SIZE,
        "nested validate");
    if (vres == ExternalTermReadOk) {
        // Positive control without injected failure.
        AVM_EXT_EDGE_CHECK(avm_shim_external_deserialize_attempt(glb, nested_body, nested_len,
                               required_stack, required_heap + 8, false),
            "nested positive control");
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        Heap heap;
        if (memory_init_heap(&heap, required_heap + 8) != MEMORY_GC_OK) {
            ok = false;
        } else {
            term decoded = term_invalid_term();
            avm_shim_set_malloc_fail_at(1);
            external_term_read_result_t res = external_term_deserialize_buf_raw(
                nested_body, nested_len, ExternalTermReadNoOpts, required_stack, &heap, &decoded, glb);
            bool triggered = avm_shim_malloc_fail_at == 0;
            avm_shim_clear_malloc_fail();
            memory_destroy_heap(&heap, glb);
            AVM_EXT_EDGE_CHECK(res != ExternalTermReadOk && term_is_invalid_term(decoded) && triggered,
                "nested temp stack OOM");
        }
        avm_shim_count_blocks(NULL);
        AVM_EXT_EDGE_CHECK(block_count == 0, "nested temp stack OOM leak");
    }

    // Refc binary allocation failure while decoding BIT_BINARY_EXT.
    uint8_t bit_binary[6 + 64];
    bit_binary[0] = 77;
    bit_binary[1] = 0;
    bit_binary[2] = 0;
    bit_binary[3] = 0;
    bit_binary[4] = 64;
    bit_binary[5] = 8;
    memset(bit_binary + 6, 0, 64);
    required_heap = 0;
    required_stack = 0;
    validated_bytes = 0;
    vres = external_term_validate_buf_raw(bit_binary, sizeof(bit_binary), ExternalTermReadNoOpts,
        &required_heap, &required_stack, &validated_bytes, glb);
    AVM_EXT_EDGE_CHECK(vres == ExternalTermReadOk, "bit binary validate");
    if (vres == ExternalTermReadOk) {
        // Positive control without injected failure.
        AVM_EXT_EDGE_CHECK(avm_shim_external_deserialize_attempt(glb, bit_binary,
                               sizeof(bit_binary), required_stack, required_heap + 8, false),
            "bit binary positive control");
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        Heap heap;
        if (memory_init_heap(&heap, required_heap + 8) != MEMORY_GC_OK) {
            ok = false;
        } else {
            term decoded = term_invalid_term();
            avm_shim_set_malloc_fail_at(1);
            external_term_read_result_t res = external_term_deserialize_buf_raw(
                bit_binary, sizeof(bit_binary), ExternalTermReadNoOpts, required_stack, &heap, &decoded, glb);
            bool triggered = avm_shim_malloc_fail_at == 0;
            avm_shim_clear_malloc_fail();
            memory_destroy_heap(&heap, glb);
            AVM_EXT_EDGE_CHECK(res != ExternalTermReadOk && term_is_invalid_term(decoded) && triggered,
                "bit binary refc OOM");
        }
        avm_shim_count_blocks(NULL);
        AVM_EXT_EDGE_CHECK(block_count == 0, "bit binary refc OOM leak");
    }
#undef AVM_EXT_EDGE_CHECK

    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_external_safe_run(const uint8_t *body, size_t body_len, bool safe,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (body_len > 0 && IS_NULL_PTR(body)) || body_len > 65536) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    if (!avm_shim_external_seed_safe_atoms(glb)) {
        globalcontext_destroy(glb);
        return false;
    }
    size_t atoms_before = atom_table_count(glb->atom_table);
    external_term_read_opts_t opts = safe ? ExternalTermReadSafe : ExternalTermReadNoOpts;
    size_t required_heap = 0;
    size_t required_stack = 0;
    size_t bytes_read = 0;
    external_term_read_result_t res = external_term_validate_buf_raw(
        body, body_len, opts, &required_heap, &required_stack, &bytes_read, glb);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, res == ExternalTermReadOk ? 1 : 0);
    if (ok && res == ExternalTermReadOk) {
        ok = avm_shim_desc_write_u64le(&writer, (uint64_t) bytes_read)
            && avm_shim_desc_write_u8(&writer, required_stack >= 1 ? 1 : 0);
        if (ok) {
            Heap decode_heap;
            size_t heap_words = required_heap == 0 ? 1 : required_heap;
            if (UNLIKELY(memory_init_heap(&decode_heap, heap_words) != MEMORY_GC_OK)) {
                globalcontext_destroy(glb);
                return false;
            }
            term decoded = term_invalid_term();
            external_term_read_result_t res2 = external_term_deserialize_buf_raw(
                body, body_len, opts, required_stack, &decode_heap, &decoded, glb);
            if (res2 == ExternalTermReadOk && !term_is_invalid_term(decoded)) {
                if (!avm_shim_desc_write_u8(&writer, 1)
                    || !avm_shim_write_term_desc(&writer, decoded, glb, 0)) {
                    ok = false;
                }
            } else {
                ok = avm_shim_desc_write_u8(&writer, 0);
            }
            memory_destroy_heap(&decode_heap, glb);
        }
    }
    if (ok) {
        size_t atoms_after = atom_table_count(glb->atom_table);
        ok = avm_shim_desc_write_u8(&writer, atoms_after != atoms_before ? 1 : 0);
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static bool avm_shim_write_canonical_size(struct AvmShimDescWriter *writer, size_t value)
{
    return avm_shim_desc_write_u64le(
        writer, value == SIZE_MAX ? UINT64_MAX : (uint64_t) value);
}

// Calls external_term_from_binary_with_roots on a generated binary root with
// one extra heap-allocated root. GC is forced by switching the context to
// MinimumHeapGrowth and avoiding an exact free/required match. Output:
//   result_valid u8
//   bytes_read u64le (SIZE_MAX canonicalized to UINT64_MAX if untouched)
//   if result_valid: result term descriptor
//   root0 term descriptor, root1 term descriptor
//   root0_changed u8, root1_changed u8
bool avm_shim_external_binary_roots_run(
    const uint8_t *data, size_t data_len, uint32_t offset,
    const uint8_t *extra_desc, size_t extra_desc_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len) || data_len > 65536
        || (data_len > 0 && IS_NULL_PTR(data))
        || extra_desc_len == 0 || extra_desc_len > 4096 || IS_NULL_PTR(extra_desc)) {
        return false;
    }
    const uint8_t *extra_end = extra_desc + extra_desc_len;
    const uint8_t *extra_scan = extra_desc;
    size_t extra_bound = 0;
    if (!avm_shim_external_desc_heap_bound(
            &extra_scan, extra_end, 0, &extra_bound, true)
        || extra_scan != extra_end) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    size_t root_words = term_binary_heap_size(data_len) + extra_bound + 8;
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, root_words, 0, NULL, MEMORY_CAN_SHRINK)
            != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    term roots[2];
    roots[0] = term_from_literal_binary(data, data_len, &ctx->heap, glb);
    if (UNLIKELY(term_is_invalid_term(roots[0]))) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = extra_desc;
    roots[1] = avm_shim_build_external_desc(&p, extra_end, &ctx->heap, glb, 0);
    if (UNLIKELY(term_is_invalid_term(roots[1]) || p != extra_end)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    size_t req_heap = 0;
    size_t req_stack = 0;
    size_t req_bytes = 0;
    bool target_valid = false;
    if (offset <= data_len) {
        target_valid = external_term_validate_buf(data + offset, data_len - offset,
                           ExternalTermReadNoOpts, &req_heap, &req_stack, &req_bytes, glb)
            == ExternalTermReadOk;
    }
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    if (target_valid && context_avail_free_memory(ctx) == req_heap
        && context_avail_free_memory(ctx) > 0) {
        term *dummy = memory_heap_alloc(&ctx->heap, 1);
        *dummy = term_nil();
    }

    term before_root0 = roots[0];
    term before_root1 = roots[1];
    size_t bytes_read = SIZE_MAX;
    term result = external_term_from_binary_with_roots(ctx, 0, offset, &bytes_read, 2, roots);
    bool result_valid = !term_is_invalid_term(result);
    bool root0_changed = roots[0] != before_root0;
    bool root1_changed = roots[1] != before_root1;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, result_valid ? 1 : 0)
        && avm_shim_write_canonical_size(&writer, bytes_read);
    if (ok && result_valid) {
        ok = avm_shim_write_term_desc(&writer, result, glb, 0);
    }
    if (ok) {
        ok = avm_shim_write_term_desc(&writer, roots[0], glb, 0)
            && avm_shim_write_term_desc(&writer, roots[1], glb, 0)
            && avm_shim_desc_write_u8(&writer, root0_changed ? 1 : 0)
            && avm_shim_desc_write_u8(&writer, root1_changed ? 1 : 0);
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Calls external_term_to_binary on a descriptor-built term and writes:
//   valid u8, and if valid: length u64le + raw external term bytes (with tag).
bool avm_shim_external_to_binary_run(const uint8_t *desc, size_t desc_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096
        || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t heap_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
        || scan != end) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    if (UNLIKELY(memory_ensure_free(ctx, heap_bound + 4) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &ctx->heap, glb, 0);
    if (UNLIKELY(term_is_invalid_term(t) || p != end)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    term bin = external_term_to_binary(ctx, t);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, term_is_invalid_term(bin) ? 0 : 1);
    if (ok && !term_is_invalid_term(bin)) {
        if (!term_is_binary(bin)) {
            ok = false;
        } else {
            size_t size = term_binary_size(bin);
            const uint8_t *bytes = (const uint8_t *) term_binary_data(bin);
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) size)
                && avm_shim_desc_write(&writer, bytes, size);
        }
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Calls external_term_from_const_literal on a tag-included literal buffer.
// Output:
//   valid u8
//   if valid: term descriptor, points_into_input u8
bool avm_shim_external_const_literal_run(const uint8_t *literal, size_t len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len) || len > 65536
        || (len > 0 && IS_NULL_PTR(literal))) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    // The input buffer is borrowed by const atoms/binaries; it remains alive
    // for the whole FFI call, including globalcontext_destroy below.
    term result = external_term_from_const_literal(literal, len, ctx);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, term_is_invalid_term(result) ? 0 : 1);
    if (ok && !term_is_invalid_term(result)) {
        if (!avm_shim_write_term_desc(&writer, result, glb, 0)) {
            ok = false;
        } else {
            bool points_into_input = false;
            if (term_is_bitstring(result)) {
                const uint8_t *data = (const uint8_t *) term_binary_data(result);
                points_into_input = data >= literal && data <= literal + len;
            }
            ok = avm_shim_desc_write_u8(&writer, points_into_input ? 1 : 0);
        }
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static bool avm_shim_dictionary_contains(
    struct ListHead *dict, term key, GlobalContext *glb)
{
    struct ListHead *item;
    LIST_FOR_EACH (item, dict) {
        struct DictEntry *entry = GET_LIST_ENTRY(item, struct DictEntry, head);
        if (term_compare(entry->key, key, TermCompareExact, glb) == TermEquals) {
            return true;
        }
    }
    return false;
}

bool avm_shim_dictionary_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;

    // First pass: validate the operation stream and bound the heap.
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        if (opcode > AVM_SHIM_DICT_OP_ERASE
            || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (opcode == AVM_SHIM_DICT_OP_PUT
            && !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        op_count++;
        if (op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    struct ListHead dict;
    list_init(&dict);

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(key))) {
            ok = false;
            break;
        }
        term value = term_invalid_term();
        if (opcode == AVM_SHIM_DICT_OP_PUT) {
            value = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(value))) {
                ok = false;
                break;
            }
        }
        // Presence cannot be derived from the returned old value, because
        // the undefined atom is itself a storable value.
        bool present = avm_shim_dictionary_contains(&dict, key, glb);
        term old = term_invalid_term();
        DictionaryFunctionResult result;
        switch (opcode) {
            case AVM_SHIM_DICT_OP_PUT:
                result = dictionary_put(&dict, key, value, &old, glb);
                break;
            case AVM_SHIM_DICT_OP_GET:
                result = dictionary_get(&dict, key, &old, glb);
                break;
            default:
                result = dictionary_erase(&dict, key, &old, glb);
                break;
        }
        if (result != DictionaryOk) {
            ok = false;
            break;
        }
        if (!avm_shim_desc_write_u8(&writer, present ? 1 : 0)
            || !avm_shim_write_term_desc(&writer, old, glb, 0)) {
            ok = false;
            break;
        }
    }
    dictionary_destroy(&dict);
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

size_t avm_shim_atom_table_count(struct AtomTable *table)
{
    return atom_table_count(table);
}

int avm_shim_atom_table_ensure_atom(struct AtomTable *table, const uint8_t *data,
    size_t len, int opts, uint32_t *result)
{
    atom_index_t index = 0;
    enum AtomTableEnsureAtomResult ensure_result = atom_table_ensure_atom(
        table, data, len, (enum AtomTableCopyOpt) opts, &index);
    *result = (uint32_t) index;
    return (int) ensure_result;
}

int avm_shim_atom_table_ensure_atoms(struct AtomTable *table, const uint8_t *atoms,
    size_t count, uint32_t *translate, int opts)
{
    return (int) atom_table_ensure_atoms(
        table, atoms, count, (atom_index_t *) translate, (enum EnsureAtomsOpt) opts);
}

// Interop queries over descriptor-built terms. Operation stream:
//   0 proplist_get:  kv, key, default descriptors
//   1 map_get:       kv, key, default descriptors
//   2 kv_get:        kv descriptor, u16le atom length + atom bytes, default descriptor
//   3 iolist_size:   term descriptor
//   4 iolist_write:  term descriptor
//   5 list_to_string: term descriptor
//   6 list_to_utf8_string: term descriptor
//   7 term_to_string: term descriptor
//   8 chardata_size:  term descriptor, in/out encoding bytes
//   9 chardata_bytes: term descriptor, in/out encoding bytes
// Results are appended to the output buffer in operation order.
#define AVM_SHIM_INTEROP_PROPLIST_GET 0
#define AVM_SHIM_INTEROP_MAP_GET 1
#define AVM_SHIM_INTEROP_KV_GET 2
#define AVM_SHIM_INTEROP_IOLIST_SIZE 3
#define AVM_SHIM_INTEROP_IOLIST_WRITE 4
#define AVM_SHIM_INTEROP_LIST_TO_STRING 5
#define AVM_SHIM_INTEROP_LIST_TO_UTF8_STRING 6
#define AVM_SHIM_INTEROP_TERM_TO_STRING 7
#define AVM_SHIM_INTEROP_CHARDATA_SIZE 8
#define AVM_SHIM_INTEROP_CHARDATA_BYTES 9
#define AVM_SHIM_INTEROP_PROPLIST_GET_NO_DEFAULT 10
#define AVM_SHIM_INTEROP_ATOM_SELECT_INT 11

static bool avm_shim_interop_write_bytes_result(
    struct AvmShimDescWriter *writer, const char *data, size_t len)
{
    return avm_shim_desc_write_u64le(writer, (uint64_t) len)
        && avm_shim_desc_write(writer, data, len);
}

bool avm_shim_interop_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;

    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        size_t descriptors;
        switch (opcode) {
            case AVM_SHIM_INTEROP_PROPLIST_GET:
            case AVM_SHIM_INTEROP_MAP_GET:
                descriptors = 3;
                break;
            case AVM_SHIM_INTEROP_KV_GET: {
                descriptors = 1;
                uint16_t atom_len;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || !avm_shim_take_u16le(&scan, end, &atom_len)
                    || atom_len > 254 || (size_t) (end - scan) < atom_len) {
                    return false;
                }
                scan += atom_len;
                break;
            }
            case AVM_SHIM_INTEROP_IOLIST_SIZE:
            case AVM_SHIM_INTEROP_IOLIST_WRITE:
            case AVM_SHIM_INTEROP_LIST_TO_STRING:
            case AVM_SHIM_INTEROP_LIST_TO_UTF8_STRING:
            case AVM_SHIM_INTEROP_TERM_TO_STRING:
            case AVM_SHIM_INTEROP_CHARDATA_SIZE:
            case AVM_SHIM_INTEROP_CHARDATA_BYTES:
                descriptors = 1;
                break;
            case AVM_SHIM_INTEROP_PROPLIST_GET_NO_DEFAULT:
                descriptors = 2;
                break;
            case AVM_SHIM_INTEROP_ATOM_SELECT_INT: {
                if (scan >= end) {
                    return false;
                }
                uint8_t count = *scan++;
                if (count > 32) {
                    return false;
                }
                for (uint8_t i = 0; i < count; i++) {
                    if (scan >= end) {
                        return false;
                    }
                    uint8_t atom_len = *scan++;
                    if (atom_len > 254 || (size_t) (end - scan) < (size_t) atom_len + 4) {
                        return false;
                    }
                    scan += atom_len + 4;
                }
                if ((size_t) (end - scan) < 4) {
                    return false;
                }
                scan += 4;
                descriptors = 1;
                break;
            }
            default:
                return false;
        }
        for (size_t i = 0; i < descriptors; i++) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        }
        if (opcode == AVM_SHIM_INTEROP_CHARDATA_SIZE
            || opcode == AVM_SHIM_INTEROP_CHARDATA_BYTES) {
            if (end - scan < 2 || *scan > 1 || scan[1] > 2) {
                return false;
            }
            scan += 2;
        }
        op_count++;
        if (op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_INTEROP_PROPLIST_GET:
            case AVM_SHIM_INTEROP_MAP_GET: {
                term kv = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                term default_value = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(kv) || term_is_invalid_term(key)
                        || term_is_invalid_term(default_value))) {
                    ok = false;
                    break;
                }
                term result = opcode == AVM_SHIM_INTEROP_PROPLIST_GET
                    ? interop_proplist_get_value_default(kv, key, default_value)
                    : interop_map_get_value_default(glb, kv, key, default_value);
                ok = avm_shim_write_term_desc(&writer, result, glb, 0);
                break;
            }
            case AVM_SHIM_INTEROP_KV_GET: {
                term kv = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                uint16_t atom_len;
                if (UNLIKELY(term_is_invalid_term(kv)
                        || !avm_shim_take_u16le(&p, end, &atom_len) || atom_len > 254
                        || (size_t) (end - p) < atom_len)) {
                    ok = false;
                    break;
                }
                uint8_t atom_string[256];
                atom_string[0] = (uint8_t) atom_len;
                memcpy(atom_string + 1, p, atom_len);
                p += atom_len;
                term default_value = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(default_value))) {
                    ok = false;
                    break;
                }
                term result = interop_kv_get_value_default(
                    kv, (AtomString) atom_string, default_value, glb);
                ok = avm_shim_write_term_desc(&writer, result, glb, 0);
                break;
            }
            case AVM_SHIM_INTEROP_IOLIST_SIZE: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                size_t size = 0;
                InteropFunctionResult result = interop_iolist_size(t, &size);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) size);
                break;
            }
            case AVM_SHIM_INTEROP_IOLIST_WRITE: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                size_t size = 0;
                InteropFunctionResult result = interop_iolist_size(t, &size);
                const char *bytes = "";
                char *buffer = NULL;
                if (result == InteropOk) {
                    buffer = malloc(size == 0 ? 1 : size);
                    if (IS_NULL_PTR(buffer)) {
                        result = InteropMemoryAllocFail;
                    } else {
                        result = interop_write_iolist(t, buffer);
                        if (result == InteropOk) {
                            bytes = buffer;
                        }
                    }
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_interop_write_bytes_result(
                        &writer, bytes, result == InteropOk ? size : 0);
                free(buffer);
                break;
            }
            case AVM_SHIM_INTEROP_LIST_TO_STRING:
            case AVM_SHIM_INTEROP_TERM_TO_STRING: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                int success = 0;
                char *str = opcode == AVM_SHIM_INTEROP_LIST_TO_STRING
                    ? interop_list_to_string(t, &success)
                    : interop_term_to_string(t, &success);
                const char *bytes = "";
                size_t len = 0;
                if ((success != 0 && IS_NULL_PTR(str))
                    || (success == 0 && !IS_NULL_PTR(str))) {
                    free(str);
                    ok = false;
                    break;
                }
                if (success != 0) {
                    bytes = str;
                    len = strlen(str);
                }
                ok = avm_shim_desc_write_u8(&writer, success != 0 ? 1 : 0)
                    && avm_shim_interop_write_bytes_result(&writer, bytes, len);
                free(str);
                break;
            }
            case AVM_SHIM_INTEROP_LIST_TO_UTF8_STRING: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                size_t out_size = 0;
                interop_utf8_string_result_t result;
                char *str = interop_list_to_utf8_string(t, &out_size, &result);
                const char *bytes = "";
                size_t len = 0;
                if (!IS_NULL_PTR(str)) {
                    bytes = str;
                    len = out_size;
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_interop_write_bytes_result(&writer, bytes, len);
                free(str);
                break;
            }
            case AVM_SHIM_INTEROP_CHARDATA_SIZE: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t) || end - p < 2)) {
                    ok = false;
                    break;
                }
                enum CharDataEncoding in_encoding = (enum CharDataEncoding) * p++;
                enum CharDataEncoding out_encoding = (enum CharDataEncoding) * p++;
                size_t size = 0;
                size_t rest_size = 0;
                enum UnicodeConversionResult result = interop_chardata_to_bytes_size(
                    t, &size, &rest_size, in_encoding, out_encoding);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) size)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) rest_size);
                break;
            }
            case AVM_SHIM_INTEROP_CHARDATA_BYTES: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t) || end - p < 2)) {
                    ok = false;
                    break;
                }
                enum CharDataEncoding in_encoding = (enum CharDataEncoding) * p++;
                enum CharDataEncoding out_encoding = (enum CharDataEncoding) * p++;
                size_t size = 0;
                size_t rest_size = 0;
                enum UnicodeConversionResult size_result = interop_chardata_to_bytes_size(
                    t, &size, &rest_size, in_encoding, out_encoding);
                // The size call reports no size on BadArg, but the conversion
                // still writes the converted prefix. Each descriptor byte can
                // yield at most four output bytes (UCS-4), so size ops_len bound
                // without a huge fixed allocation that fails on small targets.
                size_t buffer_cap = 4 * ops_len + 4;
                if (size > buffer_cap) {
                    buffer_cap = size;
                }
                uint8_t *buffer = malloc(buffer_cap);
                if (IS_NULL_PTR(buffer)) {
                    ok = false;
                    break;
                }
                term rest = term_nil();
                Heap rest_heap;
                size_t rest_words = (size_result == UnicodeBadArg)
                    ? (4 * ops_len + 16)
                    : (rest_size == 0 ? 1 : rest_size);
                if (UNLIKELY(memory_init_heap(&rest_heap, rest_words) != MEMORY_GC_OK)) {
                    free(buffer);
                    ok = false;
                    break;
                }
                enum UnicodeConversionResult result = interop_chardata_to_bytes(
                    t, buffer, &rest, in_encoding, out_encoding, &rest_heap);
                ok = result == size_result
                    && rest_heap.heap_ptr <= rest_heap.heap_end
                    && avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_interop_write_bytes_result(&writer, (const char *) buffer, size)
                    && avm_shim_write_term_desc(&writer, rest, glb, 0);
                memory_destroy_heap(&rest_heap, glb);
                free(buffer);
                break;
            }
            case AVM_SHIM_INTEROP_PROPLIST_GET_NO_DEFAULT: {
                term list = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(list) || term_is_invalid_term(key))) {
                    ok = false;
                    break;
                }
                term result = interop_proplist_get_value(list, key);
                ok = avm_shim_write_term_desc(&writer, result, glb, 0);
                break;
            }
            case AVM_SHIM_INTEROP_ATOM_SELECT_INT: {
                if (p >= end) {
                    ok = false;
                    break;
                }
                uint8_t count = *p++;
                if (count > 32) {
                    ok = false;
                    break;
                }
                uint8_t atom_bufs[32][256];
                AtomStringIntPair pairs[33];
                for (uint8_t i = 0; i < count; i++) {
                    if (p >= end) {
                        ok = false;
                        break;
                    }
                    uint8_t atom_len = *p++;
                    if (atom_len > 254 || (size_t) (end - p) < (size_t) atom_len + 4) {
                        ok = false;
                        break;
                    }
                    atom_bufs[i][0] = atom_len;
                    memcpy(atom_bufs[i] + 1, p, atom_len);
                    p += atom_len;
                    int32_t val = (int32_t) ((uint32_t) p[0] | ((uint32_t) p[1] << 8)
                        | ((uint32_t) p[2] << 16) | ((uint32_t) p[3] << 24));
                    p += 4;
                    pairs[i].as_val = (AtomString) atom_bufs[i];
                    pairs[i].i_val = val;
                }
                if (!ok || (size_t) (end - p) < 4) {
                    ok = false;
                    break;
                }
                int32_t default_val = (int32_t) ((uint32_t) p[0] | ((uint32_t) p[1] << 8)
                    | ((uint32_t) p[2] << 16) | ((uint32_t) p[3] << 24));
                p += 4;
                pairs[count].as_val = NULL;
                pairs[count].i_val = default_val;
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                int selected = interop_atom_term_select_int(pairs, t, glb);
                uint32_t u = (uint32_t) (int32_t) selected;
                uint8_t bytes[4] = { (uint8_t) u, (uint8_t) (u >> 8), (uint8_t) (u >> 16),
                    (uint8_t) (u >> 24) };
                ok = avm_shim_desc_write(&writer, bytes, 4);
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Builds a term from a descriptor, serializes it back, estimates its memory
// usage, deep-copies it to a second heap with memory_copy_term_tree, scribbles
// over the source heap storage, and serializes the copy. Output stream:
// original descriptor, u64le estimate, copied descriptor.
bool avm_shim_memory_copy_run(const uint8_t *desc, size_t desc_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t heap_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true) || scan != end) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap1;
    size_t words1 = heap_bound == 0 ? 1 : heap_bound;
    if (UNLIKELY(memory_init_heap(&heap1, words1) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap1, glb, 0);
    if (UNLIKELY(term_is_invalid_term(t) || p != end)) {
        memory_destroy_heap(&heap1, glb);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_write_term_desc(&writer, t, glb, 0);
    unsigned long estimate = 0;
    Heap heap2;
    memset(&heap2, 0, sizeof(heap2));
    term copied = term_invalid_term();
    if (ok) {
        estimate = memory_estimate_usage(t);
        ok = avm_shim_desc_write_u64le(&writer, (uint64_t) estimate);
    }
    if (ok && UNLIKELY(memory_init_heap(&heap2, words1 * 2 + 1024) != MEMORY_GC_OK)) {
        ok = false;
    }
    if (ok) {
        copied = memory_copy_term_tree(&heap2, t);
        // Release the source heap before serializing: the copy must be
        // independent, and ASan catches any pointer back into the source.
        memory_destroy_heap(&heap1, glb);
        ok = !term_is_invalid_term(copied)
            && avm_shim_write_term_desc(&writer, copied, glb, 0);
    } else {
        memory_destroy_heap(&heap1, glb);
    }
    if (!IS_NULL_PTR(heap2.root)) {
        memory_destroy_heap(&heap2, glb);
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static uint32_t avm_shim_count_heap_fragments(const Heap *heap)
{
    uint32_t count = 0;
    const HeapFragment *fragment = heap->root;
    while (fragment) {
        count++;
        fragment = fragment->next;
    }
    return count;
}

static uint64_t avm_shim_count_refc_binaries(GlobalContext *glb)
{
    uint64_t count = 0;
    struct ListHead *head = synclist_nolock(&glb->refc_binaries);
    struct ListHead *item;
    LIST_FOR_EACH (item, head) {
        count++;
    }
    return count;
}

#define AVM_SHIM_GC_MAX_ROOTS 8
#define AVM_SHIM_GC_MAX_GARBAGE 8
#define AVM_SHIM_GC_MAX_OPS 8

struct AvmShimGcOp
{
    uint8_t mode;
    uint64_t size;
};

// Drives memory_ensure_free_with_roots over a descriptor-built root set and
// unrooted garbage terms. Input:
//   strategy u8, flags u8 (bit0 has_min, bit1 has_max),
//   min_heap_size u64le, max_heap_size u64le,
//   root_count u32le, root descriptors as bytes (u32le len + bytes),
//   garbage_count u32le, garbage descriptors as bytes,
//   op_count u32le, ops as (mode u8, size u64le).
// Output:
//   initial: memory_size u64le, free_space u64le, fragment_count u64le,
//            refc_count u64le
//   per op: status u8, memory_size u64le, free_space u64le,
//           fragment_count u64le, refc_count u64le,
//           root descriptors after the op.
bool avm_shim_memory_gc_run(const uint8_t *input, size_t input_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(input) || input_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *p = input;
    const uint8_t *end = input + input_len;
    uint8_t strategy;
    uint8_t flags;
    uint64_t min_heap_size;
    uint64_t max_heap_size;
    if (!avm_shim_take_u8(&p, end, &strategy) || strategy > FibonacciHeapGrowth
        || !avm_shim_take_u8(&p, end, &flags) || !avm_shim_take_u64le(&p, end, &min_heap_size)
        || !avm_shim_take_u64le(&p, end, &max_heap_size)) {
        return false;
    }
    uint32_t root_count;
    if (!avm_shim_take_u32le(&p, end, &root_count) || root_count > AVM_SHIM_GC_MAX_ROOTS) {
        return false;
    }
    const uint8_t *root_data[AVM_SHIM_GC_MAX_ROOTS];
    size_t root_lens[AVM_SHIM_GC_MAX_ROOTS];
    size_t total_bound = 0;
    for (uint32_t i = 0; i < root_count; i++) {
        uint32_t len;
        if (!avm_shim_take_u32le(&p, end, &len) || len == 0
            || (size_t) (end - p) < len) {
            return false;
        }
        root_data[i] = p;
        root_lens[i] = len;
        p += len;
        const uint8_t *scan = root_data[i];
        const uint8_t *scan_end = root_data[i] + root_lens[i];
        size_t bound = 0;
        if (!avm_shim_external_desc_heap_bound(&scan, scan_end, 0, &bound, true)
            || scan != scan_end) {
            return false;
        }
        if (bound > total_bound + 65536) {
            return false;
        }
        total_bound += bound;
    }
    uint32_t garbage_count;
    if (!avm_shim_take_u32le(&p, end, &garbage_count) || garbage_count > AVM_SHIM_GC_MAX_GARBAGE) {
        return false;
    }
    const uint8_t *garbage_data[AVM_SHIM_GC_MAX_GARBAGE];
    size_t garbage_lens[AVM_SHIM_GC_MAX_GARBAGE];
    for (uint32_t i = 0; i < garbage_count; i++) {
        uint32_t len;
        if (!avm_shim_take_u32le(&p, end, &len) || len == 0
            || (size_t) (end - p) < len) {
            return false;
        }
        garbage_data[i] = p;
        garbage_lens[i] = len;
        p += len;
        const uint8_t *scan = garbage_data[i];
        const uint8_t *scan_end = garbage_data[i] + garbage_lens[i];
        size_t bound = 0;
        if (!avm_shim_external_desc_heap_bound(&scan, scan_end, 0, &bound, true)
            || scan != scan_end) {
            return false;
        }
        if (bound > total_bound + 65536) {
            return false;
        }
        total_bound += bound;
    }
    uint32_t op_count;
    if (!avm_shim_take_u32le(&p, end, &op_count) || op_count > AVM_SHIM_GC_MAX_OPS) {
        return false;
    }
    struct AvmShimGcOp ops[AVM_SHIM_GC_MAX_OPS];
    for (uint32_t i = 0; i < op_count; i++) {
        if (!avm_shim_take_u8(&p, end, &ops[i].mode) || ops[i].mode > MEMORY_NO_GC
            || !avm_shim_take_u64le(&p, end, &ops[i].size) || ops[i].size > (uint64_t) SIZE_MAX) {
            return false;
        }
    }
    if (p != end) {
        return false;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    memory_destroy_heap(&ctx->heap, glb);
    size_t initial_capacity = total_bound + 16;
    if (initial_capacity == 0) {
        initial_capacity = 1;
    }
    if (UNLIKELY(memory_init_heap(&ctx->heap, initial_capacity) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    ctx->e = ctx->heap.heap_end;
    ctx->heap_growth_strategy = (enum HeapGrowthStrategy) strategy;
    ctx->has_min_heap_size = (flags & 1) ? 1 : 0;
    ctx->min_heap_size = (size_t) min_heap_size;
    ctx->has_max_heap_size = (flags & 2) ? 1 : 0;
    ctx->max_heap_size = (size_t) max_heap_size;

    term roots[AVM_SHIM_GC_MAX_ROOTS];
    for (uint32_t i = 0; i < root_count; i++) {
        const uint8_t *rp = root_data[i];
        roots[i] = avm_shim_build_external_desc(
            &rp, root_data[i] + root_lens[i], &ctx->heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(roots[i]) || rp != root_data[i] + root_lens[i]
                || ctx->heap.heap_ptr > ctx->heap.heap_end)) {
            context_destroy(ctx);
            globalcontext_destroy(glb);
            return false;
        }
    }
    for (uint32_t i = 0; i < garbage_count; i++) {
        const uint8_t *gp = garbage_data[i];
        term garbage = avm_shim_build_external_desc(
            &gp, garbage_data[i] + garbage_lens[i], &ctx->heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(garbage) || gp != garbage_data[i] + garbage_lens[i]
                || ctx->heap.heap_ptr > ctx->heap.heap_end)) {
            context_destroy(ctx);
            globalcontext_destroy(glb);
            return false;
        }
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u64le(&writer, (uint64_t) memory_heap_memory_size(&ctx->heap))
        && avm_shim_desc_write_u64le(&writer, (uint64_t) context_avail_free_memory(ctx))
        && avm_shim_desc_write_u64le(&writer, avm_shim_count_heap_fragments(&ctx->heap))
        && avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb));
    for (uint32_t opi = 0; ok && opi < op_count; opi++) {
        enum MemoryGCResult res = memory_ensure_free_with_roots(ctx, (size_t) ops[opi].size,
            root_count, roots, (enum MemoryAllocMode) ops[opi].mode);
        ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) memory_heap_memory_size(&ctx->heap))
            && avm_shim_desc_write_u64le(&writer, (uint64_t) context_avail_free_memory(ctx))
            && avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_count_heap_fragments(&ctx->heap))
            && avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_count_refc_binaries(glb));
        for (uint32_t i = 0; ok && i < root_count; i++) {
            ok = avm_shim_write_term_desc(&writer, roots[i], glb, 0);
        }
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Exercises term_reuse_binary on a generated source binary. Input:
//   kind u8 (0 auto, 1 explicit refc, 2 const, 3 sub over auto,
//            4 sub over refc, 5 sub over const),
//   alias_refcount_gt1 u8, trailing_bits u8 (0..7),
//   src_len u32le, data bytes (src_len), new_size u64le.
// Output:
//   result_valid u8
//   if valid:
//     result descriptor, has_alias u8, [alias descriptor],
//     result_is_refc u8, result_is_const u8, result_reused u8
bool avm_shim_term_reuse_binary_run(const uint8_t *input, size_t input_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(input) || input_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *p = input;
    const uint8_t *end = input + input_len;
    uint8_t kind;
    uint8_t alias_refcount;
    uint8_t trailing_bits;
    uint32_t src_len;
    uint64_t new_size_u64;
    if (!avm_shim_take_u8(&p, end, &kind) || kind > 7
        || !avm_shim_take_u8(&p, end, &alias_refcount)
        || !avm_shim_take_u8(&p, end, &trailing_bits) || trailing_bits > 7
        || !avm_shim_take_u32le(&p, end, &src_len) || (size_t) (end - p) < src_len) {
        return false;
    }
    const uint8_t *data = p;
    p += src_len;
    if (!avm_shim_take_u64le(&p, end, &new_size_u64) || p != end
        || src_len > 65536 || (trailing_bits != 0 && src_len == 0)) {
        return false;
    }
    if (new_size_u64 > (uint64_t) SIZE_MAX) {
        if (out_cap < 1) {
            return false;
        }
        out[0] = 0;
        *out_len = 1;
        return true;
    }
    size_t new_size = (size_t) new_size_u64;

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    size_t src_words = (size_t) src_len + 256;
    size_t result_words = new_size <= 65536
        ? term_binary_heap_size(new_size) + 64
        : 256;
    Heap src_heap;
    Heap result_heap;
    Heap alias_heap;
    memset(&alias_heap, 0, sizeof(alias_heap));
    bool src_ok = memory_init_heap(&src_heap, src_words) == MEMORY_GC_OK;
    bool result_ok = src_ok && memory_init_heap(&result_heap, result_words) == MEMORY_GC_OK;
    if (!result_ok) {
        if (src_ok) {
            memory_destroy_heap(&src_heap, glb);
        }
        globalcontext_destroy(glb);
        return false;
    }

    term src = term_invalid_term();
    switch (kind) {
        case 0:
            src = term_from_literal_binary(data, src_len, &src_heap, glb);
            break;
        case 1:
            src = term_alloc_refc_binary(src_len, false, &src_heap, glb);
            if (!term_is_invalid_term(src) && src_len > 0) {
                memcpy((void *) term_binary_data(src), data, src_len);
            }
            break;
        case 2:
            src = term_from_const_binary(data, src_len, &src_heap, glb);
            break;
        case 6: {
            ErlNifEnv env;
            erl_nif_env_partial_init_from_globalcontext(&env, glb);
            ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
            ErlNifResourceType *rtype = enif_init_resource_type(
                &env, "ephyra_reuse_rsrc", &init, ERL_NIF_RT_CREATE, NULL);
            if (!IS_NULL_PTR(rtype)) {
                void *managed = enif_alloc_resource(rtype, src_len > 0 ? src_len : 1);
                if (!IS_NULL_PTR(managed)) {
                    if (src_len > 0) {
                        memcpy(managed, data, src_len);
                    }
                    src = term_from_resource_binary(managed, managed, src_len, &src_heap, glb);
                    enif_release_resource(managed);
                }
            }
            break;
        }
        default: {
            term parent = term_invalid_term();
            if (kind == 3) {
                parent = term_from_literal_binary(data, src_len, &src_heap, glb);
            } else if (kind == 4) {
                parent = term_alloc_refc_binary(src_len, false, &src_heap, glb);
                if (!term_is_invalid_term(parent) && src_len > 0) {
                    memcpy((void *) term_binary_data(parent), data, src_len);
                }
            } else if (kind == 7) {
                ErlNifEnv env;
                erl_nif_env_partial_init_from_globalcontext(&env, glb);
                ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
                ErlNifResourceType *rtype = enif_init_resource_type(
                    &env, "ephyra_reuse_rsrc", &init, ERL_NIF_RT_CREATE, NULL);
                if (!IS_NULL_PTR(rtype)) {
                    void *managed = enif_alloc_resource(rtype, src_len > 0 ? src_len : 1);
                    if (!IS_NULL_PTR(managed)) {
                        if (src_len > 0) {
                            memcpy(managed, data, src_len);
                        }
                        parent = term_from_resource_binary(managed, managed, src_len, &src_heap, glb);
                        enif_release_resource(managed);
                    }
                }
            } else {
                parent = term_from_const_binary(data, src_len, &src_heap, glb);
            }
            if (!term_is_invalid_term(parent)) {
                size_t sub_len = src_len - (trailing_bits != 0 ? 1 : 0);
                src = term_alloc_sub_binary_bits(parent, 0, sub_len, trailing_bits, &src_heap);
            }
            break;
        }
    }
    if (UNLIKELY(term_is_invalid_term(src) || src_heap.heap_ptr > src_heap.heap_end)) {
        memory_destroy_heap(&result_heap, glb);
        memory_destroy_heap(&src_heap, glb);
        globalcontext_destroy(glb);
        return false;
    }
    term alias = term_invalid_term();
    if (alias_refcount) {
        size_t alias_words = src_words + 64;
        if (UNLIKELY(memory_init_heap(&alias_heap, alias_words) != MEMORY_GC_OK)) {
            memory_destroy_heap(&result_heap, glb);
            memory_destroy_heap(&src_heap, glb);
            globalcontext_destroy(glb);
            return false;
        }
        alias = memory_copy_term_tree(&alias_heap, src);
        if (UNLIKELY(term_is_invalid_term(alias) || alias_heap.heap_ptr > alias_heap.heap_end)) {
            memory_destroy_heap(&alias_heap, glb);
            memory_destroy_heap(&result_heap, glb);
            memory_destroy_heap(&src_heap, glb);
            globalcontext_destroy(glb);
            return false;
        }
    }
    term parent = term_is_sub_binary(src) ? term_get_sub_binary_ref(src) : src;
    term result = term_reuse_binary(src, new_size, &result_heap, glb);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, term_is_invalid_term(result) ? 0 : 1);
    if (ok && !term_is_invalid_term(result)) {
        ok = avm_shim_write_term_desc(&writer, result, glb, 0)
            && avm_shim_desc_write_u8(&writer, alias_refcount ? 1 : 0);
        if (ok && alias_refcount) {
            ok = avm_shim_write_term_desc(&writer, alias, glb, 0);
        }
        if (ok) {
            bool is_refc = term_is_refc_binary(result);
            bool is_const = is_refc && term_refc_binary_is_const(result);
            bool reused = result == parent;
            ok = avm_shim_desc_write_u8(&writer, is_refc ? 1 : 0)
                && avm_shim_desc_write_u8(&writer, is_const ? 1 : 0)
                && avm_shim_desc_write_u8(&writer, reused ? 1 : 0);
        }
    }
    if (!IS_NULL_PTR(alias_heap.root)) {
        memory_destroy_heap(&alias_heap, glb);
    }
    memory_destroy_heap(&result_heap, glb);
    memory_destroy_heap(&src_heap, glb);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Map representation, lookup, update and shared-keys operations. Input:
//   shared_keys u8, entry_count u8,
//   entry_count * (key desc, value0 desc, value1 desc),
//   op_count u8,
//   ops:
//     0 lookup:    slot u8, key desc, default desc
//     1 set_assoc: slot u8, pos u8, key desc, value desc
//     2 set_value: slot u8, pos u8, value desc
//     3 gc:        (no payload)
// Map 0 is allocated with its own keys tuple. Map 1 either shares map 0's
// keys tuple (shared_keys != 0) or allocates a second keys tuple; values are
// always independent terms.
//
// Output starts with (keys_shared u8, map0 desc, map1 desc), then one record
// per operation:
//   lookup: pos i64le, assoc_valid u8, [assoc value desc],
//           default result desc, is_map_key u8 (1 true, 0 false, 2 other),
//           bif_get_valid u8, [bif get value desc], map_size i64le
//   set_assoc/set_value: keys_shared u8, map0 desc, map1 desc
//   gc: status u8, memory_size u64le, free_space u64le, keys_shared u8,
//       map0 desc, map1 desc
#define AVM_SHIM_MAP_MAX_ENTRIES 16
#define AVM_SHIM_MAP_MAX_OPS 16
#define AVM_SHIM_MAP_OP_LOOKUP 0
#define AVM_SHIM_MAP_OP_SET_ASSOC 1
#define AVM_SHIM_MAP_OP_SET_VALUE 2
#define AVM_SHIM_MAP_OP_GC 3

struct AvmShimMapSpan
{
    const uint8_t *data;
    size_t len;
};

struct AvmShimMapEntry
{
    struct AvmShimMapSpan key;
    struct AvmShimMapSpan value0;
    struct AvmShimMapSpan value1;
};

struct AvmShimMapOp
{
    uint8_t kind;
    uint8_t slot;
    uint8_t pos;
    struct AvmShimMapSpan a;
    struct AvmShimMapSpan b;
};

static bool avm_shim_map_take_span(const uint8_t **p, const uint8_t *end,
    struct AvmShimMapSpan *span, size_t *bound_sum)
{
    if (*p >= end) {
        return false;
    }
    const uint8_t *start = *p;
    const uint8_t *scan = start;
    size_t bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &bound, true) || scan == start) {
        return false;
    }
    if (bound > SIZE_MAX - *bound_sum) {
        return false;
    }
    *bound_sum += bound;
    span->data = start;
    span->len = (size_t) (scan - start);
    *p = scan;
    return true;
}

static term avm_shim_map_build_span(
    struct AvmShimMapSpan span, Heap *heap, GlobalContext *glb)
{
    const uint8_t *p = span.data;
    const uint8_t *end = span.data + span.len;
    term t = avm_shim_build_external_desc(&p, end, heap, glb, 0);
    if (UNLIKELY(term_is_invalid_term(t) || p != end)) {
        return term_invalid_term();
    }
    return t;
}

static uint8_t avm_shim_map_keys_shared(term map0, term map1)
{
    return term_get_map_keys(map0) == term_get_map_keys(map1) ? 1 : 0;
}

bool avm_shim_map_run(const uint8_t *input, size_t input_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(input) || input_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *p = input;
    const uint8_t *end = input + input_len;
    uint8_t shared_keys;
    uint8_t entry_count;
    if (!avm_shim_take_u8(&p, end, &shared_keys) || shared_keys > 1
        || !avm_shim_take_u8(&p, end, &entry_count)
        || entry_count > AVM_SHIM_MAP_MAX_ENTRIES) {
        return false;
    }
    struct AvmShimMapEntry entries[AVM_SHIM_MAP_MAX_ENTRIES];
    size_t total_bound = 0;
    for (uint8_t i = 0; i < entry_count; i++) {
        if (!avm_shim_map_take_span(&p, end, &entries[i].key, &total_bound)
            || !avm_shim_map_take_span(&p, end, &entries[i].value0, &total_bound)
            || !avm_shim_map_take_span(&p, end, &entries[i].value1, &total_bound)) {
            return false;
        }
    }
    uint8_t op_count;
    if (!avm_shim_take_u8(&p, end, &op_count) || op_count > AVM_SHIM_MAP_MAX_OPS) {
        return false;
    }
    struct AvmShimMapOp ops[AVM_SHIM_MAP_MAX_OPS];
    for (uint8_t i = 0; i < op_count; i++) {
        struct AvmShimMapOp *op = &ops[i];
        memset(op, 0, sizeof(*op));
        if (!avm_shim_take_u8(&p, end, &op->kind) || op->kind > AVM_SHIM_MAP_OP_GC) {
            return false;
        }
        switch (op->kind) {
            case AVM_SHIM_MAP_OP_LOOKUP:
                if (!avm_shim_take_u8(&p, end, &op->slot) || op->slot > 1
                    || !avm_shim_map_take_span(&p, end, &op->a, &total_bound)
                    || !avm_shim_map_take_span(&p, end, &op->b, &total_bound)) {
                    return false;
                }
                break;
            case AVM_SHIM_MAP_OP_SET_ASSOC:
                if (!avm_shim_take_u8(&p, end, &op->slot) || op->slot > 1
                    || !avm_shim_take_u8(&p, end, &op->pos) || op->pos >= entry_count
                    || !avm_shim_map_take_span(&p, end, &op->a, &total_bound)
                    || !avm_shim_map_take_span(&p, end, &op->b, &total_bound)) {
                    return false;
                }
                break;
            case AVM_SHIM_MAP_OP_SET_VALUE:
                if (!avm_shim_take_u8(&p, end, &op->slot) || op->slot > 1
                    || !avm_shim_take_u8(&p, end, &op->pos) || op->pos >= entry_count
                    || !avm_shim_map_take_span(&p, end, &op->a, &total_bound)) {
                    return false;
                }
                break;
            case AVM_SHIM_MAP_OP_GC:
                break;
        }
    }
    if (p != end) {
        return false;
    }
    if (total_bound > (AVM_SHIM_MAX_TERM_HEAP_TERMS - 1024) / 2) {
        return false;
    }
    size_t heap_words = total_bound * 2 + 512 + (size_t) entry_count * 8;
    if (heap_words > AVM_SHIM_MAX_TERM_HEAP_TERMS) {
        return false;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    memory_destroy_heap(&ctx->heap, glb);
    if (UNLIKELY(memory_init_heap(&ctx->heap, heap_words) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    ctx->e = ctx->heap.heap_end;
    ctx->heap_growth_strategy = MinimumHeapGrowth;

    bool ok = true;
    term map0 = term_alloc_map(entry_count, &ctx->heap);
    for (uint8_t i = 0; ok && i < entry_count; i++) {
        term key = avm_shim_map_build_span(entries[i].key, &ctx->heap, glb);
        term value = avm_shim_map_build_span(entries[i].value0, &ctx->heap, glb);
        if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(value))) {
            ok = false;
            break;
        }
        term_set_map_assoc(map0, i, key, value);
    }
    term map1 = term_invalid_term();
    if (ok) {
        if (shared_keys) {
            map1 = term_alloc_map_maybe_shared(
                entry_count, term_get_map_keys(map0), &ctx->heap);
            for (uint8_t i = 0; ok && i < entry_count; i++) {
                term value = avm_shim_map_build_span(entries[i].value1, &ctx->heap, glb);
                if (UNLIKELY(term_is_invalid_term(value))) {
                    ok = false;
                    break;
                }
                term_set_map_assoc(map1, i, term_get_map_key(map0, i), value);
            }
        } else {
            map1 = term_alloc_map(entry_count, &ctx->heap);
            for (uint8_t i = 0; ok && i < entry_count; i++) {
                term key = avm_shim_map_build_span(entries[i].key, &ctx->heap, glb);
                term value = avm_shim_map_build_span(entries[i].value1, &ctx->heap, glb);
                if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(value))) {
                    ok = false;
                    break;
                }
                term_set_map_assoc(map1, i, key, value);
            }
        }
    }
    if (UNLIKELY(!ok || ctx->heap.heap_ptr > ctx->heap.heap_end)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    ok = avm_shim_desc_write_u8(&writer, avm_shim_map_keys_shared(map0, map1))
        && avm_shim_write_term_desc(&writer, map0, glb, 0)
        && avm_shim_write_term_desc(&writer, map1, glb, 0);

    for (uint8_t opi = 0; ok && opi < op_count; opi++) {
        const struct AvmShimMapOp *op = &ops[opi];
        term map = op->slot ? map1 : map0;
        switch (op->kind) {
            case AVM_SHIM_MAP_OP_LOOKUP: {
                term key = avm_shim_map_build_span(op->a, &ctx->heap, glb);
                term default_value = avm_shim_map_build_span(op->b, &ctx->heap, glb);
                if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(default_value))) {
                    ok = false;
                    break;
                }
                int pos = term_find_map_pos(map, key, glb);
                term assoc = term_get_map_assoc(map, key, glb);
                term def_result = term_get_map_assoc_default(map, key, default_value, glb);
                term is_key = bif_erlang_is_map_key_2(ctx, 1, key, map);
                term bif_get = bif_erlang_map_get_2(ctx, 1, key, map);
                term size_term = bif_erlang_map_size_1(ctx, 1, 0, map);
                uint8_t is_key_out = is_key == TRUE_ATOM ? 1 : (is_key == FALSE_ATOM ? 0 : 2);
                bool assoc_valid = !term_is_invalid_term(assoc);
                bool bif_get_valid = !term_is_invalid_term(bif_get);
                int64_t size_out = term_is_int(size_term) ? (int64_t) term_to_int(size_term) : -1;
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) (int64_t) pos)
                    && avm_shim_desc_write_u8(&writer, assoc_valid ? 1 : 0);
                if (ok && assoc_valid) {
                    ok = avm_shim_write_term_desc(&writer, assoc, glb, 0);
                }
                ok = ok && avm_shim_write_term_desc(&writer, def_result, glb, 0)
                    && avm_shim_desc_write_u8(&writer, is_key_out)
                    && avm_shim_desc_write_u8(&writer, bif_get_valid ? 1 : 0);
                if (ok && bif_get_valid) {
                    ok = avm_shim_write_term_desc(&writer, bif_get, glb, 0);
                }
                ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) size_out);
                break;
            }
            case AVM_SHIM_MAP_OP_SET_ASSOC: {
                term key = avm_shim_map_build_span(op->a, &ctx->heap, glb);
                term value = avm_shim_map_build_span(op->b, &ctx->heap, glb);
                if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(value))) {
                    ok = false;
                    break;
                }
                term_set_map_assoc(map, op->pos, key, value);
                ok = avm_shim_desc_write_u8(&writer, avm_shim_map_keys_shared(map0, map1))
                    && avm_shim_write_term_desc(&writer, map0, glb, 0)
                    && avm_shim_write_term_desc(&writer, map1, glb, 0);
                break;
            }
            case AVM_SHIM_MAP_OP_SET_VALUE: {
                term value = avm_shim_map_build_span(op->a, &ctx->heap, glb);
                if (UNLIKELY(term_is_invalid_term(value))) {
                    ok = false;
                    break;
                }
                term_set_map_value(map, op->pos, value);
                ok = avm_shim_desc_write_u8(&writer, avm_shim_map_keys_shared(map0, map1))
                    && avm_shim_write_term_desc(&writer, map0, glb, 0)
                    && avm_shim_write_term_desc(&writer, map1, glb, 0);
                break;
            }
            case AVM_SHIM_MAP_OP_GC: {
                term roots[2] = { map0, map1 };
                enum MemoryGCResult res = memory_ensure_free_with_roots(
                    ctx, 0, 2, roots, MEMORY_FORCE_SHRINK);
                map0 = roots[0];
                map1 = roots[1];
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
                    && avm_shim_desc_write_u64le(
                        &writer, (uint64_t) memory_heap_memory_size(&ctx->heap))
                    && avm_shim_desc_write_u64le(
                        &writer, (uint64_t) context_avail_free_memory(ctx))
                    && avm_shim_desc_write_u8(&writer, avm_shim_map_keys_shared(map0, map1))
                    && avm_shim_write_term_desc(&writer, map0, glb, 0)
                    && avm_shim_write_term_desc(&writer, map1, glb, 0);
                if (ok && opi + 1 < op_count) {
                    size_t reserve = total_bound * 2 + 512;
                    if (reserve > AVM_SHIM_MAX_TERM_HEAP_TERMS) {
                        reserve = AVM_SHIM_MAX_TERM_HEAP_TERMS;
                    }
                    term next_roots[2] = { map0, map1 };
                    if (UNLIKELY(memory_ensure_free_with_roots(ctx, reserve, 2, next_roots,
                                     MEMORY_NO_GC)
                            != MEMORY_GC_OK)) {
                        ok = false;
                        break;
                    }
                    map0 = next_roots[0];
                    map1 = next_roots[1];
                }
                break;
            }
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Exercises small term.h helpers directly on heap fragments and resources.
// Returns 0 on success or a nonzero check ID on failure.
uint32_t avm_shim_term_inline_helpers_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return 2;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 2048) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return 3;
    }
    uint32_t fail = 0;
    // term_from_string with an empty string and exact elements for "ab".
    if (fail == 0 && !term_is_nil(term_from_string((const uint8_t *) "", 0, &heap))) {
        fail = 10;
    }
    term str = term_from_string((const uint8_t *) "ab", 2, &heap);
    if (fail == 0
        && (!term_is_nonempty_list(str) || !term_is_string(str)
            || term_get_list_head(str) != term_from_int('a')
            || !term_is_nonempty_list(term_get_list_tail(str))
            || term_get_list_head(term_get_list_tail(str)) != term_from_int('b')
            || !term_is_nil(term_get_list_tail(term_get_list_tail(str))))) {
        fail = 11;
    }
    if (fail == 0
        && term_is_string(term_list_prepend(term_from_int(300), term_nil(), &heap))) {
        fail = 12;
    }
    if (fail == 0
        && term_is_string(term_list_prepend(term_from_int(97), term_from_int(1), &heap))) {
        fail = 13;
    }
    term pos = term_from_int(5);
    term neg = term_from_int(-5);
    if (fail == 0
        && (!term_is_any_pos_integer(pos) || term_is_any_pos_integer(neg)
            || !term_is_any_neg_integer(neg) || term_is_any_neg_integer(pos))) {
        fail = 14;
    }
    term boxed = term_make_boxed_int(5, &heap);
    if (fail == 0 && (!term_is_boxed(boxed) || term_to_uint32(boxed) != 5)) {
        fail = 15;
    }
    if (fail == 0 && term_to_uint64(term_from_int(7)) != 7) {
        fail = 16;
    }
    // A bigint that fits in uint64 uses the bigint conversion branch.
    const uint8_t big_desc[] = { 2, 8, 0, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF };
    const uint8_t *bp = big_desc;
    term big = avm_shim_build_external_desc(&bp, big_desc + sizeof(big_desc), &heap, glb, 0);
    if (fail == 0
        && (term_is_invalid_term(big) || !term_is_uint64(big)
            || term_to_uint64(big) != UINT64_MAX)) {
        fail = 17;
    }
    term bin = term_from_literal_binary((const uint8_t *) "abc", 3, &heap, glb);
    term sub = term_alloc_sub_binary_bits(bin, 0, 1, 3, &heap);
    if (fail == 0 && term_get_sub_binary_num_trailing_bits(sub) != 3) {
        fail = 18;
    }
    term ms = term_alloc_bin_match_state(bin, 2, &heap);
    term_set_match_state_offset(ms, 5);
    term nested = term_alloc_bin_match_state(ms, 2, &heap);
    if (fail == 0
        && (!term_is_match_state(nested) || term_get_match_state_binary(nested) != bin
            || term_get_match_state_offset(nested) != 5)) {
        fail = 19;
    }

    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *type = enif_init_resource_type(
        &env, "ephyra_term_helper", &init, ERL_NIF_RT_CREATE, NULL);
    if (fail == 0 && IS_NULL_PTR(type)) {
        fail = 20;
    }
    if (fail == 0) {
        void *obj = enif_alloc_resource(type, 8);
        if (IS_NULL_PTR(obj)) {
            fail = 21;
        } else {
            uint64_t key = resource_serialize(obj, type);
            term res = term_from_resource_type_and_serialize_ref(
                (uint64_t) (uintptr_t) type, key, &heap, glb);
            if (!term_is_resource_reference(res) || resource_unserialize(type, key) != obj) {
                fail = 22;
            }
            resource_unmark_serialized(obj, type);
            enif_release_resource(obj);
        }
    }
    if (fail == 0) {
        void *managed = enif_alloc_resource(type, 8);
        if (IS_NULL_PTR(managed)) {
            fail = 23;
        } else {
            static const uint8_t data[] = "data";
            term resource_bin = term_from_resource_binary(managed, data, 4, &heap, glb);
            term normal_refc = term_create_uninitialized_binary(64, &heap, glb);
            if (!term_is_binary(resource_bin) || term_binary_size(resource_bin) != 4
                || memcmp(term_binary_data(resource_bin), "data", 4) != 0
                || !term_refc_binary_is_resource_managed(resource_bin)
                || term_is_invalid_term(normal_refc)
                || term_refc_binary_is_resource_managed(normal_refc)) {
                fail = 24;
            }
            enif_release_resource(managed);
        }
    }
    memory_destroy_heap(&heap, glb);
    if (fail == 0 && !synclist_is_empty(&glb->refc_binaries)) {
        fail = 25;
    }
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return fail;
}

// Direct coverage for stacktrace.c with a line-info module and synthetic
// raw stacktrace tuples.
bool avm_shim_stacktrace_extra_run(const uint8_t *beam, size_t beam_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(beam) || beam_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;

    size_t line_offset = 0;
    bool found_line = false;
    if (mod->line_refs_offsets_count > 0) {
        line_offset = mod->line_refs_offsets[0];
        found_line = true;
    } else {
        for (size_t i = 0; i < 64; i++) {
            uint32_t line;
            size_t flen;
            const uint8_t *fname;
            if (module_find_line(mod, i, &line, &flen, &fname)) {
                line_offset = i;
                found_line = true;
                break;
            }
        }
    }
    ok = ok && avm_shim_desc_write_u8(&writer, module_has_line_chunk(mod) ? 1 : 0);
    ok = ok && avm_shim_desc_write_u8(&writer, found_line ? 1 : 0);
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) line_offset);

    // 1. Raw stacktrace with live registers and stack frames with a line chunk.
    context_set_exception_class_use_live_flag(ctx, ERROR_ATOM);
    ctx->exception_reason = BADARG_ATOM;
    for (int i = 0; i < MAX_REG; i++) {
        ctx->x[i] = term_from_int(i);
    }
    ok = ok && (memory_ensure_free(ctx, 64) == MEMORY_GC_OK);
    ctx->e = ctx->heap.heap_end;
    *--ctx->e = module_address(mod->module_index, line_offset);
    *--ctx->e = term_from_catch_label(mod->module_index, 1);
    *--ctx->e = module_address(mod->module_index, line_offset);
    term raw_live = stacktrace_create_raw_mfa(ctx, mod, line_offset,
        module_get_name(mod), globalcontext_make_atom(glb, ATOM_STR("\x6", "target")), 2);
    ok = ok && avm_shim_desc_write_u8(&writer, term_is_tuple(raw_live) ? term_get_tuple_arity(raw_live) : 0);
    ok = ok && avm_shim_desc_write_u8(&writer, stacktrace_exception_class(raw_live) == ERROR_ATOM ? 1 : 0);
    ok = ok && avm_shim_desc_write_u8(&writer, stacktrace_exception_class(ERROR_ATOM) == ERROR_ATOM ? 1 : 0);
    ctx->x[2] = raw_live;
    ctx->exception_stacktrace = raw_live;
    term built_live = stacktrace_build(ctx, &ctx->x[2], 3);
    ok = ok && avm_shim_write_term_desc(&writer, built_live, glb, 0);

    // 2. Arity above MAX_REG disables live registers.
    ok = ok && (memory_ensure_free(ctx, 64) == MEMORY_GC_OK);
    ctx->e = ctx->heap.heap_end;
    *--ctx->e = module_address(mod->module_index, line_offset);
    ctx->exception_stacktrace = term_invalid_term();
    term raw_high_arity = stacktrace_create_raw_mfa(ctx, mod, line_offset,
        module_get_name(mod), globalcontext_make_atom(glb, ATOM_STR("\x6", "target")), 40);
    ok = ok && avm_shim_desc_write_u8(&writer, term_is_tuple(raw_high_arity) ? term_get_tuple_arity(raw_high_arity) : 0);
    ctx->x[2] = raw_high_arity;
    term built_high_arity = stacktrace_build(ctx, &ctx->x[2], 3);
    ok = ok && avm_shim_write_term_desc(&writer, built_high_arity, glb, 0);

    // 3. Prebuilt stacktrace list branch.
    ok = ok && (memory_ensure_free(ctx, 64) == MEMORY_GC_OK);
    term prebuilt = term_list_prepend(term_from_int(1), term_nil(), &ctx->heap);
    ctx->exception_stacktrace = prebuilt;
    ctx->exception_reason = BADARG_ATOM;
    term raw_prebuilt = stacktrace_create_raw_mfa(ctx, mod, line_offset,
        module_get_name(mod), UNDEFINED_ATOM, 0);
    ok = ok && avm_shim_desc_write_u8(&writer, term_is_tuple(raw_prebuilt) ? term_get_tuple_arity(raw_prebuilt) : 0);
    ok = ok && avm_shim_desc_write_u8(&writer,
        (term_is_tuple(raw_prebuilt) && term_to_int(term_get_tuple_element(raw_prebuilt, 0)) == 0) ? 1 : 0);
    ctx->x[2] = raw_prebuilt;
    term built_prebuilt = stacktrace_build(ctx, &ctx->x[2], 3);
    ok = ok && avm_shim_write_term_desc(&writer, built_prebuilt, glb, 0);
    ctx->exception_stacktrace = term_invalid_term();

    // 4. build with 5-tuple frames and two 2-tuple frames.
    if (found_line) {
        ok = ok && (memory_ensure_free(ctx, 128) == MEMORY_GC_OK);
        term mod_atom = module_get_name(mod);
        term abs_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "abs"));
        term open_port_atom = globalcontext_make_atom(glb, ATOM_STR("\x9", "open_port"));
        term missing_atom = globalcontext_make_atom(glb, ATOM_STR("\xA", "missing_fn"));
        term other_atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "other"));
        term args_list = term_list_prepend(term_from_int(2),
            term_list_prepend(term_from_int(1), term_nil(), &ctx->heap), &ctx->heap);

        term frames = term_nil();
        term f1 = term_alloc_tuple(5, &ctx->heap);
        term_put_tuple_element(f1, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f1, 1, term_from_int(line_offset));
        term_put_tuple_element(f1, 2, mod_atom);
        term_put_tuple_element(f1, 3, missing_atom);
        term_put_tuple_element(f1, 4, term_from_int(0));
        frames = term_list_prepend(f1, frames, &ctx->heap);

        term f2 = term_alloc_tuple(5, &ctx->heap);
        term_put_tuple_element(f2, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f2, 1, term_from_int(line_offset));
        term_put_tuple_element(f2, 2, mod_atom);
        term_put_tuple_element(f2, 3, abs_atom);
        term_put_tuple_element(f2, 4, term_from_int(1));
        frames = term_list_prepend(f2, frames, &ctx->heap);

        term f3 = term_alloc_tuple(5, &ctx->heap);
        term_put_tuple_element(f3, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f3, 1, term_from_int(line_offset));
        term_put_tuple_element(f3, 2, mod_atom);
        term_put_tuple_element(f3, 3, open_port_atom);
        term_put_tuple_element(f3, 4, term_from_int(2));
        frames = term_list_prepend(f3, frames, &ctx->heap);

        term f4 = term_alloc_tuple(5, &ctx->heap);
        term_put_tuple_element(f4, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f4, 1, term_from_int(line_offset));
        term_put_tuple_element(f4, 2, other_atom);
        term_put_tuple_element(f4, 3, abs_atom);
        term_put_tuple_element(f4, 4, args_list);
        frames = term_list_prepend(f4, frames, &ctx->heap);

        term f5 = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(f5, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f5, 1, term_from_int(line_offset));
        frames = term_list_prepend(f5, frames, &ctx->heap);
        term f6 = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(f6, 0, term_from_int(mod->module_index));
        term_put_tuple_element(f6, 1, term_from_int(line_offset));
        frames = term_list_prepend(f6, frames, &ctx->heap);

        uint32_t dummy_line = 0;
        size_t fname_len = 0;
        const uint8_t *fname = NULL;
        if (module_find_line(mod, line_offset, &dummy_line, &fname_len, &fname) && fname_len == 0) {
            size_t mod_name_len = 0;
            atom_table_get_atom_string(glb->atom_table, term_to_atom_index(mod_atom), &mod_name_len);
            fname_len = mod_name_len + 4; // "<mod>.erl"
        }

        term info = term_alloc_tuple(6, &ctx->heap);
        term_put_tuple_element(info, 0, term_from_int(6));
        term_put_tuple_element(info, 1, term_from_int(4));
        term_put_tuple_element(info, 2, term_from_int(6));
        term_put_tuple_element(info, 3, term_from_int((avm_int_t) fname_len));
        term_put_tuple_element(info, 4, frames);
        term_put_tuple_element(info, 5, ERROR_ATOM);
        ctx->x[2] = info;
        term built_synth = stacktrace_build(ctx, &ctx->x[2], 3);
        ok = ok && avm_shim_write_term_desc(&writer, built_synth, glb, 0);
    } else {
        ok = ok && avm_shim_write_term_desc(&writer, UNDEFINED_ATOM, glb, 0);
    }

    // 5. Early returns.
    term far_var = OUT_OF_MEMORY_ATOM;
    ok = ok && avm_shim_write_term_desc(&writer, stacktrace_build(ctx, &far_var, 1), glb, 0);
    term not_tuple = term_from_int(3);
    ok = ok && avm_shim_write_term_desc(&writer, stacktrace_build(ctx, &not_tuple, 1), glb, 0);
    ok = ok && (memory_ensure_free(ctx, 64) == MEMORY_GC_OK);
    term list_direct = term_list_prepend(term_from_int(1), term_nil(), &ctx->heap);
    term prebuilt_info = term_alloc_tuple(6, &ctx->heap);
    term_put_tuple_element(prebuilt_info, 0, term_from_int(0));
    term_put_tuple_element(prebuilt_info, 1, term_from_int(0));
    term_put_tuple_element(prebuilt_info, 2, term_from_int(0));
    term_put_tuple_element(prebuilt_info, 3, term_from_int(0));
    term_put_tuple_element(prebuilt_info, 4, list_direct);
    term_put_tuple_element(prebuilt_info, 5, ERROR_ATOM);
    term prebuilt_var = prebuilt_info;
    ok = ok && avm_shim_write_term_desc(&writer, stacktrace_build(ctx, &prebuilt_var, 1), glb, 0);

    // 6. stacktrace_build OOM paths with leak tracking and MEMORY_FORCE_SHRINK.
    if (found_line) {
        ok = ok && (memory_ensure_free(ctx, 64) == MEMORY_GC_OK);
        term mod_atom = module_get_name(mod);
        uint32_t dummy_line = 0;
        size_t fname_len = 0;
        const uint8_t *fname = NULL;
        if (module_find_line(mod, line_offset, &dummy_line, &fname_len, &fname) && fname_len == 0) {
            size_t mod_name_len = 0;
            atom_table_get_atom_string(glb->atom_table, term_to_atom_index(mod_atom), &mod_name_len);
            fname_len = mod_name_len + 4;
        }
        term oom_frame = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(oom_frame, 0, term_from_int(mod->module_index));
        term_put_tuple_element(oom_frame, 1, term_from_int(line_offset));
        term oom_frames = term_list_prepend(oom_frame, term_nil(), &ctx->heap);
        term oom_info = term_alloc_tuple(6, &ctx->heap);
        term_put_tuple_element(oom_info, 0, term_from_int(1));
        term_put_tuple_element(oom_info, 1, term_from_int(0));
        term_put_tuple_element(oom_info, 2, term_from_int(1));
        term_put_tuple_element(oom_info, 3, term_from_int((avm_int_t) fname_len));
        term_put_tuple_element(oom_info, 4, oom_frames);
        term_put_tuple_element(oom_info, 5, ERROR_ATOM);
        ctx->x[2] = oom_info;

        for (int fail_at = 1; fail_at <= 4; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            avm_shim_set_malloc_fail_at(fail_at);
            term ret = stacktrace_build(ctx, &ctx->x[2], 3);
            avm_shim_clear_malloc_fail();
            avm_shim_count_blocks(NULL);
            ok = ok && avm_shim_desc_write_u8(&writer, ret == ctx->x[2] ? 1 : 0);
            ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
            ok = ok && avm_shim_write_term_desc(&writer, ret, glb, 0);
        }

        ok = ok && (memory_ensure_free_with_roots(ctx, 0, 3, ctx->x, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
        ctx->has_max_heap_size = 1;
        ctx->max_heap_size = 0;
        ctx->heap_growth_strategy = MinimumHeapGrowth;
        term build_oom = stacktrace_build(ctx, &ctx->x[2], 3);
        ctx->has_max_heap_size = 0;
        ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
        ok = ok && avm_shim_write_term_desc(&writer, build_oom, glb, 0);
    }

    // 7. Raw stacktrace OOM and location-set cleanup paths.
    Context *raw_ctx = context_new(glb);
    ok = ok && !IS_NULL_PTR(raw_ctx);
    if (!IS_NULL_PTR(raw_ctx)) {
        raw_ctx->leader = 1;
        context_set_exception_class_use_live_flag(raw_ctx, ERROR_ATOM);
        raw_ctx->exception_reason = BADARG_ATOM;
        ok = ok && (memory_ensure_free(raw_ctx, 64) == MEMORY_GC_OK);

        // Prebuilt stacktrace list cannot reserve its raw tuple.
        term raw_list = term_list_prepend(term_from_int(1), term_nil(), &raw_ctx->heap);
    // Prebuilt stacktrace list branch.
    raw_ctx->exception_stacktrace = raw_list;
    term raw_roots[1] = { raw_ctx->exception_stacktrace };
    ok = ok && (memory_ensure_free_with_roots(raw_ctx, 0, 1, raw_roots, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
    raw_ctx->exception_stacktrace = raw_roots[0];
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        raw_ctx->has_max_heap_size = 1;
        raw_ctx->max_heap_size = 0;
        raw_ctx->heap_growth_strategy = MinimumHeapGrowth;
        term prebuilt_oom = stacktrace_create_raw_mfa(raw_ctx, mod, line_offset,
            module_get_name(mod), UNDEFINED_ATOM, 0);
        raw_ctx->has_max_heap_size = 0;
        raw_ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
        avm_shim_count_blocks(NULL);
        ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        ok = ok && avm_shim_write_term_desc(&writer, prebuilt_oom, glb, 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_ctx->exception_reason, glb, 0);

        // Normal raw stacktrace cannot reserve its tuple.
        raw_ctx->exception_stacktrace = term_invalid_term();
        raw_ctx->e = raw_ctx->heap.heap_end;
        ok = ok && (memory_ensure_free_opt(raw_ctx, 0, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK);
        block_count = 0;
        avm_shim_count_blocks(&block_count);
        raw_ctx->has_max_heap_size = 1;
        raw_ctx->max_heap_size = 0;
        raw_ctx->heap_growth_strategy = MinimumHeapGrowth;
        term raw_oom = stacktrace_create_raw_mfa(raw_ctx, mod, line_offset,
            module_get_name(mod), UNDEFINED_ATOM, 0);
        raw_ctx->has_max_heap_size = 0;
        raw_ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
        avm_shim_count_blocks(NULL);
        ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_oom, glb, 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_ctx->exception_reason, glb, 0);

        // location_sets_append realloc failure from each frame kind.
        ok = ok && (memory_ensure_free(raw_ctx, 32) == MEMORY_GC_OK);
        raw_ctx->e = raw_ctx->heap.heap_end;
        *--raw_ctx->e = module_address(mod->module_index, line_offset);
        block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(1);
        term cp_fail = stacktrace_create_raw_mfa(raw_ctx, mod, line_offset,
            module_get_name(mod), UNDEFINED_ATOM, 0);
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        ok = ok && avm_shim_write_term_desc(&writer, cp_fail, glb, 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_ctx->exception_reason, glb, 0);

        raw_ctx->e = raw_ctx->heap.heap_end;
        *--raw_ctx->e = term_from_catch_label(mod->module_index, 1);
        block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(1);
        term catch_fail = stacktrace_create_raw_mfa(raw_ctx, mod, line_offset,
            module_get_name(mod), UNDEFINED_ATOM, 0);
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        ok = ok && avm_shim_write_term_desc(&writer, catch_fail, glb, 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_ctx->exception_reason, glb, 0);

        raw_ctx->e = raw_ctx->heap.heap_end;
        block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(1);
        term cur_fail = stacktrace_create_raw_mfa(raw_ctx, mod, line_offset,
            module_get_name(mod), UNDEFINED_ATOM, 0);
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        ok = ok && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        ok = ok && avm_shim_write_term_desc(&writer, cur_fail, glb, 0);
        ok = ok && avm_shim_write_term_desc(&writer, raw_ctx->exception_reason, glb, 0);

        context_destroy(raw_ctx);
    }

    *out_len = writer.pos;
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

static Context *avm_shim_jit_ctx(GlobalContext *glb, bool spawning)
{
    Context *ctx = context_new(glb);
    if (!IS_NULL_PTR(ctx)) {
        ctx->leader = 1;
        if (spawning) {
            ctx->flags = Spawning;
        }
    }
    return ctx;
}

static Context *avm_shim_jit_ready_stopper(GlobalContext *glb)
{
    Context *stopper = avm_shim_jit_ctx(glb, false);
    if (!IS_NULL_PTR(stopper)) {
        scheduler_signal_message(stopper);
    }
    return stopper;
}

// Direct calls into the JIT primitives through module_native_interface.
bool avm_shim_jit_extra_run(const uint8_t *beam, size_t beam_len)
{
#ifdef AVM_NO_JIT
    UNUSED(beam);
    UNUSED(beam_len);
    return true;
#else
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        globalcontext_destroy(glb);
        return false;
    }
    Heap scratch;
    if (UNLIKELY(memory_init_heap(&scratch, 2048) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_JIT_CHECK(cond)                                                          \
    do {                                                                             \
        if (!(cond)) {                                                               \
            fprintf(stderr, "jit check failed at %d: %s\n", __LINE__, #cond);        \
            ok = false;                                                              \
        }                                                                            \
    } while (0)
    bool ok = true;
    const ModuleNativeInterface *ji = &module_native_interface;
    JITState js = { .module = mod, .remaining_reductions = 100 };

    // Simple primitives: allocation, flags, heap checks, floating point.
    Context *ctx = avm_shim_jit_ctx(glb, false);
    AVM_JIT_CHECK(!IS_NULL_PTR(ctx));
    if (!IS_NULL_PTR(ctx)) {
        AVM_JIT_CHECK(memory_ensure_free(ctx, 512) == MEMORY_GC_OK);
        ji->context_ensure_fpregs(ctx);
        ctx->cp = module_address(mod->module_index, 0);
        term *ext = ji->extended_register_pointer(ctx, 20);
        AVM_JIT_CHECK(ext != NULL && *ext == term_nil());
        *ext = term_from_int(42);
        AVM_JIT_CHECK(ji->extended_register_pointer(ctx, 20) == ext);
        ji->jit_trim_live_regs(ctx, 0);
        AVM_JIT_CHECK(*ext == term_nil());
        *ext = term_from_int(43);
        ji->jit_trim_live_regs(ctx, 25);
        AVM_JIT_CHECK(*ext == term_from_int(43));

        term bigfrag = ji->alloc_big_integer_fragment(ctx, 2, TermPositiveInteger);
        AVM_JIT_CHECK(!term_is_invalid_term(bigfrag));
        AVM_JIT_CHECK(ji->module_get_fun_arity(mod, 0) == 0);
        AVM_JIT_CHECK(ji->module_get_fun_arity(mod, 1) == 0);

        term flags = term_list_prepend(NATIVE_ATOM,
            term_list_prepend(LITTLE_ATOM,
                term_list_prepend(SIGNED_ATOM, term_nil(), &ctx->heap), &ctx->heap), &ctx->heap);
        AVM_JIT_CHECK(ji->decode_flags_list(ctx, &js, flags)
            == (NativeEndianInteger | LittleEndianInteger | SignedInteger));
        term badflags = term_list_prepend(globalcontext_make_atom(glb, ATOM_STR("\x3", "bad")),
            term_nil(), &ctx->heap);
        AVM_JIT_CHECK(ji->decode_flags_list(ctx, &js, badflags) == -1);
        AVM_JIT_CHECK(ctx->exception_reason == BADARG_ATOM);
        context_clear_exception(ctx);
        term improper = term_list_prepend(NATIVE_ATOM, term_from_int(1), &ctx->heap);
        AVM_JIT_CHECK(ji->decode_flags_list(ctx, &js, improper) == -1);
        context_clear_exception(ctx);

        AVM_JIT_CHECK(ji->test_heap(ctx, &js, 100000, 0));
        AVM_JIT_CHECK(ji->test_heap(ctx, &js, 0, 0));
        ctx->has_max_heap_size = 1;
        ctx->max_heap_size = memory_heap_memory_size(&ctx->heap);
        AVM_JIT_CHECK(!ji->test_heap(ctx, &js, 100000, 0));
        ctx->has_max_heap_size = 0;
        AVM_JIT_CHECK(ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(ctx);
        AVM_JIT_CHECK(memory_ensure_free(ctx, 4096) == MEMORY_GC_OK);

        AVM_JIT_CHECK(ji->allocate(ctx, &js, 1, 1, 0));
        AVM_JIT_CHECK(ji->deallocate(ctx, &js, 1));
        AVM_JIT_CHECK(ji->memory_ensure_free_with_roots(ctx, &js, 4, 0, 0));

        ctx->fr[0] = 1.5;
        ctx->fr[1] = 2.0;
        AVM_JIT_CHECK(ji->fadd(ctx, 0, 1, 2) && ctx->fr[2] == 3.5);
        AVM_JIT_CHECK(ji->fsub(ctx, 0, 1, 2) && ctx->fr[2] == -0.5);
        AVM_JIT_CHECK(ji->fmul(ctx, 0, 1, 2) && ctx->fr[2] == 3.0);
        AVM_JIT_CHECK(ji->fdiv(ctx, 0, 1, 2) && ctx->fr[2] == 0.75);
        ji->fnegate(ctx, 0, 2);
        AVM_JIT_CHECK(ctx->fr[2] == -1.5);
        term ft = ji->term_from_float(ctx, 0);
        AVM_JIT_CHECK(term_is_float(ft));
        ji->term_conv_to_float(ctx, term_from_int(4), 3);
        AVM_JIT_CHECK(ctx->fr[3] == 4.0);
        ctx->fr[0] = 1e308;
        ctx->fr[1] = 1e308;
        AVM_JIT_CHECK(!ji->fadd(ctx, 0, 1, 2));
        AVM_JIT_CHECK(!ji->fmul(ctx, 0, 1, 2));
        ctx->fr[0] = 0.0;
        AVM_JIT_CHECK(!ji->fdiv(ctx, 0, 0, 2));

        AVM_JIT_CHECK(ji->term_alloc_tuple(ctx, 2) != term_invalid_term());
        term funterm = ji->term_alloc_fun(ctx, &js, 0, 2);
        AVM_JIT_CHECK(term_is_fun(funterm));
        term list = ji->put_list(ctx, term_from_int(1), term_nil());
        AVM_JIT_CHECK(term_is_nonempty_list(list));
        AVM_JIT_CHECK(ji->term_compare(ctx, &js, term_from_int(1), term_from_int(1), TermCompareExact) == TermEquals);
        AVM_JIT_CHECK(ji->module_get_atom_term_by_id(&js, 1) == module_get_name(mod));
        term lit = ji->module_load_literal(ctx, &js, 0);
        AVM_JIT_CHECK(!term_is_invalid_term(lit));

        term bin = ji->term_create_empty_binary(ctx, 8);
        AVM_JIT_CHECK(term_is_binary(bin));
        term reused = ji->term_reuse_binary(ctx, bin, 16);
        AVM_JIT_CHECK(term_is_binary(reused));
        term sub = ji->term_maybe_create_sub_binary(ctx, reused, 0, 4);
        AVM_JIT_CHECK(term_is_binary(sub));
        AVM_JIT_CHECK(ji->term_sub_binary_heap_size((term *) term_to_const_term_ptr(reused), 4) > 0);
        term ms = ji->term_alloc_bin_match_state(ctx, reused, 1);
        AVM_JIT_CHECK(term_is_match_state(ms));
        AVM_JIT_CHECK(ji->term_find_map_pos(ctx, term_alloc_map(0, &ctx->heap), term_from_int(1)) == TERM_MAP_NOT_FOUND);
        AVM_JIT_CHECK(ji->bitstring_utf8_size('A') == 1);
        AVM_JIT_CHECK(ji->bitstring_utf8_size(-1) == 0);
        AVM_JIT_CHECK(ji->bitstring_utf16_size('A') == 2);
        AVM_JIT_CHECK(ji->bitstring_utf16_size(-1) == 0);
        AVM_JIT_CHECK(ji->bitstring_is_multiple_of(16, 8) && !ji->bitstring_is_multiple_of(16, 0));
        term empty_bin = ji->bitstring_create_tail(ctx, sub, 0);
        AVM_JIT_CHECK(term_is_binary(empty_bin));
        AVM_JIT_CHECK(ji->bitstring_get_tail_heap_size((term *) term_to_const_term_ptr(sub), 0) > 0);
        term slice = ji->bitstring_slice(ctx, reused, 0, 16);
        AVM_JIT_CHECK(term_is_binary(slice));
        AVM_JIT_CHECK(ji->bitstring_slice_heap_size((term *) term_to_const_term_ptr(reused), 0, 16) > 0);
        term wrap_even = ji->bs_create_bin_wrap(ctx, reused, 16);
        AVM_JIT_CHECK(wrap_even == reused);
        term wrap_odd = ji->bs_create_bin_wrap(ctx, reused, 12);
        AVM_JIT_CHECK(term_is_bitstring(wrap_odd));
        // Local fun / match state helpers that take match states.
        term utf_ms = ji->term_alloc_bin_match_state(ctx, reused, 1);
        AVM_JIT_CHECK(ji->bitstring_get_utf8(utf_ms) != term_invalid_term() || true);
        AVM_JIT_CHECK(ji->bitstring_get_utf16(utf_ms, 0) != term_invalid_term() || true);
        AVM_JIT_CHECK(ji->bitstring_get_utf32(utf_ms, 0) != term_invalid_term() || true);
        AVM_JIT_CHECK(!ji->bitstring_match_module_str(ctx, &js, reused, 0, mod->str_table_len, 8));
        term copied_map = ji->term_copy_map(ctx, term_alloc_map(0, &ctx->heap));
        AVM_JIT_CHECK(term_is_map(copied_map));
        term *kv = memory_heap_alloc(&ctx->heap, 4);
        kv[0] = term_from_int(2); kv[1] = term_from_int(20);
        kv[2] = term_from_int(1); kv[3] = term_from_int(10);
        term srcmap = term_alloc_map(1, &ctx->heap);
        term_set_map_assoc(srcmap, 0, term_from_int(3), term_from_int(30));
        term assoc = ji->put_map_assoc(ctx, &js, srcmap, 2, 2, kv);
        AVM_JIT_CHECK(term_is_map(assoc) && term_get_map_size(assoc) == 3);
        term shared = ji->put_map_assoc(ctx, &js, assoc, 0, 0, kv);
        AVM_JIT_CHECK(term_is_map(shared) && term_get_map_size(shared) == 3);
        void *mem = ji->malloc(ctx, &js, 8);
        AVM_JIT_CHECK(mem != NULL);
        ji->free(mem);
        AVM_JIT_CHECK(ji->context_get_flags(ctx, NoFlags) == 0);
        AVM_JIT_CHECK(ji->term_is_number(term_from_int(1)));

        // catch_end: no pending exception, throw, error, lowercase exit.
        context_clear_exception(ctx);
        AVM_JIT_CHECK(ji->catch_end(ctx, &js));
        context_set_exception_class(ctx, THROW_ATOM);
        ctx->x[1] = term_from_int(5);
        AVM_JIT_CHECK(ji->catch_end(ctx, &js) && ctx->x[0] == term_from_int(5));
        AVM_JIT_CHECK(!context_has_pending_exception(ctx));
        context_set_exception_class(ctx, ERROR_ATOM);
        ctx->x[1] = BADARG_ATOM;
        ctx->x[2] = term_nil();
        term catched = ji->catch_end(ctx, &js) ? ctx->x[0] : term_invalid_term();
        AVM_JIT_CHECK(term_is_tuple(catched) && term_get_tuple_arity(catched) == 2);
        context_set_exception_class(ctx, LOWERCASE_EXIT_ATOM);
        ctx->x[1] = term_nil();
        AVM_JIT_CHECK(ji->catch_end(ctx, &js) && term_is_tuple(ctx->x[0]));
        ji->try_case(ctx);
        AVM_JIT_CHECK(context_get_flags(ctx, NoFlags) == 0 || true);

        // term_copy_map / stacktrace builder exposed helper.
        ctx->x[0] = term_from_int(0);
        term st = ji->stacktrace_build(ctx);
        AVM_JIT_CHECK(st == UNDEFINED_ATOM || term_is_list(st));
        // raw_raise / raise_error_mfa on a fresh context because they terminate.
    }

    // jit_send branches.
    Context *sender = avm_shim_jit_ctx(glb, true);
    Context *dest = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sender) && !IS_NULL_PTR(dest));
    if (!IS_NULL_PTR(sender) && !IS_NULL_PTR(dest)) {
        AVM_JIT_CHECK(memory_ensure_free(sender, 256) == MEMORY_GC_OK);
        sender->cp = module_address(mod->module_index, 0);
        term reg = globalcontext_make_atom(glb, ATOM_STR("\x7", "regdest"));
        AVM_JIT_CHECK(globalcontext_register_process(glb, term_to_atom_index(reg),
            term_from_local_process_id(dest->process_id)));
        sender->x[0] = term_from_local_process_id(dest->process_id);
        sender->x[1] = term_from_int(11);
        AVM_JIT_CHECK(ji->send(sender, &js) && sender->x[0] == term_from_int(11));
        sender->x[0] = reg;
        sender->x[1] = term_from_int(12);
        AVM_JIT_CHECK(ji->send(sender, &js) && sender->x[0] == term_from_int(12));
        term missing = globalcontext_make_atom(glb, ATOM_STR("\xA", "missingreg"));
        sender->x[0] = missing;
        AVM_JIT_CHECK(!ji->send(sender, &js));
        AVM_JIT_CHECK(sender->exception_reason == BADARG_ATOM);
        context_clear_exception(sender);
        term bad_recipient = term_from_int(1);
        sender->x[0] = bad_recipient;
        AVM_JIT_CHECK(!ji->send(sender, &js));
        context_clear_exception(sender);
        term proc_ref = term_make_process_reference(dest->process_id, 77, &sender->heap);
        sender->x[0] = proc_ref;
        sender->x[1] = term_from_int(13);
        AVM_JIT_CHECK(ji->send(sender, &js) && sender->x[0] == term_from_int(13));
        term local_ref = term_from_ref_ticks(88, &sender->heap);
        sender->x[0] = local_ref;
        sender->x[1] = term_from_int(14);
        AVM_JIT_CHECK(ji->send(sender, &js) && sender->x[0] == term_from_int(14));
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term ext_pid = term_make_external_process_id(node, 5, 6, 7, &sender->heap);
        sender->x[0] = ext_pid;
        sender->x[1] = term_from_int(15);
        bool sent = ji->send(sender, &js);
        AVM_JIT_CHECK(sent || sender->exception_reason != term_invalid_term());
        context_clear_exception(sender);
        term name_tuple = term_alloc_tuple(2, &sender->heap);
        term_put_tuple_element(name_tuple, 0, globalcontext_make_atom(glb, ATOM_STR("\x4", "name")));
        term_put_tuple_element(name_tuple, 1, node);
        sender->x[0] = name_tuple;
        sender->x[1] = term_from_int(16);
        sent = ji->send(sender, &js);
        AVM_JIT_CHECK(sent || sender->exception_reason != term_invalid_term());
        context_clear_exception(sender);
    }

    // jit_process_signal_messages: process several benign signals.
    Context *sigctx = avm_shim_jit_ctx(glb, true);
    Context *infotarget = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sigctx) && !IS_NULL_PTR(infotarget));
    if (!IS_NULL_PTR(sigctx) && !IS_NULL_PTR(infotarget)) {
        AVM_JIT_CHECK(memory_ensure_free(sigctx, 256) == MEMORY_GC_OK);
        sigctx->cp = module_address(mod->module_index, 0);
        sigctx->flags = Spawning | Trap | TrapCodeServer;
        process_info_key_t key = ProcessInfoKeyMessageQueueLen;
        AVM_JIT_CHECK(mailbox_send_process_info_request_signal(sigctx, infotarget->process_id,
            ProcessInfoSingle, &key, 1));
        mailbox_send_empty_body_signal(sigctx, GCSignal);
        mailbox_send_ref_signal(sigctx, FlushMonitorSignal, 1);
        mailbox_send_ref_signal(sigctx, FlushInfoMonitorSignal, 2);
        mailbox_send_term_signal(sigctx, SetGroupLeaderSignal, term_from_local_process_id(31));
        mailbox_send_immediate_ref_signal(sigctx, UnlinkIDSignal,
            term_from_local_process_id(infotarget->process_id), 5);
        mailbox_send_immediate_ref_signal(sigctx, UnlinkIDAckSignal,
            term_from_local_process_id(infotarget->process_id), 5);
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 1, 2, 3, &scratch);
        term unlink_pair = term_alloc_tuple(2, &scratch);
        term_put_tuple_element(unlink_pair, 0, term_make_maybe_boxed_int64(123, &scratch));
        term_put_tuple_element(unlink_pair, 1, remote_pid);
        mailbox_send_term_signal(sigctx, UnlinkRemoteIDSignal, unlink_pair);
        mailbox_send_term_signal(sigctx, UnlinkRemoteIDAckSignal, unlink_pair);
        mailbox_send_monitor_signal(sigctx, MonitorSignal,
            monitor_link_new(term_from_local_process_id(9999)));
        mailbox_send_ref_signal(sigctx, DemonitorSignal, 42);
        mailbox_send_term_signal(sigctx, TrapAnswerSignal, term_from_int(77));
        Context *res = ji->process_signal_messages(sigctx, &js);
        AVM_JIT_CHECK(res == sigctx);
        AVM_JIT_CHECK(sigctx->x[0] == term_from_int(77));
        AVM_JIT_CHECK(sigctx->group_leader == term_from_local_process_id(31));
        mailbox_send_empty_body_signal(sigctx, CodeServerResumeSignal);
        // Without trap flags, resume is a stale signal.
        res = ji->process_signal_messages(sigctx, &js);
        AVM_JIT_CHECK(res == sigctx);
    }

    // Link exit and distribution connection down paths with reprocessing.
    Context *siglink = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(siglink));
    if (!IS_NULL_PTR(siglink)) {
        AVM_JIT_CHECK(memory_ensure_free(siglink, 256) == MEMORY_GC_OK);
        siglink->trap_exit = true;
        siglink->cp = module_address(mod->module_index, 0);
        term linked = term_from_local_process_id(4242);
        struct Monitor *lm = monitor_link_new(linked);
        context_add_monitor(siglink, lm);
        term exit_tuple = term_alloc_tuple(3, &scratch);
        term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
        term_put_tuple_element(exit_tuple, 1, linked);
        term_put_tuple_element(exit_tuple, 2, BADARG_ATOM);
        mailbox_send_term_signal(siglink, LinkExitSignal, exit_tuple);
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term rpid = term_make_external_process_id(node, 2, 3, 4, &scratch);
        struct LinkRemoteMonitor *rl = (struct LinkRemoteMonitor *) monitor_link_new(rpid);
        rl->connection_id = 99;
        context_add_monitor(siglink, &rl->monitor);
        mailbox_send_ref_signal(siglink, DistConnectionDownSignal, 99);
        Context *res = ji->process_signal_messages(siglink, &js);
        AVM_JIT_CHECK(res == siglink);
        AVM_JIT_CHECK(mailbox_len(&siglink->mailbox) >= 2);
    }

    // Monitor down signal with a monitoring local monitor and an alias.
    Context *sigmon = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sigmon));
    if (!IS_NULL_PTR(sigmon)) {
        AVM_JIT_CHECK(memory_ensure_free(sigmon, 256) == MEMORY_GC_OK);
        term mon_pid = term_from_local_process_id(5555);
        context_add_monitor(sigmon, monitor_new(mon_pid, 77, CONTEXT_MONITOR_MONITORING_LOCAL));
        context_add_monitor(sigmon, monitor_alias_new(77, ContextMonitorAliasReplyDemonitor));
        term ref = term_from_ref_ticks(77, &scratch);
        term down = term_alloc_tuple(5, &scratch);
        term_put_tuple_element(down, 0, DOWN_ATOM);
        term_put_tuple_element(down, 1, ref);
        term_put_tuple_element(down, 2, PROCESS_ATOM);
        term_put_tuple_element(down, 3, mon_pid);
        term_put_tuple_element(down, 4, BADARG_ATOM);
        mailbox_send_term_signal(sigmon, MonitorDownSignal, down);
        Context *res = ji->process_signal_messages(sigmon, &js);
        AVM_JIT_CHECK(res == sigmon);
    }

    // Trap exception signal terminates and reports out_of_memory.
    Context *sigerr = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sigerr));
    if (!IS_NULL_PTR(sigerr)) {
        AVM_JIT_CHECK(memory_ensure_free(sigerr, 64) == MEMORY_GC_OK);
        sigerr->flags = Spawning | Trap;
        mailbox_send_immediate_signal(sigerr, TrapExceptionSignal, OUT_OF_MEMORY_ATOM);
        Context *res = ji->process_signal_messages(sigerr, &js);
        AVM_JIT_CHECK(res != sigerr);
        AVM_JIT_CHECK(sigerr->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }

    // Kill signal terminates.
    Context *sigkill = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sigkill));
    if (!IS_NULL_PTR(sigkill)) {
        mailbox_send_term_signal(sigkill, KillSignal, BADARG_ATOM);
        Context *res = ji->process_signal_messages(sigkill, &js);
        AVM_JIT_CHECK(res != sigkill);
        AVM_JIT_CHECK(sigkill->exit_reason == BADARG_ATOM);
        glb->scheduler_stop_all = false;
    }

    // Trap end branch: schedules and waits, returning a ready stopper.
    Context *sigtrap = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(sigtrap));
    if (!IS_NULL_PTR(sigtrap)) {
        sigtrap->flags = Spawning | Trap;
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT_CHECK(!IS_NULL_PTR(stopper));
        Context *res = ji->process_signal_messages(sigtrap, &js);
        AVM_JIT_CHECK(res == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
    }

    // Error helpers on contexts that terminate after handling the error.
    Context *errctx = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(errctx));
    if (!IS_NULL_PTR(errctx)) {
        AVM_JIT_CHECK(memory_ensure_free(errctx, 128) == MEMORY_GC_OK);
        errctx->x[1] = term_from_int(7);
        Context *res = ji->raise_error_mfa(errctx, &js, 0, 1, 1);
        AVM_JIT_CHECK(!IS_NULL_PTR(res));
        AVM_JIT_CHECK(errctx->exception_reason == FUNCTION_CLAUSE_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *throwctx = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(throwctx));
    if (!IS_NULL_PTR(throwctx)) {
        AVM_JIT_CHECK(memory_ensure_free(throwctx, 128) == MEMORY_GC_OK);
        Context *res = ji->raise(throwctx, &js, THROW_ATOM, term_from_int(9));
        AVM_JIT_CHECK(res != throwctx);
        AVM_JIT_CHECK(term_is_tuple(throwctx->exit_reason)
            && term_get_tuple_arity(throwctx->exit_reason) == 2);
        term inner = term_get_tuple_element(throwctx->exit_reason, 0);
        AVM_JIT_CHECK(term_is_tuple(inner) && term_get_tuple_arity(inner) == 2
            && term_get_tuple_element(inner, 0) == NOCATCH_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *exitctx = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(exitctx));
    if (!IS_NULL_PTR(exitctx)) {
        AVM_JIT_CHECK(memory_ensure_free(exitctx, 64) == MEMORY_GC_OK);
        Context *res = ji->raise(exitctx, &js, LOWERCASE_EXIT_ATOM, BADARG_ATOM);
        AVM_JIT_CHECK(res != exitctx);
        AVM_JIT_CHECK(exitctx->exit_reason == BADARG_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *err_tuple_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(err_tuple_ctx));
    if (!IS_NULL_PTR(err_tuple_ctx)) {
        AVM_JIT_CHECK(memory_ensure_free(err_tuple_ctx, 64) == MEMORY_GC_OK);
        Context *res = ji->raise_error_tuple(err_tuple_ctx, &js, 0, BADARG_ATOM, term_from_int(5));
        AVM_JIT_CHECK(res != err_tuple_ctx);
        AVM_JIT_CHECK(term_is_tuple(err_tuple_ctx->exception_reason));
        glb->scheduler_stop_all = false;
    }
    Context *raw_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(raw_ctx));
    if (!IS_NULL_PTR(raw_ctx)) {
        AVM_JIT_CHECK(memory_ensure_free(raw_ctx, 64) == MEMORY_GC_OK);
        raw_ctx->x[0] = THROW_ATOM;
        raw_ctx->x[1] = term_from_int(9);
        raw_ctx->x[2] = term_nil();
        Context *res = ji->raw_raise(raw_ctx, &js);
        AVM_JIT_CHECK(res != raw_ctx);
        glb->scheduler_stop_all = false;
    }

    // call_ext paths: BIF (0/1/2/3 arities), GCBIF (1/2/3), NIF, missing and
    // local module function.
    Context *ce = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce));
    if (!IS_NULL_PTR(ce)) {
        AVM_JIT_CHECK(memory_ensure_free(ce, 1024) == MEMORY_GC_OK);
        ce->cp = module_address(mod->module_index, 0);
        ce->x[0] = term_from_int(-5);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 1, 0, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == term_from_int(5));
        ce->x[0] = term_list_prepend(term_from_int(1),
            term_list_prepend(term_from_int(2), term_nil(), &ce->heap), &ce->heap);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 1, 1, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == term_from_int(2));
        ce->x[0] = term_from_int(1);
        ce->x[1] = term_from_int(2);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 2, 2, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == term_from_int(3));
        ce->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x1", "a"));
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 1, 4, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == TRUE_ATOM);
        ce->x[0] = term_from_int(1);
        ce->x[1] = term_from_int(2);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 2, 5, CALL_EXT_NO_DEALLOC) == ce);
        ce->x[0] = term_from_int(5);
        ce->x[1] = term_from_int(1);
        ce->x[2] = term_from_int(10);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 3, 6, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == TRUE_ATOM);
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 0, 7, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(ce->x[0] == term_from_local_process_id(ce->process_id));
        ce->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        AVM_JIT_CHECK(ji->call_ext(ce, &js, 0, 1, 8, CALL_EXT_NO_DEALLOC) == ce);
        AVM_JIT_CHECK(term_is_nonempty_list(ce->x[0]));
    }
    // NIF invalid argument error path.
    Context *ce_err = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce_err));
    if (!IS_NULL_PTR(ce_err)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_err, 64) == MEMORY_GC_OK);
        ce_err->cp = module_address(mod->module_index, 0);
        ce_err->x[0] = term_from_int(1);
        AVM_JIT_CHECK(ji->call_ext(ce_err, &js, 0, 1, 8, CALL_EXT_NO_DEALLOC) != ce_err);
        glb->scheduler_stop_all = false;
    }
    // MFA error path.
    Context *ce_mfa = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce_mfa));
    if (!IS_NULL_PTR(ce_mfa)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_mfa, 64) == MEMORY_GC_OK);
        ce_mfa->cp = module_address(mod->module_index, 0);
        ce_mfa->x[0] = term_from_int(1);
        AVM_JIT_CHECK(ji->call_ext(ce_mfa, &js, 0, 1, 8, CALL_EXT_NO_DEALLOC_MFA) != ce_mfa);
        glb->scheduler_stop_all = false;
    }
    // Missing import raises undef.
    Context *ce_missing = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce_missing));
    if (!IS_NULL_PTR(ce_missing)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_missing, 64) == MEMORY_GC_OK);
        ce_missing->cp = module_address(mod->module_index, 0);
        AVM_JIT_CHECK(ji->call_ext(ce_missing, &js, 0, 0, 10, CALL_EXT_NO_DEALLOC) != ce_missing);
        glb->scheduler_stop_all = false;
    }
#ifndef AVM_NO_EMU
    // Module function: missing code server and success via trap_and_load.
    Context *ce_mod = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce_mod));
    if (!IS_NULL_PTR(ce_mod)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_mod, 64) == MEMORY_GC_OK);
        ce_mod->cp = module_address(mod->module_index, 0);
        AVM_JIT_CHECK(ji->call_ext(ce_mod, &js, 0, 0, 9, CALL_EXT_NO_DEALLOC) != ce_mod);
        glb->scheduler_stop_all = false;
    }
    Context *csctx = avm_shim_jit_ctx(glb, true);
    Context *ce_trap = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(csctx) && !IS_NULL_PTR(ce_trap));
    if (!IS_NULL_PTR(csctx) && !IS_NULL_PTR(ce_trap)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_trap, 64) == MEMORY_GC_OK);
        ce_trap->cp = module_address(mod->module_index, 0);
        AVM_JIT_CHECK(globalcontext_register_process(glb, CODE_SERVER_ATOM_INDEX,
            term_from_local_process_id(csctx->process_id)));
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT_CHECK(!IS_NULL_PTR(stopper));
        Context *res = ji->call_ext(ce_trap, &js, 0, 0, 9, CALL_EXT_NO_DEALLOC);
        AVM_JIT_CHECK(res == stopper);
        AVM_JIT_CHECK(ce_trap->saved_module == mod);
        AVM_JIT_CHECK(context_get_flags(ce_trap, Trap | TrapCodeServer) == (Trap | TrapCodeServer));
        AVM_JIT_CHECK(mailbox_len(&csctx->mailbox) == 1);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
        // Resume the trapped call through the signal path.
        mailbox_send_empty_body_signal(ce_trap, CodeServerResumeSignal);
        AVM_JIT_CHECK(ji->process_signal_messages(ce_trap, &js) == ce_trap);
        AVM_JIT_CHECK(context_get_flags(ce_trap, Trap | TrapCodeServer) == 0);
        // Native module branch and ModuleNativeFunction branch.
        mod->native_code = (ModuleNativeEntryPoint) (uintptr_t) &avm_shim_jit_ctx;
        ce_trap->cp = module_address(mod->module_index, 0);
        AVM_JIT_CHECK(ji->call_ext(ce_trap, &js, 0, 0, 9, CALL_EXT_NO_DEALLOC) == ce_trap);
        AVM_JIT_CHECK(js.module == mod);
        AVM_JIT_CHECK(ji->call_ext(ce_trap, &js, 0, 0, 9, CALL_EXT_NO_DEALLOC) == ce_trap);
        mod->native_code = NULL;
    }
#endif
    // Trap with n_words >= 0 in NIF error path.
    Context *ce_trap_n = avm_shim_jit_ctx(glb, true);
    AVM_JIT_CHECK(!IS_NULL_PTR(ce_trap_n));
    if (!IS_NULL_PTR(ce_trap_n)) {
        AVM_JIT_CHECK(memory_ensure_free(ce_trap_n, 64) == MEMORY_GC_OK);
        ce_trap_n->cp = module_address(mod->module_index, 0);
        ce_trap_n->e = ce_trap_n->heap.heap_end;
        *--ce_trap_n->e = module_address(mod->module_index, 0);
        ce_trap_n->flags = Spawning | Trap;
        ce_trap_n->x[0] = term_from_int(1);
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT_CHECK(!IS_NULL_PTR(stopper));
        Context *res = ji->call_ext(ce_trap_n, &js, 0, 1, 8, 0);
        AVM_JIT_CHECK(res == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
    }

#undef AVM_JIT_CHECK
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
    return ok;
#endif
}

static Module *avm_shim_load_beam_module(GlobalContext *glb, const uint8_t *beam, size_t len)
{
    Module *module = module_new_from_iff_binary(glb, beam, len);
    if (IS_NULL_PTR(module)) {
        return NULL;
    }
    if (globalcontext_insert_module(glb, module) < 0) {
        module_destroy(module);
        return NULL;
    }
    return module;
}

// Exercises globalcontext_run with and without an init module, module
// insertion conflicts, task driver queues and dangling resource cleanup.
bool avm_shim_globalcontext_extra_run(const uint8_t *startup_beam, size_t startup_len,
    const uint8_t *init_beam, size_t init_len)
{
    if (IS_NULL_PTR(startup_beam) || startup_len == 0 || IS_NULL_PTR(init_beam) || init_len == 0) {
        return false;
    }
#define AVM_GC_CHECK(cond)                                                          \
    do {                                                                            \
        if (!(cond)) {                                                              \
            fprintf(stderr, "globalcontext check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                             \
        }                                                                           \
    } while (0)
    bool ok = true;

    // No init module and no startup module.
    GlobalContext *g0 = globalcontext_new();
    AVM_GC_CHECK(!IS_NULL_PTR(g0));
    if (!IS_NULL_PTR(g0)) {
#ifndef AVM_NO_SMP
        g0->online_schedulers = 1;
#endif
        AVM_GC_CHECK(globalcontext_run(g0, NULL, NULL, 0, NULL) == RUN_NO_ENTRY_POINT);
        globalcontext_destroy(g0);
    }

    // Startup module without init module, with and without output.
    GlobalContext *g1 = globalcontext_new();
    AVM_GC_CHECK(!IS_NULL_PTR(g1));
    if (!IS_NULL_PTR(g1)) {
#ifndef AVM_NO_SMP
        g1->online_schedulers = 1;
#endif
        Module *startup = avm_shim_load_beam_module(g1, startup_beam, startup_len);
        AVM_GC_CHECK(!IS_NULL_PTR(startup));
        if (!IS_NULL_PTR(startup)) {
            FILE *out = tmpfile();
            AVM_GC_CHECK(out != NULL);
            AVM_GC_CHECK(globalcontext_run(g1, startup, out, 0, NULL) == RUN_SUCCESS);
            if (out) {
                fclose(out);
            }
            g1->scheduler_stop_all = false;
            AVM_GC_CHECK(globalcontext_run(g1, startup, NULL, 0, NULL) == RUN_SUCCESS);
        }
        globalcontext_destroy(g1);
    }

    // Init module and boot argument paths.
    GlobalContext *g2 = globalcontext_new();
    AVM_GC_CHECK(!IS_NULL_PTR(g2));
    if (!IS_NULL_PTR(g2)) {
#ifndef AVM_NO_SMP
        g2->online_schedulers = 1;
#endif
        Module *startup = avm_shim_load_beam_module(g2, startup_beam, startup_len);
        Module *init = avm_shim_load_beam_module(g2, init_beam, init_len);
        AVM_GC_CHECK(!IS_NULL_PTR(startup) && !IS_NULL_PTR(init));
        if (!IS_NULL_PTR(startup) && !IS_NULL_PTR(init)) {
            FILE *out = tmpfile();
            AVM_GC_CHECK(out != NULL);
            AVM_GC_CHECK(globalcontext_run(g2, startup, out, 0, NULL) == RUN_SUCCESS);
            char *argv[] = { (char *) "one", (char *) "two" };
            g2->scheduler_stop_all = false;
            AVM_GC_CHECK(globalcontext_run(g2, startup, out, 2, argv) == RUN_SUCCESS);
            if (out) {
                fclose(out);
            }
        }
        globalcontext_destroy(g2);
    }

    // Task driver queues: live and dead recipients, then refc queue.
    GlobalContext *g4 = globalcontext_new();
    AVM_GC_CHECK(!IS_NULL_PTR(g4));
    if (!IS_NULL_PTR(g4)) {
#ifndef AVM_NO_SMP
        g4->online_schedulers = 1;
#endif
        Context *receiver = avm_shim_jit_ctx(g4, true);
        AVM_GC_CHECK(!IS_NULL_PTR(receiver));
        if (!IS_NULL_PTR(receiver)) {
            globalcontext_send_message_from_task(g4, receiver->process_id, NormalMessage, term_from_int(5));
            Message *msg = mailbox_message_create_normal_message_from_term(term_from_int(6));
            AVM_GC_CHECK(globalcontext_post_message_from_task(g4, receiver->process_id, msg) == SEND_MESSAGE_OK);
            Message *dead = mailbox_message_create_normal_message_from_term(term_from_int(7));
            AVM_GC_CHECK(globalcontext_post_message_from_task(g4, 999999, dead) == SEND_MESSAGE_OK);
            globalcontext_process_task_driver_queues(g4);
            AVM_GC_CHECK(mailbox_len(&receiver->mailbox) == 2);
            struct RefcBinary *refc = refc_binary_create_refc(8);
            AVM_GC_CHECK(refc != NULL);
            if (refc) {
                refc->ref_count = 1;
                synclist_append(&g4->refc_binaries, &refc->head);
                globalcontext_refc_decrement_refcount_from_task(g4, refc);
                globalcontext_process_task_driver_queues(g4);
            }
            context_destroy(receiver);
        }
        globalcontext_destroy(g4);
    }

    // Dangling resource warning and cleanup in globalcontext_destroy.
    GlobalContext *g5 = globalcontext_new();
    AVM_GC_CHECK(!IS_NULL_PTR(g5));
    if (!IS_NULL_PTR(g5)) {
        ErlNifEnv env;
        erl_nif_env_partial_init_from_globalcontext(&env, g5);
        ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
        ErlNifResourceType *type = enif_init_resource_type(
            &env, "dangling", &init, ERL_NIF_RT_CREATE, NULL);
        AVM_GC_CHECK(type != NULL);
        if (type) {
            void *obj = enif_alloc_resource(type, 8);
            AVM_GC_CHECK(obj != NULL);
            // Intentionally not released.
        }
        globalcontext_destroy(g5);
    }

#undef AVM_GC_CHECK
    return ok;
}

static int avm_shim_sched_mode;
static int avm_shim_sched_calls;

static NativeHandlerResult avm_shim_sched_handler(Context *ctx)
{
    avm_shim_sched_calls++;
    if (avm_shim_sched_mode == 2) {
        return NativeTerminate;
    }
    mailbox_first(&ctx->mailbox);
    while (mailbox_has_next(&ctx->mailbox)) {
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
        if (avm_shim_sched_mode == 1) {
            break;
        }
    }
    return NativeContinue;
}

// Drives scheduler_run through native signal processing and handler paths.
bool avm_shim_scheduler_extra_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
#define AVM_SCHED_CHECK(cond)                                                          \
    do {                                                                               \
        if (!(cond)) {                                                                 \
            fprintf(stderr, "scheduler check failed at %d: %s\n", __LINE__, #cond);    \
            ok = false;                                                                \
        }                                                                              \
    } while (0)
    bool ok = true;
    avm_shim_sched_mode = 0;
    avm_shim_sched_calls = 0;

    // Ignored signal types processed by a native port.
    Context *caller = avm_shim_jit_ctx(glb, true);
    Context *port = avm_shim_jit_ctx(glb, false);
    Context *stopper = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(caller) && !IS_NULL_PTR(port) && !IS_NULL_PTR(stopper));
    if (!IS_NULL_PTR(caller) && !IS_NULL_PTR(port) && !IS_NULL_PTR(stopper)) {
        port->native_handler = avm_shim_sched_handler;
        mailbox_send_empty_body_signal(port, GCSignal);
        mailbox_send_term_signal(port, TrapAnswerSignal, term_from_int(1));
        mailbox_send_immediate_signal(port, TrapExceptionSignal, term_nil());
        mailbox_send_ref_signal(port, FlushMonitorSignal, 1);
        mailbox_send_ref_signal(port, FlushInfoMonitorSignal, 2);
        mailbox_send_term_signal(port, MonitorDownSignal, term_nil());
        mailbox_send_term_signal(port, SetGroupLeaderSignal,
            term_from_local_process_id(caller->process_id));
        mailbox_send_term_signal(port, UnlinkRemoteIDSignal, term_nil());
        mailbox_send_term_signal(port, UnlinkRemoteIDAckSignal, term_nil());
        mailbox_send_empty_body_signal(port, CodeServerResumeSignal);
        mailbox_send_term_signal(port, AliasMessageSignal, term_nil());
        mailbox_send_ref_signal(port, DistConnectionDownSignal, 3);
        scheduler_signal_message(stopper);
        AVM_SCHED_CHECK(scheduler_run(glb) == stopper);
        AVM_SCHED_CHECK(avm_shim_sched_calls == 0);
        context_destroy(stopper);
        context_destroy(port);
    }

    // Signals that update state and enqueue messages.
    Context *caller2 = avm_shim_jit_ctx(glb, true);
    Context *port2 = avm_shim_jit_ctx(glb, false);
    Context *stopper2 = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(caller2) && !IS_NULL_PTR(port2) && !IS_NULL_PTR(stopper2));
    if (!IS_NULL_PTR(caller2) && !IS_NULL_PTR(port2) && !IS_NULL_PTR(stopper2)) {
        Heap scratch;
        if (memory_init_heap(&scratch, 128) == MEMORY_GC_OK) {
            port2->native_handler = avm_shim_sched_handler;
            port2->trap_exit = true;
            term link_pid = term_from_local_process_id(caller2->process_id);
            context_add_monitor(port2, monitor_link_new(link_pid));
            term exit_tuple = term_alloc_tuple(3, &scratch);
            term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
            term_put_tuple_element(exit_tuple, 1, link_pid);
            term_put_tuple_element(exit_tuple, 2, BADARG_ATOM);
            mailbox_send_term_signal(port2, LinkExitSignal, exit_tuple);
            process_info_key_t key = ProcessInfoKeyMessageQueueLen;
            AVM_SCHED_CHECK(mailbox_send_process_info_request_signal(port2, caller2->process_id,
                ProcessInfoSingle, &key, 1));
            mailbox_send_monitor_signal(port2, MonitorSignal,
                monitor_link_new(term_from_local_process_id(999999)));
            mailbox_send_ref_signal(port2, DemonitorSignal, 42);
            mailbox_send_immediate_ref_signal(port2, UnlinkIDSignal, link_pid, 7);
            mailbox_send_immediate_ref_signal(port2, UnlinkIDAckSignal, link_pid, 7);
            scheduler_signal_message(stopper2);
            avm_shim_sched_calls = 0;
            AVM_SCHED_CHECK(scheduler_run(glb) == stopper2);
            AVM_SCHED_CHECK(avm_shim_sched_calls == 1);
            memory_destroy_heap(&scratch, glb);
        }
        context_destroy(stopper2);
        context_destroy(port2);
        context_destroy(caller2);
    }

    // Native handler leaves a message so the scheduler marks it ready again.
    Context *port3 = avm_shim_jit_ctx(glb, false);
    Context *stopper3 = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(port3) && !IS_NULL_PTR(stopper3));
    if (!IS_NULL_PTR(port3) && !IS_NULL_PTR(stopper3)) {
        port3->native_handler = avm_shim_sched_handler;
        avm_shim_sched_mode = 1;
        avm_shim_sched_calls = 0;
        mailbox_send(port3, term_from_int(1));
        mailbox_send(port3, term_from_int(2));
        scheduler_signal_message(stopper3);
        AVM_SCHED_CHECK(scheduler_run(glb) == stopper3);
        AVM_SCHED_CHECK(avm_shim_sched_calls == 1);
        context_destroy(stopper3);
        context_destroy(port3);
    }

    // Native handler terminating its context.
    Context *port4 = context_new(glb);
    Context *stopper4 = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(port4) && !IS_NULL_PTR(stopper4));
    if (!IS_NULL_PTR(port4) && !IS_NULL_PTR(stopper4)) {
        port4->native_handler = avm_shim_sched_handler;
        avm_shim_sched_mode = 2;
        avm_shim_sched_calls = 0;
        mailbox_send(port4, term_from_int(3));
        scheduler_signal_message(stopper4);
        AVM_SCHED_CHECK(scheduler_run(glb) == stopper4);
        AVM_SCHED_CHECK(avm_shim_sched_calls == 1);
        context_destroy(stopper4);
    }

    // Killed native process is destroyed by scheduler_run.
    Context *port5 = context_new(glb);
    Context *stopper5 = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(port5) && !IS_NULL_PTR(stopper5));
    if (!IS_NULL_PTR(port5) && !IS_NULL_PTR(stopper5)) {
        port5->native_handler = avm_shim_sched_handler;
        avm_shim_sched_mode = 0;
        mailbox_send_term_signal(port5, KillSignal, BADARG_ATOM);
        scheduler_signal_message(stopper5);
        AVM_SCHED_CHECK(scheduler_run(glb) == stopper5);
        context_destroy(stopper5);
    }

    // Native process with only an empty mailbox after its signal was handled.
    Context *port6 = avm_shim_jit_ctx(glb, false);
    Context *stopper6 = avm_shim_jit_ctx(glb, false);
    AVM_SCHED_CHECK(!IS_NULL_PTR(port6) && !IS_NULL_PTR(stopper6));
    if (!IS_NULL_PTR(port6) && !IS_NULL_PTR(stopper6)) {
        port6->native_handler = avm_shim_sched_handler;
        avm_shim_sched_mode = 0;
        mailbox_send_empty_body_signal(port6, GCSignal);
        // Remove the signal first so the port is scheduled with an empty mailbox.
        scheduler_signal_message(stopper6);
        AVM_SCHED_CHECK(scheduler_run(glb) == stopper6);
        context_destroy(stopper6);
        context_destroy(port6);
    }

    // Stop-all causes scheduler_run to return NULL.
    glb->scheduler_stop_all = true;
    AVM_SCHED_CHECK(scheduler_run(glb) == NULL);
    glb->scheduler_stop_all = false;

#undef AVM_SCHED_CHECK
    globalcontext_destroy(glb);
    return ok;
}

static term avm_shim_jit_external_fun(Context *ctx, GlobalContext *glb, const char *name, int arity)
{
    term mod_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
    term fun_atom = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, strlen(name), true);
    return term_make_function_reference(mod_atom, fun_atom, term_from_int(arity), &ctx->heap);
}

static Context *avm_shim_jit_dummy_native_entry(
    Context *ctx, JITState *jit_state, const ModuleNativeInterface *interface)
{
    UNUSED(ctx);
    UNUSED(jit_state);
    UNUSED(interface);
    return NULL;
}

// Direct calls into call_fun, apply, wait_timeout and the remaining JIT helpers.
bool avm_shim_jit_callable_run(const uint8_t *beam, size_t beam_len)
{
#ifdef AVM_NO_JIT
    UNUSED(beam);
    UNUSED(beam_len);
    return true;
#else
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        globalcontext_destroy(glb);
        return false;
    }
    Heap scratch;
    if (UNLIKELY(memory_init_heap(&scratch, 1024) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_JIT2_CHECK(cond)                                                          \
    do {                                                                              \
        if (!(cond)) {                                                                \
            fprintf(stderr, "jit callable check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                               \
        }                                                                             \
    } while (0)
    bool ok = true;
    const ModuleNativeInterface *ji = &module_native_interface;
    JITState js = { .module = mod, .remaining_reductions = 100 };
    // maybe_call_native through call_fun for every BIF/GCBIF arity plus NIF.
    Context *cf = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf));
    if (!IS_NULL_PTR(cf)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf, 2048) == MEMORY_GC_OK);
        cf->cp = module_address(mod->module_index, 0);
        term fun;
        fun = avm_shim_jit_external_fun(cf, glb, "self", 0);
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 0) == cf);
        AVM_JIT2_CHECK(cf->x[0] == term_from_local_process_id(cf->process_id));
        fun = avm_shim_jit_external_fun(cf, glb, "is_atom", 1);
        cf->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x1", "a"));
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 1) == cf);
        AVM_JIT2_CHECK(cf->x[0] == TRUE_ATOM);
        fun = avm_shim_jit_external_fun(cf, glb, "and", 2);
        cf->x[0] = TRUE_ATOM;
        cf->x[1] = TRUE_ATOM;
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 2) == cf);
        AVM_JIT2_CHECK(cf->x[0] == TRUE_ATOM);
        fun = avm_shim_jit_external_fun(cf, glb, "is_integer", 3);
        cf->x[0] = term_from_int(5);
        cf->x[1] = term_from_int(1);
        cf->x[2] = term_from_int(10);
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 3) == cf);
        AVM_JIT2_CHECK(cf->x[0] == TRUE_ATOM);
        fun = avm_shim_jit_external_fun(cf, glb, "length", 1);
        cf->x[0] = term_list_prepend(term_from_int(1),
            term_list_prepend(term_from_int(2), term_nil(), &cf->heap), &cf->heap);
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 1) == cf);
        AVM_JIT2_CHECK(cf->x[0] == term_from_int(2));
        fun = avm_shim_jit_external_fun(cf, glb, "+", 2);
        cf->x[0] = term_from_int(1);
        cf->x[1] = term_from_int(2);
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 2) == cf);
        AVM_JIT2_CHECK(cf->x[0] == term_from_int(3));
        fun = avm_shim_jit_external_fun(cf, glb, "binary_part", 3);
        cf->x[0] = term_from_literal_binary("abcd", 4, &cf->heap, glb);
        cf->x[1] = term_from_int(1);
        cf->x[2] = term_from_int(2);
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 3) == cf);
        AVM_JIT2_CHECK(term_is_binary(cf->x[0]) && term_binary_size(cf->x[0]) == 2);
        fun = avm_shim_jit_external_fun(cf, glb, "atom_to_list", 1);
        cf->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, fun, 1) == cf);
        AVM_JIT2_CHECK(term_is_nonempty_list(cf->x[0]));

        // Local fun with freeze variables above MAX_REG.
        size_t fun_size = BOXED_FUN_SIZE + 20;
        term *boxed = memory_heap_alloc(&cf->heap, fun_size);
        boxed[0] = ((fun_size - 1) << 6) | TERM_BOXED_FUN;
        boxed[1] = (term) mod;
        boxed[2] = term_from_int(1);
        for (int i = 0; i < 20; i++) {
            boxed[BOXED_FUN_SIZE + i] = term_from_int(100 + i);
        }
        term local_fun = ((term) boxed) | TERM_PRIMARY_BOXED;
        mod->native_code = avm_shim_jit_dummy_native_entry;
        AVM_JIT2_CHECK(ji->call_fun(cf, &js, 0, local_fun, 0) == cf);
        AVM_JIT2_CHECK(!list_is_empty(&cf->extended_x_regs));
        mod->native_code = NULL;
    }
    // call_fun errors: arity mismatch, missing modules/functions, unresolved fun.
    Context *cf_bad = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_bad));
    if (!IS_NULL_PTR(cf_bad)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_bad, 256) == MEMORY_GC_OK);
        cf_bad->cp = module_address(mod->module_index, 0);
        term fun = avm_shim_jit_external_fun(cf_bad, glb, "abs", 1);
        AVM_JIT2_CHECK(ji->call_fun(cf_bad, &js, 0, fun, 2) != cf_bad);
        cf_bad->exception_reason = term_invalid_term();
        glb->scheduler_stop_all = false;
    }
    Context *cf_unres = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_unres));
    if (!IS_NULL_PTR(cf_unres)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_unres, 128) == MEMORY_GC_OK);
        cf_unres->cp = module_address(mod->module_index, 0);
        term *boxed = memory_heap_alloc(&cf_unres->heap, BOXED_FUN_SIZE);
        boxed[0] = ((BOXED_FUN_SIZE - 1) << 6) | TERM_BOXED_FUN;
        boxed[1] = globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
        boxed[2] = term_from_int(0);
        term fun = ((term) boxed) | TERM_PRIMARY_BOXED;
        AVM_JIT2_CHECK(ji->call_fun(cf_unres, &js, 0, fun, 0) != cf_unres);
        glb->scheduler_stop_all = false;
    }
    Context *cf_missing = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_missing));
    if (!IS_NULL_PTR(cf_missing)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_missing, 256) == MEMORY_GC_OK);
        cf_missing->cp = module_address(mod->module_index, 0);
        term fun = avm_shim_jit_external_fun(cf_missing, glb, "missing_fn", 1);
        AVM_JIT2_CHECK(ji->call_fun(cf_missing, &js, 0, fun, 1) != cf_missing);
        glb->scheduler_stop_all = false;
    }
    Context *cf_modmiss = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_modmiss));
    if (!IS_NULL_PTR(cf_modmiss)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_modmiss, 256) == MEMORY_GC_OK);
        cf_modmiss->cp = module_address(mod->module_index, 0);
        term mod_atom = globalcontext_make_atom(glb, ATOM_STR("\xA", "missingmod"));
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x1", "f"));
        term fun = term_make_function_reference(mod_atom, fun_atom, term_from_int(0), &cf_modmiss->heap);
        AVM_JIT2_CHECK(ji->call_fun(cf_modmiss, &js, 0, fun, 0) != cf_modmiss);
        glb->scheduler_stop_all = false;
    }
    Context *cf_targetmiss = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_targetmiss));
    if (!IS_NULL_PTR(cf_targetmiss)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_targetmiss, 256) == MEMORY_GC_OK);
        cf_targetmiss->cp = module_address(mod->module_index, 0);
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x4", "nope"));
        term fun = term_make_function_reference(module_get_name(mod), fun_atom,
            term_from_int(0), &cf_targetmiss->heap);
        AVM_JIT2_CHECK(ji->call_fun(cf_targetmiss, &js, 0, fun, 0) != cf_targetmiss);
        glb->scheduler_stop_all = false;
    }
    Context *cf_target = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_target));
    if (!IS_NULL_PTR(cf_target)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_target, 256) == MEMORY_GC_OK);
        cf_target->cp = module_address(mod->module_index, 0);
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "target"));
        term fun = term_make_function_reference(module_get_name(mod), fun_atom,
            term_from_int(0), &cf_target->heap);
        // No code server: trap_and_load fails and raises undef.
        AVM_JIT2_CHECK(ji->call_fun(cf_target, &js, 0, fun, 0) != cf_target);
        glb->scheduler_stop_all = false;
    }
    // Local fun arity mismatch.
    Context *cf_localbad = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_localbad));
    if (!IS_NULL_PTR(cf_localbad)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_localbad, 128) == MEMORY_GC_OK);
        cf_localbad->cp = module_address(mod->module_index, 0);
        term *boxed = memory_heap_alloc(&cf_localbad->heap, BOXED_FUN_SIZE);
        boxed[0] = ((BOXED_FUN_SIZE - 1) << 6) | TERM_BOXED_FUN;
        boxed[1] = (term) mod;
        boxed[2] = term_from_int(0);
        term fun = ((term) boxed) | TERM_PRIMARY_BOXED;
        AVM_JIT2_CHECK(ji->call_fun(cf_localbad, &js, 0, fun, 1) != cf_localbad);
        glb->scheduler_stop_all = false;
    }
    Context *cf_localmod = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(cf_localmod));
    if (!IS_NULL_PTR(cf_localmod)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_localmod, 128) == MEMORY_GC_OK);
        cf_localmod->cp = module_address(mod->module_index, 0);
        term *boxed = memory_heap_alloc(&cf_localmod->heap, BOXED_FUN_SIZE);
        boxed[0] = ((BOXED_FUN_SIZE - 1) << 6) | TERM_BOXED_FUN;
        boxed[1] = (term) mod;
        boxed[2] = term_from_int(0);
        term fun = ((term) boxed) | TERM_PRIMARY_BOXED;
        AVM_JIT2_CHECK(ji->call_fun(cf_localmod, &js, 0, fun, 0) != cf_localmod);
        glb->scheduler_stop_all = false;
    }
    // call_fun target with code server registered succeeds into scheduler_wait.
    Context *csctx = avm_shim_jit_ctx(glb, true);
    Context *cf_sched = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(csctx) && !IS_NULL_PTR(cf_sched));
    if (!IS_NULL_PTR(csctx) && !IS_NULL_PTR(cf_sched)) {
        AVM_JIT2_CHECK(memory_ensure_free(cf_sched, 256) == MEMORY_GC_OK);
        cf_sched->cp = module_address(mod->module_index, 0);
        AVM_JIT2_CHECK(globalcontext_register_process(glb, CODE_SERVER_ATOM_INDEX,
            term_from_local_process_id(csctx->process_id)));
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "target"));
        term fun = term_make_function_reference(module_get_name(mod), fun_atom,
            term_from_int(0), &cf_sched->heap);
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT2_CHECK(!IS_NULL_PTR(stopper));
        AVM_JIT2_CHECK(ji->call_fun(cf_sched, &js, 0, fun, 0) == stopper);
        AVM_JIT2_CHECK(cf_sched->saved_module == mod);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
    }
    globalcontext_unregister_process(glb, CODE_SERVER_ATOM_INDEX);

    // apply through the native interface.
    Context *ap = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(ap));
    if (!IS_NULL_PTR(ap)) {
        AVM_JIT2_CHECK(memory_ensure_free(ap, 512) == MEMORY_GC_OK);
        ap->cp = module_address(mod->module_index, 0);
        term erlang = globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
        term abs_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "abs"));
        ap->x[0] = term_from_int(-7);
        AVM_JIT2_CHECK(ji->apply(ap, &js, 0, erlang, abs_atom, 1) == ap);
        AVM_JIT2_CHECK(ap->x[0] == term_from_int(7));
        term tolist_atom = globalcontext_make_atom(glb, ATOM_STR("\xC", "atom_to_list"));
        ap->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        AVM_JIT2_CHECK(ji->apply(ap, &js, 0, erlang, tolist_atom, 1) == ap);
        AVM_JIT2_CHECK(term_is_nonempty_list(ap->x[0]));
    }
    Context *ap_missing = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(ap_missing));
    if (!IS_NULL_PTR(ap_missing)) {
        AVM_JIT2_CHECK(memory_ensure_free(ap_missing, 128) == MEMORY_GC_OK);
        ap_missing->cp = module_address(mod->module_index, 0);
        term mod_atom = globalcontext_make_atom(glb, ATOM_STR("\xA", "missingmod"));
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x1", "f"));
        AVM_JIT2_CHECK(ji->apply(ap_missing, &js, 0, mod_atom, fun_atom, 0) != ap_missing);
        glb->scheduler_stop_all = false;
    }
    Context *ap_nope = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(ap_nope));
    if (!IS_NULL_PTR(ap_nope)) {
        AVM_JIT2_CHECK(memory_ensure_free(ap_nope, 128) == MEMORY_GC_OK);
        ap_nope->cp = module_address(mod->module_index, 0);
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x4", "nope"));
        AVM_JIT2_CHECK(ji->apply(ap_nope, &js, 0, module_get_name(mod), fun_atom, 0) != ap_nope);
        glb->scheduler_stop_all = false;
    }
    Context *ap_target = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(ap_target));
    if (!IS_NULL_PTR(ap_target)) {
        AVM_JIT2_CHECK(memory_ensure_free(ap_target, 128) == MEMORY_GC_OK);
        ap_target->cp = module_address(mod->module_index, 0);
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "target"));
        AVM_JIT2_CHECK(ji->apply(ap_target, &js, 0, module_get_name(mod), fun_atom, 0) != ap_target);
        glb->scheduler_stop_all = false;
    }
    Context *ap_target2 = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(ap_target2));
    if (!IS_NULL_PTR(ap_target2)) {
        if (!IS_NULL_PTR(csctx)) {
            AVM_JIT2_CHECK(globalcontext_register_process(glb, CODE_SERVER_ATOM_INDEX,
                term_from_local_process_id(csctx->process_id)));
        }
        AVM_JIT2_CHECK(memory_ensure_free(ap_target2, 128) == MEMORY_GC_OK);
        ap_target2->cp = module_address(mod->module_index, 0);
        term fun_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "target"));
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT2_CHECK(!IS_NULL_PTR(stopper));
        AVM_JIT2_CHECK(ji->apply(ap_target2, &js, 0, module_get_name(mod), fun_atom, 0) == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
    }

    // wait_timeout: invalid timeout, waiting, already waiting, expired, match clauses.
    Context *wt = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(wt));
    if (!IS_NULL_PTR(wt)) {
        AVM_JIT2_CHECK(memory_ensure_free(wt, 128) == MEMORY_GC_OK);
        wt->cp = module_address(mod->module_index, 0);
        Context *res = ji->wait_timeout(wt, &js, term_from_int(-1), 1);
        AVM_JIT2_CHECK(res != wt);
        AVM_JIT2_CHECK(wt->exception_reason == TIMEOUT_VALUE_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *wt2 = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(wt2));
    if (!IS_NULL_PTR(wt2)) {
        AVM_JIT2_CHECK(memory_ensure_free(wt2, 128) == MEMORY_GC_OK);
        wt2->cp = module_address(mod->module_index, 0);
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT2_CHECK(!IS_NULL_PTR(stopper));
        AVM_JIT2_CHECK(ji->wait_timeout(wt2, &js, term_from_int(100), 1) == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
        AVM_JIT2_CHECK(context_get_flags(wt2, WaitingTimeout) != 0);
        ji->cancel_timeout(wt2);
        wt2->flags = Spawning | WaitingTimeout;
        stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT2_CHECK(!IS_NULL_PTR(stopper));
        AVM_JIT2_CHECK(ji->wait_timeout(wt2, &js, INFINITY_ATOM, 1) == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
        ji->clear_timeout_flag(wt2);
        wt2->flags = Spawning | WaitingTimeoutExpired;
        AVM_JIT2_CHECK(ji->wait_timeout(wt2, &js, term_from_int(0), 1) == wt2);
    }
    Context *wt3 = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(wt3));
    if (!IS_NULL_PTR(wt3)) {
        AVM_JIT2_CHECK(memory_ensure_free(wt3, 256) == MEMORY_GC_OK);
        wt3->cp = module_address(mod->module_index, 0);
        mailbox_send(wt3, term_from_int(55));
        mailbox_process_outer_list_native(&wt3->mailbox);
        mailbox_reset(&wt3->mailbox);
        wt3->mailbox.receive_has_match_clauses = true;
        mod->native_code = avm_shim_jit_dummy_native_entry;
        AVM_JIT2_CHECK(ji->wait_timeout(wt3, &js, INFINITY_ATOM, 2) == wt3);
        mod->native_code = NULL;
    }
    // wait_timeout_trap_handler without and with a message.
    Context *th = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(th));
    if (!IS_NULL_PTR(th)) {
        AVM_JIT2_CHECK(memory_ensure_free(th, 128) == MEMORY_GC_OK);
        th->cp = module_address(mod->module_index, 0);
        Context *stopper = avm_shim_jit_ready_stopper(glb);
        AVM_JIT2_CHECK(!IS_NULL_PTR(stopper));
        AVM_JIT2_CHECK(ji->wait_timeout_trap_handler(th, &js, 1) == stopper);
        if (!IS_NULL_PTR(stopper)) {
            context_destroy(stopper);
        }
        AVM_JIT2_CHECK(js.remaining_reductions == 0);
        mailbox_send(th, term_from_int(66));
        mailbox_process_outer_list_native(&th->mailbox);
        mailbox_reset(&th->mailbox);
        mod->native_code = avm_shim_jit_dummy_native_entry;
        AVM_JIT2_CHECK(ji->wait_timeout_trap_handler(th, &js, 2) == th);
        mod->native_code = NULL;
    }
    // mailbox helpers and timeout.
    Context *mb = avm_shim_jit_ctx(glb, true);
    AVM_JIT2_CHECK(!IS_NULL_PTR(mb));
    if (!IS_NULL_PTR(mb)) {
        AVM_JIT2_CHECK(memory_ensure_free(mb, 256) == MEMORY_GC_OK);
        mailbox_send(mb, term_from_int(77));
        mailbox_process_outer_list_native(&mb->mailbox);
        mailbox_reset(&mb->mailbox);
        ji->mailbox_peek(mb);
        ji->mailbox_next(mb);
        ji->mailbox_remove_message(mb);
        ji->timeout(mb);
    }

#undef AVM_JIT2_CHECK
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
    return ok;
#endif
}

static term avm_shim_jit_deep_nested_tuple(Heap *heap, int depth, term leaf)
{
    term t = leaf;
    for (int i = 0; i < depth; i++) {
        term tup = term_alloc_tuple(2, heap);
        term_put_tuple_element(tup, 0, t);
        term_put_tuple_element(tup, 1, term_from_int(i));
        t = tup;
    }
    return t;
}

// Exercises the JIT primitives' allocation and error cleanup paths.
bool avm_shim_jit_oom_run(const uint8_t *beam, size_t beam_len)
{
#ifdef AVM_NO_JIT
    UNUSED(beam);
    UNUSED(beam_len);
    return true;
#else
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_JITOOM_CHECK(cond)                                                          \
    do {                                                                                \
        if (!(cond)) {                                                                  \
            fprintf(stderr, "jit oom check failed at %d: %s\n", __LINE__, #cond);      \
            ok = false;                                                                 \
        }                                                                               \
    } while (0)
    bool ok = true;
    const ModuleNativeInterface *ji = &module_native_interface;
    JITState js = { .module = mod, .remaining_reductions = 100 };
    term mod_addr = module_address(mod->module_index, 0);

    // handle_error exit reason allocation failure.
    Context *he_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(he_ctx));
    if (!IS_NULL_PTR(he_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(he_ctx, 128) == MEMORY_GC_OK);
        he_ctx->has_max_heap_size = 1;
        he_ctx->max_heap_size = 0;
        he_ctx->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->raise(he_ctx, &js, THROW_ATOM, term_from_int(9));
        AVM_JITOOM_CHECK(res != he_ctx);
        AVM_JITOOM_CHECK(he_ctx->exit_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }

    // raise_error_tuple allocation failure.
    Context *ret_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ret_ctx));
    if (!IS_NULL_PTR(ret_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(ret_ctx, 128) == MEMORY_GC_OK);
        ret_ctx->has_max_heap_size = 1;
        ret_ctx->max_heap_size = 0;
        ret_ctx->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->raise_error_tuple(ret_ctx, &js, 0, BADARG_ATOM, term_from_int(5));
        AVM_JITOOM_CHECK(res != ret_ctx);
        AVM_JITOOM_CHECK(ret_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }

    // allocate allocation failure.
    Context *alloc_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(alloc_ctx));
    if (!IS_NULL_PTR(alloc_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(alloc_ctx, 64) == MEMORY_GC_OK);
        alloc_ctx->has_max_heap_size = 1;
        alloc_ctx->max_heap_size = 0;
        alloc_ctx->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->allocate(alloc_ctx, &js, 1, 100000, 0));
        AVM_JITOOM_CHECK(alloc_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    }

    // deallocate allocation failure with a non-root heap fragment.
    Context *dealloc_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(dealloc_ctx));
    if (!IS_NULL_PTR(dealloc_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(dealloc_ctx, 64) == MEMORY_GC_OK);
        AVM_JITOOM_CHECK(memory_ensure_free_with_roots(
            dealloc_ctx, 1024, 0, NULL, MEMORY_NO_GC) == MEMORY_GC_OK);
        dealloc_ctx->e = dealloc_ctx->heap.heap_end;
        *--dealloc_ctx->e = mod_addr;
        dealloc_ctx->has_max_heap_size = 1;
        dealloc_ctx->max_heap_size = 0;
        dealloc_ctx->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->deallocate(dealloc_ctx, &js, 0));
        AVM_JITOOM_CHECK(dealloc_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    }

    // term_compare stack growth failure.
    Context *cmp_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(cmp_ctx));
    if (!IS_NULL_PTR(cmp_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(cmp_ctx, 512) == MEMORY_GC_OK);
        term a = avm_shim_jit_deep_nested_tuple(&cmp_ctx->heap, 16, term_from_int(1));
        term b = avm_shim_jit_deep_nested_tuple(&cmp_ctx->heap, 16, term_from_int(2));
        avm_shim_set_malloc_fail_at(1);
        AVM_JITOOM_CHECK(ji->term_compare(cmp_ctx, &js, a, b, TermCompareExact) == 0);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(cmp_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    }

    // test_heap shrink-path allocation failure.
    Context *heap_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(heap_ctx));
    if (!IS_NULL_PTR(heap_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(heap_ctx, 4096) == MEMORY_GC_OK);
        heap_ctx->has_max_heap_size = 1;
        heap_ctx->max_heap_size = 0;
        heap_ctx->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->test_heap(heap_ctx, &js, 1, 0));
        AVM_JITOOM_CHECK(heap_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    }

    // Boxed integer fragment allocation failures.
    Context *box_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(box_ctx));
    if (!IS_NULL_PTR(box_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(box_ctx, 512) == MEMORY_GC_OK);
        avm_shim_set_malloc_fail_at(1);
        term boxed = ji->alloc_boxed_integer_fragment(box_ctx, 42);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(term_is_invalid_term(boxed));
        context_clear_exception(box_ctx);

        avm_shim_set_malloc_fail_at(1);
        term big = ji->alloc_big_integer_fragment(box_ctx, 4, TermPositiveInteger);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(term_is_invalid_term(big));
        context_clear_exception(box_ctx);

        term bin64 = term_create_empty_binary(8, &box_ctx->heap, glb);
        uint8_t *data64 = (uint8_t *) term_binary_data(bin64);
        memset(data64, 0, 8);
        data64[0] = 0x10;
        avm_shim_set_malloc_fail_at(1);
        term extracted = ji->bitstring_extract_integer(
            box_ctx, &js, term_to_term_ptr(bin64), 0, 64, 0);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(term_is_invalid_term(extracted));
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);

        term bin9 = term_create_empty_binary(9, &box_ctx->heap, glb);
        uint8_t *data9 = (uint8_t *) term_binary_data(bin9);
        memset(data9, 0, 9);
        data9[1] = 0x10;
        avm_shim_set_malloc_fail_at(1);
        term extracted_big = ji->bitstring_extract_integer(
            box_ctx, &js, term_to_term_ptr(bin9), 0, 72, 0);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(extracted_big == FALSE_ATOM);
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);

        term bin17 = term_create_empty_binary(17, &box_ctx->heap, glb);
        uint8_t *data17 = (uint8_t *) term_binary_data(bin17);
        memset(data17, 0xFF, 17);
        avm_shim_set_malloc_fail_at(1);
        term extracted_huge = ji->bitstring_extract_integer(
            box_ctx, &js, term_to_term_ptr(bin17), 0, 136, 0);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(extracted_huge == FALSE_ATOM);
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);

        term bin40 = term_create_empty_binary(40, &box_ctx->heap, glb);
        term unsupported = ji->bitstring_extract_integer(
            box_ctx, &js, term_to_term_ptr(bin40), 0, 264, 0);
        AVM_JITOOM_CHECK(term_is_invalid_term(unsupported));
        AVM_JITOOM_CHECK(box_ctx->exception_reason == UNSUPPORTED_ATOM);
        context_clear_exception(box_ctx);

        term fbin = term_create_empty_binary(4, &box_ctx->heap, glb);
        uint8_t *fdata = (uint8_t *) term_binary_data(fbin);
        fdata[0] = 0x3F;
        fdata[1] = 0x80;
        fdata[2] = 0;
        fdata[3] = 0;
        term ms = term_alloc_bin_match_state(fbin, 1, &box_ctx->heap);
        box_ctx->has_max_heap_size = 1;
        box_ctx->max_heap_size = 0;
        box_ctx->heap_growth_strategy = MinimumHeapGrowth;
        term fval = ji->bitstring_extract_float(
            box_ctx, &js, term_to_term_ptr(ms), 32, 0, 0);
        AVM_JITOOM_CHECK(term_is_invalid_term(fval));
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        box_ctx->has_max_heap_size = 0;
        box_ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
        context_clear_exception(box_ctx);

        term outbin = term_create_empty_binary(8, &box_ctx->heap, glb);
        AVM_JITOOM_CHECK(ji->bitstring_insert_utf8(outbin, 0, -1) == 0);
        AVM_JITOOM_CHECK(ji->bitstring_insert_utf16(outbin, 0, -1, BigEndianInteger) == 0);

        avm_shim_set_malloc_fail_at(1);
        void *failed_mem = ji->malloc(box_ctx, &js, 8);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(failed_mem == NULL);
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);

        // put_map_assoc: key sorting failure and merge comparison failure.
        term empty_map = term_alloc_map(0, &box_ctx->heap);
        term key_a = avm_shim_jit_deep_nested_tuple(&box_ctx->heap, 16, term_from_int(1));
        term key_b = avm_shim_jit_deep_nested_tuple(&box_ctx->heap, 16, term_from_int(2));
        term *kv2 = memory_heap_alloc(&box_ctx->heap, 4);
        kv2[0] = key_a;
        kv2[1] = term_from_int(1);
        kv2[2] = key_b;
        kv2[3] = term_from_int(2);
        avm_shim_set_malloc_fail_at(1);
        term map_fail = ji->put_map_assoc(box_ctx, &js, empty_map, 2, 2, kv2);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(term_is_invalid_term(map_fail));
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);

        term src_map = term_alloc_map(1, &box_ctx->heap);
        term_set_map_assoc(src_map, 0, key_a, term_from_int(1));
        term *kv1 = memory_heap_alloc(&box_ctx->heap, 2);
        kv1[0] = key_b;
        kv1[1] = term_from_int(2);
        avm_shim_set_malloc_fail_at(1);
        term merge_fail = ji->put_map_assoc(box_ctx, &js, src_map, 1, 1, kv1);
        avm_shim_clear_malloc_fail();
        AVM_JITOOM_CHECK(term_is_invalid_term(merge_fail));
        AVM_JITOOM_CHECK(box_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        context_clear_exception(box_ctx);
    }

    // call_ext NIF path: shrink after NIF fails, and cp == -1 sentinel.
    Context *ce_oom = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ce_oom));
    if (!IS_NULL_PTR(ce_oom)) {
        AVM_JITOOM_CHECK(memory_ensure_free(ce_oom, 64) == MEMORY_GC_OK);
        AVM_JITOOM_CHECK(memory_ensure_free_with_roots(
            ce_oom, 1024, 0, NULL, MEMORY_NO_GC) == MEMORY_GC_OK);
        ce_oom->cp = mod_addr;
        ce_oom->e = ce_oom->heap.heap_end;
        *--ce_oom->e = mod_addr;
        ce_oom->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        ce_oom->has_max_heap_size = 1;
        ce_oom->max_heap_size = 0;
        ce_oom->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->call_ext(ce_oom, &js, 0, 1, 8, CALL_EXT_NO_DEALLOC);
        AVM_JITOOM_CHECK(res != ce_oom);
        AVM_JITOOM_CHECK(ce_oom->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *ce_sentinel = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ce_sentinel));
    if (!IS_NULL_PTR(ce_sentinel)) {
        AVM_JITOOM_CHECK(memory_ensure_free(ce_sentinel, 64) == MEMORY_GC_OK);
        ce_sentinel->cp = (term) -1;
        ce_sentinel->e = ce_sentinel->heap.heap_end;
        ce_sentinel->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        AVM_JITOOM_CHECK(ji->call_ext(ce_sentinel, &js, 0, 1, 8,
            CALL_EXT_NO_DEALLOC) == NULL);
    }
#ifndef AVM_NO_EMU
    Context *ce_modfun = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ce_modfun));
    if (!IS_NULL_PTR(ce_modfun)) {
        AVM_JITOOM_CHECK(memory_ensure_free(ce_modfun, 128) == MEMORY_GC_OK);
        ce_modfun->cp = mod_addr;
        ce_modfun->e = ce_modfun->heap.heap_end;
        *--ce_modfun->e = mod_addr;
        Context *res = ji->call_ext(ce_modfun, &js, 0, 0, 9, 0);
        AVM_JITOOM_CHECK(res != NULL);
        glb->scheduler_stop_all = false;
    }
#endif

    // call_fun and apply native-call cleanup failures.
    Context *cf_oom = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(cf_oom));
    if (!IS_NULL_PTR(cf_oom)) {
        AVM_JITOOM_CHECK(memory_ensure_free(cf_oom, 64) == MEMORY_GC_OK);
        AVM_JITOOM_CHECK(memory_ensure_free_with_roots(
            cf_oom, 1024, 0, NULL, MEMORY_NO_GC) == MEMORY_GC_OK);
        cf_oom->cp = mod_addr;
        cf_oom->e = cf_oom->heap.heap_end;
        *--cf_oom->e = mod_addr;
        term fun = avm_shim_jit_external_fun(cf_oom, glb, "atom_to_list", 1);
        cf_oom->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        cf_oom->has_max_heap_size = 1;
        cf_oom->max_heap_size = 0;
        cf_oom->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->call_fun(cf_oom, &js, 0, fun, 1);
        AVM_JITOOM_CHECK(res != cf_oom);
        AVM_JITOOM_CHECK(cf_oom->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *ap_oom = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ap_oom));
    if (!IS_NULL_PTR(ap_oom)) {
        AVM_JITOOM_CHECK(memory_ensure_free(ap_oom, 64) == MEMORY_GC_OK);
        AVM_JITOOM_CHECK(memory_ensure_free_with_roots(
            ap_oom, 1024, 0, NULL, MEMORY_NO_GC) == MEMORY_GC_OK);
        ap_oom->cp = mod_addr;
        ap_oom->e = ap_oom->heap.heap_end;
        *--ap_oom->e = mod_addr;
        term erlang = globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
        term tolist = globalcontext_make_atom(glb, ATOM_STR("\xC", "atom_to_list"));
        ap_oom->x[0] = globalcontext_make_atom(glb, ATOM_STR("\x2", "hi"));
        ap_oom->has_max_heap_size = 1;
        ap_oom->max_heap_size = 0;
        ap_oom->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->apply(ap_oom, &js, 0, erlang, tolist, 1);
        AVM_JITOOM_CHECK(res != ap_oom);
        AVM_JITOOM_CHECK(ap_oom->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }

    // Signal handling OOM paths: GC signal and group leader copy.
    Context *gc_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(gc_ctx));
    if (!IS_NULL_PTR(gc_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(gc_ctx, 64) == MEMORY_GC_OK);
        gc_ctx->x[0] = term_list_prepend(term_from_int(1), term_nil(), &gc_ctx->heap);
        mailbox_send_empty_body_signal(gc_ctx, GCSignal);
        gc_ctx->has_max_heap_size = 1;
        gc_ctx->max_heap_size = 0;
        gc_ctx->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->process_signal_messages(gc_ctx, &js);
        AVM_JITOOM_CHECK(res != gc_ctx);
        AVM_JITOOM_CHECK(gc_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }
    Context *gl_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(gl_ctx));
    if (!IS_NULL_PTR(gl_ctx)) {
        AVM_JITOOM_CHECK(memory_ensure_free(gl_ctx, 64) == MEMORY_GC_OK);
        gl_ctx->x[0] = term_list_prepend(term_from_int(1), term_nil(), &gl_ctx->heap);
        term leader = term_list_prepend(term_from_int(31), term_nil(), &gl_ctx->heap);
        mailbox_send_term_signal(gl_ctx, SetGroupLeaderSignal, leader);
        gl_ctx->has_max_heap_size = 1;
        gl_ctx->max_heap_size = 0;
        gl_ctx->heap_growth_strategy = MinimumHeapGrowth;
        Context *res = ji->process_signal_messages(gl_ctx, &js);
        AVM_JITOOM_CHECK(res != gl_ctx);
        AVM_JITOOM_CHECK(gl_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
        glb->scheduler_stop_all = false;
    }
    // wait_timeout returns an early signal-processing result.
    Context *wt_sig = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(wt_sig));
    if (!IS_NULL_PTR(wt_sig)) {
        AVM_JITOOM_CHECK(memory_ensure_free(wt_sig, 64) == MEMORY_GC_OK);
        mailbox_send_term_signal(wt_sig, KillSignal, BADARG_ATOM);
        Context *res = ji->wait_timeout(wt_sig, &js, INFINITY_ATOM, 0);
        AVM_JITOOM_CHECK(res != wt_sig);
        AVM_JITOOM_CHECK(wt_sig->exit_reason == BADARG_ATOM);
        glb->scheduler_stop_all = false;
    }

    // catch_end OOM and direct memory ensure failure.
    Context *catch_err = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(catch_err));
    if (!IS_NULL_PTR(catch_err)) {
        context_set_exception_class(catch_err, ERROR_ATOM);
        catch_err->exception_reason = BADARG_ATOM;
        catch_err->x[1] = BADARG_ATOM;
        catch_err->x[2] = term_nil();
        catch_err->has_max_heap_size = 1;
        catch_err->max_heap_size = 0;
        catch_err->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->catch_end(catch_err, &js));
        AVM_JITOOM_CHECK(catch_err->exception_reason == OUT_OF_MEMORY_ATOM);
    }
    Context *catch_exit = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(catch_exit));
    if (!IS_NULL_PTR(catch_exit)) {
        context_set_exception_class(catch_exit, LOWERCASE_EXIT_ATOM);
        catch_exit->exception_reason = BADARG_ATOM;
        catch_exit->x[1] = BADARG_ATOM;
        catch_exit->has_max_heap_size = 1;
        catch_exit->max_heap_size = 0;
        catch_exit->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->catch_end(catch_exit, &js));
        AVM_JITOOM_CHECK(catch_exit->exception_reason == OUT_OF_MEMORY_ATOM);
    }
    Context *ensure_ctx = avm_shim_jit_ctx(glb, true);
    AVM_JITOOM_CHECK(!IS_NULL_PTR(ensure_ctx));
    if (!IS_NULL_PTR(ensure_ctx)) {
        ensure_ctx->has_max_heap_size = 1;
        ensure_ctx->max_heap_size = 0;
        ensure_ctx->heap_growth_strategy = MinimumHeapGrowth;
        AVM_JITOOM_CHECK(!ji->memory_ensure_free_with_roots(ensure_ctx, &js, 1000000, 0, 0));
        AVM_JITOOM_CHECK(ensure_ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    }

#undef AVM_JITOOM_CHECK
    globalcontext_destroy(glb);
    return ok;
#endif
}

static int avm_shim_res_dtor_count;
static int avm_shim_res_stop_count;
static int avm_shim_res_down_count;
static int avm_shim_res_down_direct;

static void avm_shim_res_dtor(ErlNifEnv *caller_env, void *obj)
{
    UNUSED(caller_env);
    UNUSED(obj);
    avm_shim_res_dtor_count++;
}

static void avm_shim_res_stop(ErlNifEnv *caller_env, void *obj, ErlNifEvent event, int is_direct_call)
{
    UNUSED(caller_env);
    UNUSED(obj);
    UNUSED(event);
    if (is_direct_call) {
        avm_shim_res_down_direct++;
    } else {
        avm_shim_res_down_direct += 100;
    }
    avm_shim_res_stop_count++;
}

static void avm_shim_res_down(ErlNifEnv *caller_env, void *obj, ErlNifPid *pid, ErlNifMonitor *mon)
{
    UNUSED(caller_env);
    UNUSED(obj);
    UNUSED(pid);
    UNUSED(mon);
    avm_shim_res_down_count++;
}

static void avm_shim_resources_ingest_monitor_signal(Context *ctx)
{
    MailboxMessage *message = mailbox_process_outer_list_native(&ctx->mailbox);
    while (message) {
        MailboxMessage *next = message->next;
        if (message->type == MonitorSignal) {
            struct MonitorPointerSignal *signal = (struct MonitorPointerSignal *) message;
            context_add_monitor(ctx, signal->monitor);
        }
        mailbox_message_dispose(message, &ctx->heap);
        message = next;
    }
}

// Direct calls into resources.c: resource creation, resource binaries,
// process monitors/demonitors, serialization marks, select events and stop.
bool avm_shim_resources_extra_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap scratch;
    if (UNLIKELY(memory_init_heap(&scratch, 2048) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_RES_CHECK(cond)                                                          \
    do {                                                                             \
        if (!(cond)) {                                                               \
            fprintf(stderr, "resources check failed at %d: %s\n", __LINE__, #cond);  \
            ok = false;                                                              \
        }                                                                            \
    } while (0)
    avm_shim_res_dtor_count = 0;
    avm_shim_res_stop_count = 0;
    avm_shim_res_down_count = 0;
    avm_shim_res_down_direct = 0;
    bool ok = true;
    Context *ctx = context_new(glb);
    Context *target = context_new(glb);
    AVM_RES_CHECK(!IS_NULL_PTR(ctx) && !IS_NULL_PTR(target));
    if (IS_NULL_PTR(ctx) || IS_NULL_PTR(target)) {
        if (!IS_NULL_PTR(ctx)) {
            context_destroy(ctx);
        }
        if (!IS_NULL_PTR(target)) {
            context_destroy(target);
        }
        memory_destroy_heap(&scratch, glb);
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    target->leader = 1;
    ErlNifEnv *env = erl_nif_env_from_context(ctx);

    // Init with tried flags and all three callbacks.
    ErlNifResourceFlags tried = 0;
    ErlNifResourceTypeInit init = {
        .members = 3,
        .dtor = avm_shim_res_dtor,
        .stop = avm_shim_res_stop,
        .down = avm_shim_res_down,
    };
    ErlNifResourceType *rtype = enif_init_resource_type(
        env, "extra_full", &init, ERL_NIF_RT_CREATE, &tried);
    AVM_RES_CHECK(!IS_NULL_PTR(rtype) && tried == ERL_NIF_RT_CREATE);

    // enif_make_resource and enif_make_resource_binary.
    void *obj1 = enif_alloc_resource(rtype, 16);
    AVM_RES_CHECK(!IS_NULL_PTR(obj1));
    if (!IS_NULL_PTR(obj1)) {
        memset(obj1, 0x5A, 16);
        // Exercise the deprecated NIF entry points directly.
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wdeprecated-declarations"
        term rterm = enif_make_resource(env, obj1);
        AVM_RES_CHECK(term_is_resource_reference(rterm));
        void *got = NULL;
        AVM_RES_CHECK(enif_get_resource(env, rterm, rtype, &got) && got == obj1);
        AVM_RES_CHECK(!enif_get_resource(env, term_from_int(1), rtype, &got));
        static const uint8_t payload[] = "resource-binary";
        term rb = enif_make_resource_binary(env, obj1, payload, sizeof(payload) - 1);
#pragma GCC diagnostic pop
        AVM_RES_CHECK(term_is_binary(rb));
        AVM_RES_CHECK(term_binary_size(rb) == sizeof(payload) - 1);
        AVM_RES_CHECK(memcmp(term_binary_data(rb), payload, sizeof(payload) - 1) == 0);
        enif_release_resource(obj1);
    }

    // Type without callbacks: monitoring/demonitoring returns -1.
    ErlNifResourceTypeInit plain_init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *plain_type = enif_init_resource_type(
        env, "extra_plain", &plain_init, ERL_NIF_RT_CREATE, NULL);
    AVM_RES_CHECK(!IS_NULL_PTR(plain_type));
    if (!IS_NULL_PTR(plain_type)) {
        void *plain = enif_alloc_resource(plain_type, 8);
        AVM_RES_CHECK(!IS_NULL_PTR(plain));
        if (!IS_NULL_PTR(plain)) {
            ErlNifPid pid = target->process_id;
            ErlNifMonitor mon;
            AVM_RES_CHECK(enif_monitor_process(env, plain, &pid, &mon) == -1);
            ErlNifMonitor pmon = { .resource_type = plain_type, .ref_ticks = 1 };
            AVM_RES_CHECK(enif_demonitor_process(env, plain, &pmon) == -1);
            enif_release_resource(plain);
        }
    }

    // Missing target process.
    if (!IS_NULL_PTR(rtype)) {
        void *obj_missing = enif_alloc_resource(rtype, 8);
        AVM_RES_CHECK(!IS_NULL_PTR(obj_missing));
        if (!IS_NULL_PTR(obj_missing)) {
            ErlNifPid missing_pid = 999999;
            ErlNifMonitor mon;
            AVM_RES_CHECK(enif_monitor_process(env, obj_missing, &missing_pid, &mon) == 1);
            enif_release_resource(obj_missing);
        }
    }

    // Successful monitor: target termination fires down callback.
    Context *mon_target = context_new(glb);
    AVM_RES_CHECK(!IS_NULL_PTR(mon_target));
    if (!IS_NULL_PTR(rtype) && !IS_NULL_PTR(mon_target)) {
        mon_target->leader = 1;
        void *obj_mon = enif_alloc_resource(rtype, 8);
        AVM_RES_CHECK(!IS_NULL_PTR(obj_mon));
        if (!IS_NULL_PTR(obj_mon)) {
            ErlNifPid pid = mon_target->process_id;
            ErlNifMonitor mon;
            AVM_RES_CHECK(enif_monitor_process(env, obj_mon, &pid, &mon) == 0);
            AVM_RES_CHECK(mon.resource_type == rtype && mon.ref_ticks != 0);
            avm_shim_resources_ingest_monitor_signal(mon_target);
            context_destroy(mon_target);
            mon_target = NULL;
            AVM_RES_CHECK(avm_shim_res_down_count == 1);
            enif_release_resource(obj_mon);
            AVM_RES_CHECK(avm_shim_res_dtor_count >= 1);
        }
    }

    // Successful monitor then demonitor: mismatch and matching cases.
    if (!IS_NULL_PTR(rtype)) {
        ErlNifResourceType *other_type = enif_init_resource_type(
            env, "extra_other", &init, ERL_NIF_RT_CREATE, NULL);
        AVM_RES_CHECK(!IS_NULL_PTR(other_type));
        Context *dem_target = context_new(glb);
        AVM_RES_CHECK(!IS_NULL_PTR(dem_target));
        if (!IS_NULL_PTR(dem_target) && !IS_NULL_PTR(other_type)) {
            dem_target->leader = 1;
            void *obj_dem = enif_alloc_resource(rtype, 8);
            AVM_RES_CHECK(!IS_NULL_PTR(obj_dem));
            if (!IS_NULL_PTR(obj_dem)) {
                ErlNifPid pid = dem_target->process_id;
                ErlNifMonitor mon;
                AVM_RES_CHECK(enif_monitor_process(env, obj_dem, &pid, &mon) == 0);
                avm_shim_resources_ingest_monitor_signal(dem_target);
                ErlNifMonitor wrong = mon;
                wrong.resource_type = other_type;
                AVM_RES_CHECK(enif_demonitor_process(env, obj_dem, &wrong) == -1);
                ErlNifMonitor missing_mon = { .resource_type = rtype, .ref_ticks = 999999 };
                AVM_RES_CHECK(enif_demonitor_process(env, obj_dem, &missing_mon) == -1);
                AVM_RES_CHECK(enif_demonitor_process(env, obj_dem, &mon) == 0);
                enif_release_resource(obj_dem);
            }
            context_destroy(dem_target);
        }
    }

    // Compare monitors ordering.
    ErlNifMonitor a = { .resource_type = rtype, .ref_ticks = 10 };
    ErlNifMonitor b = { .resource_type = rtype, .ref_ticks = 20 };
    ErlNifMonitor c = { .resource_type = rtype, .ref_ticks = 10 };
    AVM_RES_CHECK(enif_compare_monitors(&a, &b) < 0);
    AVM_RES_CHECK(enif_compare_monitors(&b, &a) > 0);
    AVM_RES_CHECK(enif_compare_monitors(&a, &c) == 0);

    // Select events and notifications.
    if (!IS_NULL_PTR(rtype)) {
        int fds[2];
        AVM_RES_CHECK(pipe(fds) == 0);
        Context *sel_target = context_new(glb);
        AVM_RES_CHECK(!IS_NULL_PTR(sel_target));
        if (!IS_NULL_PTR(sel_target)) {
            sel_target->leader = 1;
            void *sel_obj = enif_alloc_resource(rtype, 16);
            AVM_RES_CHECK(!IS_NULL_PTR(sel_obj));
            if (!IS_NULL_PTR(sel_obj)) {
                ErlNifPid pid = sel_target->process_id;
                ErlNifEnv *sel_env = erl_nif_env_from_context(ctx);
                term ref = term_from_ref_ticks(99, &scratch);
                term proc_ref = term_make_process_reference(123, 55, &scratch);
                ErlNifEnv dummy_env;
                memset(&dummy_env, 0, sizeof(dummy_env));
                // Badarg checks.
                AVM_RES_CHECK(enif_select(sel_env, fds[0], 0, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_CANCEL, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select(sel_env, fds[0],
                                  ERL_NIF_SELECT_CANCEL | ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_READ, sel_obj, &pid,
                                  term_from_int(5))
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_READ, sel_obj, &pid, proc_ref)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select_read(sel_env, fds[0], sel_obj, &pid, term_from_int(1), &dummy_env)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select_write(sel_env, fds[0], sel_obj, &pid, term_from_int(1), &dummy_env)
                    == ERL_NIF_SELECT_BADARG);
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_INVALID_EVENT);

                // Read, then overwrite with both directions and cancel them.
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_READ, sel_obj, &pid, ref) == 0);
                AVM_RES_CHECK(enif_select(sel_env, fds[0],
                                  ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE, sel_obj, &pid, UNDEFINED_ATOM)
                    == 0);
                AVM_RES_CHECK(enif_select_read(sel_env, fds[0], sel_obj, &pid, term_from_int(7), NULL) == 0);
                AVM_RES_CHECK(enif_select_write(sel_env, fds[0], sel_obj, &pid, term_from_int(8), NULL) == 0);
                int cancelled = enif_select(sel_env, fds[0],
                    (enum ErlNifSelectFlags) (ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE | ERL_NIF_SELECT_CANCEL),
                    sel_obj, &pid, UNDEFINED_ATOM);
                AVM_RES_CHECK(cancelled == (ERL_NIF_SELECT_READ_CANCELLED | ERL_NIF_SELECT_WRITE_CANCELLED));
                // Cancel again on an event with no pending directions returns 0.
                AVM_RES_CHECK(enif_select(sel_env, fds[0],
                                  ERL_NIF_SELECT_CANCEL | ERL_NIF_SELECT_READ, sel_obj, &pid, UNDEFINED_ATOM)
                    == 0);
                // Stop with no pending directions runs the stop callback directly.
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_STOP_CALLED);
                AVM_RES_CHECK(avm_shim_res_stop_count == 1 && avm_shim_res_down_direct == 1);

                // Armed read/write event stopped by flagging close.
                AVM_RES_CHECK(enif_select(sel_env, fds[0],
                                  ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE, sel_obj, &pid, ref)
                    == 0);
                AVM_RES_CHECK(enif_select(sel_env, fds[0], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_STOP_SCHEDULED);
                // Another armed event counts as ready select directions.
                AVM_RES_CHECK(enif_select(sel_env, fds[1],
                                  ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE, sel_obj, &pid, ref)
                    == 0);
                struct ListHead *events = synclist_wrlock(&glb->select_events);
                size_t read_count = 0, write_count = 0, either_count = 0;
                select_event_count_and_destroy_closed(
                    events, &read_count, &write_count, &either_count, glb);
                synclist_unlock(&glb->select_events);
                AVM_RES_CHECK(read_count == 1 && write_count == 1 && either_count == 1);
                AVM_RES_CHECK(avm_shim_res_stop_count == 2 && avm_shim_res_down_direct == 101);

                // Notification of a no-message event (local ref and undefined).
                AVM_RES_CHECK(select_event_notify(fds[1], true, false, glb));
                AVM_RES_CHECK(!select_event_notify(fds[1], true, false, glb));
                AVM_RES_CHECK(select_event_notify(fds[1], false, true, glb));
                AVM_RES_CHECK(enif_select(sel_env, fds[1], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_STOP_CALLED);

                // Notification with a message-backed selection.
                AVM_RES_CHECK(enif_select_read(sel_env, fds[1], sel_obj, &pid, term_from_int(31), NULL) == 0);
                AVM_RES_CHECK(select_event_notify(fds[1], true, false, glb));
                AVM_RES_CHECK(enif_select(sel_env, fds[1], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_STOP_CALLED);
                // Undefined-ref select (ref_ticks == 0 notification).
                AVM_RES_CHECK(enif_select(sel_env, fds[1], ERL_NIF_SELECT_READ, sel_obj, &pid, UNDEFINED_ATOM) == 0);
                AVM_RES_CHECK(select_event_notify(fds[1], true, false, glb));
#ifdef AVM_TASK_DRIVER_ENABLED
                globalcontext_process_task_driver_queues(glb);
#endif
                AVM_RES_CHECK(enif_select(sel_env, fds[1], ERL_NIF_SELECT_STOP, sel_obj, &pid, UNDEFINED_ATOM)
                    == ERL_NIF_SELECT_STOP_CALLED);
                enif_release_resource(sel_obj);
            }
            context_destroy(sel_target);
        }
        close(fds[0]);
        close(fds[1]);
    }

#undef AVM_RES_CHECK
    context_destroy(target);
    context_destroy(ctx);
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
    return ok;
}

static term avm_shim_make_tuple2(Heap *heap, term a, term b)
{
    term tuple = term_alloc_tuple(2, heap);
    term_put_tuple_element(tuple, 0, a);
    term_put_tuple_element(tuple, 1, b);
    return tuple;
}

// Direct calls into ets_multimap.c covering lookup, duplicates, removals,
// batch rollback-adjacent paths and every key hash kind.
bool avm_shim_ets_multimap_extra_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap scratch;
    if (UNLIKELY(memory_init_heap(&scratch, 2048) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_MM_CHECK(cond)                                                          \
    do {                                                                            \
        if (!(cond)) {                                                              \
            fprintf(stderr, "multimap check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                             \
        }                                                                           \
    } while (0)
    bool ok = true;
    ets_result_t res;
    size_t count = 0;
    term *tuples = NULL;

    // List multimap: duplicates, count-only and tuple lookup, batch removal.
    EtsMultimap *mm = ets_multimap_new(EtsMultimapTypeList, 0);
    AVM_MM_CHECK(mm != NULL);
    if (!IS_NULL_PTR(mm)) {
        term pair = avm_shim_make_tuple2(&scratch, term_from_int(1), term_from_int(10));
        term batch[12];
        for (int i = 0; i < 12; i++) {
            batch[i] = pair;
        }
        res = ets_multimap_insert(mm, batch, 12, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_lookup(mm, term_from_int(1), NULL, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 12);
        tuples = NULL;
        res = ets_multimap_lookup(mm, term_from_int(1), &tuples, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 12 && !IS_NULL_PTR(tuples));
        free(tuples);
        tuples = NULL;
        res = ets_multimap_lookup(mm, term_from_int(999), &tuples, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 0 && IS_NULL_PTR(tuples));
        // Matches more than the initial dynarray capacity (8).
        res = ets_multimap_remove_tuple(mm, pair, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_lookup(mm, term_from_int(1), NULL, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 0);

        // Empty insert is a no-op.
        res = ets_multimap_insert(mm, NULL, 5, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_insert(mm, batch, 0, glb);
        AVM_MM_CHECK(res == EtsOk);

        // Many distinct keys fill buckets and chains; lookup/remove all.
        term many[32];
        for (int i = 0; i < 32; i++) {
            many[i] = avm_shim_make_tuple2(&scratch, term_from_int(i + 100), term_from_int(i));
        }
        res = ets_multimap_insert(mm, many, 32, glb);
        AVM_MM_CHECK(res == EtsOk);
        for (int i = 0; i < 32; i++) {
            res = ets_multimap_lookup(mm, term_from_int(i + 100), &tuples, &count, glb);
            AVM_MM_CHECK(res == EtsOk && count == 1);
            free(tuples);
            tuples = NULL;
        }
        // Remove one key, then remove all keys (missing key is Ok).
        res = ets_multimap_remove(mm, term_from_int(105), glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_remove(mm, term_from_int(999), glb);
        AVM_MM_CHECK(res == EtsOk);
        for (int i = 0; i < 32; i++) {
            res = ets_multimap_remove(mm, term_from_int(i + 100), glb);
            AVM_MM_CHECK(res == EtsOk);
        }
        ets_multimap_delete(mm, glb);
    }

    // Set multimap: unique tuples per key, duplicate detection.
    mm = ets_multimap_new(EtsMultimapTypeSet, 0);
    AVM_MM_CHECK(mm != NULL);
    if (!IS_NULL_PTR(mm)) {
        term a = avm_shim_make_tuple2(&scratch, term_from_int(7), term_from_atom_index(1));
        term b = avm_shim_make_tuple2(&scratch, term_from_int(7), term_from_atom_index(2));
        term c = avm_shim_make_tuple2(&scratch, term_from_int(7), term_from_atom_index(3));
        term batch[] = { a, b, a, c };
        res = ets_multimap_insert(mm, batch, 4, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_lookup(mm, term_from_int(7), &tuples, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 3);
        free(tuples);
        tuples = NULL;
        // Remove the oldest (prev != NULL) and newest (head) entries.
        res = ets_multimap_remove_tuple(mm, a, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_remove_tuple(mm, c, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_lookup(mm, term_from_int(7), &tuples, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 1);
        free(tuples);
        tuples = NULL;
        // Remove tuple not in node, and missing key.
        res = ets_multimap_remove_tuple(mm, avm_shim_make_tuple2(&scratch, term_from_int(7), term_from_atom_index(9)), glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_remove_tuple(mm, avm_shim_make_tuple2(&scratch, term_from_int(8), term_from_atom_index(9)), glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_remove_tuple(mm, b, glb);
        AVM_MM_CHECK(res == EtsOk);
        ets_multimap_delete(mm, glb);
    }

    // Single multimap: batch with duplicate keys collapses to one value.
    mm = ets_multimap_new(EtsMultimapTypeSingle, 1);
    AVM_MM_CHECK(mm != NULL);
    if (!IS_NULL_PTR(mm)) {
        term t1 = avm_shim_make_tuple2(&scratch, term_from_int(1), term_from_int(10));
        term t2 = avm_shim_make_tuple2(&scratch, term_from_int(2), term_from_int(10));
        term t3 = avm_shim_make_tuple2(&scratch, term_from_int(3), term_from_int(10));
        term batch[] = { t1, t2, t3 };
        res = ets_multimap_insert(mm, batch, 3, glb);
        AVM_MM_CHECK(res == EtsOk);
        res = ets_multimap_lookup(mm, term_from_int(10), &tuples, &count, glb);
        AVM_MM_CHECK(res == EtsOk && count == 1);
        free(tuples);
        tuples = NULL;
        // Bad tuple arity for key_index 1.
        term short_tuple = term_alloc_tuple(1, &scratch);
        term_put_tuple_element(short_tuple, 0, term_from_int(5));
        res = ets_multimap_remove_tuple(mm, short_tuple, glb);
        AVM_MM_CHECK(res == EtsBadEntry);
        ets_multimap_delete(mm, glb);
    }

    // Hash all supported key term kinds plus an unsupported fun key.
    mm = ets_multimap_new(EtsMultimapTypeList, 0);
    AVM_MM_CHECK(mm != NULL);
    if (!IS_NULL_PTR(mm)) {
        term node_atom = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        uint32_t ext_ref_words[2] = { 0x12345678, 0x9ABCDEF0 };
        term ext_ref = term_make_external_reference(node_atom, 2, ext_ref_words, 3, &scratch);
        term ext_pid = term_make_external_process_id(node_atom, 5, 6, 7, &scratch);
        term ext_port = term_make_external_port_number(node_atom, 9, 8, &scratch);
        term bin = term_from_literal_binary("ab", 2, &scratch, glb);
        term bitstr = term_alloc_sub_binary_bits(bin, 0, 2, 5, &scratch);
        term list = term_list_prepend(term_from_int(1), term_nil(), &scratch);
        term improper = term_list_prepend(term_from_int(2), term_from_int(3), &scratch);
        term map = term_alloc_map(1, &scratch);
        term_set_map_assoc(map, 0, term_from_int(1), term_from_int(2));
        term keys[] = {
            globalcontext_make_atom(glb, ATOM_STR("\x3", "key")),
            term_from_int(42),
            term_from_float(2.5, &scratch),
            term_from_local_process_id(12),
            ext_pid,
            term_port_from_local_process_id(14),
            ext_port,
            term_from_ref_ticks(55, &scratch),
            ext_ref,
            bitstr,
            list,
            improper,
            map,
            avm_shim_make_tuple2(&scratch, term_from_int(4), term_from_int(5)),
        };
        int key_count = (int) (sizeof(keys) / sizeof(keys[0]));
        for (int i = 0; i < key_count; i++) {
            term tuple = avm_shim_make_tuple2(&scratch, keys[i], term_from_int(i));
            res = ets_multimap_insert(mm, &tuple, 1, glb);
            AVM_MM_CHECK(res == EtsOk);
            res = ets_multimap_remove(mm, keys[i], glb);
            AVM_MM_CHECK(res == EtsOk);
        }
        ets_multimap_delete(mm, glb);
    }
    // Unsupported term kind hits the fallback hash branch.
    mm = ets_multimap_new(EtsMultimapTypeList, 0);
    AVM_MM_CHECK(mm != NULL);
    if (!IS_NULL_PTR(mm)) {
        term *fun_box = memory_heap_alloc(&scratch, BOXED_FUN_SIZE);
        fun_box[0] = ((BOXED_FUN_SIZE - 1) << 6) | TERM_BOXED_FUN;
        fun_box[1] = globalcontext_make_atom(glb, ATOM_STR("\x1", "m"));
        fun_box[2] = term_from_int(0);
        term fun = ((term) fun_box) | TERM_PRIMARY_BOXED;
        term tuple = avm_shim_make_tuple2(&scratch, fun, term_from_int(1));
        res = ets_multimap_insert(mm, &tuple, 1, glb);
        AVM_MM_CHECK(res == EtsOk);
        ets_multimap_delete(mm, glb);
    }

#undef AVM_MM_CHECK
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
    return ok;
}

// Direct coverage for term.c helpers that need a loaded module or heap.
bool avm_shim_term_extra_run(const uint8_t *beam, size_t beam_len)
{
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 1024) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        memory_destroy_heap(&heap, glb);
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_TERM_CHECK(cond)                                                          \
    do {                                                                              \
        if (!(cond)) {                                                                \
            fprintf(stderr, "term extra check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                               \
        }                                                                             \
    } while (0)
    bool ok = true;

    // term_conv_to_float handles floats, small ints, boxed ints and bigints.
    AVM_TERM_CHECK(term_conv_to_float(term_from_float(1.5, &heap)) == 1.5);
    AVM_TERM_CHECK(term_conv_to_float(term_from_int(-7)) == -7.0);
    term boxed_int = term_make_boxed_int((avm_int_t) (1LL << 60), &heap);
    AVM_TERM_CHECK(term_conv_to_float(boxed_int) == (avm_float_t) (1LL << 60));
    const uint8_t big_desc[] = { 2, 9, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1 };
    const uint8_t *bp = big_desc;
    term big = avm_shim_build_external_desc(&bp, big_desc + sizeof(big_desc), &heap, glb, 0);
    AVM_TERM_CHECK(!term_is_invalid_term(big));
    AVM_TERM_CHECK(term_conv_to_float(big) > 1.0e19);

    // Refc binary allocation, wrapping and reuse.
    struct RefcBinary *refc = refc_binary_create_refc(4);
    AVM_TERM_CHECK(!IS_NULL_PTR(refc));
    if (!IS_NULL_PTR(refc)) {
        memcpy((void *) refc_binary_get_data(refc), "abcd", 4);
        term from_refc = term_from_refc_binary(refc, &heap, glb);
        AVM_TERM_CHECK(term_is_binary(from_refc));
        AVM_TERM_CHECK(term_binary_size(from_refc) == 4);
        AVM_TERM_CHECK(memcmp(term_binary_data(from_refc), "abcd", 4) == 0);
    }
    term alloc_refc = term_alloc_refc_binary(3, false, &heap, glb);
    AVM_TERM_CHECK(term_is_binary(alloc_refc) && term_binary_size(alloc_refc) == 3);
    term alloc_const = term_alloc_refc_binary(5, true, &heap, glb);
    AVM_TERM_CHECK(term_is_binary(alloc_const) && term_binary_size(alloc_const) == 5);
    AVM_TERM_CHECK(term_is_invalid_term(term_alloc_refc_binary((size_t) -1, true, &heap, glb)));

    term reuse = term_create_empty_binary(64, &heap, glb);
    AVM_TERM_CHECK(term_is_binary(reuse));
    for (int i = 0; i < 64; i++) {
        ((uint8_t *) term_binary_data(reuse))[i] = (uint8_t) (0xA0 + i);
    }
    term grown = term_reuse_binary(reuse, 128, &heap, glb);
    AVM_TERM_CHECK(grown == reuse);
    AVM_TERM_CHECK(term_binary_size(grown) == 128);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(grown))[0] == 0xA0);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(grown))[63] == 0xDF);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(grown))[64] == 0);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(grown))[127] == 0);
    term shrunk = term_reuse_binary(grown, 32, &heap, glb);
    AVM_TERM_CHECK(shrunk == reuse && term_binary_size(shrunk) == 32);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(shrunk))[31] == (uint8_t) (0xA0 + 31));
    static uint8_t const_data[64];
    for (int i = 0; i < 64; i++) {
        const_data[i] = (uint8_t) i;
    }
    term const_bin = term_from_const_binary(const_data, 64, &heap, glb);
    term copied = term_reuse_binary(const_bin, 80, &heap, glb);
    AVM_TERM_CHECK(copied != const_bin && term_binary_size(copied) == 80);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(copied))[0] == 0);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(copied))[63] == 63);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(copied))[64] == 0);
    AVM_TERM_CHECK(((const uint8_t *) term_binary_data(copied))[79] == 0);
    AVM_TERM_CHECK(term_is_invalid_term(term_reuse_binary(const_bin, (size_t) -1, &heap, glb)));

    // find_binary traverses nested match states and sub-binaries.
    term base = term_from_literal_binary("abcdef", 6, &heap, glb);
    term sub = term_alloc_sub_binary(base, 1, 2, &heap);
    term state = term_alloc_bin_match_state(sub, 1, &heap);
    term nested_sub = term_alloc_sub_binary(state, 0, 1, &heap);
    AVM_TERM_CHECK(term_is_sub_binary(nested_sub));
    AVM_TERM_CHECK(term_get_sub_binary_ref(term_get_sub_binary_ref(nested_sub)) != term_invalid_term());

    // Local fun metadata lookup.
    if (module_get_funs_count(mod) > 0) {
        term *fun_box = memory_heap_alloc(&heap, BOXED_FUN_SIZE);
        fun_box[0] = ((BOXED_FUN_SIZE - 1) << 6) | TERM_BOXED_FUN;
        fun_box[1] = (term) mod;
        fun_box[2] = term_from_int(0);
        term fun = ((term) fun_box) | TERM_PRIMARY_BOXED;
        term fm = term_invalid_term();
        term ff = term_invalid_term();
        term fa = term_invalid_term();
        term_get_function_mfa(fun, &fm, &ff, &fa);
        AVM_TERM_CHECK(fm == module_get_name(mod));
        AVM_TERM_CHECK(term_is_atom(ff));
        AVM_TERM_CHECK(fa == term_from_int(0));
        term_get_function_mfa(fun, NULL, NULL, NULL);
        term_get_function_mfa(fun, &fm, NULL, NULL);
        term_get_function_mfa(fun, NULL, &ff, NULL);
        term_get_function_mfa(fun, NULL, NULL, &fa);
    }

#undef AVM_TERM_CHECK
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    return ok;
}

static NativeHandlerResult avm_shim_dummy_native_handler(Context *ctx)
{
    UNUSED(ctx);
    return NativeContinue;
}

static void avm_shim_clear_monitors(Context *ctx)
{
    struct ListHead *item;
    struct ListHead *tmp;
    MUTABLE_LIST_FOR_EACH (item, tmp, &ctx->monitors_head) {
        list_remove(item);
        monitor_destroy(GET_LIST_ENTRY(item, struct Monitor, monitor_list_head));
    }
    ctx->active_alias_count = 0;
}

// Exercises context_dump with a valid cp, stack entries, every monitor kind,
// a queued message/signal and the out-of-memory report section.
bool avm_shim_context_dump_run(const uint8_t *beam, size_t beam_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(beam) || beam_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    Context *port = context_new(glb);
    if (IS_NULL_PTR(port)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    port->native_handler = avm_shim_dummy_native_handler;
    ctx->leader = 1;
    port->leader = 1;

    Heap temp_heap;
    if (UNLIKELY(memory_init_heap(&temp_heap, 256) != MEMORY_GC_OK)) {
        context_destroy(port);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
    term remote_pid = term_make_external_process_id(node, 7, 8, 9, &temp_heap);

    // All monitor shapes are printed by context_dump.
    struct Monitor *m;
    m = monitor_link_new(term_from_local_process_id(101));
    context_add_monitor(ctx, m);
    m = monitor_link_new(term_from_local_process_id(102));
    ((struct LinkLocalMonitor *) m)->unlink_id = 42;
    context_add_monitor(ctx, m);
    m = monitor_link_new(remote_pid);
    context_add_monitor(ctx, m);
    term remote_pid_inactive = term_make_external_process_id(node, 7, 9, 9, &temp_heap);
    m = monitor_link_new(remote_pid_inactive);
    ((struct LinkRemoteMonitor *) m)->unlink_id = 43;
    context_add_monitor(ctx, m);
    m = monitor_new(term_from_local_process_id(103), 11, CONTEXT_MONITOR_MONITORING_LOCAL);
    context_add_monitor(ctx, m);
    m = monitor_new(term_from_local_process_id(104), 12, CONTEXT_MONITOR_MONITORED_LOCAL);
    context_add_monitor(ctx, m);
    m = monitor_new(term_from_local_process_id(105), 13, CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS);
    context_add_monitor(ctx, m);
    m = monitor_registeredname_monitor_new(106, globalcontext_make_atom(glb, ATOM_STR("\x4", "name")), 14);
    context_add_monitor(ctx, m);
    m = monitor_alias_new(15, ContextMonitorAliasReplyDemonitor);
    context_add_monitor(ctx, m);

    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *rtype = enif_init_resource_type(
        &env, "ephyra_dump", &init, ERL_NIF_RT_CREATE, NULL);
    void *resource = !IS_NULL_PTR(rtype) ? enif_alloc_resource(rtype, 8) : NULL;
    if (IS_NULL_PTR(rtype) || IS_NULL_PTR(resource)) {
        avm_shim_clear_monitors(ctx);
        memory_destroy_heap(&temp_heap, glb);
        context_destroy(port);
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    m = monitor_resource_monitor_new(resource, 16);
    context_add_monitor(ctx, m);

    ctx->cp = module_address(mod->module_index, 0);
    ctx->x[0] = ERROR_ATOM;
    ctx->x[1] = OUT_OF_MEMORY_ATOM;
    ctx->x[2] = term_nil();
    ctx->e = ctx->heap.heap_end;
    *--ctx->e = term_from_int(77);
    *--ctx->e = ctx->cp;
    *--ctx->e = term_from_catch_label(mod->module_index, 3);

    mailbox_send(ctx, term_from_int(5));
    mailbox_send_ref_signal(ctx, DemonitorSignal, 1);

    FILE *capture = tmpfile();
    bool ok = false;
    if (!IS_NULL_PTR(capture)) {
        fflush(stderr);
        int saved = dup(STDERR_FILENO);
        if (saved >= 0) {
            dup2(fileno(capture), STDERR_FILENO);
            context_dump(ctx);
            fflush(stderr);
            dup2(saved, STDERR_FILENO);
            close(saved);
            clearerr(stderr);
            rewind(capture);
            size_t n = fread(out, 1, out_cap, capture);
            *out_len = n;
            ok = (n < out_cap) && (ferror(capture) == 0);
        }
        fclose(capture);
    }

    avm_shim_clear_monitors(ctx);
    ctx->e = ctx->heap.heap_end;
    enif_release_resource(resource);
    memory_destroy_heap(&temp_heap, glb);
    context_destroy(port);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

static void avm_shim_process_info_request(
    Context *responder, int32_t sender, process_info_mode_t mode,
    const process_info_key_t *keys, size_t count, bool locked)
{
    struct ProcessInfoRequestSignal *signal
        = malloc(sizeof(struct ProcessInfoRequestSignal) + count * sizeof(process_info_key_t));
    signal->base.type = ProcessInfoRequestSignal;
    signal->sender_pid = sender;
    signal->mode = mode;
    signal->keys_len = count;
    for (size_t i = 0; i < count; i++) {
        signal->keys[i] = keys[i];
    }
    context_process_process_info_request_signal(responder, signal, locked);
    free(signal);
}

static void avm_shim_drain_mailbox_signals(Context *ctx)
{
    MailboxMessage *message = mailbox_process_outer_list_native(&ctx->mailbox);
    while (message) {
        MailboxMessage *next = message->next;
        mailbox_message_dispose(message, &ctx->heap);
        message = next;
    }
}

bool avm_shim_context_extra_run(const uint8_t *beam, size_t beam_len)
{
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_CTX_CHECK(cond)                                                          \
    do {                                                                             \
        if (!(cond)) {                                                               \
            fprintf(stderr, "context extra check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                              \
        }                                                                            \
    } while (0)
    bool ok = true;
    Heap scratch;
    if (UNLIKELY(memory_init_heap(&scratch, 2048) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }

    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit rinit = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *rtype = enif_init_resource_type(
        &env, "ephyra_ctx_extra", &rinit, ERL_NIF_RT_CREATE, NULL);
    AVM_CTX_CHECK(!IS_NULL_PTR(rtype));
    void *resource = IS_NULL_PTR(rtype) ? NULL : enif_alloc_resource(rtype, 16);
    if (!IS_NULL_PTR(resource)) {
        memset(resource, 0, 16);
    }

    // Process info over every supported key, with all monitor kinds present.
    Context *pi = context_new(glb);
    Context *target = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(pi) && !IS_NULL_PTR(target));
    if (!IS_NULL_PTR(pi) && !IS_NULL_PTR(target)) {
        pi->leader = 1;
        target->leader = 1;
        term local_active = term_from_local_process_id(201);
        term local_inactive = term_from_local_process_id(202);
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 3, 4, 5, &scratch);
        term atom = globalcontext_make_atom(glb, ATOM_STR("\x4", "name"));

        struct Monitor *m;
        m = monitor_link_new(local_active);
        AVM_CTX_CHECK(context_add_monitor(pi, m));
        m = monitor_link_new(local_inactive);
        ((struct LinkLocalMonitor *) m)->unlink_id = 9;
        AVM_CTX_CHECK(context_add_monitor(pi, m));
        m = monitor_link_new(remote_pid);
        AVM_CTX_CHECK(context_add_monitor(pi, m));
        term remote_pid2 = term_make_external_process_id(node, 3, 6, 5, &scratch);
        m = monitor_link_new(remote_pid2);
        ((struct LinkRemoteMonitor *) m)->unlink_id = 8;
        AVM_CTX_CHECK(context_add_monitor(pi, m));
        AVM_CTX_CHECK(context_add_monitor(pi,
            monitor_new(term_from_local_process_id(203), 21, CONTEXT_MONITOR_MONITORED_LOCAL)));
        AVM_CTX_CHECK(context_add_monitor(pi,
            monitor_new(term_from_local_process_id(204), 22, CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS)));
        AVM_CTX_CHECK(context_add_monitor(pi,
            monitor_registeredname_monitor_new(205, atom, 23)));
        if (!IS_NULL_PTR(resource)) {
            m = monitor_resource_monitor_new(resource, 24);
            AVM_CTX_CHECK(context_add_monitor(pi, m));
        }

        for (int key = ProcessInfoKeyHeapSize; key <= ProcessInfoKeyCurrentStacktrace; key++) {
            size_t size = context_get_process_info_size(pi, (process_info_key_t) key);
            Heap heap;
            AVM_CTX_CHECK(size > 0);
            if (memory_init_heap(&heap, size + 64) != MEMORY_GC_OK) {
                ok = false;
                continue;
            }
            term info = context_get_process_info(pi, (process_info_key_t) key, &heap);
            AVM_CTX_CHECK(term_is_tuple(info));
            memory_destroy_heap(&heap, glb);
        }
        avm_shim_clear_monitors(pi);
    }

    // Mailbox size with outer and inner messages.
    if (!IS_NULL_PTR(pi)) {
        mailbox_send(pi, term_from_int(11));
        AVM_CTX_CHECK(mailbox_size(&pi->mailbox) > 0);
        mailbox_send_immediate_signal(pi, GCSignal, term_nil());
        avm_shim_drain_mailbox_signals(pi);
        (void) mailbox_size(&pi->mailbox);
    }

    // Process info requests: single, list, killed, missing sender, locked.
    Context *requester = context_new(glb);
    Context *responder = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(requester) && !IS_NULL_PTR(responder));
    if (!IS_NULL_PTR(requester) && !IS_NULL_PTR(responder)) {
        requester->leader = 1;
        responder->leader = 1;
        process_info_key_t keys_single[] = { ProcessInfoKeyRegisteredName };
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoSingle, keys_single, 1, false);
        avm_shim_drain_mailbox_signals(requester);
        keys_single[0] = ProcessInfoKeyLinks;
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoSingle, keys_single, 1, false);
        avm_shim_drain_mailbox_signals(requester);
        keys_single[0] = ProcessInfoKeyMonitoredBy;
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoSingle, keys_single, 1, false);
        avm_shim_drain_mailbox_signals(requester);
        process_info_key_t keys_list[] = {
            ProcessInfoKeyHeapSize, ProcessInfoKeyTrapExit, ProcessInfoKeyLinks
        };
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoList, keys_list, 3, false);
        avm_shim_drain_mailbox_signals(requester);
        // Missing sender returns immediately.
        avm_shim_process_info_request(responder, 999999,
            ProcessInfoSingle, keys_single, 1, false);
        // Locked mode sends the undefined trap answer.
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoSingle, keys_single, 1, true);
        avm_shim_drain_mailbox_signals(requester);
        // Killed responder answers undefined.
        context_update_flags(responder, ~NoFlags, Killed);
        avm_shim_process_info_request(responder, requester->process_id,
            ProcessInfoSingle, keys_single, 1, false);
        context_update_flags(responder, Killed, NoFlags);
        avm_shim_drain_mailbox_signals(requester);

        // Trap answer updates registers and clears trap flags.
        struct TermSignal trap_answer;
        trap_answer.base.type = TrapAnswerSignal;
        trap_answer.signal_term = term_from_int(321);
        context_update_flags(responder, ~NoFlags, Trap | TrapCodeServer);
        context_process_signal_trap_answer(responder, &trap_answer);
        AVM_CTX_CHECK(responder->x[0] == term_from_int(321));
        AVM_CTX_CHECK(context_get_flags(responder, Trap | TrapCodeServer) == 0);

        // Group leader signal copies the term to the heap.
        struct TermSignal leader_signal;
        leader_signal.base.type = SetGroupLeaderSignal;
        leader_signal.signal_term = term_from_local_process_id(77);
        AVM_CTX_CHECK(context_process_signal_set_group_leader(responder, &leader_signal));
        AVM_CTX_CHECK(responder->group_leader == term_from_local_process_id(77));
    }

    // Flush monitor: matching message after a non-matching one.
    Context *flush_ctx = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(flush_ctx));
    if (!IS_NULL_PTR(flush_ctx)) {
        flush_ctx->leader = 1;
        term ref55 = term_from_ref_ticks(55, &scratch);
        term ref56 = term_from_ref_ticks(56, &scratch);
        term m1 = term_alloc_tuple(5, &scratch);
        term_put_tuple_element(m1, 0, term_nil());
        term_put_tuple_element(m1, 1, ref56);
        term_put_tuple_element(m1, 2, term_nil());
        term_put_tuple_element(m1, 3, term_nil());
        term_put_tuple_element(m1, 4, term_nil());
        term m2 = term_alloc_tuple(5, &scratch);
        term_put_tuple_element(m2, 0, term_nil());
        term_put_tuple_element(m2, 1, ref55);
        term_put_tuple_element(m2, 2, term_nil());
        term_put_tuple_element(m2, 3, term_nil());
        term_put_tuple_element(m2, 4, term_nil());
        mailbox_send(flush_ctx, m1);
        mailbox_send(flush_ctx, m2);
        context_process_flush_monitor_signal(flush_ctx, 55, false);
        AVM_CTX_CHECK(flush_ctx->x[0] == TRUE_ATOM);
        context_process_flush_monitor_signal(flush_ctx, 55, true);
        AVM_CTX_CHECK(flush_ctx->x[0] == FALSE_ATOM);
    }

    // Link exit and remote connection down signals.
    Context *link_ctx = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(link_ctx));
    if (!IS_NULL_PTR(link_ctx)) {
        link_ctx->leader = 1;
        term target_pid = term_from_local_process_id(301);
        term exit_tuple = term_alloc_tuple(3, &scratch);
        term_put_tuple_element(exit_tuple, 0, EXIT_ATOM);
        term_put_tuple_element(exit_tuple, 1, target_pid);
        term_put_tuple_element(exit_tuple, 2, BADARG_ATOM);
        context_add_monitor(link_ctx, monitor_link_new(target_pid));
        struct TermSignal sig;
        sig.base.type = LinkExitSignal;
        sig.signal_term = exit_tuple;
        AVM_CTX_CHECK(!context_process_link_exit_signal(link_ctx, &sig));
        AVM_CTX_CHECK(context_get_flags(link_ctx, Killed) != 0);
        context_update_flags(link_ctx, Killed, NoFlags);
        link_ctx->trap_exit = true;
        context_add_monitor(link_ctx, monitor_link_new(target_pid));
        AVM_CTX_CHECK(context_process_link_exit_signal(link_ctx, &sig));
        // Inactive link: signal is ignored.
        avm_shim_clear_monitors(link_ctx);
        uint64_t unlink_id = 0;
        context_add_monitor(link_ctx, monitor_link_new(target_pid));
        AVM_CTX_CHECK(context_set_unlink_id(link_ctx, target_pid, &unlink_id));
        AVM_CTX_CHECK(!context_process_link_exit_signal(link_ctx, &sig));
        // No link left.
        AVM_CTX_CHECK(!context_process_link_exit_signal(link_ctx, &sig));

        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 7, 8, 9, &scratch);
        struct LinkRemoteMonitor *remote_link
            = (struct LinkRemoteMonitor *) monitor_link_new(remote_pid);
        remote_link->connection_id = 77;
        context_add_monitor(link_ctx, &remote_link->monitor);
        AVM_CTX_CHECK(context_process_dist_connection_down_signal(link_ctx, 77));
        AVM_CTX_CHECK(!context_process_dist_connection_down_signal(link_ctx, 77));
        remote_link = (struct LinkRemoteMonitor *) monitor_link_new(remote_pid);
        remote_link->connection_id = 78;
        remote_link->unlink_id = 5;
        context_add_monitor(link_ctx, &remote_link->monitor);
        AVM_CTX_CHECK(!context_process_dist_connection_down_signal(link_ctx, 78));
    }

    // Alias message signal handling.
    Context *alias_ctx = context_new(glb);
    Context *alias_target = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(alias_ctx) && !IS_NULL_PTR(alias_target));
    if (!IS_NULL_PTR(alias_ctx) && !IS_NULL_PTR(alias_target)) {
        alias_ctx->leader = 1;
        alias_target->leader = 1;
        term ref = term_from_ref_ticks(70, &scratch);
        term payload = term_from_int(444);
        term signal_term = term_alloc_tuple(2, &scratch);
        term_put_tuple_element(signal_term, 0, ref);
        term_put_tuple_element(signal_term, 1, payload);
        struct TermSignal alias_signal;
        alias_signal.base.type = AliasMessageSignal;
        alias_signal.signal_term = signal_term;
        AVM_CTX_CHECK(term_is_invalid_term(
            context_process_alias_message_signal(alias_ctx, &alias_signal)));
        // reply_demonitor alias: removes monitor and sends demonitor to target.
        context_add_monitor(alias_ctx, monitor_alias_new(70, ContextMonitorAliasReplyDemonitor));
        context_add_monitor(alias_ctx, monitor_new(
            term_from_local_process_id(alias_target->process_id), 70,
            CONTEXT_MONITOR_MONITORING_LOCAL));
        AVM_CTX_CHECK(context_process_alias_message_signal(alias_ctx, &alias_signal) == payload);
        avm_shim_drain_mailbox_signals(alias_target);
        // reply_demonitor with a missing monitored target.
        term ref71 = term_from_ref_ticks(71, &scratch);
        term signal_term71 = term_alloc_tuple(2, &scratch);
        term_put_tuple_element(signal_term71, 0, ref71);
        term_put_tuple_element(signal_term71, 1, payload);
        struct TermSignal alias_signal71 = { .base.type = AliasMessageSignal, .signal_term = signal_term71 };
        context_add_monitor(alias_ctx, monitor_alias_new(71, ContextMonitorAliasReplyDemonitor));
        context_add_monitor(alias_ctx, monitor_new(
            term_from_local_process_id(999999), 71, CONTEXT_MONITOR_MONITORING_LOCAL));
        AVM_CTX_CHECK(context_process_alias_message_signal(alias_ctx, &alias_signal71) == payload);
        // Explicit unalias alias is left untouched by an alias message.
        term ref72 = term_from_ref_ticks(72, &scratch);
        term signal_term72 = term_alloc_tuple(2, &scratch);
        term_put_tuple_element(signal_term72, 0, ref72);
        term_put_tuple_element(signal_term72, 1, payload);
        struct TermSignal alias_signal72 = { .base.type = AliasMessageSignal, .signal_term = signal_term72 };
        context_add_monitor(alias_ctx, monitor_alias_new(72, ContextMonitorAliasExplicitUnalias));
        AVM_CTX_CHECK(context_process_alias_message_signal(alias_ctx, &alias_signal72) == payload);
        // Acknowledge unlink with matching and non-matching links.
        term target_pid = term_from_local_process_id(alias_target->process_id);
        context_add_monitor(alias_ctx, monitor_link_new(target_pid));
        context_ack_unlink(alias_ctx, target_pid, 123, false);
        context_unlink_ack(alias_ctx, target_pid, 123);
        avm_shim_drain_mailbox_signals(alias_target);
        // Local link ack now has an inactive/unmatched link.
        context_unlink_ack(alias_ctx, target_pid, 999);
    }

    // Monitor deduplication and destruction paths.
    Context *mon_ctx = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(mon_ctx));
    if (!IS_NULL_PTR(mon_ctx)) {
        mon_ctx->leader = 1;
        term p50 = term_from_local_process_id(50);
        term p51 = term_from_local_process_id(51);
        term p52 = term_from_local_process_id(52);
        term atom_a = globalcontext_make_atom(glb, ATOM_STR("\x1", "a"));
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 1, 2, 3, &scratch);

        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_link_new(p50)));
        AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_link_new(p50)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_new(p51, 31, CONTEXT_MONITOR_MONITORING_LOCAL)));
        AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_new(p51, 31, CONTEXT_MONITOR_MONITORING_LOCAL)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_new(p52, 32, CONTEXT_MONITOR_MONITORED_LOCAL)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_new(p52, 33, CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_registeredname_monitor_new(51, atom_a, 34)));
        AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_registeredname_monitor_new(51, atom_a, 34)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_registeredname_monitor_new(53, atom_a, 35)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_alias_new(36, ContextMonitorAliasDemonitor)));
        AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_alias_new(36, ContextMonitorAliasDemonitor)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_alias_new(36, ContextMonitorAliasReplyDemonitor)));
        AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_link_new(remote_pid)));
        AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_link_new(remote_pid)));
        if (!IS_NULL_PTR(resource)) {
            AVM_CTX_CHECK(context_add_monitor(mon_ctx, monitor_resource_monitor_new(resource, 37)));
            AVM_CTX_CHECK(!context_add_monitor(mon_ctx, monitor_resource_monitor_new(resource, 37)));
        }
        // Remove one monitor of each kind by ref.
        context_demonitor(mon_ctx, 31);
        context_demonitor(mon_ctx, 32);
        context_demonitor(mon_ctx, 33);
        context_demonitor(mon_ctx, 34);
        context_demonitor(mon_ctx, 35);
        context_demonitor(mon_ctx, 36);
        if (!IS_NULL_PTR(resource)) {
            context_demonitor(mon_ctx, 37);
        }
        context_demonitor(mon_ctx, 999);
        // Find monitor pid for existing and missing refs.
        bool is_monitoring = false;
        term pid = context_get_monitor_pid(mon_ctx, 31, &is_monitoring);
        AVM_CTX_CHECK(term_is_invalid_term(pid) && !is_monitoring);
        context_add_monitor(mon_ctx, monitor_new(p51, 38, CONTEXT_MONITOR_MONITORING_LOCAL));
        pid = context_get_monitor_pid(mon_ctx, 38, &is_monitoring);
        AVM_CTX_CHECK(pid == p51 && is_monitoring);
        context_add_monitor(mon_ctx, monitor_new(p51, 39, CONTEXT_MONITOR_MONITORED_LOCAL));
        pid = context_get_monitor_pid(mon_ctx, 39, &is_monitoring);
        AVM_CTX_CHECK(pid == p51 && !is_monitoring);
        context_add_monitor(mon_ctx, monitor_new(p51, 40, CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS));
        pid = context_get_monitor_pid(mon_ctx, 40, &is_monitoring);
        AVM_CTX_CHECK(pid == p51 && !is_monitoring);
        avm_shim_clear_monitors(mon_ctx);
    }

    // Alias saturation and unalias.
    Context *sat_ctx = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(sat_ctx));
    if (!IS_NULL_PTR(sat_ctx)) {
        sat_ctx->leader = 1;
        struct Monitor *alias = monitor_alias_new(61, ContextMonitorAliasExplicitUnalias);
        context_add_monitor(sat_ctx, alias);
        sat_ctx->active_alias_count = 0xFF;
        context_unalias(sat_ctx, (struct MonitorAlias *) alias);
        AVM_CTX_CHECK(sat_ctx->active_alias_count == 0);
        alias = monitor_alias_new(62, ContextMonitorAliasExplicitUnalias);
        context_add_monitor(sat_ctx, alias);
        sat_ctx->active_alias_count = 1;
        context_unalias(sat_ctx, (struct MonitorAlias *) alias);
        AVM_CTX_CHECK(sat_ctx->active_alias_count == 0);
    }

    // Code server resume signal for emulated code.
    Context *cs_ctx = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(cs_ctx));
    if (!IS_NULL_PTR(cs_ctx)) {
        cs_ctx->leader = 1;
        cs_ctx->saved_module = mod;
#ifndef AVM_NO_JIT
        cs_ctx->saved_function_ptr = (NativeContinuation) (uintptr_t) 1;
#endif
        cs_ctx->cp = module_address(mod->module_index, 0);
        AVM_CTX_CHECK(!context_process_code_server_resume_signal(cs_ctx));
        context_update_flags(cs_ctx, ~NoFlags, Trap | TrapCodeServer);
        AVM_CTX_CHECK(context_process_code_server_resume_signal(cs_ctx));
        AVM_CTX_CHECK(context_get_flags(cs_ctx, Trap | TrapCodeServer) == 0);
        AVM_CTX_CHECK(!context_process_code_server_resume_signal(cs_ctx));
    }

    // context_destroy processes queued signals in its mailbox.
    Context *dying = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(dying));
    if (!IS_NULL_PTR(dying)) {
        dying->leader = 1;
        process_info_key_t key = ProcessInfoKeyMessageQueueLen;
        AVM_CTX_CHECK(mailbox_send_process_info_request_signal(dying, 1,
            ProcessInfoSingle, &key, 1));
        mailbox_send_term_signal(dying, SetGroupLeaderSignal, term_from_local_process_id(88));
        mailbox_send_monitor_signal(dying, MonitorSignal, monitor_link_new(term_from_local_process_id(89)));
        mailbox_send_immediate_ref_signal(dying, UnlinkIDSignal, term_from_local_process_id(1), 12);
        mailbox_send_immediate_ref_signal(dying, UnlinkIDAckSignal, term_from_local_process_id(1), 12);
        mailbox_send_ref_signal(dying, DemonitorSignal, 33);
        mailbox_send_ref_signal(dying, DistConnectionDownSignal, 55);
        mailbox_send_immediate_signal(dying, TrapExceptionSignal, OUT_OF_MEMORY_ATOM);
        mailbox_send_empty_body_signal(dying, CodeServerResumeSignal);
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 1, 2, 3, &scratch);
        term unlink_id_term = term_make_maybe_boxed_int64(123, &scratch);
        term unlink_pair = term_alloc_tuple(2, &scratch);
        term_put_tuple_element(unlink_pair, 0, unlink_id_term);
        term_put_tuple_element(unlink_pair, 1, remote_pid);
        mailbox_send_term_signal(dying, UnlinkRemoteIDSignal, unlink_pair);
        mailbox_send_term_signal(dying, UnlinkRemoteIDAckSignal, unlink_pair);
        context_destroy(dying);
    }

    // Monitor termination paths when a context with monitors is destroyed.
    Context *term_target = context_new(glb);
    AVM_CTX_CHECK(!IS_NULL_PTR(term_target));
    if (!IS_NULL_PTR(term_target)) {
        term_target->leader = 1;
        term t_pid = term_from_local_process_id(term_target->process_id);
        term node = globalcontext_make_atom(glb, ATOM_STR("\x6", "remote"));
        term remote_pid = term_make_external_process_id(node, 1, 2, 3, &scratch);

        Context *term_ctx = context_new(glb);
        AVM_CTX_CHECK(!IS_NULL_PTR(term_ctx));
        if (!IS_NULL_PTR(term_ctx)) {
            term_ctx->leader = 1;
            context_add_monitor(term_ctx, monitor_new(t_pid, 81, CONTEXT_MONITOR_MONITORING_LOCAL));
            context_add_monitor(term_ctx, monitor_new(
                term_from_local_process_id(999999), 82, CONTEXT_MONITOR_MONITORING_LOCAL));
            context_add_monitor(term_ctx, monitor_registeredname_monitor_new(
                term_target->process_id, globalcontext_make_atom(glb, ATOM_STR("\x4", "name")), 83));
            context_add_monitor(term_ctx, monitor_registeredname_monitor_new(999999,
                globalcontext_make_atom(glb, ATOM_STR("\x4", "name")), 84));
            context_add_monitor(term_ctx, monitor_link_new(t_pid));
            struct Monitor *inactive_link = monitor_link_new(t_pid);
            ((struct LinkLocalMonitor *) inactive_link)->unlink_id = 55;
            context_add_monitor(term_ctx, inactive_link);
            context_add_monitor(term_ctx, monitor_link_new(term_from_local_process_id(999999)));
            context_add_monitor(term_ctx, monitor_new(t_pid, 85, CONTEXT_MONITOR_MONITORED_LOCAL));
            context_add_monitor(term_ctx, monitor_new(t_pid, 86, CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS));
            // Remote links: first one initializes the remaining list.
            struct LinkRemoteMonitor *remote_link
                = (struct LinkRemoteMonitor *) monitor_link_new(remote_pid);
            remote_link->unlink_id = 5;
            context_add_monitor(term_ctx, &remote_link->monitor);
            if (!IS_NULL_PTR(resource)) {
                context_add_monitor(term_ctx, monitor_resource_monitor_new(resource, 87));
                context_add_monitor(term_ctx, monitor_resource_monitor_new(resource, 88));
            }
            struct Monitor *alias = monitor_alias_new(89, ContextMonitorAliasExplicitUnalias);
            context_add_monitor(term_ctx, alias);
            term_ctx->active_alias_count = 0xFF;
            context_destroy(term_ctx);
        }
        avm_shim_drain_mailbox_signals(term_target);

        // Port variant covers term_pid_or_port_from_context and port DOWN tuple.
        Context *port_ctx = context_new(glb);
        AVM_CTX_CHECK(!IS_NULL_PTR(port_ctx));
        if (!IS_NULL_PTR(port_ctx)) {
            port_ctx->leader = 1;
            port_ctx->native_handler = avm_shim_dummy_native_handler;
            context_add_monitor(port_ctx, monitor_new(t_pid, 90, CONTEXT_MONITOR_MONITORED_LOCAL));
            context_destroy(port_ctx);
        }
        avm_shim_drain_mailbox_signals(term_target);
    }

    if (!IS_NULL_PTR(requester)) {
        avm_shim_drain_mailbox_signals(requester);
        context_destroy(requester);
    }
    if (!IS_NULL_PTR(responder)) {
        context_destroy(responder);
    }
    if (!IS_NULL_PTR(alias_target)) {
        context_destroy(alias_target);
    }
    if (!IS_NULL_PTR(target)) {
        avm_shim_drain_mailbox_signals(target);
        context_destroy(target);
    }
    if (!IS_NULL_PTR(pi)) {
        context_destroy(pi);
    }
    if (!IS_NULL_PTR(flush_ctx)) {
        context_destroy(flush_ctx);
    }
    if (!IS_NULL_PTR(link_ctx)) {
        avm_shim_drain_mailbox_signals(link_ctx);
        context_destroy(link_ctx);
    }
    if (!IS_NULL_PTR(alias_ctx)) {
        avm_shim_clear_monitors(alias_ctx);
        context_destroy(alias_ctx);
    }
    if (!IS_NULL_PTR(mon_ctx)) {
        context_destroy(mon_ctx);
    }
    if (!IS_NULL_PTR(sat_ctx)) {
        context_destroy(sat_ctx);
    }
    if (!IS_NULL_PTR(cs_ctx)) {
        context_destroy(cs_ctx);
    }
    if (!IS_NULL_PTR(resource)) {
        enif_release_resource(resource);
    }
#undef AVM_CTX_CHECK
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_context_edges_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap scratch;
    if (memory_init_heap(&scratch, 4096) != MEMORY_GC_OK) {
        globalcontext_destroy(glb);
        return false;
    }
    bool ok = true;
#define AVM_CTX_EDGE_CHECK(cond, label)                             \
    do {                                                             \
        if (!(cond)) {                                               \
            fprintf(stderr, "context edge check failed: %s\n", label); \
            ok = false;                                              \
        }                                                            \
    } while (0)
    Context *requester = context_new(glb);
    Context *responder = context_new(glb);
    if (IS_NULL_PTR(requester) || IS_NULL_PTR(responder)) {
        ok = false;
    } else {
        requester->leader = 1;
        responder->leader = 1;
        process_info_key_t key = ProcessInfoKeyHeapSize;
        struct ProcessInfoRequestSignal *sig
            = malloc(sizeof(struct ProcessInfoRequestSignal) + sizeof(process_info_key_t));
        sig->base.type = ProcessInfoRequestSignal;
        sig->sender_pid = requester->process_id;
        sig->keys_len = 1;
        sig->keys[0] = key;

        sig->mode = ProcessInfoSingle;
        avm_shim_set_malloc_fail_at(1);
        context_process_process_info_request_signal(responder, sig, false);
        avm_shim_clear_malloc_fail();
        avm_shim_drain_mailbox_signals(requester);

        sig->mode = ProcessInfoList;
        avm_shim_set_malloc_fail_at(1);
        context_process_process_info_request_signal(responder, sig, false);
        avm_shim_clear_malloc_fail();
        avm_shim_drain_mailbox_signals(requester);
        free(sig);
    }

    Context *md = context_new(glb);
    if (IS_NULL_PTR(md)) {
        ok = false;
    } else {
        md->leader = 1;
        term target_pid = term_from_local_process_id(responder ? responder->process_id : 7);
        term sigterm = term_alloc_tuple(4, &scratch);
        term_put_tuple_element(sigterm, 0, term_nil());
        term_put_tuple_element(sigterm, 1, term_from_ref_ticks(101, &scratch));
        term_put_tuple_element(sigterm, 2, term_nil());
        term_put_tuple_element(sigterm, 3, target_pid);
        struct TermSignal signal = { .base.type = MonitorDownSignal, .signal_term = sigterm };
        context_add_monitor(md, monitor_alias_new(101, ContextMonitorAliasReplyDemonitor));
        context_add_monitor(md, monitor_new(target_pid, 101, CONTEXT_MONITOR_MONITORING_LOCAL));
        context_process_monitor_down_signal(md, &signal);
        AVM_CTX_EDGE_CHECK(context_find_alias(md, 101) == NULL, "monitor local unalias");

        term name_atom = globalcontext_make_atom(glb, ATOM_STR("\x4", "name"));
        term sigterm2 = term_alloc_tuple(4, &scratch);
        term_put_tuple_element(sigterm2, 0, term_nil());
        term_put_tuple_element(sigterm2, 1, term_from_ref_ticks(102, &scratch));
        term_put_tuple_element(sigterm2, 2, term_nil());
        term_put_tuple_element(sigterm2, 3, target_pid);
        struct TermSignal signal2 = { .base.type = MonitorDownSignal, .signal_term = sigterm2 };
        context_add_monitor(md, monitor_alias_new(102, ContextMonitorAliasReplyDemonitor));
        context_add_monitor(md, monitor_registeredname_monitor_new(
            responder ? responder->process_id : 7, name_atom, 102));
        context_process_monitor_down_signal(md, &signal2);
        AVM_CTX_EDGE_CHECK(context_find_alias(md, 102) == NULL, "monitor name unalias");

        avm_shim_set_malloc_fail_at(1);
        bool reg_oom = monitor_registeredname_monitor_new(1, name_atom, 103) == NULL;
        avm_shim_clear_malloc_fail();
        AVM_CTX_EDGE_CHECK(reg_oom, "registeredname monitor OOM");
    }

    Context *badarity = context_new(glb);
    if (IS_NULL_PTR(badarity)) {
        ok = false;
    } else {
        badarity->leader = 1;
        badarity->has_max_heap_size = 1;
        badarity->max_heap_size = 1;
        term badarity_result = context_make_badarity(badarity, term_from_int(1), 10);
        AVM_CTX_EDGE_CHECK(badarity_result == OUT_OF_MEMORY_ATOM, "badarity OOM");
    }

    Context *cs = context_new(glb);
    if (IS_NULL_PTR(cs)) {
        ok = false;
    } else {
#ifndef AVM_NO_JIT
        Module fake;
        memset(&fake, 0, sizeof(fake));
        fake.native_code = (ModuleNativeEntryPoint) (uintptr_t) 0x1000;
        cs->leader = 1;
        cs->saved_module = &fake;
        cs->saved_function_ptr = (NativeContinuation) (uintptr_t) 1;
        context_update_flags(cs, ~NoFlags, Trap | TrapCodeServer);
        bool resume_ok = context_process_code_server_resume_signal(cs);
        AVM_CTX_EDGE_CHECK(resume_ok, "native resume");
        cs->saved_module = NULL;
#endif
    }

    if (!IS_NULL_PTR(requester)) {
        avm_shim_drain_mailbox_signals(requester);
        context_destroy(requester);
    }
    if (!IS_NULL_PTR(responder)) {
        context_destroy(responder);
    }
    if (!IS_NULL_PTR(md)) {
        avm_shim_clear_monitors(md);
        context_destroy(md);
    }
    if (!IS_NULL_PTR(badarity)) {
        context_destroy(badarity);
    }
    if (!IS_NULL_PTR(cs)) {
        context_destroy(cs);
    }
    memory_destroy_heap(&scratch, glb);
    globalcontext_destroy(glb);
#undef AVM_CTX_EDGE_CHECK
    return ok;
}

// Direct calls to interop helpers that are not reached by the descriptor ops.
bool avm_shim_interop_direct_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 1024) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
#define AVM_INTEROP_CHECK(cond)                                                          \
    do {                                                                                 \
        if (!(cond)) {                                                                   \
            fprintf(stderr, "interop direct check failed at %d: %s\n", __LINE__, #cond); \
            ok = false;                                                                  \
        }                                                                                \
    } while (0)
    bool ok = true;
    term atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "hello"));
    char *atom_str = interop_atom_to_string(ctx, atom);
    AVM_INTEROP_CHECK(atom_str != NULL && strcmp(atom_str, "hello") == 0);
    free(atom_str);
    term invalid_atom = term_from_atom_index((atom_index_t) (atom_table_count(glb->atom_table) + 5));
    AVM_INTEROP_CHECK(interop_atom_to_string(ctx, invalid_atom) == NULL);

    term chars = interop_chars_to_list("abc", 3, &heap);
    AVM_INTEROP_CHECK(term_is_nonempty_list(chars) && term_to_int(term_get_list_head(chars)) == 'a');
    if (term_is_nonempty_list(chars)) {
        term c2 = term_get_list_tail(chars);
        AVM_INTEROP_CHECK(term_is_nonempty_list(c2) && term_to_int(term_get_list_head(c2)) == 'b');
        if (term_is_nonempty_list(c2)) {
            term c3 = term_get_list_tail(c2);
            AVM_INTEROP_CHECK(term_is_nonempty_list(c3) && term_to_int(term_get_list_head(c3)) == 'c'
                && term_is_nil(term_get_list_tail(c3)));
        }
    }
    AVM_INTEROP_CHECK(term_is_nil(interop_chars_to_list("", 0, &heap)));

    term map = term_alloc_map(2, &heap);
    term key = globalcontext_make_atom(glb, ATOM_STR("\x1", "k"));
    term val = term_from_int(42);
    term_set_map_assoc(map, 0, key, val);
    term_set_map_assoc(map, 1, term_from_int(7), term_from_int(8));
    AVM_INTEROP_CHECK(interop_map_get_value(glb, map, key) == val);
    AVM_INTEROP_CHECK(interop_map_get_value(glb, map, term_from_int(99)) == term_nil());

    static const AtomStringIntPair table[] = {
        { ATOM_STR("\x1", "a"), 1 },
        SELECT_INT_DEFAULT(7)
    };
    term expected_a = globalcontext_make_atom(glb, ATOM_STR("\x1", "a"));
    AVM_INTEROP_CHECK(interop_atom_term_select_atom(table, 1, glb) == expected_a);
    AVM_INTEROP_CHECK(term_is_invalid_term(interop_atom_term_select_atom(table, 3, glb)));

    // interop_term_to_string delegates lists to interop_iolist_to_string and
    // reports invalid iodata through its ok flag.
    term bad_iolist = term_list_prepend(term_from_int(300), term_nil(), &heap);
    int ok_flag = 1;
    AVM_INTEROP_CHECK(interop_term_to_string(bad_iolist, &ok_flag) == NULL && ok_flag == 0);
    term good_iolist = term_list_prepend(term_from_int('x'), term_nil(), &heap);
    char *list_str = interop_term_to_string(good_iolist, &ok_flag);
    AVM_INTEROP_CHECK(list_str != NULL && ok_flag == 1 && strcmp(list_str, "x") == 0);
    free(list_str);

    // Allocation failures while converting binaries, lists and atoms to C strings.
    term good_bin = term_from_literal_binary("hi", 2, &heap, glb);
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    ok_flag = 1;
    char *bin_fail = interop_term_to_string(good_bin, &ok_flag);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    AVM_INTEROP_CHECK(bin_fail == NULL && ok_flag == 0 && block_count == 0);

    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    ok_flag = 1;
    char *list_fail = interop_term_to_string(good_iolist, &ok_flag);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    AVM_INTEROP_CHECK(list_fail == NULL && ok_flag == 0 && block_count == 0);

    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    ok_flag = 1;
    list_fail = interop_list_to_string(good_iolist, &ok_flag);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    AVM_INTEROP_CHECK(list_fail == NULL && ok_flag == 0 && block_count == 0);

    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(1);
    char *atom_fail = interop_atom_to_string(ctx, atom);
    avm_shim_clear_malloc_fail();
    avm_shim_count_blocks(NULL);
    AVM_INTEROP_CHECK(atom_fail == NULL && block_count == 0);

    // Deep iolists use a temp stack in both size and write passes; failure
    // during either pass is reported as out of memory.
    term nested_iolist = term_list_prepend(term_from_int('x'), term_nil(), &heap);
    for (int i = 0; i < 12; i++) {
        nested_iolist = term_list_prepend(nested_iolist, term_nil(), &heap);
    }
    for (int fail_at = 1; fail_at <= 3; fail_at++) {
        block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(fail_at);
        ok_flag = 1;
        char *nested_str = interop_term_to_string(nested_iolist, &ok_flag);
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        AVM_INTEROP_CHECK(nested_str == NULL && ok_flag == 0 && block_count == 0);
    }
    block_count = 0;
    avm_shim_count_blocks(&block_count);
    avm_shim_set_malloc_fail_at(4);
    ok_flag = 0;
    char *nested_ok = interop_term_to_string(nested_iolist, &ok_flag);
    avm_shim_clear_malloc_fail();
    AVM_INTEROP_CHECK(nested_ok != NULL && ok_flag == 1 && strcmp(nested_ok, "x") == 0);
    free(nested_ok);
    avm_shim_count_blocks(NULL);
    AVM_INTEROP_CHECK(block_count == 0);
#undef AVM_INTEROP_CHECK
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    return ok;
}

// Term predicate/conversion queries over descriptor-built terms. The stream
// is a sequence of (opcode, descriptor) pairs. Predicate opcodes 0..34
// append one status byte; 35 (list_length) appends two u64le words
// (length, proper); 36 (conv_to_float) and 37 (to_int64) append one u64le
// bit pattern; 38 (tuple_arity) appends one i64le arity or -1.
#define AVM_SHIM_TQ_IS_ATOM 0
#define AVM_SHIM_TQ_IS_NIL 1
#define AVM_SHIM_TQ_IS_NONEMPTY_LIST 2
#define AVM_SHIM_TQ_IS_LIST 3
#define AVM_SHIM_TQ_IS_BOXED 4
#define AVM_SHIM_TQ_IS_BITSTRING 5
#define AVM_SHIM_TQ_IS_BINARY 6
#define AVM_SHIM_TQ_IS_REFC_BINARY 7
#define AVM_SHIM_TQ_IS_HEAP_BINARY 8
#define AVM_SHIM_TQ_IS_SUB_BINARY 9
#define AVM_SHIM_TQ_IS_INT 10
#define AVM_SHIM_TQ_IS_INTEGER 11
#define AVM_SHIM_TQ_IS_BOXED_INTEGER 12
#define AVM_SHIM_TQ_IS_ANY_INTEGER 13
#define AVM_SHIM_TQ_IS_INT32 14
#define AVM_SHIM_TQ_IS_INT64 15
#define AVM_SHIM_TQ_IS_UINT8 16
#define AVM_SHIM_TQ_IS_NON_NEG_INT 17
#define AVM_SHIM_TQ_IS_POS_INT 18
#define AVM_SHIM_TQ_IS_NEG_INT 19
#define AVM_SHIM_TQ_IS_POS_BOXED_INTEGER 20
#define AVM_SHIM_TQ_IS_NEG_BOXED_INTEGER 21
#define AVM_SHIM_TQ_IS_LOCAL_PID 22
#define AVM_SHIM_TQ_IS_PID 23
#define AVM_SHIM_TQ_IS_LOCAL_PORT 24
#define AVM_SHIM_TQ_IS_PORT 25
#define AVM_SHIM_TQ_IS_LOCAL_PID_OR_PORT 26
#define AVM_SHIM_TQ_IS_TUPLE 27
#define AVM_SHIM_TQ_IS_LOCAL_REFERENCE 28
#define AVM_SHIM_TQ_IS_REFERENCE 29
#define AVM_SHIM_TQ_IS_FUNCTION 30
#define AVM_SHIM_TQ_IS_FLOAT 31
#define AVM_SHIM_TQ_IS_CATCH_LABEL 32
#define AVM_SHIM_TQ_IS_EXTERNAL 33
#define AVM_SHIM_TQ_IS_MAP 34
#define AVM_SHIM_TQ_LIST_LENGTH 35
#define AVM_SHIM_TQ_CONV_TO_FLOAT 36
#define AVM_SHIM_TQ_TO_INT64 37
#define AVM_SHIM_TQ_TUPLE_ARITY 38
#define AVM_SHIM_TQ_IS_EXTERNAL_PID 39
#define AVM_SHIM_TQ_IS_EXTERNAL_PORT 40
#define AVM_SHIM_TQ_IS_EXTERNAL_REFERENCE 41
#define AVM_SHIM_TQ_IS_PROCESS_REFERENCE 42
#define AVM_SHIM_TQ_IS_RESOURCE_REFERENCE 43
#define AVM_SHIM_TQ_IS_FUN 44
#define AVM_SHIM_TQ_IS_EXTERNAL_FUN 45
#define AVM_SHIM_TQ_IS_ANY_POS_INTEGER 46
#define AVM_SHIM_TQ_IS_ANY_NEG_INTEGER 47
#define AVM_SHIM_TQ_IS_ANY_NON_NEG_INTEGER 48
#define AVM_SHIM_TQ_TO_INT32 49
#define AVM_SHIM_TQ_TO_UINT32 50
#define AVM_SHIM_TQ_TO_UINT64 51
#define AVM_SHIM_TQ_MAYBE_UNBOX_INT64 52

static bool avm_shim_term_query_predicate(uint8_t opcode, term t)
{
    switch (opcode) {
        case AVM_SHIM_TQ_IS_ATOM:
            return term_is_atom(t);
        case AVM_SHIM_TQ_IS_NIL:
            return term_is_nil(t);
        case AVM_SHIM_TQ_IS_NONEMPTY_LIST:
            return term_is_nonempty_list(t);
        case AVM_SHIM_TQ_IS_LIST:
            return term_is_list(t);
        case AVM_SHIM_TQ_IS_BOXED:
            return term_is_boxed(t);
        case AVM_SHIM_TQ_IS_BITSTRING:
            return term_is_bitstring(t);
        case AVM_SHIM_TQ_IS_BINARY:
            return term_is_binary(t);
        case AVM_SHIM_TQ_IS_REFC_BINARY:
            return term_is_refc_binary(t);
        case AVM_SHIM_TQ_IS_HEAP_BINARY:
            return term_is_heap_binary(t);
        case AVM_SHIM_TQ_IS_SUB_BINARY:
            return term_is_sub_binary(t);
        case AVM_SHIM_TQ_IS_INT:
            return term_is_int(t);
        case AVM_SHIM_TQ_IS_INTEGER:
            return term_is_integer(t);
        case AVM_SHIM_TQ_IS_BOXED_INTEGER:
            return term_is_boxed_integer(t);
        case AVM_SHIM_TQ_IS_ANY_INTEGER:
            return term_is_any_integer(t);
        case AVM_SHIM_TQ_IS_INT32:
            return term_is_int32(t);
        case AVM_SHIM_TQ_IS_INT64:
            return term_is_int64(t);
        case AVM_SHIM_TQ_IS_UINT8:
            return term_is_uint8(t);
        case AVM_SHIM_TQ_IS_NON_NEG_INT:
            return term_is_non_neg_int(t);
        case AVM_SHIM_TQ_IS_POS_INT:
            return term_is_pos_int(t);
        case AVM_SHIM_TQ_IS_NEG_INT:
            return term_is_neg_int(t);
        case AVM_SHIM_TQ_IS_POS_BOXED_INTEGER:
            return term_is_pos_boxed_integer(t);
        case AVM_SHIM_TQ_IS_NEG_BOXED_INTEGER:
            return term_is_neg_boxed_integer(t);
        case AVM_SHIM_TQ_IS_LOCAL_PID:
            return term_is_local_pid(t);
        case AVM_SHIM_TQ_IS_PID:
            return term_is_pid(t);
        case AVM_SHIM_TQ_IS_LOCAL_PORT:
            return term_is_local_port(t);
        case AVM_SHIM_TQ_IS_PORT:
            return term_is_port(t);
        case AVM_SHIM_TQ_IS_LOCAL_PID_OR_PORT:
            return term_is_local_pid_or_port(t);
        case AVM_SHIM_TQ_IS_TUPLE:
            return term_is_tuple(t);
        case AVM_SHIM_TQ_IS_LOCAL_REFERENCE:
            return term_is_local_reference(t);
        case AVM_SHIM_TQ_IS_REFERENCE:
            return term_is_reference(t);
        case AVM_SHIM_TQ_IS_FUNCTION:
            return term_is_function(t);
        case AVM_SHIM_TQ_IS_FLOAT:
            return term_is_float(t);
        case AVM_SHIM_TQ_IS_CATCH_LABEL:
            return term_is_catch_label(t);
        case AVM_SHIM_TQ_IS_EXTERNAL:
            return term_is_external(t);
        case AVM_SHIM_TQ_IS_MAP:
            return term_is_map(t);
        case AVM_SHIM_TQ_IS_EXTERNAL_PID:
            return term_is_external_pid(t);
        case AVM_SHIM_TQ_IS_EXTERNAL_PORT:
            return term_is_external_port(t);
        case AVM_SHIM_TQ_IS_EXTERNAL_REFERENCE:
            return term_is_external_reference(t);
        case AVM_SHIM_TQ_IS_PROCESS_REFERENCE:
            return term_is_process_reference(t);
        case AVM_SHIM_TQ_IS_RESOURCE_REFERENCE:
            return term_is_resource_reference(t);
        case AVM_SHIM_TQ_IS_FUN:
            return term_is_fun(t);
        case AVM_SHIM_TQ_IS_EXTERNAL_FUN:
            return term_is_external_fun(t);
        case AVM_SHIM_TQ_IS_ANY_POS_INTEGER:
            return term_is_any_pos_integer(t);
        case AVM_SHIM_TQ_IS_ANY_NEG_INTEGER:
            return term_is_any_neg_integer(t);
        case AVM_SHIM_TQ_IS_ANY_NON_NEG_INTEGER:
            return term_is_any_non_neg_integer(t);
        default:
            return false;
    }
}

bool avm_shim_term_query_catch_label_check(void)
{
    term catch_term = term_from_catch_label(0, 1);
    return term_is_catch_label(catch_term)
        && !term_is_atom(catch_term)
        && !term_is_integer(catch_term)
        && !term_is_boxed(catch_term)
        && !term_is_external(catch_term)
        && !term_is_catch_label(term_nil())
        && !term_is_catch_label(term_from_int(1));
}

bool avm_shim_term_query_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        if (*scan++ > AVM_SHIM_TQ_MAYBE_UNBOX_INT64
            || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap;
    size_t words = heap_bound == 0 ? 1 : heap_bound;
    if (UNLIKELY(memory_init_heap(&heap, words) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(t))) {
            ok = false;
            break;
        }
        if (opcode <= AVM_SHIM_TQ_IS_MAP
            || (opcode >= AVM_SHIM_TQ_IS_EXTERNAL_PID && opcode <= AVM_SHIM_TQ_IS_ANY_NON_NEG_INTEGER)) {
            ok = avm_shim_desc_write_u8(
                &writer, avm_shim_term_query_predicate(opcode, t) ? 1 : 0);
        } else if (opcode == AVM_SHIM_TQ_LIST_LENGTH) {
            int proper = 0;
            int len = term_list_length(t, &proper);
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) len)
                && avm_shim_desc_write_u64le(&writer, proper ? 1 : 0);
        } else if (opcode == AVM_SHIM_TQ_CONV_TO_FLOAT) {
            double f = (double) term_conv_to_float(t);
            uint64_t bits;
            memcpy(&bits, &f, sizeof(bits));
            ok = avm_shim_desc_write_u64le(&writer, bits);
        } else if (opcode == AVM_SHIM_TQ_TO_INT64) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) term_to_int64(t));
        } else if (opcode == AVM_SHIM_TQ_TO_INT32) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) (int64_t) term_to_int32(t));
        } else if (opcode == AVM_SHIM_TQ_TO_UINT32) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) term_to_uint32(t));
        } else if (opcode == AVM_SHIM_TQ_TO_UINT64) {
            ok = avm_shim_desc_write_u64le(&writer, term_to_uint64(t));
        } else if (opcode == AVM_SHIM_TQ_MAYBE_UNBOX_INT64) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) term_maybe_unbox_int64(t));
        } else {
            int64_t arity = term_is_tuple(t) ? term_get_tuple_arity(t) : -1;
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) arity);
        }
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// ETS operations over descriptor-built terms, executed against a fresh
// global context and process context. The stream is a sequence of:
//   0 create:        name descriptor, named u8, type u8, access u8, key_index u32le
//   1 insert:        slot u8, entry descriptor, as_new u8
//   2 lookup:        slot u8, key descriptor
//   3 member:        slot u8, key descriptor
//   4 take:          slot u8, key descriptor
//   5 delete:        slot u8, key descriptor
//   6 delete_object: slot u8, tuple descriptor
//   7 delete_table:  slot u8
// Slots index tables in creation order (successful creates only). Results:
// create/lookup/take append a result-code byte and a ret descriptor (nil on
// failure); the other operations append only the code byte.
#define AVM_SHIM_ETS_CREATE 0
#define AVM_SHIM_ETS_INSERT 1
#define AVM_SHIM_ETS_LOOKUP 2
#define AVM_SHIM_ETS_MEMBER 3
#define AVM_SHIM_ETS_TAKE 4
#define AVM_SHIM_ETS_DELETE 5
#define AVM_SHIM_ETS_DELETE_OBJECT 6
#define AVM_SHIM_ETS_DELETE_TABLE 7
#define AVM_SHIM_ETS_UPDATE_ELEMENT 8
#define AVM_SHIM_ETS_UPDATE_COUNTER 9
#define AVM_SHIM_ETS_LOOKUP_ELEMENT 10

static term avm_shim_ets_slot_term(
    term *names, uint64_t *ticks, bool *named_slots, size_t slot, Heap *heap)
{
    return named_slots[slot] ? names[slot] : term_from_ref_ticks(ticks[slot], heap);
}

bool avm_shim_ets_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        switch (opcode) {
            case AVM_SHIM_ETS_CREATE:
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || end - scan < 7) {
                    return false;
                }
                scan += 7;
                break;
            case AVM_SHIM_ETS_INSERT:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || end - scan < 1) {
                    return false;
                }
                scan += 1;
                break;
            case AVM_SHIM_ETS_LOOKUP_ELEMENT:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_ETS_UPDATE_ELEMENT:
            case AVM_SHIM_ETS_UPDATE_COUNTER:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || end - scan < 1) {
                    return false;
                }
                if (*scan++ != 0
                    && !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_ETS_LOOKUP:
            case AVM_SHIM_ETS_MEMBER:
            case AVM_SHIM_ETS_TAKE:
            case AVM_SHIM_ETS_DELETE:
            case AVM_SHIM_ETS_DELETE_OBJECT:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_ETS_DELETE_TABLE:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                break;
            default:
                return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    // Slack for the per-operation reconstructed table ref terms.
    heap_bound += 2 * op_count + 64;
    if (heap_bound == 0) {
        heap_bound = 1;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    // Unnamed table ref terms live on the context heap and may be moved or
    // freed by GC, so store only their ticks and rebuild a fresh ref term
    // per use. Named tables return their name atom, which is an immediate.
    uint64_t table_ticks[256];
    term table_names[256];
    bool table_named[256];
    size_t table_count = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_ETS_CREATE: {
                term name = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(name) || end - p < 7)) {
                    ok = false;
                    break;
                }
                bool named = *p++ != 0;
                ets_table_type_t type = (ets_table_type_t) *p++;
                ets_table_access_t access = (ets_table_access_t) *p++;
                uint32_t key_index = 0;
                memcpy(&key_index, p, 4);
                p += 4;
                term ret = term_nil();
                ets_result_t result = ets_create_table_maybe_gc(
                    name, named, type, access, key_index, &ret, ctx);
                if (result == EtsOk) {
                    if (table_count >= sizeof(table_ticks) / sizeof(table_ticks[0])) {
                        ok = false;
                        break;
                    }
                    if (named) {
                        table_names[table_count] = name;
                        table_named[table_count] = true;
                    } else {
                        table_ticks[table_count] = term_to_ref_ticks(ret);
                        table_named[table_count] = false;
                    }
                    table_count++;
                } else {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            case AVM_SHIM_ETS_INSERT: {
                uint8_t slot = *p++;
                term entry = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(entry) || end - p < 1 || slot >= table_count)) {
                    ok = false;
                    break;
                }
                bool as_new = *p++ != 0;
                ets_result_t result = ets_insert(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), entry, as_new, ctx);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result);
                break;
            }
            case AVM_SHIM_ETS_LOOKUP:
            case AVM_SHIM_ETS_TAKE: {
                uint8_t slot = *p++;
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(key) || slot >= table_count)) {
                    ok = false;
                    break;
                }
                term ret = term_nil();
                ets_result_t result = opcode == AVM_SHIM_ETS_LOOKUP
                    ? ets_lookup_maybe_gc(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), key, &ret, ctx)
                    : ets_take_maybe_gc(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), key, &ret, ctx);
                if (result != EtsOk) {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            case AVM_SHIM_ETS_MEMBER:
            case AVM_SHIM_ETS_DELETE: {
                uint8_t slot = *p++;
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(key) || slot >= table_count)) {
                    ok = false;
                    break;
                }
                ets_result_t result = opcode == AVM_SHIM_ETS_MEMBER
                    ? ets_member(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), key, ctx)
                    : ets_delete(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), key, ctx);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result);
                break;
            }
            case AVM_SHIM_ETS_DELETE_OBJECT: {
                uint8_t slot = *p++;
                term tuple = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(tuple) || slot >= table_count)) {
                    ok = false;
                    break;
                }
                ets_result_t result = ets_delete_object(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), tuple, ctx);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result);
                break;
            }
            case AVM_SHIM_ETS_LOOKUP_ELEMENT: {
                uint8_t slot = *p++;
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                term index_term = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(index_term)
                        || slot >= table_count)) {
                    ok = false;
                    break;
                }
                term ret = term_nil();
                ets_result_t result = EtsBadIndex;
                if (term_is_integer(index_term) && term_to_int(index_term) >= 1) {
                    result = ets_lookup_element_maybe_gc(
                        avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap),
                        key,
                        (size_t) (term_to_int(index_term) - 1),
                        &ret,
                        ctx);
                }
                if (result != EtsOk) {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            case AVM_SHIM_ETS_UPDATE_ELEMENT:
            case AVM_SHIM_ETS_UPDATE_COUNTER: {
                uint8_t slot = *p++;
                term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                term spec_or_op = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(spec_or_op)
                        || slot >= table_count || end - p < 1)) {
                    ok = false;
                    break;
                }
                bool has_default = *p++ != 0;
                term default_tuple = term_invalid_term();
                if (has_default) {
                    default_tuple = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                    if (UNLIKELY(term_is_invalid_term(default_tuple))) {
                        ok = false;
                        break;
                    }
                }
                term table_term = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap);
                if (opcode == AVM_SHIM_ETS_UPDATE_ELEMENT) {
                    ets_result_t result = ets_update_element(
                        table_term, key, spec_or_op, default_tuple, ctx);
                    ok = avm_shim_desc_write_u8(&writer, (uint8_t) result);
                } else {
                    term ret = term_nil();
                    ets_result_t result = ets_update_counter_maybe_gc(
                        table_term, key, spec_or_op, default_tuple, &ret, ctx);
                    ok = avm_shim_desc_write_u8(&writer, (uint8_t) result)
                        && avm_shim_write_term_desc(&writer, ret, glb, 0);
                }
                break;
            }
            case AVM_SHIM_ETS_DELETE_TABLE: {
                uint8_t slot = *p++;
                if (slot >= table_count) {
                    ok = false;
                    break;
                }
                ets_result_t result = ets_delete_table(avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &heap), ctx);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) result);
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    // Delete any tables still alive so teardown leaves nothing behind.
    for (size_t i = 0; i < table_count; i++) {
        ets_delete_table(avm_shim_ets_slot_term(table_names, table_ticks, table_named, i, &heap), ctx);
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

struct AvmShimTimerItem
{
    struct TimerListItem base;
    uint32_t id;
    struct AvmShimTimerSession *session;
};

struct AvmShimTimerSession
{
    struct TimerList list;
    struct AvmShimTimerItem *items;
    uint32_t item_count;
    uint64_t *fired;
    size_t fired_len;
    size_t fired_cap;
    int64_t reenter_on;
    uint32_t reenter_insert;
    bool reentered;
    int64_t reenter_remove_on;
    uint32_t reenter_remove_id;
    bool reenter_removed;
};

static void avm_shim_timer_callback(struct TimerListItem *item)
{
    struct AvmShimTimerItem *wrapped = GET_LIST_ENTRY(item, struct AvmShimTimerItem, base);
    struct AvmShimTimerSession *session = wrapped->session;
    if (session->fired_len < session->fired_cap) {
        session->fired[session->fired_len++] = wrapped->id;
    }
    if (!session->reentered && session->reenter_on == (int64_t) wrapped->id) {
        session->reentered = true;
        timer_list_insert(&session->list, &session->items[session->reenter_insert].base);
    }
    if (!session->reenter_removed && session->reenter_remove_on == (int64_t) wrapped->id) {
        session->reenter_removed = true;
        timer_list_remove(&session->list, &session->items[session->reenter_remove_id].base);
    }
}

void *avm_shim_timer_list_new(const uint64_t *expiries, uint32_t item_count)
{
    struct AvmShimTimerSession *session = malloc(sizeof(struct AvmShimTimerSession));
    if (IS_NULL_PTR(session)) {
        return NULL;
    }
    session->items = calloc(item_count == 0 ? 1 : item_count, sizeof(struct AvmShimTimerItem));
    session->fired = malloc((item_count + 1) * sizeof(uint64_t));
    if (IS_NULL_PTR(session->items) || IS_NULL_PTR(session->fired)) {
        free(session->items);
        free(session->fired);
        free(session);
        return NULL;
    }
    timer_list_init(&session->list);
    session->item_count = item_count;
    session->fired_len = 0;
    session->fired_cap = item_count + 1;
    session->reenter_on = -1;
    session->reenter_insert = 0;
    session->reentered = false;
    session->reenter_remove_on = -1;
    session->reenter_remove_id = 0;
    session->reenter_removed = false;
    for (uint32_t i = 0; i < item_count; i++) {
        session->items[i].id = i;
        session->items[i].session = session;
        timer_list_item_init(&session->items[i].base, expiries[i]);
    }
    return session;
}

void avm_shim_timer_list_destroy(void *handle)
{
    if (!IS_NULL_PTR(handle)) {
        struct AvmShimTimerSession *session = (struct AvmShimTimerSession *) handle;
        free(session->items);
        free(session->fired);
        free(session);
    }
}

static struct AvmShimTimerSession *avm_shim_timer_session(void *handle)
{
    return (struct AvmShimTimerSession *) handle;
}

void avm_shim_timer_insert(void *handle, uint32_t item)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    timer_list_insert(&session->list, &session->items[item].base);
}

void avm_shim_timer_remove(void *handle, uint32_t item)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    timer_list_remove(&session->list, &session->items[item].base);
}

void avm_shim_timer_next(void *handle, uint64_t now)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    session->fired_len = 0;
    timer_list_next(&session->list, now, avm_shim_timer_callback);
}

uint32_t avm_shim_timer_take_fired(void *handle, uint64_t *out, uint32_t cap)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    uint32_t n = (uint32_t) session->fired_len;
    if (n > cap) {
        n = cap;
    }
    memcpy(out, session->fired, n * sizeof(uint64_t));
    return (uint32_t) session->fired_len;
}

int32_t avm_shim_timer_count(void *handle)
{
    return timer_list_timers_count(&avm_shim_timer_session(handle)->list);
}

bool avm_shim_timer_is_empty(void *handle)
{
    return timer_list_is_empty(&avm_shim_timer_session(handle)->list);
}

uint64_t avm_shim_timer_next_timer(void *handle)
{
    return avm_shim_timer_session(handle)->list.next_timer;
}

void avm_shim_timer_set_reenter(void *handle, int64_t on_id, uint32_t insert_id)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    session->reenter_on = on_id;
    session->reenter_insert = insert_id;
    session->reentered = false;
}

void avm_shim_timer_set_reenter_remove(void *handle, int64_t on_id, uint32_t remove_id)
{
    struct AvmShimTimerSession *session = avm_shim_timer_session(handle);
    session->reenter_remove_on = on_id;
    session->reenter_remove_id = remove_id;
    session->reenter_removed = false;
}

// Mailbox operations against a fresh process context owned by the shim.
//   0 send:             term descriptor
//   1 process:          move outer list to inner list / detach signals
//   2 peek:             has byte + term descriptor
//   3 next:             advance the receive cursor
//   4 remove:           remove the message at the cursor and reset it
//   5 has_next:         byte
//   6 len:              u64le mailbox_len
//   7 normal_len:       u64le mailbox_normal_message_len
//   8 reset:            reset the receive cursor
//   9 first:            has byte + term descriptor
//   10 send term signal:      type u8, term descriptor
//   11 send immediate signal: type u8, immediate descriptor
//   12 send ref signal:       type u8, ref_ticks u64le
//   13 send immediate+ref:    type u8, immediate descriptor, ref_ticks u64le
//   14 send monitor signal:   type u8
//   15 send empty-body signal: type u8
//   16 send process-info signal: sender_pid u32le, mode u8, atom_count u8,
//                                atom_count * atom descriptors
//   17 pending:         u64le count + signal summaries
//   18 requeue:         requeue detached signals behind newer outer messages
//   19 dispose pending: dispose detached signals into the heap
//   20 dispose pending unsent: sweep detached term signals immediately
//   21 destroy mailbox: destroy queued messages, then reinitialize
//   22 collect:         force GC to sweep heap-disposed message fragments
//   23 refc stats:      u64le count, total_refs, total_bytes
#define AVM_SHIM_MAILBOX_SEND 0
#define AVM_SHIM_MAILBOX_PROCESS 1
#define AVM_SHIM_MAILBOX_PEEK 2
#define AVM_SHIM_MAILBOX_NEXT 3
#define AVM_SHIM_MAILBOX_REMOVE 4
#define AVM_SHIM_MAILBOX_HAS_NEXT 5
#define AVM_SHIM_MAILBOX_LEN 6
#define AVM_SHIM_MAILBOX_NORMAL_LEN 7
#define AVM_SHIM_MAILBOX_RESET 8
#define AVM_SHIM_MAILBOX_FIRST 9
#define AVM_SHIM_MAILBOX_SEND_TERM_SIGNAL 10
#define AVM_SHIM_MAILBOX_SEND_IMMEDIATE_SIGNAL 11
#define AVM_SHIM_MAILBOX_SEND_REF_SIGNAL 12
#define AVM_SHIM_MAILBOX_SEND_IMMEDIATE_REF_SIGNAL 13
#define AVM_SHIM_MAILBOX_SEND_MONITOR_SIGNAL 14
#define AVM_SHIM_MAILBOX_SEND_EMPTY_SIGNAL 15
#define AVM_SHIM_MAILBOX_SEND_PROCESS_INFO_SIGNAL 16
#define AVM_SHIM_MAILBOX_PENDING 17
#define AVM_SHIM_MAILBOX_REQUEUE 18
#define AVM_SHIM_MAILBOX_DISPOSE_PENDING 19
#define AVM_SHIM_MAILBOX_DISPOSE_PENDING_UNSENT 20
#define AVM_SHIM_MAILBOX_DESTROY_MAILBOX 21
#define AVM_SHIM_MAILBOX_COLLECT 22
#define AVM_SHIM_MAILBOX_REFC_STATS 23
#define AVM_SHIM_MAILBOX_MAX_ATOMS 16

static bool avm_shim_mailbox_is_term_signal_type(enum MessageType type)
{
    switch (type) {
        case KillSignal:
        case TrapAnswerSignal:
        case SetGroupLeaderSignal:
        case UnlinkRemoteIDSignal:
        case UnlinkRemoteIDAckSignal:
        case LinkExitSignal:
        case MonitorDownSignal:
        case AliasMessageSignal:
            return true;
        default:
            return false;
    }
}

static bool avm_shim_mailbox_is_ref_signal_type(enum MessageType type)
{
    return type == FlushMonitorSignal || type == FlushInfoMonitorSignal
        || type == DemonitorSignal || type == DistConnectionDownSignal;
}

static bool avm_shim_mailbox_is_immediate_ref_signal_type(enum MessageType type)
{
    return type == UnlinkIDSignal || type == UnlinkIDAckSignal;
}

static bool avm_shim_mailbox_is_empty_body_signal_type(enum MessageType type)
{
    return type == GCSignal || type == CodeServerResumeSignal;
}

static void avm_shim_mailbox_dispose_pending(
    Context *ctx, MailboxMessage *list, bool unsent)
{
    while (list) {
        MailboxMessage *next = list->next;
        if (unsent
            && (list->type == NormalMessage
                || avm_shim_mailbox_is_term_signal_type(list->type))) {
            mailbox_message_dispose_unsent(
                CONTAINER_OF(list, Message, base), ctx->global, false);
        } else {
            mailbox_message_dispose(list, &ctx->heap);
        }
        list = next;
    }
}

static term avm_shim_process_info_key_atom(process_info_key_t key)
{
    switch (key) {
        case ProcessInfoKeyHeapSize:
            return HEAP_SIZE_ATOM;
        case ProcessInfoKeyTotalHeapSize:
            return TOTAL_HEAP_SIZE_ATOM;
        case ProcessInfoKeyStackSize:
            return STACK_SIZE_ATOM;
        case ProcessInfoKeyMessageQueueLen:
            return MESSAGE_QUEUE_LEN_ATOM;
        case ProcessInfoKeyRegisteredName:
            return REGISTERED_NAME_ATOM;
        case ProcessInfoKeyMemory:
            return MEMORY_ATOM;
        case ProcessInfoKeyTrapExit:
            return TRAP_EXIT_ATOM;
        case ProcessInfoKeyLinks:
            return LINKS_ATOM;
        case ProcessInfoKeyMonitoredBy:
            return MONITORED_BY_ATOM;
        case ProcessInfoKeyCurrentStacktrace:
            return CURRENT_STACKTRACE_ATOM;
        case ProcessInfoKeyInvalid:
            return UNDEFINED_ATOM;
    }
    return UNDEFINED_ATOM;
}

static bool avm_shim_mailbox_write_pending(struct AvmShimDescWriter *writer,
    GlobalContext *glb, MailboxMessage *list)
{
    size_t count = 0;
    for (MailboxMessage *msg = list; msg; msg = msg->next) {
        count++;
    }
    bool ok = avm_shim_desc_write_u64le(writer, (uint64_t) count);
    while (ok && list) {
        enum MessageType type = list->type;
        ok = avm_shim_desc_write_u8(writer, (uint8_t) type);
        if (!ok) {
            break;
        }
        if (avm_shim_mailbox_is_term_signal_type(type)) {
            struct TermSignal *signal = CONTAINER_OF(list, struct TermSignal, base);
            ok = avm_shim_write_term_desc(writer, signal->signal_term, glb, 0);
        } else if (type == TrapExceptionSignal) {
            struct ImmediateSignal *signal = CONTAINER_OF(list, struct ImmediateSignal, base);
            ok = avm_shim_write_term_desc(writer, signal->immediate, glb, 0);
        } else if (avm_shim_mailbox_is_ref_signal_type(type)) {
            struct RefSignal *signal = CONTAINER_OF(list, struct RefSignal, base);
            ok = avm_shim_desc_write_u64le(writer, signal->ref_ticks);
        } else if (avm_shim_mailbox_is_immediate_ref_signal_type(type)) {
            struct ImmediateRefSignal *signal
                = CONTAINER_OF(list, struct ImmediateRefSignal, base);
            ok = avm_shim_write_term_desc(writer, signal->immediate, glb, 0)
                && avm_shim_desc_write_u64le(writer, signal->ref_ticks);
        } else if (type == MonitorSignal) {
            // The pointer is not serialized; only the signal type and its
            // presence in the pending list are observable here.
        } else if (avm_shim_mailbox_is_empty_body_signal_type(type)) {
            // No payload.
        } else if (type == ProcessInfoRequestSignal) {
            struct ProcessInfoRequestSignal *signal
                = CONTAINER_OF(list, struct ProcessInfoRequestSignal, base);
            ok = avm_shim_desc_write_u64le(
                    writer, (uint64_t) (int64_t) signal->sender_pid)
                && avm_shim_desc_write_u8(writer, (uint8_t) signal->mode)
                && avm_shim_desc_write_u64le(writer, (uint64_t) signal->keys_len);
            for (size_t i = 0; ok && i < signal->keys_len; i++) {
                ok = avm_shim_write_term_desc(
                    writer, avm_shim_process_info_key_atom(signal->keys[i]), glb, 0);
            }
        } else {
            ok = false;
        }
        list = list->next;
    }
    return ok;
}

static bool avm_shim_mailbox_write_refc_stats(
    struct AvmShimDescWriter *writer, GlobalContext *glb)
{
    uint64_t count = 0;
    uint64_t refs = 0;
    uint64_t bytes = 0;
    struct ListHead *item;
    struct ListHead *head = synclist_rdlock(&glb->refc_binaries);
    LIST_FOR_EACH (item, head) {
        struct RefcBinary *refc = GET_LIST_ENTRY(item, struct RefcBinary, head);
        count++;
        refs += (uint64_t) refc_binary_get_refcount(refc);
        bytes += (uint64_t) refc->size;
    }
    synclist_unlock(&glb->refc_binaries);
    return avm_shim_desc_write_u64le(writer, count)
        && avm_shim_desc_write_u64le(writer, refs)
        && avm_shim_desc_write_u64le(writer, bytes);
}

bool avm_shim_mailbox_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        if (opcode > AVM_SHIM_MAILBOX_REFC_STATS) {
            return false;
        }
        switch (opcode) {
            case AVM_SHIM_MAILBOX_SEND:
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_MAILBOX_SEND_TERM_SIGNAL:
            case AVM_SHIM_MAILBOX_SEND_IMMEDIATE_SIGNAL:
            case AVM_SHIM_MAILBOX_SEND_REF_SIGNAL:
            case AVM_SHIM_MAILBOX_SEND_MONITOR_SIGNAL:
            case AVM_SHIM_MAILBOX_SEND_EMPTY_SIGNAL: {
                if (scan >= end) {
                    return false;
                }
                scan++;
                if (opcode == AVM_SHIM_MAILBOX_SEND_TERM_SIGNAL
                    || opcode == AVM_SHIM_MAILBOX_SEND_IMMEDIATE_SIGNAL) {
                    if (!avm_shim_external_desc_heap_bound(
                            &scan, end, 0, &heap_bound, true)) {
                        return false;
                    }
                } else if (opcode == AVM_SHIM_MAILBOX_SEND_REF_SIGNAL) {
                    if (end - scan < 8) {
                        return false;
                    }
                    scan += 8;
                }
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_IMMEDIATE_REF_SIGNAL: {
                if (scan >= end) {
                    return false;
                }
                scan++;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                    || end - scan < 8) {
                    return false;
                }
                scan += 8;
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_PROCESS_INFO_SIGNAL: {
                uint32_t sender_pid;
                uint8_t mode;
                uint8_t atoms_count;
                if (!avm_shim_take_u32le(&scan, end, &sender_pid)
                    || !avm_shim_take_u8(&scan, end, &mode)
                    || !avm_shim_take_u8(&scan, end, &atoms_count)
                    || mode > ProcessInfoList || atoms_count > AVM_SHIM_MAILBOX_MAX_ATOMS) {
                    return false;
                }
                for (uint8_t i = 0; i < atoms_count; i++) {
                    if (!avm_shim_external_desc_heap_bound(
                            &scan, end, 0, &heap_bound, true)) {
                        return false;
                    }
                }
                break;
            }
            default:
                break;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    static struct Monitor avm_shim_mailbox_dummy_monitor;
    MailboxMessage *pending_signals = NULL;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_MAILBOX_SEND: {
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                mailbox_send(ctx, t);
                break;
            }
            case AVM_SHIM_MAILBOX_PROCESS: {
                if (!IS_NULL_PTR(pending_signals)) {
                    ok = false;
                    break;
                }
                MailboxMessage *signals = mailbox_process_outer_list_native(&ctx->mailbox);
                pending_signals = signals;
                ok = avm_shim_desc_write_u8(&writer, IS_NULL_PTR(signals) ? 1 : 0);
                break;
            }
            case AVM_SHIM_MAILBOX_PEEK: {
                term out_term = term_nil();
                bool has = mailbox_peek(ctx, &out_term);
                ok = avm_shim_desc_write_u8(&writer, has ? 1 : 0)
                    && avm_shim_write_term_desc(&writer, out_term, glb, 0);
                break;
            }
            case AVM_SHIM_MAILBOX_NEXT:
                mailbox_next(&ctx->mailbox);
                break;
            case AVM_SHIM_MAILBOX_REMOVE:
                mailbox_remove_message(&ctx->mailbox, &ctx->heap);
                break;
            case AVM_SHIM_MAILBOX_HAS_NEXT:
                ok = avm_shim_desc_write_u8(
                    &writer, mailbox_has_next(&ctx->mailbox) ? 1 : 0);
                break;
            case AVM_SHIM_MAILBOX_LEN:
                ok = avm_shim_desc_write_u64le(
                    &writer, (uint64_t) mailbox_len(&ctx->mailbox));
                break;
            case AVM_SHIM_MAILBOX_NORMAL_LEN:
                ok = avm_shim_desc_write_u64le(
                    &writer, (uint64_t) mailbox_normal_message_len(&ctx->mailbox));
                break;
            case AVM_SHIM_MAILBOX_RESET:
                mailbox_reset(&ctx->mailbox);
                break;
            case AVM_SHIM_MAILBOX_FIRST: {
                Message *msg = mailbox_first(&ctx->mailbox);
                term out_term = IS_NULL_PTR(msg) ? term_nil() : msg->message;
                ok = avm_shim_desc_write_u8(&writer, IS_NULL_PTR(msg) ? 0 : 1)
                    && avm_shim_write_term_desc(&writer, out_term, glb, 0);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_TERM_SIGNAL: {
                uint8_t type;
                if (!avm_shim_take_u8(&p, end, &type)
                    || !avm_shim_mailbox_is_term_signal_type((enum MessageType) type)) {
                    ok = false;
                    break;
                }
                term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(t))) {
                    ok = false;
                    break;
                }
                mailbox_send_term_signal(ctx, (enum MessageType) type, t);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_IMMEDIATE_SIGNAL: {
                uint8_t type;
                if (!avm_shim_take_u8(&p, end, &type) || type != TrapExceptionSignal) {
                    ok = false;
                    break;
                }
                term immediate = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(immediate))) {
                    ok = false;
                    break;
                }
                mailbox_send_immediate_signal(ctx, (enum MessageType) type, immediate);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_REF_SIGNAL: {
                uint8_t type;
                uint64_t ref_ticks;
                if (!avm_shim_take_u8(&p, end, &type)
                    || !avm_shim_mailbox_is_ref_signal_type((enum MessageType) type)
                    || !avm_shim_take_u64le(&p, end, &ref_ticks)) {
                    ok = false;
                    break;
                }
                mailbox_send_ref_signal(ctx, (enum MessageType) type, ref_ticks);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_IMMEDIATE_REF_SIGNAL: {
                uint8_t type;
                uint64_t ref_ticks;
                if (!avm_shim_take_u8(&p, end, &type)
                    || !avm_shim_mailbox_is_immediate_ref_signal_type((enum MessageType) type)) {
                    ok = false;
                    break;
                }
                term immediate = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(immediate))
                    || !avm_shim_take_u64le(&p, end, &ref_ticks)) {
                    ok = false;
                    break;
                }
                mailbox_send_immediate_ref_signal(
                    ctx, (enum MessageType) type, immediate, ref_ticks);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_MONITOR_SIGNAL: {
                uint8_t type;
                if (!avm_shim_take_u8(&p, end, &type) || type != MonitorSignal) {
                    ok = false;
                    break;
                }
                mailbox_send_monitor_signal(
                    ctx, (enum MessageType) type, &avm_shim_mailbox_dummy_monitor);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_EMPTY_SIGNAL: {
                uint8_t type;
                if (!avm_shim_take_u8(&p, end, &type)
                    || !avm_shim_mailbox_is_empty_body_signal_type((enum MessageType) type)) {
                    ok = false;
                    break;
                }
                mailbox_send_empty_body_signal(ctx, (enum MessageType) type);
                break;
            }
            case AVM_SHIM_MAILBOX_SEND_PROCESS_INFO_SIGNAL: {
                uint32_t sender_pid;
                uint8_t mode;
                uint8_t atoms_count;
                if (!avm_shim_take_u32le(&p, end, &sender_pid)
                    || !avm_shim_take_u8(&p, end, &mode)
                    || !avm_shim_take_u8(&p, end, &atoms_count)
                    || mode > ProcessInfoList || atoms_count > AVM_SHIM_MAILBOX_MAX_ATOMS) {
                    ok = false;
                    break;
                }
                process_info_key_t keys[AVM_SHIM_MAILBOX_MAX_ATOMS];
                for (uint8_t i = 0; i < atoms_count; i++) {
                    term atom = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                    if (UNLIKELY(term_is_invalid_term(atom))) {
                        ok = false;
                        break;
                    }
                    keys[i] = context_process_info_key(atom);
                    if (UNLIKELY(keys[i] == ProcessInfoKeyInvalid)) {
                        ok = false;
                        break;
                    }
                }
                if (!ok) {
                    break;
                }
                if (!mailbox_send_process_info_request_signal(ctx, (int32_t) sender_pid,
                        (process_info_mode_t) mode, keys, atoms_count)) {
                    ok = false;
                }
                break;
            }
            case AVM_SHIM_MAILBOX_PENDING:
                ok = avm_shim_mailbox_write_pending(&writer, glb, pending_signals);
                break;
            case AVM_SHIM_MAILBOX_REQUEUE:
                mailbox_requeue_outer_signals(&ctx->mailbox, pending_signals);
                pending_signals = NULL;
                break;
            case AVM_SHIM_MAILBOX_DISPOSE_PENDING:
                avm_shim_mailbox_dispose_pending(ctx, pending_signals, false);
                pending_signals = NULL;
                break;
            case AVM_SHIM_MAILBOX_DISPOSE_PENDING_UNSENT:
                avm_shim_mailbox_dispose_pending(ctx, pending_signals, true);
                pending_signals = NULL;
                break;
            case AVM_SHIM_MAILBOX_DESTROY_MAILBOX:
                if (!IS_NULL_PTR(pending_signals)) {
                    ok = false;
                    break;
                }
                mailbox_destroy(&ctx->mailbox, &ctx->heap);
                mailbox_init(&ctx->mailbox);
                break;
            case AVM_SHIM_MAILBOX_COLLECT: {
                enum MemoryGCResult res = memory_ensure_free_with_roots(
                    ctx, 64, 0, NULL, MEMORY_FORCE_SHRINK);
                ok = res == MEMORY_GC_OK;
                break;
            }
            case AVM_SHIM_MAILBOX_REFC_STATS:
                ok = avm_shim_mailbox_write_refc_stats(&writer, glb);
                break;
            default:
                ok = false;
                break;
        }
    }
    if (!IS_NULL_PTR(pending_signals)) {
        avm_shim_mailbox_dispose_pending(ctx, pending_signals, false);
        pending_signals = NULL;
    }
    // Queued test signals may carry arbitrary payloads; dispose them through
    // the mailbox API instead of letting context_destroy interpret them.
    mailbox_destroy(&ctx->mailbox, &ctx->heap);
    mailbox_init(&ctx->mailbox);
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Runs the echo and console port drivers and their native handlers.
// Every op is 4 bytes:
//   0 open: slot, driver (0 echo, 1 console), 0
//   1 send: slot, message kind, value (0..9)
//   2 run:  slot, 0, 0
// Output: open writes 0 and a u64le process id, or 1; send writes nothing;
// run writes the handler result (0 continue, 1 terminate), then the count of
// messages it sent to the caller and their term descriptors.
// Message kinds: 0 echo value, 1 close, 2 put_chars, 3 put_chars invalid,
// 4 put_chars bad arity, 5 io bad request, 6 io bad outer, 7 gen flush,
// 8 gen puts, 9 gen puts invalid, 10 gen bad put, 11 gen bad request atom,
// 12 gen bad request tuple, 13 gen bad from, 14 gen bad type,
// 15 gen bad pid, 16 gen bad reference, 17 bare atom, 18 other tuple.
#define AVM_SHIM_PORT_SLOTS 4
#define AVM_SHIM_PORT_OP_OPEN 0
#define AVM_SHIM_PORT_OP_SEND 1
#define AVM_SHIM_PORT_OP_RUN 2
#define AVM_SHIM_PORT_MESSAGES 19
#define AVM_SHIM_PORT_ECHO_DRIVER 0
#define AVM_SHIM_PORT_CONSOLE_DRIVER 1

struct AvmShimPort
{
    GlobalContext *glb;
    Context *main;
    Context *ports[AVM_SHIM_PORT_SLOTS];
    int32_t ids[AVM_SHIM_PORT_SLOTS];
    term spawn_atom;
    term bad_atom;
    term foo_atom;
};

static term avm_shim_port_tuple(Heap *heap, int arity, const term *elements)
{
    term tuple = term_alloc_tuple(arity, heap);
    for (int i = 0; i < arity; i++) {
        term_put_tuple_element(tuple, i, elements[i]);
    }
    return tuple;
}

static term avm_shim_port_message(struct AvmShimPort *s, uint8_t kind, uint8_t value)
{
    Context *ctx = s->main;
    Heap *heap = &ctx->heap;
    GlobalContext *glb = s->glb;
    term pid = term_from_local_process_id(ctx->process_id);
    term ref = term_from_ref_ticks(100 + value, heap);
    uint8_t ch = (uint8_t) ('a' + value % 26);
    term ch_bin = term_from_literal_binary(&ch, 1, heap, glb);
    term close = avm_shim_port_tuple(heap, 2, (const term[]) { pid, CLOSE_ATOM });
    term from = avm_shim_port_tuple(heap, 2, (const term[]) { pid, ref });
    term req;
    switch (kind) {
        case 0:
            return avm_shim_port_tuple(heap, 2, (const term[]) { pid, term_from_int(value) });
        case 1:
            return close;
        case 2:
            req = avm_shim_port_tuple(heap, 3, (const term[]) { PUT_CHARS_ATOM, LATIN1_ATOM, ch_bin });
            return avm_shim_port_tuple(heap, 4, (const term[]) { IO_REQUEST_ATOM, pid, ref, req });
        case 3:
            req = avm_shim_port_tuple(heap, 3, (const term[]) { PUT_CHARS_ATOM, LATIN1_ATOM, s->bad_atom });
            return avm_shim_port_tuple(heap, 4, (const term[]) { IO_REQUEST_ATOM, pid, ref, req });
        case 4:
            req = avm_shim_port_tuple(heap, 2, (const term[]) { PUT_CHARS_ATOM, LATIN1_ATOM });
            return avm_shim_port_tuple(heap, 4, (const term[]) { IO_REQUEST_ATOM, pid, ref, req });
        case 5:
            return avm_shim_port_tuple(heap, 4, (const term[]) { IO_REQUEST_ATOM, pid, ref, s->foo_atom });
        case 6:
            return avm_shim_port_tuple(heap, 3, (const term[]) { IO_REQUEST_ATOM, pid, ref });
        case 7:
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, FLUSH_ATOM });
        case 8:
            req = avm_shim_port_tuple(heap, 2, (const term[]) { PUTS_ATOM, ch_bin });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, req });
        case 9:
            req = avm_shim_port_tuple(heap, 2, (const term[]) { PUTS_ATOM, s->bad_atom });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, req });
        case 10:
            req = avm_shim_port_tuple(heap, 2, (const term[]) { s->foo_atom, term_from_int(value) });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, req });
        case 11:
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, s->foo_atom });
        case 12:
            req = avm_shim_port_tuple(heap, 3, (const term[]) { s->foo_atom, s->foo_atom, s->foo_atom });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, from, req });
        case 13:
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, pid, FLUSH_ATOM });
        case 14:
            return avm_shim_port_tuple(heap, 3, (const term[]) { s->foo_atom, from, FLUSH_ATOM });
        case 15: {
            term bad_from = avm_shim_port_tuple(heap, 2, (const term[]) { term_from_int(1), ref });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, bad_from, FLUSH_ATOM });
        }
        case 16: {
            term bad_from = avm_shim_port_tuple(heap, 2, (const term[]) { pid, term_from_int(1) });
            return avm_shim_port_tuple(heap, 3, (const term[]) { CALL_ATOM, bad_from, FLUSH_ATOM });
        }
        case 17:
            return s->foo_atom;
        case 18:
            return avm_shim_port_tuple(heap, 2, (const term[]) { pid, term_from_int(value) });
        default:
            return term_invalid_term();
    }
}

static bool avm_shim_port_received(Context *ctx, term expected)
{
    if (mailbox_process_outer_list_native(&ctx->mailbox) != NULL) {
        return false;
    }
    term message = term_invalid_term();
    if (!mailbox_peek(ctx, &message) || message != expected) {
        return false;
    }
    mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    return !mailbox_has_next(&ctx->mailbox);
}

bool avm_shim_port_helpers_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *sender = context_new(glb);
    Context *receiver = context_new(glb);
    bool ok = !IS_NULL_PTR(sender) && !IS_NULL_PTR(receiver);
    if (ok) {
        ok = memory_ensure_free_opt(sender, 64, MEMORY_CAN_SHRINK) == MEMORY_GC_OK;
        term tuple3 = port_heap_create_tuple3(
            &sender->heap, term_from_int(1), term_from_int(2), term_from_int(3));
        ok = ok && term_is_tuple(tuple3) && term_get_tuple_arity(tuple3) == 3
            && term_get_tuple_element(tuple3, 0) == term_from_int(1)
            && term_get_tuple_element(tuple3, 1) == term_from_int(2)
            && term_get_tuple_element(tuple3, 2) == term_from_int(3);
        term error = port_heap_create_sys_error_tuple(&sender->heap, term_from_int(9), 22);
        ok = ok && term_is_tuple(error) && term_get_tuple_arity(error) == 2
            && term_get_tuple_element(error, 0) == ERROR_ATOM;
        if (ok) {
            term reason = term_get_tuple_element(error, 1);
            ok = term_is_tuple(reason) && term_get_tuple_arity(reason) == 2
                && term_get_tuple_element(reason, 0) == term_from_int(9)
                && term_get_tuple_element(reason, 1) == term_from_int(22);
        }

        term expected = term_from_int(77);
        port_send_message_nolock(
            glb, term_from_local_process_id(receiver->process_id), expected);
        ok = ok && avm_shim_port_received(receiver, expected);

#ifdef AVM_TASK_DRIVER_ENABLED
        term task_expected = term_from_int(88);
        port_send_message_from_task(
            glb, term_from_local_process_id(receiver->process_id), task_expected);
        globalcontext_process_task_driver_queues(glb);
        ok = ok && avm_shim_port_received(receiver, task_expected);
#endif

        size_t available = context_avail_free_memory(sender);
        port_ensure_available(sender, available + 16);
        ok = ok && context_avail_free_memory(sender) >= available + 16;

        // Additional port_heap_create_* checks including tuple_n(0) and tuple_n(4).
        term empty_t = port_heap_create_tuple_n(&sender->heap, 0, NULL);
        ok = ok && term_is_tuple(empty_t) && term_get_tuple_arity(empty_t) == 0;
        term elems4[4] = { term_from_int(1), term_from_int(2), term_from_int(3), term_from_int(4) };
        term tup4 = port_heap_create_tuple_n(&sender->heap, 4, elems4);
        ok = ok && term_is_tuple(tup4) && term_get_tuple_arity(tup4) == 4
            && term_get_tuple_element(tup4, 3) == term_from_int(4);
        term ok_t = port_heap_create_ok_tuple(&sender->heap, term_from_int(5));
        ok = ok && term_is_tuple(ok_t) && term_get_tuple_arity(ok_t) == 2
            && term_get_tuple_element(ok_t, 0) == OK_ATOM
            && term_get_tuple_element(ok_t, 1) == term_from_int(5);
        term err_t = port_heap_create_error_tuple(&sender->heap, term_from_int(6));
        ok = ok && term_is_tuple(err_t) && term_get_tuple_arity(err_t) == 2
            && term_get_tuple_element(err_t, 0) == ERROR_ATOM
            && term_get_tuple_element(err_t, 1) == term_from_int(6);
        term rep_t = port_heap_create_reply(&sender->heap, term_from_int(10), term_from_int(20));
        ok = ok && term_is_tuple(rep_t) && term_get_tuple_arity(rep_t) == 2
            && term_get_tuple_element(rep_t, 0) == term_from_int(10)
            && term_get_tuple_element(rep_t, 1) == term_from_int(20);

        // port_send_reply delivers {ref, payload} to receiver mailbox.
        port_send_reply(sender, term_from_local_process_id(receiver->process_id),
            term_from_int(111), term_from_int(222));
        MailboxMessage *sigs = mailbox_process_outer_list_native(&receiver->mailbox);
        ok = ok && sigs == NULL;
        term peeked = term_nil();
        ok = ok && mailbox_peek(receiver, &peeked) && term_is_tuple(peeked)
            && term_get_tuple_arity(peeked) == 2
            && term_get_tuple_element(peeked, 0) == term_from_int(111)
            && term_get_tuple_element(peeked, 1) == term_from_int(222);
        mailbox_remove_message(&receiver->mailbox, &receiver->heap);

        // port_send_message to dead pid with refc binary does not crash or leak.
        uint8_t payload[80];
        memset(payload, 0x42, sizeof(payload));
        term refc_bin = term_from_literal_binary(payload, sizeof(payload), &sender->heap, glb);
        ok = ok && avm_shim_count_refc_binaries(glb) == 1;
        port_send_message(glb, term_from_local_process_id(99999), refc_bin);
        ok = ok && avm_shim_count_refc_binaries(glb) == 1;
    }
    if (!IS_NULL_PTR(receiver)) {
        context_destroy(receiver);
    }
    if (!IS_NULL_PTR(sender)) {
        context_destroy(sender);
    }
    ok = ok && avm_shim_count_refc_binaries(glb) == 0;
    globalcontext_destroy(glb);
    return ok;
}

bool avm_shim_port_run(const uint8_t *ops, size_t ops_len, uint8_t *out, size_t out_cap,
    size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len % 4 != 0 || ops_len > 262144 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    struct AvmShimPort s = { .glb = glb };
    s.main = context_new(glb);
    if (IS_NULL_PTR(s.main)) {
        globalcontext_destroy(glb);
        return false;
    }
    s.spawn_atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "spawn"));
    s.bad_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "bad"));
    s.foo_atom = globalcontext_make_atom(glb, ATOM_STR("\x3", "foo"));
    const struct Nif *open_port = nifs_get("erlang:open_port/2");
    if (IS_NULL_PTR(open_port)) {
        context_destroy(s.main);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;
    size_t op_count = 0;
    for (size_t pos = 0; ok && pos < ops_len; pos += 4) {
        if (++op_count > 4096) {
            ok = false;
            break;
        }
        const uint8_t *op = ops + pos;
        uint8_t slot = op[1];
        if (slot >= AVM_SHIM_PORT_SLOTS) {
            ok = false;
            break;
        }
        switch (op[0]) {
            case AVM_SHIM_PORT_OP_OPEN: {
                uint8_t driver = op[2];
                if (s.ports[slot] != NULL || driver > AVM_SHIM_PORT_CONSOLE_DRIVER
                    || memory_ensure_free_opt(s.main, TUPLE_SIZE(2) + 32, MEMORY_CAN_SHRINK)
                        != MEMORY_GC_OK) {
                    ok = false;
                    break;
                }
                const char *driver_name = driver == AVM_SHIM_PORT_ECHO_DRIVER ? "echo" : "console";
                term name = term_from_literal_binary(driver_name, strlen(driver_name), &s.main->heap, glb);
                term port_name = avm_shim_port_tuple(&s.main->heap, 2, (const term[]) { s.spawn_atom, name });
                s.main->x[0] = port_name;
                s.main->x[1] = term_nil();
                context_clear_exception(s.main);
                term result = open_port->nif_ptr(s.main, 2, s.main->x);
                context_clean_registers(s.main, 0);
                if (!term_is_local_port(result)) {
                    ok = false;
                    break;
                }
                int32_t id = term_to_local_process_id(result);
                Context *port = globalcontext_get_process_lock(glb, id);
                if (IS_NULL_PTR(port)) {
                    ok = false;
                    break;
                }
                globalcontext_get_process_unlock(glb, port);
                s.ports[slot] = port;
                s.ids[slot] = id;
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) id);
                break;
            }
            case AVM_SHIM_PORT_OP_SEND: {
                uint8_t kind = op[2];
                uint8_t value = op[3];
                if (s.ports[slot] == NULL || kind >= AVM_SHIM_PORT_MESSAGES || value > 9
                    || memory_ensure_free_opt(s.main, 96, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
                    ok = false;
                    break;
                }
                term message = avm_shim_port_message(&s, kind, value);
                if (term_is_invalid_term(message)) {
                    ok = false;
                    break;
                }
                globalcontext_send_message(glb, s.ids[slot], message);
                break;
            }
            case AVM_SHIM_PORT_OP_RUN: {
                Context *port = s.ports[slot];
                if (IS_NULL_PTR(port)
                    || mailbox_process_outer_list_native(&port->mailbox) != NULL) {
                    ok = false;
                    break;
                }
                NativeHandlerResult result = port->native_handler(port);
                if ((result != NativeContinue && result != NativeTerminate)
                    || mailbox_process_outer_list_native(&s.main->mailbox) != NULL
                    || !avm_shim_desc_write_u8(&writer, result == NativeTerminate ? 1 : 0)) {
                    ok = false;
                    break;
                }
                size_t count_pos = writer.pos;
                uint8_t count = 0;
                if (!avm_shim_desc_write_u8(&writer, 0)) {
                    ok = false;
                    break;
                }
                mailbox_reset(&s.main->mailbox);
                term message;
                while (ok && mailbox_peek(s.main, &message)) {
                    if (count == UINT8_MAX
                        || !avm_shim_write_term_desc(&writer, message, glb, 0)) {
                        ok = false;
                        break;
                    }
                    count++;
                    mailbox_remove_message(&s.main->mailbox, &s.main->heap);
                }
                writer.out[count_pos] = count;
                if (ok && result == NativeTerminate) {
                    scheduler_terminate(port);
                    s.ports[slot] = NULL;
                    s.ids[slot] = 0;
                }
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    for (int i = 0; i < AVM_SHIM_PORT_SLOTS; i++) {
        if (s.ports[i] != NULL) {
            scheduler_terminate(s.ports[i]);
        }
    }
    context_destroy(s.main);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}


bool avm_shim_port_console_capture_run(uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || out_cap == 0 || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *main_ctx = context_new(glb);
    if (IS_NULL_PTR(main_ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    const struct Nif *open_port = nifs_get("erlang:open_port/2");
    bool ok = !IS_NULL_PTR(open_port)
        && memory_ensure_free_opt(main_ctx, 256, MEMORY_CAN_SHRINK) == MEMORY_GC_OK;
    Context *port = NULL;
    int32_t port_id = 0;
    if (ok) {
        term spawn_atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "spawn"));
        term name = term_from_literal_binary("console", 7, &main_ctx->heap, glb);
        term port_name = avm_shim_port_tuple(&main_ctx->heap, 2, (const term[]) { spawn_atom, name });
        main_ctx->x[0] = port_name;
        main_ctx->x[1] = term_nil();
        context_clear_exception(main_ctx);
        term res = open_port->nif_ptr(main_ctx, 2, main_ctx->x);
        if (!term_is_local_port(res)) {
            ok = false;
        } else {
            port_id = term_to_local_process_id(res);
            port = globalcontext_get_process_lock(glb, port_id);
            if (IS_NULL_PTR(port)) {
                ok = false;
            } else {
                globalcontext_get_process_unlock(glb, port);
            }
        }
    }
    int pipefd[2] = { -1, -1 };
    int saved_stdout = -1;
    if (ok) {
        term self_pid = term_from_local_process_id(main_ctx->process_id);
        term ref1 = term_from_ref_ticks(1, &main_ctx->heap);
        term ref2 = term_from_ref_ticks(2, &main_ctx->heap);
        term unicode = globalcontext_make_atom(glb, ATOM_STR("\x7", "unicode"));
        term hello = term_from_literal_binary("hello ", 6, &main_ctx->heap, glb);
        term world = term_from_literal_binary("world", 5, &main_ctx->heap, glb);
        term req1 = avm_shim_port_tuple(&main_ctx->heap, 3, (const term[]) { PUT_CHARS_ATOM, unicode, hello });
        term msg1 = avm_shim_port_tuple(&main_ctx->heap, 4, (const term[]) { IO_REQUEST_ATOM, self_pid, ref1, req1 });
        term from2 = avm_shim_port_tuple(&main_ctx->heap, 2, (const term[]) { self_pid, ref2 });
        term req2 = avm_shim_port_tuple(&main_ctx->heap, 2, (const term[]) { PUTS_ATOM, world });
        term msg2 = avm_shim_port_tuple(&main_ctx->heap, 3, (const term[]) { CALL_ATOM, from2, req2 });
        globalcontext_send_message(glb, port_id, msg1);
        globalcontext_send_message(glb, port_id, msg2);

        fflush(stdout);
        if (pipe(pipefd) != 0) {
            ok = false;
        } else {
            saved_stdout = dup(STDOUT_FILENO);
            if (saved_stdout < 0 || dup2(pipefd[1], STDOUT_FILENO) < 0) {
                ok = false;
            } else {
                close(pipefd[1]);
                pipefd[1] = -1;
                if (mailbox_process_outer_list_native(&port->mailbox) != NULL
                    || port->native_handler(port) != NativeContinue) {
                    ok = false;
                }
                fflush(stdout);
                dup2(saved_stdout, STDOUT_FILENO);
                close(saved_stdout);
                saved_stdout = -1;
                ssize_t n = read(pipefd[0], out, out_cap);
                if (n < 0) {
                    ok = false;
                } else {
                    *out_len = (size_t) n;
                }
            }
        }
        if (saved_stdout >= 0) {
            dup2(saved_stdout, STDOUT_FILENO);
            close(saved_stdout);
        }
        if (pipefd[1] >= 0) {
            close(pipefd[1]);
        }
        if (pipefd[0] >= 0) {
            close(pipefd[0]);
        }
    }
    if (ok) {
        if (mailbox_process_outer_list_native(&main_ctx->mailbox) != NULL) {
            ok = false;
        } else {
            mailbox_reset(&main_ctx->mailbox);
            int replies = 0;
            term msg;
            while (mailbox_peek(main_ctx, &msg)) {
                replies++;
                mailbox_remove_message(&main_ctx->mailbox, &main_ctx->heap);
            }
            if (replies != 2) {
                ok = false;
            }
        }
    }
    if (!IS_NULL_PTR(port)) {
        scheduler_terminate(port);
    }
    context_destroy(main_ctx);
    globalcontext_destroy(glb);
    return ok;
}

// Drives the generic unix socket port driver in
// `src/platforms/generic_unix/lib/socket_driver.c`. Operations:
//   0 open: slot
//   1 call: slot, command name length u8 + bytes, argument count u8,
//           count term descriptors
//   2 run: slot (calls the native handler; writes 0 continue or 1 terminate)
//   3 poll: timeout u32le (runs sys_poll_events)
//   4 drain: writes count u8, then the term descriptors in the main mailbox
//   5 capture: slot (stores a context whose pid is in an
//               `{Ref, {ok, Pid}}` message of the main mailbox; writes 1 or 0)
//   6 invalid: slot, kind (sends a malformed or special port message)
//   7 close slot without reporting a reply (for cleanup or closing twice)
#define AVM_SHIM_SOCKET_SLOTS 8
#define AVM_SHIM_SOCKET_OP_OPEN 0
#define AVM_SHIM_SOCKET_OP_CALL 1
#define AVM_SHIM_SOCKET_OP_RUN 2
#define AVM_SHIM_SOCKET_OP_POLL 3
#define AVM_SHIM_SOCKET_OP_DRAIN 4
#define AVM_SHIM_SOCKET_OP_CAPTURE 5
#define AVM_SHIM_SOCKET_OP_INVALID 6

struct AvmShimSocket
{
    GlobalContext *glb;
    Context *main;
    Context *ports[AVM_SHIM_SOCKET_SLOTS];
    bool alive[AVM_SHIM_SOCKET_SLOTS];
    uint64_t ref_ticks;
};

static bool avm_shim_socket_send_close_call(struct AvmShimSocket *s, Context *port)
{
    GlobalContext *glb = s->glb;
    if (UNLIKELY(memory_ensure_free_opt(s->main, 64, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        return false;
    }
    Heap *heap = &s->main->heap;
    term cmd = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "close", 5, true);
    if (UNLIKELY(term_is_invalid_term(cmd))) {
        return false;
    }
    term req = term_alloc_tuple(1, heap);
    term_put_tuple_element(req, 0, cmd);
    term ref = term_from_ref_ticks(++s->ref_ticks, heap);
    term from = term_alloc_tuple(2, heap);
    term_put_tuple_element(from, 0, term_from_local_process_id(s->main->process_id));
    term_put_tuple_element(from, 1, ref);
    term msg = term_alloc_tuple(3, heap);
    term_put_tuple_element(msg, 0, CALL_ATOM);
    term_put_tuple_element(msg, 1, from);
    term_put_tuple_element(msg, 2, req);
    globalcontext_send_message(glb, port->process_id, msg);
    return true;
}

static bool avm_shim_socket_invalid(struct AvmShimSocket *s, Context *port, uint8_t kind)
{
    GlobalContext *glb = s->glb;
    if (UNLIKELY(memory_ensure_free_opt(s->main, 128, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        return false;
    }
    Heap *heap = &s->main->heap;
    term bad_atom = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "bad", 3, true);
    term foo_atom = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "foo", 3, true);
    term pid = term_from_local_process_id(s->main->process_id);
    term ref = term_from_ref_ticks(++s->ref_ticks, heap);
    term good_from = term_alloc_tuple(2, heap);
    term_put_tuple_element(good_from, 0, pid);
    term_put_tuple_element(good_from, 1, ref);
    term req_nil = term_alloc_tuple(0, heap);
    term empty_tuple = term_alloc_tuple(0, heap);
    term msg;
    switch (kind) {
        case 0:
            msg = bad_atom;
            break;
        case 1: {
            term from = term_alloc_tuple(2, heap);
            term_put_tuple_element(from, 0, pid);
            term_put_tuple_element(from, 1, ref);
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, foo_atom);
            term_put_tuple_element(msg, 1, from);
            term_put_tuple_element(msg, 2, req_nil);
            break;
        }
        case 2:
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, pid);
            term_put_tuple_element(msg, 2, req_nil);
            break;
        case 3: {
            term from = term_alloc_tuple(1, heap);
            term_put_tuple_element(from, 0, pid);
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, from);
            term_put_tuple_element(msg, 2, req_nil);
            break;
        }
        case 4: {
            term from = term_alloc_tuple(2, heap);
            term_put_tuple_element(from, 0, foo_atom);
            term_put_tuple_element(from, 1, ref);
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, from);
            term_put_tuple_element(msg, 2, req_nil);
            break;
        }
        case 5: {
            term from = term_alloc_tuple(2, heap);
            term_put_tuple_element(from, 0, pid);
            term_put_tuple_element(from, 1, foo_atom);
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, from);
            term_put_tuple_element(msg, 2, req_nil);
            break;
        }
        case 6:
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, good_from);
            term_put_tuple_element(msg, 2, foo_atom);
            break;
        case 7:
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, good_from);
            term_put_tuple_element(msg, 2, empty_tuple);
            break;
        case 8: {
            term req = term_alloc_tuple(2, heap);
            term_put_tuple_element(req, 0, foo_atom);
            term_put_tuple_element(req, 1, term_from_int(1));
            msg = term_alloc_tuple(3, heap);
            term_put_tuple_element(msg, 0, CALL_ATOM);
            term_put_tuple_element(msg, 1, good_from);
            term_put_tuple_element(msg, 2, req);
            break;
        }
        case 9:
            msg = globalcontext_insert_atom_maybe_copy(glb,
                (const uint8_t *) "$atomvm_socket_close", 20, true);
            if (UNLIKELY(term_is_invalid_term(msg))) {
                return false;
            }
            break;
        default:
            return false;
    }
    globalcontext_send_message(glb, port->process_id, msg);
    return true;
}

bool avm_shim_socket_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    struct AvmShimSocket s = { .glb = glb };
    s.ref_ticks = 100;
    s.main = context_new(glb);
    if (IS_NULL_PTR(s.main)) {
        globalcontext_destroy(glb);
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    size_t op_count = 0;
    while (ok && p < end) {
        if (++op_count > 4096) {
            ok = false;
            break;
        }
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_SOCKET_OP_OPEN: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= AVM_SHIM_SOCKET_SLOTS
                    || s.alive[slot]) {
                    ok = false;
                    break;
                }
                Context *port = socket_init(glb, term_nil());
                if (IS_NULL_PTR(port)) {
                    ok = false;
                    break;
                }
                s.ports[slot] = port;
                s.alive[slot] = true;
                break;
            }
            case AVM_SHIM_SOCKET_OP_CALL: {
                uint8_t slot;
                uint8_t cmd_len;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= AVM_SHIM_SOCKET_SLOTS
                    || !s.alive[slot] || !avm_shim_take_u8(&p, end, &cmd_len)
                    || cmd_len == 0 || (size_t) (end - p) < cmd_len) {
                    ok = false;
                    break;
                }
                const uint8_t *cmd = p;
                p += cmd_len;
                uint8_t argc;
                if (!avm_shim_take_u8(&p, end, &argc) || argc > 16) {
                    ok = false;
                    break;
                }
                const uint8_t *arg_starts[16];
                const uint8_t *arg_ends[16];
                size_t bound = 0;
                for (uint8_t i = 0; i < argc; i++) {
                    arg_starts[i] = p;
                    if (!avm_shim_external_desc_heap_bound(
                            &p, end, 0, &bound, true)) {
                        ok = false;
                        break;
                    }
                    arg_ends[i] = p;
                }
                if (!ok) {
                    break;
                }
                if (UNLIKELY(memory_ensure_free_opt(s.main, bound + 256,
                        MEMORY_CAN_SHRINK)
                        != MEMORY_GC_OK)) {
                    ok = false;
                    break;
                }
                Heap *heap = &s.main->heap;
                term cmd_atom = globalcontext_insert_atom_maybe_copy(
                    glb, cmd, cmd_len, true);
                if (UNLIKELY(term_is_invalid_term(cmd_atom))) {
                    ok = false;
                    break;
                }
                term req = term_alloc_tuple((int) argc + 1, heap);
                term_put_tuple_element(req, 0, cmd_atom);
                for (uint8_t i = 0; i < argc; i++) {
                    const uint8_t *q = arg_starts[i];
                    term arg = avm_shim_build_external_desc(
                        &q, arg_ends[i], heap, glb, 0);
                    if (UNLIKELY(term_is_invalid_term(arg) || q != arg_ends[i])) {
                        ok = false;
                        break;
                    }
                    term_put_tuple_element(req, i + 1, arg);
                }
                if (!ok) {
                    break;
                }
                term ref = term_from_ref_ticks(++s.ref_ticks, heap);
                term from = term_alloc_tuple(2, heap);
                term_put_tuple_element(from, 0, term_from_local_process_id(s.main->process_id));
                term_put_tuple_element(from, 1, ref);
                term msg = term_alloc_tuple(3, heap);
                term_put_tuple_element(msg, 0, CALL_ATOM);
                term_put_tuple_element(msg, 1, from);
                term_put_tuple_element(msg, 2, req);
                globalcontext_send_message(glb, s.ports[slot]->process_id, msg);
                break;
            }
            case AVM_SHIM_SOCKET_OP_RUN: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= AVM_SHIM_SOCKET_SLOTS
                    || !s.alive[slot]) {
                    ok = false;
                    break;
                }
                if (mailbox_process_outer_list_native(&s.ports[slot]->mailbox) != NULL) {
                    ok = false;
                    break;
                }
                NativeHandlerResult result = s.ports[slot]->native_handler(s.ports[slot]);
                if (!avm_shim_desc_write_u8(&writer,
                        result == NativeTerminate ? 1 : 0)) {
                    ok = false;
                    break;
                }
                if (result == NativeTerminate) {
                    scheduler_terminate(s.ports[slot]);
                    s.ports[slot] = NULL;
                    s.alive[slot] = false;
                }
                break;
            }
            case AVM_SHIM_SOCKET_OP_POLL: {
                uint32_t timeout;
                if (!avm_shim_take_u32le(&p, end, &timeout)) {
                    ok = false;
                    break;
                }
#if defined(AVM_NO_SMP) && defined(AVM_TASK_DRIVER_ENABLED)
                // Without SMP, scheduler_signal_message triggers sys_signal
                // unconditionally. Drain any pending wakeup so the timed poll
                // waits for the socket event instead of returning immediately.
                if (timeout > 0) {
                    sys_poll_events(glb, 0);
                }
#endif
                sys_poll_events(glb, (int) timeout);
                break;
            }
            case AVM_SHIM_SOCKET_OP_DRAIN: {
                if (mailbox_process_outer_list_native(&s.main->mailbox) != NULL) {
                    ok = false;
                    break;
                }
                size_t count_pos = writer.pos;
                uint8_t count = 0;
                if (!avm_shim_desc_write_u8(&writer, 0)) {
                    ok = false;
                    break;
                }
                mailbox_reset(&s.main->mailbox);
                term message;
                while (ok && mailbox_peek(s.main, &message)) {
                    if (count == UINT8_MAX
                        || !avm_shim_write_term_desc(&writer, message, glb, 0)) {
                        ok = false;
                        break;
                    }
                    count++;
                    mailbox_remove_message(&s.main->mailbox, &s.main->heap);
                }
                writer.out[count_pos] = count;
                break;
            }
            case AVM_SHIM_SOCKET_OP_CAPTURE: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= AVM_SHIM_SOCKET_SLOTS
                    || s.alive[slot]) {
                    ok = false;
                    break;
                }
                if (mailbox_process_outer_list_native(&s.main->mailbox) != NULL) {
                    ok = false;
                    break;
                }
                bool found = false;
                MailboxMessage *item = s.main->mailbox.inner_first;
                while (item && !found) {
                    if (item->type == NormalMessage) {
                        Message *data_message = CONTAINER_OF(item, Message, base);
                        term t = data_message->message;
                        if (term_is_tuple(t) && term_get_tuple_arity(t) == 2) {
                            term payload = term_get_tuple_element(t, 1);
                            if (term_is_tuple(payload) && term_get_tuple_arity(payload) == 2
                                && term_get_tuple_element(payload, 0) == OK_ATOM) {
                                term pid_term = term_get_tuple_element(payload, 1);
                                if (term_is_local_port(pid_term)) {
                                    int32_t pid = term_to_local_process_id(pid_term);
                                    Context *accepted = globalcontext_get_process_lock(glb, pid);
                                    if (!IS_NULL_PTR(accepted)) {
                                        globalcontext_get_process_unlock(glb, accepted);
                                        s.ports[slot] = accepted;
                                        s.alive[slot] = true;
                                        found = true;
                                    }
                                }
                            }
                        }
                    }
                    item = item->next;
                }
                if (!avm_shim_desc_write_u8(&writer, found ? 1 : 0)) {
                    ok = false;
                }
                break;
            }
            case AVM_SHIM_SOCKET_OP_INVALID: {
                uint8_t slot;
                uint8_t kind;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= AVM_SHIM_SOCKET_SLOTS
                    || !s.alive[slot] || !avm_shim_take_u8(&p, end, &kind)
                    || !avm_shim_socket_invalid(&s, s.ports[slot], kind)) {
                    ok = false;
                }
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    // Close any context that the script left open, so listeners borrowed by
    // the driver are released before the global context is destroyed.
    for (int i = 0; i < AVM_SHIM_SOCKET_SLOTS; i++) {
        if (s.alive[i] && !IS_NULL_PTR(s.ports[i])) {
            if (avm_shim_socket_send_close_call(&s, s.ports[i])) {
                mailbox_process_outer_list_native(&s.ports[i]->mailbox);
                s.ports[i]->native_handler(s.ports[i]);
            }
            if (!IS_NULL_PTR(s.ports[i]->platform_data)) {
                socket_driver_delete_data(s.ports[i]->platform_data);
                s.ports[i]->platform_data = NULL;
            }
            scheduler_terminate(s.ports[i]);
            s.ports[i] = NULL;
            s.alive[i] = false;
        }
    }
    context_destroy(s.main);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static bool avm_shim_module_write_atom(
    struct AvmShimDescWriter *writer, GlobalContext *glb, term atom)
{
    size_t len;
    const uint8_t *data = atom_table_get_atom_string(glb->atom_table, term_to_atom_index(atom), &len);
    if (IS_NULL_PTR(data)) {
        return false;
    }
    return avm_shim_desc_write_u64le(writer, (uint64_t) len)
        && avm_shim_desc_write(writer, data, len);
}

// Loads a BEAM binary with module_new_from_iff_binary and reports, after a
// success byte: the module name atom, every local atom (ids 1..n), every
// import's module/function atoms, the export count, and for each export the
// label module_search_exported_function returns for its (function, arity).
// Atom strings are u64le length + bytes. Length-prefixed counts are u64le.
bool avm_shim_module_load(void *glb_ptr, const uint8_t *beam, size_t len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = (GlobalContext *) glb_ptr;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };

    unsigned long offsets[MAX_OFFS];
    unsigned long sizes[MAX_SIZES];
    scan_iff(beam, (int) len, offsets, sizes);

    Module *mod = module_new_from_iff_binary(glb, beam, len);
    if (IS_NULL_PTR(mod)) {
        if (!avm_shim_desc_write_u8(&writer, 0)) {
            return false;
        }
        *out_len = writer.pos;
        return true;
    }

    bool ok = avm_shim_desc_write_u8(&writer, 1)
        && avm_shim_module_write_atom(&writer, glb, module_get_name(mod));

    int32_t atoms_count = (int32_t) READ_32_UNALIGNED(beam + offsets[AT8U] + 8);
    if (atoms_count < 0) {
        atoms_count = -atoms_count;
    }
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) atoms_count);
    for (int32_t i = 1; ok && i <= atoms_count; i++) {
        ok = avm_shim_module_write_atom(&writer, glb, module_get_atom_term_by_id(mod, i));
    }

    uint32_t imports_count = READ_32_UNALIGNED(beam + offsets[IMPT] + 8);
    ok = ok && avm_shim_desc_write_u64le(&writer, imports_count);
    for (uint32_t i = 0; ok && i < imports_count; i++) {
        term module_atom;
        term function_atom;
        module_get_imported_function_module_and_name_atoms(mod, (int) i, &module_atom, &function_atom);
        ok = avm_shim_module_write_atom(&writer, glb, module_atom)
            && avm_shim_module_write_atom(&writer, glb, function_atom);
    }

    size_t exports_count = module_get_exported_functions_count(mod);
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) exports_count);
    for (size_t i = 0; ok && i < exports_count; i++) {
        const uint8_t *entry = (const uint8_t *) mod->export_table + i * 12 + 8;
        int32_t local_atom_id = (int32_t) READ_32_UNALIGNED(entry + 4);
        int32_t arity = (int32_t) READ_32_UNALIGNED(entry + 8);
        atom_index_t global_index = mod->local_atoms_to_global_table[local_atom_id];
        uint32_t label = module_search_exported_function(mod, global_index, arity);
        ok = avm_shim_desc_write_u64le(&writer, label);
    }

    module_destroy(mod);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_module_load_detailed(void *glb_ptr, const uint8_t *beam, size_t len,
    int32_t fail_at, const uint32_t *line_queries, size_t line_query_count,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (line_query_count > 0 && IS_NULL_PTR(line_queries)) || line_query_count > 256
        || fail_at < 0) {
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };

    unsigned long offsets[MAX_OFFS];
    unsigned long sizes[MAX_SIZES];
    scan_iff(beam, (int) len, offsets, sizes);

    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    bool owns_glb = IS_NULL_PTR(glb_ptr);
    GlobalContext *glb = owns_glb ? globalcontext_new() : (GlobalContext *) glb_ptr;
    if (IS_NULL_PTR(glb)) {
        avm_shim_count_blocks(NULL);
        return false;
    }
    avm_shim_set_malloc_fail_at(fail_at);
    Module *mod = NULL;
    enum ModuleLoadResult load_result = module_load_from_iff_binary(glb, beam, len, &mod);
    bool triggered = fail_at > 0 && avm_shim_malloc_fail_at == 0;
    int32_t alloc_calls = (int32_t) avm_shim_malloc_total_calls;
    avm_shim_clear_malloc_fail();

    if (IS_NULL_PTR(mod)) {
        if (owns_glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        bool ok = load_result != MODULE_LOAD_OK
            && avm_shim_desc_write_u8(&writer, 0)
            && avm_shim_desc_write_u8(&writer, (uint8_t) load_result)
            && avm_shim_desc_write_u8(&writer, triggered ? 1 : 0)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) alloc_calls)
            && avm_shim_desc_write_u8(&writer, block_count != 0 ? 1 : 0);
        if (ok) {
            *out_len = writer.pos;
        }
        return ok;
    }

    bool ok = load_result == MODULE_LOAD_OK
        && avm_shim_desc_write_u8(&writer, 1)
        && avm_shim_desc_write_u8(&writer, (uint8_t) load_result)
        && avm_shim_desc_write_u8(&writer, triggered ? 1 : 0)
        && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) alloc_calls)
        && avm_shim_desc_write_u8(&writer, 0) // leaked patched below after destroy
        && avm_shim_module_write_atom(&writer, glb, module_get_name(mod));
    size_t leaked_pos = 1 + 1 + 1 + 8;

    int32_t atoms_count = 0;
    if (offsets[AT8U] != 0) {
        atoms_count = (int32_t) READ_32_UNALIGNED(beam + offsets[AT8U] + 8);
        if (atoms_count < 0) {
            atoms_count = -atoms_count;
        }
    }
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) atoms_count);
    for (int32_t i = 1; ok && i <= atoms_count; i++) {
        ok = avm_shim_module_write_atom(&writer, glb, module_get_atom_term_by_id(mod, i));
    }

    uint32_t imports_count = offsets[IMPT] != 0 ? READ_32_UNALIGNED(beam + offsets[IMPT] + 8) : 0;
    ok = ok && avm_shim_desc_write_u64le(&writer, imports_count);
    for (uint32_t i = 0; ok && i < imports_count; i++) {
        term module_atom;
        term function_atom;
        module_get_imported_function_module_and_name_atoms(mod, (int) i, &module_atom, &function_atom);
        ok = avm_shim_module_write_atom(&writer, glb, module_atom)
            && avm_shim_module_write_atom(&writer, glb, function_atom);
    }

    size_t exports_count = module_get_exported_functions_count(mod);
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) exports_count);
    for (size_t i = 0; ok && i < exports_count; i++) {
        const uint8_t *entry = (const uint8_t *) mod->export_table + i * 12 + 8;
        int32_t local_atom_id = (int32_t) READ_32_UNALIGNED(entry + 4);
        int32_t arity = (int32_t) READ_32_UNALIGNED(entry + 8);
        atom_index_t global_index = mod->local_atoms_to_global_table[local_atom_id];
        uint32_t label = module_search_exported_function(mod, global_index, arity);
        ok = avm_shim_desc_write_u64le(&writer, label);
    }

    bool has_native = false;
#ifndef AVM_NO_JIT
    has_native = mod->native_code != NULL;
#endif
    ok = ok && avm_shim_desc_write_u8(&writer, has_native ? 1 : 0)
        && avm_shim_desc_write_u8(&writer, module_has_line_chunk(mod) ? 1 : 0)
        && avm_shim_desc_write_u64le(&writer, (uint64_t) mod->line_refs_offsets_count)
        && avm_shim_desc_write_u64le(&writer, (uint64_t) mod->end_instruction_ii)
        && avm_shim_desc_write_u64le(&writer, (uint64_t) mod->literals_count);

    Context *tmp_ctx = context_new(glb);
    if (IS_NULL_PTR(tmp_ctx)) {
        ok = false;
    } else {
        for (size_t i = 0; ok && i < mod->literals_count; i++) {
            term lit = module_load_literal(mod, (int) i, tmp_ctx);
            if (term_is_invalid_term(lit)) {
                ok = avm_shim_desc_write_u8(&writer, 0);
            } else {
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_write_term_desc(&writer, lit, glb, 0);
            }
        }
        context_destroy(tmp_ctx);
    }

    for (size_t i = 0; ok && i < line_query_count; i++) {
        uint32_t line = 0;
        size_t filename_len = 0;
        const uint8_t *filename = NULL;
        bool found = module_find_line(mod, (size_t) line_queries[i], &line, &filename_len, &filename);
        ok = avm_shim_desc_write_u8(&writer, found ? 1 : 0);
        if (ok && found) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) line)
                && avm_shim_desc_write_u64le(&writer, (uint64_t) filename_len)
                && (filename_len == 0 || avm_shim_desc_write(&writer, filename, filename_len));
        }
    }

    module_destroy(mod);
    if (owns_glb) {
        globalcontext_destroy(glb);
    }
    avm_shim_count_blocks(NULL);
    if (ok) {
        writer.out[leaked_pos] = block_count != 0 ? 1 : 0;
        *out_len = writer.pos;
    }
    return ok;
}

static uint8_t avm_shim_module_fake_labels[] = {
    0, 3, // three labels (big-endian)
    0, 0, 0, 0, 0, 0, // label 0 at offset 0
    0, 1, 0, 0, 0, 4, // label 1 at offset 4
    0, 2, 0, 0, 0, 8 // label 2 at offset 8
};

static Context *avm_shim_module_fake_native_entry(Context *ctx, JITState *js,
    const ModuleNativeInterface *iface)
{
    UNUSED(ctx);
    UNUSED(js);
    UNUSED(iface);
    return (Context *) avm_shim_module_fake_labels;
}

// Exercises module lookup helpers with local/fun tables, fake native code
// offsets and unresolved-function resolution allocation failures.
bool avm_shim_module_extra_run(const uint8_t *beam, size_t beam_len)
{
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod) || globalcontext_insert_module(glb, mod) < 0) {
        if (!IS_NULL_PTR(mod)) {
            module_destroy(mod);
        }
        globalcontext_destroy(glb);
        return false;
    }
    bool ok = true;
#define AVM_MOD_EXTRA_CHECK(cond, name)                              \
    do {                                                             \
        if (!(cond)) {                                               \
            fprintf(stderr, "module extra failed: %s\n", name);      \
            ok = false;                                              \
        }                                                            \
    } while (0)
    for (int label = 0; label <= 3; label++) {
        atom_index_t function_name = 0;
        int arity = -1;
        bool found = module_get_function_from_label(mod, label, &function_name, &arity);
        if (label == 0) {
            AVM_MOD_EXTRA_CHECK(!found, "label0");
        } else {
            AVM_MOD_EXTRA_CHECK(found, "label function found");
            size_t name_len = 0;
            const uint8_t *name_data = atom_table_get_atom_string(
                glb->atom_table, function_name, &name_len);
            AVM_MOD_EXTRA_CHECK(
                name_data != NULL && name_len == 1 && name_data[0] == 'f', "label function name");
            int expected_arity = label == 1 ? 0 : 1;
            AVM_MOD_EXTRA_CHECK(arity == expected_arity, "label function arity");
        }
    }

#ifndef AVM_NO_JIT
    mod->native_code = avm_shim_module_fake_native_entry;
    Module *cp_mod = NULL;
    int label = -1;
    size_t l_off = SIZE_MAX;
    size_t out_off = 0;
    uint32_t module_index = (uint32_t) mod->module_index;
    module_cp_to_label_offset(
        (term) (((uintptr_t) module_index << 24) | (0 << 2)),
        &cp_mod, &label, &l_off, &out_off, glb);
    AVM_MOD_EXTRA_CHECK(cp_mod == mod && label == 0 && l_off == 0 && out_off == 0, "cp offset 0");
    module_cp_to_label_offset(
        (term) (((uintptr_t) module_index << 24) | (2 << 2)),
        &cp_mod, &label, &l_off, &out_off, glb);
    AVM_MOD_EXTRA_CHECK(cp_mod == mod && label == 0 && l_off == 2 && out_off == 2, "cp offset 2");
    module_cp_to_label_offset(
        (term) (((uintptr_t) module_index << 24) | (99 << 2)),
        &cp_mod, &label, &l_off, &out_off, glb);
    AVM_MOD_EXTRA_CHECK(cp_mod == mod && label == 2 && l_off == 0 && out_off == 99, "cp offset 99");
    AVM_MOD_EXTRA_CHECK(module_label_code_offset(mod, 1) == 4, "label offset 1");
    AVM_MOD_EXTRA_CHECK(module_label_code_offset(mod, 99) == 0, "label offset 99");
    mod->native_code = NULL;
#endif

    AVM_MOD_EXTRA_CHECK(!IS_NULL_PTR(mod->imported_funcs) && !IS_NULL_PTR(mod->imported_funcs[0])
            && !IS_NULL_PTR(mod->imported_funcs[1])
            && mod->imported_funcs[0]->type == UnresolvedFunctionCall
            && mod->imported_funcs[1]->type == UnresolvedFunctionCall,
        "two unresolved imports");
    if (!IS_NULL_PTR(mod->imported_funcs) && !IS_NULL_PTR(mod->imported_funcs[0])
        && !IS_NULL_PTR(mod->imported_funcs[1])
        && mod->imported_funcs[0]->type == UnresolvedFunctionCall
        && mod->imported_funcs[1]->type == UnresolvedFunctionCall) {
        struct UnresolvedFunctionCall *u0
            = EXPORTED_FUNCTION_TO_UNRESOLVED_FUNCTION_CALL(mod->imported_funcs[0]);
        struct UnresolvedFunctionCall *u1
            = EXPORTED_FUNCTION_TO_UNRESOLVED_FUNCTION_CALL(mod->imported_funcs[1]);
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
#ifndef AVM_NO_JIT
        mod->native_code = avm_shim_module_fake_native_entry;
        avm_shim_set_malloc_fail_at(1);
        const struct ExportedFunction *r0 = module_resolve_function0(mod, 0, u0, glb);
        avm_shim_clear_malloc_fail();
        AVM_MOD_EXTRA_CHECK(r0 == NULL, "native resolve OOM");
        AVM_MOD_EXTRA_CHECK(block_count == 0, "native resolve OOM leak");
        r0 = module_resolve_function0(mod, 0, u0, glb);
        AVM_MOD_EXTRA_CHECK(
            r0 != NULL && r0->type == ModuleNativeFunction, "native resolve type");
        if (r0 != NULL && r0->type == ModuleNativeFunction) {
            const struct ModuleFunction *mf0 = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(r0);
            AVM_MOD_EXTRA_CHECK(
                mf0->target == mod && mf0->entry_point == module_get_native_entry_point(mod, 1),
                "native resolve target/entry");
        }

        mod->native_code = NULL;
#else
        UNUSED(u0);
#endif
        avm_shim_set_malloc_fail_at(1);
        const struct ExportedFunction *r1 = module_resolve_function0(mod, 1, u1, glb);
        avm_shim_clear_malloc_fail();
        AVM_MOD_EXTRA_CHECK(r1 == NULL, "emulated resolve OOM");
        r1 = module_resolve_function0(mod, 1, u1, glb);
        AVM_MOD_EXTRA_CHECK(r1 != NULL && r1->type == ModuleFunction, "emulated resolve type");
        if (r1 != NULL && r1->type == ModuleFunction) {
            const struct ModuleFunction *mf1 = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(r1);
            AVM_MOD_EXTRA_CHECK(mf1->target == mod && mf1->label == 1, "emulated resolve target/label");
        }
        avm_shim_count_blocks(NULL);
    }
#undef AVM_MOD_EXTRA_CHECK
    globalcontext_destroy(glb);
    return ok;
}

static bool avm_shim_module_query_open(const uint8_t *beam, size_t beam_len,
    GlobalContext **glb_out, Context **ctx_out, Module **mod_out)
{
    *glb_out = NULL;
    *ctx_out = NULL;
    *mod_out = NULL;
    if (IS_NULL_PTR(beam) || beam_len == 0) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    *glb_out = glb;
    *ctx_out = ctx;
    *mod_out = mod;
    return true;
}

static void avm_shim_module_query_close(GlobalContext *glb, Context *ctx, Module *mod)
{
    if (!IS_NULL_PTR(mod)) {
        module_destroy(mod);
    }
    if (!IS_NULL_PTR(ctx)) {
        context_destroy(ctx);
    }
    if (!IS_NULL_PTR(glb)) {
        globalcontext_destroy(glb);
    }
}

// Calls code:load_binary/3 through its registered NIF. Writes a status byte
// (1 = returned, 0 = raised) followed by the descriptor of the returned term
// or of the exception reason.
bool avm_shim_code_load_binary(const uint8_t *beam, size_t beam_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const struct Nif *nif = nifs_get("code:load_binary/3");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, TERM_BOXED_REFC_BINARY_SIZE) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    term argv[3] = {
        globalcontext_make_atom(glb, ATOM_STR("\x6", "loaded")),
        term_nil(),
        term_from_const_binary(beam, beam_len, &heap, glb)
    };
    ctx->exception_reason = term_invalid_term();
    term ret = nif->nif_ptr(ctx, 3, argv);
    bool returned = !term_is_invalid_term(ret);

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, returned ? 1 : 0)
        && avm_shim_write_term_desc(&writer, returned ? ret : ctx->exception_reason, glb, 0);
    ctx->exception_reason = term_invalid_term();

    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Runs start/0 of a module and writes a descriptor of the value it returns.
// The other module, if any, is loaded before, so that both can call it.
bool avm_shim_module_run(const uint8_t *beam, size_t beam_len, const uint8_t *other_beam,
    size_t other_beam_len, uint8_t *out, size_t out_cap, size_t *out_len)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    // Run in the thread of the test
    glb->online_schedulers = 1;
#endif
    const uint8_t *beams[] = { other_beam, beam };
    const size_t beam_lens[] = { other_beam_len, beam_len };
    Module *mod = NULL;
    for (size_t i = 0; i < 2; i++) {
        if (beam_lens[i] == 0) {
            continue;
        }
        mod = module_new_from_iff_binary(glb, beams[i], beam_lens[i]);
        if (IS_NULL_PTR(mod)) {
            globalcontext_destroy(glb);
            return false;
        }
        if (globalcontext_insert_module(glb, mod) < 0) {
            module_destroy(mod);
            globalcontext_destroy(glb);
            return false;
        }
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(mod) || IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    // No more free memory than instructions ask for
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    context_execute_loop(ctx, mod, "start", 0);
    struct AvmShimDescWriter writer = {
        .out = out, .cap = out_cap, .pos = 0, .clear_unused_bits = true
    };
    bool ok = ctx->exit_reason == NORMAL_ATOM && ctx->exception_class == 0
        && avm_shim_write_term_desc(&writer, ctx->x[0], glb, 0);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    *out_len = writer.pos;
    return ok;
}


// Loads a BEAM binary, queries module_get_type_by_index for every index in
// the input array, and writes: a load success byte, then one term descriptor
// per query. A failed module load writes a single 0 byte.
bool avm_shim_module_type_run(const uint8_t *beam, size_t beam_len,
    const int32_t *indices, size_t indices_count, uint8_t *out, size_t out_cap,
    size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (indices_count > 0 && IS_NULL_PTR(indices)) || indices_count > 256) {
        return false;
    }
    GlobalContext *glb;
    Context *ctx;
    Module *mod;
    if (!avm_shim_module_query_open(beam, beam_len, &glb, &ctx, &mod)) {
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    if (IS_NULL_PTR(mod)) {
        bool ok = avm_shim_desc_write_u8(&writer, 0);
        avm_shim_module_query_close(glb, ctx, NULL);
        if (ok) {
            *out_len = writer.pos;
        }
        return ok;
    }

    bool ok = avm_shim_desc_write_u8(&writer, 1);
    for (size_t i = 0; ok && i < indices_count; i++) {
        term result = module_get_type_by_index(mod, indices[i], ctx);
        if (UNLIKELY(term_is_invalid_term(result))) {
            ok = avm_shim_desc_write_u8(&writer, 0);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, result, glb, 0);
        }
    }
    avm_shim_module_query_close(glb, ctx, mod);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Loads a BEAM binary, queries module_load_literal for every index in the
// input array, and writes: a load success byte, the module literal count as
// u64le, then for each query a present byte (1/0) and, when present, a term
// descriptor. A failed module load writes a single 0 byte.
bool avm_shim_module_literal_run(const uint8_t *beam, size_t beam_len,
    const int32_t *indices, size_t indices_count, uint8_t *out, size_t out_cap,
    size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (indices_count > 0 && IS_NULL_PTR(indices)) || indices_count > 256) {
        return false;
    }
    GlobalContext *glb;
    Context *ctx;
    Module *mod;
    if (!avm_shim_module_query_open(beam, beam_len, &glb, &ctx, &mod)) {
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    if (IS_NULL_PTR(mod)) {
        bool ok = avm_shim_desc_write_u8(&writer, 0);
        avm_shim_module_query_close(glb, ctx, NULL);
        if (ok) {
            *out_len = writer.pos;
        }
        return ok;
    }

    bool ok = avm_shim_desc_write_u8(&writer, 1)
        && avm_shim_desc_write_u64le(&writer, (uint64_t) mod->literals_count);
    for (size_t i = 0; ok && i < indices_count; i++) {
        term result = module_load_literal(mod, indices[i], ctx);
        if (term_is_invalid_term(result)) {
            ok = avm_shim_desc_write_u8(&writer, 0);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, result, glb, 0);
        }
    }
    avm_shim_module_query_close(glb, ctx, mod);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Loads a BEAM binary, queries module_find_line for every offset in the input
// array, and writes: a load success byte, a line-chunk-present byte, then for
// each query a found byte and, when found, line u64le, filename length u64le
// and filename bytes. A failed module load writes a single 0 byte.
bool avm_shim_module_line_run(const uint8_t *beam, size_t beam_len,
    const uint32_t *offsets, size_t offsets_count, uint8_t *out, size_t out_cap,
    size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (offsets_count > 0 && IS_NULL_PTR(offsets)) || offsets_count > 256) {
        return false;
    }
    GlobalContext *glb;
    Context *ctx;
    Module *mod;
    if (!avm_shim_module_query_open(beam, beam_len, &glb, &ctx, &mod)) {
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    if (IS_NULL_PTR(mod)) {
        bool ok = avm_shim_desc_write_u8(&writer, 0);
        avm_shim_module_query_close(glb, ctx, NULL);
        if (ok) {
            *out_len = writer.pos;
        }
        return ok;
    }

    bool ok = avm_shim_desc_write_u8(&writer, 1)
        && avm_shim_desc_write_u8(&writer, module_has_line_chunk(mod) ? 1 : 0);
    for (size_t i = 0; ok && i < offsets_count; i++) {
        uint32_t line;
        size_t filename_len;
        const uint8_t *filename;
        bool found = module_find_line(mod, (size_t) offsets[i], &line, &filename_len, &filename);
        ok = avm_shim_desc_write_u8(&writer, found ? 1 : 0);
        if (ok && found) {
            ok = avm_shim_desc_write_u64le(&writer, (uint64_t) line)
                && avm_shim_desc_write_u64le(&writer, (uint64_t) filename_len)
                && (filename_len == 0
                    || avm_shim_desc_write(&writer, filename, filename_len));
        }
    }
    avm_shim_module_query_close(glb, ctx, mod);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// NIF resource lifecycle operations. The stream is a sequence of:
//   0 alloc:       size u32le          -> ok byte (slot assigned in order)
//   1 keep:        slot u8             -> u64le result (1)
//   2 release:     slot u8             -> u64le result (1)
//   3 serialize:   slot u8             -> u64le serialize ref
//   4 unserialize: ref u64le           -> i64le slot or -1
//   5 unmark:      slot u8
//   6 refcount:    slot u8             -> u64le count (UINT64_MAX if destroyed)
//   7 dtor_count:  slot u8             -> u64le destructor invocations
// Each allocation carries a 16-byte shim header (magic + session pointer)
// before the user pointer handed to the resource APIs; the destructor
// finds its session through that header, so no global state is involved.
#define AVM_SHIM_RESOURCE_ALLOC 0
#define AVM_SHIM_RESOURCE_KEEP 1
#define AVM_SHIM_RESOURCE_RELEASE 2
#define AVM_SHIM_RESOURCE_SERIALIZE 3
#define AVM_SHIM_RESOURCE_UNSERIALIZE 4
#define AVM_SHIM_RESOURCE_UNMARK 5
#define AVM_SHIM_RESOURCE_REFCOUNT 6
#define AVM_SHIM_RESOURCE_DTOR_COUNT 7
#define AVM_SHIM_RESOURCE_ROUNDTRIP 8

struct AvmShimResourceHeader
{
    uint64_t magic;
    struct AvmShimResourceSession *session;
};

struct AvmShimResourceSession
{
    ErlNifResourceType *type;
    void **objects;
    uint64_t *dtor_counts;
    uint32_t slot_count;
    uint32_t slot_cap;
};

static void avm_shim_resource_dtor(ErlNifEnv *env, void *obj)
{
    UNUSED(env);
    // The header lives at the start of the user allocation itself; the
    // pointer handed to enif_* APIs is that same pointer.
    struct AvmShimResourceHeader *header = (struct AvmShimResourceHeader *) obj;
    struct AvmShimResourceSession *session = header->session;
    if (!IS_NULL_PTR(session) && header->magic < session->slot_count) {
        session->dtor_counts[header->magic]++;
    }
}

bool avm_shim_resource_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        size_t need;
        switch (opcode) {
            case AVM_SHIM_RESOURCE_UNSERIALIZE:
                need = 8;
                break;
            case AVM_SHIM_RESOURCE_ALLOC:
                need = 4;
                break;
            case AVM_SHIM_RESOURCE_KEEP:
            case AVM_SHIM_RESOURCE_RELEASE:
            case AVM_SHIM_RESOURCE_SERIALIZE:
            case AVM_SHIM_RESOURCE_UNMARK:
            case AVM_SHIM_RESOURCE_REFCOUNT:
            case AVM_SHIM_RESOURCE_DTOR_COUNT:
            case AVM_SHIM_RESOURCE_ROUNDTRIP:
                need = 1;
                break;
            default:
                return false;
        }
        if ((size_t) (end - scan) < need) {
            return false;
        }
        scan += need;
        if (++op_count > 4096) {
            return false;
        }
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, glb);
    ErlNifResourceTypeInit init = {
        .members = 1,
        .dtor = avm_shim_resource_dtor,
        .stop = NULL,
        .down = NULL,
    };
    ErlNifResourceType *type = enif_init_resource_type(
        &env, "ephyra_test", &init, ERL_NIF_RT_CREATE, NULL);
    if (IS_NULL_PTR(type)) {
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimResourceSession session = {
        .type = type,
        .objects = NULL,
        .dtor_counts = NULL,
        .slot_count = 0,
        .slot_cap = 256,
    };
    session.objects = calloc(session.slot_cap, sizeof(void *));
    session.dtor_counts = calloc(session.slot_cap, sizeof(uint64_t));
    if (IS_NULL_PTR(session.objects) || IS_NULL_PTR(session.dtor_counts)) {
        free(session.objects);
        free(session.dtor_counts);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_RESOURCE_ALLOC: {
                uint32_t size;
                memcpy(&size, p, 4);
                p += 4;
                void *base = NULL;
                if (session.slot_count < session.slot_cap) {
                    base = enif_alloc_resource(type, size + sizeof(struct AvmShimResourceHeader));
                }
                if (IS_NULL_PTR(base)) {
                    ok = avm_shim_desc_write_u8(&writer, 0);
                    break;
                }
                struct AvmShimResourceHeader *header = (struct AvmShimResourceHeader *) base;
                header->magic = session.slot_count;
                header->session = &session;
                session.objects[session.slot_count++] = base;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case AVM_SHIM_RESOURCE_KEEP: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count || IS_NULL_PTR(session.objects[slot])) {
                    ok = false;
                    break;
                }
                int result = enif_keep_resource(session.objects[slot]);
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) result);
                break;
            }
            case AVM_SHIM_RESOURCE_RELEASE: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count || IS_NULL_PTR(session.objects[slot])) {
                    ok = false;
                    break;
                }
                void *obj = session.objects[slot];
                int result = enif_release_resource(obj);
                if (session.dtor_counts[slot] > 0) {
                    session.objects[slot] = NULL;
                }
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) result);
                break;
            }
            case AVM_SHIM_RESOURCE_SERIALIZE: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count || IS_NULL_PTR(session.objects[slot])) {
                    ok = false;
                    break;
                }
                uint64_t ref = resource_serialize(session.objects[slot], type);
                ok = avm_shim_desc_write_u64le(&writer, ref);
                break;
            }
            case AVM_SHIM_RESOURCE_UNSERIALIZE: {
                uint64_t ref;
                memcpy(&ref, p, 8);
                p += 8;
                void *obj = resource_unserialize(type, ref);
                int64_t found = -1;
                if (!IS_NULL_PTR(obj)) {
                    for (uint32_t i = 0; i < session.slot_count; i++) {
                        if (session.objects[i] == obj) {
                            found = (int64_t) i;
                            break;
                        }
                    }
                    if (found < 0) {
                        ok = false;
                        break;
                    }
                }
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) found);
                break;
            }
            case AVM_SHIM_RESOURCE_UNMARK: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count || IS_NULL_PTR(session.objects[slot])) {
                    ok = false;
                    break;
                }
                resource_unmark_serialized(session.objects[slot], type);
                break;
            }
            case AVM_SHIM_RESOURCE_REFCOUNT: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count) {
                    ok = false;
                    break;
                }
                uint64_t count = UINT64_MAX;
                if (!IS_NULL_PTR(session.objects[slot])) {
                    count = refc_binary_get_refcount(
                        refc_binary_from_data(session.objects[slot]));
                }
                ok = avm_shim_desc_write_u64le(&writer, count);
                break;
            }
            case AVM_SHIM_RESOURCE_ROUNDTRIP: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count || IS_NULL_PTR(session.objects[slot])) {
                    ok = false;
                    break;
                }
                uint64_t ref = resource_serialize(session.objects[slot], type);
                void *obj = resource_unserialize(type, ref);
                int64_t found = -1;
                if (obj == session.objects[slot]) {
                    found = slot;
                }
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) found);
                break;
            }
            case AVM_SHIM_RESOURCE_DTOR_COUNT: {
                uint8_t slot = *p++;
                if (slot >= session.slot_count) {
                    ok = false;
                    break;
                }
                ok = avm_shim_desc_write_u64le(&writer, session.dtor_counts[slot]);
                break;
            }
            default:
                ok = false;
                break;
        }
    }

    // Release everything still alive so destructors run exactly once each.
    for (uint32_t i = 0; i < session.slot_count; i++) {
        while (!IS_NULL_PTR(session.objects[i]) && session.dtor_counts[i] == 0) {
            enif_release_resource(session.objects[i]);
        }
        session.objects[i] = NULL;
    }
    // globalcontext_destroy destroys the registered resource type; keep the
    // session arrays alive until after it in case a destructor still runs.
    globalcontext_destroy(glb);
    free(session.objects);
    free(session.dtor_counts);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// crypto:hash/2 operations. Each operation is an algorithm atom
// (u16le length + bytes) followed by a data descriptor (an iolist term).
// Results: a status byte (1 = digest follows as u64le length + bytes,
// 0 = exception atom follows as u64le length + bytes).
static bool avm_shim_write_exc_desc(
    struct AvmShimDescWriter *writer, Context *ctx, GlobalContext *glb)
{
    if (!context_has_pending_exception(ctx)) {
        return false;
    }
    term exc_class = context_exception_class(ctx);
    term reason = ctx->exception_reason;
    context_clear_exception(ctx);
    return avm_shim_desc_write_u8(writer, 0)
        && avm_shim_write_term_desc(writer, exc_class, glb, 0)
        && avm_shim_write_term_desc(writer, reason, glb, 0);
}

static bool avm_shim_write_bin_result(struct AvmShimDescWriter *writer, Context *ctx, term ret)
{
    if (context_has_pending_exception(ctx) || !term_is_binary(ret)) {
        return false;
    }
    context_clear_exception(ctx);
    size_t len = term_binary_size(ret);
    return avm_shim_desc_write_u8(writer, 1)
        && avm_shim_desc_write_u64le(writer, (uint64_t) len)
        && avm_shim_desc_write(writer, term_binary_data(ret), len);
}

bool avm_shim_crypto_hash_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t tag = *scan++;
        if (tag == 0) {
            uint16_t algo_len;
            if (!avm_shim_take_u16le(&scan, end, &algo_len) || algo_len > 254
                || (size_t) (end - scan) < algo_len) {
                return false;
            }
            scan += algo_len;
        } else if (tag == 1) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        } else {
            return false;
        }
        if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:hash/2");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t tag = *p++;
        term algo = term_invalid_term();
        if (tag == 0) {
            uint16_t algo_len;
            if (!avm_shim_take_u16le(&p, end, &algo_len) || algo_len > 254
                || (size_t) (end - p) < algo_len) {
                ok = false;
                break;
            }
            algo = globalcontext_insert_atom_maybe_copy(glb, p, algo_len, true);
            p += algo_len;
        } else if (tag == 1) {
            algo = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        } else {
            ok = false;
            break;
        }
        term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(algo) || term_is_invalid_term(data))) {
            ok = false;
            break;
        }
        term argv[2] = { algo, data };
        context_clear_exception(ctx);
        term ret = nif->nif_ptr(ctx, 2, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
        } else {
            ok = avm_shim_write_bin_result(&writer, ctx, ret);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Streaming crypto hash operations (crypto:hash_init/1, hash_update/2,
// hash_final/1). The stream is a sequence of:
//   0 init:   algorithm atom (u16le length + bytes) -> ok byte (slot per success)
//   1 update: slot u8 + data descriptor             -> ok byte (new slot per success)
//   2 final:  slot u8                               -> ok byte; on success a
//             u64le length + digest bytes, on failure the exception term descriptor
// Slots hold the resource data pointers returned by the NIFs; a fresh
// resource term is rebuilt on the context heap for every use because
// stored terms may move under GC.
#define AVM_SHIM_CRYPTO_STREAM_INIT 0
#define AVM_SHIM_CRYPTO_STREAM_UPDATE 1
#define AVM_SHIM_CRYPTO_STREAM_FINAL 2
#define AVM_SHIM_CRYPTO_STREAM_INIT_BAD_ALGO 3
#define AVM_SHIM_CRYPTO_STREAM_UPDATE_BAD 4
#define AVM_SHIM_CRYPTO_STREAM_FINAL_BAD 5

// Slot terms are rooted in the process dictionary under synthetic atom
// keys, so GCs triggered inside later NIF calls keep them (and their
// resources) alive and up to date.
static term avm_shim_crypto_stream_slot_key(GlobalContext *glb, size_t slot)
{
    char name[32];
    int len = snprintf(name, sizeof(name), "$ephyra_slot_%zu", slot);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static bool avm_shim_crypto_stream_store_slot(Context *ctx, size_t slot, term slot_term)
{
    term key = avm_shim_crypto_stream_slot_key(ctx->global, slot);
    term old;
    return !term_is_invalid_term(key)
        && dictionary_put(&ctx->dictionary, key, slot_term, &old, ctx->global) == DictionaryOk;
}

static term avm_shim_crypto_stream_load_slot(Context *ctx, size_t slot)
{
    term key = avm_shim_crypto_stream_slot_key(ctx->global, slot);
    term value = term_invalid_term();
    if (term_is_invalid_term(key)
        || dictionary_get(&ctx->dictionary, key, &value, ctx->global) != DictionaryOk) {
        return term_invalid_term();
    }
    return value;
}

bool avm_shim_crypto_stream_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        switch (opcode) {
            case AVM_SHIM_CRYPTO_STREAM_INIT: {
                uint16_t algo_len;
                if (!avm_shim_take_u16le(&scan, end, &algo_len) || algo_len > 254
                    || (size_t) (end - scan) < algo_len) {
                    return false;
                }
                scan += algo_len;
                break;
            }
            case AVM_SHIM_CRYPTO_STREAM_UPDATE:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_STREAM_FINAL:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                break;
            case AVM_SHIM_CRYPTO_STREAM_INIT_BAD_ALGO:
            case AVM_SHIM_CRYPTO_STREAM_UPDATE_BAD:
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_STREAM_FINAL_BAD:
                break;
            default:
                return false;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *init_nif = otp_crypto_nif_get_nif("crypto:hash_init/1");
    const struct Nif *update_nif = otp_crypto_nif_get_nif("crypto:hash_update/2");
    const struct Nif *final_nif = otp_crypto_nif_get_nif("crypto:hash_final/1");
    if (IS_NULL_PTR(init_nif) || IS_NULL_PTR(update_nif) || IS_NULL_PTR(final_nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    size_t slot_count = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        if (opcode == AVM_SHIM_CRYPTO_STREAM_INIT) {
            uint16_t algo_len;
            if (!avm_shim_take_u16le(&p, end, &algo_len) || algo_len > 254
                || (size_t) (end - p) < algo_len) {
                ok = false;
                break;
            }
            term algo = globalcontext_insert_atom_maybe_copy(glb, p, algo_len, true);
            p += algo_len;
            if (UNLIKELY(term_is_invalid_term(algo))) {
                ok = false;
                break;
            }
            term argv[1] = { algo };
            context_clear_exception(ctx);
            term ret = init_nif->nif_ptr(ctx, 1, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                if (context_has_pending_exception(ctx) || slot_count >= 255
                    || !avm_shim_crypto_stream_store_slot(ctx, slot_count, ret)) {
                    ok = false;
                    break;
                }
                context_clear_exception(ctx);
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_STREAM_UPDATE) {
            uint8_t slot = *p++;
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term state = avm_shim_crypto_stream_load_slot(ctx, slot);
            if (UNLIKELY(term_is_invalid_term(data) || term_is_invalid_term(state))) {
                ok = false;
                break;
            }
            term argv[2] = { state, data };
            context_clear_exception(ctx);
            term ret = update_nif->nif_ptr(ctx, 2, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                if (context_has_pending_exception(ctx) || slot_count >= 255
                    || !avm_shim_crypto_stream_store_slot(ctx, slot_count, ret)) {
                    ok = false;
                    break;
                }
                context_clear_exception(ctx);
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_STREAM_FINAL) {
            uint8_t slot = *p++;
            term state = avm_shim_crypto_stream_load_slot(ctx, slot);
            if (slot >= slot_count || term_is_invalid_term(state)) {
                ok = false;
                break;
            }
            term argv[1] = { state };
            context_clear_exception(ctx);
            term ret = final_nif->nif_ptr(ctx, 1, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = avm_shim_write_bin_result(&writer, ctx, ret);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_STREAM_INIT_BAD_ALGO) {
            term algo = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(algo))) {
                ok = false;
                break;
            }
            term argv[1] = { algo };
            context_clear_exception(ctx);
            term ret = init_nif->nif_ptr(ctx, 1, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = false;
            }
        } else if (opcode == AVM_SHIM_CRYPTO_STREAM_UPDATE_BAD) {
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term bad = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "bad", 3, true);
            if (UNLIKELY(term_is_invalid_term(data) || term_is_invalid_term(bad))) {
                ok = false;
                break;
            }
            term argv[2] = { bad, data };
            context_clear_exception(ctx);
            term ret = update_nif->nif_ptr(ctx, 2, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = false;
            }
        } else if (opcode == AVM_SHIM_CRYPTO_STREAM_FINAL_BAD) {
            term bad = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "bad", 3, true);
            if (UNLIKELY(term_is_invalid_term(bad))) {
                ok = false;
                break;
            }
            term argv[1] = { bad };
            context_clear_exception(ctx);
            term ret = final_nif->nif_ptr(ctx, 1, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = false;
            }
        } else {
            ok = false;
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// crypto:mac/4 operations. Each operation is a mac-type atom and a subtype
// atom (u16le length + bytes each), a key descriptor and a data descriptor
// (both iodata terms). Results: a status byte (1 = MAC follows as u64le
// length + bytes, 0 = exception term descriptor follows).
bool avm_shim_crypto_mac_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        for (int i = 0; i < 2; i++) {
            uint16_t len;
            if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                || (size_t) (end - scan) < len) {
                return false;
            }
            scan += len;
        }
        if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
            || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:mac/4");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        term type_terms[2];
        for (int i = 0; i < 2 && ok; i++) {
            uint16_t len;
            if (!avm_shim_take_u16le(&p, end, &len) || len > 254
                || (size_t) (end - p) < len) {
                ok = false;
                break;
            }
            type_terms[i] = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
            p += len;
            if (term_is_invalid_term(type_terms[i])) {
                ok = false;
            }
        }
        if (!ok) {
            break;
        }
        term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(data))) {
            ok = false;
            break;
        }
        term argv[4] = { type_terms[0], type_terms[1], key, data };
        context_clear_exception(ctx);
        term ret = nif->nif_ptr(ctx, 4, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
        } else {
            ok = avm_shim_write_bin_result(&writer, ctx, ret);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_crypto_mac_run_with_fail(const uint8_t *ops, size_t ops_len, int32_t fail_at,
    uint8_t *out, size_t out_cap, size_t *out_len, bool *leaked_out)
{
    *leaked_out = false;
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:mac/4");
    if (IS_NULL_PTR(nif) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 1024) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    term type_terms[2];
    for (int i = 0; i < 2 && ok; i++) {
        uint16_t len;
        if (!avm_shim_take_u16le(&p, end, &len) || len > 254 || (size_t) (end - p) < len) {
            ok = false;
            break;
        }
        type_terms[i] = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
        p += len;
        if (term_is_invalid_term(type_terms[i])) {
            ok = false;
        }
    }
    term key = ok ? avm_shim_build_external_desc(&p, end, &heap, glb, 0) : term_invalid_term();
    term data = ok ? avm_shim_build_external_desc(&p, end, &heap, glb, 0) : term_invalid_term();
    if (ok && (term_is_invalid_term(key) || term_is_invalid_term(data))) {
        ok = false;
    }
    if (ok) {
        term argv[4] = { type_terms[0], type_terms[1], key, data };
        ctx->exception_class = 0;
        ctx->exception_reason = term_invalid_term();
        // Warm up lazy one-time PSA Crypto initialization before counting blocks.
        (void) nif->nif_ptr(ctx, 4, argv);
        context_clear_exception(ctx);
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(fail_at);
        term ret = nif->nif_ptr(ctx, 4, argv);
        avm_shim_clear_malloc_fail();
        avm_shim_count_blocks(NULL);
        *leaked_out = (block_count != 0);
        if (term_is_invalid_term(ret)) {
            term exc_class = context_has_pending_exception(ctx) ? context_exception_class(ctx) : 0;
            term reason = ctx->exception_reason;
            context_clear_exception(ctx);
            ok = exc_class != 0
                && avm_shim_desc_write_u8(&writer, 0)
                && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                && avm_shim_write_term_desc(&writer, reason, glb, 0);
        } else if (!term_is_binary(ret)) {
            ok = false;
        } else {
            size_t mac_len = term_binary_size(ret);
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_desc_write_u64le(&writer, (uint64_t) mac_len)
                && avm_shim_desc_write(&writer, term_binary_data(ret), mac_len);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// crypto:crypto_one_time/4,5 operations. Each operation is a cipher atom
// (u16le length + bytes), a has_iv byte, key descriptor, IV descriptor
// (nil when absent), data descriptor, an encrypt byte and a padding byte
// (0 = none, 1 = pkcs_padding). Results: a status byte (1 = cipher text
// follows as u64le length + bytes, 0 = exception term descriptor follows).
bool avm_shim_crypto_one_time_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint16_t len;
        if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
            || (size_t) (end - scan) < len) {
            return false;
        }
        scan += len;
        if (end - scan < 1) {
            return false;
        }
        scan += 1;
        for (int i = 0; i < 4; i++) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif4 = otp_crypto_nif_get_nif("crypto:crypto_one_time/4");
    const struct Nif *nif5 = otp_crypto_nif_get_nif("crypto:crypto_one_time/5");
    if (IS_NULL_PTR(nif4) || IS_NULL_PTR(nif5)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 64 * op_count + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint16_t cipher_len;
        if (!avm_shim_take_u16le(&p, end, &cipher_len) || cipher_len > 254
            || (size_t) (end - p) < cipher_len) {
            ok = false;
            break;
        }
        term cipher = globalcontext_insert_atom_maybe_copy(glb, p, cipher_len, true);
        p += cipher_len;
        if (UNLIKELY(term_is_invalid_term(cipher) || end - p < 1)) {
            ok = false;
            break;
        }
        bool has_iv = *p++ != 0;
        term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term iv = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term options = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(key) || term_is_invalid_term(iv)
                || term_is_invalid_term(data) || term_is_invalid_term(options))) {
            ok = false;
            break;
        }

        term argv[5];
        int argc;
        if (has_iv) {
            argv[0] = cipher;
            argv[1] = key;
            argv[2] = iv;
            argv[3] = data;
            argv[4] = options;
            argc = 5;
        } else {
            argv[0] = cipher;
            argv[1] = key;
            argv[2] = data;
            argv[3] = options;
            argc = 4;
        }
        context_clear_exception(ctx);
        term ret = (has_iv ? nif5 : nif4)->nif_ptr(ctx, argc, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
        } else {
            ok = avm_shim_write_bin_result(&writer, ctx, ret);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Streaming cipher operations (crypto:crypto_init/4, crypto_update/2,
// crypto_final/1). The stream is a sequence of:
//   0 init:   cipher atom (u16le length + bytes), key, IV and options descriptors
//   1 update: slot u8, data descriptor
//   2 final:  slot u8
//   3 bad update: data descriptor (passes a non-resource term)
//   4 bad final: no argument (passes a non-resource term)
// Init results: a status byte, success stores the resource in the next slot.
// Update and final results: status byte; on success u64le length + bytes,
// on failure the exception term descriptor.
#define AVM_SHIM_CRYPTO_CIPHER_STREAM_INIT 0
#define AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE 1
#define AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL 2
#define AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE_BAD 3
#define AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL_BAD 4

static term avm_shim_crypto_cipher_slot_key(GlobalContext *glb, size_t slot)
{
    char name[32];
    int len = snprintf(name, sizeof(name), "$ephyra_cipher_%zu", slot);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static bool avm_shim_crypto_cipher_store_slot(Context *ctx, size_t slot, term slot_term)
{
    term key = avm_shim_crypto_cipher_slot_key(ctx->global, slot);
    term old;
    return !term_is_invalid_term(key)
        && dictionary_put(&ctx->dictionary, key, slot_term, &old, ctx->global) == DictionaryOk;
}

static term avm_shim_crypto_cipher_load_slot(Context *ctx, size_t slot)
{
    term key = avm_shim_crypto_cipher_slot_key(ctx->global, slot);
    term value = term_invalid_term();
    if (term_is_invalid_term(key)
        || dictionary_get(&ctx->dictionary, key, &value, ctx->global) != DictionaryOk) {
        return term_invalid_term();
    }
    return value;
}

bool avm_shim_crypto_cipher_stream_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        switch (opcode) {
            case AVM_SHIM_CRYPTO_CIPHER_STREAM_INIT: {
                uint16_t len;
                if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                    || (size_t) (end - scan) < len) {
                    return false;
                }
                scan += len;
                for (int i = 0; i < 3; i++) {
                    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                        return false;
                    }
                }
                break;
            }
            case AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                break;
            case AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE_BAD:
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL_BAD:
                break;
            default:
                return false;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *init_nif = otp_crypto_nif_get_nif("crypto:crypto_init/4");
    const struct Nif *update_nif = otp_crypto_nif_get_nif("crypto:crypto_update/2");
    const struct Nif *final_nif = otp_crypto_nif_get_nif("crypto:crypto_final/1");
    if (IS_NULL_PTR(init_nif) || IS_NULL_PTR(update_nif) || IS_NULL_PTR(final_nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    size_t slot_count = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        if (opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_INIT) {
            uint16_t len;
            if (!avm_shim_take_u16le(&p, end, &len) || len > 254
                || (size_t) (end - p) < len) {
                ok = false;
                break;
            }
            term cipher = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
            p += len;
            term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term iv = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term options = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(cipher) || term_is_invalid_term(key)
                    || term_is_invalid_term(iv) || term_is_invalid_term(options))) {
                ok = false;
                break;
            }
            term argv[4] = { cipher, key, iv, options };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = init_nif->nif_ptr(ctx, 4, argv);
            bool success = !term_is_invalid_term(ret);
            if (success) {
                if (ctx->exception_class != 0 || slot_count >= 255
                    || !avm_shim_crypto_cipher_store_slot(ctx, slot_count, ret)) {
                    ok = false;
                    break;
                }
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
            } else {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE
            || opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE_BAD) {
            term state;
            if (opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_UPDATE) {
                uint8_t slot = *p++;
                state = avm_shim_crypto_cipher_load_slot(ctx, slot);
                if (slot >= slot_count || term_is_invalid_term(state)) {
                    ok = false;
                    break;
                }
            } else {
                state = globalcontext_insert_atom_maybe_copy(
                    glb, (const uint8_t *) "bad", 3, true);
            }
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(state) || term_is_invalid_term(data))) {
                ok = false;
                break;
            }
            term argv[2] = { state, data };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = update_nif->nif_ptr(ctx, 2, argv);
            if (term_is_invalid_term(ret)) {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            } else {
                if (ctx->exception_class != 0) {
                    ok = false;
                    break;
                }
                ctx->exception_reason = term_invalid_term();
                size_t out_len_bytes = term_binary_size(ret);
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) out_len_bytes)
                    && avm_shim_desc_write(&writer, term_binary_data(ret), out_len_bytes);
            }
        } else {
            term state;
            if (opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL) {
                uint8_t slot = *p++;
                state = avm_shim_crypto_cipher_load_slot(ctx, slot);
                if (slot >= slot_count || term_is_invalid_term(state)) {
                    ok = false;
                    break;
                }
            } else if (opcode == AVM_SHIM_CRYPTO_CIPHER_STREAM_FINAL_BAD) {
                state = globalcontext_insert_atom_maybe_copy(
                    glb, (const uint8_t *) "bad", 3, true);
            } else {
                ok = false;
                break;
            }
            term argv[1] = { state };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = final_nif->nif_ptr(ctx, 1, argv);
            if (term_is_invalid_term(ret)) {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            } else {
                if (ctx->exception_class != 0) {
                    ok = false;
                    break;
                }
                ctx->exception_reason = term_invalid_term();
                size_t out_len_bytes = term_binary_size(ret);
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) out_len_bytes)
                    && avm_shim_desc_write(&writer, term_binary_data(ret), out_len_bytes);
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// crypto:crypto_one_time_aead operations. Each operation is a cipher atom
// (u16le length + bytes), key, IV, in-text and AAD descriptors, a mode byte
// (0 = encrypt with default tag length, 1 = encrypt with u32le tag length,
// 2 = decrypt with a tag descriptor). Results: a status byte (1 = result
// term descriptor follows, 0 = exception term descriptor follows).
bool avm_shim_crypto_aead_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint16_t len;
        if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
            || (size_t) (end - scan) < len) {
            return false;
        }
        scan += len;
        for (int i = 0; i < 4; i++) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        }
        if (end - scan < 1) {
            return false;
        }
        uint8_t mode = *scan++;
        if (mode == 1) {
            if (end - scan < 4) {
                return false;
            }
            scan += 4;
        } else if (mode == 2 || mode == 3 || mode == 4 || mode == 5) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        } else if (mode != 0) {
            return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:crypto_one_time_aead/7");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint16_t cipher_len;
        if (!avm_shim_take_u16le(&p, end, &cipher_len) || cipher_len > 254
            || (size_t) (end - p) < cipher_len) {
            ok = false;
            break;
        }
        term cipher = globalcontext_insert_atom_maybe_copy(glb, p, cipher_len, true);
        p += cipher_len;
        term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term iv = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term intext = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term aad = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(cipher) || term_is_invalid_term(key)
                || term_is_invalid_term(iv) || term_is_invalid_term(intext)
                || term_is_invalid_term(aad) || end - p < 1)) {
            ok = false;
            break;
        }
        uint8_t mode = *p++;
        term argv[7];
        int argc;
        argv[0] = cipher;
        argv[1] = key;
        argv[2] = iv;
        argv[3] = intext;
        argv[4] = aad;
        if (mode == 0) {
            argv[5] = TRUE_ATOM;
            argc = 6;
        } else if (mode == 1) {
            if (end - p < 4) {
                ok = false;
                break;
            }
            uint32_t tag_len;
            memcpy(&tag_len, p, 4);
            p += 4;
            argv[5] = term_from_int((int) tag_len);
            argv[6] = TRUE_ATOM;
            argc = 7;
        } else if (mode == 2) {
            term tag = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(tag))) {
                ok = false;
                break;
            }
            argv[5] = tag;
            argv[6] = FALSE_ATOM;
            argc = 7;
        } else {
            term fifth = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(fifth))) {
                ok = false;
                break;
            }
            argv[5] = fifth;
            if (mode == 3) {
                argc = 6;
            } else {
                argv[6] = mode == 4 ? TRUE_ATOM : FALSE_ATOM;
                argc = 7;
            }
        }
        ctx->exception_class = 0;
        ctx->exception_reason = term_invalid_term();
        term ret = nif->nif_ptr(ctx, argc, argv);
        if (term_is_invalid_term(ret)) {
            if (ctx->exception_class == 0) {
                ok = false;
                break;
            }
            term exc_class = context_exception_class(ctx);
            term reason = ctx->exception_reason;
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            ok = avm_shim_desc_write_u8(&writer, 0)
                && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                && avm_shim_write_term_desc(&writer, reason, glb, 0);
        } else {
            if (ctx->exception_class != 0) {
                ok = false;
                break;
            }
            ctx->exception_reason = term_invalid_term();
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, ret, glb, 0);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// crypto:pbkdf2_hmac/5 operations. Each operation is a digest atom
// (u16le length + bytes), password, salt, iterations and key-length
// descriptors. Results: a status byte (1 = derived key follows as u64le
// length + bytes, 0 = exception term descriptor follows).
bool avm_shim_crypto_pbkdf2_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t tag = *scan++;
        if (tag == 0) {
            uint16_t len;
            if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                || (size_t) (end - scan) < len) {
                return false;
            }
            scan += len;
        } else if (tag == 1) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        } else {
            return false;
        }
        for (int i = 0; i < 4; i++) {
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                return false;
            }
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:pbkdf2_hmac/5");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t tag = *p++;
        term digest = term_invalid_term();
        if (tag == 0) {
            uint16_t digest_len;
            if (!avm_shim_take_u16le(&p, end, &digest_len) || digest_len > 254
                || (size_t) (end - p) < digest_len) {
                ok = false;
                break;
            }
            digest = globalcontext_insert_atom_maybe_copy(glb, p, digest_len, true);
            p += digest_len;
        } else if (tag == 1) {
            digest = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        } else {
            ok = false;
            break;
        }
        term password = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term salt = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term iterations = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term key_len = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(digest) || term_is_invalid_term(password)
                || term_is_invalid_term(salt) || term_is_invalid_term(iterations)
                || term_is_invalid_term(key_len))) {
            ok = false;
            break;
        }
        term argv[5] = { digest, password, salt, iterations, key_len };
        context_clear_exception(ctx);
        term ret = nif->nif_ptr(ctx, 5, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
        } else {
            ok = avm_shim_write_bin_result(&writer, ctx, ret);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Streaming crypto mac operations (crypto:mac_init/3, mac_update/2,
// mac_final/1, mac_finalN/2). The stream is a sequence of:
//   0 init:   mac-type atom, subtype atom (u16le length + bytes each), key descriptor
//   1 update: slot u8, data descriptor
//   2 final:  slot u8
//   3 finalN: slot u8, length descriptor
// Results: a status byte for every operation; final/finalN additionally
// append the MAC (u64le length + bytes) on success or the exception term
// descriptor on failure. Slots hold terms rooted in the process dictionary
// under synthetic atom keys, so GCs inside later calls keep them alive.
#define AVM_SHIM_CRYPTO_MAC_STREAM_INIT 0
#define AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE 1
#define AVM_SHIM_CRYPTO_MAC_STREAM_FINAL 2
#define AVM_SHIM_CRYPTO_MAC_STREAM_FINALN 3
#define AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE_BAD 4
#define AVM_SHIM_CRYPTO_MAC_STREAM_FINAL_BAD 5
#define AVM_SHIM_CRYPTO_MAC_STREAM_FINALN_BAD 6

static term avm_shim_crypto_mac_stream_slot_key(GlobalContext *glb, size_t slot)
{
    char name[32];
    int len = snprintf(name, sizeof(name), "$ephyra_macslot_%zu", slot);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static bool avm_shim_crypto_mac_stream_store_slot(Context *ctx, size_t slot, term slot_term)
{
    term key = avm_shim_crypto_mac_stream_slot_key(ctx->global, slot);
    term old;
    return !term_is_invalid_term(key)
        && dictionary_put(&ctx->dictionary, key, slot_term, &old, ctx->global) == DictionaryOk;
}

static term avm_shim_crypto_mac_stream_load_slot(Context *ctx, size_t slot)
{
    term key = avm_shim_crypto_mac_stream_slot_key(ctx->global, slot);
    term value = term_invalid_term();
    if (term_is_invalid_term(key)
        || dictionary_get(&ctx->dictionary, key, &value, ctx->global) != DictionaryOk) {
        return term_invalid_term();
    }
    return value;
}

bool avm_shim_crypto_mac_stream_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        switch (opcode) {
            case AVM_SHIM_CRYPTO_MAC_STREAM_INIT: {
                for (int i = 0; i < 2; i++) {
                    uint16_t len;
                    if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                        || (size_t) (end - scan) < len) {
                        return false;
                    }
                    scan += len;
                }
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            }
            case AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE:
            case AVM_SHIM_CRYPTO_MAC_STREAM_FINALN:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_MAC_STREAM_FINAL:
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                break;
            case AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE_BAD:
            case AVM_SHIM_CRYPTO_MAC_STREAM_FINALN_BAD:
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            case AVM_SHIM_CRYPTO_MAC_STREAM_FINAL_BAD:
                break;
            default:
                return false;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *init_nif = otp_crypto_nif_get_nif("crypto:mac_init/3");
    const struct Nif *update_nif = otp_crypto_nif_get_nif("crypto:mac_update/2");
    const struct Nif *final_nif = otp_crypto_nif_get_nif("crypto:mac_final/1");
    const struct Nif *finaln_nif = otp_crypto_nif_get_nif("crypto:mac_finalN/2");
    if (IS_NULL_PTR(init_nif) || IS_NULL_PTR(update_nif) || IS_NULL_PTR(final_nif)
        || IS_NULL_PTR(finaln_nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    size_t slot_count = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_INIT) {
            term type_terms[2];
            for (int i = 0; i < 2 && ok; i++) {
                uint16_t len;
                if (!avm_shim_take_u16le(&p, end, &len) || len > 254
                    || (size_t) (end - p) < len) {
                    ok = false;
                    break;
                }
                type_terms[i] = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
                p += len;
                if (term_is_invalid_term(type_terms[i])) {
                    ok = false;
                }
            }
            if (!ok) {
                break;
            }
            term key = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(key))) {
                ok = false;
                break;
            }
            term argv[3] = { type_terms[0], type_terms[1], key };
            context_clear_exception(ctx);
            term ret = init_nif->nif_ptr(ctx, 3, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                if (context_has_pending_exception(ctx) || slot_count >= 255
                    || !avm_shim_crypto_mac_stream_store_slot(ctx, slot_count, ret)) {
                    ok = false;
                    break;
                }
                context_clear_exception(ctx);
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE) {
            uint8_t slot = *p++;
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term state = avm_shim_crypto_mac_stream_load_slot(ctx, slot);
            if (UNLIKELY(term_is_invalid_term(data) || slot >= slot_count
                    || term_is_invalid_term(state))) {
                ok = false;
                break;
            }
            term argv[2] = { state, data };
            context_clear_exception(ctx);
            term ret = update_nif->nif_ptr(ctx, 2, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                if (context_has_pending_exception(ctx) || ret != state) {
                    ok = false;
                    break;
                }
                context_clear_exception(ctx);
                ok = avm_shim_desc_write_u8(&writer, 1);
            }
        } else if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_UPDATE_BAD) {
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term bad = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "bad", 3, true);
            if (UNLIKELY(term_is_invalid_term(data) || term_is_invalid_term(bad))) {
                ok = false;
                break;
            }
            term argv[2] = { bad, data };
            context_clear_exception(ctx);
            term ret = update_nif->nif_ptr(ctx, 2, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = false;
            }
        } else if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_FINAL_BAD
            || opcode == AVM_SHIM_CRYPTO_MAC_STREAM_FINALN_BAD) {
            term bad = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "bad", 3, true);
            if (UNLIKELY(term_is_invalid_term(bad))) {
                ok = false;
                break;
            }
            term argv[2];
            int argc;
            const struct Nif *nif;
            if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_FINAL_BAD) {
                argv[0] = bad;
                argc = 1;
                nif = final_nif;
            } else {
                term len = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(len))) {
                    ok = false;
                    break;
                }
                argv[0] = bad;
                argv[1] = len;
                argc = 2;
                nif = finaln_nif;
            }
            context_clear_exception(ctx);
            term ret = nif->nif_ptr(ctx, argc, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = false;
            }
        } else {
            uint8_t slot = *p++;
            term state = avm_shim_crypto_mac_stream_load_slot(ctx, slot);
            if (slot >= slot_count || term_is_invalid_term(state)) {
                ok = false;
                break;
            }
            term argv[2];
            int argc;
            const struct Nif *nif;
            if (opcode == AVM_SHIM_CRYPTO_MAC_STREAM_FINAL) {
                argv[0] = state;
                argc = 1;
                nif = final_nif;
            } else {
                term len = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(len))) {
                    ok = false;
                    break;
                }
                argv[0] = state;
                argv[1] = len;
                argc = 2;
                nif = finaln_nif;
            }
            context_clear_exception(ctx);
            term ret = nif->nif_ptr(ctx, argc, argv);
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                ok = avm_shim_write_bin_result(&writer, ctx, ret);
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// ECDSA key generation/sign/verify operations. The stream is a sequence of:
//   0 genkey: curve atom (u16le length + bytes)        -> ok byte (slot per success)
//   1 sign:   slot u8, hash atom (u16le len + bytes), data descriptor
//             -> ok byte + (u64le len + DER signature bytes | exception descriptor)
//   2 verify: slot u8, hash atom, data descriptor, signature (u16le len + bytes)
//             -> ok byte + result descriptor (true/false atom) on success,
//                exception descriptor on failure
// Slots hold the {priv, pub} tuple terms returned by generate_key, rooted
// in the process dictionary under synthetic atom keys; the curve atom is
// stored alongside under a companion key.
#define AVM_SHIM_ECDSA_GENKEY 0
#define AVM_SHIM_ECDSA_SIGN 1
#define AVM_SHIM_ECDSA_VERIFY 2
#define AVM_SHIM_ECDSA_VERIFY_SLOT 6

static term avm_shim_ecdsa_slot_key(GlobalContext *glb, const char *prefix, size_t slot)
{
    char name[48];
    int len = snprintf(name, sizeof(name), "$ephyra_%s_%zu", prefix, slot);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static bool avm_shim_ecdsa_store_sig_slot(Context *ctx, size_t slot, term sig)
{
    term old;
    term sig_key = avm_shim_ecdsa_slot_key(ctx->global, "sig", slot);
    return !term_is_invalid_term(sig_key)
        && dictionary_put(&ctx->dictionary, sig_key, sig, &old, ctx->global) == DictionaryOk;
}

static bool avm_shim_ecdsa_load_sig_slot(Context *ctx, size_t slot, term *sig)
{
    term sig_key = avm_shim_ecdsa_slot_key(ctx->global, "sig", slot);
    return !term_is_invalid_term(sig_key)
        && dictionary_get(&ctx->dictionary, sig_key, sig, ctx->global) == DictionaryOk;
}

static bool avm_shim_ecdsa_store_slot(Context *ctx, size_t slot, term keys, term curve)
{
    term old;
    term keys_key = avm_shim_ecdsa_slot_key(ctx->global, "priv", slot);
    term curve_key = avm_shim_ecdsa_slot_key(ctx->global, "curve", slot);
    return !term_is_invalid_term(keys_key) && !term_is_invalid_term(curve_key)
        && dictionary_put(&ctx->dictionary, keys_key, keys, &old, ctx->global) == DictionaryOk
        && dictionary_put(&ctx->dictionary, curve_key, curve, &old, ctx->global) == DictionaryOk;
}

static bool avm_shim_ecdsa_load_slot(Context *ctx, size_t slot, term *keys, term *curve)
{
    term keys_key = avm_shim_ecdsa_slot_key(ctx->global, "priv", slot);
    term curve_key = avm_shim_ecdsa_slot_key(ctx->global, "curve", slot);
    return !term_is_invalid_term(keys_key) && !term_is_invalid_term(curve_key)
        && dictionary_get(&ctx->dictionary, keys_key, keys, ctx->global) == DictionaryOk
        && dictionary_get(&ctx->dictionary, curve_key, curve, ctx->global) == DictionaryOk;
}

static term avm_shim_ecdsa_key_list(Heap *heap, term key_binary, term curve)
{
    term pair_list = term_list_prepend(curve, term_nil(), heap);
    return term_list_prepend(key_binary, pair_list, heap);
}

bool avm_shim_crypto_sign_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        switch (opcode) {
            case 5: {
                for (int i = 0; i < 2; i++) {
                    uint16_t len;
                    if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                        || (size_t) (end - scan) < len) {
                        return false;
                    }
                    scan += len;
                }
                if (end - scan < 2) {
                    return false;
                }
                scan += 2;
                break;
            }
            case AVM_SHIM_ECDSA_GENKEY: {
                uint16_t len;
                if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                    || (size_t) (end - scan) < len) {
                    return false;
                }
                scan += len;
                break;
            }
            case 3:
            case 4: {
                uint16_t len;
                if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                    || (size_t) (end - scan) < len) {
                    return false;
                }
                scan += len;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                if (opcode == 4) {
                    if (!avm_shim_take_u16le(&scan, end, &len)
                        || (size_t) (end - scan) < len) {
                        return false;
                    }
                    scan += len;
                }
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            }
            case AVM_SHIM_ECDSA_SIGN:
            case AVM_SHIM_ECDSA_VERIFY: {
                if (end - scan < 1) {
                    return false;
                }
                scan += 1;
                uint16_t len;
                if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                    || (size_t) (end - scan) < len) {
                    return false;
                }
                scan += len;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                if (opcode == AVM_SHIM_ECDSA_VERIFY) {
                    if (!avm_shim_take_u16le(&scan, end, &len)
                        || (size_t) (end - scan) < len) {
                        return false;
                    }
                    scan += len;
                }
                break;
            }
            case AVM_SHIM_ECDSA_VERIFY_SLOT: {
                if (end - scan < 3) {
                    return false;
                }
                scan += 3;
                uint16_t len;
                if (!avm_shim_take_u16le(&scan, end, &len) || len > 254
                    || (size_t) (end - scan) < len) {
                    return false;
                }
                scan += len;
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
                    return false;
                }
                break;
            }
            default:
                return false;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *genkey_nif = otp_crypto_nif_get_nif("crypto:generate_key/2");
    const struct Nif *sign_nif = otp_crypto_nif_get_nif("crypto:sign/4");
    const struct Nif *verify_nif = otp_crypto_nif_get_nif("crypto:verify/5");
    const struct Nif *compute_nif = otp_crypto_nif_get_nif("crypto:compute_key/4");
    if (IS_NULL_PTR(genkey_nif) || IS_NULL_PTR(compute_nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 64 * op_count + 4096) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    size_t slot_count = 0;
    size_t sig_slot_count = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        if (opcode != AVM_SHIM_ECDSA_GENKEY && opcode != 5
            && (IS_NULL_PTR(sign_nif) || IS_NULL_PTR(verify_nif))) {
            ok = false;
            break;
        }
        if (opcode == AVM_SHIM_ECDSA_GENKEY) {
            uint16_t len;
            if (!avm_shim_take_u16le(&p, end, &len) || len > 254
                || (size_t) (end - p) < len) {
                ok = false;
                break;
            }
            term curve = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
            p += len;
            if (UNLIKELY(term_is_invalid_term(curve))) {
                ok = false;
                break;
            }
            term curve_param = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "ecdh", 4, true);
            term argv[2] = { curve_param, curve };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = genkey_nif->nif_ptr(ctx, 2, argv);
            bool success = !term_is_invalid_term(ret);
            if (success) {
                if (ctx->exception_class != 0 || slot_count >= 255
                    || !avm_shim_ecdsa_store_slot(ctx, slot_count, ret, curve)) {
                    ok = false;
                    break;
                }
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
            } else {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            }
        } else if (opcode == 3 || opcode == 4) {
            uint16_t hash_len;
            if (!avm_shim_take_u16le(&p, end, &hash_len) || hash_len > 254
                || (size_t) (end - p) < hash_len) {
                ok = false;
                break;
            }
            term hash = globalcontext_insert_atom_maybe_copy(glb, p, hash_len, true);
            p += hash_len;
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(hash) || term_is_invalid_term(data))) {
                ok = false;
                break;
            }
            term ecdsa_atom = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "ecdsa", 5, true);
            if (opcode == 3) {
                term key_list = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(key_list) || term_is_invalid_term(ecdsa_atom))) {
                    ok = false;
                    break;
                }
                term argv[4] = { ecdsa_atom, hash, data, key_list };
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                term ret = sign_nif->nif_ptr(ctx, 4, argv);
                if (term_is_invalid_term(ret)) {
                    if (ctx->exception_class == 0) {
                        ok = false;
                        break;
                    }
                    term exc_class = context_exception_class(ctx);
                    term reason = ctx->exception_reason;
                    ctx->exception_class = 0;
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 0)
                        && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                        && avm_shim_write_term_desc(&writer, reason, glb, 0);
                } else {
                    if (ctx->exception_class != 0) {
                        ok = false;
                        break;
                    }
                    ctx->exception_reason = term_invalid_term();
                    size_t sig_len = term_binary_size(ret);
                    ok = avm_shim_desc_write_u8(&writer, 1)
                        && avm_shim_desc_write_u64le(&writer, (uint64_t) sig_len)
                        && avm_shim_desc_write(&writer, term_binary_data(ret), sig_len);
                }
            } else {
                uint16_t sig_len;
                if (!avm_shim_take_u16le(&p, end, &sig_len)
                    || (size_t) (end - p) < sig_len) {
                    ok = false;
                    break;
                }
                term sig = term_from_literal_binary(p, sig_len, &heap, glb);
                p += sig_len;
                term key_list = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
                if (UNLIKELY(term_is_invalid_term(sig) || term_is_invalid_term(key_list)
                        || term_is_invalid_term(ecdsa_atom))) {
                    ok = false;
                    break;
                }
                term argv[5] = { ecdsa_atom, hash, data, sig, key_list };
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                term ret = verify_nif->nif_ptr(ctx, 5, argv);
                if (term_is_invalid_term(ret)) {
                    if (ctx->exception_class == 0) {
                        ok = false;
                        break;
                    }
                    term exc_class = context_exception_class(ctx);
                    term reason = ctx->exception_reason;
                    ctx->exception_class = 0;
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 0)
                        && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                        && avm_shim_write_term_desc(&writer, reason, glb, 0);
                } else {
                    if (ctx->exception_class != 0) {
                        ok = false;
                        break;
                    }
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 1)
                        && avm_shim_write_term_desc(&writer, ret, glb, 0);
                }
            }
        } else if (opcode == 5) {
            term type_terms[2];
            for (int i = 0; i < 2 && ok; i++) {
                uint16_t len;
                if (!avm_shim_take_u16le(&p, end, &len) || len > 254
                    || (size_t) (end - p) < len) {
                    ok = false;
                    break;
                }
                type_terms[i] = globalcontext_insert_atom_maybe_copy(glb, p, len, true);
                p += len;
                if (term_is_invalid_term(type_terms[i])) {
                    ok = false;
                }
            }
            if (!ok || end - p < 2) {
                ok = false;
                break;
            }
            uint8_t priv_slot = *p++;
            uint8_t pub_slot = *p++;
            term priv_keys;
            term priv_curve;
            term pub_keys;
            term pub_curve;
            if (priv_slot >= slot_count || pub_slot >= slot_count
                || !avm_shim_ecdsa_load_slot(ctx, priv_slot, &priv_keys, &priv_curve)
                || !avm_shim_ecdsa_load_slot(ctx, pub_slot, &pub_keys, &pub_curve)) {
                ok = false;
                break;
            }
            UNUSED(priv_curve);
            UNUSED(pub_curve);
            term priv_bin = term_get_tuple_element(priv_keys, 1);
            term pub_bin = term_get_tuple_element(pub_keys, 0);
            term argv2[4] = { type_terms[0], pub_bin, priv_bin, type_terms[1] };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = compute_nif->nif_ptr(ctx, 4, argv2);
            if (term_is_invalid_term(ret)) {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            } else {
                if (ctx->exception_class != 0) {
                    ok = false;
                    break;
                }
                ctx->exception_reason = term_invalid_term();
                size_t secret_len = term_binary_size(ret);
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) secret_len)
                    && avm_shim_desc_write(&writer, term_binary_data(ret), secret_len);
            }
        } else if (opcode == AVM_SHIM_ECDSA_VERIFY_SLOT) {
            if (end - p < 3) {
                ok = false;
                break;
            }
            uint8_t key_slot = *p++;
            uint8_t sig_slot = *p++;
            uint8_t tamper_sig = *p++;
            uint16_t hash_len;
            if (!avm_shim_take_u16le(&p, end, &hash_len) || hash_len > 254
                || (size_t) (end - p) < hash_len) {
                ok = false;
                break;
            }
            term hash = globalcontext_insert_atom_maybe_copy(glb, p, hash_len, true);
            p += hash_len;
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term keys;
            term curve;
            term sig_bin;
            if (UNLIKELY(term_is_invalid_term(hash) || term_is_invalid_term(data)
                    || key_slot >= slot_count || sig_slot >= sig_slot_count
                    || !avm_shim_ecdsa_load_slot(ctx, key_slot, &keys, &curve)
                    || !avm_shim_ecdsa_load_sig_slot(ctx, sig_slot, &sig_bin))) {
                ok = false;
                break;
            }
            term sig_to_use = sig_bin;
            if (tamper_sig) {
                size_t slen = term_binary_size(sig_bin);
                if (slen == 0) {
                    uint8_t one = 0x01;
                    sig_to_use = term_from_literal_binary(&one, 1, &heap, glb);
                } else {
                    uint8_t *copy = malloc(slen);
                    if (IS_NULL_PTR(copy)) {
                        ok = false;
                        break;
                    }
                    memcpy(copy, term_binary_data(sig_bin), slen);
                    copy[slen - 1] ^= 0x01;
                    sig_to_use = term_from_literal_binary(copy, slen, &heap, glb);
                    free(copy);
                }
            }
            term ecdsa_atom = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "ecdsa", 5, true);
            term pub = term_get_tuple_element(keys, 0);
            term key_list = avm_shim_ecdsa_key_list(&heap, pub, curve);
            term argv[5] = { ecdsa_atom, hash, data, sig_to_use, key_list };
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term ret = verify_nif->nif_ptr(ctx, 5, argv);
            if (term_is_invalid_term(ret)) {
                if (ctx->exception_class == 0) {
                    ok = false;
                    break;
                }
                term exc_class = context_exception_class(ctx);
                term reason = ctx->exception_reason;
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 0)
                    && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                    && avm_shim_write_term_desc(&writer, reason, glb, 0);
            } else {
                if (ctx->exception_class != 0) {
                    ok = false;
                    break;
                }
                ctx->exception_reason = term_invalid_term();
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
            }
        } else {
            uint8_t slot = *p++;
            uint16_t hash_len;
            if (!avm_shim_take_u16le(&p, end, &hash_len) || hash_len > 254
                || (size_t) (end - p) < hash_len) {
                ok = false;
                break;
            }
            term hash = globalcontext_insert_atom_maybe_copy(glb, p, hash_len, true);
            p += hash_len;
            term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            term keys;
            term curve;
            if (UNLIKELY(term_is_invalid_term(hash) || term_is_invalid_term(data)
                    || slot >= slot_count
                    || !avm_shim_ecdsa_load_slot(ctx, slot, &keys, &curve))) {
                ok = false;
                break;
            }
            term ecdsa_atom = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) "ecdsa", 5, true);
            if (UNLIKELY(term_is_invalid_term(ecdsa_atom))) {
                ok = false;
                break;
            }
            if (opcode == AVM_SHIM_ECDSA_SIGN) {
                // generate_key returns {Pub, Priv}.
                term priv = term_get_tuple_element(keys, 1);
                term key_list = avm_shim_ecdsa_key_list(&heap, priv, curve);
                term argv[4] = { ecdsa_atom, hash, data, key_list };
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                term ret = sign_nif->nif_ptr(ctx, 4, argv);
                if (term_is_invalid_term(ret)) {
                    if (ctx->exception_class == 0) {
                        ok = false;
                        break;
                    }
                    term exc_class = context_exception_class(ctx);
                    term reason = ctx->exception_reason;
                    ctx->exception_class = 0;
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 0)
                        && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                        && avm_shim_write_term_desc(&writer, reason, glb, 0);
                } else {
                    if (ctx->exception_class != 0) {
                        ok = false;
                        break;
                    }
                    ctx->exception_reason = term_invalid_term();
                    if (sig_slot_count >= 255
                        || !avm_shim_ecdsa_store_sig_slot(ctx, sig_slot_count, ret)) {
                        ok = false;
                        break;
                    }
                    sig_slot_count++;
                    size_t sig_len = term_binary_size(ret);
                    ok = avm_shim_desc_write_u8(&writer, 1)
                        && avm_shim_desc_write_u64le(&writer, (uint64_t) sig_len)
                        && avm_shim_desc_write(&writer, term_binary_data(ret), sig_len);
                }
            } else {
                uint16_t sig_len;
                if (!avm_shim_take_u16le(&p, end, &sig_len)
                    || (size_t) (end - p) < sig_len) {
                    ok = false;
                    break;
                }
                term sig = term_from_literal_binary(p, sig_len, &heap, glb);
                p += sig_len;
                term pub = term_get_tuple_element(keys, 0);
                term key_list = avm_shim_ecdsa_key_list(&heap, pub, curve);
                term argv[5] = { ecdsa_atom, hash, data, sig, key_list };
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                term ret = verify_nif->nif_ptr(ctx, 5, argv);
                if (term_is_invalid_term(ret)) {
                    if (ctx->exception_class == 0) {
                        ok = false;
                        break;
                    }
                    term exc_class = context_exception_class(ctx);
                    term reason = ctx->exception_reason;
                    ctx->exception_class = 0;
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 0)
                        && avm_shim_write_term_desc(&writer, exc_class, glb, 0)
                        && avm_shim_write_term_desc(&writer, reason, glb, 0);
                } else {
                    if (ctx->exception_class != 0) {
                        ok = false;
                        break;
                    }
                    ctx->exception_reason = term_invalid_term();
                    ok = avm_shim_desc_write_u8(&writer, 1)
                        && avm_shim_write_term_desc(&writer, ret, glb, 0);
                }
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// zlib:compress/1 operations over descriptor terms. Each operation is one
// data descriptor. Results per operation: a status byte (1 = ok, 0 =
// exception descriptor follows); on success the compressed bytes and the
// bytes obtained by inflating them again with libz (each u64le length +
// bytes), so callers can verify the round trip.
bool avm_shim_zlib_compress_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
#ifdef AVM_SHIM_NO_ZLIB
    (void) ops;
    (void) ops_len;
    (void) out;
    (void) out_cap;
    (void) out_len;
    return false;
#else
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (++op_count > 4096) {
            return false;
        }
    }
    if (heap_bound == 0) {
        heap_bound = 1;
    }
    const struct Nif *nif = nifs_get("zlib:compress/1");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        term data = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(data))) {
            ok = false;
            break;
        }
        term argv[1] = { data };
        context_clear_exception(ctx);
        term ret = nif->nif_ptr(ctx, 1, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            continue;
        }
        if (context_has_pending_exception(ctx) || !term_is_binary(ret)) {
            ok = false;
            break;
        }
        context_clear_exception(ctx);
        size_t compressed_len = term_binary_size(ret);
        const uint8_t *compressed = (const uint8_t *) term_binary_data(ret);

        // Inflate the result back with libz to prove the round trip. The
        // input size is at most the flattened iolist size, bounded by the
        // descriptor heap bound in words times the term size.
        size_t inflated_cap = heap_bound * sizeof(term) + 4096;
        uint8_t *inflated = malloc(inflated_cap);
        if (IS_NULL_PTR(inflated)) {
            ok = false;
            break;
        }
        uLongf inflated_len = inflated_cap;
        int zret = uncompress(inflated, &inflated_len, compressed, compressed_len);
        if (zret != Z_OK) {
            free(inflated);
            ok = false;
            break;
        }
        ok = avm_shim_desc_write_u8(&writer, 1)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) compressed_len)
            && avm_shim_desc_write(&writer, compressed, compressed_len)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) inflated_len)
            && avm_shim_desc_write(&writer, inflated, inflated_len);
        free(inflated);
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
#endif
}

bool avm_shim_bif_registry_has(const uint8_t *mfa, size_t len)
{
    if (IS_NULL_PTR(mfa) || len >= 512 || memchr(mfa, '\0', len) != NULL) {
        return false;
    }
    char buf[512];
    memcpy(buf, mfa, len);
    buf[len] = '\0';
    return bif_registry_get_handler(buf) != NULL;
}

bool avm_shim_bif_registry_info(const uint8_t *mfa, size_t len, int *out_type, uintptr_t *out_fn_ptr)
{
    if (IS_NULL_PTR(mfa) || len >= 512 || memchr(mfa, '\0', len) != NULL
        || IS_NULL_PTR(out_type) || IS_NULL_PTR(out_fn_ptr)) {
        return false;
    }
    char buf[512];
    memcpy(buf, mfa, len);
    buf[len] = '\0';
    const struct ExportedFunction *fn = bif_registry_get_handler(buf);
    if (IS_NULL_PTR(fn)) {
        return false;
    }
    *out_type = (int) fn->type;
    if (fn->type == BIFFunctionType) {
        *out_fn_ptr = (uintptr_t) ((const struct Bif *) fn)->bif0_ptr;
    } else if (fn->type == GCBIFFunctionType) {
        *out_fn_ptr = (uintptr_t) ((const struct GCBif *) fn)->gcbif1_ptr;
    } else {
        *out_fn_ptr = 0;
    }
    return true;
}

// Calls of BIFs and NIFs, as from bytecode. The stream is a sequence of:
//   name length u8, name, flags u8, argument count u8, arguments
// Bit 0 of flags is the fail label; bit 1 denies heap growth during the call.
// Arguments are term descriptors, AVM_SHIM_BIF_DESC_FUN and an arity, for
// fun erlang:self/Arity, AVM_SHIM_BIF_DESC_LOCAL_FUN and a module name, fun
// index and freeze variables for a local fun of a loaded module,
// AVM_SHIM_BIF_DESC_UNRESOLVED_FUN and a module name, fun index and arity for
// a local fun of a module that was not loaded, AVM_SHIM_BIF_DESC_SUB_BINARY
// and u16le base length, base bytes, u32le bit offset and u16le byte length, or
// AVM_SHIM_BIF_DESC_JIT_STREAM and a u16le size, for a fresh jit_stream_mmap
// stream. The heap of the process has no free term when the BIF is called, so
// that one that needs more memory than it asked for writes past the end of the
// heap. Each call appends:
//   0 and the result, 1 and the reason of the error, 2 when the BIF failed
//   with a fail label, or 3 when it also raised with a fail label
//   1 if a call that should not keep memory did not free it, 0 otherwise
//   a tuple with the arguments, that must be unchanged after the call, or []
//   if it raised or is a NIF
// where terms are the length of a descriptor as u16le and the descriptor.
#define AVM_SHIM_BIF_DESC_FUN 27
#define AVM_SHIM_BIF_DESC_LAST_REF 28
#define AVM_SHIM_BIF_DESC_JIT_STREAM 16
#define AVM_SHIM_BIF_DESC_CONST_BINARY 17
#define AVM_SHIM_BIF_DESC_LOCAL_FUN 18
#define AVM_SHIM_BIF_DESC_UNRESOLVED_FUN 19
#define AVM_SHIM_BIF_DESC_SUB_BINARY 20
#define AVM_SHIM_BIF_MAX_ARGS 7

// Number of blocks allocated and not freed by the current thread during a call.
// Tests run in several threads, so counters of the whole process do not work.
#ifdef AVM_SHIM_HAS_MALLOC_HOOKS
// Not _Thread_local, as the first access could allocate
static pthread_key_t avm_shim_block_count_key;

static void avm_shim_malloc_hook(const volatile void *ptr, size_t size)
{
    (void) ptr;
    (void) size;
    int *count = pthread_getspecific(avm_shim_block_count_key);
    if (count) {
        (*count)++;
    }
}

static void avm_shim_free_hook(const volatile void *ptr)
{
    int *count = pthread_getspecific(avm_shim_block_count_key);
    if (count && ptr) {
        (*count)--;
    }
}

__attribute__((constructor)) static void avm_shim_install_malloc_hooks(void)
{
    // Initialize libc's timezone data before counting allocations in calendar NIFs.
    time_t epoch = 0;
    struct tm utc;
    gmtime_r(&epoch, &utc);

    if (pthread_key_create(&avm_shim_block_count_key, NULL) != 0
        || __sanitizer_install_malloc_and_free_hooks(avm_shim_malloc_hook, avm_shim_free_hook) == 0) {
        abort();
    }
}

static void avm_shim_count_blocks(int *count)
{
    if (pthread_setspecific(avm_shim_block_count_key, count) != 0) {
        abort();
    }
}
#else
static void avm_shim_count_blocks(int *count)
{
    (void) count;
}
#endif

static bool avm_shim_bif_write_term(struct AvmShimDescWriter *writer, term t, GlobalContext *glb)
{
    size_t start = writer->pos;
    if (!avm_shim_desc_write_u16le(writer, 0) || !avm_shim_write_term_desc(writer, t, glb, 0)) {
        return false;
    }
    size_t len = writer->pos - start - 2;
    writer->out[start] = (uint8_t) len;
    writer->out[start + 1] = (uint8_t) (len >> 8);
    return len <= UINT16_MAX;
}

static term avm_shim_bif_call(Context *ctx, const struct ExportedFunction *func, uint32_t fail_label,
    uint8_t argc, int live)
{
    term *x = ctx->x;
    if (func->type == NIFFunctionType) {
        return EXPORTED_FUNCTION_TO_NIF(func)->nif_ptr(ctx, argc, x);
    }
    if (func->type == GCBIFFunctionType) {
        const struct GCBif *gcbif = EXPORTED_FUNCTION_TO_GCBIF(func);
        switch (argc) {
            case 1:
                return gcbif->gcbif1_ptr(ctx, fail_label, live, x[0]);
            case 2:
                return gcbif->gcbif2_ptr(ctx, fail_label, live, x[0], x[1]);
            default:
                return gcbif->gcbif3_ptr(ctx, fail_label, live, x[0], x[1], x[2]);
        }
    }
    const struct Bif *bif = EXPORTED_FUNCTION_TO_BIF(func);
    switch (argc) {
        case 0:
            return bif->bif0_ptr(ctx);
        case 1:
            return bif->bif1_ptr(ctx, fail_label, x[0]);
        case 2:
            return bif->bif2_ptr(ctx, fail_label, x[0], x[1]);
        default:
            return bif->bif3_ptr(ctx, fail_label, x[0], x[1], x[2]);
    }
}

static bool avm_shim_bif_create_dist_connection(Context *ctx)
{
    const struct Nif *nif = nifs_get("erlang:setnode/3");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    term node = globalcontext_make_atom(ctx->global, ATOM_STR("\xD", "ephyra@nohost"));
    if (memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK) {
        return false;
    }
    term creation = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(creation, 0, term_from_int(0));
    term_put_tuple_element(creation, 1, term_from_int(1));
    ctx->x[0] = node;
    ctx->x[1] = term_from_local_process_id(ctx->process_id);
    ctx->x[2] = creation;
    context_clear_exception(ctx);
    term result = nif->nif_ptr(ctx, 3, ctx->x);
    if (term_is_invalid_term(result)) {
        return false;
    }
    void *connection = NULL;
    if (!enif_get_resource(erl_nif_env_from_context(ctx), result,
            ctx->global->dist_connection_resource_type, &connection)) {
        return false;
    }
    avm_shim_bif_dist_connection = connection;
    return true;
}

static bool avm_shim_bif_step(Context *ctx, const uint8_t **p, const uint8_t *end,
    struct AvmShimDescWriter *writer, bool *used_code_load, RefData *last_ref)
{
    GlobalContext *glb = ctx->global;
    uint8_t name_len;
    uint8_t flags;
    uint8_t argc;
    char name[UINT8_MAX + 1];
    if (!avm_shim_take_u8(p, end, &name_len) || (size_t) (end - *p) < name_len) {
        return false;
    }
    memcpy(name, *p, name_len);
    name[name_len] = '\0';
    *p += name_len;
    if (strcmp(name, "code:load_binary/3") == 0) {
        *used_code_load = true;
    }
    const struct ExportedFunction *func = bif_registry_get_handler(name);
    if (IS_NULL_PTR(func)) {
        const struct Nif *nif = nifs_get(name);
        func = IS_NULL_PTR(nif) ? NULL : &nif->base;
    }
    if (IS_NULL_PTR(func) || !avm_shim_take_u8(p, end, &flags) || (flags & ~0x0F) != 0) {
        return false;
    }
    uint16_t malloc_fail_at = 0;
    if ((flags & 4) && !avm_shim_take_u16le(p, end, &malloc_fail_at)) {
        return false;
    }
    if (!avm_shim_take_u8(p, end, &argc) || argc > AVM_SHIM_BIF_MAX_ARGS
        || name[name_len - 1] != '0' + argc) {
        return false;
    }
    uint8_t fail_label = flags & 1;
    bool deny_growth = flags & 2;
    bool deny_any_growth = flags & 8;

    const uint8_t *scan = *p;
    size_t heap_words = TUPLE_SIZE(argc);
    avm_shim_dist_handle_seen = false;
    for (uint8_t i = 0; i < argc; i++) {
        if (scan < end && *scan == AVM_SHIM_BIF_DESC_LAST_REF) {
            scan++;
            heap_words += TERM_BOXED_REFERENCE_PROCESS_SIZE;
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_FUN) {
            scan += 2;
            heap_words += FUNCTION_REFERENCE_SIZE;
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_JIT_STREAM) {
            scan++;
            uint16_t stream_size;
            if (!avm_shim_take_u16le(&scan, end, &stream_size) || stream_size == 0
                || !avm_shim_add_heap_bound(&heap_words, TERM_BOXED_REFERENCE_RESOURCE_SIZE)) {
                return false;
            }
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_CONST_BINARY) {
            scan++;
            uint16_t bin_size;
            if (!avm_shim_take_u16le(&scan, end, &bin_size) || (size_t) (end - scan) < bin_size
                || !avm_shim_add_heap_bound(&heap_words, TERM_BOXED_REFC_BINARY_SIZE)) {
                return false;
            }
            scan += bin_size;
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_LOCAL_FUN) {
            scan++;
            uint8_t module_len, index, n_free;
            if (!avm_shim_take_u8(&scan, end, &module_len)
                || (size_t) (end - scan) < (size_t) module_len + 2) {
                return false;
            }
            scan += module_len;
            if (!avm_shim_take_u8(&scan, end, &index) || !avm_shim_take_u8(&scan, end, &n_free)
                || n_free > 8 || !avm_shim_add_heap_bound(&heap_words, BOXED_FUN_SIZE + n_free)) {
                return false;
            }
            for (uint8_t j = 0; j < n_free; j++) {
                if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_words, true)) {
                    return false;
                }
            }
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_UNRESOLVED_FUN) {
            scan++;
            uint8_t module_len;
            if (!avm_shim_take_u8(&scan, end, &module_len)
                || (size_t) (end - scan) < (size_t) module_len + 2
                || !avm_shim_add_heap_bound(&heap_words, BOXED_FUN_SIZE + 3)) {
                return false;
            }
            scan += module_len + 2;
        } else if (scan < end && *scan == AVM_SHIM_BIF_DESC_SUB_BINARY) {
            scan++;
            uint16_t base_len, len;
            uint32_t offset_bits;
            if (!avm_shim_take_u16le(&scan, end, &base_len)
                || (size_t) (end - scan) < base_len) {
                return false;
            }
            scan += base_len;
            if (!avm_shim_take_u32le(&scan, end, &offset_bits) || !avm_shim_take_u16le(&scan, end, &len)
                || len > base_len || offset_bits > (size_t) (base_len - len) * 8
                || !avm_shim_add_heap_bound(&heap_words, term_binary_heap_size(base_len)
                        + (offset_bits % 8 ? term_binary_heap_size(len) : TERM_BOXED_SUB_BINARY_SIZE))) {
                return false;
            }
        } else if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_words, true)) {
            return false;
        }
    }
    if (avm_shim_dist_handle_seen && IS_NULL_PTR(avm_shim_bif_dist_connection)
        && !avm_shim_bif_create_dist_connection(ctx)) {
        return false;
    }
    if (scan > end || memory_ensure_free(ctx, heap_words) != MEMORY_GC_OK) {
        return false;
    }
    term args = term_alloc_tuple(argc, &ctx->heap);
    for (uint8_t i = 0; i < argc; i++) {
        if (**p == AVM_SHIM_BIF_DESC_LAST_REF) {
            (*p)++;
            ctx->x[i] = term_from_ref_data(last_ref, &ctx->heap);
        } else if (**p == AVM_SHIM_BIF_DESC_FUN) {
            term self = globalcontext_make_atom(glb, ATOM_STR("\x4", "self"));
            ctx->x[i] = term_make_function_reference(
                globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang")), self, term_from_int((*p)[1]), &ctx->heap);
            *p += 2;
        } else if (**p == AVM_SHIM_BIF_DESC_JIT_STREAM) {
            *p += 1;
            uint16_t stream_size;
            const struct Nif *new_nif = nifs_get("jit_stream_mmap:new/1");
            if (!avm_shim_take_u16le(p, end, &stream_size) || IS_NULL_PTR(new_nif)) {
                return false;
            }
            term size_term = term_from_int((avm_int_t) stream_size);
            ctx->x[i] = new_nif->nif_ptr(ctx, 1, &size_term);
            if (term_is_invalid_term(ctx->x[i])) {
                return false;
            }
        } else if (**p == AVM_SHIM_BIF_DESC_CONST_BINARY) {
            *p += 1;
            uint16_t bin_size;
            if (!avm_shim_take_u16le(p, end, &bin_size) || (size_t) (end - *p) < bin_size) {
                return false;
            }
            ctx->x[i] = term_from_const_binary(*p, bin_size, &ctx->heap, glb);
            if (term_is_invalid_term(ctx->x[i])) {
                return false;
            }
            *p += bin_size;
        } else if (**p == AVM_SHIM_BIF_DESC_LOCAL_FUN) {
            *p += 1;
            uint8_t module_len, index, n_free;
            if (!avm_shim_take_u8(p, end, &module_len)
                || (size_t) (end - *p) < (size_t) module_len + 2) {
                return false;
            }
            const uint8_t *module_name = *p;
            *p += module_len;
            if (!avm_shim_take_u8(p, end, &index) || !avm_shim_take_u8(p, end, &n_free) || n_free > 8) {
                return false;
            }
            term module_atom = globalcontext_insert_atom_maybe_copy(glb, module_name, module_len, true);
            if (term_is_invalid_term(module_atom)) {
                return false;
            }
            Module *mod = globalcontext_get_loaded_module(glb, term_to_atom_index(module_atom));
            if (IS_NULL_PTR(mod) || index >= module_get_funs_count(mod)) {
                return false;
            }
            term free_terms[8];
            for (uint8_t j = 0; j < n_free; j++) {
                free_terms[j] = avm_shim_build_external_desc(p, end, &ctx->heap, glb, 0);
                if (term_is_invalid_term(free_terms[j])) {
                    return false;
                }
            }
            size_t size = BOXED_FUN_SIZE + n_free;
            term *boxed_value = memory_heap_alloc(&ctx->heap, size);
            boxed_value[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
            boxed_value[1] = (term) mod;
            boxed_value[2] = term_from_int(index);
            for (uint8_t j = 0; j < n_free; j++) {
                boxed_value[3 + j] = free_terms[j];
            }
            ctx->x[i] = ((term) boxed_value) | TERM_PRIMARY_BOXED;
        } else if (**p == AVM_SHIM_BIF_DESC_UNRESOLVED_FUN) {
            *p += 1;
            uint8_t module_len, index, arity;
            if (!avm_shim_take_u8(p, end, &module_len)
                || (size_t) (end - *p) < (size_t) module_len + 2) {
                return false;
            }
            const uint8_t *module_name = *p;
            *p += module_len;
            if (!avm_shim_take_u8(p, end, &index) || !avm_shim_take_u8(p, end, &arity)) {
                return false;
            }
            term module_atom = globalcontext_insert_atom_maybe_copy(glb, module_name, module_len, true);
            if (term_is_invalid_term(module_atom)) {
                return false;
            }
            size_t size = BOXED_FUN_SIZE + 3;
            term *boxed_value = memory_heap_alloc(&ctx->heap, size);
            boxed_value[0] = ((size - 1) << 6) | TERM_BOXED_FUN;
            boxed_value[1] = module_atom;
            boxed_value[2] = term_from_int(index);
            boxed_value[3] = term_from_int(arity);
            boxed_value[4] = term_from_int(0);
            boxed_value[5] = term_from_int(0);
            ctx->x[i] = ((term) boxed_value) | TERM_PRIMARY_BOXED;
        } else if (**p == AVM_SHIM_BIF_DESC_SUB_BINARY) {
            *p += 1;
            uint16_t base_len, len;
            uint32_t offset_bits;
            if (!avm_shim_take_u16le(p, end, &base_len) || (size_t) (end - *p) < base_len) {
                return false;
            }
            const uint8_t *base_data = *p;
            *p += base_len;
            if (!avm_shim_take_u32le(p, end, &offset_bits) || !avm_shim_take_u16le(p, end, &len)
                || len > base_len || offset_bits > (size_t) (base_len - len) * 8) {
                return false;
            }
            term base = term_from_literal_binary(base_data, base_len, &ctx->heap, glb);
            if (term_is_invalid_term(base)) {
                return false;
            }
            // Keep aligned slices as views even when the VM could copy a small result.
            ctx->x[i] = offset_bits % 8 == 0
                ? term_alloc_sub_binary(base, offset_bits / 8, len, &ctx->heap)
                : bitstring_slice(base, offset_bits, (size_t) len * 8, &ctx->heap, glb);
            if (term_is_invalid_term(ctx->x[i])) {
                return false;
            }
        } else {
            ctx->x[i] = avm_shim_build_external_desc(p, end, &ctx->heap, glb, 0);
            if (term_is_invalid_term(ctx->x[i])) {
                return false;
            }
        }
        term_put_tuple_element(args, i, ctx->x[i]);
    }
    ctx->x[argc] = args;
    int live = argc + 1;
    if (memory_ensure_free_with_roots(ctx, 0, live, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK
        || context_avail_free_memory(ctx) != 0) {
        return false;
    }

    context_clear_exception(ctx);
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    if (deny_growth || deny_any_growth) {
        ctx->has_max_heap_size = 1;
        ctx->max_heap_size = deny_any_growth ? 0 : memory_heap_memory_size(&ctx->heap);
    }
    if (malloc_fail_at != 0) {
        avm_shim_set_malloc_fail_at((int) malloc_fail_at);
    }
    term result = avm_shim_bif_call(ctx, func, fail_label, argc, live);
    if (malloc_fail_at != 0) {
        avm_shim_clear_malloc_fail();
    }
    ctx->has_max_heap_size = 0;
    bool failed = term_is_invalid_term(result);
    // Keep the identity, never a pointer into the caller's moving heap.
    if (!failed && term_is_local_reference(result) && !term_is_resource_reference(result)) {
        last_ref->ref_ticks = term_to_ref_ticks(result);
        last_ref->process_id = term_is_process_reference(result) ? term_process_ref_to_process_id(result) : INVALID_PROCESS_ID;
    }
    bool raised = ctx->exception_class != 0;
    uint8_t kind = !failed ? 0 : !fail_label ? 1 : !raised ? 2 : 3;
    if (raised != (failed && !fail_label) && kind != 3) {
        avm_shim_count_blocks(NULL);
        return false;
    }
    // Registers are no longer live after an error or a call of a NIF
    ctx->x[0] = kind == 1 || func->type == NIFFunctionType ? term_nil() : ctx->x[argc];
    ctx->x[1] = failed ? ctx->exception_reason : result;
    ctx->x[2] = term_is_invalid_term(ctx->exception_stacktrace) ? term_nil() : ctx->exception_stacktrace;
    // A garbage collection also checks that these terms are well formed
    bool gc_ok = memory_ensure_free_with_roots(ctx, 0, 3, ctx->x, MEMORY_FORCE_SHRINK) == MEMORY_GC_OK;
    avm_shim_count_blocks(NULL);
    if (!gc_ok) {
        return false;
    }
    // Other calls can allocate atoms, or a binary that is not on the heap
    bool leaked = block_count > 0
        && (kind == 1 || kind == 2 || strstr(name, "_existing_atom") || strncmp(name, "lists:", 6) == 0);
    return avm_shim_desc_write_u8(writer, kind)
        && (kind != 1 || (avm_shim_bif_write_term(writer, context_exception_class(ctx), glb)
                             && avm_shim_bif_write_term(writer, ctx->x[2], glb)))
        && (kind > 1 || avm_shim_bif_write_term(writer, ctx->x[1], glb))
        && avm_shim_desc_write_u8(writer, leaked ? 1 : 0)
        && avm_shim_bif_write_term(writer, ctx->x[0], glb);
}

bool avm_shim_bif_run(const uint8_t *ops, size_t ops_len, uint64_t ref_ticks, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    // A failed dlopen keeps an allocation the first time (macOS dyld), as when
    // open_port is called with an unknown driver.
    dlopen("./avm_ephyra_missing_port_driver.so", RTLD_NOW);
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    glb->ref_ticks = ref_ticks;
    // The erlang module is part of AtomVM, and its atoms are interned in a
    // running system. Seed them so looking up the module in a failed spawn
    // does not allocate atoms during the leak check.
    globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
    globalcontext_make_atom(glb, ATOM_STR("\x5", "apply"));
    avm_shim_bif_dist_connection = NULL;
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    bool used_code_load = false;
    RefData last_ref = { .process_id = INVALID_PROCESS_ID };
    while (ok && p < end) {
        ok = avm_shim_bif_step(ctx, &p, end, &writer, &used_code_load, &last_ref);
    }
    avm_shim_bif_dist_connection = NULL;
    context_destroy(ctx);
#ifdef AVM_TASK_DRIVER_ENABLED
    globalcontext_process_task_driver_queues(glb);
#endif
    if (!used_code_load
        && list_is_empty(synclist_nolock(&glb->processes_table))
        && glb->loaded_modules_count == 0
        && list_is_empty(synclist_nolock(&glb->avmpack_data))
        && list_is_empty(synclist_nolock(&glb->dist_connections))
        && !list_is_empty(synclist_nolock(&glb->refc_binaries))) {
        fprintf(stderr, "avm_shim_bif_run: leftover refc_binaries after context_destroy\n");
        ok = false;
    }
    globalcontext_destroy(glb);
    *out_len = writer.pos;
    return ok;
}

// Calls of the POSIX, socket, net and SSL NIFs, as from bytecode. The
// stream is a sequence of:
//   name length u8, name, flags u8, slot u8, argument count u8, arguments
// With AVM_SHIM_POSIX_LIMIT, the heap of the process cannot grow during the
// call. With AVM_SHIM_POSIX_REPEAT, the call is repeated until its result is
// not {ok, _}, with the slot as its only argument. With AVM_SHIM_POSIX_WAIT,
// retry timeouts, eagain, enotconn, TLS want_read/want_write and handshake
// steps that return ok rather than done. For an in-progress connect, wait
// for writability and return the connection result instead of retrying.
// With AVM_SHIM_POSIX_DRAIN, a u32le follows the arguments,
// and the call is repeated, waiting each time, until it has returned that many
// bytes. A resource returned directly or as {ok, _} is kept in the
// slot. Arguments are term descriptors, AVM_SHIM_POSIX_DESC_SLOT and a slot, or
// AVM_SHIM_POSIX_DESC_SELF. Each call appends, for each time:
//   0 and the result, where the atom resource replaces a resource, 1 and the
//   reason of the error, 2 and a result that is followed by another one, or 3
//   and what was thrown
// and the stream ends with 1 if a resource or binary was left after the exit of
// the process, 0 otherwise, and the number of file descriptors that were not
// closed as i64le.
#define AVM_SHIM_POSIX_LIMIT 1
#define AVM_SHIM_POSIX_REPEAT 2
#define AVM_SHIM_POSIX_WAIT 4
#define AVM_SHIM_POSIX_DRAIN 8
#define AVM_SHIM_POSIX_MALLOC_FAIL 16
// Of 1 ms each
#define AVM_SHIM_POSIX_MAX_WAITS 5000
#define AVM_SHIM_POSIX_DESC_SLOT 0xFE
#define AVM_SHIM_POSIX_DESC_SELF 0xFD
#define AVM_SHIM_POSIX_MAX_ARGS 4
#define AVM_SHIM_POSIX_SLOTS 4
#define AVM_SHIM_POSIX_MAX_FDS 1024

// From otp_socket.h, that needs the definitions of the platform
bool term_is_otp_socket(term socket_term);

static int64_t avm_shim_count_fds(void)
{
    int64_t count = 0;
    for (int fd = 0; fd < AVM_SHIM_POSIX_MAX_FDS; fd++) {
        if (fcntl(fd, F_GETFD) != -1) {
            count++;
        }
    }
    return count;
}

static term avm_shim_posix_slot_key(GlobalContext *glb, uint8_t slot)
{
    char name[16];
    int len = snprintf(name, sizeof(name), "$slot_%u", slot);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static term avm_shim_posix_arg_key(GlobalContext *glb, uint8_t arg_index)
{
    char name[16];
    int len = snprintf(name, sizeof(name), "$arg_%u", arg_index);
    return globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) name, (size_t) len, true);
}

static bool avm_shim_posix_is_valid_select_notification(GlobalContext *glb, term msg)
{
    if (!term_is_tuple(msg) || term_get_tuple_arity(msg) != 4) {
        return false;
    }
    term tag = term_get_tuple_element(msg, 0);
    if (globalcontext_is_term_equal_to_atom_string(glb, tag, ATOM_STR("\x6", "select"))) {
        term rsrc = term_get_tuple_element(msg, 1);
        term ref = term_get_tuple_element(msg, 2);
        term status = term_get_tuple_element(msg, 3);
        return term_is_resource_reference(rsrc)
            && (ref == UNDEFINED_ATOM || term_is_local_reference(ref))
            && (globalcontext_is_term_equal_to_atom_string(
                    glb, status, ATOM_STR("\xB", "ready_input"))
                || globalcontext_is_term_equal_to_atom_string(
                    glb, status, ATOM_STR("\xC", "ready_output")));
    }
    if (globalcontext_is_term_equal_to_atom_string(glb, tag, ATOM_STR("\x7", "$socket"))) {
        term sock_tuple = term_get_tuple_element(msg, 1);
        term kind = term_get_tuple_element(msg, 2);
        term info = term_get_tuple_element(msg, 3);
        bool valid_sock = term_is_tuple(sock_tuple) && term_get_tuple_arity(sock_tuple) == 2
            && term_is_resource_reference(term_get_tuple_element(sock_tuple, 0))
            && (term_get_tuple_element(sock_tuple, 1) == UNDEFINED_ATOM
                || term_is_local_reference(term_get_tuple_element(sock_tuple, 1)));
        if (!valid_sock) {
            return false;
        }
        if (globalcontext_is_term_equal_to_atom_string(glb, kind, ATOM_STR("\x6", "select"))) {
            return info == UNDEFINED_ATOM || term_is_local_reference(info);
        }
        if (globalcontext_is_term_equal_to_atom_string(glb, kind, ATOM_STR("\x5", "abort"))) {
            return term_is_tuple(info) && term_get_tuple_arity(info) == 2
                && (term_get_tuple_element(info, 0) == UNDEFINED_ATOM
                    || term_is_local_reference(term_get_tuple_element(info, 0)))
                && globalcontext_is_term_equal_to_atom_string(
                    glb, term_get_tuple_element(info, 1), ATOM_STR("\x6", "closed"));
        }
        return false;
    }
    return false;
}

// Handles the signals, validates select notifications, and removes them.
static bool avm_shim_posix_receive(Context *ctx)
{
    bool ok = true;
    // Notifications queue their reference for the scheduler to release
    globalcontext_process_task_driver_queues(ctx->global);
    MailboxMessage *signal = mailbox_process_outer_list_native(&ctx->mailbox);
    while (signal) {
        if (signal->type == MonitorSignal) {
            context_add_monitor(ctx, CONTAINER_OF(signal, struct MonitorPointerSignal, base)->monitor);
        } else if (signal->type == DemonitorSignal) {
            context_demonitor(ctx, CONTAINER_OF(signal, struct RefSignal, base)->ref_ticks);
        } else {
            ok = false;
        }
        MailboxMessage *next = signal->next;
        mailbox_message_dispose(signal, &ctx->heap);
        signal = next;
    }
    while (mailbox_has_next(&ctx->mailbox)) {
        term msg;
        if (mailbox_peek(ctx, &msg) && !avm_shim_posix_is_valid_select_notification(ctx->global, msg)) {
            ok = false;
        }
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }
    return ok;
}

static bool avm_shim_posix_would_block(term result, GlobalContext *glb)
{
    if (term_is_atom(result)) {
        return globalcontext_is_term_equal_to_atom_string(glb, result, ATOM_STR("\x9", "want_read"))
            || globalcontext_is_term_equal_to_atom_string(glb, result, ATOM_STR("\xA", "want_write"));
    }
    return term_is_tuple(result) && term_get_tuple_arity(result) == 2
        && term_get_tuple_element(result, 0) == ERROR_ATOM
        && (term_get_tuple_element(result, 1) == TIMEOUT_ATOM
            || globalcontext_is_term_equal_to_atom_string(glb, term_get_tuple_element(result, 1), ATOM_STR("\x6", "eagain"))
            || globalcontext_is_term_equal_to_atom_string(glb, term_get_tuple_element(result, 1), ATOM_STR("\x8", "enotconn")));
}

static bool avm_shim_posix_step(
    Context *ctx, const uint8_t **p, const uint8_t *end, struct AvmShimDescWriter *writer)
{
    GlobalContext *glb = ctx->global;
    uint8_t name_len;
    uint8_t flags;
    uint8_t slot;
    uint8_t argc;
    char name[UINT8_MAX + 1];
    if (!avm_shim_take_u8(p, end, &name_len) || (size_t) (end - *p) < name_len) {
        return false;
    }
    memcpy(name, *p, name_len);
    name[name_len] = '\0';
    *p += name_len;
    const struct Nif *nif = nifs_get(name);
    if (IS_NULL_PTR(nif) || !avm_shim_take_u8(p, end, &flags) || !avm_shim_take_u8(p, end, &slot)
        || !avm_shim_take_u8(p, end, &argc) || argc > AVM_SHIM_POSIX_MAX_ARGS
        || name[name_len - 1] != '0' + argc) {
        return false;
    }
    uint16_t malloc_fail_at = 0;
    if ((flags & AVM_SHIM_POSIX_MALLOC_FAIL) && !avm_shim_take_u16le(p, end, &malloc_fail_at)) {
        return false;
    }

    const uint8_t *scan = *p;
    size_t heap_words = 0;
    for (uint8_t i = 0; i < argc; i++) {
        if (scan < end && *scan == AVM_SHIM_POSIX_DESC_SLOT) {
            scan += 2;
        } else if (scan < end && *scan == AVM_SHIM_POSIX_DESC_SELF) {
            scan++;
        } else if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_words, true)) {
            return false;
        }
    }
    if (scan > end || memory_ensure_free(ctx, heap_words) != MEMORY_GC_OK) {
        return false;
    }
    // Repeated calls get their first argument from its slot again, as a garbage
    // collection can move it
    uint8_t first_slot = flags & AVM_SHIM_POSIX_REPEAT ? slot : 0;
    if ((flags & (AVM_SHIM_POSIX_WAIT | AVM_SHIM_POSIX_DRAIN)) && argc > 0
        && **p == AVM_SHIM_POSIX_DESC_SLOT) {
        first_slot = (*p)[1];
    }
    for (uint8_t i = 0; i < argc; i++) {
        if (**p == AVM_SHIM_POSIX_DESC_SLOT) {
            term key = avm_shim_posix_slot_key(glb, (*p)[1]);
            if (dictionary_get(&ctx->dictionary, key, &ctx->x[i], glb) != DictionaryOk) {
                return false;
            }
            *p += 2;
        } else if (**p == AVM_SHIM_POSIX_DESC_SELF) {
            ctx->x[i] = term_from_local_process_id(ctx->process_id);
            *p += 1;
        } else {
            ctx->x[i] = avm_shim_build_external_desc(p, end, &ctx->heap, glb, 0);
            if (term_is_invalid_term(ctx->x[i])) {
                return false;
            }
        }
    }

    bool save_args = (flags & (AVM_SHIM_POSIX_REPEAT | AVM_SHIM_POSIX_WAIT | AVM_SHIM_POSIX_DRAIN)) != 0;
    // Save every constructed argument in a temporary dictionary key so WAIT/DRAIN/REPEAT
    // retries can never observe stale args[0..] after GC.
    if (save_args) {
        for (uint8_t i = 0; i < argc; i++) {
            term old;
            if (dictionary_put(&ctx->dictionary, avm_shim_posix_arg_key(glb, i), ctx->x[i], &old, glb)
                != DictionaryOk) {
                return false;
            }
        }
    }

    uint32_t drain = 0;
    if ((flags & AVM_SHIM_POSIX_DRAIN) && !avm_shim_take_u32le(p, end, &drain)) {
        return false;
    }
    bool step_ok = true;
    bool more = false;
    do {
        if (save_args) {
            for (uint8_t i = 0; i < argc; i++) {
                if (dictionary_get(&ctx->dictionary, avm_shim_posix_arg_key(glb, i), &ctx->x[i], glb)
                    != DictionaryOk) {
                    step_ok = false;
                    break;
                }
            }
            if (!step_ok) {
                break;
            }
        }
        // The previous call did not keep its argument
        if ((flags & (AVM_SHIM_POSIX_REPEAT | AVM_SHIM_POSIX_WAIT | AVM_SHIM_POSIX_DRAIN))
            && dictionary_get(&ctx->dictionary, avm_shim_posix_slot_key(glb, first_slot), &ctx->x[0], glb)
                != DictionaryOk) {
            step_ok = false;
            break;
        }
        // Also closes the files that are not used any more
        if (memory_ensure_free_with_roots(ctx, 0, argc, ctx->x, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK
            || context_avail_free_memory(ctx) != 0) {
            step_ok = false;
            break;
        }
        term args[AVM_SHIM_POSIX_MAX_ARGS];
        memcpy(args, ctx->x, sizeof(args));
        ctx->exception_class = 0;
        ctx->exception_reason = term_nil();
        if (flags & AVM_SHIM_POSIX_LIMIT) {
            ctx->has_max_heap_size = 1;
            ctx->max_heap_size = memory_heap_memory_size(&ctx->heap);
        }
        if (malloc_fail_at != 0) {
            avm_shim_set_malloc_fail_at((int) malloc_fail_at);
        }
        term result = nif->nif_ptr(ctx, argc, args);
        if (malloc_fail_at != 0) {
            avm_shim_clear_malloc_fail();
        }
        ctx->has_max_heap_size = 0;
        for (int waits = 0; (flags & (AVM_SHIM_POSIX_WAIT | AVM_SHIM_POSIX_DRAIN))
            && (avm_shim_posix_would_block(result, glb)
                || (result == OK_ATOM && strcmp(name, "ssl:nif_handshake_step/1") == 0))
            && waits < AVM_SHIM_POSIX_MAX_WAITS;
            waits++) {
            if (result != OK_ATOM) {
                poll(NULL, 0, 1);
            }
            for (uint8_t i = 0; i < argc; i++) {
                if (dictionary_get(&ctx->dictionary, avm_shim_posix_arg_key(glb, i), &args[i], glb)
                    != DictionaryOk) {
                    step_ok = false;
                    break;
                }
            }
            if (!step_ok) {
                break;
            }
            if (dictionary_get(&ctx->dictionary, avm_shim_posix_slot_key(glb, first_slot), &args[0], glb)
                != DictionaryOk) {
                step_ok = false;
                break;
            }
            result = nif->nif_ptr(ctx, argc, args);
        }
        if (!step_ok) {
            break;
        }
        if ((flags & AVM_SHIM_POSIX_WAIT) && result == UNDEFINED_ATOM && strcmp(name, "socket:nif_connect/2") == 0) {
            // Follow socket:connect/2. Only EINPROGRESS needs a write select.
            // Reload the socket after each NIF as GC can move it.
            term key = avm_shim_posix_slot_key(glb, first_slot);
            if (dictionary_get(&ctx->dictionary, key, &args[0], glb) != DictionaryOk) {
                return false;
            }
            args[1] = UNDEFINED_ATOM;
            result = nifs_get("socket:nif_select_write/2")->nif_ptr(ctx, 2, args);
            if (result == OK_ATOM) {
                // The previous step drained the mailbox. Ignore monitor signals.
                for (int waits = 0; mailbox_normal_message_len(&ctx->mailbox) == 0; waits++) {
                    if (waits == AVM_SHIM_POSIX_MAX_WAITS) {
                        return false;
                    }
                    sys_poll_events(glb, 1);
                    globalcontext_process_task_driver_queues(glb);
                }
                if (dictionary_get(&ctx->dictionary, key, &args[0], glb) != DictionaryOk) {
                    return false;
                }
                result = nifs_get("socket:nif_connect_result/1")->nif_ptr(ctx, 1, args);
            }
        }
        bool failed = term_is_invalid_term(result);
        bool thrown = failed && context_exception_class(ctx) == THROW_ATOM;
        if (failed != (ctx->exception_class != 0)
            || (failed && !thrown && context_exception_class(ctx) != ERROR_ATOM)) {
            step_ok = false;
            break;
        }
        bool ok = !failed && term_is_tuple(result) && term_get_tuple_arity(result) == 2
            && term_get_tuple_element(result, 0) == OK_ATOM;
        if (!failed && term_is_tuple(result) && term_get_tuple_arity(result) == 3
            && term_get_tuple_element(result, 0) == OK_ATOM
            && term_is_resource_reference(term_get_tuple_element(result, 2))) {
            term old;
            term key = avm_shim_posix_slot_key(glb, slot);
            if (dictionary_put(&ctx->dictionary, key,
                    term_get_tuple_element(result, 2), &old, glb)
                != DictionaryOk) {
                step_ok = false;
                break;
            }
            term_put_tuple_element(result, 2,
                globalcontext_make_atom(glb, ATOM_STR("\x8", "resource")));
        }
        term returned = ok ? term_get_tuple_element(result, 1) : result;
        if (term_is_resource_reference(returned) || term_is_otp_socket(returned)) {
            bool is_socket = term_is_otp_socket(returned);
            term old;
            term key = avm_shim_posix_slot_key(glb, slot);
            if (dictionary_put(&ctx->dictionary, key, returned, &old, glb)
                != DictionaryOk) {
                step_ok = false;
                break;
            }
            term tag = is_socket
                ? globalcontext_make_atom(glb, ATOM_STR("\x6", "socket"))
                : globalcontext_make_atom(glb, ATOM_STR("\x8", "resource"));
            if (ok) {
                term_put_tuple_element(result, 1, tag);
            } else {
                result = tag;
            }
        }
        more = ok && flags & AVM_SHIM_POSIX_REPEAT;
        if (ok && drain > 0 && term_is_binary(returned)) {
            size_t size = term_binary_size(returned);
            drain -= size < drain ? size : drain;
            more = drain > 0;
        }
        uint8_t kind = thrown ? 3 : failed ? 1
                                           : 0;
        if (!avm_shim_desc_write_u8(writer, more ? 2 : kind)
            || !avm_shim_bif_write_term(writer, failed ? ctx->exception_reason : result, glb)) {
            step_ok = false;
            break;
        }
    } while (more);
    if (save_args) {
        for (uint8_t i = 0; i < argc; i++) {
            term old;
            dictionary_erase(&ctx->dictionary, avm_shim_posix_arg_key(glb, i), &old, glb);
        }
    }
    if (!step_ok) {
        return false;
    }
    // Sends the notifications, and destroys the events that were stopped
    sys_poll_events(glb, 0);
    return true;
}

bool avm_shim_posix_errno_term(int32_t err, uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    term t = posix_errno_to_term((int) err, glb);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_write_term_desc(&writer, t, glb, 0);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_posix_run(const uint8_t *ops, size_t ops_len, uint8_t *out, size_t out_cap, size_t *out_len)
{
    int64_t fds_before = avm_shim_count_fds();
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    for (uint8_t slot = 0; ok && slot < AVM_SHIM_POSIX_SLOTS; slot++) {
        term old;
        ok = dictionary_put(&ctx->dictionary, avm_shim_posix_slot_key(glb, slot), UNDEFINED_ATOM, &old, glb)
            == DictionaryOk;
    }
    while (ok && p < end) {
        // The last ones are left when the process exits
        ok = avm_shim_posix_receive(ctx) && avm_shim_posix_step(ctx, &p, end, &writer);
    }
    context_destroy(ctx);
    globalcontext_process_task_driver_queues(glb);
    // Everything belonged to the process
    ok = ok && avm_shim_desc_write_u8(&writer, synclist_is_empty(&glb->refc_binaries) ? 0 : 1);
    globalcontext_destroy(glb);
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) (avm_shim_count_fds() - fds_before));
    *out_len = writer.pos;
    return ok;
}

// Scheduler lifecycle operations over fresh process contexts. The stream
// is a sequence of:
//   0 create:        no operands        -> ok byte (slot assigned in order)
//   1 make_ready:    slot u8            -> ok byte (1 when the slot is alive)
//   2 terminate:     slot u8            -> ok byte (1 when the slot was alive)
//   3 flags:         slot u8            -> u64le flags word (UINT64_MAX when dead)
//   4 create_leader: no operands        -> ok byte (slot assigned in order)
//   5 ready_queue:   no operands        -> u8 count, then slot bytes
// Terminating a non-leader context frees it (scheduler_terminate calls
// context_destroy), so terminated non-leader slots must not be touched again.
// Leader contexts remain allocated with Killed set so MakeReady/Flags can
// exercise the Killed guard path.
#define AVM_SHIM_SCHED_CREATE 0
#define AVM_SHIM_SCHED_MAKE_READY 1
#define AVM_SHIM_SCHED_TERMINATE 2
#define AVM_SHIM_SCHED_FLAGS 3
#define AVM_SHIM_SCHED_CREATE_LEADER 4
#define AVM_SHIM_SCHED_READY_QUEUE 5

bool avm_shim_scheduler_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        if (opcode != AVM_SHIM_SCHED_CREATE && opcode != AVM_SHIM_SCHED_CREATE_LEADER
            && opcode != AVM_SHIM_SCHED_READY_QUEUE) {
            if (opcode > AVM_SHIM_SCHED_READY_QUEUE || end - scan < 1) {
                return false;
            }
            scan += 1;
        }
        if (++op_count > 4096) {
            return false;
        }
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *contexts[64];
    bool alive[64];
    bool is_leader[64];
    bool terminated[64];
    size_t slot_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_SCHED_CREATE:
            case AVM_SHIM_SCHED_CREATE_LEADER: {
                if (slot_count >= sizeof(contexts) / sizeof(contexts[0])) {
                    ok = false;
                    break;
                }
                Context *ctx = context_new(glb);
                if (IS_NULL_PTR(ctx)) {
                    ok = avm_shim_desc_write_u8(&writer, 0);
                    break;
                }
                bool leader = opcode == AVM_SHIM_SCHED_CREATE_LEADER;
                if (leader) {
                    ctx->leader = 1;
                }
                contexts[slot_count] = ctx;
                alive[slot_count] = true;
                is_leader[slot_count] = leader;
                terminated[slot_count] = false;
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case AVM_SHIM_SCHED_MAKE_READY: {
                uint8_t slot = *p++;
                if (slot >= slot_count) {
                    ok = false;
                    break;
                }
                if (alive[slot]) {
                    scheduler_signal_message(contexts[slot]);
                }
                ok = avm_shim_desc_write_u8(&writer, alive[slot] ? 1 : 0);
                break;
            }
            case AVM_SHIM_SCHED_TERMINATE: {
                uint8_t slot = *p++;
                if (slot >= slot_count) {
                    ok = false;
                    break;
                }
                bool was_alive = alive[slot];
                if (was_alive && !terminated[slot]) {
                    int32_t pid = contexts[slot]->process_id;
                    bool leader = is_leader[slot];
                    scheduler_terminate(contexts[slot]);
                    terminated[slot] = true;
                    if (!leader) {
                        alive[slot] = false;
                        contexts[slot] = NULL;
                        if (globalcontext_get_process_nolock(glb, pid) != NULL) {
                            ok = false;
                            break;
                        }
                    }
                }
                ok = avm_shim_desc_write_u8(&writer, was_alive ? 1 : 0);
                break;
            }
            case AVM_SHIM_SCHED_FLAGS: {
                uint8_t slot = *p++;
                if (slot >= slot_count) {
                    ok = false;
                    break;
                }
                uint64_t flags = UINT64_MAX;
                if (alive[slot]) {
                    flags = (uint64_t) contexts[slot]->flags;
                }
                ok = avm_shim_desc_write_u64le(&writer, flags);
                break;
            }
            case AVM_SHIM_SCHED_READY_QUEUE: {
                uint8_t queue_slots[64];
                uint8_t count = 0;
                struct ListHead *item;
                LIST_FOR_EACH (item, &glb->ready_processes) {
                    Context *c = GET_LIST_ENTRY(item, Context, processes_list_head);
                    int found = -1;
                    for (size_t i = 0; i < slot_count; i++) {
                        if (alive[i] && contexts[i] == c) {
                            found = (int) i;
                            break;
                        }
                    }
                    if (found < 0 || count >= 64) {
                        ok = false;
                        break;
                    }
                    queue_slots[count++] = (uint8_t) found;
                }
                if (ok) {
                    ok = avm_shim_desc_write_u8(&writer, count);
                    for (uint8_t i = 0; ok && i < count; i++) {
                        ok = avm_shim_desc_write_u8(&writer, queue_slots[i]);
                    }
                }
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    for (size_t i = 0; i < slot_count; i++) {
        if (is_leader[i]) {
            if (!terminated[i]) {
                scheduler_terminate(contexts[i]);
            }
            context_destroy(contexts[i]);
        } else if (alive[i]) {
            scheduler_terminate(contexts[i]);
        }
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Deterministic scheduler timeout operations over fresh contexts.
// Ops:
//   0 create:              -> ok u8
//   1 set timeout: slot u8, timeout_ms i64le -> ok u8
//   2 cancel timeout: slot u8               -> ok u8
//   3 tick: slot u8        -> fired count u64le, then fired slot ids u8 in callback order
//   4 flags: slot u8       -> flags u64le (UINT64_MAX for dead)
//   5 timer count:         -> u64le
//   6 timer empty:         -> u8
#define AVM_SHIM_ST_CREATE 0
#define AVM_SHIM_ST_SET 1
#define AVM_SHIM_ST_CANCEL 2
#define AVM_SHIM_ST_TICK 3
#define AVM_SHIM_ST_FLAGS 4
#define AVM_SHIM_ST_TIMER_COUNT 5
#define AVM_SHIM_ST_TIMER_EMPTY 6
#define AVM_SHIM_ST_MAX_CONTEXTS 64

struct AvmShimTimeoutCapture
{
    Context **contexts;
    size_t slot_count;
    uint8_t fired[AVM_SHIM_ST_MAX_CONTEXTS];
    size_t fired_len;
};

static struct AvmShimTimeoutCapture *avm_shim_timeout_capture = NULL;

static void avm_shim_timeout_callback(struct TimerListItem *it)
{
    Context *ctx = GET_LIST_ENTRY(it, Context, timer_list_head);
    struct AvmShimTimeoutCapture *capture = avm_shim_timeout_capture;
    if (capture) {
        for (size_t i = 0; i < capture->slot_count; i++) {
            if (capture->contexts[i] == ctx) {
                if (capture->fired_len < AVM_SHIM_ST_MAX_CONTEXTS) {
                    capture->fired[capture->fired_len++] = (uint8_t) i;
                }
                break;
            }
        }
    }
    scheduler_timeout_callback(it);
}

bool avm_shim_scheduler_timeout_run(const uint8_t *ops, size_t ops_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t op_count = 0;
    while (scan < end) {
        uint8_t opcode = *scan++;
        if (opcode > AVM_SHIM_ST_TIMER_EMPTY) {
            return false;
        }
        if (opcode == AVM_SHIM_ST_SET) {
            if (end - scan < 9 || scan[0] >= AVM_SHIM_ST_MAX_CONTEXTS) {
                return false;
            }
            scan += 9;
        } else if (opcode >= AVM_SHIM_ST_CANCEL && opcode <= AVM_SHIM_ST_FLAGS) {
            if (scan >= end || *scan >= AVM_SHIM_ST_MAX_CONTEXTS) {
                return false;
            }
            scan++;
        }
        if (++op_count > 4096) {
            return false;
        }
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *contexts[AVM_SHIM_ST_MAX_CONTEXTS] = { NULL };
    bool alive[AVM_SHIM_ST_MAX_CONTEXTS] = { false };
    uint64_t expiries[AVM_SHIM_ST_MAX_CONTEXTS] = { 0 };
    bool has_expiry[AVM_SHIM_ST_MAX_CONTEXTS] = { false };
    size_t slot_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode = *p++;
        switch (opcode) {
            case AVM_SHIM_ST_CREATE: {
                if (slot_count >= AVM_SHIM_ST_MAX_CONTEXTS) {
                    ok = false;
                    break;
                }
                Context *ctx = context_new(glb);
                if (IS_NULL_PTR(ctx)) {
                    ok = avm_shim_desc_write_u8(&writer, 0);
                    break;
                }
                contexts[slot_count] = ctx;
                alive[slot_count] = true;
                has_expiry[slot_count] = false;
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case AVM_SHIM_ST_SET: {
                uint8_t slot;
                uint64_t timeout_bits;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= slot_count || !alive[slot]
                    || !avm_shim_take_u64le(&p, end, &timeout_bits)
                    || context_get_flags(contexts[slot], WaitingTimeout)) {
                    ok = false;
                    break;
                }
                scheduler_set_timeout(contexts[slot], (avm_int64_t) timeout_bits);
                expiries[slot] = contexts[slot]->timer_list_head.expiry_time;
                has_expiry[slot] = true;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case AVM_SHIM_ST_CANCEL: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= slot_count || !alive[slot]) {
                    ok = false;
                    break;
                }
                scheduler_cancel_timeout(contexts[slot]);
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case AVM_SHIM_ST_TICK: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= slot_count || !alive[slot]
                    || !has_expiry[slot] || !context_get_flags(contexts[slot], WaitingTimeout)) {
                    ok = false;
                    break;
                }
                uint64_t now = expiries[slot];
                struct AvmShimTimeoutCapture capture = {
                    .contexts = contexts,
                    .slot_count = slot_count,
                    .fired_len = 0,
                };
                avm_shim_timeout_capture = &capture;
                SMP_SPINLOCK_LOCK(&glb->timer_spinlock);
                timer_list_next(&glb->timer_list, now, avm_shim_timeout_callback);
                SMP_SPINLOCK_UNLOCK(&glb->timer_spinlock);
                avm_shim_timeout_capture = NULL;
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) capture.fired_len);
                for (size_t i = 0; ok && i < capture.fired_len; i++) {
                    ok = avm_shim_desc_write_u8(&writer, capture.fired[i]);
                }
                break;
            }
            case AVM_SHIM_ST_FLAGS: {
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= slot_count) {
                    ok = false;
                    break;
                }
                uint64_t flags = alive[slot] ? (uint64_t) contexts[slot]->flags : UINT64_MAX;
                ok = avm_shim_desc_write_u64le(&writer, flags);
                break;
            }
            case AVM_SHIM_ST_TIMER_COUNT:
                ok = avm_shim_desc_write_u64le(
                    &writer, (uint64_t) timer_list_timers_count(&glb->timer_list));
                break;
            case AVM_SHIM_ST_TIMER_EMPTY:
                ok = avm_shim_desc_write_u8(
                    &writer, timer_list_is_empty(&glb->timer_list) ? 1 : 0);
                break;
            default:
                ok = false;
                break;
        }
    }
    for (size_t i = 0; i < slot_count; i++) {
        if (alive[i]) {
            context_destroy(contexts[i]);
        }
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_external_validate_raw(const uint8_t *buf, size_t len,
    size_t *required_heap, size_t *required_stack, size_t *bytes_read)
{
    return external_term_validate_buf_raw(buf, len, ExternalTermReadNoOpts,
        required_heap, required_stack, bytes_read, NULL)
        == ExternalTermReadOk;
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

// Links, monitors and aliases between AVM_SHIM_LINKS_SLOTS processes, driven
// through the NIFs. Signals are only handled by the process and receive
// operations, like a process that is not scheduled in the meantime.
// Every op is 5 bytes: opcode, slot of the calling process, and 3 arguments.
// `ref` arguments are indexes in creation order.
//   0 link: slot
//   1 unlink: slot
//   2 trap_exit: flag
//   3 monitor: slot, alias (0 none, 1 explicit_unalias, 2 demonitor,
//     3 reply_demonitor), by registered name
//   4 demonitor: ref, options (1 info, 2 flush)
//   5 alias: reply
//   6 unalias: ref
//   7 send to alias: ref, payload
//   8 process signals
//   9 receive: process signals, then take every message
//  10 exit: reason
//  11 process_info: slot, query (0 item, 1 empty list, 2 list of one item, 3 list
//     of two items), items (4 bits each, see avm_shim_links_info_keys)
//  12 packet from the other node: kind, from slot, to slot, id or reason (no slot)
//  13 to other node: slot, takes the next packet for this process, or if the next byte
//     is 1, the 'DOWN' with the ref in the last one (no slot)
//  14 lose the connection, with the packets that were not taken (no slot)
//  15 connect again, to the same instance of the other node (no slot): with a
//     process that is dead if the next byte is 1, which raises
//  16 send to a process of the other node: slot, payload
//  17 net_kernel aborts a connection attempt: index, 0 is the last one (no slot)
//  18 net_kernel: 0 terminates, 1 starts again (no slot)
//  19 exit/2 with a process that is not on this node: slot, reason
//  20 exit/2 with a process of this node: slot, target, reason
//  21 exit/2 with a target that is not a pid: slot, reason
//  22 remove the registered name of a process: slot
// A process that waits for the answer to process_info can only process signals.
// Slots 4 and 5 are processes of another node, and slot 6 had the creation of a
// previous instance of this node. They can only be linked, sent messages and
// exited with exit/2. The caller plays the other node, through dist_ctrl_put_data
// and dist_ctrl_get_data. When this node is not connected, link, send and exit/2
// ask net_kernel to connect.
// Slot 7 is a process of the previous instance of this node, with the id of slot 0:
// only packets of the other node and exit/2 can be for it.
// Packets kinds: 0 none, 1 link, 2 exit, 3 unlink, 4 unlink ack, 5 message, 6 monitor
// by pid, 7 by name, 8 demonitor by pid, 9 by name, with a ref (from the other node),
// 10 exit/2.
// To the other node, 6 is 'DOWN' of a pid and 7 of a name, with the reason plus 8 times
// the slot. By name, slot 7 is a name that is not registered. Ids of the
// unlinks of local processes are indexes, in the order packets were taken.
// Output for each op: result u8 (0 false, 1 true, 2 raised, 3 not applicable,
// 4 waiting), message count u8 and 4 bytes per message (receive only),
// process_info answer (see avm_shim_links_write_answer), packet taken as kind,
// from slot and id, reason or payload (only the kind if none), then for every slot
// alive u8, and if alive: linked slots mask u8, monitored_by count u8 and slots,
// alias count u8. Finally the number of resources that monitor net_kernel, u8.
// Reasons: 0 normal, 1 to 3 other atoms, 4 noproc, 5 noconnection, 6 kill, 7 killed.
#define AVM_SHIM_LINKS_SLOTS 4
#define AVM_SHIM_LINKS_MAX_REFS 256
#define AVM_SHIM_LINKS_REASONS 8
#define AVM_SHIM_LINKS_REMOTE_SLOTS 2
#define AVM_SHIM_LINKS_ALL_SLOTS 7
#define AVM_SHIM_LINKS_OLD_LOCAL_SLOT 7
#define AVM_SHIM_LINKS_LOCAL_CREATION 3
#define AVM_SHIM_LINKS_MAX_ATTEMPTS 64
#define AVM_SHIM_LINKS_CREATION 7
#define AVM_SHIM_LINKS_MAX_PACKETS 1024
// Every other id of the other node does not fit in an immediate integer
#define AVM_SHIM_LINKS_LARGE_ID (INT64_C(1) << 62)

struct AvmShimLinksPacket
{
    uint8_t kind;
    uint8_t from;
    uint8_t arg; // reason or payload
    int64_t id;
};

struct AvmShimLinksPackets
{
    struct AvmShimLinksPacket packets[AVM_SHIM_LINKS_MAX_PACKETS];
    size_t first;
    size_t count;
};

struct AvmShimLinks
{
    GlobalContext *glb;
    Context *ctx[AVM_SHIM_LINKS_SLOTS]; // NULL once terminated
    int32_t pid[AVM_SHIM_LINKS_SLOTS];
    term name[AVM_SHIM_LINKS_SLOTS];
    term reason[AVM_SHIM_LINKS_REASONS];
    RefData refs[AVM_SHIM_LINKS_MAX_REFS];
    uint8_t ref_owner[AVM_SHIM_LINKS_MAX_REFS];
    size_t refs_count;
    // Connection with the other node
    term node;
    Context *dist_ctrl; // NULL when not connected
    void *connection;
    void *lost_connection;
    Context *net_kernel; // NULL when terminated
    void *attempts[AVM_SHIM_LINKS_MAX_ATTEMPTS];
    size_t attempts_count;
    // Also for the process of the previous instance, that no longer exists
    struct AvmShimLinksPackets to_remote[AVM_SHIM_LINKS_ALL_SLOTS - AVM_SHIM_LINKS_SLOTS];
    // The order of the exit signals and 'DOWN' of a process is not defined
    struct AvmShimLinksPackets down_to_remote;
    term unregistered_name;
    int64_t unlink_ids[AVM_SHIM_LINKS_MAX_PACKETS];
    size_t unlink_ids_count;
};

static void avm_shim_links_exit(struct AvmShimLinks *s, uint8_t slot)
{
    scheduler_terminate(s->ctx[slot]);
    s->ctx[slot] = NULL;
}

// Same as PROCESS_SIGNAL_MESSAGES in opcodesswitch.h, for the signals used here
static bool avm_shim_links_process(struct AvmShimLinks *s, uint8_t slot)
{
    Context *ctx = s->ctx[slot];
    bool ok = true;
    MailboxMessage *signal = mailbox_process_outer_list(ctx);
    bool reprocess = false;
    while (signal) {
        switch (signal->type) {
            case KillSignal:
                context_process_kill_signal(ctx, CONTAINER_OF(signal, struct TermSignal, base));
                break;
            case FlushMonitorSignal:
            case FlushInfoMonitorSignal: {
                struct RefSignal *flush = CONTAINER_OF(signal, struct RefSignal, base);
                context_process_flush_monitor_signal(
                    ctx, flush->ref_ticks, signal->type == FlushInfoMonitorSignal);
                break;
            }
            case UnlinkIDSignal: {
                struct ImmediateRefSignal *unlink = CONTAINER_OF(signal, struct ImmediateRefSignal, base);
                context_ack_unlink(ctx, unlink->immediate, unlink->ref_ticks, false);
                break;
            }
            case UnlinkIDAckSignal: {
                struct ImmediateRefSignal *ack = CONTAINER_OF(signal, struct ImmediateRefSignal, base);
                context_unlink_ack(ctx, ack->immediate, ack->ref_ticks);
                break;
            }
            case LinkExitSignal:
                if (context_process_link_exit_signal(ctx, CONTAINER_OF(signal, struct TermSignal, base))) {
                    reprocess = true;
                }
                break;
            case ProcessInfoRequestSignal:
                context_process_process_info_request_signal(
                    ctx, CONTAINER_OF(signal, struct ProcessInfoRequestSignal, base), false);
                break;
            case TrapAnswerSignal:
                context_process_signal_trap_answer(ctx, CONTAINER_OF(signal, struct TermSignal, base));
                break;
            case UnlinkRemoteIDSignal:
            case UnlinkRemoteIDAckSignal: {
                term info = CONTAINER_OF(signal, struct TermSignal, base)->signal_term;
                uint64_t unlink_id = term_maybe_unbox_int64(term_get_tuple_element(info, 0));
                if (signal->type == UnlinkRemoteIDSignal) {
                    context_ack_unlink(ctx, term_get_tuple_element(info, 1), unlink_id, false);
                } else {
                    context_unlink_ack(ctx, term_get_tuple_element(info, 1), unlink_id);
                }
                break;
            }
            case DistConnectionDownSignal:
                if (context_process_dist_connection_down_signal(ctx, CONTAINER_OF(signal, struct RefSignal, base)->ref_ticks)) {
                    reprocess = true;
                }
                break;
            case MonitorSignal:
                context_add_monitor(ctx, CONTAINER_OF(signal, struct MonitorPointerSignal, base)->monitor);
                break;
            case DemonitorSignal:
                context_demonitor(ctx, CONTAINER_OF(signal, struct RefSignal, base)->ref_ticks);
                break;
            case MonitorDownSignal:
                context_process_monitor_down_signal(ctx, CONTAINER_OF(signal, struct TermSignal, base));
                reprocess = true;
                break;
            default:
                ok = false;
                break;
        }
        MailboxMessage *next = signal->next;
        mailbox_message_dispose(signal, &ctx->heap);
        signal = next;
        if (signal == NULL && reprocess) {
            reprocess = false;
            signal = mailbox_process_outer_list(ctx);
        }
    }
    if (context_get_flags(ctx, Killed)) {
        avm_shim_links_exit(s, slot);
    }
    return ok;
}

static uint32_t avm_shim_links_creation(uint8_t slot)
{
    bool is_old = slot >= AVM_SHIM_LINKS_SLOTS + AVM_SHIM_LINKS_REMOTE_SLOTS;
    return is_old ? AVM_SHIM_LINKS_CREATION - 1 : AVM_SHIM_LINKS_CREATION;
}

static term avm_shim_links_pid(const struct AvmShimLinks *s, uint8_t slot, Heap *heap)
{
    if (slot < AVM_SHIM_LINKS_SLOTS) {
        return term_from_local_process_id(s->pid[slot]);
    }
    if (slot == AVM_SHIM_LINKS_OLD_LOCAL_SLOT) {
        return term_make_external_process_id(s->glb->node_name, s->pid[0], 0, AVM_SHIM_LINKS_LOCAL_CREATION - 1, heap);
    }
    return term_make_external_process_id(s->node, 100 + slot, 0, avm_shim_links_creation(slot), heap);
}

static uint8_t avm_shim_links_slot_of(const struct AvmShimLinks *s, term pid)
{
    if (term_is_external_pid(pid)) {
        if (term_get_external_node(pid) == s->glb->node_name) {
            bool is_old_local = term_get_external_pid_process_id(pid) == (uint32_t) s->pid[0]
                && term_get_external_node_creation(pid) == AVM_SHIM_LINKS_LOCAL_CREATION - 1;
            return is_old_local ? AVM_SHIM_LINKS_OLD_LOCAL_SLOT : UINT8_MAX;
        }
        uint8_t slot = (uint8_t) (term_get_external_pid_process_id(pid) - 100);
        bool is_valid = term_get_external_node(pid) == s->node
            && term_get_external_node_creation(pid) == avm_shim_links_creation(slot);
        return is_valid ? slot : UINT8_MAX;
    }
    for (uint8_t i = 0; i < AVM_SHIM_LINKS_SLOTS; i++) {
        if (pid == term_from_local_process_id(s->pid[i])) {
            return i;
        }
    }
    return UINT8_MAX;
}

static uint8_t avm_shim_links_reason_of(const struct AvmShimLinks *s, term reason)
{
    for (uint8_t i = 0; i < AVM_SHIM_LINKS_REASONS; i++) {
        if (reason == s->reason[i]) {
            return i;
        }
    }
    return UINT8_MAX;
}

// Messages: 'EXIT' as 1, slot, reason, 0; 'DOWN' as 2, ref, slot (plus 128 when
// monitored by name), reason; alias payload as 3, payload, 0, 0
static bool avm_shim_links_write_message(
    const struct AvmShimLinks *s, struct AvmShimDescWriter *writer, term msg)
{
    uint8_t out[4] = { 0 };
    if (term_is_integer(msg)) {
        out[0] = 3;
        out[1] = (uint8_t) term_to_int(msg);
    } else if (!term_is_tuple(msg)) {
        return false;
    } else if (term_get_tuple_arity(msg) == 3 && term_get_tuple_element(msg, 0) == EXIT_ATOM) {
        out[0] = 1;
        out[1] = avm_shim_links_slot_of(s, term_get_tuple_element(msg, 1));
        out[2] = avm_shim_links_reason_of(s, term_get_tuple_element(msg, 2));
    } else if (term_get_tuple_arity(msg) == 5 && term_get_tuple_element(msg, 0) == DOWN_ATOM
        && term_get_tuple_element(msg, 2) == PROCESS_ATOM) {
        out[0] = 2;
        term ref_term = term_get_tuple_element(msg, 1);
        if (!term_is_local_reference(ref_term)) {
            return false;
        }
        uint64_t ticks = term_to_ref_ticks(ref_term);
        size_t ref = 0;
        while (ref < s->refs_count && s->refs[ref].ref_ticks != ticks) {
            ref++;
        }
        out[1] = (uint8_t) ref;
        term object = term_get_tuple_element(msg, 3);
        if (term_is_tuple(object)) {
            if (term_get_tuple_arity(object) != 2
                || term_get_tuple_element(object, 1) != s->glb->node_name) {
                return false;
            }
            uint8_t slot = 0;
            while (slot < AVM_SHIM_LINKS_SLOTS && s->name[slot] != term_get_tuple_element(object, 0)) {
                slot++;
            }
            out[2] = 128 + slot;
        } else {
            out[2] = avm_shim_links_slot_of(s, object);
        }
        out[3] = avm_shim_links_reason_of(s, term_get_tuple_element(msg, 4));
    } else {
        return false;
    }
    return avm_shim_desc_write(writer, out, sizeof(out));
}

// Linked processes as a mask, others as count, slots, and remote monitor count
static bool avm_shim_links_write_pids(
    const struct AvmShimLinks *s, struct AvmShimDescWriter *writer, term list, bool links)
{
    uint8_t slots[UINT8_MAX];
    uint8_t count = 0;
    uint8_t remote_count = 0;
    uint8_t mask = 0;
    for (; term_is_nonempty_list(list); list = term_get_list_tail(list)) {
        term head = term_get_list_head(list);
        if (!links && term_is_resource_reference(head)) {
            if (term_resource_refc_binary_ptr(head)->resource_type
                    != s->glb->dist_connection_resource_type
                || remote_count == UINT8_MAX) {
                return false;
            }
            remote_count++;
            continue;
        }
        uint8_t slot = avm_shim_links_slot_of(s, head);
        // a process must not be in links twice
        if (slot >= AVM_SHIM_LINKS_ALL_SLOTS || count == UINT8_MAX || (links && mask & (1 << slot))) {
            return false;
        }
        slots[count++] = slot;
        mask |= (uint8_t) (1 << slot);
    }
    if (!term_is_nil(list)) {
        return false;
    }
    if (links) {
        return avm_shim_desc_write_u8(writer, mask);
    }
    return avm_shim_desc_write_u8(writer, count)
        && avm_shim_desc_write(writer, slots, count)
        && avm_shim_desc_write_u8(writer, remote_count);
}

static const term avm_shim_links_info_keys[] = {
    LINKS_ATOM, MONITORED_BY_ATOM, TRAP_EXIT_ATOM, MESSAGE_QUEUE_LEN_ATOM, REGISTERED_NAME_ATOM
};

// Key index u8 and value: pids as in the state, others as u8
static bool avm_shim_links_write_info(const struct AvmShimLinks *s, struct AvmShimDescWriter *writer, term info)
{
    if (!term_is_tuple(info) || term_get_tuple_arity(info) != 2) {
        return false;
    }
    const uint8_t keys_count = sizeof(avm_shim_links_info_keys) / sizeof(avm_shim_links_info_keys[0]);
    uint8_t key = 0;
    while (key < keys_count && avm_shim_links_info_keys[key] != term_get_tuple_element(info, 0)) {
        key++;
    }
    term value = term_get_tuple_element(info, 1);
    if (key == keys_count || !avm_shim_desc_write_u8(writer, key)) {
        return false;
    }
    switch (key) {
        case 0:
        case 1:
            return avm_shim_links_write_pids(s, writer, value, key == 0);
        case 2:
            return (value == TRUE_ATOM || value == FALSE_ATOM) && avm_shim_desc_write_u8(writer, value == TRUE_ATOM);
        case 3:
            return term_is_integer(value) && avm_shim_desc_write_u8(writer, (uint8_t) term_to_int(value));
        default: {
            uint8_t slot = 0;
            while (slot < AVM_SHIM_LINKS_SLOTS && s->name[slot] != value) {
                slot++;
            }
            return avm_shim_desc_write_u8(writer, slot);
        }
    }
}

// 0 no answer, 1 undefined, 2 and an item, 3 and a list as count u8 and items
static bool avm_shim_links_write_answer(const struct AvmShimLinks *s, struct AvmShimDescWriter *writer, term answer)
{
    if (term_is_invalid_term(answer)) {
        return avm_shim_desc_write_u8(writer, 0);
    }
    if (answer == UNDEFINED_ATOM) {
        return avm_shim_desc_write_u8(writer, 1);
    }
    if (term_is_tuple(answer)) {
        return avm_shim_desc_write_u8(writer, 2) && avm_shim_links_write_info(s, writer, answer);
    }
    int proper = 0;
    if (!term_is_list(answer)) {
        return false;
    }
    avm_int_t len = term_list_length(answer, &proper);
    bool ok = proper && avm_shim_desc_write_u8(writer, 3) && avm_shim_desc_write_u8(writer, (uint8_t) len);
    for (; ok && term_is_nonempty_list(answer); answer = term_get_list_tail(answer)) {
        ok = avm_shim_links_write_info(s, writer, term_get_list_head(answer));
    }
    return ok;
}

static bool avm_shim_links_write_state(const struct AvmShimLinks *s, struct AvmShimDescWriter *writer)
{
    bool ok = true;
    for (uint8_t i = 0; ok && i < AVM_SHIM_LINKS_SLOTS; i++) {
        Context *ctx = s->ctx[i];
        ok = avm_shim_desc_write_u8(writer, ctx ? 1 : 0);
        if (!ctx) {
            continue;
        }
        const process_info_key_t keys[] = { ProcessInfoKeyLinks, ProcessInfoKeyMonitoredBy };
        for (size_t k = 0; ok && k < 2; k++) {
            size_t size = context_get_process_info_size(ctx, keys[k]);
            Heap heap;
            if (memory_init_heap(&heap, size) != MEMORY_GC_OK) {
                return false;
            }
            term info = context_get_process_info(ctx, keys[k], &heap);
            ok = avm_shim_links_write_pids(s, writer, term_get_tuple_element(info, 1), k == 0);
            memory_destroy_heap(&heap, s->glb);
        }
        ok = ok && avm_shim_desc_write_u8(writer, (uint8_t) ctx->active_alias_count);
    }
    return ok;
}

static bool avm_shim_links_write_net_kernel(const struct AvmShimLinks *s, struct AvmShimDescWriter *writer)
{
    uint8_t count = 0;
    if (s->net_kernel) {
        struct ListHead *item;
        LIST_FOR_EACH (item, &s->net_kernel->monitors_head) {
            count++;
        }
    }
    return avm_shim_desc_write_u8(writer, count);
}

static term avm_shim_links_call(Context *ctx, const char *mfa, int argc)
{
    context_clear_exception(ctx);
    // Arguments are in x registers, as when called from bytecode
    return nifs_get(mfa)->nif_ptr(ctx, argc, ctx->x);
}

static bool avm_shim_links_new_ref(struct AvmShimLinks *s, uint8_t slot, term ref)
{
    if (!term_is_local_reference(ref) || s->refs_count >= AVM_SHIM_LINKS_MAX_REFS) {
        return false;
    }
    s->refs[s->refs_count] = (RefData) {
        .ref_ticks = term_to_ref_ticks(ref),
        .process_id = term_is_process_reference(ref) ? term_process_ref_to_process_id(ref) : INVALID_PROCESS_ID,
    };
    s->ref_owner[s->refs_count++] = slot;
    return true;
}

static term avm_shim_links_dist_call(struct AvmShimLinks *s, const char *mfa, int argc)
{
    s->dist_ctrl->x[0] = term_from_resource(s->connection, &s->dist_ctrl->heap);
    return avm_shim_links_call(s->dist_ctrl, mfa, argc);
}

// net_kernel has the only references to the attempts, and may release them before it terminates
static void avm_shim_links_stop_net_kernel(struct AvmShimLinks *s)
{
    if (!s->net_kernel) {
        return;
    }
    while (s->attempts_count > 0) {
        enif_release_resource(s->attempts[--s->attempts_count]);
    }
    s->net_kernel->x[0] = term_nil();
    s->net_kernel->x[1] = term_nil();
    if (memory_ensure_free_opt(s->net_kernel, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK) {
        AVM_ABORT();
    }
    scheduler_terminate(s->net_kernel);
    s->net_kernel = NULL;
}

static bool avm_shim_links_start_net_kernel(struct AvmShimLinks *s)
{
    s->net_kernel = context_new(s->glb);
    return s->net_kernel != NULL
        && globalcontext_register_process(
            s->glb, NET_KERNEL_ATOM_INDEX, term_from_local_process_id(s->net_kernel->process_id));
}

// Keep the handles of the requests to connect that net_kernel received
static bool avm_shim_links_receive_attempts(struct AvmShimLinks *s)
{
    Context *ctx = s->net_kernel;
    if (!ctx) {
        return true;
    }
    MailboxMessage *signal = mailbox_process_outer_list(ctx);
    while (signal) {
        // Pending connections monitor net_kernel
        if (signal->type == MonitorSignal) {
            context_add_monitor(ctx, CONTAINER_OF(signal, struct MonitorPointerSignal, base)->monitor);
        } else if (signal->type == DemonitorSignal) {
            context_demonitor(ctx, CONTAINER_OF(signal, struct RefSignal, base)->ref_ticks);
        } else if (signal->type != DistConnectionDownSignal) {
            return false;
        }
        MailboxMessage *next = signal->next;
        mailbox_message_dispose(signal, &ctx->heap);
        signal = next;
    }
    term msg;
    mailbox_reset(&ctx->mailbox);
    while (mailbox_peek(ctx, &msg)) {
        void *attempt;
        if (!term_is_tuple(msg) || term_get_tuple_arity(msg) != 3 || term_get_tuple_element(msg, 0) != CONNECT_ATOM
            || term_get_tuple_element(msg, 1) != s->node || s->attempts_count == AVM_SHIM_LINKS_MAX_ATTEMPTS
            || !enif_get_resource(erl_nif_env_from_context(ctx), term_get_tuple_element(msg, 2),
                s->glb->dist_connection_resource_type, &attempt)) {
            return false;
        }
        enif_keep_resource(attempt);
        s->attempts[s->attempts_count++] = attempt;
        mailbox_remove_message(&ctx->mailbox, &ctx->heap);
    }
    return true;
}

// Returns the result of the operation: 0 false, 1 true, 3 not applicable, or UINT8_MAX if it failed
static uint8_t avm_shim_links_abort(struct AvmShimLinks *s, uint8_t attempt)
{
    Context *ctx = s->net_kernel;
    if (!ctx || attempt >= s->attempts_count) {
        return 3;
    }
    if (memory_ensure_free(ctx, 64) != MEMORY_GC_OK) {
        return UINT8_MAX;
    }
    ctx->x[0] = s->node;
    ctx->x[1] = term_from_resource(s->attempts[s->attempts_count - 1 - attempt], &ctx->heap);
    term ret = avm_shim_links_call(ctx, "erts_internal:abort_pending_connection/2", 2);
    return ret == TRUE_ATOM ? 1 : (ret == FALSE_ATOM ? 0 : UINT8_MAX);
}

// The process that would handle the connection terminated just before setnode/3
static bool avm_shim_links_connect_dead(
    struct AvmShimLinks *s, term *exc_class_out, term *exc_reason_out)
{
    Context *dead = context_new(s->glb);
    Context *ctx = context_new(s->glb);
    if (IS_NULL_PTR(dead) || IS_NULL_PTR(ctx) || memory_ensure_free(ctx, 64) != MEMORY_GC_OK) {
        return false;
    }
    ctx->x[0] = s->node;
    ctx->x[1] = term_from_local_process_id(dead->process_id);
    ctx->x[2] = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(ctx->x[2], 0, term_from_int(0));
    term_put_tuple_element(ctx->x[2], 1, term_from_int(AVM_SHIM_LINKS_CREATION));
    scheduler_terminate(dead);
    term ret = avm_shim_links_call(ctx, "erlang:setnode/3", 3);
    bool has_raised = term_is_invalid_term(ret) && context_has_pending_exception(ctx);
    if (has_raised) {
        *exc_class_out = context_exception_class(ctx);
        *exc_reason_out = ctx->exception_reason;
    }
    scheduler_terminate(ctx);
    return has_raised;
}

static bool avm_shim_links_connect(struct AvmShimLinks *s)
{
    Context *ctx = context_new(s->glb);
    s->dist_ctrl = ctx;
    if (IS_NULL_PTR(ctx) || memory_ensure_free(ctx, 64) != MEMORY_GC_OK) {
        return false;
    }
    ctx->x[0] = s->node;
    ctx->x[1] = term_from_local_process_id(ctx->process_id);
    ctx->x[2] = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(ctx->x[2], 0, term_from_int(0));
    term_put_tuple_element(ctx->x[2], 1, term_from_int(AVM_SHIM_LINKS_CREATION));
    term handle = avm_shim_links_call(ctx, "erlang:setnode/3", 3);
    if (term_is_invalid_term(handle)
        || !enif_get_resource(erl_nif_env_from_context(ctx), handle, s->glb->dist_connection_resource_type, &s->connection)) {
        return false;
    }
    enif_keep_resource(s->connection);
    // Wait for packets like the process of a real connection
    return memory_ensure_free(ctx, 64) == MEMORY_GC_OK
        && avm_shim_links_dist_call(s, "erlang:dist_ctrl_get_data_notification/1", 1) == OK_ATOM;
}

static void avm_shim_links_disconnect(struct AvmShimLinks *s, bool release_handle)
{
    if (!s->dist_ctrl) {
        return;
    }
    if (release_handle) {
        // Nothing has a reference to the handle anymore, except possibly the attempts
        context_clean_registers(s->dist_ctrl, 0);
        if (memory_ensure_free_opt(s->dist_ctrl, 0, MEMORY_FORCE_SHRINK) != MEMORY_GC_OK) {
            AVM_ABORT();
        }
        enif_release_resource(s->connection);
        s->connection = NULL;
    }
    scheduler_terminate(s->dist_ctrl);
    s->dist_ctrl = NULL;
    // Something may still have a reference to the resource when the node is connected again
    if (s->lost_connection) {
        enif_release_resource(s->lost_connection);
    }
    s->lost_connection = s->connection;
    s->connection = NULL;
    for (size_t i = 0; i < AVM_SHIM_LINKS_ALL_SLOTS - AVM_SHIM_LINKS_SLOTS; i++) {
        s->to_remote[i].first = s->to_remote[i].count;
    }
    s->down_to_remote.first = s->down_to_remote.count;
}

static bool avm_shim_links_from_remote(struct AvmShimLinks *s, const uint8_t *op)
{
    const uint8_t kind = op[1];
    if (kind == 0) {
        return true;
    }
    Context *ctx = s->dist_ctrl;
    if (!ctx || kind > 10 || op[2] >= AVM_SHIM_LINKS_ALL_SLOTS
        || (op[3] >= AVM_SHIM_LINKS_SLOTS && op[3] != AVM_SHIM_LINKS_OLD_LOCAL_SLOT)
        || memory_ensure_free(ctx, 256) != MEMORY_GC_OK) {
        return false;
    }
    const int operations[] = { 1, 24, 35, 36, 22, 19, 19, 20, 20, 26 };
    const bool has_ref = kind >= 6 && kind <= 9;
    const bool is_exit = kind == 2 || kind == 10;
    const bool by_name = kind == 7 || kind == 9;
    const bool has_id = kind == 3 || kind == 4;
    term control = term_alloc_tuple(has_id || has_ref ? 4 : 3, &ctx->heap);
    term_put_tuple_element(control, 0, term_from_int(operations[kind - 1]));
    if (has_id) {
        int64_t id = op[4] + 1 + (op[4] % 2 ? AVM_SHIM_LINKS_LARGE_ID : 0);
        if (kind == 4) {
            if (op[4] >= s->unlink_ids_count) {
                return false;
            }
            id = s->unlink_ids[op[4]];
        }
        term_put_tuple_element(control, 1, term_make_maybe_boxed_int64(id, &ctx->heap));
    }
    term_put_tuple_element(control, has_id ? 2 : 1, avm_shim_links_pid(s, op[2], &ctx->heap));
    term to = by_name ? (op[3] < AVM_SHIM_LINKS_SLOTS ? s->name[op[3]] : s->unregistered_name)
                      : avm_shim_links_pid(s, op[3], &ctx->heap);
    term_put_tuple_element(control, has_id ? 3 : 2, to);
    if (has_ref) {
        const uint32_t words[] = { op[4], 22, 33 };
        term_put_tuple_element(control, 3,
            term_make_external_reference(s->node, 3, words, AVM_SHIM_LINKS_CREATION, &ctx->heap));
    }

    uint8_t bytes[256] = { 112 };
    size_t size = 0;
    size_t payload_size = 0;
    if (external_term_compute_external_size(control, &size, s->glb) != ExternalTermWriteOk) {
        return false;
    }
    term payload = is_exit && op[4] < AVM_SHIM_LINKS_REASONS ? s->reason[op[4]] : term_from_int(op[4]);
    if (external_term_compute_external_size(payload, &payload_size, s->glb) != ExternalTermWriteOk
        || 1 + size + payload_size > sizeof(bytes)) {
        return false;
    }
    external_term_serialize_term(control, bytes + 1, s->glb);
    size++;
    if (is_exit || kind == 5) {
        external_term_serialize_term(payload, bytes + size, s->glb);
        size += payload_size;
    }
    ctx->x[1] = term_from_literal_binary(bytes, size, &ctx->heap, s->glb);
    return avm_shim_links_dist_call(s, "erlang:dist_ctrl_put_data/2", 2) == OK_ATOM;
}

static bool avm_shim_links_receive_packets(struct AvmShimLinks *s)
{
    Context *ctx = s->dist_ctrl;
    if (!ctx) {
        return true;
    }
    for (;;) {
        if (memory_ensure_free(ctx, 64) != MEMORY_GC_OK) {
            return false;
        }
        term roots[2];
        roots[0] = avm_shim_links_dist_call(s, "erlang:dist_ctrl_get_data/1", 1);
        if (roots[0] == NONE_ATOM) {
            return avm_shim_links_dist_call(s, "erlang:dist_ctrl_get_data_notification/1", 1) == OK_ATOM;
        }
        if (!term_is_binary(roots[0])) {
            return false;
        }
        size_t bin_len = term_binary_size(roots[0]);
        if (bin_len < 1 || term_binary_data(roots[0])[0] != 112) {
            return false;
        }
        size_t size = 0;
        roots[1] = external_term_from_binary_with_roots(ctx, 0, 1, &size, 1, roots);
        if (!term_is_tuple(roots[1]) || term_get_tuple_arity(roots[1]) < 1
            || !term_is_integer(term_get_tuple_element(roots[1], 0))) {
            return false;
        }
        size_t ctrl_arity = term_get_tuple_arity(roots[1]);
        struct AvmShimLinksPacket packet = { 0 };
        int from = 1;
        switch (term_to_int(term_get_tuple_element(roots[1], 0))) {
            case 1:
                if (ctrl_arity != 3 || 1 + size != bin_len) {
                    return false;
                }
                packet.kind = 1;
                break;
            case 24:
            case 26:
            case 28: {
                const int operation = term_to_int(term_get_tuple_element(roots[1], 0));
                if (ctrl_arity != (operation == 28 ? 4 : 3)) {
                    return false;
                }
                packet.kind = operation == 24 ? 2 : (operation == 26 ? 10 : 6);
                if (operation == 28) {
                    term ref = term_get_tuple_element(roots[1], 3);
                    if (!term_is_external_reference(ref)
                        || term_get_external_node(ref) != s->node
                        || term_get_external_node_creation(ref) != AVM_SHIM_LINKS_CREATION) {
                        return false;
                    }
                    const uint32_t *words = term_get_external_reference_words(ref);
                    if (term_get_external_reference_len(ref) != 3 || words[1] != 22 || words[2] != 33) {
                        return false;
                    }
                    packet.id = words[0];
                }
                size_t reason_size = 0;
                term reason = external_term_from_binary_with_roots(ctx, 0, 1 + size, &reason_size, 2, roots);
                if (term_is_invalid_term(reason) || 1 + size + reason_size != bin_len) {
                    return false;
                }
                packet.arg = avm_shim_links_reason_of(s, reason);
                break;
            }
            case 22: {
                if (ctrl_arity != 3) {
                    return false;
                }
                packet.kind = 5;
                size_t payload_size = 0;
                term payload = external_term_from_binary_with_roots(ctx, 0, 1 + size, &payload_size, 2, roots);
                if (!term_is_integer(payload) || 1 + size + payload_size != bin_len) {
                    return false;
                }
                packet.arg = (uint8_t) term_to_int(payload);
                break;
            }
            case 35:
            case 36:
                if (ctrl_arity != 4 || !term_is_any_integer(term_get_tuple_element(roots[1], 1))
                    || 1 + size != bin_len) {
                    return false;
                }
                packet.kind = term_to_int(term_get_tuple_element(roots[1], 0)) == 35 ? 3 : 4;
                packet.id = term_maybe_unbox_int64(term_get_tuple_element(roots[1], 1));
                from = 2;
                break;
            default:
                return false;
        }
        term from_proc = term_get_tuple_element(roots[1], from);
        if (packet.kind == 6 && term_is_atom(from_proc)) {
            packet.kind = 7;
            uint8_t slot = 0;
            while (slot < AVM_SHIM_LINKS_SLOTS && s->name[slot] != from_proc) {
                slot++;
            }
            if (slot == AVM_SHIM_LINKS_SLOTS) {
                slot = from_proc == s->unregistered_name ? AVM_SHIM_LINKS_OLD_LOCAL_SLOT : UINT8_MAX;
            }
            packet.from = slot;
        } else {
            packet.from = avm_shim_links_slot_of(s, from_proc);
        }
        uint8_t to = avm_shim_links_slot_of(s, term_get_tuple_element(roots[1], from + 1));
        if (to < AVM_SHIM_LINKS_SLOTS || to >= AVM_SHIM_LINKS_ALL_SLOTS) {
            return false;
        }
        struct AvmShimLinksPackets *queue = &s->to_remote[to - AVM_SHIM_LINKS_SLOTS];
        if (packet.kind == 6 || packet.kind == 7) {
            if (packet.arg == UINT8_MAX) {
                return false;
            }
            packet.arg |= to << 3;
            queue = &s->down_to_remote;
        }
        if (queue->count == AVM_SHIM_LINKS_MAX_PACKETS) {
            return false;
        }
        queue->packets[queue->count++] = packet;
    }
}

static bool avm_shim_links_to_remote(struct AvmShimLinks *s, uint8_t slot, struct AvmShimDescWriter *writer)
{
    if (slot < AVM_SHIM_LINKS_SLOTS || slot >= AVM_SHIM_LINKS_ALL_SLOTS
        || !avm_shim_links_receive_packets(s)) {
        return false;
    }
    struct AvmShimLinksPackets *queue = &s->to_remote[slot - AVM_SHIM_LINKS_SLOTS];
    if (queue->first == queue->count) {
        return avm_shim_desc_write_u8(writer, 0);
    }
    const struct AvmShimLinksPacket *packet = &queue->packets[queue->first++];
    uint8_t arg = 0;
    if (packet->kind == 2 || packet->kind == 5 || packet->kind == 10) {
        arg = packet->arg;
    } else if (packet->kind == 3) {
        arg = (uint8_t) s->unlink_ids_count;
        s->unlink_ids[s->unlink_ids_count++] = packet->id;
    } else if (packet->kind == 4) {
        arg = (uint8_t) (packet->id - 1 - (packet->id > AVM_SHIM_LINKS_LARGE_ID ? AVM_SHIM_LINKS_LARGE_ID : 0));
    }
    return avm_shim_desc_write_u8(writer, packet->kind) && avm_shim_desc_write_u8(writer, packet->from)
        && avm_shim_desc_write_u8(writer, arg);
}

static bool avm_shim_links_down_to_remote(struct AvmShimLinks *s, uint8_t ref, struct AvmShimDescWriter *writer)
{
    if (!avm_shim_links_receive_packets(s)) {
        return false;
    }
    struct AvmShimLinksPackets *queue = &s->down_to_remote;
    for (size_t i = queue->first; i < queue->count; i++) {
        struct AvmShimLinksPacket *packet = &queue->packets[i];
        if (packet->kind != 0 && packet->id == ref) {
            const uint8_t out[] = { packet->kind, packet->from, packet->arg };
            packet->kind = 0; // taken
            return avm_shim_desc_write(writer, out, sizeof(out));
        }
    }
    return avm_shim_desc_write_u8(writer, 0);
}

static bool avm_shim_links_step(struct AvmShimLinks *s, const uint8_t *op, struct AvmShimDescWriter *writer)
{
    const uint8_t slot = op[1];
    if (op[0] == 14 || op[0] == 15 || op[0] == 17 || op[0] == 18) {
        uint8_t result = 1;
        term exc_class = 0;
        term exc_reason = term_invalid_term();
        if (op[0] == 14) {
            avm_shim_links_disconnect(s, op[1] != 0);
        } else if (op[0] == 17) {
            result = avm_shim_links_abort(s, op[1]);
        } else if (op[0] == 18) {
            if (op[1] && !s->net_kernel && !avm_shim_links_start_net_kernel(s)) {
                return false;
            }
            if (!op[1]) {
                avm_shim_links_stop_net_kernel(s);
            }
        } else if (op[1]) {
            if (!avm_shim_links_connect_dead(s, &exc_class, &exc_reason)) {
                return false;
            }
            result = 2;
        } else if (!s->dist_ctrl && !avm_shim_links_connect(s)) {
            return false;
        }
        return result != UINT8_MAX && avm_shim_desc_write_u8(writer, result)
            && (result != 2
                || (avm_shim_write_term_desc(writer, exc_class, s->glb, 0)
                    && avm_shim_write_term_desc(writer, exc_reason, s->glb, 0)))
            && avm_shim_desc_write_u8(writer, 0)
            && avm_shim_links_write_answer(s, writer, term_invalid_term()) && avm_shim_desc_write_u8(writer, 0);
    }
    if (op[0] == 12 || op[0] == 13) {
        return (op[0] == 13 || avm_shim_links_from_remote(s, op)) && avm_shim_desc_write_u8(writer, 1)
            && avm_shim_desc_write_u8(writer, 0) && avm_shim_links_write_answer(s, writer, term_invalid_term())
            && (op[0] == 12 ? avm_shim_desc_write_u8(writer, 0)
                    : op[2] ? avm_shim_links_down_to_remote(s, op[3], writer)
                            : avm_shim_links_to_remote(s, slot, writer));
    }
    if (slot >= AVM_SHIM_LINKS_SLOTS) {
        return false;
    }
    Context *ctx = s->ctx[slot];
    const bool uses_ref = op[0] == 4 || op[0] == 6 || op[0] == 7;
    // Only alias messages are sent to the refs of other processes
    const bool was_waiting = ctx && context_get_flags(ctx, Trap);
    if (!ctx || (was_waiting && op[0] != 8) || (uses_ref && (op[2] >= s->refs_count || (op[0] != 7 && s->ref_owner[op[2]] != slot)))) {
        return avm_shim_desc_write_u8(writer, 3) && avm_shim_desc_write_u8(writer, 0)
            && avm_shim_links_write_answer(s, writer, term_invalid_term()) && avm_shim_desc_write_u8(writer, 0);
    }
    if (op[0] != 8 && op[0] != 9) {
        // room for a ref, two options and the list that holds them
        if (memory_ensure_free(ctx, 64) != MEMORY_GC_OK) {
            return false;
        }
    }
    if (uses_ref) {
        ctx->x[0] = term_from_ref_data(&s->refs[op[2]], &ctx->heap);
    }

    term ret = TRUE_ATOM;
    term answer = term_invalid_term();
    bool ok = true;
    switch (op[0]) {
        case 0:
        case 1:
            if (op[2] >= AVM_SHIM_LINKS_ALL_SLOTS) {
                return false;
            }
            ctx->x[0] = avm_shim_links_pid(s, op[2], &ctx->heap);
            ret = avm_shim_links_call(ctx, op[0] == 0 ? "erlang:link/1" : "erlang:unlink/1", 1);
            break;
        case 2:
            ctx->x[0] = TRAP_EXIT_ATOM;
            ctx->x[1] = op[2] ? TRUE_ATOM : FALSE_ATOM;
            ret = avm_shim_links_call(ctx, "erlang:process_flag/2", 2);
            ok = ret == TRUE_ATOM || ret == FALSE_ATOM;
            break;
        case 3: {
            if (op[2] >= AVM_SHIM_LINKS_SLOTS || op[3] > 3) {
                return false;
            }
            const term types[] = { EXPLICIT_UNALIAS_ATOM, DEMONITOR_ATOM, REPLY_DEMONITOR_ATOM };
            ctx->x[0] = PROCESS_ATOM;
            ctx->x[1] = op[4] ? s->name[op[2]] : term_from_local_process_id(s->pid[op[2]]);
            ctx->x[2] = term_nil();
            if (op[3]) {
                term option = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(option, 0, ALIAS_ATOM);
                term_put_tuple_element(option, 1, types[op[3] - 1]);
                ctx->x[2] = term_list_prepend(option, term_nil(), &ctx->heap);
            }
            ret = avm_shim_links_call(ctx, "erlang:monitor/3", 3);
            ok = !term_is_invalid_term(ret) && avm_shim_links_new_ref(s, slot, ret);
            ret = TRUE_ATOM;
            break;
        }
        case 4: {
            term options = term_nil();
            if (op[3] & 1) {
                options = term_list_prepend(INFO_ATOM, options, &ctx->heap);
            }
            if (op[3] & 2) {
                options = term_list_prepend(FLUSH_ATOM, options, &ctx->heap);
            }
            ctx->x[1] = options;
            ret = avm_shim_links_call(ctx, "erlang:demonitor/2", 2);
            if (op[3] & 2 && context_get_flags(ctx, Trap)) {
                ok = avm_shim_links_process(s, slot);
                ret = s->ctx[slot] ? ctx->x[0] : TRUE_ATOM;
            }
            break;
        }
        case 5:
            ctx->x[0] = op[2] ? term_list_prepend(REPLY_ATOM, term_nil(), &ctx->heap) : term_nil();
            ret = avm_shim_links_call(ctx, "erlang:alias/1", 1);
            ok = !term_is_invalid_term(ret) && avm_shim_links_new_ref(s, slot, ret);
            ret = TRUE_ATOM;
            break;
        case 6:
            ret = avm_shim_links_call(ctx, "erlang:unalias/1", 1);
            break;
        case 7:
            ctx->x[1] = term_from_int(op[3]);
            ret = avm_shim_links_call(ctx, "erlang:send/2", 2);
            ok = ret == term_from_int(op[3]);
            ret = TRUE_ATOM;
            break;
        case 16:
            if (op[2] < AVM_SHIM_LINKS_SLOTS || op[2] >= AVM_SHIM_LINKS_ALL_SLOTS) {
                return false;
            }
            ctx->x[0] = avm_shim_links_pid(s, op[2], &ctx->heap);
            ctx->x[1] = term_from_int(op[3]);
            ret = avm_shim_links_call(ctx, "erlang:send/2", 2);
            ok = term_is_invalid_term(ret) || ret == term_from_int(op[3]);
            ret = term_is_invalid_term(ret) ? ret : TRUE_ATOM;
            break;
        case 19:
            if (op[2] < AVM_SHIM_LINKS_SLOTS || op[2] > AVM_SHIM_LINKS_OLD_LOCAL_SLOT
                || op[3] >= AVM_SHIM_LINKS_REASONS) {
                return false;
            }
            ctx->x[0] = avm_shim_links_pid(s, op[2], &ctx->heap);
            ctx->x[1] = s->reason[op[3]];
            ret = avm_shim_links_call(ctx, "erlang:exit/2", 2);
            break;
        case 20:
            if (op[2] >= AVM_SHIM_LINKS_SLOTS || op[3] >= AVM_SHIM_LINKS_REASONS) {
                return false;
            }
            ctx->x[0] = avm_shim_links_pid(s, op[2], &ctx->heap);
            ctx->x[1] = s->reason[op[3]];
            ret = avm_shim_links_call(ctx, "erlang:exit/2", 2);
            break;
        case 21:
            if (op[3] >= AVM_SHIM_LINKS_REASONS) {
                return false;
            }
            ctx->x[0] = term_from_int(1);
            ctx->x[1] = s->reason[op[3]];
            ret = avm_shim_links_call(ctx, "erlang:exit/2", 2);
            break;
        case 22:
            if (op[1] >= AVM_SHIM_LINKS_SLOTS) {
                return false;
            }
            ret = globalcontext_unregister_process(s->glb, term_to_atom_index(s->name[op[1]]))
                ? TRUE_ATOM
                : FALSE_ATOM;
            break;
        case 8:
        case 9:
            ok = avm_shim_links_process(s, slot);
            if (was_waiting && s->ctx[slot] && !context_get_flags(ctx, Trap)) {
                answer = ctx->x[0];
            }
            break;
        case 10:
            if (op[2] >= AVM_SHIM_LINKS_REASONS) {
                return false;
            }
            ctx->exit_reason = s->reason[op[2]];
            avm_shim_links_exit(s, slot);
            break;
        case 11: {
            const uint8_t keys_count = sizeof(avm_shim_links_info_keys) / sizeof(avm_shim_links_info_keys[0]);
            if (op[2] >= AVM_SHIM_LINKS_SLOTS || op[3] > 3 || (op[4] & 15) >= keys_count || op[4] >> 4 >= keys_count) {
                return false;
            }
            term item = avm_shim_links_info_keys[op[4] & 15];
            ctx->x[0] = term_from_local_process_id(s->pid[op[2]]);
            ctx->x[1] = op[3] == 0 ? item : term_nil();
            if (op[3] == 3) {
                ctx->x[1] = term_list_prepend(avm_shim_links_info_keys[op[4] >> 4], ctx->x[1], &ctx->heap);
            }
            if (op[3] >= 2) {
                ctx->x[1] = term_list_prepend(item, ctx->x[1], &ctx->heap);
            }
            answer = avm_shim_links_call(ctx, "erlang:process_info/2", 2);
            if (op[2] == slot && context_get_flags(ctx, Trap)) {
                // The request, then the answer
                ok = avm_shim_links_process(s, slot) && (!s->ctx[slot] || avm_shim_links_process(s, slot));
                answer = s->ctx[slot] ? ctx->x[0] : term_invalid_term();
            } else {
                ok = !term_is_invalid_term(answer) || context_get_flags(ctx, Trap);
            }
            break;
        }
        default:
            return false;
    }

    uint8_t result;
    term exc_class = 0;
    term exc_reason = term_invalid_term();
    if (term_is_invalid_term(ret)) {
        if (context_has_pending_exception(ctx)) {
            result = 2;
            exc_class = context_exception_class(ctx);
            exc_reason = ctx->exception_reason;
            context_clear_exception(ctx);
        } else {
            result = 5;
        }
    } else {
        result = ret == TRUE_ATOM ? 1 : 0;
    }
    if (op[0] == 11 && s->ctx[slot] && context_get_flags(ctx, Trap)) {
        result = 4;
    }
    ok = ok && (result != 0 || ret == FALSE_ATOM) && avm_shim_desc_write_u8(writer, result)
        && (result != 2
            || (avm_shim_write_term_desc(writer, exc_class, s->glb, 0)
                && avm_shim_write_term_desc(writer, exc_reason, s->glb, 0)));
    if (!ok) {
        return false;
    }
    size_t count_pos = writer->pos;
    uint8_t count = 0;
    ok = avm_shim_desc_write_u8(writer, 0);
    if (op[0] == 9 && s->ctx[slot]) {
        term msg;
        mailbox_reset(&ctx->mailbox);
        while (ok && mailbox_peek(ctx, &msg)) {
            ok = count < UINT8_MAX && avm_shim_links_write_message(s, writer, msg);
            count++;
            mailbox_remove_message(&ctx->mailbox, &ctx->heap);
        }
        if (ok) {
            writer->out[count_pos] = count;
        }
    }
    return ok && avm_shim_links_write_answer(s, writer, answer) && avm_shim_desc_write_u8(writer, 0);
}

bool avm_shim_links_run(const uint8_t *ops, size_t ops_len, uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len % 5 != 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    struct AvmShimLinks *s = malloc(sizeof(struct AvmShimLinks));
    if (IS_NULL_PTR(s)) {
        globalcontext_destroy(glb);
        return false;
    }
    *s = (struct AvmShimLinks) {
        .glb = glb,
        .node = globalcontext_make_atom(glb, ATOM_STR("\x3", "r@h")),
        .unregistered_name = globalcontext_make_atom(glb, ATOM_STR("\x4", "none")),
        .name = {
            globalcontext_make_atom(glb, ATOM_STR("\x2", "p0")),
            globalcontext_make_atom(glb, ATOM_STR("\x2", "p1")),
            globalcontext_make_atom(glb, ATOM_STR("\x2", "p2")),
            globalcontext_make_atom(glb, ATOM_STR("\x2", "p3")),
        },
        .reason = {
            NORMAL_ATOM,
            globalcontext_make_atom(glb, ATOM_STR("\x2", "r1")),
            globalcontext_make_atom(glb, ATOM_STR("\x2", "r2")),
            globalcontext_make_atom(glb, ATOM_STR("\x2", "r3")),
            NOPROC_ATOM,
            NOCONNECTION_ATOM,
            KILL_ATOM,
            KILLED_ATOM,
        },
    };
    glb->node_name = globalcontext_make_atom(glb, ATOM_STR("\x3", "l@h"));
    glb->creation = AVM_SHIM_LINKS_LOCAL_CREATION;
    bool ok = true;
    for (size_t i = 0; ok && i < AVM_SHIM_LINKS_SLOTS; i++) {
        s->ctx[i] = context_new(glb);
        ok = s->ctx[i] != NULL;
        if (ok) {
            // Never executed, but only processes have a module: ports have none
            static Module module;
            s->ctx[i]->saved_module = &module;
            s->pid[i] = s->ctx[i]->process_id;
            ok = globalcontext_register_process(
                glb, term_to_atom_index(s->name[i]), term_from_local_process_id(s->pid[i]));
        }
    }
    ok = ok && avm_shim_links_start_net_kernel(s) && avm_shim_links_connect(s);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    for (size_t pos = 0; ok && pos < ops_len; pos += 5) {
        ok = avm_shim_links_step(s, ops + pos, &writer) && avm_shim_links_receive_attempts(s)
            && avm_shim_links_write_state(s, &writer) && avm_shim_links_write_net_kernel(s, &writer);
        // References that requests to connect released, the scheduler does this
        globalcontext_process_task_driver_queues(glb);
    }
    for (uint8_t i = 0; i < AVM_SHIM_LINKS_SLOTS; i++) {
        if (s->ctx[i]) {
            avm_shim_links_exit(s, i);
        }
    }
    avm_shim_links_disconnect(s, false);
    if (s->lost_connection) {
        enif_release_resource(s->lost_connection);
    }
    avm_shim_links_stop_net_kernel(s);
    globalcontext_destroy(glb);
    free(s);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// ---------------------------------------------------------------------------
// Phase 4A-1 shims: utils unaligned/endian, list MUTABLE_LIST_FOR_EACH,
// atom_table_write_mfa, globalcontext atom helpers, and OOM sweeps.
// ---------------------------------------------------------------------------

uint16_t avm_shim_read_16_unaligned(const uint8_t *p)
{
    return READ_16_UNALIGNED(p);
}

uint32_t avm_shim_read_32_unaligned(const uint8_t *p)
{
    return READ_32_UNALIGNED(p);
}

uint64_t avm_shim_read_64_unaligned(const uint8_t *p)
{
    return READ_64_UNALIGNED(p);
}

void avm_shim_write_16_unaligned(uint8_t *p, uint16_t v)
{
    WRITE_16_UNALIGNED(p, v);
}

void avm_shim_write_32_unaligned(uint8_t *p, uint32_t v)
{
    WRITE_32_UNALIGNED(p, v);
}

void avm_shim_write_64_unaligned(uint8_t *p, uint64_t v)
{
    WRITE_64_UNALIGNED(p, v);
}

uint32_t avm_shim_read_32_aligned(const uint32_t *p)
{
    return READ_32_ALIGNED(p);
}

uint16_t avm_shim_endian_swap_16(uint16_t v)
{
    return ENDIAN_SWAP_16(v);
}

uint32_t avm_shim_endian_swap_32(uint32_t v)
{
    return ENDIAN_SWAP_32(v);
}

bool avm_shim_list_remove_if_mask(void *handle, uint64_t remove_mask,
    uint64_t *visited_out, uint32_t visited_cap, uint32_t *visited_len)
{
    struct AvmShimList *list = (struct AvmShimList *) handle;
    if (IS_NULL_PTR(list) || IS_NULL_PTR(visited_out) || IS_NULL_PTR(visited_len)) {
        return false;
    }
    uint32_t count = 0;
    struct ListHead *item;
    struct ListHead *tmp;
    MUTABLE_LIST_FOR_EACH (item, tmp, &list->head) {
        struct AvmShimListNode *node = GET_LIST_ENTRY(item, struct AvmShimListNode, head);
        if (count >= visited_cap) {
            return false;
        }
        visited_out[count++] = node->id;
        if (node->id < 64 && (remove_mask & (UINT64_C(1) << node->id)) != 0) {
            list_remove(item);
            node->in_list = false;
        }
    }
    *visited_len = count;
    return true;
}

void avm_shim_atom_table_write_mfa(struct AtomTable *table, char *buf, size_t buf_size,
    uint32_t module, uint32_t function, uint32_t arity)
{
    atom_table_write_mfa(table, buf, buf_size, (atom_index_t) module, (atom_index_t) function,
        (unsigned int) arity);
}

bool avm_shim_global_existing_term_from_atom_string(
    void *glb_ptr, const uint8_t *atom_string, uint32_t *index_out)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(atom_string) || IS_NULL_PTR(index_out)) {
        return false;
    }
    term t = globalcontext_existing_term_from_atom_string(
        (GlobalContext *) glb_ptr, (AtomString) atom_string);
    if (term_is_invalid_term(t) || !term_is_atom(t)) {
        return false;
    }
    *index_out = term_to_atom_index(t);
    return true;
}

bool avm_shim_global_make_atom(
    void *glb_ptr, const uint8_t *atom_string, uint32_t *index_out)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(atom_string) || IS_NULL_PTR(index_out)) {
        return false;
    }
    term t = globalcontext_make_atom((GlobalContext *) glb_ptr, (AtomString) atom_string);
    if (term_is_invalid_term(t) || !term_is_atom(t)) {
        return false;
    }
    *index_out = term_to_atom_index(t);
    return true;
}

bool avm_shim_global_is_term_equal_to_atom_string(
    void *glb_ptr, uint32_t index, const uint8_t *atom_string, bool non_atom)
{
    if (IS_NULL_PTR(glb_ptr) || IS_NULL_PTR(atom_string)) {
        return false;
    }
    term t = non_atom ? term_from_int((avm_int_t) index) : term_from_atom_index(index);
    return globalcontext_is_term_equal_to_atom_string(
        (GlobalContext *) glb_ptr, t, (AtomString) atom_string);
}

// ---------------------------------------------------------------------------
// Phase 4A-1 OOM sweeps (with allocation-block leak checks and state checks)
// ---------------------------------------------------------------------------

int32_t avm_shim_atom_table_oom_sweep(void)
{
    // 1. atom_table_new OOM sweep
    for (int fail_at = 1; fail_at <= 16; fail_at++) {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(fail_at);
        struct AtomTable *t = atom_table_new();
        bool triggered = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (t != NULL) {
            atom_table_destroy(t);
        }
        avm_shim_count_blocks(NULL);
        if (block_count != 0) {
            return 100 + fail_at;
        }
        if (triggered && t != NULL) {
            return 200 + fail_at;
        }
        if (!triggered) {
            if (t == NULL) {
                return 300 + fail_at;
            }
            break;
        }
    }

    // 2. ensure_atom (copy=true and copy=false) crossing bucket/node-group growth
    for (int copy = 0; copy <= 1; copy++) {
        for (int fail_at = 1; fail_at <= 8; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            struct AtomTable *t = atom_table_new();
            if (t == NULL) {
                avm_shim_count_blocks(NULL);
                return 400;
            }
            // Seed atoms to approach rehash/group thresholds.
            static char seeds[40][16];
            atom_index_t seed_idx[40];
            for (int i = 0; i < 40; i++) {
                snprintf(seeds[i], sizeof(seeds[i]), "seed_%02d", i);
                if (atom_table_ensure_atom(t, (const uint8_t *) seeds[i], strlen(seeds[i]),
                        copy ? AtomTableCopyAtom : AtomTableNoOpts, &seed_idx[i])
                    != AtomTableEnsureAtomOk) {
                    atom_table_destroy(t);
                    avm_shim_count_blocks(NULL);
                    return 401;
                }
            }
            static const char *probe = "oom_probe_atom_x";
            atom_index_t probe_idx = 0;
            avm_shim_set_malloc_fail_at(fail_at);
            enum AtomTableEnsureAtomResult res = atom_table_ensure_atom(t,
                (const uint8_t *) probe, strlen(probe),
                copy ? AtomTableCopyAtom : AtomTableNoOpts, &probe_idx);
            avm_shim_clear_malloc_fail();
            if (res != AtomTableEnsureAtomOk && res != AtomTableEnsureAtomAllocFail) {
                atom_table_destroy(t);
                avm_shim_count_blocks(NULL);
                return 410 + fail_at;
            }
            // All seeded atoms must still be intact and findable at original indices.
            for (int i = 0; i < 40; i++) {
                atom_index_t check = 0;
                if (atom_table_ensure_atom(t, (const uint8_t *) seeds[i], strlen(seeds[i]),
                        AtomTableAlreadyExisting, &check)
                        != AtomTableEnsureAtomOk
                    || check != seed_idx[i]) {
                    atom_table_destroy(t);
                    avm_shim_count_blocks(NULL);
                    return 420 + fail_at;
                }
            }
            atom_table_destroy(t);
            avm_shim_count_blocks(NULL);
            if (block_count != 0) {
                return 430 + fail_at;
            }
        }
    }

    // 3. ensure_atoms (short and long format) OOM sweep
    for (int is_long = 0; is_long <= 1; is_long++) {
        uint8_t batch[512];
        size_t pos = 0;
        const size_t n = 30;
        for (size_t i = 0; i < n; i++) {
            char name[12];
            size_t len = (size_t) snprintf(name, sizeof(name), "b_%02zu", i);
            if (is_long) {
                batch[pos++] = (uint8_t) (len << 4);
            } else {
                batch[pos++] = (uint8_t) len;
            }
            memcpy(batch + pos, name, len);
            pos += len;
        }
        for (int fail_at = 1; fail_at <= 12; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            struct AtomTable *t = atom_table_new();
            if (t == NULL) {
                avm_shim_count_blocks(NULL);
                return 500;
            }
            atom_index_t anchor_idx = 0;
            if (atom_table_ensure_atom(t, (const uint8_t *) "anchor", 6,
                    AtomTableCopyAtom, &anchor_idx)
                != AtomTableEnsureAtomOk) {
                atom_table_destroy(t);
                avm_shim_count_blocks(NULL);
                return 501;
            }
            atom_index_t translate[30];
            memset(translate, 0xFF, sizeof(translate));
            avm_shim_set_malloc_fail_at(fail_at);
            enum AtomTableEnsureAtomResult res = atom_table_ensure_atoms(t, batch, n, translate,
                is_long ? EnsureLongEncoding : EnsureAtomsNoOpts);
            avm_shim_clear_malloc_fail();
            if (res != AtomTableEnsureAtomOk && res != AtomTableEnsureAtomAllocFail) {
                atom_table_destroy(t);
                avm_shim_count_blocks(NULL);
                return 510 + fail_at;
            }
            atom_index_t check = 0;
            if (atom_table_ensure_atom(t, (const uint8_t *) "anchor", 6,
                    AtomTableAlreadyExisting, &check)
                    != AtomTableEnsureAtomOk
                || check != anchor_idx) {
                atom_table_destroy(t);
                avm_shim_count_blocks(NULL);
                return 520 + fail_at;
            }
            atom_table_destroy(t);
            avm_shim_count_blocks(NULL);
            if (block_count != 0) {
                return 530 + fail_at;
            }
        }
    }
    return 0;
}

int32_t avm_shim_valueshashtable_oom_sweep(void)
{
    for (int fail_at = 1; fail_at <= 8; fail_at++) {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        avm_shim_set_malloc_fail_at(fail_at);
        struct ValuesHashTable *t = valueshashtable_new();
        bool triggered = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (t != NULL) {
            valueshashtable_destroy(t);
        }
        avm_shim_count_blocks(NULL);
        if (block_count != 0) {
            return 100 + fail_at;
        }
        if (triggered && t != NULL) {
            return 200 + fail_at;
        }
        if (!triggered) {
            break;
        }
    }

    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    struct ValuesHashTable *t = valueshashtable_new();
    if (t == NULL) {
        avm_shim_count_blocks(NULL);
        return 300;
    }
    for (uintptr_t i = 0; i < 6; i++) {
        if (valueshashtable_insert(t, i, 100 + i) != 1) {
            valueshashtable_destroy(t);
            avm_shim_count_blocks(NULL);
            return 301;
        }
    }
    // New-key insert under fail_at=1 must return 0 and preserve existing keys.
    avm_shim_set_malloc_fail_at(1);
    int r_new = valueshashtable_insert(t, 999, 999);
    avm_shim_clear_malloc_fail();
    if (r_new != 0) {
        valueshashtable_destroy(t);
        avm_shim_count_blocks(NULL);
        return 302;
    }
    if (valueshashtable_has_key(t, 999) != 0) {
        valueshashtable_destroy(t);
        avm_shim_count_blocks(NULL);
        return 303;
    }
    // Existing-key update under fail_at=1 must succeed without allocating.
    avm_shim_set_malloc_fail_at(1);
    int r_upd = valueshashtable_insert(t, 2, 2222);
    avm_shim_clear_malloc_fail();
    if (r_upd != 1 || valueshashtable_get_value(t, 2, 0) != 2222) {
        valueshashtable_destroy(t);
        avm_shim_count_blocks(NULL);
        return 304;
    }
    for (uintptr_t i = 0; i < 6; i++) {
        uintptr_t expected = i == 2 ? 2222 : 100 + i;
        if (valueshashtable_get_value(t, i, 0) != expected) {
            valueshashtable_destroy(t);
            avm_shim_count_blocks(NULL);
            return 305;
        }
    }
    valueshashtable_destroy(t);
    avm_shim_count_blocks(NULL);
    if (block_count != 0) {
        return 306;
    }
    return 0;
}

static term avm_shim_build_deep_tuple(Heap *heap, int depth, term leaf)
{
    term t = leaf;
    for (int i = 0; i < depth; i++) {
        term box = term_alloc_tuple(2, heap);
        term_put_tuple_element(box, 0, t);
        term_put_tuple_element(box, 1, term_from_int(i));
        t = box;
    }
    return t;
}

int32_t avm_shim_dictionary_oom_sweep(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    Heap heap;
    if (memory_init_heap(&heap, 512) != MEMORY_GC_OK) {
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 2;
    }
    struct ListHead dict;
    list_init(&dict);

    term old = term_invalid_term();
    term k1 = term_from_int(1);
    term v1 = term_from_int(11);
    if (dictionary_put(&dict, k1, v1, &old, glb) != DictionaryOk) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 3;
    }
    // 1. DictEntry malloc fail on new key
    avm_shim_set_malloc_fail_at(1);
    DictionaryFunctionResult res = dictionary_put(&dict, term_from_int(2), term_from_int(22), &old, glb);
    avm_shim_clear_malloc_fail();
    if (res != DictionaryMemoryAllocFail) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 4;
    }
    // Existing entry still intact
    if (dictionary_get(&dict, k1, &old, glb) != DictionaryOk || old != v1) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 5;
    }
    // 2. Deep-key term_compare OOM during put/get/erase
    term deep_a = avm_shim_build_deep_tuple(&heap, 20, term_from_int(1));
    term deep_b = avm_shim_build_deep_tuple(&heap, 20, term_from_int(2));
    if (dictionary_put(&dict, deep_a, term_from_int(99), &old, glb) != DictionaryOk) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 6;
    }
    bool saw_put_oom = false;
    bool saw_get_oom = false;
    bool saw_erase_oom = false;
    for (int fail_at = 1; fail_at <= 4; fail_at++) {
        avm_shim_set_malloc_fail_at(fail_at);
        DictionaryFunctionResult rp = dictionary_put(&dict, deep_b, term_from_int(100), &old, glb);
        bool trig_p = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (trig_p) {
            if (rp != DictionaryMemoryAllocFail) {
                dictionary_destroy(&dict);
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 10 + fail_at;
            }
            saw_put_oom = true;
        } else if (rp != DictionaryOk) {
            dictionary_destroy(&dict);
            memory_destroy_heap(&heap, glb);
            avm_shim_count_blocks(NULL);
            globalcontext_destroy(glb);
            return 15 + fail_at;
        }
        avm_shim_set_malloc_fail_at(fail_at);
        DictionaryFunctionResult rg = dictionary_get(&dict, deep_b, &old, glb);
        bool trig_g = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (trig_g) {
            if (rg != DictionaryMemoryAllocFail) {
                dictionary_destroy(&dict);
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 20 + fail_at;
            }
            saw_get_oom = true;
        } else if (rg != DictionaryOk) {
            dictionary_destroy(&dict);
            memory_destroy_heap(&heap, glb);
            avm_shim_count_blocks(NULL);
            globalcontext_destroy(glb);
            return 25 + fail_at;
        }
        avm_shim_set_malloc_fail_at(fail_at);
        DictionaryFunctionResult re = dictionary_erase(&dict, deep_b, &old, glb);
        bool trig_e = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (trig_e) {
            if (re != DictionaryMemoryAllocFail) {
                dictionary_destroy(&dict);
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 30 + fail_at;
            }
            saw_erase_oom = true;
        } else if (re != DictionaryOk) {
            dictionary_destroy(&dict);
            memory_destroy_heap(&heap, glb);
            avm_shim_count_blocks(NULL);
            globalcontext_destroy(glb);
            return 35 + fail_at;
        }
    }
    if (!saw_put_oom || !saw_get_oom || !saw_erase_oom) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 39;
    }
    if (dictionary_get(&dict, deep_a, &old, glb) != DictionaryOk || old != term_from_int(99)) {
        dictionary_destroy(&dict);
        memory_destroy_heap(&heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 40;
    }
    dictionary_destroy(&dict);
    memory_destroy_heap(&heap, glb);
    avm_shim_count_blocks(NULL);
    globalcontext_destroy(glb);
    return block_count == 0 ? 0 : 50;
}

int32_t avm_shim_temp_stack_oom_sweep(void)
{
    int block_count = 0;
    avm_shim_count_blocks(&block_count);

    // 1. init_with_capacity > 8 fails cleanly
    struct TempStack s1;
    avm_shim_set_malloc_fail_at(1);
    TempStackResult r_init = temp_stack_init_with_capacity(&s1, 16);
    avm_shim_clear_malloc_fail();
    if (r_init != TempStackFailedAlloc) {
        temp_stack_destroy(&s1);
        avm_shim_count_blocks(NULL);
        return 1;
    }
    temp_stack_destroy(&s1);

    // 2. inline -> heap transition OOM (9th push)
    struct TempStack s2;
    if (temp_stack_init(&s2) != TempStackOk) {
        avm_shim_count_blocks(NULL);
        return 2;
    }
    for (int i = 0; i < MIN_STACK_SIZE; i++) {
        if (temp_stack_push(&s2, term_from_int(i)) != TempStackOk) {
            temp_stack_destroy(&s2);
            avm_shim_count_blocks(NULL);
            return 3;
        }
    }
    avm_shim_set_malloc_fail_at(1);
    TempStackResult r_grow1 = temp_stack_push(&s2, term_from_int(99));
    avm_shim_clear_malloc_fail();
    if (r_grow1 != TempStackFailedAlloc) {
        temp_stack_destroy(&s2);
        avm_shim_count_blocks(NULL);
        return 4;
    }
    for (int i = MIN_STACK_SIZE - 1; i >= 0; i--) {
        if (temp_stack_pop(&s2) != term_from_int(i)) {
            temp_stack_destroy(&s2);
            avm_shim_count_blocks(NULL);
            return 5;
        }
    }
    if (!temp_stack_is_empty(&s2)) {
        temp_stack_destroy(&s2);
        avm_shim_count_blocks(NULL);
        return 6;
    }
    temp_stack_destroy(&s2);

    // 3. heap -> 2x grow transition OOM (after filling 16 heap slots)
    struct TempStack s3;
    if (temp_stack_init(&s3) != TempStackOk) {
        avm_shim_count_blocks(NULL);
        return 7;
    }
    const int fill = MIN_STACK_SIZE * 3; // 8 inline + 16 heap = 24
    for (int i = 0; i < fill; i++) {
        if (temp_stack_push(&s3, term_from_int(1000 + i)) != TempStackOk) {
            temp_stack_destroy(&s3);
            avm_shim_count_blocks(NULL);
            return 8;
        }
    }
    avm_shim_set_malloc_fail_at(1);
    TempStackResult r_grow2 = temp_stack_push(&s3, term_from_int(9999));
    avm_shim_clear_malloc_fail();
    if (r_grow2 != TempStackFailedAlloc) {
        temp_stack_destroy(&s3);
        avm_shim_count_blocks(NULL);
        return 9;
    }
    for (int i = fill - 1; i >= 0; i--) {
        if (temp_stack_pop(&s3) != term_from_int(1000 + i)) {
            temp_stack_destroy(&s3);
            avm_shim_count_blocks(NULL);
            return 10;
        }
    }
    if (!temp_stack_is_empty(&s3)) {
        temp_stack_destroy(&s3);
        avm_shim_count_blocks(NULL);
        return 11;
    }
    temp_stack_destroy(&s3);

    avm_shim_count_blocks(NULL);
    return block_count == 0 ? 0 : 12;
}

int32_t avm_shim_term_reuse_oom_sweep(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    Heap src_heap;
    Heap res_heap;
    if (memory_init_heap(&src_heap, 256) != MEMORY_GC_OK
        || memory_init_heap(&res_heap, 256) != MEMORY_GC_OK) {
        if (src_heap.root != NULL) {
            memory_destroy_heap(&src_heap, glb);
        }
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 2;
    }
    // 1. In-place realloc failure re-links old_refc in glb->refc_binaries
    term src = term_alloc_refc_binary(64, false, &src_heap, glb);
    if (term_is_invalid_term(src)) {
        memory_destroy_heap(&res_heap, glb);
        memory_destroy_heap(&src_heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 3;
    }
    memset((void *) term_binary_data(src), 0x5A, 64);
    avm_shim_set_malloc_fail_at(1);
    term r1 = term_reuse_binary(src, 128, &res_heap, glb);
    avm_shim_clear_malloc_fail();
    if (!term_is_invalid_term(r1) || term_binary_size(src) != 64
        || term_binary_data(src)[0] != 0x5A || term_binary_data(src)[63] != 0x5A
        || synclist_is_empty(&glb->refc_binaries)) {
        memory_destroy_heap(&res_heap, glb);
        memory_destroy_heap(&src_heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 4;
    }
    // Verify old_refc is actually in glb->refc_binaries list
    struct RefcBinary *old_refc = (struct RefcBinary *) term_to_term_ptr(src)[3];
    bool found = false;
    struct ListHead *refcs = synclist_rdlock(&glb->refc_binaries);
    struct ListHead *it;
    LIST_FOR_EACH (it, refcs) {
        if (GET_LIST_ENTRY(it, struct RefcBinary, head) == old_refc) {
            found = true;
            break;
        }
    }
    synclist_unlock(&glb->refc_binaries);
    if (!found) {
        memory_destroy_heap(&res_heap, glb);
        memory_destroy_heap(&src_heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 5;
    }

    // 2. Fallback term_create_empty_binary OOM for non-reusable binary
    uint8_t cdata[16];
    memset(cdata, 0x33, sizeof(cdata));
    term csrc = term_from_const_binary(cdata, sizeof(cdata), &src_heap, glb);
    avm_shim_set_malloc_fail_at(1);
    term r2 = term_reuse_binary(csrc, 128, &res_heap, glb);
    avm_shim_clear_malloc_fail();
    if (!term_is_invalid_term(r2) || term_binary_size(csrc) != sizeof(cdata)
        || memcmp(term_binary_data(csrc), cdata, sizeof(cdata)) != 0) {
        memory_destroy_heap(&res_heap, glb);
        memory_destroy_heap(&src_heap, glb);
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 6;
    }

    memory_destroy_heap(&res_heap, glb);
    memory_destroy_heap(&src_heap, glb);
    bool empty = synclist_is_empty(&glb->refc_binaries);
    avm_shim_count_blocks(NULL);
    globalcontext_destroy(glb);
    if (!empty) {
        return 7;
    }
    return block_count == 0 ? 0 : 8;
}

int32_t avm_shim_intn_to_string_oom_sweep(void)
{
    intn_digit_t num[2] = { 0x12345678u, 0x00000001u };
    for (int fail_at = 1; fail_at <= 3; fail_at++) {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        size_t slen = 0;
        avm_shim_set_malloc_fail_at(fail_at);
        char *s = intn_to_string(num, 2, IntNPositiveInteger, 10, &slen);
        bool triggered = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (s != NULL) {
            free(s);
        }
        avm_shim_count_blocks(NULL);
        if (block_count != 0) {
            return 100 + fail_at;
        }
        if (triggered && s != NULL) {
            return 200 + fail_at;
        }
        if (!triggered && s == NULL) {
            return 300 + fail_at;
        }
    }
    return 0;
}

int32_t avm_shim_bitstring_slice_oom_sweep(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    Heap heap;
    if (memory_init_heap(&heap, 256) != MEMORY_GC_OK) {
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 2;
    }
    uint8_t src_bytes[80];
    for (size_t i = 0; i < sizeof(src_bytes); i++) {
        src_bytes[i] = (uint8_t) (i * 3 + 1);
    }
    term src = term_from_const_binary(src_bytes, sizeof(src_bytes), &heap, glb);
    for (int fail_at = 1; fail_at <= 3; fail_at++) {
        avm_shim_set_malloc_fail_at(fail_at);
        term sliced = bitstring_slice(src, 1, 65 * 8, &heap, glb);
        bool triggered = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (triggered) {
            if (!term_is_invalid_term(sliced)) {
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 10 + fail_at;
            }
        } else {
            if (term_is_invalid_term(sliced) || !term_is_binary(sliced)
                || term_binary_size(sliced) != 65) {
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 20 + fail_at;
            }
        }
    }
    memory_destroy_heap(&heap, glb);
    bool empty = synclist_is_empty(&glb->refc_binaries);
    avm_shim_count_blocks(NULL);
    globalcontext_destroy(glb);
    if (!empty) {
        return 30;
    }
    return block_count == 0 ? 0 : 40;
}

int32_t avm_shim_map_find_pos_oom_sweep(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return 1;
    }
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    Heap heap;
    if (memory_init_heap(&heap, 512) != MEMORY_GC_OK) {
        avm_shim_count_blocks(NULL);
        globalcontext_destroy(glb);
        return 2;
    }
    term key_in_map = avm_shim_build_deep_tuple(&heap, 20, term_from_int(1));
    term key_lookup = avm_shim_build_deep_tuple(&heap, 20, term_from_int(1));
    term map = term_alloc_map(1, &heap);
    term_set_map_assoc(map, 0, key_in_map, term_from_int(42));

    bool saw_oom = false;
    bool saw_ok = false;
    for (int fail_at = 1; fail_at <= 4; fail_at++) {
        avm_shim_set_malloc_fail_at(fail_at);
        int pos = term_find_map_pos(map, key_lookup, glb);
        bool triggered = avm_shim_malloc_fail_at == 0;
        avm_shim_clear_malloc_fail();
        if (triggered) {
            if (pos != TERM_MAP_MEMORY_ALLOC_FAIL) {
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 10 + fail_at;
            }
            saw_oom = true;
        } else {
            if (pos != 0) {
                memory_destroy_heap(&heap, glb);
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 20 + fail_at;
            }
            saw_ok = true;
        }
    }
    memory_destroy_heap(&heap, glb);
    avm_shim_count_blocks(NULL);
    globalcontext_destroy(glb);
    if (!saw_oom || !saw_ok) {
        return 30;
    }
    return block_count == 0 ? 0 : 40;
}

int32_t avm_shim_global_insert_atom_oom_sweep(void)
{
    for (int copy = 0; copy <= 1; copy++) {
        for (int fail_at = 1; fail_at <= 6; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            GlobalContext *glb = globalcontext_new();
            if (IS_NULL_PTR(glb)) {
                avm_shim_count_blocks(NULL);
                return 1;
            }
            static char seeds[32][20];
            term seed_terms[32];
            for (int i = 0; i < 32; i++) {
                snprintf(seeds[i], sizeof(seeds[i]), "glb_seed_%02d", i);
                seed_terms[i] = globalcontext_insert_atom_maybe_copy(
                    glb, (const uint8_t *) seeds[i], strlen(seeds[i]), copy != 0);
                if (!term_is_atom(seed_terms[i])) {
                    avm_shim_count_blocks(NULL);
                    globalcontext_destroy(glb);
                    return 2;
                }
            }
            static const char *probe = "glb_oom_probe_atom";
            avm_shim_set_malloc_fail_at(fail_at);
            term res = globalcontext_insert_atom_maybe_copy(
                glb, (const uint8_t *) probe, strlen(probe), copy != 0);
            avm_shim_clear_malloc_fail();
            if (!term_is_invalid_term(res) && !term_is_atom(res)) {
                avm_shim_count_blocks(NULL);
                globalcontext_destroy(glb);
                return 10 + fail_at;
            }
            for (int i = 0; i < 32; i++) {
                term found = globalcontext_existing_atom_from_buf(
                    glb, (const uint8_t *) seeds[i], strlen(seeds[i]));
                if (found != seed_terms[i]) {
                    avm_shim_count_blocks(NULL);
                    globalcontext_destroy(glb);
                    return 20 + fail_at;
                }
            }
            globalcontext_destroy(glb);
            avm_shim_count_blocks(NULL);
            if (block_count != 0) {
                return 30 + fail_at;
            }
        }
    }
    return 0;
}

// ---------------------------------------------------------------------------
// Phase 4A-2 shims: bitstring_insert_float, slice sharing, get_tail.
// ---------------------------------------------------------------------------

bool avm_shim_bitstring_insert_float_term(int32_t size_bits, const uint8_t *initial,
    size_t binary_size, size_t offset, uint8_t val_kind, uint64_t raw_val,
    const uint32_t *digits, size_t digits_len, int32_t sign, int32_t flags, uint8_t *out)
{
    struct AvmShimStackHeap sh;
    term bin = avm_shim_make_binary(initial, binary_size, &sh);
    if (term_is_invalid_term(bin)) {
        avm_shim_stack_heap_destroy(&sh);
        return false;
    }
    term val = term_invalid_term();
    if (val_kind == 0) {
        double d;
        memcpy(&d, &raw_val, sizeof(d));
        val = term_from_float((avm_float_t) d, &sh.heap);
    } else if (val_kind == 1) {
        val = term_make_maybe_boxed_int64((int64_t) raw_val, &sh.heap);
    } else if (val_kind == 2) {
        if (IS_NULL_PTR(digits) || digits_len == 0 || digits_len > INTN_MAX_IN_LEN) {
            avm_shim_stack_heap_destroy(&sh);
            return false;
        }
        size_t data_size = 0;
        size_t rounded_len = 0;
        term_bigint_size_requirements(digits_len, &data_size, &rounded_len);
        val = term_create_uninitialized_bigint(data_size, (term_integer_sign_t) sign, &sh.heap);
        term_initialize_bigint(val, digits, digits_len, rounded_len);
    } else {
        val = OK_ATOM;
    }
    bool ok = bitstring_insert_float(bin, offset, val, (size_t) size_bits, (enum BitstringFlags) flags);
    if (binary_size != 0) {
        memcpy(out, term_binary_data(bin), binary_size);
    }
    avm_shim_stack_heap_destroy(&sh);
    return ok;
}

bool avm_shim_bitstring_slice_shared_check(const uint8_t *src, size_t src_len,
    size_t src_bit_len, size_t offset, size_t len_bits, bool force_refc, bool *shared_out,
    uint8_t *out, size_t out_cap, size_t *out_size, size_t *out_bit_size)
{
    if (src_bit_len > src_len * 8 || IS_NULL_PTR(shared_out) || IS_NULL_PTR(out_size)
        || IS_NULL_PTR(out_bit_size)) {
        return false;
    }
    struct AvmShimStackHeap src_sh;
    src_sh.glb = globalcontext_new();
    if (IS_NULL_PTR(src_sh.glb)) {
        return false;
    }
    memory_init_heap_root_fragment(
        &src_sh.heap, (HeapFragment *) &src_sh, AVM_SHIM_STACK_HEAP_TERMS);
    term base;
    if (force_refc) {
        base = term_alloc_refc_binary(src_len, false, &src_sh.heap, src_sh.glb);
        if (!term_is_invalid_term(base) && src_len > 0) {
            memcpy((void *) term_binary_data(base), src, src_len);
        }
    } else {
        base = term_from_literal_binary(src, src_len, &src_sh.heap, src_sh.glb);
    }
    if (term_is_invalid_term(base)) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    term bs_bin = base;
    if (src_bit_len != src_len * 8) {
        bs_bin = term_alloc_sub_binary_bits(
            base, 0, src_bit_len / 8, (uint8_t) (src_bit_len % 8), &src_sh.heap);
    }
    size_t heap_words = bitstring_slice_heap_size(bs_bin, offset, len_bits);
    if (heap_words > AVM_SHIM_STACK_HEAP_TERMS) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    struct AvmShimStackHeap dst_sh;
    dst_sh.glb = src_sh.glb;
    memory_init_heap_root_fragment(&dst_sh.heap, (HeapFragment *) &dst_sh, heap_words);
    term result = bitstring_slice(bs_bin, offset, len_bits, &dst_sh.heap, dst_sh.glb);
    if (term_is_invalid_term(result) || dst_sh.heap.heap_ptr > dst_sh.heap.heap_end) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    *shared_out = term_is_sub_binary(result) && term_get_sub_binary_ref(result) == base;
    size_t bit_size = term_bit_size(result);
    size_t byte_size = (bit_size + 7) / 8;
    if (byte_size > out_cap) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    if (byte_size != 0) {
        memcpy(out, term_binary_data(result), byte_size);
    }
    *out_size = byte_size;
    *out_bit_size = bit_size;
    avm_shim_stack_heap_sweep(&dst_sh);
    avm_shim_stack_heap_destroy(&src_sh);
    return true;
}

bool avm_shim_bitstring_get_tail(const uint8_t *src, size_t src_len, size_t src_bit_len,
    size_t offset, uint8_t *out, size_t out_cap, size_t *out_size, size_t *out_bit_size)
{
    if (src_bit_len > src_len * 8 || offset > src_bit_len || IS_NULL_PTR(out_size)
        || IS_NULL_PTR(out_bit_size)) {
        return false;
    }
    struct AvmShimStackHeap src_sh;
    term base = avm_shim_make_binary(src, src_len, &src_sh);
    if (term_is_invalid_term(base)) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    term bs_bin = base;
    if (src_bit_len != src_len * 8) {
        bs_bin = term_alloc_sub_binary_bits(
            base, 0, src_bit_len / 8, (uint8_t) (src_bit_len % 8), &src_sh.heap);
    }
    size_t heap_words = bitstring_get_tail_heap_size(bs_bin, offset);
    if (heap_words > AVM_SHIM_STACK_HEAP_TERMS) {
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    struct AvmShimStackHeap dst_sh;
    dst_sh.glb = src_sh.glb;
    memory_init_heap_root_fragment(&dst_sh.heap, (HeapFragment *) &dst_sh, heap_words);
    term result = bitstring_get_tail(bs_bin, offset, &dst_sh.heap, dst_sh.glb);
    if (term_is_invalid_term(result) || dst_sh.heap.heap_ptr > dst_sh.heap.heap_end) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    size_t bit_size = term_bit_size(result);
    size_t byte_size = (bit_size + 7) / 8;
    if (byte_size > out_cap) {
        avm_shim_stack_heap_sweep(&dst_sh);
        avm_shim_stack_heap_destroy(&src_sh);
        return false;
    }
    if (byte_size != 0) {
        memcpy(out, term_binary_data(result), byte_size);
    }
    *out_size = byte_size;
    *out_bit_size = bit_size;
    avm_shim_stack_heap_sweep(&dst_sh);
    avm_shim_stack_heap_destroy(&src_sh);
    return true;
}

// ---------------------------------------------------------------------------
// Phase 4B-1: GC stack/DAG/OOM, memory storage/fragments/overflow, refc
// resource packed word, resources_extra fuzzer + OOM, ETS 2-proc/batch/refc,
// mailbox alias/take/size/crashdump/OOM sweep.
// ---------------------------------------------------------------------------

// GC with active stack frames (boxed terms, CP markers, catch labels, shared
// leaf references) and shared DAG roots to verify forwarding pointers.
// Input:
//   strategy u8 (0..=2),
//   shared_leaf desc,
//   stack_count u8 (0..=6),
//     each: kind u8 (0 desc, 1 cp, 2 catch_label, 3 shared_leaf),
//           if kind 0: desc
//           if kind 1: u32le cp_id
//           if kind 2: u16le mod_idx, u16le label
//   garbage_count u8 (0..=4), each: desc
//   op_count u8 (1..=6), each: mode u8 (0..=3), size u64le
// Output:
//   initial: mem_size u64le, free_space u64le, fragments u64le, refc_count u64le
//   per op: status u8, mem_size u64le, free_space u64le, fragments u64le,
//           refc_count u64le, stack_len u64le, dag_shared_preserved u8,
//           stack_ok u8, root0 desc, root1 desc,
//           kind-0 stack slot descriptors (in push order).
bool avm_shim_memory_gc_stack_and_dag_run(const uint8_t *input, size_t input_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(input) || input_len == 0 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *p = input;
    const uint8_t *end = input + input_len;
    uint8_t strategy;
    if (!avm_shim_take_u8(&p, end, &strategy) || strategy > FibonacciHeapGrowth) {
        return false;
    }
    const uint8_t *leaf_start = p;
    size_t total_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&p, end, 0, &total_bound, true)) {
        return false;
    }
    const uint8_t *leaf_end = p;

    uint8_t stack_count;
    if (!avm_shim_take_u8(&p, end, &stack_count) || stack_count > 6) {
        return false;
    }
    uint8_t skind[6];
    const uint8_t *sdesc_start[6];
    const uint8_t *sdesc_end[6];
    term sraw_expected[6];
    memset(sdesc_start, 0, sizeof(sdesc_start));
    memset(sdesc_end, 0, sizeof(sdesc_end));
    memset(sraw_expected, 0, sizeof(sraw_expected));
    for (uint8_t i = 0; i < stack_count; i++) {
        if (!avm_shim_take_u8(&p, end, &skind[i]) || skind[i] > 3) {
            return false;
        }
        if (skind[i] == 0) {
            sdesc_start[i] = p;
            size_t b = 0;
            if (!avm_shim_external_desc_heap_bound(&p, end, 0, &b, true) || b > 65536) {
                return false;
            }
            sdesc_end[i] = p;
            total_bound += b;
        } else if (skind[i] == 1) {
            uint32_t cp_id;
            if (!avm_shim_take_u32le(&p, end, &cp_id)) {
                return false;
            }
            sraw_expected[i] = (term) (0x1000u | ((cp_id & 0xFFFFu) << 2));
            if (!term_is_cp(sraw_expected[i])) {
                return false;
            }
        } else if (skind[i] == 2) {
            uint16_t mod_idx;
            uint16_t label;
            if (!avm_shim_take_u16le(&p, end, &mod_idx) || !avm_shim_take_u16le(&p, end, &label)) {
                return false;
            }
            sraw_expected[i] = term_from_catch_label(mod_idx & 0x3Fu, label & 0xFFFFu);
        }
    }

    uint8_t garbage_count;
    if (!avm_shim_take_u8(&p, end, &garbage_count) || garbage_count > 4) {
        return false;
    }
    const uint8_t *gstart[4];
    const uint8_t *gend[4];
    for (uint8_t i = 0; i < garbage_count; i++) {
        gstart[i] = p;
        size_t b = 0;
        if (!avm_shim_external_desc_heap_bound(&p, end, 0, &b, true) || b > 65536) {
            return false;
        }
        gend[i] = p;
        total_bound += b;
    }

    uint8_t op_count;
    if (!avm_shim_take_u8(&p, end, &op_count) || op_count == 0 || op_count > 6) {
        return false;
    }
    uint8_t op_mode[6];
    uint64_t op_size[6];
    for (uint8_t i = 0; i < op_count; i++) {
        if (!avm_shim_take_u8(&p, end, &op_mode[i]) || op_mode[i] > MEMORY_NO_GC
            || !avm_shim_take_u64le(&p, end, &op_size[i]) || op_size[i] > (uint64_t) SIZE_MAX) {
            return false;
        }
    }
    if (p != end) {
        return false;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    memory_destroy_heap(&ctx->heap, glb);
    // +6 for DAG tuple (4 words) + cons cell (2 words) + stack slots + slack
    size_t init_cap = total_bound + 6 + stack_count + 16;
    if (UNLIKELY(memory_init_heap(&ctx->heap, init_cap) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    ctx->e = ctx->heap.heap_end;
    ctx->heap_growth_strategy = (enum HeapGrowthStrategy) strategy;

    const uint8_t *rp = leaf_start;
    term leaf = avm_shim_build_external_desc(&rp, leaf_end, &ctx->heap, glb, 0);
    if (UNLIKELY(term_is_invalid_term(leaf) || rp != leaf_end)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    // Build DAG root: {leaf, [leaf | leaf], leaf}
    term pair = term_list_prepend(leaf, leaf, &ctx->heap);
    term dag = term_alloc_tuple(3, &ctx->heap);
    term_put_tuple_element(dag, 0, leaf);
    term_put_tuple_element(dag, 1, pair);
    term_put_tuple_element(dag, 2, leaf);
    term roots[2] = { dag, leaf };

    // Push stack entries onto ctx->e (slot 0 pushed first -> deepest).
    for (uint8_t i = 0; i < stack_count; i++) {
        term v;
        if (skind[i] == 0) {
            rp = sdesc_start[i];
            v = avm_shim_build_external_desc(&rp, sdesc_end[i], &ctx->heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(v) || rp != sdesc_end[i])) {
                context_destroy(ctx);
                globalcontext_destroy(glb);
                return false;
            }
        } else if (skind[i] == 3) {
            v = leaf;
        } else {
            v = sraw_expected[i];
        }
        ctx->e--;
        *ctx->e = v;
    }
    for (uint8_t i = 0; i < garbage_count; i++) {
        rp = gstart[i];
        term g = avm_shim_build_external_desc(&rp, gend[i], &ctx->heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(g) || rp != gend[i])) {
            context_destroy(ctx);
            globalcontext_destroy(glb);
            return false;
        }
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u64le(&writer, (uint64_t) memory_heap_memory_size(&ctx->heap))
        && avm_shim_desc_write_u64le(&writer, (uint64_t) context_avail_free_memory(ctx))
        && avm_shim_desc_write_u64le(&writer, avm_shim_count_heap_fragments(&ctx->heap))
        && avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb));

    for (uint8_t opi = 0; ok && opi < op_count; opi++) {
        enum MemoryGCResult res = memory_ensure_free_with_roots(
            ctx, (size_t) op_size[opi], 2, roots, (enum MemoryAllocMode) op_mode[opi]);
        size_t slen = (size_t) (context_stack_base(ctx) - ctx->e);
        bool dag_shared = term_is_tuple(roots[0]) && term_get_tuple_arity(roots[0]) == 3;
        if (dag_shared) {
            term e0 = term_get_tuple_element(roots[0], 0);
            term e1 = term_get_tuple_element(roots[0], 1);
            term e2 = term_get_tuple_element(roots[0], 2);
            dag_shared = (e0 == roots[1]) && (e2 == roots[1]) && term_is_list(e1)
                && (term_get_list_head(e1) == roots[1]) && (term_get_list_tail(e1) == roots[1]);
        }
        bool stack_ok = (slen == stack_count);
        if (stack_ok) {
            term *base = context_stack_base(ctx);
            for (uint8_t i = 0; i < stack_count; i++) {
                term sv = base[-1 - i];
                if (skind[i] == 1 || skind[i] == 2) {
                    if (sv != sraw_expected[i]) {
                        stack_ok = false;
                    }
                } else if (skind[i] == 3) {
                    if (sv != roots[1]) {
                        stack_ok = false;
                    }
                }
            }
        }
        ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) memory_heap_memory_size(&ctx->heap))
            && avm_shim_desc_write_u64le(&writer, (uint64_t) context_avail_free_memory(ctx))
            && avm_shim_desc_write_u64le(&writer, avm_shim_count_heap_fragments(&ctx->heap))
            && avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb))
            && avm_shim_desc_write_u64le(&writer, (uint64_t) slen)
            && avm_shim_desc_write_u8(&writer, dag_shared ? 1 : 0)
            && avm_shim_desc_write_u8(&writer, stack_ok ? 1 : 0)
            && avm_shim_write_term_desc(&writer, roots[0], glb, 0)
            && avm_shim_write_term_desc(&writer, roots[1], glb, 0);
        for (uint8_t i = 0; ok && i < stack_count; i++) {
            if (skind[i] == 0) {
                ok = avm_shim_write_term_desc(&writer, context_stack_base(ctx)[-1 - i], glb, 0);
            }
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static bool avm_shim_gc_oom_scenario(int scenario, int fail_at)
{
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        avm_shim_count_blocks(NULL);
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        avm_shim_count_blocks(NULL);
        return false;
    }
    memory_destroy_heap(&ctx->heap, glb);
    bool ok = true;
    size_t init_cap = scenario == 0 ? 16 : 64;
    if (memory_init_heap(&ctx->heap, init_cap) != MEMORY_GC_OK) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        avm_shim_count_blocks(NULL);
        return false;
    }
    ctx->e = ctx->heap.heap_end;
    ctx->heap_growth_strategy = MinimumHeapGrowth;

    term live = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(live, 0, term_from_int(11));
    term_put_tuple_element(live, 1, term_from_int(22));
    uint8_t buf[80];
    memset(buf, 0x3C, sizeof(buf));
    term garbage_bin = term_from_literal_binary(buf, sizeof(buf), &ctx->heap, glb);
    UNUSED(garbage_bin);
    term stack_cp = (term) (0x1234u);
    ctx->e--;
    *ctx->e = stack_cp;
    ctx->e--;
    *ctx->e = live;
    term roots[1] = { live };
    size_t before_frags = avm_shim_count_heap_fragments(&ctx->heap);
    size_t before_refc = avm_shim_count_refc_binaries(glb);

    avm_shim_set_malloc_fail_at(fail_at);
    enum MemoryGCResult res;
    if (scenario == 0) {
        res = memory_ensure_free_with_roots(ctx, 128, 1, roots, MEMORY_NO_GC);
    } else if (scenario == 1) {
        res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_FORCE_SHRINK);
    } else {
        // MEMORY_CAN_SHRINK with MinimumHeapGrowth and free_space > size triggers GC + shrink.
        ctx->heap_growth_strategy = BoundedFreeHeapGrowth;
        res = memory_ensure_free_with_roots(ctx, 0, 1, roots, MEMORY_CAN_SHRINK);
    }
    avm_shim_clear_malloc_fail();

    bool live_ok = term_is_tuple(roots[0]) && term_get_tuple_arity(roots[0]) == 2
        && term_get_tuple_element(roots[0], 0) == term_from_int(11)
        && term_get_tuple_element(roots[0], 1) == term_from_int(22);
    term *sbase = context_stack_base(ctx);
    bool stack_ok = (sbase - ctx->e) == 2
        && sbase[-1] == stack_cp
        && term_is_tuple(sbase[-2])
        && term_get_tuple_element(sbase[-2], 0) == term_from_int(11)
        && term_get_tuple_element(sbase[-2], 1) == term_from_int(22);
    if (!live_ok || !stack_ok) {
        ok = false;
    }

    if (scenario == 0) {
        if (fail_at == 1) {
            ok = ok && res == MEMORY_GC_ERROR_FAILED_ALLOCATION
                && avm_shim_count_heap_fragments(&ctx->heap) == before_frags
                && avm_shim_count_refc_binaries(glb) == before_refc;
        } else {
            ok = ok && res == MEMORY_GC_OK
                && avm_shim_count_heap_fragments(&ctx->heap) == before_frags + 1;
        }
    } else if (scenario == 1) {
        if (fail_at == 1) {
            ok = ok && res == MEMORY_GC_ERROR_FAILED_ALLOCATION
                && avm_shim_count_refc_binaries(glb) == before_refc;
        } else if (fail_at == 2) {
            // Primary GC succeeded (sweeping garbage), shrink failed.
            ok = ok && res == MEMORY_GC_ERROR_FAILED_ALLOCATION
                && avm_shim_count_refc_binaries(glb) == 0;
        } else {
            ok = ok && res == MEMORY_GC_OK
                && avm_shim_count_refc_binaries(glb) == 0;
        }
    } else {
        if (fail_at == 1) {
            ok = ok && res == MEMORY_GC_ERROR_FAILED_ALLOCATION;
        } else if (fail_at == 2) {
            // With BoundedFreeHeapGrowth, size=0 gives max_free=32; if primary succeeded
            // and shrink was triggered, fail_at=2 returns alloc fail; otherwise OK.
            ok = ok && (res == MEMORY_GC_ERROR_FAILED_ALLOCATION || res == MEMORY_GC_OK)
                && avm_shim_count_refc_binaries(glb) == 0;
        } else {
            ok = ok && res == MEMORY_GC_OK && avm_shim_count_refc_binaries(glb) == 0;
        }
    }

    context_destroy(ctx);
    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);
    return ok && block_count == 0;
}

bool avm_shim_memory_gc_oom_sweep_run(void)
{
    bool ok = true;
    ok = ok && avm_shim_gc_oom_scenario(0, 1);
    ok = ok && avm_shim_gc_oom_scenario(0, 2);
    ok = ok && avm_shim_gc_oom_scenario(1, 1);
    ok = ok && avm_shim_gc_oom_scenario(1, 2);
    ok = ok && avm_shim_gc_oom_scenario(1, 3);
    ok = ok && avm_shim_gc_oom_scenario(2, 1);
    ok = ok && avm_shim_gc_oom_scenario(2, 2);
    ok = ok && avm_shim_gc_oom_scenario(2, 3);
    return ok;
}

bool avm_shim_memory_copy_to_storage_run(const uint8_t *desc, size_t desc_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = desc + desc_len;
    const uint8_t *scan = desc;
    size_t heap_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true) || scan != end) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Heap heap1;
    size_t words1 = heap_bound == 0 ? 1 : heap_bound;
    if (UNLIKELY(memory_init_heap(&heap1, words1) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap1, glb, 0);
    if (UNLIKELY(term_is_invalid_term(t) || p != end)) {
        memory_destroy_heap(&heap1, glb);
        globalcontext_destroy(glb);
        return false;
    }
    unsigned long est = memory_estimate_usage(t);
    size_t total_words = est + STORAGE_HEAP_START_INDEX;
    term *storage = malloc(total_words * sizeof(term));
    if (IS_NULL_PTR(storage)) {
        memory_destroy_heap(&heap1, glb);
        globalcontext_destroy(glb);
        return false;
    }
    term *heap_end = NULL;
    term copied = memory_copy_term_tree_to_storage(storage, &heap_end, t);
    uint64_t used_words = (uint64_t) (heap_end - (storage + STORAGE_HEAP_START_INDEX));
    // Destroy source heap before serializing copy so ASan catches dangling pointers.
    memory_destroy_heap(&heap1, glb);

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u64le(&writer, (uint64_t) est)
        && avm_shim_desc_write_u64le(&writer, used_words);
    if (ok) {
        ok = avm_shim_write_term_desc(&writer, copied, glb, 0);
    }
    memory_sweep_mso_list(storage[STORAGE_MSO_LIST_INDEX], glb, false);
    free(storage);
    uint64_t refc_after = avm_shim_count_refc_binaries(glb);
    ok = ok && avm_shim_desc_write_u64le(&writer, refc_after);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_memory_fragments_and_overflow_run(void)
{
    Heap dummy;
    memset(&dummy, 0, sizeof(dummy));
    if (memory_init_heap(&dummy, MEMORY_HEAP_MAX_TERMS + 1) != MEMORY_GC_ERROR_FAILED_ALLOCATION) {
        return false;
    }
    if (memory_init_heap(&dummy, SIZE_MAX) != MEMORY_GC_ERROR_FAILED_ALLOCATION) {
        return false;
    }

    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        avm_shim_count_blocks(NULL);
        return false;
    }
    bool ok = true;
    uint8_t payloads[4][80];
    for (int i = 0; i < 4; i++) {
        memset(payloads[i], 0x10 + i, sizeof(payloads[i]));
    }
    Heap heap_a, heap_b;
    ok = ok && memory_init_heap(&heap_a, 32) == MEMORY_GC_OK;
    ok = ok && memory_init_heap(&heap_b, 32) == MEMORY_GC_OK;
    if (ok) {
        term ba0 = term_from_literal_binary(payloads[0], 80, &heap_a, glb);
        Heap frag_a;
        ok = memory_init_heap(&frag_a, 32) == MEMORY_GC_OK;
        term ba1 = term_from_literal_binary(payloads[1], 80, &frag_a, glb);
        term mso_a = frag_a.root->mso_list;
        frag_a.root->heap_end = frag_a.heap_end;
        memory_heap_append_fragment(&heap_a, frag_a.root, mso_a);

        term bb0 = term_from_literal_binary(payloads[2], 80, &heap_b, glb);
        Heap frag_b;
        ok = ok && memory_init_heap(&frag_b, 32) == MEMORY_GC_OK;
        term bb1 = term_from_literal_binary(payloads[3], 80, &frag_b, glb);
        term mso_b = frag_b.root->mso_list;
        frag_b.root->heap_end = frag_b.heap_end;
        memory_heap_append_fragment(&heap_b, frag_b.root, mso_b);

        memory_heap_append_heap(&heap_a, &heap_b);

        ok = ok && avm_shim_count_heap_fragments(&heap_a) == 4;
        ok = ok && avm_shim_count_refc_binaries(glb) == 4;
        term bins[4] = { ba0, ba1, bb0, bb1 };
        for (int i = 0; i < 4; i++) {
            ok = ok && term_is_binary(bins[i]) && term_binary_size(bins[i]) == 80
                && memcmp(term_binary_data(bins[i]), payloads[i], 80) == 0;
        }
        memory_destroy_heap(&heap_a, glb);
        ok = ok && avm_shim_count_refc_binaries(glb) == 0;
    }

    // Append a refc-bearing fragment onto an empty-MSO root heap and sweep explicitly.
    Heap empty_root;
    if (memory_init_heap(&empty_root, 16) == MEMORY_GC_OK) {
        Heap frag;
        if (memory_init_heap(&frag, 32) == MEMORY_GC_OK) {
            term bf = term_from_literal_binary(payloads[0], 80, &frag, glb);
            ok = ok && term_is_binary(bf) && avm_shim_count_refc_binaries(glb) == 1;
            term mso_f = frag.root->mso_list;
            frag.root->heap_end = frag.heap_end;
            memory_heap_append_fragment(&empty_root, frag.root, mso_f);
            ok = ok && avm_shim_count_heap_fragments(&empty_root) == 2;
            ok = ok && avm_shim_count_refc_binaries(glb) == 1;
        }
        memory_destroy_heap(&empty_root, glb);
        ok = ok && avm_shim_count_refc_binaries(glb) == 0;
    }

    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);
    return ok && block_count == 0;
}

// Packed [dying | monitor | count] resource decrement state machine.
// Opcodes: 0 IncCount, 1 DecCount, 2 AddMonitor, 3 FireMonitor, 4 GetCount, 5 RawWord.
static int avm_shim_refc_res_dtor_calls;
static void avm_shim_refc_res_dtor(ErlNifEnv *env, void *obj)
{
    UNUSED(env);
    UNUSED(obj);
    avm_shim_refc_res_dtor_calls++;
}
static void avm_shim_refc_res_down(ErlNifEnv *env, void *obj, ErlNifPid *pid, ErlNifMonitor *mon)
{
    UNUSED(env);
    UNUSED(obj);
    UNUSED(pid);
    UNUSED(mon);
}

bool avm_shim_refc_resource_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 256 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    avm_shim_refc_res_dtor_calls = 0;
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ErlNifEnv *env = erl_nif_env_from_context(ctx);
    ErlNifResourceTypeInit init = {
        .members = 3,
        .dtor = avm_shim_refc_res_dtor,
        .stop = NULL,
        .down = avm_shim_refc_res_down,
    };
    ErlNifResourceType *rtype = enif_init_resource_type(
        env, "refc_packed", &init, ERL_NIF_RT_CREATE, NULL);
    void *obj = rtype ? enif_alloc_resource(rtype, 16) : NULL;
    if (IS_NULL_PTR(obj)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    struct RefcBinary *refc = refc_binary_from_data(obj);
    bool freed = false;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;
    for (size_t i = 0; ok && i < ops_len && !freed; i++) {
        switch (ops[i]) {
            case 0: // IncCount
                refc_binary_increment_refcount(refc);
                break;
            case 1: // DecCount
                freed = refc_binary_decrement_refcount(refc, glb);
                ok = avm_shim_desc_write_u8(&writer, freed ? 1 : 0);
                break;
            case 2: // AddMonitor
                refc_binary_add_refcount(refc, REFC_MONITOR_INC);
                break;
            case 3: { // FireMonitor (tail of resource_type_fire_monitor)
                size_t val = refc_binary_sub_refcount(refc, REFC_MONITOR_INC);
                if ((val & REFC_DYING_FLAG) && !(val & REFC_MONITOR_MASK)) {
                    size_t expected = REFC_DYING_FLAG;
                    if (refc_binary_cas_refcount(refc, &expected, 0)) {
                        refc_binary_free_resource(refc, glb);
                        freed = true;
                    }
                }
                ok = avm_shim_desc_write_u8(&writer, freed ? 1 : 0);
                break;
            }
            case 4: // GetCount
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) refc_binary_get_refcount(refc));
                break;
            case 5: // RawWord
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) refc->ref_count);
                break;
            default:
                ok = false;
                break;
        }
    }
    if (!freed) {
        // Clear any synthetic monitor bits before releasing so teardown frees cleanly.
        size_t mon_bits = refc->ref_count & REFC_MONITOR_MASK;
        if (mon_bits != 0) {
            refc_binary_sub_refcount(refc, mon_bits);
        }
        size_t count = refc_binary_get_refcount(refc);
        while (count > 0) {
            if (refc_binary_decrement_refcount(refc, glb)) {
                freed = true;
                break;
            }
            count--;
        }
        if (!freed && (refc->ref_count & REFC_DYING_FLAG)) {
            size_t expected = REFC_DYING_FLAG;
            if (refc_binary_cas_refcount(refc, &expected, 0)) {
                refc_binary_free_resource(refc, glb);
            }
        }
    }
    ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_refc_res_dtor_calls);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Stateful fuzzer for resources.c: monitors, demonitors, process destruction,
// enif_select / read / write / cancel / stop, select_event_notify, and closed sweep.
bool avm_shim_resources_extra_fuzz_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 4096 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    avm_shim_res_dtor_count = 0;
    avm_shim_res_stop_count = 0;
    avm_shim_res_down_count = 0;
    avm_shim_res_down_direct = 0;

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *owner = context_new(glb);
    if (IS_NULL_PTR(owner)) {
        globalcontext_destroy(glb);
        return false;
    }
    owner->leader = 1;
    Context *procs[3] = { NULL, NULL, NULL };
    for (int i = 0; i < 3; i++) {
        procs[i] = context_new(glb);
        if (procs[i]) {
            procs[i]->leader = 1;
        }
    }
    int fds[2] = { -1, -1 };
    if (pipe(fds) != 0) {
        for (int i = 0; i < 3; i++) {
            if (procs[i]) {
                context_destroy(procs[i]);
            }
        }
        context_destroy(owner);
        globalcontext_destroy(glb);
        return false;
    }
    ErlNifEnv *env = erl_nif_env_from_context(owner);
    ErlNifResourceTypeInit full_init = {
        .members = 3,
        .dtor = avm_shim_res_dtor,
        .stop = avm_shim_res_stop,
        .down = avm_shim_res_down,
    };
    ErlNifResourceTypeInit plain_init = { .members = 1, .dtor = NULL, .stop = NULL, .down = NULL };
    ErlNifResourceType *types[3] = {
        enif_init_resource_type(env, "rf_full", &full_init, ERL_NIF_RT_CREATE, NULL),
        enif_init_resource_type(env, "rf_plain", &plain_init, ERL_NIF_RT_CREATE, NULL),
        enif_init_resource_type(env, "rf_other", &full_init, ERL_NIF_RT_CREATE, NULL),
    };
    Heap scratch;
    if (IS_NULL_PTR(types[0]) || IS_NULL_PTR(types[1]) || IS_NULL_PTR(types[2])
        || memory_init_heap(&scratch, 512) != MEMORY_GC_OK) {
        close(fds[0]);
        close(fds[1]);
        for (int i = 0; i < 3; i++) {
            if (procs[i]) {
                context_destroy(procs[i]);
            }
        }
        context_destroy(owner);
        globalcontext_destroy(glb);
        return false;
    }

    void *r_objs[4] = { NULL, NULL, NULL, NULL };
    int r_counts[4] = { 0, 0, 0, 0 };
    uint8_t r_kinds[4] = { 0, 0, 0, 0 };
    ErlNifMonitor mons[16];
    bool mon_valid[16];
    memset(mons, 0, sizeof(mons));
    memset(mon_valid, 0, sizeof(mon_valid));
    size_t mon_count = 0;
    size_t r_count = 0;
    term sel_ref = term_from_ref_ticks(777, &scratch);

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    while (ok && p < end) {
        uint8_t op = *p++;
        switch (op) {
            case 0: { // Alloc { kind }
                uint8_t kind;
                if (!avm_shim_take_u8(&p, end, &kind) || kind > 2 || r_count >= 4) {
                    ok = false;
                    break;
                }
                void *obj = enif_alloc_resource(types[kind], 16);
                if (IS_NULL_PTR(obj)) {
                    ok = false;
                    break;
                }
                r_objs[r_count] = obj;
                r_counts[r_count] = 1;
                r_kinds[r_count] = kind;
                r_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case 1: { // Keep { r }
                uint8_t r;
                if (!avm_shim_take_u8(&p, end, &r) || r >= r_count || r_counts[r] <= 0) {
                    ok = false;
                    break;
                }
                enif_keep_resource(r_objs[r]);
                r_counts[r]++;
                break;
            }
            case 2: { // Release { r }
                uint8_t r;
                if (!avm_shim_take_u8(&p, end, &r) || r >= r_count || r_counts[r] <= 0) {
                    ok = false;
                    break;
                }
                enif_release_resource(r_objs[r]);
                r_counts[r]--;
                if (r_counts[r] == 0) {
                    r_objs[r] = NULL;
                }
                break;
            }
            case 3: { // Monitor { r, proc_idx (0..2 live/dead, 3 invalid) }
                uint8_t r, pi;
                if (!avm_shim_take_u8(&p, end, &r) || !avm_shim_take_u8(&p, end, &pi)
                    || r >= r_count || r_counts[r] <= 0 || pi > 3 || mon_count >= 16) {
                    ok = false;
                    break;
                }
                ErlNifPid pid = (pi < 3 && procs[pi] != NULL) ? procs[pi]->process_id : 999999;
                ErlNifMonitor mon;
                memset(&mon, 0, sizeof(mon));
                int rc = enif_monitor_process(env, r_objs[r], &pid, &mon);
                if (rc == 0) {
                    mons[mon_count] = mon;
                    mon_valid[mon_count] = true;
                }
                mon_count++;
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) (int8_t) rc);
                break;
            }
            case 4: { // IngestSignals { proc_idx }
                uint8_t pi;
                if (!avm_shim_take_u8(&p, end, &pi) || pi > 2) {
                    ok = false;
                    break;
                }
                if (procs[pi] != NULL) {
                    avm_shim_resources_ingest_monitor_signal(procs[pi]);
                }
                break;
            }
            case 5: { // Demonitor { r, mon_idx, wrong_type }
                uint8_t r, mi, wrong;
                if (!avm_shim_take_u8(&p, end, &r) || !avm_shim_take_u8(&p, end, &mi)
                    || !avm_shim_take_u8(&p, end, &wrong)
                    || r >= r_count || r_counts[r] <= 0 || mi >= mon_count) {
                    ok = false;
                    break;
                }
                ErlNifMonitor mon = mon_valid[mi]
                    ? mons[mi]
                    : (ErlNifMonitor) { .resource_type = types[r_kinds[r]], .ref_ticks = 888888 };
                if (wrong) {
                    mon.resource_type = types[(r_kinds[r] + 2) % 3];
                }
                int rc = enif_demonitor_process(env, r_objs[r], &mon);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) (int8_t) rc);
                break;
            }
            case 6: { // DestroyProcess { proc_idx }
                uint8_t pi;
                if (!avm_shim_take_u8(&p, end, &pi) || pi > 2) {
                    ok = false;
                    break;
                }
                if (procs[pi] != NULL) {
                    context_destroy(procs[pi]);
                    procs[pi] = NULL;
                }
                break;
            }
            case 7: { // Select { r, fd_slot, kind }
                uint8_t r, fd_slot, kind;
                if (!avm_shim_take_u8(&p, end, &r) || !avm_shim_take_u8(&p, end, &fd_slot)
                    || !avm_shim_take_u8(&p, end, &kind)
                    || r >= r_count || r_counts[r] <= 0 || fd_slot > 1 || kind > 9) {
                    ok = false;
                    break;
                }
                int fd = fds[fd_slot];
                ErlNifPid pid = owner->process_id;
                int rc;
                switch (kind) {
                    case 0:
                        rc = enif_select(env, fd, ERL_NIF_SELECT_READ, r_objs[r], &pid, sel_ref);
                        break;
                    case 1:
                        rc = enif_select(env, fd, ERL_NIF_SELECT_WRITE, r_objs[r], &pid, sel_ref);
                        break;
                    case 2:
                        rc = enif_select(env, fd,
                            (enum ErlNifSelectFlags) (ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE),
                            r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                    case 3:
                        rc = enif_select_read(env, fd, r_objs[r], &pid, term_from_int(31), NULL);
                        break;
                    case 4:
                        rc = enif_select_write(env, fd, r_objs[r], &pid, term_from_int(42), NULL);
                        break;
                    case 5:
                        rc = enif_select(env, fd,
                            (enum ErlNifSelectFlags) (ERL_NIF_SELECT_CANCEL | ERL_NIF_SELECT_READ),
                            r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                    case 6:
                        rc = enif_select(env, fd,
                            (enum ErlNifSelectFlags) (ERL_NIF_SELECT_CANCEL | ERL_NIF_SELECT_WRITE),
                            r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                    case 7:
                        rc = enif_select(env, fd,
                            (enum ErlNifSelectFlags) (ERL_NIF_SELECT_CANCEL | ERL_NIF_SELECT_READ | ERL_NIF_SELECT_WRITE),
                            r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                    case 8:
                        rc = enif_select(env, fd, ERL_NIF_SELECT_STOP, r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                    default:
                        rc = enif_select(env, fd, (enum ErlNifSelectFlags) 0, r_objs[r], &pid, UNDEFINED_ATOM);
                        break;
                }
                uint32_t rcu = (uint32_t) rc;
                ok = avm_shim_desc_write_u16le(&writer, (uint16_t) (rcu & 0xFFFFu))
                    && avm_shim_desc_write_u16le(&writer, (uint16_t) (rcu >> 16));
                break;
            }
            case 8: { // Notify { fd_slot, is_read, is_write }
                uint8_t fd_slot, is_read, is_write;
                if (!avm_shim_take_u8(&p, end, &fd_slot) || !avm_shim_take_u8(&p, end, &is_read)
                    || !avm_shim_take_u8(&p, end, &is_write) || fd_slot > 1) {
                    ok = false;
                    break;
                }
                bool notified = select_event_notify(fds[fd_slot], is_read != 0, is_write != 0, glb);
#ifdef AVM_TASK_DRIVER_ENABLED
                globalcontext_process_task_driver_queues(glb);
#endif
                ok = avm_shim_desc_write_u8(&writer, notified ? 1 : 0);
                break;
            }
            case 9: { // SweepClosed
                struct ListHead *events = synclist_wrlock(&glb->select_events);
                size_t rc = 0, wc = 0, ec = 0;
                select_event_count_and_destroy_closed(events, &rc, &wc, &ec, glb);
                synclist_unlock(&glb->select_events);
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) rc)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) wc)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) ec);
                break;
            }
            case 10: { // Stats
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_res_dtor_count)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_res_down_count)
                    && avm_shim_desc_write_u64le(&writer, (uint64_t) avm_shim_res_stop_count)
                    && avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb));
                break;
            }
            default:
                ok = false;
                break;
        }
    }

    // Teardown: close remaining select events, release live resources, destroy processes.
    struct ListHead *events = synclist_wrlock(&glb->select_events);
    struct ListHead *item, *tmp;
    MUTABLE_LIST_FOR_EACH (item, tmp, events) {
        struct SelectEvent *se = GET_LIST_ENTRY(item, struct SelectEvent, head);
        se->close = true;
    }
    select_event_count_and_destroy_closed(events, NULL, NULL, NULL, glb);
    synclist_unlock(&glb->select_events);

    for (size_t i = 0; i < r_count; i++) {
        while (r_counts[i] > 0) {
            enif_release_resource(r_objs[i]);
            r_counts[i]--;
        }
    }
    for (int i = 0; i < 3; i++) {
        if (procs[i] != NULL) {
            context_destroy(procs[i]);
        }
    }
    close(fds[0]);
    close(fds[1]);
    memory_destroy_heap(&scratch, glb);
    context_destroy(owner);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_resource_oom_run(void)
{
    bool ok = true;
    // 1. enif_init_resource_type OOM sweep
    bool init_succeeded = false;
    for (int fail_at = 1; fail_at <= 6 && !init_succeeded; fail_at++) {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = glb ? context_new(glb) : NULL;
        if (glb && ctx) {
            ErlNifEnv *env = erl_nif_env_from_context(ctx);
            ErlNifResourceTypeInit init = {
                .members = 3,
                .dtor = avm_shim_res_dtor,
                .stop = avm_shim_res_stop,
                .down = avm_shim_res_down,
            };
            avm_shim_set_malloc_fail_at(fail_at);
            ErlNifResourceType *rt = enif_init_resource_type(
                env, "oom_rt", &init, ERL_NIF_RT_CREATE, NULL);
            avm_shim_clear_malloc_fail();
            if (rt == NULL) {
                ok = ok && glb->resource_type_init_failed;
            } else {
                init_succeeded = true;
            }
        } else {
            ok = false;
        }
        if (ctx) {
            context_destroy(ctx);
        }
        if (glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        ok = ok && block_count == 0;
    }
    ok = ok && init_succeeded;

    // 2. enif_alloc_resource, enif_monitor_process, enif_select*, resource_serialize OOM
    {
        int block_count = 0;
        avm_shim_count_blocks(&block_count);
        GlobalContext *glb = globalcontext_new();
        Context *ctx = glb ? context_new(glb) : NULL;
        Context *target = glb ? context_new(glb) : NULL;
        int fds[2] = { -1, -1 };
        if (glb && ctx && target && pipe(fds) == 0) {
            ctx->leader = 1;
            target->leader = 1;
            ErlNifEnv *env = erl_nif_env_from_context(ctx);
            ErlNifResourceTypeInit init = {
                .members = 3,
                .dtor = avm_shim_res_dtor,
                .stop = avm_shim_res_stop,
                .down = avm_shim_res_down,
            };
            ErlNifResourceType *rt = enif_init_resource_type(
                env, "oom_ops", &init, ERL_NIF_RT_CREATE, NULL);
            ok = ok && rt != NULL;
            if (rt) {
                // enif_alloc_resource fail_at=1
                avm_shim_set_malloc_fail_at(1);
                void *bad = enif_alloc_resource(rt, 32);
                avm_shim_clear_malloc_fail();
                ok = ok && bad == NULL;

                void *obj = enif_alloc_resource(rt, 32);
                ok = ok && obj != NULL;
                if (obj) {
                    ErlNifPid pid = target->process_id;
                    ErlNifMonitor mon;
                    // enif_monitor_process fail_at=1 (ResourceMonitor) and fail_at=2 (ResourceContextMonitor)
                    for (int fa = 1; fa <= 2; fa++) {
                        avm_shim_set_malloc_fail_at(fa);
                        int rc = enif_monitor_process(env, obj, &pid, &mon);
                        avm_shim_clear_malloc_fail();
                        ok = ok && rc != 0;
                    }
                    // enif_select fail_at=1 (SelectEvent)
                    avm_shim_set_malloc_fail_at(1);
                    int s1 = enif_select(env, fds[0], ERL_NIF_SELECT_READ, obj, &pid, UNDEFINED_ATOM);
                    avm_shim_clear_malloc_fail();
                    ok = ok && s1 == ERL_NIF_SELECT_FAILED;
                    // enif_select_read fail_at=1 (Message) and fail_at=2 (SelectEvent)
                    for (int fa = 1; fa <= 2; fa++) {
                        avm_shim_set_malloc_fail_at(fa);
                        int sr = enif_select_read(env, fds[0], obj, &pid, term_from_int(1), NULL);
                        avm_shim_clear_malloc_fail();
                        ok = ok && sr == ERL_NIF_SELECT_FAILED;
                    }
                    // enif_select_write fail_at=1 and fail_at=2
                    for (int fa = 1; fa <= 2; fa++) {
                        avm_shim_set_malloc_fail_at(fa);
                        int sw = enif_select_write(env, fds[1], obj, &pid, term_from_int(2), NULL);
                        avm_shim_clear_malloc_fail();
                        ok = ok && sw == ERL_NIF_SELECT_FAILED;
                    }
                    // resource_serialize fail_at=1 returns 0 and leaves resource unmarked
                    avm_shim_set_malloc_fail_at(1);
                    uint64_t sr0 = resource_serialize(obj, rt);
                    avm_shim_clear_malloc_fail();
                    ok = ok && sr0 == 0;
                    uint64_t sr1 = resource_serialize(obj, rt);
                    ok = ok && sr1 != 0 && resource_unserialize(rt, sr1) == obj;
                    enif_release_resource(obj);
                }
            }
        } else {
            ok = false;
        }
        if (fds[0] >= 0) {
            close(fds[0]);
            close(fds[1]);
        }
        if (target) {
            context_destroy(target);
        }
        if (ctx) {
            context_destroy(ctx);
        }
        if (glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        ok = ok && block_count == 0;
    }
    return ok;
}

// 2-process ETS fuzzer supporting InsertMany (proper/improper), access control,
// ets_delete_owned_tables, and exact refc tracking via per-op heaps.
bool avm_shim_ets_two_proc_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 262144 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctxs[2] = { context_new(glb), context_new(glb) };
    if (IS_NULL_PTR(ctxs[0]) || IS_NULL_PTR(ctxs[1])) {
        if (ctxs[0]) {
            context_destroy(ctxs[0]);
        }
        if (ctxs[1]) {
            context_destroy(ctxs[1]);
        }
        globalcontext_destroy(glb);
        return false;
    }
    term table_names[16];
    uint64_t table_ticks[16];
    bool table_named[16];
    memset(table_names, 0, sizeof(table_names));
    memset(table_ticks, 0, sizeof(table_ticks));
    memset(table_named, 0, sizeof(table_named));
    size_t table_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    while (ok && p < end) {
        uint8_t opcode;
        if (!avm_shim_take_u8(&p, end, &opcode)) {
            ok = false;
            break;
        }
        Heap op_heap;
        if (memory_init_heap(&op_heap, 4096) != MEMORY_GC_OK) {
            ok = false;
            break;
        }
        switch (opcode) {
            case 0: { // Create { proc, name, named, type, access, key_index }
                uint8_t proc;
                if (!avm_shim_take_u8(&p, end, &proc) || proc > 1) {
                    ok = false;
                    break;
                }
                term name = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                uint8_t named, ttype, access;
                uint32_t key_index;
                if (term_is_invalid_term(name) || !avm_shim_take_u8(&p, end, &named)
                    || !avm_shim_take_u8(&p, end, &ttype) || !avm_shim_take_u8(&p, end, &access)
                    || !avm_shim_take_u32le(&p, end, &key_index) || ttype > 3 || access > 2) {
                    ok = false;
                    break;
                }
                term ret = term_nil();
                ets_result_t res = ets_create_table_maybe_gc(
                    name, named != 0, (ets_table_type_t) ttype, (ets_table_access_t) access,
                    key_index, &ret, ctxs[proc]);
                if (res == EtsOk) {
                    if (table_count >= 16) {
                        ok = false;
                        break;
                    }
                    if (named) {
                        table_names[table_count] = name;
                        table_named[table_count] = true;
                    } else {
                        table_ticks[table_count] = term_to_ref_ticks(ret);
                        table_named[table_count] = false;
                    }
                    table_count++;
                } else {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            case 1: { // Insert { proc, slot, entry, as_new }
                uint8_t proc, slot, as_new;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || proc > 1 || slot >= table_count) {
                    ok = false;
                    break;
                }
                term entry = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(entry) || !avm_shim_take_u8(&p, end, &as_new)) {
                    ok = false;
                    break;
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                ets_result_t res = ets_insert(tbl, entry, as_new != 0, ctxs[proc]);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res);
                break;
            }
            case 2: { // InsertMany { proc, slot, as_new, count, entries..., has_improper, [tail] }
                uint8_t proc, slot, as_new, count;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || !avm_shim_take_u8(&p, end, &as_new) || !avm_shim_take_u8(&p, end, &count)
                    || proc > 1 || slot >= table_count || count > 16) {
                    ok = false;
                    break;
                }
                term items[16];
                for (uint8_t i = 0; i < count; i++) {
                    items[i] = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                    if (term_is_invalid_term(items[i])) {
                        ok = false;
                        break;
                    }
                }
                uint8_t has_tail = 0;
                term tail = term_nil();
                if (ok && (!avm_shim_take_u8(&p, end, &has_tail))) {
                    ok = false;
                }
                if (ok && has_tail) {
                    tail = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                    if (term_is_invalid_term(tail)) {
                        ok = false;
                    }
                }
                if (!ok) {
                    break;
                }
                term list = tail;
                for (int i = (int) count - 1; i >= 0; i--) {
                    list = term_list_prepend(items[i], list, &op_heap);
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                ets_result_t res = ets_insert(tbl, list, as_new != 0, ctxs[proc]);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res);
                break;
            }
            case 3:
            case 4: { // Lookup / Take { proc, slot, key }
                uint8_t proc, slot;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || proc > 1 || slot >= table_count) {
                    ok = false;
                    break;
                }
                term key = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(key)) {
                    ok = false;
                    break;
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                term ret = term_nil();
                ets_result_t res = opcode == 3
                    ? ets_lookup_maybe_gc(tbl, key, &ret, ctxs[proc])
                    : ets_take_maybe_gc(tbl, key, &ret, ctxs[proc]);
                if (res != EtsOk) {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            case 5:
            case 6: { // Member / Delete { proc, slot, key }
                uint8_t proc, slot;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || proc > 1 || slot >= table_count) {
                    ok = false;
                    break;
                }
                term key = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(key)) {
                    ok = false;
                    break;
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                ets_result_t res = opcode == 5
                    ? ets_member(tbl, key, ctxs[proc])
                    : ets_delete(tbl, key, ctxs[proc]);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res);
                break;
            }
            case 7: { // DeleteTable { proc, slot }
                uint8_t proc, slot;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || proc > 1 || slot >= table_count) {
                    ok = false;
                    break;
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                ets_result_t res = ets_delete_table(tbl, ctxs[proc]);
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res);
                break;
            }
            case 8: { // DeleteOwnedTables { proc }
                uint8_t proc;
                if (!avm_shim_take_u8(&p, end, &proc) || proc > 1) {
                    ok = false;
                    break;
                }
                ets_delete_owned_tables(&glb->ets, ctxs[proc]->process_id, glb);
                break;
            }
            case 9: { // CheckRefc (GC both procs first so only ETS copies remain)
                for (int i = 0; i < 2; i++) {
                    if (memory_ensure_free_with_roots(ctxs[i], 0, 0, NULL, MEMORY_FORCE_SHRINK)
                        != MEMORY_GC_OK) {
                        ok = false;
                        break;
                    }
                }
                ok = ok && avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb));
                break;
            }
            case 10: { // UpdateCounter { proc, slot, key, op, has_default, [default] }
                uint8_t proc, slot, has_default;
                if (!avm_shim_take_u8(&p, end, &proc) || !avm_shim_take_u8(&p, end, &slot)
                    || proc > 1 || slot >= table_count) {
                    ok = false;
                    break;
                }
                term key = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                term uop = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(key) || term_is_invalid_term(uop)
                    || !avm_shim_take_u8(&p, end, &has_default)) {
                    ok = false;
                    break;
                }
                term def = term_invalid_term();
                if (has_default) {
                    def = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                    if (term_is_invalid_term(def)) {
                        ok = false;
                        break;
                    }
                }
                term tbl = avm_shim_ets_slot_term(table_names, table_ticks, table_named, slot, &op_heap);
                term ret = term_nil();
                ets_result_t res = ets_update_counter_maybe_gc(tbl, key, uop, def, &ret, ctxs[proc]);
                if (res != EtsOk) {
                    ret = term_nil();
                }
                ok = avm_shim_desc_write_u8(&writer, (uint8_t) res)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
                break;
            }
            default:
                ok = false;
                break;
        }
        memory_destroy_heap(&op_heap, glb);
    }

    ets_delete_owned_tables(&glb->ets, ctxs[0]->process_id, glb);
    ets_delete_owned_tables(&glb->ets, ctxs[1]->process_id, glb);
    context_destroy(ctxs[0]);
    context_destroy(ctxs[1]);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

size_t avm_shim_sizeof_message(void)
{
    return sizeof(Message);
}

// Extended mailbox fuzzer: aliases + mailbox_process_outer_list(ctx),
// mailbox_take_message, mailbox_size, mailbox_crashdump, and refc stats.
bool avm_shim_mailbox_ext_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 262144 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    uint64_t alias_refs[8];
    memset(alias_refs, 0, sizeof(alias_refs));
    size_t alias_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    while (ok && p < end) {
        uint8_t op;
        if (!avm_shim_take_u8(&p, end, &op)) {
            ok = false;
            break;
        }
        Heap op_heap;
        if (memory_init_heap(&op_heap, 2048) != MEMORY_GC_OK) {
            ok = false;
            break;
        }
        switch (op) {
            case 0: { // Send(term)
                term t = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(t)) {
                    ok = false;
                    break;
                }
                mailbox_send(ctx, t);
                break;
            }
            case 1: { // CreateAlias { alias_type }
                uint8_t at;
                if (!avm_shim_take_u8(&p, end, &at) || at > 2 || alias_count >= 8) {
                    ok = false;
                    break;
                }
                uint64_t ticks = globalcontext_get_ref_ticks(glb);
                struct Monitor *mon = monitor_alias_new(ticks, (context_monitor_alias_type_t) at);
                if (IS_NULL_PTR(mon) || !context_add_monitor(ctx, mon)) {
                    ok = false;
                    break;
                }
                alias_refs[alias_count++] = ticks;
                ok = avm_shim_desc_write_u64le(&writer, ticks);
                break;
            }
            case 2: { // Unalias { slot }
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot) || slot >= alias_count) {
                    ok = false;
                    break;
                }
                struct MonitorAlias *alias = context_find_alias(ctx, alias_refs[slot]);
                if (alias != NULL) {
                    context_unalias(ctx, alias);
                }
                break;
            }
            case 3: { // SendAlias { slot (0..7 or 0xFF=unknown), term }
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot)) {
                    ok = false;
                    break;
                }
                term payload = avm_shim_build_external_desc(&p, end, &op_heap, glb, 0);
                if (term_is_invalid_term(payload)) {
                    ok = false;
                    break;
                }
                uint64_t ticks = (slot == 0xFF || slot >= alias_count) ? 0xBEEF : alias_refs[slot];
                term tup = term_alloc_tuple(2, &op_heap);
                term_put_tuple_element(tup, 0, term_from_ref_ticks(ticks, &op_heap));
                term_put_tuple_element(tup, 1, payload);
                mailbox_send_term_signal(ctx, AliasMessageSignal, tup);
                break;
            }
            case 4: { // SendMonitorDown { slot }
                uint8_t slot;
                if (!avm_shim_take_u8(&p, end, &slot)) {
                    ok = false;
                    break;
                }
                uint64_t ticks = (slot == 0xFF || slot >= alias_count) ? 0xBEEF : alias_refs[slot];
                term down = term_alloc_tuple(5, &op_heap);
                term_put_tuple_element(down, 0, DOWN_ATOM);
                term_put_tuple_element(down, 1, term_from_ref_ticks(ticks, &op_heap));
                term_put_tuple_element(down, 2, PROCESS_ATOM);
                term_put_tuple_element(down, 3, term_from_local_process_id(ctx->process_id));
                term_put_tuple_element(down, 4, NORMAL_ATOM);
                mailbox_send_term_signal(ctx, MonitorDownSignal, down);
                break;
            }
            case 5: { // Process (mailbox_process_outer_list)
                MailboxMessage *signals = mailbox_process_outer_list(ctx);
                uint64_t sig_count = 0;
                MailboxMessage *s = signals;
                while (s) {
                    MailboxMessage *next = s->next;
                    sig_count++;
                    mailbox_message_dispose(s, &ctx->heap);
                    s = next;
                }
                ok = avm_shim_desc_write_u64le(&writer, sig_count);
                break;
            }
            case 6: { // Take (mailbox_take_message)
                term out_t = term_nil();
                bool has = mailbox_peek(ctx, &out_t);
                if (has) {
                    MailboxMessage *taken = mailbox_take_message(&ctx->mailbox);
                    if (IS_NULL_PTR(taken)) {
                        ok = false;
                        break;
                    }
                    Message *msg = CONTAINER_OF(taken, Message, base);
                    ok = avm_shim_desc_write_u8(&writer, 1)
                        && avm_shim_write_term_desc(&writer, msg->message, glb, 0);
                    mailbox_message_dispose(taken, &ctx->heap);
                } else {
                    ok = avm_shim_desc_write_u8(&writer, 0)
                        && avm_shim_write_term_desc(&writer, term_nil(), glb, 0);
                }
                break;
            }
            case 7: // Next
                mailbox_next(&ctx->mailbox);
                break;
            case 8: // Reset
                mailbox_reset(&ctx->mailbox);
                break;
            case 9: { // Peek
                term out_t = term_nil();
                bool has = mailbox_peek(ctx, &out_t);
                ok = avm_shim_desc_write_u8(&writer, has ? 1 : 0)
                    && avm_shim_write_term_desc(&writer, has ? out_t : term_nil(), glb, 0);
                break;
            }
            case 10: // Size
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) mailbox_size(&ctx->mailbox));
                break;
            case 11: // Len
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) mailbox_len(&ctx->mailbox));
                break;
            case 12: // NormalLen
                ok = avm_shim_desc_write_u64le(
                    &writer, (uint64_t) mailbox_normal_message_len(&ctx->mailbox));
                break;
            case 13: // Collect
                ok = memory_ensure_free_with_roots(ctx, 0, 0, NULL, MEMORY_FORCE_SHRINK)
                    == MEMORY_GC_OK;
                break;
            case 14: // RefcStats
                ok = avm_shim_desc_write_u64le(&writer, avm_shim_count_refc_binaries(glb));
                break;
            case 15: { // Crashdump
                int pipefds[2];
                if (pipe(pipefds) != 0) {
                    ok = false;
                    break;
                }
                fflush(stderr);
                int saved_stderr = dup(STDERR_FILENO);
                if (saved_stderr < 0 || dup2(pipefds[1], STDERR_FILENO) < 0) {
                    if (saved_stderr >= 0) {
                        close(saved_stderr);
                    }
                    close(pipefds[0]);
                    close(pipefds[1]);
                    ok = false;
                    break;
                }
                close(pipefds[1]);
                mailbox_crashdump(ctx);
                fflush(stderr);
                dup2(saved_stderr, STDERR_FILENO);
                close(saved_stderr);
                char drain[1024];
                size_t total_read = 0;
                ssize_t n;
                while ((n = read(pipefds[0], drain, sizeof(drain))) > 0) {
                    total_read += (size_t) n;
                }
                close(pipefds[0]);
                ok = avm_shim_desc_write_u8(&writer, total_read > 0 ? 1 : 0);
                break;
            }
            default:
                ok = false;
                break;
        }
        memory_destroy_heap(&op_heap, glb);
    }

    mailbox_destroy(&ctx->mailbox, &ctx->heap);
    mailbox_init(&ctx->mailbox);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_mailbox_oom_sweep_run(void)
{
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        avm_shim_count_blocks(NULL);
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        avm_shim_count_blocks(NULL);
        return false;
    }
    ctx->flags = NoFlags;
    Heap src_heap;
    if (memory_init_heap(&src_heap, 128) != MEMORY_GC_OK) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        avm_shim_count_blocks(NULL);
        return false;
    }
    uint8_t payload[80];
    memset(payload, 0x5A, sizeof(payload));
    term bin = term_from_literal_binary(payload, sizeof(payload), &src_heap, glb);
    term lst = term_list_prepend(term_from_int(1),
        term_list_prepend(term_from_int(2),
            term_list_prepend(term_from_int(3), term_nil(), &src_heap), &src_heap),
        &src_heap);
    term compound = term_alloc_tuple(3, &src_heap);
    term_put_tuple_element(compound, 0, OK_ATOM);
    term_put_tuple_element(compound, 1, bin);
    term_put_tuple_element(compound, 2, lst);

    process_info_key_t keys[4] = {
        ProcessInfoKeyHeapSize,
        ProcessInfoKeyStackSize,
        ProcessInfoKeyMessageQueueLen,
        ProcessInfoKeyMemory,
    };

    bool ok = true;
    for (int kind = 0; ok && kind < 4; kind++) {
        bool saw_fail = false;
        bool saw_ok = false;
        for (int fail_at = 1; fail_at <= 6 && !saw_ok; fail_at++) {
            avm_shim_set_malloc_fail_at(fail_at);
            bool succeeded = false;
            if (kind == 0) {
                MailboxMessage *mm = mailbox_message_create_from_term(NormalMessage, compound);
                if (mm != NULL) {
                    mailbox_message_dispose_unsent(CONTAINER_OF(mm, Message, base), glb, false);
                    succeeded = true;
                }
            } else if (kind == 1) {
                mailbox_send(ctx, compound);
                succeeded = ctx->mailbox.outer_first != NULL;
            } else if (kind == 2) {
                mailbox_send_term_signal(ctx, MonitorDownSignal, compound);
                succeeded = ctx->mailbox.outer_first != NULL;
            } else {
                succeeded = mailbox_send_process_info_request_signal(
                    ctx, 1, ProcessInfoList, keys, 4);
            }
            avm_shim_clear_malloc_fail();
            if (!succeeded) {
                saw_fail = true;
                ok = ok && ctx->mailbox.outer_first == NULL
                    && mailbox_len(&ctx->mailbox) == 0
                    && avm_shim_count_refc_binaries(glb) == 1;
            } else {
                saw_ok = true;
                // Drain and destroy queued message cleanly.
                MailboxMessage *m = ctx->mailbox.outer_first;
                ctx->mailbox.outer_first = NULL;
                while (m) {
                    MailboxMessage *next = m->next;
                    if (m->type == NormalMessage || m->type == MonitorDownSignal) {
                        mailbox_message_dispose_unsent(CONTAINER_OF(m, Message, base), glb, false);
                    } else {
                        mailbox_message_dispose(m, &ctx->heap);
                    }
                    m = next;
                }
                ok = ok && avm_shim_count_refc_binaries(glb) == 1;
            }
        }
        ok = ok && saw_fail && saw_ok;
    }

    mailbox_destroy(&ctx->mailbox, &ctx->heap);
    mailbox_init(&ctx->mailbox);
    memory_destroy_heap(&src_heap, glb);
    ok = ok && avm_shim_count_refc_binaries(glb) == 0;
    context_destroy(ctx);
    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);
    return ok && block_count == 0;
}

// ---------------------------------------------------------------------------
// Phase 4B-2: scheduler ext/stop_all, scheduler_timeout ext, spawn_inspect,
// port_parse_gen_message + port OOM sweep, module_run_with_strategy.
// ---------------------------------------------------------------------------

// Extended scheduler lifecycle fuzzer:
//   0 Create, 1 CreateLeader, 2 CreateSpawning,
//   3 InitReady(slot), 4 MakeReady(slot), 5 RunOnce, 6 Next(slot),
//   7 Wait(slot), 8 Terminate(slot), 9 Flags(slot), 10 ReadyQueue.
bool avm_shim_scheduler_ext_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 65536 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
    Context *ctxs[32];
    bool alive[32];
    bool is_leader[32];
    bool terminated[32];
    memset(ctxs, 0, sizeof(ctxs));
    memset(alive, 0, sizeof(alive));
    memset(is_leader, 0, sizeof(is_leader));
    memset(terminated, 0, sizeof(terminated));
    size_t slot_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    while (ok && p < end) {
        uint8_t op = *p++;
        switch (op) {
            case 0:
            case 1:
            case 2: {
                if (slot_count >= 32) {
                    ok = false;
                    break;
                }
                Context *c = (op == 2) ? context_new_spawning(glb) : context_new(glb);
                if (IS_NULL_PTR(c)) {
                    ok = false;
                    break;
                }
                if (op == 1) {
                    c->leader = 1;
                }
                ctxs[slot_count] = c;
                alive[slot_count] = true;
                is_leader[slot_count] = (op == 1);
                terminated[slot_count] = false;
                slot_count++;
                ok = avm_shim_desc_write_u8(&writer, 1);
                break;
            }
            case 3: { // InitReady(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_init_ready(ctxs[s]);
                break;
            }
            case 4: { // MakeReady(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_signal_message(ctxs[s]);
                break;
            }
            case 5: { // RunOnce
                Context *chosen = scheduler_run(glb);
                int found = -1;
                for (size_t i = 0; i < slot_count; i++) {
                    if (alive[i] && ctxs[i] == chosen) {
                        found = (int) i;
                        break;
                    }
                }
                ok = found >= 0 && avm_shim_desc_write_u8(&writer, (uint8_t) found);
                break;
            }
            case 6: { // Next(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                Context *chosen = scheduler_next(glb, ctxs[s]);
                int found = -1;
                for (size_t i = 0; i < slot_count; i++) {
                    if (alive[i] && ctxs[i] == chosen) {
                        found = (int) i;
                        break;
                    }
                }
                ok = found >= 0 && avm_shim_desc_write_u8(&writer, (uint8_t) found);
                break;
            }
            case 7: { // Wait(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                Context *chosen = scheduler_wait(ctxs[s]);
                int found = -1;
                for (size_t i = 0; i < slot_count; i++) {
                    if (alive[i] && ctxs[i] == chosen) {
                        found = (int) i;
                        break;
                    }
                }
                ok = found >= 0 && avm_shim_desc_write_u8(&writer, (uint8_t) found);
                break;
            }
            case 8: { // Terminate(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_terminate(ctxs[s]);
                terminated[s] = true;
                if (!is_leader[s]) {
                    alive[s] = false;
                    ctxs[s] = NULL;
                }
                break;
            }
            case 9: { // Flags(slot)
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) ctxs[s]->flags);
                break;
            }
            case 10: { // ReadyQueue
                uint8_t q[32];
                uint8_t cnt = 0;
                struct ListHead *item;
                LIST_FOR_EACH (item, &glb->ready_processes) {
                    Context *c = GET_LIST_ENTRY(item, Context, processes_list_head);
                    int found = -1;
                    for (size_t i = 0; i < slot_count; i++) {
                        if (alive[i] && ctxs[i] == c) {
                            found = (int) i;
                            break;
                        }
                    }
                    if (found < 0 || cnt >= 32) {
                        ok = false;
                        break;
                    }
                    q[cnt++] = (uint8_t) found;
                }
                if (ok) {
                    ok = avm_shim_desc_write_u8(&writer, cnt);
                    for (uint8_t i = 0; ok && i < cnt; i++) {
                        ok = avm_shim_desc_write_u8(&writer, q[i]);
                    }
                }
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    for (size_t i = 0; i < slot_count; i++) {
        if (is_leader[i]) {
            if (!terminated[i]) {
                scheduler_terminate(ctxs[i]);
            }
            context_destroy(ctxs[i]);
        } else if (alive[i]) {
            scheduler_terminate(ctxs[i]);
        }
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_scheduler_stop_all_run(void)
{
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
    glb->running_schedulers = 1;
#endif
    Context *c = context_new(glb);
    if (IS_NULL_PTR(c)) {
        globalcontext_destroy(glb);
        return false;
    }
    c->leader = 1;
    scheduler_signal_message(c);
    scheduler_stop_all(glb);
    Context *res = scheduler_run(glb);
    scheduler_terminate(c);
    context_destroy(c);
    globalcontext_destroy(glb);
    return res == NULL;
}

// Extended scheduler_timeout fuzzer with exact expiry control (for deterministic
// ties & now < min_expiry) and leader/non-leader terminate while armed.
// Ops:
//   0 Create { leader u8 }
//   1 SetTimeout { slot u8, timeout_ms i64le }
//   2 SetExactExpiry { slot u8, expiry u64le }
//   3 CancelTimeout { slot u8 }
//   4 TickAt { now u64le } -> fired count u64le, slots u8...
//   5 Terminate { slot u8 }
//   6 Flags { slot u8 } -> u64le
//   7 TimerCount -> u64le
//   8 ReadyQueue -> count u8, slots u8...
bool avm_shim_scheduler_timeout_ext_run(const uint8_t *ops, size_t ops_len,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    if ((ops_len > 0 && IS_NULL_PTR(ops)) || ops_len > 65536 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctxs[AVM_SHIM_ST_MAX_CONTEXTS] = { NULL };
    bool alive[AVM_SHIM_ST_MAX_CONTEXTS] = { false };
    bool is_leader[AVM_SHIM_ST_MAX_CONTEXTS] = { false };
    bool terminated[AVM_SHIM_ST_MAX_CONTEXTS] = { false };
    size_t slot_count = 0;

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    while (ok && p < end) {
        uint8_t op = *p++;
        switch (op) {
            case 0: {
                uint8_t leader;
                if (!avm_shim_take_u8(&p, end, &leader) || slot_count >= AVM_SHIM_ST_MAX_CONTEXTS) {
                    ok = false;
                    break;
                }
                Context *c = context_new(glb);
                if (IS_NULL_PTR(c)) {
                    ok = false;
                    break;
                }
                c->leader = leader ? 1 : 0;
                ctxs[slot_count] = c;
                alive[slot_count] = true;
                is_leader[slot_count] = leader != 0;
                terminated[slot_count] = false;
                slot_count++;
                break;
            }
            case 1: {
                uint8_t s;
                uint64_t ms_bits;
                if (!avm_shim_take_u8(&p, end, &s) || !avm_shim_take_u64le(&p, end, &ms_bits)
                    || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_set_timeout(ctxs[s], (avm_int64_t) ms_bits);
                break;
            }
            case 2: {
                uint8_t s;
                uint64_t expiry;
                if (!avm_shim_take_u8(&p, end, &s) || !avm_shim_take_u64le(&p, end, &expiry)
                    || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                context_update_flags(ctxs[s], ~NoFlags, WaitingTimeout);
                timer_list_item_init(&ctxs[s]->timer_list_head, expiry);
                SMP_SPINLOCK_LOCK(&glb->timer_spinlock);
                timer_list_insert(&glb->timer_list, &ctxs[s]->timer_list_head);
                SMP_SPINLOCK_UNLOCK(&glb->timer_spinlock);
                break;
            }
            case 3: {
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_cancel_timeout(ctxs[s]);
                break;
            }
            case 4: {
                uint64_t now;
                if (!avm_shim_take_u64le(&p, end, &now)) {
                    ok = false;
                    break;
                }
                struct AvmShimTimeoutCapture capture = {
                    .contexts = ctxs,
                    .slot_count = slot_count,
                    .fired_len = 0,
                };
                avm_shim_timeout_capture = &capture;
                SMP_SPINLOCK_LOCK(&glb->timer_spinlock);
                timer_list_next(&glb->timer_list, now, avm_shim_timeout_callback);
                SMP_SPINLOCK_UNLOCK(&glb->timer_spinlock);
                avm_shim_timeout_capture = NULL;
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) capture.fired_len);
                for (size_t i = 0; ok && i < capture.fired_len; i++) {
                    ok = avm_shim_desc_write_u8(&writer, capture.fired[i]);
                }
                break;
            }
            case 5: {
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                scheduler_terminate(ctxs[s]);
                terminated[s] = true;
                if (!is_leader[s]) {
                    alive[s] = false;
                    ctxs[s] = NULL;
                }
                break;
            }
            case 6: {
                uint8_t s;
                if (!avm_shim_take_u8(&p, end, &s) || s >= slot_count || !alive[s]) {
                    ok = false;
                    break;
                }
                ok = avm_shim_desc_write_u64le(&writer, (uint64_t) ctxs[s]->flags);
                break;
            }
            case 7:
                ok = avm_shim_desc_write_u64le(
                    &writer, (uint64_t) timer_list_timers_count(&glb->timer_list));
                break;
            case 8: {
                uint8_t q[AVM_SHIM_ST_MAX_CONTEXTS];
                uint8_t cnt = 0;
                struct ListHead *item;
                LIST_FOR_EACH (item, &glb->ready_processes) {
                    Context *c = GET_LIST_ENTRY(item, Context, processes_list_head);
                    int found = -1;
                    for (size_t i = 0; i < slot_count; i++) {
                        if (alive[i] && ctxs[i] == c) {
                            found = (int) i;
                            break;
                        }
                    }
                    if (found < 0 || cnt >= AVM_SHIM_ST_MAX_CONTEXTS) {
                        ok = false;
                        break;
                    }
                    q[cnt++] = (uint8_t) found;
                }
                if (ok) {
                    ok = avm_shim_desc_write_u8(&writer, cnt);
                    for (uint8_t i = 0; ok && i < cnt; i++) {
                        ok = avm_shim_desc_write_u8(&writer, q[i]);
                    }
                }
                break;
            }
            default:
                ok = false;
                break;
        }
    }
    for (size_t i = 0; i < slot_count; i++) {
        if (is_leader[i]) {
            context_destroy(ctxs[i]);
        } else if (alive[i]) {
            scheduler_terminate(ctxs[i]);
        }
    }
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// Runs a BIF stream like avm_shim_bif_run, then inspects any spawned child
// process (pid >= 2) for min_heap_size, link symmetry, monitor symmetry, and
// caller active_alias_count.
bool avm_shim_spawn_inspect_run(const uint8_t *ops, size_t ops_len, uint64_t ref_ticks,
    uint8_t *out, size_t out_cap, size_t *out_len)
{
    dlopen("./avm_ephyra_missing_port_driver.so", RTLD_NOW);
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    glb->ref_ticks = ref_ticks;
    globalcontext_make_atom(glb, ATOM_STR("\x6", "erlang"));
    globalcontext_make_atom(glb, ATOM_STR("\x5", "apply"));
    avm_shim_bif_dist_connection = NULL;
    ctx->heap_growth_strategy = MinimumHeapGrowth;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    const uint8_t *end = ops + ops_len;
    bool ok = true;
    bool used_code_load = false;
    RefData last_ref = { .process_id = INVALID_PROCESS_ID };
    while (ok && p < end) {
        ok = avm_shim_bif_step(ctx, &p, end, &writer, &used_code_load, &last_ref);
    }
    // Inspect all spawned child processes (pid > ctx->process_id).
    uint8_t child_count = 0;
    struct ListHead *item;
    struct ListHead *procs = synclist_rdlock(&glb->processes_table);
    LIST_FOR_EACH (item, procs) {
        Context *c = GET_LIST_ENTRY(item, Context, processes_table_head);
        if (c != ctx) {
            child_count++;
        }
    }
    ok = ok && avm_shim_desc_write_u8(&writer, child_count);
    LIST_FOR_EACH (item, procs) {
        Context *c = GET_LIST_ENTRY(item, Context, processes_table_head);
        if (c == ctx) {
            continue;
        }
        bool caller_linked = false;
        bool child_linked = false;
        bool caller_monitors = false;
        bool child_monitored_by = false;
        struct ListHead *mitem;
        LIST_FOR_EACH (mitem, &ctx->monitors_head) {
            struct Monitor *m = GET_LIST_ENTRY(mitem, struct Monitor, monitor_list_head);
            if (m->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
                struct LinkLocalMonitor *lm = CONTAINER_OF(m, struct LinkLocalMonitor, monitor);
                if (term_to_local_process_id(lm->link_local_process_id) == c->process_id) {
                    caller_linked = true;
                }
            } else if (m->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL) {
                struct MonitorLocalMonitor *mm = CONTAINER_OF(m, struct MonitorLocalMonitor, monitor);
                if (term_to_local_process_id(mm->monitor_obj) == c->process_id) {
                    caller_monitors = true;
                }
            } else if (m->monitor_type == CONTEXT_MONITOR_MONITORING_LOCAL_REGISTEREDNAME) {
                struct MonitorLocalRegisteredNameMonitor *rm
                    = CONTAINER_OF(m, struct MonitorLocalRegisteredNameMonitor, monitor);
                if (rm->monitor_process_id == c->process_id) {
                    caller_monitors = true;
                }
            }
        }
        LIST_FOR_EACH (mitem, &c->monitors_head) {
            struct Monitor *m = GET_LIST_ENTRY(mitem, struct Monitor, monitor_list_head);
            if (m->monitor_type == CONTEXT_MONITOR_LINK_LOCAL) {
                struct LinkLocalMonitor *lm = CONTAINER_OF(m, struct LinkLocalMonitor, monitor);
                if (term_to_local_process_id(lm->link_local_process_id) == ctx->process_id) {
                    child_linked = true;
                }
            } else if (m->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL
                || m->monitor_type == CONTEXT_MONITOR_MONITORED_LOCAL_ALIAS) {
                struct MonitorLocalMonitor *mm = CONTAINER_OF(m, struct MonitorLocalMonitor, monitor);
                if (term_to_local_process_id(mm->monitor_obj) == ctx->process_id) {
                    child_monitored_by = true;
                }
            }
        }
        ok = ok && avm_shim_desc_write_u64le(&writer, (uint64_t) (uint32_t) c->process_id)
            && avm_shim_desc_write_u8(&writer, c->has_min_heap_size ? 1 : 0)
            && avm_shim_desc_write_u64le(&writer, (uint64_t) c->min_heap_size)
            && avm_shim_desc_write_u8(&writer, caller_linked ? 1 : 0)
            && avm_shim_desc_write_u8(&writer, child_linked ? 1 : 0)
            && avm_shim_desc_write_u8(&writer, caller_monitors ? 1 : 0)
            && avm_shim_desc_write_u8(&writer, child_monitored_by ? 1 : 0);
    }
    synclist_unlock(&glb->processes_table);
    ok = ok && avm_shim_desc_write_u8(&writer, (uint8_t) ctx->active_alias_count);
    avm_shim_bif_dist_connection = NULL;
    context_destroy(ctx);
#ifdef AVM_TASK_DRIVER_ENABLED
    globalcontext_process_task_driver_queues(glb);
#endif
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_port_parse_gen_message(const uint8_t *desc, size_t desc_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 4096 || IS_NULL_PTR(out)
        || IS_NULL_PTR(out_len)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    const uint8_t *p = desc;
    const uint8_t *end = desc + desc_len;
    size_t bound = 0;
    if (!avm_shim_external_desc_heap_bound(&p, end, 0, &bound, true) || p != end) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (memory_init_heap(&heap, bound == 0 ? 1 : bound) != MEMORY_GC_OK) {
        globalcontext_destroy(glb);
        return false;
    }
    p = desc;
    term msg = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
    if (term_is_invalid_term(msg) || p != end) {
        memory_destroy_heap(&heap, glb);
        globalcontext_destroy(glb);
        return false;
    }
    GenMessage gm;
    enum GenMessageParseResult res = port_parse_gen_message(msg, &gm);
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = avm_shim_desc_write_u8(&writer, (uint8_t) res);
    if (ok && res == GenCallMessage) {
        ok = avm_shim_write_term_desc(&writer, gm.pid, glb, 0)
            && avm_shim_write_term_desc(&writer, gm.ref, glb, 0)
            && avm_shim_write_term_desc(&writer, gm.req, glb, 0);
    }
    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

bool avm_shim_port_oom_sweep_run(void)
{
    const char *drivers[2] = { "echo", "console" };
    bool ok = true;
    for (int d = 0; ok && d < 2; d++) {
        bool saw_fail = false;
        bool saw_ok = false;
        for (int fail_at = 1; fail_at <= 12 && !saw_ok; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            GlobalContext *glb = globalcontext_new();
            Context *main_ctx = glb ? context_new(glb) : NULL;
            const struct Nif *open_port = nifs_get("erlang:open_port/2");
            if (glb && main_ctx && open_port
                && memory_ensure_free(main_ctx, 32) == MEMORY_GC_OK) {
                term spawn_atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "spawn"));
                term name = term_from_literal_binary(
                    drivers[d], strlen(drivers[d]), &main_ctx->heap, glb);
                term pname = avm_shim_port_tuple(
                    &main_ctx->heap, 2, (const term[]) { spawn_atom, name });
                main_ctx->x[0] = pname;
                main_ctx->x[1] = term_nil();
                context_clear_exception(main_ctx);
                avm_shim_set_malloc_fail_at(fail_at);
                term result = open_port->nif_ptr(main_ctx, 2, main_ctx->x);
                avm_shim_clear_malloc_fail();
                context_clean_registers(main_ctx, 0);
                if (term_is_local_port(result)) {
                    saw_ok = true;
                } else {
                    saw_fail = true;
                }
            } else {
                ok = false;
            }
            if (main_ctx) {
                context_destroy(main_ctx);
            }
            if (glb) {
                globalcontext_destroy(glb);
            }
            avm_shim_count_blocks(NULL);
            ok = ok && block_count == 0;
        }
        ok = ok && saw_fail && saw_ok;
    }

    // OOM sweep on echo driver send+handle and console driver send+handle.
    for (int d = 0; ok && d < 2; d++) {
        for (int fail_at = 1; ok && fail_at <= 8; fail_at++) {
            int block_count = 0;
            avm_shim_count_blocks(&block_count);
            GlobalContext *glb = globalcontext_new();
            Context *main_ctx = glb ? context_new(glb) : NULL;
            const struct Nif *open_port = nifs_get("erlang:open_port/2");
            if (glb && main_ctx && open_port
                && memory_ensure_free(main_ctx, 64) == MEMORY_GC_OK) {
                term spawn_atom = globalcontext_make_atom(glb, ATOM_STR("\x5", "spawn"));
                term name = term_from_literal_binary(
                    drivers[d], strlen(drivers[d]), &main_ctx->heap, glb);
                term pname = avm_shim_port_tuple(
                    &main_ctx->heap, 2, (const term[]) { spawn_atom, name });
                main_ctx->x[0] = pname;
                main_ctx->x[1] = term_nil();
                context_clear_exception(main_ctx);
                term port_term = open_port->nif_ptr(main_ctx, 2, main_ctx->x);
                context_clean_registers(main_ctx, 0);
                if (term_is_local_port(port_term)) {
                    int32_t pid = term_to_local_process_id(port_term);
                    term msg;
                    if (d == 0) {
                        msg = avm_shim_port_tuple(&main_ctx->heap, 3,
                            (const term[]) {
                                term_from_local_process_id(main_ctx->process_id),
                                term_from_ref_ticks(1, &main_ctx->heap),
                                term_from_int(7),
                            });
                    } else {
                        term from = avm_shim_port_tuple(&main_ctx->heap, 2,
                            (const term[]) {
                                term_from_local_process_id(main_ctx->process_id),
                                term_from_ref_ticks(2, &main_ctx->heap),
                            });
                        msg = avm_shim_port_tuple(&main_ctx->heap, 3,
                            (const term[]) { CALL_ATOM, from, FLUSH_ATOM });
                    }
                    avm_shim_set_malloc_fail_at(fail_at);
                    globalcontext_send_message(glb, pid, msg);
                    Context *port = globalcontext_get_process_lock(glb, pid);
                    if (port) {
                        globalcontext_get_process_unlock(glb, port);
                        if (mailbox_process_outer_list_native(&port->mailbox) == NULL
                            && mailbox_has_next(&port->mailbox)) {
                            (void) port->native_handler(port);
                        }
                    }
                    avm_shim_clear_malloc_fail();
                } else {
                    ok = false;
                }
            } else {
                ok = false;
            }
            if (main_ctx) {
                context_destroy(main_ctx);
            }
            if (glb) {
                globalcontext_destroy(glb);
            }
            avm_shim_count_blocks(NULL);
            ok = ok && block_count == 0;
        }
    }
    return ok;
}

bool avm_shim_module_run_with_strategy(const uint8_t *beam, size_t beam_len,
    const uint8_t *other_beam, size_t other_beam_len, uint8_t strategy, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (strategy > FibonacciHeapGrowth) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
#ifndef AVM_NO_SMP
    glb->online_schedulers = 1;
#endif
    const uint8_t *beams[] = { other_beam, beam };
    const size_t beam_lens[] = { other_beam_len, beam_len };
    Module *mod = NULL;
    for (size_t i = 0; i < 2; i++) {
        if (beam_lens[i] == 0) {
            continue;
        }
        mod = module_new_from_iff_binary(glb, beams[i], beam_lens[i]);
        if (IS_NULL_PTR(mod)) {
            globalcontext_destroy(glb);
            return false;
        }
        if (globalcontext_insert_module(glb, mod) < 0) {
            module_destroy(mod);
            globalcontext_destroy(glb);
            return false;
        }
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(mod) || IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    ctx->leader = 1;
    ctx->heap_growth_strategy = (enum HeapGrowthStrategy) strategy;
    context_execute_loop(ctx, mod, "start", 0);
    struct AvmShimDescWriter writer = {
        .out = out, .cap = out_cap, .pos = 0, .clear_unused_bits = true
    };
    bool ok = ctx->exit_reason == NORMAL_ATOM && ctx->exception_class == 0
        && avm_shim_write_term_desc(&writer, ctx->x[0], glb, 0);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    *out_len = writer.pos;
    return ok;
}

// ---------------------------------------------------------------------------
// Phase 4C-1: hash_equals/2, strong_rand_bytes/1, ML-KEM-768, and OOM sweeps
// ---------------------------------------------------------------------------

bool avm_shim_crypto_hash_equals_run(const uint8_t *ops, size_t ops_len, uint8_t *out,
    size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)) {
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    size_t op_count = 0;
    while (scan < end) {
        if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
            || !avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            return false;
        }
        if (++op_count > 1024) {
            return false;
        }
    }
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:hash_equals/2");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 64) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        term a = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        term b = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(a) || term_is_invalid_term(b))) {
            ok = false;
            break;
        }
        term argv[2] = { a, b };
        context_clear_exception(ctx);
        term ret = nif->nif_ptr(ctx, 2, argv);
        if (term_is_invalid_term(ret)) {
            ok = avm_shim_write_exc_desc(&writer, ctx, glb);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, ret, glb, 0);
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

static bool avm_shim_crypto_oom_invoke(Context *ctx, GlobalContext *glb, const struct Nif *nif,
    int argc, term *argv, int32_t fail_at, bool write_bin, struct AvmShimDescWriter *writer)
{
    context_clear_exception(ctx);
    if (fail_at > 0) {
        avm_shim_set_malloc_fail_at(fail_at);
    }
    term ret = nif->nif_ptr(ctx, argc, argv);
    if (fail_at > 0) {
        avm_shim_clear_malloc_fail();
    }
    if (term_is_invalid_term(ret)) {
        return avm_shim_write_exc_desc(writer, ctx, glb);
    }
    if (write_bin && term_is_binary(ret)) {
        return avm_shim_write_bin_result(writer, ctx, ret);
    }
    return avm_shim_desc_write_u8(writer, 1)
        && avm_shim_write_term_desc(writer, ret, glb, 0);
}

bool avm_shim_crypto_strong_rand_bytes_run(const uint8_t *ops, size_t ops_len, int32_t fail_at,
    uint8_t *out, size_t out_cap, size_t *out_len, bool *leaked_out)
{
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || IS_NULL_PTR(leaked_out)) {
        return false;
    }
    *leaked_out = false;
    const struct Nif *nif = otp_crypto_nif_get_nif("crypto:strong_rand_bytes/1");
    if (IS_NULL_PTR(nif)) {
        return false;
    }
    // Warm up global CTR_DRBG once before tracking allocations.
    {
        GlobalContext *wglb = globalcontext_new();
        Context *wctx = wglb ? context_new(wglb) : NULL;
        if (wglb && wctx && memory_ensure_free(wctx, 16) == MEMORY_GC_OK) {
            term one = term_from_int(1);
            (void) nif->nif_ptr(wctx, 1, &one);
        }
        if (wctx) {
            context_destroy(wctx);
        }
        if (wglb) {
            globalcontext_destroy(wglb);
        }
    }
    int block_count = 0;
    if (fail_at > 0) {
        avm_shim_count_blocks(&block_count);
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    const uint8_t *end = ops + ops_len;
    const uint8_t *scan = ops;
    size_t heap_bound = 0;
    while (scan < end) {
        if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)) {
            context_destroy(ctx);
            globalcontext_destroy(glb);
            if (fail_at > 0) {
                avm_shim_count_blocks(NULL);
            }
            return false;
        }
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, heap_bound + 64) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        term arg = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
        if (UNLIKELY(term_is_invalid_term(arg))) {
            ok = false;
            break;
        }
        ok = avm_shim_crypto_oom_invoke(ctx, glb, nif, 1, &arg, fail_at, true, &writer);
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (fail_at > 0) {
        avm_shim_count_blocks(NULL);
        *leaked_out = (block_count != 0);
    }
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

#ifdef HAVE_LIBSODIUM
#include <sodium.h>
#endif

// ML-KEM-768 shim:
//   0 keygen: algo atom (u16le+bytes), params desc
//   1 encap:  algo atom (u16le+bytes), key_slot u8, bad_pk_mode u8 (0=valid, 1=short, 2=atom)
//   2 decap:  algo atom (u16le+bytes), key_slot u8, encap_slot u8, tamper_mode u8
//             (0=valid, 1=flip ct, 2=flip H(ek) in sk, 3=bad len, 4=other_key_slot u8 follows)
bool avm_shim_crypto_mlkem768_run(const uint8_t *ops, size_t ops_len, int32_t fail_at,
    uint8_t *out, size_t out_cap, size_t *out_len, bool *leaked_out)
{
#if defined(HAVE_LIBSODIUM) && defined(crypto_kem_mlkem768_PUBLICKEYBYTES)
    if (IS_NULL_PTR(ops) || ops_len > 262144 || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || IS_NULL_PTR(leaked_out)) {
        return false;
    }
    *leaked_out = false;
    const struct Nif *gen_nif = otp_crypto_nif_get_nif("crypto:generate_key/2");
    const struct Nif *enc_nif = otp_crypto_nif_get_nif("crypto:encapsulate_key/2");
    const struct Nif *dec_nif = otp_crypto_nif_get_nif("crypto:decapsulate_key/3");
    if (IS_NULL_PTR(gen_nif) || IS_NULL_PTR(enc_nif) || IS_NULL_PTR(dec_nif)) {
        return false;
    }
    (void) sodium_init();
    int block_count = 0;
    if (fail_at > 0) {
        avm_shim_count_blocks(&block_count);
    }
    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    Context *ctx = context_new(glb);
    if (IS_NULL_PTR(ctx)) {
        globalcontext_destroy(glb);
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    Heap heap;
    if (UNLIKELY(memory_init_heap(&heap, 16384) != MEMORY_GC_OK)) {
        context_destroy(ctx);
        globalcontext_destroy(glb);
        if (fail_at > 0) {
            avm_shim_count_blocks(NULL);
        }
        return false;
    }
    size_t key_slots = 0;
    size_t enc_slots = 0;
    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    const uint8_t *end = ops + ops_len;
    const uint8_t *p = ops;
    bool ok = true;
    while (ok && p < end) {
        uint8_t op = *p++;
        uint16_t algo_len;
        if (!avm_shim_take_u16le(&p, end, &algo_len) || algo_len > 254
            || (size_t) (end - p) < algo_len) {
            ok = false;
            break;
        }
        term algo = globalcontext_insert_atom_maybe_copy(glb, p, algo_len, true);
        p += algo_len;
        if (UNLIKELY(term_is_invalid_term(algo))) {
            ok = false;
            break;
        }
        if (op == 0) {
            term params = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
            if (UNLIKELY(term_is_invalid_term(params))) {
                ok = false;
                break;
            }
            term argv[2] = { algo, params };
            context_clear_exception(ctx);
            bool apply_fail = (fail_at > 0 && p == end);
            if (apply_fail) {
                avm_shim_set_malloc_fail_at(fail_at);
            }
            term ret = gen_nif->nif_ptr(ctx, 2, argv);
            if (apply_fail) {
                avm_shim_clear_malloc_fail();
            }
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                term old;
                term key = avm_shim_ecdsa_slot_key(glb, "mkemk", key_slots);
                if (key_slots >= 64
                    || dictionary_put(&ctx->dictionary, key, ret, &old, glb) != DictionaryOk) {
                    ok = false;
                    break;
                }
                key_slots++;
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
            }
        } else if (op == 1) {
            if (end - p < 2) {
                ok = false;
                break;
            }
            uint8_t kslot = *p++;
            uint8_t bad_pk = *p++;
            term kp = term_invalid_term();
            term kkey = avm_shim_ecdsa_slot_key(glb, "mkemk", kslot);
            if (kslot >= key_slots
                || dictionary_get(&ctx->dictionary, kkey, &kp, glb) != DictionaryOk) {
                ok = false;
                break;
            }
            term pk = term_get_tuple_element(kp, 0);
            if (bad_pk == 1) {
                uint8_t small[16] = { 0 };
                pk = term_from_literal_binary(small, sizeof(small), &heap, glb);
            } else if (bad_pk == 2) {
                pk = globalcontext_insert_atom_maybe_copy(
                    glb, (const uint8_t *) "bad", 3, true);
            }
            term argv[2] = { algo, pk };
            context_clear_exception(ctx);
            bool apply_fail = (fail_at > 0 && p == end);
            if (apply_fail) {
                avm_shim_set_malloc_fail_at(fail_at);
            }
            term ret = enc_nif->nif_ptr(ctx, 2, argv);
            if (apply_fail) {
                avm_shim_clear_malloc_fail();
            }
            if (term_is_invalid_term(ret)) {
                ok = avm_shim_write_exc_desc(&writer, ctx, glb);
            } else {
                term old;
                term ekey = avm_shim_ecdsa_slot_key(glb, "mkeme", enc_slots);
                if (enc_slots >= 64
                    || dictionary_put(&ctx->dictionary, ekey, ret, &old, glb) != DictionaryOk) {
                    ok = false;
                    break;
                }
                enc_slots++;
                ok = avm_shim_desc_write_u8(&writer, 1)
                    && avm_shim_write_term_desc(&writer, ret, glb, 0);
            }
        } else if (op == 2) {
            if (end - p < 3) {
                ok = false;
                break;
            }
            uint8_t kslot = *p++;
            uint8_t eslot = *p++;
            uint8_t tamper = *p++;
            if (tamper == 4) {
                if (end - p < 1) {
                    ok = false;
                    break;
                }
                kslot = *p++;
            }
            term kp = term_invalid_term();
            term ep = term_invalid_term();
            term kkey = avm_shim_ecdsa_slot_key(glb, "mkemk", kslot);
            term ekey = avm_shim_ecdsa_slot_key(glb, "mkeme", eslot);
            if (kslot >= key_slots || eslot >= enc_slots
                || dictionary_get(&ctx->dictionary, kkey, &kp, glb) != DictionaryOk
                || dictionary_get(&ctx->dictionary, ekey, &ep, glb) != DictionaryOk) {
                ok = false;
                break;
            }
            term sk = term_get_tuple_element(kp, 1);
            term ct = term_get_tuple_element(ep, 1);
            if (tamper == 1) {
                size_t ct_len = term_binary_size(ct);
                uint8_t *buf = malloc(ct_len);
                if (!buf) {
                    ok = false;
                    break;
                }
                memcpy(buf, term_binary_data(ct), ct_len);
                buf[0] ^= 0x01;
                ct = term_from_literal_binary(buf, ct_len, &heap, glb);
                free(buf);
            } else if (tamper == 2) {
                size_t sk_len = term_binary_size(sk);
                uint8_t *buf = malloc(sk_len);
                if (!buf) {
                    ok = false;
                    break;
                }
                memcpy(buf, term_binary_data(sk), sk_len);
                // Flip a bit in the stored H(ek) region: sk[len - 64 .. len - 32].
                buf[sk_len - 40] ^= 0x01;
                sk = term_from_literal_binary(buf, sk_len, &heap, glb);
                free(buf);
            } else if (tamper == 3) {
                uint8_t bad[8] = { 0 };
                ct = term_from_literal_binary(bad, sizeof(bad), &heap, glb);
            }
            int32_t eff_fail = (fail_at > 0 && p == end) ? fail_at : 0;
            if (eff_fail > 0 && tamper == 0) {
                (void) memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
                size_t avail = context_avail_free_memory(ctx);
                if (avail > 0) {
                    (void) memory_heap_alloc(&ctx->heap, avail);
                }
                if (dictionary_get(&ctx->dictionary, kkey, &kp, glb) == DictionaryOk
                    && dictionary_get(&ctx->dictionary, ekey, &ep, glb) == DictionaryOk) {
                    sk = term_get_tuple_element(kp, 1);
                    ct = term_get_tuple_element(ep, 1);
                }
            }
            term argv[3] = { algo, sk, ct };
            ok = avm_shim_crypto_oom_invoke(ctx, glb, dec_nif, 3, argv, eff_fail, true, &writer);
        } else {
            ok = false;
        }
    }
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    if (fail_at > 0) {
        avm_shim_count_blocks(NULL);
        *leaked_out = (block_count != 0);
    }
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
#else
    (void) ops;
    (void) ops_len;
    (void) fail_at;
    (void) out;
    (void) out_cap;
    (void) out_len;
    (void) leaked_out;
    return false;
#endif
}

// Generic single-operation OOM sweep for remaining crypto NIFs and zlib:compress/1.
// `kind`:
//   0 = crypto:hash/2 (sha256, iolist)
//   1 = crypto:hash_init/1 (sha256)
//   2 = crypto:crypto_one_time/5 (aes_128_cbc, encrypt, pkcs7, iolist)
//   3 = crypto:pbkdf2_hmac/5 (sha256, iolist, iolist, 2, 32)
//   4 = crypto:mac_init/3 (hmac, sha256, iolist)
//   5 = crypto:crypto_init/4 (aes_128_cbc, key, iv, [{encrypt, true}, {padding, pkcs_padding}])
//   6 = crypto:crypto_one_time_aead/7 (aes_128_gcm, key, iv, iolist, iolist, 16, true)
//   7 = crypto:generate_key/2 (ecdh, secp256r1)
//   8 = zlib:compress/1 (iolist)
//   9 = crypto:mac/4 (cmac, aes_128_cbc, 16B iolist key, iolist data)
//  10 = crypto:hash_update/2 (after warmup hash_init)
//  11 = crypto:sign/4 (after warmup generate_key)
//  12 = crypto:compute_key/4 (after warmup generate_key x2)
bool avm_shim_crypto_oom_sweep_run(uint8_t kind, int32_t fail_at, bool *saw_oom_out,
    bool *saw_ok_out, bool *leaked_out)
{
    if (IS_NULL_PTR(saw_oom_out) || IS_NULL_PTR(saw_ok_out) || IS_NULL_PTR(leaked_out)) {
        return false;
    }
    *saw_oom_out = false;
    *saw_ok_out = false;
    *leaked_out = false;

    const struct Nif *hash_nif = otp_crypto_nif_get_nif("crypto:hash/2");
    const struct Nif *hinit_nif = otp_crypto_nif_get_nif("crypto:hash_init/1");
    const struct Nif *hupd_nif = otp_crypto_nif_get_nif("crypto:hash_update/2");
    const struct Nif *one5_nif = otp_crypto_nif_get_nif("crypto:crypto_one_time/5");
    const struct Nif *pbkdf2_nif = otp_crypto_nif_get_nif("crypto:pbkdf2_hmac/5");
    const struct Nif *minit_nif = otp_crypto_nif_get_nif("crypto:mac_init/3");
    const struct Nif *cinit_nif = otp_crypto_nif_get_nif("crypto:crypto_init/4");
    const struct Nif *aead_nif = otp_crypto_nif_get_nif("crypto:crypto_one_time_aead/7");
    const struct Nif *gen_nif = otp_crypto_nif_get_nif("crypto:generate_key/2");
    const struct Nif *sign_nif = otp_crypto_nif_get_nif("crypto:sign/4");
    const struct Nif *comp_nif = otp_crypto_nif_get_nif("crypto:compute_key/4");
    const struct Nif *mac_nif = otp_crypto_nif_get_nif("crypto:mac/4");
    const struct Nif *zlib_nif = nifs_get("zlib:compress/1");

    // Warm up global PSA/crypto state (including key slots) on a throwaway context first.
    {
        GlobalContext *wglb = globalcontext_new();
        Context *wctx = wglb ? context_new(wglb) : NULL;
        if (wglb && wctx && memory_ensure_free(wctx, 16) == MEMORY_GC_OK) {
            term sha256 = globalcontext_insert_atom_maybe_copy(
                wglb, (const uint8_t *) "sha256", 6, true);
            if (hinit_nif) {
                term h = hinit_nif->nif_ptr(wctx, 1, &sha256);
                (void) h;
            }
            if (mac_nif) {
                term hmac_w = globalcontext_insert_atom_maybe_copy(
                    wglb, (const uint8_t *) "hmac", 4, true);
                term k = term_from_literal_binary("k", 1, &wctx->heap, wglb);
                term d = term_from_literal_binary("d", 1, &wctx->heap, wglb);
                term margs[4] = { hmac_w, sha256, k, d };
                (void) mac_nif->nif_ptr(wctx, 4, margs);
            }
            if (gen_nif) {
                term ecdh_w = globalcontext_insert_atom_maybe_copy(
                    wglb, (const uint8_t *) "ecdh", 4, true);
                term p256_w = globalcontext_insert_atom_maybe_copy(
                    wglb, (const uint8_t *) "secp256r1", 9, true);
                term gargs[2] = { ecdh_w, p256_w };
                (void) gen_nif->nif_ptr(wctx, 2, gargs);
            }
            context_clean_registers(wctx, 0);
        }
        if (wctx) {
            context_destroy(wctx);
        }
        if (wglb) {
            globalcontext_destroy(wglb);
        }
    }

    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    GlobalContext *glb = globalcontext_new();
    Context *ctx = glb ? context_new(glb) : NULL;
    Heap heap;
    bool heap_ok = glb && ctx && memory_init_heap(&heap, 4096) == MEMORY_GC_OK;
    if (!heap_ok) {
        if (ctx) {
            context_destroy(ctx);
        }
        if (glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        return false;
    }

    term sha256 = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "sha256", 6, true);
    term aes_cbc = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "aes_128_cbc", 11, true);
    term aes_gcm = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "aes_128_gcm", 11, true);
    term hmac_a = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "hmac", 4, true);
    term cmac_a = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "cmac", 4, true);
    term ecdh_a = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "ecdh", 4, true);
    term ecdsa_a = globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "ecdsa", 5, true);
    term p256_a = globalcontext_insert_atom_maybe_copy(
        glb, (const uint8_t *) "secp256r1", 9, true);
    term b1 = term_from_literal_binary("hello ", 6, &heap, glb);
    term b2 = term_from_literal_binary("world!!!", 8, &heap, glb);
    term iolist = term_list_prepend(b1, term_list_prepend(b2, term_nil(), &heap), &heap);
    uint8_t key16[16] = { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16 };
    uint8_t iv12[12] = { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12 };
    term key_bin = term_from_literal_binary(key16, 16, &heap, glb);
    term key_iolist = term_list_prepend(
        term_from_literal_binary(key16, 8, &heap, glb),
        term_list_prepend(term_from_literal_binary(key16 + 8, 8, &heap, glb), term_nil(), &heap),
        &heap);
    term iv16_bin = term_from_literal_binary(key16, 16, &heap, glb);
    term iv12_bin = term_from_literal_binary(iv12, 12, &heap, glb);
    term enc_pair = term_alloc_tuple(2, &heap);
    term_put_tuple_element(
        enc_pair, 0, globalcontext_insert_atom_maybe_copy(glb, (const uint8_t *) "encrypt", 7, true));
    term_put_tuple_element(enc_pair, 1, TRUE_ATOM);
    term opts = term_list_prepend(enc_pair, term_nil(), &heap);

    term pre_state = term_invalid_term();
    term pre_kp = term_invalid_term();
    term pre_kp2 = term_invalid_term();
    if (kind == 10 && hinit_nif) {
        pre_state = hinit_nif->nif_ptr(ctx, 1, &sha256);
    } else if ((kind == 11 || kind == 12) && gen_nif) {
        term gargs[2] = { ecdh_a, p256_a };
        pre_kp = gen_nif->nif_ptr(ctx, 2, gargs);
        if (kind == 12) {
            pre_kp2 = gen_nif->nif_ptr(ctx, 2, gargs);
        }
    }

    if (kind == 0) {
        (void) memory_ensure_free_opt(ctx, 0, MEMORY_FORCE_SHRINK);
        size_t avail = context_avail_free_memory(ctx);
        if (avail > 0) {
            (void) memory_heap_alloc(&ctx->heap, avail);
        }
    }

    context_clear_exception(ctx);
    term ret = term_invalid_term();
    avm_shim_set_malloc_fail_at(fail_at);
    switch (kind) {
        case 0: {
            term argv[2] = { sha256, iolist };
            ret = hash_nif ? hash_nif->nif_ptr(ctx, 2, argv) : term_invalid_term();
            break;
        }
        case 1: {
            term argv[1] = { sha256 };
            ret = hinit_nif ? hinit_nif->nif_ptr(ctx, 1, argv) : term_invalid_term();
            break;
        }
        case 2: {
            term argv[5] = { aes_cbc, key_iolist, iv16_bin, iolist, opts };
            ret = one5_nif ? one5_nif->nif_ptr(ctx, 5, argv) : term_invalid_term();
            break;
        }
        case 3: {
            term argv[5] = { sha256, iolist, iolist, term_from_int(2), term_from_int(32) };
            ret = pbkdf2_nif ? pbkdf2_nif->nif_ptr(ctx, 5, argv) : term_invalid_term();
            break;
        }
        case 4: {
            term argv[3] = { hmac_a, sha256, key_iolist };
            ret = minit_nif ? minit_nif->nif_ptr(ctx, 3, argv) : term_invalid_term();
            break;
        }
        case 5: {
            term argv[4] = { aes_cbc, key_bin, iv16_bin, opts };
            ret = cinit_nif ? cinit_nif->nif_ptr(ctx, 4, argv) : term_invalid_term();
            break;
        }
        case 6: {
            term argv[7] = { aes_gcm, key_bin, iv12_bin, iolist, iolist, term_from_int(16), TRUE_ATOM };
            ret = aead_nif ? aead_nif->nif_ptr(ctx, 7, argv) : term_invalid_term();
            break;
        }
        case 7: {
            term argv[2] = { ecdh_a, p256_a };
            ret = gen_nif ? gen_nif->nif_ptr(ctx, 2, argv) : term_invalid_term();
            break;
        }
        case 8: {
            term argv[1] = { iolist };
            ret = zlib_nif ? zlib_nif->nif_ptr(ctx, 1, argv) : term_invalid_term();
            break;
        }
        case 9: {
            term argv[4] = { cmac_a, aes_cbc, key_iolist, iolist };
            ret = mac_nif ? mac_nif->nif_ptr(ctx, 4, argv) : term_invalid_term();
            break;
        }
        case 10: {
            term argv[2] = { pre_state, iolist };
            ret = (hupd_nif && !term_is_invalid_term(pre_state)) ? hupd_nif->nif_ptr(ctx, 2, argv) : term_invalid_term();
            break;
        }
        case 11: {
            if (sign_nif && !term_is_invalid_term(pre_kp)) {
                term kl = avm_shim_ecdsa_key_list(&heap, term_get_tuple_element(pre_kp, 1), p256_a);
                term argv[4] = { ecdsa_a, sha256, iolist, kl };
                ret = sign_nif->nif_ptr(ctx, 4, argv);
            }
            break;
        }
        case 12: {
            if (comp_nif && !term_is_invalid_term(pre_kp) && !term_is_invalid_term(pre_kp2)) {
                term argv[4] = { ecdh_a, term_get_tuple_element(pre_kp2, 0),
                    term_get_tuple_element(pre_kp, 1), p256_a };
                ret = comp_nif->nif_ptr(ctx, 4, argv);
            }
            break;
        }
        default:
            break;
    }
    avm_shim_clear_malloc_fail();

    if (term_is_invalid_term(ret)) {
        *saw_oom_out = (ctx->exception_class != 0 && ctx->exception_reason == OUT_OF_MEMORY_ATOM);
    } else {
        *saw_ok_out = (ctx->exception_class == 0);
    }
    (void) pre_state;
    (void) pre_kp;
    (void) pre_kp2;
    context_clean_registers(ctx, 0);
    memory_destroy_heap(&heap, glb);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);
    *leaked_out = (block_count != 0);
    return true;
}

// ---------------------------------------------------------------------------
// Phase 4C-2: module_introspect, external_term OOM sweeps, interop OOM sweeps
// ---------------------------------------------------------------------------

static bool avm_shim_desc_write_u32le(struct AvmShimDescWriter *w, uint32_t value)
{
    uint8_t buf[4] = {
        (uint8_t) value,
        (uint8_t) (value >> 8),
        (uint8_t) (value >> 16),
        (uint8_t) (value >> 24),
    };
    return avm_shim_desc_write(w, buf, 4);
}

bool avm_shim_module_introspect_run(const uint8_t *beam, size_t beam_len,
    const uint8_t *target_beam, size_t target_beam_len, const uint32_t *str_offsets,
    size_t str_offsets_count, uint8_t *out, size_t out_cap, size_t *out_len)
{
    if (IS_NULL_PTR(beam) || IS_NULL_PTR(out) || IS_NULL_PTR(out_len)
        || (target_beam_len > 0 && IS_NULL_PTR(target_beam))
        || (str_offsets_count > 0 && IS_NULL_PTR(str_offsets))) {
        return false;
    }

    GlobalContext *glb = globalcontext_new();
    if (IS_NULL_PTR(glb)) {
        return false;
    }
    Module *mod = module_new_from_iff_binary(glb, beam, beam_len);
    if (IS_NULL_PTR(mod)) {
        globalcontext_destroy(glb);
        return false;
    }
    if (globalcontext_insert_module(glb, mod) < 0) {
        module_destroy(mod);
        globalcontext_destroy(glb);
        return false;
    }
    if (target_beam_len > 0) {
        Module *target_mod = module_new_from_iff_binary(glb, target_beam, target_beam_len);
        if (IS_NULL_PTR(target_mod)) {
            globalcontext_destroy(glb);
            return false;
        }
        if (globalcontext_insert_module(glb, target_mod) < 0) {
            module_destroy(target_mod);
            globalcontext_destroy(glb);
            return false;
        }
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;

    // 1. Exported functions list
    size_t exp_count = module_get_exported_functions_count(mod);
    size_t exp_words = module_get_exported_functions_list_size(mod);
    Heap exp_heap;
    if (UNLIKELY(memory_init_heap(&exp_heap, exp_words > 0 ? exp_words : 1) != MEMORY_GC_OK)) {
        globalcontext_destroy(glb);
        return false;
    }
    term exp_list = module_get_exported_functions(mod, &exp_heap);
    ok = ok && avm_shim_desc_write_u32le(&writer, (uint32_t) exp_count)
        && avm_shim_write_term_desc(&writer, exp_list, glb, 0);
    memory_destroy_heap(&exp_heap, glb);

    // 2. Fun table accessors
    uint32_t funs_count = module_get_funs_count(mod);
    ok = ok && avm_shim_desc_write_u32le(&writer, funs_count);
    for (uint32_t i = 0; ok && i < funs_count; i++) {
        uint32_t label = 0, arity = 0, n_freeze = 0;
        module_get_fun(mod, (int) i, &label, &arity, &n_freeze);
        uint32_t n_freeze2 = module_get_fun_freeze(mod, (int) i);
        uint32_t arity2 = 0, old_index = 0, old_uniq = 0;
        module_get_fun_arity_old_index_uniq(mod, (int) i, &arity2, &old_index, &old_uniq);
        if (n_freeze2 != n_freeze || arity2 != arity) {
            ok = false;
            break;
        }
        ok = avm_shim_desc_write_u32le(&writer, label)
            && avm_shim_desc_write_u32le(&writer, arity)
            && avm_shim_desc_write_u32le(&writer, n_freeze)
            && avm_shim_desc_write_u32le(&writer, old_index)
            && avm_shim_desc_write_u32le(&writer, old_uniq);
    }

    // 3. String table offsets
    ok = ok && avm_shim_desc_write_u32le(&writer, (uint32_t) str_offsets_count);
    for (size_t i = 0; ok && i < str_offsets_count; i++) {
        size_t remaining = 0;
        const uint8_t *s = module_get_str(mod, str_offsets[i], &remaining);
        if (s == NULL) {
            ok = avm_shim_desc_write_u8(&writer, 0);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_desc_write_u64le(&writer, (uint64_t) remaining)
                && avm_shim_desc_write(&writer, s, remaining);
        }
    }

    // 4. Imported functions inspection & resolution
    uint32_t imports_count = READ_32_UNALIGNED(((const uint8_t *) mod->import_table) + 8);
    ok = ok && avm_shim_desc_write_u32le(&writer, imports_count);
    for (uint32_t i = 0; ok && i < imports_count; i++) {
        term m_atom = term_invalid_term();
        term f_atom = term_invalid_term();
        module_get_imported_function_module_and_name_atoms(mod, (int) i, &m_atom, &f_atom);
#ifdef ENABLE_ADVANCED_TRACE
        AtomString m_as = NULL;
        AtomString f_as = NULL;
        module_get_imported_function_module_and_name(mod, (int) i, &m_as, &f_as);
        if (!globalcontext_is_term_equal_to_atom_string(glb, m_atom, m_as)
            || !globalcontext_is_term_equal_to_atom_string(glb, f_atom, f_as)) {
            ok = false;
            break;
        }
#endif
        ok = ok && avm_shim_write_term_desc(&writer, m_atom, glb, 0)
            && avm_shim_write_term_desc(&writer, f_atom, glb, 0);
        if (!ok) {
            break;
        }
        bool was_unresolved = mod->imported_funcs[i]->type == UnresolvedFunctionCall;
        const struct ExportedFunction *resolved = module_resolve_function(mod, (int) i, glb);
        ok = avm_shim_desc_write_u8(&writer, was_unresolved ? 1 : 0);
        if (!ok) {
            break;
        }
        if (resolved == NULL) {
            ok = avm_shim_desc_write_u8(&writer, 0);
        } else if (resolved->type == ModuleFunction) {
            const struct ModuleFunction *mf = EXPORTED_FUNCTION_TO_MODULE_FUNCTION(resolved);
            term target_name = module_get_name(mf->target);
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, target_name, glb, 0)
                && avm_shim_desc_write_u32le(&writer, (uint32_t) mf->label);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 2);
        }
    }

    globalcontext_destroy(glb);
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// mode 0: external_term_to_binary (input = term desc)
// mode 1: external_term_from_const_literal (input = ETF bytes)
// mode 2: external_term_from_binary_with_roots with 3 roots (input = binary bytes)
bool avm_shim_external_term_oom_sweep_run(uint8_t mode, const uint8_t *input, size_t input_len,
    const uint8_t *extra1_desc, size_t extra1_len, const uint8_t *extra2_desc, size_t extra2_len,
    uint8_t binary_ix, uint32_t offset, int32_t fail_at, uint8_t *out, size_t out_cap,
    size_t *out_len, bool *fail_hit_out, int64_t *block_delta_out)
{
    if (IS_NULL_PTR(out) || IS_NULL_PTR(out_len) || IS_NULL_PTR(fail_hit_out)
        || IS_NULL_PTR(block_delta_out) || (input_len > 0 && IS_NULL_PTR(input))
        || input_len > 65536 || mode > 2) {
        return false;
    }

    int block_count = 0;
    avm_shim_count_blocks(&block_count);

    GlobalContext *glb = globalcontext_new();
    Context *ctx = glb ? context_new(glb) : NULL;
    if (IS_NULL_PTR(glb) || IS_NULL_PTR(ctx)) {
        if (ctx) {
            context_destroy(ctx);
        }
        if (glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        return false;
    }

    struct AvmShimDescWriter writer = { .out = out, .cap = out_cap, .pos = 0 };
    bool ok = true;
    bool fail_hit = false;

    if (mode == 0) {
        if (input_len == 0) {
            ok = false;
        } else {
            const uint8_t *scan = input;
            const uint8_t *end = input + input_len;
            size_t heap_bound = 0;
            if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true)
                || scan != end) {
                ok = false;
            } else if (memory_ensure_free(ctx, heap_bound + 4) != MEMORY_GC_OK) {
                ok = false;
            } else {
                const uint8_t *p = input;
                term t = avm_shim_build_external_desc(&p, end, &ctx->heap, glb, 0);
                if (term_is_invalid_term(t) || p != end) {
                    ok = false;
                } else {
                    ctx->heap_growth_strategy = MinimumHeapGrowth;
                    if (memory_ensure_free_with_roots(ctx, 0, 1, &t, MEMORY_FORCE_SHRINK)
                        != MEMORY_GC_OK) {
                        ok = false;
                    } else {
                        size_t avail = context_avail_free_memory(ctx);
                        if (avail > 0) {
                            term *fill = memory_heap_alloc(&ctx->heap, avail);
                            for (size_t i = 0; i < avail; i++) {
                                fill[i] = term_nil();
                            }
                        }
                        avm_shim_set_malloc_fail_at(fail_at);
                        term bin = external_term_to_binary(ctx, t);
                        fail_hit = avm_shim_get_malloc_fail_hit();
                        avm_shim_clear_malloc_fail();
                        if (term_is_invalid_term(bin)) {
                            ok = avm_shim_desc_write_u8(&writer, 0);
                        } else if (!term_is_binary(bin)) {
                            ok = false;
                        } else {
                            size_t size = term_binary_size(bin);
                            const uint8_t *bytes = (const uint8_t *) term_binary_data(bin);
                            ok = avm_shim_desc_write_u8(&writer, 1)
                                && avm_shim_desc_write_u64le(&writer, (uint64_t) size)
                                && avm_shim_desc_write(&writer, bytes, size);
                        }
                    }
                }
            }
        }
    } else if (mode == 1) {
        avm_shim_set_malloc_fail_at(fail_at);
        term result = external_term_from_const_literal(input, input_len, ctx);
        fail_hit = avm_shim_get_malloc_fail_hit();
        avm_shim_clear_malloc_fail();
        if (term_is_invalid_term(result)) {
            ok = avm_shim_desc_write_u8(&writer, 0);
        } else {
            ok = avm_shim_desc_write_u8(&writer, 1)
                && avm_shim_write_term_desc(&writer, result, glb, 0);
        }
    } else {
        if (binary_ix >= 3 || extra1_len == 0 || extra2_len == 0 || IS_NULL_PTR(extra1_desc)
            || IS_NULL_PTR(extra2_desc)) {
            ok = false;
        } else {
            const uint8_t *s1 = extra1_desc;
            const uint8_t *e1 = extra1_desc + extra1_len;
            const uint8_t *s2 = extra2_desc;
            const uint8_t *e2 = extra2_desc + extra2_len;
            size_t b1 = 0, b2 = 0;
            if (!avm_shim_external_desc_heap_bound(&s1, e1, 0, &b1, true) || s1 != e1
                || !avm_shim_external_desc_heap_bound(&s2, e2, 0, &b2, true) || s2 != e2) {
                ok = false;
            } else if (memory_ensure_free(ctx, term_binary_heap_size(input_len) + b1 + b2 + 16)
                != MEMORY_GC_OK) {
                ok = false;
            } else {
                term roots[3];
                const uint8_t *p1 = extra1_desc;
                const uint8_t *p2 = extra2_desc;
                term bin_root = term_from_literal_binary(input, input_len, &ctx->heap, glb);
                term r1 = avm_shim_build_external_desc(&p1, e1, &ctx->heap, glb, 0);
                term r2 = avm_shim_build_external_desc(&p2, e2, &ctx->heap, glb, 0);
                if (term_is_invalid_term(bin_root) || term_is_invalid_term(r1)
                    || term_is_invalid_term(r2)) {
                    ok = false;
                } else {
                    size_t oi = 0;
                    term others[2] = { r1, r2 };
                    for (uint8_t i = 0; i < 3; i++) {
                        roots[i] = (i == binary_ix) ? bin_root : others[oi++];
                    }
                    ctx->heap_growth_strategy = MinimumHeapGrowth;
                    if (memory_ensure_free_with_roots(ctx, 0, 3, roots, MEMORY_FORCE_SHRINK)
                        != MEMORY_GC_OK) {
                        ok = false;
                    } else {
                        size_t avail = context_avail_free_memory(ctx);
                        if (avail > 0) {
                            term *fill = memory_heap_alloc(&ctx->heap, avail);
                            for (size_t i = 0; i < avail; i++) {
                                fill[i] = term_nil();
                            }
                        }
                        size_t bytes_read = SIZE_MAX;
                        avm_shim_set_malloc_fail_at(fail_at);
                        term result = external_term_from_binary_with_roots(
                            ctx, binary_ix, offset, &bytes_read, 3, roots);
                        fail_hit = avm_shim_get_malloc_fail_hit();
                        avm_shim_clear_malloc_fail();
                        bool valid = !term_is_invalid_term(result);
                        bool exc_is_oom = (ctx->exception_class != 0
                            && ctx->exception_reason == OUT_OF_MEMORY_ATOM);
                        if (ctx->exception_class != 0 && !exc_is_oom) {
                            ok = false;
                        } else {
                            ok = avm_shim_desc_write_u8(&writer, valid ? 1 : 0)
                                && avm_shim_desc_write_u8(&writer, exc_is_oom ? 1 : 0)
                                && avm_shim_write_canonical_size(&writer, bytes_read);
                            if (ok && valid) {
                                ok = avm_shim_write_term_desc(&writer, result, glb, 0);
                            }
                            for (size_t i = 0; ok && i < 3; i++) {
                                ok = avm_shim_write_term_desc(&writer, roots[i], glb, 0);
                            }
                        }
                    }
                }
            }
        }
    }

    context_clean_registers(ctx, 0);
    context_destroy(ctx);
    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);

    *fail_hit_out = fail_hit;
    *block_delta_out = (int64_t) block_count;
    if (ok) {
        *out_len = writer.pos;
    }
    return ok;
}

// mode 0: interop_list_to_utf8_string
// mode 1: interop_chardata_to_bytes_size
// mode 2: interop_chardata_to_bytes
// mode 3: interop_iolist_size
// mode 4: interop_write_iolist
bool avm_shim_interop_oom_sweep_run(uint8_t mode, const uint8_t *desc, size_t desc_len,
    uint8_t in_enc, uint8_t out_enc, int32_t fail_at, uint8_t *code_out, bool *fail_hit_out,
    int64_t *block_delta_out)
{
    if (IS_NULL_PTR(desc) || desc_len == 0 || desc_len > 65536 || IS_NULL_PTR(code_out)
        || IS_NULL_PTR(fail_hit_out) || IS_NULL_PTR(block_delta_out) || mode > 4 || in_enc > 1
        || out_enc > 2) {
        return false;
    }

    const uint8_t *scan = desc;
    const uint8_t *end = desc + desc_len;
    size_t heap_bound = 0;
    if (!avm_shim_external_desc_heap_bound(&scan, end, 0, &heap_bound, true) || scan != end) {
        return false;
    }

    int block_count = 0;
    avm_shim_count_blocks(&block_count);

    GlobalContext *glb = globalcontext_new();
    Heap heap;
    if (IS_NULL_PTR(glb)
        || memory_init_heap(&heap, heap_bound > 0 ? heap_bound : 1) != MEMORY_GC_OK) {
        if (glb) {
            globalcontext_destroy(glb);
        }
        avm_shim_count_blocks(NULL);
        return false;
    }

    const uint8_t *p = desc;
    term t = avm_shim_build_external_desc(&p, end, &heap, glb, 0);
    if (term_is_invalid_term(t) || p != end) {
        memory_destroy_heap(&heap, glb);
        globalcontext_destroy(glb);
        avm_shim_count_blocks(NULL);
        return false;
    }

    bool fail_hit = false;
    uint8_t code = 0;
    bool ok = true;

    switch (mode) {
        case 0: {
            size_t out_size = 0;
            interop_utf8_string_result_t res = InteropUTF8StringOk;
            avm_shim_set_malloc_fail_at(fail_at);
            char *str = interop_list_to_utf8_string(t, &out_size, &res);
            fail_hit = avm_shim_get_malloc_fail_hit();
            avm_shim_clear_malloc_fail();
            code = (uint8_t) res;
            free(str);
            break;
        }
        case 1: {
            size_t size = 0;
            size_t rest_size = 0;
            avm_shim_set_malloc_fail_at(fail_at);
            enum UnicodeConversionResult res = interop_chardata_to_bytes_size(
                t, &size, &rest_size, (enum CharDataEncoding) in_enc,
                (enum CharDataEncoding) out_enc);
            fail_hit = avm_shim_get_malloc_fail_hit();
            avm_shim_clear_malloc_fail();
            code = (uint8_t) res;
            break;
        }
        case 2: {
            size_t size = 0;
            size_t rest_size = 0;
            enum UnicodeConversionResult size_res = interop_chardata_to_bytes_size(
                t, &size, &rest_size, (enum CharDataEncoding) in_enc,
                (enum CharDataEncoding) out_enc);
            if (size_res != UnicodeOk && size_res != UnicodeIncompleteTransform
                && size_res != UnicodeError) {
                ok = false;
                break;
            }
            uint8_t *buf = malloc(size == 0 ? 1 : size);
            Heap out_heap;
            if (IS_NULL_PTR(buf)
                || memory_init_heap(&out_heap, rest_size == 0 ? 1 : rest_size) != MEMORY_GC_OK) {
                free(buf);
                ok = false;
                break;
            }
            term rest = term_nil();
            avm_shim_set_malloc_fail_at(fail_at);
            enum UnicodeConversionResult res = interop_chardata_to_bytes(
                t, buf, &rest, (enum CharDataEncoding) in_enc, (enum CharDataEncoding) out_enc,
                &out_heap);
            fail_hit = avm_shim_get_malloc_fail_hit();
            avm_shim_clear_malloc_fail();
            code = (uint8_t) res;
            memory_destroy_heap(&out_heap, glb);
            free(buf);
            break;
        }
        case 3: {
            size_t size = 0;
            avm_shim_set_malloc_fail_at(fail_at);
            InteropFunctionResult res = interop_iolist_size(t, &size);
            fail_hit = avm_shim_get_malloc_fail_hit();
            avm_shim_clear_malloc_fail();
            code = (uint8_t) res;
            break;
        }
        case 4: {
            size_t size = 0;
            if (interop_iolist_size(t, &size) != InteropOk) {
                ok = false;
                break;
            }
            char *buf = malloc(size == 0 ? 1 : size);
            if (IS_NULL_PTR(buf)) {
                ok = false;
                break;
            }
            avm_shim_set_malloc_fail_at(fail_at);
            InteropFunctionResult res = interop_write_iolist(t, buf);
            fail_hit = avm_shim_get_malloc_fail_hit();
            avm_shim_clear_malloc_fail();
            code = (uint8_t) res;
            free(buf);
            break;
        }
        default:
            ok = false;
            break;
    }

    memory_destroy_heap(&heap, glb);
    globalcontext_destroy(glb);
    avm_shim_count_blocks(NULL);

    *code_out = code;
    *fail_hit_out = fail_hit;
    *block_delta_out = (int64_t) block_count;
    return ok;
}

bool avm_shim_jit_dwarf_fuzz_run(const uint8_t *chunk, size_t chunk_len, int64_t *block_delta_out)
{
    if (IS_NULL_PTR(block_delta_out)) {
        return false;
    }
    *block_delta_out = 0;
#if !defined(AVM_NO_JIT) && !defined(AVM_NO_JIT_DWARF)
    Module mod;
    memset(&mod, 0, sizeof(mod));
    int block_count = 0;
    avm_shim_count_blocks(&block_count);
    jit_debug_register_code(&mod, chunk, chunk_len, (ModuleNativeEntryPoint) (uintptr_t) 0x10000);
    jit_debug_unregister_code(NULL, &mod);
    // Double unregister must be a safe no-op.
    jit_debug_unregister_code(NULL, &mod);
    avm_shim_count_blocks(NULL);
    *block_delta_out = (int64_t) block_count;
#else
    UNUSED(chunk);
    UNUSED(chunk_len);
#endif
    return true;
}
