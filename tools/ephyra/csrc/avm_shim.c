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

#include "bitstring.h"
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

int32_t avm_shim_unicode_utf8_decode(
    const uint8_t *buf, size_t len, uint32_t *c, size_t *out_size)
{
    return (int32_t) unicode_utf8_decode(buf, len, c, out_size);
}

bool avm_shim_unicode_is_valid_utf8_buf(const uint8_t *buf, size_t len)
{
    return unicode_is_valid_utf8_buf(buf, len);
}
