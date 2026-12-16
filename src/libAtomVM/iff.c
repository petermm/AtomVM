/*
 * This file is part of AtomVM.
 *
 * Copyright 2017 Davide Bettio <davide@uninstall.it>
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

#include "iff.h"
#include "utils.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct IFFRecord
{
    const char name[4];
    uint32_t size;
};

static uint32_t iff_align(uint32_t size)
{
    return ((size + 4 - 1) >> 2) << 2;
}

bool iff_is_valid_beam(const void *beam_data)
{
    return memcmp(beam_data, "FOR1", 4) == 0;
}

void scan_iff(const void *iff_binary, int buf_size, unsigned long *offsets, unsigned long *sizes)
{
    const uint8_t *data = iff_binary;

    memset(offsets, 0, sizeof(unsigned long) * MAX_OFFS);
    memset(sizes, 0, sizeof(unsigned long) * MAX_SIZES);

    if (UNLIKELY(buf_size < 12)) {
        fprintf(stderr, "error: buffer holding IFF is smaller than IFF header: %i\n", buf_size);
        // TODO: return error instead of crashing
        AVM_ABORT();
    }

    uint32_t iff_size = READ_32_UNALIGNED(data + 4);
    if (UNLIKELY((uint32_t) buf_size < iff_size)) {
        fprintf(stderr, "error: buffer holding IFF is smaller than IFF size: %i\n", buf_size);
        // TODO: return error instead of crashing
        AVM_ABORT();
    }
    // iff_size is the file size minus the 8-byte FOR1/size prefix, and the
    // check above bounds it by buf_size, so the cast cannot overflow.
    int file_size = (int) iff_size;
    // The chunk region ends at iff_size + 8, clamped to the actual buffer
    // (a size field claiming up to 8 bytes more than the buffer holds is
    // tolerated by the check above).
    int64_t scan_limit_wide = (int64_t) file_size + 8;
    int scan_limit = scan_limit_wide > buf_size ? buf_size : (int) scan_limit_wide;

    int current_pos = 12;
    // A chunk header needs 8 bytes, so an empty file, a truncated trailing
    // header, or a header landing exactly at the end must stop the scan
    // instead of reading past the buffer.
    while (current_pos + 8 <= scan_limit) {
        struct IFFRecord *current_record = (struct IFFRecord *) (data + current_pos);
        uint32_t chunk_size = ENDIAN_SWAP_32(current_record->size);

        if (!memcmp(current_record->name, "AtU8", 4)) {
            offsets[AT8U] = current_pos;
            sizes[AT8U] = chunk_size;

        } else if (!memcmp(current_record->name, "Code", 4)) {
            offsets[CODE] = current_pos;
            sizes[CODE] = chunk_size;

        } else if (!memcmp(current_record->name, "ExpT", 4)) {
            offsets[EXPT] = current_pos;
            sizes[EXPT] = chunk_size;

        } else if (!memcmp(current_record->name, "LocT", 4)) {
            offsets[LOCT] = current_pos;
            sizes[LOCT] = chunk_size;

        } else if (!memcmp(current_record->name, "LitT", 4)) {
            offsets[LITT] = current_pos;
            sizes[LITT] = chunk_size;

        } else if (!memcmp(current_record->name, "LitU", 4)) {
            offsets[LITU] = current_pos;
            sizes[LITU] = chunk_size;

        } else if (!memcmp(current_record->name, "ImpT", 4)) {
            offsets[IMPT] = current_pos;
            sizes[IMPT] = chunk_size;
        } else if (!memcmp(current_record->name, "FunT", 4)) {
            offsets[FUNT] = current_pos;
            sizes[FUNT] = chunk_size;
        } else if (!memcmp(current_record->name, "StrT", 4)) {
            offsets[STRT] = current_pos;
            sizes[STRT] = chunk_size;
        } else if (!memcmp(current_record->name, "Line", 4)) {
            offsets[LINT] = current_pos;
            sizes[LINT] = chunk_size;
        } else if (!memcmp(current_record->name, "avmN", 4)) {
            offsets[AVMN] = current_pos;
            sizes[AVMN] = chunk_size;
        } else if (!memcmp(current_record->name, "Type", 4)) {
            offsets[TYPE] = current_pos;
            sizes[TYPE] = chunk_size;
        }

        // A chunk claiming more than the rest of the file ends the scan:
        // following its size could overflow the advance arithmetic and wrap
        // back into the buffer (looping forever).
        if (UNLIKELY(chunk_size > (uint32_t) (scan_limit - current_pos - 8))) {
            break;
        }
        current_pos += (int) iff_align(chunk_size + 8);
    }
}
