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

#define IFF_HEADER_SIZE 12
#define TABLE_COUNT_SIZE 4
// info size, version, max opcode, labels count and functions count
#define CODE_HEADER_SIZE 20
#define CODE_LABELS_OFFSET 12
#define IMPORT_ENTRY_SIZE 12
#define EXPORT_ENTRY_SIZE 12
#define FUN_ENTRY_SIZE 24

static size_t iff_align(size_t size)
{
    return ((size + 4 - 1) >> 2) << 2;
}

bool iff_is_valid_beam(const void *beam_data)
{
    return memcmp(beam_data, "FOR1", 4) == 0;
}

bool scan_iff(const void *iff_binary, size_t buf_size, unsigned long *offsets, unsigned long *sizes)
{
    const uint8_t *data = iff_binary;

    memset(offsets, 0, sizeof(unsigned long) * MAX_OFFS);
    memset(sizes, 0, sizeof(unsigned long) * MAX_SIZES);

    if (UNLIKELY(buf_size < IFF_HEADER_SIZE)) {
        fprintf(stderr, "error: buffer holding IFF is smaller than IFF header: %zu\n", buf_size);
        return false;
    }

    size_t iff_size = READ_32_UNALIGNED(data + 4);
    if (UNLIKELY(buf_size < iff_size)) {
        fprintf(stderr, "error: buffer holding IFF is smaller than IFF size: %zu\n", buf_size);
        return false;
    }
    // iff_size is the file size minus the 8-byte FOR1/size prefix, but the packbeam tool of old
    // AtomVM releases included the prefix, so the end is clamped to the actual buffer.
    size_t scan_limit = (buf_size - iff_size >= IFF_SECTION_HEADER_SIZE) ? iff_size + IFF_SECTION_HEADER_SIZE : buf_size;

    size_t current_pos = IFF_HEADER_SIZE;
    // A chunk header needs 8 bytes, so an empty file, a truncated trailing
    // header, or a header landing exactly at the end must stop the scan
    // instead of reading past the buffer.
    while (current_pos + IFF_SECTION_HEADER_SIZE <= scan_limit) {
        const uint8_t *current_record = data + current_pos;
        uint32_t chunk_size = READ_32_UNALIGNED(current_record + 4);

        if (!memcmp(current_record, "AtU8", 4)) {
            offsets[AT8U] = current_pos;
            sizes[AT8U] = chunk_size;

        } else if (!memcmp(current_record, "Code", 4)) {
            offsets[CODE] = current_pos;
            sizes[CODE] = chunk_size;

        } else if (!memcmp(current_record, "ExpT", 4)) {
            offsets[EXPT] = current_pos;
            sizes[EXPT] = chunk_size;

        } else if (!memcmp(current_record, "LocT", 4)) {
            offsets[LOCT] = current_pos;
            sizes[LOCT] = chunk_size;

        } else if (!memcmp(current_record, "LitT", 4)) {
            offsets[LITT] = current_pos;
            sizes[LITT] = chunk_size;

        } else if (!memcmp(current_record, "LitU", 4)) {
            offsets[LITU] = current_pos;
            sizes[LITU] = chunk_size;

        } else if (!memcmp(current_record, "ImpT", 4)) {
            offsets[IMPT] = current_pos;
            sizes[IMPT] = chunk_size;
        } else if (!memcmp(current_record, "FunT", 4)) {
            offsets[FUNT] = current_pos;
            sizes[FUNT] = chunk_size;
        } else if (!memcmp(current_record, "StrT", 4)) {
            offsets[STRT] = current_pos;
            sizes[STRT] = chunk_size;
        } else if (!memcmp(current_record, "Line", 4)) {
            offsets[LINT] = current_pos;
            sizes[LINT] = chunk_size;
        } else if (!memcmp(current_record, "avmN", 4)) {
            offsets[AVMN] = current_pos;
            sizes[AVMN] = chunk_size;
        } else if (!memcmp(current_record, "Type", 4)) {
            offsets[TYPE] = current_pos;
            sizes[TYPE] = chunk_size;
        } else if (!memcmp(current_record, "Recs", 4)) {
            offsets[RECS] = current_pos;
            sizes[RECS] = chunk_size;
        }

        // Following a chunk that claims more than the rest of the file would read out of bounds
        if (UNLIKELY(chunk_size > scan_limit - current_pos - IFF_SECTION_HEADER_SIZE)) {
            fprintf(stderr, "error: IFF chunk at offset %zu exceeds the end of the file\n", current_pos);
            return false;
        }
        current_pos += iff_align(chunk_size) + IFF_SECTION_HEADER_SIZE;
    }

    return true;
}

static bool is_valid_atoms_table(const uint8_t *table, size_t size, uint32_t *atoms_count)
{
    uint32_t count = READ_32_UNALIGNED(table);
    // a negative count means that lengths are encoded as compact terms
    bool is_long_format = (count & 0x80000000) != 0;
    if (is_long_format) {
        count = -count;
    }

    size_t pos = TABLE_COUNT_SIZE;
    for (uint32_t i = 0; i < count; i++) {
        if (pos >= size) {
            return false;
        }
        size_t atom_len = table[pos++];
        if (is_long_format) {
            if ((atom_len & 0x8) == 0) {
                atom_len >>= 4;
            } else if ((atom_len & 0x10) == 0 && pos < size) {
                atom_len = ((atom_len >> 5) << 8) | table[pos++];
            } else {
                return false;
            }
        }
        if (atom_len > size - pos) {
            return false;
        }
        pos += atom_len;
    }

    *atoms_count = count;
    // the first atom is the module name
    return count > 0;
}

static bool is_valid_atom_index(const uint8_t *data, uint32_t atoms_count)
{
    uint32_t index = READ_32_UNALIGNED(data);
    return index > 0 && index <= atoms_count;
}

static bool is_valid_imports_table(const uint8_t *table, size_t size, uint32_t atoms_count)
{
    uint32_t count = READ_32_UNALIGNED(table);
    if (count > (size - TABLE_COUNT_SIZE) / IMPORT_ENTRY_SIZE) {
        return false;
    }
    // module atom, function atom, arity
    const uint8_t *entry = table + TABLE_COUNT_SIZE;
    for (uint32_t i = 0; i < count; i++, entry += IMPORT_ENTRY_SIZE) {
        if (!is_valid_atom_index(entry, atoms_count) || !is_valid_atom_index(entry + 4, atoms_count)) {
            return false;
        }
    }
    return true;
}

// Exports, locals and funs entries all start with: function atom, arity, label
static bool is_valid_functions_table(
    const uint8_t *table, size_t size, size_t entry_size, uint32_t atoms_count, uint32_t labels_count)
{
    uint32_t count = READ_32_UNALIGNED(table);
    if (count > (size - TABLE_COUNT_SIZE) / entry_size) {
        return false;
    }
    const uint8_t *entry = table + TABLE_COUNT_SIZE;
    for (uint32_t i = 0; i < count; i++, entry += entry_size) {
        if (!is_valid_atom_index(entry, atoms_count) || READ_32_UNALIGNED(entry + 8) >= labels_count) {
            return false;
        }
    }
    return true;
}

bool scan_beam_module(const void *iff_binary, size_t buf_size, unsigned long *offsets, unsigned long *sizes)
{
    const uint8_t *data = iff_binary;

    if (UNLIKELY(!scan_iff(iff_binary, buf_size, offsets, sizes))) {
        return false;
    }

    // sizes of missing chunks are 0
    if (UNLIKELY(sizes[AT8U] < TABLE_COUNT_SIZE || sizes[IMPT] < TABLE_COUNT_SIZE
            || sizes[EXPT] < TABLE_COUNT_SIZE)) {
        fprintf(stderr, "error: missing or truncated AtU8, ImpT or ExpT chunk\n");
        return false;
    }
    if (UNLIKELY((offsets[LOCT] && sizes[LOCT] < TABLE_COUNT_SIZE)
            || (offsets[FUNT] && sizes[FUNT] < TABLE_COUNT_SIZE))) {
        fprintf(stderr, "error: truncated LocT or FunT chunk\n");
        return false;
    }
    // Code is stripped from modules that have precompiled native code
    if (UNLIKELY(offsets[CODE] ? sizes[CODE] < CODE_HEADER_SIZE : !offsets[AVMN])) {
        fprintf(stderr, "error: missing or truncated Code chunk\n");
        return false;
    }

    uint32_t atoms_count;
    if (UNLIKELY(!is_valid_atoms_table(
            data + offsets[AT8U] + IFF_SECTION_HEADER_SIZE, sizes[AT8U], &atoms_count))) {
        fprintf(stderr, "error: invalid AtU8 chunk\n");
        return false;
    }
    if (UNLIKELY(!is_valid_imports_table(
            data + offsets[IMPT] + IFF_SECTION_HEADER_SIZE, sizes[IMPT], atoms_count))) {
        fprintf(stderr, "error: invalid ImpT chunk\n");
        return false;
    }

    // Labels cannot be checked when there is only native code
    uint32_t labels_count = UINT32_MAX;
    if (offsets[CODE]) {
        labels_count = READ_32_UNALIGNED(data + offsets[CODE] + IFF_SECTION_HEADER_SIZE + CODE_LABELS_OFFSET);
    }
    const struct
    {
        int section;
        size_t entry_size;
    } function_tables[] = { { EXPT, EXPORT_ENTRY_SIZE }, { LOCT, EXPORT_ENTRY_SIZE }, { FUNT, FUN_ENTRY_SIZE } };
    for (size_t i = 0; i < sizeof(function_tables) / sizeof(function_tables[0]); i++) {
        int section = function_tables[i].section;
        if (UNLIKELY(offsets[section]
                && !is_valid_functions_table(data + offsets[section] + IFF_SECTION_HEADER_SIZE, sizes[section],
                    function_tables[i].entry_size, atoms_count, labels_count))) {
            fprintf(stderr, "error: invalid %.4s chunk\n", (const char *) data + offsets[section]);
            return false;
        }
    }

    return true;
}
