/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "context.h"
#include "defaultatoms.h"
#include "globalcontext.h"
#include "memory.h"
#include "nifs.h"
#include "rp2_sys.h"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
#include <hardware/flash.h>
#include <mbedtls/platform_util.h>
#include <pico/flash.h>
#ifdef AVM_RP2_NVS_OTP_PAGE
#include "sys_mbedtls.h"
#include <mbedtls/gcm.h>
#include <mbedtls/sha256.h>
#include <pico/bootrom.h>
#endif
#pragma GCC diagnostic pop

// Four snapshots per erase sector. The header checksum is in the last page
// so incomplete appends can be skipped. Authenticate the selected snapshot
// separately: failed authentication must never select an older value.
struct Snapshot
{
    uint32_t format;
    uint32_t generation;
    uint32_t used;
    uint8_t data[980];
    uint8_t nonce[12];
    uint8_t tag[16];
    uint32_t checksum;
};

_Static_assert(sizeof(struct Snapshot) == 1024 && RP2_NVS_SIZE == 2 * FLASH_SECTOR_SIZE, "NVS layout");
#define SLOT_COUNT (RP2_NVS_SIZE / sizeof(struct Snapshot))
#define SLOTS_PER_SECTOR (FLASH_SECTOR_SIZE / sizeof(struct Snapshot))
#define NVS_FLASH ((const struct Snapshot *) RP2_AVM_END)
#define HEADER_SIZE offsetof(struct Snapshot, data)
#ifdef AVM_RP2_NVS_OTP_PAGE
#define NVS_FORMAT 0x0145564E // NVE, version 1
#else
#define NVS_FORMAT 0x0150564E // NVP, version 1
#endif

auto_init_mutex(nvs_lock);

struct Store
{
    struct Snapshot snapshot;
    unsigned next;
#ifdef AVM_RP2_NVS_OTP_PAGE
    mbedtls_gcm_context gcm;
#endif
};

#ifdef AVM_RP2_NVS_OTP_PAGE
// The second half of the provisioned record detects incomplete programming.
// Read ECC rows only. Firmware never writes OTP or exports the key to Erlang.
static bool load_key(mbedtls_gcm_context *gcm)
{
    _Alignas(4) uint8_t record[64];
    uint8_t digest[32];
    otp_cmd_t cmd = { .flags = OTP_CMD_ECC_BITS | (AVM_RP2_NVS_OTP_PAGE * 64) };
    bool ok = rom_func_otp_access(record, sizeof(record), cmd) == 0
        && memcmp(record, (uint8_t[32]){ 0 }, 32) != 0
        && mbedtls_sha256(record, 32, digest, 0) == 0
        && memcmp(digest, record + 32, 32) == 0
        && mbedtls_gcm_setkey(gcm, MBEDTLS_CIPHER_ID_AES, record, 256) == 0;
    mbedtls_platform_zeroize(record, sizeof(record));
    mbedtls_platform_zeroize(digest, sizeof(digest));
    return ok;
}
#endif

static bool erased(const struct Snapshot *slot)
{
    const uint8_t *bytes = (const uint8_t *) slot;
    for (size_t i = 0; i < sizeof(*slot); i++) {
        if (bytes[i] != 0xff) {
            return false;
        }
    }
    return true;
}

static bool load_snapshot(struct Store *store)
{
    const struct Snapshot *latest = NULL;
    bool empty = true;
    for (unsigned i = 0; i < SLOT_COUNT; i++) {
        const struct Snapshot *slot = &NVS_FLASH[i];
        if (erased(slot)) {
            continue;
        }
        if (slot->checksum != rp2_checksum((const uint8_t *) slot, HEADER_SIZE)) {
            // The very first write may have stopped before the last page.
            // Do not claim a region containing unrelated flash data.
            if (i != 0 || slot->format != NVS_FORMAT || slot->generation != 1) {
                empty = false;
            }
            continue;
        }
        if (slot->format != NVS_FORMAT || slot->used > sizeof(slot->data)) {
            return false;
        }
        if (!latest || slot->generation > latest->generation) {
            latest = slot;
            store->next = (i + 1) % SLOT_COUNT;
        }
    }
    struct Snapshot *s = &store->snapshot;
    if (!latest) {
        s->format = NVS_FORMAT;
        return empty;
    }
    *s = *latest;
#ifdef AVM_RP2_NVS_OTP_PAGE
    return mbedtls_gcm_auth_decrypt(&store->gcm, sizeof(s->data), s->nonce, sizeof(s->nonce),
               (const uint8_t *) s, HEADER_SIZE, s->tag, sizeof(s->tag), latest->data, s->data)
        == 0;
#else
    uint32_t crc = rp2_checksum(s->data, sizeof(s->data));
    return memcmp(s->tag, &crc, sizeof(crc)) == 0;
#endif
}

static void __not_in_flash_func(program_snapshot)(void *arg)
{
    struct Store *store = arg;
    uint32_t offset = RP2_AVM_END - XIP_BASE + store->next * sizeof(struct Snapshot);
    if (store->next % SLOTS_PER_SECTOR == 0) {
        flash_range_erase(offset, FLASH_SECTOR_SIZE);
    }
    flash_range_program(offset, (const uint8_t *) &store->snapshot, sizeof(struct Snapshot));
}

static bool save_snapshot(GlobalContext *global, struct Store *store)
{
    // Skip interrupted writes. Only erase on entering the other sector.
    while (store->next % SLOTS_PER_SECTOR != 0 && !erased(&NVS_FLASH[store->next])) {
        store->next = (store->next + 1) % SLOT_COUNT;
    }
    struct Snapshot *s = &store->snapshot;
    if (s->generation == UINT32_MAX) {
        return false;
    }
    s->generation++;
    memset(s->data + s->used, 0, sizeof(s->data) - s->used);
#ifdef AVM_RP2_NVS_OTP_PAGE
    mbedtls_ctr_drbg_context *rng = sys_mbedtls_get_ctr_drbg_context_lock(global);
    int rc = mbedtls_ctr_drbg_random(rng, s->nonce, sizeof(s->nonce));
    sys_mbedtls_ctr_drbg_context_unlock(global);
    if (rc != 0 || mbedtls_gcm_crypt_and_tag(&store->gcm, MBEDTLS_GCM_ENCRYPT, sizeof(s->data), s->nonce, sizeof(s->nonce), (const uint8_t *) s, HEADER_SIZE, s->data, s->data, sizeof(s->tag), s->tag) != 0) {
        return false;
    }
#else
    UNUSED(global);
    uint32_t crc = rp2_checksum(s->data, sizeof(s->data));
    memcpy(s->tag, &crc, sizeof(crc));
#endif
    s->checksum = rp2_checksum((const uint8_t *) s, HEADER_SIZE);
    return flash_safe_execute(program_snapshot, store, UINT32_MAX) == PICO_OK
        && memcmp(s, &NVS_FLASH[store->next], sizeof(*s)) == 0;
}

enum Operation
{
    Fetch,
    Put,
    EraseKey,
    EraseNamespace
};

static term result(Context *ctx, term status, term value)
{
    term tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(tuple, 0, status);
    term_put_tuple_element(tuple, 1, value);
    return tuple;
}

static term storage_error(Context *ctx, AtomString reason)
{
    if (memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return result(ctx, ERROR_ATOM, globalcontext_make_atom(ctx->global, reason));
}

static term access_store(Context *ctx, enum Operation op, term argv[], struct Store *store)
{
    size_t ns_len, key_len = 0;
    const uint8_t *ns = atom_table_get_atom_string(ctx->global->atom_table, term_to_atom_index(argv[0]), &ns_len);
    const uint8_t *key = NULL;
    if (op != EraseNamespace) {
        key = atom_table_get_atom_string(ctx->global->atom_table, term_to_atom_index(argv[1]), &key_len);
    }
    if (ns_len > UINT8_MAX || key_len > UINT8_MAX) {
        RAISE_ERROR(BADARG_ATOM);
    }
#ifdef AVM_RP2_NVS_OTP_PAGE
    if (!load_key(&store->gcm)) {
        return storage_error(ctx, ATOM_STR("\xf", "key_unavailable"));
    }
#endif
    if (!load_snapshot(store)) {
        return storage_error(ctx, ATOM_STR("\x7", "corrupt"));
    }

    // Entries: namespace length, key length, little-endian value length,
    // followed by the three byte strings. Never intern names read from flash.
    struct Snapshot *s = &store->snapshot;
    bool changed = false;
    for (size_t pos = 0; pos < s->used;) {
        uint8_t *p = s->data + pos;
        if (s->used - pos < 4) {
            return storage_error(ctx, ATOM_STR("\x7", "corrupt"));
        }
        size_t len = p[2] | (p[3] << 8);
        size_t entry = 4 + p[0] + p[1] + len;
        if (entry > s->used - pos) {
            return storage_error(ctx, ATOM_STR("\x7", "corrupt"));
        }
        if (p[0] != ns_len || memcmp(p + 4, ns, ns_len) != 0
            || (op != EraseNamespace && (p[1] != key_len || memcmp(p + 4 + ns_len, key, key_len) != 0))) {
            pos += entry;
            continue;
        }
        const uint8_t *value = p + entry - len;
        if (op == Fetch) {
            if (memory_ensure_free(ctx, TUPLE_SIZE(2) + term_binary_heap_size(len)) != MEMORY_GC_OK) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            return result(ctx, OK_ATOM, term_from_literal_binary(value, len, &ctx->heap, ctx->global));
        }
        if (op == Put && len == term_binary_size(argv[2]) && memcmp(value, term_binary_data(argv[2]), len) == 0) {
            return OK_ATOM;
        }
        s->used -= entry;
        memmove(p, p + entry, s->used - pos);
        changed = true;
    }
    if (op == Fetch) {
        return storage_error(ctx, ATOM_STR("\x9", "not_found"));
    }
    if (op == Put) {
        size_t len = term_binary_size(argv[2]);
        size_t header = 4 + ns_len + key_len;
        if (len > sizeof(s->data) || header + len > sizeof(s->data) - s->used) {
            return storage_error(ctx, ATOM_STR("\x8", "no_space"));
        }
        uint8_t *p = s->data + s->used;
        p[0] = ns_len;
        p[1] = key_len;
        p[2] = len;
        p[3] = len >> 8;
        memcpy(p + 4, ns, ns_len);
        memcpy(p + 4 + ns_len, key, key_len);
        memcpy(p + header, term_binary_data(argv[2]), len);
        s->used += header + len;
        changed = true;
    }
    if (changed && !save_snapshot(ctx->global, store)) {
        return storage_error(ctx, ATOM_STR("\xc", "write_failed"));
    }
    return OK_ATOM;
}

static term nvs_operation(Context *ctx, enum Operation op, term argv[])
{
    if (!term_is_atom(argv[0]) || (op != EraseNamespace && !term_is_atom(argv[1]))
        || (op == Put && !term_is_binary(argv[2]))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct Store *store = calloc(1, sizeof(*store));
    if (!store) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
#ifdef AVM_RP2_NVS_OTP_PAGE
    mbedtls_gcm_init(&store->gcm);
#endif
    mutex_enter_blocking(&nvs_lock);
    term ret = access_store(ctx, op, argv, store);
    mutex_exit(&nvs_lock);
#ifdef AVM_RP2_NVS_OTP_PAGE
    mbedtls_gcm_free(&store->gcm);
#endif
    mbedtls_platform_zeroize(store, sizeof(*store));
    free(store);
    return ret;
}

static term fetch(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return nvs_operation(ctx, Fetch, argv);
}

static term put(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return nvs_operation(ctx, Put, argv);
}

static term erase(Context *ctx, int argc, term argv[])
{
    return nvs_operation(ctx, argc == 1 ? EraseNamespace : EraseKey, argv);
}

static const struct Nif *nvs_get_nif(const char *name)
{
    static const struct Nif read_nif = { .base.type = NIFFunctionType, .nif_ptr = fetch };
    static const struct Nif write_nif = { .base.type = NIFFunctionType, .nif_ptr = put };
    static const struct Nif erase_nif = { .base.type = NIFFunctionType, .nif_ptr = erase };
    if (strcmp(name, "pico:nvs_fetch_binary/2") == 0) {
        return &read_nif;
    }
    if (strcmp(name, "pico:nvs_put_binary/3") == 0) {
        return &write_nif;
    }
    if (strcmp(name, "pico:nvs_erase_key/2") == 0 || strcmp(name, "pico:nvs_erase_all/1") == 0) {
        return &erase_nif;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(nvs, NULL, NULL, nvs_get_nif)
