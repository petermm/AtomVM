// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
// Preprocessed by build.rs, including for cross builds. Match otp_crypto.c.
#ifdef ATOMVM_HAS_MBEDTLS
#include <mbedtls/version.h>
#include <psa/crypto.h>
#if MBEDTLS_VERSION_MAJOR == 2
mbedtls_v2
#endif
#if MBEDTLS_VERSION_NUMBER > 0x03060100
has_ecdsa
#endif
#ifdef PSA_WANT_ECC_MONTGOMERY_448
has_x448
#endif
#ifdef HAVE_LIBSODIUM
#include <sodium.h>
#ifdef crypto_kem_mlkem768_PUBLICKEYBYTES
has_mlkem768
#endif
#endif
#endif
