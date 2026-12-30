/*
 * This file is part of AtomVM.
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

// Exercise the private mapper with the target's netdb.h and CMake flags.
// A real numeric lookup cannot produce every resolver error.
#define otp_net_nif_get_nif avm_shim_net_get_nif
#define otp_net_init avm_shim_net_init
#include "libAtomVM/otp_net.c"

int avm_shim_check_eai_errors(void)
{
    static const AtomStringIntPair errors[] = {
        { ATOM_STR("\x8", "eaiagain"), EAI_AGAIN },
        { ATOM_STR("\xB", "eaibadflags"), EAI_BADFLAGS },
        { ATOM_STR("\x7", "eaifail"), EAI_FAIL },
        { ATOM_STR("\x9", "eaifamily"), EAI_FAMILY },
        { ATOM_STR("\x9", "eaimemory"), EAI_MEMORY },
        { ATOM_STR("\x9", "eainoname"), EAI_NONAME },
        { ATOM_STR("\xA", "eaiservice"), EAI_SERVICE },
        { ATOM_STR("\xB", "eaisocktype"), EAI_SOCKTYPE },
#ifdef HAVE_EXTENDED_EAI_ERRNO
        { ATOM_STR("\xB", "eaibadhints"), EAI_BADHINTS },
        { ATOM_STR("\xB", "eaiprotocol"), EAI_PROTOCOL },
        { ATOM_STR("\x9", "eaisystem"), EAI_SYSTEM },
#ifdef HAVE_EAI_OVERFLOW
        { ATOM_STR("\xB", "eaioverflow"), EAI_OVERFLOW },
#endif
#endif
    };
    GlobalContext *glb = globalcontext_new();
    if (!glb) {
        return -9999;
    }
    int failed = 0;
    for (size_t i = 0; i < sizeof(errors) / sizeof(errors[0]); i++) {
        term result = eai_errno_to_term(errors[i].i_val, glb);
        if (!term_is_atom(result) || !globalcontext_is_atom_index_equal_to_atom_string(
                glb, term_to_atom_index(result), errors[i].as_val)) {
            failed = errors[i].i_val;
            break;
        }
    }
    // Linux defines these two errors without the BSD extended error set.
    static const int numeric[] = {
        12345,
#if defined(EAI_SYSTEM) && !defined(HAVE_EXTENDED_EAI_ERRNO)
        EAI_SYSTEM,
#endif
#if defined(EAI_OVERFLOW) && (!defined(HAVE_EXTENDED_EAI_ERRNO) || !defined(HAVE_EAI_OVERFLOW))
        EAI_OVERFLOW,
#endif
    };
    for (size_t i = 0; i < sizeof(numeric) / sizeof(numeric[0]); i++) {
        if (eai_errno_to_term(numeric[i], glb) != term_from_int(numeric[i])) {
            failed = numeric[i];
            break;
        }
    }
    globalcontext_destroy(glb);
    return failed;
}
