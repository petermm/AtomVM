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
 * The main function of the generic_unix platform, for Ephyra.
 */

#include <unistd.h>

#define main avm_shim_generic_unix_platform_main
#include "platforms/generic_unix/main.c"
#undef main

void avm_shim_set_malloc_fail_at(int fail_at);
void avm_shim_clear_malloc_fail(void);

// Runs the VM with arbitrary argc/argv, resetting getopt state so repeated
// invocations in one process parse options independently. Not thread safe.
int avm_shim_generic_unix_main_argv(int argc, char **argv, int fail_at)
{
    optind = 1;
#ifdef __APPLE__
    optreset = 1;
#endif
    if (fail_at > 0) {
        avm_shim_set_malloc_fail_at(fail_at);
    }
    int status = avm_shim_generic_unix_platform_main(argc, argv);
    if (fail_at > 0) {
        avm_shim_clear_malloc_fail();
    }
    return status;
}

int avm_shim_generic_unix_main(const char *path)
{
    char *argv[] = { "AtomVM", (char *) path, NULL };
    return avm_shim_generic_unix_main_argv(2, argv, 0);
}

int avm_shim_generic_unix_main_with_fail(const char *path, int fail_at)
{
    char *argv[] = { "AtomVM", (char *) path, NULL };
    return avm_shim_generic_unix_main_argv(2, argv, fail_at);
}
