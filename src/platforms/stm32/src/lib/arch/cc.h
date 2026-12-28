// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#pragma once
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/types.h>
#define LWIP_ERRNO_INCLUDE <errno.h>
#define LWIP_PLATFORM_ASSERT(message) \
    do {                              \
        puts(message);                \
        abort();                      \
    } while (0)
