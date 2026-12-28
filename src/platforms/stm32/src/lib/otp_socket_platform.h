// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#pragma once
#include "avm_log.h"
#include <lwip/err.h>
// Ethernet callbacks run only in the single AtomVM scheduler, never in IRQs.
#define LWIP_BEGIN() ((void) 0)
#define LWIP_END() ((void) 0)
