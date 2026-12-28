// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#pragma once
#define NO_SYS 1
#define SYS_LIGHTWEIGHT_PROT 0
#define LWIP_SOCKET 0
#define LWIP_NETCONN 0
#define LWIP_STATS 0
#define MEM_ALIGNMENT 4
#define MEM_SIZE 6144
#define PBUF_POOL_SIZE 4
#define TCP_MSS 1460
#define TCP_WND (2 * TCP_MSS)
#define TCP_SND_BUF (2 * TCP_MSS)
#define TCP_LISTEN_BACKLOG 1
#define TCP_QUEUE_OOSEQ 0
#define IP_REASSEMBLY 0
#define IP_FRAG 0
#define LWIP_DNS 1
// ip4_route skips 127/8 when LWIP_SINGLE_NETIF is set.
#define LWIP_NETIF_LOOPBACK 1
#define LWIP_HAVE_LOOPIF 0
#define LWIP_NETIF_LOOPBACK_MULTITHREADING 0
#define LWIP_RAND() ((unsigned int) rand())
typedef void (*tcpip_callback_fn)(void *ctx);
int tcpip_try_callback(tcpip_callback_fn function, void *ctx);
