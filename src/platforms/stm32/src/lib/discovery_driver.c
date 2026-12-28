// SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
// STM32F407 Discovery external peripherals. RM0090 chapters 31 and 33.
#include "stm32_hal_platform.h"
#include "stm_sys.h"
#include <context.h>
#include <defaultatoms.h>
#include <globalcontext.h>
#include <lwip/dns.h>
#include <lwip/etharp.h>
#include <lwip/init.h>
#include <lwip/timeouts.h>
#include <memory.h>
#include <netif/ethernet.h>
#include <nifs.h>
#include <otp_socket.h>
#include <string.h>
#include <term.h>

static term binary_reply(Context *ctx, const void *data, size_t len)
{
    if (memory_ensure_free(ctx, TUPLE_SIZE(2) + term_binary_heap_size(len)) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term binary = term_from_literal_binary(data, len, &ctx->heap, ctx->global);
    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, OK_ATOM);
    term_put_tuple_element(result, 1, binary);
    return result;
}

// SDHC only. The VM runs one scheduler; no VM heap pointer survives the call.
static uint32_t rca, sectors, block[128];

static bool command(unsigned index, uint32_t arg)
{
    uint32_t start = HAL_GetTick();
    unsigned response = index == 0 ? 0 : (index == 2 || index == 9 ? 0xc0 : 0x40);
    SDIO->ICR = 0x5ff;
    SDIO->ARG = arg;
    SDIO->CMD = SDIO_CMD_CPSMEN | response | index;
    do {
        uint32_t status = SDIO->STA;
        if (status & SDIO_STA_CTIMEOUT) {
            return false;
        }
        if (status & SDIO_STA_CCRCFAIL) {
            return index == 41; // R3 has no CRC
        }
        if (status & (SDIO_STA_CMDREND | SDIO_STA_CMDSENT)) {
            if (!response || response == 0xc0 || index == 41) {
                return true;
            }
            if (SDIO->RESPCMD != index) {
                return false;
            }
            return index == 3 || index == 8 || !(SDIO->RESP1 & 0xfdffe008);
        }
    } while (HAL_GetTick() - start < 10);
    return false;
}

static term sd_init(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    sectors = 0;
    __HAL_RCC_GPIOB_CLK_ENABLE();
    GPIO_InitTypeDef pins = { .Pin = GPIO_PIN_15, .Mode = GPIO_MODE_INPUT, .Pull = GPIO_PULLDOWN };
    HAL_GPIO_Init(GPIOB, &pins);
    if (!(GPIOB->IDR & GPIO_PIN_15)) {
        return ERROR_ATOM;
    }
    __HAL_RCC_GPIOC_CLK_ENABLE();
    __HAL_RCC_GPIOD_CLK_ENABLE();
    pins.Mode = GPIO_MODE_AF_PP;
    pins.Speed = GPIO_SPEED_FREQ_VERY_HIGH;
    pins.Alternate = GPIO_AF12_SDIO;
    pins.Pull = GPIO_PULLUP;
    pins.Pin = GPIO_PIN_8 | GPIO_PIN_9 | GPIO_PIN_10 | GPIO_PIN_11 | GPIO_PIN_12;
    HAL_GPIO_Init(GPIOC, &pins);
    pins.Pin = GPIO_PIN_2;
    HAL_GPIO_Init(GPIOD, &pins);
    __HAL_RCC_SDIO_CLK_ENABLE();
    __HAL_RCC_SDIO_FORCE_RESET();
    __HAL_RCC_SDIO_RELEASE_RESET();
    SDIO->POWER = 3;
    SDIO->CLKCR = SDIO_CLKCR_CLKEN | 118; // 48 MHz / 120
    HAL_Delay(1);
    if (!command(0, 0) || !command(8, 0x1aa) || SDIO->RESP1 != 0x1aa) {
        return ERROR_ATOM;
    }
    uint32_t start = HAL_GetTick();
    do {
        if (!command(55, 0) || !command(41, 0x40ff8000) || HAL_GetTick() - start >= 1000) {
            return ERROR_ATOM;
        }
    } while (!(SDIO->RESP1 & 0x80000000));
    if (!(SDIO->RESP1 & 0x40000000) || !command(2, 0) || !command(3, 0)) {
        return ERROR_ATOM;
    }
    rca = SDIO->RESP1 & 0xffff0000;
    if (!rca || !command(9, rca) || SDIO->RESP1 >> 30 != 1) {
        return ERROR_ATOM;
    }
    uint32_t size = ((SDIO->RESP2 & 63) << 16) | (SDIO->RESP3 >> 16);
    if (!command(7, rca) || !command(55, rca) || !command(6, 2)) {
        return ERROR_ATOM;
    }
    SDIO->CLKCR = SDIO_CLKCR_CLKEN | SDIO_CLKCR_WIDBUS_0 | 10; // 4 MHz, four lanes
    sectors = (size + 1) * 1024;
    return sectors ? OK_ATOM : ERROR_ATOM;
}

static bool transfer(uint32_t lba, bool write)
{
    SDIO->DTIMER = 1000000;
    SDIO->DLEN = sizeof block;
    if (!write) {
        SDIO->DCTRL = 0x93; // 2^9 bytes, card to host, DPSM enabled
    }
    if (!command(write ? 24 : 17, lba)) {
        return false;
    }
    if (write) {
        SDIO->DCTRL = 0x91;
    }
    uint32_t start = HAL_GetTick();
    unsigned pos = 0;
    do {
        uint32_t status = SDIO->STA;
        if (status & (SDIO_STA_DCRCFAIL | SDIO_STA_DTIMEOUT | SDIO_STA_TXUNDERR | SDIO_STA_RXOVERR | SDIO_STA_STBITERR)) {
            return false;
        }
        if (!write && pos < 128 && (status & SDIO_STA_RXDAVL)) {
            block[pos++] = SDIO->FIFO;
        } else if (write && pos < 128 && (status & SDIO_STA_TXFIFOHE)) {
            for (int i = 0; i < 8; ++i) {
                SDIO->FIFO = block[pos++];
            }
        } else if (status & SDIO_STA_DATAEND) {
            if (pos != 128) {
                return false;
            }
            if (!write) {
                return true;
            }
            do {
                if (!command(13, rca)) {
                    return false;
                }
                if ((SDIO->RESP1 & 0x1f00) == 0x900) {
                    return true; // TRAN and ready
                }
            } while (HAL_GetTick() - start < 300);
            return false;
        }
    } while (HAL_GetTick() - start < 300);
    return false;
}

static term sd_block(Context *ctx, int argc, term argv[])
{
    VALIDATE_VALUE(argv[0], term_is_integer);
    if (argc == 2 && (!term_is_binary(argv[1]) || term_binary_size(argv[1]) != sizeof block)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (!(GPIOB->IDR & GPIO_PIN_15)) {
        sectors = 0;
    }
    avm_int_t lba = term_to_int(argv[0]);
    if (lba < 0 || (uint32_t) lba >= sectors) {
        return ERROR_ATOM;
    }
    if (argc == 2) {
        memcpy(block, term_binary_data(argv[1]), sizeof block);
    }
    bool ok = transfer(lba, argc == 2);
    SDIO->DCTRL = 0;
    if (!ok) {
        sectors = 0; // reset the FIFO with init/0 before retrying
        return ERROR_ATOM;
    }
    return argc == 2 ? OK_ATOM : binary_reply(ctx, block, sizeof block);
}

// Normal DMA descriptors in SRAM, not CCM. One transmit slot, two receive slots.
static volatile uint32_t tx[4], rx[2][4];
static uint8_t tx_data[1536] __attribute__((aligned(4)));
static uint8_t rx_data[2][1536] __attribute__((aligned(4)));
static unsigned head;
static bool initialized;
static struct netif ethernet;
static bool sockets;

static bool wait_clear(volatile uint32_t *reg, uint32_t mask)
{
    uint32_t start = HAL_GetTick();
    while (*reg & mask) {
        if (HAL_GetTick() - start >= 10) {
            return false;
        }
    }
    return true;
}

// TI DP83848 (SNLS266E), address 1, MDC = 168 MHz / 102.
static int mdio(unsigned reg, int value)
{
    if (value >= 0) {
        ETH->MACMIIDR = value;
    }
    ETH->MACMIIAR = (1 << 11) | (reg << 6) | ETH_MACMIIAR_CR_Div102 | (value >= 0 ? ETH_MACMIIAR_MW : 0) | ETH_MACMIIAR_MB;
    if (!wait_clear(&ETH->MACMIIAR, ETH_MACMIIAR_MB)) {
        return -1;
    }
    return ETH->MACMIIDR & 0xffff;
}

static term eth_init(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    if (sockets) {
        return ERROR_ATOM;
    }
    initialized = false;
    __HAL_RCC_GPIOA_CLK_ENABLE();
    __HAL_RCC_GPIOB_CLK_ENABLE();
    __HAL_RCC_GPIOC_CLK_ENABLE();
    __HAL_RCC_SYSCFG_CLK_ENABLE();
    SYSCFG->PMC |= SYSCFG_PMC_MII_RMII_SEL;
    GPIO_InitTypeDef pins = { .Pin = GPIO_PIN_1 | GPIO_PIN_2 | GPIO_PIN_7, .Mode = GPIO_MODE_AF_PP, .Speed = GPIO_SPEED_FREQ_VERY_HIGH, .Alternate = GPIO_AF11_ETH };
    HAL_GPIO_Init(GPIOA, &pins);
    pins.Pin = GPIO_PIN_1 | GPIO_PIN_4 | GPIO_PIN_5;
    HAL_GPIO_Init(GPIOC, &pins);
    pins.Pin = GPIO_PIN_11 | GPIO_PIN_12 | GPIO_PIN_13;
    HAL_GPIO_Init(GPIOB, &pins);
    __HAL_RCC_ETHMAC_CLK_ENABLE();
    __HAL_RCC_ETHMACTX_CLK_ENABLE();
    __HAL_RCC_ETHMACRX_CLK_ENABLE();
    ETH->DMABMR = ETH_DMABMR_SR;
    if (!wait_clear(&ETH->DMABMR, ETH_DMABMR_SR) || mdio(2, -1) != 0x2000 || (mdio(3, -1) & 0xfff0) != 0x5c90 || mdio(0x17, 0x21) < 0 || mdio(0, 0x2100) < 0) {
        return ERROR_ATOM; // RMII, forced 100 Mbps full duplex
    }
    head = 0;
    tx[0] = 0;
    tx[2] = (uint32_t) tx_data;
    for (int i = 0; i < 2; i++) {
        rx[i][1] = sizeof rx_data[i] | (i ? 0x8000 : 0); // RER
        rx[i][2] = (uint32_t) rx_data[i];
        rx[i][0] = 0x80000000;
    }
    __DMB();
    ETH->MACA0LR = 0x4d495302; // 02:53:49:4d:04:07
    ETH->MACA0HR = 0x0704;
    ETH->DMATDLAR = (uint32_t) tx;
    ETH->DMARDLAR = (uint32_t) rx;
    ETH->MACCR = ETH_MACCR_FES | ETH_MACCR_DM | ETH_MACCR_TE | ETH_MACCR_RE;
    ETH->DMAOMR = ETH_DMAOMR_ST | ETH_DMAOMR_SR | ETH_DMAOMR_TSF | ETH_DMAOMR_RSF;
    initialized = true;
    return OK_ATOM;
}

static term eth_link(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
    int status = initialized ? mdio(0x10, -1) : -1;
    bool up = status >= 0 && status != 0xffff && (status & 1);
    if (sockets) {
        if (up) {
            netif_set_link_up(&ethernet);
        } else {
            netif_set_link_down(&ethernet);
        }
    }
    return up ? TRUE_ATOM : FALSE_ATOM;
}

static bool transmit(size_t len)
{
    tx[1] = len;
    __DMB();
    tx[0] = 0xb0200000; // OWN, FS, LS, TER
    __DMB();
    ETH->DMATPDR = 0;
    return wait_clear(tx, 0x80000000) && !(tx[0] & 0x8000);
}

static term eth_send(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[0], term_is_binary);
    size_t len = term_binary_size(argv[0]);
    if (len < 14 || len > 1514) {
        RAISE_ERROR(BADARG_ATOM);
    }
    if (sockets || eth_link(ctx, 0, NULL) != TRUE_ATOM || (tx[0] >> 31)) {
        return ERROR_ATOM;
    }
    memcpy(tx_data, term_binary_data(argv[0]), len);
    return transmit(len) ? OK_ATOM : ERROR_ATOM;
}

static unsigned frame_length(uint32_t status)
{
    __DMB();
    unsigned len = (status >> 16) & 0x3fff;
    return (status & 0x8300) == 0x300 && len >= 18 && len <= sizeof rx_data[0] ? len - 4 : 0;
}

static void release_frame(void)
{
    __DMB();
    rx[head][0] = 0x80000000;
    __DMB();
    head ^= 1;
    ETH->DMARPDR = 0;
}

static term eth_recv(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    if (!initialized || sockets) {
        return ERROR_ATOM;
    }
    uint32_t status = rx[head][0];
    if (status >> 31) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x5", "empty"));
    }
    unsigned len = frame_length(status);
    term result = len ? binary_reply(ctx, rx_data[head], len) : ERROR_ATOM;
    release_frame();
    return result;
}

u32_t sys_now(void)
{
    return HAL_GetTick();
}

void otp_socket_lwip_enqueue(struct LWIPEvent *event)
{
    event->handler(event);
}

static void socket_init(GlobalContext *global)
{
    lwip_init();
    otp_socket_init(global);
}

REGISTER_NIF_COLLECTION(otp_socket, socket_init, NULL, otp_socket_nif_get_nif)

static err_t link_output(struct netif *iface, struct pbuf *packet)
{
    if (!netif_is_link_up(iface) || (tx[0] >> 31) || packet->tot_len > 1514) {
        return ERR_IF;
    }
    unsigned len = pbuf_copy_partial(packet, tx_data, packet->tot_len, 0);
    return len == packet->tot_len && transmit(len) ? ERR_OK : ERR_IF;
}

static err_t setup_interface(struct netif *iface)
{
    iface->name[0] = 'e';
    iface->name[1] = 'n';
    iface->mtu = 1500;
    iface->flags = NETIF_FLAG_ETHARP | NETIF_FLAG_BROADCAST | NETIF_FLAG_ETHERNET;
    iface->hwaddr_len = 6;
    memcpy(iface->hwaddr, "\x02\x53\x49\x4d\x04\x07", 6);
    iface->output = etharp_output;
    iface->linkoutput = link_output;
    return ERR_OK;
}

static term eth_start(Context *ctx, int argc, term argv[])
{
    if (sockets) {
        return OK_ATOM;
    }
    if (!initialized && eth_init(ctx, argc, argv) != OK_ATOM) {
        return ERROR_ATOM;
    }
    // Match the station lease of both VirtualNet and Atomarium's relay.
    ip4_addr_t address, mask, gateway, dns;
    IP4_ADDR(&address, 10, 0, 2, 15);
    IP4_ADDR(&mask, 255, 255, 255, 0);
    IP4_ADDR(&gateway, 10, 0, 2, 2);
    IP4_ADDR(&dns, 10, 0, 2, 3);
    if (!netif_add(&ethernet, &address, &mask, &gateway, NULL, setup_interface, ethernet_input)) {
        return ERROR_ATOM;
    }
    netif_set_default(&ethernet);
    netif_set_up(&ethernet);
    dns_setserver(0, &dns);
    sockets = true;
    return OK_ATOM;
}

void discovery_poll(void)
{
    static uint32_t last_tick, last_link;
    uint32_t now = sys_now();
    if (now == last_tick) {
        return;
    }
    last_tick = now;
    sys_check_timeouts();
    if (!sockets) {
        return;
    }
    if (now - last_link >= 10) {
        last_link = now;
        eth_link(NULL, 0, NULL);
    }
    netif_poll(&ethernet);
    // Bound RX work per scheduler pass, even under continuous traffic.
    for (int i = 0; i < 2; i++) {
        uint32_t status = rx[head][0];
        if (status >> 31) {
            break;
        }
        unsigned len = frame_length(status);
        struct pbuf *packet = len ? pbuf_alloc(PBUF_RAW, len, PBUF_POOL) : NULL;
        if (packet) {
            pbuf_take(packet, rx_data[head], len);
        }
        release_frame();
        if (packet && ethernet.input(packet, &ethernet) != ERR_OK) {
            pbuf_free(packet);
        }
    }
}

static const struct Nif *discovery_resolve(const char *name)
{
    static const struct
    {
        const char *name;
        struct Nif nif;
    } entries[] = {
        { "stm32_sd:init/0", { .base.type = NIFFunctionType, .nif_ptr = sd_init } },
        { "stm32_sd:read_block/1", { .base.type = NIFFunctionType, .nif_ptr = sd_block } },
        { "stm32_sd:write_block/2", { .base.type = NIFFunctionType, .nif_ptr = sd_block } },
        { "stm32_eth:init/0", { .base.type = NIFFunctionType, .nif_ptr = eth_init } },
        { "stm32_eth:start/0", { .base.type = NIFFunctionType, .nif_ptr = eth_start } },
        { "stm32_eth:link/0", { .base.type = NIFFunctionType, .nif_ptr = eth_link } },
        { "stm32_eth:send/1", { .base.type = NIFFunctionType, .nif_ptr = eth_send } },
        { "stm32_eth:recv/0", { .base.type = NIFFunctionType, .nif_ptr = eth_recv } }
    };
    for (size_t i = 0; i < sizeof entries / sizeof entries[0]; ++i) {
        if (!strcmp(name, entries[i].name)) {
            return &entries[i].nif;
        }
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(discovery, NULL, NULL, discovery_resolve)
