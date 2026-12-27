/*
 * This file is part of AtomVM.
 *
 * Copyright 2023 Paul Guyot <pguyot@kallisys.net>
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

#ifdef LIB_PICO_CYW43_ARCH

#include <globalcontext.h>
#include <interop.h>
#include <mailbox.h>
#include <port.h>

#include "rp2_sys.h"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"

#include <cyw43.h>
#include <dhserver.h>
#if PICO_RP2040
#include <hardware/rtc.h>
#endif
#include <lwip/apps/sntp.h>
#include <lwip/dhcp.h>
#include <pico/cyw43_arch.h>
#include <string.h>

#pragma GCC diagnostic pop

#define PORT_REPLY_SIZE (TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE)
#define DEFAULT_HOSTNAME_FMT "atomvm-%02x%02x%02x%02x%02x%02x"
#define DEFAULT_HOSTNAME_SIZE (strlen("atomvm-") + 12 + 1)

static const char *const ap_atom = ATOM_STR("\x2", "ap");
static const char *const ap_authmode_atom = ATOM_STR("\xB", "ap_authmode");
static const char *const ap_channel_atom = ATOM_STR("\xA", "ap_channel");
static const char *const ap_sta_connected_atom = ATOM_STR("\x10", "ap_sta_connected");
static const char *const ap_sta_disconnected_atom = ATOM_STR("\x13", "ap_sta_disconnected");
static const char *const ap_started_atom = ATOM_STR("\xA", "ap_started");
static const char *const dhcp_hostname_atom = ATOM_STR("\xD", "dhcp_hostname");
static const char *const host_atom = ATOM_STR("\x4", "host");
static const char *const psk_atom = ATOM_STR("\x3", "psk");
static const char *const sntp_atom = ATOM_STR("\x4", "sntp");
static const char *const sntp_sync_atom = ATOM_STR("\x9", "sntp_sync");
static const char *const ssid_atom = ATOM_STR("\x4", "ssid");
static const char *const sta_atom = ATOM_STR("\x3", "sta");
static const char *const sta_connected_atom = ATOM_STR("\xD", "sta_connected");
static const char *const sta_disconnected_atom = ATOM_STR("\x10", "sta_disconnected");
static const char *const sta_got_ip_atom = ATOM_STR("\xA", "sta_got_ip");

enum network_cmd
{
    NetworkInvalidCmd = 0,
    NetworkStartCmd,
    NetworkStopCmd,
    NetworkConnectCmd,
    NetworkHaltStaCmd,
    NetworkScanCmd,
    NetworkScanPollCmd,
    NetworkCancelScanCmd,
    NetworkRssiCmd
};

static const AtomStringIntPair cmd_table[] = {
    { ATOM_STR("\x5", "start"), NetworkStartCmd },
    { ATOM_STR("\x4", "stop"), NetworkStopCmd },
    { ATOM_STR("\x7", "connect"), NetworkConnectCmd },
    { ATOM_STR("\x8", "halt_sta"), NetworkHaltStaCmd },
    { ATOM_STR("\x4", "scan"), NetworkScanCmd },
    { ATOM_STR("\x9", "scan_poll"), NetworkScanPollCmd },
    { ATOM_STR("\xB", "cancel_scan"), NetworkCancelScanCmd },
    { ATOM_STR("\x4", "rssi"), NetworkRssiCmd },
    SELECT_INT_DEFAULT(NetworkInvalidCmd)
};

struct WifiScan
{
    absolute_time_t deadline;
    bool show_hidden;
    unsigned limit;
    unsigned count;
    uint8_t seen[64][6];
    cyw43_ev_scan_result_t results[];
};

struct NetworkDriverData
{
    GlobalContext *global;
    int32_t owner_process_id;
    uint64_t ref_ticks;
    int link_status;
    bool sntp_configured;
    char *sntp_hostname;
    int stas_count;
    uint8_t *stas_mac;
    struct dhcp_config *dhcp_config;
    char *hostname;
    char *ap_hostname;
    struct WifiScan *scan;
    queue_t queue;
    struct EventListener listener;
};

enum NetworkDriverEventType
{
    NetworkDriverEventTypeCyw43Assoc,
    NetworkDriverEventTypeSTADisconnected,
    NetworkDriverEventTypeSTAConnected,
    NetworkDriverEventTypeGotIP,
};

struct NetworkDriverEvent
{
    enum NetworkDriverEventType type;
    // Union of parameters
    union
    {
        struct netif *netif;
    };
};

enum DriverErrorCodeType
{
    DriverOK,
    DriverBADARG,
    DriverMACError,
    DriverOOM
};

// Callbacks do not allow for user data
// netif->state is actually pointing to &cyw43_state
static struct NetworkDriverData *driver_data;

void network_driver_destroy(GlobalContext *global);

static void network_driver_netif_status_cb(struct netif *netif);

static void network_driver_do_cyw43_assoc(GlobalContext *glb);

static term tuple_from_addr(Heap *heap, uint32_t addr)
{
    term terms[4];
    terms[0] = term_from_int11((addr >> 24) & 0xFF);
    terms[1] = term_from_int11((addr >> 16) & 0xFF);
    terms[2] = term_from_int11((addr >> 8) & 0xFF);
    terms[3] = term_from_int11(addr & 0xFF);

    return port_heap_create_tuple_n(heap, 4, terms);
}

static term error_code_to_term(int error, GlobalContext *global)
{
    switch (error) {
        case DriverOK:
            return OK_ATOM;
            break;
        case DriverBADARG:
            return BADARG_ATOM;
            break;
        case DriverMACError:
            return globalcontext_make_atom(global, ATOM_STR("\x10", "device_mac_error"));
            break;
        case DriverOOM:
            return OUT_OF_MEMORY_ATOM;
            break;
        default:
            return BADARG_ATOM;
    }
}

static void send_term(Heap *heap, term t)
{
    term ref = term_from_ref_ticks(driver_data->ref_ticks, heap);
    term msg = term_alloc_tuple(2, heap);
    term_put_tuple_element(msg, 0, ref);
    term_put_tuple_element(msg, 1, t);

    // Pid ! {Ref, T}
    port_send_message(driver_data->global, term_from_local_process_id(driver_data->owner_process_id), msg);
}

static void send_sta_connected(GlobalContext *glb)
{
    // {Ref, sta_connected}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE, heap);
    {
        send_term(&heap, globalcontext_make_atom(glb, sta_connected_atom));
    }
    END_WITH_STACK_HEAP(heap, glb);
}

static void send_sta_disconnected(GlobalContext *glb)
{
    // {Ref, sta_disconnected}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE, heap);
    {
        send_term(&heap, globalcontext_make_atom(glb, sta_disconnected_atom));
    }
    END_WITH_STACK_HEAP(heap, glb);
}

static void send_got_ip(struct netif *netif, GlobalContext *glb)
{
    // {Ref, {sta_got_ip, {{192, 168, 1, 2}, {255, 255, 255, 0}, {192, 168, 1, 1}}}}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE + TUPLE_SIZE(2) + TUPLE_SIZE(3) + TUPLE_SIZE(4) * 3, heap);
    {
        term ip = tuple_from_addr(&heap, ntohl(ip4_addr_get_u32(netif_ip4_addr(netif))));
        term netmask = tuple_from_addr(&heap, ntohl(ip4_addr_get_u32(netif_ip4_netmask(netif))));
        term gw = tuple_from_addr(&heap, ntohl(ip4_addr_get_u32(netif_ip4_gw(netif))));

        term ip_info = port_heap_create_tuple3(&heap, ip, netmask, gw);
        term reply = port_heap_create_tuple2(&heap, globalcontext_make_atom(glb, sta_got_ip_atom), ip_info);
        send_term(&heap, reply);
    }
    END_WITH_STACK_HEAP(heap, glb);
}

static void send_ap_started(GlobalContext *glb)
{
    // {Ref, ap_started}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE, heap);
    {
        send_term(&heap, globalcontext_make_atom(glb, ap_started_atom));
    }
    END_WITH_STACK_HEAP(heap, glb);
}

static void send_atom_mac(term atom, uint8_t *mac, GlobalContext *glb)
{
    // {Ref, {ap_connected | ap_disconnected, <<1,2,3,4,5,6>>}}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE + TUPLE_SIZE(2) + TERM_BINARY_HEAP_SIZE(6), heap);
    {
        term mac_term = term_from_literal_binary(mac, 6, &heap, driver_data->global);
        term reply = port_heap_create_tuple2(&heap, atom, mac_term);
        send_term(&heap, reply);
    }
    END_WITH_STACK_HEAP(heap, glb);
}

static void send_ap_sta_connected(uint8_t *mac, GlobalContext *glb)
{
    send_atom_mac(globalcontext_make_atom(glb, ap_sta_connected_atom), mac, glb);
}

static void send_ap_sta_disconnected(uint8_t *mac, GlobalContext *glb)
{
    send_atom_mac(globalcontext_make_atom(glb, ap_sta_disconnected_atom), mac, glb);
}

static void send_sntp_sync(struct timeval *tv)
{
    // {Ref, {sntp_sync, {TVSec, TVUsec}}}
    BEGIN_WITH_STACK_HEAP(PORT_REPLY_SIZE + TUPLE_SIZE(2) * 2 + BOXED_INT64_SIZE * 2, heap);
    {
        term tv_tuple = port_heap_create_tuple2(&heap, term_make_maybe_boxed_int64(tv->tv_sec, &heap), term_make_maybe_boxed_int64(tv->tv_usec, &heap));
        term reply = port_heap_create_tuple2(&heap, globalcontext_make_atom(driver_data->global, sntp_sync_atom), tv_tuple);
        send_term(&heap, reply);
    }
    END_WITH_STACK_HEAP(heap, driver_data->global);
}

static enum DriverErrorCodeType write_default_device_name(size_t size, char **out)
{
    uint8_t mac[6];
    // Device name is used for AP mode ssid (if undefined), and for the
    // default dhcp_hostname on both interfaces.  It seems the interface
    // parameter is ignored and both interfaces have the same MAC address.
    int err = cyw43_wifi_get_mac(&cyw43_state, CYW43_ITF_STA, mac);
    if (UNLIKELY(err)) {
        return DriverMACError;
    }
    *out = malloc(size);
    if (IS_NULL_PTR(*out)) {
        return DriverOOM;
    }
    snprintf(*out, size,
        DEFAULT_HOSTNAME_FMT, mac[0], mac[1], mac[2], mac[3], mac[4], mac[5]);
    return DriverOK;
}

static enum DriverErrorCodeType set_interface_dhcp_name(term dhcp_name, char **out)
{
    if (term_is_invalid_term(dhcp_name)) {
        enum DriverErrorCodeType ok_ret = write_default_device_name(DEFAULT_HOSTNAME_SIZE, out);
        if (UNLIKELY(ok_ret != DriverOK)) {
            cyw43_arch_disable_sta_mode();
            return ok_ret;
        }
    } else {
        int ok = 0;
        *out = interop_term_to_string(dhcp_name, &ok);
        if (!ok || IS_NULL_PTR(*out)) {
            cyw43_arch_disable_sta_mode();
            return !ok ? DriverBADARG : DriverOOM;
        }
    }
    return DriverOK;
}

static term start_sta(term sta_config, GlobalContext *global)
{
    term ssid_term = interop_kv_get_value(sta_config, ssid_atom, global);
    term pass_term = interop_kv_get_value(sta_config, psk_atom, global);
    term hostname_term = interop_kv_get_value(sta_config, dhcp_hostname_atom, global);

    //
    // Check parameters
    //
    if (UNLIKELY(term_is_invalid_term(ssid_term))) {
        return BADARG_ATOM;
    }
    int ok = 0;
    char *ssid = interop_term_to_string(ssid_term, &ok);
    if (!ok || IS_NULL_PTR(ssid)) {
        return BADARG_ATOM;
    }
    char *psk = NULL;
    // An explicit empty PSK clears the previous password on sta_connect/1.
    if (!term_is_invalid_term(pass_term) && !term_is_nil(pass_term)
        && !(term_is_binary(pass_term) && term_binary_size(pass_term) == 0)) {
        psk = interop_term_to_string(pass_term, &ok);
        if (UNLIKELY(!ok)) {
            free(ssid);
            return BADARG_ATOM;
        }
    }

    char *hostname = NULL;
    enum DriverErrorCodeType ret = set_interface_dhcp_name(hostname_term, &hostname);
    if (UNLIKELY(ret != DriverOK)) {
        free(ssid);
        free(psk);
        return error_code_to_term(ret, global);
    }

    cyw43_arch_lwip_begin();
    netif_set_hostname(&cyw43_state.netif[CYW43_ITF_STA], hostname);
    free(driver_data->hostname);
    driver_data->hostname = hostname;

    uint32_t auth = (psk == NULL) ? CYW43_AUTH_OPEN : CYW43_AUTH_WPA2_MIXED_PSK;
    int result = cyw43_arch_wifi_connect_async(ssid, psk, auth);
    if (result == 0) {
        netif_set_status_callback(&cyw43_state.netif[CYW43_ITF_STA], network_driver_netif_status_cb);
        network_driver_netif_status_cb(&cyw43_state.netif[CYW43_ITF_STA]);
    }
    cyw43_arch_lwip_end();
    free(ssid);
    free(psk);
    return result == 0 ? OK_ATOM : BADARG_ATOM;
}

// Both lwIP callbacks and explicit disconnects hold the CYW43 lock.
static void sta_disconnected(void)
{
    if (driver_data->link_status != CYW43_LINK_DOWN) {
        driver_data->link_status = CYW43_LINK_DOWN;
        struct NetworkDriverEvent event = { .type = NetworkDriverEventTypeSTADisconnected };
        sys_try_post_listener_event_from_isr(driver_data->global, &driver_data->queue, &event);
    }
}

static int disconnect_sta(void)
{
    cyw43_arch_lwip_begin();
    int result = 0;
    if (driver_data->link_status != CYW43_LINK_DOWN) {
        result = cyw43_wifi_leave(&cyw43_state, CYW43_ITF_STA);
        if (result == 0) {
            // Link loss alone need not trigger lwIP's address callback. Drop
            // the lease and let DHCP wait for the next join, keeping STA up for scans.
            struct netif *sta = &cyw43_state.netif[CYW43_ITF_STA];
            netif_set_status_callback(sta, NULL);
            netif_set_link_down(sta);
            dhcp_release_and_stop(sta);
            result = dhcp_start(sta);
            sta_disconnected();
        }
    }
    cyw43_arch_lwip_end();
    return result;
}

static void network_driver_do_cyw43_assoc(GlobalContext *glb)
{
    // The driver takes the buffer capacity and returns the actual station count.
    int nb_stas = 0;
    cyw43_wifi_ap_get_max_stas(&cyw43_state, &nb_stas);
    if (nb_stas <= 0) {
        return;
    }
    uint8_t *new_macs = malloc(6 * nb_stas);
    if (IS_NULL_PTR(new_macs)) {
        return;
    }
    cyw43_wifi_ap_get_stas(&cyw43_state, &nb_stas, new_macs);
    // Determine new macs.
    for (int i = 0; i < nb_stas; i++) {
        bool new_mac = true;
        for (int j = 0; j < driver_data->stas_count; j++) {
            if (memcmp(&driver_data->stas_mac[6 * j], &new_macs[6 * i], 6) == 0) {
                new_mac = false;
                break;
            }
        }
        if (new_mac) {
            send_ap_sta_connected(&new_macs[6 * i], glb);
        }
    }
    // Determine old macs
    for (int j = 0; j < driver_data->stas_count; j++) {
        bool old_mac = true;
        for (int i = 0; i < nb_stas; i++) {
            if (memcmp(&driver_data->stas_mac[6 * j], &new_macs[6 * i], 6) == 0) {
                old_mac = false;
                break;
            }
        }
        if (old_mac) {
            send_ap_sta_disconnected(&driver_data->stas_mac[6 * j], glb);
        }
    }
    free(driver_data->stas_mac);
    driver_data->stas_mac = new_macs;
    driver_data->stas_count = nb_stas;
}

// The SDK driver has no AP station callback and omits WLC_E_ASSOC_IND from cyw43_ll.h.
#define CYW43_EV_ASSOC_IND 8

void __real_cyw43_cb_process_async_event(void *cb_data, const cyw43_async_event_t *ev);

void __wrap_cyw43_cb_process_async_event(void *cb_data, const cyw43_async_event_t *ev)
{
    if (ev->interface == CYW43_ITF_AP && (ev->event_type == CYW43_EV_ASSOC_IND || ev->event_type == CYW43_EV_DISASSOC_IND || ev->event_type == CYW43_EV_DEAUTH_IND)) {
        // The driver's DEAUTH_IND handler assumes a station authentication failure.
        // A client leaving our AP must not disconnect our own station.
        if (driver_data) {
            struct NetworkDriverEvent event = { .type = NetworkDriverEventTypeCyw43Assoc };
            sys_try_post_listener_event_from_isr(driver_data->global, &driver_data->queue, &event);
        }
        return;
    }
    __real_cyw43_cb_process_async_event(cb_data, ev);
}

static term setup_dhcp_server()
{
    int max_stas;
    // Supposedly, max_stas doesn't change.
    cyw43_wifi_ap_get_max_stas(&cyw43_state, &max_stas);
    // max_stas is 10, but let's work for up to 253.
    // we do networking on a /24 and we reserve 0, 255 (broadcast) and our own address.
    if (max_stas > 253) {
        max_stas = 253;
    }

    size_t dhcp_config_size = sizeof(struct dhcp_config) + max_stas * sizeof(struct dhcp_entry);
    driver_data->dhcp_config = malloc(dhcp_config_size);
    bzero(driver_data->dhcp_config, dhcp_config_size);
    driver_data->dhcp_config->num_entry = max_stas;
    driver_data->dhcp_config->entries = (dhcp_entry_t *) ((uint8_t *) driver_data->dhcp_config + sizeof(struct dhcp_config));
    uint32_t ip_addr4 = ntohl(ip4_addr_get_u32(netif_ip4_addr(&cyw43_state.netif[CYW43_ITF_AP])));
    driver_data->dhcp_config->addr[0] = ip_addr4 >> 24;
    driver_data->dhcp_config->addr[1] = (ip_addr4 >> 16) & 0xFF;
    driver_data->dhcp_config->addr[2] = (ip_addr4 >> 8) & 0xFF;
    driver_data->dhcp_config->addr[3] = ip_addr4 & 0xFF;

    int self_last_ip_byte = ip_addr4 & 0xFF;
    int dhcp_client_addr = 0;

    for (int i = 0; i < max_stas; i++) {
        driver_data->dhcp_config->entries[i].addr[0] = ip_addr4 >> 24;
        driver_data->dhcp_config->entries[i].addr[1] = (ip_addr4 >> 16) & 0xFF;
        driver_data->dhcp_config->entries[i].addr[2] = (ip_addr4 >> 8) & 0xFF;
        dhcp_client_addr++;
        if (dhcp_client_addr == self_last_ip_byte) {
            dhcp_client_addr++;
        }
        driver_data->dhcp_config->entries[i].addr[3] = dhcp_client_addr;
        driver_data->dhcp_config->entries[i].subnet[0] = 255;
        driver_data->dhcp_config->entries[i].subnet[1] = 255;
        driver_data->dhcp_config->entries[i].subnet[2] = 255;
        driver_data->dhcp_config->entries[i].subnet[3] = 0;
        driver_data->dhcp_config->entries[i].lease = 86400;
    }

    // We don't have a DNS server yet but we can't route anything either.
    driver_data->dhcp_config->dns[0] = ip_addr4 >> 24;
    driver_data->dhcp_config->dns[1] = (ip_addr4 >> 16) & 0xFF;
    driver_data->dhcp_config->dns[2] = (ip_addr4 >> 8) & 0xFF;
    driver_data->dhcp_config->dns[3] = ip_addr4 & 0xFF;
    driver_data->dhcp_config->port = 67;

    err_t err = dhserv_init(driver_data->dhcp_config);
    if (err) {
        free(driver_data->dhcp_config);
        driver_data->dhcp_config = NULL;
        return BADARG_ATOM;
    }

    return OK_ATOM;
}

static term start_ap(term ap_config, GlobalContext *global)
{
    term ssid_term = interop_kv_get_value(ap_config, ssid_atom, global);
    term pass_term = interop_kv_get_value(ap_config, psk_atom, global);
    term channel_term = interop_kv_get_value(ap_config, ap_channel_atom, global);
    term hostname_term = interop_kv_get_value(ap_config, dhcp_hostname_atom, global);
    term authmode_term = interop_kv_get_value(ap_config, ap_authmode_atom, global);

    //
    // Check parameters
    //
    char *ssid = NULL;
    if (term_is_invalid_term(ssid_term)) {
        enum DriverErrorCodeType ret = write_default_device_name(DEFAULT_HOSTNAME_SIZE, &ssid);
        if (UNLIKELY(ret != DriverOK)) {
            free(ssid);
            return error_code_to_term(ret, global);
        }
    } else {
        int ok = 0;
        ssid = interop_term_to_string(ssid_term, &ok);
        if (!ok || IS_NULL_PTR(ssid)) {
            return BADARG_ATOM;
        }
    }
    char *psk = NULL;
    if (!term_is_invalid_term(pass_term)) {
        int ok = 0;
        psk = interop_term_to_string(pass_term, &ok);
        if (UNLIKELY(strlen(psk) < 8)) {
            free(ssid);
            return BADARG_ATOM;
        }
        if (UNLIKELY(!ok)) {
            free(ssid);
            return BADARG_ATOM;
        }
    }
    // Without a password the AP is open, and the default is kept. The CYW43
    // AP driver cannot enforce WPA2-only authorization (it enables the WPA
    // bit for CYW43_AUTH_WPA2_AES_PSK too), so only an explicit WPA/WPA2 mode
    // is accepted; any other mode is refused rather than quietly replaced.
    uint32_t auth = (psk == NULL) ? CYW43_AUTH_OPEN : CYW43_AUTH_WPA2_AES_PSK;
    if (!term_is_invalid_term(authmode_term)) {
        if (psk != NULL && globalcontext_is_term_equal_to_atom_string(global, authmode_term, ATOM_STR("\xC", "wpa_wpa2_psk"))) {
            auth = CYW43_AUTH_WPA2_MIXED_PSK;
        } else {
            free(ssid);
            free(psk);
            return BADARG_ATOM;
        }
    }
    uint32_t channel = 0;
    if (!term_is_invalid_term(channel_term)) {
        channel = term_to_int32(channel_term);
        if (channel != 0) {
            cyw43_wifi_ap_set_channel(&cyw43_state, channel);
        }
    }

    enum DriverErrorCodeType ret = set_interface_dhcp_name(hostname_term, &driver_data->ap_hostname);
    if (UNLIKELY(ret != DriverOK)) {
        free(ssid);
        free(psk);
        return error_code_to_term(ret, global);
    }

    cyw43_arch_enable_ap_mode(ssid, psk, auth);
    // Set hostname after enabling AP mode otherwise hostname will revert to "PicoW"
    netif_set_hostname(&cyw43_state.netif[CYW43_ITF_AP], driver_data->ap_hostname);
    send_ap_started(global);
    free(ssid);
    free(psk);

    // We need to start dhcp server after tcp/ip is setup on AP.
    // There can be a race condition here, but clients will retry resending DHCP Requests
    return setup_dhcp_server();
}

void sntp_set_system_time_us(unsigned long sec, unsigned long usec)
{
    struct timeval tv;
    tv.tv_sec = sec;
    tv.tv_usec = usec;
    settimeofday(&tv, NULL);

    send_sntp_sync(&tv);
#if PICO_RP2040
    // We also set RTC time.
    if (UNLIKELY(!rtc_running())) {
        rtc_init();
    }
    gettimeofday(&tv, NULL);
    struct tm utc;
    gmtime_r(&tv.tv_sec, &utc);
    datetime_t pico_datetime;
    pico_datetime.year = utc.tm_year + 1900;
    pico_datetime.month = utc.tm_mon + 1;
    pico_datetime.day = utc.tm_mday;
    pico_datetime.dotw = 0;
    pico_datetime.hour = utc.tm_hour;
    pico_datetime.min = utc.tm_min;
    pico_datetime.sec = utc.tm_sec;
    rtc_set_datetime(&pico_datetime);
#endif
    // On Pico 2W, this is not required as mtime is set with settimeofday
}

static void setup_sntp(term sntp_config, GlobalContext *global)
{
    term host = interop_kv_get_value(sntp_config, host_atom, global);
    if (!term_is_invalid_term(host)) {
        int ok;
        driver_data->sntp_hostname = interop_term_to_string(host, &ok);
        if (UNLIKELY(!ok)) {
            free(driver_data->sntp_hostname);
            driver_data->sntp_hostname = NULL;
            return;
        }
    }
    cyw43_arch_lwip_begin();
    sntp_setoperatingmode(SNTP_OPMODE_POLL);
    if (driver_data->sntp_hostname) {
        sntp_setservername(0, driver_data->sntp_hostname);
    } else {
        sntp_servermode_dhcp(1);
    }
    driver_data->sntp_configured = true;
    cyw43_arch_lwip_end();
}

static void network_driver_netif_status_cb(struct netif *netif)
{
    int link_status = cyw43_tcpip_link_status(&cyw43_state, CYW43_ITF_STA);
    if (link_status == CYW43_LINK_DOWN) {
        sta_disconnected();
    } else if (link_status != driver_data->link_status) {
        driver_data->link_status = link_status;
        if (link_status == CYW43_LINK_JOIN) {
            struct NetworkDriverEvent event;
            event.type = NetworkDriverEventTypeSTAConnected;
            sys_try_post_listener_event_from_isr(driver_data->global, &driver_data->queue, &event);
        } else if (link_status == CYW43_LINK_UP) {
            // Start after DHCP and reset the retry timer on reconnect.
            if (driver_data->sntp_configured) {
                sntp_stop();
                sntp_init();
            }
            struct NetworkDriverEvent event;
            event.type = NetworkDriverEventTypeGotIP;
            event.netif = netif;
            sys_try_post_listener_event_from_isr(driver_data->global, &driver_data->queue, &event);
        }
    }
}

static EventListener *network_events_handler(GlobalContext *glb, EventListener *listener)
{
    struct NetworkDriverEvent event;
    while (queue_try_remove(listener->queue, &event)) {
        switch (event.type) {
            case NetworkDriverEventTypeCyw43Assoc:
                network_driver_do_cyw43_assoc(glb);
                break;
            case NetworkDriverEventTypeSTADisconnected:
                send_sta_disconnected(glb);
                break;
            case NetworkDriverEventTypeSTAConnected:
                send_sta_connected(glb);
                break;
            case NetworkDriverEventTypeGotIP:
                send_got_ip(event.netif, glb);
                break;
        }
    }
    return listener;
}

static bool init_driver_data(GlobalContext *glb)
{
    struct NetworkDriverData *data = calloc(1, sizeof(struct NetworkDriverData));
    if (IS_NULL_PTR(data) || UNLIKELY(!queue_init(&data->queue, sizeof(struct NetworkDriverEvent), EVENT_QUEUE_LEN))) {
        free(data);
        return false;
    }
    data->global = glb;
    data->listener.handler = network_events_handler;
    data->listener.queue = &data->queue;
    driver_data = data;
    sys_register_listener(glb, &data->listener);
    return true;
}

// The CYW43 callback runs under the driver lock, potentially in IRQ context.
// Copy only; allocate Erlang terms later on the port scheduler.
static int scan_result(void *env, const cyw43_ev_scan_result_t *ap)
{
    UNUSED(env);
    struct WifiScan *scan = driver_data ? driver_data->scan : NULL;
    if (!scan || !ap || ap->ssid_len > sizeof(ap->ssid) || (!scan->show_hidden && !ap->ssid_len)) {
        return 0;
    }
    for (unsigned i = 0; i < scan->count; i++) {
        if (memcmp(scan->seen[i], ap->bssid, 6) == 0) {
            if (i < scan->limit && ap->rssi > scan->results[i].rssi) {
                scan->results[i] = *ap;
            }
            return 0;
        }
    }
    if (scan->count < count_of(scan->seen)) {
        memcpy(scan->seen[scan->count], ap->bssid, 6);
        if (scan->count < scan->limit) {
            scan->results[scan->count] = *ap;
        }
        scan->count++;
    }
    return 0;
}

static term start_scan(term opts, GlobalContext *global)
{
    term limit = interop_kv_get_value_default(opts, ATOM_STR("\x7", "results"), term_from_int(6), global);
    term passive = interop_kv_get_value_default(opts, ATOM_STR("\x7", "passive"), FALSE_ATOM, global);
    term hidden = interop_kv_get_value_default(opts, ATOM_STR("\xB", "show_hidden"), FALSE_ATOM, global);
    // network.erl validates dwell. CYW43 always uses firmware dwell times.
    if (!term_is_list(opts) || !term_is_integer(limit) || term_to_int(limit) < 1 || term_to_int(limit) > 16
        || (passive != TRUE_ATOM && passive != FALSE_ATOM) || (hidden != TRUE_ATOM && hidden != FALSE_ATOM)) {
        return BADARG_ATOM;
    }
    struct WifiScan *scan = calloc(1, sizeof(struct WifiScan) + term_to_int(limit) * sizeof(cyw43_ev_scan_result_t));
    if (!scan) {
        return OUT_OF_MEMORY_ATOM;
    }
    scan->limit = term_to_int(limit);
    scan->show_hidden = hidden == TRUE_ATOM;
    scan->deadline = make_timeout_time_ms(8000);
    cyw43_wifi_scan_options_t options = { .scan_type = passive == TRUE_ATOM };
    cyw43_arch_lwip_begin();
    if (driver_data->scan || cyw43_wifi_scan_active(&cyw43_state)) {
        cyw43_arch_lwip_end();
        free(scan);
        return globalcontext_make_atom(global, ATOM_STR("\x4", "busy"));
    }
    driver_data->scan = scan;
    int rc = cyw43_wifi_scan(&cyw43_state, &options, NULL, scan_result);
    if (rc != 0) {
        driver_data->scan = NULL;
        free(scan);
    }
    cyw43_arch_lwip_end();
    return rc ? term_from_int(rc) : OK_ATOM;
}

static term scan_map(Context *ctx, const cyw43_ev_scan_result_t *ap)
{
    // CYW43 reports privacy, WPA and RSN as bits 0, 1 and 2 respectively.
    static const char *const modes[] = { ATOM_STR("\x4", "open"), ATOM_STR("\x3", "wep"),
        ATOM_STR("\x7", "wpa_psk"), ATOM_STR("\x8", "wpa2_psk"), ATOM_STR("\xC", "wpa_wpa2_psk") };
    unsigned mode = ap->auth_mode & 6;
    GlobalContext *global = ctx->global;
    term map = term_alloc_map(6, &ctx->heap);
    term_set_map_assoc(map, 0, globalcontext_make_atom(global, ATOM_STR("\x8", "authmode")), globalcontext_make_atom(global, modes[mode ? 1 + mode / 2 : ap->auth_mode & 1]));
    term_set_map_assoc(map, 1, globalcontext_make_atom(global, ATOM_STR("\x5", "bssid")), term_from_literal_binary(ap->bssid, 6, &ctx->heap, global));
    term_set_map_assoc(map, 2, globalcontext_make_atom(global, ATOM_STR("\x7", "channel")), term_from_int(ap->channel));
    term_set_map_assoc(map, 3, globalcontext_make_atom(global, ATOM_STR("\x6", "hidden")), ap->ssid_len ? FALSE_ATOM : TRUE_ATOM);
    term_set_map_assoc(map, 4, globalcontext_make_atom(global, ATOM_STR("\x4", "rssi")), term_from_int(ap->rssi));
    term_set_map_assoc(map, 5, globalcontext_make_atom(global, ssid_atom), term_from_literal_binary(ap->ssid, ap->ssid_len, &ctx->heap, global));
    return map;
}

static void poll_scan(Context *ctx, term pid, term ref)
{
    cyw43_arch_lwip_begin();
    struct WifiScan *scan = driver_data->scan;
    bool active = cyw43_wifi_scan_active(&cyw43_state);
    if (active && !time_reached(scan->deadline)) {
        cyw43_arch_lwip_end();
        port_send_reply(ctx, pid, ref, globalcontext_make_atom(ctx->global, ATOM_STR("\xC", "scan_pending")));
        return;
    }
    driver_data->scan = NULL;
    cyw43_arch_lwip_end();
    unsigned count = MIN(scan->count, scan->limit);
    size_t size = PORT_REPLY_SIZE + 2 * TUPLE_SIZE(2) + count * (2 + term_map_size_in_terms(6) + term_binary_heap_size(6) + term_binary_heap_size(32));
    term results;
    if (active) {
        results = port_create_error_tuple(ctx, globalcontext_make_atom(ctx->global, ATOM_STR("\x7", "timeout")));
    } else if (memory_ensure_free_opt(ctx, size, MEMORY_NO_GC) != MEMORY_GC_OK) {
        results = port_create_error_tuple(ctx, OUT_OF_MEMORY_ATOM);
    } else {
        term list = term_nil();
        while (count) {
            list = term_list_prepend(scan_map(ctx, &scan->results[--count]), list, &ctx->heap);
        }
        results = port_create_tuple2(ctx, term_from_int(scan->count), list);
    }
    free(scan);
    port_send_reply(ctx, pid, ref, port_create_tuple2(ctx, globalcontext_make_atom(ctx->global, ATOM_STR("\xC", "scan_results")), results));
}

static void cancel_scan(void)
{
    // CYW43 has no abort API. Discard late callbacks until the radio finishes.
    cyw43_arch_lwip_begin();
    struct WifiScan *scan = driver_data->scan;
    driver_data->scan = NULL;
    cyw43_arch_lwip_end();
    free(scan);
}

static void start_network(Context *ctx, term pid, term ref, term config)
{
    // {Ref, ok | {error, atom() | integer()}}
    size_t heap_size = PORT_REPLY_SIZE + TUPLE_SIZE(2);
    if (UNLIKELY(memory_ensure_free(ctx, heap_size) != MEMORY_GC_OK)) {
        return;
    }

    // A killed network server can leave its port behind without calling stop.
    network_driver_destroy(ctx->global);
    if (!init_driver_data(ctx->global)) {
        port_send_reply(ctx, pid, ref, port_create_error_tuple(ctx, OUT_OF_MEMORY_ATOM));
        return;
    }
    driver_data->owner_process_id = term_to_local_process_id(pid);
    driver_data->ref_ticks = term_to_ref_ticks(ref);
    driver_data->link_status = CYW43_LINK_DOWN;

    //
    // Get the STA and AP config, if set
    //
    term sta_config = interop_kv_get_value_default(config, sta_atom, term_invalid_term(), ctx->global);
    term ap_config = interop_kv_get_value_default(config, ap_atom, term_invalid_term(), ctx->global);
    if (UNLIKELY(term_is_invalid_term(sta_config) && term_is_invalid_term(ap_config))) {
        term error = port_create_error_tuple(ctx, BADARG_ATOM);
        port_send_reply(ctx, pid, ref, error);
        return;
    }

    // Always enable sta mode so the bus is initialized and we get a MAC
    // address. This is done before configuring the interface because the
    // MAC is added to the default hostname, and default ssid in ap mode.
    // (i.e. atomvm-0123456789ab)
    bool managed = !term_is_invalid_term(sta_config) && interop_kv_get_value(sta_config, ATOM_STR("\x7", "managed"), ctx->global) == TRUE_ATOM;
    cyw43_arch_enable_sta_mode();
    term sntp_config = interop_kv_get_value_default(config, sntp_atom, term_invalid_term(), ctx->global);
    if (!term_is_invalid_term(sntp_config)) {
        setup_sntp(sntp_config, ctx->global);
    }
    if (!term_is_invalid_term(sta_config) && !managed) {
        term result_atom = start_sta(sta_config, ctx->global);
        if (result_atom != OK_ATOM) {
            term error = port_create_error_tuple(ctx, result_atom);
            port_send_reply(ctx, pid, ref, error);
            return;
        }
    }

    if (!term_is_invalid_term(ap_config)) {
        term result_atom = start_ap(ap_config, ctx->global);
        if (result_atom != OK_ATOM) {
            term error = port_create_error_tuple(ctx, result_atom);
            port_send_reply(ctx, pid, ref, error);
            return;
        }
        if (!sta_config) {
            // We can disable sta mode now.
            cyw43_arch_disable_sta_mode();
        }
    }

    //
    // Done -- send an ok so the FSM can proceed
    //
    port_send_reply(ctx, pid, ref, OK_ATOM);
}

static void get_sta_rssi(Context *ctx, term pid, term ref)
{
    size_t tuple_reply_size = PORT_REPLY_SIZE + TUPLE_SIZE(2);

    int32_t sta_rssi = 0;
    int err = cyw43_wifi_get_rssi(&cyw43_state, &sta_rssi);
    if (UNLIKELY(err != 0)) {
        // Reply: {Ref, {error, Reason}}
        port_ensure_available(ctx, tuple_reply_size);
        term error = port_create_error_tuple(ctx, term_from_int(err));
        port_send_reply(ctx, pid, ref, error);
        return;
    }

    term rssi = term_from_int11(sta_rssi);
    // Reply: {Ref, {rssi, Value}}
    port_ensure_available(ctx, tuple_reply_size);
    term reply = port_create_tuple2(ctx, globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "rssi")), rssi);
    port_send_reply(ctx, pid, ref, reply);
}

static NativeHandlerResult consume_mailbox(Context *ctx)
{
    Message *message = mailbox_first(&ctx->mailbox);
    term msg = message->message;

    if (UNLIKELY(!term_is_tuple(msg) || term_get_tuple_arity(msg) != 3)) {
        return NativeContinue;
    }

    term pid = term_get_tuple_element(msg, 0);
    term ref = term_get_tuple_element(msg, 1);
    term cmd = term_get_tuple_element(msg, 2);
    term cmd_term = term_invalid_term();
    term config = term_invalid_term();

    if ((term_is_tuple(cmd) && term_get_tuple_arity(cmd) == 2) || term_is_atom(cmd)) {
        if (term_is_atom(cmd)) {
            cmd_term = cmd;
        } else {
            cmd_term = term_get_tuple_element(cmd, 0);
            config = term_get_tuple_element(cmd, 1);
        }

        enum network_cmd command = interop_atom_term_select_int(cmd_table, cmd_term, ctx->global);
        if (command == NetworkStopCmd) {
            // network:terminate/2 sends {network, FreshRef, stop} and waits
            // for the port monitor's DOWN message, not a reply.
            term network = globalcontext_make_atom(ctx->global, ATOM_STR("\x7", "network"));
            bool stop = pid == network && term_is_local_reference(ref) && term_is_atom(cmd)
                && (!driver_data || globalcontext_get_registered_process(ctx->global, term_to_atom_index(network)) == term_from_local_process_id(driver_data->owner_process_id));
            mailbox_remove_message(&ctx->mailbox, &ctx->heap);
            if (!stop) {
                return NativeContinue;
            }
            network_driver_destroy(ctx->global);
            return NativeTerminate;
        }
        if (command != NetworkStartCmd && command != NetworkRssiCmd && command != NetworkInvalidCmd
            && (!driver_data || !term_is_local_pid(pid) || term_to_local_process_id(pid) != driver_data->owner_process_id
                || !term_is_local_reference(ref) || term_to_ref_ticks(ref) != driver_data->ref_ticks)) {
            mailbox_remove_message(&ctx->mailbox, &ctx->heap);
            return NativeContinue;
        }
        port_ensure_available(ctx, 2 * PORT_REPLY_SIZE + TUPLE_SIZE(3) + TUPLE_SIZE(2));
        switch (command) {
            case NetworkStartCmd: {
                start_network(ctx, pid, ref, config);
                break;
            }
            case NetworkConnectCmd: {
                term result = start_sta(interop_kv_get_value(config, sta_atom, ctx->global), ctx->global);
                port_send_reply(ctx, pid, ref, result == OK_ATOM ? OK_ATOM : port_create_error_tuple(ctx, result));
                break;
            }
            case NetworkHaltStaCmd: {
                int result = disconnect_sta();
                port_send_reply(ctx, pid, ref, result == 0 ? OK_ATOM : port_create_error_tuple(ctx, term_from_int(result)));
                break;
            }
            case NetworkScanCmd: {
                term result = start_scan(config, ctx->global);
                if (result != OK_ATOM) {
                    port_send_reply(ctx, pid, ref, port_create_error_tuple(ctx, result));
                    break;
                }
                if (interop_kv_get_value(config, ATOM_STR("\x5", "reply"), ctx->global) == TRUE_ATOM) {
                    port_send_reply(ctx, pid, ref, OK_ATOM);
                }
                port_send_reply(ctx, pid, ref, globalcontext_make_atom(ctx->global, ATOM_STR("\xC", "scan_pending")));
                break;
            }
            case NetworkScanPollCmd:
                if (driver_data->scan) {
                    poll_scan(ctx, pid, ref);
                }
                break;
            case NetworkCancelScanCmd:
                cancel_scan();
                port_send_reply(ctx, pid, ref, port_create_tuple3(ctx, globalcontext_make_atom(ctx->global, ATOM_STR("\xD", "scan_canceled")), config, OK_ATOM));
                break;
            case NetworkRssiCmd: {
                get_sta_rssi(ctx, pid, ref);
                break;
            }

            default: {
                // {Ref, {error, badarg}}
                size_t heap_size = TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE + TUPLE_SIZE(2);
                if (UNLIKELY(memory_ensure_free(ctx, heap_size) != MEMORY_GC_OK)) {
                    return NativeContinue;
                }
                port_send_reply(ctx, pid, ref, port_create_error_tuple(ctx, BADARG_ATOM));
            }
        }
    } else {
        // {Ref, {error, badarg}}
        size_t heap_size = TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE + TUPLE_SIZE(2);
        if (UNLIKELY(memory_ensure_free(ctx, heap_size) != MEMORY_GC_OK)) {
            return NativeContinue;
        }
        port_send_reply(ctx, pid, ref, port_create_error_tuple(ctx, BADARG_ATOM));
    }

    mailbox_remove_message(&ctx->mailbox, &ctx->heap);

    return NativeContinue;
}

//
// Entrypoints
//

void network_driver_init(GlobalContext *global)
{
    UNUSED(global);

    driver_data = NULL;
}

void network_driver_destroy(GlobalContext *global)
{
    if (driver_data) {
        // Wait for any running listener before clearing the callback data.
        // The listener can take the CYW43 lock, so unregister outside it.
        sys_unregister_listener(global, &driver_data->listener);
        cyw43_arch_lwip_begin();
        netif_set_status_callback(&cyw43_state.netif[CYW43_ITF_STA], NULL);
        netif_set_hostname(&cyw43_state.netif[CYW43_ITF_STA], NULL);
        netif_set_hostname(&cyw43_state.netif[CYW43_ITF_AP], NULL);
        sntp_stop();
        sntp_setserver(0, NULL);
        sntp_servermode_dhcp(0);
        if (driver_data->dhcp_config) {
            dhserv_free();
        }
        struct NetworkDriverData *data = driver_data;
        driver_data = NULL;
        if (cyw43_state.itf_state & (1 << CYW43_ITF_AP)) {
            cyw43_arch_disable_ap_mode();
        }
        cyw43_arch_disable_sta_mode();
        cyw43_arch_lwip_end();

        queue_free(&data->queue);
        free(data->hostname);
        free(data->ap_hostname);
        free(data->sntp_hostname);
        free(data->stas_mac);
        free(data->dhcp_config);
        free(data->scan);
        free(data);
    }
}

Context *network_driver_create_port(GlobalContext *global, term opts)
{
    UNUSED(opts);

    Context *ctx = context_new(global);
    ctx->native_handler = consume_mailbox;
    ctx->platform_data = NULL;
    return ctx;
}

REGISTER_PORT_DRIVER(network, network_driver_init, network_driver_destroy, network_driver_create_port)

#endif
