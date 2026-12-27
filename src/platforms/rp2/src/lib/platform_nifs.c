/*
 * This file is part of AtomVM.
 *
 * Copyright 2022 Paul Guyot <pguyot@kallisys.net>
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

#include "nifs.h"

#ifdef AVM_RP2_ADC
#include "memory.h"
#endif
#include "platform_defaultatoms.h"
#include "platform_nifs.h"
#include "rp2_sys.h"

// Pico SDK
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"

#ifdef AVM_RP2_ADC
#include <hardware/adc.h>
#include <pico/mutex.h>
#endif
#if PICO_RP2040
#include <hardware/rtc.h>
#endif
#include <sys/time.h>

#ifdef LIB_PICO_CYW43_ARCH
#include <pico/cyw43_arch.h>
#endif

#pragma GCC diagnostic pop

#include "gpiodriver.h"

// #define ENABLE_TRACE
#include "trace.h"

#define VALIDATE_VALUE(value, verify_function) \
    if (UNLIKELY(!verify_function((value)))) { \
        argv[0] = ERROR_ATOM;                  \
        argv[1] = BADARG_ATOM;                 \
        return term_invalid_term();            \
    }

static term nif_atomvm_platform(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);

    return PICO_ATOM;
}

#ifdef AVM_RP2_ADC
auto_init_mutex(adc_lock);

static uint16_t adc_sample(uint channel)
{
    static bool initialized;
    mutex_enter_blocking(&adc_lock);
    if (!initialized) {
        adc_init();
        initialized = true;
    }
    uint16_t raw;
    if (channel == ADC_TEMPERATURE_CHANNEL_NUM) {
        adc_set_temp_sensor_enabled(true);
        adc_select_input(channel);
        busy_wait_us_32(10);
        raw = adc_read();
        adc_set_temp_sensor_enabled(false);
    } else {
        uint pin = ADC_BASE_PIN + channel;
#if CYW43_USES_VSYS_PIN && defined(LIB_PICO_CYW43_ARCH)
        // The wireless SPI clock shares VSYS, including direct GPIO reads.
        bool shared = pin == PICO_VSYS_PIN && cyw43_arch_async_context() != NULL;
        if (shared) {
            cyw43_thread_enter();
        }
#endif
        uint32_t ctrl = io_bank0_hw->io[pin].ctrl;
        uint32_t pad = pads_bank0_hw->io[pin];
        adc_gpio_init(pin);
        adc_select_input(channel);
#ifdef PICO_VSYS_PIN
        if (pin == PICO_VSYS_PIN) {
            // Let the high-impedance divider settle after releasing the pin.
            busy_wait_us_32(50);
        }
#endif
        raw = adc_read();
        pads_bank0_hw->io[pin] = pad;
        io_bank0_hw->io[pin].ctrl = ctrl;
#if CYW43_USES_VSYS_PIN && defined(LIB_PICO_CYW43_ARCH)
        if (shared) {
            cyw43_thread_exit();
        }
#endif
    }
    mutex_exit(&adc_lock);
    return raw;
}

static term nif_pico_adc_read(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    if (!term_is_integer(argv[0]) || (uint) term_to_int(argv[0]) - ADC_BASE_PIN >= ADC_TEMPERATURE_CHANNEL_NUM) {
        RAISE_ERROR(BADARG_ATOM);
    }
    return term_from_int(adc_sample(term_to_int(argv[0]) - ADC_BASE_PIN));
}

static term nif_pico_adc_temperature(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(argv);
    if (memory_ensure_free_opt(ctx, FLOAT_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    avm_float_t volts = adc_sample(ADC_TEMPERATURE_CHANNEL_NUM) * (3.3f / 4096);
    return term_from_float(27.0f - (volts - 0.706f) / 0.001721f, &ctx->heap);
}

static term nif_pico_adc_vsys(Context *ctx, int argc, term argv[])
{
    UNUSED(ctx);
    UNUSED(argc);
    UNUSED(argv);
#if defined(PICO_VSYS_PIN) && PICO_VSYS_PIN >= ADC_BASE_PIN && PICO_VSYS_PIN < ADC_BASE_PIN + ADC_TEMPERATURE_CHANNEL_NUM
    return term_from_int((adc_sample(PICO_VSYS_PIN - ADC_BASE_PIN) * 9900 + 2048) / 4096);
#else
    return UNDEFINED_ATOM;
#endif
}
#endif

#if PICO_RP2040
static term nif_pico_rtc_set_datetime(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(ctx);

    term datetime_tuple = argv[0];
    VALIDATE_VALUE(datetime_tuple, term_is_tuple);
    if (UNLIKELY(term_get_tuple_arity(datetime_tuple) != 2)) {
        argv[0] = ERROR_ATOM;
        argv[1] = BADARG_ATOM;
        return term_invalid_term();
    }
    term date_tuple = term_get_tuple_element(datetime_tuple, 0);
    VALIDATE_VALUE(date_tuple, term_is_tuple);
    if (UNLIKELY(term_get_tuple_arity(date_tuple) != 3)) {
        argv[0] = ERROR_ATOM;
        argv[1] = BADARG_ATOM;
        return term_invalid_term();
    }
    term time_tuple = term_get_tuple_element(datetime_tuple, 1);
    VALIDATE_VALUE(time_tuple, term_is_tuple);
    if (UNLIKELY(term_get_tuple_arity(time_tuple) != 3)) {
        argv[0] = ERROR_ATOM;
        argv[1] = BADARG_ATOM;
        return term_invalid_term();
    }
    term year = term_get_tuple_element(date_tuple, 0);
    VALIDATE_VALUE(year, term_is_integer);
    term month = term_get_tuple_element(date_tuple, 1);
    VALIDATE_VALUE(month, term_is_integer);
    term day = term_get_tuple_element(date_tuple, 2);
    VALIDATE_VALUE(day, term_is_integer);
    term hour = term_get_tuple_element(time_tuple, 0);
    VALIDATE_VALUE(hour, term_is_integer);
    term min = term_get_tuple_element(time_tuple, 1);
    VALIDATE_VALUE(min, term_is_integer);
    term sec = term_get_tuple_element(time_tuple, 2);
    VALIDATE_VALUE(sec, term_is_integer);

    datetime_t pico_datetime;
    pico_datetime.year = term_to_int(year);
    pico_datetime.month = term_to_int(month);
    pico_datetime.day = term_to_int(day);
    pico_datetime.dotw = 0;
    pico_datetime.hour = term_to_int(hour);
    pico_datetime.min = term_to_int(min);
    pico_datetime.sec = term_to_int(sec);

    if (UNLIKELY(!rtc_running())) {
        rtc_init();
    }
    if (UNLIKELY(!rtc_set_datetime(&pico_datetime))) {
        printf("rtc_set_datetime failed\n");
        argv[0] = ERROR_ATOM;
        argv[1] = BADARG_ATOM;
        return term_invalid_term();
    }
    // Wait until RTC is done
    sleep_us(64);

    // Update epoch_time_us_since_boot
    rtc_get_datetime(&pico_datetime);
    struct tm c11_time;
    memset(&c11_time, 0, sizeof(c11_time));
    c11_time.tm_sec = pico_datetime.sec;
    c11_time.tm_min = pico_datetime.min;
    c11_time.tm_hour = pico_datetime.hour;
    c11_time.tm_mday = pico_datetime.day;
    c11_time.tm_mon = pico_datetime.month - 1;
    c11_time.tm_year = pico_datetime.year - 1900;
    c11_time.tm_wday = pico_datetime.dotw;

    struct timeval tv;
    tv.tv_sec = mktime(&c11_time);
    tv.tv_usec = 0;
    settimeofday(&tv, NULL);

    return OK_ATOM;
}
#endif

#ifdef LIB_PICO_CYW43_ARCH
static term nif_pico_wifi_power_management(Context *ctx, int argc, term argv[])
{
    term none = globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "none"));
    term aggressive = globalcontext_make_atom(ctx->global, ATOM_STR("\xA", "aggressive"));
    term performance = globalcontext_make_atom(ctx->global, ATOM_STR("\xB", "performance"));
    uint32_t pm = 0;
    if (argc) {
        if (argv[0] == none) {
            pm = CYW43_NONE_PM;
        } else if (argv[0] == aggressive) {
            pm = CYW43_AGGRESSIVE_PM;
        } else if (argv[0] == performance) {
            pm = CYW43_PERFORMANCE_PM;
        } else {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    if (!cyw43_arch_async_context()) {
        return ERROR_ATOM;
    }
    cyw43_thread_enter();
    int result = -1;
    if (cyw43_state.itf_state & (1 << CYW43_ITF_STA)) {
        // cyw43_wifi_get_pm masks ioctl timeouts as mode zero. Request just
        // WLC_GET_PM (85), encoded with the low bit clear for a read.
        const uint32_t get_pm = 85u << 1;
        result = argc ? cyw43_wifi_pm(&cyw43_state, pm) : cyw43_ioctl(&cyw43_state, get_pm, sizeof(pm), (uint8_t *) &pm, CYW43_ITF_STA);
    }
    cyw43_thread_exit();
    if (result != 0) {
        return ERROR_ATOM;
    }
    if (argc) {
        return OK_ATOM;
    }
    switch (pm) {
        case CYW43_NO_POWERSAVE_MODE:
            return none;
        case CYW43_PM1_POWERSAVE_MODE:
            return aggressive;
        case CYW43_PM2_POWERSAVE_MODE:
            return performance;
        default:
            return ERROR_ATOM;
    }
}

static term nif_pico_cyw43_arch_gpio_get(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(ctx);
    VALIDATE_VALUE(argv[0], term_is_integer);
    bool val = cyw43_arch_gpio_get(term_to_int(argv[0]));
    return term_from_int(val);
}

static term nif_pico_cyw43_arch_gpio_put(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    UNUSED(ctx);
    VALIDATE_VALUE(argv[0], term_is_integer);
    VALIDATE_VALUE(argv[1], term_is_integer);
    cyw43_arch_gpio_put(term_to_int(argv[0]), term_to_int(argv[1]));
    return OK_ATOM;
}
#endif

static const struct Nif atomvm_platform_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_atomvm_platform
};
#if PICO_RP2040
static const struct Nif pico_rtc_set_datetime_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_pico_rtc_set_datetime
};
#endif
#ifdef LIB_PICO_CYW43_ARCH
static const struct Nif pico_cyw43_arch_gpio_get_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_pico_cyw43_arch_gpio_get
};
static const struct Nif pico_cyw43_arch_gpio_put_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_pico_cyw43_arch_gpio_put
};
#endif

const struct Nif *platform_nifs_get_nif(const char *nifname)
{
    if (strcmp("atomvm:platform/0", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &atomvm_platform_nif;
    }
#ifdef AVM_RP2_ADC
    static const struct Nif read = { .base.type = NIFFunctionType, .nif_ptr = nif_pico_adc_read };
    static const struct Nif temperature = { .base.type = NIFFunctionType, .nif_ptr = nif_pico_adc_temperature };
    static const struct Nif vsys = { .base.type = NIFFunctionType, .nif_ptr = nif_pico_adc_vsys };
    if (strcmp("pico:adc_read/1", nifname) == 0) {
        return &read;
    }
    if (strcmp("pico:adc_temperature/0", nifname) == 0) {
        return &temperature;
    }
    if (strcmp("pico:adc_vsys/0", nifname) == 0) {
        return &vsys;
    }
#endif
#if PICO_RP2040
    if (strcmp("pico:rtc_set_datetime/1", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &pico_rtc_set_datetime_nif;
    }
#endif
#ifdef LIB_PICO_CYW43_ARCH
    static const struct Nif pm = { .base.type = NIFFunctionType, .nif_ptr = nif_pico_wifi_power_management };
    if (strcmp("pico:wifi_set_power_management/1", nifname) == 0 || strcmp("pico:wifi_get_power_management/0", nifname) == 0) {
        return &pm;
    }
    if (strcmp("pico:cyw43_arch_gpio_get/1", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &pico_cyw43_arch_gpio_get_nif;
    }
    if (strcmp("pico:cyw43_arch_gpio_put/2", nifname) == 0) {
        TRACE("Resolved platform nif %s ...\n", nifname);
        return &pico_cyw43_arch_gpio_put_nif;
    }
#endif
    return nif_collection_resolve_nif(nifname);
}
