/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include "context.h"
#include "defaultatoms.h"
#include "gpiodriver.h"
#include "nifs.h"
#include "rp2_sys.h"

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
#include <hardware/clocks.h>
#include <hardware/gpio.h>
#include <hardware/pwm.h>
#include <pico/mutex.h>
#pragma GCC diagnostic pop

// Both channels share the divider and wrap. Several GPIOs alias each channel.
struct PWMSlice
{
    uint frequency;
    uint16_t period;
    uint8_t pin_plus_one[2];
    uint8_t duty[2];
    uint8_t count_pin_plus_one;
};

static struct PWMSlice slices[NUM_PWM_SLICES];
auto_init_mutex(pwm_lock);

static void stop_channel(uint slice, uint channel)
{
    struct PWMSlice *s = &slices[slice];
    rp2_gpio_close(1ull << (s->pin_plus_one[channel] - 1));
    s->pin_plus_one[channel] = 0;
    if (!s->pin_plus_one[channel ^ 1]) {
        pwm_set_enabled(slice, false);
        s->frequency = 0;
    }
}

static void stop_counter(uint slice)
{
    uint pin = slices[slice].count_pin_plus_one - 1;
    pwm_set_enabled(slice, false);
    rp2_gpio_close(1ull << pin);
    slices[slice].count_pin_plus_one = 0;
}

static void pwm_destroy(GlobalContext *global)
{
    UNUSED(global);
    for (uint i = 0; i < NUM_PWM_SLICES; i++) {
        if (slices[i].count_pin_plus_one) {
            stop_counter(i);
        }
        for (uint ch = 0; ch < 2; ch++) {
            if (slices[i].pin_plus_one[ch]) {
                stop_channel(i, ch);
            }
        }
    }
}

static term pwm_output(Context *ctx, int argc, term argv[], bool change_frequency)
{
    if (!term_is_integer(argv[0]) || (uint) term_to_int(argv[0]) >= NUM_BANK0_GPIOS) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint pin = term_to_int(argv[0]);
    uint slice = pwm_gpio_to_slice_num(pin);
    uint channel = pwm_gpio_to_channel(pin);
    struct PWMSlice *s = &slices[slice];
    uint duty = 0;
    if (argc >= 2 && !change_frequency) {
        if (!term_is_integer(argv[argc - 1]) || (uint) term_to_int(argv[argc - 1]) > 100) {
            RAISE_ERROR(BADARG_ATOM);
        }
        duty = term_to_int(argv[argc - 1]);
    }

    if (argc == 3 || change_frequency) {
        if (!term_is_integer(argv[1]) || term_to_int(argv[1]) <= 0) {
            RAISE_ERROR(BADARG_ATOM);
        }
        uint frequency = term_to_int(argv[1]);
        // Use the smallest 8.4 divider that fits a period in the compare
        // register, including the 100% setting (compare = wrap + 1).
        uint64_t clock16 = (uint64_t) clock_get_hz(clk_sys) * 16;
        uint64_t limit = (uint64_t) frequency * UINT16_MAX;
        uint divider = MAX(16u, (uint) ((clock16 + limit - 1) / limit));
        if (divider > 4095 || frequency > clock16 / 32) {
            RAISE_ERROR(BADARG_ATOM);
        }
        uint64_t rate = (uint64_t) divider * frequency;
        mutex_enter_blocking(&pwm_lock);
        if (change_frequency) {
            if (s->pin_plus_one[channel] != pin + 1 || (s->pin_plus_one[channel ^ 1] && s->frequency != frequency)) {
                mutex_exit(&pwm_lock);
                return ERROR_ATOM;
            }
            if (s->frequency == frequency) {
                mutex_exit(&pwm_lock);
                return OK_ATOM;
            }
            duty = s->duty[channel];
        } else if (s->count_pin_plus_one || s->pin_plus_one[channel] || (s->frequency && s->frequency != frequency) || !rp2_gpio_claim(1ull << pin)) {
            mutex_exit(&pwm_lock);
            return ERROR_ATOM;
        }
        if (!s->frequency || change_frequency) {
            s->frequency = frequency;
            s->period = (clock16 + rate / 2) / rate;
            pwm_config config = pwm_get_default_config();
            pwm_config_set_clkdiv_int_frac4(&config, divider >> 4, divider & 15);
            pwm_config_set_wrap(&config, s->period - 1);
            pwm_init(slice, &config, false);
        }
        s->pin_plus_one[channel] = pin + 1;
    } else {
        mutex_enter_blocking(&pwm_lock);
        if (s->pin_plus_one[channel] != pin + 1) {
            mutex_exit(&pwm_lock);
            return ERROR_ATOM;
        }
    }
    if (argc == 1) {
        stop_channel(slice, channel);
    } else {
        s->duty[channel] = duty;
        pwm_set_chan_level(slice, channel, (s->period * duty + 50) / 100);
        if (argc == 3) {
            gpio_set_function(pin, GPIO_FUNC_PWM);
        }
        if (argc == 3 || change_frequency) {
            pwm_set_enabled(slice, true);
        }
    }
    mutex_exit(&pwm_lock);
    return OK_ATOM;
}

static term nif_pwm(Context *ctx, int argc, term argv[])
{
    return pwm_output(ctx, argc, argv, false);
}

static term nif_pwm_set_frequency(Context *ctx, int argc, term argv[])
{
    return pwm_output(ctx, argc, argv, true);
}

enum CountOperation
{
    CountStart,
    CountRead,
    CountStop
};

static term pwm_count(Context *ctx, term arg, enum CountOperation op)
{
    if (!term_is_integer(arg) || (uint) term_to_int(arg) >= NUM_BANK0_GPIOS || pwm_gpio_to_channel(term_to_int(arg)) != PWM_CHAN_B) {
        RAISE_ERROR(BADARG_ATOM);
    }
    uint pin = term_to_int(arg);
    uint slice = pwm_gpio_to_slice_num(pin);
    struct PWMSlice *s = &slices[slice];
    term result = OK_ATOM;
    mutex_enter_blocking(&pwm_lock);
    if (op == CountStart) {
        if (s->frequency || s->count_pin_plus_one || !rp2_gpio_claim(UINT64_C(1) << pin)) {
            mutex_exit(&pwm_lock);
            return ERROR_ATOM;
        }
        // The default divider is 1 and TOP is 0xffff. Configure B as an
        // input before connecting the pin, and enable counting last.
        pwm_config config = pwm_get_default_config();
        pwm_config_set_clkdiv_mode(&config, PWM_DIV_B_RISING);
        pwm_init(slice, &config, false);
        gpio_set_function(pin, GPIO_FUNC_PWM);
        pwm_set_enabled(slice, true);
        s->count_pin_plus_one = pin + 1;
    } else if (s->count_pin_plus_one != pin + 1) {
        result = ERROR_ATOM;
    } else if (op == CountRead) {
        result = term_from_int(pwm_get_counter(slice));
    } else {
        stop_counter(slice);
    }
    mutex_exit(&pwm_lock);
    return result;
}

static term nif_pwm_count_start(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return pwm_count(ctx, argv[0], CountStart);
}

static term nif_pwm_count_read(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return pwm_count(ctx, argv[0], CountRead);
}

static term nif_pwm_count_stop(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    return pwm_count(ctx, argv[0], CountStop);
}

static const struct Nif *pwm_get_nif(const char *name)
{
    static const struct Nif pwm = { .base.type = NIFFunctionType, .nif_ptr = nif_pwm };
    static const struct Nif frequency = { .base.type = NIFFunctionType, .nif_ptr = nif_pwm_set_frequency };
    static const struct Nif count_start = { .base.type = NIFFunctionType, .nif_ptr = nif_pwm_count_start };
    static const struct Nif count_read = { .base.type = NIFFunctionType, .nif_ptr = nif_pwm_count_read };
    static const struct Nif count_stop = { .base.type = NIFFunctionType, .nif_ptr = nif_pwm_count_stop };
    if (strcmp(name, "pico:pwm_start/3") == 0 || strcmp(name, "pico:pwm_set_duty/2") == 0 || strcmp(name, "pico:pwm_stop/1") == 0) {
        return &pwm;
    }
    if (strcmp(name, "pico:pwm_set_frequency/2") == 0) {
        return &frequency;
    }
    if (strcmp(name, "pico:pwm_count_start/1") == 0) {
        return &count_start;
    }
    if (strcmp(name, "pico:pwm_count_read/1") == 0) {
        return &count_read;
    }
    if (strcmp(name, "pico:pwm_count_stop/1") == 0) {
        return &count_stop;
    }
    return NULL;
}

REGISTER_NIF_COLLECTION(pwm, NULL, pwm_destroy, pwm_get_nif)
