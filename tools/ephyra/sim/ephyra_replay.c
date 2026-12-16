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

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

extern const uint8_t ephyra_target_corpus[];
extern const size_t ephyra_target_corpus_len;
int ephyra_replay_corpus(const uint8_t *corpus, size_t corpus_len);

static void ephyra_run_once(void)
{
    int failed = ephyra_replay_corpus(ephyra_target_corpus, ephyra_target_corpus_len);
    printf("EPHYRA %s\n", failed == 0 ? "OK" : "FAIL");
    fflush(stdout);
#if !defined(ESP_PLATFORM)
    // rp2040js' run-tests.ts watches for a bare OK/FAIL line.
    printf("%s\n", failed == 0 ? "OK" : "FAIL");
    fflush(stdout);
#endif
}

#if defined(ESP_PLATFORM)
#include "freertos/FreeRTOS.h"
#include "freertos/task.h"

#define EPHYRA_TARGET_STACK_SIZE 24576

static volatile bool ephyra_replay_done;

static void ephyra_target_task(void *arg)
{
    (void) arg;
    ephyra_run_once();
    ephyra_replay_done = true;
    vTaskDelete(NULL);
}

void ephyra_run_target_corpus(void)
{
    ephyra_replay_done = false;
    if (xTaskCreatePinnedToCore(ephyra_target_task, "ephyra_replay", EPHYRA_TARGET_STACK_SIZE,
            NULL, 5, NULL, 0)
        != pdPASS) {
        printf("EPHYRA_RESULT FAIL task create\n");
        printf("EPHYRA FAIL\n");
        fflush(stdout);
        return;
    }
    while (!ephyra_replay_done) {
        vTaskDelay(1);
    }
}
#else
void ephyra_run_target_corpus(void)
{
    ephyra_run_once();
}
#endif
