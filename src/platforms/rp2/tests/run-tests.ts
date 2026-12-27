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

import * as fs from "fs";
import { Simulator, ConsoleLogger, FIFO, GPIOPinState, LogLevel } from "rp2040js";

import { decodeBlock } from "uf2";
import fetch from "sync-fetch";

const FLASH_START_ADDRESS = 0x10000000;

function loadBootrom(rp2040: RP2040) {
  const ROM_ELF_URL =
    "https://github.com/raspberrypi/pico-bootrom/releases/download/b1/b1.elf";
  const response = fetch(ROM_ELF_URL);
  if (!response.ok) {
    throw new Error(`Error fetching bootrom: ${response.statusText}`);
  }
  // Skip ELF header and only keep 16 KB
  const body = response.arrayBuffer();
  const bootrom: Uint32Array = new Uint32Array(body.slice(0x10000, 0x14000));
  rp2040.loadBootrom(bootrom);
}

function loadUF2(filename: string, rp2040: RP2040) {
  const file = fs.openSync(filename, "r");
  const buffer = new Uint8Array(512);
  while (fs.readSync(file, buffer) === buffer.length) {
    const block = decodeBlock(buffer);
    const { flashAddress, payload } = block;
    rp2040.flash.set(payload, flashAddress - FLASH_START_ADDRESS);
  }
  fs.closeSync(file);
}

function loadAvm(filename: string, rp2040: RP2040) {
  const file = fs.openSync(filename, "r");
  const buffer = new Uint8Array(512);
  let addr = 0x100a0000;
  while (fs.readSync(file, buffer) > 0) {
    rp2040.flash.set(buffer, addr - FLASH_START_ADDRESS);
    addr += buffer.length;
  }
  fs.closeSync(file);
}


const simulator = new Simulator();
const mcu = simulator.rp2040;
loadBootrom(mcu);

for (let arg of process.argv.slice(2)) {
  if (arg.endsWith(".uf2")) {
    loadUF2(arg, mcu);
  } else if (arg.endsWith(".avm")) {
    loadAvm(arg, mcu);
  } else {
    console.error(`Unknown argument ${arg}`);
    console.error(
      `Syntax: ${process.argv[0]} ${process.argv[1]} [file.uf2 [file2.uf2 ...]]`,
    );
  }
}

mcu.logger = new ConsoleLogger(LogLevel.Error);

// rp2040js leaves input levels to the board model. With no external devices,
// a pad follows its output driver or, when released, its internal pull.
for (const pin of mcu.gpio) {
  pin.addListener((state) => {
    if (state === GPIOPinState.High || state === GPIOPinState.InputPullUp) {
      pin.setInputValue(true);
    } else if (state === GPIOPinState.Low || state === GPIOPinState.InputPullDown) {
      pin.setInputValue(false);
    }
  });
}

// rp2040js normally executes 1000 PIO instructions per host timer tick.
// Step enabled machines on the same simulated clock as DMA and the CPU.
for (const pio of mcu.pio) {
  const alarms = pio.machines.map((sm) => {
    // The SDK flushes both FIFOs by toggling FJOIN. rp2040js 1.3.3
    // stores SHIFTCTRL but otherwise leaves stale data and DREQ behind.
    const write = sm.writeUint32.bind(sm);
    sm.writeUint32 = (offset, value) => {
      const old = sm.shiftCtrl;
      write(offset, value);
      // Forced SET instructions also drive pins while the machine is disabled.
      // Publish them before the first clocked instruction can undo the change.
      pio.checkChangedPins();
      if ((old ^ sm.shiftCtrl) & 0xc0000000) {
        sm.txFIFO.reset();
        // FJOIN_RX doubles the receive depth. rp2040js fixes it at four.
        Object.assign(sm, { rxFIFO: new FIFO(sm.shiftCtrl & 0x80000000 ? 8 : 4) });
        mcu.dma.setDREQ(sm.dreqTx);
        mcu.dma.clearDREQ(sm.dreqRx);
      }
    };
    const tick = simulator.clock.createAlarm(() => {
      if (pio.stopped) return;
      const before = sm.cycles;
      if (sm.enabled) {
        sm.step();
        pio.checkChangedPins();
      }
      const divider = (sm.clockDivInt || 65536) + sm.clockDivFrac / 256;
      tick.schedule((Math.max(1, sm.cycles - before) * divider * 1e9) / mcu.clkSys);
    });
    return tick;
  });
  pio.run = () => alarms.forEach((alarm) => alarm.schedule(0));
}

// Instantaneous SPI shifts let TX DMA fill and overrun the RX FIFO before
// RX DMA gets a turn. Clock each frame at the configured wire speed.
for (const spi of mcu.spi) {
  const shift = simulator.clock.createAlarm(() => spi.completeTransmit(0));
  spi.onTransmit = () => {
    shift.schedule(Math.ceil((spi.dataBits * 1e9) / spi.clockFrequency));
  };
}

let currentLine = "";
mcu.uart[0].onByte = (value) => {
  process.stdout.write(new Uint8Array([value]));

  const char = String.fromCharCode(value);
  if (char === "\n") {
    if (currentLine === "OK" || currentLine === "OK\r") {
      process.exit(0);
    } else if (
      currentLine === "FAIL" ||
      currentLine === "FAIL\r" ||
      currentLine === "*** PANIC ***" ||
      currentLine === "*** PANIC ***\r"
    ) {
      process.exit(1);
    }
    currentLine = "";
  } else {
    currentLine += char;
  }
};

simulator.rp2040.core.PC = 0x10000000;
simulator.execute();
