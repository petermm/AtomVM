# STM32F407 Discovery external SDIO and Ethernet

The STM32F407VGT6 has SDIO and an Ethernet MAC. The Discovery board needs
external hardware for both. These drivers use the fixed wiring below and are
off by default. They have been tested with ESP Online Tester, not on hardware.

## Download a build

Pushes to `feature/stm32f407-discovery` run **STM32F407 Discovery** in GitHub
Actions. Open a successful run and download `AtomVM-stm32f407-discovery-<commit>`
under **Artifacts**. Extract the ZIP and run `sha256sum -c SHA256SUMS` there.
Use `AtomVM-stm32f407vgt6.bin` at flash offset 0 and **one** application at
`0x80000`. Start with `MultiBlink.avm` for the onboard LEDs. The `discovery_*`
applications are probes, not general demos. The other AVMs are libraries for
packing applications, and the ELF contains debug symbols. CI checks partition
sizes but does not run the accessory probes.

## Build

With the normal AtomVM host and STM32 build prerequisites installed, run
from the AtomVM root. Use lwIP 2.2.1 (`STABLE-2_2_1_RELEASE`, commit
`77dcd25a72509eb83f72b033d219b1d40cd8eb95`) and set `LWIP_DIR` to its absolute
source path. Include lwIP's `COPYING` notice when distributing the firmware.

```sh
cmake -S . -B build/host -G Ninja -DAVM_DISABLE_JIT=ON
cmake --build build/host --target discovery_io discovery_sockets
cmake -S src/platforms/stm32 -B build/f407 -G Ninja \
  -DCMAKE_TOOLCHAIN_FILE=cmake/arm-toolchain.cmake -DDEVICE=stm32f407vgt6 \
  -DAVM_DISABLE_JIT=ON -DAVM_STM32_DISCOVERY=ON -DLWIP_DIR="$LWIP_DIR"
cmake --build build/f407
```

On GCC 15, add `-DCMAKE_C_FLAGS=-Wno-error=array-bounds` to the firmware
configure command if the existing platform code trips this warning.
Load `build/f407/AtomVM-stm32f407vgt6.bin` at flash offset 0 and a standalone
AVM at offset `0x80000`. The test AVMs are in
`build/host/src/platforms/stm32/tests/test_erl_sources/`. Use
`build/host/libs/avm_stm32/src/avm_stm32.avm` when packing your own application.

## SDHC

Use PC8–PC11 for DAT0–3, PC12 for CLK, PD2 for CMD and PB15 for active-high
card detect. Check for conflicts with the onboard audio circuit. Call
`stm32_sd:init/0` after insertion, then `stm32_sd:read_block/1` or
`stm32_sd:write_block/2` with zero-based sector numbers and 512-byte blocks.
There is no filesystem. **Only run `discovery_io` with a disposable 64 MiB
card image.** It overwrites sector 7 before restoring it and expects a raw
Ethernet test peer to bring up the link and reply to EtherType `0x88b5`.

## Ethernet

Use a DP83848 at PHY address 1 with a 50 MHz reference on PA1. Connect MDIO
to PA2, MDC to PC1, CRS_DV to PA7, RXD0/1 to PC4/5, TX_EN to PB11 and TXD0/1
to PB12/13. PA7 is shared with the accelerometer. The driver forces 100 Mb/s
full duplex. The MAC and IPv4 settings are fixed for the simulator; don't put
multiple copies on the same network.

* Raw frames: call `stm32_eth:init/0`, wait for `stm32_eth:link/0` to return
  `true`, then use `stm32_eth:send/1` and `stm32_eth:recv/0` without the FCS.
* IPv4: call `stm32_eth:start/0` instead, then wait for link. This reserves
  the interface until reset. The address is `10.0.2.15/24`, gateway `10.0.2.2`,
  DNS `10.0.2.3`. Use `[binary, {active, false}, {inet_backend, socket}]`
  with `gen_tcp` and `gen_udp`. Close sockets promptly. IP fragmentation is
  disabled, so the maximum UDP payload is 1472 bytes.

`discovery_sockets` checks the UDP payload boundary, receive timeout, TCP
data sent before accept, and peer close via loopback. It requires a connected
PHY but no external network. The driver polls lwIP from the VM scheduler;
it must never run its socket callbacks in an interrupt handler.
