<!--
 Copyright 2021-2022 Fred Dushin <fred@dushin.net>

 SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-->

# Build Instructions

This guide is intended for anyone interested in building the AtomVM virtual machine from source code.  You may be interested in building the AtomVM source code if you want to provide bug fixes or enhancements to the VM, or if you want to simply learn more about the platform.  In addition, some "downstream" drivers for specific devices may need to be built specifically for the target platform (e.g., ESP32), in which case building the VM from source code is required.

```{tip}
Many applications do not require building the AtomVM runtime from source code.  Instead, you can
[download pre-built VM images](https://github.com/atomvm/AtomVM/releases) for platforms such as
ESP32, and use Erlang and Elixir tooling to build and deploy your applications.
```

The AtomVM virtual machine itself, including the runtime code execution engine, as well as built-in functions and Nifs is implemented in C.  The core standard and AtomVM libraries are implemented in Erlang and Elixir.

The native C parts of AtomVM compile to machine code on MacOS, Linux, and FreeBSD platforms.  The C code also compiles to run on the ESP32 and STM32 platforms.  Typically, binaries for these platforms are created on a UNIX-like environment (MacOS or Linux, currently) using tool-chains provided by device vendors to cross-compile and target specific device architectures.

The Erlang and Elixir parts are compiled to BEAM byte-code using the Erlang (`erlc`) and Elixir compilers.  For information about specific versions of required software, see the [Release Notes](./release-notes.md).

This guide provides information about how to build AtomVM for the various supported platforms (Generic UNIX, ESP32, and STM32).

```{attention}
In order to build AtomVM AVM files for ESP32 and STM32 platforms, you will also need to build
AtomVM for the Generic UNIX platform of your choice.
```

## Downloading AtomVM

The AtomVM source code is available by cloning the AtomVM github repository:

```shell
$ git clone https://github.com/atomvm/AtomVM
```

```{seealso}
Downloading the AtomVM github repository requires the installation of the `git` program.  Consult
your local OS documentation for installation of the `git` package.
```

If you want to build a release version of AtomVM, simply checkout the desired release:

```shell
$ git checkout v0.6.0-alpha.2
```

```{tip}
You may need to refresh the tags if you have already cloned the repository and you want to build a
more recent release version.

    $ git pull --tags --rebase

The use of `--rebase` is necessary if you are in a working branch and have made commits, otherwise
it is optional.
```

To return to the current `master` branch use `git switch master`.

## Source code organization

Source code is organized as follows:

* `src`  Contains the core AtomVM virtual machine source code;
* `lib`  Contains the Erlang and Elixir core library source code;
* `tools` Contains build support tooling;
* `examples` Contains sample programs for demonstration purposes;
* `tests` Contains test code run as part of test qualification;
* `doc` Contains documentation source code and content.

The `src` directory is broken up into the core platform-independent AtomVM library (`libAtomVM`), and platform-dependent code for each of the supported platforms  (Generic UNIX, ESP32, and STM32).

## External dependencies

### `packbeam`

AtomVM depends on `packbeam`. It is used to pack beams as well as assets into AtomVM pack format, `.avm`. `packbeam` source code is downloaded automatically by `rebar3` from `hex` mirrors, and it is then escriptized.

It is possible to use a local copy of `packbeam` source code by setting `PACKBEAM_PATH` variable to a path to a source checkout of [`atomvm_packbeam`](https://github.com/atomvm/atomvm_packbeam) when invoking CMake.

### `uf2tool`

AtomVM depends on `uf2tool`. It is used to pack both native and Erlang/Elixir/Gleam code for RP2. `uf2tool` source code is downloaded automatically by `rebar3` from `hex` mirrors.

It is possible to use a local copy of `uf2tool` source code by setting `UF2TOOL_PATH` variable to a path to a source checkout of [`uf2tool`](https://github.com/pguyot/uf2tool) when invoking CMake.

## Opcodes for legacy compiler options

The `AVM_MINIMAL_OPCODES` CMake option reduces the size of the VM by leaving out the opcodes that
only the `no_bs_create_bin`, `no_bs_match` and `no_ssa_opt_bs_ensure` Erlang compiler options
emit. BEAM files compiled with the default compiler options never use them, and neither the Elixir
nor the Gleam compiler passes those options.

It is enabled by default on ESP32, STM32 and RP2, and disabled on generic UNIX and emscripten. To
run modules compiled with those options on a microcontroller, disable it, for example with
`idf.py -DAVM_MINIMAL_OPCODES=OFF build` on ESP32 or `cmake -DAVM_MINIMAL_OPCODES=OFF ..` on STM32
and RP2.

```{warning}
Modules that use the left out opcodes are loaded, but the VM aborts with "Undecoded opcode" when
it executes one of them.
```

## Platform Specific Build Instructions

* [Generic UNIX](#building-for-generic-unix)
* [ESP32](#building-for-esp32)
* [STM32](#building-for-stm32)
* [RP2](#building-for-rp2) (including Pico boards)
* [WASM](#building-for-emscripten) (NodeJS or web)

## Building for Generic UNIX

The following instructions apply to unix-like environments, including Linux, FreeBSD, DragonFly and MacOS.

```{hint}
The Generic UNIX is useful for running and testing simple AtomVM programs.  Not all of the AtomVM
APIs, specifically, APIs that are dependent on various device integration, are supported on this
platform.
```

### Generic UNIX Build Requirements

The following software is required in order to build AtomVM in generic UNIX systems:

* `gcc` or `llvm` tool chains
* `cmake`
* `make`
* `gperf`
* `zlib`
* `Mbed TLS`
* Erlang/OTP compiler (`erlc`)
* Elixir compiler

Consult [Release Notes](./release-notes.md) for currently supported versions of required software.

Consult your local OS documentation for instructions about how to install these components.

### Generic UNIX Build Instructions

The AtomVM build for generic UNIX systems makes use of the `cmake` tool for generating `make` files from the top level AtomVM directory.  With CMake, you generally create a separate directory for all output files (make files, generated object files, linked binaries, etc).  A common pattern is to create a local `build` directory, and then point `cmake` to the parent directory for the root of the source tree:

```shell
$ mkdir build
$ cd build
$ cmake ..
```

This command will create all of the required make files for creating the AtomVM binary, tooling, and core libraries.  You can create all of these object using the `make` command:

```shell
$ make -j 8
```

```{tip}
You may specify `-j <n>`, where `<n>` is the number of CPUs you would like to assign to run the
build in parallel.
```

Upon completion, the `AtomVM` executable can be found in the `build/src` directory.

The AtomVM core Erlang library can be found in the generated `libs/atomvmlib.avm` AVM file.

Use the `install` target to install the `atomvm` command and associated binary files.  On most UNIX systems, these artifacts will be installed in the `/usr/local` directory tree.

```{attention}
On some systems, you may need to run this target with `root` or `sudo` permissions.

    $ sudo make install

```

Once installed, you can use the `atomvm` command to execute an AtomVM application.  E.g.,

```shell
$ atomvm /path/to/myapp.avm
```

For users doing incremental development on the AtomVM virtual machine, you may want to run the `AtomVM` binary directly instead of installing the VM on your machine.  If you do, you will typically need to also specify the path to the AtomVM core Erlang library.  For example,

```shell
$ cd build
$ ./src/AtomVM /path/to/myapp.avm ./libs/atomvmlib.avm
```

#### Enabling TLS 1.3 on Generic UNIX

TLS protocol support depends on the Mbed TLS library used to build and run AtomVM.
For TLS 1.3 with `{verify, verify_none}`, use Mbed TLS 3.6.1 or later, built with
`MBEDTLS_SSL_PROTO_TLS1_3` enabled and its required dependencies. If your system's
Mbed TLS package does not enable TLS 1.3, rebuild or install a suitably configured
library before building AtomVM. There is no separate AtomVM CMake option to enable
TLS 1.3.

With older Mbed TLS versions, AtomVM limits connections using disabled or optional
certificate verification to TLS 1.2. See [TLS connections](./network-programming-guide.md#tls-connections)
for API limitations and security considerations.

#### Special Note for MacOS users

You may build an Apple Xcode project, for developing, testing, and debugging in the Xcode IDE, by specifying the Xcode generator.  For example, from the top level AtomVM directory:

```shell
$ mkdir xcode
$ cmake -G Xcode ..
...
$ open AtomVM.xcodeproj
```

The above commands will build and open an AtomVM project in the Xcode IDE.

### Running tests

There are currently two sets of suites of tests for AtomVM:

* Erlang tests (`erlang_tests`) A set of unit tests for basic Erlang functionality, exercising support BEAM opcodes, built-in functions (Bifs) and native functions (Nifs).
* Library tests, exercising functionality in the core Erlang and Elixir libraries.

To run the Erlang tests, run the `test-erlang` executable in the `tests` directory:

```shell
$ ./tests/test-erlang
```

This will run a suite of several score unit tests.  Check the status of the executable after running the tests.  A non-zero return value indicates a test failure.

To run the Library tests, run the corresponding AVM module in the `tests/libs` directory using the `AtomVM` executable.  For example:

```shell
$ ./src/AtomVM ./tests/libs/estdlib/test_estdlib.avm
```

This will run a suite of several unit tests for the specified library.  Check the status of the executable after running the tests.  A non-zero return value indicates a test failure.

Tests for the following libraries are supported:

* `estdlib`
* `eavmlib`
* `alisp`

## Building for ESP32

Building AtomVM for ESP32 must be done on either a Linux or MacOS build machine.

In order to build a complete AtomVM image for ESP32, you will also need to build AtomVM for the Generic UNIX platform (typically, the same build machine you are using to build AtomVM for ESP32). This is expected to
be done before building an ESP32 port, since the BEAM libraries packed into the esp32boot.avm (or
elixir_esp32boot.avm for Elixir-supported builds) are created at the same time as the atomvmlib.avm
libraries as part of the generic UNIX build.

### ESP32 Build Requirements

The following software is required in order to build AtomVM for the ESP32 platform:

* Espressif Xtensa tool chains
* [Espressif IDF SDK](https://www.espressif.com/en/products/sdks/esp-idf) (consult [Release Notes](./release-notes.md) for currently supported versions)
* `cmake`

Instructions for downloading and installing the Espressif IDF SDK and tool chains are outside of the scope of this document.  Please consult the [IDF SDKGetting Started](https://docs.espressif.com/projects/esp-idf/en/release-v5.5/esp32/get-started/index.html) guide for more information.

### ESP32 Build Instructions

To activate the ESP-IDF build environment change directories to the tree root of your local ESP-IDF:

```shell
$ cd <ESP-IDF-ROOT-DIR>
$ . ./export.sh
```

```{hint}
If you followed Espressif's installation guide the ESP-IDF directory is `${HOME}/esp/esp-idf`
```

Change directories to the `src/platforms/esp32` directory under the AtomVM source tree root:

```shell
$ cd <atomvm-source-tree-root>
$ cd src/platforms/esp32
```

Start by configuring the default build configuration of local `sdkconfig` for your target device:

```shell
$ idf.py set-target ${CHIP}
```

If you want to build a deployment with Elixir modules included you must first have a version of Elixir
installed that is compatible with your OTP version, and instead use the command:

```shell
idf.py -DATOMVM_ELIXIR_SUPPORT=on set-target ${CHIP}
```

```{tip}
For those familiar with esp-idf the build can be customized using `menuconfig`:

    $ idf.py set-target ${CHIP}
    $ idf.py menuconfig

This command will bring up a curses dialog box where you can make adjustments such as not including
AtomVM components that are not desired in a particular build. You can also change the behavior of a
crash in the VM to print the error and reboot, or halt after the error is printed. To configure an
Elixir supported build under the "Partition Table" setting select the Custom partitions CSV file and
set this to `partitions-elixir.csv`. Extreme caution should be used when changing any non AtomVM
settings. You can quit the program by typing `Q`. Save the changes, and the program will exit.
```

You can now build AtomVM using the build command:

```shell
$ idf.py build
```

This command, once completed, will create the Espressif bootloader, partition table, and AtomVM binary.  The last line of the output should read something like the following example:

```shell
Project build complete. To flash, run:
 idf.py flash
or
 idf.py -p PORT flash
or
 python -m esptool --chip esp32 -b 921600 --before default_reset --after hard_reset write_flash --flash_mode dio --flash_size 4MB --flash_freq 40m 0x1000 build/bootloader/bootloader.bin 0x8000 build/partition_table/partition-table.bin 0x10000 build/atomvm-esp32.bin 0x1d0000 ../../../build/libs/esp32boot/esp32boot.avm
or from the "/home/joe/AtomVM/src/platforms/esp32/build" directory
 python -m esptool --chip esp32 -b 921600 --before default_reset --after hard_reset write_flash "@flash_args"
```

```{important}
When using the `@flash_args` method be sure to execute from
<path-to-your-cloned-AtomVM>/src/platforms/esp32/build.
```

At this point, you can run `idf.py flash` and have a complete working image. In some development
scenarios it may be helpful to use `idf.py app-flash` (to only flash a new AtomVM binary to the
`factory` partition) to avoid re-flashing the entire image if no changes were made to the Erlang or
Elixir libraries, and the partition table has not been altered. If you have made changes to the
sdkconfig file (using `idf.py menuconfig` or by other means) it may be necessary to also update the
bootloader using `idf.py bootloader-flash`. As with most other `idf.py` commands these may be
combined (for example: `idf.py bootloader-flash app-flash`). For more information about these
partitions and the flash partitions layout see [Flash Layout](#flash-layout) below.

To build a single binary image file see [Building a Release Image](#building-a-release-image), below.

#### Enabling TLS 1.3 on ESP32

TLS 1.3 is opt-in; the normal AtomVM ESP32 build defaults are unchanged. Use an
ESP-IDF version whose bundled Mbed TLS is 3.6.1 or later for TLS 1.3 with
`{verify, verify_none}`.

For a fresh configuration, run the following from `src/platforms/esp32` in the
ESP-IDF build environment, replacing `${CHIP}` with your target:

```shell
$ idf.py -DSDKCONFIG_DEFAULTS="sdkconfig.defaults;sdkconfig.tls13" set-target ${CHIP}
$ idf.py build
```

The supplied `sdkconfig.tls13` overlay enables `CONFIG_MBEDTLS_SSL_PROTO_TLS1_3=y`
and sets `CONFIG_ESP_MAIN_TASK_STACK_SIZE=6144`. AtomVM also uses this stack size
for scheduler threads. TLS 1.3 overflowed the default stack in CI memory-check
builds; 6144 bytes was verified with ESP-IDF v5.5.5 on ESP32-S3. This is a tested
configuration, not a guarantee that this size is sufficient for every target or
application.

```{note}
Defaults files do not override values already saved in `sdkconfig`. For an existing
configuration, use `idf.py menuconfig` to enable TLS 1.3 under `Component config --->
mbedTLS` and increase the main task stack size under `Component config ---> ESP
System Settings`, then rebuild. Preserve any other application-specific settings.
```

Enabling TLS 1.3 permits negotiation with compatible servers; it does not require
every connection to use TLS 1.3. See [TLS connections](./network-programming-guide.md#tls-connections)
for API limitations and security considerations.

#### NVS Partition Provisioning

For streamlining deployment of images for an environment developers may pre-provision NVS partition
data. This is done by creating a file in the AtomVM/src/platforms/esp32 directory named
`nvs_partition.csv`, an example called `nvs_partition.csv-example` is provided in the same
directory. If this file exists it will be included by the mkimage.sh script in the build directory.
The partition is not included in the `idf.py flash` task so that settings made by applications can
be retained. To update changes or restore to the defaults defined in `nvs_partition.csv` delete the
generated `build/nvs.bin` file (if present) and execute the command `idf.py nvs-flash`.

This is a more detailed example, with explanations of the structure:

```{csv}
key,type,encoding,value
network,namespace,,
ssid,data,binary,"NETWORK_NAME"
psk,data,binary,"PASSWORD"
settings,namespace,,
feature0,data,binary,"1"
extra_feature,data,binary,"0"
token,file,binary,/path/to/file
```

Let's break this down line by line:

```csv
key,type,encoding,value
```
This is the header describing the columns. It is important that there is no whitespace at the end of each line
and none separating the commas (`,`) throughout this file.

```csv
network,namespace,,
```
The first entry should have a "key" name and have type "namespace". The namespaces are the same
used to look up the keys with
[esp:nvs_get_binary/2 (or /3)](./apidocs/erlang/eavmlib/esp.md#nvs_get_binary2). Note that the
`encoding` and `value` are empty.

```csv
ssid,data,binary,"NETWORK_NAME"
...
```
The keys must use encoding type `binary` as this is the only type currently supported by AtomVM.

```csv
settings,namespace,,
...
```
Multiple namespaces may be used for separation, followed by their keys.

```csv
token,file,binary,/path/to/file
```
External file contents may be included

The initial values flashed to the `nvs` partition may be changed by applications using
[esp:nvs_put_binary/3](./apidocs/erlang/eavmlib/esp.md#nvs_put_binary3). If you wish to make
changes to the partition data and re-flash without rebuilding and flashing the entire AtomVM build
you may delete the generated `build/nvs.bin` file and run `idf.py nvs-flash`, this will regenerate
and flash the `nvs` partition.

For more information about the format of this file see Espressif's
[documentation for the NVS generator file format](https://docs.espressif.com/projects/esp-idf/en/stable/esp32/api-reference/storage/nvs_partition_gen.html#csv-file-format).

### Running tests for ESP32

Tests for ESP32 are run on the desktop (or CI) using qemu.

Install or compile [Espressif's fork of qemu](https://github.com/espressif/esp-toolchain-docs/blob/main/qemu/README.md).
Espressif provides [binaries for Linux amd64](https://github.com/espressif/qemu/releases) and it's also bundled in [espressif/idf:5.1 docker image](https://hub.docker.com/r/espressif/idf).

Also install Espressif pytest's extensions for embedded testing with:

```shell
$ cd <ESP-IDF-ROOT-DIR>
$ . ./export.sh
$ pip install pytest==9.1.1 \
    pytest-embedded==2.9.3 \
    pytest-embedded-serial-esp==2.9.3 \
    pytest-embedded-idf==2.9.3 \
    pytest-embedded-qemu==2.9.3
```

Change directory to the `src/platforms/esp32/test` directory under the AtomVM source tree root:

```shell
$ cd <atomvm-source-tree-root>
$ cd src/platforms/esp32/test
```

Build tests using the build command:

```shell
$ idf.py build
```

```{note}
This eventually compiles host AtomVM to be able to build and pack erlang test modules.
```

Run tests using the command:

```shell
$ pytest --embedded-services=idf,qemu -s
```

ESP32 tests are erlang modules located in `src/platforms/esp32/test/main/test_erl_sources/` and executed from `src/platforms/esp32/test/main/test_main.c`.

### Performance and Power

AtomVM comes with conservative defaults for broad compatibility with different ESP32 boards, and a reasonable performance/power/longevity tradeoff.

You may want to change these settings to optimize for your specific application's performance and power needs.

Factors like heat dissipation should also be considered, and the effect on overall longevity of components.

#### CPU frequency

Use `idf.py menuconfig` in `src/platforms/esp32`
`Component config ---> ESP System Settings  ---> CPU frequency (160 MHz)  --->`

You can increase or decrease the CPU frequency, this is a tradeoff against power usage.
Eg. 160 MHz is the conservative default for the ESP32, but you can increase it to 240 MHz or decrease it to 80 MHz. The higher the frequency, the more power is consumed. The lower the frequency, the less power is consumed.

#### Flash mode and speed

Use `idf.py menuconfig` in `src/platforms/esp32`
`Serial flasher config  ---> Flash SPI mode (DIO)  --->`
You can change the mode of the SPI flash. QIO is the fastest mode, but not all flash chips support it.

`Serial flasher config  ---> Flash SPI speed (40 MHz)  --->`
You can change the speed of the SPI flash. The higher the speed, the faster the flash will be, at the cost of higher power usage, but not all flash chips support higher speeds.

See external docs: [ESP-IDF flash modes](https://docs.espressif.com/projects/esptool/en/latest/esp32/advanced-topics/spi-flash-modes.html)

#### PSRAM speed

Use `idf.py menuconfig` in `src/platforms/esp32`
`Component config ---> ESP PSRAM  ---> SPI RAM config  --->`

If your board has PSRAM and it's enabled, you can configure the SPI RAM settings here.
`Set RAM clock speed (40MHz clock speed)  --->`
You can increase or decrease the clock speed of the PSRAM.

```{warning}
You may have to increase "Flash SPI speed" (see above) before you can increase PSRAM speed.
```

The higher the speed, the faster the PSRAM will be, at the cost of higher power usage, but not all PSRAM chips support higher speeds.

#### Other Build settings

Various other build settings can be changed in `idf.py menuconfig` in `src/platforms/esp32`, that affect the performance and power usage of the ESP32.

Of note AtomVM releases are built with the `Optimize for performance (-O2)` compiler option:
Use `idf.py menuconfig` in `src/platforms/esp32`
`Compiler options ---> Optimization Level () --->`

See [CONFIG_COMPILER_OPTIMIZATION_PERF](https://docs.espressif.com/projects/esp-idf/en/latest/esp32/api-reference/kconfig-reference.html#config-compiler-optimization)

And all builds are built with the mbedTLS `Enable fixed-point multiplication optimisations` option:
Use `idf.py menuconfig` in `src/platforms/esp32`
`Component config ---> mbedTLS  ---> Enable fixed-point multiplication optimisations`

See [MBEDTLS_ECP_FIXED_POINT_OPTIM](https://docs.espressif.com/projects/esp-idf/en/latest/esp32/api-reference/kconfig-reference.html#config-mbedtls-ecp-fixed-point-optim)

Two builds of the same commit report the same version, even when their configuration (sdkconfig,
partition table) differs. To tell them apart, append a suffix to the version at configure time,
for example a hash of the configuration:

```shell
$ idf.py -DATOMVM_VERSION_SUFFIX=.cfg.1a2b3c4d build
```

The version, as seen in `erlang:system_info(atomvm_version)` and in the boot log, becomes
`0.7.0-beta.1+git.86a4175e.cfg.1a2b3c4d`. The same option works with `cmake` on the other platforms.

### Flash Layout

The AtomVM Flash memory is partitioned to include areas for the above binary artifacts created from the build, as well areas for runtime information used by the ESP32 and compiled Erlang/Elixir code.

The flash layout is roughly as follows (not to scale):

    +-----------------+  ------------- 0x0 | 0x1000 | 0x2000
    |                 |             ^
    |   boot loader   | 28KB        |
    |                 |             |
    +-----------------+             |
    | partition table | 3KB         |
    +-----------------+             |
    |                 |             |
    |       nvs       | 24KB        |
    |                 |             |
    +-----------------+             |
    |     PHY_INIT    | 4KB         |
    +-----------------+             | AtomVM
    |                 |             | binary
    |                 |             | image
    |     AtomVM      |             |
    |     Virtual     |             |
    |     Machine     | 1.75MB      |
    |                 |             |
    |    (factory)    |             |
    |                 |             |
    +-----------------+             |
    |     boot.avm    | 512KB       v
    +-----------------+  ------------- 0x250000
    |                 |             ^
    |                 |             |
    |     main.avm    | 1MB+        | Erlang/Elixir
    |                 |             | Application
    |                 |             |
    |                 |             v
    +-----------------+  ------------- end

The following table summarizes the partitions created on the ESP32 when deploying AtomVM:

| Partition | Offset | Length | Description |
|:----------|:-------|:-------|:------------|
| Bootloader | 0x0 \| 0x1000 \| 0x2000 | 28kB | The ESP32 bootloader, as built from the IDF-SDK.  AtomVM does not define its own bootloader. The offset of the bootloader varies by chip.|
| Partition Table | 0x8000 | 3kB | The AtomVM-defined partition table. |
| NVS | 0x9000 | 24kB | Space for non-volatile storage. |
| PHY_INIT | 0xF000 | 4kB | Initialization data for physical layer radio signal data. |
| AtomVM virtual machine | 0x10000 | 1.75mB | The AtomVM virtual machine (compiled from C code). |
| boot.avm | 0x1D0000 | 512k | The AtomVM BEAM library, compiled from Erlang and Elixir files in the AtomVM source tree. |
| main.avm | 0x250000 | 1mB | The user application.  This is where users flash their compiled Erlang/Elixir code |

```{note}
Since v0.7.0-alpha.1, both Erlang-only and Elixir-supported images use the same partition layout
and the same `main.avm` offset of `0x250000`. Previous versions used `0x210000` for Erlang-only
images.
```

### The `boot.avm` and `main.avm` partitions

The `boot.avm` and `main.avm` partitions are intended to store Erlang/Elixir libraries (compiled down to BEAM files, and assembled as AVM files).

The `boot.avm` partition is intended for core Erlang/Elixir libraries that are built as part of the AtomVM build.  The release image of AtomVM (see below) includes both the AtomVM virtual machine and the `boot.avm` partition, which includes the BEAM files from the `estdlib` and `eavmlib` libraries.

In contrast, the `main.avm` partition is intended for user applications.  Currently, the `main.avm` partition starts at address `0x250000`, and it is to that location to which application developers should flash their application AVM files.

The AtomVM search path for BEAM modules starts in the `main.avm` partition and falls back to `boot.avm`.  Users should not have a need to override any functionality in the `boot.avm` partition, but if necessary, a BEAM module of the same name in the `main.avm` partition will be loaded instead of the version in the `boot.avm` partition.

```{warning}
The location of the `main.avm` partition may change over time, depending on the relative sizes of the AtomVM binary
and `boot.avm` partitions.
```

### Building a Release Image

The `<atomvm-source-tree-root>/src/platforms/esp32/build` directory contains the `mkimage.sh` script that can be used to create a single AtomVM image file, which can be distributed as a release, allowing application developers to develop AtomVM applications without having to build AtomVM from scratch.

```{attention}
Before running the `mkimage.sh` script, you must have a complete build of both the esp32 project, as well as a full
build of the core Erlang libraries in the `libs` directory.  The script configuration defaults to assuming that the
core Erlang libraries will be written to the `build/libs` directory in the AtomVM source tree.  You should pass the
`--build_dir <path>` option to the `mkimage.sh` script, with `<path>` pointing to your AtomVM build directory, if
you target a different build directory when running CMake.
```

Running this script will generate a single `atomvm-<target-chip>.img` file in the `build` directory
of the esp32 source tree, where `<target-chip>` is the device configured with `set-target`.  This
image contains the ESP32 bootloader, AtomVM executable, and the `eavmlib` and `estdlib` Erlang
libraries (and `exavmlib` Elixir libraries if configured for Elixir support) in one file, which can
then be flashed to address `0x1000` for the esp32. The bootloader address varies for other chip
variants. See the
[flashing a binary image to ESP32](./getting-started-guide.md#flashing-a-binary-image-to-esp32)
section of the [Getting Started Guide](./getting-started-guide.md) for a chart with the bootloader
offset address of each model.

To build a complete image use this command from the `src/platforms/esp32` directory as follows:

```shell
$ ./build/mkimage.sh
Writing output to /home/joe/AtomVM/src/platforms/esp32/build/atomvm-esp32.img
=============================================
Wrote bootloader at offset 0x1000 (4096)
Wrote partition-table at offset 0x8000 (32768)
Wrote AtomVM Virtual Machine at offset 0x10000 (65536)
Wrote AtomVM Core BEAM Library at offset 0x1D0000 (1114112)
```

Users can then use the `esptool.py` directly to flash the entire image to the ESP32 device, and then flash their applications to the `main.app` partition at address `0x250000`.

But first, it is a good idea to erase the flash, e.g.,

```shell
$ esptool.py --chip esp32 --port /dev/ttyUSB0 erase_flash
esptool.py v2.1
Connecting........_
Chip is ESP32D0WDQ6 (revision 1)
Uploading stub...
Running stub...
Stub running...
Erasing flash (this may take a while)...
Chip erase completed successfully in 5.4s
Hard resetting...
```

#### Flashing Release Images

After preparing a release image you can use the `flashimage.sh`, which is generated with each build that will flash the full image using the correct flash offset for the chip the build was configured for using the either the default Erlang only `partitions.cvs` table, or the `partitions-elixir.cvs` table if that was used during the configuration.

```shell
$ ./build/flashimage.sh
```

To perform this action manually you can use the `./build/flash.sh` tool (or `esptool.py` directly, if you prefer):

```shell
$ FLASH_OFFSET=0x1000 ./build/flash.sh ./build/atomvm-esp32-0.6.6.img
esptool.py v2.8-dev
Serial port /dev/tty.SLAB_USBtoUART
Connecting........_
Chip is ESP32D0WDQ6 (revision 1)
Features: WiFi, BT, Dual Core, Coding Scheme None
Crystal is 40MHz
MAC: 30:ae:a4:1a:37:d8
Uploading stub...
Running stub...
Stub running...
Changing baud rate to 921600
Changed.
Configuring flash size...
Auto-detected Flash size: 4MB
Wrote 1163264 bytes at 0x00001000 in 15.4 seconds (603.1 kbit/s)...
Hash of data verified.
Leaving...
Hard resetting via RTS pin...
```

```{caution}
Flashing the full AtomVM image will delete all entries in non-volatile storage.  Only flash the full image if you
have a way to recover and re-write any such data, if you need to retain it.
```

### Flashing Applications

Applications can be flashed using the `flash.sh` script in the esp32 build directory (the application offset is set
correctly depending on the build configuration):

```shell
$ ./build/flash.sh ../../../build/examples/erlang/esp32/blink.avm
%%
%% Flashing examples/erlang/esp32/blink.avm (size=4k)
%%
esptool.py v2.8-dev
Serial port /dev/tty.SLAB_USBtoUART
Connecting........_
Chip is ESP32D0WDQ6 (revision 1)
Features: WiFi, BT, Dual Core, Coding Scheme None
Crystal is 40MHz
MAC: 30:ae:a4:1a:37:d8
Uploading stub...
Running stub...
Stub running...
Changing baud rate to 921600
Changed.
Configuring flash size...
Auto-detected Flash size: 4MB
Wrote 16384 bytes at 0x00210000 in 0.2 seconds (611.7 kbit/s)...
Hash of data verified.
Leaving...
Hard resetting via RTS pin...
```

```{tip}
Since the Erlang core libraries are flashed to the ESP32 device, it is not necessary to include core libraries in
your application AVM files.  Users may be interested in using downstream development tools, such as the Elixir
[ExAtomVM Mix task](https://github.com/atomvm/ExAtomVM), or the Erlang
[AtomVM Rebar3 Plugin](https://github.com/atomvm/atomvm_rebar3_plugin) for doing day-to-day development of
applications for the AtomVM platform.
```

#### Flashing the core libraries

If you are doing development work on the core Erlang/Elixir libraries and wish to test changes that do not involve the `C` code in the core VM you may flash `esp32boot.avm` or `elixir_esp32boot.avm` to the boot.avm partition by using the `flash.sh` script in the esp32 build directory as follows:

```shell
$ build/flash.sh -l ../../../build/libs/esp32boot.avm
%%
%% Flashing ../../../build/libs/esp32boot.avm (size=116k)
%%
esptool.py v4.5.1
Serial port /dev/ttyUSB0
Connecting.....
Detecting chip type... Unsupported detection protocol, switching and trying
again...
Connecting.....
Detecting chip type... ESP32
Chip is ESP32-D0WD (revision v1.0)
Features: WiFi, BT, Dual Core, 240MHz, VRef calibration in efuse, Coding Scheme
None
Crystal is 40MHz
MAC: 1a:57:c5:7f:ac:5b
Uploading stub...
Running stub...
Stub running...
Changing baud rate to 921600
Changed.
Configuring flash size...
Auto-detected Flash size: 8MB
Flash will be erased from 0x001d0000 to 0x001ecfff...
Wrote 131072 bytes at 0x001d0000 in 1.8 seconds (582.1 kbit/s)...
Hash of data verified.

Leaving...
Hard resetting via RTS pin...
```

```{attention}
It is important that you flash the `esp32boot` variant that matches the configuration used to
create the build currently on the device. Flashing `elixir_esp32boot.avm` to a device that was not
flashed with an Elixir support build will not work, AtomVM will still try to load an application
from an address that is now occupied by the `exavmlib` modules.
```

### Adding custom Nifs, Ports, and third-party components

While AtomVM is a functional implementation of the Erlang virtual machine, it is nonetheless designed to allow developers to extend the VM to support additional integrations with peripherals and protocols that are not otherwise supported in the core virtual machine.

AtomVM supports extensions to the VM via the implementation of custom native functions (Nifs) and processes (AtomVM Ports), allowing users to extend the VM for additional functionality, and you can add your own custom Nifs, ports, and additional third-party components to your ESP32 build by adding them to the `components` directory, and the ESP32 build will compile them automatically.

```{seealso}
For more information about building components for the IDF SDK, consult the
[IDF SDK Build System](https://docs.espressif.com/projects/esp-idf/en/release-v5.5/esp32/api-guides/build-system.html)
documentation.
```

The instructions for adding custom Nifs and ports differ in slight detail, but are otherwise quite similar.  In general, they involve:

1. Adding the custom Nif or Port to the `components` directory of the AtomVM source tree.
1. Run `idf.py set-target ${CHIP}` to pick up any menuconfig options, many extra drivers have an
option to disable them (they are enabled by default). Optionally use `idf.py menuconfig` and
confirm the driver is enabled and save when quitting.
1. Building the AtomVM binary.

```{attention}
The Espressif SDK and tool chains do not, unfortunately, support dynamic loading of shared libraries and dynamic
symbol lookup.  In fact, dynamic libraries are not supported at all on the ESP32 using the IDF SDK; instead, any
code that is needed at runtime must be statically linked into the application.
```

Custom Nifs and Ports are available through third parties.  Follow the instructions provided with these custom components for detailed instruction for how to add the Nif or Port to your build.

More detailed instructions follow, below, for implementing your own Nif or Port.

#### Adding a custom AtomVM Nif

To add support for a new peripheral or protocol using custom AtomVM Nif, you need to do the following:

* Choose a name for your nif (e.g, "my_nif").  Call this `<moniker>`.
* In your source code, implement the following two functions:
  * `void <moniker>_nif_init(GlobalContext *global);`
    * This function will be called once, when the application is started.
  * `const struct Nif *<moniker>_nif_get_nif(const char *nifname);`
    * This function will be called to locate the Nif during a function call.
    Example:

    ```c
        void my_nif_init(GlobalContext *global);
        const struct Nif *my_nif_get_nif(const char *nifname);
    ```

    ```{note}
    Instructions for implementing Nifs is outside of the scope of this document.
    ```

* Add the `REGISTER_NIF_COLLECTION` using the parameters `NAME`, `INIT_CB`, `DESTROY_CB`, `RESOLVE_NIF_CB` macro to the end of your nif code. Example:

    ```c
        REGISTER_NIF_COLLECTION(my_nif, NULL, NULL, my_nif_get_nif);
    ```


#### Adding a custom AtomVM Port

To add support for a new peripheral or protocol using an AtomVM port, you need to do the following:

* Choose a name for your port (e.g, "my_port").  Call this `<moniker>`.
* In your source code, implement the following two functions:
  * `void <moniker>_init(GlobalContext *global);`
    * This function will be called once, when the application is started.
  * `Context *<moniker>_create_port(GlobalContext *global, term opts);`
    * This function is called when the `erlang:open_port/2` function is called with your
    port name.  For example: `open_port({spawn, "my_port"}, []).`
    * `<moniker>_init` and `<moniker>_create_port` function declarations:

    ```c
        void my_port_init(GlobalContext *global);
        Context *my_port_create_port(GlobalContext *global, term opts);
    ```

    ```{note}
    Instructions for implementing Ports is outside of the scope of this document.
    ```

* Add the `REGISTER_PORT_DRIVER` using the parameters `NAME`, `INIT_CB`, `DESTROY_CB`, `CREATE_PORT_CB` macro to the end of your port code. Example:

    ```c
        REGISTER_PORT_DRIVER(my_port, my_port_init, NULL, my_port_create_port);
    ```


## Building for STM32

This section describes building AtomVM using the official ST HAL/LL SDK, which is downloaded automatically via CMake FetchContent. This platform supports STM32F2, STM32F4, STM32F7, STM32G0, STM32G4, STM32H5, STM32H7, STM32L4, STM32L5, STM32U3, STM32U5, and STM32WB families.

### STM32 Prerequisites

The following software is required to build AtomVM for the STM32 platform:

* ARM toolchain (`arm-none-eabi-gcc`, e.g. 11.3 or later)
* `cmake` (3.13 or later)
* `meson`
* `ninja`
* `git`
* Erlang/OTP `escript`

```{note}
No external SDK download is required. The STM32 HAL/LL drivers and CMSIS headers are fetched automatically by CMake during the build. AtomVM is built with `picolibc` which is also downloaded as part of the build and requires `meson` and `ninja`.
```

### Build AtomVM with cmake toolchain file

```shell
$ cd <atomvm-source-tree-root>
$ cd src/platforms/stm32
$ mkdir build
$ cd build
$ cmake -G Ninja -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f407vgt6 ..
$ ninja
```

### Changing the target device

The default build targets the STM32F407 Discovery (`stm32f407vgt6`). Pass the `-DDEVICE` flag to select a different device. Supported families and example devices:

| Family | Example Devices | Max Clock |
|--------|----------------|-----------|
| STM32F2 | `stm32f205rgt6`, `stm32f207zgt6` | 120 MHz |
| STM32F4 | `stm32f407vgt6`, `stm32f429zit6`, `stm32f411ceu6`, `stm32f401ceu6` | 84-180 MHz |
| STM32F7 | `stm32f746zgt6`, `stm32f767zit6` | 216 MHz |
| STM32G0 | `stm32g0b1ret6` | 64 MHz |
| STM32G4 | `stm32g474ret6`, `stm32g491ret6` | 170 MHz |
| STM32H5 | `stm32h562rgt6` | 250 MHz |
| STM32H7 | `stm32h743vit6`, `stm32h743zit6` | 480 MHz |
| STM32L4 | `stm32l476rgt6`, `stm32l4r5zit6` | 80-120 MHz |
| STM32L5 | `stm32l552ret6` | 110 MHz |
| STM32U3 | `stm32u375rgt6`, `stm32u385rgt6` | 96 MHz |
| STM32U5 | `stm32u585ait6q` | 160 MHz |
| STM32WB | `stm32wb55rg` | 64 MHz |

If an unsupported device is passed with the `DEVICE` parameter the configuration will fail.

Example to build for a BlackPill (F411) board, which uses a 25 MHz HSE crystal:

```shell
$ cmake -G Ninja -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f411ceu6 \
  -DAVM_HSE_VALUE=25000000 ..
```

For devices with 512KB or less of flash, application flash space will be limited and the compiler optimizes for size rather than performance.

```{attention}
For devices with only 512KB of flash the application address is different and must be adjusted when flashing your
application with st-flash, or using the recommended `atomvm_rebar3_plugin`. The application address for these
devices is `0x8060000`.
```

### Configuring the Console

By default, stdout and stderr are printed on the configured console USART. Baudrate is 115200 and serial transmission is 8N1 with no flow control.

The default console is `USART1` on `PA9`. For `Nucleo` boards, pass `-DBOARD=nucleo` to automatically select the correct USART for your board.

Example to configure a `NUCLEO-F429ZI`:

```shell
$ cmake -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f429zit6 \
-DBOARD=nucleo
```

The AtomVM system console `USART` may also be configured to a specific uart peripheral. Pass one of the parameters from the chart below with the `cmake` option `-DAVM_CFG_CONSOLE=CONSOLE_#`, using the desired console parameter in place of `CONSOLE_#`. Not all UARTs are available on every supported board, but most will have several options that are not already used by other on board peripherals. Consult your data sheets for your device to select an appropriate console.

| Parameter | USART | TX Pin | Default | Nucleo-144 | Nucleo-64 |
|-----------|-------|--------|---------|------------|-----------|
| `CONSOLE_1` | `USART1` | `PA9` | ✅ |   |   |
| `CONSOLE_2` | `USART2` | `PA2` |   |   | ✅ |
| `CONSOLE_3` | `USART3` | `PD8` |   | ✅ |   |
| `CONSOLE_4` | `UART4` | `PC10` |   |   |   |
| `CONSOLE_5` | `UART5` | `PC12` |   |   |   |
| `CONSOLE_6` | `USART6` | `PC6` |   |   |   |

### Configuring the HSE frequency

The external oscillator (HSE) frequency varies between boards. Set it at build time with `-DAVM_HSE_VALUE=<freq_hz>`:

```shell
$ cmake -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f411ceu6 \
  -DAVM_HSE_VALUE=25000000 ..
```

Default HSE values per family (set in the family HAL configuration header):

| Family | Default HSE | Typical Boards |
|--------|-------------|----------------|
| STM32F2 | 8 MHz | Nucleo boards |
| STM32F4 | 8 MHz | Discovery/Nucleo boards (BlackPill boards use 25 MHz) |
| STM32F7 | 8 MHz | Nucleo boards (ST-Link MCO bypass) |
| STM32G0 | 8 MHz | |
| STM32G4 | 8 MHz | Nucleo boards |
| STM32H5 | 8 MHz | Nucleo boards (ST-Link MCO bypass), WeAct Studio H562 |
| STM32H7 | 8 MHz | Nucleo boards (ST-Link MCO bypass), WeAct Studio H743 (25 MHz) |
| STM32L4 | 8 MHz | Nucleo boards |
| STM32L5 | N/A (uses MSI) | Nucleo boards |
| STM32U3 | 16 MHz | Nucleo boards |
| STM32U5 | 16 MHz | Nucleo-U585AI-Q, WeAct Studio U585 (25 MHz) |
| STM32WB | 32 MHz | Nucleo-WB55, WeAct Studio WB55 (required for BLE radio) |

```{note}
Not all STM32 families have been tested on hardware. The F4, H5, H7, U5, and WB families have been tested on actual boards. The F2, F7, G0, G4, L4, L5, and U3 families are supported in the build system but have not yet been validated on hardware. If you encounter issues with an untested family, please open an [issue on GitHub](https://github.com/atomvm/AtomVM/issues).
```

### Configure STM32 logging with `cmake`

The default maximum log level is `LOG_INFO`. To change the maximum level displayed pass `-DAVM_LOG_LEVEL_MAX="{level}"` to `cmake`, with one of `LOG_ERROR`, `LOG_WARN`, `LOG_INFO`, or `LOG_DEBUG` (listed from least to most verbose). Log messages can be completely disabled by using `-DAVM_LOG_DISABLE=on`.

For log entries colorized by log level pass `-DAVM_ENABLE_LOG_COLOR=on` to cmake. With color enable there is a very small performance penalty (~1ms per message printed), the log entries are colored as follows:

| Message Level |  Color  |
|---------------|---------|
| ERROR | Red |
| WARN | Orange |
| INFO | Green |
| DEBUG | Blue |

By default only `ERROR` messages contain file and line number information. This can be included with all log entries by passing `-DAVM_ENABLE_LOG_LINES=on` to cmake, but it does incur a significant performance penalty and is only suggested for debugging during development.

### Using local source checkouts for STM32 dependencies

By default, the STM32 build downloads picolibc and the STM32 SDK components (CMSIS headers and HAL/LL drivers) automatically. You can override this to use local checkouts by setting the following environment variables or CMake variables:

| Variable | Description |
|----------|-------------|
| `PICOLIBC_PATH` | Path to a local [picolibc](https://github.com/picolibc/picolibc) source tree |
| `STM32_CMSIS_CORE_PATH` | Path to a local [CMSIS Core](https://github.com/STMicroelectronics/cmsis_core) checkout |
| `STM32_CMSIS_DEVICE_<FAMILY>_PATH` | Path to a local CMSIS Device checkout for the target family (e.g. `STM32_CMSIS_DEVICE_F4_PATH`) |
| `STM32_HAL_DRIVER_<FAMILY>_PATH` | Path to a local HAL/LL driver checkout for the target family (e.g. `STM32_HAL_DRIVER_F4_PATH`) |

The `<FAMILY>` placeholder is the uppercase short family code: `F2`, `F4`, `F7`, `G0`, `G4`, `H5`, `H7`, `L4`, `L5`, `U3`, `U5`, or `WB`.

Example using environment variables:

```shell
$ export PICOLIBC_PATH=/home/user/src/picolibc
$ export STM32_CMSIS_CORE_PATH=/home/user/src/cmsis_core
$ export STM32_CMSIS_DEVICE_F4_PATH=/home/user/src/cmsis_device_f4
$ export STM32_HAL_DRIVER_F4_PATH=/home/user/src/stm32f4xx_hal_driver
$ cmake -G Ninja -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f407vgt6 ..
```

Alternatively, pass them as CMake variables with `-D`:

```shell
$ cmake -G Ninja -DCMAKE_TOOLCHAIN_FILE=../cmake/arm-toolchain.cmake -DDEVICE=stm32f407vgt6 \
  -DPICOLIBC_PATH=/home/user/src/picolibc \
  -DFETCHCONTENT_SOURCE_DIR_CMSIS_CORE=/home/user/src/cmsis_core \
  -DFETCHCONTENT_SOURCE_DIR_CMSIS_DEVICE=/home/user/src/cmsis_device_f4 \
  -DFETCHCONTENT_SOURCE_DIR_HAL_DRIVER=/home/user/src/stm32f4xx_hal_driver ..
```

### Configuring deployment builds for STM32

After your application has been tested (_and debugged_) and is ready to put into active use you may want to tune the build of AtomVM.  For instance disabling logging with `-DAVM_LOG_DISABLE=on` as a `cmake` configuration option may result in slightly better performance. This will have no affect on the console output of your application, just disable low level log messages from the AtomVM system. You may also want to enabling automatic reboot in the case that your application ever exits with a return other than `ok`. This can be enabled with the `cmake` option `-DAVM_CONFIG_REBOOT_ON_NOT_OK=on`.

## Building for Raspberry Pi RP2

You can build with all boards supported by Raspberry Pi pico SDK, including Pico, Pico W, Pico2 and Pico 2 W. AtomVM also works with clones such as RP2040 Zero.

### RP2 Prerequisites

* `cmake`
* `doxygen`
* `ninja`
* `Erlang/OTP`
* `Elixir` (optional)
* A toolchain for the target (ARM or Risc-V)

### AtomVM build steps (Pico or most boards based on RP2040)

```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja
$ ninja
```

```{tip}
You may want to build with option `AVM_REBOOT_ON_NOT_OK` so AtomVM restarts on error.
```

### AtomVM build steps (Pico W)

```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja -DPICO_BOARD=pico_w
$ ninja
```

```{tip}
You may want to build with option `AVM_REBOOT_ON_NOT_OK` so AtomVM restarts on error.
```

### AtomVM build steps (Pico 2 or boards based on RP2350)

For ARM S platform (recommended) :
```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja -DPICO_BOARD=pico2
$ ninja
```

For RISC-V platform (supported but slower) :

```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja -DPICO_BOARD=pico2 -DPICO_PLATFORM=rp2350-riscv
$ ninja
```

```{tip}
You may want to build with option `AVM_REBOOT_ON_NOT_OK` so AtomVM restarts on error.
```

### AtomVM build steps (Pico 2 W)

For ARM S platform (recommended) :
```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja -DPICO_BOARD=pico2_w
$ ninja
```

For RISC-V platform (supported but slower) :

```shell
$ cd src/platforms/rp2/
$ mkdir build
$ cd build
$ cmake .. -G Ninja -DPICO_BOARD=pico2_w -DPICO_PLATFORM=rp2350-riscv
$ ninja
```

```{tip}
You may want to build with option `AVM_REBOOT_ON_NOT_OK` so AtomVM restarts on error.
```

The default build configuration allows the device to be re-flashed with the `atomvm_rebar3_plugin` `atomvm pico_flash` task or restarting the application after exiting using [`picotool`](https://github.com/raspberrypi/picotool).  This behaviour can be changed to hang the CPU when the application exits, so that power must be cycled to restart, and `BOOTSEL` must be held when power on to flash a new application.  To disable software resets use `-DAVM_WAIT_BOOTSEL_ON_EXIT=off` when configuring `cmake`.

The 20 second default timeout for a USB serial connection can be changed using option `AVM_USB_WAIT_SECONDS`.  The device can also be configured to wait indefinitely for a serial connection using the option `AVM_WAIT_FOR_USB_CONNECT=on`.

### GPIO ownership on RP2

High-level I²C, SPI (including chip selects), UART, PWM and PIO drivers reserve their pins together. Release a manually configured pin with `gpio:deinit/1` before opening a peripheral. Close the peripheral before reusing its pins. Raw GPIO initialization, deinitialization, function changes, direction changes and writes return `error` on reserved pins. Reads and pad settings such as pull-ups remain available. The low-level `init/2` bus functions leave pin selection and cleanup to the caller.

### Optional GPIO interrupts on RP2

Build with `-DAVM_RP2_GPIO_IRQ=ON` (default `OFF`) and update `atomvmlib-rp2.avm`. Configure the input and pulls first. Use a bank 0 GPIO number, not a wireless chip pin or the radio wake pin.

```erlang
GPIO = gpio:start(),
ok = gpio:init(2),
ok = gpio:set_pin_pull(2, up),
ok = gpio:set_int(GPIO, 2, falling),
receive {gpio_interrupt, 2} -> ok end,
ok = gpio:remove_int(GPIO, 2).
```

Use `rising`, `falling` or `both` for edges. `high` and `low` also report an already active level once. `gpio:set_int/4` takes a recipient PID as the last argument. Each pin has one recipient. Closing the driver or exiting the recipient removes the subscription. Events can be lost if the queue fills, so use this for notifications rather than pulse counting.

### Optional programmable I/O on RP2

Configure the RP2 firmware with `-DAVM_RP2_PIO=ON` (default `OFF`). Building `AtomVM` then compiles the native driver and produces `libs/avm_pio/src/avm_pio.avm` in the RP2 build directory. This requires Erlang and rebar3. The archive contains the driver interface (`pio`), assembler (`pio_asm`), program builder (`pio_program`), LED driver (`ws2812`) and 1-Wire driver (`onewire`).

The shared `atomvmlib-rp2.avm` contains no PIO modules. Pack `avm_pio.avm` with your application. The PIO examples do this automatically with `pack_uf2(pio_changes pio_changes avm_pio)`. For a standalone application, run these commands with `build` pointing to the PIO-enabled RP2 build and `main.beam` in the current directory:

```sh
build/tools/packbeam/packbeam create main.avm main.beam build/libs/avm_pio/src/avm_pio.avm
```

To blink an external LED on GPIO6 once a second, describe what the pin should do:

```erlang
{ok, Blink} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:set_output_pins(high),
        pio_program:wait_milliseconds(500),
        pio_program:set_output_pins(low),
        pio_program:wait_milliseconds(500)
    ])
]),
{ok, SM} = pio_program:start(Blink, #{output => 6}).
```

The PIO hardware runs independently of Erlang. Keep `SM` and call `pio:close(SM)` to release it. A plain list runs once and holds the last level. Wrap the entire list with `repeat/2` for 1–32 repetitions or `repeat_forever/1` for continuous output. Loops cannot be nested.

To blink three LEDs together, start the same program with `#{output => [6, 7, 8]}`. Use one to five consecutive GPIOs in ascending order. `high` and `low` drive the whole group. To set different levels simultaneously, supply one level per pin in the same order:

```erlang
{ok, Alternate} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:set_output_pins([high, high, low]),
        pio_program:wait_milliseconds(500),
        pio_program:set_output_pins([low, low, high]),
        pio_program:wait_milliseconds(500)
    ])
]),
{ok, Lights} = pio_program:start(Alternate, #{output => [6, 7, 8]}).
```

`compile/1` returns `{error, {Step, bad_width}}` for empty, oversized or inconsistent level lists. `start/2` returns `{error, badarg}` for invalid pin groups or a mismatch with the compiled width. Input waits and bit streams such as WS2812 still use one pin each.

Alternatively, name the outputs and supply the wiring at startup. For example, this program flashes the red and yellow LEDs together:

```erlang
{ok, Warning} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:set_output_pins(#{red => high, yellow => high, green => low}),
        pio_program:wait_milliseconds(500),
        pio_program:set_output_pins(low),
        pio_program:wait_milliseconds(500)
    ])
]),
{ok, Signal} = pio_program:start(Warning, #{
    output => #{red => 8, yellow => 6, green => 7}
}).
```

Use the same atom names in every named step and in the wiring map. You can mix named steps with `high` and `low` broadcasts, but not positional lists. The pins must still form one consecutive group. To change which pin drives each LED, change only the wiring map.

For a 100 µs pulse each time GPIO7 goes high, wait for the input to return low before rearming:

```erlang
{ok, Trigger} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:wait_for_input_pin(high),
        pio_program:set_output_pins(high),
        pio_program:wait_microseconds(100),
        pio_program:set_output_pins(low),
        pio_program:wait_for_input_pin(low)
    ])
]),
{ok, Pulse} = pio_program:start(Trigger, #{input => 7, output => 6}).
```

`wait_for_input_pin/1` checks the level, so a matching input passes immediately. A wait after `set_output_pins/1` includes the time to change the pin and any loop jump. Use positive whole nanoseconds, microseconds or milliseconds. The compiler uses a 1 MHz clock unless a finer resolution is needed. For example, `pio_square_wave.erl` uses two 40 ns waits to produce 12.5 MHz. All ordinary steps share one clock. `start/2` returns `{error, inexact_clock}` if the system clock cannot supply it with an integer divider.

`compile/1` runs on host Erlang or AtomVM and returns `{error, {Step, Reason}}` if a sequence exceeds 32 instructions, a wait exceeds 33,554,432 cycles or a counted loop cannot fit its jump into the final pulse. Steps count from 1 inside the loop.

#### Reading clocked data

Use named waits to watch a clock on GPIO7 and sample GPIO6 once per rising edge. Rebuild the PIO-enabled firmware and `atomvmlib-rp2.avm` together so the driver can reserve both inputs.

```erlang
{ok, Reader} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:wait_for_input_pin(clock, low),
        pio_program:wait_for_input_pin(clock, high),
        pio_program:sample_input_pin(data)
    ])
]),
{ok, SM} = pio_program:start(Reader, #{
    input => #{clock => 7, data => 6},
    bits_per_word => 8
}).
```

`pio:get(SM)` returns `{ok, Word}` after eight samples or `{error, empty}` if no complete word is ready. Choose 1–32 bits per word (default 32). With `bit_order => msb_first` (default), the first bit is the most significant and the value sits at the low end of the FIFO word. With `lsb_first`, the first bit is the least significant and the value sits at the high end. For example, `pio:unpack_word(16#96000000, 8, lsb_first)` returns `16#96`.

Sampling programs combine both FIFOs into an eight-word receive queue and disable `pio:put/2`. Drain the queue promptly: a full FIFO stalls the machine and external edges can be missed. Call `pio:close(SM)` to release both pins.

For parallel input, replace `sample_input_pin(data)` with `sample_input_pins([d0, d1, d2, d3])` and bind `#{clock => 7, d0 => 8, d1 => 9, d2 => 10, d3 => 11}`. One instruction reads all four data pins. With eight bits per word, two samples form a byte. `d0` is bit zero within each sample. `msb_first` places the first sample in the upper nibble, `lsb_first` in the lower nibble after unpacking. Use one consistent group of consecutive ascending GPIOs. Its width must divide `bits_per_word` exactly.

Each instruction in this example runs at 1 MHz. The sample follows the observed high level by one instruction, so keep data stable through that interval and allow time to rearm before the next edge. This is a level wait followed by a sample, not an edge latch. Use distinct GPIOs for all input names. Use named waits throughout a named program. Long delays that need the input shift register return `sampling_conflict` at compile time.

#### Capturing input changes

Use `pio_program:repeat_forever([pio_program:capture_input_change([a, b])])` as the entire program body. Bind `#{input => #{a => 6, b => 7}}` at start. List 1–32 consecutive GPIOs in ascending order, with the first name in bit zero. `pio:get/1` returns the initial state and then only changed samples. PIO reads all pins together every 5 µs at 1 MHz while the FIFO has room. Shorter pulses can be missed. A full FIFO stops sampling until Erlang reads a word.

`pio_changes.erl` monitors a button and an encoder independently using one-shot messages. It reports raw states. Debounce and direction decoding belong in the application.

#### Receiving a word without polling

```erlang
ok = pio:set_active(SM, once),
receive
    {pio, SM, Word} -> io:format("Received ~p~n", [Word])
end.
```

The calling process receives exactly one raw word, starting with the oldest queued word. Call `pio:set_active(SM, once)` again for the next one. The receiver can cancel with `pio:set_active(SM, false)`. Cancellation leaves queued words in the FIFO and does not recall messages already sent. Restart, close and receiver exit cancel a pending receive. Disabling the machine only pauses execution.

While armed, `pio:get/1`, another arm and cancellation by another process return `{error, busy}`. A TX-only machine returns `{error, disabled}` when armed. The driver uses IRQ1 on each PIO block when available. If that interrupt is already in use at startup, arming on that block returns `{error, busy}` and polling still works.

#### Sending bits as timed pulses

For a continuous stream like WS2812, describe both possible pulses. The loop must contain exactly `read_output_bit/0`, `if_bit_zero/1` and `if_bit_one/1`, in that order. Each branch drives the pin high and then low for positive whole nanoseconds:

```erlang
{ok, Program} = pio_program:compile([
    pio_program:repeat_forever([
        pio_program:read_output_bit(),
        pio_program:if_bit_zero([
            pio_program:set_output_pins(high),
            pio_program:wait_nanoseconds(375),
            pio_program:set_output_pins(low),
            pio_program:wait_nanoseconds(875)
        ]),
        pio_program:if_bit_one([
            pio_program:set_output_pins(high),
            pio_program:wait_nanoseconds(750),
            pio_program:set_output_pins(low),
            pio_program:wait_nanoseconds(500)
        ])
    ])
]),
{ok, SM} = pio_program:start(Program, #{output => 6, bits_per_word => 24}).
```

Both bits must have the same period, with a shorter high pulse for zero. The compiler chooses a clock that fits the common high time, the difference in high times and the common low time into 1–16 cycles each. It returns a `timing` error if they do not fit. `start/2` returns `{error, inexact_clock}` if the chip cannot generate that average rate. A fractional divider can shift an individual pulse width by less than one system clock cycle.

For Manchester encoding, use equal half-periods in both branches, high then low for zero and low then high for one. `pio_manchester.erl` sends two bytes at 100 kbit/s. The output holds its last level between bursts. The LED program above holds low instead.

Send words with `pio:put/2` or `pio:write/3`. By default the machine shifts the top `bits_per_word` bits of each 32-bit word, most significant bit first (default 32 bits). Use `bit_order => lsb_first` to shift from the low end instead. For LED strips, `ws2812` handles packing and the reset interval for you.

For eight-bit transfers, `pio:pack_bytes/2` places each byte in its own 32-bit DMA word. Match the order to the transmitter. For example, use `pio:write(SM, pio:pack_bytes(<<"Hello">>, lsb_first), #{})` for 8N1 UART. The default completion means queued, so keep the machine open until transmission finishes.

#### Sending UART frames

`pio_uart_tx.erl` sends `AV` on GPIO6 at 115200 baud. Use `pio_program:start(Program, #{output => 6, baud_rate => 115200})`. The line idles high. Each `pio:put(SM, Word)` sends one low start bit, the low 5–9 data bits of the word (least significant first), no parity and one or two high stop bits. For 7N2, change `repeat(8, ...)` to `repeat(7, ...)` and the final `wait_bit_periods(1)` to `wait_bit_periods(2)`. Start and data bits always take one period. UART framing is the only supported nested repeat. A TX stall starts the final stop period, so allow that period to finish before closing the machine.

PIO uses the nearest available divider at eight times the baud rate. Divide the `clock_hz` value from `pio:info/1` by eight to check the actual baud rate.

#### Low-level PIO assembly

Use `pio_asm` for custom instructions, multiple pins or sub-microsecond timing. For example, toggle an unused GPIO at 100 Hz using two 25-cycle instructions:

```erlang
{ok, Blink} = pio_asm:assemble([
    {{set, pins, 1}, none, 24},
    {{set, pins, 0}, none, 24}
]),
{ok, SM} = pio:open(Blink, #{clock_hz => 5000, set_pins => {6, 1}, outputs => [{6, 1}]}),
ok = pio:enable(SM),
timer:sleep(1000),
ok = pio:close(SM).
```

Use 1–32 PIO v0 instructions. Write `nop`, `pull`, `push` or tuples such as `{in, pins, 8}`, `{out, x, 1}`, `{mov, isr, osr}`, `{wait, 1, gpio, 6}`, `{irq, clear, 1}` and `{jmp, not_x, done}`. Define `{label, done}` anywhere before the target instruction. `wrap_target` and `wrap` enclose the repeating part. `{side_set, Bits}` reserves mandatory side-set bits; `{side_set, Bits, optional, pins}` reserves an extra enable bit. Decorate an instruction as `{Instruction, SideValueOrNone, ExtraCycles}`. Side-set and delay share five bits. Errors report a one-based source item index.

`pio:open/2` requires `clock_hz`. Map `set_pins` and `out_pins` as `{Base, Count}`, and `in_base`, `jmp_pin` and `side_set_base` as GPIO numbers. Pins start as inputs unless listed in `outputs`. Reserve additional pins used by relative waits or multi-pin reads with `inputs => [{Base, Count}]`. Choose `{left | right, manual | {auto, 1..32}}` for `in_shift` and `out_shift` (default right, manual). Set `fifo_join` to `none`, `tx` or `rx`. Use only trusted programs and unused pins. PIO instructions can access pins beyond the declared mappings. Do not reconfigure these pins through other drivers.

The machine starts disabled unless `enabled => true`. `pio:disable/1` pauses it. `pio:restart/1` clears FIFOs and shift counters and leaves it disabled at entry. `pio:info/1` reports the actual clock, allocation and FIFO levels. `pio:put/2` and `pio:get/1` transfer unsigned 32-bit words without waiting; they report `full`, `empty` or `disabled` in error tuples. Close promptly to release the pins, machine and program rather than waiting for garbage collection.

#### 1-Wire and DS18B20 temperature

Connect one DS18B20 with VDD to 3.3 V, GND to ground and DQ to GPIO6. Add a 4.7 kΩ resistor from DQ to 3.3 V. The driver only pulls low or releases the wire; it does not provide the strong pull-up needed for parasite power.

Build and flash `pio_ds18b20.uf2` from `examples/erlang/rp2`. It uses Skip ROM (one sensor only), starts a conversion, waits 800 ms and checks completion. It reads all nine scratchpad bytes, checks the Dallas CRC-8 and prints the signed temperature in degrees Celsius once.

Use `onewire:init(Pin)` to obtain `{ok, Bus}`. Keep transactions in one process. `onewire:reset(Bus)` returns `ok` for presence, `{error, no_presence}` for an idle bus or `{error, stuck_low}` if it stays low. Use `write_byte(Bus, Byte)` and `read_byte(Bus)` for least-significant-bit-first transfers, or `write_bit/2` and `read_bit/1` for individual slots. Writes return `ok` and reads return `{ok, Value}` on success. `onewire:crc8(Frame)` returns zero for a valid binary including its CRC. Call `onewire:deinit(Bus)` when finished. A FIFO timeout closes the bus; initialize it again before retrying.

#### DMA frames and WS2812 LEDs

`pio:read(SM, WordCount, Options)` receives exactly `WordCount` raw RX FIFO words, oldest first, using one DMA channel. The machine must be enabled and have an RX FIFO. The result is `{ok, Binary}` with four bytes per word, even for narrower samples. Zero words returns `{ok, <<>>}`. For example:

```erlang
{ok, <<First:32/little, Second:32/little>>} = pio:read(SM, 2, #{timeout_ms => 100}).
```

The caller sleeps between checks. `timeout_ms` applies to the whole read (default 1000). An armed `once` receive blocks DMA reads. While reading, `get`, another read, arming `once`, enabling, disabling and restarting return `{error, busy}`. You can still use `put` or `write` on a machine with both FIFOs. Closing the machine or a TX failure that resets it cancels the read with `{error, closed}`.

`{error, no_dma}` consumes nothing. On timeout, DMA fault or reader exit, RX DMA stops without resetting the machine or interrupting TX. Words already taken from the FIFO are lost; no partial binary is returned.

`pio:write(SM, Words, Options)` stages a binary of little-endian 32-bit FIFO words in RAM and uses DMA. The caller sleeps between checks. The default `completion => queued` means the FIFO accepted the last word. `completion => tx_stall` waits for an empty blocking pull or autopull after the last word, then holds the writer lock for `idle_us` (default 0). Use this only with a program that stalls at the desired idle level. FIFO empty alone does not mean the last bit has left the pin.

For `continuous => true` or `tx_stall`, start with an enabled, idle machine and an empty TX FIFO. The driver pauses it to prefill the FIFO. Frames over four words use a second DMA channel to check for underruns. `no_dma` and `busy` errors send nothing. A timeout (`timeout_ms`, default 1000), DMA fault or underrun can leave a partial frame on the wire. The driver resets the machine and leaves it disabled. Re-enable it before retrying.

The `ws2812` library uses this driver directly. Supply RGB tuples in strip order. It checks every color before sending, shifts green first at 800 kbit/s and waits at least 300 µs after the last bit before returning.

```erlang
{ok, Strip} = ws2812:init(6),
ok = ws2812:write(Strip, [{32, 0, 0}, {0, 16, 8}]),
ok = ws2812:deinit(Strip).
```

### Optional PWM outputs and pulse counting on RP2

Build with `-DAVM_RP2_PWM=ON` (default `OFF`) and update `atomvmlib-rp2.avm`. Choose an unused bank 0 GPIO. Do not change its function or use it with another driver until you stop PWM.

```erlang
ok = pico:pwm_start(2, 1000, 25),  % GPIO2, 1 kHz, 25% duty
ok = pico:pwm_set_duty(2, 75),
ok = pico:pwm_set_frequency(2, 500),  % 500 Hz, still 75% duty
ok = pico:pwm_stop(2).
```

The hardware rounds frequency and duty to available counter steps. The minimum frequency is 8 Hz at 125 MHz or 9 Hz at 150 MHz. The maximum is half the system clock, where only 0%, 50% and 100% are possible. Invalid arguments raise `badarg`.

Each PWM slice has two channels sharing a frequency. GPIO2 and GPIO3 can run at the same frequency with independent duties, but GPIO18 aliases GPIO2. Starting a busy channel or requesting a conflicting frequency returns `error`, as does updating or stopping an inactive pin. Stop the other channel before changing frequency. A frequency change restarts the waveform with the last requested duty percentage. Outputs and counters continue after the calling process exits, until explicitly stopped or the VM shuts down.

On RP2040 and RP2350, use a channel B pin (odd GPIO number) to count rising edges in hardware. The counter reserves the whole PWM slice, so neither channel can generate PWM while counting. An invalid pin raises `badarg`; a busy pin or slice returns `error`. Start resets the count to zero. Reads return immediately without clearing the count. Reading or stopping an inactive counter returns `error`.

```erlang
ok = pico:pwm_count_start(3),
Before = pico:pwm_count_read(3),
timer:sleep(100),
After = pico:pwm_count_read(3),
ok = pico:pwm_count_stop(3),
Pulses = (After - Before) band 16#FFFF.
```

The 16-bit count wraps from 65535 to zero. The subtraction above handles wraparound only if fewer than 65536 pulses arrive between reads. Sample often enough for the maximum input rate.

### Optional analog inputs on RP2

Build the firmware with `-DAVM_RP2_ADC=ON` (default `OFF`) and update `atomvmlib-rp2.avm`. Each call takes one sample. Use GPIO numbers 26–29 on RP2040 and RP2350A, or 40–47 on RP2350B. Check which pins your board exposes. On Pico boards GPIO29 monitors VSYS, leaving GPIO26–28 for external inputs.

```erlang
Raw = pico:adc_read(26),          % 0 to 4095
Millivolts = pico:adc_read_mv(26),
ChipCelsius = pico:adc_temperature(),
SupplyMillivolts = pico:adc_vsys().
```

Keep external signals within the ADC input range (0–3.3 V on Pico). Do not drive an input from another peripheral while sampling it. Voltage and chip temperature estimates assume a 3.3 V reference. `adc_vsys/0` assumes the Pico's 3:1 divider and returns `undefined` without an ADC-capable `PICO_VSYS_PIN`. On wireless Pico boards, the driver locks the radio bus while sampling its shared clock pin and restores the pin before releasing the lock.

#### Continuous ADC sampling with DMA

The same build flag enables `pico:adc_stream_start(Pin, RateHz)`. Choose one unused analog GPIO and an integer rate of 1,000–500,000 samples per second at the standard 48 MHz ADC clock. The hardware rounds to the available clock divider. Invalid arguments and the shared wireless VSYS pin raise `badarg`. Starting returns `{error, busy}` if the pin or converter is taken, or `{error, no_dma}` if two DMA channels aren't available. While streaming, one-shot measurements raise `busy`.

```erlang
{ok, Stream} = pico:adc_stream_start(26, 8000),
try
    timer:sleep(20),
    {ok, Chunk} = pico:adc_stream_read(Stream, 128),
    <<First:16/little, _/binary>> = Chunk,
    First
after
    pico:adc_stream_stop(Stream)
end.
```

Read 1–256 samples at a time. Each sample is a raw value (0–4095) in a little-endian 16-bit word. Reads never wait for conversions: `wait` means the full chunk isn't ready, so sleep briefly and retry. Readers sharing a handle consume the same queue. DMA keeps the most recent 1,024 samples in a 2 KiB ring, about 128 ms at 8 kHz but only 2 ms at 500 kHz. If the reader falls behind or the ADC FIFO overflows, the next read returns `{error, overflow}` and discards the backlog. Sampling continues. Reduce the rate if this happens repeatedly.

Stop explicitly to release the converter, GPIO and DMA channels promptly. Repeated stops return `ok`; subsequent reads return `{error, closed}`. Garbage collection of the last handle also stops the stream.

### Optional nonvolatile settings on RP2

`AVM_RP2_NVS` defaults to `OFF`. To use the `pico:nvs_*` functions, rebuild the RP2 firmware with one of these CMake configurations and update `atomvmlib-rp2.avm`:

* `-DAVM_RP2_NVS=PLAINTEXT` on RP2040 or RP2350 stores settings with a checksum. Anyone who reads the flash can read these values.
* `-DAVM_RP2_NVS=OTP -DAVM_RP2_NVS_OTP_PAGE=16` on RP2350 encrypts and authenticates each snapshot with AES-256-GCM. Page 16 is an example, not a default. Choose an unused page from 3 through 60 after checking the board's OTP allocation.

Both modes reserve the last 8 KiB of `PICO_FLASH_SIZE_BYTES`. Check that the board configuration matches the device before enabling NVS. Start with both sectors erased. Keep application and JIT data below this boundary. For a 2 MiB Pico the application at `0x10180000` can occupy 504 KiB; for a 4 MiB Pico 2 it can occupy 2552 KiB. External flashing tools and full-chip erases can overwrite settings. Back up settings before changing modes, keys or flash layouts. There is no automatic migration.

```erlang
ok = pico:nvs_put_binary(settings, name, <<"sensor-1">>),
{ok, <<"sensor-1">>} = pico:nvs_fetch_binary(settings, name),
ok = pico:nvs_erase_key(settings, name).
```

The two sectors hold eight successive snapshots, not eight independent stores. All live entries together can use 980 bytes, including four bytes per entry and the UTF-8 bytes of each namespace and key. Unchanged writes do not consume a snapshot. Use this for infrequently updated configuration. Erasing a key or namespace does not physically scrub older snapshots.

#### Provisioning an RP2350 NVS key

AtomVM only reads OTP. Selecting a page does not program or lock it. This example uses Python 3 on a trusted host to generate a unique key for one Pico 2 or Pico 2 W, then [picotool 2.3.1](https://github.com/raspberrypi/picotool/tree/2.3.1) to store it on the board. It assumes `-DAVM_RP2_NVS=OTP -DAVM_RP2_NVS_OTP_PAGE=16` and a dedicated, unused page 16.

Connect only the intended board over USB while holding BOOTSEL. Check the board's OTP allocation and permissions first. In a private terminal without session logging, inspect the page before generating a key. This command displays raw contents, so do not run it on a provisioned page.

```sh
page=16
picotool otp get -r "${page}:"
```

**Stop unless all 64 rows are readable and zero and the page is available for your use.** In the same shell, create the record in a private temporary directory outside the source tree. Use a RAM-backed or encrypted temporary filesystem. Run this once per device; never reuse the file for another board.

```sh
keydir=$(mktemp -d) && python3 - "$keydir/nvs.bin" <<'PY'
import hashlib
import secrets
import sys

key = secrets.token_bytes(32)
with open(sys.argv[1], "xb") as out:
    out.write(key + hashlib.sha256(key).digest())
PY
```

**The next command permanently programs OTP.** Check that generation succeeded, the same board is connected and `page` still matches the firmware. The start row is the page number times 64. Use `-e` for two bytes per ECC row, low byte first. On page 16 the key occupies rows 1024–1039 and its SHA-256 digest occupies rows 1040–1055.

```sh
test "$page" = 16 && test "$(wc -c < "$keydir/nvs.bin")" -eq 64 &&
    picotool otp load -e -s "$((page * 64))" "$keydir/nvs.bin"
```

Wait for `Verified OK` from picotool's readback. If verification fails, stop and investigate before attempting any further OTP writes. Do not generate a replacement key for a partially written page. After success, remove the host copy and reboot the board. File deletion does not guarantee secure erasure.

```sh
rm "$keydir/nvs.bin" && rmdir "$keydir"
picotool reboot
```

The digest detects incomplete programming. Blank, inaccessible or incomplete records return `{error, key_unavailable}`. A wrong key, invalid payload or incompatible format returns `{error, corrupt}`. There is no plaintext fallback.

OTP programming is irreversible. Check the [RP2350 security guide](https://pip-assets.raspberrypi.com/categories/1214-rp2350/documents/RP-009377-WP-1-Understanding%20RP2350_s%20security%20features.pdf) before provisioning. Keep the page readable by the firmware, protect it against unauthorized reads and writes, and restrict debug and BOOTSEL access. Encryption protects against reading external flash alone. It does not prevent rollback, protect against code running on the device or authenticate separately flashed AVM packs. Any application running on this VM can call the NVS functions.

### libAtomVM build steps for RP2

Build of standard libraries is part of the generic unix build.

From the root of the project:

```shell
$ mkdir build
$ cd build
$ cmake .. -G Ninja
$ ninja
```

### Running tests for RP2

Tests for RP2040 are run on the desktop (or CI) using [rp2040js](https://github.com/wokwi/rp2040js).
Running tests currently require nodejs 20.

Change directory to the `src/platforms/rp2/tests` directory under the AtomVM source tree root:

```shell
$ cd <atomvm-source-tree-root>
$ cd src/platforms/rp2/tests
$
```

Install the emulator and required Javascript dependencies:

```shell
$ npm install
```

We are assuming tests were built as part of regular build of AtomVM. Run them with the commands:

```shell
$ npx tsx run-tests.ts ../build/tests/rp2040_tests.uf2 \
../build/tests/test_erl_sources/rp2040_test_modules.uf2
```

The optional Pico W network test joins `Wokwi-GUEST`, obtains a DHCP lease,
resolves a hostname, synchronizes time over SNTP, and starts an access point.
Install [Wokwi CLI](https://docs.wokwi.com/wokwi-ci/getting-started), set
`WOKWI_CLI_TOKEN`, and run these commands from the repository root:

```shell
$ cmake -S src/platforms/rp2 -B src/platforms/rp2/build.wokwi -G Ninja \
    -DPICO_BOARD=pico_w -DAVM_DISABLE_SMP=ON -DAVM_RP2_WOKWI_TEST=ON
$ cmake --build src/platforms/rp2/build.wokwi --target rp2_wokwi_tests
$ cd src/platforms/rp2/tests
$ wokwi-cli --timeout 420000 --expect-text PICO_SIMTEST_OK \
    --fail-text PICO_SIMTEST_FAIL --diagram-file sim_boards/diagram.pico_w.json .
```

## Building for `emscripten`

Two different builds are possible, depending on link options: for NodeJS and
for the web browser.

### WASM Prerequisites

* [emscripten SDK](https://emscripten.org)
* `cmake`
* Erlang/OTP
* Elixir (optional)

### Building for NodeJS

This is the default. Execute the following commands:

```shell
$ cd src/platforms/emscripten/
$ mkdir build
$ cd build
$ emcmake cmake ..
$ emmake make -j
```

AtomVM can then be invoked as on Generic Unix with node:

```shell
$ node ./src/AtomVM.mjs
```

### Running tests with NodeJS

NodeJS build currently does not have dedicated tests. However, you can run
AtomVM library tests that do not depend on unimplemented APIs.

Build them first by building AtomVM for Generic Unix (see above.)
Then execute the tests with:

```shell
$ cd src/platforms/emscripten/build/
$ node ./src/AtomVM.mjs ../../../../build/tests/libs/eavmlib/test_eavmlib.avm
$ node ./src/AtomVM.mjs ../../../../build/tests/libs/alisp/test_alisp.avm
```

### Building for the web

Execute the following commands:

```shell
$ cd src/platforms/emscripten/
$ mkdir build
$ cd build
$ emcmake cmake .. -DAVM_EMSCRIPTEN_ENV=web
$ emmake make -j
```

### Running tests with Cypress

AtomVM WebAssembly port on the web uses SharedArrayBuffer feature which is
restricted by browsers. Tests require an HTTP server that returns the proper
HTTP headers.

Additionally, tests require [Cypress](https://www.cypress.io). Plus, because of
a current [bug in Cypress](https://github.com/cypress-io/cypress/issues/19912),
tests only run with Chrome-based browsers except Electron (Chromium, Chrome or Edge).

Build first AtomVM for Generic Unix (see above). This will include the web
server.

Then run the web server with:

```shell
$ cd build
$ ./src/AtomVM examples/emscripten/wasm_webserver.avm
```

In another terminal, compile specific test modules that are not part of examples.

```shell
$ cd src/platforms/emscripten/build/
$ make emscripten_erlang_test_modules
```

Then run tests with Cypress with:

```shell
$ cd src/platforms/emscripten/tests/
$ npm install cypress
$ npx cypress run --browser chrome
```

You can alternatively specify: `chromium` or `edge` depending on what is installed.

Alternatively, on Linux, you can run tests with docker:

```shell
$ cd src/platforms/emscripten/tests/
$ docker run --network host -v $PWD:/mnt -w /mnt cypress/included:12.17.1 \
--browser chrome
```

Or you can open Cypress to interactively run selected test suites.

```shell
$ cd src/platforms/emscripten/tests/
$ npm install cypress
$ npx cypress open
```
