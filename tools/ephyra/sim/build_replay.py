#!/usr/bin/env python3
# This file is part of AtomVM.
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

"""Compile the standalone Ephyra corpus replay runner (`EPHYRA_REPLAY_MAIN`)
against an existing AtomVM CMake build directory."""

import argparse
import json
import shlex
import subprocess
import sys
from pathlib import Path


def cache_value(cache, key):
    prefix = f"{key}:"
    for line in cache.splitlines():
        if line.startswith(prefix):
            _, value = line[len(prefix) :].split("=", 1)
            return value
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--build-dir",
        type=Path,
        required=True,
        help="AtomVM CMake build directory containing compile_commands.json",
    )
    parser.add_argument(
        "--out",
        type=Path,
        required=True,
        help="output path for the compiled ephyra_replay executable",
    )
    args = parser.parse_args()

    sim_dir = Path(__file__).resolve().parent
    repo_root = sim_dir.parents[2]
    manifest_dir = repo_root / "tools" / "ephyra"
    build_dir = args.build_dir.resolve()
    out_path = args.out.resolve()
    out_path.parent.mkdir(parents=True, exist_ok=True)

    compile_commands_path = build_dir / "compile_commands.json"
    if not compile_commands_path.is_file():
        sys.exit(f"missing {compile_commands_path}")

    compile_commands = json.loads(compile_commands_path.read_text())
    entry = next(
        (
            item
            for item in compile_commands
            if item["file"].endswith("src/libAtomVM/bitstring.c")
        ),
        None,
    )
    if entry is None:
        sys.exit(f"no bitstring.c entry in {compile_commands_path}")

    tokens = shlex.split(entry["command"])
    cmd = []
    skip_next = False
    for token in tokens:
        if skip_next:
            skip_next = False
            continue
        if token == "-o":
            skip_next = True
            continue
        if token == "-c" or token.endswith("src/libAtomVM/bitstring.c"):
            continue
        if token == entry["file"]:
            continue
        # Do not rewrite struct fields like `ji->malloc` in avm_shim.c.
        if "=avm_shim_" in token:
            continue
        cmd.append(token)

    core_library = (
        build_dir
        / "src"
        / "platforms"
        / "generic_unix"
        / "libAtomVM"
        / "liblibAtomVM.a"
    )
    platform_library_dir = build_dir / "src" / "platforms" / "generic_unix" / "lib"
    platform_libraries = sorted(
        path for path in platform_library_dir.glob("liblibAtomVM*.a") if path.is_file()
    )
    if not core_library.is_file() or not platform_libraries:
        sys.exit(f"AtomVM libraries missing in {build_dir}")

    cmd.extend(
        [
            "-std=c11",
            "-DEPHYRA_REPLAY_MAIN",
            f"-I{manifest_dir / 'csrc'}",
            f"-I{repo_root / 'src' / 'libAtomVM'}",
            f"-I{repo_root / 'src' / 'platforms' / 'generic_unix' / 'lib'}",
            f"-I{build_dir / 'src' / 'platforms' / 'generic_unix' / 'libAtomVM'}",
            f"-I{build_dir / 'src' / 'libAtomVM'}",
            str(sim_dir / "ephyra_target_runner.c"),
            str(core_library),
            str(platform_libraries[0]),
        ]
    )

    cache_path = build_dir / "CMakeCache.txt"
    cache = cache_path.read_text() if cache_path.is_file() else ""

    mbedtls_libs_dir = cache_value(cache, "MBEDTLS_LIBRARIES_DIR")
    if mbedtls_libs_dir is not None and Path(mbedtls_libs_dir).is_dir():
        # Match CMake's imported targets. A global -L here also overrides the
        # compiler sysroot's pthread linker script on Xtensa.
        cmd.extend(str(Path(mbedtls_libs_dir) / f"lib{name}.so")
                   for name in ("mbedtls", "mbedx509", "mbedcrypto"))
    else:
        mbedtls_found = False
        mbedtls_dir = cache_value(cache, "MbedTLS_DIR")
        if mbedtls_dir is not None:
            cmd.append(f"-L{Path(mbedtls_dir).parent.parent}")
            mbedtls_found = True
        elif any(line.startswith("MBEDTLS:") for line in cache.splitlines()):
            mbedtls_path = cache_value(cache, "MBEDTLS")
            if mbedtls_path is not None:
                cmd.append(f"-L{Path(mbedtls_path).parent}")
            mbedtls_found = True
        if mbedtls_found:
            cmd.extend(["-lmbedtls", "-lmbedx509", "-lmbedcrypto"])

    if cache_value(cache, "AVM_USE_LIBSODIUM") == "ON":
        sodium_l = subprocess.run(
            ["pkg-config", "--libs", "libsodium"],
            capture_output=True,
            text=True,
            check=False,
        )
        if sodium_l.returncode == 0:
            cmd.extend(shlex.split(sodium_l.stdout))
        else:
            cmd.append("-lsodium")

    zlib_lib = cache_value(cache, "ZLIB_LIBRARY")
    if zlib_lib is not None and Path(zlib_lib).is_file():
        cmd.append(zlib_lib)
    else:
        cmd.append("-lz")

    cmd.append("-lm")
    if sys.platform.startswith("linux"):
        cmd.extend(["-lpthread", "-ldl"])
    elif sys.platform == "darwin" or sys.platform.startswith("freebsd"):
        cmd.append("-lpthread")

    cmd.extend(["-o", str(out_path)])
    print("+", " ".join(cmd), flush=True)
    subprocess.run(cmd, cwd=repo_root, check=True)


if __name__ == "__main__":
    main()
