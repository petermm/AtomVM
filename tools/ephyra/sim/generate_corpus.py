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

"""Generate the Ephyra embedded-target replay corpus.

Runs the Rust input generator, compiles the shared C replay runner on the host
(using the AtomVM libraries/definitions built by tools/ephyra/build.rs) to
record expected outputs, and emits an EVC1 corpus as a C array.
"""

import argparse
import json
import os
import shlex
import subprocess
import sys
from pathlib import Path


def run(command, *, cwd, env=None):
    display = " ".join(str(arg) for arg in command)
    if len(display) > 160:
        display = display[:157] + "..."
    print("+", display, flush=True)
    subprocess.run(command, cwd=cwd, env=env, check=True)


def cache_value(cache, key):
    prefix = f"{key}:"
    for line in cache.splitlines():
        if line.startswith(prefix):
            _, value = line[len(prefix):].split("=", 1)
            return value
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--out-dir",
        type=Path,
        default=Path(__file__).resolve().parent / "out",
        help="directory for generated corpus files (default: sim/out)",
    )
    args = parser.parse_args()

    sim_dir = Path(__file__).resolve().parent
    repo_root = sim_dir.parents[2]
    manifest_dir = repo_root / "tools" / "ephyra"
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    inputs_path = out_dir / "ephyra_target_inputs.evi"
    corpus_path = out_dir / "ephyra_target_corpus.evc"
    corpus_c_path = out_dir / "ephyra_corpus.c"
    host_runner = out_dir / "host_runner"

    env = os.environ.copy()
    env["EPHYRA_TARGET_INPUTS_OUT"] = str(inputs_path)
    run(
        [
            "cargo",
            "run",
            "--quiet",
            "--manifest-path",
            str(manifest_dir / "Cargo.toml"),
            "--example",
            "target_inputs",
        ],
        cwd=repo_root,
        env=env,
    )

    build_dir = Path(
        env.get(
            "EPHYRA_ATOMVM_BUILD_DIR",
            manifest_dir / "target" / "atomvm-build",
        )
    )
    compile_commands_path = build_dir / "compile_commands.json"
    if not compile_commands_path.is_file():
        sys.exit(
            f"missing {compile_commands_path}; run `cargo build` in {manifest_dir} first"
        )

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
    compile_command = []
    skip_next = False
    for i, token in enumerate(tokens):
        if skip_next:
            skip_next = False
            continue
        if token == "-o":
            skip_next = True
            continue
        if token == "-c" or token.endswith("src/libAtomVM/bitstring.c"):
            continue
        # Drop any relative output/source positions from the CMake rule.
        if token == entry["file"]:
            continue
        # Do not rewrite struct fields like `ji->malloc` in avm_shim.c.
        if "=avm_shim_" in token:
            continue
        compile_command.append(token)

    core_library = (
        build_dir
        / "src"
        / "platforms"
        / "generic_unix"
        / "libAtomVM"
        / "liblibAtomVM.a"
    )
    platform_library_dir = (
        build_dir / "src" / "platforms" / "generic_unix" / "lib"
    )
    platform_libraries = sorted(
        path
        for path in platform_library_dir.glob("liblibAtomVM*.a")
        if path.is_file()
    )
    if not core_library.is_file() or not platform_libraries:
        sys.exit(
            f"AtomVM host libraries missing in {build_dir}; run `cargo build` in {manifest_dir} first"
        )

    link_args = list(compile_command)
    link_args.extend(
        [
            "-std=c11",
            "-DEPHYRA_HOST_MAIN",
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
    mbedtls_found = False
    mbedtls_dir = cache_value(cache, "MbedTLS_DIR")
    if mbedtls_dir is not None:
        mbedtls_lib_dir = Path(mbedtls_dir).parent.parent
        link_args.append(f"-L{mbedtls_lib_dir}")
        mbedtls_found = True
    elif any(line.startswith("MBEDTLS:") for line in cache.splitlines()):
        mbedtls_path = cache_value(cache, "MBEDTLS")
        if mbedtls_path is not None:
            link_args.append(f"-L{Path(mbedtls_path).parent}")
        mbedtls_found = True
    if mbedtls_found:
        link_args.extend(["-lmbedtls", "-lmbedx509", "-lmbedcrypto"])
    if cache_value(cache, "AVM_USE_LIBSODIUM") == "ON":
        sodium_l = subprocess.run(
            ["pkg-config", "--libs", "libsodium"],
            capture_output=True,
            text=True,
            check=False,
        )
        if sodium_l.returncode == 0:
            link_args.extend(shlex.split(sodium_l.stdout))
        else:
            link_args.append("-lsodium")
    link_args.extend(["-lz", "-lm"])
    if sys.platform.startswith("linux"):
        link_args.extend(["-lpthread", "-ldl"])
    elif sys.platform == "darwin":
        link_args.append("-lpthread")

    link_args.extend(["-o", str(host_runner)])
    run(link_args, cwd=repo_root)

    run([str(host_runner), str(inputs_path), str(corpus_path)], cwd=repo_root)

    blob = corpus_path.read_bytes()
    lines = [
        "/* Generated by tools/ephyra/sim/generate_corpus.py. Do not edit. */\n",
        "#include <stddef.h>\n",
        "#include <stdint.h>\n",
        "\n",
        "const uint8_t ephyra_target_corpus[] = {\n",
    ]
    for offset in range(0, len(blob), 16):
        chunk = blob[offset : offset + 16]
        lines.append("    " + ", ".join(f"0x{byte:02x}" for byte in chunk) + ",\n")
    lines.append("};\n")
    lines.append(f"const size_t ephyra_target_corpus_len = {len(blob)};\n")
    corpus_c_path.write_text("".join(lines))
    print(f"Wrote {corpus_c_path} ({len(blob)} bytes)")


if __name__ == "__main__":
    main()
