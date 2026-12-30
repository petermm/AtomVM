//! Build AtomVM's host runtime (libAtomVM and the generic_unix platform
//! library) into a dedicated CMake build directory, compiled with
//! AddressSanitizer and UBSan by default, and compile the C shim that Rust
//! calls. The AtomVM CMake build itself is left alone.

use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

fn command_in_path(name: &str) -> bool {
    env::var_os("PATH")
        .map(|paths| {
            env::split_paths(&paths).any(|dir| {
                let candidate = dir.join(name);
                candidate.is_file()
            })
        })
        .unwrap_or(false)
}

fn cmake_cache_value(cache: &str, key: &str) -> Option<String> {
    let prefix = format!("{key}:");
    cache.lines().find_map(|line| {
        let rest = line.strip_prefix(&prefix)?;
        let (_, value) = rest.split_once('=')?;
        Some(value.to_string())
    })
}

/// Whether rustc is instrumenting Rust code with LLVM coverage. Combining it
/// with C instrumentation is not supported: rustc's profile runtime and the
/// clang 21 profile runtime use incompatible record layouts and both register
/// at exit, which crashes when writing the profile.
fn rust_is_instrumented() -> bool {
    let encoded = env::var("CARGO_ENCODED_RUSTFLAGS").unwrap_or_default();
    let flags: Vec<&str> = encoded.split('\x1f').collect();
    let mut enabled = false;
    let mut i = 0;
    while i < flags.len() {
        let flag = flags[i];
        let value = if let Some(rest) = flag.strip_prefix("-Cinstrument-coverage") {
            Some(rest)
        } else if flag == "-C"
            && flags
                .get(i + 1)
                .is_some_and(|next| next.starts_with("instrument-coverage"))
        {
            i += 1;
            Some(&flags[i]["instrument-coverage".len()..])
        } else {
            None
        };
        if let Some(value) = value {
            let value = value.trim_start_matches('=').to_ascii_lowercase();
            enabled = !matches!(value.as_str(), "no" | "off" | "false" | "n" | "0");
        }
        i += 1;
    }
    enabled
}

fn clang_runtime_file(compiler: &str, name: &str) -> PathBuf {
    let resource_dir = Command::new(compiler)
        .arg("-print-resource-dir")
        .output()
        .ok()
        .map(|out| String::from_utf8_lossy(&out.stdout).trim().to_string())
        .filter(|dir| !dir.is_empty())
        .unwrap_or_else(|| panic!("failed to query clang resource directory"));
    let path = PathBuf::from(resource_dir).join("lib/darwin").join(name);
    if !path.is_file() {
        panic!(
            "clang runtime not found at {} (is `{compiler}` clang?)",
            path.display()
        );
    }
    path
}

fn run(command: &mut Command, what: &str) {
    let status = command
        .status()
        .unwrap_or_else(|err| panic!("failed to start {what}: {err}"));
    if !status.success() {
        panic!("{what} failed with {status}");
    }
}

/// Compiles the JIT compiler, and the module that runs it for the tests.
fn build_jit(manifest_dir: &Path, atomvm_root: &Path) {
    let source_dir = atomvm_root.join("libs/jit/src");
    let server = manifest_dir.join("erlang/ephyra_jit.erl");
    println!("cargo:rerun-if-changed={}", source_dir.display());
    println!("cargo:rerun-if-changed={}", server.display());
    let mut sources: Vec<PathBuf> = fs::read_dir(&source_dir)
        .unwrap_or_else(|err| panic!("failed to read {}: {err}", source_dir.display()))
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .filter(|path| path.extension().is_some_and(|extension| extension == "erl"))
        .collect();
    sources.push(server);
    let beams = PathBuf::from(env::var_os("OUT_DIR").unwrap()).join("jit");
    fs::create_dir_all(&beams).expect("failed to create the directory of the JIT compiler");
    let mut erlc = Command::new("erlc");
    // Fail on native registers that are never freed
    erlc.arg("-DJIT_ASSERT");
    erlc.arg("-I").arg(atomvm_root.join("libs/jit/include"));
    erlc.arg("-I").arg(atomvm_root.join("libs/include"));
    erlc.arg("-o").arg(&beams).args(&sources);
    run(&mut erlc, "erlc");
    println!("cargo:rustc-env=EPHYRA_JIT_BEAMS={}", beams.display());
}

fn main() {
    let manifest_dir = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap());
    let atomvm_root = manifest_dir
        .ancestors()
        .skip(1)
        .find(|dir| dir.join("src/libAtomVM/bitstring.c").is_file())
        .expect("ephyra crate must live inside the AtomVM repository")
        .to_path_buf();

    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=csrc");
    println!(
        "cargo:rerun-if-changed={}",
        atomvm_root.join("src/libAtomVM").display()
    );
    println!(
        "cargo:rerun-if-changed={}",
        atomvm_root.join("src/platforms/generic_unix/lib").display()
    );
    println!(
        "cargo:rerun-if-changed={}",
        atomvm_root
            .join("src/platforms/generic_unix/main.c")
            .display()
    );
    println!(
        "cargo:rerun-if-changed={}",
        atomvm_root.join("src/platforms/emscripten/src").display()
    );
    println!("cargo:rustc-check-cfg=cfg(emscripten_shim)");
    build_jit(&manifest_dir, &atomvm_root);
    for var in [
        "CC",
        "EPHYRA_ATOMVM_BUILD_DIR",
        "EPHYRA_ATOMVM_CMAKE_ARGS",
        "EPHYRA_ATOMVM_NO_SANITIZE",
        "CMAKE_GENERATOR",
        "CMAKE_PREFIX_PATH",
        "CARGO_FEATURE_COVERAGE",
        "CARGO_ENCODED_RUSTFLAGS",
    ] {
        println!("cargo:rerun-if-env-changed={var}");
    }

    let build_dir = env::var_os("EPHYRA_ATOMVM_BUILD_DIR")
        .map(PathBuf::from)
        .unwrap_or_else(|| manifest_dir.join("target/atomvm-build"));
    let sanitize = env::var_os("EPHYRA_ATOMVM_NO_SANITIZE").is_none();
    let coverage = env::var_os("CARGO_FEATURE_COVERAGE").is_some();
    let rust_instrumented = rust_is_instrumented();
    if coverage && rust_instrumented {
        panic!(
            "the `coverage` feature instruments AtomVM's C code with clang and links \
             clang's profile runtime; building with RUSTFLAGS=\"-C instrument-coverage\" \
             as well links a second, incompatible LLVM profile runtime. Drop one of them."
        );
    }

    let compiler = env::var("CC").unwrap_or_else(|_| {
        if command_in_path("clang") {
            "clang".to_string()
        } else {
            "cc".to_string()
        }
    });

    let mut cflags = Vec::new();
    if sanitize {
        cflags.extend([
            "-fsanitize=address,undefined".to_string(),
            "-fno-sanitize-recover=all".to_string(),
            "-fno-omit-frame-pointer".to_string(),
        ]);
    }
    if coverage {
        cflags.extend([
            "-fprofile-instr-generate".to_string(),
            "-fcoverage-mapping".to_string(),
            // Do not emit mapping entries for unused static inline definitions
            // from headers: llvm-cov otherwise reports their uninstantiated
            // source lines as missed coverage.
            "-mllvm".to_string(),
            "-limited-coverage-experimental=true".to_string(),
        ]);
    }
    cflags.extend([
        "-Dmalloc=avm_shim_malloc".to_string(),
        "-Dcalloc=avm_shim_calloc".to_string(),
        "-Drealloc=avm_shim_realloc".to_string(),
        "-Dstrdup=avm_shim_strdup".to_string(),
    ]);
    cflags.push("-g".to_string());

    let extra_cmake = env::var("EPHYRA_ATOMVM_CMAKE_ARGS").unwrap_or_default();
    let has_cmake_var = |name: &str| {
        extra_cmake.split_whitespace().any(|arg| {
            arg.strip_prefix("-D")
                .and_then(|rest| rest.split_once('='))
                .is_some_and(|(k, _)| k.split(':').next() == Some(name))
        })
    };
    let jit_enabled = extra_cmake.split_whitespace().any(|arg| {
        arg.strip_prefix("-D")
            .and_then(|rest| rest.split_once('='))
            .is_some_and(|(k, v)| {
                k.split(':').next() == Some("AVM_DISABLE_JIT")
                    && matches!(v.to_ascii_uppercase().as_str(), "OFF" | "0" | "FALSE" | "NO")
            })
    });

    let mut configure = Command::new("cmake");
    configure
        .arg("-S")
        .arg(&atomvm_root)
        .arg("-B")
        .arg(&build_dir)
        .arg("-DCMAKE_BUILD_TYPE=Debug")
        .arg("-DAVM_BUILD_RUNTIME_ONLY=ON")
        .arg("-DCMAKE_EXPORT_COMPILE_COMMANDS=ON")
        .arg(format!("-DCMAKE_C_COMPILER={compiler}"))
        .arg(format!("-DCMAKE_C_FLAGS={}", cflags.join(" ")));
    if !has_cmake_var("AVM_DISABLE_JIT") {
        configure.arg("-DAVM_DISABLE_JIT=ON");
    }
    // Modules run in the interpreter, or as native code if they have it.
    // AtomVM errors if both AVM_DISABLE_JIT=OFF and AVM_ENABLE_PRECOMPILED=ON.
    if !has_cmake_var("AVM_ENABLE_PRECOMPILED") && !jit_enabled {
        configure.arg("-DAVM_ENABLE_PRECOMPILED=ON");
    }
    if !has_cmake_var("AVM_DISABLE_JIT_DWARF") {
        configure.arg("-DAVM_DISABLE_JIT_DWARF=ON");
    }

    if env::var_os("CMAKE_GENERATOR").is_none() && command_in_path("ninja") {
        configure.arg("-G").arg("Ninja");
    }
    if env::var_os("CMAKE_PREFIX_PATH").is_none() {
        // The host build often finds a Homebrew MbedTLS through this prefix;
        // it is optional, AtomVM builds without MbedTLS too.
        for prefix in ["/opt/homebrew/opt/mbedtls@3", "/usr/local/opt/mbedtls@3"] {
            if Path::new(prefix).is_dir() {
                configure.arg(format!("-DCMAKE_PREFIX_PATH={prefix}"));
                break;
            }
        }
    }
    let has_libsodium_flag = has_cmake_var("AVM_USE_LIBSODIUM");
    let pkg_has_libsodium = !has_libsodium_flag
        && Command::new("pkg-config")
            .args(["--exists", "libsodium"])
            .status()
            .is_ok_and(|s| s.success());
    if pkg_has_libsodium {
        configure.arg("-DAVM_USE_LIBSODIUM=ON");
    }
    if !extra_cmake.is_empty() {
        for arg in extra_cmake.split_whitespace() {
            configure.arg(arg);
        }
    }
    run(&mut configure, "CMake configure");

    let uname = Command::new("uname")
        .arg("-s")
        .output()
        .expect("failed to run uname -s");
    let os_name = String::from_utf8_lossy(&uname.stdout).trim().to_string();
    let uname = Command::new("uname")
        .arg("-m")
        .output()
        .expect("failed to run uname -m");
    let arch = String::from_utf8_lossy(&uname.stdout).trim().to_string();
    let platform_lib_target = format!("libAtomVM{os_name}-{arch}");

    let mut build = Command::new("cmake");
    build
        .arg("--build")
        .arg(&build_dir)
        .arg("--target")
        .arg("libAtomVM")
        .arg(&platform_lib_target)
        .arg("--parallel");
    run(&mut build, "CMake build");

    let core_lib = build_dir.join("src/platforms/generic_unix/libAtomVM/liblibAtomVM.a");
    let platform_dir = build_dir.join("src/platforms/generic_unix/lib");
    let platform_lib = fs::read_dir(&platform_dir)
        .unwrap_or_else(|err| panic!("failed to read {}: {err}", platform_dir.display()))
        .filter_map(Result::ok)
        .map(|entry| entry.path())
        .find(|path| {
            path.extension().and_then(|e| e.to_str()) == Some("a")
                && path
                    .file_name()
                    .and_then(|n| n.to_str())
                    .is_some_and(|name| name.starts_with("liblibAtomVM"))
        })
        .unwrap_or_else(|| panic!("platform library not found in {}", platform_dir.display()));

    let cache = fs::read_to_string(build_dir.join("CMakeCache.txt")).unwrap_or_default();
    let target_os = env::var("CARGO_CFG_TARGET_OS").unwrap_or_default();

    if target_os == "linux" {
        println!("cargo:rustc-link-arg=-Wl,--start-group");
    }
    println!("cargo:rustc-link-arg={}", core_lib.display());
    println!("cargo:rustc-link-arg={}", platform_lib.display());
    if target_os == "linux" {
        println!("cargo:rustc-link-arg=-Wl,--end-group");
    }

    println!("cargo:rustc-link-lib=m");
    // Use link-arg for archive dependencies: rustc puts link-lib before the
    // AtomVM archives, where --as-needed can discard them too early.
    println!("cargo:rustc-link-arg=-lz");
    if target_os == "linux" {
        println!("cargo:rustc-link-lib=pthread");
        println!("cargo:rustc-link-lib=dl");
    } else if target_os == "freebsd" {
        println!("cargo:rustc-link-lib=pthread");
    }

    // Directory that holds the MbedTLS `lib` and `include` directories
    let mut mbedtls_prefix: Option<PathBuf> = None;
    if let Some(mbedtls_dir) = cmake_cache_value(&cache, "MbedTLS_DIR") {
        let dir = PathBuf::from(mbedtls_dir);
        if let Some(lib_dir) = dir.parent().and_then(Path::parent) {
            println!("cargo:rustc-link-search=native={}", lib_dir.display());
            mbedtls_prefix = lib_dir.parent().map(Path::to_path_buf);
        }
        println!("cargo:rustc-link-arg=-lmbedtls");
        println!("cargo:rustc-link-arg=-lmbedx509");
        println!("cargo:rustc-link-arg=-lmbedcrypto");
    } else if cache.lines().any(|line| line.starts_with("MBEDTLS:")) {
        if let Some(mbedtls) = cmake_cache_value(&cache, "MBEDTLS") {
            if let Some(lib_dir) = Path::new(&mbedtls).parent() {
                println!("cargo:rustc-link-search=native={}", lib_dir.display());
                mbedtls_prefix = lib_dir.parent().map(Path::to_path_buf);
            }
        }
        println!("cargo:rustc-link-arg=-lmbedtls");
        println!("cargo:rustc-link-arg=-lmbedx509");
        println!("cargo:rustc-link-arg=-lmbedcrypto");
    }

    let mut libsodium_includes: Vec<PathBuf> = Vec::new();
    let use_libsodium = cmake_cache_value(&cache, "AVM_USE_LIBSODIUM").as_deref() == Some("ON");
    println!("cargo:rustc-check-cfg=cfg(has_libsodium)");
    if use_libsodium {
        if let Ok(out) = Command::new("pkg-config")
            .args(["--libs-only-L", "libsodium"])
            .output()
        {
            for tok in String::from_utf8_lossy(&out.stdout).split_whitespace() {
                if let Some(dir) = tok.strip_prefix("-L") {
                    println!("cargo:rustc-link-search=native={dir}");
                }
            }
        }
        if let Ok(out) = Command::new("pkg-config")
            .args(["--libs-only-l", "libsodium"])
            .output()
        {
            for tok in String::from_utf8_lossy(&out.stdout).split_whitespace() {
                if tok.starts_with("-l") {
                    println!("cargo:rustc-link-arg={tok}");
                }
            }
        }
        if let Ok(out) = Command::new("pkg-config")
            .args(["--cflags-only-I", "libsodium"])
            .output()
        {
            for tok in String::from_utf8_lossy(&out.stdout).split_whitespace() {
                if let Some(dir) = tok.strip_prefix("-I") {
                    libsodium_includes.push(PathBuf::from(dir));
                }
            }
        }
        println!("cargo:rustc-cfg=has_libsodium");
    }

    if sanitize {
        println!("cargo:rustc-link-arg=-fsanitize=address,undefined");
        println!("cargo:rustc-link-arg=-fno-sanitize-recover=all");
        if target_os == "macos" {
            // rustc links with -nodefaultlibs on macOS, so the clang driver
            // does not add its sanitizer runtime for the -fsanitize link arg.
            let runtime = clang_runtime_file(&compiler, "libclang_rt.asan_osx_dynamic.dylib");
            println!("cargo:rustc-link-arg={}", runtime.display());
            println!(
                "cargo:rustc-link-arg=-Wl,-rpath,{}",
                runtime.parent().unwrap().display()
            );
        }
    }
    if coverage {
        println!("cargo:rustc-link-arg=-fprofile-instr-generate");
        if target_os == "macos" {
            let runtime = clang_runtime_file(&compiler, "libclang_rt.profile_osx.a");
            println!("cargo:rustc-link-arg={}", runtime.display());
        }
    }

    // Reuse the exact preprocessor definitions AtomVM compiled `bitstring.c`
    // with, so structures and feature macros have the same layout in the shim.
    let compile_commands_path = build_dir.join("compile_commands.json");
    let mut defines: Vec<String> = Vec::new();
    if let Ok(commands) = fs::read_to_string(&compile_commands_path) {
        let mut current_command: Option<&str> = None;
        for line in commands.lines() {
            if let Some(rest) = line.split_once("\"command\":") {
                let command = rest.1.trim().trim_end_matches(',');
                current_command = Some(command);
            }
            if let Some(rest) = line.split_once("\"file\":") {
                let file = rest.1.trim().trim_end_matches(',');
                if file.contains("src/libAtomVM/bitstring.c") {
                    if let Some(command) = current_command {
                        for token in command.split_whitespace() {
                            if token.starts_with("-D") {
                                let define = token.trim_matches('"');
                                if !defines.iter().any(|d| d == define) {
                                    defines.push(define.to_string());
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    if defines.is_empty() {
        panic!(
            "could not read compiler definitions for src/libAtomVM/bitstring.c from {}; \
             use a CMake generator that exports compile_commands.json (Ninja or Unix Makefiles)",
            compile_commands_path.display()
        );
    }

    println!("cargo:rustc-check-cfg=cfg(has_mbedtls)");
    if defines.iter().any(|d| d == "-DATOMVM_HAS_MBEDTLS") {
        println!("cargo:rustc-cfg=has_mbedtls");
    }

    let version_header_path = build_dir.join("src/platforms/generic_unix/libAtomVM/avm_version.h");
    let version_header = fs::read_to_string(&version_header_path)
        .unwrap_or_else(|err| panic!("failed to read {}: {err}", version_header_path.display()));
    let version_define = |name: &str| -> String {
        version_header
            .lines()
            .find_map(|line| {
                let rest = line.trim().strip_prefix("#define ")?.strip_prefix(name)?;
                rest.trim().strip_prefix('"')?.strip_suffix('"').map(str::to_string)
            })
            .unwrap_or_else(|| panic!("{name} is not defined in {}", version_header_path.display()))
    };
    println!(
        "cargo:rustc-env=EPHYRA_ATOMVM_VERSION={}",
        version_define("ATOMVM_VERSION")
    );
    println!(
        "cargo:rustc-env=EPHYRA_SYSTEM_ARCHITECTURE_STRING={}",
        version_define("SYSTEM_ARCHITECTURE_STRING")
    );
    let has_define = |name: &str| defines.iter().any(|d| d == name);
    let floatsize = if has_define("-DAVM_USE_SINGLE_PRECISION") {
        4
    } else {
        8
    };
    println!("cargo:rustc-env=EPHYRA_AVM_FLOATSIZE={floatsize}");
    println!(
        "cargo:rustc-env=EPHYRA_AVM_NO_SMP={}",
        u8::from(has_define("-DAVM_NO_SMP"))
    );
    println!(
        "cargo:rustc-env=EPHYRA_AVM_NO_EMU={}",
        u8::from(has_define("-DAVM_NO_EMU"))
    );
    println!(
        "cargo:rustc-env=EPHYRA_AVM_NO_JIT={}",
        u8::from(has_define("-DAVM_NO_JIT"))
    );
    println!(
        "cargo:rustc-env=EPHYRA_AVM_NO_JIT_DWARF={}",
        u8::from(has_define("-DAVM_NO_JIT_DWARF"))
    );
    let mut shim = cc::Build::new();
    shim.file(manifest_dir.join("csrc/avm_shim.c"))
        .include(atomvm_root.join("src/platforms/generic_unix/lib"))
        .flag("-std=c11")
        .warnings(true);
    if use_libsodium {
        shim.define("HAVE_LIBSODIUM", None);
        for inc in &libsodium_includes {
            shim.include(inc);
        }
    }
    let mut probe = cc::Build::new();
    probe.compiler(&compiler).file(manifest_dir.join("csrc/crypto_features.c"));
    if let Some(prefix) = &mbedtls_prefix {
        probe.include(prefix.join("include"));
    }
    if use_libsodium {
        probe.define("HAVE_LIBSODIUM", None).includes(&libsodium_includes);
    }
    for define in &defines {
        probe.flag(define);
    }
    let features = probe.expand();
    let features = String::from_utf8_lossy(&features);
    for feature in ["has_ecdsa", "has_x448", "has_mlkem768", "mbedtls_v2"] {
        println!("cargo:rustc-check-cfg=cfg({feature})");
        if features.lines().any(|line| line.trim() == feature) {
            println!("cargo:rustc-cfg={feature}");
        }
    }
    let mut generic_unix_shim = cc::Build::new();
    generic_unix_shim
        .file(manifest_dir.join("csrc/generic_unix_shim.c"))
        .file(manifest_dir.join("csrc/net_shim.c"))
        .include(atomvm_root.join("src"))
        .include(atomvm_root.join("src/platforms/generic_unix/lib"))
        .flag("-std=gnu11")
        .warnings(false);
    let mut shims = vec![(shim, "avm_shim"), (generic_unix_shim, "generic_unix_shim")];
    // The emscripten platform needs the MbedTLS headers
    if let Some(prefix) = mbedtls_prefix {
        let mut shim = cc::Build::new();
        shim.file(manifest_dir.join("csrc/emscripten_shim.c"))
            .include(manifest_dir.join("csrc/emscripten_stub"))
            .include(atomvm_root.join("src"))
            .include(atomvm_root.join("src/platforms/emscripten/src/lib"))
            .include(prefix.join("include"))
            .flag("-std=gnu11")
            .warnings(false);
        shims.push((shim, "emscripten_shim"));
        println!("cargo:rustc-cfg=emscripten_shim");
    }
    for (mut shim, name) in shims {
        shim.compiler(&compiler)
            .include(atomvm_root.join("src/libAtomVM"))
            .include(build_dir.join("src/platforms/generic_unix/libAtomVM"))
            .include(build_dir.join("src/libAtomVM"));
        for define in &defines {
            if !define.contains("=avm_shim_") {
                shim.flag(define);
            }
        }
        if sanitize {
            shim.flag("-fsanitize=address,undefined")
                .flag("-fno-sanitize-recover=all")
                .flag("-fno-omit-frame-pointer");
        }
        if coverage {
            shim.flag("-fprofile-instr-generate")
                .flag("-fcoverage-mapping")
                .flag("-mllvm")
                .flag("-limited-coverage-experimental=true");
        }
        shim.flag("-g").compile(name);
    }
}
