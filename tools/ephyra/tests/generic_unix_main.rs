//! Files given at startup to the generic_unix VM: its `main` must fail with an
//! exit status when a file is missing, empty or corrupt.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::{encode_module_table_case, ffi, module_table_cases, ModuleTableCase};
use std::ffi::CString;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

const EXIT_FAILURE: i32 = 1;

/// Exit status of the VM for a file with this content, or for a missing file.
fn run_main(content: Option<&[u8]>, ext: &str) -> i32 {
    static MAIN: Mutex<()> = Mutex::new(());
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let _guard = MAIN.lock().unwrap_or_else(|err| err.into_inner());
    let path = std::env::temp_dir().join(format!(
        "ephyra-generic-unix-{}-{}.{ext}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    if let Some(content) = content {
        std::fs::write(&path, content).unwrap();
    }
    let c_path = CString::new(path.to_str().unwrap()).unwrap();
    let status = unsafe { ffi::avm_shim_generic_unix_main(c_path.as_ptr()) };
    if content.is_some() {
        std::fs::remove_file(&path).unwrap();
    }
    status
}

// The generated modules have no start/0, so that the VM never runs them
#[ephyra::test(gen = module_table_cases())]
fn generic_unix_startup_fails_without_a_start_module(case: ModuleTableCase) {
    let beam = encode_module_table_case(&case);
    assert_eq!(run_main(Some(&beam), "beam"), EXIT_FAILURE, "case={case:?}");
}

#[test]
fn generic_unix_startup_rejects_missing_beam() {
    assert_eq!(run_main(None, "beam"), EXIT_FAILURE);
}

#[test]
fn generic_unix_startup_rejects_empty_beam() {
    assert_eq!(run_main(Some(b""), "beam"), EXIT_FAILURE);
}

#[test]
fn generic_unix_startup_rejects_invalid_beam() {
    for content in [&b"FO"[..], b"FOR1", b"not a BEAM file"] {
        assert_eq!(run_main(Some(content), "beam"), EXIT_FAILURE);
    }
}

#[test]
fn generic_unix_startup_rejects_missing_or_empty_avm() {
    assert_eq!(run_main(None, "avm"), EXIT_FAILURE);
    assert_eq!(run_main(Some(b""), "avm"), EXIT_FAILURE);
}

fn module_returning(value: Arg) -> Vec<u8> {
    let mut m = Module::new("startup_probe");
    m.function("start", 0);
    m.op(64, &[value, Arg::X(0)]); // move value, x0
    m.op(19, &[]); // return
    let raw = m.encode();
    if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&raw).expect("jit compile startup_probe")
    } else {
        raw
    }
}

#[test]
fn generic_unix_main_runs_start_module() {
    assert_eq!(run_main(Some(&module_returning(Arg::Atom("ok"))), "beam"), 0);
    assert_eq!(run_main(Some(&module_returning(Arg::Int(0))), "beam"), 0);
    assert_eq!(run_main(Some(&module_returning(Arg::Atom("error"))), "beam"), EXIT_FAILURE);
}

#[test]
fn generic_unix_startup_oom_returns_failure() {
    static MAIN: Mutex<()> = Mutex::new(());
    let _guard = MAIN.lock().unwrap_or_else(|err| err.into_inner());
    let path = std::env::temp_dir().join(format!(
        "ephyra-generic-unix-oom-{}.beam",
        std::process::id()
    ));
    std::fs::write(&path, module_returning(Arg::Atom("ok"))).unwrap();
    let c_path = CString::new(path.to_str().unwrap()).unwrap();
    // fail_at = 1 hits globalcontext_new() directly; previously caused a NULL deref.
    let status = unsafe { ffi::avm_shim_generic_unix_main_with_fail(c_path.as_ptr(), 1) };
    assert_eq!(status, EXIT_FAILURE);
    std::fs::remove_file(&path).unwrap();
}

fn run_argv(args: &[&str], fail_at: i32) -> i32 {
    static ARGV_LOCK: Mutex<()> = Mutex::new(());
    let _guard = ARGV_LOCK.lock().unwrap_or_else(|err| err.into_inner());
    let cstrings: Vec<CString> = args.iter().map(|s| CString::new(*s).unwrap()).collect();
    let mut ptrs: Vec<*mut std::ffi::c_char> = cstrings
        .iter()
        .map(|s| s.as_ptr() as *mut std::ffi::c_char)
        .collect();
    ptrs.push(std::ptr::null_mut());
    unsafe { ffi::avm_shim_generic_unix_main_argv(args.len() as i32, ptrs.as_mut_ptr(), fail_at) }
}

fn make_avm_pack(sections: Vec<atomvm_ephyra::AvmPackSection>) -> Vec<u8> {
    atomvm_ephyra::encode_avmpack(&atomvm_ephyra::AvmPackCase {
        sections,
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: Vec::new(),
    })
}

fn write_temp_file(ext: &str, content: &[u8]) -> std::path::PathBuf {
    static NEXT: AtomicUsize = AtomicUsize::new(10000);
    let path = std::env::temp_dir().join(format!(
        "ephyra-gu-ext-{}-{}.{ext}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    std::fs::write(&path, content).unwrap();
    path
}

#[ephyra::test(gen = atomvm_ephyra::generic_unix_file_cases())]
fn generic_unix_handles_arbitrary_and_mutated_files(case: atomvm_ephyra::GenericUnixFileCase) {
    let ext = if case.is_avm { "avm" } else { "beam" };
    let status = run_main(Some(&case.bytes), ext);
    assert!(
        status == 0 || status == EXIT_FAILURE,
        "unexpected exit status {status} for ext={ext} len={}",
        case.bytes.len()
    );
}

#[test]
fn generic_unix_cli_flags_and_errors() {
    // argc < 2
    assert_eq!(run_argv(&["AtomVM"], 0), EXIT_FAILURE);
    // -h and -v succeed repeatedly (verifying optind/optreset reset)
    assert_eq!(run_argv(&["AtomVM", "-h"], 0), 0);
    assert_eq!(run_argv(&["AtomVM", "-v"], 0), 0);
    assert_eq!(run_argv(&["AtomVM", "-h"], 0), 0);
    assert_eq!(run_argv(&["AtomVM", "-v"], 0), 0);
    // Unknown extension / no extension
    let txt = write_temp_file("txt", b"hello");
    assert_eq!(run_argv(&["AtomVM", txt.to_str().unwrap()], 0), EXIT_FAILURE);
    let _ = std::fs::remove_file(&txt);
    let noext = std::env::temp_dir().join(format!("ephyra-gu-noext-{}", std::process::id()));
    std::fs::write(&noext, b"hello").unwrap();
    assert_eq!(run_argv(&["AtomVM", noext.to_str().unwrap()], 0), EXIT_FAILURE);
    let _ = std::fs::remove_file(&noext);
}

#[test]
fn generic_unix_avm_pack_startup_paths() {
    use atomvm_ephyra::AvmPackSection;
    // Valid .avm pack returning ok
    let ok_pack = make_avm_pack(vec![AvmPackSection {
        name: b"startup_probe.beam".to_vec(),
        flags: 1 | 2, // BEAM_START_FLAG | BEAM_CODE_FLAG
        data: module_returning(Arg::Atom("ok")),
    }]);
    assert_eq!(run_main(Some(&ok_pack), "avm"), 0);

    // Valid .avm pack returning error
    let err_pack = make_avm_pack(vec![AvmPackSection {
        name: b"startup_probe.beam".to_vec(),
        flags: 1 | 2,
        data: module_returning(Arg::Atom("error")),
    }]);
    assert_eq!(run_main(Some(&err_pack), "avm"), EXIT_FAILURE);

    // Valid .avm pack without BEAM_START_FLAG
    let no_start_pack = make_avm_pack(vec![AvmPackSection {
        name: b"startup_probe.beam".to_vec(),
        flags: 2, // BEAM_CODE_FLAG only
        data: module_returning(Arg::Atom("ok")),
    }]);
    assert_eq!(run_main(Some(&no_start_pack), "avm"), EXIT_FAILURE);

    // Valid .avm pack with corrupt BEAM marked BEAM_START_FLAG
    let corrupt_start_pack = make_avm_pack(vec![AvmPackSection {
        name: b"broken.beam".to_vec(),
        flags: 1 | 2,
        data: b"not a valid beam".to_vec(),
    }]);
    assert_eq!(run_main(Some(&corrupt_start_pack), "avm"), EXIT_FAILURE);

    // Multi-file loading: [helper.beam, main.beam]
    let mut helper = Module::new("ephyra_helper");
    helper.function("val", 0);
    helper.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    helper.op(19, &[]);
    let helper_bytes = helper.encode();
    let helper_bytes = if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&helper_bytes).expect("jit compile ephyra_helper")
    } else {
        helper_bytes
    };

    let mut main_mod = Module::new("ephyra_main");
    let val_imp = main_mod.import("ephyra_helper", "val", 0);
    main_mod.function("start", 0);
    main_mod.op(78, &[Arg::U(0), val_imp]); // call_ext_only 0, ephyra_helper:val/0
    let main_bytes = main_mod.encode();
    let main_bytes = if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&main_bytes).expect("jit compile ephyra_main")
    } else {
        main_bytes
    };

    let helper_path = write_temp_file("beam", &helper_bytes);
    let main_path = write_temp_file("beam", &main_bytes);
    assert_eq!(
        run_argv(
            &[
                "AtomVM",
                helper_path.to_str().unwrap(),
                main_path.to_str().unwrap(),
            ],
            0,
        ),
        0
    );

    // Multi-file loading: [helper.avm, main.beam]
    let helper_pack = make_avm_pack(vec![AvmPackSection {
        name: b"ephyra_helper.beam".to_vec(),
        flags: 2,
        data: helper_bytes,
    }]);
    let helper_avm_path = write_temp_file("avm", &helper_pack);
    assert_eq!(
        run_argv(
            &[
                "AtomVM",
                helper_avm_path.to_str().unwrap(),
                main_path.to_str().unwrap(),
            ],
            0,
        ),
        0
    );

    // Multi-file loading: [main.beam, missing.beam] -> failure
    assert_eq!(
        run_argv(
            &["AtomVM", main_path.to_str().unwrap(), "/nonexistent/missing.beam"],
            0,
        ),
        EXIT_FAILURE
    );

    let _ = std::fs::remove_file(&helper_path);
    let _ = std::fs::remove_file(&main_path);
    let _ = std::fs::remove_file(&helper_avm_path);
}

#[test]
fn generic_unix_startup_oom_sweep() {
    use atomvm_ephyra::AvmPackSection;
    let beam = module_returning(Arg::Atom("ok"));
    let pack = make_avm_pack(vec![AvmPackSection {
        name: b"startup_probe.beam".to_vec(),
        flags: 1 | 2,
        data: beam.clone(),
    }]);
    let beam_path = write_temp_file("beam", &beam);
    let avm_path = write_temp_file("avm", &pack);
    for (label, path) in [("beam", &beam_path), ("avm", &avm_path)] {
        for fail_at in 1..=20 {
            let status = run_argv(&["AtomVM", path.to_str().unwrap()], fail_at);
            assert!(
                status == 0 || status == EXIT_FAILURE,
                "{label} fail_at={fail_at} unexpected status={status}"
            );
            if fail_at == 1 {
                assert_eq!(status, EXIT_FAILURE, "{label} fail_at=1 must fail cleanly");
            }
        }
    }
    let _ = std::fs::remove_file(&beam_path);
    let _ = std::fs::remove_file(&avm_path);
}
