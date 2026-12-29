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
    m.encode()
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
