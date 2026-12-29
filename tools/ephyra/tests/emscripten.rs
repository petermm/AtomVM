//! Module loading on the emscripten platform, compiled for the host (see
//! `csrc/emscripten_shim.c`). Files are read from the file system, or
//! downloaded when they do not exist.
#![cfg(emscripten_shim)]

use atomvm_ephyra::{
    encode_module_table_case, ffi, module_table_cases, ModuleCorruption, ModuleTableCase,
};
use std::ffi::{c_void, CString};
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

const EXIT_FAILURE: i32 = 1;

/// Where the platform finds a file.
#[derive(Clone, Copy, Debug)]
enum Source<'a> {
    Local(&'a [u8]),
    Download(&'a [u8]),
    HttpError(u16),
    /// Synchronous downloads are not available on the main thread.
    NoFetch,
}

/// Calls `f` with the path of a file that `source` provides.
fn with_file<T>(source: Source, ext: &str, f: impl FnOnce(&CString) -> T) -> T {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let path: PathBuf = std::env::temp_dir().join(format!(
        "ephyra-emscripten-{}-{}.{ext}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    let (status, body): (u16, &[u8]) = match source {
        Source::Local(data) => {
            std::fs::write(&path, data).unwrap();
            (0, &[])
        }
        Source::Download(data) => (200, data),
        Source::HttpError(status) => (status, b"error page"),
        Source::NoFetch => (0, &[]),
    };
    unsafe { ffi::avm_shim_emscripten_set_fetch(status, body.as_ptr(), body.len()) };
    let result = f(&CString::new(path.to_str().unwrap()).unwrap());
    if matches!(source, Source::Local(_)) {
        std::fs::remove_file(&path).unwrap();
    }
    result
}

/// Loads a module, then uses its atoms as code that runs later would do.
fn load_module(source: Source, atoms: &[Vec<u8>]) -> bool {
    let global: *mut c_void = unsafe { ffi::avm_shim_global_new() };
    assert!(!global.is_null());
    let loaded = with_file(source, "beam", |path| unsafe {
        ffi::avm_shim_emscripten_load_module(global, path.as_ptr())
    });
    for atom in atoms {
        let mut index = 0;
        unsafe {
            ffi::avm_shim_global_insert_atom(global, atom.as_ptr(), atom.len(), true, &mut index)
        };
    }
    unsafe { ffi::avm_shim_global_destroy(global) };
    loaded
}

/// Exit status of the VM when the file is given at startup.
fn run_main(source: Source, ext: &str) -> i32 {
    static MAIN: Mutex<()> = Mutex::new(());
    let _guard = MAIN.lock().unwrap_or_else(|err| err.into_inner());
    with_file(source, ext, |path| unsafe {
        ffi::avm_shim_emscripten_main(path.as_ptr())
    })
}

fn small_case(corruption: Option<ModuleCorruption>) -> ModuleTableCase {
    ModuleTableCase {
        atoms: vec![b"ephyra_module".to_vec(), b"ephyra_function".to_vec()],
        long_format: true,
        imports: vec![],
        exports: vec![[2, 0, 1]],
        locals: None,
        funs: None,
        labels_count: 2,
        code_labels: vec![1],
        corruption,
    }
}

#[ephyra::test(gen = module_table_cases())]
fn emscripten_load_rejects_corrupt_modules(case: ModuleTableCase) {
    let beam = encode_module_table_case(&case);
    for source in [Source::Local(&beam), Source::Download(&beam)] {
        let loaded = load_module(source, &case.atoms);
        assert_eq!(loaded, case.corruption.is_none(), "case={case:?}");
    }
}

// The generated modules have no start/0, so that the VM never runs them
#[ephyra::test(gen = module_table_cases())]
fn emscripten_startup_fails_without_a_start_module(case: ModuleTableCase) {
    let beam = encode_module_table_case(&case);
    let fds_before = count_open_fds();
    for source in [Source::Local(&beam), Source::Download(&beam)] {
        assert_eq!(run_main(source, "beam"), EXIT_FAILURE, "case={case:?}");
    }
    assert_eq!(count_open_fds(), fds_before, "FD leaked in startup without start/0");
}

/// The label is only found to be invalid after the atoms were added.
#[test]
fn emscripten_failed_load_keeps_atoms_valid() {
    let case = small_case(Some(ModuleCorruption::CodeLabel { entry: 0, value: 2 }));
    let beam = encode_module_table_case(&case);
    assert!(!load_module(Source::Local(&beam), &case.atoms));
}

#[test]
fn emscripten_failed_load_of_download_keeps_atoms_valid() {
    let case = small_case(Some(ModuleCorruption::CodeLabel { entry: 0, value: 2 }));
    let beam = encode_module_table_case(&case);
    assert!(!load_module(Source::Download(&beam), &case.atoms));
}

fn count_open_fds() -> usize {
    #[cfg(target_os = "macos")]
    let dir = "/dev/fd";
    #[cfg(not(target_os = "macos"))]
    let dir = "/proc/self/fd";
    std::fs::read_dir(dir).map(|it| it.count()).unwrap_or(0)
}

#[test]
fn emscripten_load_rejects_truncated_files() {
    let case = small_case(None);
    let beam = encode_module_table_case(&case);
    assert!(load_module(Source::Local(&beam), &case.atoms));
    // The last 3 bytes may be padding
    for len in 0..=beam.len() - 4 {
        for source in [Source::Local(&beam[..len]), Source::Download(&beam[..len])] {
            assert!(!load_module(source, &case.atoms), "len={len}");
        }
    }
}

#[test]
fn emscripten_startup_rejects_invalid_beam() {
    assert_eq!(
        run_main(Source::Local(b"not a BEAM file"), "beam"),
        EXIT_FAILURE
    );
}

#[test]
fn emscripten_startup_rejects_failed_download() {
    for ext in ["beam", "avm"] {
        assert_eq!(run_main(Source::HttpError(404), ext), EXIT_FAILURE);
    }
}

#[test]
fn emscripten_startup_rejects_missing_file_on_main_thread() {
    for ext in ["beam", "avm"] {
        assert_eq!(run_main(Source::NoFetch, ext), EXIT_FAILURE);
    }
}
