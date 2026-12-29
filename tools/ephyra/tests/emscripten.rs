//! Module loading on the emscripten platform, compiled for the host (see
//! `csrc/emscripten_shim.c`). Files are read from the file system, or
//! downloaded when they do not exist.
#![cfg(emscripten_shim)]

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::{
    avmpack_corrupt_cases, encode_avmpack, encode_module_table_case, ffi, module_table_cases,
    AvmPackCase, AvmPackCorruptCase, AvmPackSection, ModuleCorruption, ModuleTableCase,
};
use std::ffi::{c_void, CString};
use std::path::PathBuf;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

const EXIT_SUCCESS: i32 = 0;
const EXIT_FAILURE: i32 = 1;
const AVM_OPEN_OK: i32 = 0;
const AVM_OPEN_FAILED_ALLOC: i32 = 1;
const AVM_OPEN_INVALID: i32 = 2;
const AVM_OPEN_CANNOT_OPEN: i32 = 3;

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
fn load_module_info(source: Source, atoms: &[Vec<u8>]) -> Option<(Vec<u8>, usize)> {
    let global: *mut c_void = unsafe { ffi::avm_shim_global_new() };
    assert!(!global.is_null());
    let mut name_buf = [0u8; 256];
    let mut name_len = 0usize;
    let mut exports_count = 0usize;
    let loaded = with_file(source, "beam", |path| unsafe {
        ffi::avm_shim_emscripten_load_module(
            global,
            path.as_ptr(),
            name_buf.as_mut_ptr(),
            name_buf.len(),
            &mut name_len,
            &mut exports_count,
        )
    });
    for atom in atoms {
        let mut index = 0u32;
        let ok = unsafe {
            ffi::avm_shim_global_insert_atom(global, atom.as_ptr(), atom.len(), true, &mut index)
        };
        assert!(ok, "insert atom failed for {atom:?}");
        assert_eq!(
            unsafe { ffi::avm_shim_global_is_atom_equal(global, index, atom.as_ptr(), atom.len()) },
            1,
            "atom text corrupted for {atom:?}"
        );
    }
    unsafe { ffi::avm_shim_global_destroy(global) };
    loaded.then(|| (name_buf[..name_len].to_vec(), exports_count))
}

fn load_module(source: Source, atoms: &[Vec<u8>]) -> bool {
    load_module_info(source, atoms).is_some()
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
    if atomvm_ephyra::avm_no_emu()
        && matches!(case.corruption, Some(ModuleCorruption::CodeLabel { .. }))
    {
        return;
    }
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
    let corruption = if atomvm_ephyra::avm_no_emu() {
        ModuleCorruption::Missing(atomvm_ephyra::ModuleTable::Atoms)
    } else {
        ModuleCorruption::CodeLabel { entry: 0, value: 2 }
    };
    let case = small_case(Some(corruption));
    let beam = encode_module_table_case(&case);
    assert!(!load_module(Source::Local(&beam), &case.atoms));
}

#[test]
fn emscripten_failed_load_of_download_keeps_atoms_valid() {
    let corruption = if atomvm_ephyra::avm_no_emu() {
        ModuleCorruption::Missing(atomvm_ephyra::ModuleTable::Atoms)
    } else {
        ModuleCorruption::CodeLabel { entry: 0, value: 2 }
    };
    let case = small_case(Some(corruption));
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
    let fds_before = count_open_fds();
    assert_eq!(
        load_module_info(Source::Local(&beam), &case.atoms),
        Some((b"ephyra_module".to_vec(), 1))
    );
    assert_eq!(
        load_module_info(Source::Local(&beam), &case.atoms),
        Some((b"ephyra_module".to_vec(), 1))
    );
    let fds_after = count_open_fds();
    assert_eq!(fds_after, fds_before, "local file load leaked open FD");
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

fn start_module_returning(value: Arg) -> Vec<u8> {
    let mut m = Module::new("emscripten_start_probe");
    m.function("start", 0);
    m.op(64, &[value, Arg::X(0)]); // move value, x0
    m.op(19, &[]); // return
    m.encode()
}

fn make_avm_pack(beam: &[u8]) -> Vec<u8> {
    encode_avmpack(&AvmPackCase {
        sections: vec![AvmPackSection {
            name: b"emscripten_start_probe.beam".to_vec(),
            flags: 1 | 2, // BEAM_START_FLAG | BEAM_CODE_FLAG
            data: beam.to_vec(),
        }],
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: Vec::new(),
    })
}

fn open_avm(source: Source, fail_at: i32) -> (i32, u32, bool, i64) {
    let is_local = matches!(source, Source::Local(_));
    let mut result = -1i32;
    let mut size = 0u32;
    let mut fail_hit = false;
    let mut block_delta = 0i64;
    let ok = with_file(source, "avm", |path| unsafe {
        ffi::avm_shim_emscripten_open_avm(
            path.as_ptr(),
            is_local,
            fail_at,
            &mut result,
            &mut size,
            &mut fail_hit,
            &mut block_delta,
        )
    });
    assert!(ok, "avm_shim_emscripten_open_avm failed");
    (result, size, fail_hit, block_delta)
}

fn open_fetch_count() -> i32 {
    unsafe { ffi::avm_shim_emscripten_open_fetch_count() }
}

fn model_avmpack_is_complete(pack: &[u8]) -> bool {
    const MAGIC: [u8; 24] = [
        0x23, 0x21, 0x2f, 0x75, 0x73, 0x72, 0x2f, 0x62, 0x69, 0x6e, 0x2f, 0x65, 0x6e, 0x76, 0x20,
        0x41, 0x74, 0x6f, 0x6d, 0x56, 0x4d, 0x0a, 0x00, 0x00,
    ];
    if pack.len() < 40 || (pack.len() & 3) != 0 || pack[..24] != MAGIC {
        return false;
    }
    let off = pack.len() - 16;
    let sz = u32::from_be_bytes(pack[off..off + 4].try_into().unwrap());
    let flags = u32::from_be_bytes(pack[off + 4..off + 8].try_into().unwrap());
    let name = &pack[off + 12..off + 16];
    sz == 0
        && flags == 0
        && (name[0] == b'e' || name[0] == b'E')
        && (name[1] == b'n' || name[1] == b'N')
        && (name[2] == b'd' || name[2] == b'D')
        && name[3] == 0
}

#[test]
fn emscripten_open_avm_valid_and_oom() {
    let beam = start_module_returning(Arg::Atom("ok"));
    let pack = make_avm_pack(&beam);
    let fds_before = count_open_fds();

    // Valid Local
    let (res, size, _, delta) = open_avm(Source::Local(&pack), 0);
    assert_eq!(res, AVM_OPEN_OK);
    assert_eq!(size, pack.len() as u32);
    assert_eq!(delta, 0, "Local open_avm leaked memory");

    // Valid Download (fetch buffer is intentionally kept live by const_avm_pack on OK)
    let fetches_before = open_fetch_count();
    let (res, size, _, _) = open_avm(Source::Download(&pack), 0);
    assert_eq!(res, AVM_OPEN_OK);
    assert_eq!(size, pack.len() as u32);
    assert_eq!(open_fetch_count(), fetches_before + 1);

    // Local OOM sweep
    let mut saw_cannot_open = false;
    let mut saw_failed_alloc = false;
    let mut saw_local_ok = false;
    for fail_at in 1..=16 {
        let (res, _, hit, delta) = open_avm(Source::Local(&pack), fail_at);
        assert_eq!(delta, 0, "Local OOM leak at fail_at={fail_at}");
        if hit {
            assert!(
                res == AVM_OPEN_CANNOT_OPEN || res == AVM_OPEN_FAILED_ALLOC,
                "unexpected Local OOM res={res} at fail_at={fail_at}"
            );
            saw_cannot_open |= res == AVM_OPEN_CANNOT_OPEN;
            saw_failed_alloc |= res == AVM_OPEN_FAILED_ALLOC;
        } else {
            assert_eq!(res, AVM_OPEN_OK);
            saw_local_ok = true;
        }
    }
    assert!(saw_cannot_open && saw_failed_alloc && saw_local_ok);

    // Download OOM sweep: every failure must close the fetch and leak nothing.
    let mut saw_dl_failed_alloc = false;
    let mut saw_dl_ok = false;
    for fail_at in 1..=16 {
        let fb = open_fetch_count();
        let (res, _, hit, _) = open_avm(Source::Download(&pack), fail_at);
        if hit {
            assert_eq!(res, AVM_OPEN_FAILED_ALLOC, "Download OOM res={res} fail_at={fail_at}");
            assert_eq!(open_fetch_count(), fb, "Download OOM leaked fetch at fail_at={fail_at}");
            saw_dl_failed_alloc = true;
        } else {
            assert_eq!(res, AVM_OPEN_OK);
            saw_dl_ok = true;
        }
    }
    assert!(saw_dl_failed_alloc && saw_dl_ok);

    // HttpError and NoFetch (warm up once for libc's lazy stdout buffer from printf)
    let _ = open_avm(Source::HttpError(404), 0);
    for src in [Source::HttpError(404), Source::NoFetch] {
        let fb = open_fetch_count();
        let (res, _, _, delta) = open_avm(src, 0);
        assert_eq!(res, AVM_OPEN_CANNOT_OPEN);
        assert_eq!(delta, 0);
        assert_eq!(open_fetch_count(), fb);
    }

    assert_eq!(count_open_fds(), fds_before, "FD leaked in open_avm");
}

#[ephyra::test(gen = avmpack_corrupt_cases())]
fn emscripten_open_avm_rejects_corrupt_and_truncated(case: AvmPackCorruptCase) {
    let expected_ok = model_avmpack_is_complete(&case.bytes);
    let fds_before = count_open_fds();

    let (res_local, _, _, delta_local) = open_avm(Source::Local(&case.bytes), 0);
    if expected_ok {
        assert_eq!(res_local, AVM_OPEN_OK, "case={case:?}");
    } else {
        assert_eq!(res_local, AVM_OPEN_INVALID, "case={case:?}");
    }
    assert_eq!(delta_local, 0, "Local leak for case={case:?}");

    let fb = open_fetch_count();
    let (res_dl, _, _, _) = open_avm(Source::Download(&case.bytes), 0);
    if expected_ok {
        assert_eq!(res_dl, AVM_OPEN_OK, "case={case:?}");
    } else {
        assert_eq!(res_dl, AVM_OPEN_INVALID, "case={case:?}");
        assert_eq!(open_fetch_count(), fb, "Download leaked fetch for case={case:?}");
    }

    assert_eq!(count_open_fds(), fds_before, "FD leak for case={case:?}");
}

#[test]
fn emscripten_startup_runs_valid_start_module() {
    let raw_beam = start_module_returning(Arg::Atom("ok"));
    let beam = if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&raw_beam).expect("jit compile start module")
    } else {
        raw_beam
    };
    let pack = make_avm_pack(&beam);
    let fds_before = count_open_fds();

    assert_eq!(run_main(Source::Local(&beam), "beam"), EXIT_SUCCESS);
    assert_eq!(run_main(Source::Download(&beam), "beam"), EXIT_SUCCESS);
    assert_eq!(run_main(Source::Local(&pack), "avm"), EXIT_SUCCESS);
    assert_eq!(run_main(Source::Download(&pack), "avm"), EXIT_SUCCESS);

    assert_eq!(count_open_fds(), fds_before, "FD leaked running valid start/0");
}

#[test]
fn emscripten_startup_rejects_unknown_extensions() {
    let fds_before = count_open_fds();
    for ext in ["txt", "foo"] {
        assert_eq!(run_main(Source::Local(b"hello"), ext), EXIT_FAILURE);
    }
    let noext = std::env::temp_dir().join(format!("ephyra-emscripten-noext-{}", std::process::id()));
    std::fs::write(&noext, b"hello").unwrap();
    let c_path = CString::new(noext.to_str().unwrap()).unwrap();
    let status = unsafe { ffi::avm_shim_emscripten_main(c_path.as_ptr()) };
    std::fs::remove_file(&noext).unwrap();
    assert_eq!(status, EXIT_FAILURE);
    assert_eq!(count_open_fds(), fds_before, "FD leaked on unknown extensions");
}
