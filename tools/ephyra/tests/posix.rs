//! Properties for the NIFs of `src/libAtomVM/posix_nifs.c`.
//!
//! Each sequence of calls runs in a directory, and the matching system calls
//! run in another one. The results must be the same, and no file may be left
//! open.

use atomvm_ephyra::posix::{encode_posix_case, posix_cases, Op, Path, PathForm, PosixCase, Step, SLOTS};
use atomvm_ephyra::{ffi, parse_compare_desc_prefix, CompareTerm};
use std::ffi::{CStr, CString};
use std::io::Error;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Mutex, MutexGuard};

/// The file descriptors of the process are counted
fn lock() -> MutexGuard<'static, ()> {
    static LOCK: Mutex<()> = Mutex::new(());
    LOCK.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// An empty directory, that is removed even if modes do not allow it.
struct TestDir(String);

impl TestDir {
    fn new() -> Self {
        static COUNT: AtomicU32 = AtomicU32::new(0);
        let count = COUNT.fetch_add(1, Ordering::Relaxed);
        let name = format!("ephyra-posix-{}-{count:08}", std::process::id());
        let path = std::env::temp_dir().join(name).to_str().unwrap().to_string();
        std::fs::create_dir(&path).expect("failed to create the directory of the test");
        TestDir(path)
    }
}

fn make_removable(path: &std::path::Path) {
    use std::os::unix::fs::PermissionsExt;
    let _ = std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o700));
    for entry in std::fs::read_dir(path).into_iter().flatten().flatten() {
        if entry.file_type().is_ok_and(|t| t.is_dir()) {
            make_removable(&entry.path());
        }
    }
}

impl Drop for TestDir {
    fn drop(&mut self) {
        make_removable(self.0.as_ref());
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[derive(Clone, Debug, PartialEq)]
enum Outcome {
    Value(CompareTerm),
    Raise(CompareTerm),
}

/// The outcomes of the calls, whether a resource was left after the exit of the
/// process, and the number of files that were left open.
fn run(ops: &[u8]) -> (Vec<Vec<Outcome>>, bool, i64) {
    let mut out = vec![0u8; 1 << 20];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_posix_run(ops.as_ptr(), ops.len(), out.as_mut_ptr(), out.len(), &mut out_len)
    };
    assert!(ok, "POSIX shim failed");
    let (mut rest, leaked) = out[..out_len].split_at(out_len - 8);
    let (left, calls_out) = rest.split_last().unwrap();
    rest = calls_out;
    let mut calls = Vec::new();
    let mut outcomes = Vec::new();
    while !rest.is_empty() {
        let kind = rest[0];
        let len = u16::from_le_bytes([rest[1], rest[2]]) as usize;
        let (term, used) = parse_compare_desc_prefix(&rest[3..3 + len]).expect("invalid term");
        assert_eq!(used, len);
        rest = &rest[3 + len..];
        outcomes.push(match kind {
            0 | 2 => Outcome::Value(term),
            1 => Outcome::Raise(term),
            other => panic!("unexpected outcome kind {other} for term {term:?}"),
        });
        if kind != 2 {
            calls.push(std::mem::take(&mut outcomes));
        }
    }
    (calls, *left != 0, i64::from_le_bytes(leaked.try_into().unwrap()))
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn int(value: i64) -> CompareTerm {
    CompareTerm::Int(value)
}

fn ok(value: CompareTerm) -> CompareTerm {
    CompareTerm::Tuple(vec![atom("ok"), value])
}

fn raise(name: &str) -> Outcome {
    Outcome::Raise(atom(name))
}

fn errno_term(errno: i32) -> CompareTerm {
    let name = match errno {
        libc::EACCES => "eacces",
        libc::EAGAIN => "eagain",
        libc::EBADF => "ebadf",
        libc::EBUSY => "ebusy",
        libc::EEXIST => "eexist",
        libc::EFBIG => "efbig",
        libc::EINVAL => "einval",
        libc::EIO => "eio",
        libc::EISDIR => "eisdir",
        libc::ENODEV => "enodev",
        libc::ENOENT => "enoent",
        libc::ENOTDIR => "enotdir",
        libc::ENOTEMPTY => "enotempty",
        libc::ENXIO => "enxio",
        libc::EOPNOTSUPP => "eopnotsupp",
        libc::EPERM => "eperm",
        libc::EPIPE => "epipe",
        libc::ESPIPE => "espipe",
        _ => return int(errno as i64),
    };
    atom(name)
}

fn error() -> CompareTerm {
    let errno = Error::last_os_error().raw_os_error().unwrap();
    CompareTerm::Tuple(vec![atom("error"), errno_term(errno)])
}

/// `ok`, or the error of a system call.
fn status(result: i32) -> Outcome {
    Outcome::Value(if result < 0 { error() } else { atom("ok") })
}

fn flag(name: &str) -> Option<i32> {
    Some(match name {
        "o_rdonly" => libc::O_RDONLY,
        "o_wronly" => libc::O_WRONLY,
        "o_rdwr" => libc::O_RDWR,
        "o_append" => libc::O_APPEND,
        "o_creat" => libc::O_CREAT,
        "o_excl" => libc::O_EXCL,
        "o_trunc" => libc::O_TRUNC,
        "o_directory" => libc::O_DIRECTORY,
        "o_nofollow" => libc::O_NOFOLLOW,
        "o_cloexec" => libc::O_CLOEXEC,
        "o_sync" => libc::O_SYNC,
        "o_noctty" => libc::O_NOCTTY,
        "o_dsync" => libc::O_DSYNC,
        #[cfg(target_os = "linux")]
        "o_rsync" => libc::O_RSYNC,
        #[cfg(target_os = "macos")]
        "o_exec" => libc::O_EXEC,
        #[cfg(target_os = "macos")]
        "o_search" => libc::O_SEARCH,
        // These optional flags are absent from the other supported host's headers.
        _ => return None,
    })
}

/// What the slots of the shim keep.
enum Slot {
    Empty,
    /// -1 when it is closed
    File(i32),
    /// Null when it is closed
    Dir(*mut libc::DIR),
}

impl Drop for Slot {
    fn drop(&mut self) {
        unsafe {
            match *self {
                Slot::File(fd) if fd >= 0 => {
                    libc::close(fd);
                }
                Slot::Dir(dir) if !dir.is_null() => {
                    libc::closedir(dir);
                }
                _ => {}
            }
        }
    }
}

enum Expected {
    One(Outcome),
    Two(Outcome, Outcome),
    /// `{ok, Map}`
    Stat(Box<libc::stat>),
    /// Names, in any order
    Entries(Vec<Vec<u8>>),
}

fn stat_result(result: i32, st: libc::stat) -> Expected {
    if result < 0 {
        Expected::One(Outcome::Value(error()))
    } else {
        Expected::Stat(Box::new(st))
    }
}

struct System {
    root: TestDir,
    slots: Vec<Slot>,
}

impl System {
    fn new() -> Self {
        System { root: TestDir::new(), slots: (0..SLOTS).map(|_| Slot::Empty).collect() }
    }

    fn path(&self, path: &Path) -> CString {
        CString::new(path.resolve(&self.root.0)).unwrap()
    }

    fn store(&mut self, slot: u8, value: Slot) -> Outcome {
        self.slots[slot as usize] = value;
        Outcome::Value(ok(atom("resource")))
    }

    fn call(&mut self, step: &Step) -> Expected {
        let expected = self.call_without_limit(step);
        // The heap has no free term
        let needs_memory = |outcome: &Outcome| matches!(outcome, Outcome::Value(CompareTerm::Tuple(_)));
        match expected {
            Expected::One(outcome) if step.limit && needs_memory(&outcome) => {
                Expected::One(raise("out_of_memory"))
            }
            Expected::Stat(_) if step.limit => Expected::One(raise("out_of_memory")),
            expected => expected,
        }
    }

    fn call_without_limit(&mut self, step: &Step) -> Expected {
        let slot = &self.slots[step.slot as usize];
        let file = match slot {
            Slot::File(fd) => Some(*fd),
            _ => None,
        };
        let badarg = || Expected::One(raise("badarg"));
        let off_t = |value: i128| libc::off_t::try_from(value).ok();
        let length = |value: i128| off_t(value).filter(|value| *value >= 0);
        let written = |result: isize| {
            Outcome::Value(if result < 0 { error() } else { ok(int(result as i64)) })
        };
        let read = |data: Vec<u8>, result: isize| {
            Outcome::Value(match result {
                0 => atom("eof"),
                1.. => ok(CompareTerm::Binary(data[..result as usize].to_vec())),
                _ => error(),
            })
        };
        Expected::One(unsafe {
            match &step.op {
                Op::Open { path, flags, mode } => {
                    let Some(flags) = flags.iter().try_fold(libc::O_NONBLOCK, |flags, name| {
                        flag(name).map(|value| flags | value)
                    }) else {
                        return badarg();
                    };
                    if mode.is_none() && flags & libc::O_CREAT != 0 {
                        return badarg();
                    }
                    let path = self.path(path);
                    let fd = libc::open(path.as_ptr(), flags, mode.unwrap_or(0) as libc::c_uint);
                    if fd < 0 {
                        Outcome::Value(error())
                    } else if step.limit {
                        libc::close(fd);
                        raise("out_of_memory")
                    } else {
                        self.store(step.slot, Slot::File(fd))
                    }
                }
                Op::Close => match file {
                    Some(_) => {
                        self.slots[step.slot as usize] = Slot::File(-1);
                        Outcome::Value(atom("ok"))
                    }
                    None => return badarg(),
                },
                Op::Read(count) | Op::Pread(count, _) if *count < 0 => return badarg(),
                Op::Pread(_, offset) if length(*offset).is_none() => return badarg(),
                // The memory for the binary is allocated first
                Op::Read(_) | Op::Pread(..) if step.limit => raise("out_of_memory"),
                Op::Read(count) => {
                    let Some(fd) = file else { return badarg() };
                    let mut data = vec![0u8; *count as usize];
                    let result = libc::read(fd, data.as_mut_ptr().cast(), data.len());
                    read(data, result)
                }
                Op::Pread(count, offset) => {
                    let Some(fd) = file else { return badarg() };
                    let mut data = vec![0u8; *count as usize];
                    let offset = length(*offset).unwrap();
                    let result = libc::pread(fd, data.as_mut_ptr().cast(), data.len(), offset);
                    read(data, result)
                }
                Op::Write(data) => {
                    let Some(fd) = file else { return badarg() };
                    written(libc::write(fd, data.as_ptr().cast(), data.len()))
                }
                Op::Pwrite(data, offset) => {
                    let (Some(fd), Some(offset)) = (file, length(*offset)) else { return badarg() };
                    written(libc::pwrite(fd, data.as_ptr().cast(), data.len(), offset))
                }
                Op::Seek(offset, whence) => {
                    let whence = match *whence {
                        "seek_set" => libc::SEEK_SET,
                        "seek_cur" => libc::SEEK_CUR,
                        "seek_end" => libc::SEEK_END,
                        _ => return badarg(),
                    };
                    let (Some(fd), Some(offset)) = (file, off_t(*offset)) else { return badarg() };
                    // Only -1 is an error: devices can have negative offsets,
                    // and then it may be a valid offset too
                    #[cfg(target_os = "macos")]
                    {
                        *libc::__error() = 0;
                    }
                    #[cfg(target_os = "linux")]
                    {
                        *libc::__errno_location() = 0;
                    }
                    let result = libc::lseek(fd, offset, whence);
                    if result == -1 && std::io::Error::last_os_error().raw_os_error().unwrap_or(0) != 0 {
                        Outcome::Value(error())
                    } else {
                        Outcome::Value(ok(int(result)))
                    }
                }
                Op::Fsync => match file {
                    Some(fd) => status(libc::fsync(fd)),
                    None => return badarg(),
                },
                Op::Ftruncate(len) => match (file, length(*len)) {
                    (Some(fd), Some(len)) => status(libc::ftruncate(fd, len)),
                    _ => return badarg(),
                },
                Op::Fstat => {
                    let Some(fd) = file else { return badarg() };
                    let mut st = std::mem::zeroed();
                    let result = libc::fstat(fd, &mut st);
                    return stat_result(result, st);
                }
                Op::Stat(path) => {
                    let mut st = std::mem::zeroed();
                    let result = libc::stat(self.path(path).as_ptr(), &mut st);
                    return stat_result(result, st);
                }
                Op::Select { .. } => {
                    let outcome = match file {
                        Some(0..) => Outcome::Value(atom("ok")),
                        _ => raise("badarg"),
                    };
                    return Expected::Two(outcome.clone(), outcome);
                }
                Op::Tcgetattr => {
                    let Some(fd) = file else { return badarg() };
                    let mut termios = std::mem::zeroed();
                    let result = libc::tcgetattr(fd, &mut termios);
                    assert!(result < 0, "not a terminal");
                    Outcome::Value(error())
                }
                Op::Tcflush(queue) => {
                    let queue = match *queue {
                        "tciflush" => libc::TCIFLUSH,
                        "tcoflush" => libc::TCOFLUSH,
                        "tcioflush" => libc::TCIOFLUSH,
                        _ => return badarg(),
                    };
                    let Some(fd) = file else { return badarg() };
                    status(libc::tcflush(fd, queue))
                }
                Op::Opendir(path) => {
                    let dir = libc::opendir(self.path(path).as_ptr());
                    if dir.is_null() {
                        Outcome::Value(error())
                    } else if step.limit {
                        libc::closedir(dir);
                        raise("out_of_memory")
                    } else {
                        self.store(step.slot, Slot::Dir(dir))
                    }
                }
                Op::Readdir => {
                    let Slot::Dir(dir) = *slot else { return badarg() };
                    if dir.is_null() {
                        let ebadf = CompareTerm::Tuple(vec![atom("error"), atom("ebadf")]);
                        return Expected::One(Outcome::Value(ebadf));
                    }
                    let mut names = Vec::new();
                    loop {
                        let entry = libc::readdir(dir);
                        if entry.is_null() {
                            return Expected::Entries(names);
                        }
                        if step.limit {
                            return Expected::One(raise("out_of_memory"));
                        }
                        names.push(CStr::from_ptr((*entry).d_name.as_ptr()).to_bytes().to_vec());
                    }
                }
                Op::Closedir => {
                    let Slot::Dir(_) = slot else { return badarg() };
                    self.slots[step.slot as usize] = Slot::Dir(std::ptr::null_mut());
                    Outcome::Value(atom("ok"))
                }
                Op::Mkdir(_, mode) | Op::Mkfifo(_, mode) if *mode < 0 => return badarg(),
                Op::Mkdir(path, mode) => {
                    status(libc::mkdir(self.path(path).as_ptr(), *mode as libc::mode_t))
                }
                Op::Mkfifo(path, mode) => {
                    status(libc::mkfifo(self.path(path).as_ptr(), *mode as libc::mode_t))
                }
                Op::Rmdir(path) => status(libc::rmdir(self.path(path).as_ptr())),
                Op::Unlink(path) => status(libc::unlink(self.path(path).as_ptr())),
                Op::Rename(from, to) => {
                    status(libc::rename(self.path(from).as_ptr(), self.path(to).as_ptr()))
                }
            }
        })
    }
}

fn check_stat(outcomes: &[Outcome], st: &libc::stat, context: &str) {
    let [Outcome::Value(CompareTerm::Tuple(items))] = outcomes else {
        panic!("not a result of stat: {outcomes:?} {context}")
    };
    let [status, CompareTerm::Map(entries)] = &items[..] else {
        panic!("not a map: {items:?} {context}")
    };
    assert_eq!(status, &atom("ok"));
    let equal = [
        ("st_dev", st.st_dev as i64),
        ("st_gid", st.st_gid as i64),
        ("st_mode", st.st_mode as i64),
        ("st_nlink", st.st_nlink as i64),
        ("st_size", st.st_size),
        ("st_uid", st.st_uid as i64),
    ];
    let close = [("st_atime_s", st.st_atime), ("st_ctime_s", st.st_ctime), ("st_mtime_s", st.st_mtime)];
    assert_eq!(entries.len(), equal.len() + close.len() + 1, "{entries:?}");
    let get = |name: &str| match entries.iter().find(|(key, _)| key == &atom(name)) {
        Some((_, CompareTerm::Int(value))) => *value,
        other => panic!("{name}: {other:?} {context}"),
    };
    for (name, value) in equal {
        assert_eq!(get(name), value, "{name} {context}");
    }
    // AtomVM ran just before Rust's stat; shared character devices like
    // /dev/null can be updated by other processes in between.
    let shared = st.st_mode & libc::S_IFMT == libc::S_IFCHR;
    for (name, value) in close {
        let actual = get(name);
        if shared {
            assert!(actual > 0 && actual <= value + 10, "{name}: {actual} {value} {context}");
        } else {
            let near = (actual - value).abs() <= 10;
            assert!(near, "{name}: {actual} {value} {context}");
        }
    }
    if shared {
        assert_eq!(get("st_ino"), st.st_ino as i64, "{context}");
    } else {
        assert!(get("st_ino") > 0, "{context}");
    }
}

fn check(case: &PosixCase) {
    let _lock = lock();
    let dir = TestDir::new();
    let (calls, left, leaked) = run(&encode_posix_case(case, &dir.0));
    let mut calls = calls.into_iter();
    let mut system = System::new();
    for (i, step) in case.steps.iter().enumerate() {
        let context = format!("in step {i} {step:?} of {case:?}");
        let outcomes = calls.next().expect("missing result");
        match system.call(step) {
            Expected::One(expected) => assert_eq!(outcomes, [expected], "{context}"),
            Expected::Two(first, second) => {
                assert_eq!(outcomes, [first], "{context}");
                assert_eq!(calls.next().expect("missing result"), [second], "{context}");
            }
            Expected::Stat(st) => check_stat(&outcomes, &st, &context),
            Expected::Entries(mut expected) => {
                let (last, entries) = outcomes.split_last().unwrap();
                assert_eq!(last, &Outcome::Value(atom("eof")), "{context}");
                let mut names: Vec<Vec<u8>> = entries
                    .iter()
                    .map(|entry| match entry {
                        Outcome::Value(CompareTerm::Tuple(items)) => match &items[..] {
                            [status, CompareTerm::Tuple(dirent)] => {
                                assert_eq!(status, &atom("ok"), "{context}");
                                match &dirent[..] {
                                    [tag, CompareTerm::Int(1..), CompareTerm::Binary(name)] => {
                                        assert_eq!(tag, &atom("dirent"));
                                        name.clone()
                                    }
                                    _ => panic!("{dirent:?} {context}"),
                                }
                            }
                            _ => panic!("{items:?} {context}"),
                        },
                        _ => panic!("{entry:?} {context}"),
                    })
                    .collect();
                names.sort();
                expected.sort();
                assert_eq!(names, expected, "{context}");
            }
        }
    }
    assert!(calls.next().is_none(), "too many results");
    assert!(!left, "resource left by {case:?}");
    assert_eq!(leaked, 0, "files left open by {case:?}");
}

#[ephyra::test(gen = posix_cases())]
fn posix_nifs_match_system_calls(case: PosixCase) {
    check(&case);
}

#[test]
fn optional_open_flags_match_host_support() {
    for name in ["o_noctty", "o_dsync", "o_rsync", "o_exec", "o_search", "o_tty_init"] {
        let path = if name == "o_search" { Path::Name(7) } else { Path::DevNull };
        check(&PosixCase {
            steps: vec![Step {
                slot: 0,
                limit: false,
                form: PathForm::Binary,
                op: Op::Open { path, flags: vec![name], mode: None },
            }],
        });
    }
}

#[test]
fn long_filename_and_directory_heap_limits() {
    let step = |op, limit| Step { slot: 0, limit, form: PathForm::Binary, op };
    let path = Path::Name(10);
    let dir = Path::Name(7);
    check(&PosixCase {
        steps: vec![
            step(Op::Open { path, flags: vec!["o_creat", "o_rdwr"], mode: Some(0o600) }, false),
            step(Op::Write(b"payload".to_vec()), false),
            step(Op::Pread(7, 0), false),
            step(Op::Close, false),
            step(Op::Open { path, flags: vec!["o_rdonly"], mode: None }, true),
            step(Op::Opendir(dir), false),
            step(Op::Readdir, true),
            // A denied read consumes one entry. Reopen before comparing names
            // because the two directories can enumerate in different orders.
            step(Op::Closedir, false),
            step(Op::Opendir(dir), false),
            step(Op::Readdir, false),
            step(Op::Readdir, true), // EOF needs no result tuple
            step(Op::Closedir, false),
            step(Op::Readdir, true), // EBADF needs an error tuple
        ],
    });
}

#[test]
fn posix_errno_to_term_maps_known_and_unknown_errors() {
    let cases: [(i32, &str); 48] = [
        (libc::EACCES, "eacces"),
        (libc::EAGAIN, "eagain"),
        (libc::EBADF, "ebadf"),
        (libc::EBUSY, "ebusy"),
        (libc::EDQUOT, "edquot"),
        (libc::EEXIST, "eexist"),
        (libc::EFAULT, "efault"),
        (libc::EFBIG, "efbig"),
        (libc::EINTR, "eintr"),
        (libc::EINVAL, "einval"),
        (libc::EIO, "eio"),
        (libc::EISDIR, "eisdir"),
        (libc::ELOOP, "eloop"),
        (libc::EMFILE, "emfile"),
        (libc::EMLINK, "emlink"),
        (libc::ENAMETOOLONG, "enametoolong"),
        (libc::ENFILE, "enfile"),
        (libc::ENODEV, "enodev"),
        (libc::ENOENT, "enoent"),
        (libc::ENOMEM, "enomem"),
        (libc::ENOSPC, "enospc"),
        (libc::ENOTDIR, "enotdir"),
        (libc::ENXIO, "enxio"),
        (libc::EPERM, "eperm"),
        (libc::EPIPE, "epipe"),
        (libc::EROFS, "erofs"),
        (libc::ESPIPE, "espipe"),
        (libc::ESRCH, "esrch"),
        (libc::EXDEV, "exdev"),
        (libc::EPROTOTYPE, "eprototype"),
        (libc::ENOTCONN, "enotconn"),
        (libc::EOPNOTSUPP, "eopnotsupp"),
        (libc::ENOTEMPTY, "enotempty"),
        (libc::ECONNREFUSED, "econnrefused"),
        (libc::ECONNRESET, "econnreset"),
        (libc::ECONNABORTED, "econnaborted"),
        (libc::ETIMEDOUT, "etimedout"),
        (libc::EHOSTUNREACH, "ehostunreach"),
        (libc::ENETUNREACH, "enetunreach"),
        (libc::ENETDOWN, "enetdown"),
        (libc::EADDRNOTAVAIL, "eaddrnotavail"),
        (libc::EALREADY, "ealready"),
        (libc::EISCONN, "eisconn"),
        (libc::EADDRINUSE, "eaddrinuse"),
        (libc::EDESTADDRREQ, "edestaddrreq"),
        (libc::EMSGSIZE, "emsgsize"),
        (libc::EAFNOSUPPORT, "eafnosupport"),
        (libc::ENOBUFS, "enobufs"),
    ];
    for (code, name) in cases {
        let mut out = vec![0u8; 256];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_posix_errno_term(code, out.as_mut_ptr(), out.len(), &mut out_len)
        };
        assert!(ok, "errno shim failed for {name}");
        let (term, used) =
            parse_compare_desc_prefix(&out[..out_len]).expect("errno term descriptor");
        assert_eq!(used, out_len);
        assert_eq!(term, atom(name), "errno {code}");
    }
    let mut out = vec![0u8; 256];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_posix_errno_term(9999, out.as_mut_ptr(), out.len(), &mut out_len)
    };
    assert!(ok);
    let (term, used) = parse_compare_desc_prefix(&out[..out_len]).expect("unknown errno");
    assert_eq!(used, out_len);
    assert_eq!(term, int(9999));
}
