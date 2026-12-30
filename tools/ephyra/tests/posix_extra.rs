//! Additional properties for the POSIX NIFs in `src/libAtomVM/posix_nifs.c`
//! that are not in the generated file-system sequences: subprocesses,
//! signals, clocks, terminal attributes and the working directory.

use atomvm_ephyra::posix::{
    crypto_streaming_extra_cases, posix_extra_op_cases, posix_tty_cases, socket_edge_op_cases,
    CryptoStreamingExtraCase, PosixExtraOpCase, PosixTtyCase, SocketEdgeOpCase,
};
use atomvm_ephyra::{
    aes_decrypt_block, aes_encrypt_block, encode_compare_desc, ffi, oracle_hash, oracle_hmac,
    parse_compare_desc_prefix, CompareTerm,
};
use std::sync::{Mutex, Once};

static FD_LOCK: Mutex<()> = Mutex::new(());

fn fd_lock() -> std::sync::MutexGuard<'static, ()> {
    FD_LOCK.lock().unwrap_or_else(|e| e.into_inner())
}

fn warmup_clock_settime_fd() {
    static ONCE: Once = Once::new();
    ONCE.call_once(|| unsafe {
        let tp = libc::timespec {
            tv_sec: 0,
            tv_nsec: 1_000_000_000,
        };
        let _ = libc::clock_settime(libc::CLOCK_REALTIME, &tp);
    });
}

fn warmup_getaddrinfo_fd() {
    static ONCE: Once = Once::new();
    ONCE.call_once(|| unsafe {
        let mut hints: libc::addrinfo = std::mem::zeroed();
        hints.ai_family = libc::PF_INET;
        let mut res: *mut libc::addrinfo = std::ptr::null_mut();
        let _ = libc::getaddrinfo(
            b"127.0.0.1\0".as_ptr().cast(),
            b"80\0".as_ptr().cast(),
            &hints,
            &mut res,
        );
        if !res.is_null() {
            libc::freeaddrinfo(res);
        }
    });
}

#[derive(Clone, Debug, PartialEq)]
enum Outcome {
    Value(CompareTerm),
    Raise(CompareTerm),
    Throw(CompareTerm),
}

#[derive(Clone)]
enum Arg {
    Slot(u8),
    SelfPid,
    Desc(CompareTerm),
    Raw(Vec<u8>),
}

#[derive(Clone)]
struct RawCall {
    name: String,
    flags: u8,
    slot: u8,
    malloc_fail_at: u16,
    args: Vec<Arg>,
}

impl RawCall {
    fn new(name: &str, slot: u8, args: Vec<Arg>) -> Self {
        RawCall {
            name: name.to_string(),
            flags: 0,
            slot,
            malloc_fail_at: 0,
            args,
        }
    }

    fn with_flags(mut self, flags: u8) -> Self {
        self.flags = flags;
        self
    }

    fn with_malloc_fail_at(mut self, fail_at: u16) -> Self {
        self.malloc_fail_at = fail_at;
        self
    }
}

fn run(calls: &[RawCall]) -> (Vec<Outcome>, bool, i64) {
    let mut ops = Vec::new();
    for call in calls {
        ops.push(call.name.len() as u8);
        ops.extend_from_slice(call.name.as_bytes());
        let mut flags = call.flags;
        if call.malloc_fail_at != 0 {
            flags |= 16;
        }
        ops.push(flags);
        ops.push(call.slot);
        ops.push(call.args.len() as u8);
        if call.malloc_fail_at != 0 {
            ops.extend_from_slice(&call.malloc_fail_at.to_le_bytes());
        }
        for arg in &call.args {
            match arg {
                Arg::Slot(index) => ops.extend_from_slice(&[0xFE, *index]),
                Arg::SelfPid => ops.push(0xFD),
                Arg::Desc(term) => ops.extend_from_slice(&encode_compare_desc(term)),
                Arg::Raw(bytes) => ops.extend_from_slice(bytes),
            }
        }
    }
    let mut out = vec![0u8; 1 << 19];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_posix_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "POSIX shim failed");
    let (rest, leaked) = out[..out_len].split_at(out_len - 8);
    let (left, mut rest) = rest.split_last().unwrap();
    let mut outcomes = Vec::new();
    while !rest.is_empty() {
        let kind = rest[0];
        let len = u16::from_le_bytes([rest[1], rest[2]]) as usize;
        let (term, used) =
            parse_compare_desc_prefix(&rest[3..3 + len]).expect("invalid term descriptor");
        assert_eq!(used, len);
        rest = &rest[3 + len..];
        outcomes.push(match kind {
            1 => Outcome::Raise(term),
            3 => Outcome::Throw(term),
            _ => Outcome::Value(term),
        });
    }
    (
        outcomes,
        *left != 0,
        i64::from_le_bytes(leaked.try_into().unwrap()),
    )
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn int(value: i64) -> CompareTerm {
    CompareTerm::Int(value)
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

fn list(items: Vec<CompareTerm>) -> CompareTerm {
    if items.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(items, Box::new(CompareTerm::Nil))
    }
}

fn binary(bytes: &[u8]) -> CompareTerm {
    CompareTerm::Binary(bytes.to_vec())
}

fn map(entries: Vec<(&str, CompareTerm)>) -> CompareTerm {
    CompareTerm::Map(
        entries
            .into_iter()
            .map(|(key, value)| (atom(key), value))
            .collect(),
    )
}

fn error(reason: CompareTerm) -> CompareTerm {
    tuple(vec![atom("error"), reason])
}

fn expect_error(outcome: &Outcome) -> CompareTerm {
    match outcome {
        Outcome::Value(CompareTerm::Tuple(items))
            if items.len() == 2 && items[0] == atom("error") =>
        {
            items[1].clone()
        }
        other => panic!("expected error tuple, got {other:?}"),
    }
}

static CWD_LOCK: Mutex<()> = Mutex::new(());

fn cwd_lock() -> std::sync::MutexGuard<'static, ()> {
    CWD_LOCK.lock().unwrap_or_else(|e| e.into_inner())
}

fn expect_raise(outcome: &Outcome, name: &str) {
    match outcome {
        Outcome::Raise(term) => assert_eq!(term, &atom(name)),
        other => panic!("expected raise {name}, got {other:?}"),
    }
}

fn ok_resource() -> CompareTerm {
    tuple(vec![atom("ok"), atom("resource")])
}

fn ok_socket() -> CompareTerm {
    tuple(vec![atom("ok"), atom("socket")])
}

#[derive(Clone, Debug)]
enum Expect {
    Ok,
    Resource,
    OkResource,
    OkSocket,
    Badarg,
    Value(CompareTerm),
    ErrAtom(&'static str),
    RaiseOutOfMemory,
}

fn add(calls: &mut Vec<RawCall>, expects: &mut Vec<Expect>, call: RawCall, expect: Expect) {
    calls.push(call);
    expects.push(expect);
}

fn verify(outcomes: &[Outcome], expects: &[Expect]) {
    assert_eq!(outcomes.len(), expects.len());
    for (index, (outcome, expect)) in outcomes.iter().zip(expects).enumerate() {
        match expect {
            Expect::Ok => assert_eq!(*outcome, Outcome::Value(atom("ok")), "call {index}"),
            Expect::Resource => {
                assert_eq!(*outcome, Outcome::Value(atom("resource")), "call {index}")
            }
            Expect::OkResource => {
                assert_eq!(*outcome, Outcome::Value(ok_resource()), "call {index}")
            }
            Expect::OkSocket => {
                assert_eq!(*outcome, Outcome::Value(ok_socket()), "call {index}")
            }
            Expect::Badarg => match outcome {
                Outcome::Raise(term) => {
                    assert_eq!(term, &atom("badarg"), "call {index}: {outcome:?}");
                }
                other => panic!("call {index}: expected raise badarg, got {other:?}"),
            },
            Expect::Value(expected) => {
                assert_eq!(*outcome, Outcome::Value(expected.clone()), "call {index}")
            }
            Expect::ErrAtom(name) => {
                assert_eq!(
                    *outcome,
                    Outcome::Value(error(atom(name))),
                    "call {index}: {outcome:?}"
                );
            }
            Expect::RaiseOutOfMemory => match outcome {
                Outcome::Raise(term) => {
                    assert_eq!(term, &atom("out_of_memory"), "call {index}: {outcome:?}");
                }
                other => panic!("call {index}: expected raise out_of_memory, got {other:?}"),
            },
        }
    }
}

fn assert_loopback_peername_map(outcome: &Outcome, expected_port: u16) {
    let entries = match outcome {
        Outcome::Value(CompareTerm::Map(entries)) => entries,
        Outcome::Value(CompareTerm::Tuple(items))
            if items.len() == 2 && items[0] == atom("ok") =>
        {
            match &items[1] {
                CompareTerm::Map(entries) => entries,
                other => panic!("expected peername map inside {{ok, _}}, got {other:?}"),
            }
        }
        other => panic!("expected {{ok, peername_map}}, got {other:?}"),
    };
    assert_eq!(entries.len(), 3, "unexpected peername entries: {entries:?}");
    let get = |k: &str| {
        entries
            .iter()
            .find(|(ek, _)| ek == &atom(k))
            .map(|(_, v)| v)
            .unwrap_or_else(|| panic!("missing peername key {k:?} in {entries:?}"))
    };
    assert_eq!(get("family"), &atom("inet"));
    assert_eq!(
        get("addr"),
        &tuple(vec![int(127), int(0), int(0), int(1)])
    );
    assert_eq!(get("port"), &int(i64::from(expected_port)));
}

fn baud_rate(speed: libc::speed_t) -> i64 {
    // Linux encodes speeds as B* constants rather than bits per second.
    match speed {
        libc::B0 => 0,
        libc::B50 => 50,
        libc::B75 => 75,
        libc::B110 => 110,
        libc::B134 => 134,
        libc::B150 => 150,
        libc::B200 => 200,
        libc::B300 => 300,
        libc::B600 => 600,
        libc::B1200 => 1200,
        libc::B1800 => 1800,
        libc::B2400 => 2400,
        libc::B4800 => 4800,
        libc::B9600 => 9600,
        libc::B19200 => 19200,
        libc::B38400 => 38400,
        libc::B57600 => 57600,
        libc::B115200 => 115200,
        libc::B230400 => 230400,
        _ => panic!("unexpected terminal speed {speed}"),
    }
}

fn assert_term_matches_termios(term: &CompareTerm, tio: &libc::termios) {
    let CompareTerm::Map(entries) = term else {
        panic!("expected tcgetattr attribute map, got {term:?}");
    };
    let mut keys: Vec<&[u8]> = entries
        .iter()
        .map(|(k, _)| match k {
            CompareTerm::Atom(b) => b.as_slice(),
            other => panic!("unexpected tcgetattr key {other:?}"),
        })
        .collect();
    keys.sort();
    assert_eq!(
        keys,
        vec![
            b"cflag".as_slice(),
            b"iflag",
            b"ispeed",
            b"lflag",
            b"oflag",
            b"ospeed",
        ]
    );
    let get_int = |k: &str| -> i64 {
        match entries.iter().find(|(ek, _)| ek == &atom(k)).map(|(_, v)| v) {
            Some(CompareTerm::Int(v)) => *v,
            other => panic!("expected int for {k}, got {other:?}"),
        }
    };
    assert_eq!(get_int("cflag"), tio.c_cflag as i64);
    assert_eq!(get_int("iflag"), tio.c_iflag as i64);
    assert_eq!(get_int("lflag"), tio.c_lflag as i64);
    assert_eq!(get_int("oflag"), tio.c_oflag as i64);
    assert_eq!(get_int("ispeed"), baud_rate(unsafe { libc::cfgetispeed(tio) }));
    assert_eq!(get_int("ospeed"), baud_rate(unsafe { libc::cfgetospeed(tio) }));
}

fn open_call(pty: &Pty) -> RawCall {
    RawCall::new(
        "atomvm:posix_open/2",
        0,
        vec![
            Arg::Desc(binary(&pty.path)),
            Arg::Desc(list(vec![atom("o_rdwr"), atom("o_noctty")])),
        ],
    )
}

fn expect_missing_program(outcome: &Outcome) {
    // posix_spawn reports ENOENT directly. With fork, execve fails in the child.
    #[cfg(target_os = "linux")]
    if let Outcome::Value(CompareTerm::Tuple(items)) = outcome {
        if let [ok, CompareTerm::Int(pid), resource] = items.as_slice() {
            assert_eq!(ok, &atom("ok"));
            assert_eq!(resource, &atom("resource"));
            assert!(*pid > 0);
            let mut status = 0;
            assert_eq!(unsafe { libc::waitpid(*pid as _, &mut status, 0) } as i64, *pid);
            assert!(libc::WIFEXITED(status));
            assert_eq!(libc::WEXITSTATUS(status), 1);
            return;
        }
    }
    assert_eq!(*outcome, Outcome::Value(error(atom("enoent"))));
}

#[test]
fn posix_subprocess_kill_clock_and_getcwd() {
    let _fd_lock = fd_lock();
    warmup_clock_settime_fd();
    let _lock = cwd_lock();
    let pid = std::process::id() as i64;
    let calls = vec![
        // Subprocess argument validation.
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(atom("bad")),
                Arg::Desc(list(vec![binary(b"/bin/echo")])),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(atom("bad")),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(CompareTerm::List(
                    vec![binary(b"/bin/echo")],
                    Box::new(int(1)),
                )),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(list(vec![int(1)])),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(list(vec![binary(b"/bin/echo")])),
                Arg::Desc(atom("bad")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(list(vec![binary(b"/bin/echo")])),
                Arg::Desc(list(vec![int(1)])),
            
                Arg::Desc(atom("undefined")),],
        ),
        // Subprocess not found.
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/no/such/ephyra-program")),
                Arg::Desc(list(vec![binary(b"/no/such/ephyra-program")])),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        // Successful subprocess with inherited environment, read output, close.
        RawCall::new(
            "atomvm:subprocess/4",
            0,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(list(vec![binary(b"/bin/echo"), binary(b"hello")])),
                Arg::Desc(atom("undefined")),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new(
            "atomvm:posix_read/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(int(64))],
        ),
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        // Successful subprocess with an explicit environment.
        RawCall::new(
            "atomvm:subprocess/4",
            1,
            vec![
                Arg::Desc(binary(b"/bin/echo")),
                Arg::Desc(list(vec![binary(b"/bin/echo"), binary(b"env")])),
                Arg::Desc(list(vec![binary(b"EPHYRA_TEST=1")])),
            
                Arg::Desc(atom("undefined")),],
        ),
        RawCall::new("atomvm:posix_close/1", 1, vec![Arg::Slot(1)]),
        // Kill validation and calls.
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(atom("bad")), Arg::Desc(int(0))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(1 << 40)), Arg::Desc(int(0))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(pid)), Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(pid)), Arg::Desc(int(-1))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(pid)), Arg::Desc(int(1 << 40))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(pid)), Arg::Desc(int(0))],
        ),
        RawCall::new(
            "atomvm:posix_kill/2",
            0,
            vec![Arg::Desc(int(999_999_999)), Arg::Desc(int(0))],
        ),
        // Clock validation and error (invalid nanoseconds cannot change time).
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![Arg::Desc(int(1)), Arg::Desc(tuple(vec![int(0), int(0)]))],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![
                Arg::Desc(atom("monotonic")),
                Arg::Desc(tuple(vec![int(0), int(0)])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![Arg::Desc(atom("realtime")), Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![
                Arg::Desc(atom("realtime")),
                Arg::Desc(tuple(vec![int(0)])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![
                Arg::Desc(atom("realtime")),
                Arg::Desc(tuple(vec![atom("bad"), int(0)])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![
                Arg::Desc(atom("realtime")),
                Arg::Desc(tuple(vec![int(0), atom("bad")])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_clock_settime/2",
            0,
            vec![
                Arg::Desc(atom("realtime")),
                Arg::Desc(tuple(vec![int(0), int(1_000_000_000)])),
            ],
        ),
        // Working directory.
        RawCall::new("file:get_cwd/0", 0, vec![]),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert_eq!(outcomes.len(), calls.len());
    assert!(!left);
    assert_eq!(leaked, 0, "leaked {leaked} descriptors");
    for outcome in &outcomes[0..6] {
        expect_raise(outcome, "badarg");
    }
    expect_missing_program(&outcomes[6]);
    match &outcomes[7] {
        Outcome::Value(CompareTerm::Tuple(items)) => {
            assert_eq!(items.len(), 3);
            assert_eq!(items[0], atom("ok"));
            assert!(matches!(items[1], CompareTerm::Int(pid) if pid > 0));
            assert_eq!(items[2], atom("resource"));
        }
        other => panic!("unexpected subprocess result {other:?}"),
    }
    match &outcomes[8] {
        Outcome::Value(CompareTerm::Tuple(items)) => {
            assert_eq!(items.len(), 2);
            assert_eq!(items[0], atom("ok"));
            assert_eq!(items[1], binary(b"hello\n"));
        }
        other => panic!("unexpected read result {other:?}"),
    }
    assert_eq!(outcomes[9], Outcome::Value(atom("ok")));
    match &outcomes[10] {
        Outcome::Value(CompareTerm::Tuple(items)) => {
            assert_eq!(items.len(), 3);
            assert_eq!(items[0], atom("ok"));
            assert!(matches!(items[1], CompareTerm::Int(pid) if pid > 0));
            assert_eq!(items[2], atom("resource"));
        }
        other => panic!("unexpected subprocess with env result {other:?}"),
    }
    assert_eq!(outcomes[11], Outcome::Value(atom("ok")));
    for index in 12..=16 {
        expect_raise(&outcomes[index], "badarg");
    }
    assert_eq!(outcomes[17], Outcome::Value(atom("ok")));
    let reason = expect_error(&outcomes[18]);
    assert_eq!(reason, atom("esrch"));
    for index in 19..=24 {
        expect_raise(&outcomes[index], "badarg");
    }
    let reason = expect_error(&outcomes[25]);
    assert!(
        reason == atom("einval") || reason == atom("eperm"),
        "{reason:?}"
    );
    match &outcomes[26] {
        Outcome::Value(CompareTerm::Tuple(items)) => {
            assert_eq!(items.len(), 2);
            assert_eq!(items[0], atom("ok"));
            let path: Vec<u8> = match &items[1] {
                CompareTerm::List(heads, tail) if **tail == CompareTerm::Nil => heads
                    .iter()
                    .map(|item| match item {
                        CompareTerm::Int(value) => *value as u8,
                        other => panic!("unexpected path item {other:?}"),
                    })
                    .collect(),
                CompareTerm::Binary(bytes) => bytes.clone(),
                other => panic!("unexpected path {other:?}"),
            };
            assert_eq!(
                path,
                std::env::current_dir()
                    .unwrap()
                    .to_str()
                    .unwrap()
                    .as_bytes()
            );
        }
        other => panic!("unexpected getcwd result {other:?}"),
    }
}

struct Pty {
    master: i32,
    slave: i32,
    path: Vec<u8>,
}

impl Pty {
    fn new() -> Self {
        let mut master = -1;
        let mut slave = -1;
        let mut name = [0 as libc::c_char; 128];
        let res = unsafe {
            libc::openpty(
                &mut master,
                &mut slave,
                name.as_mut_ptr(),
                std::ptr::null_mut(),
                std::ptr::null_mut(),
            )
        };
        assert_eq!(res, 0, "openpty failed");
        let path = unsafe { std::ffi::CStr::from_ptr(name.as_ptr()) }
            .to_bytes()
            .to_vec();
        Pty {
            master,
            slave,
            path,
        }
    }
}

impl Drop for Pty {
    fn drop(&mut self) {
        unsafe {
            libc::close(self.master);
            libc::close(self.slave);
        }
    }
}

#[test]
fn posix_tty_attribute_nifs() {
    let _fd_lock = fd_lock();
    let pty = Pty::new();
    let mut expected_tio: libc::termios = unsafe { std::mem::zeroed() };
    assert_eq!(unsafe { libc::tcgetattr(pty.slave, &mut expected_tio) }, 0);
    let mut calls = Vec::new();
    let mut expects = Vec::new();
    add(&mut calls, &mut expects, open_call(&pty), Expect::OkResource);
    // tcgetattr returns the attribute map.
    let tcgetattr_call = RawCall::new("atomvm:posix_tcgetattr/1", 0, vec![Arg::Slot(0)]);
    calls.push(tcgetattr_call);
    // Placeholder verified explicitly against libc::tcgetattr below.
    expects.push(Expect::Ok);
    // tcgetattr errors.
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcgetattr/1",
            0,
            vec![Arg::Desc(atom("bad"))],
        ),
        Expect::Badarg,
    );
    // tcflush valid queues and errors.
    for queue in ["tciflush", "tcoflush", "tcioflush"] {
        add(
            &mut calls,
            &mut expects,
            RawCall::new(
                "atomvm:posix_tcflush/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(atom(queue))],
            ),
            Expect::Ok,
        );
    }
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcflush/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("bad"))],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcflush/2",
            0,
            vec![Arg::Desc(atom("bad")), Arg::Desc(atom("tciflush"))],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        Expect::Ok,
    );
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes.len(), expects.len());
    assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
    match &outcomes[1] {
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            assert_term_matches_termios(&items[1], &expected_tio);
        }
        other => panic!("unexpected tcgetattr result {other:?}"),
    }
    verify(&outcomes[2..], &expects[2..]);
}

fn add_tcs(
    calls: &mut Vec<RawCall>,
    expects: &mut Vec<Expect>,
    when: &str,
    args: CompareTerm,
    expect: Expect,
) {
    add(
        calls,
        expects,
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom(when)), Arg::Desc(args)],
        ),
        expect,
    );
}

#[test]
fn posix_tcsetattr_options() {
    let _fd_lock = fd_lock();
    let pty = Pty::new();
    let _ = pty.slave;
    let mut calls = Vec::new();
    let mut expects = Vec::new();
    add(&mut calls, &mut expects, open_call(&pty), Expect::OkResource);
    add_tcs(&mut calls, &mut expects, "tcsanow", map(vec![]), Expect::Ok);
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsadrain",
        map(vec![("raw", atom("true"))]),
        Expect::Ok,
    );
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsaflush",
        map(vec![
            ("cflag", int(0)),
            ("iflag", int(0)),
            ("oflag", int(0)),
            ("lflag", int(0)),
            ("clocal", atom("true")),
            ("ispeed", int(9600)),
            ("ospeed", int(9600)),
        ]),
        Expect::Ok,
    );
    for bits in [5i64, 6, 7, 8] {
        add_tcs(
            &mut calls,
            &mut expects,
            "tcsanow",
            map(vec![("data_bits", int(bits))]),
            if cfg!(target_os = "linux") && matches!(bits, 6 | 7) {
                Expect::ErrAtom("einval")
            } else {
                Expect::Ok
            },
        );
    }
    add_tcs(&mut calls, &mut expects, "tcsanow", map(vec![("data_bits", int(9))]), Expect::Badarg);
    for bits in [1i64, 2] {
        add_tcs(
            &mut calls,
            &mut expects,
            "tcsanow",
            map(vec![("stop_bits", int(bits))]),
            Expect::Ok,
        );
    }
    add_tcs(&mut calls, &mut expects, "tcsanow", map(vec![("stop_bits", int(3))]), Expect::Badarg);
    for parity in ["none", "even", "odd"] {
        add_tcs(
            &mut calls,
            &mut expects,
            "tcsanow",
            map(vec![("parity", atom(parity))]),
            if cfg!(target_os = "linux") && parity == "even" {
                Expect::ErrAtom("einval")
            } else {
                Expect::Ok
            },
        );
    }
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsanow",
        map(vec![("parity", atom("bad"))]),
        Expect::Badarg,
    );
    for flow in ["none", "hardware", "software"] {
        add_tcs(
            &mut calls,
            &mut expects,
            "tcsanow",
            map(vec![("flow_control", atom(flow))]),
            Expect::Ok,
        );
    }
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsanow",
        map(vec![("flow_control", atom("bad"))]),
        Expect::Badarg,
    );
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsanow",
        map(vec![("cflag", atom("bad"))]),
        Expect::Badarg,
    );
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsanow",
        map(vec![("ispeed", int(9600))]),
        Expect::Ok,
    );
    add_tcs(
        &mut calls,
        &mut expects,
        "tcsanow",
        map(vec![("ospeed", int(9600))]),
        Expect::Ok,
    );
    add_tcs(&mut calls, &mut expects, "bad", map(vec![]), Expect::Badarg);
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(int(1)),
                Arg::Desc(map(vec![])),
            ],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(atom("bad")),
            ],
        ),
        Expect::Badarg,
    );
    // Every baud rate in the table; on macOS, POSIX rates succeed and
    // unsupported Linux-only constants (460800+) raise badarg.
    let baud_start = calls.len();
    for baud in [
        0i64, 50, 75, 110, 134, 150, 200, 300, 600, 1200, 1800, 2400, 4800, 9600, 19200,
        38400, 57600, 115200, 230400, 460800, 500000, 576000, 921600, 1000000,
    ] {
        let supported = true;
        let exp = if supported {
            Expect::Ok
        } else {
            Expect::Badarg
        };
        add_tcs(&mut calls, &mut expects, "tcsanow", map(vec![("ispeed", int(baud))]), exp.clone());
        calls.push(RawCall::new("atomvm:posix_tcgetattr/1", 0, vec![Arg::Slot(0)]));
        expects.push(Expect::Ok);
        add_tcs(&mut calls, &mut expects, "tcsanow", map(vec![("ospeed", int(baud))]), exp);
        calls.push(RawCall::new("atomvm:posix_tcgetattr/1", 0, vec![Arg::Slot(0)]));
        expects.push(Expect::Ok);
    }
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        Expect::Ok,
    );
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(&outcomes[..baud_start], &expects[..baud_start]);
    let bauds = [
        0i64, 50, 75, 110, 134, 150, 200, 300, 600, 1200, 1800, 2400, 4800, 9600, 19200,
        38400, 57600, 115200, 230400, 460800, 500000, 576000, 921600, 1000000,
    ];
    for (i, &baud) in bauds.iter().enumerate() {
        let base = baud_start + i * 4;
        let supported = true;
        if supported {
            assert_eq!(outcomes[base], Outcome::Value(atom("ok")), "ispeed {baud}");
            assert_eq!(outcomes[base + 2], Outcome::Value(atom("ok")), "ospeed {baud}");
        } else {
            expect_raise(&outcomes[base], "badarg");
            expect_raise(&outcomes[base + 2], "badarg");
        }
        for (off, key) in [(1, "ispeed"), (3, "ospeed")] {
            match &outcomes[base + off] {
                Outcome::Value(CompareTerm::Tuple(items))
                    if items.len() == 2 && items[0] == atom("ok") =>
                {
                    if let CompareTerm::Map(entries) = &items[1] {
                        assert_eq!(entries.len(), 6);
                        if supported {
                            let val = entries
                                .iter()
                                .find(|(k, _)| k == &atom(key))
                                .map(|(_, v)| v)
                                .unwrap();
                            if baud > 0 {
                                assert_eq!(val, &int(baud), "baud {baud} {key}");
                            } else {
                                assert!(matches!(val, CompareTerm::Int(v) if *v >= 0), "baud 0 {key}: {val:?}");
                            }
                        }
                    } else {
                        panic!("expected map for {key} {baud}");
                    }
                }
                other => panic!("unexpected tcgetattr for {key} {baud}: {other:?}"),
            }
        }
    }
    assert_eq!(outcomes[outcomes.len() - 1], Outcome::Value(atom("ok")));
}



#[test]
fn posix_file_validation_directory_and_select_errors() {
    let _fd_lock = fd_lock();
    let pty = Pty::new();
    let _cwd_lock = cwd_lock();
    let temp_dir = std::env::temp_dir().join(format!(
        "ephyra-posix-extra-{}-{}",
        std::process::id(),
        1
    ));
    let _ = std::fs::remove_dir_all(&temp_dir);
    std::fs::create_dir_all(&temp_dir).unwrap();
    let dir_path = temp_dir.to_str().unwrap().as_bytes().to_vec();
    let file_path = temp_dir.join("f");
    std::fs::write(&file_path, b"data").unwrap();
    let file_bytes = file_path.to_str().unwrap().as_bytes().to_vec();

    let mut calls = Vec::new();
    let mut expects = Vec::new();
    for flags in [atom("o_rdonly"), list(vec![int(0)]), list(vec![atom("o_creat")])] {
        let args = vec![Arg::Desc(binary(&file_bytes)), Arg::Desc(flags)];
        add(&mut calls, &mut expects, RawCall::new("atomvm:posix_open/2", 0, args), Expect::Badarg);
    }
    // Check the error for these flags on a device rather than a directory.
    for (flag, exp) in [
        ("o_exec", if cfg!(target_os = "linux") { Expect::Badarg } else { Expect::ErrAtom("eacces") }),
        ("o_search", if cfg!(target_os = "linux") { Expect::Badarg } else { Expect::ErrAtom("enotdir") }),
        ("o_dsync", Expect::OkResource),
    ] {
        add(
            &mut calls,
            &mut expects,
            RawCall::new(
                "atomvm:posix_open/2",
                0,
                vec![
                    Arg::Desc(binary(b"/dev/null")),
                    Arg::Desc(list(vec![atom(flag)])),
                ],
            ),
            exp,
        );
    }
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/2",
            0,
            vec![
                Arg::Desc(binary(b"/dev/null")),
                Arg::Desc(list(vec![atom("o_bogus")])),
            ],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/2",
            0,
            vec![
                Arg::Desc(atom("bad")),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/3",
            0,
            vec![
                Arg::Desc(binary(b"/dev/null")),
                Arg::Desc(list(vec![atom("o_creat")])),
                Arg::Desc(atom("bad")),
            ],
        ),
        Expect::Badarg,
    );
    // Path and mode validation for file system operations.
    for call in [
        RawCall::new(
            "atomvm:posix_mkfifo/2",
            0,
            vec![Arg::Desc(binary(b"/tmp/ephyra")), Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "atomvm:posix_mkdir/2",
            0,
            vec![Arg::Desc(binary(b"/tmp/ephyra")), Arg::Desc(atom("bad"))],
        ),
        RawCall::new("atomvm:posix_unlink/1", 0, vec![Arg::Desc(atom("bad"))]),
        RawCall::new("atomvm:posix_rmdir/1", 0, vec![Arg::Desc(atom("bad"))]),
        RawCall::new(
            "atomvm:posix_rename/2",
            0,
            vec![Arg::Desc(atom("bad")), Arg::Desc(binary(b"/tmp/x"))],
        ),
        RawCall::new(
            "atomvm:posix_rename/2",
            0,
            vec![Arg::Desc(binary(b"/tmp/x")), Arg::Desc(atom("bad"))],
        ),
        RawCall::new("atomvm:posix_stat/1", 0, vec![Arg::Desc(atom("bad"))]),
        RawCall::new("atomvm:posix_opendir/1", 0, vec![Arg::Desc(atom("bad"))]),
    ] {
        add(&mut calls, &mut expects, call, Expect::Badarg);
    }
    // Open a real directory, read, close and read again.
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_opendir/1", 2, vec![Arg::Desc(binary(&dir_path))]),
        Expect::OkResource,
    );
    let readdir_idx = calls.len();
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_readdir/1", 2, vec![Arg::Slot(2)]),
        Expect::Ok, // verified explicitly below as a valid dirent entry
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_closedir/1", 2, vec![Arg::Slot(2)]),
        Expect::Ok,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_readdir/1", 2, vec![Arg::Slot(2)]),
        Expect::ErrAtom("ebadf"),
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_closedir/1", 2, vec![Arg::Slot(2)]),
        Expect::Ok,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_closedir/1", 2, vec![Arg::Desc(atom("bad"))]),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_readdir/1", 2, vec![Arg::Desc(atom("bad"))]),
        Expect::Badarg,
    );
    // tcgetattr/tcsetattr on a regular file fail with enotty.
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/2",
            3,
            vec![
                Arg::Desc(binary(&file_bytes)),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        ),
        Expect::OkResource,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_tcgetattr/1", 3, vec![Arg::Slot(3)]),
        Expect::Value(error(int(libc::ENOTTY as i64))),
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            3,
            vec![
                Arg::Slot(3),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(map(vec![])),
            ],
        ),
        Expect::Value(error(int(libc::ENOTTY as i64))),
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_close/1", 3, vec![Arg::Slot(3)]),
        Expect::Ok,
    );
    // tcgetattr without heap growth reports out of memory.
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/2",
            4,
            vec![
                Arg::Desc(binary(&pty.path)),
                Arg::Desc(list(vec![atom("o_rdwr"), atom("o_noctty")])),
            ],
        ),
        Expect::OkResource,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_tcgetattr/1", 4, vec![Arg::Slot(4)]).with_flags(1),
        Expect::RaiseOutOfMemory,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_close/1", 4, vec![Arg::Slot(4)]),
        Expect::Ok,
    );
    // Select validation on a valid descriptor.
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_open/2",
            5,
            vec![
                Arg::Desc(binary(b"/dev/null")),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        ),
        Expect::OkResource,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_select_read/3",
            5,
            vec![
                Arg::Slot(5),
                Arg::SelfPid,
                Arg::Desc(atom("bad")),
            ],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_select_read/3",
            5,
            vec![
                Arg::Slot(5),
                Arg::Desc(CompareTerm::Pid(999_999)),
                Arg::Desc(atom("undefined")),
            ],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_select_read/3",
            5,
            vec![
                Arg::Slot(5),
                Arg::SelfPid,
                Arg::Desc(atom("undefined")),
            ],
        ),
        Expect::Ok,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_select_stop/1", 5, vec![Arg::Slot(5)]),
        Expect::Ok,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new(
            "atomvm:posix_select_stop/1",
            5,
            vec![Arg::Desc(atom("bad"))],
        ),
        Expect::Badarg,
    );
    add(
        &mut calls,
        &mut expects,
        RawCall::new("atomvm:posix_close/1", 5, vec![Arg::Slot(5)]),
        Expect::Ok,
    );
    let args = vec![Arg::Desc(binary(&file_bytes)), Arg::Desc(list(vec![atom("o_rdwr")]))];
    add(&mut calls, &mut expects, RawCall::new("atomvm:posix_open/2", 0, args), Expect::OkResource);
    for payload in [atom("bad"), int(42), list(vec![int(65)]), tuple(vec![])] {
        let mut args = vec![Arg::Slot(0), Arg::Desc(payload)];
        add(&mut calls, &mut expects, RawCall::new("atomvm:posix_write/2", 0, args.clone()), Expect::Badarg);
        args.push(Arg::Desc(int(0)));
        add(&mut calls, &mut expects, RawCall::new("atomvm:posix_pwrite/3", 0, args), Expect::Badarg);
    }
    // Neither registration nor cancellation needs to grow the process heap.
    for name in ["atomvm:posix_select_read/3", "atomvm:posix_select_write/3"] {
        let args = vec![Arg::Slot(0), Arg::SelfPid, Arg::Desc(CompareTerm::Ref(42))];
        let stop = RawCall::new("atomvm:posix_select_stop/1", 0, vec![Arg::Slot(0)]);
        add(&mut calls, &mut expects, RawCall::new(name, 0, args).with_flags(1), Expect::Ok);
        add(&mut calls, &mut expects, stop.with_flags(1), Expect::Ok);
    }
    add(&mut calls, &mut expects, RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]), Expect::Ok);
    let (outcomes, left, leaked) = run(&calls);
    assert_eq!(std::fs::read(&file_path).unwrap(), b"data");
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(&outcomes[..readdir_idx], &expects[..readdir_idx]);
    match &outcomes[readdir_idx] {
        Outcome::Value(CompareTerm::Tuple(ok_items))
            if ok_items.len() == 2 && ok_items[0] == atom("ok") =>
        {
            match &ok_items[1] {
                CompareTerm::Tuple(items)
                    if items.len() == 3 && items[0] == atom("dirent") =>
                {
                    assert!(matches!(items[1], CompareTerm::Int(_)));
                    assert!(
                        items[2] == binary(b".")
                            || items[2] == binary(b"..")
                            || items[2] == binary(b"f"),
                        "unexpected dirent name: {:?}",
                        items[2]
                    );
                }
                other => panic!("unexpected dirent payload {other:?}"),
            }
        }
        other => panic!("unexpected readdir outcome {other:?}"),
    }
    verify(&outcomes[readdir_idx + 1..], &expects[readdir_idx + 1..]);

    // getcwd reports an error when the current directory no longer exists.
    let original = std::env::current_dir().unwrap();
    let deleted = temp_dir.join("gone");
    std::fs::create_dir(&deleted).unwrap();
    std::env::set_current_dir(&deleted).unwrap();
    std::fs::remove_dir(&deleted).unwrap();
    let (outcomes, left, leaked) = run(&[RawCall::new("file:get_cwd/0", 0, vec![])]);
    assert!(!left);
    assert_eq!(leaked, 0);
    let reason = expect_error(&outcomes[0]);
    assert_eq!(reason, atom("enoent"));
    std::env::set_current_dir(&original).unwrap();
    let _ = std::fs::remove_dir_all(&temp_dir);
}

fn free_tcp_port() -> u16 {
    std::net::TcpListener::bind(("127.0.0.1", 0))
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

fn free_udp_port() -> u16 {
    std::net::UdpSocket::bind(("127.0.0.1", 0))
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

fn inet_loopback(port: u16) -> CompareTerm {
    map(vec![
        ("family", atom("inet")),
        ("addr", atom("loopback")),
        ("port", int(port as i64)),
    ])
}

fn socket_open(slot: u8, limit: bool) -> RawCall {
    let call = RawCall::new(
        "socket:open/3",
        slot,
        vec![
            Arg::Desc(atom("inet")),
            Arg::Desc(atom("stream")),
            Arg::Desc(atom("tcp")),
        ],
    );
    if limit {
        call.with_flags(1)
    } else {
        call
    }
}

#[test]
fn socket_open_validation_and_limit_paths() {
    let (_outcomes, _left, _leaked) = run(&[]);
    let protocol_error = if cfg!(target_os = "linux") {
        int(libc::EPROTONOSUPPORT as i64)
    } else {
        atom("eprototype")
    };
    let calls = vec![
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("unsupported")),
                Arg::Desc(atom("stream")),
                Arg::Desc(atom("tcp")),
            ],
        ),
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("unsupported")),
                Arg::Desc(atom("tcp")),
            ],
        ),
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("stream")),
                Arg::Desc(atom("unsupported")),
            ],
        ),
        socket_open(0, false),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "socket:open/3",
            1,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("ip")),
            ],
        ),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("stream")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("tcp")),
            ],
        ),
        socket_open(0, true),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ];
    let expects = vec![
        Expect::Badarg,
        Expect::Badarg,
        Expect::Badarg,
        Expect::OkSocket,
        Expect::Ok,
        Expect::OkSocket,
        Expect::Ok,
        Expect::Value(error(protocol_error.clone())),
        Expect::Value(error(protocol_error)),
        Expect::RaiseOutOfMemory,
        Expect::ErrAtom("closed"),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(&outcomes, &expects);
}

#[test]
fn socket_options_select_and_closed_paths() {
    let calls = vec![
        socket_open(0, false),
        RawCall::new(
            "socket:getopt/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "socket:getopt/2",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(tuple(vec![atom("socket"), atom("foo")])),
            ],
        ),
        RawCall::new(
            "socket:getopt/2",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(tuple(vec![atom("otp"), atom("type")])),
            ],
        ),
        RawCall::new(
            "socket:setopt/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(tuple(vec![atom("ip"), atom("add_membership")])),
                Arg::Desc(atom("bad")),
            ],
        ),
        RawCall::new(
            "socket:setopt/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(tuple(vec![atom("ip"), atom("add_membership")])),
                Arg::Desc(map(vec![
                    ("multiaddr", atom("loopback")),
                    ("interface", atom("loopback")),
                ])),
            ],
        ),
        RawCall::new(
            "socket:setopt/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(tuple(vec![atom("ip"), atom("add_membership")])),
                Arg::Desc(map(vec![
                    ("multiaddr", tuple(vec![int(224), int(0), int(0), int(1)])),
                    ("interface", atom("loopback")),
                ])),
            ],
        ),
        RawCall::new(
            "socket:shutdown/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("read_write"))],
        ),
        RawCall::new(
            "socket:nif_select_read/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
        ),
        RawCall::new(
            "socket:nif_select_read_stop/1",
            0,
            vec![Arg::Slot(0)],
        ),
        RawCall::new(
            "socket:nif_select_write/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
        ),
        RawCall::new(
            "socket:nif_select_write_stop/1",
            0,
            vec![Arg::Slot(0)],
        ),
        RawCall::new(
            "socket:nif_select_read/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
        ),
        RawCall::new(
            "socket:nif_select_write/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
        ),
        RawCall::new(
            "socket:nif_select_read_stop/1",
            0,
            vec![Arg::Slot(0)],
        ),
        RawCall::new(
            "socket:nif_select_write_stop/1",
            0,
            vec![Arg::Slot(0)],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "socket:nif_select_read/2",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(CompareTerm::Ref(42)),
            ],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        RawCall::new("socket:nif_select_stop/1", 0, vec![Arg::Slot(0)]),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes.len(), calls.len());
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[1], Outcome::Throw(tuple(vec![atom("invalid"), tuple(vec![atom("socket_option"), atom("bad")])])));
    assert_eq!(outcomes[2], Outcome::Value(error(tuple(vec![atom("invalid"), tuple(vec![atom("socket_option"), tuple(vec![atom("socket"), atom("foo")])])]))));
    assert_eq!(outcomes[3], Outcome::Value(error(tuple(vec![atom("invalid"), tuple(vec![atom("socket_option"), tuple(vec![atom("otp"), atom("type")])])]))));
    assert_eq!(outcomes[4], Outcome::Value(error(tuple(vec![atom("invalid"), tuple(vec![atom("socket_option"), tuple(vec![atom("ip"), atom("add_membership")]), atom("bad")])]))));
    let membership_error = if cfg!(target_os = "linux") {
        int(libc::EPROTO as i64)
    } else {
        atom("eopnotsupp")
    };
    assert_eq!(outcomes[5], Outcome::Value(error(membership_error.clone())));
    assert_eq!(outcomes[6], Outcome::Value(error(membership_error)));
    assert_eq!(outcomes[7], Outcome::Value(error(atom("enotconn"))));
    for index in 8..18 {
        assert_eq!(outcomes[index], Outcome::Value(atom("ok")), "call {index}");
    }
    assert_eq!(outcomes[18], Outcome::Value(error(atom("closed"))));
    assert_eq!(outcomes[19], Outcome::Value(atom("ok")));
}

#[test]
fn socket_recv_accept_and_selected_close_paths() {
    let udp_port = free_udp_port();
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:open/3",
            1,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:bind/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(inet_loopback(udp_port))],
        ),
        RawCall::new(
            "socket:nif_sendto/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(binary(b"hi")),
                Arg::Desc(inet_loopback(udp_port)),
            ],
        ),
        RawCall::new(
            "socket:nif_recv/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(int(4))],
        )
        .with_flags(1),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(
        &outcomes,
        &[
            Expect::OkSocket,
            Expect::OkSocket,
            Expect::Ok,
            Expect::Ok,
            Expect::RaiseOutOfMemory,
            Expect::Ok,
            Expect::Ok,
        ],
    );

    let tcp_port = free_tcp_port();
    let (outcomes, left, leaked) = run(&[
        socket_open(0, false),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(tcp_port))],
        ),
        RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
        socket_open(1, false),
        RawCall::new(
            "socket:nif_connect/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(inet_loopback(tcp_port))],
        ),
        RawCall::new("socket:peername/1", 1, vec![Arg::Slot(1)]).with_flags(4),
        RawCall::new("socket:nif_accept/1", 0, vec![Arg::Slot(0)]).with_flags(1),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[3], Outcome::Value(ok_socket()));
    assert!(
        outcomes[4] == Outcome::Value(atom("ok"))
            || outcomes[4] == Outcome::Value(atom("undefined")),
        "connect: {:?}",
        outcomes[4]
    );
    assert_loopback_peername_map(&outcomes[5], tcp_port);
    verify(&outcomes[6..], &[Expect::RaiseOutOfMemory, Expect::Ok, Expect::Ok]);

    let port = free_udp_port();
    for write in [false, true] {
        let select = if write {
            "socket:nif_select_write/2"
        } else {
            "socket:nif_select_read/2"
        };
        let (outcomes, left, leaked) = run(&[
            RawCall::new(
                "socket:open/3",
                0,
                vec![
                    Arg::Desc(atom("inet")),
                    Arg::Desc(atom("dgram")),
                    Arg::Desc(atom("udp")),
                ],
            ),
            RawCall::new(
                "socket:bind/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new(
                select,
                0,
                vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
            ),
            RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left);
        assert_eq!(leaked, 0);
        verify(
            &outcomes,
            &[Expect::OkSocket, Expect::Ok, Expect::Ok, Expect::Ok],
        );
    }
}

#[test]
fn socket_udp_listen_error_and_close_while_selected_down() {
    let _fd_lock = fd_lock();
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(
        &outcomes,
        &[Expect::OkSocket, Expect::ErrAtom("eopnotsupp"), Expect::Ok],
    );

    let port = free_udp_port();
    let (outcomes, _left, _leaked) = run(&[
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new(
            "socket:nif_select_read/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
        ),
    ]);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
}

#[test]
fn ssl_init_and_validation_paths() {

    let calls = vec![
        RawCall::new("ssl:nif_entropy_init/0", 0, vec![]),
        RawCall::new("ssl:nif_ctr_drbg_init/0", 1, vec![]),
        RawCall::new("ssl:nif_init/0", 2, vec![]),
        RawCall::new("ssl:nif_config_init/0", 3, vec![]),
        RawCall::new(
            "ssl:nif_ctr_drbg_seed/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Slot(1),
                Arg::Desc(binary(b"")),
            ],
        ),
        RawCall::new(
            "ssl:nif_ctr_drbg_seed/3",
            0,
            vec![
                Arg::Slot(1),
                Arg::Slot(1),
                Arg::Desc(binary(b"")),
            ],
        ),
        RawCall::new(
            "ssl:nif_ctr_drbg_seed/3",
            0,
            vec![
                Arg::Slot(1),
                Arg::Slot(0),
                Arg::Desc(int(1)),
            ],
        ),
        RawCall::new(
            "ssl:nif_ctr_drbg_seed/3",
            1,
            vec![
                Arg::Slot(1),
                Arg::Slot(0),
                Arg::Desc(binary(b"")),
            ],
        ),
        RawCall::new(
            "ssl:nif_config_defaults/3",
            3,
            vec![
                Arg::Slot(0),
                Arg::Desc(atom("client")),
                Arg::Desc(atom("stream")),
            ],
        ),
        RawCall::new(
            "ssl:nif_config_defaults/3",
            3,
            vec![
                Arg::Slot(3),
                Arg::Desc(atom("bad")),
                Arg::Desc(atom("stream")),
            ],
        ),
        RawCall::new(
            "ssl:nif_config_defaults/3",
            3,
            vec![
                Arg::Slot(3),
                Arg::Desc(atom("client")),
                Arg::Desc(atom("bad")),
            ],
        ),
        RawCall::new(
            "ssl:nif_config_defaults/3",
            3,
            vec![
                Arg::Slot(3),
                Arg::Desc(atom("client")),
                Arg::Desc(atom("stream")),
            ],
        ),
        RawCall::new(
            "ssl:nif_conf_authmode/2",
            3,
            vec![Arg::Slot(0), Arg::Desc(atom("none"))],
        ),
        RawCall::new(
            "ssl:nif_conf_rng/2",
            3,
            vec![Arg::Slot(0), Arg::Slot(1)],
        ),
        RawCall::new(
            "ssl:nif_conf_rng/2",
            3,
            vec![Arg::Slot(3), Arg::Slot(0)],
        ),
        RawCall::new(
            "ssl:nif_conf_rng/2",
            3,
            vec![Arg::Slot(3), Arg::Slot(1)],
        ),
        RawCall::new(
            "ssl:nif_set_hostname/2",
            2,
            vec![Arg::Slot(0), Arg::Desc(binary(b"localhost"))],
        ),
        RawCall::new(
            "ssl:nif_set_hostname/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(int(1))],
        ),
        RawCall::new(
            "ssl:nif_set_hostname/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(binary(&[b'a'; 300]))],
        ),
        RawCall::new(
            "ssl:nif_set_hostname/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(binary(b""))],
        ),
        RawCall::new(
            "ssl:nif_setup/2",
            2,
            vec![Arg::Slot(0), Arg::Slot(3)],
        ),
        RawCall::new(
            "ssl:nif_setup/2",
            2,
            vec![Arg::Slot(2), Arg::Slot(0)],
        ),
        RawCall::new(
            "ssl:nif_setup/2",
            2,
            vec![Arg::Slot(2), Arg::Slot(3)],
        ),
        RawCall::new(
            "ssl:nif_conf_authmode/2",
            3,
            vec![Arg::Slot(3), Arg::Desc(atom("none"))],
        ),
        RawCall::new(
            "ssl:nif_handshake_step/1",
            2,
            vec![Arg::Slot(0)],
        ),
        RawCall::new("ssl:nif_close_notify/1", 2, vec![Arg::Slot(0)]),
        RawCall::new(
            "ssl:nif_write/2",
            2,
            vec![Arg::Slot(0), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new("ssl:nif_read/2", 2, vec![Arg::Slot(0), Arg::Desc(int(1))]),
        RawCall::new("ssl:nif_read/2", 2, vec![Arg::Slot(2), Arg::Desc(int(-1))]),
        RawCall::new("ssl:nif_write/2", 2, vec![Arg::Slot(2), Arg::Desc(int(1))]),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes.len(), calls.len());
    for index in [0, 1, 2, 3] {
        assert_eq!(outcomes[index], Outcome::Value(atom("resource")), "call {index}");
    }
    for index in [4, 5, 6, 8, 9, 10, 12, 13, 14, 16, 17, 20, 21, 24, 25, 26, 27, 28, 29] {
        match &outcomes[index] {
            Outcome::Raise(term) => assert_eq!(term, &atom("badarg"), "call {index}"),
            other => panic!("call {index}: expected badarg, got {other:?}"),
        }
    }
    for index in [7, 11, 15, 22] {
        assert_eq!(outcomes[index], Outcome::Value(atom("ok")), "call {index}");
    }
    assert_eq!(outcomes[18], Outcome::Raise(atom("badarg")), "long hostname");
    assert_eq!(outcomes[19], Outcome::Value(atom("ok")), "empty hostname");
    assert_eq!(outcomes[23], Outcome::Value(atom("ok")));

    let (outcomes, left, leaked) = run(&[
        RawCall::new("ssl:nif_init/0", 0, vec![]),
        RawCall::new("ssl:nif_read/2", 0, vec![Arg::Slot(0), Arg::Desc(int(16))]).with_flags(1),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(&outcomes, &[Expect::Resource, Expect::RaiseOutOfMemory]);

    let (outcomes, left, leaked) = run(&[
        RawCall::new("ssl:nif_init/0", 0, vec![]),
        RawCall::new("socket:open/3", 1, vec![
            Arg::Desc(atom("inet")),
            Arg::Desc(atom("stream")),
            Arg::Desc(atom("tcp")),
        ]),
        RawCall::new("ssl:nif_entropy_init/0", 2, vec![]),
        RawCall::new("ssl:nif_set_bio/2", 0, vec![Arg::Slot(2), Arg::Slot(1)]),
        RawCall::new("ssl:nif_set_bio/2", 0, vec![Arg::Slot(0), Arg::Desc(atom("bad"))]),
        RawCall::new("ssl:nif_set_bio/2", 0, vec![Arg::Slot(0), Arg::Slot(1)]),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[1], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[2], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[3], Outcome::Raise(atom("badarg")));
    assert_eq!(outcomes[4], Outcome::Raise(atom("badarg")));
    assert_eq!(outcomes[5], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[6], Outcome::Value(atom("ok")));
}

#[test]
fn socket_address_send_and_connect_error_paths() {
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("broadcast"))],
        ),
        RawCall::new(
            "socket:nif_send/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(binary(b"hi"))],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    verify(
        &outcomes,
        &[
            Expect::OkSocket,
            if cfg!(target_os = "linux") { Expect::Ok } else { Expect::ErrAtom("eaddrnotavail") },
            Expect::Value(error(atom("edestaddrreq"))),
            Expect::Ok,
        ],
    );

    let (outcomes, left, leaked) = run(&[
        socket_open(0, false),
        RawCall::new(
            "socket:nif_connect/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(0))],
        ),
        RawCall::new("socket:nif_connect_result/1", 0, vec![Arg::Slot(0)]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    if cfg!(target_os = "linux") {
        assert_eq!(outcomes[1], Outcome::Value(atom("undefined")));
        assert_eq!(outcomes[2], Outcome::Value(error(atom("econnrefused"))));
    } else {
        assert_eq!(outcomes[1], Outcome::Value(error(atom("eaddrnotavail"))));
        assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
    }
    assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
}

#[test]
fn socket_linger_reset_recv_path_and_ssl_error_results() {
    let port = free_tcp_port();
    let (outcomes, left, leaked) = run(&[
        socket_open(0, false),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
        socket_open(1, false),
        RawCall::new(
            "socket:nif_connect/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new("socket:peername/1", 1, vec![Arg::Slot(1)]).with_flags(4),
        RawCall::new("socket:nif_accept/1", 2, vec![Arg::Slot(0)]).with_flags(4),
        RawCall::new(
            "socket:setopt/3",
            2,
            vec![
                Arg::Slot(2),
                Arg::Desc(tuple(vec![atom("socket"), atom("linger")])),
                Arg::Desc(map(vec![
                    ("onoff", atom("true")),
                    ("linger", int(0)),
                ])),
            ],
        ),
        RawCall::new("socket:close/1", 2, vec![Arg::Slot(2)]),
        RawCall::new(
            "socket:nif_recv/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(int(4))],
        ),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    for index in [0, 3, 6] {
        assert_eq!(outcomes[index], Outcome::Value(ok_socket()), "call {index}");
    }
    for index in [1, 2, 7, 8, 10, 11] {
        assert_eq!(outcomes[index], Outcome::Value(atom("ok")), "call {index}");
    }
    assert!(
        outcomes[4] == Outcome::Value(atom("ok"))
            || outcomes[4] == Outcome::Value(atom("undefined")),
        "connect: {:?}",
        outcomes[4]
    );
    assert_loopback_peername_map(&outcomes[5], port);
    assert!(
        outcomes[9] == Outcome::Value(error(atom("closed")))
            || outcomes[9] == Outcome::Value(error(atom("timeout"))),
        "recv after linger=0 close: {:?}",
        outcomes[9]
    );

    let (outcomes, left, leaked) = run(&[
        RawCall::new("ssl:nif_init/0", 0, vec![]),
        RawCall::new("ssl:nif_close_notify/1", 0, vec![Arg::Slot(0)]),
        RawCall::new("ssl:nif_handshake_step/1", 0, vec![Arg::Slot(0)]),
        RawCall::new("ssl:nif_init/0", 1, vec![]),
        RawCall::new(
            "ssl:nif_close_notify/1",
            1,
            vec![Arg::Slot(1)],
        )
        .with_flags(1),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes.len(), 5);
    assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[1], Outcome::Value(error(int(-28928))));
    assert_eq!(outcomes[2], Outcome::Value(error(int(-28928))));
    assert_eq!(outcomes[3], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[4], Outcome::Raise(atom("out_of_memory")));
}

fn aes_cbc_encrypt_oracle(key: &[u8], iv: &[u8], plaintext: &[u8]) -> Vec<u8> {
    assert_eq!(iv.len(), 16);
    assert_eq!(plaintext.len() % 16, 0);
    let mut prev: [u8; 16] = iv.try_into().unwrap();
    let mut out = Vec::with_capacity(plaintext.len());
    for chunk in plaintext.chunks_exact(16) {
        let mut block = [0u8; 16];
        for i in 0..16 {
            block[i] = chunk[i] ^ prev[i];
        }
        prev = aes_encrypt_block(key, &block);
        out.extend_from_slice(&prev);
    }
    out
}

fn aes_cbc_decrypt_oracle(key: &[u8], iv: &[u8], ciphertext: &[u8]) -> Vec<u8> {
    assert_eq!(iv.len(), 16);
    assert_eq!(ciphertext.len() % 16, 0);
    let mut prev: [u8; 16] = iv.try_into().unwrap();
    let mut out = Vec::with_capacity(ciphertext.len());
    for chunk in ciphertext.chunks_exact(16) {
        let ct: [u8; 16] = chunk.try_into().unwrap();
        let dec = aes_decrypt_block(key, &ct);
        for i in 0..16 {
            out.push(dec[i] ^ prev[i]);
        }
        prev = ct;
    }
    out
}

#[test]
fn posix_and_socket_malloc_failure_sweeps() {
    let _fd_lock = fd_lock();
    for (target_name, max_fail, expected_oom_indices) in [
        ("socket:nif_recv/2", 5u16, &[1u16, 2][..]),
        ("socket:nif_recvfrom/2", 5u16, &[1u16, 2, 3][..]),
    ] {
        for fail_at in 1..=max_fail {
            let udp_port = free_udp_port();
            let calls = vec![
                RawCall::new(
                    "socket:open/3",
                    0,
                    vec![
                        Arg::Desc(atom("inet")),
                        Arg::Desc(atom("dgram")),
                        Arg::Desc(atom("udp")),
                    ],
                ),
                RawCall::new(
                    "socket:open/3",
                    1,
                    vec![
                        Arg::Desc(atom("inet")),
                        Arg::Desc(atom("dgram")),
                        Arg::Desc(atom("udp")),
                    ],
                ),
                RawCall::new(
                    "socket:bind/2",
                    1,
                    vec![Arg::Slot(1), Arg::Desc(inet_loopback(udp_port))],
                ),
                RawCall::new(
                    "socket:nif_sendto/3",
                    0,
                    vec![
                        Arg::Slot(0),
                        Arg::Desc(binary(b"hi")),
                        Arg::Desc(inet_loopback(udp_port)),
                    ],
                ),
                RawCall::new(target_name, 1, vec![Arg::Slot(1), Arg::Desc(int(4))])
                    .with_flags(4)
                    .with_malloc_fail_at(fail_at),
                RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
                RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
            ];
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left, "{target_name} fail_at={fail_at}");
            assert_eq!(leaked, 0, "{target_name} fail_at={fail_at}");
            assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
            assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
            if expected_oom_indices.contains(&fail_at) {
                assert_eq!(
                    outcomes[4],
                    Outcome::Raise(atom("out_of_memory")),
                    "{target_name} fail_at={fail_at}"
                );
            } else if target_name == "socket:nif_recv/2" {
                assert_eq!(
                    outcomes[4],
                    Outcome::Value(tuple(vec![atom("ok"), binary(b"hi")])),
                    "{target_name} fail_at={fail_at}"
                );
            } else {
                match &outcomes[4] {
                    Outcome::Value(CompareTerm::Tuple(items))
                        if items.len() == 2 && items[0] == atom("ok") =>
                    {
                        match &items[1] {
                            CompareTerm::Tuple(pair)
                                if pair.len() == 2 && pair[1] == binary(b"hi") =>
                            {
                                assert!(matches!(&pair[0], CompareTerm::Map(_)));
                            }
                            other => panic!("{target_name} fail_at={fail_at}: {other:?}"),
                        }
                    }
                    other => panic!("{target_name} fail_at={fail_at}: {other:?}"),
                }
            }
        }
    }

    for target_name in ["socket:nif_select_read/2", "socket:nif_select_write/2"] {
        for fail_at in 1..=5u16 {
            let port = free_udp_port();
            let calls = vec![
                RawCall::new(
                    "socket:open/3",
                    0,
                    vec![
                        Arg::Desc(atom("inet")),
                        Arg::Desc(atom("dgram")),
                        Arg::Desc(atom("udp")),
                    ],
                ),
                RawCall::new(
                    "socket:bind/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
                ),
                RawCall::new(
                    target_name,
                    0,
                    vec![Arg::Slot(0), Arg::Desc(atom("undefined"))],
                )
                .with_malloc_fail_at(fail_at),
                RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
            ];
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left, "{target_name} fail_at={fail_at}");
            assert_eq!(leaked, 0, "{target_name} fail_at={fail_at}");
            let expected = match fail_at {
                1..=3 => Outcome::Raise(atom("noproc")),
                4 | 5 => Outcome::Raise(atom("out_of_memory")),
                _ => Outcome::Value(atom("ok")),
            };
            assert_eq!(
                outcomes[2], expected,
                "{target_name} fail_at={fail_at}"
            );
        }
    }

    let tcp_port = free_tcp_port();
    let calls = vec![
        socket_open(0, false),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(tcp_port))],
        ),
        RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
        socket_open(1, false),
        RawCall::new(
            "socket:nif_connect/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(inet_loopback(tcp_port))],
        ),
        RawCall::new("socket:peername/1", 1, vec![Arg::Slot(1)]).with_flags(4),
        RawCall::new("socket:nif_accept/1", 2, vec![Arg::Slot(0)]).with_malloc_fail_at(1),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[6], Outcome::Raise(atom("out_of_memory")));

    // Explicit select references exercise notification construction with both
    // socket and select references present.
    for target_name in ["socket:nif_select_read/2", "socket:nif_select_write/2"] {
        let port = free_udp_port();
        let calls = vec![
            RawCall::new(
                "socket:open/3",
                0,
                vec![
                    Arg::Desc(atom("inet")),
                    Arg::Desc(atom("dgram")),
                    Arg::Desc(atom("udp")),
                ],
            ),
            RawCall::new(
                "socket:bind/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new(
                target_name,
                0,
                vec![Arg::Slot(0), Arg::Desc(CompareTerm::Ref(7))],
            ),
            RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        ];
        let (outcomes, left, leaked) = run(&calls);
        assert!(!left);
        assert_eq!(leaked, 0);
        assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
    }

    // UDP connect completes immediately on BSD sockets.
    let udp_port = free_udp_port();
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new(
            "socket:nif_connect/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(udp_port))],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));

    assert_closed_connect();
}

fn assert_closed_connect() {
    // A refused connection never has a peer. Wait only if connect is pending.
    let closed_port = free_tcp_port();
    let (outcomes, left, leaked) = run(&[
        socket_open(0, false),
        RawCall::new(
            "socket:nif_connect/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(closed_port))],
        )
        .with_flags(4),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[1], Outcome::Value(error(atom("econnrefused"))));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
}

fn expect_exact_oom(outcome: &Outcome, label: &str) {
    assert_eq!(
        *outcome,
        Outcome::Raise(atom("out_of_memory")),
        "{label}: expected error:out_of_memory"
    );
}

fn assert_crypto_error3(outcome: &Outcome, label: &str) {
    match outcome {
        Outcome::Raise(CompareTerm::Tuple(items)) if items.len() == 3 => {
            assert!(matches!(&items[0], CompareTerm::Atom(_)), "{label}: {items:?}");
            assert!(
                matches!(&items[1], CompareTerm::Tuple(loc) if loc.len() == 2),
                "{label}: {items:?}"
            );
            assert!(
                matches!(&items[2], CompareTerm::List(_, _)),
                "{label}: {items:?}"
            );
        }
        other => panic!("{label}: expected 3-tuple crypto exception, got {other:?}"),
    }
}

#[test]
fn crypto_streaming_state_operations() {
    let key16 = binary(&[0u8; 16]);
    let iv16 = binary(&[0u8; 16]);
    let data16 = binary(&[0u8; 16]);
    let calls = vec![
        RawCall::new("crypto:hash_init/1", 0, vec![Arg::Desc(atom("sha256"))]),
        RawCall::new(
            "crypto:hash_update/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(binary(b"abc"))],
        ),
        RawCall::new(
            "crypto:hash_update/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom("bad"))],
        ),
        RawCall::new("crypto:hash_final/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "crypto:mac_init/3",
            1,
            vec![
                Arg::Desc(atom("hmac")),
                Arg::Desc(atom("sha256")),
                Arg::Desc(binary(&[1u8; 16])),
            ],
        ),
        RawCall::new(
            "crypto:mac_update/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(binary(b"abc"))],
        ),
        RawCall::new(
            "crypto:mac_update/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "crypto:mac_finalN/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(int(8))],
        ),
        RawCall::new("crypto:mac_final/1", 1, vec![Arg::Slot(1)]),
        RawCall::new(
            "crypto:mac_init/3",
            6,
            vec![
                Arg::Desc(atom("hmac")),
                Arg::Desc(atom("sha256")),
                Arg::Desc(binary(&[2u8; 16])),
            ],
        ),
        RawCall::new(
            "crypto:mac_update/2",
            6,
            vec![Arg::Slot(6), Arg::Desc(binary(b"def"))],
        ),
        RawCall::new("crypto:mac_final/1", 6, vec![Arg::Slot(6)]),
        RawCall::new(
            "crypto:crypto_init/4",
            2,
            vec![
                Arg::Desc(atom("aes_128_cbc")),
                Arg::Desc(key16.clone()),
                Arg::Desc(iv16.clone()),
                Arg::Desc(atom("true")),
            ],
        ),
        RawCall::new(
            "crypto:crypto_update/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(data16.clone())],
        ),
        RawCall::new(
            "crypto:crypto_update/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(atom("bad"))],
        ),
        RawCall::new("crypto:crypto_final/1", 2, vec![Arg::Slot(2)]),
        RawCall::new(
            "crypto:crypto_update/2",
            2,
            vec![Arg::Slot(2), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new("crypto:crypto_final/1", 2, vec![Arg::Slot(2)]),
        // Padding none with a partial block must reject the final call.
        RawCall::new(
            "crypto:crypto_init/4",
            3,
            vec![
                Arg::Desc(atom("aes_128_cbc")),
                Arg::Desc(key16.clone()),
                Arg::Desc(iv16.clone()),
                Arg::Desc(list(vec![
                    tuple(vec![atom("padding"), atom("none")]),
                    tuple(vec![atom("encrypt"), atom("true")]),
                ])),
            ],
        ),
        RawCall::new(
            "crypto:crypto_update/2",
            3,
            vec![Arg::Slot(3), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new("crypto:crypto_final/1", 3, vec![Arg::Slot(3)]),
        // Default padding silently drops a partial block.
        RawCall::new(
            "crypto:crypto_init/4",
            4,
            vec![
                Arg::Desc(atom("aes_128_cbc")),
                Arg::Desc(key16.clone()),
                Arg::Desc(iv16.clone()),
                Arg::Desc(atom("true")),
            ],
        ),
        RawCall::new(
            "crypto:crypto_update/2",
            4,
            vec![Arg::Slot(4), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new("crypto:crypto_final/1", 4, vec![Arg::Slot(4)]),
        // Invalid inputs on stateful operations.
        RawCall::new(
            "crypto:mac_update/2",
            5,
            vec![Arg::Desc(atom("bad")), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new(
            "crypto:hash_update/2",
            5,
            vec![Arg::Desc(atom("bad")), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new(
            "crypto:mac_final/1",
            5,
            vec![Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "crypto:mac_finalN/2",
            5,
            vec![Arg::Desc(atom("bad")), Arg::Desc(int(4))],
        ),
        RawCall::new(
            "crypto:hash_final/1",
            5,
            vec![Arg::Desc(atom("bad"))],
        ),
        RawCall::new(
            "crypto:crypto_update/2",
            5,
            vec![Arg::Desc(atom("bad")), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new(
            "crypto:crypto_final/1",
            5,
            vec![Arg::Desc(atom("bad"))],
        ),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    let exp_hash = oracle_hash(b"sha256", b"abc").unwrap().0;
    let exp_mac1 = oracle_hmac(b"sha256", &[1u8; 16], b"abc").unwrap();
    let exp_mac2 = oracle_hmac(b"sha256", &[2u8; 16], b"def").unwrap();
    let exp_ct = aes_cbc_encrypt_oracle(&[0u8; 16], &[0u8; 16], &[0u8; 16]);
    for index in [0usize, 1, 4, 5, 9, 10, 12, 18, 21] {
        assert_eq!(
            outcomes[index],
            Outcome::Value(atom("resource")),
            "call {index}: {:?}",
            outcomes[index]
        );
    }
    assert_eq!(outcomes[3], Outcome::Value(binary(&exp_hash)));
    assert_eq!(outcomes[7], Outcome::Value(binary(&exp_mac1[..8])));
    assert_eq!(outcomes[11], Outcome::Value(binary(&exp_mac2)));
    assert_eq!(outcomes[13], Outcome::Value(binary(&exp_ct)));
    assert_eq!(outcomes[15], Outcome::Value(binary(&[])));
    assert_eq!(outcomes[19], Outcome::Value(binary(&[])));
    assert_eq!(outcomes[22], Outcome::Value(binary(&[])));
    assert_eq!(outcomes[23], Outcome::Value(binary(&[])));
    assert_crypto_error3(&outcomes[6], "mac_update bad text");
    assert_crypto_error3(&outcomes[8], "mac_final after mac_finalN");
    assert_crypto_error3(&outcomes[14], "crypto_update bad binary");
    assert_eq!(outcomes[2], Outcome::Raise(atom("badarg")), "call 2: {:?}", outcomes[2]);
    for index in [16usize, 17, 24, 25, 26, 27, 28, 29, 30] {
        assert_crypto_error3(&outcomes[index], &format!("call {index}"));
    }
    // Padding none with a partial block raises a crypto 3-tuple exception.
    assert_crypto_error3(&outcomes[20], "crypto_final padding none partial");
}

#[test]
fn crypto_streaming_allocation_and_heap_failure_paths() {
    let key16 = binary(&[0u8; 16]);
    let iv16 = binary(&[0u8; 16]);
    let init_hash = || RawCall::new("crypto:hash_init/1", 0, vec![Arg::Desc(atom("sha256"))]);
    let init_mac = |slot: u8| {
        RawCall::new(
            "crypto:mac_init/3",
            slot,
            vec![
                Arg::Desc(atom("hmac")),
                Arg::Desc(atom("sha256")),
                Arg::Desc(binary(&[1u8; 16])),
            ],
        )
    };
    let init_cipher = |slot: u8, options: CompareTerm| {
        RawCall::new(
            "crypto:crypto_init/4",
            slot,
            vec![
                Arg::Desc(atom("aes_128_cbc")),
                Arg::Desc(key16.clone()),
                Arg::Desc(iv16.clone()),
                Arg::Desc(options),
            ],
        )
    };

    // Heap-limit failures after valid state creation.
    let calls = vec![
        init_hash(),
        RawCall::new(
            "crypto:hash_update/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(binary(b"x"))],
        )
        .with_flags(1),
        RawCall::new("crypto:hash_final/1", 0, vec![Arg::Slot(0)]).with_flags(1),
        init_mac(1),
        RawCall::new("crypto:mac_final/1", 1, vec![Arg::Slot(1)]).with_flags(1),
        init_mac(1),
        RawCall::new(
            "crypto:mac_finalN/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(int(4))],
        )
        .with_flags(1),
        init_cipher(2, atom("true")),
        init_mac(3).with_flags(1),
        init_cipher(4, atom("true")).with_flags(1),
        init_cipher(5, atom("true")),
        RawCall::new(
            "crypto:crypto_update/2",
            5,
            vec![Arg::Slot(5), Arg::Desc(binary(&[0u8; 16]))],
        )
        .with_flags(1),
        init_cipher(6, atom("true")),
        RawCall::new("crypto:crypto_final/1", 6, vec![Arg::Slot(6)]).with_flags(1),
        init_cipher(7, atom("true")),
        RawCall::new(
            "crypto:crypto_update/2",
            7,
            vec![Arg::Slot(7), Arg::Desc(binary(b"x"))],
        ),
        RawCall::new("crypto:crypto_final/1", 7, vec![Arg::Slot(7)]).with_flags(1),
    ];
    let expected_raise = [1usize, 2, 4, 6, 8, 9, 11, 13, 16];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    for (index, outcome) in outcomes.iter().enumerate() {
        if expected_raise.contains(&index) {
            expect_exact_oom(outcome, &format!("heap limit call {index}"));
        } else if index == 15 {
            assert_eq!(
                *outcome,
                Outcome::Value(binary(&[])),
                "call {index}: {outcome:?}"
            );
        } else {
            assert_eq!(
                *outcome,
                Outcome::Value(atom("resource")),
                "call {index}: {outcome:?}"
            );
        }
    }

    // Malloc failures on the first allocation of each operation.
    let cases: Vec<(&str, Vec<RawCall>, Vec<usize>)> = vec![
        ("hash_init", vec![init_hash().with_malloc_fail_at(1)], vec![0]),
        (
            "hash_update",
            vec![
                init_hash(),
                RawCall::new(
                    "crypto:hash_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(binary(b"x"))],
                )
                .with_malloc_fail_at(1),
            ],
            vec![1],
        ),
        ("mac_init", vec![init_mac(1).with_malloc_fail_at(1)], vec![0]),
        (
            "mac_finalN",
            vec![
                init_mac(1),
                RawCall::new(
                    "crypto:mac_finalN/2",
                    1,
                    vec![Arg::Slot(1), Arg::Desc(int(4))],
                )
                .with_malloc_fail_at(1),
            ],
            vec![1],
        ),
        (
            "crypto_init",
            vec![init_cipher(2, atom("true")).with_malloc_fail_at(1)],
            vec![0],
        ),
        (
            "crypto_update",
            vec![
                init_cipher(3, atom("true")),
                RawCall::new(
                    "crypto:crypto_update/2",
                    3,
                    vec![Arg::Slot(3), Arg::Desc(binary(&[0u8; 16]))],
                )
                .with_malloc_fail_at(1),
            ],
            vec![1],
        ),
        (
            "crypto_final",
            vec![
                init_cipher(4, atom("true")),
                RawCall::new("crypto:crypto_final/1", 4, vec![Arg::Slot(4)])
                    .with_malloc_fail_at(1),
            ],
            vec![1],
        ),
    ];
    for (label, calls, expected_raise) in cases {
        let (outcomes, left, leaked) = run(&calls);
        assert!(!left, "{label}");
        assert_eq!(leaked, 0, "{label}");
        for (index, outcome) in outcomes.iter().enumerate() {
            if expected_raise.contains(&index) {
                expect_exact_oom(outcome, &format!("{label} call {index}"));
            } else {
                assert_eq!(
                    *outcome,
                    Outcome::Value(atom("resource")),
                    "{label} call {index}: {outcome:?}"
                );
            }
        }
    }
}

#[test]
fn ssl_and_posix_extra_allocation_and_validation_paths() {
    let _fd_lock = fd_lock();
    warmup_clock_settime_fd();
    let temp_dir = std::env::temp_dir().join(format!(
        "ephyra-posix-oom-{}-{}",
        std::process::id(),
        2
    ));
    let _ = std::fs::remove_dir_all(&temp_dir);
    std::fs::create_dir_all(&temp_dir).unwrap();
    std::fs::write(temp_dir.join("entry"), b"payload").unwrap();
    let dir_path = temp_dir.to_str().unwrap().as_bytes().to_vec();
    let file_path = temp_dir.join("entry");
    let file_bytes = file_path.to_str().unwrap().as_bytes().to_vec();

    // POSIX open resource allocation failure closes the just-opened fd.
    let (outcomes, left, leaked) = run(&[RawCall::new(
        "atomvm:posix_open/2",
        0,
        vec![
            Arg::Desc(binary(&file_bytes)),
            Arg::Desc(list(vec![atom("o_rdonly")])),
        ],
    )
    .with_malloc_fail_at(2)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "out_of_memory");

    // Directory resource allocation and readdir heap failure paths.
    let (outcomes, left, leaked) = run(&[
        RawCall::new("atomvm:posix_opendir/1", 0, vec![Arg::Desc(binary(&dir_path))]).with_malloc_fail_at(2),
        RawCall::new("atomvm:posix_opendir/1", 1, vec![Arg::Desc(binary(&dir_path))]),
        RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(1)]).with_flags(1),
        RawCall::new("atomvm:posix_closedir/1", 1, vec![Arg::Slot(1)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "out_of_memory");
    assert_eq!(outcomes[1], Outcome::Value(ok_resource()));
    assert_eq!(outcomes[2], Outcome::Raise(atom("out_of_memory")));
    assert_eq!(outcomes[3], Outcome::Value(atom("ok")));

    // Subprocess argument list calloc failure and post-spawn heap limit.
    let (outcomes, left, leaked) = run(&[RawCall::new(
        "atomvm:subprocess/4",
        0,
        vec![
            Arg::Desc(binary(b"/bin/echo")),
            Arg::Desc(list(vec![binary(b"/bin/echo")])),
            Arg::Desc(atom("undefined")),
            Arg::Desc(atom("undefined")),
        ],
    )
    .with_malloc_fail_at(2)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "badarg");

    let (outcomes, left, leaked) = run(&[RawCall::new(
        "atomvm:subprocess/4",
        0,
        vec![
            Arg::Desc(binary(b"/bin/echo")),
            Arg::Desc(list(vec![binary(b"/bin/echo")])),
            Arg::Desc(atom("undefined")),
            Arg::Desc(atom("undefined")),
        ],
    )
    .with_flags(1)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")));

    // Path conversion failures for mkfifo/mkdir and stat allocation failure.
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "atomvm:posix_mkfifo/2",
            0,
            vec![Arg::Desc(atom("bad")), Arg::Desc(int(0o666))],
        ),
        RawCall::new(
            "atomvm:posix_mkdir/2",
            0,
            vec![Arg::Desc(atom("bad")), Arg::Desc(int(0o777))],
        ),
        RawCall::new(
            "atomvm:posix_stat/1",
            0,
            vec![Arg::Desc(binary(&file_bytes))],
        )
        .with_malloc_fail_at(2),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "badarg");
    expect_raise(&outcomes[1], "badarg");
    expect_raise(&outcomes[2], "out_of_memory");

    // clock_settime failure path with heap growth disabled.
    let (outcomes, left, leaked) = run(&[RawCall::new(
        "atomvm:posix_clock_settime/2",
        0,
        vec![
            Arg::Desc(atom("realtime")),
            Arg::Desc(tuple(vec![int(0), int(0)])),
        ],
    )
    .with_flags(1)]);
    assert!(!left);
    assert_eq!(leaked, 0, "leaked {leaked} descriptors");
    expect_raise(&outcomes[0], "out_of_memory");

    // tcsetattr validation: invalid resource and invalid baud rates.
    let pty = Pty::new();
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Desc(atom("bad")),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(map(vec![])),
            ],
        ),
        open_call(&pty),
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(map(vec![("ispeed", int(-1))])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(map(vec![("ospeed", int(-1))])),
            ],
        ),
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "badarg");
    assert_eq!(outcomes[1], Outcome::Value(ok_resource()));
    expect_raise(&outcomes[2], "badarg");
    expect_raise(&outcomes[3], "badarg");
    assert_eq!(outcomes[4], Outcome::Value(atom("ok")));

    // getcwd allocation failure and heap limit on the success path.
    let (outcomes, left, leaked) = run(&[RawCall::new("file:get_cwd/0", 0, vec![])
        .with_malloc_fail_at(1)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "out_of_memory");
    let (outcomes, left, leaked) = run(&[RawCall::new("file:get_cwd/0", 0, vec![]).with_flags(1)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")));

    // getcwd error path with heap growth disabled.
    let _cwd_lock = cwd_lock();
    let original = std::env::current_dir().unwrap();
    let deleted = temp_dir.join("gone");
    std::fs::create_dir(&deleted).unwrap();
    std::env::set_current_dir(&deleted).unwrap();
    std::fs::remove_dir(&deleted).unwrap();
    let (outcomes, left, leaked) = run(&[RawCall::new("file:get_cwd/0", 0, vec![]).with_flags(1)]);
    std::env::set_current_dir(&original).unwrap();
    let _ = std::fs::remove_dir_all(&temp_dir);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")));
}

#[test]
fn resolver_string_allocation_errors() {
    let _fd_lock = fd_lock();
    warmup_getaddrinfo_fd();
    let lookup = RawCall::new(
        "net:getaddrinfo_nif/2",
        0,
        vec![Arg::Desc(binary(b"127.0.0.1")), Arg::Desc(binary(b"80"))],
    );
    // Each binary needs a C string. Both conversion failures are badarg.
    let (outcomes, left, leaked) = run(&[
        lookup.clone().with_malloc_fail_at(1),
        lookup.clone().with_malloc_fail_at(2),
        lookup,
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    expect_raise(&outcomes[0], "badarg");
    expect_raise(&outcomes[1], "badarg");
    assert!(matches!(&outcomes[2], Outcome::Value(CompareTerm::Tuple(pair)) if pair[0] == atom("ok")));
}

#[test]
fn net_getaddrinfo_and_socket_extra_paths() {
    let _fd_lock = fd_lock();
    warmup_getaddrinfo_fd();
    // Cross-check getaddrinfo and gethostname against libc.
    let expected_hostname = unsafe {
        let mut buf = [0u8; 256];
        assert_eq!(libc::gethostname(buf.as_mut_ptr().cast(), buf.len()), 0);
        let cstr = std::ffi::CStr::from_ptr(buf.as_ptr().cast());
        cstr.to_bytes().to_vec()
    };
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(binary(b"127.0.0.1")),
                Arg::Desc(binary(b"80")),
            ],
        ),
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(binary(b"127.0.0.1")),
                Arg::Desc(binary(b"nosuchservice")),
            ],
        ),
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(atom("undefined")),
                Arg::Desc(binary(b"80")),
            ],
        ),
        RawCall::new("net:gethostname/0", 0, vec![]),
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(atom("undefined")),
                Arg::Desc(atom("undefined")),
            ],
        ),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0, "leaked {leaked} descriptors");
    match &outcomes[0] {
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            assert!(
                matches!(&items[1], CompareTerm::List(entries, tail) if !entries.is_empty() && **tail == CompareTerm::Nil),
                "getaddrinfo entries: {:?}",
                items[1]
            );
        }
        other => panic!("unexpected getaddrinfo 127.0.0.1:80: {other:?}"),
    }
    match &outcomes[1] {
        // glibc returns EAI_SERVICE, so otp_net retries without a service.
        #[cfg(target_os = "linux")]
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            assert!(matches!(&items[1], CompareTerm::List(entries, tail) if !entries.is_empty() && **tail == CompareTerm::Nil));
        }
        Outcome::Value(CompareTerm::Tuple(items))
            if items.len() == 2 && items[0] == atom("error") && items[1] == atom("eainoname") => {}
        other => panic!("unexpected getaddrinfo nosuchservice: {other:?}"),
    }
    match &outcomes[2] {
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            assert!(matches!(&items[1], CompareTerm::List(entries, tail) if !entries.is_empty() && **tail == CompareTerm::Nil));
        }
        other => panic!("unexpected getaddrinfo undefined:80: {other:?}"),
    }
    match &outcomes[3] {
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            let got: Vec<u8> = match &items[1] {
                CompareTerm::List(xs, tail) if **tail == CompareTerm::Nil => xs
                    .iter()
                    .map(|x| match x {
                        CompareTerm::Int(v) => *v as u8,
                        other => panic!("hostname element {other:?}"),
                    })
                    .collect(),
                CompareTerm::Binary(b) => b.clone(),
                other => panic!("unexpected hostname term {other:?}"),
            };
            assert_eq!(got, expected_hostname);
        }
        other => panic!("unexpected gethostname result {other:?}"),
    }
    expect_raise(&outcomes[4], "badarg");

    // Heap-limit failures on getaddrinfo error/success and gethostname.
    let expected_bad_host_err = unsafe {
        let mut hints: libc::addrinfo = std::mem::zeroed();
        hints.ai_family = libc::PF_INET;
        let mut res: *mut libc::addrinfo = std::ptr::null_mut();
        let err = libc::getaddrinfo(
            b"bad host name\0".as_ptr().cast(),
            b"80\0".as_ptr().cast(),
            &hints,
            &mut res,
        );
        if !res.is_null() {
            libc::freeaddrinfo(res);
        }
        err
    };
    assert_ne!(expected_bad_host_err, 0);
    let (outcomes, left, leaked) = run(&[
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(binary(b"127.0.0.1")),
                Arg::Desc(binary(b"80")),
            ],
        )
        .with_flags(1),
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(binary(b"bad host name")),
                Arg::Desc(binary(b"80")),
            ],
        ),
        RawCall::new(
            "net:getaddrinfo_nif/2",
            0,
            vec![
                Arg::Desc(binary(b"bad host name")),
                Arg::Desc(binary(b"80")),
            ],
        )
        .with_flags(1),
        RawCall::new("net:gethostname/0", 0, vec![]).with_flags(1),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0, "leaked {leaked} descriptors");
    assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")));
    assert_eq!(
        outcomes[1],
        Outcome::Value(error(atom("eainoname"))),
        "getaddrinfo bad host: {:?} (libc err={expected_bad_host_err})",
        outcomes[1]
    );
    assert_eq!(outcomes[2], Outcome::Raise(atom("out_of_memory")));
    assert_eq!(outcomes[3], Outcome::Raise(atom("out_of_memory")));

    // TCP accept, send (partial/EAGAIN handling), and recv OOM after data is
    // queued; also stop selecting a fresh socket.
    let port = free_tcp_port();
    let send_payload: Vec<u8> = (0..65535)
        .map(|i| ((i * 31 + 7) & 0xff) as u8)
        .collect();
    let mut calls = vec![
        socket_open(0, false),
        socket_open(1, false),
        RawCall::new(
            "socket:bind/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
        RawCall::new(
            "socket:nif_connect/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new("socket:nif_accept/1", 2, vec![Arg::Slot(0)]).with_flags(4),
    ];
    for _ in 0..8 {
        calls.push(RawCall::new(
            "socket:nif_send/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(binary(&send_payload))],
        ));
    }
    calls.push(RawCall::new("socket:nif_recv/2", 2, vec![Arg::Slot(2), Arg::Desc(int(16))]).with_flags(1));
    calls.push(RawCall::new("socket:close/1", 2, vec![Arg::Slot(2)]));
    calls.push(RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]));
    calls.push(RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]));
    calls.push(RawCall::new("socket:open/3", 3, vec![
        Arg::Desc(atom("inet")),
        Arg::Desc(atom("stream")),
        Arg::Desc(atom("tcp")),
    ]));
    calls.push(RawCall::new("socket:nif_select_stop/1", 3, vec![Arg::Slot(3)]));
    calls.push(RawCall::new("socket:close/1", 3, vec![Arg::Slot(3)]));
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left, "left resource after tcp script");
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[1], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
    assert!(
        outcomes[4] == Outcome::Value(atom("ok"))
            || outcomes[4] == Outcome::Value(atom("undefined")),
        "connect: {:?}",
        outcomes[4]
    );
    assert_eq!(outcomes[5], Outcome::Value(ok_socket()), "accept: {:?}", outcomes[5]);
    for send_outcome in &outcomes[6..14] {
        match send_outcome {
            Outcome::Value(CompareTerm::Atom(a)) if a == b"ok" => {}
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("ok") =>
            {
                let CompareTerm::Binary(rest) = &items[1] else {
                    panic!("unexpected partial send remainder: {:?}", items[1]);
                };
                assert!(!rest.is_empty() && rest.len() < send_payload.len());
                assert_eq!(rest.as_slice(), &send_payload[send_payload.len() - rest.len()..]);
            }
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("error") && items[1] == atom("eagain") => {}
            other => panic!("unexpected nif_send outcome: {other:?}"),
        }
    }
    let recv_index = 5 + 8 + 1;
    assert_eq!(
        outcomes[recv_index], Outcome::Raise(atom("out_of_memory")),
        "recv: {:?}",
        outcomes[recv_index]
    );
    assert_eq!(outcomes[recv_index + 1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[recv_index + 2], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[recv_index + 3], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[recv_index + 4], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[recv_index + 5], Outcome::Raise(atom("badarg")));
    assert_eq!(outcomes[recv_index + 6], Outcome::Value(atom("ok")));
}

#[test]
fn interop_string_allocation_failures_are_badarg() {
    let mut nested_path = binary(b"/dev/null");
    for _ in 0..12 {
        nested_path = list(vec![nested_path]);
    }
    let path_binary = |fail_at: u16| {
        RawCall::new(
            "atomvm:posix_open/2",
            0,
            vec![
                Arg::Desc(binary(b"/dev/null")),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        )
        .with_malloc_fail_at(fail_at)
    };
    let path_list = |fail_at: u16| {
        RawCall::new(
            "atomvm:posix_open/2",
            0,
            vec![
                Arg::Desc(nested_path.clone()),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        )
        .with_malloc_fail_at(fail_at)
    };
    let (outcomes, left, leaked) = run(&[
        path_binary(1),
        path_list(1),
        path_list(3),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    for outcome in &outcomes {
        expect_raise(outcome, "badarg");
    }
}

#[test]
fn posix_open_oom_tcsetattr_closed_and_select_disown() {
    let _fd_lock = fd_lock();
    let file_path = b"/dev/null";
    for fail_at in 1..=8u16 {
        let (outcomes, left, leaked) = run(&[
            RawCall::new(
                "atomvm:posix_open/2",
                0,
                vec![
                    Arg::Desc(binary(file_path)),
                    Arg::Desc(list(vec![atom("o_rdonly")])),
                ],
            )
            .with_malloc_fail_at(fail_at),
            RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left, "posix_open fail_at={fail_at}: outcomes={outcomes:?}");
        assert_eq!(leaked, 0, "posix_open fail_at={fail_at}: outcomes={outcomes:?}");
        assert_eq!(outcomes.len(), 2);
        match &outcomes[0] {
            Outcome::Raise(r) if r == &atom("badarg") || r == &atom("out_of_memory") => {
                assert_eq!(outcomes[1], Outcome::Raise(atom("badarg")));
            }
            Outcome::Value(v) if v == &ok_resource() => {
                assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
            }
            other => panic!("posix_open fail_at={fail_at}: unexpected {other:?}"),
        }
    }

    let pty = Pty::new();
    let (outcomes, left, leaked) = run(&[
        open_call(&pty),
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::Desc(atom("tcsanow")),
                Arg::Desc(map(vec![])),
            ],
        ),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[2], Outcome::Value(error(atom("ebadf"))));

    // Selecting then closing without select_stop logs the missing stop, and
    // destroying the process exercises the monitor-down callback.
    let pty = Pty::new();
    let (outcomes, _left, leaked) = run(&[
        open_call(&pty),
        RawCall::new(
            "atomvm:posix_select_read/3",
            0,
            vec![
                Arg::Slot(0),
                Arg::SelfPid,
                Arg::Desc(CompareTerm::Ref(11)),
            ],
        ),
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
    ]);
    assert_eq!(leaked, 0, "select-close leaked descriptors: {outcomes:?}");
    assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
}


#[test]
fn posix_resource_heap_limits_and_atom_allocation_failures() {
    let _fd_lock = fd_lock();
    // POSIX resource creation under a heap limit fails and closes the fd.
    let (outcomes, left, leaked) = run(&[RawCall::new(
        "atomvm:posix_open/2",
        0,
        vec![
            Arg::Desc(binary(b"/dev/null")),
            Arg::Desc(list(vec![atom("o_rdonly")])),
        ],
    )
    .with_flags(1)]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")));

    // Missing path error conversion can fail while creating the errno atom.
    for fail_at in 1..=8u16 {
        let (outcomes, left, leaked) = run(&[RawCall::new(
            "atomvm:posix_open/2",
            0,
            vec![
                Arg::Desc(binary(b"/no/such/ephyra-file")),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        )
        .with_malloc_fail_at(fail_at)]);
        assert!(!left, "fail_at={fail_at}: {outcomes:?}");
        assert_eq!(leaked, 0, "fail_at={fail_at}: {outcomes:?}");
        match &outcomes[0] {
            Outcome::Raise(r) if r == &atom("badarg") || r == &atom("out_of_memory") => {}
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("error") && items[1] == atom("enoent") => {}
            other => panic!("missing open fail_at={fail_at}: {other:?}"),
        }
    }

    // EOF atom creation allocation failure for read/pread.
    for name in ["atomvm:posix_read/2", "atomvm:posix_pread/3"] {
        for fail_at in 1..=8u16 {
            let args = if name.contains("pread") {
                vec![Arg::Slot(0), Arg::Desc(int(1)), Arg::Desc(int(0))]
            } else {
                vec![Arg::Slot(0), Arg::Desc(int(1))]
            };
            let (outcomes, left, leaked) = run(&[
                RawCall::new(
                    "atomvm:posix_open/2",
                    0,
                    vec![
                        Arg::Desc(binary(b"/dev/null")),
                        Arg::Desc(list(vec![atom("o_rdonly")])),
                    ],
                ),
                RawCall::new(name, 0, args).with_malloc_fail_at(fail_at),
                RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
            ]);
            assert!(!left, "{name} fail_at={fail_at}: {outcomes:?}");
            assert_eq!(leaked, 0, "{name} fail_at={fail_at}: {outcomes:?}");
            assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
            match &outcomes[1] {
                Outcome::Raise(r) if r == &atom("out_of_memory") => {}
                Outcome::Value(v) if v == &atom("eof") => {}
                other => panic!("{name} fail_at={fail_at}: {other:?}"),
            }
            assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
        }
    }

    // Empty directory readdir EOF atom creation failure.
    let temp_dir = std::env::temp_dir().join(format!(
        "ephyra-posix-readdir-oom-{}-{}",
        std::process::id(),
        3
    ));
    let _ = std::fs::remove_dir_all(&temp_dir);
    std::fs::create_dir_all(&temp_dir).unwrap();
    let dir_path = temp_dir.to_str().unwrap().as_bytes().to_vec();
    for fail_at in 1..=8u16 {
        let (outcomes, left, leaked) = run(&[
            RawCall::new("atomvm:posix_opendir/1", 0, vec![Arg::Desc(binary(&dir_path))]),
            RawCall::new("atomvm:posix_readdir/1", 0, vec![Arg::Slot(0)])
                .with_malloc_fail_at(fail_at),
            RawCall::new("atomvm:posix_closedir/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left, "readdir fail_at={fail_at}: {outcomes:?}");
        assert_eq!(leaked, 0, "readdir fail_at={fail_at}: {outcomes:?}");
        assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
        match &outcomes[1] {
            Outcome::Raise(r) if r == &atom("out_of_memory") => {}
            Outcome::Value(CompareTerm::Tuple(ok_items))
                if ok_items.len() == 2 && ok_items[0] == atom("ok") =>
            {
                match &ok_items[1] {
                    CompareTerm::Tuple(items)
                        if items.len() == 3
                            && items[0] == atom("dirent")
                            && matches!(items[1], CompareTerm::Int(_))
                            && (items[2] == binary(b".") || items[2] == binary(b"..")) => {}
                    other => panic!("readdir fail_at={fail_at}: {other:?}"),
                }
            }
            other => panic!("readdir fail_at={fail_at}: {other:?}"),
        }
        assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
    }
    let _ = std::fs::remove_dir_all(&temp_dir);
}


#[test]
fn ssl_setup_resource_heap_limit_paths() {
    for name in [
        "ssl:nif_entropy_init/0",
        "ssl:nif_ctr_drbg_init/0",
        "ssl:nif_init/0",
        "ssl:nif_config_init/0",
    ] {
        let (outcomes, left, leaked) = run(&[RawCall::new(name, 0, vec![]).with_flags(1)]);
        assert!(!left, "{name}: {outcomes:?}");
        assert_eq!(leaked, 0, "{name}: {outcomes:?}");
        assert_eq!(
            outcomes[0],
            Outcome::Raise(atom("out_of_memory")),
            "{name}: {outcomes:?}"
        );
    }
}


#[test]
fn socket_open_and_accept_malloc_failure_sweeps() {
    let _fd_lock = fd_lock();
    for fail_at in 1..=8u16 {
        let (outcomes, left, leaked) = run(&[RawCall::new(
            "socket:open/3",
            0,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("stream")),
                Arg::Desc(atom("tcp")),
            ],
        )
        .with_malloc_fail_at(fail_at)]);
        assert!(!left, "open fail_at={fail_at}: {outcomes:?}");
        assert_eq!(leaked, 0, "open fail_at={fail_at}: {outcomes:?}");
        let open_oom_max = if atomvm_ephyra::avm_no_smp() { 3 } else { 4 };
        if fail_at <= open_oom_max {
            assert_eq!(outcomes[0], Outcome::Raise(atom("out_of_memory")), "open fail_at={fail_at}");
        } else {
            assert_eq!(outcomes[0], Outcome::Value(ok_socket()), "open fail_at={fail_at}");
        }
    }

    for fail_at in 1..=10u16 {
        let port = free_tcp_port();
        let (outcomes, left, leaked) = run(&[
            socket_open(0, false),
            RawCall::new(
                "socket:bind/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new("socket:listen/2", 0, vec![Arg::Slot(0), Arg::Desc(int(5))]),
            socket_open(1, false),
            RawCall::new(
                "socket:nif_connect/2",
                1,
                vec![Arg::Slot(1), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new("socket:peername/1", 1, vec![Arg::Slot(1)]).with_flags(4),
            RawCall::new("socket:nif_accept/1", 2, vec![Arg::Slot(0)])
                .with_flags(4)
                .with_malloc_fail_at(fail_at),
            RawCall::new("socket:close/1", 2, vec![Arg::Slot(2)]),
            RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
            RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left, "accept fail_at={fail_at}: {outcomes:?}");
        assert_eq!(leaked, 0, "accept fail_at={fail_at}: {outcomes:?}");
        assert_loopback_peername_map(&outcomes[5], port);
        match &outcomes[6] {
            Outcome::Raise(r) if r == &atom("out_of_memory") => {
                assert_eq!(outcomes[7], Outcome::Raise(atom("badarg")));
            }
            Outcome::Value(v) if v == &ok_socket() => {
                assert_eq!(outcomes[7], Outcome::Value(atom("ok")));
            }
            other => panic!("accept fail_at={fail_at}: {other:?}"),
        }
        assert_eq!(outcomes[8], Outcome::Value(atom("ok")));
        assert_eq!(outcomes[9], Outcome::Value(atom("ok")));
    }
}

// Raw descriptor tags used by the C harness for terms that `CompareTerm`
// cannot represent (process references and fake resource references).
const DESC_TUPLE: u8 = 6;
const DESC_REF: u8 = 10;
const DESC_PROCESS_REF: u8 = 22;
const DESC_RESOURCE_REF: u8 = 26;

fn desc_process_ref(ticks: u64, pid: u32) -> Vec<u8> {
    let mut desc = vec![DESC_PROCESS_REF];
    desc.extend_from_slice(&ticks.to_le_bytes());
    desc.extend_from_slice(&pid.to_le_bytes());
    desc
}

fn desc_fake_socket_tuple() -> Vec<u8> {
    let mut desc = vec![DESC_TUPLE];
    desc.extend_from_slice(&2u16.to_le_bytes());
    desc.push(DESC_RESOURCE_REF);
    desc.extend_from_slice(&16u16.to_le_bytes());
    desc.push(0);
    desc.push(DESC_REF);
    desc.extend_from_slice(&7u64.to_le_bytes());
    desc
}

#[test]
fn socket_send_backpressure_and_valid_setopt_paths() {
    let setup = |port: u16| -> Vec<RawCall> {
        vec![
            socket_open(0, false),
            socket_open(1, false),
            RawCall::new(
                "socket:bind/2",
                1,
                vec![Arg::Slot(1), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new("socket:listen/2", 1, vec![Arg::Slot(1), Arg::Desc(int(5))]),
            RawCall::new(
                "socket:nif_connect/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
            ),
            RawCall::new("socket:peername/1", 0, vec![Arg::Slot(0)]).with_flags(4),
            RawCall::new("socket:nif_accept/1", 2, vec![Arg::Slot(1)]).with_flags(4),
            RawCall::new(
                "socket:setopt/3",
                0,
                vec![
                    Arg::Slot(0),
                    Arg::Desc(tuple(vec![atom("socket"), atom("reuseaddr")])),
                    Arg::Desc(atom("true")),
                ],
            ),
            RawCall::new(
                "socket:setopt/3",
                0,
                vec![
                    Arg::Slot(0),
                    Arg::Desc(tuple(vec![atom("otp"), atom("rcvbuf")])),
                    Arg::Desc(atom("default")),
                ],
            ),
            RawCall::new(
                "socket:setopt/3",
                2,
                vec![
                    Arg::Slot(2),
                    Arg::Desc(tuple(vec![atom("socket"), atom("linger")])),
                    Arg::Desc(map(vec![("onoff", atom("false")), ("linger", int(0))])),
                ],
            ),
        ]
    };
    let payload: Vec<u8> = (0..32768)
        .map(|i| ((i * 73 + 19) & 0xff) as u8)
        .collect();
    let port = free_tcp_port();
    let mut calls = setup(port);
    let send_start = calls.len();
    for _ in 0..128 {
        calls.push(RawCall::new(
            "socket:nif_send/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(binary(&payload))],
        ));
    }
    let send_end = calls.len();
    calls.push(RawCall::new("socket:close/1", 2, vec![Arg::Slot(2)]));
    calls.push(RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]));
    calls.push(RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]));

    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    for index in [0usize, 1, 6] {
        assert_eq!(outcomes[index], Outcome::Value(ok_socket()), "call {index}");
    }
    for index in [2usize, 3, 7, 8, 9] {
        assert_eq!(outcomes[index], Outcome::Value(atom("ok")), "call {index}: {:?}", outcomes[index]);
    }
    assert_loopback_peername_map(&outcomes[5], port);

    let mut saw_partial = false;
    let mut saw_eagain = false;
    for outcome in &outcomes[send_start..send_end] {
        match outcome {
            Outcome::Value(CompareTerm::Atom(name)) if name == b"ok" => {}
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("ok") =>
            {
                let CompareTerm::Binary(rest) = &items[1] else {
                    panic!("unexpected partial send payload: {:?}", items[1]);
                };
                assert!(!rest.is_empty() && rest.len() < payload.len());
                assert_eq!(rest.as_slice(), &payload[payload.len() - rest.len()..]);
                saw_partial = true;
            }
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("error") && items[1] == atom("eagain") =>
            {
                saw_eagain = true;
            }
            other => panic!("unexpected send outcome: {other:?}"),
        }
    }
    assert!(saw_partial, "expected a partial TCP send");
    assert!(saw_eagain, "expected send backpressure");
    let close_start = send_end;
    for outcome in &outcomes[close_start..] {
        assert_eq!(*outcome, Outcome::Value(atom("ok")));
    }

    // With the heap limit flag, the partial-send sub-binary construction cannot
    // grow the heap and raises out_of_memory.
    let port = free_tcp_port();
    let mut limited_calls = setup(port);
    for _ in 0..128 {
        limited_calls.push(
            RawCall::new(
                "socket:nif_send/2",
                0,
                vec![Arg::Slot(0), Arg::Desc(binary(&payload))],
            )
            .with_flags(1),
        );
    }
    limited_calls.push(RawCall::new("socket:close/1", 2, vec![Arg::Slot(2)]));
    limited_calls.push(RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]));
    limited_calls.push(RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]));
    let (limited_outcomes, left, leaked) = run(&limited_calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_loopback_peername_map(&limited_outcomes[5], port);
    let mut saw_oom = false;
    for outcome in &limited_outcomes[send_start..send_end] {
        match outcome {
            Outcome::Value(CompareTerm::Atom(a)) if a == b"ok" => {}
            Outcome::Value(CompareTerm::Tuple(items))
                if items.len() == 2 && items[0] == atom("error") && items[1] == atom("eagain") => {}
            Outcome::Raise(r) if r == &atom("out_of_memory") => saw_oom = true,
            other => panic!("unexpected limited send outcome: {other:?}"),
        }
    }
    assert!(saw_oom, "expected limited partial send to raise out_of_memory");
    for outcome in &limited_outcomes[send_end..] {
        assert_eq!(*outcome, Outcome::Value(atom("ok")));
    }
}

#[test]
fn select_process_reference_and_closed_socket_select_oom_paths() {
    let process_ref = desc_process_ref(77, 1);
    let (outcomes, left, leaked) = run(&[
        socket_open(0, false),
        RawCall::new(
            "socket:nif_select_read/2",
            0,
            vec![Arg::Slot(0), Arg::Raw(process_ref.clone())],
        ),
        RawCall::new(
            "socket:nif_select_write/2",
            0,
            vec![Arg::Slot(0), Arg::Raw(process_ref.clone())],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "socket:open/3",
            1,
            vec![
                Arg::Desc(atom("inet")),
                Arg::Desc(atom("dgram")),
                Arg::Desc(atom("udp")),
            ],
        ),
        RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
        RawCall::new(
            "socket:nif_select_read/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(atom("undefined"))],
        )
        .with_flags(1),
        RawCall::new(
            "atomvm:posix_open/2",
            2,
            vec![
                Arg::Desc(binary(b"/dev/null")),
                Arg::Desc(list(vec![atom("o_rdonly")])),
            ],
        ),
        RawCall::new(
            "atomvm:posix_select_read/3",
            2,
            vec![
                Arg::Slot(2),
                Arg::SelfPid,
                Arg::Raw(desc_process_ref(9, 2)),
            ],
        ),
        RawCall::new("atomvm:posix_close/1", 2, vec![Arg::Slot(2)]),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    for index in [1usize, 2, 8] {
        expect_raise(&outcomes[index], "badarg");
    }
    assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[4], Outcome::Value(ok_socket()));
    assert_eq!(outcomes[5], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[6], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[7], Outcome::Value(ok_resource()));
    assert_eq!(outcomes[9], Outcome::Value(atom("ok")));
}

#[test]
fn ssl_setup_error_fake_bio_and_handshake_want_write() {
    // Mbed TLS 2 accepts the empty config, while newer versions reject it.
    // A second setup must fail in either case.
    let (outcomes, left, leaked) = run(&[
        RawCall::new("ssl:nif_init/0", 0, vec![]),
        RawCall::new("ssl:nif_config_init/0", 1, vec![]),
        RawCall::new("ssl:nif_setup/2", 0, vec![Arg::Slot(0), Arg::Slot(1)]),
        RawCall::new("ssl:nif_setup/2", 0, vec![Arg::Slot(0), Arg::Slot(1)]),
        RawCall::new(
            "ssl:nif_set_bio/2",
            0,
            vec![Arg::Slot(0), Arg::Raw(desc_fake_socket_tuple())],
        ),
    ]);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[1], Outcome::Value(atom("resource")));
    if outcomes[2] != Outcome::Value(atom("ok")) {
        expect_raise(&outcomes[2], "badarg");
    }
    expect_raise(&outcomes[3], "badarg");
    expect_raise(&outcomes[4], "badarg");

    // A handshake write on a socket whose send buffer is full returns
    // `want_write` from the send callback.
    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let port = listener.local_addr().unwrap().port();
    let (stop_tx, stop_rx) = std::sync::mpsc::channel::<()>();
    let (ready_tx, ready_rx) = std::sync::mpsc::channel::<()>();
    let peer = std::thread::spawn(move || {
        listener.set_nonblocking(true).unwrap();
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        let stream = loop {
            match listener.accept() {
                Ok((stream, _)) => break stream,
                Err(error)
                    if error.kind() == std::io::ErrorKind::WouldBlock
                        && std::time::Instant::now() < deadline =>
                {
                    std::thread::sleep(std::time::Duration::from_millis(1));
                }
                Err(_) => return,
            }
        };
        let _ = ready_tx.send(());
        let _ = stop_rx.recv_timeout(std::time::Duration::from_secs(5));
        drop(stream);
    });

    let mut calls = vec![
        socket_open(0, false),
        RawCall::new(
            "socket:nif_connect/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))],
        ),
        RawCall::new("socket:peername/1", 0, vec![Arg::Slot(0)]).with_flags(4),
    ];
    let payload = vec![b'x'; 32768];
    for _ in 0..128 {
        calls.push(RawCall::new(
            "socket:nif_send/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(binary(&payload))],
        ));
    }
    let ssl_start = calls.len();
    calls.extend([
        RawCall::new("ssl:nif_entropy_init/0", 1, vec![]),
        RawCall::new("ssl:nif_ctr_drbg_init/0", 2, vec![]),
        RawCall::new(
            "ssl:nif_ctr_drbg_seed/3",
            2,
            vec![Arg::Slot(2), Arg::Slot(1), Arg::Desc(binary(b""))],
        ),
        RawCall::new("ssl:nif_init/0", 1, vec![]),
        RawCall::new("ssl:nif_config_init/0", 3, vec![]),
        RawCall::new(
            "ssl:nif_config_defaults/3",
            3,
            vec![
                Arg::Slot(3),
                Arg::Desc(atom("client")),
                Arg::Desc(atom("stream")),
            ],
        ),
        RawCall::new("ssl:nif_conf_rng/2", 3, vec![Arg::Slot(3), Arg::Slot(2)]),
        RawCall::new("ssl:nif_setup/2", 1, vec![Arg::Slot(1), Arg::Slot(3)]),
        RawCall::new("ssl:nif_set_bio/2", 1, vec![Arg::Slot(1), Arg::Slot(0)]),
        RawCall::new(
            "ssl:nif_write/2",
            1,
            vec![Arg::Slot(1), Arg::Desc(binary(b"hello"))],
        ),
        RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
    ]);
    let (outcomes, left, leaked) = run(&calls);
    let _ = stop_tx.send(());
    let _ = ready_rx.recv_timeout(std::time::Duration::from_secs(5));
    peer.join().unwrap();
    assert!(!left);
    // The peer thread still owns the accepted connection until it is told to
    // stop after `run` returns, so that descriptor is the only one left.
    assert_eq!(leaked, 1);
    assert_eq!(outcomes[0], Outcome::Value(ok_socket()));
    assert_loopback_peername_map(&outcomes[2], port);
    assert_eq!(outcomes[ssl_start], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[ssl_start + 1], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[ssl_start + 2], Outcome::Value(atom("ok")));
    assert_eq!(outcomes[ssl_start + 3], Outcome::Value(atom("resource")));
    assert_eq!(outcomes[ssl_start + 4], Outcome::Value(atom("resource")));
    for index in ssl_start + 5..ssl_start + 9 {
        assert_eq!(
            outcomes[index],
            Outcome::Value(atom("ok")),
            "call {index}: {:?}",
            outcomes[index]
        );
    }
    assert_eq!(
        outcomes[ssl_start + 9],
        Outcome::Value(atom("want_write")),
        "ssl write outcome"
    );
    assert_eq!(
        outcomes[ssl_start + 10],
        Outcome::Value(atom("ok")),
        "close outcome"
    );
}

#[test]
fn posix_refc_read_oom_and_atom_boundary_errors() {
    // A reference-counted binary allocation failure while reading/preading.
    for name in ["atomvm:posix_read/2", "atomvm:posix_pread/3"] {
        let args = if name.contains("pread") {
            vec![Arg::Slot(0), Arg::Desc(int(64)), Arg::Desc(int(0))]
        } else {
            vec![Arg::Slot(0), Arg::Desc(int(64))]
        };
        let (outcomes, left, leaked) = run(&[
            RawCall::new(
                "atomvm:posix_open/2",
                0,
                vec![
                    Arg::Desc(binary(b"/dev/null")),
                    Arg::Desc(list(vec![atom("o_rdonly")])),
                ],
            ),
            // Allocation 1 grows the (force-shrunk) process heap; allocation 2
            // creates the reference-counted binary buffer.
            RawCall::new(name, 0, args).with_malloc_fail_at(2),
            RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left, "{name}");
        assert_eq!(leaked, 0, "{name}");
        assert_eq!(outcomes[0], Outcome::Value(ok_resource()), "{name}");
        expect_raise(&outcomes[1], "out_of_memory");
        assert_eq!(outcomes[2], Outcome::Value(atom("ok")), "{name}");
    }

    // Fill the atom table's node group so the next atom insertion needs a
    // new group, then fail that allocation. This covers errno atom creation
    // fallback and EOF atom allocation failures.
    let temp_dir = std::env::temp_dir().join(format!(
        "ephyra-posix-atom-boundary-{}-{}",
        std::process::id(),
        4
    ));
    let _ = std::fs::remove_dir_all(&temp_dir);
    std::fs::create_dir_all(&temp_dir).unwrap();
    let dir_path = temp_dir.to_str().unwrap().as_bytes().to_vec();

    let fillers_calls = |fillers: usize| -> Vec<RawCall> {
        (0..fillers)
            .map(|index| {
                RawCall::new(
                    "atomvm:posix_stat/1",
                    0,
                    vec![Arg::Desc(atom(&format!("ephyra_fill_{index}")))],
                )
            })
            .collect()
    };

    let open_dev_null = RawCall::new(
        "atomvm:posix_open/2",
        0,
        vec![
            Arg::Desc(binary(b"/dev/null")),
            Arg::Desc(list(vec![atom("o_rdonly")])),
        ],
    );

    // The heap-growth and GC allocations before the atom insertion vary, so
    // search the small allocation index range for the boundary-dependent
    // failure. A fail index is the right one when one filler count raises
    // out_of_memory and another completes normally.
    let mut found_read_boundary = false;
    let mut found_pread_boundary = false;
    for fail_at in 1..=6u16 {
        let mut read_oom = false;
        let mut read_ok = false;
        let mut pread_oom = false;
        let mut pread_ok = false;
        for fillers in 0..8usize {
            let mut calls = fillers_calls(fillers);
            calls.extend([
                open_dev_null.clone(),
                RawCall::new("atomvm:posix_read/2", 0, vec![Arg::Slot(0), Arg::Desc(int(1))])
                    .with_malloc_fail_at(fail_at),
                RawCall::new(
                    "atomvm:posix_pread/3",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(int(1)), Arg::Desc(int(0))],
                )
                .with_malloc_fail_at(fail_at),
                RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
            ]);
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left, "read boundary fail_at={fail_at} fillers={fillers}");
            assert_eq!(leaked, 0, "read boundary fail_at={fail_at} fillers={fillers}");
            let base = fillers;
            assert_eq!(
                outcomes[base],
                Outcome::Value(ok_resource()),
                "read boundary fail_at={fail_at} fillers={fillers}"
            );
            match &outcomes[base + 1] {
                Outcome::Raise(reason) if *reason == atom("out_of_memory") => read_oom = true,
                Outcome::Value(value) if *value == atom("eof") => read_ok = true,
                other => panic!("read boundary fail_at={fail_at} fillers={fillers}: {other:?}"),
            }
            match &outcomes[base + 2] {
                Outcome::Raise(reason) if *reason == atom("out_of_memory") => pread_oom = true,
                Outcome::Value(value) if *value == atom("eof") => pread_ok = true,
                other => panic!("pread boundary fail_at={fail_at} fillers={fillers}: {other:?}"),
            }
            assert_eq!(outcomes[base + 3], Outcome::Value(atom("ok")));
        }
        found_read_boundary |= read_oom && read_ok;
        found_pread_boundary |= pread_oom && pread_ok;
    }
    assert!(found_read_boundary, "expected read EOF atom OOM boundary");
    assert!(found_pread_boundary, "expected pread EOF atom OOM boundary");

    let mut found_readdir_boundary = false;
    for fail_at in 1..=4u16 {
        let mut saw_oom = false;
        let mut saw_eof = false;
        for fillers in 0..8usize {
            let mut calls = fillers_calls(fillers);
            calls.extend([
                RawCall::new(
                    "atomvm:posix_opendir/1",
                    1,
                    vec![Arg::Desc(binary(&dir_path))],
                ),
                RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(1)]),
                RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(1)]),
                RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(1)])
                    .with_malloc_fail_at(fail_at),
                RawCall::new("atomvm:posix_closedir/1", 1, vec![Arg::Slot(1)]),
            ]);
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left, "readdir boundary fail_at={fail_at} fillers={fillers}");
            assert_eq!(leaked, 0, "readdir boundary fail_at={fail_at} fillers={fillers}");
            let base = fillers;
            assert_eq!(outcomes[base], Outcome::Value(ok_resource()));
            // Consume the "." and ".." entries before checking EOF.
            let mut seen_names = Vec::new();
            for off in [1usize, 2usize] {
                match &outcomes[base + off] {
                    Outcome::Value(CompareTerm::Tuple(ok_items))
                        if ok_items.len() == 2 && ok_items[0] == atom("ok") =>
                    {
                        match &ok_items[1] {
                            CompareTerm::Tuple(items)
                                if items.len() == 3 && items[0] == atom("dirent") =>
                            {
                                assert!(matches!(items[1], CompareTerm::Int(_)));
                                let CompareTerm::Binary(name) = &items[2] else {
                                    panic!("unexpected dirent name: {:?}", items[2]);
                                };
                                seen_names.push(name.clone());
                            }
                            other => panic!("readdir boundary entry {off}: {other:?}"),
                        }
                    }
                    other => panic!("readdir boundary entry {off}: {other:?}"),
                }
            }
            seen_names.sort();
            assert_eq!(seen_names, vec![b".".to_vec(), b"..".to_vec()]);
            match &outcomes[base + 3] {
                Outcome::Raise(reason) if *reason == atom("out_of_memory") => saw_oom = true,
                Outcome::Value(value) if *value == atom("eof") => saw_eof = true,
                other => panic!("readdir boundary fail_at={fail_at} fillers={fillers}: {other:?}"),
            }
            assert_eq!(outcomes[base + 4], Outcome::Value(atom("ok")));
        }
        found_readdir_boundary |= saw_oom && saw_eof;
    }
    assert!(found_readdir_boundary, "expected readdir EOF atom OOM boundary");

    let mut found_errno_fallback = false;
    for fail_at in 1..=6u16 {
        let mut saw_atom = false;
        let mut saw_int = false;
        for fillers in 0..8usize {
            let mut calls = fillers_calls(fillers);
            calls.push(
                RawCall::new(
                    "atomvm:posix_kill/2",
                    0,
                    vec![Arg::Desc(int(999_999_999)), Arg::Desc(int(0))],
                )
                .with_malloc_fail_at(fail_at),
            );
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left, "errno boundary fail_at={fail_at} fillers={fillers}");
            assert_eq!(leaked, 0, "errno boundary fail_at={fail_at} fillers={fillers}");
            match &outcomes[fillers] {
                Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 => {
                    assert_eq!(items[0], atom("error"));
                    match &items[1] {
                        CompareTerm::Atom(name) if name == b"esrch" => saw_atom = true,
                        CompareTerm::Int(_) => saw_int = true,
                        other => panic!("unexpected errno reason {other:?}"),
                    }
                }
                Outcome::Raise(reason) if *reason == atom("out_of_memory") => {}
                other => panic!("unexpected kill outcome {other:?}"),
            }
        }
        found_errno_fallback |= saw_atom && saw_int;
    }
    assert!(found_errno_fallback, "expected errno atom fallback boundary");
    let _ = std::fs::remove_dir_all(&temp_dir);
}

#[ephyra::test(gen = crypto_streaming_extra_cases())]
fn crypto_streaming_extra_matches_model(case: CryptoStreamingExtraCase) {
    match case {
        CryptoStreamingExtraCase::Hash {
            algo,
            chunks,
            bad_update,
        } => {
            let mut calls = vec![RawCall::new(
                "crypto:hash_init/1",
                0,
                vec![Arg::Desc(atom(algo))],
            )];
            let mut full = Vec::new();
            for ch in &chunks {
                full.extend_from_slice(ch);
                calls.push(RawCall::new(
                    "crypto:hash_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(binary(ch))],
                ));
            }
            if bad_update {
                calls.push(RawCall::new(
                    "crypto:hash_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(atom("bad"))],
                ));
            }
            calls.push(RawCall::new("crypto:hash_final/1", 0, vec![Arg::Slot(0)]));
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
            for i in 1..=chunks.len() {
                assert_eq!(outcomes[i], Outcome::Value(atom("resource")));
            }
            let mut next = 1 + chunks.len();
            if bad_update {
                assert_eq!(outcomes[next], Outcome::Raise(atom("badarg")));
                next += 1;
            }
            let expected = oracle_hash(algo.as_bytes(), &full).unwrap().0;
            assert_eq!(outcomes[next], Outcome::Value(binary(&expected)));
        }
        CryptoStreamingExtraCase::Hmac {
            algo,
            key,
            chunks,
            trunc_len,
            bad_update,
        } => {
            let mut calls = vec![RawCall::new(
                "crypto:mac_init/3",
                0,
                vec![
                    Arg::Desc(atom("hmac")),
                    Arg::Desc(atom(algo)),
                    Arg::Desc(binary(&key)),
                ],
            )];
            let mut full = Vec::new();
            for ch in &chunks {
                full.extend_from_slice(ch);
                calls.push(RawCall::new(
                    "crypto:mac_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(binary(ch))],
                ));
            }
            if bad_update {
                calls.push(RawCall::new(
                    "crypto:mac_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(atom("bad"))],
                ));
            }
            if let Some(n) = trunc_len {
                calls.push(RawCall::new(
                    "crypto:mac_finalN/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(int(n as i64))],
                ));
            } else {
                calls.push(RawCall::new("crypto:mac_final/1", 0, vec![Arg::Slot(0)]));
            }
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
            for i in 1..=chunks.len() {
                assert_eq!(outcomes[i], Outcome::Value(atom("resource")));
            }
            let mut next = 1 + chunks.len();
            if bad_update {
                assert_crypto_error3(&outcomes[next], "hmac bad update");
                next += 1;
            }
            let full_mac = oracle_hmac(algo.as_bytes(), &key, &full).unwrap();
            let expected = match trunc_len {
                Some(n) => &full_mac[..n.min(full_mac.len())],
                None => &full_mac[..],
            };
            assert_eq!(outcomes[next], Outcome::Value(binary(expected)));
        }
        CryptoStreamingExtraCase::AesCbc {
            key,
            iv,
            encrypt,
            padding_none,
            chunks,
        } => {
            let cipher_name = match key.len() {
                16 => "aes_128_cbc",
                24 => "aes_192_cbc",
                _ => "aes_256_cbc",
            };
            let opts = if padding_none {
                list(vec![
                    tuple(vec![atom("padding"), atom("none")]),
                    tuple(vec![atom("encrypt"), atom(if encrypt { "true" } else { "false" })]),
                ])
            } else {
                atom(if encrypt { "true" } else { "false" })
            };
            let mut calls = vec![RawCall::new(
                "crypto:crypto_init/4",
                0,
                vec![
                    Arg::Desc(atom(cipher_name)),
                    Arg::Desc(binary(&key)),
                    Arg::Desc(binary(&iv)),
                    Arg::Desc(opts),
                ],
            )];
            let mut full = Vec::new();
            for ch in &chunks {
                full.extend_from_slice(ch);
                calls.push(RawCall::new(
                    "crypto:crypto_update/2",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(binary(ch))],
                ));
            }
            calls.push(RawCall::new("crypto:crypto_final/1", 0, vec![Arg::Slot(0)]));
            let (outcomes, left, leaked) = run(&calls);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[0], Outcome::Value(atom("resource")));
            let mut produced = Vec::new();
            for outcome in &outcomes[1..=chunks.len()] {
                let Outcome::Value(CompareTerm::Binary(bytes)) = outcome else {
                    panic!("unexpected crypto_update outcome: {outcome:?}");
                };
                produced.extend_from_slice(bytes);
            }
            let fin = &outcomes[1 + chunks.len()];
            if padding_none && full.len() % 16 != 0 {
                assert_crypto_error3(fin, "aes_cbc padding none partial");
            } else {
                let Outcome::Value(CompareTerm::Binary(tail)) = fin else {
                    panic!("unexpected crypto_final outcome: {fin:?}");
                };
                produced.extend_from_slice(tail);
                let aligned_len = (full.len() / 16) * 16;
                let expected = if encrypt {
                    aes_cbc_encrypt_oracle(&key, &iv, &full[..aligned_len])
                } else {
                    aes_cbc_decrypt_oracle(&key, &iv, &full[..aligned_len])
                };
                assert_eq!(produced, expected);
            }
        }
    }
}

#[ephyra::test(gen = posix_tty_cases())]
fn posix_tty_matches_libc(case: PosixTtyCase) {
    let _fd_lock = fd_lock();
    let pty = Pty::new();
    let mut entries = Vec::new();
    if let Some(r) = case.raw {
        entries.push(("raw", atom(if r { "true" } else { "false" })));
    }
    if let Some(d) = case.data_bits {
        entries.push(("data_bits", int(d)));
    }
    if let Some(s) = case.stop_bits {
        entries.push(("stop_bits", int(s)));
    }
    if let Some(p) = case.parity {
        entries.push(("parity", atom(p)));
    }
    if let Some(f) = case.flow_control {
        entries.push(("flow_control", atom(f)));
    }
    if let Some(sp) = case.ispeed {
        entries.push(("ispeed", int(sp)));
    }
    if let Some(sp) = case.ospeed {
        entries.push(("ospeed", int(sp)));
    }
    let valid_when = case.when != "bad";
    let valid_data = case.data_bits.map_or(true, |d| (5..=8).contains(&d));
    let valid_stop = case.stop_bits.map_or(true, |s| s == 1 || s == 2);
    let valid_parity = case.parity.map_or(true, |p| p != "bad");
    let valid_flow = case.flow_control.map_or(true, |f| f != "bad");
    let valid_ispeed = case.ispeed.map_or(true, |s| s >= 0);
    let valid_ospeed = case.ospeed.map_or(true, |s| s >= 0);
    let should_ok = valid_when
        && valid_data
        && valid_stop
        && valid_parity
        && valid_flow
        && valid_ispeed
        && valid_ospeed;
    let calls = vec![
        open_call(&pty),
        RawCall::new(
            "atomvm:posix_tcsetattr/3",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom(case.when)), Arg::Desc(map(entries))],
        ),
        RawCall::new("atomvm:posix_tcgetattr/1", 0, vec![Arg::Slot(0)]),
        RawCall::new(
            "atomvm:posix_tcflush/2",
            0,
            vec![Arg::Slot(0), Arg::Desc(atom(case.flush))],
        ),
        RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
    ];
    let (outcomes, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
    // Linux PTYs can reject unsupported character sizes or parity with EINVAL
    // when no other terminal setting changes.
    let pty_restriction = cfg!(target_os = "linux")
        && (matches!(case.data_bits, Some(5..=7)) || matches!(case.parity, Some("even" | "odd")));
    if !should_ok {
        assert_eq!(outcomes[1], Outcome::Raise(atom("badarg")));
    } else if pty_restriction && outcomes[1] != Outcome::Value(atom("ok")) {
        assert_eq!(outcomes[1], Outcome::Value(error(atom("einval"))));
    } else {
        assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
    }
    let mut libc_tio: libc::termios = unsafe { std::mem::zeroed() };
    assert_eq!(unsafe { libc::tcgetattr(pty.slave, &mut libc_tio) }, 0);
    match &outcomes[2] {
        Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("ok") => {
            assert_term_matches_termios(&items[1], &libc_tio);
        }
        other => panic!("unexpected tcgetattr outcome {other:?}"),
    }
    if case.flush == "bad" {
        assert_eq!(outcomes[3], Outcome::Raise(atom("badarg")));
    } else {
        assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
    }
    assert_eq!(outcomes[4], Outcome::Value(atom("ok")));
}

#[ephyra::test(gen = posix_extra_op_cases())]
fn posix_extra_ops_match_model(case: PosixExtraOpCase) {
    let _fd_lock = fd_lock();
    warmup_clock_settime_fd();
    match case {
        PosixExtraOpCase::Kill { pid_kind, sig } => {
            let my_pid = std::process::id() as i64;
            let (pid_term, bad_pid) = match pid_kind {
                0 => (int(my_pid), false),
                1 => (int(999_999_999), false),
                2 => (int(1 << 40), true),
                _ => (atom("bad"), true),
            };
            let bad_sig = sig < 0 || sig > i32::MAX as i64;
            let (outcomes, left, leaked) = run(&[RawCall::new(
                "atomvm:posix_kill/2",
                0,
                vec![Arg::Desc(pid_term), Arg::Desc(int(sig))],
            )]);
            assert!(!left);
            assert_eq!(leaked, 0);
            if bad_pid || bad_sig {
                expect_raise(&outcomes[0], "badarg");
            } else if pid_kind == 0 {
                assert_eq!(outcomes[0], Outcome::Value(atom("ok")));
            } else {
                assert_eq!(outcomes[0], Outcome::Value(error(atom("esrch"))));
            }
        }
        PosixExtraOpCase::ClockSettime { clock_valid, nsec } => {
            let clock = if clock_valid { "realtime" } else { "monotonic" };
            let (outcomes, left, leaked) = run(&[RawCall::new(
                "atomvm:posix_clock_settime/2",
                0,
                vec![
                    Arg::Desc(atom(clock)),
                    Arg::Desc(tuple(vec![int(0), int(nsec)])),
                ],
            )]);
            assert!(!left);
            assert_eq!(leaked, 0);
            if !clock_valid {
                expect_raise(&outcomes[0], "badarg");
            } else {
                match &outcomes[0] {
                    Outcome::Value(CompareTerm::Tuple(items))
                        if items.len() == 2
                            && items[0] == atom("error")
                            && (items[1] == atom("einval") || items[1] == atom("eperm")) => {}
                    other => panic!("clock_settime: {other:?}"),
                }
            }
        }
        PosixExtraOpCase::SubprocessMissing { path } => {
            let (outcomes, left, leaked) = run(&[RawCall::new(
                "atomvm:subprocess/4",
                0,
                vec![
                    Arg::Desc(binary(&path)),
                    Arg::Desc(list(vec![binary(&path)])),
                    Arg::Desc(atom("undefined")),
                    Arg::Desc(atom("undefined")),
                ],
            )]);
            assert!(!left);
            assert_eq!(leaked, 0);
            expect_missing_program(&outcomes[0]);
        }
        PosixExtraOpCase::OpenMissing { fail_at } => {
            let (outcomes, left, leaked) = run(&[RawCall::new(
                "atomvm:posix_open/2",
                0,
                vec![
                    Arg::Desc(binary(b"/no/such/ephyra-missing")),
                    Arg::Desc(list(vec![atom("o_rdonly")])),
                ],
            )
            .with_malloc_fail_at(fail_at)]);
            assert!(!left);
            assert_eq!(leaked, 0);
            match &outcomes[0] {
                Outcome::Value(CompareTerm::Tuple(items))
                    if items.len() == 2 && items[0] == atom("error") && items[1] == atom("enoent") => {}
                Outcome::Raise(r) if fail_at > 0 && (r == &atom("badarg") || r == &atom("out_of_memory")) => {}
                other => panic!("open missing fail_at={fail_at}: {other:?}"),
            }
        }
        PosixExtraOpCase::ReadEof { is_pread, fail_at } => {
            let (name, args) = if is_pread {
                ("atomvm:posix_pread/3", vec![Arg::Slot(0), Arg::Desc(int(1)), Arg::Desc(int(0))])
            } else {
                ("atomvm:posix_read/2", vec![Arg::Slot(0), Arg::Desc(int(1))])
            };
            let (outcomes, left, leaked) = run(&[
                RawCall::new(
                    "atomvm:posix_open/2",
                    0,
                    vec![
                        Arg::Desc(binary(b"/dev/null")),
                        Arg::Desc(list(vec![atom("o_rdonly")])),
                    ],
                ),
                RawCall::new(name, 0, args).with_malloc_fail_at(fail_at),
                RawCall::new("atomvm:posix_close/1", 0, vec![Arg::Slot(0)]),
            ]);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
            match &outcomes[1] {
                Outcome::Value(v) if v == &atom("eof") => {}
                Outcome::Raise(r) if fail_at > 0 && r == &atom("out_of_memory") => {}
                other => panic!("read eof fail_at={fail_at}: {other:?}"),
            }
            assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
        }
        PosixExtraOpCase::ReaddirEmpty { fail_at } => {
            let temp_dir = std::env::temp_dir().join(format!(
                "ephyra-posix-op-readdir-{}",
                std::process::id()
            ));
            let _ = std::fs::remove_dir_all(&temp_dir);
            std::fs::create_dir_all(&temp_dir).unwrap();
            let dir_path = temp_dir.to_str().unwrap().as_bytes().to_vec();
            let (outcomes, left, leaked) = run(&[
                RawCall::new("atomvm:posix_opendir/1", 0, vec![Arg::Desc(binary(&dir_path))]),
                RawCall::new("atomvm:posix_readdir/1", 0, vec![Arg::Slot(0)]),
                RawCall::new("atomvm:posix_readdir/1", 0, vec![Arg::Slot(0)]),
                RawCall::new("atomvm:posix_readdir/1", 0, vec![Arg::Slot(0)])
                    .with_malloc_fail_at(fail_at),
                RawCall::new("atomvm:posix_closedir/1", 0, vec![Arg::Slot(0)]),
            ]);
            let _ = std::fs::remove_dir_all(&temp_dir);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[0], Outcome::Value(ok_resource()));
            match &outcomes[3] {
                Outcome::Value(v) if v == &atom("eof") => {}
                Outcome::Raise(r) if fail_at > 0 && r == &atom("out_of_memory") => {}
                other => panic!("readdir eof fail_at={fail_at}: {other:?}"),
            }
            assert_eq!(outcomes[4], Outcome::Value(atom("ok")));
        }
    }
}

#[ephyra::test(gen = socket_edge_op_cases())]
fn socket_edge_ops_match_model(case: SocketEdgeOpCase) {
    let _fd_lock = fd_lock();
    match case {
        SocketEdgeOpCase::OpenPair { tcp, fail_at } => {
            let (kind, proto) = if tcp { ("stream", "tcp") } else { ("dgram", "udp") };
            let (outcomes, left, leaked) = run(&[
                RawCall::new(
                    "socket:open/3",
                    0,
                    vec![Arg::Desc(atom("inet")), Arg::Desc(atom(kind)), Arg::Desc(atom(proto))],
                )
                .with_malloc_fail_at(fail_at),
                RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
            ]);
            assert!(!left);
            assert_eq!(leaked, 0);
            match &outcomes[0] {
                Outcome::Value(v) if v == &ok_socket() => {
                    assert_eq!(outcomes[1], Outcome::Value(atom("ok")));
                }
                Outcome::Raise(r) if fail_at > 0 && r == &atom("out_of_memory") => {
                    assert_eq!(outcomes[1], Outcome::Raise(atom("badarg")));
                }
                other => panic!("socket open fail_at={fail_at}: {other:?}"),
            }
        }
        SocketEdgeOpCase::UdpRecvOom {
            from,
            payload,
            fail_at,
        } => {
            let port = free_udp_port();
            let target = if from { "socket:nif_recvfrom/2" } else { "socket:nif_recv/2" };
            let (outcomes, left, leaked) = run(&[
                RawCall::new(
                    "socket:open/3",
                    0,
                    vec![Arg::Desc(atom("inet")), Arg::Desc(atom("dgram")), Arg::Desc(atom("udp"))],
                ),
                RawCall::new(
                    "socket:open/3",
                    1,
                    vec![Arg::Desc(atom("inet")), Arg::Desc(atom("dgram")), Arg::Desc(atom("udp"))],
                ),
                RawCall::new("socket:bind/2", 1, vec![Arg::Slot(1), Arg::Desc(inet_loopback(port))]),
                RawCall::new(
                    "socket:nif_sendto/3",
                    0,
                    vec![Arg::Slot(0), Arg::Desc(binary(&payload)), Arg::Desc(inet_loopback(port))],
                ),
                RawCall::new(target, 1, vec![Arg::Slot(1), Arg::Desc(int(payload.len().max(1) as i64))])
                    .with_flags(4)
                    .with_malloc_fail_at(fail_at),
                RawCall::new("socket:close/1", 1, vec![Arg::Slot(1)]),
                RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
            ]);
            assert!(!left);
            assert_eq!(leaked, 0);
            assert_eq!(outcomes[2], Outcome::Value(atom("ok")));
            assert_eq!(outcomes[3], Outcome::Value(atom("ok")));
            match &outcomes[4] {
                Outcome::Raise(r) if fail_at > 0 && r == &atom("out_of_memory") => {}
                Outcome::Value(v) if !from => {
                    assert_eq!(*v, tuple(vec![atom("ok"), binary(&payload)]));
                }
                Outcome::Value(CompareTerm::Tuple(items))
                    if from && items.len() == 2 && items[0] == atom("ok") =>
                {
                    match &items[1] {
                        CompareTerm::Tuple(pair) if pair.len() == 2 => {
                            assert_eq!(pair[1], binary(&payload));
                        }
                        other => panic!("recvfrom payload: {other:?}"),
                    }
                }
                other => panic!("udp recv fail_at={fail_at}: {other:?}"),
            }
        }
        SocketEdgeOpCase::SelectOom { write, fail_at } => {
            let port = free_udp_port();
            let target = if write { "socket:nif_select_write/2" } else { "socket:nif_select_read/2" };
            let (outcomes, left, leaked) = run(&[
                RawCall::new(
                    "socket:open/3",
                    0,
                    vec![Arg::Desc(atom("inet")), Arg::Desc(atom("dgram")), Arg::Desc(atom("udp"))],
                ),
                RawCall::new("socket:bind/2", 0, vec![Arg::Slot(0), Arg::Desc(inet_loopback(port))]),
                RawCall::new(target, 0, vec![Arg::Slot(0), Arg::Desc(atom("undefined"))])
                    .with_malloc_fail_at(fail_at),
                RawCall::new("socket:close/1", 0, vec![Arg::Slot(0)]),
            ]);
            assert!(!left);
            assert_eq!(leaked, 0);
            match &outcomes[2] {
                Outcome::Value(v) if v == &atom("ok") => {}
                Outcome::Raise(r)
                    if fail_at > 0 && (r == &atom("out_of_memory") || r == &atom("noproc")) => {}
                other => panic!("select fail_at={fail_at}: {other:?}"),
            }
        }
        SocketEdgeOpCase::ClosedConnect => assert_closed_connect(),
    }
}

#[test]
fn posix_readdir_long_filename_refc_oom_is_safe() {
    let dir = std::env::temp_dir().join(format!(
        "ephyra-readdir-long-{}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let long_name = "a".repeat(80);
    std::fs::write(dir.join(&long_name), b"x").unwrap();
    let dir_bytes = dir.to_str().unwrap().as_bytes().to_vec();

    let mut saw_oom = false;
    let mut saw_long = false;
    for fail_at in 1..=6 {
        let (outcomes, left, leaked) = run(&[
            RawCall::new("atomvm:posix_opendir/1", 0, vec![Arg::Desc(binary(&dir_bytes))]),
            RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(0)])
                .with_malloc_fail_at(fail_at),
            RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(0)])
                .with_malloc_fail_at(fail_at),
            RawCall::new("atomvm:posix_readdir/1", 1, vec![Arg::Slot(0)])
                .with_malloc_fail_at(fail_at),
            RawCall::new("atomvm:posix_closedir/1", 0, vec![Arg::Slot(0)]),
        ]);
        assert!(!left);
        assert_eq!(leaked, 0);
        assert_eq!(outcomes[4], Outcome::Value(atom("ok")));
        for outcome in &outcomes[1..=3] {
            match outcome {
                Outcome::Raise(r) => {
                    assert_eq!(r, &atom("out_of_memory"), "fail_at={fail_at}: {outcome:?}");
                    saw_oom = true;
                }
                Outcome::Value(CompareTerm::Tuple(items))
                    if items.len() == 2 && items[0] == atom("ok") =>
                {
                    if let CompareTerm::Tuple(dirent) = &items[1] {
                        if dirent.len() == 3 && dirent[2] == binary(long_name.as_bytes()) {
                            saw_long = true;
                        }
                    }
                }
                Outcome::Value(v) if v == &atom("eof") => {}
                other => panic!("unexpected readdir fail_at={fail_at}: {other:?}"),
            }
        }
    }
    let _ = std::fs::remove_dir_all(&dir);
    assert!(saw_long, "expected to observe long filename");
    assert!(saw_oom, "expected refc binary OOM path to fire");
}
