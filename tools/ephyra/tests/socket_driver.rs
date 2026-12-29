//! Properties for the generic unix socket port driver in
//! `src/platforms/generic_unix/lib/socket_driver.c`.

use atomvm_ephyra::socket_driver::{socket_driver_cases, SocketDriverScenario};
use atomvm_ephyra::{encode_compare_desc, ffi, parse_compare_desc_prefix, CompareTerm};
use std::sync::Mutex;

const SLOTS: u8 = 8;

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

fn string(bytes: &[u8]) -> CompareTerm {
    list(bytes.iter().map(|b| int(i64::from(*b))).collect())
}

fn binary(bytes: &[u8]) -> CompareTerm {
    CompareTerm::Binary(bytes.to_vec())
}

fn prop(key: &str, value: CompareTerm) -> CompareTerm {
    tuple(vec![atom(key), value])
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum OutputKind {
    Run,
    Capture,
    Drain,
}

#[derive(Debug, PartialEq)]
enum Output {
    Run(bool),
    Capture(bool),
    Drain(Vec<CompareTerm>),
}

struct Script {
    ops: Vec<u8>,
    outputs: Vec<OutputKind>,
}

impl Script {
    fn new() -> Self {
        Script {
            ops: Vec::new(),
            outputs: Vec::new(),
        }
    }

    fn open(&mut self, slot: u8) {
        assert!(slot < SLOTS);
        self.ops.extend_from_slice(&[0, slot]);
    }

    fn call(&mut self, slot: u8, cmd: &str, call_args: &[CompareTerm]) {
        assert!(slot < SLOTS);
        assert!([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16].contains(&call_args.len()));
        self.ops.push(1);
        self.ops.push(slot);
        self.ops.push(cmd.len() as u8);
        self.ops.extend_from_slice(cmd.as_bytes());
        self.ops.push(call_args.len() as u8);
        for arg in call_args {
            self.ops.extend_from_slice(&encode_compare_desc(arg));
        }
    }

    fn call0(&mut self, slot: u8, cmd: &str) {
        assert!(slot < SLOTS);
        self.ops.push(1);
        self.ops.push(slot);
        self.ops.push(cmd.len() as u8);
        self.ops.extend_from_slice(cmd.as_bytes());
        self.ops.push(0);
    }

    fn run(&mut self, slot: u8) {
        assert!(slot < SLOTS);
        self.ops.extend_from_slice(&[2, slot]);
        self.outputs.push(OutputKind::Run);
    }

    fn poll(&mut self, timeout_ms: u32) {
        self.ops.push(3);
        self.ops.extend_from_slice(&timeout_ms.to_le_bytes());
    }

    fn drain(&mut self) {
        self.ops.push(4);
        self.outputs.push(OutputKind::Drain);
    }

    fn capture(&mut self, slot: u8) {
        assert!(slot < SLOTS);
        self.ops.extend_from_slice(&[5, slot]);
        self.outputs.push(OutputKind::Capture);
    }

    fn invalid(&mut self, slot: u8, kind: u8) {
        assert!(slot < SLOTS);
        self.ops.extend_from_slice(&[6, slot, kind]);
    }

    fn execute(self) -> Results {
        static LOCK: Mutex<()> = Mutex::new(());
        let _guard = LOCK.lock().unwrap_or_else(|p| p.into_inner());
        let mut out = vec![0u8; 1 << 20];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_socket_run(
                self.ops.as_ptr(),
                self.ops.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        };
        assert!(ok, "socket shim failed");
        let bytes = &out[..out_len];
        let mut pos = 0usize;
        let mut outputs = Vec::with_capacity(self.outputs.len());
        for kind in &self.outputs {
            match kind {
                OutputKind::Run => {
                    let value = bytes[pos];
                    pos += 1;
                    assert!(value <= 1, "invalid run status {value}");
                    outputs.push(Output::Run(value == 1));
                }
                OutputKind::Capture => {
                    let value = bytes[pos];
                    pos += 1;
                    assert!(value <= 1, "invalid capture status {value}");
                    outputs.push(Output::Capture(value == 1));
                }
                OutputKind::Drain => {
                    let count = bytes[pos] as usize;
                    pos += 1;
                    let mut terms = Vec::with_capacity(count);
                    for _ in 0..count {
                        let (term, used) =
                            parse_compare_desc_prefix(&bytes[pos..]).expect("valid term descriptor");
                        assert!(used > 0);
                        pos += used;
                        terms.push(term);
                    }
                    outputs.push(Output::Drain(terms));
                }
            }
        }
        assert_eq!(pos, bytes.len(), "trailing bytes in socket shim output");
        Results { outputs, pos: 0 }
    }
}

struct Results {
    outputs: Vec<Output>,
    pos: usize,
}

impl Results {
    fn run(&mut self) -> bool {
        match &self.outputs[self.pos] {
            Output::Run(value) => {
                let value = *value;
                self.pos += 1;
                value
            }
            other => panic!("expected run output, got {other:?}"),
        }
    }

    fn capture(&mut self) -> bool {
        match &self.outputs[self.pos] {
            Output::Capture(value) => {
                let value = *value;
                self.pos += 1;
                value
            }
            other => panic!("expected capture output, got {other:?}"),
        }
    }

    fn drain(&mut self) -> Vec<CompareTerm> {
        match &self.outputs[self.pos] {
            Output::Drain(terms) => {
                let terms = terms.clone();
                self.pos += 1;
                terms
            }
            other => panic!("expected drain output, got {other:?}"),
        }
    }
}

fn payload(term: &CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Tuple(items) if items.len() == 2 => items[1].clone(),
        other => panic!("not a reply: {other:?}"),
    }
}

fn payloads(terms: Vec<CompareTerm>) -> Vec<CompareTerm> {
    terms.iter().map(payload).collect()
}

fn error(reason: CompareTerm) -> CompareTerm {
    tuple(vec![atom("error"), reason])
}

fn sys_error(call: &str, errno: i64) -> CompareTerm {
    error(tuple(vec![atom(call), int(errno)]))
}

fn ok(value: CompareTerm) -> CompareTerm {
    tuple(vec![atom("ok"), value])
}

fn ipv4(a: i64, b: i64, c: i64, d: i64) -> CompareTerm {
    tuple(vec![int(a), int(b), int(c), int(d)])
}

fn params(values: Vec<CompareTerm>) -> CompareTerm {
    list(values)
}

fn init_params(
    proto: &str,
    controlling_process: CompareTerm,
    extra: Vec<CompareTerm>,
) -> CompareTerm {
    let mut values = vec![
        prop("proto", atom(proto)),
        prop("controlling_process", controlling_process),
    ];
    values.extend(extra);
    params(values)
}

#[test]
fn socket_driver_rejects_bad_arguments() {
    let mut s = Script::new();
    s.open(0);
    // init validation
    s.call(0, "init", &[int(1)]);
    s.run(0);
    s.call(0, "init", &[params(vec![])]);
    s.run(0);
    s.call(
        0,
        "init",
        &[init_params("udp", int(1), vec![])],
    );
    s.run(0);
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![prop("binary", atom("bad"))],
        )],
    );
    s.run(0);
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![prop("buffer", atom("bad"))],
        )],
    );
    s.run(0);
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![prop("active", int(1))],
        )],
    );
    s.run(0);
    s.drain();
    // Uninitialized socket commands
    s.call0(0, "sockname");
    s.run(0);
    s.call0(0, "peername");
    s.run(0);
    s.call0(0, "get_port");
    s.run(0);
    s.call(0, "send", &[binary(b"ab")]);
    s.run(0);
    s.call(0, "send", &[string(b"ab")]);
    s.run(0);
    s.call(0, "send", &[list(vec![int(256)])]);
    s.run(0);
    s.call(
        0,
        "send",
        &[CompareTerm::List(vec![int(97)], Box::new(int(1)))],
    );
    s.run(0);
    s.call(0, "send", &[int(1)]);
    s.run(0);
    s.call(
        0,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(9), binary(b"x")],
    );
    s.run(0);
    s.call(
        0,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(9), string(b"x")],
    );
    s.run(0);
    s.call(
        0,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(9), int(1)],
    );
    s.run(0);
    s.call(0, "recv", &[int(-1), atom("infinity")]);
    s.run(0);
    s.call(0, "recv", &[atom("bad"), atom("infinity")]);
    s.run(0);
    s.call(0, "recv", &[int(0), atom("infinity")]);
    s.run(0);
    s.call(0, "recvfrom", &[int(-1), atom("infinity")]);
    s.run(0);
    s.call(0, "recvfrom", &[int(0), atom("infinity")]);
    s.run(0);
    s.call(0, "controlling_process", &[atom("bad")]);
    s.run(0);
    s.call(0, "controlling_process", &[CompareTerm::Pid(2)]);
    s.run(0);
    s.call(0, "controlling_process", &[CompareTerm::Pid(1)]);
    s.run(0);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    // Malformed messages and a close-internal message.
    s.open(1);
    for kind in 0..=7 {
        s.invalid(1, kind);
        s.run(1);
    }
    s.invalid(1, 8);
    s.run(1);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.open(2);
    s.invalid(2, 9);
    s.run(2);

    let mut r = s.execute();
    let mut expected = vec![
        error(atom("badarg")),
        error(atom("badarg")),
        error(atom("badarg")),
        error(atom("badarg")),
        error(atom("badarg")),
        error(atom("badarg")),
    ];
    for _ in 0..6 {
        assert!(!r.run());
    }
    assert_eq!(payloads(r.drain()), expected);
    expected.clear();
    assert!(!r.run());
    expected.push(error(int(libc::EBADF as i64)));
    assert!(!r.run());
    expected.push(error(int(libc::EBADF as i64)));
    assert!(!r.run());
    expected.push(ok(int(0)));
    assert!(!r.run());
    expected.push(sys_error("send", libc::EBADF as i64));
    assert!(!r.run());
    expected.push(sys_error("send", libc::EBADF as i64));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(sys_error("sendto", libc::EBADF as i64));
    assert!(!r.run());
    expected.push(sys_error("sendto", libc::EBADF as i64));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(error(atom("badarg")));
    assert!(!r.run());
    expected.push(atom("ok"));
    assert!(!r.run());
    expected.push(error(atom("not_owner")));
    assert_eq!(payloads(r.drain()), expected);
    assert!(r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![atom("ok")]
    );
    for _ in 0..=7 {
        assert!(!r.run());
    }
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![error(atom("badarg"))]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
}

fn free_port() -> u16 {
    use std::net::{TcpListener, UdpSocket};
    use std::sync::atomic::{AtomicU32, Ordering};
    static NEXT: AtomicU32 = AtomicU32::new(0);
    for _ in 0..10000 {
        let step = NEXT.fetch_add(1, Ordering::Relaxed);
        let candidate = 20000
            + ((std::process::id().wrapping_mul(131) + step * 17) % 20000) as u16;
        if let Ok(udp) = UdpSocket::bind(("127.0.0.1", candidate)) {
            drop(udp);
            if let Ok(tcp) = TcpListener::bind(("127.0.0.1", candidate)) {
                drop(tcp);
                return candidate;
            }
        }
    }
    panic!("no free port");
}

fn get_port_reply(replies: Vec<CompareTerm>, expected: i64) -> i64 {
    let payloads = payloads(replies);
    assert_eq!(payloads.len(), 1);
    match &payloads[0] {
        CompareTerm::Tuple(items)
            if items.len() == 2
                && items[0] == atom("ok")
                && matches!(items[1], CompareTerm::Int(_)) =>
        {
            match &items[1] {
                CompareTerm::Int(value) => {
                    if expected >= 0 {
                        assert_eq!(*value, expected);
                    }
                    *value
                }
                _ => unreachable!(),
            }
        }
        other => panic!("expected {{ok, Port}}, got {other:?}"),
    }
}

fn udp_wrapper(port_id: u32) -> CompareTerm {
    tuple(vec![
        atom("$avm_gen_udp"),
        CompareTerm::Port(port_id),
        atom("gen_udp_inet"),
    ])
}

#[test]
fn socket_driver_udp_active_and_basic_calls() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // server
    s.open(1); // client
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("true")),
                prop("binary", atom("true")),
                prop("buffer", int(16)),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call0(0, "get_port");
    s.run(0);
    s.drain();
    s.call0(0, "sockname");
    s.run(0);
    s.drain();
    s.call0(0, "peername");
    s.run(0);
    s.drain();
    s.call(
        1,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(0)),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "get_port");
    s.run(1);
    s.drain();
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), binary(b"hello")],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), string(b"hi")],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), int(4)],
    );
    s.run(1);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    // init ok
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    // server get_port
    assert_eq!(get_port_reply(r.drain(), i64::from(port)), i64::from(port));
    assert!(!r.run());
    // sockname
    assert_eq!(
        payloads(r.drain()),
        vec![ok(tuple(vec![ipv4(127, 0, 0, 1), int(i64::from(port))]))]
    );
    assert!(!r.run());
    // peername on unconnected UDP socket
    assert_eq!(
        payloads(r.drain()),
        vec![error(int(libc::ENOTCONN as i64))]
    );
    assert!(!r.run());
    // client init ok
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    let client_port = get_port_reply(r.drain(), -1);
    assert_ne!(client_port, 0);
    assert!(!r.run());
    // sendto returns the number of sent bytes
    assert_eq!(
        payloads(r.drain()),
        vec![ok(int(5))]
    );
    let udp_message = r.drain();
    assert_eq!(
        udp_message,
        vec![tuple(vec![
            atom("udp"),
            udp_wrapper(2),
            ipv4(127, 0, 0, 1),
            int(client_port),
            binary(b"hello"),
        ])]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(2))]);
    let udp_message = r.drain();
    assert_eq!(
        udp_message,
        vec![tuple(vec![
            atom("udp"),
            udp_wrapper(2),
            ipv4(127, 0, 0, 1),
            int(client_port),
            binary(b"hi"),
        ])]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_udp_passive_and_bind_errors() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // passive UDP server without an explicit address
    s.open(1); // conflicting server
    s.open(2); // client
    s.open(3); // invalid address
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("false")),
                prop("buffer", int(4)),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call0(0, "get_port");
    s.run(0);
    s.drain();
    s.call0(0, "sockname");
    s.run(0);
    s.drain();
    s.call(
        1,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call(
        3,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", atom("bad")),
                prop("port", int(0)),
            ],
        )],
    );
    s.run(3);
    s.drain();
    s.call0(3, "close");
    s.run(3);
    s.drain();
    s.call(
        2,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(0)),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(2);
    s.drain();
    s.call0(2, "get_port");
    s.run(2);
    s.drain();
    // Zero length uses the configured buffer size.
    s.call(0, "recvfrom", &[int(0), atom("infinity")]);
    s.run(0);
    s.call(
        2,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), binary(b"abcdef")],
    );
    s.run(2);
    s.drain();
    s.poll(10);
    s.drain();
    // A positive length waits for that many bytes.
    s.call(0, "recvfrom", &[int(6), atom("infinity")]);
    s.run(0);
    s.call(
        2,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), string(b"abcdef")],
    );
    s.run(2);
    s.drain();
    s.poll(10);
    s.drain();
    // Invalid sendto list.
    s.call(
        2,
        "sendto",
        &[
            ipv4(127, 0, 0, 1),
            int(i64::from(port)),
            list(vec![int(256)]),
        ],
    );
    s.run(2);
    s.drain();
    // Registering a passive listener and closing unregisters it.
    s.call(0, "recvfrom", &[int(4), atom("infinity")]);
    s.run(0);
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.call0(2, "close");
    s.run(2);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(get_port_reply(r.drain(), i64::from(port)), i64::from(port));
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![ok(tuple(vec![ipv4(0, 0, 0, 0), int(i64::from(port))]))]
    );
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![sys_error("bind", libc::EADDRINUSE as i64)]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    let client_port = get_port_reply(r.drain(), -1);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(6))]);
    let replies = payloads(r.drain());
    assert_eq!(
        replies,
        vec![ok(tuple(vec![
            ipv4(127, 0, 0, 1),
            int(client_port),
            string(b"abcd"),
        ]))]
    );
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(6))]);
    let replies = payloads(r.drain());
    assert_eq!(
        replies,
        vec![ok(tuple(vec![
            ipv4(127, 0, 0, 1),
            int(client_port),
            string(b"abcdef"),
        ]))]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    assert!(!r.run());
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_tcp_passive_accept_and_recv() {
    let port = free_port();
    let second_port = free_port();
    let refused_port = free_port();
    assert!(port != second_port && port != refused_port && second_port != refused_port);
    let mut s = Script::new();
    s.open(0); // listening server
    s.open(1); // client
    s.open(3); // validation socket
    s.call(
        0,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("false")),
                prop("buffer", int(8)),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call0(0, "get_port");
    s.run(0);
    s.drain();
    s.call0(0, "sockname");
    s.run(0);
    s.drain();
    s.call0(0, "peername");
    s.run(0);
    s.drain();
    // Missing backlog.
    s.call(
        3,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(second_port))),
            ],
        )],
    );
    s.run(3);
    s.drain();
    // Non-list connect address.
    s.call(
        3,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", atom("bad")),
                prop("port", int(i64::from(port))),
            ],
        )],
    );
    s.run(3);
    s.drain();
    // Invalid string list.
    s.call(
        3,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", list(vec![int(256)])),
                prop("port", int(i64::from(port))),
            ],
        )],
    );
    s.run(3);
    s.drain();
    // Connection refused.
    s.call(
        3,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"127.0.0.1")),
                prop("port", int(i64::from(refused_port))),
            ],
        )],
    );
    s.run(3);
    s.drain();
    // Register accept, then connect.
    s.call(0, "accept", &[atom("infinity")]);
    s.run(0);
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"127.0.0.1")),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("false")),
                prop("buffer", int(8)),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.capture(2);
    s.drain();
    // Passive receive with the configured buffer.
    s.call(2, "recv", &[int(0), atom("infinity")]);
    s.run(2);
    s.call(1, "send", &[binary(b"hello")]);
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    // Positive length keeps the remaining bytes in the socket.
    s.call(2, "recv", &[int(3), atom("infinity")]);
    s.run(2);
    s.call(1, "send", &[string(b"abcde")]);
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call(2, "recv", &[int(2), atom("infinity")]);
    s.run(2);
    s.poll(10);
    s.drain();
    // Peer closes while a passive receive waits.
    s.call(2, "recv", &[int(1), atom("infinity")]);
    s.run(2);
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.run(2);
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.call0(3, "close");
    s.run(3);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(get_port_reply(r.drain(), i64::from(port)), i64::from(port));
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![ok(tuple(vec![ipv4(127, 0, 0, 1), int(i64::from(port))]))]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(int(libc::ENOTCONN as i64))]);
    // Missing backlog
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    // Non-list connect address
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    // Invalid string list
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    // Connection refused
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![sys_error("connect", libc::ECONNREFUSED as i64)]
    );
    // accept + client init + accept reply
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.capture());
    let accept_reply = payloads(r.drain());
    assert_eq!(accept_reply.len(), 1);
    let accepted_id = match &accept_reply[0] {
        CompareTerm::Tuple(items)
            if items.len() == 2 && items[0] == atom("ok") =>
        {
            match &items[1] {
                CompareTerm::Port(id) => *id,
                other => panic!("expected accepted port, got {other:?}"),
            }
        }
        other => panic!("unexpected accept reply {other:?}"),
    };
    assert_eq!(accepted_id, 5);
    // recv buffer
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(5))]);
    let received = payloads(r.drain());
    assert_eq!(
        received,
        vec![ok(string(b"hello"))]
    );
    // recv 3
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(5))]);
    let received = payloads(r.drain());
    assert_eq!(received, vec![ok(string(b"abc"))]);
    // recv 2 remaining
    assert!(!r.run());
    let received = payloads(r.drain());
    assert_eq!(received, vec![ok(string(b"de"))]);
    // EOF
    assert!(!r.run());
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    let received = payloads(r.drain());
    assert_eq!(received, vec![error(atom("closed"))]);
    assert!(r.run());
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

fn tcp_wrapper(port_id: u32) -> CompareTerm {
    tuple(vec![
        atom("$avm_gen_tcp"),
        CompareTerm::Port(port_id),
        atom("gen_tcp_inet"),
    ])
}

#[test]
fn socket_driver_tcp_active_send_and_close() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // active server
    s.open(1); // active client
    s.call(
        0,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("true")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call(0, "accept", &[atom("infinity")]);
    s.run(0);
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"127.0.0.1")),
                prop("port", int(i64::from(port))),
                prop("active", atom("true")),
                prop("binary", atom("false")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "peername");
    s.run(1);
    s.drain();
    s.poll(10);
    s.capture(2);
    s.drain();
    // Client to accepted server (accepted socket is binary).
    s.call(1, "send", &[binary(b"to-server")]);
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    // Accepted server to client (client receives a list).
    s.call(2, "send", &[string(b"to-client")]);
    s.run(2);
    s.drain();
    s.poll(10);
    s.drain();
    // Closing the client produces tcp_closed on the accepted socket.
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.run(2);
    s.call0(0, "close");
    s.run(0);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![ok(tuple(vec![
            ipv4(127, 0, 0, 1),
            int(i64::from(port)),
        ]))]
    );
    assert!(r.capture());
    let accept_reply = payloads(r.drain());
    assert_eq!(accept_reply, vec![ok(CompareTerm::Port(4))]);
    let accepted_id = 4;
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(9))]);
    let tcp_message = r.drain();
    assert_eq!(
        tcp_message,
        vec![tuple(vec![
            atom("tcp"),
            tcp_wrapper(accepted_id),
            binary(b"to-server"),
        ])]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(9))]);
    let tcp_message = r.drain();
    assert_eq!(
        tcp_message,
        vec![tuple(vec![
            atom("tcp"),
            tcp_wrapper(3),
            string(b"to-client"),
        ])]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    let close_message = r.drain();
    assert_eq!(
        close_message,
        vec![tuple(vec![
            atom("tcp_closed"),
            tcp_wrapper(accepted_id),
        ])]
    );
    assert!(r.run());
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_defaults_and_lookup_error() {
    let mut s = Script::new();
    s.open(0);
    s.open(1);
    s.call(
        0,
        "init",
        &[params(vec![
            prop("proto", atom("udp")),
            prop("address", ipv4(127, 0, 0, 1)),
            prop("port", int(0)),
            prop("active", atom("false")),
        ])],
    );
    s.run(0);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    // Invalid host name: getaddrinfo fails.
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"a..b")),
                prop("port", int(80)),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    let lookup = payloads(r.drain());
    let expected_status = unsafe {
        let mut hints: libc::addrinfo = std::mem::zeroed();
        hints.ai_family = libc::AF_INET;
        hints.ai_socktype = libc::SOCK_STREAM;
        hints.ai_protocol = libc::IPPROTO_TCP;
        let mut res: *mut libc::addrinfo = std::ptr::null_mut();
        let status = libc::getaddrinfo(
            b"a..b\0".as_ptr().cast(),
            b"80\0".as_ptr().cast(),
            &hints,
            &mut res,
        );
        if !res.is_null() {
            libc::freeaddrinfo(res);
        }
        status
    };
    assert_ne!(expected_status, 0);
    assert_eq!(
        lookup,
        vec![sys_error("getaddrinfo", i64::from(expected_status))]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_udp_active_list_and_zero_length() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // active server with list packets
    s.open(1); // client
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("true")),
                prop("binary", atom("false")),
                prop("buffer", int(16)),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call(
        1,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(0)),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "get_port");
    s.run(1);
    s.drain();
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), binary(b"")],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), string(b"xy")],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    let client_port = get_port_reply(r.drain(), -1);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(0))]);
    let event = r.drain();
    assert_eq!(
        event,
        vec![tuple(vec![
            atom("udp"),
            udp_wrapper(2),
            ipv4(127, 0, 0, 1),
            int(client_port),
            string(b""),
        ])]
    );
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(2))]);
    let event = r.drain();
    assert_eq!(
        event,
        vec![tuple(vec![
            atom("udp"),
            udp_wrapper(2),
            ipv4(127, 0, 0, 1),
            int(client_port),
            string(b"xy"),
        ])]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_tcp_bind_and_init_variants() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0);
    s.call(
        0,
        "init",
        &[init_params("unknown", CompareTerm::Pid(1), vec![])],
    );
    s.run(0);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.open(0);
    s.call(
        0,
        "init",
        &[init_params("tcp", CompareTerm::Pid(1), vec![])],
    );
    s.run(0);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.open(1);
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.open(0);
    s.call(
        0,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![error(atom("badarg"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(
        payloads(r.drain()),
        vec![sys_error("bind", libc::EADDRINUSE as i64)]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_udp_passive_binary() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0);
    s.open(1);
    s.call(
        0,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("true")),
                prop("buffer", int(4)),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call(
        1,
        "init",
        &[init_params(
            "udp",
            CompareTerm::Pid(1),
            vec![
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(0)),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.call0(1, "get_port");
    s.run(1);
    s.drain();
    s.call(0, "recvfrom", &[int(0), atom("infinity")]);
    s.run(0);
    s.call(
        1,
        "sendto",
        &[ipv4(127, 0, 0, 1), int(i64::from(port)), binary(b"abcdef")],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    let client_port = get_port_reply(r.drain(), -1);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(6))]);
    let replies = payloads(r.drain());
    assert_eq!(
        replies,
        vec![ok(tuple(vec![
            ipv4(127, 0, 0, 1),
            int(client_port),
            binary(b"abcd"),
        ]))]
    );
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[test]
fn socket_driver_tcp_passive_binary() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // server
    s.open(1); // client
    s.call(
        0,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call(0, "accept", &[atom("infinity")]);
    s.run(0);
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"127.0.0.1")),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.poll(10);
    s.capture(2);
    s.drain();
    s.call(2, "recv", &[int(0), atom("infinity")]);
    s.run(2);
    s.call(1, "send", &[string(b"hi")]);
    s.run(1);
    s.drain();
    s.poll(10);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.call0(2, "close");
    s.run(2);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.capture());
    let accept_reply = payloads(r.drain());
    assert_eq!(accept_reply, vec![ok(CompareTerm::Port(4))]);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(2))]);
    let replies = payloads(r.drain());
    assert_eq!(replies, vec![ok(binary(b"hi"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}

#[ephyra::test(gen = socket_driver_cases())]
fn socket_driver_matches_model(case: SocketDriverScenario) {
    match case {
        SocketDriverScenario::TcpPassiveEcho {
            active_binary,
            buffer,
            payloads: chunks,
            recv_lens,
        } => {
            let port = free_port();
            let mut s = Script::new();
            s.open(0); // server (port 2)
            s.open(1); // client (port 3)
            s.call(
                0,
                "init",
                &[init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("listen", atom("true")),
                        prop("backlog", int(5)),
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(i64::from(port))),
                        prop("active", atom("false")),
                        prop("binary", atom(if active_binary { "true" } else { "false" })),
                        prop("buffer", int(i64::from(buffer))),
                    ],
                )],
            );
            s.run(0);
            s.drain();
            s.call(0, "accept", &[atom("infinity")]);
            s.run(0);
            s.call(
                1,
                "init",
                &[init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("connect", atom("true")),
                        prop("address", string(b"127.0.0.1")),
                        prop("port", int(i64::from(port))),
                        prop("active", atom("false")),
                        prop("binary", atom("true")),
                    ],
                )],
            );
            s.run(1);
            s.drain();
            s.poll(20);
            s.capture(2); // accepted (port 4)
            s.drain();

            let mut total_bytes = Vec::new();
            for chunk in &chunks {
                total_bytes.extend_from_slice(chunk);
                s.call(1, "send", &[binary(chunk)]);
                s.run(1);
                s.drain();
            }
            let fixed_lens: Vec<u16> = recv_lens.iter().copied().filter(|&l| l > 0).collect();
            let fixed_sum: usize = fixed_lens.iter().map(|&l| usize::from(l)).sum();
            let has_zero = recv_lens.contains(&0) && fixed_sum < total_bytes.len();
            for &rlen in &fixed_lens {
                s.call(2, "recv", &[int(i64::from(rlen)), atom("infinity")]);
                s.run(2);
                for _ in 0..chunks.len() {
                    s.poll(20);
                }
                s.drain();
            }
            if has_zero {
                s.call(2, "recv", &[int(0), atom("infinity")]);
                s.run(2);
                s.poll(20);
                s.drain();
            }
            s.call0(1, "close");
            s.run(1);
            s.drain();
            s.call0(0, "close");
            s.run(0);
            s.drain();
            s.call0(2, "close");
            s.run(2);
            s.drain();

            let mut r = s.execute();
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(!r.run());
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(r.capture());
            assert_eq!(payloads(r.drain()), vec![ok(CompareTerm::Port(4))]);
            for chunk in &chunks {
                assert!(!r.run());
                assert_eq!(payloads(r.drain()), vec![ok(int(chunk.len() as i64))]);
            }
            let mut stream = total_bytes;
            let decode_recv = |got: Vec<CompareTerm>| -> Vec<u8> {
                assert_eq!(got.len(), 1);
                match &got[0] {
                    CompareTerm::Tuple(items) if items.len() == 2 && items[0] == atom("ok") => {
                        match (&items[1], active_binary) {
                            (CompareTerm::Binary(b), true) => b.clone(),
                            (CompareTerm::List(xs, tail), false) if **tail == CompareTerm::Nil => {
                                xs.iter()
                                    .map(|x| match x {
                                        CompareTerm::Int(v) => *v as u8,
                                        other => panic!("unexpected list byte {other:?}"),
                                    })
                                    .collect()
                            }
                            other => panic!("unexpected recv payload {other:?}"),
                        }
                    }
                    other => panic!("unexpected recv reply {other:?}"),
                }
            };
            for &rlen in &fixed_lens {
                assert!(!r.run());
                let recv_bytes = decode_recv(payloads(r.drain()));
                assert_eq!(recv_bytes.len(), usize::from(rlen));
                let taken: Vec<u8> = stream.drain(..recv_bytes.len()).collect();
                assert_eq!(recv_bytes, taken);
            }
            if has_zero {
                assert!(!r.run());
                let recv_bytes = decode_recv(payloads(r.drain()));
                let max_len = stream.len().min(usize::from(buffer));
                assert!(
                    !recv_bytes.is_empty() && recv_bytes.len() <= max_len,
                    "recv(0) len {} not in [1, {max_len}]",
                    recv_bytes.len()
                );
                let taken: Vec<u8> = stream.drain(..recv_bytes.len()).collect();
                assert_eq!(recv_bytes, taken);
            }
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
        }
        SocketDriverScenario::TcpActiveEcho {
            server_binary,
            client_binary,
            to_server,
            to_client,
        } => {
            let port = free_port();
            let mut s = Script::new();
            s.open(0);
            s.open(1);
            s.call(
                0,
                "init",
                &[init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("listen", atom("true")),
                        prop("backlog", int(5)),
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(i64::from(port))),
                        prop("active", atom("true")),
                        prop("binary", atom(if server_binary { "true" } else { "false" })),
                    ],
                )],
            );
            s.run(0);
            s.drain();
            s.call(0, "accept", &[atom("infinity")]);
            s.run(0);
            s.call(
                1,
                "init",
                &[init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("connect", atom("true")),
                        prop("address", string(b"127.0.0.1")),
                        prop("port", int(i64::from(port))),
                        prop("active", atom("true")),
                        prop("binary", atom(if client_binary { "true" } else { "false" })),
                    ],
                )],
            );
            s.run(1);
            s.drain();
            s.poll(20);
            s.capture(2);
            s.drain();
            s.call(1, "send", &[binary(&to_server)]);
            s.run(1);
            s.drain();
            s.poll(20);
            s.drain();
            s.call(2, "send", &[string(&to_client)]);
            s.run(2);
            s.drain();
            s.poll(20);
            s.drain();
            s.call0(1, "close");
            s.run(1);
            s.drain();
            s.poll(20);
            s.drain();
            s.run(2);
            s.call0(0, "close");
            s.run(0);
            s.drain();

            let mut r = s.execute();
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(!r.run());
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(r.capture());
            assert_eq!(payloads(r.drain()), vec![ok(CompareTerm::Port(4))]);
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![ok(int(to_server.len() as i64))]);
            let exp_srv = if server_binary {
                binary(&to_server)
            } else {
                string(&to_server)
            };
            assert_eq!(
                r.drain(),
                vec![tuple(vec![atom("tcp"), tcp_wrapper(4), exp_srv])]
            );
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![ok(int(to_client.len() as i64))]);
            let exp_cli = if client_binary {
                binary(&to_client)
            } else {
                string(&to_client)
            };
            assert_eq!(
                r.drain(),
                vec![tuple(vec![atom("tcp"), tcp_wrapper(3), exp_cli])]
            );
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert_eq!(
                r.drain(),
                vec![tuple(vec![atom("tcp_closed"), tcp_wrapper(4)])]
            );
            assert!(r.run());
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
        }
        SocketDriverScenario::UdpExchange {
            server_binary,
            buffer,
            packets,
        } => {
            let port = free_port();
            let mut s = Script::new();
            s.open(0);
            s.open(1);
            s.call(
                0,
                "init",
                &[init_params(
                    "udp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(i64::from(port))),
                        prop("active", atom("true")),
                        prop("binary", atom(if server_binary { "true" } else { "false" })),
                        prop("buffer", int(i64::from(buffer))),
                    ],
                )],
            );
            s.run(0);
            s.drain();
            s.call(
                1,
                "init",
                &[init_params(
                    "udp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(0)),
                        prop("active", atom("false")),
                    ],
                )],
            );
            s.run(1);
            s.drain();
            s.call0(1, "get_port");
            s.run(1);
            s.drain();
            for pkt in &packets {
                s.call(
                    1,
                    "sendto",
                    &[ipv4(127, 0, 0, 1), int(i64::from(port)), binary(pkt)],
                );
                s.run(1);
                s.drain();
                s.poll(20);
                s.drain();
            }
            s.call0(1, "close");
            s.run(1);
            s.drain();
            s.call0(0, "close");
            s.run(0);
            s.drain();

            let mut r = s.execute();
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(!r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(!r.run());
            let client_port = match &payloads(r.drain())[0] {
                CompareTerm::Tuple(items) if items.len() == 2 && items[0] == atom("ok") => {
                    match items[1] {
                        CompareTerm::Int(p) => p,
                        ref other => panic!("unexpected udp client port {other:?}"),
                    }
                }
                other => panic!("unexpected get_port reply {other:?}"),
            };
            for pkt in &packets {
                assert!(!r.run());
                assert_eq!(payloads(r.drain()), vec![ok(int(pkt.len() as i64))]);
                let truncated = &pkt[..pkt.len().min(usize::from(buffer))];
                let payload = if server_binary {
                    binary(truncated)
                } else {
                    string(truncated)
                };
                assert_eq!(
                    r.drain(),
                    vec![tuple(vec![
                        atom("udp"),
                        tuple(vec![
                            atom("$avm_gen_udp"),
                            CompareTerm::Port(2),
                            atom("gen_udp_inet"),
                        ]),
                        ipv4(127, 0, 0, 1),
                        int(client_port),
                        payload,
                    ])]
                );
            }
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
        }
        SocketDriverScenario::InvalidCommand { proto_tcp, kind } => {
            let mut s = Script::new();
            s.open(0);
            let params_list = match kind {
                0 => init_params(
                    if proto_tcp { "tcp" } else { "udp" },
                    CompareTerm::Pid(1),
                    vec![
                        prop("listen", atom("true")),
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(0)),
                    ],
                ),
                1 => init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("connect", atom("true")),
                        prop("address", atom("bad")),
                        prop("port", int(80)),
                    ],
                ),
                2 => init_params(
                    "tcp",
                    CompareTerm::Pid(1),
                    vec![
                        prop("connect", atom("true")),
                        prop("address", list(vec![int(256)])),
                        prop("port", int(80)),
                    ],
                ),
                3 => params(vec![prop("proto", atom("sctp"))]),
                _ => init_params(
                    if proto_tcp { "tcp" } else { "udp" },
                    CompareTerm::Pid(1),
                    vec![
                        prop("address", ipv4(127, 0, 0, 1)),
                        prop("port", int(0)),
                    ],
                ),
            };
            s.call(0, "init", &[params_list]);
            s.run(0);
            s.drain();
            s.call0(0, "close");
            s.run(0);
            s.drain();

            let mut r = s.execute();
            assert!(!r.run());
            let reply = payloads(r.drain());
            let expected = match kind {
                0 if proto_tcp => error(atom("badarg")),
                0 => atom("ok"),
                1 | 2 => error(atom("badarg")),
                3 => error(atom("badarg")),
                _ if proto_tcp => error(atom("badarg")),
                _ => atom("ok"),
            };
            assert_eq!(reply, vec![expected]);
            assert!(r.run());
            assert_eq!(payloads(r.drain()), vec![atom("ok")]);
        }
    }
}

#[test]
fn socket_driver_tcp_passive_recv_accumulates_across_chunks() {
    let port = free_port();
    let mut s = Script::new();
    s.open(0); // server (port 2)
    s.open(1); // client (port 3)
    s.call(
        0,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("listen", atom("true")),
                prop("backlog", int(5)),
                prop("address", ipv4(127, 0, 0, 1)),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(0);
    s.drain();
    s.call(0, "accept", &[atom("infinity")]);
    s.run(0);
    s.call(
        1,
        "init",
        &[init_params(
            "tcp",
            CompareTerm::Pid(1),
            vec![
                prop("connect", atom("true")),
                prop("address", string(b"127.0.0.1")),
                prop("port", int(i64::from(port))),
                prop("active", atom("false")),
                prop("binary", atom("true")),
            ],
        )],
    );
    s.run(1);
    s.drain();
    s.poll(20);
    s.capture(2);
    s.drain();
    // Send only 2 bytes, issue recv(5), poll (must accumulate without EAGAIN),
    // then send remaining 3 bytes and receive the exact combined payload.
    s.call(1, "send", &[binary(b"ab")]);
    s.run(1);
    s.drain();
    s.call(2, "recv", &[int(5), atom("infinity")]);
    s.run(2);
    s.poll(5);
    s.drain();
    s.call(1, "send", &[binary(b"XYZ")]);
    s.run(1);
    s.drain();
    s.poll(20);
    s.drain();
    s.call0(1, "close");
    s.run(1);
    s.drain();
    s.call0(0, "close");
    s.run(0);
    s.drain();
    s.call0(2, "close");
    s.run(2);
    s.drain();

    let mut r = s.execute();
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(!r.run());
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.capture());
    assert_eq!(payloads(r.drain()), vec![ok(CompareTerm::Port(4))]);
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(2))]);
    assert!(!r.run());
    assert!(payloads(r.drain()).is_empty(), "partial recv must keep waiting");
    assert!(!r.run());
    assert_eq!(payloads(r.drain()), vec![ok(int(3))]);
    assert_eq!(payloads(r.drain()), vec![ok(binary(b"abXYZ"))]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
    assert!(r.run());
    assert_eq!(payloads(r.drain()), vec![atom("ok")]);
}
