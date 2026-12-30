//! Sequences of calls of the NIFs of `otp_socket.c`.

use crate::{encode_compare_desc, CompareTerm};
use ephyra::{Gen, GenExt, Source};

/// Sockets that are kept, `AVM_SHIM_POSIX_SLOTS` in the shim.
pub const SLOTS: u8 = 4;
/// Ports that a test has for itself, for TCP and for UDP.
pub const PORTS: u8 = 3;

const LIMIT: u8 = 1;
const WAIT: u8 = 4;
const DRAIN: u8 = 8;
pub const DESC_SLOT: u8 = 0xFE;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Port {
    /// One of the ports of the test
    Own(u8),
    /// The same port plus 65536: only 16 bits are used
    High(u8),
    Int(i64),
    Atom,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Address {
    Map { family: Option<CompareTerm>, addr: Option<CompareTerm>, port: Option<Port>, extra: bool },
    Other(CompareTerm),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Op {
    Open {
        tcp: bool,
    },
    Close,
    Bind(Address),
    Listen(CompareTerm),
    Sockname,
    Peername,
    Connect(Address),
    ConnectResult,
    /// From the listening socket of another slot
    Accept(u8),
    Send(Vec<u8>),
    SendTo(Vec<u8>, Address),
    Recv {
        len: CompareTerm,
        from: bool,
    },
    Getopt(CompareTerm),
    Setopt(CompareTerm, CompareTerm),
    Shutdown(CompareTerm),
    /// Selects the socket and stops at once
    Select {
        write: bool,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub struct Step {
    pub slot: u8,
    /// The heap of the process cannot grow
    pub limit: bool,
    pub op: Op,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SocketCase {
    pub steps: Vec<Step>,
}

/// How a call waits for data, that takes a moment even between local sockets.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Wait {
    No,
    Yes,
    /// Repeated until that many bytes are received
    Drain(u32),
}

pub fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

pub fn int(value: i64) -> CompareTerm {
    CompareTerm::Int(value)
}

pub fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

impl Address {
    pub fn term(&self, ports: &[u16]) -> CompareTerm {
        match self {
            Address::Other(term) => term.clone(),
            Address::Map { family, addr, port, extra } => {
                // In the order of the keys
                let mut entries = Vec::new();
                entries.extend(addr.clone().map(|addr| (atom("addr"), addr)));
                entries.extend(extra.then(|| (atom("extra"), int(1))));
                entries.extend(family.clone().map(|family| (atom("family"), family)));
                entries.extend(port.map(|port| {
                    let port = match port {
                        Port::Own(i) => int(ports[i as usize] as i64),
                        Port::High(i) => int(ports[i as usize] as i64 + 65536),
                        Port::Int(value) => int(value),
                        Port::Atom => atom("foo"),
                    };
                    (atom("port"), port)
                }));
                CompareTerm::Map(entries)
            }
        }
    }
}

fn encode_call(
    name: &str,
    step: &Step,
    wait: Wait,
    args: &[Option<CompareTerm>],
    from: u8,
    out: &mut Vec<u8>,
) {
    let name = format!("socket:{name}/{}", args.len());
    let args = args.iter().map(|arg| match arg {
        None => vec![DESC_SLOT, from],
        Some(term) => encode_compare_desc(term),
    });
    encode_nif(&name, step.slot, step.limit, wait, args, out);
}

/// Calls with encoded arguments, including references to different resource slots.
pub fn encode_nif(
    name: &str,
    slot: u8,
    limit: bool,
    wait: Wait,
    args: impl ExactSizeIterator<Item = Vec<u8>>,
    out: &mut Vec<u8>,
) {
    out.push(name.len() as u8);
    out.extend_from_slice(name.as_bytes());
    let flags = match wait {
        Wait::No => 0,
        Wait::Yes => WAIT,
        Wait::Drain(_) => DRAIN,
    };
    out.extend_from_slice(&[flags | if limit { LIMIT } else { 0 }, slot, args.len() as u8]);
    for arg in args {
        out.extend(arg);
    }
    if let Wait::Drain(count) = wait {
        out.extend_from_slice(&count.to_le_bytes());
    }
}

/// A step for the shim. `ports` are the ones of the protocol of the socket.
pub fn encode_step(step: &Step, wait: Wait, ports: &[u16], out: &mut Vec<u8>) {
    let binary = |data: &Vec<u8>| Some(CompareTerm::Binary(data.clone()));
    let mut from = step.slot;
    let (name, args) = match &step.op {
        Op::Open { tcp } => {
            let (kind, protocol) = if *tcp { ("stream", "tcp") } else { ("dgram", "udp") };
            ("open", vec![Some(atom("inet")), Some(atom(kind)), Some(atom(protocol))])
        }
        Op::Close => ("close", vec![None]),
        Op::Bind(address) => ("bind", vec![None, Some(address.term(ports))]),
        Op::Listen(backlog) => ("listen", vec![None, Some(backlog.clone())]),
        Op::Sockname => ("sockname", vec![None]),
        Op::Peername => ("peername", vec![None]),
        Op::Connect(address) => ("nif_connect", vec![None, Some(address.term(ports))]),
        Op::ConnectResult => ("nif_connect_result", vec![None]),
        Op::Accept(listener) => {
            from = *listener;
            ("nif_accept", vec![None])
        }
        Op::Send(data) => ("nif_send", vec![None, binary(data)]),
        Op::SendTo(data, address) => {
            ("nif_sendto", vec![None, binary(data), Some(address.term(ports))])
        }
        Op::Recv { len, from } => {
            (if *from { "nif_recvfrom" } else { "nif_recv" }, vec![None, Some(len.clone())])
        }
        Op::Getopt(option) => ("getopt", vec![None, Some(option.clone())]),
        Op::Setopt(option, value) => {
            ("setopt", vec![None, Some(option.clone()), Some(value.clone())])
        }
        Op::Shutdown(how) => ("shutdown", vec![None, Some(how.clone())]),
        Op::Select { write } => {
            let name = if *write { "nif_select_write" } else { "nif_select_read" };
            encode_call(name, step, wait, &[None, Some(atom("undefined"))], from, out);
            // A heap-limited select cannot arm a live BSD socket. Do not stop
            // an event that was never registered after the allocation fails.
            if step.limit {
                return;
            }
            ("nif_select_stop", vec![None])
        }
    };
    encode_call(name, step, wait, &args, from, out);
}

fn valid_address(port: Port) -> Address {
    Address::Map {
        family: Some(atom("inet")),
        addr: Some(atom("loopback")),
        port: Some(port),
        extra: false,
    }
}

fn gen_addr(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=3 => atom("loopback"),
        4 | 5 => atom("any"),
        6 | 7 => tuple(vec![int(127), int(0), int(0), int(1)]),
        8 => atom("foo"),
        9 => tuple(vec![int(127), int(0), int(1)]),
        _ => {
            let mut items = vec![int(127), int(0), int(0), int(1)];
            let bad = *g.pick(&[256i64, -1, 383, 1 << 32]);
            items[g.index(4)] = if g.bool_with(0.2) { atom("a") } else { int(bad) };
            tuple(items)
        }
    }
}

fn gen_port(g: &mut Source) -> Port {
    match g.index(14) {
        0 => Port::Int(0),
        1 => Port::Int(*g.pick(&[1i64 << 31, 1 << 40, -(1 << 31) - 1])),
        2 => Port::Atom,
        3 => Port::High(g.int(0u8..PORTS)),
        _ => Port::Own(g.int(0u8..PORTS)),
    }
}

fn gen_address(g: &mut Source) -> Address {
    match g.index(10) {
        0..=5 => valid_address(gen_port(g)),
        6 => Address::Other(match g.index(6) {
            0 => atom("any"),
            1 => atom("loopback"),
            2 => atom("foo"),
            3 => CompareTerm::Nil,
            4 => int(12),
            _ => tuple(vec![int(127), int(0), int(0), int(1)]),
        }),
        _ => Address::Map {
            family: match g.index(8) {
                0 => None,
                1 => Some(atom("foo")),
                2 => Some(CompareTerm::Nil),
                _ => Some(atom("inet")),
            },
            addr: g.bool_with(0.85).then(|| gen_addr(g)),
            port: g.bool_with(0.85).then(|| gen_port(g)),
            extra: g.bool_with(0.1),
        },
    }
}

fn gen_data(g: &mut Source) -> Vec<u8> {
    // Some do not fit in the buffer, that has 512 bytes by default
    let len = match g.index(10) {
        0 | 1 => 0,
        2 => g.int(500usize..=600),
        3 => g.int(60usize..=70),
        _ => g.int(1usize..=20),
    };
    let first = g.int(0u8..=255);
    (0..len).map(|i| first.wrapping_add((i * 7) as u8)).collect()
}

fn option(level: &str, name: &str) -> CompareTerm {
    tuple(vec![atom(level), atom(name)])
}

fn gen_option(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0 => atom("foo"),
        1 => tuple(vec![atom("socket")]),
        2 => tuple(vec![atom("socket"), int(1)]),
        3 => option("socket", "foo"),
        4 => option("foo", "type"),
        5 => option("otp", "type"),
        6 => option("socket", "reuseaddr"),
        _ => option("socket", "type"),
    }
}

fn linger(onoff: Option<CompareTerm>, linger: Option<CompareTerm>) -> CompareTerm {
    let mut entries = Vec::new();
    entries.extend(linger.map(|linger| (atom("linger"), linger)));
    entries.extend(onoff.map(|onoff| (atom("onoff"), onoff)));
    CompareTerm::Map(entries)
}

fn gen_setopt(g: &mut Source) -> Op {
    let boolean = |g: &mut Source| {
        if g.bool_with(0.15) {
            int(1)
        } else {
            atom(g.pick(&["true", "false"]))
        }
    };
    let (option, value) = match g.index(10) {
        0..=2 => (option("socket", "reuseaddr"), boolean(g)),
        3..=5 => {
            let onoff = g.bool_with(0.85).then(|| boolean(g));
            let seconds = g.bool_with(0.85).then(|| match g.index(6) {
                0 => int(-1),
                1 => int(1 << 31),
                2 => atom("foo"),
                _ => int(g.int(0i64..=2)),
            });
            let value = if g.bool_with(0.1) { atom("foo") } else { linger(onoff, seconds) };
            (option("socket", "linger"), value)
        }
        6 | 7 => {
            let value = match g.index(6) {
                0 => int(0),
                1 => int(-1),
                2 => atom("foo"),
                3 => atom("default"),
                _ => int(g.int(1i64..=600)),
            };
            (option("otp", "rcvbuf"), value)
        }
        8 => {
            // Never valid: groups are joined on real interfaces
            let mut entries =
                vec![(atom("multiaddr"), tuple(vec![int(224), int(0), int(0), int(1)]))];
            if g.bool_with(0.5) {
                entries.insert(0, (atom("interface"), atom("foo")));
            }
            let value = if g.bool_with(0.3) { CompareTerm::Nil } else { CompareTerm::Map(entries) };
            (option("ip", "add_membership"), value)
        }
        _ => (gen_option(g), int(1)),
    };
    Op::Setopt(option, value)
}

fn gen_op(g: &mut Source) -> Op {
    match g.index(40) {
        0..=2 => Op::Open { tcp: g.bool_with(0.5) },
        3 | 4 => Op::Close,
        5..=7 => Op::Bind(gen_address(g)),
        8 => Op::Listen(match g.index(6) {
            0 => atom("foo"),
            1 => int(1 << 31),
            2 => int(1 << 40),
            _ => int(g.int(1i64..=300)),
        }),
        9 | 10 => Op::Sockname,
        11 | 12 => Op::Peername,
        13 | 14 => Op::Connect(gen_address(g)),
        15 => Op::ConnectResult,
        16 | 17 => Op::Accept(g.int(0u8..SLOTS)),
        18..=21 => Op::Send(gen_data(g)),
        22..=26 => Op::SendTo(gen_data(g), gen_address(g)),
        27..=32 => {
            let len = match g.index(10) {
                0 => int(-1),
                1 => atom("foo"),
                2..=5 => int(0),
                6 => int(g.int(500i64..=700)),
                _ => int(g.int(1i64..=20)),
            };
            Op::Recv { len, from: g.bool_with(0.5) }
        }
        33 => Op::Getopt(gen_option(g)),
        34..=36 => gen_setopt(g),
        37 | 38 => Op::Shutdown(match g.index(8) {
            0 => atom("foo"),
            1 => int(1),
            2 => atom("read"),
            3 => atom("read_write"),
            _ => atom("write"),
        }),
        _ => Op::Select { write: g.bool_with(0.5) },
    }
}

fn step(slot: u8, op: Op) -> Step {
    Step { slot, limit: false, op }
}

/// Two sockets that can exchange data, as random steps seldom make them.
fn gen_pair(g: &mut Source, steps: &mut Vec<Step>) {
    let first = g.int(0u8..SLOTS);
    let [second, third] = [1, 2].map(|i| (first + i) % SLOTS);
    let address = valid_address(Port::Own(g.int(0u8..PORTS)));
    let tcp = g.bool_with(0.6);
    steps.push(step(first, Op::Open { tcp }));
    steps.push(step(second, Op::Open { tcp }));
    steps.push(step(first, Op::Bind(address.clone())));
    if tcp {
        steps.push(step(first, Op::Listen(int(4))));
        steps.push(step(second, Op::Connect(address)));
        steps.push(step(third, Op::Accept(first)));
    } else {
        for _ in 0..g.int(1usize..=3) {
            steps.push(step(second, Op::SendTo(gen_data(g), address.clone())));
        }
    }
}

pub fn socket_case_support(case: &SocketCase) -> bool {
    let address = |address: &Address| match address {
        Address::Map { port: Some(Port::Own(i) | Port::High(i)), .. } => *i < PORTS,
        _ => true,
    };
    case.steps.len() <= 96
        && case.steps.iter().all(|step| {
            step.slot < SLOTS
                && match &step.op {
                    Op::Bind(a) | Op::Connect(a) => address(a),
                    Op::SendTo(data, a) => data.len() <= 1024 && address(a),
                    Op::Send(data) => data.len() <= 1024,
                    Op::Accept(from) => *from < SLOTS,
                    Op::Recv { len: CompareTerm::Int(len), .. } => *len <= 1024,
                    _ => true,
                }
        })
}

pub fn socket_case_metrics(case: &SocketCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("steps", case.steps.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_socket_case(case: &SocketCase) -> Vec<SocketCase> {
    let len = case.steps.len();
    let mut candidates = Vec::new();
    if len > 1 {
        candidates.push(SocketCase { steps: case.steps[..len / 2].to_vec() });
        candidates.push(SocketCase { steps: case.steps[len / 2..].to_vec() });
    }
    for i in 0..len {
        let mut steps = case.steps.clone();
        steps.remove(i);
        candidates.push(SocketCase { steps });
    }
    candidates
}

#[ephyra::generator(socket_case_support, metrics = socket_case_metrics)]
pub fn socket_cases() -> impl Gen<Value = SocketCase> {
    (|g: &mut Source| {
        let mut steps = Vec::new();
        for _ in 0..g.int(0usize..=40) {
            if g.bool_with(0.06) {
                gen_pair(g, &mut steps);
            } else {
                steps.push(Step {
                    slot: g.int(0u8..SLOTS),
                    limit: g.bool_with(0.08),
                    op: gen_op(g),
                });
            }
        }
        steps.truncate(96);
        SocketCase { steps }
    })
    .with_shrink(shrink_socket_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SslStateOp {
    EntropyInit,
    CtrDrbgInit,
    CtrDrbgSeed { personal: Vec<u8> },
    Init,
    ConfigInit,
    ConfigDefaults { valid: bool },
    ConfRng,
    ConfAuthmode { mode: u8 },
    Setup { valid: bool },
    SetHostname { host: Vec<u8> },
    HandshakeStep { limit: bool },
    Read { len: i64 },
    Write { bytes: Vec<u8>, limit: bool },
    CloseNotify { limit: bool },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SslStateCase {
    pub ops: Vec<SslStateOp>,
}

pub fn ssl_state_case_support(case: &SslStateCase) -> bool {
    !case.ops.is_empty()
        && case.ops.len() <= 24
        && case.ops.iter().all(|op| match op {
            SslStateOp::CtrDrbgSeed { personal } => personal.len() <= 64,
            SslStateOp::ConfAuthmode { mode } => *mode <= 3,
            SslStateOp::SetHostname { host } => host.len() <= 64,
            SslStateOp::Read { len } => *len >= -1 && *len <= 256,
            SslStateOp::Write { bytes, .. } => bytes.len() <= 128,
            _ => true,
        })
}

pub fn ssl_state_case_metrics(case: &SslStateCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_ssl_state_case(case: &SslStateCase) -> Vec<SslStateCase> {
    let mut out = Vec::new();
    let len = case.ops.len();
    if len > 1 {
        out.push(SslStateCase {
            ops: case.ops[..len / 2].to_vec(),
        });
        for i in 0..len {
            let mut ops = case.ops.clone();
            ops.remove(i);
            out.push(SslStateCase { ops });
        }
    }
    out
}

#[ephyra::generator(ssl_state_case_support, metrics = ssl_state_case_metrics)]
pub fn ssl_state_machine_cases() -> impl Gen<Value = SslStateCase> {
    (|g: &mut Source| {
        let count = g.int(1usize..=16);
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let op = match g.index(14) {
                0 => SslStateOp::EntropyInit,
                1 => SslStateOp::CtrDrbgInit,
                2 => {
                    let n = g.int(0usize..=16);
                    SslStateOp::CtrDrbgSeed {
                        personal: (0..n).map(|i| (i * 19 + 3) as u8).collect(),
                    }
                }
                3 => SslStateOp::Init,
                4 => SslStateOp::ConfigInit,
                5 => SslStateOp::ConfigDefaults {
                    valid: g.bool_with(0.7),
                },
                6 => SslStateOp::ConfRng,
                7 => SslStateOp::ConfAuthmode {
                    mode: g.int(0u8..=3),
                },
                8 => SslStateOp::Setup {
                    valid: g.bool_with(0.7),
                },
                9 => {
                    let host = match g.index(4) {
                        0 => Vec::new(),
                        1 => b"localhost".to_vec(),
                        2 => b"bad\0host".to_vec(),
                        _ => b"example.test".to_vec(),
                    };
                    SslStateOp::SetHostname { host }
                }
                10 => SslStateOp::HandshakeStep {
                    limit: g.bool_with(0.2),
                },
                11 => SslStateOp::Read {
                    len: *g.pick(&[-1i64, 0, 1, 16]),
                },
                12 => {
                    let n = g.int(0usize..=16);
                    SslStateOp::Write {
                        bytes: (0..n).map(|i| (i * 23 + 5) as u8).collect(),
                        limit: g.bool_with(0.2),
                    }
                }
                _ => SslStateOp::CloseNotify {
                    limit: g.bool_with(0.2),
                },
            };
            ops.push(op);
        }
        SslStateCase { ops }
    })
    .with_shrink(shrink_ssl_state_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SslExchangeCase {
    pub payload_len: usize,
    pub seed: u8,
    pub read_chunk: u16,
    pub write_chunk: u16,
}

pub fn ssl_exchange_case_support(case: &SslExchangeCase) -> bool {
    case.payload_len >= 1
        && case.payload_len <= 8192
        && case.write_chunk >= 1
        && case.write_chunk <= 8192
        && (case.read_chunk == 0 || case.payload_len <= usize::from(case.read_chunk) * 64)
}

pub fn ssl_exchange_case_metrics(case: &SslExchangeCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("payload_len", case.payload_len as f64)]
}

#[ephyra::shrinker]
fn shrink_ssl_exchange_case(case: &SslExchangeCase) -> Vec<SslExchangeCase> {
    let mut out = Vec::new();
    if case.payload_len > 1 {
        out.push(SslExchangeCase {
            payload_len: (case.payload_len / 2).max(1),
            ..*case
        });
    }
    if case.read_chunk > 16 {
        let next = case.read_chunk / 2;
        if case.payload_len <= usize::from(next) * 64 {
            out.push(SslExchangeCase {
                read_chunk: next,
                ..*case
            });
        }
    }
    out
}

#[ephyra::generator(ssl_exchange_case_support, metrics = ssl_exchange_case_metrics)]
pub fn ssl_exchange_cases() -> impl Gen<Value = SslExchangeCase> {
    (|g: &mut Source| {
        let payload_len = match g.index(5) {
            0 => g.int(1usize..=64),
            1 => g.int(65usize..=512),
            2 => g.int(513usize..=2048),
            3 => g.int(2049usize..=8192),
            _ => g.int(1usize..=512),
        };
        let mut read_chunk = *g.pick(&[0u16, 16, 64, 256, 1024, 4096, 16384]);
        if read_chunk != 0 && payload_len > usize::from(read_chunk) * 64 {
            read_chunk = 1024;
        }
        let write_chunk = *g.pick(&[16u16, 128, 1024, 4096, 8192]);
        SslExchangeCase {
            payload_len,
            seed: g.int(0u8..=255),
            read_chunk,
            write_chunk,
        }
    })
    .with_shrink(shrink_ssl_exchange_case)
}
