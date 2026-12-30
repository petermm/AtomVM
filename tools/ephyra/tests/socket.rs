//! Properties for the NIFs of `src/libAtomVM/otp_socket.c`.
//!
//! Generated sequences of calls use a few sockets, that exchange data on the
//! loopback interface. The results are compared with a model, that has the
//! errors of OTP for wrong arguments and closed sockets. Steps are left out if
//! their result depends on the operating system.

use atomvm_ephyra::socket::{
    atom, encode_step, int, socket_cases, tuple, Address, Op, SocketCase, Step, Wait, PORTS, SLOTS,
};
use atomvm_ephyra::{ffi, parse_compare_desc_prefix, CompareTerm};
use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Mutex, MutexGuard};

#[path = "socket/net.rs"]
mod net;
#[cfg(has_mbedtls)]
#[path = "socket/ssl.rs"]
mod ssl;

/// The file descriptors of the process are counted
fn lock() -> MutexGuard<'static, ()> {
    static LOCK: Mutex<()> = Mutex::new(());
    LOCK.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Whether a port can be bound, without `SO_REUSEADDR`.
fn is_free(port: u16, kind: i32) -> bool {
    unsafe {
        let fd = libc::socket(libc::AF_INET, kind, 0);
        assert!(fd >= 0);
        let mut addr: libc::sockaddr_in = std::mem::zeroed();
        addr.sin_family = libc::AF_INET as libc::sa_family_t;
        addr.sin_port = port.to_be();
        let len = std::mem::size_of_val(&addr) as libc::socklen_t;
        let result = libc::bind(fd, (&raw const addr).cast(), len);
        libc::close(fd);
        result == 0
    }
}

/// Free ports that the system does not give to other sockets by itself.
fn free_ports() -> Vec<u16> {
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let mut ports = Vec::new();
    while ports.len() < PORTS as usize {
        let next = NEXT.fetch_add(1, Ordering::Relaxed).wrapping_add(std::process::id() * 97);
        let port = 20000 + (next % 12000) as u16;
        if is_free(port, libc::SOCK_STREAM) && is_free(port, libc::SOCK_DGRAM) {
            ports.push(port);
        }
    }
    ports
}

#[derive(Clone, Debug, PartialEq)]
enum Outcome {
    Value(CompareTerm),
    Raise(CompareTerm),
    Throw(CompareTerm),
}

impl Outcome {
    fn needs_memory(&self) -> bool {
        let (Outcome::Value(term) | Outcome::Raise(term) | Outcome::Throw(term)) = self;
        // The shim writes the atom resource for {ok, Socket}
        matches!(term, CompareTerm::Tuple(_)) || term == &atom("resource")
    }
}

/// The outcomes of the calls, whether a resource was left after the exit of the
/// process, and the number of files that were left open.
fn run(ops: &[u8]) -> (Vec<Vec<Outcome>>, bool, i64) {
    let mut out = vec![0u8; 1 << 20];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_posix_run(ops.as_ptr(), ops.len(), out.as_mut_ptr(), out.len(), &mut out_len)
    };
    assert!(ok, "socket shim failed");
    let (rest, leaked) = out[..out_len].split_at(out_len - 8);
    let (left, mut rest) = rest.split_last().unwrap();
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
            3 => Outcome::Throw(term),
            other => panic!("unexpected outcome kind {other} for term {term:?}"),
        });
        if kind != 2 {
            calls.push(std::mem::take(&mut outcomes));
        }
    }
    (calls, *left != 0, i64::from_le_bytes(leaked.try_into().unwrap()))
}

fn error(reason: CompareTerm) -> Outcome {
    Outcome::Value(tuple(vec![atom("error"), reason]))
}

fn errno(name: &str) -> Outcome {
    error(atom(name))
}

fn invalid(what: Vec<CompareTerm>) -> CompareTerm {
    tuple(vec![atom("invalid"), tuple(what)])
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Ip {
    Any,
    Loopback,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Port {
    Zero,
    Own(u8),
    /// Chosen by the system for a socket
    System(u32),
}

type Local = (Ip, Port);

#[derive(Clone, Debug)]
enum Expected {
    One(Outcome),
    Two(Outcome, Outcome),
    /// `ok`, or `undefined` if the connection is in progress
    Connect,
    /// BSD may reject an explicit destination once the socket is connected.
    ConnectedSendTo,
    /// `{ok, Address}`
    Address(Local),
    /// `{ok, Data}` or `{ok, {Source, Data}}`
    Datagram(Option<Local>, Vec<u8>),
    /// `{ok, Data}` several times, each of a limited size
    Stream(Vec<u8>, usize),
}

/// A connection, where 0 is the side that connects and 1 the one that accepts.
#[derive(Clone, Debug)]
struct Connection {
    ports: [Port; 2],
    /// Data that each side did not receive yet
    pending: [Vec<u8>; 2],
    /// The sides that do not send any more
    finished: [bool; 2],
    closed: [bool; 2],
    /// One side can be reset at any time
    broken: bool,
}

#[derive(Clone, Debug)]
enum State {
    Udp(VecDeque<(Local, Vec<u8>)>),
    Tcp,
    Listening(VecDeque<usize>),
    Connecting(usize),
    Connected(usize, usize),
}

#[derive(Clone, Debug)]
struct Socket {
    closed: bool,
    /// The process keeps the ones that it selected until it exits
    selected: bool,
    /// Linux shuts sockets down even if it returns `enotconn`
    shut_down: bool,
    reuse: bool,
    linger: bool,
    buffer: usize,
    local: Option<Local>,
    state: State,
}

#[derive(Clone, Debug)]
struct Model {
    slots: Vec<Option<Socket>>,
    connections: Vec<Connection>,
    system_ports: u32,
    /// These cannot be bound again, connections that used them may remain
    used_tcp_ports: HashSet<u8>,
    /// A new socket could receive datagrams that were sent to these before
    used_udp_ports: HashSet<u8>,
    ports: Vec<u16>,
}

/// The local address, or the error of OTP.
fn parse_address(address: &CompareTerm) -> Result<(Ip, u16), Outcome> {
    let CompareTerm::Map(entries) = address else {
        return Err(Outcome::Raise(invalid(vec![atom("sockaddr"), address.clone()])));
    };
    let get = |key: &str| entries.iter().find(|(k, _)| k == &atom(key)).map(|(_, value)| value);
    let bad = || error(invalid(vec![atom("sockaddr"), address.clone()]));
    match get("family") {
        None => {
            return Err(error(invalid(vec![atom("sockaddr"), atom("family"), address.clone()])))
        }
        Some(family) if family == &atom("inet") => {}
        Some(_) => return Err(bad()),
    }
    if get("extra").is_some() {
        let keys = CompareTerm::List(vec![atom("extra")], Box::new(CompareTerm::Nil));
        let keys = tuple(vec![atom("keys"), keys]);
        return Err(error(invalid(vec![atom("sockaddr"), keys, address.clone()])));
    }
    let ip = match get("addr") {
        None => Ip::Any,
        Some(addr) if addr == &atom("any") => Ip::Any,
        Some(addr) if addr == &atom("loopback") => Ip::Loopback,
        Some(addr) if addr == &tuple(vec![int(127), int(0), int(0), int(1)]) => Ip::Loopback,
        // The generator has no other valid one
        Some(_) => return Err(bad()),
    };
    match get("port") {
        None => Ok((ip, 0)),
        Some(CompareTerm::Int(port)) if i32::try_from(*port).is_ok() => Ok((ip, *port as u16)),
        Some(_) => Err(bad()),
    }
}

/// Only options with a level and a name that are atoms.
fn parse_option(option: &CompareTerm) -> Result<(String, String), Outcome> {
    if let CompareTerm::Tuple(items) = option {
        if let [CompareTerm::Atom(level), CompareTerm::Atom(name)] = &items[..] {
            let string = |bytes: &Vec<u8>| String::from_utf8(bytes.clone()).unwrap();
            return Ok((string(level), string(name)));
        }
    }
    Err(Outcome::Throw(invalid(vec![atom("socket_option"), option.clone()])))
}

fn parse_boolean(term: &CompareTerm) -> Option<bool> {
    match term {
        t if t == &atom("true") => Some(true),
        t if t == &atom("false") => Some(false),
        _ => None,
    }
}

type Plan = Option<(Wait, Expected)>;

fn one(outcome: Outcome) -> Plan {
    Some((Wait::No, Expected::One(outcome)))
}

fn value(name: &str) -> Plan {
    one(Outcome::Value(atom(name)))
}

impl Model {
    fn new(ports: Vec<u16>) -> Self {
        Model {
            slots: vec![None; SLOTS as usize],
            connections: Vec::new(),
            system_ports: 0,
            used_tcp_ports: HashSet::new(),
            used_udp_ports: HashSet::new(),
            ports,
        }
    }

    /// The result of a step, or `None` if it has to be left out.
    fn plan(&mut self, step: &Step) -> Plan {
        let before = self.clone();
        let plan = self.plan_without_limit(step);
        let Some((wait, expected)) = plan else {
            *self = before;
            return None;
        };
        if !step.limit {
            return Some((wait, expected));
        }
        let out_of_memory = Expected::One(Outcome::Raise(atom("out_of_memory")));
        match expected {
            Expected::One(outcome) if outcome.needs_memory() && wait == Wait::No => {
                *self = before;
                // Only the result is lost
                if let (Op::Shutdown(_), Some(socket)) =
                    (&step.op, &mut self.slots[step.slot as usize])
                {
                    socket.shut_down = true;
                }
                Some((wait, out_of_memory))
            }
            Expected::Address(_) => Some((wait, out_of_memory)),
            Expected::One(_) | Expected::Connect if wait == Wait::No => Some((wait, expected)),
            // What was received or accepted would be lost
            _ => {
                *self = before;
                None
            }
        }
    }

    fn system_port(&mut self) -> Port {
        self.system_ports += 1;
        Port::System(self.system_ports)
    }

    fn own_port(&self, port: u16) -> Option<Port> {
        match port {
            0 => Some(Port::Zero),
            _ => self.ports.iter().position(|p| *p == port).map(|i| Port::Own(i as u8)),
        }
    }

    fn is_tcp(socket: &Socket) -> bool {
        !matches!(socket.state, State::Udp(_))
    }

    /// Closes the socket of a slot, unless this has effects that are not known.
    fn close(&mut self, slot: usize) -> Option<()> {
        let socket = self.slots[slot].as_mut()?;
        match &socket.state {
            State::Connecting(_) => return None,
            State::Listening(pending) if !pending.is_empty() => return None,
            State::Connected(connection, side) => {
                let connection = &mut self.connections[*connection];
                // Data that was not received resets the connection
                connection.broken |= socket.linger || !connection.pending[*side].is_empty();
                connection.finished[*side] = true;
                connection.closed[*side] = true;
            }
            State::Udp(queue) if !queue.is_empty() => {
                if let Some((_, Port::Own(i))) = socket.local {
                    self.used_udp_ports.insert(i);
                }
            }
            _ => {}
        }
        socket.closed = true;
        Some(())
    }

    /// Stores a socket. The previous one is closed as nothing refers to it.
    fn store(&mut self, slot: u8, state: State, local: Option<Local>) -> Option<()> {
        let slot = slot as usize;
        match &self.slots[slot] {
            Some(socket) if !socket.closed => {
                if socket.selected {
                    return None;
                }
                self.close(slot)?;
            }
            _ => {}
        }
        self.slots[slot] = Some(Socket {
            closed: false,
            selected: false,
            shut_down: false,
            reuse: false,
            linger: false,
            buffer: 512,
            local,
            state,
        });
        Some(())
    }

    fn bind(&mut self, slot: usize, ip: Ip, port: u16) -> Plan {
        let port = self.own_port(port)?;
        let socket = self.slots[slot].clone().unwrap();
        let tcp = Self::is_tcp(&socket);
        if socket.local.is_some() {
            if matches!(socket.state, State::Connected(..)) {
                // Linux forgets the address of a connection that was reset
                self.open_connection(slot)?;
            }
            return one(errno("einval"));
        }
        let port = match port {
            Port::Zero => self.system_port(),
            _ => port,
        };
        let same_port = |other: &&Socket| {
            !other.closed && Self::is_tcp(other) == tcp && other.local.is_some_and(|l| l.1 == port)
        };
        let others: Vec<&Socket> = self.slots.iter().flatten().filter(same_port).collect();
        if !others.is_empty() {
            let known = |other: &&Socket| {
                other.local.unwrap().0 == ip
                    && !other.reuse
                    && !matches!(other.state, State::Connected(..) | State::Connecting(_))
            };
            if socket.reuse || !others.iter().all(known) {
                return None;
            }
            return one(errno("eaddrinuse"));
        }
        if let Port::Own(i) = port {
            let used =
                if tcp { !self.used_tcp_ports.insert(i) } else { self.used_udp_ports.contains(&i) };
            if used {
                return None;
            }
        }
        self.slots[slot].as_mut().unwrap().local = Some((ip, port));
        value("ok")
    }

    fn connect(&mut self, slot: usize, ip: Ip, port: u16) -> Plan {
        let port = self.own_port(port)?;
        let listener = self.slots.iter().position(|other| {
            other.as_ref().is_some_and(|other| {
                !other.closed
                    && matches!(&other.state, State::Listening(pending) if pending.is_empty())
                    && other.local.is_some_and(|l| l.1 == port)
            })
        })?;
        if ip != Ip::Loopback || !matches!(self.slots[slot].as_ref()?.state, State::Tcp) {
            return None;
        }
        let local = match self.slots[slot].as_ref()?.local {
            Some((_, port)) => port,
            None => self.system_port(),
        };
        self.connections.push(Connection {
            ports: [local, port],
            pending: [Vec::new(), Vec::new()],
            finished: [false; 2],
            closed: [false; 2],
            broken: false,
        });
        let connection = self.connections.len() - 1;
        let socket = self.slots[slot].as_mut()?;
        socket.local = Some((Ip::Loopback, local));
        socket.state = State::Connecting(connection);
        if let State::Listening(pending) = &mut self.slots[listener].as_mut()?.state {
            pending.push_back(connection);
        }
        Some((Wait::No, Expected::Connect))
    }

    fn accept(&mut self, listener: u8, slot: u8) -> Plan {
        let badarg = one(Outcome::Raise(atom("badarg")));
        let Some(socket) = &mut self.slots[listener as usize] else {
            return badarg;
        };
        if socket.closed {
            return one(errno("closed"));
        }
        let pending = match &mut socket.state {
            State::Tcp => return one(errno("einval")),
            State::Listening(pending) => pending,
            _ => return None,
        };
        let Some(connection) = pending.pop_front() else {
            return one(errno("eagain"));
        };
        for socket in self.slots.iter_mut().flatten() {
            if matches!(socket.state, State::Connecting(c) if c == connection) {
                socket.state = State::Connected(connection, 0);
            }
        }
        let local = (Ip::Loopback, self.connections[connection].ports[1]);
        self.store(slot, State::Connected(connection, 1), Some(local))?;
        Some((Wait::Yes, Expected::One(Outcome::Value(tuple(vec![atom("ok"), atom("socket")])))))
    }

    fn send_to(&mut self, slot: usize, data: &[u8], ip: Ip, port: u16) -> Plan {
        let port = self.own_port(port)?;
        if ip != Ip::Loopback || port == Port::Zero || Self::is_tcp(self.slots[slot].as_ref()?) {
            return None;
        }
        if self.slots[slot].as_ref()?.local.is_none() {
            let local = (Ip::Any, self.system_port());
            self.slots[slot].as_mut()?.local = Some(local);
        }
        let source = (Ip::Loopback, self.slots[slot].as_ref()?.local?.1);
        let receiver = self.slots.iter_mut().flatten().find(|other| {
            !other.closed && !Self::is_tcp(other) && other.local.is_some_and(|l| l.1 == port)
        });
        if let Some(Socket { state: State::Udp(queue), .. }) = receiver {
            queue.push_back((source, data.to_vec()));
        } else if let Port::Own(i) = port {
            self.used_udp_ports.insert(i);
        }
        value("ok")
    }

    fn receive(&mut self, slot: usize, len: usize, from: bool) -> Plan {
        let socket = self.slots[slot].as_mut().unwrap();
        let limit = if len == 0 { socket.buffer } else { len };
        match &mut socket.state {
            State::Udp(queue) => match queue.pop_front() {
                Some((source, mut data)) => {
                    data.truncate(limit);
                    Some((Wait::Yes, Expected::Datagram(from.then_some(source), data)))
                }
                None => one(errno("timeout")),
            },
            State::Tcp | State::Listening(_) => one(errno("enotconn")),
            State::Connecting(_) => None,
            // The address is not set
            State::Connected(..) if from => None,
            State::Connected(connection, side) => {
                let connection = &mut self.connections[*connection];
                if connection.broken {
                    return None;
                }
                let data = std::mem::take(&mut connection.pending[*side]);
                if !data.is_empty() {
                    Some((Wait::Drain(data.len() as u32), Expected::Stream(data, limit)))
                } else if connection.finished[1 - *side] {
                    Some((Wait::Yes, Expected::One(errno("closed"))))
                } else {
                    one(errno("timeout"))
                }
            }
        }
    }

    /// The connection of a socket, if both sides can still send.
    fn open_connection(&mut self, slot: usize) -> Option<(&mut Connection, usize)> {
        match self.slots[slot].as_ref()?.state {
            State::Connected(connection, side) => {
                let connection = &mut self.connections[connection];
                let open = !connection.broken && connection.finished == [false; 2];
                open.then_some((connection, side))
            }
            _ => None,
        }
    }

    fn setopt(&mut self, slot: usize, option: &CompareTerm, new: &CompareTerm) -> Plan {
        let (level, name) = match parse_option(option) {
            Ok(names) => names,
            Err(outcome) => return one(outcome),
        };
        let names = (level.as_str(), name.as_str());
        let known = [
            ("socket", "reuseaddr"),
            ("socket", "linger"),
            ("otp", "rcvbuf"),
            ("ip", "add_membership"),
        ];
        if !known.contains(&names) {
            return one(error(invalid(vec![atom("socket_option"), option.clone()])));
        }
        let connected =
            matches!(self.slots[slot].as_ref()?.state, State::Connected(..) | State::Connecting(_));
        let open = !connected || self.open_connection(slot).is_some();
        let socket = self.slots[slot].as_mut()?;
        if socket.closed {
            return one(errno("closed"));
        }
        let valid = match names.1 {
            "reuseaddr" => parse_boolean(new).map(|reuse| socket.reuse = reuse),
            "linger" => {
                let CompareTerm::Map(entries) = new else {
                    return one(bad_value(option, new));
                };
                let get = |key| entries.iter().find(|(k, _)| k == &atom(key)).map(|(_, v)| v);
                match (get("onoff").and_then(parse_boolean), get("linger")) {
                    (Some(on), Some(CompareTerm::Int(0..=0x7fffffff))) => {
                        socket.linger = on;
                        Some(())
                    }
                    _ => None,
                }
            }
            "rcvbuf" => match new {
                CompareTerm::Int(size @ 1..) => Some(socket.buffer = *size as usize),
                default if default == &atom("default") => Some(socket.buffer = 512),
                _ => None,
            },
            _ => None,
        };
        match valid {
            None => one(bad_value(option, new)),
            Some(()) if !open && names.0 == "socket" => None,
            Some(()) => value("ok"),
        }
    }

    fn plan_without_limit(&mut self, step: &Step) -> Plan {
        let slot = step.slot as usize;
        match &step.op {
            Op::Open { tcp } => {
                let state = if *tcp { State::Tcp } else { State::Udp(VecDeque::new()) };
                self.store(step.slot, state, None)?;
                return one(Outcome::Value(tuple(vec![atom("ok"), atom("socket")])));
            }
            Op::Accept(listener) => return self.accept(*listener, step.slot),
            _ => {}
        }

        let raise = |reason: CompareTerm| one(Outcome::Raise(reason));
        let Some(socket) = self.slots[slot].clone() else {
            let badarg = Outcome::Raise(atom("badarg"));
            return match step.op {
                Op::Select { .. } if !step.limit => {
                    Some((Wait::No, Expected::Two(badarg.clone(), badarg)))
                }
                _ => one(badarg),
            };
        };
        let closed = || one(errno("closed"));
        let tcp = Self::is_tcp(&socket);
        match &step.op {
            Op::Open { .. } | Op::Accept(_) => unreachable!(),
            Op::Close if socket.closed => closed(),
            Op::Close => {
                self.close(slot)?;
                value("ok")
            }
            Op::Bind(address) => {
                let term = address.term(&self.ports);
                let (ip, port) = match (address, parse_address(&term)) {
                    (Address::Other(a), _) if a == &atom("any") => (Ip::Any, 0),
                    (Address::Other(a), _) if a == &atom("loopback") => (Ip::Loopback, 0),
                    (Address::Other(CompareTerm::Atom(_)), _) => {
                        return one(error(invalid(vec![atom("sockaddr"), term])));
                    }
                    (_, Ok((ip, port))) => (ip, port),
                    (_, Err(outcome)) => return one(outcome),
                };
                if socket.closed {
                    closed()
                } else {
                    self.bind(slot, ip, port)
                }
            }
            Op::Connect(address) => match parse_address(&address.term(&self.ports)) {
                Err(outcome) => one(outcome),
                Ok(_) if socket.closed => closed(),
                Ok(_) if socket.shut_down => None,
                Ok((ip, port)) => self.connect(slot, ip, port),
            },
            Op::SendTo(data, address) => match parse_address(&address.term(&self.ports)) {
                Err(outcome) => one(outcome),
                Ok(_) if socket.closed => closed(),
                Ok(_) if socket.shut_down => None,
                Ok((ip, port)) => self.send_to(slot, data, ip, port),
            },
            Op::Listen(CompareTerm::Int(backlog)) => {
                if i32::try_from(*backlog).is_err() {
                    return one(error(invalid(vec![atom("integer_range"), int(*backlog)])));
                }
                if socket.closed {
                    return closed();
                }
                match socket.state {
                    _ if socket.shut_down => None,
                    State::Tcp => {
                        let local = match socket.local {
                            Some(local) => local,
                            None => (Ip::Any, self.system_port()),
                        };
                        let socket = self.slots[slot].as_mut()?;
                        socket.local = Some(local);
                        socket.state = State::Listening(VecDeque::new());
                        value("ok")
                    }
                    State::Listening(_) => value("ok"),
                    _ => None,
                }
            }
            Op::Listen(_) => raise(atom("badarg")),
            Op::Recv { len: CompareTerm::Int(len @ 0..), from } => match socket {
                Socket { closed: true, .. } => closed(),
                Socket { shut_down: true, .. } => None,
                _ => self.receive(slot, *len as usize, *from),
            },
            Op::Recv { .. } => raise(atom("badarg")),
            Op::Sockname | Op::Peername | Op::Send(_) | Op::ConnectResult if socket.closed => {
                closed()
            }
            Op::Sockname => {
                if matches!(socket.state, State::Connected(..)) {
                    self.open_connection(slot)?;
                }
                let local = socket.local.unwrap_or((Ip::Any, Port::Zero));
                Some((Wait::No, Expected::Address(local)))
            }
            Op::Peername => match socket.state {
                State::Connected(..) => {
                    let (connection, side) = self.open_connection(slot)?;
                    let address = (Ip::Loopback, connection.ports[1 - side]);
                    Some((Wait::No, Expected::Address(address)))
                }
                State::Connecting(_) => None,
                _ => one(errno("enotconn")),
            },
            Op::ConnectResult => {
                if matches!(socket.state, State::Connected(..)) {
                    self.open_connection(slot)?;
                }
                value("ok")
            }
            Op::Send(data) => {
                let (connection, side) = self.open_connection(slot)?;
                connection.pending[1 - side].extend(data);
                value("ok")
            }
            Op::Getopt(option) => match parse_option(option) {
                Err(outcome) => one(outcome),
                Ok((level, name)) if (level.as_str(), name.as_str()) != ("socket", "type") => {
                    one(error(invalid(vec![atom("socket_option"), option.clone()])))
                }
                Ok(_) if socket.closed => closed(),
                Ok(_) => {
                    let kind = if tcp { "stream" } else { "dgram" };
                    one(Outcome::Value(tuple(vec![atom("ok"), atom(kind)])))
                }
            },
            Op::Setopt(option, new) => self.setopt(slot, option, new),
            Op::Shutdown(how) => {
                let write = how == &atom("write");
                if !write && how != &atom("read") && how != &atom("read_write") {
                    return raise(invalid(vec![atom("how"), how.clone()]));
                }
                if socket.closed {
                    return closed();
                }
                match socket.state {
                    State::Udp(_) | State::Tcp => {
                        self.slots[slot].as_mut()?.shut_down = true;
                        one(errno("enotconn"))
                    }
                    State::Connected(..) if write => {
                        let (connection, side) = self.open_connection(slot)?;
                        connection.finished[side] = true;
                        value("ok")
                    }
                    // Read shutdown and read_write are exercised with drained,
                    // connected sockets below: queued data and later sends have
                    // platform-dependent effects that this model cannot track.
                    _ => None,
                }
            }
            Op::Select { .. } => {
                // A live BSD socket allocates its notification before arming
                // select; the encoder does not stop an unregistered event.
                // A closed socket returns ok even if its abort cannot allocate.
                if step.limit {
                    return if socket.closed { value("ok") } else { raise(atom("out_of_memory")) };
                }
                if !socket.closed {
                    self.slots[slot].as_mut()?.selected = true;
                }
                let ok = Outcome::Value(atom("ok"));
                Some((Wait::No, Expected::Two(ok.clone(), ok)))
            }
        }
    }
}

fn bad_value(option: &CompareTerm, value: &CompareTerm) -> Outcome {
    error(invalid(vec![atom("socket_option"), option.clone(), value.clone()]))
}

/// The actual ports, where the ones that the system chose are learned.
struct Ports {
    own: Vec<u16>,
    system: HashMap<u32, i64>,
}

impl Ports {
    fn check_address(&mut self, term: &CompareTerm, expected: Local, context: &str) {
        let CompareTerm::Map(entries) = term else { panic!("not an address: {term:?} {context}") };
        let get = |key: &str| {
            let entry = entries.iter().find(|(k, _)| k == &atom(key));
            entry.unwrap_or_else(|| panic!("no {key} in {term:?} {context}")).1.clone()
        };
        assert_eq!(entries.len(), 3, "{term:?} {context}");
        assert_eq!(get("family"), atom("inet"), "{context}");
        let ip = match expected.0 {
            Ip::Any => [0; 4],
            Ip::Loopback => [127, 0, 0, 1],
        };
        assert_eq!(get("addr"), tuple(ip.map(int).to_vec()), "{context}");
        let CompareTerm::Int(port) = get("port") else { panic!("{term:?} {context}") };
        let expected = match expected.1 {
            Port::Zero => 0,
            Port::Own(i) => self.own[i as usize] as i64,
            Port::System(id) => {
                assert!((1..65536).contains(&port), "ephemeral port out of range: {port} {context}");
                *self.system.entry(id).or_insert(port)
            }
        };
        assert_eq!(port, expected, "{context}");
        assert!((0..65536).contains(&port), "{context}");
    }
}

/// The value of `{ok, Value}`.
fn ok_value<'a>(outcome: &'a Outcome, context: &str) -> &'a CompareTerm {
    if let Outcome::Value(CompareTerm::Tuple(items)) = outcome {
        if let [status, value] = &items[..] {
            if status == &atom("ok") {
                return value;
            }
        }
    }
    panic!("not successful: {outcome:?} {context}")
}

fn check(case: &SocketCase) {
    let _lock = lock();
    let ports = free_ports();
    let mut model = Model::new(ports.clone());
    let mut ops = Vec::new();
    let mut plans = Vec::new();
    for (i, step) in case.steps.iter().enumerate() {
        if let Some((wait, expected)) = model.plan(step) {
            encode_step(step, wait, &ports, &mut ops);
            plans.push((i, step, expected));
        }
    }
    check_results(case, plans, &ops, ports);
}

fn check_results(
    case: &SocketCase,
    plans: Vec<(usize, &Step, Expected)>,
    ops: &[u8],
    ports: Vec<u16>,
) {
    let (calls, left, leaked) = run(ops);
    let mut calls = calls.into_iter();
    let mut ports = Ports { own: ports, system: HashMap::new() };
    for (i, step, expected) in plans {
        let context = format!("in step {i} {step:?} of {case:?}");
        let outcomes = calls.next().expect("missing result");
        if !matches!(expected, Expected::Stream(..)) {
            assert_eq!(outcomes.len(), 1, "{outcomes:?} {context}");
        }
        match expected {
            Expected::One(expected) => assert_eq!(outcomes, [expected], "{context}"),
            Expected::Two(first, second) => {
                assert_eq!(outcomes, [first], "{context}");
                assert_eq!(calls.next().expect("missing result"), [second], "{context}");
            }
            Expected::Connect => {
                let connected = [atom("ok"), atom("undefined")].map(Outcome::Value);
                assert!(connected.contains(&outcomes[0]), "{outcomes:?} {context}");
            }
            Expected::ConnectedSendTo => {
                assert!(
                    outcomes == [Outcome::Value(atom("ok"))] || outcomes == [errno("eisconn")],
                    "{outcomes:?} {context}"
                );
            }
            Expected::Address(address) => {
                ports.check_address(ok_value(&outcomes[0], &context), address, &context);
            }
            Expected::Datagram(source, data) => {
                let data = CompareTerm::Binary(data);
                match (source, ok_value(&outcomes[0], &context)) {
                    (None, received) => assert_eq!(received, &data, "{context}"),
                    (Some(source), CompareTerm::Tuple(items)) => {
                        assert_eq!(items[1..], [data], "{context}");
                        ports.check_address(&items[0], source, &context);
                    }
                    (_, received) => panic!("no address: {received:?} {context}"),
                }
            }
            Expected::Stream(data, limit) => {
                let mut received = Vec::new();
                for outcome in &outcomes {
                    let CompareTerm::Binary(part) = ok_value(outcome, &context) else {
                        panic!("not a binary: {outcome:?} {context}")
                    };
                    assert!(!part.is_empty() && part.len() <= limit, "{} {context}", part.len());
                    received.extend_from_slice(part);
                }
                assert_eq!(received, data, "{context}");
            }
        }
    }
    assert!(calls.next().is_none(), "too many results");
    assert!(!left, "resource left by {case:?}");
    assert_eq!(leaked, 0, "sockets left open by {case:?}");
}

#[ephyra::test(gen = socket_cases())]
fn socket_nifs_match_model(case: SocketCase) {
    check(&case);
}

/// All steps run, even where the general model deliberately has no plan.
fn check_functional(script: Vec<(u8, Op, Wait, Expected)>) {
    let _lock = lock();
    let ports = free_ports();
    let case = SocketCase {
        steps: script
            .iter()
            .map(|(slot, op, _, _)| Step { slot: *slot, limit: false, op: op.clone() })
            .collect(),
    };
    let mut ops = Vec::new();
    let plans = case
        .steps
        .iter()
        .zip(script)
        .enumerate()
        .map(|(i, (step, (_, _, wait, expected)))| {
            encode_step(step, wait, &ports, &mut ops);
            (i, step, expected)
        })
        .collect();
    check_results(&case, plans, &ops, ports);
}

fn loopback(port: atomvm_ephyra::socket::Port) -> Address {
    Address::Map {
        family: Some(atom("inet")),
        addr: Some(atom("loopback")),
        port: Some(port),
        extra: false,
    }
}

#[test]
fn socket_heap_limited_select_is_not_skipped() {
    for tcp in [false, true] {
        for write in [false, true] {
            let case = SocketCase {
                steps: vec![
                    Step { slot: 0, limit: false, op: Op::Open { tcp } },
                    Step { slot: 0, limit: true, op: Op::Select { write } },
                    Step { slot: 0, limit: false, op: Op::Select { write } },
                    Step { slot: 0, limit: false, op: Op::Close },
                    Step { slot: 0, limit: true, op: Op::Select { write } },
                ],
            };
            let mut model = Model::new(vec![21000, 21001, 21002]);
            for step in &case.steps {
                assert!(model.plan(step).is_some(), "skipped {step:?}");
            }
            check(&case);
        }
    }
}

#[test]
fn socket_connected_udp_send_recv_and_sendto_recvfrom() {
    use atomvm_ephyra::socket::Port::Own;
    let ok = Expected::One(Outcome::Value(atom("ok")));
    let opened = Expected::One(Outcome::Value(tuple(vec![atom("ok"), atom("socket")])));
    let mut script = Vec::new();
    for slot in [0, 1] {
        script.push((slot, Op::Open { tcp: false }, Wait::No, opened.clone()));
        script.push((slot, Op::Bind(loopback(Own(slot))), Wait::No, ok.clone()));
    }
    script.push((0, Op::SendTo(b"unconnected".to_vec(), loopback(Own(1))), Wait::No, ok.clone()));
    script.push((
        1,
        Op::Recv { len: int(0), from: true },
        Wait::Yes,
        Expected::Datagram(Some((Ip::Loopback, Port::Own(0))), b"unconnected".to_vec()),
    ));
    for slot in [0, 1] {
        script.push((slot, Op::Connect(loopback(Own(1 - slot))), Wait::Yes, ok.clone()));
        script.push((
            slot,
            Op::Peername,
            Wait::No,
            Expected::Address((Ip::Loopback, Port::Own(1 - slot))),
        ));
        script.push((
            slot,
            Op::Sockname,
            Wait::No,
            Expected::Address((Ip::Loopback, Port::Own(slot))),
        ));
    }
    // Exercise recv and recvfrom, both directions, and empty datagrams. Receive
    // each packet before sending the next: UDP truncation must discard its tail.
    for (data, len) in [(b"connected".to_vec(), 0), (b"truncate".to_vec(), 3), (vec![], 0)] {
        for slot in [0, 1] {
            for from in [false, true] {
                script.push((slot, Op::Send(data.clone()), Wait::No, ok.clone()));
                let mut received = data.clone();
                if len != 0 {
                    received.truncate(len);
                }
                script.push((
                    1 - slot,
                    Op::Recv { len: int(len as i64), from },
                    Wait::Yes,
                    Expected::Datagram(from.then_some((Ip::Loopback, Port::Own(slot))), received),
                ));
            }
        }
    }
    // An explicit destination on connected UDP is accepted on Linux but can
    // return EISCONN on BSD. Test that send contract without waiting for a
    // packet which a conforming host may not send.
    script.push((
        0,
        Op::SendTo(b"connected sendto".to_vec(), loopback(Own(1))),
        Wait::No,
        Expected::ConnectedSendTo,
    ));
    for slot in [0, 1] {
        script.push((slot, Op::Close, Wait::No, ok.clone()));
    }
    check_functional(script);
}

#[test]
fn socket_connected_tcp_read_and_read_write_shutdown() {
    use atomvm_ephyra::socket::Port::Own;
    let ok = Expected::One(Outcome::Value(atom("ok")));
    let opened = Expected::One(Outcome::Value(tuple(vec![atom("ok"), atom("socket")])));
    let closed = Expected::One(errno("closed"));
    for how in ["read", "read_write"] {
        let mut script = vec![
            (0, Op::Open { tcp: true }, Wait::No, opened.clone()),
            (0, Op::Bind(loopback(Own(0))), Wait::No, ok.clone()),
            (0, Op::Listen(int(1)), Wait::No, ok.clone()),
            (1, Op::Open { tcp: true }, Wait::No, opened.clone()),
            (1, Op::Connect(loopback(Own(0))), Wait::Yes, ok.clone()),
            (2, Op::Accept(0), Wait::Yes, opened.clone()),
        ];
        // Drain both directions before shutdown; do not depend on how a host
        // handles unread bytes, resets, or writes after SHUT_WR (SIGPIPE).
        for (sender, receiver) in [(1, 2), (2, 1)] {
            script.push((sender, Op::Send(b"before".to_vec()), Wait::No, ok.clone()));
            script.push((
                receiver,
                Op::Recv { len: int(2), from: false },
                Wait::Drain(6),
                Expected::Stream(b"before".to_vec(), 2),
            ));
        }
        script.push((1, Op::Shutdown(atom(how)), Wait::No, ok.clone()));
        script.push((1, Op::Recv { len: int(1), from: false }, Wait::Yes, closed.clone()));
        if how == "read" {
            // SHUT_RD preserves this direction: data reaches the peer intact.
            script.push((1, Op::Send(b"after".to_vec()), Wait::No, ok.clone()));
            script.push((
                2,
                Op::Recv { len: int(2), from: false },
                Wait::Drain(5),
                Expected::Stream(b"after".to_vec(), 2),
            ));
            script.push((1, Op::Shutdown(atom("write")), Wait::No, ok.clone()));
        }
        script.push((2, Op::Recv { len: int(1), from: false }, Wait::Yes, closed.clone()));
        for slot in [2, 1, 0] {
            script.push((slot, Op::Close, Wait::No, ok.clone()));
        }
        check_functional(script);
    }
}

#[test]
fn socket_connected_tcp_sendto_recvfrom() {
    use atomvm_ephyra::socket::Port::Own;
    let _lock = lock();
    let ports = free_ports();
    // POSIX permits either ignoring the destination on a connected stream or
    // returning EISCONN. A one-byte payload followed by FIN makes both paths
    // deterministic without assuming that TCP preserves write boundaries.
    let script = [
        (0, Op::Open { tcp: true }, Wait::No),
        (0, Op::Bind(loopback(Own(0))), Wait::No),
        (0, Op::Listen(int(1)), Wait::No),
        (1, Op::Open { tcp: true }, Wait::No),
        (1, Op::Connect(loopback(Own(0))), Wait::Yes),
        (2, Op::Accept(0), Wait::Yes),
        (1, Op::SendTo(b"a".to_vec(), loopback(Own(0))), Wait::No),
        (1, Op::Shutdown(atom("write")), Wait::No),
        (2, Op::Recv { len: int(1), from: true }, Wait::Yes),
        (2, Op::Send(b"b".to_vec()), Wait::No),
        (1, Op::Recv { len: int(1), from: true }, Wait::Yes),
        (2, Op::Shutdown(atom("write")), Wait::No),
        (1, Op::Recv { len: int(1), from: true }, Wait::Yes),
        (2, Op::Recv { len: int(1), from: true }, Wait::Yes),
        (2, Op::Close, Wait::No),
        (1, Op::Close, Wait::No),
        (0, Op::Close, Wait::No),
    ];
    let mut ops = Vec::new();
    for (slot, op, wait) in &script {
        encode_step(&Step { slot: *slot, limit: false, op: op.clone() }, *wait, &ports, &mut ops);
    }
    let (calls, left, leaked) = run(&ops);
    assert_eq!(calls.len(), script.len());
    let ok = Outcome::Value(atom("ok"));
    let sent = calls[6] == [ok.clone()];
    assert!(sent || calls[6] == [errno("eisconn")], "{:?}", calls[6]);
    for (i, outcomes) in calls.iter().enumerate() {
        assert_eq!(outcomes.len(), 1, "step {i}: {outcomes:?}");
        match i {
            0 | 3 | 5 => {
                assert_eq!(outcomes, &[Outcome::Value(tuple(vec![atom("ok"), atom("socket")]))])
            }
            6 => {}
            8 if !sent => assert_eq!(outcomes, &[errno("closed")]),
            8 | 10 => {
                let CompareTerm::Tuple(items) = ok_value(&outcomes[0], "TCP recvfrom") else {
                    panic!("not a recvfrom result: {outcomes:?}");
                };
                assert_eq!(items.len(), 2);
                // Stream source addresses are not specified by recvfrom on
                // every host. Verify the API envelope, not an invented peer.
                assert!(matches!(&items[0], CompareTerm::Map(_)));
                assert_eq!(
                    items[1],
                    CompareTerm::Binary(if i == 8 { b"a" } else { b"b" }.to_vec())
                );
            }
            12 | 13 => assert_eq!(outcomes, &[errno("closed")]),
            _ => assert_eq!(outcomes, &[ok.clone()], "step {i}"),
        }
    }
    assert!(!left, "TCP resources left behind");
    assert_eq!(leaked, 0, "TCP sockets left open");
}

/// Run bytecode rather than the POSIX call stream: that shim drains select
/// messages between calls, so successful NIF results alone cannot prove that
/// the surviving direction actually notified its owner.
fn check_select_direction_stop(cancel_write: bool, write_first: bool) {
    use atomvm_ephyra::bytecode::{Arg, Module};
    use Arg::{Atom, Int, Nil, U, X, Y};

    fn call(m: &mut Module, module: &'static str, name: &'static str, args: &[Arg]) {
        let import = m.import(module, name, args.len() as u32);
        for (i, arg) in args.iter().enumerate() {
            m.op(64, &[*arg, X(i as u32)]); // move
        }
        m.op(7, &[U(args.len() as u32), import]); // call_ext
    }

    let _lock = lock();
    let mut m = Module::new("socket_select_direction_stop");
    let failed = m.new_label();
    let unexpected = m.new_label();
    let finish = m.new_label();
    let address = m.literal(
        b"\x74\0\0\0\x03\x77\x06family\x77\x04inet\x77\x04addr\x77\x08loopback\x77\x04port\x61\0",
    );
    let payload = m.literal(b"\x6d\0\0\0\x04ping");
    let received = m.literal(b"\x68\x02\x77\x02ok\x6d\0\0\0\x04ping");
    m.function("start", 0);
    m.op(12, &[U(6), U(0)]); // allocate
    for i in 0..6 {
        m.op(64, &[Nil, Y(i)]);
    }
    // Two local UDP sockets, with a kernel-assigned port: no port probing,
    // external peer, connection races, or TCP backpressure timing is needed.
    for socket in [Y(0), Y(1)] {
        call(&mut m, "socket", "open", &[Atom("inet"), Atom("dgram"), Atom("udp")]);
        m.op(66, &[X(0), U(1), socket]); // get_tuple_element
    }
    call(&mut m, "socket", "bind", &[Y(0), address]);
    m.op(43, &[failed, X(0), Atom("ok")]); // is_eq_exact
    call(&mut m, "socket", "sockname", &[Y(0)]);
    m.op(66, &[X(0), U(1), Y(2)]);
    for reference in [Y(3), Y(4)] {
        call(&mut m, "erlang", "make_ref", &[]);
        m.op(64, &[X(0), reference]);
    }

    // The module shim runs one scheduler. These straight-line calls arm both
    // directions and cancel one before the first receive yields to polling.
    // Distinct real references identify the direction of each notification.
    for write in [write_first, !write_first] {
        let name = if write { "nif_select_write" } else { "nif_select_read" };
        let reference = if write { Y(4) } else { Y(3) };
        call(&mut m, "socket", name, &[Y(0), reference]);
        m.op(43, &[failed, X(0), Atom("ok")]);
    }
    let stop = if cancel_write { "nif_select_write_stop" } else { "nif_select_read_stop" };
    call(&mut m, "socket", stop, &[Y(0)]);
    m.op(43, &[failed, X(0), Atom("ok")]);

    // Make the read side ready only after cancellation. The write side of a
    // UDP socket is already writable, but cannot notify until polling runs.
    // Thus both the surviving and the cancelled direction have real readiness.
    call(&mut m, "socket", "nif_sendto", &[Y(1), payload, Y(2)]);
    m.op(43, &[failed, X(0), Atom("ok")]);
    let surviving_ref = if cancel_write { Y(3) } else { Y(4) };
    m.op(16, &[U(5), U(0)]); // test_heap
    m.op(164, &[Y(5), Arg::List(4), Atom("$socket"), Y(0), Atom("select"), surviving_ref]);
    let next = m.new_label();
    let wait = m.new_label();
    m.label(next);
    m.op(23, &[wait, X(0)]); // loop_rec
    m.op(43, &[unexpected, X(0), Y(5)]);
    m.op(21, &[]); // remove_message

    // Also poll after receiving the expected notification: a cancelled event
    // must not deliver a second message, even though its socket is ready.
    let quiet = m.new_label();
    let quiet_wait = m.new_label();
    m.label(quiet);
    m.op(23, &[quiet_wait, X(0)]);
    m.op(61, &[unexpected]); // jump
    m.label(quiet_wait);
    m.op(26, &[quiet, Int(10)]); // wait_timeout
    m.op(22, &[]); // timeout
    call(&mut m, "socket", "nif_recv", &[Y(0), Int(4)]);
    m.op(43, &[failed, X(0), received]);
    for socket in [Y(0), Y(1)] {
        call(&mut m, "socket", "close", &[socket]);
        m.op(43, &[failed, X(0), Atom("ok")]);
    }
    m.op(64, &[Atom("ok"), X(0)]);
    m.op(61, &[finish]);
    m.label(wait);
    m.op(26, &[next, Int(1000)]);
    m.op(22, &[]);
    m.op(64, &[Atom("select_timeout"), X(0)]);
    m.op(61, &[finish]);
    m.label(unexpected);
    m.op(64, &[Atom("unexpected_notification"), X(0)]);
    m.op(61, &[finish]);
    m.label(failed);
    m.op(64, &[Atom("unexpected_nif_result"), X(0)]);
    m.label(finish);
    m.op(18, &[U(6)]); // deallocate
    m.op(19, &[]); // return

    let beam = m.encode();
    let beam = if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&beam).expect("compile socket select test")
    } else {
        beam
    };
    let mut out = vec![0; 1024];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_module_run(
            beam.as_ptr(),
            beam.len(),
            std::ptr::null(),
            0,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(
        ok,
        "socket select module failed: cancel_write={cancel_write}, write_first={write_first}"
    );
    let (actual, used) = parse_compare_desc_prefix(&out[..out_len]).expect("invalid result");
    assert_eq!(used, out_len);
    assert_eq!(actual, atom("ok"), "cancel_write={cancel_write}, write_first={write_first}");
}

#[test]
fn socket_select_read_stop_preserves_write_readiness() {
    for write_first in [false, true] {
        check_select_direction_stop(false, write_first);
    }
}

#[test]
fn socket_select_write_stop_preserves_read_readiness() {
    for write_first in [false, true] {
        check_select_direction_stop(true, write_first);
    }
}
