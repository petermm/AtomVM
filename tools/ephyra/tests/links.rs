//! Links, monitors and aliases between processes, driven through the NIFs of
//! `erlang:link/1`, `unlink/1`, `monitor/3`, `demonitor/2`, `alias/1`,
//! `unalias/1`, `send/2`, `exit/2` and `process_info/2`, and the signal handlers of
//! `context.c`.
//!
//! The model follows OTP. For links these are the rules of the "Link Protocol"
//! section of the distribution protocol documentation, that OTP also uses
//! between local processes. A process only handles signals when a case says
//! so, so that every interleaving can happen.
//!
//! The model also plays another node, whose processes are linked with packets
//! of the distribution protocol. They trap exits, and handle packets when a
//! case says so. They ignore `exit/2`, even with `kill`: only the packet is
//! checked. The connection with that node can be lost: linked processes
//! then get an exit signal with reason `noconnection`. This also happens when
//! `net_kernel`, that the test plays too, cannot connect to that node. The
//! other node may still use the pid of a process from before this node was
//! restarted, that is answered like a dead process.

use atomvm_ephyra::{
    encode_links_op, ffi, links_cases, InfoItem, InfoQuery, LinksCase, LinksOp, MonitorAliasMode,
    LINKS_KILL, LINKS_OLD_LOCAL_SLOT, LINKS_OLD_SLOT, LINKS_REMOTE_SLOTS, LINKS_SLOTS,
};
use std::collections::{btree_map::Entry, BTreeMap, VecDeque};

const NORMAL: u8 = 0;
const NOPROC: u8 = 4;
const NOCONNECTION: u8 = 5;
const KILLED: u8 = 7;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Message {
    Exit {
        from: u8,
        reason: u8,
    },
    Down {
        reference: u8,
        object: u8,
        by_name: bool,
        reason: u8,
    },
    Payload(u8),
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum OpResult {
    False,
    True,
    Raise { class: Vec<u8>, reason: Vec<u8> },
    Trapped,
    /// The process is dead, or the ref is not one of its refs.
    NotApplicable,
    /// Until the process handles the answer to `process_info/2`.
    Waiting,
}

fn raise_error(reason: &[u8]) -> OpResult {
    OpResult::Raise {
        class: b"error".to_vec(),
        reason: reason.to_vec(),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Info {
    Links(Vec<u8>),
    MonitoredBy(Vec<u8>, (u8, u8)),
    TrapExit(bool),
    /// Exact message queue length observed when `process_info/2` runs.
    MessageQueueLen(u8),
    /// Slot, or the slot count when the process is not registered.
    RegisteredName(u8),
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Answer {
    Undefined,
    Item(Info),
    List(Vec<Info>),
}

#[derive(Debug, PartialEq, Eq)]
struct SlotState {
    links: Vec<u8>,
    monitored_by: Vec<u8>,
    remote_monitored_by: (u8, u8),
    aliases: u8,
}

/// A packet for the other node.
#[derive(Debug, PartialEq, Eq)]
struct Packet {
    kind: u8,
    from: u8,
    /// Exit reason or unlink id.
    arg: u8,
}

#[derive(Debug, PartialEq, Eq)]
struct Step {
    result: OpResult,
    /// Sorted: the order is only defined between messages of one sender.
    messages: Vec<Message>,
    answer: Option<Answer>,
    packet: Option<Packet>,
    slots: Vec<Option<SlotState>>,
    /// Number of resources that monitor `net_kernel`: a pending connection.
    net_kernel_monitors: u8,
}

#[derive(Clone, Debug)]
enum Signal {
    Message(Message),
    AliasMessage {
        reference: u8,
        payload: u8,
    },
    /// The connection only matters for links from the other node.
    Link {
        from: u8,
        connection: u32,
    },
    Unlink {
        from: u8,
        id: u32,
    },
    UnlinkAck {
        from: u8,
        id: u32,
    },
    LinkExit {
        from: u8,
        reason: u8,
    },
    /// Terminates the process, even if it traps exits.
    Kill {
        reason: u8,
    },
    /// `exit/2` by a process of the other node, or with one of them.
    Exit2 {
        from: u8,
        reason: u8,
    },
    ConnectionLost {
        connection: u32,
    },
    Monitor {
        reference: u8,
        from: u8,
    },
    Demonitor {
        reference: u8,
    },
    Down {
        reference: u8,
        from: u8,
        reason: u8,
    },
    InfoRequest {
        from: u8,
        query: InfoQuery,
    },
    InfoAnswer(Answer),
    /// Message to or from a process of the other node.
    Send {
        from: u8,
        payload: u8,
    },
    /// Monitor by a process of the other node.
    RemoteMonitor {
        reference: u8,
        from: u8,
        by_name: bool,
        connection: u32,
    },
    RemoteDemonitor {
        reference: u8,
        from: u8,
        by_name: bool,
    },
    RemoteDown {
        reference: u8,
        from: u8,
        by_name: bool,
        reason: u8,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Connection {
    Lost,
    /// `net_kernel` was asked to connect, signals wait for the connection.
    Pending,
    Up,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Link {
    Active,
    /// Waiting for the acknowledgment of the unlink with this id.
    Unlinking(u32),
}

/// Monitor of a process of this node by one of the other node.
struct RemoteMonitor {
    reference: u8,
    from: u8,
    by_name: bool,
    connection: u32,
}

/// The same monitor, in the other node.
struct RemoteReference {
    slot: u8,
    target: u8,
    by_name: bool,
    active: bool,
}

#[derive(Default)]
struct Process {
    trap_exit: bool,
    /// Its registered name was removed.
    unregistered: bool,
    /// Called `process_info/2`, and did not handle the answer yet.
    waiting: bool,
    answer: Option<Answer>,
    inbox: Vec<Signal>,
    messages: Vec<Message>,
    links: BTreeMap<u8, Link>,
    /// Connection that each link to the other node was set up on. The entries
    /// of removed links are not used.
    connections: BTreeMap<u8, u32>,
    /// Target and whether it is monitored by name, by ref.
    monitoring: BTreeMap<u8, (u8, bool)>,
    monitored_by: BTreeMap<u8, u8>,
    remote_monitors: Vec<RemoteMonitor>,
    aliases: BTreeMap<u8, MonitorAliasMode>,
}

impl Process {
    fn active_links(&self) -> Vec<u8> {
        let links = self.links.iter();
        links
            .filter(|(_, link)| **link == Link::Active)
            .map(|(slot, _)| *slot)
            .collect()
    }

    /// Handles a link signal. It is ignored even if there is an outstanding
    /// unlink: the sender has not received that unlink yet.
    fn add_link(&mut self, from: u8, connection: u32) {
        if let Entry::Vacant(entry) = self.links.entry(from) {
            entry.insert(Link::Active);
            self.connections.insert(from, connection);
        }
    }

    /// Returns the processes of the active links that were removed.
    fn remove_links_of(&mut self, connection: u32) -> Vec<u8> {
        let connections = &self.connections;
        let is_lost = |slot: u8| slot >= LINKS_SLOTS && connections.get(&slot) == Some(&connection);
        let mut active = self.active_links();
        active.retain(|slot| is_lost(*slot));
        self.links.retain(|slot, _| !is_lost(*slot));
        active
    }

    fn sorted_monitored_by(&self) -> Vec<u8> {
        let mut slots: Vec<u8> = self.monitored_by.values().copied().collect();
        slots.sort();
        slots
    }

    /// `later` is the number of messages received after the request in the same batch.
    fn info(&self, slot: u8, query: InfoQuery, later: usize, remote_bounds: (u8, u8)) -> Answer {
        let info = |item| match item {
            InfoItem::Links => Info::Links(self.active_links()),
            InfoItem::MonitoredBy => Info::MonitoredBy(self.sorted_monitored_by(), remote_bounds),
            InfoItem::TrapExit => Info::TrapExit(self.trap_exit),
            InfoItem::MessageQueueLen => Info::MessageQueueLen((self.messages.len() + later) as u8),
            InfoItem::RegisteredName => Info::RegisteredName(if self.unregistered {
                LINKS_SLOTS
            } else {
                slot
            }),
        };
        match query {
            InfoQuery::Item(InfoItem::RegisteredName) if self.unregistered => {
                Answer::List(Vec::new())
            }
            InfoQuery::Item(item) => Answer::Item(info(item)),
            InfoQuery::EmptyList => Answer::List(Vec::new()),
            InfoQuery::List(item) => Answer::List(vec![info(item)]),
            InfoQuery::Pair(first, second) => Answer::List(vec![info(first), info(second)]),
        }
    }

    /// A monitor and the aliases that live as long as it.
    fn remove_monitor(&mut self, reference: u8) -> Option<(u8, bool)> {
        let monitor = self.monitoring.remove(&reference)?;
        if self.aliases.get(&reference) != Some(&MonitorAliasMode::ExplicitUnalias) {
            self.aliases.remove(&reference);
        }
        Some(monitor)
    }
}

struct Model {
    processes: Vec<Option<Process>>,
    ref_owners: Vec<u8>,
    next_unlink_id: u32,
    connection_state: Connection,
    /// Number of the current or last connection.
    connection: u32,
    /// Whether `net_kernel` is running.
    net_kernel: bool,
    /// Numbers of the connections that `net_kernel` was asked for.
    attempts: Vec<u32>,
    /// Whether the pending connection was asked for a process of the previous
    /// instance.
    connecting_to_old: bool,
    /// The last one is the process of the previous instance, that is dead.
    remotes: Vec<Option<BTreeMap<u8, Link>>>,
    from_remote: VecDeque<(u8, Signal)>,
    to_remote: Vec<VecDeque<Signal>>,
    /// By reference: the order of the signals of a process that terminates is not
    /// defined.
    down_to_remote: BTreeMap<u8, (u8, Signal)>,
    remote_references: Vec<RemoteReference>,
    next_remote_unlink_id: u32,
    /// Ids of the unlinks that the other node received.
    received_unlink_ids: Vec<u32>,
}

impl Model {
    fn new() -> Self {
        Model {
            processes: (0..LINKS_SLOTS).map(|_| Some(Process::default())).collect(),
            ref_owners: Vec::new(),
            next_unlink_id: 0,
            connection_state: Connection::Up,
            connection: 0,
            net_kernel: true,
            attempts: Vec::new(),
            connecting_to_old: false,
            remotes: (0..LINKS_REMOTE_SLOTS)
                .map(|_| Some(BTreeMap::new()))
                .chain([None])
                .collect(),
            from_remote: VecDeque::new(),
            to_remote: (LINKS_SLOTS..=LINKS_OLD_SLOT)
                .map(|_| VecDeque::new())
                .collect(),
            down_to_remote: BTreeMap::new(),
            remote_references: Vec::new(),
            next_remote_unlink_id: 0,
            received_unlink_ids: Vec::new(),
        }
    }

    fn remote_monitor_bounds(
        connection_state: Connection,
        connection: u32,
        process: &Process,
    ) -> (u8, u8) {
        let active = if connection_state == Connection::Up {
            process
                .remote_monitors
                .iter()
                .filter(|m| m.connection == connection)
                .count() as u8
        } else {
            0
        };
        let total = process.remote_monitors.len() as u8;
        (active, total)
    }

    fn get(&mut self, slot: u8) -> Option<&mut Process> {
        self.processes[slot as usize].as_mut()
    }

    /// Signals about a link are not sent on another connection than the one it
    /// was set up on.
    fn can_send_on(&self, target: u8, connection: Option<&u32>) -> bool {
        target < LINKS_SLOTS
            || (self.connection_state != Connection::Lost && connection == Some(&self.connection))
    }

    /// Ask `net_kernel` to connect if needed. Returns false if a signal for this
    /// process cannot be sent.
    fn connect_to(&mut self, target: u8) -> bool {
        match self.connection_state {
            // The creation is only known then
            Connection::Up => target != LINKS_OLD_SLOT,
            Connection::Pending => true,
            Connection::Lost => {
                if self.net_kernel {
                    self.connection_state = Connection::Pending;
                    self.connection += 1;
                    self.attempts.push(self.connection);
                    self.connecting_to_old = target == LINKS_OLD_SLOT;
                }
                self.net_kernel
            }
        }
    }

    fn lose_connection(&mut self) {
        self.connection_state = Connection::Lost;
        self.from_remote.clear();
        self.to_remote.iter_mut().for_each(VecDeque::clear);
        self.down_to_remote.clear();
        for reference in &mut self.remote_references {
            reference.active = false;
        }
        self.remotes.iter_mut().flatten().for_each(BTreeMap::clear);
        let connection = self.connection;
        for process in self.processes.iter_mut().flatten() {
            process.inbox.push(Signal::ConnectionLost { connection });
        }
    }

    fn abort_connect(&mut self, index: u8) -> OpResult {
        let attempt = self.attempts.iter().rev().nth(index as usize).copied();
        let Some(attempt) = attempt.filter(|_| self.net_kernel) else {
            return OpResult::NotApplicable;
        };
        if attempt == self.connection {
            match self.connection_state {
                Connection::Up => return OpResult::False,
                Connection::Pending => self.lose_connection(),
                Connection::Lost => {}
            }
        }
        OpResult::True
    }

    /// Returns false when the target is dead. Signals to the other node are
    /// dropped when it is not connected.
    fn send(&mut self, target: u8, signal: Signal) -> bool {
        if target == LINKS_OLD_LOCAL_SLOT {
            return false;
        }
        if target >= LINKS_SLOTS {
            if self.connection_state == Connection::Lost {
                return true;
            }
            if self.connection_state == Connection::Pending
                && matches!(signal, Signal::UnlinkAck { .. })
                && self.connecting_to_old != (target == LINKS_OLD_SLOT)
            {
                // The connection of the link is lost, so nobody waits for it
                return true;
            }
            if let Signal::RemoteDown { reference, .. } = signal {
                let previous = self.down_to_remote.insert(reference, (target, signal));
                assert!(previous.is_none(), "two answers to a monitor");
            } else {
                self.to_remote[(target - LINKS_SLOTS) as usize].push_back(signal);
            }
            return true;
        }
        match self.get(target) {
            Some(process) => {
                process.inbox.push(signal);
                true
            }
            None => false,
        }
    }

    /// As for `exit/2` in the same node, AtomVM checks whether the process traps
    /// exits when it sends the signal.
    fn exit2(&mut self, from: u8, target: u8, reason: u8) {
        let live = self.processes.get(target as usize).and_then(Option::as_ref);
        let trap_exit = live.is_some_and(|process| process.trap_exit);
        let signal = match reason {
            LINKS_KILL => Signal::Kill { reason: KILLED },
            _ if trap_exit => Signal::Message(Message::Exit { from, reason }),
            NORMAL => return,
            _ => Signal::Kill { reason },
        };
        self.send(target, signal);
    }

    fn local_exit2(&mut self, from: u8, target: u8, reason: u8) -> OpResult {
        let trap_exit = match self.get(target) {
            Some(process) => process.trap_exit,
            None => return OpResult::True,
        };
        if reason == LINKS_KILL {
            self.send(target, Signal::Kill { reason: KILLED });
            if target == from {
                self.get(from).unwrap().waiting = true;
                OpResult::Trapped
            } else {
                OpResult::True
            }
        } else if trap_exit {
            self.send(
                target,
                Signal::Message(Message::Exit { from, reason }),
            );
            OpResult::True
        } else if target == from {
            self.send(target, Signal::Kill { reason });
            self.get(from).unwrap().waiting = true;
            OpResult::Trapped
        } else if reason != NORMAL {
            self.send(target, Signal::Kill { reason });
            OpResult::True
        } else {
            OpResult::True
        }
    }

    fn new_ref(&mut self, owner: u8) -> u8 {
        self.ref_owners.push(owner);
        (self.ref_owners.len() - 1) as u8
    }

    /// Handles all the received signals, returns false if the process died.
    fn process_signals(&mut self, slot: u8) -> bool {
        let signals = std::mem::take(&mut self.get(slot).unwrap().inbox);
        for (i, signal) in signals.iter().enumerate() {
            let mut later = 0usize;
            if matches!(signal, Signal::InfoRequest { .. }) {
                let mut aliases = self.get(slot).unwrap().aliases.clone();
                for s in &signals[i + 1..] {
                    match s {
                        Signal::Message(_) | Signal::Send { .. } => later += 1,
                        Signal::AliasMessage { reference, .. } => {
                            if let Some(&mode) = aliases.get(reference) {
                                later += 1;
                                if mode == MonitorAliasMode::ReplyDemonitor {
                                    aliases.remove(reference);
                                }
                            }
                        }
                        Signal::Down { reference, .. } => {
                            if aliases
                                .get(reference)
                                .is_some_and(|&m| m != MonitorAliasMode::ExplicitUnalias)
                            {
                                aliases.remove(reference);
                            }
                        }
                        _ => {}
                    }
                }
            }
            if let Some(reason) = self.handle_signal(slot, signal.clone(), later) {
                self.get(slot).unwrap().inbox = signals[i + 1..].to_vec();
                self.exit(slot, reason, true);
                return false;
            }
        }
        true
    }

    /// Returns the exit reason if the signal terminates the process.
    fn handle_signal(&mut self, slot: u8, signal: Signal, later: usize) -> Option<u8> {
        let connection_state = self.connection_state;
        let connection = self.connection;
        let process = self.processes[slot as usize].as_mut().unwrap();
        match signal {
            Signal::Message(message) => process.messages.push(message),
            Signal::AliasMessage { reference, payload } => {
                let mode = *process.aliases.get(&reference)?;
                process.messages.push(Message::Payload(payload));
                if mode == MonitorAliasMode::ReplyDemonitor {
                    process.aliases.remove(&reference);
                    if let Some((target, _)) = process.remove_monitor(reference) {
                        self.send(target, Signal::Demonitor { reference });
                    }
                }
            }
            Signal::Link { from, connection } => process.add_link(from, connection),
            Signal::Unlink { from, id } => {
                if process.links.get(&from) == Some(&Link::Active) {
                    process.links.remove(&from);
                }
                self.send(from, Signal::UnlinkAck { from: slot, id });
            }
            Signal::UnlinkAck { from, id } => {
                if process.links.get(&from) == Some(&Link::Unlinking(id)) {
                    process.links.remove(&from);
                }
            }
            Signal::LinkExit { from, reason } => {
                if process.links.remove(&from) == Some(Link::Active) {
                    if process.trap_exit {
                        process.messages.push(Message::Exit { from, reason });
                    } else if reason != NORMAL {
                        return Some(reason);
                    }
                }
            }
            Signal::Kill { reason } => return Some(reason),
            Signal::Exit2 { .. } => unreachable!("replaced by its effect"),
            Signal::ConnectionLost { connection } => {
                let reason = NOCONNECTION;
                let lost = process.remove_links_of(connection);
                if process.trap_exit {
                    let exits = lost.iter().map(|from| Message::Exit {
                        from: *from,
                        reason,
                    });
                    process.messages.extend(exits);
                } else if !lost.is_empty() {
                    return Some(reason);
                }
            }
            Signal::Monitor { reference, from } => {
                process.monitored_by.insert(reference, from);
            }
            Signal::Demonitor { reference } => {
                process.monitored_by.remove(&reference);
            }
            Signal::Down {
                reference,
                from,
                reason,
            } => {
                if let Some((_, by_name)) = process.remove_monitor(reference) {
                    process.messages.push(Message::Down {
                        reference,
                        object: from,
                        by_name,
                        reason,
                    });
                }
            }
            Signal::InfoRequest { from, query } => {
                let remote_bounds =
                    Self::remote_monitor_bounds(connection_state, connection, process);
                let answer = process.info(slot, query, later, remote_bounds);
                self.send(from, Signal::InfoAnswer(answer));
            }
            Signal::InfoAnswer(answer) => {
                process.waiting = false;
                process.answer = Some(answer);
            }
            Signal::Send { payload, .. } => process.messages.push(Message::Payload(payload)),
            Signal::RemoteMonitor {
                reference,
                from,
                by_name,
                connection,
            } => process.remote_monitors.push(RemoteMonitor {
                reference,
                from,
                by_name,
                connection,
            }),
            Signal::RemoteDemonitor { reference, .. } => {
                process
                    .remote_monitors
                    .retain(|monitor| monitor.reference != reference);
            }
            Signal::RemoteDown { .. } => unreachable!("only sent to another node"),
        }
        None
    }

    /// `by_signal` is true if one of the received signals terminated the process.
    /// Then the exit signals received after it still remove links. Otherwise
    /// AtomVM also sends an exit signal to these processes of the other node,
    /// that no longer exist.
    fn exit(&mut self, slot: u8, reason: u8, by_signal: bool) {
        let mut process = self.processes[slot as usize].take().unwrap();
        // Signals that change what other processes must be told
        for signal in std::mem::take(&mut process.inbox) {
            match signal {
                Signal::Link { from, connection } => process.add_link(from, connection),
                Signal::ConnectionLost { connection } => {
                    process.remove_links_of(connection);
                }
                Signal::Unlink { from, id } => {
                    if process.links.get(&from) == Some(&Link::Active) {
                        process.links.remove(&from);
                    }
                    self.send(from, Signal::UnlinkAck { from: slot, id });
                }
                Signal::UnlinkAck { from, id } => {
                    if process.links.get(&from) == Some(&Link::Unlinking(id)) {
                        process.links.remove(&from);
                    }
                }
                Signal::Monitor { reference, from } => {
                    process.monitored_by.insert(reference, from);
                }
                Signal::Demonitor { reference } => {
                    process.monitored_by.remove(&reference);
                }
                Signal::RemoteMonitor {
                    reference,
                    from,
                    by_name,
                    connection,
                } => process.remote_monitors.push(RemoteMonitor {
                    reference,
                    from,
                    by_name,
                    connection,
                }),
                Signal::RemoteDemonitor { reference, .. } => {
                    process
                        .remote_monitors
                        .retain(|monitor| monitor.reference != reference);
                }
                Signal::InfoRequest { from, .. } => {
                    self.send(from, Signal::InfoAnswer(Answer::Undefined));
                }
                Signal::LinkExit { from, .. } if by_signal => {
                    process.links.remove(&from);
                }
                _ => {}
            }
        }
        for (target, link) in process.links {
            if link == Link::Active && self.can_send_on(target, process.connections.get(&target)) {
                self.send(target, Signal::LinkExit { from: slot, reason });
            }
        }
        for monitor in process.remote_monitors {
            if self.can_send_on(monitor.from, Some(&monitor.connection)) {
                self.send(
                    monitor.from,
                    Signal::RemoteDown {
                        reference: monitor.reference,
                        from: slot,
                        by_name: monitor.by_name,
                        reason,
                    },
                );
            }
        }
        for (reference, (target, _)) in process.monitoring {
            self.send(target, Signal::Demonitor { reference });
        }
        for (reference, target) in process.monitored_by {
            self.send(
                target,
                Signal::Down {
                    reference,
                    from: slot,
                    reason,
                },
            );
        }
    }

    fn packet(&self, signal: &Signal) -> Packet {
        let (kind, from, arg) = match *signal {
            Signal::Link { from, .. } => (1, from, 0),
            Signal::LinkExit { from, reason } => (2, from, reason),
            // The shim encodes ids of local processes as indexes
            Signal::Unlink { from, id } if from < LINKS_SLOTS => {
                (3, from, self.unlink_id_index(id))
            }
            Signal::UnlinkAck { from, id } if from >= LINKS_SLOTS => {
                (4, from, self.unlink_id_index(id))
            }
            Signal::Unlink { from, id } => (3, from, id as u8),
            Signal::UnlinkAck { from, id } => (4, from, id as u8),
            Signal::Send { from, payload } => (5, from, payload),
            Signal::Exit2 { from, reason } => (10, from, reason),
            Signal::RemoteMonitor {
                reference,
                from,
                by_name,
                ..
            } => (6 + by_name as u8, from, reference),
            Signal::RemoteDemonitor {
                reference,
                from,
                by_name,
            } => (8 + by_name as u8, from, reference),
            Signal::RemoteDown {
                reference,
                from,
                by_name,
                reason,
            } => {
                let slot = self.remote_references[reference as usize].slot;
                (6 + by_name as u8, from, reason | slot << 3)
            }
            _ => unreachable!("not sent to another node"),
        };
        Packet { kind, from, arg }
    }

    fn unlink_id_index(&self, id: u32) -> u8 {
        let mut ids = self.received_unlink_ids.iter();
        ids.position(|received| *received == id).unwrap() as u8
    }

    fn remote(&mut self, slot: u8) -> Option<&mut BTreeMap<u8, Link>> {
        self.remotes[(slot - LINKS_SLOTS) as usize].as_mut()
    }

    fn remote_demonitor(&mut self, reference: u8) {
        let Some(monitor) = self.remote_references.get_mut(reference as usize) else {
            return;
        };
        if std::mem::take(&mut monitor.active) {
            let signal = Signal::RemoteDemonitor {
                reference,
                from: monitor.slot,
                by_name: monitor.by_name,
            };
            self.from_remote.push_back((monitor.target, signal));
        }
    }

    /// Operations of the other node. Returns the packet that it received or
    /// sent.
    fn remote_step(&mut self, op: LinksOp) -> Option<(u8, Packet)> {
        match op {
            LinksOp::Disconnect | LinksOp::DisconnectReleased => {
                if self.connection_state == Connection::Up {
                    self.lose_connection();
                }
                None
            }
            LinksOp::Connect => {
                if self.connection_state == Connection::Lost {
                    self.connection += 1;
                }
                self.connection_state = Connection::Up;
                None
            }
            LinksOp::NetKernel(running) => {
                if !running && self.connection_state == Connection::Pending {
                    self.lose_connection();
                }
                if !running {
                    self.attempts.clear();
                }
                self.net_kernel = running;
                None
            }
            // The other node does not connect by itself
            LinksOp::RemoteLink(..)
            | LinksOp::RemoteSend(..)
            | LinksOp::RemoteExit2(..)
            | LinksOp::ToRemoteDown(_)
                if self.connection_state != Connection::Up =>
            {
                None
            }
            LinksOp::RemoteSend(slot, target, payload) => {
                self.remote(slot)?;
                let signal = Signal::Send {
                    from: slot,
                    payload,
                };
                self.from_remote.push_back((target, signal));
                None
            }
            LinksOp::RemoteMonitor {
                slot,
                target,
                by_name,
            } => {
                let active = self.connection_state == Connection::Up && self.remote(slot).is_some();
                let reference = self.remote_references.len() as u8;
                self.remote_references.push(RemoteReference {
                    slot,
                    target,
                    by_name,
                    active,
                });
                if active {
                    let signal = Signal::RemoteMonitor {
                        reference,
                        from: slot,
                        by_name,
                        connection: self.connection,
                    };
                    self.from_remote.push_back((target, signal));
                }
                None
            }
            LinksOp::RemoteDemonitor(reference) => {
                self.remote_demonitor(reference);
                None
            }
            LinksOp::ToRemoteDown(reference) => {
                let (slot, signal) = self.down_to_remote.remove(&reference)?;
                self.remote_references[reference as usize].active = false;
                Some((slot, self.packet(&signal)))
            }
            LinksOp::ToRemote(_) if self.connection_state != Connection::Up => None,
            LinksOp::RemoteLink(slot, target) => {
                let connection = self.connection;
                if self.remote(slot)?.insert(target, Link::Active) != Some(Link::Active) {
                    let signal = Signal::Link {
                        from: slot,
                        connection,
                    };
                    self.from_remote.push_back((target, signal));
                }
                None
            }
            LinksOp::RemoteUnlink(slot, target) => {
                let id = self.next_remote_unlink_id;
                let links = self.remote(slot)?;
                if links.get(&target) == Some(&Link::Active) {
                    links.insert(target, Link::Unlinking(id));
                    self.next_remote_unlink_id += 1;
                    let signal = Signal::Unlink { from: slot, id };
                    self.from_remote.push_back((target, signal));
                }
                None
            }
            LinksOp::RemoteExit(slot, reason) => {
                let links = self.remotes[(slot - LINKS_SLOTS) as usize].take()?;
                for (target, link) in links {
                    if link == Link::Active {
                        let signal = Signal::LinkExit { from: slot, reason };
                        self.from_remote.push_back((target, signal));
                    }
                }
                for reference in 0..self.remote_references.len() {
                    if self.remote_references[reference].slot == slot {
                        self.remote_demonitor(reference as u8);
                    }
                }
                None
            }
            LinksOp::RemoteExit2(slot, target, reason) => {
                self.remote(slot)?;
                let signal = Signal::Exit2 { from: slot, reason };
                self.from_remote.push_back((target, signal));
                None
            }
            LinksOp::FromRemote => {
                let (target, signal) = self.from_remote.pop_front()?;
                let packet = self.packet(&signal);
                if let Signal::Exit2 { from, reason } = signal {
                    self.exit2(from, target, reason);
                    return Some((target, packet));
                }
                let (reason, dead) = (NOPROC, target);
                match (self.send(target, signal.clone()), signal) {
                    (false, Signal::Link { from, .. }) => {
                        self.send(from, Signal::LinkExit { from: dead, reason });
                    }
                    (
                        false,
                        Signal::RemoteMonitor {
                            reference,
                            from,
                            by_name,
                            ..
                        },
                    ) => {
                        let down = Signal::RemoteDown {
                            reference,
                            from: dead,
                            by_name,
                            reason,
                        };
                        self.send(from, down);
                    }
                    _ => {}
                }
                Some((target, packet))
            }
            LinksOp::ToRemote(slot) => {
                let signal = self.to_remote[(slot - LINKS_SLOTS) as usize].pop_front()?;
                if let Signal::Unlink { id, .. } = signal {
                    self.received_unlink_ids.push(id);
                }
                let packet = self.packet(&signal);
                let answer = match (self.remote(slot), signal) {
                    (Some(links), Signal::Link { from, .. }) => {
                        links.entry(from).or_insert(Link::Active);
                        None
                    }
                    (None, Signal::Link { from, .. }) => {
                        let reason = NOPROC;
                        Some((from, Signal::LinkExit { from: slot, reason }))
                    }
                    (Some(links), Signal::Unlink { from, id }) => {
                        if links.get(&from) == Some(&Link::Active) {
                            links.remove(&from);
                        }
                        Some((from, Signal::UnlinkAck { from: slot, id }))
                    }
                    (Some(links), Signal::UnlinkAck { from, id }) => {
                        if links.get(&from) == Some(&Link::Unlinking(id)) {
                            links.remove(&from);
                        }
                        None
                    }
                    (Some(links), Signal::LinkExit { from, .. }) => {
                        links.remove(&from);
                        None
                    }
                    _ => None,
                };
                self.from_remote.extend(answer);
                Some((slot, packet))
            }
            _ => unreachable!("not an operation of the other node"),
        }
    }

    fn step(&mut self, op: LinksOp) -> (OpResult, Vec<Message>) {
        let (slot, reference) = match op {
            LinksOp::Demonitor {
                slot, reference, ..
            }
            | LinksOp::Unalias(slot, reference) => (slot, Some((reference, true))),
            LinksOp::SendAlias {
                slot, reference, ..
            } => (slot, Some((reference, false))),
            LinksOp::Link(slot, _)
            | LinksOp::Unlink(slot, _)
            | LinksOp::TrapExit(slot, _)
            | LinksOp::Monitor { slot, .. }
            | LinksOp::Alias { slot, .. }
            | LinksOp::Process(slot)
            | LinksOp::Receive(slot)
            | LinksOp::Exit(slot, _)
            | LinksOp::Exit2(slot, ..)
            | LinksOp::Exit2Invalid(slot)
            | LinksOp::Unregister(slot)
            | LinksOp::SendRemote(slot, ..)
            | LinksOp::Exit2Remote(slot, ..)
            | LinksOp::Info(slot, ..) => (slot, None),
            LinksOp::RemoteLink(..)
            | LinksOp::RemoteUnlink(..)
            | LinksOp::RemoteExit(..)
            | LinksOp::RemoteExit2(..)
            | LinksOp::RemoteSend(..)
            | LinksOp::RemoteMonitor { .. }
            | LinksOp::RemoteDemonitor(_)
            | LinksOp::ToRemoteDown(_)
            | LinksOp::FromRemote
            | LinksOp::ToRemote(_)
            | LinksOp::Disconnect
            | LinksOp::DisconnectReleased
            | LinksOp::Connect
            | LinksOp::ConnectDead
            | LinksOp::AbortConnect(_)
            | LinksOp::NetKernel(_) => unreachable!("not an operation of a process"),
        };
        let owner_matches = reference.map_or(true, |(reference, own)| {
            self.ref_owners
                .get(reference as usize)
                .is_some_and(|owner| !own || *owner == slot)
        });
        let can_run = self
            .get(slot)
            .is_some_and(|process| !process.waiting || matches!(op, LinksOp::Process(_)));
        if !can_run || !owner_matches {
            return (OpResult::NotApplicable, Vec::new());
        }
        let mut messages = Vec::new();
        let result = match op {
            LinksOp::Link(_, target) if target == slot => OpResult::True,
            LinksOp::Link(_, target) => {
                let links = &self.get(slot).unwrap().links;
                let is_active = links.get(&target) == Some(&Link::Active);
                let is_missing = if target < LINKS_SLOTS {
                    self.get(target).is_none()
                } else {
                    !is_active && !self.connect_to(target)
                };
                let connection = self.connection;
                let process = self.get(slot).unwrap();
                if is_active && target >= LINKS_SLOTS {
                    // Even if the connection was lost: the exit signal follows
                    OpResult::True
                } else if is_missing && target < LINKS_SLOTS && process.trap_exit {
                    process.inbox.push(Signal::Message(Message::Exit {
                        from: target,
                        reason: NOPROC,
                    }));
                    OpResult::True
                } else if is_missing {
                    // Without net_kernel, AtomVM cannot connect to the other node.
                    if target >= LINKS_SLOTS {
                        process.links.remove(&target);
                    }
                    raise_error(b"noproc")
                } else {
                    process.links.insert(target, Link::Active);
                    process.connections.insert(target, connection);
                    if !is_active {
                        let from = slot;
                        self.send(target, Signal::Link { from, connection });
                    }
                    OpResult::True
                }
            }
            LinksOp::Unlink(_, target) => {
                if self.get(slot).unwrap().links.get(&target) == Some(&Link::Active) {
                    let id = self.next_unlink_id;
                    self.next_unlink_id += 1;
                    let links = &mut self.get(slot).unwrap().links;
                    links.insert(target, Link::Unlinking(id));
                    let connection = self.get(slot).unwrap().connections.get(&target).copied();
                    if self.can_send_on(target, connection.as_ref())
                        && !self.send(target, Signal::Unlink { from: slot, id })
                    {
                        self.get(slot).unwrap().links.remove(&target);
                    }
                }
                OpResult::True
            }
            LinksOp::SendRemote(_, target, payload) => {
                if self.connect_to(target) {
                    self.send(
                        target,
                        Signal::Send {
                            from: slot,
                            payload,
                        },
                    );
                    OpResult::True
                } else if self.connection_state == Connection::Up {
                    // The message is lost
                    OpResult::True
                } else {
                    raise_error(b"noproc")
                }
            }
            LinksOp::Exit2Remote(_, target, reason) => {
                // Unlike a message, it does not raise if it cannot connect
                if target != LINKS_OLD_LOCAL_SLOT && self.connect_to(target) {
                    self.send(target, Signal::Exit2 { from: slot, reason });
                }
                OpResult::True
            }
            LinksOp::TrapExit(_, flag) => {
                let process = self.get(slot).unwrap();
                let prev = process.trap_exit;
                process.trap_exit = flag;
                if prev {
                    OpResult::True
                } else {
                    OpResult::False
                }
            }
            LinksOp::Monitor {
                target,
                alias,
                by_name,
                ..
            } => {
                let reference = self.new_ref(slot);
                if target != slot {
                    let from = slot;
                    let alive = self.send(target, Signal::Monitor { reference, from });
                    let process = self.get(slot).unwrap();
                    if alive {
                        process.monitoring.insert(reference, (target, by_name));
                    } else {
                        process.inbox.push(Signal::Message(Message::Down {
                            reference,
                            object: target,
                            by_name,
                            reason: NOPROC,
                        }));
                    }
                    // The other aliases do not outlive the monitor
                    if alias == MonitorAliasMode::ExplicitUnalias
                        || alive && alias != MonitorAliasMode::None
                    {
                        process.aliases.insert(reference, alias);
                    }
                }
                OpResult::True
            }
            LinksOp::Demonitor {
                reference,
                info,
                flush,
                ..
            } => {
                let monitor = self.get(slot).unwrap().remove_monitor(reference);
                if let Some((target, _)) = monitor {
                    self.send(target, Signal::Demonitor { reference });
                }
                if flush && monitor.is_none() {
                    if !self.process_signals(slot) {
                        // The shim reports success if the caller dies while trapped.
                        return (OpResult::True, messages);
                    }
                    let messages = &mut self.get(slot).unwrap().messages;
                    if let Some(i) = messages.iter().position(|message| {
                        matches!(message, Message::Down { reference: r, .. } if *r == reference)
                    }) {
                        messages.remove(i);
                    }
                }
                if !info || monitor.is_some() {
                    OpResult::True
                } else {
                    OpResult::False
                }
            }
            LinksOp::Alias { reply, .. } => {
                let reference = self.new_ref(slot);
                let mode = if reply {
                    MonitorAliasMode::ReplyDemonitor
                } else {
                    MonitorAliasMode::ExplicitUnalias
                };
                self.get(slot).unwrap().aliases.insert(reference, mode);
                OpResult::True
            }
            LinksOp::Unalias(_, reference) => {
                if self.get(slot).unwrap().aliases.remove(&reference).is_some() {
                    OpResult::True
                } else {
                    OpResult::False
                }
            }
            LinksOp::SendAlias {
                reference, payload, ..
            } => {
                let owner = self.ref_owners[reference as usize];
                self.send(owner, Signal::AliasMessage { reference, payload });
                OpResult::True
            }
            LinksOp::Process(_) => {
                self.process_signals(slot);
                OpResult::True
            }
            LinksOp::Receive(_) => {
                if self.process_signals(slot) {
                    messages = std::mem::take(&mut self.get(slot).unwrap().messages);
                }
                OpResult::True
            }
            LinksOp::Exit(_, reason) => {
                self.exit(slot, reason, false);
                OpResult::True
            }
            LinksOp::Exit2(_, target, reason) => self.local_exit2(slot, target, reason),
            LinksOp::Exit2Invalid(_) => raise_error(b"badarg"),
            LinksOp::Unregister(_) => match self.get(slot) {
                Some(process) if !process.unregistered => {
                    process.unregistered = true;
                    OpResult::True
                }
                _ => OpResult::False,
            },
            LinksOp::Info(_, target, query) => {
                let queue_len = InfoItem::MessageQueueLen;
                let has_queue_len = match query {
                    InfoQuery::Item(item) | InfoQuery::List(item) => item == queue_len,
                    InfoQuery::Pair(first, second) => first == queue_len || second == queue_len,
                    InfoQuery::EmptyList => false,
                };
                let connection_state = self.connection_state;
                let connection = self.connection;
                let process = self.get(slot).unwrap();
                if query == InfoQuery::EmptyList || (target == slot && !has_queue_len) {
                    let remote_bounds =
                        Self::remote_monitor_bounds(connection_state, connection, process);
                    let answer = process.info(slot, query, 0, remote_bounds);
                    let alive = self.get(target).is_some();
                    self.get(slot).unwrap().answer =
                        Some(if alive { answer } else { Answer::Undefined });
                    OpResult::True
                } else if self.send(target, Signal::InfoRequest { from: slot, query }) {
                    self.get(slot).unwrap().waiting = true;
                    if target != slot {
                        OpResult::Waiting
                    } else {
                        // Received signals are handled before the request
                        if self.process_signals(slot) {
                            self.process_signals(slot);
                        }
                        OpResult::True
                    }
                } else {
                    self.get(slot).unwrap().answer = Some(Answer::Undefined);
                    OpResult::True
                }
            }
            _ => unreachable!("not an operation of a process"),
        };
        (result, messages)
    }

    /// Also returns the operation for the shim.
    fn expected(&mut self, op: LinksOp) -> (Step, [u8; 5]) {
        let mut encoded = encode_links_op(op);
        let mut sent = None;
        let (result, mut messages) = match op {
            LinksOp::RemoteLink(..)
            | LinksOp::RemoteUnlink(..)
            | LinksOp::RemoteExit(..)
            | LinksOp::RemoteExit2(..)
            | LinksOp::RemoteSend(..)
            | LinksOp::RemoteMonitor { .. }
            | LinksOp::RemoteDemonitor(_)
            | LinksOp::ToRemoteDown(_)
            | LinksOp::FromRemote
            | LinksOp::ToRemote(_)
            | LinksOp::Disconnect
            | LinksOp::DisconnectReleased
            | LinksOp::Connect
            | LinksOp::NetKernel(_) => {
                let packet = self.remote_step(op);
                if let (LinksOp::FromRemote, Some((to, packet))) = (op, &packet) {
                    encoded = [12, packet.kind, packet.from, *to, packet.arg];
                } else {
                    sent = packet.map(|(_, packet)| packet);
                }
                (OpResult::True, Vec::new())
            }
            LinksOp::ConnectDead => (raise_error(b"badarg"), Vec::new()),
            LinksOp::AbortConnect(attempt) => (self.abort_connect(attempt), Vec::new()),
            _ => self.step(op),
        };
        messages.sort();
        let answer = self
            .processes
            .iter_mut()
            .flatten()
            .find_map(|process| process.answer.take());
        let slots = self
            .processes
            .iter()
            .map(|process| {
                process.as_ref().map(|process| SlotState {
                    links: process.active_links(),
                    monitored_by: process.sorted_monitored_by(),
                    remote_monitored_by: Self::remote_monitor_bounds(
                        self.connection_state,
                        self.connection,
                        process,
                    ),
                    aliases: process.aliases.len() as u8,
                })
            })
            .collect();
        let step = Step {
            result,
            messages,
            answer,
            packet: sent,
            slots,
            net_kernel_monitors: (self.connection_state == Connection::Pending) as u8,
        };
        (step, encoded)
    }
}

fn read_links(next: &mut impl FnMut() -> u8) -> Vec<u8> {
    let mask = next();
    (0..=LINKS_OLD_SLOT)
        .filter(|slot| mask & (1 << slot) != 0)
        .collect()
}

fn read_monitored_by(next: &mut impl FnMut() -> u8) -> (Vec<u8>, u8) {
    let mut slots: Vec<u8> = (0..next()).map(|_| next()).collect();
    slots.sort();
    let remote_count = next();
    (slots, remote_count)
}

fn read_info(next: &mut impl FnMut() -> u8) -> Info {
    match next() {
        0 => Info::Links(read_links(next)),
        1 => {
            let (slots, remote_count) = read_monitored_by(next);
            Info::MonitoredBy(slots, (remote_count, remote_count))
        }
        2 => Info::TrapExit(next() != 0),
        3 => Info::MessageQueueLen(next()),
        _ => Info::RegisteredName(next()),
    }
}

fn read_step(bytes: &mut &[u8]) -> Step {
    let (&tag, rest) = bytes.split_first().expect("truncated shim output");
    *bytes = rest;
    let result = match tag {
        0 => OpResult::False,
        1 => OpResult::True,
        2 => {
            let (class, used1) =
                atomvm_ephyra::parse_compare_desc_prefix(bytes).expect("exception class");
            *bytes = &bytes[used1..];
            let (reason, used2) =
                atomvm_ephyra::parse_compare_desc_prefix(bytes).expect("exception reason");
            *bytes = &bytes[used2..];
            let (atomvm_ephyra::CompareTerm::Atom(class), atomvm_ephyra::CompareTerm::Atom(reason)) =
                (class, reason)
            else {
                panic!("expected atom exception class/reason");
            };
            OpResult::Raise { class, reason }
        }
        3 => OpResult::NotApplicable,
        4 => OpResult::Waiting,
        5 => OpResult::Trapped,
        other => panic!("unexpected links result byte {other}"),
    };
    let mut next = || {
        let (&b, rest) = bytes.split_first().expect("truncated shim output");
        *bytes = rest;
        b
    };
    let mut messages: Vec<Message> = (0..next())
        .map(|_| match [next(), next(), next(), next()] {
            [1, from, reason, _] => Message::Exit { from, reason },
            [2, reference, object, reason] => Message::Down {
                reference,
                object: object & 127,
                by_name: object & 128 != 0,
                reason,
            },
            [_, payload, ..] => Message::Payload(payload),
        })
        .collect();
    messages.sort();
    let answer = match next() {
        0 => None,
        1 => Some(Answer::Undefined),
        2 => Some(Answer::Item(read_info(&mut next))),
        _ => Some(Answer::List(
            (0..next()).map(|_| read_info(&mut next)).collect(),
        )),
    };
    let packet = match next() {
        0 => None,
        kind => Some(Packet {
            kind,
            from: next(),
            arg: next(),
        }),
    };
    let slots = (0..LINKS_SLOTS)
        .map(|_| {
            if next() == 0 {
                return None;
            }
            let links = read_links(&mut next);
            let (monitored_by, remote_monitored_by) = read_monitored_by(&mut next);
            Some(SlotState {
                links,
                monitored_by,
                remote_monitored_by: (remote_monitored_by, remote_monitored_by),
                aliases: next(),
            })
        })
        .collect();
    Step {
        result,
        messages,
        answer,
        packet,
        slots,
        net_kernel_monitors: next(),
    }
}

fn info_matches(actual: &Info, expected: &Info) -> bool {
    match (actual, expected) {
        (Info::MonitoredBy(a_slots, (a, _)), Info::MonitoredBy(e_slots, (e_min, e_max))) => {
            a_slots == e_slots && e_min <= a && a <= e_max
        }
        _ => actual == expected,
    }
}

fn answer_matches(actual: &Option<Answer>, expected: &Option<Answer>) -> bool {
    match (actual, expected) {
        (None, None) | (Some(Answer::Undefined), Some(Answer::Undefined)) => true,
        (Some(Answer::Item(a)), Some(Answer::Item(e))) => info_matches(a, e),
        (Some(Answer::List(a)), Some(Answer::List(e))) => {
            a.len() == e.len() && a.iter().zip(e).all(|(ai, ei)| info_matches(ai, ei))
        }
        _ => false,
    }
}

fn slot_matches(actual: &Option<SlotState>, expected: &Option<SlotState>) -> bool {
    match (actual, expected) {
        (None, None) => true,
        (Some(a), Some(e)) => {
            let (act, _) = a.remote_monitored_by;
            let (e_min, e_max) = e.remote_monitored_by;
            a.links == e.links
                && a.monitored_by == e.monitored_by
                && e_min <= act
                && act <= e_max
                && a.aliases == e.aliases
        }
        _ => false,
    }
}

fn assert_step_matches(actual: &Step, expected: &Step, op_index: usize, op: LinksOp, case: &LinksCase) {
    let ok = actual.result == expected.result
        && actual.messages == expected.messages
        && answer_matches(&actual.answer, &expected.answer)
        && actual.packet == expected.packet
        && actual.slots.len() == expected.slots.len()
        && actual
            .slots
            .iter()
            .zip(&expected.slots)
            .all(|(a, e)| slot_matches(a, e))
        && actual.net_kernel_monitors == expected.net_kernel_monitors;
    assert!(
        ok,
        "step mismatch after op {op_index} {op:?} of case={case:?}\n  left: {actual:?}\n right: {expected:?}"
    );
}

fn check(case: &LinksCase) {
    let mut model = Model::new();
    let steps: Vec<_> = case.ops.iter().map(|op| model.expected(*op)).collect();
    let ops: Vec<u8> = steps.iter().flat_map(|(_, encoded)| *encoded).collect();
    let mut out = vec![0u8; 1 << 17];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_links_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "links shim failed for case={case:?}");
    let mut bytes = &out[..out_len];
    for (i, (op, (expected, _))) in case.ops.iter().zip(steps).enumerate() {
        let actual = read_step(&mut bytes);
        assert_step_matches(&actual, &expected, i, *op, case);
    }
    assert!(bytes.is_empty(), "trailing bytes in shim output");
}

#[ephyra::test(gen = links_cases())]
fn links_monitors_and_aliases_match_model(case: LinksCase) {
    check(&case);
}

fn check_ops(ops: &[LinksOp]) {
    check(&LinksCase { ops: ops.to_vec() });
}

#[test]
fn link_again_before_unlink_is_acknowledged() {
    use LinksOp::*;
    check_ops(&[
        Link(0, 1),
        Unlink(0, 1),
        Link(0, 1),
        Process(1),
        Process(0),
        Exit(1, 1),
        Process(0),
    ]);
}

#[test]
fn link_again_after_both_processes_unlinked() {
    use LinksOp::*;
    check_ops(&[
        Link(0, 1),
        Process(1),
        Unlink(0, 1),
        Unlink(1, 0),
        Process(0),
        Process(1),
        Process(0),
        Link(0, 1),
        Process(1),
    ]);
}

#[test]
fn unlink_from_dead_process_ignores_its_exit_signal() {
    use LinksOp::*;
    check_ops(&[Link(0, 1), Process(1), Exit(1, 1), Unlink(0, 1), Process(0)]);
}

#[test]
fn first_exit_signal_determines_the_reason() {
    use LinksOp::*;
    check_ops(&[
        Link(2, 0),
        Link(2, 1),
        Process(0),
        Process(1),
        Monitor {
            slot: 3,
            target: 2,
            alias: MonitorAliasMode::None,
            by_name: false,
        },
        Process(2),
        Exit(0, 1),
        Exit(1, 2),
        Process(2),
        Receive(3),
    ]);
}

#[test]
fn demonitor_info_is_true_when_down_was_not_delivered() {
    use LinksOp::*;
    check_ops(&[
        Monitor {
            slot: 0,
            target: 1,
            alias: MonitorAliasMode::None,
            by_name: false,
        },
        Exit(1, 1),
        Demonitor {
            slot: 0,
            reference: 0,
            info: true,
            flush: false,
        },
        Receive(0),
    ]);
}

#[test]
fn message_queue_len_excludes_messages_to_inactive_aliases() {
    use LinksOp::*;
    let send = |payload| SendAlias {
        slot: 0,
        reference: 0,
        payload,
    };
    check_ops(&[
        Alias {
            slot: 0,
            reply: true,
        },
        send(1),
        send(2),
        Info(0, 0, InfoQuery::Item(InfoItem::MessageQueueLen)),
        Receive(0),
    ]);
}

#[test]
fn registered_name_is_empty_when_unregistered() {
    use LinksOp::*;
    check_ops(&[
        Unregister(1),
        Unregister(1),
        Info(0, 1, InfoQuery::Item(InfoItem::RegisteredName)),
        Process(1),
        Process(0),
        Info(0, 1, InfoQuery::List(InfoItem::RegisteredName)),
        Process(1),
        Process(0),
    ]);
}

#[test]
fn process_info_is_undefined_after_an_exit_signal() {
    use LinksOp::*;
    check_ops(&[
        Link(0, 1),
        Process(1),
        Exit(0, 1),
        Info(2, 1, InfoQuery::Item(InfoItem::Links)),
        Process(1),
        Process(2),
    ]);
}

#[test]
fn link_from_other_node_to_dead_process_is_answered() {
    use LinksOp::*;
    check_ops(&[Exit(0, 1), RemoteLink(4, 0), FromRemote, ToRemote(4)]);
}

#[test]
fn failed_link_to_other_node_is_not_kept() {
    check_ops(&[LinksOp::Link(0, LINKS_OLD_SLOT)]);
}

#[test]
fn pending_remote_unlink_is_acknowledged_at_exit() {
    use LinksOp::*;
    check_ops(&[
        RemoteLink(4, 0),
        FromRemote,
        Process(0),
        RemoteUnlink(4, 0),
        FromRemote,
        Exit(0, 1),
        ToRemote(4),
        ToRemote(4),
    ]);
}

#[test]
fn lost_connection_sends_noconnection_to_linked_processes() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        Link(0, 4),
        Link(0, 5),
        Link(1, 4),
        RemoteLink(5, 2),
        FromRemote,
        Disconnect,
        Receive(0),
        Process(1),
        Process(2),
        Process(3),
    ]);
}

#[test]
fn lost_connection_without_handle_sends_noconnection() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        Link(0, 4),
        RemoteLink(5, 1),
        FromRemote,
        DisconnectReleased,
        Receive(0),
        Process(1),
    ]);
}

#[test]
fn lost_connection_does_not_break_links_of_the_next_one() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        Link(0, 4),
        Unlink(0, 4),
        Disconnect,
        Connect,
        Link(0, 4),
        ToRemote(4),
        Receive(0),
        Exit(0, 1),
        ToRemote(4),
    ]);
}

#[test]
fn unlink_is_not_sent_on_another_connection() {
    use LinksOp::*;
    check_ops(&[
        Link(0, 4),
        Disconnect,
        Connect,
        RemoteLink(4, 0),
        FromRemote,
        Unlink(0, 4),
        ToRemote(4),
        Process(0),
        Exit(0, 1),
        ToRemote(4),
    ]);
}

#[test]
fn unlink_is_not_acknowledged_on_connection_for_previous_instance() {
    use LinksOp::*;
    check_ops(&[
        RemoteLink(5, 1),
        RemoteUnlink(5, 1),
        FromRemote,
        FromRemote,
        Disconnect,
        SendRemote(0, LINKS_OLD_SLOT, 5),
        Process(1),
        Connect,
        ToRemote(5),
    ]);
}

#[test]
fn exit_after_reconnection_is_sent_to_processes_that_linked_again() {
    use LinksOp::*;
    check_ops(&[
        Link(0, 4),
        Disconnect,
        Connect,
        RemoteLink(4, 0),
        FromRemote,
        Exit(0, 1),
        ToRemote(4),
    ]);
}

#[test]
fn failed_connection_sends_noconnection_to_linked_processes() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        TrapExit(0, true),
        Link(0, 4),
        Link(0, 5),
        Link(1, 4),
        Link(2, 5),
        Unlink(2, 5),
        AbortConnect(0),
        Receive(0),
        Process(1),
        Process(2),
        Link(2, 5),
        Connect,
        ToRemote(5),
    ]);
}

#[test]
fn signals_wait_for_the_connection() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        SendRemote(0, 4, 1),
        SendRemote(0, 4, 2),
        Link(0, 4),
        Link(1, 5),
        Exit(1, 1),
        Connect,
        AbortConnect(0),
        ToRemote(4),
        ToRemote(4),
        ToRemote(4),
        ToRemote(5),
        ToRemote(5),
        Process(0),
    ]);
}

#[test]
fn link_to_previous_instance_while_connecting_is_answered() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        TrapExit(0, true),
        Link(0, LINKS_OLD_SLOT),
        Connect,
        ToRemote(LINKS_OLD_SLOT),
        FromRemote,
        Receive(0),
    ]);
}

#[test]
fn late_abort_does_not_affect_the_next_attempt() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        Link(0, 4),
        AbortConnect(0),
        Link(1, 4),
        AbortConnect(1),
        Process(1),
        Connect,
        ToRemote(4),
    ]);
}

#[test]
fn net_kernel_exit_fails_the_attempt() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        Link(0, 4),
        NetKernel(false),
        Process(0),
        Link(1, 4),
        NetKernel(true),
        Link(1, 4),
        Connect,
        NetKernel(false),
        ToRemote(4),
        Process(1),
    ]);
}

#[test]
fn connection_with_dead_process_is_still_pending() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        ConnectDead,
        Link(0, 4),
        ConnectDead,
        AbortConnect(0),
        Process(0),
    ]);
}

#[test]
fn link_from_other_node_to_previous_instance_is_answered() {
    use LinksOp::*;
    check_ops(&[RemoteLink(4, LINKS_OLD_LOCAL_SLOT), FromRemote, ToRemote(4)]);
}

#[test]
fn unlink_and_exit_for_previous_instance_are_ignored() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        RemoteLink(4, 0),
        FromRemote,
        RemoteLink(4, LINKS_OLD_LOCAL_SLOT),
        RemoteUnlink(4, LINKS_OLD_LOCAL_SLOT),
        RemoteLink(5, LINKS_OLD_LOCAL_SLOT),
        RemoteExit(5, 1),
        FromRemote,
        FromRemote,
        FromRemote,
        FromRemote,
        Receive(0),
        ToRemote(4),
        ToRemote(5),
    ]);
}

#[test]
fn message_to_previous_instance_is_dropped() {
    use LinksOp::*;
    check_ops(&[
        RemoteSend(4, LINKS_OLD_LOCAL_SLOT, 1),
        RemoteSend(4, 0, 2),
        FromRemote,
        FromRemote,
        Receive(0),
    ]);
}

#[test]
fn monitor_of_previous_instance_is_answered() {
    use LinksOp::*;
    check_ops(&[
        remote_monitor(LINKS_OLD_LOCAL_SLOT, false),
        FromRemote,
        ToRemoteDown(0),
    ]);
}

fn remote_monitor(target: u8, by_name: bool) -> LinksOp {
    LinksOp::RemoteMonitor {
        slot: 4,
        target,
        by_name,
    }
}

#[test]
fn monitor_of_unregistered_name_is_answered() {
    use LinksOp::*;
    check_ops(&[
        remote_monitor(LINKS_OLD_LOCAL_SLOT, true),
        FromRemote,
        ToRemoteDown(0),
        // The name of a process that terminated
        Exit(0, 1),
        remote_monitor(0, true),
        FromRemote,
        ToRemoteDown(1),
    ]);
}

#[test]
fn remote_demonitor_respects_queued_process_info() {
    use LinksOp::*;
    let query = Info(2, 0, InfoQuery::Item(InfoItem::MonitoredBy));
    for installed in [false, true] {
        let mut ops = vec![remote_monitor(0, true), FromRemote];
        if installed {
            ops.push(Process(0));
        }
        ops.extend([
            RemoteDemonitor(0),
            query,
            FromRemote,
            Process(0),
            Process(2),
            query,
            Process(0),
            Process(2),
        ]);
        check_ops(&ops);
    }
}

#[test]
fn monitors_of_other_node_get_the_exit_reason() {
    use LinksOp::*;
    check_ops(&[
        remote_monitor(0, false),
        remote_monitor(0, true),
        remote_monitor(0, true),
        RemoteDemonitor(2),
        FromRemote,
        FromRemote,
        FromRemote,
        FromRemote,
        Exit(0, 2),
        ToRemoteDown(0),
        ToRemoteDown(1),
        ToRemoteDown(2),
    ]);
}

#[test]
fn exit_from_other_node_terminates_the_process() {
    use LinksOp::*;
    check_ops(&[
        RemoteLink(5, 0),
        remote_monitor(0, false),
        RemoteExit2(4, 0, NORMAL),
        // The first one determines the reason
        RemoteExit2(4, 0, 1),
        RemoteExit2(4, 0, LINKS_KILL),
        FromRemote,
        FromRemote,
        FromRemote,
        Process(0),
        FromRemote,
        FromRemote,
        Process(0),
        ToRemote(5),
        ToRemoteDown(0),
        // It is dead, as is the process of the previous instance
        RemoteExit2(4, 0, 1),
        RemoteExit2(4, LINKS_OLD_LOCAL_SLOT, 1),
        FromRemote,
        FromRemote,
    ]);
}

#[test]
fn exit_from_other_node_is_a_message_when_trapping_exits() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        TrapExit(1, true),
        Link(1, 0),
        RemoteExit2(4, 0, NORMAL),
        RemoteExit2(4, 0, 1),
        FromRemote,
        FromRemote,
        Receive(0),
        RemoteExit2(4, 0, LINKS_KILL),
        FromRemote,
        Process(0),
        // The reason is killed for linked processes
        Receive(1),
    ]);
}

#[test]
fn exit2_local_delivers_exit_and_kills() {
    use LinksOp::*;
    check_ops(&[
        // normal to a non-trapping process has no effect
        Exit2(0, 1, NORMAL),
        Exit2(0, 1, 1),
        Process(1),
        // a dead target succeeds
        Exit2(0, 1, 1),
        // a trapping target gets EXIT messages, normal included
        TrapExit(2, true),
        Exit2(0, 2, NORMAL),
        Receive(2),
        Exit2(0, 2, 1),
        Receive(2),
        // kill ignores trap_exit
        Exit2(0, 2, LINKS_KILL),
        Process(2),
    ]);
}

#[test]
fn exit2_local_self_waits_then_exits() {
    use LinksOp::*;
    check_ops(&[
        Exit2(0, 0, 1),
        Exit2(0, 1, 1),
        Process(0),
    ]);
    check_ops(&[
        Exit2(1, 1, NORMAL),
        Process(1),
    ]);
    check_ops(&[
        TrapExit(2, true),
        Exit2(2, 2, 1),
        Receive(2),
    ]);
    check_ops(&[
        Exit2(3, 3, LINKS_KILL),
        Process(3),
    ]);
}

#[test]
fn exit2_local_invalid_target_raises() {
    check_ops(&[LinksOp::Exit2Invalid(0)]);
}

#[test]
fn exit_is_sent_to_the_other_node() {
    use LinksOp::*;
    check_ops(&[
        Exit2Remote(0, 4, NORMAL),
        Exit2Remote(0, 5, 1),
        // Only the node of the process replaces it with killed
        Exit2Remote(1, 4, LINKS_KILL),
        Exit2Remote(0, LINKS_OLD_SLOT, 1),
        ToRemote(4),
        ToRemote(4),
        ToRemote(5),
        ToRemote(LINKS_OLD_SLOT),
    ]);
}

#[test]
fn exit_waits_for_the_connection() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        Exit2Remote(0, 4, 1),
        Exit2Remote(0, LINKS_OLD_SLOT, 2),
        SendRemote(0, 4, 3),
        Connect,
        ToRemote(4),
        ToRemote(4),
        ToRemote(LINKS_OLD_SLOT),
        // The next attempt fails
        Disconnect,
        Exit2Remote(0, 4, 1),
        AbortConnect(0),
        Process(0),
        Connect,
        ToRemote(4),
    ]);
}

#[test]
fn exit_without_net_kernel_has_no_effect() {
    use LinksOp::*;
    check_ops(&[
        Disconnect,
        NetKernel(false),
        Exit2Remote(0, 4, 1),
        NetKernel(true),
        Connect,
        ToRemote(4),
    ]);
}

#[test]
fn exit_with_process_of_previous_instance_has_no_effect() {
    use LinksOp::*;
    check_ops(&[
        Exit2Remote(1, LINKS_OLD_LOCAL_SLOT, LINKS_KILL),
        Process(0),
        Disconnect,
        // Does not connect either
        Exit2Remote(1, LINKS_OLD_LOCAL_SLOT, LINKS_KILL),
        Process(0),
    ]);
}

#[test]
fn kill_as_exit_reason_of_a_linked_process_can_be_trapped() {
    use LinksOp::*;
    check_ops(&[
        TrapExit(0, true),
        RemoteLink(4, 0),
        RemoteLink(4, 1),
        RemoteExit(4, LINKS_KILL),
        FromRemote,
        FromRemote,
        FromRemote,
        FromRemote,
        Receive(0),
        Process(1),
    ]);
}
