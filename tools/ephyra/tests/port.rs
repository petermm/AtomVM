//! Properties for the echo and console port drivers in `src/libAtomVM/nifs.c`.
//!
//! Ports are opened through `erlang:open_port/2`, messages are delivered like
//! `Port ! Message`, and the native handlers run when a case says so. Replies
//! are taken from the caller's mailbox and compared with a model of the two
//! drivers.

use atomvm_ephyra::{
    encode_port_ops, ffi, parse_compare_desc_prefix, port_cases, CompareTerm, PortCase, PortKind,
    PortMessage, PortOp, PORT_SLOTS,
};

#[derive(Debug, PartialEq, Eq)]
enum Output {
    Opened(u32),
    Sent,
    Ran {
        terminate: bool,
        messages: Vec<CompareTerm>,
    },
}

fn read_u8(bytes: &[u8], pos: &mut usize) -> u8 {
    let value = bytes[*pos];
    *pos += 1;
    value
}

fn read_u64(bytes: &[u8], pos: &mut usize) -> u64 {
    let value = u64::from_le_bytes(bytes[*pos..*pos + 8].try_into().unwrap());
    *pos += 8;
    value
}

fn read_desc(bytes: &[u8], pos: &mut usize) -> CompareTerm {
    let (term, used) = parse_compare_desc_prefix(&bytes[*pos..]).expect("valid term descriptor");
    *pos += used;
    term
}

fn run_ops(case: &PortCase) -> Vec<Output> {
    let ops = encode_port_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_port_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "port shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            PortOp::Open { .. } => {
                assert_eq!(read_u8(&out, &mut pos), 0, "open must succeed for case={case:?}");
                Output::Opened(read_u64(&out, &mut pos) as u32)
            }
            PortOp::Send { .. } => Output::Sent,
            PortOp::Run { .. } => {
                let terminate = read_u8(&out, &mut pos) != 0;
                let count = read_u8(&out, &mut pos) as usize;
                let messages = (0..count).map(|_| read_desc(&out, &mut pos)).collect();
                Output::Ran {
                    terminate,
                    messages,
                }
            }
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in port shim output");
    results
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

fn reply(port_id: u32, message: PortMessage) -> (Vec<CompareTerm>, bool) {
    let ref_term = |v: u8| CompareTerm::Ref(100 + v as u64);
    let ok = || atom("ok");
    let badarg = || tuple(vec![atom("error"), atom("badarg")]);
    match message {
        PortMessage::Echo(v) => (vec![CompareTerm::Int(v as i64)], false),
        PortMessage::Close => (
            vec![tuple(vec![CompareTerm::Port(port_id), atom("closed")])],
            true,
        ),
        PortMessage::PutChars(v) => (
            vec![tuple(vec![atom("io_reply"), ref_term(v), ok()])],
            false,
        ),
        PortMessage::GenFlush(v) | PortMessage::GenPuts(v) => {
            (vec![tuple(vec![ref_term(v), ok()])], false)
        }
        PortMessage::GenPutsInvalid(v)
        | PortMessage::GenBadPut(v)
        | PortMessage::GenBadRequest(v)
        | PortMessage::GenBadRequestTuple(v) => {
            (vec![tuple(vec![ref_term(v), badarg()])], false)
        }
        PortMessage::PutCharsInvalid(_)
        | PortMessage::PutCharsBadArity(_)
        | PortMessage::IoBadRequest(_)
        | PortMessage::IoBadOuter(_)
        | PortMessage::GenBadFrom(_)
        | PortMessage::GenBadType(_)
        | PortMessage::GenBadPid(_)
        | PortMessage::GenBadRef(_)
        | PortMessage::Bare
        | PortMessage::Other(_) => (Vec::new(), false),
    }
}

struct Port {
    id: u32,
    kind: PortKind,
    inbox: Vec<PortMessage>,
}

struct Model {
    ports: Vec<Option<Port>>,
    next_id: u32,
}

impl Model {
    fn new() -> Self {
        Model {
            ports: (0..PORT_SLOTS).map(|_| None).collect(),
            next_id: 2,
        }
    }

    fn expected(&mut self, op: PortOp) -> Option<Output> {
        match op {
            PortOp::Open { slot, kind } => {
                if slot >= PORT_SLOTS || self.ports[slot as usize].is_some() {
                    return None;
                }
                let id = self.next_id;
                self.next_id += 1;
                self.ports[slot as usize] = Some(Port {
                    id,
                    kind,
                    inbox: Vec::new(),
                });
                Some(Output::Opened(id))
            }
            PortOp::Send { slot, message } => {
                if slot >= PORT_SLOTS || !message.fits(kind_of(&self.ports[slot as usize])?) {
                    return None;
                }
                self.ports[slot as usize]
                    .as_mut()?
                    .inbox
                    .push(message);
                Some(Output::Sent)
            }
            PortOp::Run { slot } => {
                if slot >= PORT_SLOTS {
                    return None;
                }
                let (id, kind, inbox) = {
                    let port = self.ports[slot as usize].as_mut()?;
                    (port.id, port.kind, std::mem::take(&mut port.inbox))
                };
                let mut messages = Vec::new();
                let mut terminate = false;
                match kind {
                    PortKind::Echo => {
                        let mut inbox = inbox.into_iter();
                        let first = inbox.next()?;
                        let (replies, closed) = reply(id, first);
                        messages.extend(replies);
                        if closed {
                            terminate = true;
                            self.ports[slot as usize] = None;
                        } else {
                            self.ports[slot as usize]
                                .as_mut()
                                .expect("echo port is alive")
                                .inbox = inbox.collect();
                        }
                    }
                    PortKind::Console => {
                        for message in inbox {
                            let (replies, closed) = reply(id, message);
                            messages.extend(replies);
                            if closed {
                                terminate = true;
                                self.ports[slot as usize] = None;
                                break;
                            }
                        }
                    }
                }
                Some(Output::Ran {
                    terminate,
                    messages,
                })
            }
        }
    }
}

fn kind_of(port: &Option<Port>) -> Option<PortKind> {
    port.as_ref().map(|port| port.kind)
}

fn check(case: &PortCase) {
    let mut model = Model::new();
    let expected: Vec<Output> = case
        .ops
        .iter()
        .map(|op| model.expected(*op).expect("valid port op"))
        .collect();
    let actual = run_ops(case);
    assert_eq!(actual, expected, "case={case:?}");
}

fn check_ops(ops: &[PortOp]) {
    check(&PortCase { ops: ops.to_vec() });
}

#[ephyra::test(gen = port_cases())]
fn port_drivers_match_model(case: PortCase) {
    check(&case);
}

#[test]
fn port_helpers_build_tuples_and_deliver_messages() {
    assert!(unsafe { ffi::avm_shim_port_helpers_run() });
}

#[test]
fn console_driver_writes_expected_bytes_to_stdout() {
    let mut out = vec![0u8; 256];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_port_console_capture_run(out.as_mut_ptr(), out.len(), &mut out_len)
    };
    assert!(ok, "console capture shim failed");
    assert_eq!(&out[..out_len], b"hello world");
}

#[test]
fn echo_round_trip_and_close() {
    use PortOp::*;
    check_ops(&[
        Open {
            slot: 0,
            kind: PortKind::Echo,
        },
        Send {
            slot: 0,
            message: PortMessage::Echo(7),
        },
        Run { slot: 0 },
        Send {
            slot: 0,
            message: PortMessage::Echo(0),
        },
        Send {
            slot: 0,
            message: PortMessage::Echo(9),
        },
        Run { slot: 0 },
        Run { slot: 0 },
        Send {
            slot: 0,
            message: PortMessage::Close,
        },
        Run { slot: 0 },
    ]);
}

#[test]
fn console_message_kinds() {
    use PortMessage::*;
    use PortOp::*;
    check_ops(&[
        Open {
            slot: 0,
            kind: PortKind::Console,
        },
        Run { slot: 0 },
        Send {
            slot: 0,
            message: PutChars(1),
        },
        Send {
            slot: 0,
            message: GenFlush(2),
        },
        Send {
            slot: 0,
            message: GenPuts(3),
        },
        Send {
            slot: 0,
            message: GenPutsInvalid(4),
        },
        Send {
            slot: 0,
            message: GenBadPut(5),
        },
        Send {
            slot: 0,
            message: GenBadRequest(6),
        },
        Send {
            slot: 0,
            message: GenBadRequestTuple(7),
        },
        Send {
            slot: 0,
            message: PutCharsInvalid(8),
        },
        Send {
            slot: 0,
            message: PutCharsBadArity(9),
        },
        Send {
            slot: 0,
            message: IoBadRequest(0),
        },
        Send {
            slot: 0,
            message: IoBadOuter(1),
        },
        Send {
            slot: 0,
            message: Bare,
        },
        Send {
            slot: 0,
            message: Other(2),
        },
        Send {
            slot: 0,
            message: GenBadFrom(3),
        },
        Send {
            slot: 0,
            message: GenBadType(4),
        },
        Send {
            slot: 0,
            message: GenBadPid(5),
        },
        Send {
            slot: 0,
            message: GenBadRef(6),
        },
        Run { slot: 0 },
        Send {
            slot: 0,
            message: Close,
        },
        Send {
            slot: 0,
            message: PutChars(5),
        },
        Run { slot: 0 },
    ]);
}

#[test]
fn reopen_slot_after_close() {
    use PortMessage::*;
    use PortOp::*;
    check_ops(&[
        Open {
            slot: 0,
            kind: PortKind::Echo,
        },
        Send {
            slot: 0,
            message: Close,
        },
        Run { slot: 0 },
        Open {
            slot: 0,
            kind: PortKind::Console,
        },
        Run { slot: 0 },
        Open {
            slot: 1,
            kind: PortKind::Echo,
        },
        Send {
            slot: 1,
            message: Echo(3),
        },
        Run { slot: 1 },
    ]);
}

fn normalize_ext_sentinels(term: CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Tuple(items) => {
            if items.len() == 5 && items[0] == atom("ext_pid") {
                return CompareTerm::ExternalPid;
            }
            if items.len() >= 4 && items[0] == atom("ext_ref") {
                return CompareTerm::ExternalRef;
            }
            CompareTerm::Tuple(items.into_iter().map(normalize_ext_sentinels).collect())
        }
        CompareTerm::List(items, tail) => CompareTerm::List(
            items.into_iter().map(normalize_ext_sentinels).collect(),
            Box::new(normalize_ext_sentinels(*tail)),
        ),
        CompareTerm::Map(entries) => CompareTerm::Map(
            entries
                .into_iter()
                .map(|(k, v)| (normalize_ext_sentinels(k), normalize_ext_sentinels(v)))
                .collect(),
        ),
        other => other,
    }
}

#[ephyra::test(gen = atomvm_ephyra::port_gen_message_cases())]
fn port_parse_gen_message_matches_model(term: CompareTerm) {
    let desc = atomvm_ephyra::encode_compare_desc(&term);
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    assert!(unsafe {
        ffi::avm_shim_port_parse_gen_message(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    });
    let expected = match &term {
        CompareTerm::Tuple(items) if items.len() == 3 && items[0] == atom("$call") => {
            match &items[1] {
                CompareTerm::Tuple(from)
                    if from.len() == 2
                        && matches!(from[0], CompareTerm::Pid(_) | CompareTerm::ExternalPid)
                        && matches!(from[1], CompareTerm::Ref(_) | CompareTerm::ExternalRef) =>
                {
                    Some((&from[0], &from[1], &items[2]))
                }
                _ => None,
            }
        }
        _ => None,
    };
    let res = out[0];
    if let Some((ep, er, ereq)) = expected {
        assert_eq!(res, 0, "expected GenCallMessage(0) for {term:?}");
        let mut pos = 1usize;
        let pid = normalize_ext_sentinels(read_desc(&out[..out_len], &mut pos));
        let rf = normalize_ext_sentinels(read_desc(&out[..out_len], &mut pos));
        let req = normalize_ext_sentinels(read_desc(&out[..out_len], &mut pos));
        assert_eq!(pos, out_len);
        assert_eq!(&pid, ep, "term={term:?}");
        assert_eq!(&rf, er, "term={term:?}");
        assert_eq!(&req, ereq, "term={term:?}");
    } else {
        assert_eq!(res, 1, "expected GenMessageParseError(1) for {term:?}");
        assert_eq!(out_len, 1);
    }
}

#[test]
fn port_open_and_drivers_oom_sweep() {
    assert!(unsafe { ffi::avm_shim_port_oom_sweep_run() });
}
