//! Properties for the mailbox in `src/libAtomVM/mailbox.c`.
//!
//! Sends land on a LIFO outer list; processing moves normal messages (oldest
//! first) onto the inner FIFO list behind a receive cursor and detaches
//! signals in received order. Signals can be inspected, requeued behind newer
//! outer messages, disposed through the heap or swept immediately. Refc
//! binary ownership is checked against the global refc binary list on
//! disposal, GC and mailbox destruction.

use atomvm_ephyra::{
    compare_term_refc_bytes, compare_term_refc_count, compare_term_values,
    encode_mailbox_ops, ffi, mailbox_cases, parse_compare_desc_prefix, CompareTerm, MailboxCase,
    MailboxOp, MailboxSignal,
};
use std::cmp::Ordering;

#[derive(Debug, PartialEq)]
enum MailboxResult {
    /// (has, term) for peek/first; term is Nil when has is false.
    Peeked(bool, CompareTerm),
    Byte(u8),
    Count(u64),
    Unit,
    Pending(Vec<MailboxSignal>),
    Refc(u64, u64, u64),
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

fn decode_pending(bytes: &[u8], pos: &mut usize) -> Vec<MailboxSignal> {
    let count = read_u64(bytes, pos) as usize;
    let mut signals = Vec::with_capacity(count);
    for _ in 0..count {
        let msg_type = read_u8(bytes, pos);
        let signal = match msg_type {
            1 | 4 | 8 | 12 | 13 | 14 | 16 | 18 => MailboxSignal::Term {
                msg_type,
                term: read_desc(bytes, pos),
            },
            5 => MailboxSignal::Immediate {
                msg_type,
                immediate: read_desc(bytes, pos),
            },
            6 | 7 | 15 => MailboxSignal::Ref {
                msg_type,
                ref_ticks: read_u64(bytes, pos),
            },
            10 | 11 => MailboxSignal::ImmediateRef {
                msg_type,
                immediate: read_desc(bytes, pos),
                ref_ticks: read_u64(bytes, pos),
            },
            9 => MailboxSignal::Monitor { msg_type },
            2 | 17 => MailboxSignal::Empty { msg_type },
            3 => {
                let sender_pid = read_u64(bytes, pos) as i64 as i32;
                let mode = read_u8(bytes, pos);
                let atom_count = read_u64(bytes, pos) as usize;
                let atoms = (0..atom_count)
                    .map(|_| read_desc(bytes, pos))
                    .collect();
                MailboxSignal::ProcessInfo {
                    sender_pid,
                    mode,
                    atoms,
                }
            }
            other => panic!("unexpected pending signal type {other}"),
        };
        signals.push(signal);
    }
    signals
}

fn run_ops(case: &MailboxCase) -> Vec<MailboxResult> {
    let ops = encode_mailbox_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_mailbox_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "mailbox shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            MailboxOp::Process | MailboxOp::HasNext => {
                MailboxResult::Byte(read_u8(&out, &mut pos))
            }
            MailboxOp::Peek | MailboxOp::First => {
                let has = read_u8(&out, &mut pos) != 0;
                let term = read_desc(&out, &mut pos);
                MailboxResult::Peeked(has, term)
            }
            MailboxOp::Len | MailboxOp::NormalLen => {
                MailboxResult::Count(read_u64(&out, &mut pos))
            }
            MailboxOp::Pending => {
                MailboxResult::Pending(decode_pending(&out, &mut pos))
            }
            MailboxOp::RefcStats => {
                let count = read_u64(&out, &mut pos);
                let refs = read_u64(&out, &mut pos);
                let bytes = read_u64(&out, &mut pos);
                MailboxResult::Refc(count, refs, bytes)
            }
            MailboxOp::Send(_)
            | MailboxOp::SendSignal(_)
            | MailboxOp::Next
            | MailboxOp::Remove
            | MailboxOp::Reset
            | MailboxOp::Requeue
            | MailboxOp::DisposePending
            | MailboxOp::DisposePendingUnsent
            | MailboxOp::DestroyMailbox
            | MailboxOp::Collect => MailboxResult::Unit,
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

fn term_refs(term: &CompareTerm, term_bytes: usize) -> u64 {
    compare_term_refc_count(term, term_bytes)
}

fn term_refc_bytes(term: &CompareTerm, term_bytes: usize) -> u64 {
    compare_term_refc_bytes(term, term_bytes)
}

fn signal_refs(signal: &MailboxSignal, term_bytes: usize) -> u64 {
    match signal {
        MailboxSignal::Term { term, .. } => term_refs(term, term_bytes),
        _ => 0,
    }
}

#[derive(Clone, Debug)]
enum QueuedMessage {
    Normal(CompareTerm),
    Signal(MailboxSignal),
}

impl QueuedMessage {
    fn refs(&self, term_bytes: usize) -> u64 {
        match self {
            QueuedMessage::Normal(term) => term_refs(term, term_bytes),
            QueuedMessage::Signal(signal) => signal_refs(signal, term_bytes),
        }
    }

    fn is_normal_counted(&self) -> bool {
        match self {
            QueuedMessage::Normal(_) => true,
            QueuedMessage::Signal(MailboxSignal::Term { msg_type: 18, .. }) => true,
            _ => false,
        }
    }
}

fn signal_matches(actual: &MailboxSignal, expected: &MailboxSignal) -> bool {
    match (actual, expected) {
        (
            MailboxSignal::Term {
                msg_type: a_type,
                term: a_term,
            },
            MailboxSignal::Term {
                msg_type: b_type,
                term: b_term,
            },
        ) => a_type == b_type && exact_equal(a_term, b_term),
        (
            MailboxSignal::Immediate {
                msg_type: a_type,
                immediate: a_term,
            },
            MailboxSignal::Immediate {
                msg_type: b_type,
                immediate: b_term,
            },
        ) => a_type == b_type && exact_equal(a_term, b_term),
        (
            MailboxSignal::Ref {
                msg_type: a_type,
                ref_ticks: a_ticks,
            },
            MailboxSignal::Ref {
                msg_type: b_type,
                ref_ticks: b_ticks,
            },
        ) => a_type == b_type && a_ticks == b_ticks,
        (
            MailboxSignal::ImmediateRef {
                msg_type: a_type,
                immediate: a_term,
                ref_ticks: a_ticks,
            },
            MailboxSignal::ImmediateRef {
                msg_type: b_type,
                immediate: b_term,
                ref_ticks: b_ticks,
            },
        ) => a_type == b_type && exact_equal(a_term, b_term) && a_ticks == b_ticks,
        (
            MailboxSignal::Monitor { msg_type: a_type },
            MailboxSignal::Monitor { msg_type: b_type },
        ) => a_type == b_type,
        (
            MailboxSignal::Empty { msg_type: a_type },
            MailboxSignal::Empty { msg_type: b_type },
        ) => a_type == b_type,
        (
            MailboxSignal::ProcessInfo {
                sender_pid: a_pid,
                mode: a_mode,
                atoms: a_atoms,
            },
            MailboxSignal::ProcessInfo {
                sender_pid: b_pid,
                mode: b_mode,
                atoms: b_atoms,
            },
        ) => {
            a_pid == b_pid
                && a_mode == b_mode
                && a_atoms.len() == b_atoms.len()
                && a_atoms
                    .iter()
                    .zip(b_atoms.iter())
                    .all(|(a, b)| exact_equal(a, b))
        }
        _ => false,
    }
}

#[ephyra::test(gen = mailbox_cases())]
fn mailbox_matches_model(case: MailboxCase) {
    let results = run_ops(&case);
    let term_bytes = std::mem::size_of::<usize>();
    let mut outer: Vec<QueuedMessage> = Vec::new();
    let mut inner: Vec<CompareTerm> = Vec::new();
    let mut pending: Vec<MailboxSignal> = Vec::new();
    let mut cursor: Option<usize> = None;
    let mut ctx_heap_refs: u64 = 0;
    let mut total_refc_occurrences: u64 = 0;
    let mut total_refc_bytes: u64 = 0;

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            MailboxOp::Send(term) => {
                outer.push(QueuedMessage::Normal(term.clone()));
                total_refc_occurrences += term_refs(term, term_bytes);
                total_refc_bytes += term_refc_bytes(term, term_bytes);
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::SendSignal(signal) => {
                outer.push(QueuedMessage::Signal(signal.clone()));
                if let MailboxSignal::Term { term, .. } = signal {
                    total_refc_occurrences += term_refs(term, term_bytes);
                    total_refc_bytes += term_refc_bytes(term, term_bytes);
                }
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::Process => {
                assert!(
                    pending.is_empty(),
                    "process with detached signals: op={op:?} case={case:?}"
                );
                let mut normals = Vec::new();
                let mut signals = Vec::new();
                for msg in outer.drain(..) {
                    match msg {
                        QueuedMessage::Normal(term) => normals.push(term),
                        QueuedMessage::Signal(signal) => signals.push(signal),
                    }
                }
                pending = signals;
                if !normals.is_empty() {
                    if cursor.is_none() {
                        cursor = Some(inner.len());
                    }
                    inner.extend(normals);
                }
                let expected_byte = u8::from(pending.is_empty());
                assert_eq!(
                    actual,
                    &MailboxResult::Byte(expected_byte),
                    "op={op:?} case={case:?}"
                );
            }
            MailboxOp::Pending => match actual {
                MailboxResult::Pending(actual_signals) => {
                    assert_eq!(
                        actual_signals.len(),
                        pending.len(),
                        "pending count op={op:?} case={case:?}"
                    );
                    for (i, (actual_signal, expected_signal)) in
                        actual_signals.iter().zip(pending.iter()).enumerate()
                    {
                        assert!(
                            signal_matches(actual_signal, expected_signal),
                            "pending[{i}] op={op:?} actual={actual_signal:?} expected={expected_signal:?}"
                        );
                    }
                }
                other => panic!("op={op:?} expected Pending, got {other:?}"),
            },
            MailboxOp::Peek => match cursor {
                Some(i) => assert_peeked(actual, true, &inner[i], op),
                None => assert_peeked(actual, false, &CompareTerm::Nil, op),
            },
            MailboxOp::Next => {
                if let Some(i) = cursor {
                    let next = i + 1;
                    cursor = (next < inner.len()).then_some(next);
                }
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::Remove => {
                if let Some(i) = cursor {
                    let removed = inner.remove(i);
                    ctx_heap_refs += term_refs(&removed, term_bytes);
                    cursor = (!inner.is_empty()).then_some(0);
                }
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::HasNext => {
                assert_eq!(
                    actual,
                    &MailboxResult::Byte(u8::from(cursor.is_some())),
                    "op={op:?} case={case:?}"
                );
            }
            MailboxOp::Len => {
                let expected = (outer.len() + inner.len()) as u64;
                assert_eq!(actual, &MailboxResult::Count(expected), "op={op:?}");
            }
            MailboxOp::NormalLen => {
                let expected = (outer
                    .iter()
                    .filter(|msg| msg.is_normal_counted())
                    .count()
                    + inner.len()) as u64;
                assert_eq!(actual, &MailboxResult::Count(expected), "op={op:?}");
            }
            MailboxOp::Reset => {
                cursor = (!inner.is_empty()).then_some(0);
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::First => {
                cursor = (!inner.is_empty()).then_some(0);
                match cursor {
                    Some(i) => assert_peeked(actual, true, &inner[i], op),
                    None => assert_peeked(actual, false, &CompareTerm::Nil, op),
                }
            }
            MailboxOp::Requeue => {
                if !pending.is_empty() {
                    let mut requeued: Vec<QueuedMessage> = pending
                        .drain(..)
                        .map(QueuedMessage::Signal)
                        .collect();
                    requeued.append(&mut outer);
                    outer = requeued;
                }
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::DisposePending => {
                for signal in pending.drain(..) {
                    if let MailboxSignal::Term { term, .. } = signal {
                        ctx_heap_refs += term_refs(&term, term_bytes);
                    }
                }
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::DisposePendingUnsent => {
                pending.clear();
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::DestroyMailbox => {
                assert!(pending.is_empty(), "destroy with detached signals");
                for msg in outer.drain(..) {
                    ctx_heap_refs += msg.refs(term_bytes);
                }
                for term in inner.drain(..) {
                    ctx_heap_refs += term_refs(&term, term_bytes);
                }
                cursor = None;
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::Collect => {
                ctx_heap_refs = 0;
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::RefcStats => {
                let pending_refs: u64 = pending
                    .iter()
                    .map(|signal| signal_refs(signal, term_bytes))
                    .sum();
                let outer_refs: u64 = outer.iter().map(|msg| msg.refs(term_bytes)).sum();
                let inner_refs: u64 = inner
                    .iter()
                    .map(|term| term_refs(term, term_bytes))
                    .sum();
                let expected = MailboxResult::Refc(
                    total_refc_occurrences,
                    total_refc_occurrences
                        + pending_refs
                        + outer_refs
                        + inner_refs
                        + ctx_heap_refs,
                    total_refc_bytes,
                );
                assert_eq!(actual, &expected, "op={op:?} case={case:?}");
            }
        }
    }
}

fn assert_peeked(actual: &MailboxResult, has: bool, term: &CompareTerm, op: &MailboxOp) {
    match actual {
        MailboxResult::Peeked(actual_has, actual_term) => {
            assert_eq!(*actual_has, has, "op={op:?}");
            assert!(
                exact_equal(actual_term, term),
                "op={op:?} actual={actual_term:?} expected={term:?}"
            );
        }
        other => panic!("op={op:?} expected Peeked, got {other:?}"),
    }
}

#[test]
fn mailbox_fifo_order_and_cursor() {
    let one = CompareTerm::Int(1);
    let two = CompareTerm::Int(2);
    let three = CompareTerm::Int(3);
    let case = MailboxCase {
        ops: vec![
            MailboxOp::Send(one.clone()),
            MailboxOp::Send(two.clone()),
            MailboxOp::Process,
            MailboxOp::Peek,
            MailboxOp::Next,
            MailboxOp::Peek,
            MailboxOp::Send(three.clone()),
            MailboxOp::Process,
            MailboxOp::Peek,
            MailboxOp::Remove,
            MailboxOp::Peek,
            MailboxOp::Reset,
            MailboxOp::First,
            MailboxOp::Len,
            MailboxOp::Remove,
            MailboxOp::Remove,
            MailboxOp::HasNext,
            MailboxOp::Peek,
        ],
    };
    let results = run_ops(&case);
    // FIFO: process restores send order despite the LIFO outer list.
    assert_eq!(results[0], MailboxResult::Unit);
    assert_eq!(results[1], MailboxResult::Unit);
    assert_eq!(results[2], MailboxResult::Byte(1));
    assert_eq!(results[3], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[4], MailboxResult::Unit);
    assert_eq!(results[5], MailboxResult::Peeked(true, two.clone()));
    assert_eq!(results[6], MailboxResult::Unit);
    assert_eq!(results[7], MailboxResult::Byte(1));
    // After processing the third message the cursor stays on two.
    assert_eq!(results[8], MailboxResult::Peeked(true, two.clone()));
    // Remove at cursor resets to the head.
    assert_eq!(results[9], MailboxResult::Unit);
    assert_eq!(results[10], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[11], MailboxResult::Unit);
    assert_eq!(results[12], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[13], MailboxResult::Count(2));
    assert_eq!(results[14], MailboxResult::Unit);
    assert_eq!(results[15], MailboxResult::Unit);
    assert_eq!(results[16], MailboxResult::Byte(0));
    assert_eq!(results[17], MailboxResult::Peeked(false, CompareTerm::Nil));
}

#[test]
fn mailbox_process_appends_when_cursor_exhausted() {
    let case = MailboxCase {
        ops: vec![
            MailboxOp::Send(CompareTerm::Int(1)),
            MailboxOp::Process,
            MailboxOp::Next,
            MailboxOp::HasNext,
            MailboxOp::Send(CompareTerm::Int(2)),
            MailboxOp::Process,
            MailboxOp::Peek,
            MailboxOp::Len,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], MailboxResult::Unit);
    assert_eq!(results[1], MailboxResult::Byte(1));
    assert_eq!(results[2], MailboxResult::Unit);
    assert_eq!(
        results[3],
        MailboxResult::Byte(0),
        "cursor past the only message"
    );
    assert_eq!(results[4], MailboxResult::Unit);
    assert_eq!(results[5], MailboxResult::Byte(1));
    // Processing more mail while exhausted moves the cursor to the new mail.
    assert_eq!(results[6], MailboxResult::Peeked(true, CompareTerm::Int(2)));
    assert_eq!(results[7], MailboxResult::Count(2));
}

#[test]
fn mailbox_detaches_requeues_and_orders_signals() {
    let signal_kill = MailboxSignal::Term {
        msg_type: 1,
        term: CompareTerm::Tuple(vec![CompareTerm::Int(1)]),
    };
    let signal_demonitor = MailboxSignal::Ref {
        msg_type: 15,
        ref_ticks: 7,
    };
    let signal_trap = MailboxSignal::Term {
        msg_type: 4,
        term: CompareTerm::Atom(b"ok".to_vec()),
    };
    let newer_demonitor = MailboxSignal::Ref {
        msg_type: 15,
        ref_ticks: 8,
    };
    let case = MailboxCase {
        ops: vec![
            MailboxOp::SendSignal(signal_kill.clone()),
            MailboxOp::SendSignal(signal_demonitor.clone()),
            MailboxOp::Send(CompareTerm::Int(10)),
            MailboxOp::SendSignal(signal_trap.clone()),
            MailboxOp::Len,
            MailboxOp::NormalLen,
            MailboxOp::Process,
            MailboxOp::Pending,
            MailboxOp::SendSignal(newer_demonitor.clone()),
            MailboxOp::Requeue,
            MailboxOp::Pending,
            MailboxOp::NormalLen,
            MailboxOp::Process,
            MailboxOp::Pending,
            MailboxOp::Len,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], MailboxResult::Unit);
    assert_eq!(results[1], MailboxResult::Unit);
    assert_eq!(results[2], MailboxResult::Unit);
    assert_eq!(results[3], MailboxResult::Unit);
    assert_eq!(results[4], MailboxResult::Count(4));
    assert_eq!(results[5], MailboxResult::Count(1));
    assert_eq!(results[6], MailboxResult::Byte(0));
    // Detached signals stay in received order; re-fetching leaves them pending.
    assert_eq!(
        results[7],
        MailboxResult::Pending(vec![
            signal_kill.clone(),
            signal_demonitor.clone(),
            signal_trap.clone()
        ])
    );
    assert_eq!(results[8], MailboxResult::Unit);
    assert_eq!(results[9], MailboxResult::Unit);
    // Requeue clears the detached list; the next process received the old
    // signals before the newer signal, and left the normal message behind.
    assert_eq!(results[10], MailboxResult::Pending(Vec::new()));
    assert_eq!(results[11], MailboxResult::Count(1));
    assert_eq!(results[12], MailboxResult::Byte(0));
    assert_eq!(
        results[13],
        MailboxResult::Pending(vec![
            signal_kill,
            signal_demonitor,
            signal_trap,
            newer_demonitor
        ])
    );
    assert_eq!(results[14], MailboxResult::Count(1));
}

#[test]
fn mailbox_alias_signal_counts_as_queued_normal_until_detached() {
    let alias = MailboxSignal::Term {
        msg_type: 18,
        term: CompareTerm::Tuple(vec![CompareTerm::Int(7)]),
    };
    let case = MailboxCase {
        ops: vec![
            MailboxOp::Send(CompareTerm::Int(1)),
            MailboxOp::SendSignal(alias.clone()),
            MailboxOp::NormalLen,
            MailboxOp::Len,
            MailboxOp::Process,
            MailboxOp::NormalLen,
            MailboxOp::Len,
            MailboxOp::Pending,
            MailboxOp::Requeue,
            MailboxOp::NormalLen,
            MailboxOp::Len,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], MailboxResult::Unit);
    assert_eq!(results[1], MailboxResult::Unit);
    assert_eq!(results[2], MailboxResult::Count(2));
    assert_eq!(results[3], MailboxResult::Count(2));
    assert_eq!(results[4], MailboxResult::Byte(0));
    assert_eq!(results[5], MailboxResult::Count(1));
    assert_eq!(results[6], MailboxResult::Count(1));
    assert_eq!(results[7], MailboxResult::Pending(vec![alias]));
    assert_eq!(results[8], MailboxResult::Unit);
    assert_eq!(results[9], MailboxResult::Count(2));
    assert_eq!(results[10], MailboxResult::Count(2));
}

#[test]
fn mailbox_refc_cleanup_on_disposal_and_gc() {
    let refc_term = CompareTerm::Tuple(vec![
        CompareTerm::Atom(b"tag".to_vec()),
        CompareTerm::Binary(vec![0x5A; 80]),
    ]);
    let refc_signal = MailboxSignal::Term {
        msg_type: 1,
        term: refc_term.clone(),
    };
    let case = MailboxCase {
        ops: vec![
            MailboxOp::Send(refc_term),
            MailboxOp::RefcStats,
            MailboxOp::Process,
            MailboxOp::RefcStats,
            MailboxOp::Remove,
            MailboxOp::RefcStats,
            MailboxOp::Collect,
            MailboxOp::RefcStats,
            MailboxOp::SendSignal(refc_signal.clone()),
            MailboxOp::Process,
            MailboxOp::Pending,
            MailboxOp::DisposePendingUnsent,
            MailboxOp::RefcStats,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], MailboxResult::Unit);
    // One source term plus one mailbox copy.
    assert_eq!(results[1], MailboxResult::Refc(1, 2, 80));
    assert_eq!(results[2], MailboxResult::Byte(1));
    // Processing/removing to the heap keeps the copy alive until GC.
    assert_eq!(results[3], MailboxResult::Refc(1, 2, 80));
    assert_eq!(results[4], MailboxResult::Unit);
    assert_eq!(results[5], MailboxResult::Refc(1, 2, 80));
    assert_eq!(results[6], MailboxResult::Unit);
    assert_eq!(results[7], MailboxResult::Refc(1, 1, 80));
    assert_eq!(results[8], MailboxResult::Unit);
    assert_eq!(results[9], MailboxResult::Byte(0));
    assert_eq!(results[10], MailboxResult::Pending(vec![refc_signal]));
    assert_eq!(results[11], MailboxResult::Unit);
    // The term signal copy is swept immediately by unsent disposal.
    assert_eq!(results[12], MailboxResult::Refc(2, 2, 160));
}

#[test]
fn mailbox_signal_allocation_failure() {
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    assert!(unsafe {
        ffi::avm_shim_mailbox_oom_run(out.as_mut_ptr(), out.len(), &mut out_len)
    });
    let data = &out[..out_len];
    const REC_SIZE: usize = 1 + 1 + 8 + 8 + 1 + 1;
    assert_eq!(data.len() % REC_SIZE, 0);
    let recs: Vec<(bool, bool, u64, u64, bool, bool)> = data
        .chunks_exact(REC_SIZE)
        .map(|c| {
            let ok_ret = c[0] != 0;
            let outer_empty = c[1] != 0;
            let len = u64::from_le_bytes(c[2..10].try_into().unwrap());
            let normal_len = u64::from_le_bytes(c[10..18].try_into().unwrap());
            let ready_flag = c[18] != 0;
            let leaked = c[19] != 0;
            (ok_ret, outer_empty, len, normal_len, ready_flag, leaked)
        })
        .collect();
    assert_eq!(recs.len(), 12, "expected 10 OOM ops + positive control + drained check");
    for (idx, rec) in recs[..10].iter().enumerate() {
        assert_eq!(
            *rec,
            (false, true, 0, 0, false, false),
            "op {idx} failed under OOM"
        );
    }
    // Positive control: fail_at=2 on 1-alloc send must enqueue and set Ready.
    assert_eq!(recs[10], (true, false, 1, 0, true, false));
    // After destroy/re-init, mailbox is empty with 0 leaked blocks.
    assert_eq!(recs[11], (true, true, 0, 0, false, false));
}

#[test]
fn mailbox_concurrent_enqueue_is_atomic() {
    assert!(unsafe { ffi::avm_shim_mailbox_concurrent_enqueue_run() });
}

#[derive(Clone)]
struct ExtMsg {
    stored_term: CompareTerm,
    payload: CompareTerm,
    is_alias_signal: bool,
    alias_ticks: u64,
    is_down_signal: bool,
}

fn empty_tuple_savings_mbox(term: &CompareTerm) -> u64 {
    match term {
        CompareTerm::Tuple(items) => {
            if items.is_empty() {
                1
            } else {
                items.iter().map(empty_tuple_savings_mbox).sum()
            }
        }
        CompareTerm::List(heads, tail) => {
            heads.iter().map(empty_tuple_savings_mbox).sum::<u64>()
                + empty_tuple_savings_mbox(tail)
        }
        CompareTerm::Map(entries) => {
            let ek = if entries.is_empty() { 1 } else { 0 };
            ek + entries
                .iter()
                .map(|(k, v)| empty_tuple_savings_mbox(k) + empty_tuple_savings_mbox(v))
                .sum::<u64>()
        }
        _ => 0,
    }
}

fn ext_msg_size_units(msg: &ExtMsg, sizeof_msg: u64, term_bytes: usize) -> u64 {
    let est = atomvm_ephyra::compare_term_heap_words(&msg.stored_term, term_bytes)
        - empty_tuple_savings_mbox(&msg.stored_term);
    // mailbox_size computes: sizeof(Message) + (heap_end - storage), where
    // heap_end - storage = STORAGE_HEAP_START_INDEX(1) + est.
    sizeof_msg + 1 + est
}

#[ephyra::test(gen = atomvm_ephyra::mailbox_ext_cases())]
fn mailbox_aliases_take_size_and_crashdump_match_model(case: atomvm_ephyra::MailboxExtCase) {
    use atomvm_ephyra::MailboxExtOp;
    let encoded = atomvm_ephyra::encode_mailbox_ext_ops(&case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_mailbox_ext_run(
                encoded.as_ptr(),
                encoded.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "mailbox_ext shim failed: {case:?}"
    );
    out.truncate(out_len);

    let term_bytes = std::mem::size_of::<usize>();
    let sizeof_msg = unsafe { ffi::avm_shim_sizeof_message() } as u64;
    let mut aliases: Vec<(u64, u8, bool)> = Vec::new(); // (ticks, alias_type, active)
    let mut outer: Vec<ExtMsg> = Vec::new();
    let mut inner: Vec<ExtMsg> = Vec::new();
    let mut cursor: Option<usize> = None;
    let mut ctx_heap_refc: u64 = 0;
    let mut pos = 0usize;

    let active_alias_count = |aliases: &[(u64, u8, bool)]| aliases.iter().filter(|a| a.2).count();

    for (step, op) in case.ops.iter().enumerate() {
        match op {
            MailboxExtOp::Send(t) => {
                outer.push(ExtMsg {
                    stored_term: t.clone(),
                    payload: t.clone(),
                    is_alias_signal: false,
                    alias_ticks: 0,
                    is_down_signal: false,
                });
            }
            MailboxExtOp::CreateAlias { alias_type } => {
                let ticks = read_u64(&out, &mut pos);
                aliases.push((ticks, *alias_type, true));
            }
            MailboxExtOp::Unalias { slot } => {
                aliases[*slot as usize].2 = false;
            }
            MailboxExtOp::SendAlias { slot, term } => {
                let ticks = if *slot == 0xFF {
                    0xBEEF
                } else {
                    aliases[*slot as usize].0
                };
                outer.push(ExtMsg {
                    stored_term: CompareTerm::Tuple(vec![CompareTerm::Ref(ticks), term.clone()]),
                    payload: term.clone(),
                    is_alias_signal: true,
                    alias_ticks: ticks,
                    is_down_signal: false,
                });
            }
            MailboxExtOp::SendMonitorDown { slot } => {
                let ticks = if *slot == 0xFF {
                    0xBEEF
                } else {
                    aliases[*slot as usize].0
                };
                outer.push(ExtMsg {
                    stored_term: CompareTerm::Nil,
                    payload: CompareTerm::Nil,
                    is_alias_signal: false,
                    alias_ticks: ticks,
                    is_down_signal: true,
                });
            }
            MailboxExtOp::Process => {
                let actual_sigs = read_u64(&out, &mut pos);
                let mut normals = Vec::new();
                let mut exp_sigs = 0u64;
                if active_alias_count(&aliases) == 0 {
                    for msg in outer.drain(..) {
                        if msg.is_alias_signal {
                            // disposed unsent
                        } else if msg.is_down_signal {
                            exp_sigs += 1;
                        } else {
                            normals.push(msg);
                        }
                    }
                } else {
                    for msg in outer.drain(..) {
                        if msg.is_alias_signal {
                            if let Some(a) = aliases.iter_mut().find(|a| a.0 == msg.alias_ticks && a.2) {
                                let atype = a.1;
                                if atype == 2 {
                                    // ReplyDemonitor deactivates alias immediately
                                    a.2 = false;
                                }
                                normals.push(ExtMsg {
                                    is_alias_signal: false,
                                    ..msg
                                });
                            }
                        } else if msg.is_down_signal {
                            if let Some(a) = aliases.iter_mut().find(|a| a.0 == msg.alias_ticks && a.2) {
                                if a.1 != 0 {
                                    a.2 = false;
                                }
                            }
                            exp_sigs += 1;
                        } else {
                            normals.push(msg);
                        }
                    }
                }
                if !normals.is_empty() {
                    if cursor.is_none() {
                        cursor = Some(inner.len());
                    }
                    inner.extend(normals);
                }
                assert_eq!(actual_sigs, exp_sigs, "process step={step} case={case:?}");
            }
            MailboxExtOp::Take => {
                let has = read_u8(&out, &mut pos) != 0;
                let term = read_desc(&out, &mut pos);
                if let Some(i) = cursor {
                    let removed = inner.remove(i);
                    ctx_heap_refc += term_refs(&removed.stored_term, term_bytes);
                    cursor = (!inner.is_empty()).then_some(0);
                    assert!(has, "take step={step}");
                    assert!(
                        exact_equal(&term, &removed.payload),
                        "take step={step} actual={term:?} expected={:?}",
                        removed.payload
                    );
                } else {
                    assert!(!has, "take step={step}");
                    assert_eq!(term, CompareTerm::Nil, "take step={step}");
                }
            }
            MailboxExtOp::Next => {
                if let Some(i) = cursor {
                    let next = i + 1;
                    cursor = (next < inner.len()).then_some(next);
                }
            }
            MailboxExtOp::Reset => {
                cursor = (!inner.is_empty()).then_some(0);
            }
            MailboxExtOp::Peek => {
                let has = read_u8(&out, &mut pos) != 0;
                let term = read_desc(&out, &mut pos);
                if let Some(i) = cursor {
                    assert!(has, "peek step={step}");
                    assert!(exact_equal(&term, &inner[i].payload), "peek step={step}");
                } else {
                    assert!(!has, "peek step={step}");
                    assert_eq!(term, CompareTerm::Nil, "peek step={step}");
                }
            }
            MailboxExtOp::Size => {
                let actual = read_u64(&out, &mut pos);
                let exp: u64 = outer
                    .iter()
                    .filter(|m| !m.is_alias_signal && !m.is_down_signal)
                    .chain(inner.iter())
                    .map(|m| ext_msg_size_units(m, sizeof_msg, term_bytes))
                    .sum();
                assert_eq!(actual, exp, "size step={step} case={case:?}");
            }
            MailboxExtOp::Len => {
                let actual = read_u64(&out, &mut pos);
                assert_eq!(actual, (outer.len() + inner.len()) as u64, "len step={step}");
            }
            MailboxExtOp::NormalLen => {
                let actual = read_u64(&out, &mut pos);
                let exp = outer.iter().filter(|m| !m.is_down_signal).count() + inner.len();
                assert_eq!(actual, exp as u64, "normal_len step={step}");
            }
            MailboxExtOp::Collect => {
                ctx_heap_refc = 0;
            }
            MailboxExtOp::RefcStats => {
                let actual = read_u64(&out, &mut pos);
                let exp: u64 = outer
                    .iter()
                    .chain(inner.iter())
                    .filter(|m| !m.is_down_signal)
                    .map(|m| term_refs(&m.stored_term, term_bytes))
                    .sum::<u64>()
                    + ctx_heap_refc;
                assert_eq!(actual, exp, "refc_stats step={step} case={case:?}");
            }
            MailboxExtOp::Crashdump => {
                let wrote = read_u8(&out, &mut pos) != 0;
                let mut kept = Vec::new();
                let mut normals = Vec::new();
                for m in outer.drain(..) {
                    if !m.is_alias_signal && !m.is_down_signal {
                        normals.push(m);
                    } else {
                        kept.push(m);
                    }
                }
                outer = kept;
                if !normals.is_empty() {
                    if cursor.is_none() {
                        cursor = Some(inner.len());
                    }
                    inner.extend(normals);
                }
                assert_eq!(wrote, !inner.is_empty(), "crashdump step={step} case={case:?}");
            }
        }
    }
    assert_eq!(pos, out.len());
}

#[test]
fn mailbox_oom_sweep_compound_and_refc_terms() {
    assert!(unsafe { ffi::avm_shim_mailbox_oom_sweep_run() });
}
