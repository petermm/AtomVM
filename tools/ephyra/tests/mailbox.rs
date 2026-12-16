//! Properties for the mailbox in `src/libAtomVM/mailbox.c`.
//!
//! Sends land on a LIFO outer list; processing moves them (oldest first)
//! onto the inner FIFO list behind a receive cursor. Peek reads at the
//! cursor, next advances it, remove unlinks at the cursor and resets it,
//! first resets and reads the head, and reset rewinds. The model mirrors
//! that state machine over term values; message terms themselves are deep
//! copies made at send time.

use atomvm_ephyra::{
    compare_term_values, encode_mailbox_ops, ffi, mailbox_cases, parse_compare_desc_prefix,
    CompareTerm, MailboxCase, MailboxOp,
};
use std::cmp::Ordering;

#[derive(Debug, PartialEq)]
enum MailboxResult {
    /// (has, term) for peek/first; term is Nil when has is false.
    Peeked(bool, CompareTerm),
    Byte(u8),
    Count(u64),
    Unit,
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
            MailboxOp::Send(_) | MailboxOp::Next | MailboxOp::Remove | MailboxOp::Reset => {
                MailboxResult::Unit
            }
            MailboxOp::Process | MailboxOp::HasNext => {
                let v = out[pos];
                pos += 1;
                MailboxResult::Byte(v)
            }
            MailboxOp::Peek | MailboxOp::First => {
                let has = out[pos] != 0;
                pos += 1;
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("peeked term must parse");
                pos += consumed;
                MailboxResult::Peeked(has, term)
            }
            MailboxOp::Len | MailboxOp::NormalLen => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                MailboxResult::Count(v)
            }
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

#[ephyra::test(gen = mailbox_cases())]
fn mailbox_matches_model(case: MailboxCase) {
    let results = run_ops(&case);
    let mut outer: Vec<CompareTerm> = Vec::new();
    let mut inner: Vec<CompareTerm> = Vec::new();
    let mut cursor: Option<usize> = None;

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            MailboxOp::Send(term) => {
                outer.push(term.clone());
                assert_eq!(actual, &MailboxResult::Unit, "op={op:?}");
            }
            MailboxOp::Process => {
                if !outer.is_empty() {
                    if cursor.is_none() {
                        cursor = Some(inner.len());
                    }
                    inner.extend(outer.drain(..));
                }
                assert_eq!(actual, &MailboxResult::Byte(1), "op={op:?} case={case:?}");
            }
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
                    inner.remove(i);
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
            MailboxOp::Len | MailboxOp::NormalLen => {
                let expected = (outer.len() + inner.len()) as u64;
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
    assert_eq!(results[3], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[5], MailboxResult::Peeked(true, two.clone()));
    // After processing the third message the cursor stays on two.
    assert_eq!(results[8], MailboxResult::Peeked(true, two.clone()));
    // Remove at cursor resets to the head.
    assert_eq!(results[10], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[12], MailboxResult::Peeked(true, one.clone()));
    assert_eq!(results[13], MailboxResult::Count(2));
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
    assert_eq!(
        results[3],
        MailboxResult::Byte(0),
        "cursor past the only message"
    );
    // Processing more mail while exhausted moves the cursor to the new mail.
    assert_eq!(results[6], MailboxResult::Peeked(true, CompareTerm::Int(2)));
    assert_eq!(results[7], MailboxResult::Count(2));
}
