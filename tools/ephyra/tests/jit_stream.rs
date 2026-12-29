//! Properties for the `jit_stream_mmap` NIFs in
//! `src/platforms/generic_unix/lib/jit_stream_mmap.c`.

use atomvm_ephyra::jit_stream::{jit_stream_cases, JitStreamCase, JitStreamOp, SLOTS};
use atomvm_ephyra::{encode_compare_desc, ffi, parse_compare_desc_prefix, CompareTerm};
use std::sync::Mutex;

const DESC_SLOT: u8 = 0xFE;
const FLAG_LIMIT: u8 = 1;

enum Arg {
    Slot(u8),
    Term(CompareTerm),
}

fn step(out: &mut Vec<u8>, name: &str, flags: u8, slot: u8, args: &[Arg]) {
    out.push(name.len() as u8);
    out.extend_from_slice(name.as_bytes());
    out.push(flags);
    out.push(slot);
    out.push(args.len() as u8);
    for arg in args {
        match arg {
            Arg::Slot(index) => out.extend_from_slice(&[DESC_SLOT, *index]),
            Arg::Term(term) => out.extend_from_slice(&encode_compare_desc(term)),
        }
    }
}

fn run(ops: &[u8]) -> Vec<Result<CompareTerm, CompareTerm>> {
    // jit_stream_mmap stores its ErlNifResourceType * in a static global.
    static LOCK: Mutex<()> = Mutex::new(());
    let _guard = LOCK.lock().unwrap_or_else(|p| p.into_inner());
    let mut out = vec![0u8; 1 << 16];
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
    assert!(ok, "jit stream shim failed");
    let (mut rest, leaked) = out[..out_len].split_at(out_len - 8);
    let (left, calls) = rest.split_last().unwrap();
    rest = calls;
    let mut results = Vec::new();
    while !rest.is_empty() {
        let kind = rest[0];
        let len = u16::from_le_bytes([rest[1], rest[2]]) as usize;
        let (term, used) = parse_compare_desc_prefix(&rest[3..3 + len]).expect("invalid term");
        assert_eq!(used, len);
        rest = &rest[3 + len..];
        results.push(if kind == 1 {
            Err(term)
        } else {
            assert_eq!(kind, 0);
            Ok(term)
        });
    }
    assert_eq!(*left, 0);
    assert_eq!(i64::from_le_bytes(leaked.try_into().unwrap()), 0);
    results
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn int(value: i64) -> Arg {
    Arg::Term(CompareTerm::Int(value))
}

#[test]
fn jit_stream_operations_match_expected_results() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut ops = Vec::new();
    step(
        &mut ops,
        "jit_stream_mmap:new/1",
        0,
        0,
        &[int(256)],
    );
    step(&mut ops, "jit_stream_mmap:offset/1", 0, 0, &[Arg::Slot(0)]);
    step(
        &mut ops,
        "jit_stream_mmap:append/2",
        0,
        0,
        &[Arg::Slot(0), Arg::Term(CompareTerm::Binary(b"abcd".to_vec()))],
    );
    step(&mut ops, "jit_stream_mmap:offset/1", 0, 0, &[Arg::Slot(0)]);
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        0,
        &[
            Arg::Slot(0),
            int(1),
            Arg::Term(CompareTerm::Binary(b"XY".to_vec())),
        ],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(0), int(4)],
    );
    step(&mut ops, "jit_stream_mmap:flush/1", 0, 0, &[Arg::Slot(0)]);
    step(&mut ops, "jit:stream_module/0", 0, 0, &[]);

    step(&mut ops, "jit_stream_mmap:new/1", 0, 1, &[int(i64::MAX)]);
    step(
        &mut ops,
        "jit_stream_mmap:new/1",
        0,
        1,
        &[Arg::Term(atom("bad"))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:offset/1",
        0,
        1,
        &[int(1)],
    );
    step(
        &mut ops,
        "jit_stream_mmap:append/2",
        0,
        0,
        &[Arg::Slot(0), Arg::Term(CompareTerm::Binary(vec![0; 300]))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:append/2",
        0,
        0,
        &[Arg::Slot(0), Arg::Term(atom("bad"))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:append/2",
        0,
        1,
        &[int(1), Arg::Term(CompareTerm::Binary(b"a".to_vec()))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        0,
        &[Arg::Slot(0), int(-1), Arg::Term(CompareTerm::Binary(b"a".to_vec()))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        0,
        &[Arg::Slot(0), int(3), Arg::Term(CompareTerm::Binary(b"abc".to_vec()))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        0,
        &[Arg::Slot(0), Arg::Term(atom("bad")), Arg::Term(CompareTerm::Binary(b"a".to_vec()))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        0,
        &[Arg::Slot(0), int(0), Arg::Term(atom("bad"))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:replace/3",
        0,
        1,
        &[int(1), int(0), Arg::Term(CompareTerm::Binary(b"a".to_vec()))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(0), int(0)],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(-1), int(1)],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(3), int(2)],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), Arg::Term(atom("bad")), int(1)],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(0), Arg::Term(atom("bad"))],
    );
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        1,
        &[int(1), int(0), int(1)],
    );
    // Out-of-bounds read under FLAG_LIMIT checks bounds before allocating -> badarg.
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        FLAG_LIMIT,
        0,
        &[Arg::Slot(0), int(0), int(100000)],
    );
    step(&mut ops, "jit_stream_mmap:flush/1", 0, 1, &[int(1)]);
    // In-bounds read under FLAG_LIMIT hits allocation -> out_of_memory.
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        FLAG_LIMIT,
        0,
        &[Arg::Slot(0), int(0), int(4)],
    );
    // Negative size rejected with badarg.
    step(&mut ops, "jit_stream_mmap:new/1", 0, 1, &[int(-1)]);
    // Slot 0 state is intact after all rejected calls.
    step(&mut ops, "jit_stream_mmap:offset/1", 0, 0, &[Arg::Slot(0)]);
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        0,
        0,
        &[Arg::Slot(0), int(0), int(4)],
    );
    // Valid size under FLAG_LIMIT fails to box the resource -> out_of_memory.
    step(&mut ops, "jit_stream_mmap:new/1", FLAG_LIMIT, 1, &[int(256)]);

    let results = run(&ops);
    assert_eq!(results.len(), 32);
    assert_eq!(results[0], Ok(atom("resource")));
    assert_eq!(results[1], Ok(CompareTerm::Int(0)));
    assert_eq!(results[2], Ok(atom("resource")));
    assert_eq!(results[3], Ok(CompareTerm::Int(4)));
    assert_eq!(results[4], Ok(atom("resource")));
    assert_eq!(results[5], Ok(CompareTerm::Binary(b"aXYd".to_vec())));
    assert_eq!(results[6], Ok(atom("resource")));
    assert_eq!(results[7], Ok(atom("jit_stream_mmap")));
    for (idx, result) in results[8..=26].iter().enumerate() {
        assert_eq!(
            result,
            &Err(atom("badarg")),
            "expected badarg at result index {}",
            idx + 8
        );
    }
    assert_eq!(results[27], Err(atom("out_of_memory")));
    assert_eq!(results[28], Err(atom("badarg")));
    assert_eq!(results[29], Ok(CompareTerm::Int(4)));
    assert_eq!(results[30], Ok(CompareTerm::Binary(b"aXYd".to_vec())));
    assert_eq!(results[31], Err(atom("out_of_memory")));
}

#[derive(Clone)]
struct SlotState {
    cap: usize,
    buf: Vec<u8>,
}

#[ephyra::test(gen = jit_stream_cases())]
fn jit_stream_matches_model(case: JitStreamCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut ops = Vec::new();
    let mut expected: Vec<Result<CompareTerm, CompareTerm>> = Vec::with_capacity(case.ops.len());
    let mut slots: Vec<Option<SlotState>> = vec![None; SLOTS as usize];

    for op in &case.ops {
        match op {
            JitStreamOp::New { slot, size, limit } => {
                let flags = if *limit { FLAG_LIMIT } else { 0 };
                step(&mut ops, "jit_stream_mmap:new/1", flags, *slot, &[int(*size)]);
                if *size < 0 {
                    expected.push(Err(atom("badarg")));
                } else if *limit {
                    expected.push(Err(atom("out_of_memory")));
                } else {
                    slots[*slot as usize] = Some(SlotState {
                        cap: *size as usize,
                        buf: Vec::new(),
                    });
                    expected.push(Ok(atom("resource")));
                }
            }
            JitStreamOp::NewBadArg { slot } => {
                step(
                    &mut ops,
                    "jit_stream_mmap:new/1",
                    0,
                    *slot,
                    &[Arg::Term(atom("bad"))],
                );
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::Append { slot, bytes } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                step(
                    &mut ops,
                    "jit_stream_mmap:append/2",
                    0,
                    *slot,
                    &[arg, Arg::Term(CompareTerm::Binary(bytes.clone()))],
                );
                if let Some(st) = &mut slots[*slot as usize] {
                    if bytes.len() <= st.cap - st.buf.len() {
                        st.buf.extend_from_slice(bytes);
                        expected.push(Ok(atom("resource")));
                    } else {
                        expected.push(Err(atom("badarg")));
                    }
                } else {
                    expected.push(Err(atom("badarg")));
                }
            }
            JitStreamOp::AppendBadTarget { slot } => {
                step(
                    &mut ops,
                    "jit_stream_mmap:append/2",
                    0,
                    *slot,
                    &[int(1), Arg::Term(CompareTerm::Binary(b"x".to_vec()))],
                );
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::AppendBadData { slot } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                step(
                    &mut ops,
                    "jit_stream_mmap:append/2",
                    0,
                    *slot,
                    &[arg, Arg::Term(atom("bad"))],
                );
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::Replace {
                slot,
                offset,
                bytes,
            } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                step(
                    &mut ops,
                    "jit_stream_mmap:replace/3",
                    0,
                    *slot,
                    &[
                        arg,
                        int(*offset),
                        Arg::Term(CompareTerm::Binary(bytes.clone())),
                    ],
                );
                if let Some(st) = &mut slots[*slot as usize] {
                    if *offset >= 0
                        && (*offset as usize) <= st.buf.len()
                        && bytes.len() <= st.buf.len() - (*offset as usize)
                    {
                        let off = *offset as usize;
                        st.buf[off..off + bytes.len()].copy_from_slice(bytes);
                        expected.push(Ok(atom("resource")));
                    } else {
                        expected.push(Err(atom("badarg")));
                    }
                } else {
                    expected.push(Err(atom("badarg")));
                }
            }
            JitStreamOp::ReplaceBadTarget { slot } => {
                step(
                    &mut ops,
                    "jit_stream_mmap:replace/3",
                    0,
                    *slot,
                    &[int(1), int(0), Arg::Term(CompareTerm::Binary(b"x".to_vec()))],
                );
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::Read {
                slot,
                offset,
                len,
                limit,
            } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                let flags = if *limit { FLAG_LIMIT } else { 0 };
                step(
                    &mut ops,
                    "jit_stream_mmap:read/3",
                    flags,
                    *slot,
                    &[arg, int(*offset), int(*len)],
                );
                if let Some(st) = &slots[*slot as usize] {
                    if *len <= 0
                        || *offset < 0
                        || (*offset as usize) > st.buf.len()
                        || (*len as usize) > st.buf.len() - (*offset as usize)
                    {
                        expected.push(Err(atom("badarg")));
                    } else if *limit {
                        expected.push(Err(atom("out_of_memory")));
                    } else {
                        let off = *offset as usize;
                        let n = *len as usize;
                        expected.push(Ok(CompareTerm::Binary(st.buf[off..off + n].to_vec())));
                    }
                } else {
                    expected.push(Err(atom("badarg")));
                }
            }
            JitStreamOp::ReadBadTarget { slot } => {
                step(
                    &mut ops,
                    "jit_stream_mmap:read/3",
                    0,
                    *slot,
                    &[int(1), int(0), int(1)],
                );
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::Offset { slot } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                step(&mut ops, "jit_stream_mmap:offset/1", 0, *slot, &[arg]);
                if let Some(st) = &slots[*slot as usize] {
                    expected.push(Ok(CompareTerm::Int(st.buf.len() as i64)));
                } else {
                    expected.push(Err(atom("badarg")));
                }
            }
            JitStreamOp::OffsetBadTarget { slot } => {
                step(&mut ops, "jit_stream_mmap:offset/1", 0, *slot, &[int(1)]);
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::Flush { slot } => {
                let arg = if slots[*slot as usize].is_some() {
                    Arg::Slot(*slot)
                } else {
                    int(1)
                };
                step(&mut ops, "jit_stream_mmap:flush/1", 0, *slot, &[arg]);
                if slots[*slot as usize].is_some() {
                    expected.push(Ok(atom("resource")));
                } else {
                    expected.push(Err(atom("badarg")));
                }
            }
            JitStreamOp::FlushBadTarget { slot } => {
                step(&mut ops, "jit_stream_mmap:flush/1", 0, *slot, &[int(1)]);
                expected.push(Err(atom("badarg")));
            }
            JitStreamOp::StreamModule => {
                step(&mut ops, "jit:stream_module/0", 0, 0, &[]);
                expected.push(Ok(atom("jit_stream_mmap")));
            }
        }
    }

    let results = run(&ops);
    assert_eq!(results.len(), expected.len());
    for (idx, (got, exp)) in results.iter().zip(expected.iter()).enumerate() {
        assert_eq!(got, exp, "op #{idx} {:?} mismatch", case.ops[idx]);
    }
}
