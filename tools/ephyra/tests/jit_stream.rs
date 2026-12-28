//! Properties for the `jit_stream_mmap` NIFs in
//! `src/platforms/generic_unix/lib/jit_stream_mmap.c`.

use atomvm_ephyra::{encode_compare_desc, ffi, parse_compare_desc_prefix, CompareTerm};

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
    step(
        &mut ops,
        "jit_stream_mmap:read/3",
        FLAG_LIMIT,
        0,
        &[Arg::Slot(0), int(0), int(100000)],
    );
    step(&mut ops, "jit_stream_mmap:flush/1", 0, 1, &[int(1)]);

    let results = run(&ops);
    assert_eq!(results.len(), 27);
    assert_eq!(results[0], Ok(atom("resource")));
    assert_eq!(results[1], Ok(CompareTerm::Int(0)));
    assert_eq!(results[2], Ok(atom("resource")));
    assert_eq!(results[3], Ok(CompareTerm::Int(4)));
    assert_eq!(results[4], Ok(atom("resource")));
    assert_eq!(results[5], Ok(CompareTerm::Binary(b"aXYd".to_vec())));
    assert_eq!(results[6], Ok(atom("resource")));
    assert_eq!(results[7], Ok(atom("jit_stream_mmap")));
    for result in &results[8..] {
        assert!(result.is_err(), "expected error, got {result:?}");
    }
    assert_eq!(results[25], Err(atom("out_of_memory")));
    assert_eq!(results[26], Err(atom("badarg")));
}
