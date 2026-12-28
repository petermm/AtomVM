//! Properties for `interop.c` term lookups and string conversions.
//!
//! A generated mix of proplist/map/kv lookups and iolist/string conversions
//! runs through one shim session. Proplist keys are atoms or small integers
//! (immediates), matching the C `==` key test; maps carry sorted unique keys
//! searched with exact term comparison. String-producing operations return
//! C strings, so embedded NUL bytes truncate the shim's copy.

use atomvm_ephyra::{
    compare_term_values, encode_interop_ops, ffi, interop_cases, parse_compare_desc_prefix,
    CompareTerm, InteropCase, InteropOp,
};
use std::cmp::Ordering;

#[derive(Debug, PartialEq, Eq)]
enum Result {
    Term(CompareTerm),
    /// (code, size); code 0 = Ok, 2 = BadArg
    Size(u8, u64),
    /// (code, bytes); code 0 = Ok
    Bytes(u8, Vec<u8>),
    /// (success, bytes)
    FlagBytes(bool, Vec<u8>),
    /// (code, size, rest_size); code 0 = Ok, 2 = BadArg, 3 = Error, 4 = Incomplete
    ChardataSize(u8, u64, u64),
    /// (code, bytes, rest)
    ChardataBytes(u8, Vec<u8>, CompareTerm),
}

fn run_ops(case: &InteropCase) -> Vec<Result> {
    let ops = encode_interop_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_interop_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "interop shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let read_u8 = |pos: &mut usize| {
        let v = out[*pos];
        *pos += 1;
        v
    };
    let read_u64le = |pos: &mut usize| {
        let v = u64::from_le_bytes(out[*pos..*pos + 8].try_into().unwrap());
        *pos += 8;
        v
    };
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            InteropOp::ProplistGet { .. } | InteropOp::MapGet { .. } | InteropOp::KvGet { .. } => {
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("result term must parse");
                pos += consumed;
                Result::Term(term)
            }
            InteropOp::IolistSize { .. } => {
                let code = read_u8(&mut pos);
                let size = read_u64le(&mut pos);
                Result::Size(code, size)
            }
            InteropOp::IolistWrite { .. } | InteropOp::ListToUtf8String { .. } => {
                let code = read_u8(&mut pos);
                let len = read_u64le(&mut pos) as usize;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                Result::Bytes(code, bytes)
            }
            InteropOp::ListToString { .. } | InteropOp::TermToString { .. } => {
                let flag = read_u8(&mut pos);
                let len = read_u64le(&mut pos) as usize;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                Result::FlagBytes(flag != 0, bytes)
            }
            InteropOp::ChardataSize { .. } => {
                let code = read_u8(&mut pos);
                let size = read_u64le(&mut pos);
                let rest_size = read_u64le(&mut pos);
                Result::ChardataSize(code, size, rest_size)
            }
            InteropOp::ChardataBytes { .. } => {
                let code = read_u8(&mut pos);
                let len = read_u64le(&mut pos) as usize;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                let (rest, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("rest term must parse");
                pos += consumed;
                Result::ChardataBytes(code, bytes, rest)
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

/// Flattened cons cells of a list term: (heads in order, final tail).
fn cons_cells(term: &CompareTerm) -> (Vec<&CompareTerm>, &CompareTerm) {
    let mut heads = Vec::new();
    let mut current = term;
    loop {
        match current {
            CompareTerm::List(cell_heads, tail) => {
                heads.extend(cell_heads.iter());
                current = tail;
            }
            other => return (heads, other),
        }
    }
}

fn proplist_search(list: &CompareTerm, key: &CompareTerm, default: &CompareTerm) -> CompareTerm {
    let (heads, _) = cons_cells(list);
    for head in heads {
        match head {
            CompareTerm::Tuple(items) if items.len() == 2 && exact_equal(&items[0], key) => {
                return items[1].clone();
            }
            CompareTerm::Atom(_) if exact_equal(head, key) => {
                return CompareTerm::Atom(b"true".to_vec());
            }
            _ => {}
        }
    }
    default.clone()
}

fn map_search(map: &CompareTerm, key: &CompareTerm, default: &CompareTerm) -> CompareTerm {
    if let CompareTerm::Map(entries) = map {
        for (k, v) in entries {
            if exact_equal(k, key) {
                return v.clone();
            }
        }
    }
    default.clone()
}

/// Flattening rules for the iolist operations: bytes and binaries nested in
/// proper lists, with a binary allowed as the final tail. Returns the
/// flattened valid prefix and whether the whole term was valid (the C size
/// accumulator keeps the bytes counted before the first invalid element).
fn flatten_iolist(term: &CompareTerm) -> (Vec<u8>, bool) {
    fn flatten_element(term: &CompareTerm, out: &mut Vec<u8>) -> bool {
        match term {
            CompareTerm::Int(value) if (0..=255).contains(value) => {
                out.push(*value as u8);
                true
            }
            CompareTerm::Binary(bytes) => {
                out.extend_from_slice(bytes);
                true
            }
            CompareTerm::List(_, _) => {
                let (nested, ok) = flatten_iolist(term);
                out.extend_from_slice(&nested);
                ok
            }
            _ => false,
        }
    }
    match term {
        CompareTerm::Binary(bytes) => (bytes.clone(), true),
        CompareTerm::List(heads, tail) => {
            let mut out = Vec::new();
            for head in heads {
                if !flatten_element(head, &mut out) {
                    return (out, false);
                }
            }
            match &**tail {
                CompareTerm::Nil => (out, true),
                CompareTerm::Binary(bytes) => {
                    out.extend_from_slice(bytes);
                    (out, true)
                }
                _ => (out, false),
            }
        }
        _ => (Vec::new(), false),
    }
}

fn truncated_at_nul(bytes: &[u8]) -> Vec<u8> {
    let end = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
    bytes[..end].to_vec()
}

fn proper_int_heads(term: &CompareTerm) -> Option<Vec<i64>> {
    match term {
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) if matches!(**tail, CompareTerm::Nil) => {
            let mut out = Vec::new();
            for head in heads {
                match head {
                    CompareTerm::Int(value) => out.push(*value),
                    _ => return None,
                }
            }
            Some(out)
        }
        _ => None,
    }
}

fn decode_scalars(term: &CompareTerm, in_encoding: u8) -> Option<Vec<u32>> {
    match term {
        CompareTerm::Binary(bytes) => {
            if in_encoding == 0 {
                Some(bytes.iter().map(|&b| b as u32).collect())
            } else {
                let text = std::str::from_utf8(bytes).ok()?;
                Some(text.chars().map(|c| c as u32).collect())
            }
        }
        CompareTerm::Int(value) => {
            let scalar = u32::try_from(*value).ok()?;
            char::from_u32(scalar)?;
            Some(vec![scalar])
        }
        CompareTerm::List(heads, tail) if matches!(**tail, CompareTerm::Nil) => {
            let mut out = Vec::new();
            for head in heads {
                out.extend(decode_scalars(head, in_encoding)?);
            }
            Some(out)
        }
        _ => None,
    }
}

fn encode_scalars(scalars: &[u32], out_encoding: u8) -> Vec<u8> {
    let mut out = Vec::new();
    for &scalar in scalars {
        match out_encoding {
            0 => out.push(scalar as u8),
            1 => {
                let c = char::from_u32(scalar).expect("valid scalar");
                let mut buf = [0u8; 4];
                out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
            }
            _ => out.extend_from_slice(&scalar.to_ne_bytes()),
        }
    }
    out
}

fn expected(op: &InteropOp) -> Result {
    match op {
        InteropOp::ProplistGet { list, key, default } => {
            Result::Term(proplist_search(list, key, default))
        }
        InteropOp::MapGet { map, key, default } => Result::Term(map_search(map, key, default)),
        InteropOp::KvGet { kv, key, default } => {
            let key_term = CompareTerm::Atom(key.clone());
            let value = match kv {
                CompareTerm::List(_, _) => proplist_search(kv, &key_term, default),
                CompareTerm::Map(_) => map_search(kv, &key_term, default),
                _ => default.clone(),
            };
            Result::Term(value)
        }
        InteropOp::IolistSize { term } => {
            let (bytes, valid) = flatten_iolist(term);
            Result::Size(if valid { 0 } else { 2 }, bytes.len() as u64)
        }
        InteropOp::IolistWrite { term } => {
            let (bytes, valid) = flatten_iolist(term);
            if valid {
                Result::Bytes(0, bytes)
            } else {
                Result::Bytes(2, Vec::new())
            }
        }
        InteropOp::ListToString { term } => match proper_int_heads(term) {
            Some(values) if values.iter().all(|v| (0..=255).contains(v)) => {
                let bytes: Vec<u8> = values.iter().map(|v| *v as u8).collect();
                Result::FlagBytes(true, truncated_at_nul(&bytes))
            }
            _ => Result::FlagBytes(false, Vec::new()),
        },
        InteropOp::ListToUtf8String { term } => match proper_int_heads(term) {
            Some(values) => {
                let mut bytes = Vec::new();
                let mut valid = true;
                for value in values {
                    match u32::try_from(value).ok().and_then(char::from_u32) {
                        Some(c) => {
                            let mut buf = [0u8; 4];
                            bytes.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
                        }
                        None => {
                            valid = false;
                            break;
                        }
                    }
                }
                if valid {
                    Result::Bytes(0, bytes)
                } else {
                    Result::Bytes(2, Vec::new())
                }
            }
            None => Result::Bytes(2, Vec::new()),
        },
        InteropOp::TermToString { term } => {
            let (bytes, valid) = match term {
                CompareTerm::Binary(bytes) => (bytes.clone(), true),
                _ => flatten_iolist(term),
            };
            if valid {
                Result::FlagBytes(true, truncated_at_nul(&bytes))
            } else {
                Result::FlagBytes(false, Vec::new())
            }
        }
        InteropOp::ChardataSize {
            term,
            in_encoding,
            out_encoding,
        } => {
            let scalars = decode_scalars(term, *in_encoding)
                .unwrap_or_else(|| panic!("generated chardata must decode: {op:?}"));
            let bytes = encode_scalars(&scalars, *out_encoding);
            Result::ChardataSize(0, bytes.len() as u64, 0)
        }
        InteropOp::ChardataBytes {
            term,
            in_encoding,
            out_encoding,
        } => {
            let scalars = decode_scalars(term, *in_encoding)
                .unwrap_or_else(|| panic!("generated chardata must decode: {op:?}"));
            let bytes = encode_scalars(&scalars, *out_encoding);
            Result::ChardataBytes(0, bytes, CompareTerm::Nil)
        }
    }
}

#[ephyra::test(gen = interop_cases())]
fn interop_matches_model(case: InteropCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        let expected = expected(op);
        let equal = match (actual, &expected) {
            (Result::Term(a), Result::Term(b)) => exact_equal(a, b),
            _ => actual == &expected,
        };
        assert!(
            equal,
            "op={op:?} actual={actual:?} expected={expected:?} case={case:?}"
        );
    }
}

fn run_single(ops: Vec<InteropOp>) -> Vec<Result> {
    run_ops(&InteropCase { ops })
}

fn tuple2(key: CompareTerm, value: CompareTerm) -> CompareTerm {
    CompareTerm::Tuple(vec![key, value])
}

fn proper_list(heads: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::List(heads, Box::new(CompareTerm::Nil))
}

#[test]
fn proplist_lookup_semantics() {
    let a = CompareTerm::Atom(b"a".to_vec());
    let b = CompareTerm::Atom(b"b".to_vec());
    let list = proper_list(vec![
        tuple2(a.clone(), CompareTerm::Int(1)),
        b.clone(),
        tuple2(a.clone(), CompareTerm::Int(2)),
        CompareTerm::Int(65),
    ]);
    let results = run_single(vec![
        InteropOp::ProplistGet {
            list: list.clone(),
            key: a.clone(),
            default: CompareTerm::Int(-1),
        },
        InteropOp::ProplistGet {
            list: list.clone(),
            key: b,
            default: CompareTerm::Int(-1),
        },
        InteropOp::ProplistGet {
            list: list,
            key: CompareTerm::Atom(b"missing".to_vec()),
            default: CompareTerm::Int(-1),
        },
    ]);
    assert_eq!(
        results[0],
        Result::Term(CompareTerm::Int(1)),
        "first match wins"
    );
    assert_eq!(
        results[1],
        Result::Term(CompareTerm::Atom(b"true".to_vec())),
        "bare atom reads as true"
    );
    assert_eq!(results[2], Result::Term(CompareTerm::Int(-1)));
}

#[test]
fn proplist_improper_tail_is_not_a_value() {
    let list = CompareTerm::List(
        vec![tuple2(
            CompareTerm::Atom(b"k".to_vec()),
            CompareTerm::Int(1),
        )],
        Box::new(CompareTerm::Atom(b"tail".to_vec())),
    );
    let results = run_single(vec![InteropOp::ProplistGet {
        list,
        key: CompareTerm::Atom(b"tail".to_vec()),
        default: CompareTerm::Int(-9),
    }]);
    assert_eq!(results[0], Result::Term(CompareTerm::Int(-9)));
}

#[test]
fn map_and_kv_lookup_semantics() {
    let map = CompareTerm::Map(vec![
        (CompareTerm::Int(1), CompareTerm::Atom(b"int".to_vec())),
        (
            CompareTerm::Float(1.0f64.to_bits()),
            CompareTerm::Atom(b"float".to_vec()),
        ),
        (CompareTerm::Atom(b"name".to_vec()), CompareTerm::Int(42)),
    ]);
    let results = run_single(vec![
        InteropOp::MapGet {
            map: map.clone(),
            key: CompareTerm::Float(1.0f64.to_bits()),
            default: CompareTerm::Nil,
        },
        InteropOp::MapGet {
            map: map.clone(),
            key: CompareTerm::Int(1),
            default: CompareTerm::Nil,
        },
        InteropOp::KvGet {
            kv: map.clone(),
            key: b"name".to_vec(),
            default: CompareTerm::Nil,
        },
        InteropOp::KvGet {
            kv: map,
            key: b"absent".to_vec(),
            default: CompareTerm::Int(-3),
        },
        InteropOp::KvGet {
            kv: CompareTerm::Int(5),
            key: b"name".to_vec(),
            default: CompareTerm::Int(-4),
        },
    ]);
    assert_eq!(
        results[0],
        Result::Term(CompareTerm::Atom(b"float".to_vec()))
    );
    assert_eq!(results[1], Result::Term(CompareTerm::Atom(b"int".to_vec())));
    assert_eq!(results[2], Result::Term(CompareTerm::Int(42)));
    assert_eq!(results[3], Result::Term(CompareTerm::Int(-3)));
    assert_eq!(results[4], Result::Term(CompareTerm::Int(-4)));
}

#[test]
fn iolist_size_and_write_semantics() {
    let nested = proper_list(vec![
        CompareTerm::Int(97),
        CompareTerm::Binary(vec![98, 99]),
        proper_list(vec![CompareTerm::Int(100)]),
    ]);
    let bad = proper_list(vec![CompareTerm::Int(256)]);
    let binary_tail = CompareTerm::List(
        vec![CompareTerm::Binary(vec![97])],
        Box::new(CompareTerm::Binary(vec![98])),
    );
    let results = run_single(vec![
        InteropOp::IolistSize {
            term: nested.clone(),
        },
        InteropOp::IolistWrite { term: nested },
        InteropOp::IolistSize { term: bad.clone() },
        InteropOp::IolistWrite { term: bad },
        InteropOp::IolistWrite { term: binary_tail },
    ]);
    assert_eq!(results[0], Result::Size(0, 4));
    assert_eq!(results[1], Result::Bytes(0, vec![97, 98, 99, 100]));
    assert_eq!(results[2], Result::Size(2, 0));
    assert_eq!(results[3], Result::Bytes(2, Vec::new()));
    assert_eq!(results[4], Result::Bytes(0, vec![97, 98]));
}

#[test]
fn list_to_string_semantics() {
    let with_nul = proper_list(vec![
        CompareTerm::Int(97),
        CompareTerm::Int(0),
        CompareTerm::Int(98),
    ]);
    let improper = CompareTerm::List(vec![CompareTerm::Int(97)], Box::new(CompareTerm::Int(98)));
    let results = run_single(vec![
        InteropOp::ListToString { term: with_nul },
        InteropOp::ListToString {
            term: proper_list(vec![CompareTerm::Int(256)]),
        },
        InteropOp::ListToString { term: improper },
        InteropOp::ListToString {
            term: CompareTerm::Nil,
        },
    ]);
    assert_eq!(
        results[0],
        Result::FlagBytes(true, vec![97]),
        "C string truncates at NUL"
    );
    assert_eq!(results[1], Result::FlagBytes(false, Vec::new()));
    assert_eq!(results[2], Result::FlagBytes(false, Vec::new()));
    assert_eq!(results[3], Result::FlagBytes(true, Vec::new()));
}

#[test]
fn list_to_utf8_string_semantics() {
    let results = run_single(vec![
        InteropOp::ListToUtf8String {
            term: proper_list(vec![
                CompareTerm::Int(0xE9),
                CompareTerm::Int(0x20AC),
                CompareTerm::Int(0),
            ]),
        },
        InteropOp::ListToUtf8String {
            term: proper_list(vec![CompareTerm::Int(0xD800)]),
        },
        InteropOp::ListToUtf8String {
            term: proper_list(vec![CompareTerm::Int(-1)]),
        },
    ]);
    let mut expected = Vec::new();
    expected.extend_from_slice("é".as_bytes());
    expected.extend_from_slice("€".as_bytes());
    expected.push(0);
    assert_eq!(results[0], Result::Bytes(0, expected));
    assert_eq!(results[1], Result::Bytes(2, Vec::new()));
    assert_eq!(results[2], Result::Bytes(2, Vec::new()));
}

#[test]
fn term_to_string_semantics() {
    let results = run_single(vec![
        InteropOp::TermToString {
            term: CompareTerm::Binary(vec![104, 105, 0, 33]),
        },
        InteropOp::TermToString {
            term: proper_list(vec![CompareTerm::Int(104), CompareTerm::Int(105)]),
        },
        InteropOp::TermToString {
            term: CompareTerm::Int(3),
        },
        InteropOp::TermToString {
            term: CompareTerm::Atom(b"atom".to_vec()),
        },
    ]);
    assert_eq!(results[0], Result::FlagBytes(true, vec![104, 105]));
    assert_eq!(results[1], Result::FlagBytes(true, vec![104, 105]));
    assert_eq!(results[2], Result::FlagBytes(false, Vec::new()));
    assert_eq!(results[3], Result::FlagBytes(false, Vec::new()));
}

#[test]
fn chardata_conversion_semantics() {
    // Latin1 byte 0xE9 expands to the two-byte UTF-8 form of U+00E9.
    let latin1_e9 = CompareTerm::Binary(vec![0xE9]);
    // A three-byte UTF-8 euro sign cannot be represented in Latin1.
    let euro_utf8 = CompareTerm::Binary("€".as_bytes().to_vec());
    // Truncated UTF-8 sequence (lead byte only).
    let incomplete = CompareTerm::Binary(vec![0xC3]);
    let bad_codepoint = proper_list(vec![
        CompareTerm::Int(97),
        CompareTerm::Int(300),
        CompareTerm::Int(98),
    ]);
    let mixed = proper_list(vec![
        CompareTerm::Int(0x20AC),
        CompareTerm::Binary(b"a".to_vec()),
    ]);
    let results = run_single(vec![
        InteropOp::ChardataBytes {
            term: latin1_e9.clone(),
            in_encoding: 0,
            out_encoding: 1,
        },
        InteropOp::ChardataSize {
            term: latin1_e9,
            in_encoding: 0,
            out_encoding: 1,
        },
        InteropOp::ChardataSize {
            term: euro_utf8,
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataSize {
            term: incomplete,
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataSize {
            term: bad_codepoint.clone(),
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataBytes {
            term: bad_codepoint,
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataBytes {
            term: mixed,
            in_encoding: 1,
            out_encoding: 2,
        },
    ]);
    assert_eq!(
        results[0],
        Result::ChardataBytes(0, vec![0xC3, 0xA9], CompareTerm::Nil)
    );
    assert_eq!(results[1], Result::ChardataSize(0, 2, 0));
    // Error results report the converted prefix size (0 here); rest_size
    // counts heap terms of the remainder and is not pinned.
    match &results[2] {
        Result::ChardataSize(code, size, _) => {
            assert_eq!(*code, 3, "euro sign does not fit Latin1 (UnicodeError)");
            assert_eq!(*size, 0);
        }
        other => panic!("expected ChardataSize, got {other:?}"),
    }
    match &results[3] {
        Result::ChardataSize(code, size, _) => {
            assert_eq!(*code, 4, "truncated UTF-8 (UnicodeIncompleteTransform)");
            assert_eq!(*size, 0);
        }
        other => panic!("expected ChardataSize, got {other:?}"),
    }
    match &results[4] {
        Result::ChardataSize(code, _, _) => {
            assert_eq!(*code, 3, "codepoint 300 does not fit Latin1 (UnicodeError)");
        }
        other => panic!("expected ChardataSize, got {other:?}"),
    }
    match &results[5] {
        Result::ChardataBytes(code, _, _) => assert_eq!(*code, 3),
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    let mut expected_ucs4 = Vec::new();
    expected_ucs4.extend_from_slice(&0x20ACu32.to_ne_bytes());
    expected_ucs4.extend_from_slice(&0x61u32.to_ne_bytes());
    assert_eq!(
        results[6],
        Result::ChardataBytes(0, expected_ucs4, CompareTerm::Nil)
    );
}

#[test]
fn interop_direct_helpers() {
    assert!(unsafe { ffi::avm_shim_interop_direct_run() });
}

#[test]
fn chardata_error_and_rest_paths() {
    // Invalid UTF-8 bytes in a binary: error with the offending suffix kept.
    let invalid_utf8 = CompareTerm::Binary(vec![0xFF, 0x41]);
    // Incomplete UTF-8 sequence: incomplete transform with the remainder.
    let incomplete = CompareTerm::Binary(vec![0xC3]);
    // A bad element inside a list is reported through the rest callback.
    let bad_nested = proper_list(vec![
        CompareTerm::Binary(vec![b'a']),
        CompareTerm::Atom(b"bad".to_vec()),
        CompareTerm::Int(98),
    ]);
    // A binary failure inside a list exercises the fold failure unwind.
    let binary_failure = proper_list(vec![
        CompareTerm::Binary(vec![0xFF]),
        proper_list(vec![CompareTerm::Int(65)]),
        CompareTerm::Int(98),
    ]);
    let incomplete_in_list = proper_list(vec![
        CompareTerm::Binary(vec![0xC3]),
        proper_list(vec![CompareTerm::Int(97)]),
    ]);
    let incomplete_empty_rest = proper_list(vec![
        CompareTerm::Binary(vec![0xC3]),
        proper_list(vec![CompareTerm::Binary(vec![])]),
    ]);
    let results = run_single(vec![
        InteropOp::ChardataBytes {
            term: invalid_utf8,
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataBytes {
            term: incomplete,
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataBytes {
            term: bad_nested,
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataBytes {
            term: binary_failure,
            in_encoding: 1,
            out_encoding: 0,
        },
        InteropOp::ChardataBytes {
            term: incomplete_in_list,
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataBytes {
            term: incomplete_empty_rest,
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataBytes {
            term: CompareTerm::Atom(b"top".to_vec()),
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataSize {
            term: proper_list(vec![CompareTerm::Int(-1)]),
            in_encoding: 1,
            out_encoding: 1,
        },
        InteropOp::ChardataBytes {
            term: proper_list(vec![CompareTerm::Int(0x110000)]),
            in_encoding: 1,
            out_encoding: 1,
        },
    ]);
    match &results[0] {
        Result::ChardataBytes(code, bytes, rest) => {
            assert_eq!(*code, 3, "invalid UTF-8 is a UnicodeError");
            assert!(bytes.is_empty());
            assert_eq!(*rest, CompareTerm::Binary(vec![0xFF, 0x41]));
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[1] {
        Result::ChardataBytes(code, bytes, rest) => {
            assert_eq!(*code, 4, "incomplete UTF-8 is an IncompleteTransform");
            assert!(bytes.is_empty());
            assert_eq!(*rest, CompareTerm::Binary(vec![0xC3]));
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[2] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 2, "atom in chardata is badarg");
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[3] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 3);
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[4] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 3, "non-empty rest clears incomplete transform");
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[5] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 4);
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[6] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 2);
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
    match &results[7] {
        Result::ChardataSize(code, _, _) => assert_eq!(*code, 3),
        other => panic!("expected ChardataSize, got {other:?}"),
    }
    match &results[8] {
        Result::ChardataBytes(code, bytes, _) => {
            assert_eq!(*code, 3);
            assert!(bytes.is_empty());
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
}
