//! Properties for `interop.c` term lookups and string conversions.
//!
//! A generated mix of proplist/map/kv lookups and iolist/string conversions
//! runs through one shim session. Proplist keys are atoms or small integers
//! (immediates), matching the C `==` key test; maps carry sorted unique keys
//! searched with exact term comparison. String-producing operations return
//! C strings, so embedded NUL bytes truncate the shim's copy.

use atomvm_ephyra::{
    chardata_error_cases, compare_term_values, encode_interop_ops, ffi, interop_cases,
    parse_compare_desc_prefix, ChardataErrorCase, CompareTerm, InteropCase, InteropOp,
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
    Int32(i32),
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
            InteropOp::ProplistGet { .. }
            | InteropOp::ProplistGetNoDefault { .. }
            | InteropOp::MapGet { .. }
            | InteropOp::KvGet { .. } => {
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("result term must parse");
                pos += consumed;
                Result::Term(term)
            }
            InteropOp::AtomSelectInt { .. } => {
                let v = i32::from_le_bytes(out[pos..pos + 4].try_into().unwrap());
                pos += 4;
                Result::Int32(v)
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
        InteropOp::ProplistGetNoDefault { list, key } => {
            Result::Term(proplist_search(list, key, &CompareTerm::Nil))
        }
        InteropOp::AtomSelectInt {
            table,
            default_val,
            term,
        } => {
            let val = match term {
                CompareTerm::Atom(bytes) => table
                    .iter()
                    .find(|(name, _)| name == bytes)
                    .map(|&(_, v)| v)
                    .unwrap_or(*default_val),
                _ => *default_val,
            };
            Result::Int32(val)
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
    assert_eq!(results[2], Result::ChardataSize(3, 0, 4));
    assert_eq!(results[3], Result::ChardataSize(4, 0, 4));
    assert_eq!(results[4], Result::ChardataSize(3, 1, 2));
    assert_eq!(
        results[5],
        Result::ChardataBytes(
            3,
            vec![b'a'],
            proper_list(vec![CompareTerm::Int(300), CompareTerm::Int(98)]),
        )
    );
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

fn is_valid_unicode_scalar(c: i64) -> bool {
    (0..=0x10_FFFF).contains(&c) && !(0xD800..=0xDFFF).contains(&c)
}

fn decode_utf8_char(input: &[u8]) -> std::result::Result<(u32, usize), u8> {
    if input.is_empty() {
        return Err(4);
    }
    let b0 = input[0];
    if b0 < 0x80 {
        return Ok((b0 as u32, 1));
    }
    if (0xC2..=0xDF).contains(&b0) {
        if input.len() < 2 {
            return Err(4);
        }
        let b1 = input[1];
        if (b1 & 0xC0) != 0x80 {
            return Err(3);
        }
        return Ok((((b0 & 0x1F) as u32) << 6 | (b1 & 0x3F) as u32, 2));
    }
    if (0xE0..=0xEF).contains(&b0) {
        if input.len() < 2 {
            return Err(4);
        }
        let b1 = input[1];
        if (b1 & 0xC0) != 0x80 {
            return Err(3);
        }
        if b0 == 0xE0 && b1 < 0xA0 {
            return Err(3);
        }
        if b0 == 0xED && b1 >= 0xA0 {
            return Err(3);
        }
        if input.len() < 3 {
            return Err(4);
        }
        let b2 = input[2];
        if (b2 & 0xC0) != 0x80 {
            return Err(3);
        }
        let c = ((b0 & 0x0F) as u32) << 12 | ((b1 & 0x3F) as u32) << 6 | (b2 & 0x3F) as u32;
        return Ok((c, 3));
    }
    if (0xF0..=0xF4).contains(&b0) {
        if input.len() < 2 {
            return Err(4);
        }
        let b1 = input[1];
        if (b1 & 0xC0) != 0x80 {
            return Err(3);
        }
        if b0 == 0xF0 && b1 < 0x90 {
            return Err(3);
        }
        if b0 == 0xF4 && b1 >= 0x90 {
            return Err(3);
        }
        if input.len() < 3 {
            return Err(4);
        }
        let b2 = input[2];
        if (b2 & 0xC0) != 0x80 {
            return Err(3);
        }
        if input.len() < 4 {
            return Err(4);
        }
        let b3 = input[3];
        if (b3 & 0xC0) != 0x80 {
            return Err(3);
        }
        let c = ((b0 & 0x07) as u32) << 18
            | ((b1 & 0x3F) as u32) << 12
            | ((b2 & 0x3F) as u32) << 6
            | (b3 & 0x3F) as u32;
        return Ok((c, 4));
    }
    Err(3)
}

fn encode_utf8_char(c: u32, out: &mut Vec<u8>) -> bool {
    if !is_valid_unicode_scalar(c as i64) {
        return false;
    }
    let mut buf = [0u8; 4];
    let s = char::from_u32(c).unwrap().encode_utf8(&mut buf);
    out.extend_from_slice(s.as_bytes());
    true
}

fn eval_binary_chardata(
    bytes: &[u8],
    in_enc: u8,
    out_enc: u8,
) -> (u8, Vec<u8>, usize) {
    if in_enc == 0 && out_enc == 0 {
        return (0, bytes.to_vec(), bytes.len());
    }
    let mut out = Vec::new();
    let mut idx = 0usize;
    if in_enc == 0 {
        while idx < bytes.len() {
            let c = bytes[idx] as u32;
            if out_enc == 1 {
                if !encode_utf8_char(c, &mut out) {
                    return (3, out, idx);
                }
            } else {
                out.extend_from_slice(&c.to_ne_bytes());
            }
            idx += 1;
        }
        return (0, out, idx);
    }
    while idx < bytes.len() {
        match decode_utf8_char(&bytes[idx..]) {
            Ok((c, sz)) => {
                match out_enc {
                    0 => {
                        if c > 255 {
                            return (3, out, idx);
                        }
                        out.push(c as u8);
                    }
                    1 => out.extend_from_slice(&bytes[idx..idx + sz]),
                    2 => out.extend_from_slice(&c.to_ne_bytes()),
                    _ => unreachable!(),
                }
                idx += sz;
            }
            Err(code) => return (code, out, idx),
        }
    }
    (0, out, idx)
}

fn is_empty_chardata_model(term: &CompareTerm) -> bool {
    match term {
        CompareTerm::Nil => true,
        CompareTerm::Binary(b) => b.is_empty(),
        CompareTerm::List(heads, tail) => {
            heads.iter().all(is_empty_chardata_model) && is_empty_chardata_model(tail)
        }
        _ => false,
    }
}

fn list_step(term: &CompareTerm) -> Option<(&CompareTerm, CompareTerm)> {
    match term {
        CompareTerm::List(heads, tail) if !heads.is_empty() => {
            let head = &heads[0];
            let next_tail = if heads.len() == 1 {
                (**tail).clone()
            } else {
                CompareTerm::List(heads[1..].to_vec(), tail.clone())
            };
            Some((head, next_tail))
        }
        _ => None,
    }
}

fn eval_chardata(
    term: &CompareTerm,
    in_enc: u8,
    out_enc: u8,
) -> (u8, Vec<u8>, CompareTerm, u64, u64) {
    // Matches interop_chardata_fold + chardata_to_bytes{,_size}_* exactly.
    let mut badarg = false;
    let mut incomplete = false;
    let mut out = Vec::new();
    let mut rest = CompareTerm::Nil;
    let mut rest_size = 0u64;
    let apply_rest = |t: CompareTerm,
                      badarg: &mut bool,
                      incomplete: &mut bool,
                      rest: &mut CompareTerm,
                      rest_size: &mut u64| {
        if !matches!(
            t,
            CompareTerm::Binary(_) | CompareTerm::List(_, _) | CompareTerm::Nil
        ) {
            *badarg = true;
        }
        if !*badarg {
            if *incomplete && !is_empty_chardata_model(&t) {
                *incomplete = false;
            }
            *rest = CompareTerm::List(vec![rest.clone()], Box::new(t));
            *rest_size += 2;
        }
    };

    let sub_binary_heap_size = |orig_len: usize, suffix_len: usize| -> u64 {
        let term_bytes = std::mem::size_of::<usize>();
        let refc_min = term_bytes * 8; // 64 on 64-bit, 32 on 32-bit
        let sub_min = term_bytes * 2; // 16 on 64-bit, 8 on 32-bit
        if orig_len >= refc_min && suffix_len >= sub_min {
            4 // TERM_BOXED_SUB_BINARY_SIZE
        } else if suffix_len < refc_min {
            // term_binary_data_size_in_terms(suffix_len) + BINARY_HEADER_SIZE(2)
            ((suffix_len + term_bytes - 1) / term_bytes + 1 + 2) as u64
        } else {
            // TERM_BOXED_REFC_BINARY_SIZE(6) + BINARY_HEADER_SIZE(2)
            8
        }
    };

    if let CompareTerm::Binary(bytes) = term {
        let (code, converted, idx) = eval_binary_chardata(bytes, in_enc, out_enc);
        let converted_len = converted.len() as u64;
        if code != 0 {
            let suffix = bytes[idx..].to_vec();
            let err_rest_size = sub_binary_heap_size(bytes.len(), suffix.len());
            return (
                code,
                converted,
                CompareTerm::Binary(suffix),
                converted_len,
                err_rest_size,
            );
        }
        return (0, converted, CompareTerm::Nil, converted_len, 0);
    }

    if !matches!(term, CompareTerm::List(_, _) | CompareTerm::Nil) {
        apply_rest(term.clone(), &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
        return (2, Vec::new(), CompareTerm::Nil, 0, rest_size);
    }

    let mut stack: Vec<CompareTerm> = vec![term.clone()];
    let mut cur = term.clone();
    let mut tail_position = true;
    let mut fold_err = false;
    while !stack.is_empty() {
        let is_int = matches!(cur, CompareTerm::Int(_));
        let is_bin = matches!(cur, CompareTerm::Binary(_));
        if (is_int && !tail_position) || is_bin {
            if let CompareTerm::Binary(bytes) = &cur {
                let (code, converted, idx) = eval_binary_chardata(bytes, in_enc, out_enc);
                out.extend_from_slice(&converted);
                if code != 0 {
                    let suffix_len = bytes.len() - idx;
                    rest = CompareTerm::Binary(bytes[idx..].to_vec());
                    rest_size = sub_binary_heap_size(bytes.len(), suffix_len);
                    if code == 4 {
                        incomplete = true;
                    }
                    let mut t = stack.pop().unwrap();
                    while !stack.is_empty() {
                        apply_rest(t, &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
                        t = stack.pop().unwrap();
                    }
                    fold_err = true;
                    break;
                }
            } else if let CompareTerm::Int(c) = cur {
                let valid_in = is_valid_unicode_scalar(c) && (in_enc != 0 || (0..=255).contains(&c));
                if !valid_in {
                    rest = CompareTerm::Int(c);
                    let mut t = stack.pop().unwrap();
                    while !stack.is_empty() {
                        apply_rest(t, &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
                        t = stack.pop().unwrap();
                    }
                    fold_err = true;
                    break;
                }
                match out_enc {
                    0 => {
                        if c > 255 {
                            rest = CompareTerm::Int(c);
                            let mut t = stack.pop().unwrap();
                            while !stack.is_empty() {
                                apply_rest(t, &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
                                t = stack.pop().unwrap();
                            }
                            fold_err = true;
                            break;
                        }
                        out.push(c as u8);
                    }
                    1 => {
                        if !encode_utf8_char(c as u32, &mut out) {
                            rest = CompareTerm::Int(c);
                            let mut t = stack.pop().unwrap();
                            while !stack.is_empty() {
                                apply_rest(t, &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
                                t = stack.pop().unwrap();
                            }
                            fold_err = true;
                            break;
                        }
                    }
                    2 => out.extend_from_slice(&(c as u32).to_ne_bytes()),
                    _ => unreachable!(),
                }
            }
            cur = stack.pop().unwrap();
            tail_position = true;
        } else if matches!(cur, CompareTerm::Nil) {
            cur = stack.pop().unwrap();
            tail_position = true;
        } else if let Some((head, next_tail)) = list_step(&cur) {
            let head = head.clone();
            stack.push(next_tail);
            cur = head;
            tail_position = false;
        } else {
            let mut t = cur.clone();
            while !stack.is_empty() {
                apply_rest(t, &mut badarg, &mut incomplete, &mut rest, &mut rest_size);
                t = stack.pop().unwrap();
            }
            fold_err = true;
            break;
        }
    }

    if badarg {
        return (2, out.clone(), rest, out.len() as u64, rest_size);
    }
    let code = if incomplete {
        4
    } else if fold_err {
        3
    } else {
        0
    };
    let size = out.len() as u64;
    (code, out, rest, size, rest_size)
}

#[test]
fn chardata_error_and_rest_paths() {
    // Invalid UTF-8 bytes in a binary: error with the offending suffix kept.
    let invalid_utf8 = CompareTerm::Binary(vec![0xFF, 0x41]);
    // Incomplete UTF-8 sequence: incomplete transform with the remainder.
    let incomplete = CompareTerm::Binary(vec![0xC3]);
    // A valid multi-byte prefix before an error keeps the converted prefix.
    let prefix_before_error = CompareTerm::Binary(vec![0xC3, 0xA9, 0xFF, 0x41]);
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
        InteropOp::ChardataBytes {
            term: prefix_before_error,
            in_encoding: 1,
            out_encoding: 0,
        },
    ]);
    let assert_cb = |res: &Result, exp_code: u8, exp_bytes: Vec<u8>, exp_rest: CompareTerm| {
        match res {
            Result::ChardataBytes(code, bytes, rest) => {
                assert_eq!(*code, exp_code, "code mismatch: {res:?}");
                assert_eq!(*bytes, exp_bytes, "bytes mismatch: {res:?}");
                assert!(
                    exact_equal(rest, &exp_rest),
                    "rest mismatch: got {rest:?}, expected {exp_rest:?}"
                );
            }
            other => panic!("expected ChardataBytes, got {other:?}"),
        }
    };
    assert_cb(&results[0], 3, vec![], CompareTerm::Binary(vec![0xFF, 0x41]));
    assert_cb(&results[1], 4, vec![], CompareTerm::Binary(vec![0xC3]));
    assert_cb(&results[2], 2, vec![], CompareTerm::Nil);
    assert_cb(
        &results[3],
        3,
        vec![],
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![0xFF])],
            Box::new(proper_list(vec![
                proper_list(vec![CompareTerm::Int(65)]),
                CompareTerm::Int(98),
            ])),
        ),
    );
    assert_cb(
        &results[4],
        3,
        vec![],
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![0xC3])],
            Box::new(proper_list(vec![proper_list(vec![CompareTerm::Int(97)])])),
        ),
    );
    assert_cb(
        &results[5],
        4,
        vec![],
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![0xC3])],
            Box::new(proper_list(vec![proper_list(vec![CompareTerm::Binary(vec![])])])),
        ),
    );
    assert_cb(&results[6], 2, vec![], CompareTerm::Nil);
    assert_eq!(results[7], Result::ChardataSize(3, 0, 2));
    assert_cb(
        &results[8],
        3,
        vec![],
        CompareTerm::List(vec![CompareTerm::Int(0x110000)], Box::new(CompareTerm::Nil)),
    );
    assert_cb(&results[9], 3, vec![0xE9], CompareTerm::Binary(vec![0xFF, 0x41]));
}

#[ephyra::test(gen = chardata_error_cases())]
fn chardata_errors_and_rest_match_model(case: ChardataErrorCase) {
    let (exp_code, exp_bytes, exp_rest, exp_size, exp_rest_size) =
        eval_chardata(&case.term, case.in_encoding, case.out_encoding);
    let results = run_single(vec![
        InteropOp::ChardataSize {
            term: case.term.clone(),
            in_encoding: case.in_encoding,
            out_encoding: case.out_encoding,
        },
        InteropOp::ChardataBytes {
            term: case.term.clone(),
            in_encoding: case.in_encoding,
            out_encoding: case.out_encoding,
        },
    ]);
    match &results[0] {
        Result::ChardataSize(code, size, rest_size) => {
            assert_eq!(*code, exp_code, "size code mismatch for {case:?}");
            if exp_code == 2 {
                // interop_chardata_to_bytes_size returns UnicodeBadArg without writing out-params.
                assert_eq!(*size, 0, "badarg size must remain 0 for {case:?}");
                assert_eq!(*rest_size, 0, "badarg rest_size must remain 0 for {case:?}");
            } else {
                assert_eq!(*size, exp_size, "size mismatch for {case:?}");
                assert_eq!(*rest_size, exp_rest_size, "rest_size mismatch for {case:?}");
            }
        }
        other => panic!("expected ChardataSize, got {other:?}"),
    }
    match &results[1] {
        Result::ChardataBytes(code, bytes, rest) => {
            assert_eq!(*code, exp_code, "bytes code mismatch for {case:?}");
            if exp_code != 2 {
                assert_eq!(*bytes, exp_bytes, "bytes mismatch for {case:?}");
            } else {
                assert!(bytes.is_empty(), "badarg must report empty bytes for {case:?}");
            }
            assert!(
                exact_equal(rest, &exp_rest),
                "rest mismatch for {case:?}: got {rest:?}, expected {exp_rest:?}"
            );
        }
        other => panic!("expected ChardataBytes, got {other:?}"),
    }
}

fn nested_term(leaf: CompareTerm, depth: usize) -> CompareTerm {
    let mut t = leaf;
    for _ in 0..depth {
        t = CompareTerm::List(vec![t], Box::new(CompareTerm::Nil));
    }
    t
}

#[test]
fn interop_oom_sweeps_return_memory_alloc_fail_without_leaks() {
    let utf8_list = CompareTerm::List(
        (0..40)
            .map(|i| CompareTerm::Int(match i % 3 {
                0 => 0x1F600,
                1 => 0x20AC,
                _ => b'A' as i64,
            }))
            .collect(),
        Box::new(CompareTerm::Nil),
    );
    let deep_iolist = nested_term(CompareTerm::Binary(b"hello".to_vec()), 24);
    let deep_chardata = nested_term(CompareTerm::Int(0x20AC), 24);

    let cases: &[(&str, u8, CompareTerm, u8, u8)] = &[
        ("list_to_utf8_string", 0, utf8_list, 1, 1),
        ("chardata_to_bytes_size", 1, deep_chardata.clone(), 1, 1),
        ("chardata_to_bytes", 2, deep_chardata, 1, 1),
        ("iolist_size", 3, deep_iolist.clone(), 0, 0),
        ("write_iolist", 4, deep_iolist, 0, 0),
    ];

    for &(label, mode, ref term, in_enc, out_enc) in cases {
        let desc = atomvm_ephyra::encode_compare_desc(term);
        let mut saw_hit = false;
        let mut saw_oom = false;
        let mut saw_ok = false;
        for fail_at in 1..=20 {
            let mut code = 255u8;
            let mut fail_hit = false;
            let mut block_delta = 0i64;
            let ok = unsafe {
                ffi::avm_shim_interop_oom_sweep_run(
                    mode,
                    desc.as_ptr(),
                    desc.len(),
                    in_enc,
                    out_enc,
                    fail_at,
                    &mut code,
                    &mut fail_hit,
                    &mut block_delta,
                )
            };
            assert!(ok, "interop oom shim failed label={label} fail_at={fail_at}");
            assert_eq!(block_delta, 0, "leak label={label} fail_at={fail_at}");
            saw_hit |= fail_hit;
            if fail_hit {
                assert_eq!(
                    code, 1,
                    "expected InteropMemoryAllocFail (1) on OOM for label={label} fail_at={fail_at}, got {code}"
                );
                saw_oom = true;
            } else {
                assert_eq!(code, 0, "expected Ok (0) for label={label} fail_at={fail_at}, got {code}");
                saw_ok = true;
            }
        }
        assert!(saw_hit, "OOM never triggered for label={label}");
        assert!(saw_oom, "OOM code never returned for label={label}");
        assert!(saw_ok, "Ok never returned for label={label}");
    }
}
