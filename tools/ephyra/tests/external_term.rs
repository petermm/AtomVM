//! Properties for `src/libAtomVM/external_term.c` serialization and validation.

use atomvm_ephyra::{
    encode_compare_desc, encode_external_port_desc, encode_external_ref_desc,
    encode_process_ref_desc, encode_unresolved_fun_desc, external_binary_roots_cases,
    external_const_literal_cases, external_safe_cases, external_term_cases, ffi,
    parse_compare_desc, parse_compare_desc_prefix, raw_external_cases, CompareTerm,
    ExternalBinaryRootsCase, ExternalConstLiteralCase, ExternalSafeCase, ExternalTermCase,
    RawExternalCase,
};

const OUT_CAP: usize = 16384;

fn desc_int(value: i64) -> Vec<u8> {
    let mut desc = vec![1];
    desc.extend_from_slice(&value.to_le_bytes());
    desc
}

fn roundtrip_desc(desc: &[u8]) -> Vec<u8> {
    let mut out = vec![0u8; OUT_CAP];
    let mut len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_external_roundtrip(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut len,
        )
    };
    assert!(ok, "desc={desc:?}");
    assert!(len > 0 && len <= out.len());
    out.truncate(len);
    out
}

fn validate_raw(bytes: &[u8]) -> (bool, usize) {
    let mut required_heap = usize::MAX;
    let mut required_stack = usize::MAX;
    let mut bytes_read = usize::MAX;
    let valid = unsafe {
        ffi::avm_shim_external_validate_raw(
            bytes.as_ptr(),
            bytes.len(),
            &mut required_heap,
            &mut required_stack,
            &mut bytes_read,
        )
    };
    if valid {
        assert!(required_stack >= 1);
        assert!(bytes_read <= bytes.len());
    }
    (valid, bytes_read)
}

#[ephyra::test(gen = external_term_cases())]
fn external_term_roundtrip_matches_serialized_bytes(case: ExternalTermCase) {
    let mut out = vec![0u8; OUT_CAP];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_external_roundtrip(
            case.desc.as_ptr(),
            case.desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "desc={:?}", case.desc);
    assert!(out_len > 0 && out_len <= out.len());
    let serialized = &out[..out_len];

    let (valid, bytes_read) = validate_raw(serialized);
    assert!(valid, "desc={:?} serialized={:?}", case.desc, serialized);
    assert_eq!(
        bytes_read, out_len,
        "desc={:?} serialized={:?}",
        case.desc, serialized
    );

    // Every proper prefix is missing part of the top-level term, so the
    // validator must reject it without reading past the supplied length.
    for cut in 0..out_len {
        let (prefix_valid, _) = validate_raw(&serialized[..cut]);
        assert!(
            !prefix_valid,
            "cut={cut} desc={:?} serialized={:?}",
            case.desc, serialized
        );
    }

    // Round-tripped bytes must decode back to the exact input descriptor
    // (with unused trailing bits in bitstrings masked to zero and list tails flattened).
    fn normalize_term(term: CompareTerm) -> CompareTerm {
        match term {
            CompareTerm::Bitstring { mut bytes, bits } => {
                let rem = bits % 8;
                if rem != 0 {
                    if let Some(last) = bytes.last_mut() {
                        *last &= 0xFFu8 << (8 - rem);
                    }
                }
                CompareTerm::Bitstring { bytes, bits }
            }
            CompareTerm::Tuple(items) => {
                CompareTerm::Tuple(items.into_iter().map(normalize_term).collect())
            }
            CompareTerm::List(heads, tail) => {
                let mut flat: Vec<CompareTerm> = heads.into_iter().map(normalize_term).collect();
                let mut cur = normalize_term(*tail);
                while let CompareTerm::List(more, next_tail) = cur {
                    flat.extend(more);
                    cur = *next_tail;
                }
                CompareTerm::List(flat, Box::new(cur))
            }
            CompareTerm::Map(entries) => CompareTerm::Map(
                entries
                    .into_iter()
                    .map(|(k, v)| (normalize_term(k), normalize_term(v)))
                    .collect(),
            ),
            other => other,
        }
    }
    if let Some(input_term) = atomvm_ephyra::parse_compare_desc(&case.desc) {
        let run = run_safe(serialized, false);
        assert!(run.validate_ok, "serialized={serialized:?}");
        assert_eq!(run.bytes_read, out_len as u64);
        assert_eq!(
            run.descriptor.map(|d| d.map(normalize_term)),
            Some(Some(normalize_term(input_term))),
            "roundtrip mismatch desc={:?} serialized={serialized:?}",
            case.desc
        );
    }
}

#[ephyra::test(gen = raw_external_cases())]
fn external_term_validation_handles_arbitrary_bytes(case: RawExternalCase) {
    let mut required_heap = usize::MAX;
    let mut required_stack = usize::MAX;
    let mut bytes_read = usize::MAX;
    let valid = unsafe {
        ffi::avm_shim_external_validate_raw(
            case.bytes.as_ptr(),
            case.bytes.len(),
            &mut required_heap,
            &mut required_stack,
            &mut bytes_read,
        )
    };
    if valid {
        assert!(bytes_read <= case.bytes.len(), "bytes={:?}", case.bytes);
        assert!(required_stack >= 1, "bytes={:?}", case.bytes);
        let mut out = vec![0u8; 1 << 16];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_external_safe_run(
                case.bytes.as_ptr(),
                case.bytes.len(),
                false,
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        };
        assert!(ok, "safe_run failed for valid bytes={:?}", case.bytes);
        assert_eq!(out[0], 1);
        let safe_bytes_read = u64::from_le_bytes(out[1..9].try_into().unwrap());
        assert_eq!(safe_bytes_read, bytes_read as u64);
    }
    if case.bytes.is_empty() {
        assert!(!valid);
    }
}

fn read_u64le(bytes: &[u8], pos: &mut usize) -> u64 {
    let value = u64::from_le_bytes(bytes[*pos..*pos + 8].try_into().unwrap());
    *pos += 8;
    value
}

struct SafeRun {
    validate_ok: bool,
    bytes_read: u64,
    descriptor: Option<Option<CompareTerm>>,
    atoms_changed: bool,
}

fn run_safe(body: &[u8], safe: bool) -> SafeRun {
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_safe_run(
            body.as_ptr(),
            body.len(),
            safe,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "external safe shim failed: body={body:?} safe={safe}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let validate_ok = out[pos] != 0;
    pos += 1;
    let mut bytes_read = 0;
    let mut descriptor = None;
    if validate_ok {
        bytes_read = read_u64le(&out, &mut pos);
        assert_eq!(out[pos], 1, "required_stack must be nonzero");
        pos += 1;
        let has_desc = out[pos] != 0;
        pos += 1;
        if has_desc {
            let (term, used) = parse_compare_desc_prefix(&out[pos..])
                .unwrap_or_else(|| panic!("invalid decoded descriptor: body={body:?}"));
            pos += used;
            descriptor = Some(Some(term));
        } else {
            descriptor = Some(None);
        }
    }
    let atoms_changed = out[pos] != 0;
    pos += 1;
    assert_eq!(pos, out.len(), "trailing shim output: {out:?}");
    SafeRun {
        validate_ok,
        bytes_read,
        descriptor,
        atoms_changed,
    }
}

#[ephyra::test(gen = external_safe_cases())]
fn external_term_safe_mode_matches_model(case: ExternalSafeCase) {
    let run = run_safe(&case.body, case.safe);
    assert_eq!(
        run.validate_ok, case.expect_validate_ok,
        "case={case:?} run_validate={}",
        run.validate_ok
    );
    assert_eq!(run.atoms_changed, case.expect_atoms_changed, "case={case:?}");
    if run.validate_ok {
        assert_eq!(run.bytes_read, case.body.len() as u64, "case={case:?}");
        if case.expect_decode_ok {
            assert_eq!(
                run.descriptor,
                Some(Some(case.expected_term.clone().expect("expected term"))),
                "case={case:?}"
            );
        } else {
            assert_eq!(run.descriptor, Some(None), "case={case:?}");
        }
    } else {
        assert!(!case.expect_decode_ok, "case={case:?}");
        assert_eq!(run.descriptor, None, "case={case:?}");
    }
}

fn validate_term_desc_at(bytes: &[u8], pos: &mut usize, depth: usize) -> bool {
    if depth > 64 {
        return false;
    }
    let Some(&tag) = bytes.get(*pos) else {
        return false;
    };
    *pos += 1;
    let take = |pos: &mut usize, n: usize| -> Option<&[u8]> {
        let end = pos.checked_add(n)?;
        let slice = bytes.get(*pos..end)?;
        *pos = end;
        Some(slice)
    };
    let take_u16 = |pos: &mut usize| -> Option<usize> {
        let s = bytes.get(*pos..pos.checked_add(2)?)?;
        *pos += 2;
        Some(u16::from_le_bytes([s[0], s[1]]) as usize)
    };
    match tag {
        0 => true,                                      // NIL
        1 | 3 | 10 | 11 | 12 => take(pos, 8).is_some(), // INT, FLOAT, REF, PID, PORT
        2 => {
            // BIGINT: u8 bytes_len, u8 sign, bytes_len bytes
            let Some(&len) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1;
            let Some(&sign) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1;
            sign <= 1 && take(pos, len as usize).is_some()
        }
        4 => take_u16(pos).is_some_and(|len| take(pos, len).is_some()), // BINARY
        5 => {
            // BITSTRING: u8 trailing_bits, u16le byte_len, byte_len bytes
            let Some(&trailing) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1;
            (1..=7).contains(&trailing)
                && take_u16(pos).is_some_and(|len| len > 0 && take(pos, len).is_some())
        }
        6 => {
            let Some(arity) = take_u16(pos) else {
                return false;
            };
            arity <= 1024 && (0..arity).all(|_| validate_term_desc_at(bytes, pos, depth + 1))
        }
        7 => {
            let Some(count) = take_u16(pos) else {
                return false;
            };
            count <= 4096
                && (0..count).all(|_| validate_term_desc_at(bytes, pos, depth + 1))
                && validate_term_desc_at(bytes, pos, depth + 1)
        }
        8 => {
            let Some(&size) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1;
            size <= 32
                && (0..size).all(|_| {
                    validate_term_desc_at(bytes, pos, depth + 1)
                        && validate_term_desc_at(bytes, pos, depth + 1)
                })
        }
        9 => take_u16(pos).is_some_and(|len| len <= 4095 && take(pos, len).is_some()), // ATOM
        13 => true,                                                                    // DIST_HANDLE
        18 => take(pos, 1).is_some(),                                                  // FUN
        _ => false,
    }
}

fn validate_term_desc_prefix(bytes: &[u8]) -> Option<usize> {
    let mut pos = 0usize;
    validate_term_desc_at(bytes, &mut pos, 0).then_some(pos)
}

#[ephyra::test(gen = raw_external_cases())]
fn external_term_safe_arbitrary_bytes_are_safe(case: RawExternalCase) {
    for safe in [false, true] {
        let mut out = vec![0u8; 1 << 16];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_external_safe_run(
                case.bytes.as_ptr(),
                case.bytes.len(),
                safe,
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        };
        assert!(ok, "external safe shim failed: body={:?} safe={safe}", case.bytes);
        out.truncate(out_len);
        let mut pos = 0usize;
        let validate_ok = out[pos] != 0;
        pos += 1;
        if !validate_ok {
            assert_eq!(out, vec![0, 0], "case={:?} safe={safe}", case.bytes);
            continue;
        }
        let bytes_read = read_u64le(&out, &mut pos);
        assert!(
            bytes_read <= case.bytes.len() as u64,
            "bytes_read={bytes_read} > len={} case={:?} safe={safe}",
            case.bytes.len(),
            case.bytes
        );
        assert_eq!(out[pos], 1, "required_stack must be nonzero");
        pos += 1;
        let has_desc = out[pos] != 0;
        pos += 1;
        if has_desc {
            let used = validate_term_desc_prefix(&out[pos..])
                .unwrap_or_else(|| panic!("invalid decoded descriptor: body={:?} safe={safe}", case.bytes));
            pos += used;
        }
        let atoms_changed = out[pos] != 0;
        pos += 1;
        assert_eq!(pos, out.len(), "trailing shim output: {out:?}");
        if safe {
            assert!(
                !atoms_changed,
                "safe mode mutated atom table: case={:?}",
                case.bytes
            );
        }
    }
}

struct BinaryRootsRun {
    valid: bool,
    bytes_read: u64,
    result: Option<CompareTerm>,
    root0: CompareTerm,
    root1: CompareTerm,
    root0_changed: bool,
    root1_changed: bool,
}

fn run_binary_roots(case: &ExternalBinaryRootsCase) -> BinaryRootsRun {
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_binary_roots_run(
            case.data.as_ptr(),
            case.data.len(),
            case.offset,
            case.extra_desc.as_ptr(),
            case.extra_desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "binary roots shim failed: {case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let valid = out[pos] != 0;
    pos += 1;
    let bytes_read = read_u64le(&out, &mut pos);
    let mut result = None;
    if valid {
        let (term, used) = parse_compare_desc_prefix(&out[pos..])
            .unwrap_or_else(|| panic!("invalid result descriptor: {case:?}"));
        pos += used;
        result = Some(term);
    }
    let (root0, used) = parse_compare_desc_prefix(&out[pos..]).expect("root0 descriptor");
    pos += used;
    let (root1, used) = parse_compare_desc_prefix(&out[pos..]).expect("root1 descriptor");
    pos += used;
    let root0_changed = out[pos] != 0;
    let root1_changed = out[pos + 1] != 0;
    pos += 2;
    assert_eq!(pos, out.len(), "trailing shim output");
    BinaryRootsRun {
        valid,
        bytes_read,
        result,
        root0,
        root1,
        root0_changed,
        root1_changed,
    }
}

#[ephyra::test(gen = external_binary_roots_cases())]
fn external_term_from_binary_with_roots_matches_model(case: ExternalBinaryRootsCase) {
    let run = run_binary_roots(&case);
    let expected_extra = parse_compare_desc(&case.extra_desc).expect("valid extra desc");
    assert_eq!(run.root0, CompareTerm::Binary(case.data.clone()));
    assert_eq!(run.root1, expected_extra);
    match &case.expected_term {
        Some(expected) => {
            assert!(run.valid, "valid binary term must decode: {case:?}");
            assert_eq!(run.result.as_ref(), Some(expected), "case={case:?}");
            assert_eq!(
                run.bytes_read,
                case.expected_bytes_read.unwrap(),
                "case={case:?}"
            );
            assert!(
                run.root0_changed && run.root1_changed,
                "GC must relocate roots: {case:?}"
            );
        }
        None => {
            assert!(!run.valid, "invalid case must fail: {case:?}");
            assert_eq!(run.result, None);
            assert_eq!(run.bytes_read, u64::MAX, "case={case:?}");
        }
    }
}

struct ConstLiteralRun {
    valid: bool,
    term: Option<CompareTerm>,
    points_into_input: bool,
}

fn run_const_literal(literal: &[u8]) -> ConstLiteralRun {
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_const_literal_run(
            literal.as_ptr(),
            literal.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "const literal shim failed: literal={literal:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let valid = out[pos] != 0;
    pos += 1;
    if !valid {
        assert_eq!(pos, out.len());
        return ConstLiteralRun {
            valid: false,
            term: None,
            points_into_input: false,
        };
    }
    let (term, used) = parse_compare_desc_prefix(&out[pos..])
        .unwrap_or_else(|| panic!("invalid const literal descriptor: {literal:?}"));
    pos += used;
    let points_into_input = out[pos] != 0;
    pos += 1;
    assert_eq!(pos, out.len(), "trailing shim output");
    ConstLiteralRun {
        valid: true,
        term: Some(term),
        points_into_input,
    }
}

#[ephyra::test(gen = external_const_literal_cases())]
fn external_term_from_const_literal_matches_model(case: ExternalConstLiteralCase) {
    let run = run_const_literal(&case.literal);
    match &case.expected_term {
        Some(expected) => {
            assert!(run.valid, "valid literal must decode: {case:?}");
            assert_eq!(run.term.as_ref(), Some(expected), "case={case:?}");
            assert_eq!(
                run.points_into_input, case.expect_points_into_input,
                "case={case:?}"
            );
        }
        None => {
            assert!(!run.valid, "malformed literal must fail: {case:?}");
            assert_eq!(run.term, None);
        }
    }
}

#[ephyra::test(gen = external_term_cases())]
fn external_term_to_binary_matches_raw_serializer(case: ExternalTermCase) {
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_to_binary_run(
            case.desc.as_ptr(),
            case.desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "to-binary shim failed: desc={:?}", case.desc);
    out.truncate(out_len);
    assert_eq!(out[0], 1, "term_to_binary must succeed: {:?}", case.desc);
    let mut pos = 1usize;
    let size = read_u64le(&out, &mut pos) as usize;
    let bytes = &out[pos..pos + size];
    pos += size;
    assert_eq!(pos, out.len(), "trailing shim output");
    let raw = roundtrip_desc(&case.desc);
    let mut expected = vec![131];
    expected.extend_from_slice(&raw);
    assert_eq!(bytes, expected.as_slice(), "desc={:?}", case.desc);
}

#[test]
fn external_term_known_encodings() {
    assert_eq!(roundtrip_desc(&[0]), vec![106]);

    assert_eq!(roundtrip_desc(&desc_int(0)), vec![97, 0]);
    assert_eq!(roundtrip_desc(&desc_int(255)), vec![97, 255]);
    assert_eq!(roundtrip_desc(&desc_int(256)), vec![98, 0, 0, 1, 0]);
    assert_eq!(
        roundtrip_desc(&desc_int(-1)),
        vec![98, 0xFF, 0xFF, 0xFF, 0xFF]
    );
    assert_eq!(
        roundtrip_desc(&desc_int(i32::MIN as i64)),
        vec![98, 0x80, 0, 0, 0]
    );
    let mut max_big = vec![110, 8, 0];
    max_big.extend_from_slice(&[0xFF; 7]);
    max_big.push(0x7F);
    assert_eq!(roundtrip_desc(&desc_int(i64::MAX)), max_big);

    let mut float_desc = vec![3];
    float_desc.extend_from_slice(&1.0f64.to_bits().to_le_bytes());
    assert_eq!(
        roundtrip_desc(&float_desc),
        vec![70, 0x3F, 0xF0, 0, 0, 0, 0, 0, 0]
    );

    assert_eq!(roundtrip_desc(&[4, 0, 0]), vec![109, 0, 0, 0, 0]);
    assert_eq!(
        roundtrip_desc(&[4, 1, 0, 0xAA]),
        vec![109, 0, 0, 0, 1, 0xAA]
    );

    // Bits below the declared trailing-bit count are masked on the wire.
    assert_eq!(
        roundtrip_desc(&[5, 3, 1, 0, 0xA5]),
        vec![77, 0, 0, 0, 1, 3, 0xA0]
    );

    let mut tuple_desc = vec![6, 2, 0];
    tuple_desc.extend_from_slice(&desc_int(1));
    tuple_desc.extend_from_slice(&desc_int(2));
    assert_eq!(roundtrip_desc(&tuple_desc), vec![104, 2, 97, 1, 97, 2]);

    let mut string_list_desc = vec![7, 2, 0];
    string_list_desc.extend_from_slice(&desc_int(1));
    string_list_desc.extend_from_slice(&desc_int(2));
    string_list_desc.push(0);
    assert_eq!(roundtrip_desc(&string_list_desc), vec![107, 0, 2, 1, 2]);

    let mut int_list_desc = vec![7, 2, 0];
    int_list_desc.extend_from_slice(&desc_int(256));
    int_list_desc.extend_from_slice(&desc_int(-1));
    int_list_desc.push(0);
    assert_eq!(
        roundtrip_desc(&int_list_desc),
        vec![108, 0, 0, 0, 2, 98, 0, 0, 1, 0, 98, 0xFF, 0xFF, 0xFF, 0xFF, 106]
    );

    let mut map_desc = vec![8, 1];
    map_desc.extend_from_slice(&desc_int(1));
    map_desc.extend_from_slice(&desc_int(2));
    assert_eq!(
        roundtrip_desc(&map_desc),
        vec![116, 0, 0, 0, 1, 97, 1, 97, 2]
    );
    assert_eq!(roundtrip_desc(&[8, 0]), vec![116, 0, 0, 0, 0]);
}

#[test]
fn external_term_special_values_roundtrip() {
    let mut short_atom = vec![9];
    short_atom.extend_from_slice(&2u16.to_le_bytes());
    short_atom.extend_from_slice(b"hi");
    assert_eq!(roundtrip_desc(&short_atom), vec![119, 2, b'h', b'i']);

    // Atoms have up to 255 characters, but can have more bytes
    let long_atom_bytes = "é".repeat(150).into_bytes();
    let mut long_atom = vec![9];
    long_atom.extend_from_slice(&(long_atom_bytes.len() as u16).to_le_bytes());
    long_atom.extend_from_slice(&long_atom_bytes);
    let serialized = roundtrip_desc(&long_atom);
    assert_eq!(serialized[0], 118);
    assert_eq!(&serialized[1..3], &[0x01, 0x2C]);
    assert_eq!(&serialized[3..], long_atom_bytes.as_slice());

    let too_long = [&[9, 0, 1][..], &[b'a'; 256]].concat();
    let mut out = [0u8; 512];
    let mut len = 0;
    let decoded = unsafe {
        ffi::avm_shim_external_roundtrip(
            too_long.as_ptr(),
            too_long.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut len,
        )
    };
    assert!(!decoded);

    let nonode_wire = wire_small_atom(b"nonode@nohost");
    let mut ref_desc = vec![10];
    ref_desc.extend_from_slice(&0x1122_3344_5566_7788u64.to_le_bytes());
    let ref_ser = roundtrip_desc(&ref_desc);
    assert_eq!(
        ref_ser,
        wire_newer_reference(2, &nonode_wire, 0, &[0x1122_3344, 0x5566_7788])
    );

    let mut pid_desc = vec![11];
    pid_desc.extend_from_slice(&0x0123_4567u64.to_le_bytes());
    let pid_ser = roundtrip_desc(&pid_desc);
    assert_eq!(pid_ser, wire_pid(&nonode_wire, 0x0123_4567, 0, 0));

    let mut port_desc = vec![12];
    port_desc.extend_from_slice(&0x0765_4321u64.to_le_bytes());
    let port_ser = roundtrip_desc(&port_desc);
    assert_eq!(port_ser, wire_port(&nonode_wire, 0x0765_4321, 0));
}

#[test]
fn external_term_roundtrip_handles_refc_backed_binaries() {
    // Binaries at or above REFC_BINARY_MIN live behind a refc in heap by
    // default; exercise sizes around both 32-bit (32) and 64-bit (64) limits.
    for len in [0usize, 31, 32, 63, 64, 65, 127, 255, 1024] {
        let data: Vec<u8> = (0..len).map(|i| (i as u8).wrapping_mul(37) ^ 0x5A).collect();
        let mut desc = vec![4];
        desc.extend_from_slice(&(len as u16).to_le_bytes());
        desc.extend_from_slice(&data);
        let serialized = roundtrip_desc(&desc);
        let mut expected = vec![109];
        expected.extend_from_slice(&(len as u32).to_be_bytes());
        expected.extend_from_slice(&data);
        assert_eq!(serialized, expected, "len={len}");
    }
}

#[test]
fn external_term_validation_rejects_malformed_buffers() {
    let mut too_large_big = vec![110, 33, 0];
    too_large_big.extend_from_slice(&[1; 33]);
    let invalid: &[&[u8]] = &[
        &[],
        &[97],
        &[98, 0, 0],
        &[110],
        &[110, 8],
        &[110, 8, 0, 1],
        &too_large_big,
        &[109, 0, 0, 0, 1],
        &[77, 0, 0, 0, 0, 8],
        &[77, 0, 0, 0, 1, 0, 0xAA],
        &[77, 0, 0, 0, 1, 9, 0xAA],
        &[104, 2, 97, 1],
        &[108, 0, 0, 0, 1, 97, 1],
        &[116, 0, 0, 0, 1, 97, 1],
        &[100, 0, 2, 65],
    ];
    for bytes in invalid {
        let (valid, _) = validate_raw(bytes);
        assert!(!valid, "bytes={bytes:?}");
    }

    let (valid, bytes_read) = validate_raw(&[97, 0]);
    assert!(valid);
    assert_eq!(bytes_read, 2);
}


#[test]
fn external_term_roundtrips_funs_and_reference_kinds() {
    let nonode_wire = wire_small_atom(b"nonode@nohost");
    let ephyra_wire = wire_small_atom(b"ephyra@nohost");

    let external_pid = encode_compare_desc(&CompareTerm::ExternalPid);
    let ser = roundtrip_desc(&external_pid);
    assert_eq!(ser, wire_pid(&ephyra_wire, 77, 1, 7));
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    let run = run_safe(&ser, false);
    assert_eq!(
        run.descriptor,
        Some(Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_pid".to_vec()),
            CompareTerm::Atom(b"ephyra@nohost".to_vec()),
            CompareTerm::Int(77),
            CompareTerm::Int(1),
            CompareTerm::Int(7),
        ])))
    );

    let external_fun = encode_compare_desc(&CompareTerm::Fun(2));
    let ser = roundtrip_desc(&external_fun);
    let mut expected_ef = vec![113];
    expected_ef.extend_from_slice(&wire_small_atom(b"erlang"));
    expected_ef.extend_from_slice(&wire_small_atom(b"self"));
    expected_ef.extend_from_slice(&[97, 2]);
    assert_eq!(ser, expected_ef);
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_fun".to_vec()),
            CompareTerm::Atom(b"erlang".to_vec()),
            CompareTerm::Atom(b"self".to_vec()),
            CompareTerm::Int(2),
        ])))
    );

    // Unresolved NEW_FUN_EXT with 0 free vars and with non-empty free vars
    // (verifies serialize_simple_term writes arity - num_free).
    for free in [&[][..], &[CompareTerm::Int(42), CompareTerm::Atom(b"ok".to_vec())][..]] {
        let local_fun = encode_unresolved_fun_desc(b"mod", 5, 2, 7, 9, free);
        let ser = roundtrip_desc(&local_fun);
        assert_eq!(ser[0], 112);
        assert_eq!(ser[5], 2, "NEW_FUN_EXT arity byte must stay 2 for free={free:?}");
        let mut expected_lf = Vec::new();
        let mut body = Vec::new();
        body.push(2u8); // arity
        body.extend_from_slice(&[0u8; 16]); // uniq
        body.extend_from_slice(&5u32.to_be_bytes()); // index
        body.extend_from_slice(&(free.len() as u32).to_be_bytes()); // num_free
        body.extend_from_slice(&wire_small_atom(b"mod"));
        body.extend_from_slice(&[97, 7]); // old_index
        body.extend_from_slice(&[97, 9]); // old_uniq
        body.extend_from_slice(&wire_pid(&nonode_wire, 0, 0, 0));
        for v in free {
            match v {
                CompareTerm::Int(i) => body.extend_from_slice(&[97, *i as u8]),
                CompareTerm::Atom(a) => body.extend_from_slice(&wire_small_atom(a)),
                _ => unreachable!(),
            }
        }
        let size = (4 + body.len()) as u32;
        expected_lf.push(112);
        expected_lf.extend_from_slice(&size.to_be_bytes());
        expected_lf.extend_from_slice(&body);
        assert_eq!(ser, expected_lf, "free={free:?}");
        assert_eq!(validate_raw(&ser), (true, ser.len()));
        assert_eq!(
            run_safe(&ser, false).descriptor,
            Some(Some(CompareTerm::Tuple(vec![
                CompareTerm::Atom(b"fun".to_vec()),
                CompareTerm::Atom(b"mod".to_vec()),
                CompareTerm::Int(5),
                CompareTerm::Int(2),
            ])))
        );
    }

    let process_ref = encode_process_ref_desc(0x1122_3344_5566_7788, 42);
    let ser = roundtrip_desc(&process_ref);
    assert_eq!(
        ser,
        wire_newer_reference(3, &nonode_wire, 0, &[0x1122_3344, 0x5566_7788, 42])
    );
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Ref(0x1122_3344_5566_7788)))
    );

    let external_port = encode_external_port_desc(false, 0x1234_5678_9abc, 7);
    let ser = roundtrip_desc(&external_port);
    assert_eq!(ser, wire_port(&ephyra_wire, 0x1234_5678_9abc, 7));
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_port".to_vec()),
            CompareTerm::Atom(b"ephyra@nohost".to_vec()),
            CompareTerm::Int(0x1234_5678_9abc),
            CompareTerm::Int(7),
        ])))
    );

    let local_node_port = encode_external_port_desc(true, 5, 0);
    let ser = roundtrip_desc(&local_node_port);
    assert_eq!(ser, wire_port(&nonode_wire, 5, 0));
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Port(5)))
    );

    let external_ref = encode_external_ref_desc(false, 7, &[1, 2, 3]);
    let ser = roundtrip_desc(&external_ref);
    assert_eq!(ser, wire_newer_reference(3, &ephyra_wire, 7, &[1, 2, 3]));
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_ref".to_vec()),
            CompareTerm::Atom(b"ephyra@nohost".to_vec()),
            CompareTerm::Int(7),
            CompareTerm::Int(3),
            CompareTerm::Int(1),
            CompareTerm::Int(2),
            CompareTerm::Int(3),
        ])))
    );

    let external_ref4 = encode_external_ref_desc(false, 7, &[1, 2, 3, 4]);
    let ser = roundtrip_desc(&external_ref4);
    assert_eq!(ser, wire_newer_reference(4, &ephyra_wire, 7, &[1, 2, 3, 4]));
    assert_eq!(validate_raw(&ser), (true, ser.len()));
    assert_eq!(
        run_safe(&ser, false).descriptor,
        Some(Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_ref".to_vec()),
            CompareTerm::Atom(b"ephyra@nohost".to_vec()),
            CompareTerm::Int(7),
            CompareTerm::Int(4),
            CompareTerm::Int(1),
            CompareTerm::Int(2),
            CompareTerm::Int(3),
            CompareTerm::Int(4),
        ])))
    );
}

fn wire_small_atom(name: &[u8]) -> Vec<u8> {
    let mut out = vec![119, name.len() as u8];
    out.extend_from_slice(name);
    out
}

fn wire_atom_latin1(name: &[u8]) -> Vec<u8> {
    let mut out = vec![100];
    out.extend_from_slice(&(name.len() as u16).to_be_bytes());
    out.extend_from_slice(name);
    out
}

fn wire_newer_reference(len: u16, node: &[u8], creation: u32, words: &[u32]) -> Vec<u8> {
    let mut out = vec![90];
    out.extend_from_slice(&len.to_be_bytes());
    out.extend_from_slice(node);
    out.extend_from_slice(&creation.to_be_bytes());
    for word in words {
        out.extend_from_slice(&word.to_be_bytes());
    }
    out
}

fn wire_pid(node: &[u8], number: u32, serial: u32, creation: u32) -> Vec<u8> {
    let mut out = vec![88];
    out.extend_from_slice(node);
    out.extend_from_slice(&number.to_be_bytes());
    out.extend_from_slice(&serial.to_be_bytes());
    out.extend_from_slice(&creation.to_be_bytes());
    out
}

fn wire_port(node: &[u8], number: u64, creation: u32) -> Vec<u8> {
    let mut out = vec![120];
    out.extend_from_slice(node);
    out.extend_from_slice(&number.to_be_bytes());
    out.extend_from_slice(&creation.to_be_bytes());
    out
}

#[test]
fn external_term_malformed_special_terms() {
    // ATOM_EXT with more than 255 bytes passes sizing but fails decoding.
    let long_latin1 = wire_atom_latin1(&[b'a'; 256]);
    let run = run_safe(&long_latin1, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    // Invalid UTF-8 in both atom encodings.
    for mut body in [vec![118, 0, 1, 0xFF], vec![119, 1, 0xFF]] {
        let run = run_safe(&body, false);
        assert!(run.validate_ok, "body={body:?}");
        assert_eq!(run.descriptor, Some(None));
        body.clear();
    }
    // A valid UTF-8 atom with more than 255 characters expands past the limit.
    let mut long_utf8 = vec![118];
    let name = "é".repeat(260).into_bytes();
    long_utf8.extend_from_slice(&(name.len() as u16).to_be_bytes());
    long_utf8.extend_from_slice(&name);
    let run = run_safe(&long_utf8, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));

    // EXPORT_EXT with an invalid atom in the module or function position.
    for bad_atom_pos in [0usize, 1] {
        let mut body = vec![113];
        for i in 0..3 {
            if i == bad_atom_pos {
                body.extend_from_slice(&[119, 1, 0xFF]);
            } else if i == 2 {
                body.extend_from_slice(&[97, 0]);
            } else {
                body.extend_from_slice(&wire_small_atom(b"mod"));
            }
        }
        let run = run_safe(&body, false);
        assert!(run.validate_ok, "pos={bad_atom_pos} body={body:?}");
        assert_eq!(run.descriptor, Some(None));
    }

    // Non-local pid and port with the nonode@nohost node reject serial or
    // creation, or a port number that does not fit a local id.
    let nonode = wire_small_atom(b"nonode@nohost");
    let body = wire_pid(&nonode, 5, 1, 0);
    let run = run_safe(&body, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    let body = wire_pid(&nonode, 5, 0, 1);
    let run = run_safe(&body, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    let body = wire_port(&nonode, 1 << 28, 0);
    let run = run_safe(&body, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    let body = wire_port(&nonode, 5, 1);
    let run = run_safe(&body, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    // Nice local pid and port values decode.
    let run = run_safe(&wire_pid(&nonode, 5, 0, 0), false);
    assert_eq!(run.descriptor, Some(Some(CompareTerm::Pid(5))));
    let run = run_safe(&wire_port(&nonode, 5, 0), false);
    assert_eq!(run.descriptor, Some(Some(CompareTerm::Port(5))));

    // Invalid reference node tags and invalid node atoms.
    let bad = wire_newer_reference(2, &[97, 0], 0, &[0, 0]);
    assert!(!validate_raw(&bad).0);
    let invalid_node = wire_newer_reference(2, &[119, 1, 0xFF], 0, &[0, 0]);
    let run = run_safe(&invalid_node, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    let huge_pid = wire_newer_reference(3, &nonode, 0, &[0, 1, 0]);
    let run = run_safe(&huge_pid, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));

    // A resource reference with no matching resource type becomes a plain
    // local reference (ref ticks = 1 on a fresh GlobalContext).
    let resource_ref = wire_newer_reference(
        4,
        &nonode,
        0,
        &[0x1234_5678, 0x9ABC_DEF0, 0x1111_2222, 0x3333_4444],
    );
    let run = run_safe(&resource_ref, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(Some(CompareTerm::Ref(1))));

    // A NEW_FUN_EXT with invalid module atom bytes and a valid header.
    let local_fun = encode_unresolved_fun_desc(b"mod", 0, 1, 0, 0, &[]);
    let serialized = roundtrip_desc(&local_fun);
    let mut bad_module = serialized.clone();
    let mod_pos = bad_module
        .windows(3)
        .position(|window| window == b"mod")
        .expect("module bytes");
    bad_module[mod_pos] = 0xFF;
    let run = run_safe(&bad_module, false);
    assert!(run.validate_ok, "serialized={serialized:?}");
    assert_eq!(run.descriptor, Some(None));
    // Invalid node bytes in the skipped pid.
    let mut bad_pid = serialized;
    let nonode_pos = bad_pid
        .windows(b"nonode@nohost".len())
        .position(|window| window == b"nonode@nohost")
        .expect("nonode bytes");
    bad_pid[nonode_pos] = 0xFF;
    let run = run_safe(&bad_pid, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));

    // Prefixes of special reference and fun encodings are all rejected.
    for desc in [
        encode_unresolved_fun_desc(b"mod", 5, 2, 7, 9, &[]),
        encode_external_ref_desc(false, 7, &[1, 2, 3]),
        encode_external_port_desc(false, 0x1234, 7),
    ] {
        let serialized = roundtrip_desc(&desc);
        for cut in 0..serialized.len() {
            assert!(!validate_raw(&serialized[..cut]).0, "cut={cut}");
        }
    }
}

fn wire_new_fun(len: u32, arity: u8, index: u32, num_free: u32, body: &[u8]) -> Vec<u8> {
    let mut out = vec![112];
    out.extend_from_slice(&len.to_be_bytes());
    out.push(arity);
    out.extend_from_slice(&[0u8; 16]);
    out.extend_from_slice(&index.to_be_bytes());
    out.extend_from_slice(&num_free.to_be_bytes());
    out.extend_from_slice(body);
    out
}

#[test]
fn external_term_edges_and_oom_paths() {
    let mut nested = vec![104, 20]; // 20-element tuple
    nested.extend(std::iter::repeat(106).take(20)); // NIL_EXT elements
    assert!(unsafe { ffi::avm_shim_external_edges_run(nested.as_ptr(), nested.len()) });
}

#[test]
fn external_term_extra_malformed_and_decode_paths() {
    // Byte-aligned bit binary and a bit string with trailing bits.
    let aligned = vec![77, 0, 0, 0, 1, 8, 0xAA];
    assert_eq!(validate_raw(&aligned).0, true);
    let run = run_safe(&aligned, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(Some(CompareTerm::Binary(vec![0xAA]))));
    let trailing = vec![77, 0, 0, 0, 1, 3, 0xAA];
    assert_eq!(validate_raw(&trailing).0, true);
    let run = run_safe(&trailing, false);
    assert!(run.validate_ok);
    assert_eq!(
        run.descriptor,
        Some(Some(CompareTerm::Bitstring {
            bytes: vec![0xAA],
            bits: 3,
        }))
    );
    let trailing13 = vec![77, 0, 0, 0, 2, 5, 0xA5, 0xF8];
    assert_eq!(validate_raw(&trailing13).0, true);
    let run = run_safe(&trailing13, false);
    assert!(run.validate_ok);
    assert_eq!(
        run.descriptor,
        Some(Some(CompareTerm::Bitstring {
            bytes: vec![0xA5, 0xF8],
            bits: 13,
        }))
    );

    // A nine-byte bigint whose value still fits in an int64.
    let mut fit_big = vec![110, 9, 0];
    fit_big.extend_from_slice(&[1, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(validate_raw(&fit_big).0, true);
    let run = run_safe(&fit_big, false);
    assert_eq!(run.descriptor, Some(Some(CompareTerm::Int(1))));

    // Unsorted map keys exercise sorting while decoding.
    let map = vec![
        116, 0, 0, 0, 2, 97, 2, 97, 10, 97, 1, 97, 20,
    ];
    let run = run_safe(&map, false);
    assert!(run.validate_ok);
    match run.descriptor {
        Some(Some(CompareTerm::Map(entries))) => {
            assert_eq!(
                entries,
                vec![
                    (CompareTerm::Int(1), CompareTerm::Int(20)),
                    (CompareTerm::Int(2), CompareTerm::Int(10)),
                ]
            );
        }
        other => panic!("expected sorted map, got {other:?}"),
    }

    // A latin1 atom whose UTF-8 expansion exceeds 255 bytes validates but
    // fails to decode, both when creating and in safe mode.
    let mut long_latin1 = vec![100];
    long_latin1.extend_from_slice(&200u16.to_be_bytes());
    long_latin1.extend_from_slice(&[0xE9; 200]);
    assert_eq!(validate_raw(&long_latin1).0, true);
    let run = run_safe(&long_latin1, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));
    let run = run_safe(&long_latin1, true);
    assert!(!run.validate_ok);
    assert_eq!(run.descriptor, None);

    // Safe export with an out-of-range arity.
    let mut export = vec![113];
    export.extend_from_slice(&[119, 3, b'f', b'o', b'o']);
    export.extend_from_slice(&[119, 3, b'b', b'a', b'r']);
    export.push(98);
    export.extend_from_slice(&300i32.to_be_bytes());
    assert_eq!(validate_raw(&export).0, true);
    let run = run_safe(&export, true);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));

    // A V4 port with an invalid UTF-8 node atom validates but cannot decode.
    let mut v4_port = vec![120, 118, 0, 1, 0xFF];
    v4_port.extend_from_slice(&0u64.to_be_bytes());
    v4_port.extend_from_slice(&0u32.to_be_bytes());
    assert_eq!(validate_raw(&v4_port).0, true);
    let run = run_safe(&v4_port, false);
    assert!(run.validate_ok);
    assert_eq!(run.descriptor, Some(None));

    // NEW_FUN_EXT validation edge cases.
    let too_many_free = wire_new_fun(0, 0, 0, u32::MAX - 10, &[97, 0]);
    assert!(!validate_raw(&too_many_free).0);
    let missing_old_index = wire_new_fun(0, 0, 0, 0, &[119, 0]);
    assert!(!validate_raw(&missing_old_index).0);
    let bad_module_tag = wire_new_fun(0, 0, 0, 0, &[97, 0]);
    assert!(!validate_raw(&bad_module_tag).0);
    let mut valid_prefix = vec![119, 0, 97, 0, 97, 0, 88];
    valid_prefix.extend_from_slice(&[119, 13]);
    valid_prefix.extend_from_slice(b"nonode@nohost");
    valid_prefix.extend_from_slice(&0u32.to_be_bytes());
    valid_prefix.extend_from_slice(&0u32.to_be_bytes());
    valid_prefix.extend_from_slice(&0u32.to_be_bytes());
    let missing_free = wire_new_fun(0, 0, 0, 40, &valid_prefix);
    assert!(!validate_raw(&missing_free).0);
}

#[test]
fn external_term_to_binary_oom_sweep() {
    let cases = [
        CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"hello_oom".to_vec()),
            CompareTerm::Int(42),
        ]),
        CompareTerm::Binary(vec![0x5Au8; 96]),
        CompareTerm::Map(vec![
            (CompareTerm::Atom(b"a".to_vec()), CompareTerm::Int(1)),
            (CompareTerm::Atom(b"b".to_vec()), CompareTerm::Binary(vec![7u8; 80])),
        ]),
    ];
    for term in &cases {
        let desc = encode_compare_desc(term);
        let raw = roundtrip_desc(&desc);
        let mut expected = vec![131u8];
        expected.extend_from_slice(&raw);
        let mut saw_hit = false;
        let mut saw_invalid = false;
        let mut saw_ok = false;
        for fail_at in 1..=24 {
            let mut out = vec![0u8; 1 << 16];
            let mut out_len = 0usize;
            let mut fail_hit = false;
            let mut block_delta = 0i64;
            let ok = unsafe {
                ffi::avm_shim_external_term_oom_sweep_run(
                    0,
                    desc.as_ptr(),
                    desc.len(),
                    std::ptr::null(),
                    0,
                    std::ptr::null(),
                    0,
                    0,
                    0,
                    fail_at,
                    out.as_mut_ptr(),
                    out.len(),
                    &mut out_len,
                    &mut fail_hit,
                    &mut block_delta,
                )
            };
            assert!(ok, "mode 0 shim failed fail_at={fail_at} term={term:?}");
            assert_eq!(block_delta, 0, "leak fail_at={fail_at} term={term:?}");
            saw_hit |= fail_hit;
            if out[0] == 0 {
                saw_invalid = true;
            } else {
                saw_ok = true;
                let mut pos = 1usize;
                let size = read_u64le(&out[..out_len], &mut pos) as usize;
                assert_eq!(&out[pos..pos + size], expected.as_slice());
            }
        }
        assert!(saw_hit, "OOM never triggered for term={term:?}");
        assert!(saw_invalid, "expected invalid result on OOM for term={term:?}");
        assert!(saw_ok, "expected ok result on non-OOM fail_at for term={term:?}");
    }
}

#[test]
fn external_term_from_const_literal_oom_sweep() {
    let mut deep_list = vec![131u8];
    for _ in 0..20 {
        deep_list.extend_from_slice(&[108, 0, 0, 0, 1]);
    }
    deep_list.push(106);
    for _ in 0..20 {
        deep_list.push(106);
    }

    let mut bit_bin = vec![131u8, 77];
    bit_bin.extend_from_slice(&70u32.to_be_bytes());
    bit_bin.push(5);
    bit_bin.extend_from_slice(&vec![0xE0u8; 70]);

    let mut large_tuple = vec![131u8, 105];
    large_tuple.extend_from_slice(&4u32.to_be_bytes());
    large_tuple.extend_from_slice(&[97, 1, 97, 2, 97, 3, 97, 4]);

    let mut map_etf = vec![131u8, 116];
    map_etf.extend_from_slice(&2u32.to_be_bytes());
    map_etf.extend_from_slice(&[97, 1, 119, 3, b'o', b'n', b'e', 97, 2, 119, 3, b't', b'w', b'o']);

    let mut bin_etf = vec![131u8, 109];
    bin_etf.extend_from_slice(&80u32.to_be_bytes());
    bin_etf.extend_from_slice(&vec![0x33u8; 80]);

    let mut fun_body = vec![1u8];
    fun_body.extend_from_slice(&[0u8; 16]);
    fun_body.extend_from_slice(&1u32.to_be_bytes());
    fun_body.extend_from_slice(&1u32.to_be_bytes());
    fun_body.extend_from_slice(&wire_small_atom(b"const_fun_mod"));
    fun_body.extend_from_slice(&[97, 0, 97, 0]);
    fun_body.extend_from_slice(&wire_pid(&wire_small_atom(b"nonode@nohost"), 0, 0, 0));
    fun_body.extend_from_slice(&[97, 9]);
    let mut new_fun = vec![131u8, 112];
    new_fun.extend_from_slice(&((4 + fun_body.len()) as u32).to_be_bytes());
    new_fun.extend_from_slice(&fun_body);

    let payloads: &[(&str, &[u8])] = &[
        ("binary", &bin_etf),
        ("bit_binary", &bit_bin),
        ("large_tuple", &large_tuple),
        ("map", &map_etf),
        ("new_fun", &new_fun),
        ("deep_list", &deep_list),
    ];

    for &(label, etf) in payloads {
        let mut saw_hit = false;
        let mut saw_ok = false;
        for fail_at in 1..=20 {
            let mut out = vec![0u8; 1 << 16];
            let mut out_len = 0usize;
            let mut fail_hit = false;
            let mut block_delta = 0i64;
            let ok = unsafe {
                ffi::avm_shim_external_term_oom_sweep_run(
                    1,
                    etf.as_ptr(),
                    etf.len(),
                    std::ptr::null(),
                    0,
                    std::ptr::null(),
                    0,
                    0,
                    0,
                    fail_at,
                    out.as_mut_ptr(),
                    out.len(),
                    &mut out_len,
                    &mut fail_hit,
                    &mut block_delta,
                )
            };
            assert!(ok, "mode 1 shim failed label={label} fail_at={fail_at}");
            assert_eq!(block_delta, 0, "leak label={label} fail_at={fail_at}");
            saw_hit |= fail_hit;
            if out[0] == 1 {
                saw_ok = true;
            }
        }
        assert!(saw_hit, "OOM never triggered for label={label}");
        assert!(saw_ok, "expected ok for label={label}");
    }
}

#[test]
fn external_term_from_binary_with_roots_multi_root_oom_sweep() {
    let extra1 = CompareTerm::Tuple(vec![
        CompareTerm::Atom(b"root_one".to_vec()),
        CompareTerm::List(vec![CompareTerm::Int(1), CompareTerm::Int(2)], Box::new(CompareTerm::Nil)),
    ]);
    let extra2 = CompareTerm::Map(vec![
        (CompareTerm::Atom(b"k".to_vec()), CompareTerm::Binary(vec![0xABu8; 20])),
    ]);
    let extra1_desc = encode_compare_desc(&extra1);
    let extra2_desc = encode_compare_desc(&extra2);

    let mut payload = vec![131u8, 108, 0, 0, 0, 3];
    payload.extend_from_slice(&[119, 10]);
    payload.extend_from_slice(b"fresh_atom");
    payload.extend_from_slice(&[109]);
    payload.extend_from_slice(&72u32.to_be_bytes());
    payload.extend_from_slice(&vec![0x22u8; 72]);
    payload.extend_from_slice(&[104, 2, 97, 7, 97, 8, 106]);

    for binary_ix in 0u8..3 {
        let mut saw_hit = false;
        let mut saw_oom = false;
        let mut saw_ok = false;
        for fail_at in 1..=24 {
            let mut out = vec![0u8; 1 << 16];
            let mut out_len = 0usize;
            let mut fail_hit = false;
            let mut block_delta = 0i64;
            let ok = unsafe {
                ffi::avm_shim_external_term_oom_sweep_run(
                    2,
                    payload.as_ptr(),
                    payload.len(),
                    extra1_desc.as_ptr(),
                    extra1_desc.len(),
                    extra2_desc.as_ptr(),
                    extra2_desc.len(),
                    binary_ix,
                    0,
                    fail_at,
                    out.as_mut_ptr(),
                    out.len(),
                    &mut out_len,
                    &mut fail_hit,
                    &mut block_delta,
                )
            };
            assert!(ok, "mode 2 shim failed binary_ix={binary_ix} fail_at={fail_at}");
            assert_eq!(block_delta, 0, "leak binary_ix={binary_ix} fail_at={fail_at}");
            saw_hit |= fail_hit;
            out.truncate(out_len);
            let mut pos = 0usize;
            let valid = out[pos] != 0;
            let exc_is_oom = out[pos + 1] != 0;
            pos += 2;
            let _bytes_read = read_u64le(&out, &mut pos);
            if valid {
                saw_ok = true;
                assert!(!exc_is_oom);
                let (_res, used) = parse_compare_desc_prefix(&out[pos..]).expect("res desc");
                pos += used;
            } else {
                // Either memory_ensure_free_with_roots raised out_of_memory or
                // parse_external_terms failed temp_stack_init_with_capacity on OOM.
                assert!(
                    fail_hit,
                    "unexpected invalid result without fail_hit binary_ix={binary_ix} fail_at={fail_at}"
                );
                saw_oom |= exc_is_oom;
            }
            let (r0, u0) = parse_compare_desc_prefix(&out[pos..]).expect("r0");
            pos += u0;
            let (r1, u1) = parse_compare_desc_prefix(&out[pos..]).expect("r1");
            pos += u1;
            let (r2, u2) = parse_compare_desc_prefix(&out[pos..]).expect("r2");
            pos += u2;
            assert_eq!(pos, out.len());

            let expected_bin = CompareTerm::Binary(payload.clone());
            let expected_roots = match binary_ix {
                0 => [&expected_bin, &extra1, &extra2],
                1 => [&extra1, &expected_bin, &extra2],
                _ => [&extra1, &extra2, &expected_bin],
            };
            assert_eq!(r0, *expected_roots[0], "root0 corrupted binary_ix={binary_ix} fail_at={fail_at}");
            assert_eq!(r1, *expected_roots[1], "root1 corrupted binary_ix={binary_ix} fail_at={fail_at}");
            assert_eq!(r2, *expected_roots[2], "root2 corrupted binary_ix={binary_ix} fail_at={fail_at}");
        }
        assert!(saw_hit, "OOM never triggered binary_ix={binary_ix}");
        assert!(saw_oom, "OOM exception never observed binary_ix={binary_ix}");
        assert!(saw_ok, "success never observed binary_ix={binary_ix}");
    }
}
