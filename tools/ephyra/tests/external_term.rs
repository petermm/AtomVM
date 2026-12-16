//! Properties for `src/libAtomVM/external_term.c` serialization and validation.

use atomvm_ephyra::{
    external_term_cases, ffi, raw_external_cases, ExternalTermCase, RawExternalCase,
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
    }
    if case.bytes.is_empty() {
        assert!(!valid);
    }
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

    let long_atom_bytes = vec![b'a'; 300];
    let mut long_atom = vec![9];
    long_atom.extend_from_slice(&(long_atom_bytes.len() as u16).to_le_bytes());
    long_atom.extend_from_slice(&long_atom_bytes);
    let serialized = roundtrip_desc(&long_atom);
    assert_eq!(serialized[0], 118);
    assert_eq!(&serialized[1..3], &[0x01, 0x2C]);
    assert_eq!(&serialized[3..], long_atom_bytes.as_slice());

    let mut ref_desc = vec![10];
    ref_desc.extend_from_slice(&0x1122_3344_5566_7788u64.to_le_bytes());
    assert_eq!(roundtrip_desc(&ref_desc)[0], 90);

    let mut pid_desc = vec![11];
    pid_desc.extend_from_slice(&0x0123_4567u64.to_le_bytes());
    assert_eq!(roundtrip_desc(&pid_desc)[0], 88);

    let mut port_desc = vec![12];
    port_desc.extend_from_slice(&0x0765_4321u64.to_le_bytes());
    assert_eq!(roundtrip_desc(&port_desc)[0], 120);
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
