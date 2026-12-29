//! Properties for `atom.c`.

use atomvm_ephyra::{
    atom_cstring_cases, atom_mfa_cases, atom_pair_cases, ffi, AtomCStringCase, AtomMfaCase,
    AtomPairCase,
};

const SENTINEL: u8 = 0xA5;

#[ephyra::test(gen = atom_cstring_cases())]
fn atom_string_to_c_matches_reference(case: AtomCStringCase) {
    let mut out = vec![SENTINEL; case.bufsize + 8];
    unsafe {
        ffi::avm_shim_atom_string_to_c(
            case.data.as_ptr(),
            case.data.len(),
            out.as_mut_ptr(),
            case.bufsize,
        );
    }
    let copied = case.data.len().min(case.bufsize - 1);
    assert_eq!(&out[..copied], &case.data[..copied]);
    assert_eq!(
        out[copied], 0,
        "data={:?} bufsize={}",
        case.data, case.bufsize
    );
    assert!(
        out[copied + 1..case.bufsize].iter().all(|&b| b == SENTINEL),
        "data={:?} bufsize={}",
        case.data,
        case.bufsize
    );
    assert!(out[case.bufsize..].iter().all(|&b| b == SENTINEL));
}

#[ephyra::test(gen = atom_pair_cases())]
fn atom_are_equals_matches_reference(case: AtomPairCase) {
    let actual = unsafe {
        ffi::avm_shim_atom_are_equals(case.a.as_ptr(), case.a.len(), case.b.as_ptr(), case.b.len())
    };
    let expected = i32::from(case.a == case.b);
    assert_eq!(actual, expected, "a={:?} b={:?}", case.a, case.b);
}

#[ephyra::test(gen = atom_mfa_cases())]
fn atom_write_mfa_matches_reference(case: AtomMfaCase) {
    let mut expected = Vec::new();
    expected.extend_from_slice(&case.module);
    expected.push(b':');
    expected.extend_from_slice(&case.function);
    expected.push(b'/');
    expected.extend_from_slice(case.arity.to_string().as_bytes());
    expected.push(0);

    let mut out = vec![SENTINEL; 600];
    unsafe {
        ffi::avm_shim_atom_write_mfa(
            out.as_mut_ptr(),
            out.len(),
            case.module.as_ptr(),
            case.module.len(),
            case.function.as_ptr(),
            case.function.len(),
            case.arity,
        );
    }
    assert_eq!(
        &out[..expected.len()],
        expected.as_slice(),
        "module={:?} function={:?} arity={}",
        case.module,
        case.function,
        case.arity
    );
    assert!(
        out[expected.len()..].iter().all(|&b| b == SENTINEL),
        "write past mfa string: module={:?} function={:?} arity={}",
        case.module,
        case.function,
        case.arity
    );

    // Exact-fit buffer (buf_size == expected.len()) must write all bytes + NUL without overrun.
    let mut exact = vec![SENTINEL; expected.len() + 8];
    unsafe {
        ffi::avm_shim_atom_write_mfa(
            exact.as_mut_ptr(),
            expected.len(),
            case.module.as_ptr(),
            case.module.len(),
            case.function.as_ptr(),
            case.function.len(),
            case.arity,
        );
    }
    assert_eq!(
        &exact[..expected.len()],
        expected.as_slice(),
        "exact-fit module={:?} function={:?} arity={}",
        case.module,
        case.function,
        case.arity
    );
    assert!(
        exact[expected.len()..].iter().all(|&b| b == SENTINEL),
        "exact-fit overrun: module={:?} function={:?} arity={}",
        case.module,
        case.function,
        case.arity
    );
}
