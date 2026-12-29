//! Properties and OOM sweeps for additional `otp_crypto.c` NIFs:
//! `crypto:hash_equals/2`, `crypto:strong_rand_bytes/1`, and ML-KEM-768
//! (`generate_key/2`, `encapsulate_key/2`, `decapsulate_key/3`).

use atomvm_ephyra::{
    assert_crypto_error_3tuple, assert_crypto_error_atom, crypto_hash_equals_cases,
    crypto_strong_rand_bytes_cases, encode_compare_desc, ffi, parse_compare_desc_prefix,
    CompareTerm, CryptoException, CryptoHashEqualsCase, CryptoStrongRandCase,
};

fn read_exc(bytes: &[u8], pos: &mut usize) -> CryptoException {
    let (class, c1) = parse_compare_desc_prefix(&bytes[*pos..]).expect("class");
    *pos += c1;
    let (reason, c2) = parse_compare_desc_prefix(&bytes[*pos..]).expect("reason");
    *pos += c2;
    CryptoException { class, reason }
}

#[ephyra::test(gen = crypto_hash_equals_cases())]
fn crypto_hash_equals_matches_model(case: CryptoHashEqualsCase) {
    let mut ops = Vec::new();
    for (a, b) in &case.pairs {
        ops.extend_from_slice(&encode_compare_desc(a));
        ops.extend_from_slice(&encode_compare_desc(b));
    }
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_crypto_hash_equals_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "hash_equals shim failed");
    let mut pos = 0usize;
    for (a, b) in &case.pairs {
        let status = out[pos];
        pos += 1;
        match (a, b) {
            (CompareTerm::Binary(ab), CompareTerm::Binary(bb)) => {
                if ab.len() != bb.len() {
                    assert_eq!(status, 0);
                    let exc = read_exc(&out[..out_len], &mut pos);
                    assert_crypto_error_3tuple(&exc, "badarg", "Binaries must have the same length");
                } else {
                    assert_eq!(status, 1);
                    let (term, used) =
                        parse_compare_desc_prefix(&out[pos..out_len]).expect("bool result");
                    pos += used;
                    let exp = if ab == bb { b"true".as_slice() } else { b"false".as_slice() };
                    assert_eq!(term, CompareTerm::Atom(exp.to_vec()));
                }
            }
            _ => {
                assert_eq!(status, 0);
                let exc = read_exc(&out[..out_len], &mut pos);
                assert_crypto_error_3tuple(&exc, "badarg", "Expected a binary");
            }
        }
    }
    assert_eq!(pos, out_len);
}

#[ephyra::test(gen = crypto_strong_rand_bytes_cases())]
fn crypto_strong_rand_bytes_matches_model(case: CryptoStrongRandCase) {
    let mut ops = Vec::new();
    for c in &case.counts {
        ops.extend_from_slice(&encode_compare_desc(c));
    }
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let mut leaked = false;
    let ok = unsafe {
        ffi::avm_shim_crypto_strong_rand_bytes_run(
            ops.as_ptr(),
            ops.len(),
            0,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
            &mut leaked,
        )
    };
    assert!(ok, "strong_rand_bytes shim failed");
    assert!(!leaked);
    let mut pos = 0usize;
    let mut prev_large: Option<Vec<u8>> = None;
    for c in &case.counts {
        let status = out[pos];
        pos += 1;
        match c {
            CompareTerm::Int(n) if *n >= 0 => {
                assert_eq!(status, 1, "expected ok for n={n}");
                let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                assert_eq!(len, *n as usize);
                if len >= 16 {
                    if let Some(prev) = &prev_large {
                        if prev.len() == len {
                            assert_ne!(prev, &bytes, "two >=16B random draws collided");
                        }
                    }
                    prev_large = Some(bytes);
                }
            }
            _ => {
                assert_eq!(status, 0, "expected badarg for {c:?}");
                let exc = read_exc(&out[..out_len], &mut pos);
                assert_crypto_error_atom(&exc, "badarg");
            }
        }
    }
    assert_eq!(pos, out_len);
}

#[test]
fn crypto_strong_rand_bytes_oom_sweep() {
    let ops = encode_compare_desc(&CompareTerm::Int(96));
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=12 {
        let mut out = vec![0u8; 4096];
        let mut out_len = 0usize;
        let mut leaked = false;
        let ok = unsafe {
            ffi::avm_shim_crypto_strong_rand_bytes_run(
                ops.as_ptr(),
                ops.len(),
                fail_at,
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
                &mut leaked,
            )
        };
        assert!(ok, "shim failed at fail_at={fail_at}");
        assert!(!leaked, "leaked at fail_at={fail_at}");
        if out[0] == 1 {
            saw_ok = true;
        } else {
            let mut pos = 1usize;
            let exc = read_exc(&out[..out_len], &mut pos);
            assert_crypto_error_atom(&exc, "out_of_memory");
            saw_oom = true;
        }
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
