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

#[cfg(has_libsodium)]
mod mlkem {
    use super::*;
    use atomvm_ephyra::{crypto_mlkem768_cases, Mlkem768Case, Mlkem768Op};

    fn encode_mlkem_ops(case: &Mlkem768Case) -> Vec<u8> {
        let mut ops = Vec::new();
        for op in &case.ops {
            match op {
                Mlkem768Op::KeyGen { algo, params } => {
                    ops.push(0);
                    ops.extend_from_slice(&(algo.len() as u16).to_le_bytes());
                    ops.extend_from_slice(algo);
                    ops.extend_from_slice(&encode_compare_desc(params));
                }
                Mlkem768Op::Encapsulate {
                    algo,
                    key_slot,
                    bad_pk_mode,
                } => {
                    ops.push(1);
                    ops.extend_from_slice(&(algo.len() as u16).to_le_bytes());
                    ops.extend_from_slice(algo);
                    ops.push(*key_slot);
                    ops.push(*bad_pk_mode);
                }
                Mlkem768Op::Decapsulate {
                    algo,
                    key_slot,
                    encap_slot,
                    tamper_mode,
                    other_key_slot,
                } => {
                    ops.push(2);
                    ops.extend_from_slice(&(algo.len() as u16).to_le_bytes());
                    ops.extend_from_slice(algo);
                    ops.push(*key_slot);
                    ops.push(*encap_slot);
                    ops.push(*tamper_mode);
                    if *tamper_mode == 4 {
                        ops.push(*other_key_slot);
                    }
                }
            }
        }
        ops
    }

    #[ephyra::test(gen = crypto_mlkem768_cases())]
    fn crypto_mlkem768_matches_model(case: Mlkem768Case) {
        let ops = encode_mlkem_ops(&case);
        let mut out = vec![0u8; 1 << 18];
        let mut out_len = 0usize;
        let mut leaked = false;
        let ok = unsafe {
            ffi::avm_shim_crypto_mlkem768_run(
                ops.as_ptr(),
                ops.len(),
                0,
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
                &mut leaked,
            )
        };
        assert!(ok, "mlkem768 shim failed for case={case:?}");
        assert!(!leaked, "mlkem768 leaked for case={case:?}");
        let mut pos = 0usize;
        let mut encaps: Vec<(u8, Vec<u8>)> = Vec::new(); // (key_slot, shared_secret)
        for op in &case.ops {
            let status = out[pos];
            pos += 1;
            match op {
                Mlkem768Op::KeyGen { algo, params } => {
                    let valid = algo == b"mlkem768" && *params == CompareTerm::Nil;
                    if valid {
                        assert_eq!(status, 1, "op={op:?}");
                        let (term, used) =
                            parse_compare_desc_prefix(&out[pos..out_len]).expect("keypair");
                        pos += used;
                        match term {
                            CompareTerm::Tuple(items) if items.len() == 2 => {
                                assert!(matches!(&items[0], CompareTerm::Binary(b) if b.len() == 1184));
                                assert!(matches!(&items[1], CompareTerm::Binary(b) if b.len() == 2400));
                            }
                            other => panic!("unexpected mlkem768 keypair {other:?}"),
                        }
                    } else {
                        assert_eq!(status, 0, "op={op:?}");
                        let exc = read_exc(&out[..out_len], &mut pos);
                        assert_crypto_error_atom(&exc, "badarg");
                    }
                }
                Mlkem768Op::Encapsulate {
                    algo,
                    key_slot,
                    bad_pk_mode,
                } => {
                    let valid = algo == b"mlkem768" && *bad_pk_mode == 0;
                    if valid {
                        assert_eq!(status, 1, "op={op:?}");
                        let (term, used) =
                            parse_compare_desc_prefix(&out[pos..out_len]).expect("encap");
                        pos += used;
                        match term {
                            CompareTerm::Tuple(items) if items.len() == 2 => {
                                let CompareTerm::Binary(ss) = &items[0] else {
                                    panic!("bad ss");
                                };
                                let CompareTerm::Binary(ct) = &items[1] else {
                                    panic!("bad ct");
                                };
                                assert_eq!(ss.len(), 32);
                                assert_eq!(ct.len(), 1088);
                                encaps.push((*key_slot, ss.clone()));
                            }
                            other => panic!("unexpected encap result {other:?}"),
                        }
                    } else {
                        assert_eq!(status, 0, "op={op:?}");
                        let exc = read_exc(&out[..out_len], &mut pos);
                        assert_crypto_error_atom(&exc, "badarg");
                    }
                }
                Mlkem768Op::Decapsulate {
                    algo,
                    key_slot,
                    encap_slot,
                    tamper_mode,
                    other_key_slot,
                } => {
                    if algo != b"mlkem768" || *tamper_mode == 2 || *tamper_mode == 3 {
                        assert_eq!(status, 0, "op={op:?}");
                        let exc = read_exc(&out[..out_len], &mut pos);
                        assert_crypto_error_atom(&exc, "badarg");
                    } else {
                        assert_eq!(status, 1, "op={op:?}");
                        let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                        pos += 8;
                        let ss = out[pos..pos + len].to_vec();
                        pos += len;
                        assert_eq!(len, 32);
                        let (orig_key, orig_ss) = &encaps[*encap_slot as usize];
                        if *tamper_mode == 0 && key_slot == orig_key {
                            assert_eq!(&ss, orig_ss, "matching decap must recover shared secret");
                        } else if *tamper_mode == 1 || (*tamper_mode == 4 && other_key_slot != orig_key) {
                            assert_ne!(&ss, orig_ss, "tampered/mismatched decap must reject implicitly");
                        }
                    }
                }
            }
        }
        assert_eq!(pos, out_len);
    }

    #[test]
    fn crypto_mlkem768_oom_sweep() {
        let keygen_case = Mlkem768Case {
            ops: vec![Mlkem768Op::KeyGen {
                algo: b"mlkem768".to_vec(),
                params: CompareTerm::Nil,
            }],
        };
        let enc_case = Mlkem768Case {
            ops: vec![
                Mlkem768Op::KeyGen {
                    algo: b"mlkem768".to_vec(),
                    params: CompareTerm::Nil,
                },
                Mlkem768Op::Encapsulate {
                    algo: b"mlkem768".to_vec(),
                    key_slot: 0,
                    bad_pk_mode: 0,
                },
            ],
        };
        let dec_case = Mlkem768Case {
            ops: vec![
                Mlkem768Op::KeyGen {
                    algo: b"mlkem768".to_vec(),
                    params: CompareTerm::Nil,
                },
                Mlkem768Op::Encapsulate {
                    algo: b"mlkem768".to_vec(),
                    key_slot: 0,
                    bad_pk_mode: 0,
                },
                Mlkem768Op::Decapsulate {
                    algo: b"mlkem768".to_vec(),
                    key_slot: 0,
                    encap_slot: 0,
                    tamper_mode: 0,
                    other_key_slot: 0,
                },
            ],
        };
        for (label, case) in [("keygen", &keygen_case), ("encap", &enc_case), ("decap", &dec_case)] {
            let ops = encode_mlkem_ops(case);
            let mut saw_oom = false;
            let mut saw_ok = false;
            for fail_at in 1..=20 {
                let mut out = vec![0u8; 1 << 16];
                let mut out_len = 0usize;
                let mut leaked = false;
                let ok = unsafe {
                    ffi::avm_shim_crypto_mlkem768_run(
                        ops.as_ptr(),
                        ops.len(),
                        fail_at,
                        out.as_mut_ptr(),
                        out.len(),
                        &mut out_len,
                        &mut leaked,
                    )
                };
                assert!(ok, "{label} fail_at={fail_at} shim failed");
                assert!(!leaked, "{label} fail_at={fail_at} leaked");
                // Walk output to verify every failure is out_of_memory.
                let mut pos = 0usize;
                let mut all_ok = true;
                let mut seen = 0usize;
                while pos < out_len && seen < case.ops.len() {
                    let st = out[pos];
                    pos += 1;
                    seen += 1;
                    if st == 0 {
                        let exc = read_exc(&out[..out_len], &mut pos);
                        assert_crypto_error_atom(&exc, "out_of_memory");
                        saw_oom = true;
                        all_ok = false;
                    } else if matches!(case.ops[seen - 1], Mlkem768Op::Decapsulate { .. }) {
                        let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                        pos += 8 + len;
                    } else {
                        let (_, used) =
                            parse_compare_desc_prefix(&out[pos..out_len]).expect("mlkem ok term");
                        pos += used;
                    }
                }
                if all_ok && seen == case.ops.len() {
                    saw_ok = true;
                }
            }
            assert!(saw_oom && saw_ok, "{label}: saw_oom={saw_oom} saw_ok={saw_ok}");
        }
    }
}
