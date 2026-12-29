//! Properties for ECDSA key generation/sign/verify in
//! `src/libAtomVM/otp_crypto.c`, driven through the registered NIFs under
//! a real process context.
//!
//! Signatures are randomized (PSA ECDSA), so the property checks the
//! invariants that must hold regardless: generation succeeds exactly for
//! the Weierstrass curves in the PKCS table, signing succeeds for the
//! SHA-2 family and produces a well-formed DER signature, and verifying
//! bytes that were not produced by signing in this run returns `false`
//! (or fails for unknown hashes/bad iodata). The deterministic test does
//! a full generate/sign/verify round trip across separate shim runs by
//! passing the generated key binaries back as descriptor terms.

#![cfg(has_ecdsa)]

use atomvm_ephyra::{
    assert_crypto_error_3tuple, assert_crypto_error_atom, crypto_sign_cases,
    encode_crypto_sign_ops, ffi, parse_compare_desc_prefix, CompareTerm, CryptoException,
    CryptoSignCase, CryptoSignOp,
};

#[derive(Debug, PartialEq)]
enum SignResult {
    Ok(CompareTerm),
    /// (signature bytes) for sign, (atom bytes) for verify result
    Bytes(Vec<u8>),
    Raise(CryptoException),
}

fn read_exception(bytes: &[u8], pos: &mut usize) -> CryptoException {
    let (class, used_class) =
        parse_compare_desc_prefix(&bytes[*pos..]).expect("exception class must parse");
    *pos += used_class;
    let (reason, used_reason) =
        parse_compare_desc_prefix(&bytes[*pos..]).expect("exception reason must parse");
    *pos += used_reason;
    CryptoException { class, reason }
}

fn run_ops(case: &CryptoSignCase) -> Vec<SignResult> {
    let ops = encode_crypto_sign_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_sign_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto sign shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let status = out[pos];
        pos += 1;
        let result = match op {
            CryptoSignOp::GenerateKey { .. } => match status {
                1 => {
                    let (term, consumed) =
                        parse_compare_desc_prefix(&out[pos..]).expect("genkey result must parse");
                    pos += consumed;
                    SignResult::Ok(term)
                }
                0 => SignResult::Raise(read_exception(&out, &mut pos)),
                other => panic!("unexpected shim status {other}"),
            },
            CryptoSignOp::Sign { .. } | CryptoSignOp::SignWithKey { .. } => match status {
                1 => {
                    let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                    pos += 8;
                    let bytes = out[pos..pos + len].to_vec();
                    pos += len;
                    SignResult::Bytes(bytes)
                }
                0 => SignResult::Raise(read_exception(&out, &mut pos)),
                other => panic!("unexpected shim status {other}"),
            },
            CryptoSignOp::Verify { .. }
            | CryptoSignOp::VerifyWithKey { .. }
            | CryptoSignOp::VerifySlot { .. } => match status {
                1 => {
                    let (term, consumed) =
                        parse_compare_desc_prefix(&out[pos..]).expect("result must parse");
                    pos += consumed;
                    match term {
                        CompareTerm::Atom(bytes) => SignResult::Bytes(bytes),
                        other => panic!("verify result must be an atom, got {other:?}"),
                    }
                }
                0 => SignResult::Raise(read_exception(&out, &mut pos)),
                other => panic!("unexpected shim status {other}"),
            },
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn flatten_element(term: &CompareTerm) -> Option<Vec<u8>> {
    match term {
        CompareTerm::Int(value) if (0..=255).contains(value) => Some(vec![*value as u8]),
        _ => flatten(term),
    }
}

fn flatten(term: &CompareTerm) -> Option<Vec<u8>> {
    match term {
        CompareTerm::Binary(bytes) => Some(bytes.clone()),
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => {
            let mut out = Vec::new();
            for head in heads {
                out.extend(flatten_element(head)?);
            }
            match &**tail {
                CompareTerm::Nil => Some(out),
                CompareTerm::Binary(bytes) => {
                    out.extend_from_slice(bytes);
                    Some(out)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

const VALID_CURVES: &[&[u8]] = &[
    b"secp256r1",
    b"secp384r1",
    b"secp521r1",
    b"secp256k1",
    b"brainpoolP256r1",
    b"brainpoolP384r1",
    b"brainpoolP512r1",
];

const VALID_HASHES: &[&[u8]] = &[b"sha256", b"sha384", b"sha512", b"sha", b"md5"];

fn der_signature_well_formed(sig: &[u8]) -> bool {
    // SEQUENCE { INTEGER r, INTEGER s } with short/long form length.
    let mut pos = 0usize;
    let Some(&first) = sig.get(pos) else {
        return false;
    };
    if first != 0x30 {
        return false;
    }
    pos += 1;
    let Some(&len_byte) = sig.get(pos) else {
        return false;
    };
    pos += 1;
    let total_len = if len_byte & 0x80 == 0 {
        len_byte as usize
    } else {
        let nbytes = (len_byte & 0x7F) as usize;
        if nbytes == 0 || nbytes > 2 || pos + nbytes > sig.len() {
            return false;
        }
        let mut v = 0usize;
        for i in 0..nbytes {
            v = (v << 8) | sig[pos + i] as usize;
        }
        pos += nbytes;
        v
    };
    if pos + total_len != sig.len() {
        return false;
    }
    for _ in 0..2 {
        if sig.get(pos) != Some(&0x02) {
            return false;
        }
        pos += 1;
        let Some(&int_len) = sig.get(pos) else {
            return false;
        };
        pos += 1 + int_len as usize;
        if pos > sig.len() {
            return false;
        }
    }
    pos == sig.len()
}

#[ephyra::test(gen = crypto_sign_cases())]
fn crypto_sign_matches_model(case: CryptoSignCase) {
    let results = run_ops(&case);
    let mut slots: Vec<Vec<u8>> = Vec::new();
    let mut sig_slots: Vec<(u8, Vec<u8>, Vec<u8>)> = Vec::new(); // (key_slot, hash, flat_data)

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            CryptoSignOp::GenerateKey { curve } => {
                if VALID_CURVES.contains(&curve.as_slice()) || curve.as_slice() == b"x25519" {
                    let (pub_len, priv_len, prefix) = match curve.as_slice() {
                        b"secp256r1" | b"prime256v1" | b"secp256k1" | b"brainpoolP256r1" => {
                            (65, 32, Some(0x04))
                        }
                        b"secp384r1" | b"brainpoolP384r1" => (97, 48, Some(0x04)),
                        b"secp521r1" => (133, 66, Some(0x04)),
                        b"brainpoolP512r1" => (129, 64, Some(0x04)),
                        b"x25519" => (32, 32, None),
                        other => panic!("unexpected curve {other:?}"),
                    };
                    match actual {
                        SignResult::Ok(CompareTerm::Tuple(items)) if items.len() == 2 => {
                            let CompareTerm::Binary(pub_k) = &items[0] else {
                                panic!("bad pubkey for {op:?}: {items:?}");
                            };
                            assert_eq!(pub_k.len(), pub_len, "curve={curve:?}");
                            if let Some(p) = prefix {
                                assert_eq!(pub_k[0], p, "curve={curve:?}");
                            }
                            let CompareTerm::Binary(priv_k) = &items[1] else {
                                panic!("bad privkey for {op:?}: {items:?}");
                            };
                            assert_eq!(priv_k.len(), priv_len, "curve={curve:?}");
                        }
                        other => panic!("expected keypair tuple for {op:?}, got {other:?}"),
                    }
                    slots.push(curve.clone());
                } else {
                    match actual {
                        SignResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
                        other => panic!("expected badarg raise for {op:?}, got {other:?}"),
                    }
                }
            }
            CryptoSignOp::Sign { slot, hash, data } => {
                let expected_err = if !VALID_HASHES.contains(&hash.as_slice()) {
                    Some("Bad digest type")
                } else if !VALID_CURVES.contains(&slots[*slot as usize].as_slice()) {
                    Some("Couldn't get ECDSA private key")
                } else if flatten(data).is_none() {
                    Some("Expected a binary or a list")
                } else {
                    None
                };
                match (actual, expected_err) {
                    (SignResult::Bytes(sig), None) => {
                        assert!(
                            der_signature_well_formed(sig),
                            "op={op:?} sig={sig:?} case={case:?}"
                        );
                        if let Some(flat) = flatten(data) {
                            sig_slots.push((*slot, hash.clone(), flat));
                        }
                    }
                    (SignResult::Raise(exc), Some(msg)) => {
                        assert_crypto_error_3tuple(exc, "badarg", msg);
                    }
                    (actual, expected_err) => {
                        panic!("op={op:?} actual={actual:?} expected_err={expected_err:?}")
                    }
                }
            }
            CryptoSignOp::SignWithKey { .. } | CryptoSignOp::VerifyWithKey { .. } => {
                unreachable!("generator does not emit explicit-key ops")
            }
            CryptoSignOp::VerifySlot {
                key_slot,
                sig_slot,
                hash,
                data,
                tamper_sig,
            } => {
                let expected_err = if !VALID_HASHES.contains(&hash.as_slice()) {
                    Some("Bad digest type")
                } else if !VALID_CURVES.contains(&slots[*key_slot as usize].as_slice()) {
                    Some("Couldn't get ECDSA public key")
                } else if flatten(data).is_none() {
                    Some("Expected a binary or a list")
                } else {
                    None
                };
                match (actual, expected_err) {
                    (SignResult::Bytes(bytes), None) => {
                        let (orig_key, orig_hash, orig_data) = &sig_slots[*sig_slot as usize];
                        let flat = flatten(data).unwrap();
                        let should_verify = !*tamper_sig
                            && key_slot == orig_key
                            && hash == orig_hash
                            && flat == *orig_data;
                        let exp = if should_verify {
                            b"true".as_slice()
                        } else {
                            b"false".as_slice()
                        };
                        assert_eq!(bytes, exp, "op={op:?} case={case:?}");
                    }
                    (SignResult::Raise(exc), Some(msg)) => {
                        assert_crypto_error_3tuple(exc, "badarg", msg);
                    }
                    (actual, expected_err) => {
                        panic!("op={op:?} actual={actual:?} expected_err={expected_err:?}")
                    }
                }
            }
            CryptoSignOp::Verify {
                slot,
                hash,
                data,
                signature: _,
            } => {
                let expected_err = if !VALID_HASHES.contains(&hash.as_slice()) {
                    Some("Bad digest type")
                } else if !VALID_CURVES.contains(&slots[*slot as usize].as_slice()) {
                    Some("Couldn't get ECDSA public key")
                } else if flatten(data).is_none() {
                    Some("Expected a binary or a list")
                } else {
                    None
                };
                match (actual, expected_err) {
                    (SignResult::Bytes(bytes), None) => {
                        assert_eq!(bytes, b"false", "op={op:?} case={case:?}");
                    }
                    (SignResult::Raise(exc), Some(msg)) => {
                        assert_crypto_error_3tuple(exc, "badarg", msg);
                    }
                    (actual, expected_err) => {
                        panic!("op={op:?} actual={actual:?} expected_err={expected_err:?}")
                    }
                }
            }
        }
    }
    let _ = slots;
}

fn key_list(key: Vec<u8>, curve: &str) -> CompareTerm {
    CompareTerm::List(
        vec![
            CompareTerm::Binary(key),
            CompareTerm::Atom(curve.as_bytes().to_vec()),
        ],
        Box::new(CompareTerm::Nil),
    )
}

#[test]
fn ecdsa_roundtrip_across_runs() {
    // Generate a keypair, then sign and verify with explicit key lists in
    // follow-up runs (the generated key binaries travel as descriptor
    // terms built here).
    let gen_case = CryptoSignCase {
        ops: vec![CryptoSignOp::GenerateKey {
            curve: b"secp256r1".to_vec(),
        }],
    };
    // Re-run generation inside the sign run by using slot ops in a single
    // case, then extract keys via a dedicated genkey-only run whose result
    // descriptor we parse from the raw stream with a fresh shim call.
    let ops = encode_crypto_sign_ops(&gen_case);
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_crypto_sign_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok);
    assert_eq!(out[0], 1, "genkey must succeed");
    let (keypair, used) =
        parse_compare_desc_prefix(&out[1..out_len]).expect("genkey keypair descriptor");
    assert_eq!(1 + used, out_len);
    let (pub_key, priv_key) = match keypair {
        CompareTerm::Tuple(items) if items.len() == 2 => match (&items[0], &items[1]) {
            (CompareTerm::Binary(p), CompareTerm::Binary(s)) => (p.clone(), s.clone()),
            other => panic!("expected binary keypair, got {other:?}"),
        },
        other => panic!("expected 2-tuple keypair, got {other:?}"),
    };

    let sign_case = CryptoSignCase {
        ops: vec![CryptoSignOp::SignWithKey {
            hash: b"sha256".to_vec(),
            data: CompareTerm::Binary(b"hello".to_vec()),
            key_list: key_list(priv_key.clone(), "secp256r1"),
        }],
    };
    let signed = run_ops(&sign_case);
    let signature = match &signed[0] {
        SignResult::Bytes(sig) => sig.clone(),
        other => panic!("sign failed: {other:?}"),
    };
    assert!(der_signature_well_formed(&signature));

    let verify_case = CryptoSignCase {
        ops: vec![CryptoSignOp::VerifyWithKey {
            hash: b"sha256".to_vec(),
            data: CompareTerm::Binary(b"hello".to_vec()),
            signature: signature.clone(),
            key_list: key_list(pub_key.clone(), "secp256r1"),
        }],
    };
    assert_eq!(
        run_ops(&verify_case)[0],
        SignResult::Bytes(b"true".to_vec())
    );

    // Tampered data verifies false; a corrupted signature does too.
    let tamper_data = CryptoSignCase {
        ops: vec![CryptoSignOp::VerifyWithKey {
            hash: b"sha256".to_vec(),
            data: CompareTerm::Binary(b"hellp".to_vec()),
            signature: signature.clone(),
            key_list: key_list(pub_key.clone(), "secp256r1"),
        }],
    };
    assert_eq!(
        run_ops(&tamper_data)[0],
        SignResult::Bytes(b"false".to_vec())
    );

    let mut bad_sig = signature;
    bad_sig[10] ^= 1;
    let tamper_sig = CryptoSignCase {
        ops: vec![CryptoSignOp::VerifyWithKey {
            hash: b"sha256".to_vec(),
            data: CompareTerm::Binary(b"hello".to_vec()),
            signature: bad_sig,
            key_list: key_list(pub_key.clone(), "secp256r1"),
        }],
    };
    assert_eq!(
        run_ops(&tamper_sig)[0],
        SignResult::Bytes(b"false".to_vec())
    );
    let _ = priv_key;
}

#[test]
fn ecdsa_sign_verify_reject_malformed_keys() {
    let sig = vec![0u8; 8];
    let sign_cases = vec![
        (
            CompareTerm::Atom(b"bad".to_vec()),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![
                    CompareTerm::Atom(b"bad".to_vec()),
                    CompareTerm::Atom(b"secp256r1".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![CompareTerm::Binary(vec![1; 32])],
                Box::new(CompareTerm::Nil),
            ),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![
                    CompareTerm::Binary(vec![1; 31]),
                    CompareTerm::Atom(b"secp256r1".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![
                    CompareTerm::Binary(vec![1; 32]),
                    CompareTerm::Atom(b"x25519".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![
                    CompareTerm::Binary(vec![1; 32]),
                    CompareTerm::Atom(b"bogus".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
            "Couldn't get ECDSA private key",
        ),
        (
            CompareTerm::List(
                vec![
                    CompareTerm::Binary(vec![0; 32]),
                    CompareTerm::Atom(b"secp256r1".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
            "Unexpected error",
        ),
    ];
    for (idx, (key_list, expected_msg)) in sign_cases.into_iter().enumerate() {
        let case = CryptoSignCase {
            ops: vec![CryptoSignOp::SignWithKey {
                hash: b"sha256".to_vec(),
                data: CompareTerm::Binary(b"hello".to_vec()),
                key_list,
            }],
        };
        match &run_ops(&case)[0] {
            SignResult::Raise(exc) => assert_crypto_error_3tuple(exc, "badarg", expected_msg),
            other => panic!("sign case {idx}: expected {expected_msg:?}, got {other:?}"),
        }
    }
    let verify_cases = vec![
        CompareTerm::Atom(b"bad".to_vec()),
        CompareTerm::List(
            vec![
                CompareTerm::Atom(b"bad".to_vec()),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![1; 65])],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1; 65]),
                CompareTerm::Atom(b"ed25519".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1; 65]),
                CompareTerm::Atom(b"bogus".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![0; 65]),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
    ];
    for (idx, key_list) in verify_cases.into_iter().enumerate() {
        let case = CryptoSignCase {
            ops: vec![CryptoSignOp::VerifyWithKey {
                hash: b"sha256".to_vec(),
                data: CompareTerm::Binary(b"hello".to_vec()),
                signature: sig.clone(),
                key_list,
            }],
        };
        match &run_ops(&case)[0] {
            SignResult::Raise(exc) => {
                assert_crypto_error_3tuple(exc, "badarg", "Couldn't get ECDSA public key");
            }
            other => panic!(
                "verify case {idx}: expected Couldn't get ECDSA public key, got {other:?}"
            ),
        }
    }
}

#[test]
fn ecdsa_generate_and_sign_oom_sweep() {
    for (label, kind) in [("generate_key", 7u8), ("sign", 11u8)] {
        let mut saw_oom = false;
        let mut saw_ok = false;
        for fail_at in 1..=16 {
            let mut oom = false;
            let mut ok_res = false;
            let mut leaked = false;
            assert!(unsafe {
                ffi::avm_shim_crypto_oom_sweep_run(kind, fail_at, &mut oom, &mut ok_res, &mut leaked)
            });
            assert!(!leaked, "{label} leaked at fail_at={fail_at}");
            saw_oom |= oom;
            saw_ok |= ok_res;
        }
        assert!(saw_oom && saw_ok, "{label}: saw_oom={saw_oom} saw_ok={saw_ok}");
    }
}
