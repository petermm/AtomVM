//! Properties for ECDH key agreement (`crypto:compute_key/4`) in
//! `src/libAtomVM/otp_crypto.c`, driven through the registered NIF under
//! a real process context using keys generated in the same run.
//!
//! The oracle is symmetry: the shared secret computed from (A priv,
//! B pub) must equal the one from (B priv, A pub), with the curve's field
//! size in bytes. Type/curve mismatches and unknown types fail.

use atomvm_ephyra::{
    assert_crypto_error_3tuple, assert_crypto_error_atom, crypto_compute_cases,
    encode_crypto_compute_ops, ffi, parse_compare_desc_prefix, CompareTerm, CryptoComputeCase,
    CryptoComputeOp, CryptoException,
};
use std::collections::HashMap;

#[derive(Debug, PartialEq)]
enum ComputeResult {
    Ok(CompareTerm),
    Secret(Vec<u8>),
    Raise(CryptoException),
}

fn run_ops(case: &CryptoComputeCase) -> Vec<ComputeResult> {
    let ops = encode_crypto_compute_ops(case);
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
    assert!(ok, "crypto compute shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let status = out[pos];
        pos += 1;
        let result = match op {
            CryptoComputeOp::GenerateKey { .. } => match status {
                1 => {
                    let (term, consumed) =
                        parse_compare_desc_prefix(&out[pos..]).expect("genkey result must parse");
                    pos += consumed;
                    ComputeResult::Ok(term)
                }
                0 => {
                    let (class, used_class) =
                        parse_compare_desc_prefix(&out[pos..]).expect("exception class");
                    pos += used_class;
                    let (reason, used_reason) =
                        parse_compare_desc_prefix(&out[pos..]).expect("exception reason");
                    pos += used_reason;
                    ComputeResult::Raise(CryptoException { class, reason })
                }
                other => panic!("unexpected shim status {other}"),
            },
            CryptoComputeOp::Compute { .. } => match status {
                1 => {
                    let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                    pos += 8;
                    let bytes = out[pos..pos + len].to_vec();
                    pos += len;
                    ComputeResult::Secret(bytes)
                }
                0 => {
                    let (class, used_class) =
                        parse_compare_desc_prefix(&out[pos..]).expect("exception class");
                    pos += used_class;
                    let (reason, used_reason) =
                        parse_compare_desc_prefix(&out[pos..]).expect("exception reason");
                    pos += used_reason;
                    ComputeResult::Raise(CryptoException { class, reason })
                }
                other => panic!("unexpected shim status {other}"),
            },
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn expected_keypair_shape(curve: &[u8]) -> (usize, usize, Option<u8>) {
    match curve {
        b"secp256r1" | b"prime256v1" | b"secp256k1" | b"brainpoolP256r1" => (65, 32, Some(0x04)),
        b"secp384r1" | b"brainpoolP384r1" => (97, 48, Some(0x04)),
        b"secp521r1" => (133, 66, Some(0x04)),
        b"brainpoolP512r1" => (129, 64, Some(0x04)),
        b"x25519" | b"ed25519" => (32, 32, None),
        b"x448" => (56, 56, None),
        b"ed448" => (57, 57, None),
        other => panic!("unexpected curve in assert_keypair: {other:?}"),
    }
}

fn assert_keypair(result: &ComputeResult, curve: &[u8]) {
    let (pub_len, priv_len, prefix) = expected_keypair_shape(curve);
    match result {
        ComputeResult::Ok(CompareTerm::Tuple(items)) if items.len() == 2 => {
            match &items[0] {
                CompareTerm::Binary(b) if b.len() == pub_len => {
                    if let Some(p) = prefix {
                        assert_eq!(b[0], p, "bad SEC1 prefix for {curve:?}: {b:?}");
                    }
                }
                other => panic!("bad pubkey for {curve:?} (expected {pub_len} bytes): {other:?}"),
            }
            assert!(
                matches!(&items[1], CompareTerm::Binary(b) if b.len() == priv_len),
                "bad privkey for {curve:?} (expected {priv_len} bytes): {:?}",
                items[1]
            );
        }
        other => panic!("expected keypair tuple for {curve:?}, got {other:?}"),
    }
}

const GENKEY_CURVES: &[&[u8]] = &[
    b"secp256r1",
    b"secp384r1",
    b"secp521r1",
    b"secp256k1",
    b"brainpoolP256r1",
    b"brainpoolP384r1",
    b"brainpoolP512r1",
    b"x25519",
    b"x448",
];

fn field_size(curve: &[u8]) -> usize {
    match curve {
        b"secp384r1" | b"brainpoolP384r1" => 48,
        b"secp521r1" => 66,
        b"brainpoolP512r1" => 64,
        b"x448" => 56,
        _ => 32,
    }
}

fn is_montgomery(curve: &[u8]) -> bool {
    matches!(curve, b"x25519" | b"x448")
}

#[ephyra::test(gen = crypto_compute_cases())]
fn crypto_compute_matches_model(case: CryptoComputeCase) {
    let results = run_ops(&case);
    let mut slots: Vec<Vec<u8>> = Vec::new();
    let mut secrets: HashMap<(u8, u8), Vec<u8>> = HashMap::new();

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            CryptoComputeOp::GenerateKey { curve } => {
                if curve == b"x448" && !cfg!(has_x448) {
                    let ComputeResult::Raise(exc) = actual else {
                        panic!("expected unsupported X448, got {actual:?}");
                    };
                    assert_crypto_error_3tuple(exc, "badarg", "Unsupported key type or parameter");
                } else if GENKEY_CURVES.contains(&curve.as_slice()) {
                    assert_keypair(actual, curve);
                    slots.push(curve.clone());
                } else {
                    match actual {
                        ComputeResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
                        other => panic!("expected badarg raise for {op:?}, got {other:?}"),
                    }
                }
            }
            CryptoComputeOp::Compute {
                key_type,
                curve,
                priv_slot,
                pub_slot,
            } => {
                let priv_curve = &slots[*priv_slot as usize];
                let pub_curve = &slots[*pub_slot as usize];
                let type_ok = match key_type.as_slice() {
                    b"ecdh" => true,
                    b"eddh" => is_montgomery(curve),
                    _ => false,
                };
                let valid = type_ok && curve == priv_curve && curve == pub_curve;
                if valid {
                    let secret = match actual {
                        ComputeResult::Secret(bytes) => bytes.clone(),
                        other => panic!("expected secret, got {other:?} op={op:?}"),
                    };
                    assert_eq!(secret.len(), field_size(curve), "op={op:?} case={case:?}");
                    assert!(
                        secret.iter().any(|&b| b != 0),
                        "shared secret must not be all zero: op={op:?}"
                    );
                    let pair = (*priv_slot).min(*pub_slot);
                    let pair = (pair, (*priv_slot).max(*pub_slot));
                    match secrets.get(&pair) {
                        Some(existing) => assert_eq!(
                            &secret, existing,
                            "secret must be symmetric: op={op:?} case={case:?}"
                        ),
                        None => {
                            assert!(
                                !secrets.values().any(|v| v == &secret),
                                "distinct pairs must not share a secret: op={op:?}"
                            );
                            secrets.insert(pair, secret);
                        }
                    }
                } else {
                    match actual {
                        ComputeResult::Raise(exc) if !type_ok => {
                            assert_crypto_error_atom(exc, "badarg");
                        }
                        #[cfg(has_libsodium)]
                        ComputeResult::Raise(exc) if curve == b"x25519" => {
                            assert_crypto_error_atom(exc, "badarg");
                        }
                        ComputeResult::Raise(exc) => {
                            assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
                        }
                        other => panic!("expected error raise for {op:?}, got {other:?}"),
                    }
                }
            }
        }
    }
}

#[test]
fn compute_key_symmetry_deterministic() {
    let case = CryptoComputeCase {
        ops: vec![
            CryptoComputeOp::GenerateKey {
                curve: b"x25519".to_vec(),
            },
            CryptoComputeOp::GenerateKey {
                curve: b"x25519".to_vec(),
            },
            CryptoComputeOp::GenerateKey {
                curve: b"secp256r1".to_vec(),
            },
            CryptoComputeOp::Compute {
                key_type: b"eddh".to_vec(),
                curve: b"x25519".to_vec(),
                priv_slot: 0,
                pub_slot: 1,
            },
            CryptoComputeOp::Compute {
                key_type: b"eddh".to_vec(),
                curve: b"x25519".to_vec(),
                priv_slot: 1,
                pub_slot: 0,
            },
            CryptoComputeOp::Compute {
                key_type: b"ecdh".to_vec(),
                curve: b"secp256r1".to_vec(),
                priv_slot: 2,
                pub_slot: 2,
            },
            CryptoComputeOp::Compute {
                key_type: b"eddh".to_vec(),
                curve: b"secp256r1".to_vec(),
                priv_slot: 2,
                pub_slot: 2,
            },
        ],
    };
    let results = run_ops(&case);
    assert_keypair(&results[0], b"x25519");
    assert_keypair(&results[1], b"x25519");
    assert_keypair(&results[2], b"secp256r1");
    match (&results[3], &results[4]) {
        (ComputeResult::Secret(a), ComputeResult::Secret(b)) => {
            assert_eq!(a, b, "DH secrets must agree");
            assert_eq!(a.len(), 32);
        }
        other => panic!("expected DH secrets, got {other:?}"),
    }
    assert!(
        matches!(&results[5], ComputeResult::Secret(s) if s.len() == 32),
        "secp256r1 self-agreement: {:?}",
        results[5]
    );
    match &results[6] {
        ComputeResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
        other => panic!("eddh rejects Weierstrass curves with badarg, got {other:?}"),
    }
}

#[test]
fn compute_key_rejects_curve_type_and_key_errors() {
    let other_curve: &[u8] = if cfg!(has_x448) { b"x448" } else { b"secp384r1" };
    let case = CryptoComputeCase {
        ops: vec![
            CryptoComputeOp::GenerateKey {
                curve: other_curve.to_vec(),
            },
            CryptoComputeOp::GenerateKey {
                curve: b"secp256r1".to_vec(),
            },
            CryptoComputeOp::Compute {
                key_type: b"ecdh".to_vec(),
                curve: b"ed25519".to_vec(),
                priv_slot: 1,
                pub_slot: 1,
            },
            CryptoComputeOp::Compute {
                key_type: b"ecdh".to_vec(),
                curve: b"bogus".to_vec(),
                priv_slot: 1,
                pub_slot: 1,
            },
            CryptoComputeOp::Compute {
                key_type: b"ecdh".to_vec(),
                curve: b"secp256r1".to_vec(),
                priv_slot: 0,
                pub_slot: 0,
            },
            CryptoComputeOp::Compute {
                key_type: b"eddh".to_vec(),
                curve: b"x25519".to_vec(),
                priv_slot: 0,
                pub_slot: 0,
            },
        ],
    };
    let results = run_ops(&case);
    assert_keypair(&results[0], other_curve);
    assert_keypair(&results[1], b"secp256r1");
    for index in [2, 3] {
        match &results[index] {
            ComputeResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
            other => panic!("op {index}: expected badarg, got {other:?}"),
        }
    }
    match &results[4] {
        ComputeResult::Raise(exc) => {
            assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
        }
        other => panic!("op 4: expected Unexpected error, got {other:?}"),
    }
    match &results[5] {
        #[cfg(has_libsodium)]
        ComputeResult::Raise(exc) => {
            assert_crypto_error_atom(exc, "badarg");
        }
        #[cfg(not(has_libsodium))]
        ComputeResult::Raise(exc) => {
            assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
        }
        other => panic!("op 5: expected error, got {other:?}"),
    }
}

#[test]
fn compute_key_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(12, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "compute_key leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
