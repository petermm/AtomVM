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

use atomvm_ephyra::{
    crypto_sign_cases, encode_crypto_sign_ops, ffi, parse_compare_desc_prefix, CompareTerm,
    CryptoSignCase, CryptoSignOp,
};

fn skip_descriptor(bytes: &[u8], pos: &mut usize) -> bool {
    let Some(&tag) = bytes.get(*pos) else {
        return false;
    };
    *pos += 1;
    match tag {
        0 => true,
        1 | 3 | 10 | 11 | 12 => {
            *pos += 8;
            *pos <= bytes.len()
        }
        2 => {
            let Some(&len) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1 + 1 + len as usize;
            *pos <= bytes.len()
        }
        4 => {
            let Some(len) = bytes
                .get(*pos..*pos + 2)
                .map(|b| u16::from_le_bytes(b.try_into().unwrap()) as usize)
            else {
                return false;
            };
            *pos += 2 + len;
            *pos <= bytes.len()
        }
        5 => {
            let Some(len) = bytes
                .get(*pos + 1..*pos + 3)
                .map(|b| u16::from_le_bytes(b.try_into().unwrap()) as usize)
            else {
                return false;
            };
            *pos += 1 + 2 + len;
            *pos <= bytes.len()
        }
        6 => {
            let Some(arity) = bytes
                .get(*pos..*pos + 2)
                .map(|b| u16::from_le_bytes(b.try_into().unwrap()) as usize)
            else {
                return false;
            };
            *pos += 2;
            (0..arity).all(|_| skip_descriptor(bytes, pos))
        }
        7 => {
            let Some(count) = bytes
                .get(*pos..*pos + 2)
                .map(|b| u16::from_le_bytes(b.try_into().unwrap()) as usize)
            else {
                return false;
            };
            *pos += 2;
            (0..count).all(|_| skip_descriptor(bytes, pos)) && skip_descriptor(bytes, pos)
        }
        8 => {
            let Some(&count) = bytes.get(*pos) else {
                return false;
            };
            *pos += 1;
            (0..count).all(|_| skip_descriptor(bytes, pos) && skip_descriptor(bytes, pos))
        }
        9 => {
            let Some(len) = bytes
                .get(*pos..*pos + 2)
                .map(|b| u16::from_le_bytes(b.try_into().unwrap()) as usize)
            else {
                return false;
            };
            *pos += 2 + len;
            *pos <= bytes.len()
        }
        _ => false,
    }
}

#[derive(Debug, PartialEq)]
enum SignResult {
    Ok,
    /// (signature bytes) for sign, (atom bytes) for verify result
    Bytes(Vec<u8>),
    Fail,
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
            CryptoSignOp::GenerateKey { .. } => {
                assert!(skip_descriptor(&out, &mut pos), "genkey result must parse");
                if status == 1 {
                    SignResult::Ok
                } else {
                    SignResult::Fail
                }
            }
            CryptoSignOp::Sign { .. } | CryptoSignOp::SignWithKey { .. } => {
                if status == 1 {
                    let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                    pos += 8;
                    let bytes = out[pos..pos + len].to_vec();
                    pos += len;
                    SignResult::Bytes(bytes)
                } else {
                    let (_t, consumed) =
                        parse_compare_desc_prefix(&out[pos..]).expect("exception must parse");
                    pos += consumed;
                    SignResult::Fail
                }
            }
            CryptoSignOp::Verify { .. } | CryptoSignOp::VerifyWithKey { .. } => {
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("result must parse");
                pos += consumed;
                if status == 1 {
                    match term {
                        CompareTerm::Atom(bytes) => SignResult::Bytes(bytes),
                        other => panic!("verify result must be an atom, got {other:?}"),
                    }
                } else {
                    SignResult::Fail
                }
            }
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

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            CryptoSignOp::GenerateKey { curve } => {
                if VALID_CURVES.contains(&curve.as_slice()) || curve.as_slice() == b"x25519" {
                    assert_eq!(actual, &SignResult::Ok, "op={op:?} case={case:?}");
                    slots.push(curve.clone());
                } else {
                    assert_eq!(actual, &SignResult::Fail, "op={op:?} case={case:?}");
                }
            }
            CryptoSignOp::Sign { slot, hash, data } => {
                let valid = VALID_CURVES.contains(&slots[*slot as usize].as_slice())
                    && VALID_HASHES.contains(&hash.as_slice())
                    && flatten(data).is_some();
                if valid {
                    match actual {
                        SignResult::Bytes(sig) => {
                            assert!(
                                der_signature_well_formed(sig),
                                "op={op:?} sig={sig:?} case={case:?}"
                            );
                        }
                        other => panic!("expected signature, got {other:?} op={op:?}"),
                    }
                } else {
                    assert_eq!(actual, &SignResult::Fail, "op={op:?} case={case:?}");
                }
            }
            CryptoSignOp::SignWithKey { .. } | CryptoSignOp::VerifyWithKey { .. } => {
                unreachable!("generator does not emit explicit-key ops")
            }
            CryptoSignOp::Verify {
                slot,
                hash,
                data,
                signature: _,
            } => {
                let valid = VALID_CURVES.contains(&slots[*slot as usize].as_slice())
                    && VALID_HASHES.contains(&hash.as_slice())
                    && flatten(data).is_some();
                if valid {
                    // Random signature bytes were not produced by signing in
                    // this run (signatures here are never fed back), so
                    // verification must answer false rather than fail.
                    assert_eq!(
                        actual,
                        &SignResult::Bytes(b"false".to_vec()),
                        "op={op:?} case={case:?}"
                    );
                } else {
                    assert_eq!(actual, &SignResult::Fail, "op={op:?} case={case:?}");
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
    let global = Global::new();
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
    // The result descriptor is a {Pub, Priv} tuple of binaries; pub keys
    // are 65 bytes for secp256r1, beyond the compare parser's binary limit,
    // so parse it directly.
    let bytes = &out[1..out_len];
    assert_eq!(bytes[0], 6, "expected tuple tag");
    assert_eq!(u16::from_le_bytes(bytes[1..3].try_into().unwrap()), 2);
    let mut pos = 3usize;
    let mut read_binary = |pos: &mut usize| -> Vec<u8> {
        assert_eq!(bytes[*pos], 4, "expected binary tag");
        let len = u16::from_le_bytes(bytes[*pos + 1..*pos + 3].try_into().unwrap()) as usize;
        *pos += 3;
        let data = bytes[*pos..*pos + len].to_vec();
        *pos += len;
        data
    };
    let pub_key = read_binary(&mut pos);
    let priv_key = read_binary(&mut pos);
    assert_eq!(pos, bytes.len());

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

struct Global(*mut std::ffi::c_void);

impl Global {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null(), "globalcontext_new failed");
        Self(ptr)
    }
}

impl Drop for Global {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_global_destroy(self.0) };
    }
}

#[test]
fn ecdsa_sign_verify_reject_malformed_keys() {
    let sig = vec![0u8; 8];
    let sign_cases = vec![
        CompareTerm::Atom(b"bad".to_vec()),
        CompareTerm::List(
            vec![
                CompareTerm::Atom(b"bad".to_vec()),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![1; 32])],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1; 31]),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1; 32]),
                CompareTerm::Atom(b"x25519".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1; 32]),
                CompareTerm::Atom(b"bogus".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![0; 32]),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ),
    ];
    for key_list in sign_cases {
        let case = CryptoSignCase {
            ops: vec![CryptoSignOp::SignWithKey {
                hash: b"sha256".to_vec(),
                data: CompareTerm::Binary(b"hello".to_vec()),
                key_list,
            }],
        };
        assert_eq!(run_ops(&case)[0], SignResult::Fail);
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
    for key_list in verify_cases {
        let case = CryptoSignCase {
            ops: vec![CryptoSignOp::VerifyWithKey {
                hash: b"sha256".to_vec(),
                data: CompareTerm::Binary(b"hello".to_vec()),
                signature: sig.clone(),
                key_list,
            }],
        };
        match &run_ops(&case)[0] {
            SignResult::Fail => {}
            SignResult::Bytes(bytes) if bytes == b"false" => {}
            other => panic!("unexpected verify result {other:?}"),
        }
    }
}
