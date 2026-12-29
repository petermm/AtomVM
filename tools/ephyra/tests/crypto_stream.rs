//! Properties for the streaming crypto hash API (`crypto:hash_init/1`,
//! `hash_update/2`, `hash_final/1`) in `src/libAtomVM/otp_crypto.c`.
//!
//! Updates clone the hash state: the original context stays usable and the
//! returned context carries the extended input. Finals likewise clone, so
//! a context can be finalized repeatedly. The model tracks each slot's
//! algorithm and accumulated bytes; digests come from the shared
//! pure-Rust oracle in the library.

use atomvm_ephyra::{
    assert_crypto_error_3tuple, assert_crypto_error_atom, crypto_stream_cases,
    encode_crypto_stream_ops, ffi, md5, parse_compare_desc_prefix, sha1, sha256_with_iv,
    sha512_with_iv, CompareTerm, CryptoException, CryptoStreamCase, CryptoStreamOp, SHA224_IV,
    SHA256_IV, SHA384_IV, SHA512_IV,
};

#[derive(Debug, PartialEq)]
enum StreamResult {
    Ok,
    Raise(CryptoException),
    Digest(Vec<u8>),
}

fn run_ops(case: &CryptoStreamCase) -> Vec<StreamResult> {
    let ops = encode_crypto_stream_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_stream_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto stream shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let status = out[pos];
        pos += 1;
        let result = match (op, status) {
            (CryptoStreamOp::Init { .. } | CryptoStreamOp::Update { .. }, 1) => StreamResult::Ok,
            (CryptoStreamOp::Final { .. }, 1) => {
                let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                StreamResult::Digest(bytes)
            }
            (_, 0) => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                StreamResult::Raise(CryptoException { class, reason })
            }
            (_, other) => panic!("unexpected crypto_stream status byte {other}"),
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

fn digest(algo: &[u8], data: &[u8]) -> Option<Vec<u8>> {
    match algo {
        b"md5" => Some(md5(data).to_vec()),
        b"sha" => Some(sha1(data).to_vec()),
        b"sha224" => Some(sha256_with_iv(data, &SHA224_IV)[..28].to_vec()),
        b"sha256" => Some(sha256_with_iv(data, &SHA256_IV).to_vec()),
        b"sha384" => Some(sha512_with_iv(data, &SHA384_IV)[..48].to_vec()),
        b"sha512" => Some(sha512_with_iv(data, &SHA512_IV).to_vec()),
        _ => None,
    }
}

#[ephyra::test(gen = crypto_stream_cases())]
fn crypto_stream_matches_model(case: CryptoStreamCase) {
    let results = run_ops(&case);
    // (algo, accumulated data) per live slot, in creation order.
    let mut slots: Vec<(Vec<u8>, Vec<u8>)> = Vec::new();

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            CryptoStreamOp::Init { algo } => {
                if digest(algo, b"").is_some() {
                    // The oracle covers exactly the init-supported set used
                    // by the generator; unknown names fail init.
                    assert_eq!(actual, &StreamResult::Ok, "op={op:?}");
                    slots.push((algo.clone(), Vec::new()));
                } else {
                    match actual {
                        StreamResult::Raise(exc) => {
                            assert_crypto_error_3tuple(exc, "badarg", "Bad digest type");
                        }
                        other => panic!("expected Bad digest type, got {other:?} op={op:?}"),
                    }
                }
            }
            CryptoStreamOp::Update { slot, data } => match flatten(data) {
                Some(bytes) => {
                    assert_eq!(actual, &StreamResult::Ok, "op={op:?} case={case:?}");
                    // Update clones the state: the source slot is unchanged
                    // and the result is a new slot.
                    let (algo, existing) = slots[*slot as usize].clone();
                    let mut extended = existing;
                    extended.extend_from_slice(&bytes);
                    slots.push((algo, extended));
                }
                None => match actual {
                    StreamResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
                    other => panic!("expected badarg, got {other:?} op={op:?}"),
                },
            },
            CryptoStreamOp::Final { slot } => {
                let (algo, data) = &slots[*slot as usize];
                let expected = digest(algo, data).expect("slot algo is supported");
                assert_eq!(
                    actual,
                    &StreamResult::Digest(expected),
                    "op={op:?} case={case:?}"
                );
            }
            CryptoStreamOp::InitBadAlgo { .. } => match actual {
                StreamResult::Raise(exc) => {
                    assert_crypto_error_3tuple(exc, "badarg", "Bad digest type");
                }
                other => panic!("expected Bad digest type, got {other:?} op={op:?}"),
            },
            CryptoStreamOp::UpdateBad { .. } | CryptoStreamOp::FinalBad => match actual {
                StreamResult::Raise(exc) => {
                    assert_crypto_error_3tuple(exc, "badarg", "Bad state");
                }
                other => panic!("expected Bad state, got {other:?} op={op:?}"),
            },
        }
    }
}

#[test]
fn crypto_stream_clone_semantics() {
    let case = CryptoStreamCase {
        ops: vec![
            CryptoStreamOp::Init {
                algo: b"sha256".to_vec(),
            },
            CryptoStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"ab".to_vec()),
            },
            CryptoStreamOp::Update {
                slot: 1,
                data: CompareTerm::Binary(b"c".to_vec()),
            },
            CryptoStreamOp::Final { slot: 0 },
            CryptoStreamOp::Final { slot: 1 },
            CryptoStreamOp::Final { slot: 2 },
            CryptoStreamOp::Update {
                slot: 2,
                data: CompareTerm::Atom(b"bad".to_vec()),
            },
            CryptoStreamOp::Init {
                algo: b"bogus".to_vec(),
            },
        ],
    };
    let results = run_ops(&case);
    let hex = |s: &str| {
        (0..s.len())
            .step_by(2)
            .map(|i| u8::from_str_radix(&s[i..i + 2], 16).unwrap())
            .collect()
    };
    assert_eq!(results[0], StreamResult::Ok);
    assert_eq!(results[1], StreamResult::Ok);
    assert_eq!(results[2], StreamResult::Ok);
    // Slot 0 still hashes the empty input (update cloned instead of mutating).
    assert_eq!(
        results[3],
        StreamResult::Digest(hex(
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        ))
    );
    assert_eq!(
        results[4],
        StreamResult::Digest(sha256_with_iv(b"ab", &SHA256_IV).to_vec())
    );
    assert_eq!(
        results[5],
        StreamResult::Digest(hex(
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        ))
    );
    match &results[6] {
        StreamResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
        other => panic!("expected badarg on invalid iodata, got {other:?}"),
    }
    match &results[7] {
        StreamResult::Raise(exc) => assert_crypto_error_3tuple(exc, "badarg", "Bad digest type"),
        other => panic!("expected Bad digest type on unknown algo, got {other:?}"),
    }
}

#[test]
fn crypto_stream_oom_sweep() {
    for (label, kind) in [("hash_init", 1u8), ("hash_update", 10u8)] {
        let mut saw_oom = false;
        let mut saw_ok = false;
        for fail_at in 1..=12 {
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
