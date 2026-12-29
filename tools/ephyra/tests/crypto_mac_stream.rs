//! Properties for the streaming MAC API (`crypto:mac_init/3`,
//! `mac_update/2`, `mac_final/1`, `mac_finalN/2`) in
//! `src/libAtomVM/otp_crypto.c`.
//!
//! Updates mutate the context in place (unlike the hash stream, which
//! clones); finalizing consumes it, after which update/final fail.
//! Expected MACs come from the shared HMAC oracle and a CMAC oracle
//! (RFC 4493) over the AES oracle, pinned to a Python `cryptography`
//! vector. Slot terms are rooted in the process dictionary by the shim.

use atomvm_ephyra::{
    assert_crypto_error_3tuple, crypto_mac_stream_cases, encode_crypto_mac_stream_ops, ffi,
    oracle_cmac, oracle_hmac, parse_compare_desc_prefix, CompareTerm, CryptoException,
    CryptoMacStreamCase, CryptoMacStreamOp,
};

#[derive(Debug, PartialEq)]
enum StreamResult {
    Ok,
    Raise(CryptoException),
    Mac(Vec<u8>),
}

fn run_ops(case: &CryptoMacStreamCase) -> Vec<StreamResult> {
    let ops = encode_crypto_mac_stream_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_mac_stream_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto mac stream shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let status = out[pos];
        pos += 1;
        let result = match (op, status) {
            (CryptoMacStreamOp::Init { .. } | CryptoMacStreamOp::Update { .. }, 1) => {
                StreamResult::Ok
            }
            (CryptoMacStreamOp::Final { .. } | CryptoMacStreamOp::FinalN { .. }, 1) => {
                let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                StreamResult::Mac(bytes)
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
            (_, other) => panic!("unexpected crypto_mac_stream status byte {other}"),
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

fn mac_of(model: &SlotModel) -> Vec<u8> {
    match &model.kind {
        MacKind::Hmac(algo) => {
            oracle_hmac(algo, &model.key, &model.data).expect("supported digest")
        }
        MacKind::Cmac => oracle_cmac(&model.key, &model.data),
    }
}

#[derive(Clone, PartialEq)]
enum MacKind {
    Hmac(Vec<u8>),
    Cmac,
}

struct SlotModel {
    kind: MacKind,
    key: Vec<u8>,
    data: Vec<u8>,
    finalized: bool,
}

#[ephyra::test(gen = crypto_mac_stream_cases())]
fn crypto_mac_stream_matches_model(case: CryptoMacStreamCase) {
    let results = run_ops(&case);
    let mut slots: Vec<SlotModel> = Vec::new();

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match op {
            CryptoMacStreamOp::Init {
                mac_type,
                sub_type,
                key,
            } => {
                let expected = init_model(mac_type, sub_type, key);
                match (expected, actual) {
                    (Ok(model), StreamResult::Ok) => {
                        slots.push(model);
                    }
                    (Err(msg), StreamResult::Raise(exc)) => {
                        assert_crypto_error_3tuple(exc, "badarg", msg);
                    }
                    (exp, got) => panic!("init mismatch got={got:?} expected_ok={} op={op:?} case={case:?}", exp.is_ok()),
                }
            }
            CryptoMacStreamOp::Update { slot, data } => {
                let model = &mut slots[*slot as usize];
                match (flatten(data), model.finalized, actual) {
                    (Some(bytes), false, StreamResult::Ok) => {
                        model.data.extend_from_slice(&bytes);
                    }
                    // nif_crypto_mac_update validates iodata ("Bad text") before
                    // calling psa_mac_update (which fails with "Unexpected error").
                    (None, _, StreamResult::Raise(exc)) => {
                        assert_crypto_error_3tuple(exc, "badarg", "Bad text");
                    }
                    (Some(_), true, StreamResult::Raise(exc)) => {
                        assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
                    }
                    (_, _, got) => panic!("update mismatch got={got:?} op={op:?} case={case:?}"),
                }
            }
            CryptoMacStreamOp::Final { slot } => {
                let model = &mut slots[*slot as usize];
                if model.finalized {
                    match actual {
                        StreamResult::Raise(exc) => {
                            assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
                        }
                        other => panic!("expected Unexpected error, got {other:?} op={op:?}"),
                    }
                } else {
                    let expected = mac_of(model);
                    model.finalized = true;
                    assert_eq!(
                        actual,
                        &StreamResult::Mac(expected),
                        "op={op:?} case={case:?}"
                    );
                }
            }
            CryptoMacStreamOp::FinalN { slot, len } => {
                let model = &mut slots[*slot as usize];
                let requested = match len {
                    // term_is_integer: immediate ints only, and must be > 0.
                    CompareTerm::Int(v) if (-(1i64 << 59)..(1i64 << 59)).contains(v) && *v > 0 => {
                        Some(*v as usize)
                    }
                    _ => None,
                };
                match (model.finalized, requested) {
                    // nif_crypto_mac_finaln validates len ("Bad length") before
                    // calling psa_mac_sign_finish (which fails with "Unexpected error").
                    (_, None) => match actual {
                        StreamResult::Raise(exc) => {
                            assert_crypto_error_3tuple(exc, "badarg", "Bad length");
                        }
                        other => panic!("expected Bad length, got {other:?} op={op:?}"),
                    },
                    (true, Some(_)) => match actual {
                        StreamResult::Raise(exc) => {
                            assert_crypto_error_3tuple(exc, "badarg", "Unexpected error");
                        }
                        other => panic!("expected Unexpected error, got {other:?} op={op:?}"),
                    },
                    (false, Some(requested)) => {
                        let full = mac_of(model);
                        model.finalized = true;
                        assert_eq!(
                            actual,
                            &StreamResult::Mac(full[..requested.min(full.len())].to_vec()),
                            "op={op:?} case={case:?}"
                        );
                    }
                }
            }
            CryptoMacStreamOp::UpdateBad { .. }
            | CryptoMacStreamOp::FinalBad
            | CryptoMacStreamOp::FinalNBad { .. } => match actual {
                StreamResult::Raise(exc) => assert_crypto_error_3tuple(exc, "badarg", "Bad ref"),
                other => panic!("expected Bad ref, got {other:?} op={op:?}"),
            },
        }
    }
}

fn init_model(
    mac_type: &[u8],
    sub_type: &[u8],
    key_term: &CompareTerm,
) -> Result<SlotModel, &'static str> {
    let Some(key) = flatten(key_term) else {
        return Err("Expected a binary or a list");
    };
    let kind = match (mac_type, sub_type) {
        (b"hmac", b"md5" | b"sha" | b"sha224" | b"sha256" | b"sha384" | b"sha512") => {
            MacKind::Hmac(sub_type.to_vec())
        }
        (b"hmac", _) => return Err("Bad digest algorithm for HMAC"),
        (b"cmac", b"aes_128_cbc" | b"aes_128_ecb") if key.len() == 16 => MacKind::Cmac,
        (b"cmac", b"aes_192_cbc" | b"aes_192_ecb") if key.len() == 24 => MacKind::Cmac,
        (b"cmac", b"aes_256_cbc" | b"aes_256_ecb") if key.len() == 32 => MacKind::Cmac,
        (
            b"cmac",
            b"aes_128_cbc" | b"aes_128_ecb" | b"aes_192_cbc" | b"aes_192_ecb" | b"aes_256_cbc"
            | b"aes_256_ecb",
        ) => return Err("Bad key size"),
        (b"cmac", _) => return Err("Unknown cipher"),
        _ => return Err("Unknown mac algorithm"),
    };
    Ok(SlotModel {
        kind,
        key,
        data: Vec::new(),
        finalized: false,
    })
}

#[test]
fn cmac_known_vector_and_final_semantics() {
    // Python cryptography CMAC(AES(bytes(range(16)))) over b"abc".
    let case = CryptoMacStreamCase {
        ops: vec![
            CryptoMacStreamOp::Init {
                mac_type: b"cmac".to_vec(),
                sub_type: b"aes_128_cbc".to_vec(),
                key: CompareTerm::Binary((0u8..16).collect()),
            },
            CryptoMacStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"ab".to_vec()),
            },
            CryptoMacStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"c".to_vec()),
            },
            CryptoMacStreamOp::Final { slot: 0 },
            CryptoMacStreamOp::Final { slot: 0 },
            CryptoMacStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"more".to_vec()),
            },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], StreamResult::Ok);
    assert_eq!(results[1], StreamResult::Ok);
    assert_eq!(results[2], StreamResult::Ok);
    assert_eq!(
        results[3],
        StreamResult::Mac(vec![
            0x0a, 0x54, 0xa6, 0xa4, 0x25, 0xd4, 0x84, 0x38, 0xc3, 0xf8, 0xbb, 0xe0, 0x9b, 0xf9,
            0x44, 0xcc,
        ])
    );
    match &results[4] {
        StreamResult::Raise(exc) => assert_crypto_error_3tuple(exc, "badarg", "Unexpected error"),
        other => panic!("expected Unexpected error after final, got {other:?}"),
    }
    match &results[5] {
        StreamResult::Raise(exc) => assert_crypto_error_3tuple(exc, "badarg", "Unexpected error"),
        other => panic!("expected Unexpected error on update after final, got {other:?}"),
    }
}

#[test]
fn mac_stream_hmac_and_finaln() {
    let case = CryptoMacStreamCase {
        ops: vec![
            CryptoMacStreamOp::Init {
                mac_type: b"hmac".to_vec(),
                sub_type: b"sha256".to_vec(),
                key: CompareTerm::Binary(b"Jefe".to_vec()),
            },
            CryptoMacStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"what do ya ".to_vec()),
            },
            CryptoMacStreamOp::Update {
                slot: 0,
                data: CompareTerm::Binary(b"want for nothing?".to_vec()),
            },
            CryptoMacStreamOp::FinalN {
                slot: 0,
                len: CompareTerm::Int(8),
            },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], StreamResult::Ok);
    assert_eq!(results[1], StreamResult::Ok);
    assert_eq!(results[2], StreamResult::Ok);
    // RFC 4231 case 2 truncated to 8 bytes.
    assert_eq!(
        results[3],
        StreamResult::Mac(vec![0x5b, 0xdc, 0xc1, 0x46, 0xbf, 0x60, 0x75, 0x4e])
    );
}

#[test]
fn mac_stream_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(4, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "mac_stream leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
