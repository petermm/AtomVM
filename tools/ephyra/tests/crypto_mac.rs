//! Properties for `crypto:mac/4` in `src/libAtomVM/otp_crypto.c` over the
//! HMAC family, driven through the registered NIF.
//!
//! The expected MAC is the textbook HMAC construction over the shared
//! MD5/SHA-1/SHA-2 oracle. Unknown MAC types, unknown HMAC digests,
//! invalid key/data iodata, and CMAC with a bad key size all fail — only
//! the failure status is asserted for those, since the exception term is
//! an `{error, ...}` tuple built by `make_crypto_error`.

use atomvm_ephyra::{
    assert_crypto_error_3tuple, crypto_mac_cases, encode_crypto_mac_ops, ffi, oracle_cmac,
    oracle_hmac, parse_compare_desc_prefix, CompareTerm, CryptoException, CryptoMacCase,
    CryptoMacOp,
};

#[derive(Debug, PartialEq)]
enum MacResult {
    Mac(Vec<u8>),
    Raise(CryptoException),
}

fn run_ops(case: &CryptoMacCase) -> Vec<MacResult> {
    let ops = encode_crypto_mac_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_mac_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto mac shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for _op in &case.ops {
        let status = out[pos];
        pos += 1;
        let result = match status {
            1 => {
                let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let bytes = out[pos..pos + len].to_vec();
                pos += len;
                MacResult::Mac(bytes)
            }
            0 => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                MacResult::Raise(CryptoException { class, reason })
            }
            other => panic!("unexpected crypto_mac status byte {other}"),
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

fn expected(op: &CryptoMacOp) -> Result<Vec<u8>, &'static str> {
    let Some(key) = flatten(&op.key) else {
        return Err("Expected a binary or a list");
    };
    match op.mac_type.as_slice() {
        b"cmac" => match op.sub_type.as_slice() {
            b"aes_128_cbc" | b"aes_128_ecb" if key.len() != 16 => Err("Bad key size"),
            b"aes_192_cbc" | b"aes_192_ecb" if key.len() != 24 => Err("Bad key size"),
            b"aes_256_cbc" | b"aes_256_ecb" if key.len() != 32 => Err("Bad key size"),
            b"aes_128_cbc" | b"aes_128_ecb" | b"aes_192_cbc" | b"aes_192_ecb"
            | b"aes_256_cbc" | b"aes_256_ecb" => {
                let Some(data) = flatten(&op.data) else {
                    return Err("Expected a binary or a list");
                };
                Ok(oracle_cmac(&key, &data))
            }
            _ => Err("Unknown cipher"),
        },
        b"hmac" => {
            if oracle_hmac(&op.sub_type, &[], &[]).is_none() {
                return Err("Bad digest algorithm for HMAC");
            }
            let Some(data) = flatten(&op.data) else {
                return Err("Expected a binary or a list");
            };
            Ok(oracle_hmac(&op.sub_type, &key, &data).unwrap())
        }
        _ => Err("Unknown mac algorithm"),
    }
}

#[ephyra::test(gen = crypto_mac_cases())]
fn crypto_mac_matches_model(case: CryptoMacCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match (actual, expected(op)) {
            (MacResult::Mac(got), Ok(exp)) => assert_eq!(got, &exp, "op={op:?} case={case:?}"),
            (MacResult::Raise(exc), Err(msg)) => assert_crypto_error_3tuple(exc, "badarg", msg),
            (actual, exp) => panic!("mismatch actual={actual:?} expected={exp:?} op={op:?}"),
        }
    }
}

#[test]
fn hmac_known_vectors() {
    // RFC 2202 (HMAC-MD5/SHA-1) and RFC 4231 (HMAC-SHA-256) test case 1:
    // key = 20 bytes of 0x0b (case2 uses "Jefe"), data = "Hi There".
    fn hex_bytes(text: &str) -> Vec<u8> {
        (0..text.len())
            .step_by(2)
            .map(|i| u8::from_str_radix(&text[i..i + 2], 16).unwrap())
            .collect()
    }
    let data = CompareTerm::Binary(b"Hi There".to_vec());
    // RFC 2202 case 1: MD5 uses a 16-byte key, SHA-1 a 20-byte key.
    let vectors: &[(&str, &[u8], &str)] = &[
        ("md5", &[0x0bu8; 16], "9294727a3638bb1c13f48ef8158bfc9d"),
        (
            "sha",
            &[0x0bu8; 20],
            "b617318655057264e28bc0b6fb378c8ef146be00",
        ),
    ];
    for &(algo, key, expected_hex) in vectors {
        let case = CryptoMacCase {
            ops: vec![CryptoMacOp {
                mac_type: b"hmac".to_vec(),
                sub_type: algo.as_bytes().to_vec(),
                key: CompareTerm::Binary(key.to_vec()),
                data: data.clone(),
            }],
        };
        assert_eq!(
            run_ops(&case)[0],
            MacResult::Mac(hex_bytes(expected_hex)),
            "algo={algo}"
        );
        assert_eq!(
            expected(&case.ops[0]),
            Ok(hex_bytes(expected_hex)),
            "oracle algo={algo}"
        );
    }
    // RFC 4231 test case 2 for SHA-256.
    let case = CryptoMacCase {
        ops: vec![CryptoMacOp {
            mac_type: b"hmac".to_vec(),
            sub_type: b"sha256".to_vec(),
            key: CompareTerm::Binary(b"Jefe".to_vec()),
            data: CompareTerm::Binary(b"what do ya want for nothing?".to_vec()),
        }],
    };
    assert_eq!(
        run_ops(&case)[0],
        MacResult::Mac(hex_bytes(
            "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
        ))
    );

    // Empty HMAC keys are valid (PSA rejects zero-length keys, so the NIF
    // substitutes a one-byte zero key, which pads identically).
    let empty_key_case = CryptoMacCase {
        ops: vec![
            CryptoMacOp {
                mac_type: b"hmac".to_vec(),
                sub_type: b"sha256".to_vec(),
                key: CompareTerm::Binary(Vec::new()),
                data: CompareTerm::Binary(Vec::new()),
            },
            CryptoMacOp {
                mac_type: b"hmac".to_vec(),
                sub_type: b"sha512".to_vec(),
                key: CompareTerm::Binary(Vec::new()),
                data: CompareTerm::Binary(b"abc".to_vec()),
            },
            CryptoMacOp {
                mac_type: b"hmac".to_vec(),
                sub_type: b"md5".to_vec(),
                key: CompareTerm::Binary(Vec::new()),
                data: CompareTerm::Binary(Vec::new()),
            },
        ],
    };
    let results = run_ops(&empty_key_case);
    assert_eq!(
        results[0],
        MacResult::Mac(hex_bytes(
            "b613679a0814d9ec772f95d778c35fc5ff1697c493715653c6c712144292c5ad"
        ))
    );
    assert_eq!(
        results[1],
        MacResult::Mac(hex_bytes(
            "29689f6b79a8dd686068c2eeae97fd8769ad3ba65cb5381f838358a8045a358ee3ba1739c689c7805e31734fb6072f87261d1256995370d55725cba00d10bdd0"
        ))
    );
    assert_eq!(
        results[2],
        MacResult::Mac(hex_bytes("74e6f7298a9c2d168935f58c001bad88"))
    );
}

#[test]
fn hmac_data_iolist_oom_propagates_out_of_memory() {
    let case = CryptoMacCase {
        ops: vec![CryptoMacOp {
            mac_type: b"hmac".to_vec(),
            sub_type: b"sha256".to_vec(),
            key: CompareTerm::Binary(b"key".to_vec()),
            data: CompareTerm::List(
                vec![
                    CompareTerm::Binary(b"hello ".to_vec()),
                    CompareTerm::Binary(b"world".to_vec()),
                ],
                Box::new(CompareTerm::Nil),
            ),
        }],
    };
    let ops = encode_crypto_mac_ops(&case);
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=8 {
        let mut out = vec![0u8; 4096];
        let mut out_len = 0usize;
        let mut leaked = false;
        let ok = unsafe {
            ffi::avm_shim_crypto_mac_run_with_fail(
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
        out.truncate(out_len);
        if out[0] == 1 {
            saw_ok = true;
        } else {
            assert!(
                !saw_ok,
                "unexpected failure at fail_at={fail_at} after earlier success"
            );
            assert_eq!(out[0], 0);
            let (class, c1) = parse_compare_desc_prefix(&out[1..]).expect("class");
            let (reason, c2) = parse_compare_desc_prefix(&out[1 + c1..]).expect("reason");
            assert_eq!(1 + c1 + c2, out.len());
            assert_eq!(class, CompareTerm::Atom(b"error".to_vec()));
            assert_eq!(
                reason,
                CompareTerm::Atom(b"out_of_memory".to_vec()),
                "fail_at={fail_at} masked OOM"
            );
            saw_oom = true;
        }
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}

#[test]
fn cmac_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(9, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "cmac leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
