//! Properties for `crypto:pbkdf2_hmac/5` in `src/libAtomVM/otp_crypto.c`,
//! driven through the registered NIF.
//!
//! The expected key comes from the textbook PBKDF2 construction over the
//! shared HMAC oracle. Iterations must be a positive uint32 and the key
//! length a positive immediate integer; unknown digests and invalid
//! iodata fail.

use atomvm_ephyra::{
    crypto_pbkdf2_cases, encode_crypto_pbkdf2_ops, ffi, oracle_hash, oracle_hmac,
    parse_compare_desc_prefix, CompareTerm, CryptoException, CryptoPbkdf2Case, CryptoPbkdf2Op,
};

#[derive(Debug, PartialEq)]
enum Pbkdf2Result {
    Derived(Vec<u8>),
    Raise(CryptoException),
    Fail,
}

fn run_ops(case: &CryptoPbkdf2Case) -> Vec<Pbkdf2Result> {
    let ops = encode_crypto_pbkdf2_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_pbkdf2_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "pbkdf2 shim failed for case={case:?}");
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
                Pbkdf2Result::Derived(bytes)
            }
            0 => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                Pbkdf2Result::Raise(CryptoException { class, reason })
            }
            other => panic!("unexpected crypto_pbkdf2 status byte {other}"),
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

fn pbkdf2(algo: &[u8], password: &[u8], salt: &[u8], iterations: u32, key_len: usize) -> Vec<u8> {
    let mut block_index: u32 = 1;
    let mut out = Vec::new();
    while out.len() < key_len {
        let mut first_input = salt.to_vec();
        first_input.extend_from_slice(&block_index.to_be_bytes());
        let mut u = oracle_hmac(algo, password, &first_input).expect("supported digest");
        let digest_len = u.len();
        let mut t = u.clone();
        for _ in 1..iterations {
            u = oracle_hmac(algo, password, &u).expect("supported digest");
            for i in 0..digest_len {
                t[i] ^= u[i];
            }
        }
        out.extend_from_slice(&t);
        block_index += 1;
    }
    out.truncate(key_len);
    out
}

fn expected(op: &CryptoPbkdf2Op) -> Pbkdf2Result {
    if op.bad_digest.is_some() {
        return Pbkdf2Result::Fail;
    }
    if oracle_hash(&op.digest, b"").is_none() {
        return Pbkdf2Result::Fail;
    }
    let (Some(password), Some(salt)) = (flatten(&op.password), flatten(&op.salt)) else {
        return Pbkdf2Result::Fail;
    };
    let CompareTerm::Int(iterations) = &op.iterations else {
        return Pbkdf2Result::Fail;
    };
    if !(0..=u32::MAX as i64).contains(iterations) {
        return Pbkdf2Result::Fail;
    }
    // mbedTLS treats an iteration count of 0 as 1.
    let iterations = (*iterations).max(1);
    let CompareTerm::Int(key_len) = &op.key_len else {
        return Pbkdf2Result::Fail;
    };
    // term_is_pos_int: immediate (not boxed) and strictly positive.
    if *key_len <= 0 || *key_len >= (1i64 << 59) {
        return Pbkdf2Result::Fail;
    }
    Pbkdf2Result::Derived(pbkdf2(
        &op.digest,
        &password,
        &salt,
        iterations as u32,
        *key_len as usize,
    ))
}

#[ephyra::test(gen = crypto_pbkdf2_cases())]
fn crypto_pbkdf2_matches_model(case: CryptoPbkdf2Case) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match (expected(op), actual) {
            (Pbkdf2Result::Derived(exp), Pbkdf2Result::Derived(got)) => {
                assert_eq!(got, &exp, "op={op:?} case={case:?}");
            }
            (Pbkdf2Result::Fail, Pbkdf2Result::Raise(exc)) => {
                assert_eq!(
                    exc.class,
                    CompareTerm::Atom(b"error".to_vec()),
                    "unexpected class in {exc:?} op={op:?}"
                );
                let is_badarg = exc.reason == CompareTerm::Atom(b"badarg".to_vec())
                    || matches!(
                        &exc.reason,
                        CompareTerm::Tuple(items)
                            if items.len() == 3 && items[0] == CompareTerm::Atom(b"badarg".to_vec())
                    );
                assert!(is_badarg, "unexpected pbkdf2 error {exc:?} op={op:?}");
            }
            (exp, got) => panic!("mismatch actual={got:?} expected={exp:?} op={op:?}"),
        }
    }
}

fn hex_bytes(text: &str) -> Vec<u8> {
    (0..text.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&text[i..i + 2], 16).unwrap())
        .collect()
}

#[test]
fn pbkdf2_rfc6070_vectors() {
    // RFC 6070 PBKDF2-HMAC-SHA1 test vectors.
    let vectors: &[(u32, &str)] = &[
        (1, "0c60c80f961f0e71f3a9b524af6012062fe037a6"),
        (2, "ea6c014dc72d6f8ccd1ed92ace1d41f0d8de8957"),
        (4096, "4b007901b765489abead49d926f721d065a429c1"),
    ];
    for &(iterations, expected_hex) in vectors {
        let op = CryptoPbkdf2Op {
            digest: b"sha".to_vec(),
            bad_digest: None,
            password: CompareTerm::Binary(b"password".to_vec()),
            salt: CompareTerm::Binary(b"salt".to_vec()),
            iterations: CompareTerm::Int(iterations as i64),
            key_len: CompareTerm::Int(20),
        };
        let case = CryptoPbkdf2Case {
            ops: vec![op.clone()],
        };
        assert_eq!(
            run_ops(&case)[0],
            Pbkdf2Result::Derived(hex_bytes(expected_hex)),
            "iterations={iterations}"
        );
        assert_eq!(
            expected(&op),
            Pbkdf2Result::Derived(hex_bytes(expected_hex)),
            "oracle iterations={iterations}"
        );
    }
}

#[test]
fn ripemd160_oracle_and_pbkdf2_oom_sweep() {
    assert_eq!(
        atomvm_ephyra::ripemd160(b"").to_vec(),
        hex_bytes("9c1185a5c5e9fc54612808977ee8f548b2258d31")
    );
    assert_eq!(
        atomvm_ephyra::ripemd160(b"abc").to_vec(),
        hex_bytes("8eb208f7e05d987a9b044a8e98c6b087f15a0bfc")
    );
    let op = CryptoPbkdf2Op {
        digest: b"ripemd160".to_vec(),
        bad_digest: None,
        password: CompareTerm::Binary(b"password".to_vec()),
        salt: CompareTerm::Binary(b"salt".to_vec()),
        iterations: CompareTerm::Int(2),
        key_len: CompareTerm::Int(20),
    };
    assert_eq!(
        run_ops(&CryptoPbkdf2Case { ops: vec![op.clone()] })[0],
        expected(&op)
    );
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(3, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "pbkdf2 leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
