//! Properties for `crypto:hash/2` in `src/libAtomVM/otp_crypto.c`, driven
//! through the registered NIF with a real process context.
//!
//! The data argument is an iolist (binaries, byte integers, nested proper
//! lists); the expected digest comes from the pure-Rust MD5/SHA-1/SHA-2
//! oracle below (constants derived exactly from the prime fractional parts,
//! verified against the FIPS test vectors in `known_vectors`). Invalid
//! iolist elements and unknown algorithms raise `badarg`.

use atomvm_ephyra::{
    assert_crypto_error_atom, crypto_cases, encode_crypto_ops, ffi, md5, parse_compare_desc_prefix,
    sha1, sha256_with_iv, sha512_with_iv, CompareTerm, CryptoCase, CryptoException, SHA224_IV,
    SHA256_IV, SHA384_IV, SHA512_IV,
};

#[derive(Debug, PartialEq)]
enum HashResult {
    Digest(Vec<u8>),
    Raise(CryptoException),
}

fn run_ops(case: &CryptoCase) -> Vec<HashResult> {
    let ops = encode_crypto_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_hash_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto hash shim failed for case={case:?}");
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
                HashResult::Digest(bytes)
            }
            0 => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                HashResult::Raise(CryptoException { class, reason })
            }
            other => panic!("unexpected crypto_hash status byte {other}"),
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

fn expected(op: &atomvm_ephyra::CryptoHashOp) -> Option<Vec<u8>> {
    if op.bad_algo.is_some() {
        return None;
    }
    let data = flatten(&op.data)?;
    match op.algo.as_slice() {
        b"md5" => Some(md5(&data).to_vec()),
        b"sha" => Some(sha1(&data).to_vec()),
        b"sha224" => Some(sha256_with_iv(&data, &SHA224_IV)[..28].to_vec()),
        b"sha256" => Some(sha256_with_iv(&data, &SHA256_IV).to_vec()),
        b"sha384" => Some(sha512_with_iv(&data, &SHA384_IV)[..48].to_vec()),
        b"sha512" => Some(sha512_with_iv(&data, &SHA512_IV).to_vec()),
        _ => None,
    }
}

#[ephyra::test(gen = crypto_cases())]
fn crypto_hash_matches_model(case: CryptoCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match (actual, expected(op)) {
            (HashResult::Digest(got), Some(exp)) => assert_eq!(got, &exp, "op={op:?} case={case:?}"),
            (HashResult::Raise(exc), None) => assert_crypto_error_atom(exc, "badarg"),
            (actual, exp) => panic!("mismatch actual={actual:?} expected={exp:?} op={op:?}"),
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
fn known_vectors() {
    let vectors: &[(&str, &[u8], &str)] = &[
        ("md5", b"", "d41d8cd98f00b204e9800998ecf8427e"),
        ("md5", b"abc", "900150983cd24fb0d6963f7d28e17f72"),
        ("sha", b"", "da39a3ee5e6b4b0d3255bfef95601890afd80709"),
        ("sha", b"abc", "a9993e364706816aba3e25717850c26c9cd0d89d"),
        (
            "sha224",
            b"",
            "d14a028c2a3a2bc9476102bb288234c415a2b01f828ea62ac5b3e42f",
        ),
        (
            "sha224",
            b"abc",
            "23097d223405d8228642a477bda255b32aadbce4bda0b3f7e36c9da7",
        ),
        (
            "sha256",
            b"",
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
        ),
        (
            "sha256",
            b"abc",
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
        ),
        (
            "sha384",
            b"",
            "38b060a751ac96384cd9327eb1b1e36a21fdb71114be07434c0cc7bf63f6e1da274edebfe76f65fbd51ad2f14898b95b",
        ),
        (
            "sha384",
            b"abc",
            "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7",
        ),
        (
            "sha512",
            b"",
            "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e",
        ),
        (
            "sha512",
            b"abc",
            "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f",
        ),
    ];
    for &(algo, data, expected_hex) in vectors {
        let case = CryptoCase {
            ops: vec![atomvm_ephyra::CryptoHashOp {
                algo: algo.as_bytes().to_vec(),
                bad_algo: None,
                data: CompareTerm::Binary(data.to_vec()),
            }],
        };
        assert_eq!(
            run_ops(&case)[0],
            HashResult::Digest(hex_bytes(expected_hex)),
            "algo={algo} data={data:?}"
        );
        // The Rust oracle must agree with the same vectors.
        assert_eq!(
            expected(&case.ops[0]),
            Some(hex_bytes(expected_hex)),
            "oracle algo={algo} data={data:?}"
        );
    }

    // Iolist forms hash the flattened bytes; invalid elements are badarg.
    let iolist = CompareTerm::List(
        vec![
            CompareTerm::Int(97),
            CompareTerm::Binary(vec![98]),
            CompareTerm::List(vec![CompareTerm::Int(99)], Box::new(CompareTerm::Nil)),
        ],
        Box::new(CompareTerm::Nil),
    );
    let case = CryptoCase {
        ops: vec![
            atomvm_ephyra::CryptoHashOp {
                algo: b"sha256".to_vec(),
                bad_algo: None,
                data: iolist,
            },
            atomvm_ephyra::CryptoHashOp {
                algo: b"sha256".to_vec(),
                bad_algo: None,
                data: CompareTerm::List(vec![CompareTerm::Int(256)], Box::new(CompareTerm::Nil)),
            },
            atomvm_ephyra::CryptoHashOp {
                algo: b"bogus".to_vec(),
                bad_algo: None,
                data: CompareTerm::Binary(vec![1, 2, 3]),
            },
            atomvm_ephyra::CryptoHashOp {
                algo: b"md5".to_vec(),
                bad_algo: None,
                data: CompareTerm::Nil,
            },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(
        results[0],
        HashResult::Digest(hex_bytes(
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        )),
        "iolist of abc"
    );
    match &results[1] {
        HashResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
        other => panic!("expected badarg, got {other:?}"),
    }
    match &results[2] {
        HashResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
        other => panic!("expected badarg, got {other:?}"),
    }
    assert_eq!(
        results[3],
        HashResult::Digest(hex_bytes("d41d8cd98f00b204e9800998ecf8427e")),
        "empty iolist hashes empty input"
    );
}

#[test]
fn crypto_hash_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=12 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(0, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "crypto_hash leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
