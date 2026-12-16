//! Properties for `crypto:mac/4` in `src/libAtomVM/otp_crypto.c` over the
//! HMAC family, driven through the registered NIF.
//!
//! The expected MAC is the textbook HMAC construction over the shared
//! MD5/SHA-1/SHA-2 oracle. Unknown MAC types, unknown HMAC digests,
//! invalid key/data iodata, and CMAC with a bad key size all fail — only
//! the failure status is asserted for those, since the exception term is
//! an `{error, ...}` tuple built by `make_crypto_error`.

use atomvm_ephyra::{
    crypto_mac_cases, encode_crypto_mac_ops, ffi, md5, parse_compare_desc_prefix, sha1,
    sha256_with_iv, sha512_with_iv, CompareTerm, CryptoMacCase, CryptoMacOp, SHA224_IV, SHA256_IV,
    SHA384_IV, SHA512_IV,
};

#[derive(Debug, PartialEq)]
enum MacResult {
    Mac(Vec<u8>),
    Fail,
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
        let result = if status == 1 {
            let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
            pos += 8;
            let bytes = out[pos..pos + len].to_vec();
            pos += len;
            MacResult::Mac(bytes)
        } else {
            let (_term, consumed) =
                parse_compare_desc_prefix(&out[pos..]).expect("exception must parse");
            pos += consumed;
            MacResult::Fail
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

fn hash(algo: &[u8], data: &[u8]) -> Option<(Vec<u8>, usize)> {
    // (digest, block size)
    match algo {
        b"md5" => Some((md5(data).to_vec(), 64)),
        b"sha" => Some((sha1(data).to_vec(), 64)),
        b"sha224" => Some((sha256_with_iv(data, &SHA224_IV)[..28].to_vec(), 64)),
        b"sha256" => Some((sha256_with_iv(data, &SHA256_IV).to_vec(), 64)),
        b"sha384" => Some((sha512_with_iv(data, &SHA384_IV)[..48].to_vec(), 128)),
        b"sha512" => Some((sha512_with_iv(data, &SHA512_IV).to_vec(), 128)),
        _ => None,
    }
}

fn hmac(algo: &[u8], key: &[u8], data: &[u8]) -> Option<Vec<u8>> {
    let (_, block_size) = hash(algo, b"")?;
    let mut key_block = vec![0u8; block_size];
    if key.len() > block_size {
        let hashed = hash(algo, key)?.0;
        key_block[..hashed.len()].copy_from_slice(&hashed);
    } else {
        key_block[..key.len()].copy_from_slice(key);
    }
    let ipad: Vec<u8> = key_block.iter().map(|b| b ^ 0x36).collect();
    let opad: Vec<u8> = key_block.iter().map(|b| b ^ 0x5c).collect();
    let mut inner: Vec<u8> = ipad;
    inner.extend_from_slice(data);
    let inner_digest = hash(algo, &inner)?.0;
    let mut outer = opad;
    outer.extend_from_slice(&inner_digest);
    hash(algo, &outer).map(|(digest, _)| digest)
}

fn expected(op: &CryptoMacOp) -> MacResult {
    if op.mac_type.as_slice() != b"hmac" {
        // Unknown types and CMAC (generated only with a bad key size) fail.
        return MacResult::Fail;
    }
    let (Some(key), Some(data)) = (flatten(&op.key), flatten(&op.data)) else {
        return MacResult::Fail;
    };
    match hmac(&op.sub_type, &key, &data) {
        Some(mac) => MacResult::Mac(mac),
        None => MacResult::Fail,
    }
}

#[ephyra::test(gen = crypto_mac_cases())]
fn crypto_mac_matches_model(case: CryptoMacCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        assert_eq!(actual, &expected(op), "op={op:?} case={case:?}");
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
            MacResult::Mac(hex_bytes(expected_hex)),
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
