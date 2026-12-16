//! Properties for `crypto:crypto_one_time_aead/6,7` (AES-GCM) in
//! `src/libAtomVM/otp_crypto.c`, driven through the registered NIF.
//!
//! The expected output comes from a pure-Rust GCM oracle (GHASH over
//! GF(2^128) plus AES-CTR from the shared library AES oracle), pinned to
//! a Python `cryptography` AESGCM vector. Keys and IVs must be binaries
//! (iolist keys are rejected by the NIF), tags are 16 bytes by default or
//! a shortened 4..=16 byte tag when requested, and failed authentication
//! fails the whole operation.

use atomvm_ephyra::{
    aes_encrypt_block, crypto_aead_cases, encode_crypto_aead_ops, ffi, parse_compare_desc_prefix,
    AeadMode, CompareTerm, CryptoAeadCase, CryptoAeadOp,
};
use std::cmp::Ordering;

#[derive(Debug, PartialEq)]
enum AeadResult {
    Term(CompareTerm),
    Fail,
}

fn run_ops(case: &CryptoAeadCase) -> Vec<AeadResult> {
    let ops = encode_crypto_aead_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_aead_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto aead shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for _op in &case.ops {
        let status = out[pos];
        pos += 1;
        let (term, consumed) =
            parse_compare_desc_prefix(&out[pos..]).expect("result term must parse");
        pos += consumed;
        results.push(if status == 1 {
            AeadResult::Term(term)
        } else {
            AeadResult::Fail
        });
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

fn gf128_mul(x: u128, y: u128) -> u128 {
    let mut z: u128 = 0;
    let mut v = y;
    for i in 0..128 {
        if (x >> (127 - i)) & 1 == 1 {
            z ^= v;
        }
        if v & 1 == 1 {
            v = (v >> 1) ^ 0xE100_0000_0000_0000_0000_0000_0000_0000u128;
        } else {
            v >>= 1;
        }
    }
    z
}

fn ghash(h: u128, aad: &[u8], ciphertext: &[u8]) -> u128 {
    let mut y: u128 = 0;
    fn absorb(y: &mut u128, data: &[u8], h: u128) {
        for chunk in data.chunks(16) {
            let mut block = [0u8; 16];
            block[..chunk.len()].copy_from_slice(chunk);
            *y = gf128_mul(*y ^ u128::from_be_bytes(block), h);
        }
    }
    absorb(&mut y, aad, h);
    absorb(&mut y, ciphertext, h);
    let len_block = ((aad.len() as u128 * 8) << 64) | (ciphertext.len() as u128 * 8);
    gf128_mul(y ^ len_block, h)
}

fn gcm_crypt(key: &[u8], j0: [u8; 16], data: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(data.len());
    let mut counter = u32::from_be_bytes(j0[12..16].try_into().unwrap());
    for chunk in data.chunks(16) {
        counter = counter.wrapping_add(1);
        let mut ctr_block = j0;
        ctr_block[12..16].copy_from_slice(&counter.to_be_bytes());
        let stream = aes_encrypt_block(key, &ctr_block);
        for i in 0..chunk.len() {
            out.push(chunk[i] ^ stream[i]);
        }
    }
    out
}

fn gcm_j0(h: u128, iv: &[u8]) -> [u8; 16] {
    if iv.len() == 12 {
        let mut j0 = [0u8; 16];
        j0[..12].copy_from_slice(iv);
        j0[15] = 1;
        j0
    } else {
        let mut y: u128 = 0;
        for chunk in iv.chunks(16) {
            let mut block = [0u8; 16];
            block[..chunk.len()].copy_from_slice(chunk);
            y = gf128_mul(y ^ u128::from_be_bytes(block), h);
        }
        let len_block = (iv.len() as u128) * 8;
        y = gf128_mul(y ^ len_block, h);
        y.to_be_bytes()
    }
}

/// Full GCM tag computation for the given parameters.
fn gcm_tag(key: &[u8], iv: &[u8], aad: &[u8], ciphertext: &[u8]) -> [u8; 16] {
    let h = u128::from_be_bytes(aes_encrypt_block(key, &[0u8; 16]));
    let j0 = gcm_j0(h, iv);
    let s = ghash(h, aad, ciphertext);
    let ej0 = aes_encrypt_block(key, &j0);
    let mut tag = [0u8; 16];
    for i in 0..16 {
        tag[i] = ej0[i] ^ s.to_be_bytes()[i];
    }
    tag
}

fn gcm_encrypt(key: &[u8], iv: &[u8], aad: &[u8], plaintext: &[u8]) -> (Vec<u8>, [u8; 16]) {
    let h = u128::from_be_bytes(aes_encrypt_block(key, &[0u8; 16]));
    let j0 = gcm_j0(h, iv);
    let ciphertext = gcm_crypt(key, j0, plaintext);
    let tag = gcm_tag(key, iv, aad, &ciphertext);
    (ciphertext, tag)
}

fn expected(op: &CryptoAeadOp) -> AeadResult {
    let key_len = match op.cipher.as_slice() {
        b"aes_128_gcm" => 16,
        b"aes_192_gcm" => 24,
        b"aes_256_gcm" => 32,
        _ => return AeadResult::Fail,
    };
    let (CompareTerm::Binary(key), CompareTerm::Binary(iv)) = (&op.key, &op.iv) else {
        return AeadResult::Fail;
    };
    if key.len() != key_len {
        return AeadResult::Fail;
    }
    if iv.is_empty() {
        // PSA rejects zero-length GCM nonces.
        return AeadResult::Fail;
    }
    let (Some(intext), Some(aad)) = (flatten(&op.intext), flatten(&op.aad)) else {
        return AeadResult::Fail;
    };
    match &op.mode {
        AeadMode::EncryptDefaultTag => {
            let (ciphertext, tag) = gcm_encrypt(key, iv, &aad, &intext);
            AeadResult::Term(CompareTerm::Tuple(vec![
                CompareTerm::Binary(ciphertext),
                CompareTerm::Binary(tag.to_vec()),
            ]))
        }
        AeadMode::EncryptTagLength(tag_len) => {
            if !(4..=16).contains(tag_len) {
                return AeadResult::Fail;
            }
            let (ciphertext, tag) = gcm_encrypt(key, iv, &aad, &intext);
            AeadResult::Term(CompareTerm::Tuple(vec![
                CompareTerm::Binary(ciphertext),
                CompareTerm::Binary(tag[..*tag_len as usize].to_vec()),
            ]))
        }
        AeadMode::Decrypt { tag } => {
            let CompareTerm::Binary(tag_bytes) = tag else {
                return AeadResult::Fail;
            };
            if !(4..=16).contains(&tag_bytes.len()) {
                return AeadResult::Fail;
            }
            let (ciphertext, expected_tag) = {
                // Recompute the tag over the supplied ciphertext.
                let h = u128::from_be_bytes(aes_encrypt_block(key, &[0u8; 16]));
                let j0 = gcm_j0(h, iv);
                let calculated = gcm_tag(key, iv, &aad, &intext);
                (j0, calculated)
            };
            if expected_tag[..tag_bytes.len()] != tag_bytes[..] {
                // Authentication failure is reported as the atom `error`,
                // not an exception.
                return AeadResult::Term(CompareTerm::Atom(b"error".to_vec()));
            }
            let plaintext = gcm_crypt(key, ciphertext, &intext);
            AeadResult::Term(CompareTerm::Binary(plaintext))
        }
    }
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    // Use the library ordering model via a tiny local check: descriptor
    // terms compare equal here iff their canonical encodings match after
    // parsing, which the shim serializer guarantees for our shapes. Fall
    // back to structural equality through the ordering model.
    use atomvm_ephyra::compare_term_values;
    compare_term_values(a, b, true) == Ordering::Equal
}

#[ephyra::test(gen = crypto_aead_cases())]
fn crypto_aead_matches_model(case: CryptoAeadCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        let expected = expected(op);
        let equal = match (actual, &expected) {
            (AeadResult::Term(a), AeadResult::Term(b)) => exact_equal(a, b),
            _ => actual == &expected,
        };
        assert!(
            equal,
            "op={op:?} actual={actual:?} expected={expected:?} case={case:?}"
        );
    }
}

fn hex_bytes(text: &str) -> Vec<u8> {
    (0..text.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&text[i..i + 2], 16).unwrap())
        .collect()
}

#[test]
fn gcm_known_vector_and_roundtrip() {
    // Python cryptography AESGCM(key=0*16, iv=0*12).encrypt(iv, b"abc", b"ad")
    // = 62eab9 || 1fcf623907a8b1af4526ef23563b29d9 (ciphertext || tag).
    let encrypt_op = CryptoAeadOp {
        cipher: b"aes_128_gcm".to_vec(),
        key: CompareTerm::Binary(vec![0u8; 16]),
        iv: CompareTerm::Binary(vec![0u8; 12]),
        intext: CompareTerm::Binary(b"abc".to_vec()),
        aad: CompareTerm::Binary(b"ad".to_vec()),
        mode: AeadMode::EncryptDefaultTag,
    };
    let case = CryptoAeadCase {
        ops: vec![encrypt_op.clone()],
    };
    let results = run_ops(&case);
    assert_eq!(
        results[0],
        AeadResult::Term(CompareTerm::Tuple(vec![
            CompareTerm::Binary(hex_bytes("62eab9")),
            CompareTerm::Binary(hex_bytes("1fcf623907a8b1af4526ef23563b29d9")),
        ]))
    );
    assert_eq!(results[0], expected(&encrypt_op));

    // Decrypting with the produced tag returns the plaintext.
    let decrypt_op = CryptoAeadOp {
        intext: CompareTerm::Binary(hex_bytes("62eab9")),
        mode: AeadMode::Decrypt {
            tag: CompareTerm::Binary(hex_bytes("1fcf623907a8b1af4526ef23563b29d9")),
        },
        ..encrypt_op.clone()
    };
    let case = CryptoAeadCase {
        ops: vec![decrypt_op.clone()],
    };
    assert_eq!(
        run_ops(&case)[0],
        AeadResult::Term(CompareTerm::Binary(b"abc".to_vec()))
    );

    // A corrupted tag fails authentication.
    let bad_op = CryptoAeadOp {
        mode: AeadMode::Decrypt {
            tag: CompareTerm::Binary(vec![0u8; 16]),
        },
        ..decrypt_op
    };
    let case = CryptoAeadCase { ops: vec![bad_op] };
    assert_eq!(
        run_ops(&case)[0],
        AeadResult::Term(CompareTerm::Atom(b"error".to_vec())),
        "auth failure returns the error atom"
    );
}
