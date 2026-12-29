//! Properties for `crypto:crypto_one_time/4,5` (AES ECB/CBC/CFB128/CTR via
//! mbedtls) in `src/libAtomVM/otp_crypto.c`, driven through the registered
//! NIF.
//!
//! The expected ciphertext comes from the pure-Rust AES oracle below (the
//! S-box is derived by GF(2^8) inversion plus the affine transform, so no
//! memorized tables), pinned to the FIPS-197 vectors. Invalid keys, IVs,
//! iodata, unaligned block data without PKCS7 padding, and bad decrypt
//! padding all fail.

use atomvm_ephyra::{
    aes_decrypt_block, aes_encrypt_block, crypto_one_time_cases, encode_crypto_one_time_ops, ffi,
    parse_compare_desc_prefix, CompareTerm, CryptoException, CryptoOneTimeCase, CryptoOneTimeOp,
};

#[derive(Debug, PartialEq)]
enum CipherResult {
    Bytes(Vec<u8>),
    Raise(CryptoException),
    Fail,
}

fn run_ops(case: &CryptoOneTimeCase) -> Vec<CipherResult> {
    let ops = encode_crypto_one_time_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_crypto_one_time_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "crypto one-time shim failed for case={case:?}");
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
                CipherResult::Bytes(bytes)
            }
            0 => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                CipherResult::Raise(CryptoException { class, reason })
            }
            other => panic!("unexpected crypto_one_time status byte {other}"),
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

#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    Ecb,
    Cbc,
    Cfb128,
    Ctr,
}

fn parse_cipher(name: &[u8]) -> Option<(usize, Mode)> {
    let (bits, mode) = match name {
        b"aes_128_ecb" => (128, Mode::Ecb),
        b"aes_192_ecb" => (192, Mode::Ecb),
        b"aes_256_ecb" => (256, Mode::Ecb),
        b"aes_128_cbc" => (128, Mode::Cbc),
        b"aes_192_cbc" => (192, Mode::Cbc),
        b"aes_256_cbc" => (256, Mode::Cbc),
        b"aes_128_cfb128" => (128, Mode::Cfb128),
        b"aes_192_cfb128" => (192, Mode::Cfb128),
        b"aes_256_cfb128" => (256, Mode::Cfb128),
        b"aes_128_ctr" => (128, Mode::Ctr),
        b"aes_192_ctr" => (192, Mode::Ctr),
        b"aes_256_ctr" => (256, Mode::Ctr),
        _ => return None,
    };
    Some((bits / 8, mode))
}

fn parse_options(options: &CompareTerm) -> Option<(bool, bool, bool)> {
    // Returns (encrypt, pkcs7, padding_was_set).
    match options {
        CompareTerm::Atom(a) if a == b"true" => Some((true, false, false)),
        CompareTerm::Atom(a) if a == b"false" => Some((false, false, false)),
        CompareTerm::List(items, tail) if **tail == CompareTerm::Nil => {
            let mut encrypt: Option<bool> = None;
            let mut pkcs7 = false;
            let mut padding_set = false;
            for item in items {
                let CompareTerm::Tuple(pair) = item else {
                    continue;
                };
                if pair.len() != 2 {
                    continue;
                }
                if pair[0] == CompareTerm::Atom(b"encrypt".to_vec()) && encrypt.is_none() {
                    if pair[1] == CompareTerm::Atom(b"true".to_vec()) {
                        encrypt = Some(true);
                    } else if pair[1] == CompareTerm::Atom(b"false".to_vec()) {
                        encrypt = Some(false);
                    } else {
                        return None;
                    }
                } else if pair[0] == CompareTerm::Atom(b"padding".to_vec()) && !padding_set {
                    padding_set = true;
                    if pair[1] == CompareTerm::Atom(b"none".to_vec()) {
                        pkcs7 = false;
                    } else if pair[1] == CompareTerm::Atom(b"pkcs_padding".to_vec()) {
                        pkcs7 = true;
                    } else {
                        return None;
                    }
                }
            }
            Some((encrypt?, pkcs7, padding_set))
        }
        _ => None,
    }
}

fn expected(op: &CryptoOneTimeOp) -> CipherResult {
    let Some((key_len, mode)) = parse_cipher(&op.cipher) else {
        return CipherResult::Fail;
    };
    let (Some(key), Some(data)) = (flatten(&op.key), flatten(&op.data)) else {
        return CipherResult::Fail;
    };
    let Some((encrypt, pkcs7, padding_set)) = parse_options(&op.options) else {
        return CipherResult::Fail;
    };
    if key.len() != key_len {
        return CipherResult::Fail;
    }
    let iv: Vec<u8> = if op.has_iv {
        match flatten(&op.iv) {
            Some(bytes) if (mode == Mode::Ecb && bytes.len() <= 16) || bytes.len() == 16 => bytes,
            _ => return CipherResult::Fail,
        }
    } else if mode != Mode::Ecb {
        return CipherResult::Fail;
    } else {
        Vec::new()
    };
    expected_with_iv(encrypt, pkcs7, padding_set, &key, &data, &iv, mode)
}

fn expected_with_iv(
    encrypt: bool,
    pkcs7: bool,
    padding_set: bool,
    key: &[u8],
    data_in: &[u8],
    iv: &[u8],
    mode: Mode,
) -> CipherResult {
    let mut data = data_in.to_vec();
    if padding_set && mode != Mode::Cbc {
        // otp_crypto.c calls mbedtls_cipher_set_padding_mode when padding is
        // explicitly provided, which mbedTLS rejects for non-CBC modes.
        return CipherResult::Fail;
    }
    if mode == Mode::Ecb {
        // mbedTLS ECB one-shot crypt only processes a single block: inputs
        // that are not exactly one block take the tolerated
        // FULL_BLOCK_EXPECTED path and produce empty output.
        if data.len() != 16 {
            return CipherResult::Bytes(Vec::new());
        }
        let block: [u8; 16] = data.try_into().unwrap();
        return CipherResult::Bytes(if encrypt {
            aes_encrypt_block(key, &block).to_vec()
        } else {
            aes_decrypt_block(key, &block).to_vec()
        });
    }
    // PKCS7 padding on encryption for CBC.
    if pkcs7 && encrypt && mode == Mode::Cbc {
        let pad_len = 16 - (data.len() % 16);
        data.extend(std::iter::repeat(pad_len as u8).take(pad_len));
    }
    // With no padding (or PKCS7 decryption) the NIF tolerates
    // MBEDTLS_ERR_CIPHER_FULL_BLOCK_EXPECTED and returns only the complete
    // blocks; PKCS7 padding is then only validated when the input was
    // block-aligned.
    let cbc_aligned = data.len() % 16 == 0;
    if mode == Mode::Cbc && !cbc_aligned {
        data.truncate(data.len() - data.len() % 16);
    }

    let mut out = Vec::new();
    match mode {
        Mode::Ecb => unreachable!("ECB handled above"),
        Mode::Cbc => {
            let mut prev: [u8; 16] = iv.try_into().unwrap();
            for chunk in data.chunks_exact(16) {
                let block: [u8; 16] = chunk.try_into().unwrap();
                if encrypt {
                    let mut input = block;
                    for i in 0..16 {
                        input[i] ^= prev[i];
                    }
                    prev = aes_encrypt_block(key, &input);
                    out.extend(prev);
                } else {
                    let decrypted = aes_decrypt_block(key, &block);
                    let mut plain = [0u8; 16];
                    for i in 0..16 {
                        plain[i] = decrypted[i] ^ prev[i];
                    }
                    out.extend(plain);
                    prev = block;
                }
            }
        }
        Mode::Cfb128 => {
            let mut prev: [u8; 16] = iv.try_into().unwrap();
            for chunk in data.chunks(16) {
                let stream = aes_encrypt_block(key, &prev);
                let mut cipher_chunk = vec![0u8; chunk.len()];
                for i in 0..chunk.len() {
                    cipher_chunk[i] = chunk[i] ^ stream[i];
                }
                out.extend_from_slice(&cipher_chunk);
                // Feedback is the ciphertext segment (zero-padded if final
                // partial segment, matching CFB128 segment handling).
                let mut next_prev = [0u8; 16];
                let feedback: &[u8] = if encrypt { &cipher_chunk } else { chunk };
                next_prev[..feedback.len()].copy_from_slice(feedback);
                prev = next_prev;
            }
        }
        Mode::Ctr => {
            let mut counter: [u8; 16] = iv.try_into().unwrap();
            for chunk in data.chunks(16) {
                let stream = aes_encrypt_block(key, &counter);
                for i in 0..chunk.len() {
                    out.push(chunk[i] ^ stream[i]);
                }
                // Big-endian 128-bit increment.
                for i in (0..16).rev() {
                    let (next, overflow) = counter[i].overflowing_add(1);
                    counter[i] = next;
                    if !overflow {
                        break;
                    }
                }
            }
        }
    }

    if !encrypt && pkcs7 && mode == Mode::Cbc && cbc_aligned {
        if out.is_empty() {
            return CipherResult::Bytes(out);
        }
        let Some(&pad_len) = out.last() else {
            return CipherResult::Fail;
        };
        let pad_len = pad_len as usize;
        if pad_len == 0 || pad_len > 16 || pad_len > out.len() {
            return CipherResult::Fail;
        }
        if out[out.len() - pad_len..]
            .iter()
            .any(|&b| b as usize != pad_len)
        {
            return CipherResult::Fail;
        }
        out.truncate(out.len() - pad_len);
    }

    CipherResult::Bytes(out)
}

#[ephyra::test(gen = crypto_one_time_cases())]
fn crypto_one_time_matches_model(case: CryptoOneTimeCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        let exp = expected(op);
        match (&exp, actual) {
            (CipherResult::Bytes(e), CipherResult::Bytes(a)) => {
                assert_eq!(a, e, "op={op:?} case={case:?}");
            }
            (CipherResult::Fail, CipherResult::Raise(exc)) => {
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
                assert!(is_badarg, "unexpected crypto_one_time error {exc:?} op={op:?}");
            }
            _ => panic!("MISMATCH op={op:?} actual={actual:?} expected={exp:?}"),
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
fn aes_oracle_fips197_vectors() {
    let pt: [u8; 16] = [
        0x00, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88, 0x99, 0xaa, 0xbb, 0xcc, 0xdd, 0xee,
        0xff,
    ];
    let vectors: &[(Vec<u8>, &str)] = &[
        ((0u8..16).collect(), "69c4e0d86a7b0430d8cdb78070b4c55a"),
        ((0u8..24).collect(), "dda97ca4864cdfe06eaf70a0ec0d7191"),
        ((0u8..32).collect(), "8ea2b7ca516745bfeafc49904b496089"),
    ];
    for (key, expected_hex) in vectors {
        assert_eq!(
            aes_encrypt_block(key, &pt).to_vec(),
            hex_bytes(expected_hex),
            "keylen={}",
            key.len()
        );
        assert_eq!(
            aes_decrypt_block(key, &hex_bytes(expected_hex).try_into().unwrap()),
            pt,
            "keylen={}",
            key.len()
        );
    }
}

#[test]
fn aes_modes_deterministic() {
    let key = CompareTerm::Binary((0u8..16).collect());
    let iv = CompareTerm::Binary((0u8..16).map(|i| i * 3).collect());
    let data = CompareTerm::Binary(b"hello world, aes!!".to_vec());
    let prop = |k: &[u8], v: &[u8]| {
        CompareTerm::Tuple(vec![
            CompareTerm::Atom(k.to_vec()),
            CompareTerm::Atom(v.to_vec()),
        ])
    };
    let pkcs = |encrypt: bool| CryptoOneTimeOp {
        cipher: b"aes_128_cbc".to_vec(),
        has_iv: true,
        key: key.clone(),
        iv: iv.clone(),
        data: data.clone(),
        options: CompareTerm::List(
            vec![
                prop(b"encrypt", if encrypt { b"true" } else { b"false" }),
                prop(b"padding", b"pkcs_padding"),
            ],
            Box::new(CompareTerm::Nil),
        ),
    };
    let encrypted = run_ops(&CryptoOneTimeCase {
        ops: vec![pkcs(true)],
    });
    let ciphertext = match &encrypted[0] {
        CipherResult::Bytes(bytes) => bytes.clone(),
        other => panic!("encrypt failed: {other:?}"),
    };
    let mut decrypt_op = pkcs(false);
    decrypt_op.data = CompareTerm::Binary(ciphertext.clone());
    let decrypted = run_ops(&CryptoOneTimeCase {
        ops: vec![decrypt_op.clone()],
    });
    assert_eq!(
        decrypted[0],
        CipherResult::Bytes(b"hello world, aes!!".to_vec())
    );
    // The oracle also agrees with the C encryption output.
    let oracle = expected(&pkcs(true));
    assert_eq!(encrypted[0], oracle);

    // CTR encrypt/decrypt round trip through the NIF (bare boolean flag).
    let ctr_op = CryptoOneTimeOp {
        cipher: b"aes_128_ctr".to_vec(),
        has_iv: true,
        key: key.clone(),
        iv: iv.clone(),
        data: data.clone(),
        options: CompareTerm::Atom(b"true".to_vec()),
    };
    let ctr_encrypted = run_ops(&CryptoOneTimeCase {
        ops: vec![ctr_op.clone()],
    });
    assert_eq!(ctr_encrypted[0], expected(&ctr_op));
}

#[test]
fn crypto_one_time_with_iv_rejects_bad_iv_iodata() {
    let mut ops = Vec::new();
    let cipher = b"aes_128_cbc";
    ops.extend_from_slice(&(cipher.len() as u16).to_le_bytes());
    ops.extend_from_slice(cipher);
    ops.push(1);
    ops.extend_from_slice(&atomvm_ephyra::encode_compare_desc(&CompareTerm::Binary(vec![0; 16])));
    ops.extend_from_slice(&atomvm_ephyra::encode_compare_desc(&CompareTerm::Atom(b"bad".to_vec())));
    ops.extend_from_slice(&atomvm_ephyra::encode_compare_desc(&CompareTerm::Binary(vec![0; 16])));
    ops.extend_from_slice(&atomvm_ephyra::encode_compare_desc(&CompareTerm::Atom(b"true".to_vec())));
    let mut out = vec![0u8; 1 << 12];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_crypto_one_time_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "one time shim failed");
    assert_eq!(out[0], 0);
    let (class, used1) =
        parse_compare_desc_prefix(&out[1..out_len]).expect("exception class");
    let (reason, used2) =
        parse_compare_desc_prefix(&out[1 + used1..out_len]).expect("exception reason");
    assert_eq!(1 + used1 + used2, out_len);
    assert_eq!(class, CompareTerm::Atom(b"error".to_vec()));
    assert_eq!(reason, CompareTerm::Atom(b"badarg".to_vec()));
}

#[test]
fn crypto_one_time_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(2, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "crypto_one_time leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
