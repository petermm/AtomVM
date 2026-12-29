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
    aes_encrypt_block, assert_crypto_error_2tuple, assert_crypto_error_3tuple,
    crypto_aead_cases, encode_crypto_aead_ops, ffi, parse_compare_desc_prefix, AeadMode,
    CompareTerm, CryptoAeadCase, CryptoAeadOp, CryptoException,
};
use std::cmp::Ordering;

#[derive(Debug, PartialEq)]
enum AeadResult {
    Term(CompareTerm),
    Raise(CryptoException),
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
        match status {
            1 => {
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("result term must parse");
                pos += consumed;
                results.push(AeadResult::Term(term));
            }
            0 => {
                let (class, used_class) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class");
                pos += used_class;
                let (reason, used_reason) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason");
                pos += used_reason;
                results.push(AeadResult::Raise(CryptoException { class, reason }));
            }
            other => panic!("unexpected aead shim status {other}"),
        }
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

#[derive(Clone, Copy, PartialEq, Eq)]
enum AeadFamily {
    Gcm,
    Ccm,
    ChaCha,
}

fn ccm_tag(key: &[u8], nonce: &[u8], aad: &[u8], plaintext: &[u8], tag_len: usize) -> Vec<u8> {
    let q = 15 - nonce.len();
    let mut flags = (((tag_len - 2) / 2) as u8) << 3;
    if !aad.is_empty() {
        flags |= 0x40;
    }
    flags |= (q - 1) as u8;
    let mut b0 = vec![flags];
    b0.extend_from_slice(nonce);
    b0.extend_from_slice(&(plaintext.len() as u64).to_be_bytes()[8 - q..]);

    let mut mac_data = b0;
    if !aad.is_empty() {
        if aad.len() < 0xFF00 {
            mac_data.extend_from_slice(&(aad.len() as u16).to_be_bytes());
        } else if (aad.len() as u64) < 0x1_0000_0000 {
            mac_data.extend_from_slice(&[0xFF, 0xFE]);
            mac_data.extend_from_slice(&(aad.len() as u32).to_be_bytes());
        } else {
            mac_data.extend_from_slice(&[0xFF, 0xFF]);
            mac_data.extend_from_slice(&(aad.len() as u64).to_be_bytes());
        }
        mac_data.extend_from_slice(aad);
        // The encoded associated-data section is padded to a multiple of
        // 16 octets before the plaintext in the CBC-MAC input.
        while mac_data.len() % 16 != 0 {
            mac_data.push(0);
        }
    }
    mac_data.extend_from_slice(plaintext);

    let mut x = [0u8; 16];
    for chunk in mac_data.chunks(16) {
        let mut block = [0u8; 16];
        block[..chunk.len()].copy_from_slice(chunk);
        for i in 0..16 {
            x[i] ^= block[i];
        }
        x = aes_encrypt_block(key, &x);
    }

    let mut counter_block = vec![(q - 1) as u8];
    counter_block.extend_from_slice(nonce);
    counter_block.resize(16, 0);
    let s0 = aes_encrypt_block(key, &counter_block.try_into().unwrap());
    (0..tag_len).map(|i| x[i] ^ s0[i]).collect()
}

fn ccm_crypt(key: &[u8], nonce: &[u8], data: &[u8]) -> Vec<u8> {
    let q = 15 - nonce.len();
    let mut out = Vec::with_capacity(data.len());
    let mut counter: u64 = 1;
    for chunk in data.chunks(16) {
        let mut counter_block = vec![(q - 1) as u8];
        counter_block.extend_from_slice(nonce);
        counter_block.extend_from_slice(&counter.to_be_bytes()[8 - q..]);
        debug_assert_eq!(counter_block.len(), 16);
        let stream = aes_encrypt_block(key, &counter_block.try_into().unwrap());
        for i in 0..chunk.len() {
            out.push(chunk[i] ^ stream[i]);
        }
        counter += 1;
    }
    out
}

fn ccm_encrypt(
    key: &[u8],
    nonce: &[u8],
    aad: &[u8],
    plaintext: &[u8],
    tag_len: usize,
) -> (Vec<u8>, Vec<u8>) {
    let ciphertext = ccm_crypt(key, nonce, plaintext);
    let tag = ccm_tag(key, nonce, aad, plaintext, tag_len);
    (ciphertext, tag)
}

fn chacha_quarter_round(state: &mut [u32; 16], a: usize, b: usize, c: usize, d: usize) {
    state[a] = state[a].wrapping_add(state[b]);
    state[d] ^= state[a];
    state[d] = state[d].rotate_left(16);
    state[c] = state[c].wrapping_add(state[d]);
    state[b] ^= state[c];
    state[b] = state[b].rotate_left(12);
    state[a] = state[a].wrapping_add(state[b]);
    state[d] ^= state[a];
    state[d] = state[d].rotate_left(8);
    state[c] = state[c].wrapping_add(state[d]);
    state[b] ^= state[c];
    state[b] = state[b].rotate_left(7);
}

fn chacha20_block(key: &[u8; 32], nonce: &[u8; 12], counter: u32) -> [u8; 64] {
    let constants: [u32; 4] = [0x6170_7865, 0x3320_646e, 0x7962_2d32, 0x6b20_6574];
    let mut state = [0u32; 16];
    state[..4].copy_from_slice(&constants);
    for i in 0..8 {
        state[4 + i] = u32::from_le_bytes(key[i * 4..i * 4 + 4].try_into().unwrap());
    }
    state[12] = counter;
    for i in 0..3 {
        state[13 + i] = u32::from_le_bytes(nonce[i * 4..i * 4 + 4].try_into().unwrap());
    }
    let mut working = state;
    for _ in 0..10 {
        chacha_quarter_round(&mut working, 0, 4, 8, 12);
        chacha_quarter_round(&mut working, 1, 5, 9, 13);
        chacha_quarter_round(&mut working, 2, 6, 10, 14);
        chacha_quarter_round(&mut working, 3, 7, 11, 15);
        chacha_quarter_round(&mut working, 0, 5, 10, 15);
        chacha_quarter_round(&mut working, 1, 6, 11, 12);
        chacha_quarter_round(&mut working, 2, 7, 8, 13);
        chacha_quarter_round(&mut working, 3, 4, 9, 14);
    }
    let mut out = [0u8; 64];
    for i in 0..16 {
        out[i * 4..i * 4 + 4].copy_from_slice(&working[i].wrapping_add(state[i]).to_le_bytes());
    }
    out
}

fn chacha20_crypt(key: &[u8; 32], nonce: &[u8; 12], initial_counter: u32, data: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(data.len());
    let mut counter = initial_counter;
    for chunk in data.chunks(64) {
        let stream = chacha20_block(key, nonce, counter);
        counter = counter.wrapping_add(1);
        for i in 0..chunk.len() {
            out.push(chunk[i] ^ stream[i]);
        }
    }
    out
}

// Minimal 192-bit unsigned arithmetic for Poly1305 modulo 2^130 - 5.
type U192 = [u64; 3];

fn u192_from_u128_le(bytes: &[u8]) -> U192 {
    let mut out = [0u64; 3];
    for (i, &b) in bytes.iter().enumerate() {
        out[i / 8] |= (b as u64) << (8 * (i % 8));
    }
    out
}

fn u192_cmp(a: &U192, b: &U192) -> std::cmp::Ordering {
    for i in (0..3).rev() {
        match a[i].cmp(&b[i]) {
            std::cmp::Ordering::Equal => continue,
            other => return other,
        }
    }
    std::cmp::Ordering::Equal
}

fn u192_add(a: &U192, b: &U192) -> U192 {
    let mut out = [0u64; 3];
    let mut carry = 0u64;
    for i in 0..3 {
        let (v1, c1) = a[i].overflowing_add(b[i]);
        let (v2, c2) = v1.overflowing_add(carry);
        out[i] = v2;
        carry = u64::from(c1) + u64::from(c2);
    }
    out
}

fn poly_p() -> U192 {
    // 2^130 - 5
    [(u64::MAX - 4), u64::MAX, 3]
}

fn u192_sub(a: &U192, b: &U192) -> U192 {
    let mut out = [0u64; 3];
    let mut borrow = 0i128;
    for i in 0..3 {
        let v = a[i] as i128 - b[i] as i128 - borrow;
        out[i] = v as u64;
        borrow = if v < 0 { 1 } else { 0 };
    }
    out
}

fn u192_addmod(a: &U192, b: &U192) -> U192 {
    let sum = u192_add(a, b);
    if u192_cmp(&sum, &poly_p()) != std::cmp::Ordering::Less {
        u192_sub(&sum, &poly_p())
    } else {
        sum
    }
}

fn u192_bit(a: &U192, i: usize) -> bool {
    (a[i / 64] >> (i % 64)) & 1 == 1
}

fn u192_mulmod(a: &U192, b: &U192) -> U192 {
    let mut result = [0u64; 3];
    let mut aa = *a;
    for i in 0..130 {
        if u192_bit(b, i) {
            result = u192_addmod(&result, &aa);
        }
        aa = u192_addmod(&aa, &aa);
    }
    result
}

fn poly1305_tag(key: &[u8; 32], data: &[u8]) -> [u8; 16] {
    let r_bytes: [u8; 16] = key[..16].try_into().unwrap();
    let mut r = u128::from_le_bytes(r_bytes) & 0x0FFF_FFFC_0FFF_FFFC_0FFF_FFFC_0FFF_FFFFu128;
    let r192: U192 = [r as u64, (r >> 64) as u64, 0];
    let s = u128::from_le_bytes(key[16..32].try_into().unwrap());
    let mut acc: U192 = [0, 0, 0];
    for chunk in data.chunks(16) {
        let mut n = u192_from_u128_le(chunk);
        // Add the 1 bit at position 8*len.
        let bit = chunk.len() * 8;
        n[bit / 64] |= 1u64 << (bit % 64);
        acc = u192_mulmod(&u192_addmod(&acc, &n), &r192);
    }
    let s192: U192 = [s as u64, (s >> 64) as u64, 0];
    let total = u192_add(&acc, &s192);
    let mut tag = [0u8; 16];
    tag[..8].copy_from_slice(&total[0].to_le_bytes());
    tag[8..].copy_from_slice(&total[1].to_le_bytes());
    let _ = &mut r;
    tag
}

fn chacha20_poly1305_encrypt(
    key: &[u8; 32],
    nonce: &[u8; 12],
    aad: &[u8],
    plaintext: &[u8],
) -> (Vec<u8>, [u8; 16]) {
    let poly_key_full = chacha20_block(key, nonce, 0);
    let poly_key: [u8; 32] = poly_key_full[..32].try_into().unwrap();
    let ciphertext = chacha20_crypt(key, nonce, 1, plaintext);
    let mut mac_data = Vec::new();
    mac_data.extend_from_slice(aad);
    while mac_data.len() % 16 != 0 {
        mac_data.push(0);
    }
    let ct_start = mac_data.len();
    mac_data.extend_from_slice(&ciphertext);
    while (mac_data.len() - ct_start) % 16 != 0 {
        mac_data.push(0);
    }
    mac_data.extend_from_slice(&(aad.len() as u64).to_le_bytes());
    mac_data.extend_from_slice(&(ciphertext.len() as u64).to_le_bytes());
    let tag = poly1305_tag(&poly_key, &mac_data);
    (ciphertext, tag)
}

#[derive(Clone, Debug, PartialEq)]
enum ExpectedAead {
    Term(CompareTerm),
    UnknownCipher,
    Error3Tuple(&'static str),
}

fn expected(op: &CryptoAeadOp) -> ExpectedAead {
    let (key_len, family) = match op.cipher.as_slice() {
        b"aes_128_gcm" => (16, AeadFamily::Gcm),
        b"aes_192_gcm" => (24, AeadFamily::Gcm),
        b"aes_256_gcm" => (32, AeadFamily::Gcm),
        b"aes_128_ccm" => (16, AeadFamily::Ccm),
        b"aes_192_ccm" => (24, AeadFamily::Ccm),
        b"aes_256_ccm" => (32, AeadFamily::Ccm),
        b"chacha20_poly1305" => (32, AeadFamily::ChaCha),
        _ => return ExpectedAead::UnknownCipher,
    };
    let tag_len_valid = |tag_len: usize| match family {
        AeadFamily::Ccm => (4..=16).contains(&tag_len) && tag_len % 2 == 0,
        // PSA does not offer shortened tags for ChaCha20-Poly1305.
        AeadFamily::ChaCha => tag_len == 16,
        _ => (4..=16).contains(&tag_len),
    };
    // Match otp_crypto.c validation order exactly: tag_len -> key -> iv -> import -> iodata -> aead.
    match &op.mode {
        AeadMode::EncryptDefaultTag => {}
        AeadMode::EncryptTagLength(tag_len) => {
            if *tag_len == 0 || *tag_len > 16 {
                return ExpectedAead::Error3Tuple("Bad tag length");
            }
        }
        AeadMode::Decrypt { tag } => {
            let CompareTerm::Binary(tag_bytes) = tag else {
                return ExpectedAead::Error3Tuple("Tag must be a binary");
            };
            if tag_bytes.is_empty() || tag_bytes.len() > 16 {
                return ExpectedAead::Error3Tuple("Bad tag length");
            }
        }
    }
    let CompareTerm::Binary(key) = &op.key else {
        return ExpectedAead::Error3Tuple("Bad key");
    };
    if key.len() != key_len {
        return ExpectedAead::Error3Tuple("Bad key size");
    }
    let CompareTerm::Binary(iv) = &op.iv else {
        return ExpectedAead::Error3Tuple("Bad iv");
    };
    // Check iodata before tag_len_valid: psa_import_key accepts tag lengths
    // 1..=16 on MbedTLS and invalid tag lengths are rejected at encrypt/decrypt.
    let (Some(intext), Some(aad)) = (flatten(&op.intext), flatten(&op.aad)) else {
        return ExpectedAead::Error3Tuple("Expected a binary or a list");
    };
    let requested_tag_len = match &op.mode {
        AeadMode::EncryptDefaultTag => 16usize,
        AeadMode::EncryptTagLength(n) => *n as usize,
        AeadMode::Decrypt { tag } => match tag {
            CompareTerm::Binary(b) => b.len(),
            _ => unreachable!(),
        },
    };
    let nonce_ok = match family {
        AeadFamily::Gcm => !iv.is_empty(),
        AeadFamily::Ccm => (7..=13).contains(&iv.len()),
        AeadFamily::ChaCha => iv.len() == 12,
    };
    // Match MbedTLS PSA error codes for ChaCha20-Poly1305:
    // nonce length 8 or 12 passes MbedTLS nonce-length validation and then
    // returns NOT_SUPPORTED for unsupported nonce=8 or shortened tag != 16;
    // any other nonce length returns INVALID_ARGUMENT.
    if family == AeadFamily::ChaCha {
        if iv.len() != 8 && iv.len() != 12 {
            return ExpectedAead::Error3Tuple("Invalid argument");
        }
        if !nonce_ok || requested_tag_len != 16 {
            return ExpectedAead::Error3Tuple("Unsupported algorithm or parameters");
        }
    } else if !nonce_ok || !tag_len_valid(requested_tag_len) {
        return ExpectedAead::Error3Tuple("Invalid argument");
    }
    let encrypt_full = |tag_len: usize| -> (Vec<u8>, Vec<u8>) {
        match family {
            AeadFamily::Gcm => {
                let (ct, tag) = gcm_encrypt(key, iv, &aad, &intext);
                (ct, tag[..tag_len].to_vec())
            }
            AeadFamily::Ccm => ccm_encrypt(key, iv, &aad, &intext, tag_len),
            AeadFamily::ChaCha => {
                let (ct, tag) = chacha20_poly1305_encrypt(
                    key.as_slice().try_into().unwrap(),
                    iv.as_slice().try_into().unwrap(),
                    &aad,
                    &intext,
                );
                (ct, tag[..tag_len].to_vec())
            }
        }
    };
    match &op.mode {
        AeadMode::EncryptDefaultTag => {
            let (ciphertext, tag) = encrypt_full(16);
            ExpectedAead::Term(CompareTerm::Tuple(vec![
                CompareTerm::Binary(ciphertext),
                CompareTerm::Binary(tag),
            ]))
        }
        AeadMode::EncryptTagLength(tag_len) => {
            let (ciphertext, tag) = encrypt_full(*tag_len as usize);
            ExpectedAead::Term(CompareTerm::Tuple(vec![
                CompareTerm::Binary(ciphertext),
                CompareTerm::Binary(tag),
            ]))
        }
        AeadMode::Decrypt { tag } => {
            let CompareTerm::Binary(tag_bytes) = tag else {
                unreachable!()
            };
            let (_, expected_tag) = encrypt_full(tag_bytes.len());
            if expected_tag != *tag_bytes {
                // Authentication failure is reported as the atom `error`,
                // not an exception.
                return ExpectedAead::Term(CompareTerm::Atom(b"error".to_vec()));
            }
            let plaintext = match family {
                AeadFamily::Gcm => {
                    let h = u128::from_be_bytes(aes_encrypt_block(key, &[0u8; 16]));
                    let j0 = gcm_j0(h, iv);
                    gcm_crypt(key, j0, &intext)
                }
                AeadFamily::Ccm => ccm_crypt(key, iv, &intext),
                AeadFamily::ChaCha => chacha20_crypt(
                    key.as_slice().try_into().unwrap(),
                    iv.as_slice().try_into().unwrap(),
                    1,
                    &intext,
                ),
            };
            ExpectedAead::Term(CompareTerm::Binary(plaintext))
        }
    }
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    use atomvm_ephyra::compare_term_values;
    compare_term_values(a, b, true) == Ordering::Equal
}

#[ephyra::test(gen = crypto_aead_cases())]
fn crypto_aead_matches_model(case: CryptoAeadCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        let exp = expected(op);
        match (actual, exp) {
            (AeadResult::Term(a), ExpectedAead::Term(b)) => {
                assert!(
                    exact_equal(a, &b),
                    "op={op:?} actual={a:?} expected={b:?} case={case:?}"
                );
            }
            (AeadResult::Raise(exc), ExpectedAead::UnknownCipher) => {
                assert_crypto_error_2tuple(exc, "badarg", "Unknown cipher");
            }
            (AeadResult::Raise(exc), ExpectedAead::Error3Tuple(msg)) => {
                assert_crypto_error_3tuple(exc, "badarg", msg);
            }
            (actual, exp) => panic!("op={op:?} actual={actual:?} expected={exp:?}"),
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
    assert_eq!(expected(&encrypt_op), ExpectedAead::Term(CompareTerm::Tuple(vec![
        CompareTerm::Binary(hex_bytes("62eab9")),
        CompareTerm::Binary(hex_bytes("1fcf623907a8b1af4526ef23563b29d9")),
    ])));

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

#[test]
fn ccm_and_chacha_known_vectors() {
    // Python cryptography: AESCCM(bytes(range(16))).encrypt(bytes(range(12)), b"abc", b"ad")
    // = 527790 || 56f96c65b3777615f3559ccf3c1bbcc2 (ciphertext || tag)
    // ChaCha20Poly1305(bytes(range(32))).encrypt(bytes(range(12)), b"abc", b"ad")
    // = e8996b || e6dcada2314971a315d1ea62fee7758b
    let ccm_op = CryptoAeadOp {
        cipher: b"aes_128_ccm".to_vec(),
        key: CompareTerm::Binary((0u8..16).collect()),
        iv: CompareTerm::Binary((0u8..12).collect()),
        intext: CompareTerm::Binary(b"abc".to_vec()),
        aad: CompareTerm::Binary(b"ad".to_vec()),
        mode: AeadMode::EncryptDefaultTag,
    };
    let cha_op = CryptoAeadOp {
        cipher: b"chacha20_poly1305".to_vec(),
        key: CompareTerm::Binary((0u8..32).collect()),
        iv: CompareTerm::Binary((0u8..12).collect()),
        intext: CompareTerm::Binary(b"abc".to_vec()),
        aad: CompareTerm::Binary(b"ad".to_vec()),
        mode: AeadMode::EncryptDefaultTag,
    };
    for (op, ct_hex, tag_hex) in [
        (&ccm_op, "527790", "56f96c65b3777615f3559ccf3c1bbcc2"),
        (&cha_op, "e8996b", "e6dcada2314971a315d1ea62fee7758b"),
    ] {
        let expected_term = CompareTerm::Tuple(vec![
            CompareTerm::Binary(hex_bytes(ct_hex)),
            CompareTerm::Binary(hex_bytes(tag_hex)),
        ]);
        assert_eq!(expected(op), ExpectedAead::Term(expected_term.clone()), "oracle cipher={:?}", op.cipher);
        let case = CryptoAeadCase {
            ops: vec![op.clone()],
        };
        assert_eq!(run_ops(&case)[0], AeadResult::Term(expected_term), "C cipher={:?}", op.cipher);
    }
}

#[test]
fn aead_rejects_invalid_flag_tag_length_and_tag() {
    fn op(out: &mut Vec<u8>, cipher: &str, mode: u8, fifth: &CompareTerm) {
        out.extend_from_slice(&(cipher.len() as u16).to_le_bytes());
        out.extend_from_slice(cipher.as_bytes());
        let key = CompareTerm::Binary(vec![0u8; 16]);
        let iv = CompareTerm::Binary(vec![0u8; 12]);
        let data = CompareTerm::Binary(vec![1, 2, 3]);
        for term in [&key, &iv, &data, &data] {
            out.extend_from_slice(&atomvm_ephyra::encode_compare_desc(term));
        }
        out.push(mode);
        out.extend_from_slice(&atomvm_ephyra::encode_compare_desc(fifth));
    }
    let mut ops = Vec::new();
    op(&mut ops, "aes_128_gcm", 3, &CompareTerm::Atom(b"bad".to_vec()));
    op(&mut ops, "aes_128_gcm", 4, &CompareTerm::Atom(b"bad".to_vec()));
    op(&mut ops, "aes_128_gcm", 4, &CompareTerm::Int(-1));
    op(&mut ops, "aes_128_gcm", 5, &CompareTerm::Int(4));
    // Tag length 0 and 80 (64+16 wrap bug regression) must be rejected with Bad tag length.
    op(&mut ops, "aes_128_gcm", 4, &CompareTerm::Int(0));
    op(&mut ops, "aes_128_gcm", 4, &CompareTerm::Int(80));
    op(&mut ops, "aes_128_gcm", 5, &CompareTerm::Binary(vec![0u8; 80]));
    // /6 with EncFlag = false must raise bare error:badarg (no C11 memcpy(NULL,0) UB).
    op(&mut ops, "aes_128_gcm", 3, &CompareTerm::Atom(b"false".to_vec()));
    // Unknown cipher raises 2-tuple {badarg, "Unknown cipher"}.
    op(&mut ops, "unknown_aead", 3, &CompareTerm::Atom(b"true".to_vec()));
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_crypto_aead_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "aead shim failed");
    let bytes = &out[..out_len];
    let mut pos = 0usize;
    let expectations = [
        ("3tuple", "EncFlag must be a boolean"),
        ("3tuple", "TagLength must be an integer"),
        ("3tuple", "Bad tag length"),
        ("3tuple", "Tag must be a binary"),
        ("3tuple", "Bad tag length"),
        ("3tuple", "Bad tag length"),
        ("3tuple", "Bad tag length"),
        ("atom", "badarg"),
        ("2tuple", "Unknown cipher"),
    ];
    for (kind, expected) in expectations {
        assert_eq!(bytes[pos], 0, "expected raise for {expected}");
        pos += 1;
        let (class, used_class) =
            parse_compare_desc_prefix(&bytes[pos..]).expect("exception class descriptor");
        pos += used_class;
        let (reason, used_reason) =
            parse_compare_desc_prefix(&bytes[pos..]).expect("exception reason descriptor");
        pos += used_reason;
        let exc = CryptoException { class, reason };
        match kind {
            "3tuple" => assert_crypto_error_3tuple(&exc, "badarg", expected),
            "2tuple" => assert_crypto_error_2tuple(&exc, "badarg", expected),
            "atom" => atomvm_ephyra::assert_crypto_error_atom(&exc, expected),
            _ => unreachable!(),
        }
    }
    assert_eq!(pos, bytes.len());
}

#[test]
fn crypto_aead_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(6, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "crypto_aead leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
