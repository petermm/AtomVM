//! Properties for the streaming cipher API (`crypto:crypto_init/4`,
//! `crypto:crypto_update/2`, `crypto:crypto_final/1`) in
//! `src/libAtomVM/otp_crypto.c`, cross-checked against a pure-Rust AES
//! streaming oracle.

use atomvm_ephyra::{
    aes_decrypt_block, aes_encrypt_block, assert_crypto_error_3tuple, crypto_cipher_stream_cases,
    encode_crypto_cipher_stream_ops, ffi, parse_compare_desc_prefix, CompareTerm,
    CryptoCipherStreamCase, CryptoCipherStreamOp, CryptoException,
};

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn int(value: i64) -> CompareTerm {
    CompareTerm::Int(value)
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

fn list(items: Vec<CompareTerm>) -> CompareTerm {
    if items.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(items, Box::new(CompareTerm::Nil))
    }
}

fn binary(bytes: &[u8]) -> CompareTerm {
    CompareTerm::Binary(bytes.to_vec())
}

fn prop(key: &str, value: CompareTerm) -> CompareTerm {
    tuple(vec![atom(key), value])
}

fn options(items: Vec<CompareTerm>) -> CompareTerm {
    list(items)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum StreamMode {
    Ecb,
    Cbc,
    Cfb128,
    Ctr,
    Ofb,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Padding {
    Default,
    None,
    Pkcs,
}

#[derive(Clone, Debug)]
struct StreamSlot {
    key: Vec<u8>,
    mode: StreamMode,
    encrypt: bool,
    padding: Padding,
    finalized: bool,
    state: [u8; 16],
    keystream: [u8; 16],
    offset: usize,
    buf: Vec<u8>,
}

impl StreamSlot {
    fn new(
        key: Vec<u8>,
        iv: [u8; 16],
        mode: StreamMode,
        encrypt: bool,
        padding: Padding,
    ) -> Self {
        Self {
            key,
            mode,
            encrypt,
            padding,
            finalized: false,
            state: iv,
            keystream: [0u8; 16],
            offset: 0,
            buf: Vec::new(),
        }
    }

    fn update(&mut self, chunk: &[u8]) -> Vec<u8> {
        let mut out = Vec::new();
        match self.mode {
            StreamMode::Ctr => {
                for &b in chunk {
                    if self.offset == 0 {
                        self.keystream = aes_encrypt_block(&self.key, &self.state);
                        let mut c = u128::from_be_bytes(self.state);
                        c = c.wrapping_add(1);
                        self.state = c.to_be_bytes();
                    }
                    out.push(b ^ self.keystream[self.offset]);
                    self.offset = (self.offset + 1) & 15;
                }
            }
            StreamMode::Cfb128 => {
                for &b in chunk {
                    if self.offset == 0 {
                        self.keystream = aes_encrypt_block(&self.key, &self.state);
                    }
                    let y = b ^ self.keystream[self.offset];
                    self.state[self.offset] = if self.encrypt { y } else { b };
                    out.push(y);
                    self.offset = (self.offset + 1) & 15;
                }
            }
            StreamMode::Ofb => {
                for &b in chunk {
                    if self.offset == 0 {
                        self.state = aes_encrypt_block(&self.key, &self.state);
                    }
                    out.push(b ^ self.state[self.offset]);
                    self.offset = (self.offset + 1) & 15;
                }
            }
            StreamMode::Ecb => {
                self.buf.extend_from_slice(chunk);
                while self.buf.len() >= 16 {
                    let block: [u8; 16] = self.buf[..16].try_into().unwrap();
                    self.buf.drain(..16);
                    let res = if self.encrypt {
                        aes_encrypt_block(&self.key, &block)
                    } else {
                        aes_decrypt_block(&self.key, &block)
                    };
                    out.extend_from_slice(&res);
                }
            }
            StreamMode::Cbc => {
                let hold_last = !self.encrypt && self.padding == Padding::Pkcs;
                self.buf.extend_from_slice(chunk);
                let threshold = if hold_last { 17 } else { 16 };
                while self.buf.len() >= threshold {
                    let block: [u8; 16] = self.buf[..16].try_into().unwrap();
                    self.buf.drain(..16);
                    if self.encrypt {
                        let mut xored = [0u8; 16];
                        for i in 0..16 {
                            xored[i] = block[i] ^ self.state[i];
                        }
                        let ct = aes_encrypt_block(&self.key, &xored);
                        self.state = ct;
                        out.extend_from_slice(&ct);
                    } else {
                        let dec = aes_decrypt_block(&self.key, &block);
                        for i in 0..16 {
                            out.push(dec[i] ^ self.state[i]);
                        }
                        self.state = block;
                    }
                }
            }
        }
        out
    }

    fn finish(&mut self) -> Result<Vec<u8>, (&'static str, &'static str)> {
        self.finalized = true;
        match self.mode {
            StreamMode::Ctr | StreamMode::Cfb128 | StreamMode::Ofb => Ok(Vec::new()),
            StreamMode::Ecb => {
                if self.buf.is_empty() {
                    Ok(Vec::new())
                } else {
                    match self.padding {
                        Padding::Default => Ok(Vec::new()),
                        Padding::None => Err(("error", "Padding 'none' but unfilled last block")),
                        Padding::Pkcs => unreachable!(),
                    }
                }
            }
            StreamMode::Cbc => match (self.encrypt, self.padding) {
                (_, Padding::Default) => Ok(Vec::new()),
                (_, Padding::None) => {
                    if self.buf.is_empty() {
                        Ok(Vec::new())
                    } else {
                        Err(("error", "Padding 'none' but unfilled last block"))
                    }
                }
                (true, Padding::Pkcs) => {
                    let pad = 16 - self.buf.len();
                    let mut block = [pad as u8; 16];
                    block[..self.buf.len()].copy_from_slice(&self.buf);
                    let mut xored = [0u8; 16];
                    for i in 0..16 {
                        xored[i] = block[i] ^ self.state[i];
                    }
                    let ct = aes_encrypt_block(&self.key, &xored);
                    self.state = ct;
                    self.buf.clear();
                    Ok(ct.to_vec())
                }
                (false, Padding::Pkcs) => {
                    if self.buf.len() != 16 {
                        return Err(("badarg", "Unexpected PKCS padding error"));
                    }
                    let block: [u8; 16] = self.buf[..16].try_into().unwrap();
                    let dec = aes_decrypt_block(&self.key, &block);
                    let mut plain = [0u8; 16];
                    for i in 0..16 {
                        plain[i] = dec[i] ^ self.state[i];
                    }
                    self.state = block;
                    self.buf.clear();
                    let pad = plain[15] as usize;
                    if pad == 0 || pad > 16 || plain[16 - pad..].iter().any(|&b| b as usize != pad) {
                        return Err(("badarg", "Unexpected error"));
                    }
                    Ok(plain[..16 - pad].to_vec())
                }
            },
        }
    }
}

fn oracle_cbc(key: &[u8], iv: [u8; 16], data: &[u8], encrypt: bool, padding: Padding) -> Vec<u8> {
    let mut slot = StreamSlot::new(key.to_vec(), iv, StreamMode::Cbc, encrypt, padding);
    let mut out = slot.update(data);
    out.extend(slot.finish().expect("oracle finish"));
    out
}

fn oracle_ofb(key: &[u8], iv: [u8; 16], data: &[u8]) -> Vec<u8> {
    let mut slot = StreamSlot::new(key.to_vec(), iv, StreamMode::Ofb, false, Padding::Default);
    let mut out = slot.update(data);
    out.extend(slot.finish().expect("oracle finish"));
    out
}

fn flatten_iolist(term: &CompareTerm) -> Option<Vec<u8>> {
    match term {
        CompareTerm::Binary(bytes) => Some(bytes.clone()),
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => {
            let mut out = Vec::new();
            for head in heads {
                match head {
                    CompareTerm::Int(v) if (0..=255).contains(v) => out.push(*v as u8),
                    other => out.extend(flatten_iolist(other)?),
                }
            }
            out.extend(flatten_iolist(tail)?);
            Some(out)
        }
        _ => None,
    }
}

fn run(case: &CryptoCipherStreamCase) -> Vec<Result<Option<Vec<u8>>, CryptoException>> {
    let ops = encode_crypto_cipher_stream_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_crypto_cipher_stream_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "cipher stream shim failed for case={case:?}");
    let bytes = &out[..out_len];
    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let status = bytes[pos];
        pos += 1;
        match (op, status) {
            (CryptoCipherStreamOp::Init { .. }, 1) => results.push(Ok(None)),
            (
                CryptoCipherStreamOp::Update { .. }
                | CryptoCipherStreamOp::Final { .. }
                | CryptoCipherStreamOp::UpdateBad { .. }
                | CryptoCipherStreamOp::FinalBad,
                1,
            ) => {
                let len = u64::from_le_bytes(bytes[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                results.push(Ok(Some(bytes[pos..pos + len].to_vec())));
                pos += len;
            }
            (_, 0) => {
                let (class, used_class) =
                    parse_compare_desc_prefix(&bytes[pos..]).expect("exception class descriptor");
                pos += used_class;
                let (reason, used_reason) =
                    parse_compare_desc_prefix(&bytes[pos..]).expect("exception reason descriptor");
                pos += used_reason;
                results.push(Err(CryptoException { class, reason }));
            }
            (_, other) => panic!("unexpected cipher stream shim status {other}"),
        }
    }
    assert_eq!(pos, bytes.len(), "trailing bytes in output");
    results
}

fn model_init(
    cipher: &[u8],
    key: &CompareTerm,
    iv: &CompareTerm,
    opts: &CompareTerm,
) -> Result<StreamSlot, &'static str> {
    let (mode, key_len) = match cipher {
        b"aes_128_ecb" => (StreamMode::Ecb, 16),
        b"aes_192_ecb" => (StreamMode::Ecb, 24),
        b"aes_256_ecb" => (StreamMode::Ecb, 32),
        b"aes_128_cbc" => (StreamMode::Cbc, 16),
        b"aes_192_cbc" => (StreamMode::Cbc, 24),
        b"aes_256_cbc" => (StreamMode::Cbc, 32),
        b"aes_128_cfb128" => (StreamMode::Cfb128, 16),
        b"aes_192_cfb128" => (StreamMode::Cfb128, 24),
        b"aes_256_cfb128" => (StreamMode::Cfb128, 32),
        b"aes_128_ctr" => (StreamMode::Ctr, 16),
        b"aes_192_ctr" => (StreamMode::Ctr, 24),
        b"aes_256_ctr" => (StreamMode::Ctr, 32),
        b"aes_128_ofb" => (StreamMode::Ofb, 16),
        b"aes_192_ofb" => (StreamMode::Ofb, 24),
        b"aes_256_ofb" => (StreamMode::Ofb, 32),
        _ => return Err("Unknown cipher"),
    };
    let CompareTerm::Binary(key_bytes) = key else {
        return Err("Bad key");
    };
    if key_bytes.len() != key_len {
        return Err("Bad key size");
    }
    let CompareTerm::Binary(iv_bytes) = iv else {
        return Err("Bad iv type");
    };
    let iv_arr = if mode == StreamMode::Ecb {
        [0u8; 16]
    } else {
        if iv_bytes.len() != 16 {
            return Err("Bad iv size");
        }
        iv_bytes.as_slice().try_into().unwrap()
    };
    let mut encrypt = true;
    let mut padding = Padding::Default;
    match opts {
        CompareTerm::Atom(name) if name == b"true" => encrypt = true,
        CompareTerm::Atom(name) if name == b"false" => encrypt = false,
        CompareTerm::Nil => {}
        CompareTerm::List(items, tail) => {
            for item in items {
                let CompareTerm::Tuple(pair) = item else {
                    return Err("Bad option format");
                };
                if pair.len() != 2 {
                    return Err("Bad option format");
                }
                match &pair[0] {
                    CompareTerm::Atom(k) if k == b"encrypt" => match &pair[1] {
                        CompareTerm::Atom(v) if v == b"true" => encrypt = true,
                        CompareTerm::Atom(v) if v == b"false" => encrypt = false,
                        _ => return Err("Bad encrypt option value"),
                    },
                    CompareTerm::Atom(k) if k == b"padding" => match &pair[1] {
                        CompareTerm::Atom(v) if v == b"none" => padding = Padding::None,
                        CompareTerm::Atom(v) if v == b"pkcs_padding" => padding = Padding::Pkcs,
                        _ => return Err("Bad padding option value"),
                    },
                    _ => return Err("Unknown option"),
                }
            }
            if **tail != CompareTerm::Nil {
                return Err("Options is not a proper list");
            }
        }
        _ => return Err("Options are not a boolean or a proper list"),
    }
    if padding == Padding::Pkcs && mode != StreamMode::Cbc {
        return Err("PKCS padding is supported only with CBC ciphers");
    }
    Ok(StreamSlot::new(key_bytes.clone(), iv_arr, mode, encrypt, padding))
}

#[ephyra::test(gen = crypto_cipher_stream_cases())]
fn crypto_cipher_stream_matches_model(case: CryptoCipherStreamCase) {
    let results = run(&case);
    let mut slots: Vec<StreamSlot> = Vec::new();
    for (idx, (op, actual)) in case.ops.iter().zip(results.iter()).enumerate() {
        match op {
            CryptoCipherStreamOp::Init {
                cipher,
                key,
                iv,
                options,
            } => match model_init(cipher, key, iv, options) {
                Ok(slot) => {
                    assert_eq!(actual, &Ok(None), "op {idx} {op:?}");
                    slots.push(slot);
                }
                Err(expected_msg) => match actual {
                    Err(exc) => assert_crypto_error_3tuple(exc, "badarg", expected_msg),
                    other => panic!("op {idx} {op:?}: expected {expected_msg:?}, got {other:?}"),
                },
            },
            CryptoCipherStreamOp::Update { slot, data } => {
                let st = &mut slots[*slot as usize];
                if st.finalized {
                    match actual {
                        Err(exc) => assert_crypto_error_3tuple(
                            exc,
                            "badarg",
                            "Bad state: AtomVM does not allow operations after crypto_final",
                        ),
                        other => panic!("op {idx} {op:?}: expected post-final error, got {other:?}"),
                    }
                } else if let Some(bytes) = flatten_iolist(data) {
                    let expected = st.update(&bytes);
                    assert_eq!(actual, &Ok(Some(expected)), "op {idx} {op:?}");
                } else {
                    match actual {
                        Err(exc) => assert_crypto_error_3tuple(exc, "badarg", "expected binary"),
                        other => panic!("op {idx} {op:?}: expected bad iodata error, got {other:?}"),
                    }
                }
            }
            CryptoCipherStreamOp::Final { slot } => {
                let st = &mut slots[*slot as usize];
                if st.finalized {
                    match actual {
                        Err(exc) => assert_crypto_error_3tuple(
                            exc,
                            "badarg",
                            "Bad state: AtomVM does not allow calling crypto_final more than once",
                        ),
                        other => panic!("op {idx} {op:?}: expected double-final error, got {other:?}"),
                    }
                } else {
                    match st.finish() {
                        Ok(expected) => assert_eq!(actual, &Ok(Some(expected)), "op {idx} {op:?}"),
                        Err((tag, msg)) => match actual {
                            Err(exc) => assert_crypto_error_3tuple(exc, tag, msg),
                            other => panic!("op {idx} {op:?}: expected {tag}:{msg:?}, got {other:?}"),
                        },
                    }
                }
            }
            CryptoCipherStreamOp::UpdateBad { .. } | CryptoCipherStreamOp::FinalBad => {
                match actual {
                    Err(exc) => assert_crypto_error_3tuple(exc, "badarg", "Bad State"),
                    other => panic!("op {idx} {op:?}: expected Bad State, got {other:?}"),
                }
            }
        }
    }
}

fn key_bytes(len: usize) -> Vec<u8> {
    (0..len).map(|i| i as u8).collect()
}

fn iv_bytes() -> [u8; 16] {
    std::array::from_fn(|i| (0xa0 + i) as u8)
}

#[test]
fn streaming_cipher_errors_and_bad_state() {
    let key16 = binary(&key_bytes(16));
    let iv16 = binary(&iv_bytes());
    let case = CryptoCipherStreamCase {
        ops: vec![
            CryptoCipherStreamOp::Init { cipher: b"aes_128_foo".to_vec(), key: key16.clone(), iv: iv16.clone(), options: atom("true") },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: atom("bad"), iv: iv16.clone(), options: atom("true") },
            CryptoCipherStreamOp::Init { cipher: b"aes_256_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: atom("true") },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: atom("bad"), options: atom("true") },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: binary(b"abcd"), options: atom("true") },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: int(1) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![int(1)]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![tuple(vec![atom("encrypt")])]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![prop("encrypt", atom("bad"))]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![prop("padding", atom("bad"))]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![prop("foo", atom("true"))]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: CompareTerm::List(vec![prop("encrypt", atom("true"))], Box::new(atom("tail"))) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_ctr".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![prop("padding", atom("pkcs_padding"))]) },
            CryptoCipherStreamOp::Init { cipher: b"aes_128_ecb".to_vec(), key: key16.clone(), iv: iv16.clone(), options: options(vec![prop("padding", atom("pkcs_padding"))]) },
            CryptoCipherStreamOp::UpdateBad { data: binary(b"data") },
            CryptoCipherStreamOp::FinalBad,
        ],
    };
    let results = run(&case);
    let expected = [
        "Unknown cipher",
        "Bad key",
        "Bad key size",
        "Bad iv type",
        "Bad iv size",
        "Options are not a boolean or a proper list",
        "Bad option format",
        "Bad option format",
        "Bad encrypt option value",
        "Bad padding option value",
        "Unknown option",
        "Options is not a proper list",
        "PKCS padding is supported only with CBC ciphers",
        "PKCS padding is supported only with CBC ciphers",
        "Bad State",
        "Bad State",
    ];
    for (idx, msg) in expected.iter().enumerate() {
        match &results[idx] {
            Err(exc) => assert_crypto_error_3tuple(exc, "badarg", msg),
            other => panic!("case {idx}: expected {msg:?}, got {other:?}"),
        }
    }
}

#[test]
fn streaming_cipher_roundtrips_and_padding() {
    let key16_b = key_bytes(16);
    let key24_b = key_bytes(24);
    let iv16_b = iv_bytes();
    let key16 = binary(&key16_b);
    let iv16 = binary(&iv16_b);
    let plaintext: Vec<u8> = (0..40).map(|i| (i * 7 + 3) as u8).collect();
    let expected_ct = oracle_cbc(&key16_b, iv16_b, &plaintext, true, Padding::Pkcs);
    assert_eq!(expected_ct.len(), 48);

    // CBC with PKCS padding, split into several updates.
    let cbc_pkcs = options(vec![
        prop("encrypt", atom("true")),
        prop("padding", atom("pkcs_padding")),
    ]);
    let case = CryptoCipherStreamCase {
        ops: vec![
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: cbc_pkcs },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(&plaintext[..5]) },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(&plaintext[5..21]) },
            CryptoCipherStreamOp::Update { slot: 0, data: list(vec![binary(&plaintext[21..40])]) },
            CryptoCipherStreamOp::Final { slot: 0 },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(b"x") },
            CryptoCipherStreamOp::Final { slot: 0 },
        ],
    };
    let results = run(&case);
    assert_eq!(results[0], Ok(None));
    let mut ciphertext = Vec::new();
    for result in &results[1..5] {
        ciphertext.extend(result.as_ref().unwrap().as_ref().unwrap());
    }
    assert_eq!(ciphertext, expected_ct);
    match &results[5] {
        Err(exc) => assert_crypto_error_3tuple(
            exc,
            "badarg",
            "Bad state: AtomVM does not allow operations after crypto_final",
        ),
        other => panic!("expected post-final error, got {other:?}"),
    }
    match &results[6] {
        Err(exc) => assert_crypto_error_3tuple(
            exc,
            "badarg",
            "Bad state: AtomVM does not allow calling crypto_final more than once",
        ),
        other => panic!("expected double-final error, got {other:?}"),
    }

    let cbc_pkcs_decrypt = options(vec![
        prop("encrypt", atom("false")),
        prop("padding", atom("pkcs_padding")),
    ]);
    let mid = ciphertext.len() / 2;
    let dec_case = CryptoCipherStreamCase {
        ops: vec![
            CryptoCipherStreamOp::Init { cipher: b"aes_128_cbc".to_vec(), key: key16.clone(), iv: iv16.clone(), options: cbc_pkcs_decrypt },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(&ciphertext[..mid]) },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(&ciphertext[mid..]) },
            CryptoCipherStreamOp::Final { slot: 0 },
        ],
    };
    let results = run(&dec_case);
    assert_eq!(results[0], Ok(None));
    let mut decrypted: Vec<u8> = Vec::new();
    for result in &results[1..4] {
        decrypted.extend(result.as_ref().unwrap().as_ref().unwrap());
    }
    assert_eq!(decrypted, plaintext);

    // CBC without padding: a complete block matches the oracle, a partial block
    // is discarded by default or rejected with tag `error` when padding is none.
    let expected_block = oracle_cbc(&key24_b, iv16_b, &plaintext[..16], true, Padding::None);
    let nopad_case = CryptoCipherStreamCase {
        ops: vec![
            CryptoCipherStreamOp::Init { cipher: b"aes_192_cbc".to_vec(), key: binary(&key24_b), iv: iv16.clone(), options: atom("true") },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(&plaintext[..16]) },
            CryptoCipherStreamOp::Final { slot: 0 },
            CryptoCipherStreamOp::Init { cipher: b"aes_192_cbc".to_vec(), key: binary(&key24_b), iv: iv16.clone(), options: atom("true") },
            CryptoCipherStreamOp::Update { slot: 1, data: binary(&plaintext[..5]) },
            CryptoCipherStreamOp::Final { slot: 1 },
            CryptoCipherStreamOp::Init { cipher: b"aes_192_cbc".to_vec(), key: binary(&key24_b), iv: iv16.clone(), options: options(vec![prop("padding", atom("none"))]) },
            CryptoCipherStreamOp::Update { slot: 2, data: binary(&plaintext[..5]) },
            CryptoCipherStreamOp::Final { slot: 2 },
        ],
    };
    let results = run(&nopad_case);
    assert_eq!(results[0], Ok(None));
    assert_eq!(results[1], Ok(Some(expected_block)));
    assert_eq!(results[2], Ok(Some(Vec::new())));
    assert_eq!(results[3], Ok(None));
    assert_eq!(results[4], Ok(Some(Vec::new())));
    assert_eq!(results[5], Ok(Some(Vec::new())));
    assert_eq!(results[6], Ok(None));
    assert_eq!(results[7], Ok(Some(Vec::new())));
    match &results[8] {
        Err(exc) => assert_crypto_error_3tuple(
            exc,
            "error",
            "Padding 'none' but unfilled last block",
        ),
        other => panic!("expected error, got {other:?}"),
    }
}

#[test]
fn streaming_cipher_false_shorthand_and_invalid_updates() {
    let key32_b = key_bytes(32);
    let iv16_b = iv_bytes();
    let sample = b"hello ofb stream!";
    let case = CryptoCipherStreamCase {
        ops: vec![
            CryptoCipherStreamOp::Init { cipher: b"aes_256_ofb".to_vec(), key: binary(&key32_b), iv: binary(&iv16_b), options: atom("false") },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(b"") },
            CryptoCipherStreamOp::Update { slot: 0, data: int(1) },
            CryptoCipherStreamOp::Update { slot: 0, data: CompareTerm::List(vec![int(1)], Box::new(atom("tail"))) },
            CryptoCipherStreamOp::Update { slot: 0, data: binary(sample) },
            CryptoCipherStreamOp::Final { slot: 0 },
        ],
    };
    let results = run(&case);
    assert_eq!(results[0], Ok(None));
    assert_eq!(results[1], Ok(Some(Vec::new())));
    match &results[2] {
        Err(exc) => assert_crypto_error_3tuple(exc, "badarg", "expected binary"),
        other => panic!("expected badarg, got {other:?}"),
    }
    match &results[3] {
        Err(exc) => assert_crypto_error_3tuple(exc, "badarg", "expected binary"),
        other => panic!("expected badarg, got {other:?}"),
    }
    assert_eq!(results[4], Ok(Some(oracle_ofb(&key32_b, iv16_b, sample))));
    assert_eq!(results[5], Ok(Some(Vec::new())));
}

#[test]
fn crypto_cipher_stream_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=16 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(5, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "crypto_cipher_stream leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
