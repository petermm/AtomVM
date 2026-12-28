//! Properties for the streaming cipher API (`crypto:crypto_init/4`,
//! `crypto:crypto_update/2`, `crypto:crypto_final/1`) in
//! `src/libAtomVM/otp_crypto.c`.

use atomvm_ephyra::{encode_compare_desc, ffi, parse_compare_desc_prefix, CompareTerm};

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
enum Kind {
    Init,
    Update,
    Final,
    UpdateBad,
    FinalBad,
}

fn push_atom(out: &mut Vec<u8>, name: &str) {
    let bytes = name.as_bytes();
    out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
    out.extend_from_slice(bytes);
}

fn push_init(
    ops: &mut Vec<u8>,
    kinds: &mut Vec<Kind>,
    cipher: &str,
    key: CompareTerm,
    iv: CompareTerm,
    opts: CompareTerm,
) {
    ops.push(0);
    kinds.push(Kind::Init);
    push_atom(ops, cipher);
    ops.extend_from_slice(&encode_compare_desc(&key));
    ops.extend_from_slice(&encode_compare_desc(&iv));
    ops.extend_from_slice(&encode_compare_desc(&opts));
}

fn push_update(
    ops: &mut Vec<u8>,
    kinds: &mut Vec<Kind>,
    slot: u8,
    data: CompareTerm,
) {
    ops.push(1);
    kinds.push(Kind::Update);
    ops.push(slot);
    ops.extend_from_slice(&encode_compare_desc(&data));
}

fn push_final(ops: &mut Vec<u8>, kinds: &mut Vec<Kind>, slot: u8) {
    ops.push(2);
    kinds.push(Kind::Final);
    ops.push(slot);
}

fn push_update_bad(ops: &mut Vec<u8>, kinds: &mut Vec<Kind>, data: CompareTerm) {
    ops.push(3);
    kinds.push(Kind::UpdateBad);
    ops.extend_from_slice(&encode_compare_desc(&data));
}

fn push_final_bad(ops: &mut Vec<u8>, kinds: &mut Vec<Kind>) {
    ops.push(4);
    kinds.push(Kind::FinalBad);
}

fn run(ops: &[u8], kinds: &[Kind]) -> Vec<Result<Option<Vec<u8>>, CompareTerm>> {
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
    assert!(ok, "cipher stream shim failed");
    let bytes = &out[..out_len];
    let mut pos = 0usize;
    let mut results = Vec::with_capacity(kinds.len());
    for kind in kinds {
        let status = bytes[pos];
        pos += 1;
        match kind {
            Kind::Init => {
                if status == 1 {
                    results.push(Ok(None));
                } else {
                    let (term, used) =
                        parse_compare_desc_prefix(&bytes[pos..]).expect("exception descriptor");
                    pos += used;
                    results.push(Err(term));
                }
            }
            Kind::Update | Kind::Final | Kind::UpdateBad | Kind::FinalBad => {
                if status == 1 {
                    let len = u64::from_le_bytes(bytes[pos..pos + 8].try_into().unwrap()) as usize;
                    pos += 8;
                    results.push(Ok(Some(bytes[pos..pos + len].to_vec())));
                    pos += len;
                } else {
                    let (term, used) =
                        parse_compare_desc_prefix(&bytes[pos..]).expect("exception descriptor");
                    pos += used;
                    results.push(Err(term));
                }
            }
        }
    }
    assert_eq!(pos, bytes.len(), "trailing bytes in output");
    results
}

fn term_bytes(term: &CompareTerm) -> Option<Vec<u8>> {
    match term {
        CompareTerm::Binary(bytes) => Some(bytes.clone()),
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => {
            let mut out = Vec::new();
            for head in heads {
                match head {
                    CompareTerm::Int(value) if (0..=255).contains(value) => out.push(*value as u8),
                    _ => return None,
                }
            }
            out.extend(term_bytes(tail)?);
            Some(out)
        }
        _ => None,
    }
}

fn message(term: &CompareTerm) -> Option<String> {
    match term {
        CompareTerm::Tuple(items) if items.len() == 3 => {
            String::from_utf8(term_bytes(&items[2])?).ok()
        }
        _ => None,
    }
}

fn assert_error_message(result: &Result<Option<Vec<u8>>, CompareTerm>, expected: &str) {
    match result {
        Err(term) => {
            assert_eq!(
                message(term).as_deref(),
                Some(expected),
                "unexpected error {term:?}"
            );
        }
        other => panic!("expected error {expected:?}, got {other:?}"),
    }
}

fn key(len: usize) -> CompareTerm {
    binary(&(0..len).map(|i| i as u8).collect::<Vec<_>>())
}

fn iv() -> CompareTerm {
    binary(&(0..16).map(|i| (0xa0 + i) as u8).collect::<Vec<_>>())
}

#[test]
fn streaming_cipher_errors_and_bad_state() {
    let mut ops = Vec::new();
    let mut kinds = Vec::new();
    let key16 = key(16);
    let iv16 = iv();
    // Unknown cipher.
    push_init(&mut ops, &mut kinds, "aes_128_foo", key16.clone(), iv16.clone(), atom("true"));
    // Key not a binary.
    push_init(&mut ops, &mut kinds, "aes_128_cbc", atom("bad"), iv16.clone(), atom("true"));
    // Bad key size.
    push_init(&mut ops, &mut kinds, "aes_256_cbc", key16.clone(), iv16.clone(), atom("true"));
    // Bad IV type.
    push_init(&mut ops, &mut kinds, "aes_128_cbc", key16.clone(), atom("bad"), atom("true"));
    // Bad IV size.
    push_init(&mut ops, &mut kinds, "aes_128_cbc", key16.clone(), binary(b"abcd"), atom("true"));
    // Options not boolean or list.
    push_init(&mut ops, &mut kinds, "aes_128_cbc", key16.clone(), iv16.clone(), int(1));
    // Bad option format.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        options(vec![int(1)]),
    );
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        options(vec![tuple(vec![atom("encrypt")])]),
    );
    // Bad encrypt option value.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        options(vec![prop("encrypt", atom("bad"))]),
    );
    // Bad padding option value.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        options(vec![prop("padding", atom("bad"))]),
    );
    // Unknown option key.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        options(vec![prop("foo", atom("true"))]),
    );
    // Improper option list.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        CompareTerm::List(
            vec![prop("encrypt", atom("true"))],
            Box::new(atom("tail")),
        ),
    );
    // PKCS padding on a non-CBC cipher.
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_ctr",
        key16.clone(),
        iv16.clone(),
        options(vec![prop("padding", atom("pkcs_padding"))]),
    );
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_ecb",
        key16.clone(),
        iv16.clone(),
        options(vec![prop("padding", atom("pkcs_padding"))]),
    );
    // Bad state updates and finals.
    push_update_bad(&mut ops, &mut kinds, binary(b"data"));
    push_final_bad(&mut ops, &mut kinds);
    let results = run(&ops, &kinds);
    assert_error_message(&results[0], "Unknown cipher");
    assert_error_message(&results[1], "Bad key");
    assert_error_message(&results[2], "Bad key size");
    assert_error_message(&results[3], "Bad iv type");
    assert_error_message(&results[4], "Bad iv size");
    assert_error_message(&results[5], "Options are not a boolean or a proper list");
    assert_error_message(&results[6], "Bad option format");
    assert_error_message(&results[7], "Bad option format");
    assert_error_message(&results[8], "Bad encrypt option value");
    assert_error_message(&results[9], "Bad padding option value");
    assert_error_message(&results[10], "Unknown option");
    assert_error_message(&results[11], "Options is not a proper list");
    assert_error_message(&results[12], "PKCS padding is supported only with CBC ciphers");
    assert_error_message(&results[13], "PKCS padding is supported only with CBC ciphers");
    assert_error_message(&results[14], "Bad State");
    assert_error_message(&results[15], "Bad State");
}

#[test]
fn streaming_cipher_roundtrips_and_padding() {
    let key16 = key(16);
    let iv16 = iv();
    let plaintext: Vec<u8> = (0..40).map(|i| (i * 7 + 3) as u8).collect();

    // CBC with PKCS padding, split into several updates.
    let mut ops = Vec::new();
    let mut kinds = Vec::new();
    let cbc_pkcs = options(vec![
        prop("encrypt", atom("true")),
        prop("padding", atom("pkcs_padding")),
    ]);
    push_init(&mut ops, &mut kinds, "aes_128_cbc", key16.clone(), iv16.clone(), cbc_pkcs);
    push_update(&mut ops, &mut kinds, 0, binary(&plaintext[..5]));
    push_update(&mut ops, &mut kinds, 0, binary(&plaintext[5..21]));
    push_update(&mut ops, &mut kinds, 0, list(vec![binary(&plaintext[21..40])]));
    push_final(&mut ops, &mut kinds, 0);
    // Update/final after finalization fail.
    push_update(&mut ops, &mut kinds, 0, binary(b"x"));
    push_final(&mut ops, &mut kinds, 0);
    let results = run(&ops, &kinds);
    assert_eq!(results[0], Ok(None));
    let mut ciphertext = Vec::new();
    for result in &results[1..4] {
        ciphertext.extend(result.as_ref().unwrap().as_ref().unwrap());
    }
    ciphertext.extend(results[4].as_ref().unwrap().as_ref().unwrap());
    assert_eq!(ciphertext.len(), 48); // 40 bytes + 8 bytes padding
    assert_error_message(&results[5], "Bad state: AtomVM does not allow operations after crypto_final");
    assert_error_message(&results[6], "Bad state: AtomVM does not allow calling crypto_final more than once");

    let mut ops = Vec::new();
    let mut kinds = Vec::new();
    let cbc_pkcs_decrypt = options(vec![
        prop("encrypt", atom("false")),
        prop("padding", atom("pkcs_padding")),
    ]);
    push_init(
        &mut ops,
        &mut kinds,
        "aes_128_cbc",
        key16.clone(),
        iv16.clone(),
        cbc_pkcs_decrypt,
    );
    let mid = ciphertext.len() / 2;
    push_update(&mut ops, &mut kinds, 0, binary(&ciphertext[..mid]));
    push_update(&mut ops, &mut kinds, 0, binary(&ciphertext[mid..]));
    push_final(&mut ops, &mut kinds, 0);
    let results = run(&ops, &kinds);
    assert_eq!(results[0], Ok(None));
    let mut decrypted: Vec<u8> = Vec::new();
    for result in &results[1..4] {
        decrypted.extend(result.as_ref().unwrap().as_ref().unwrap());
    }
    assert_eq!(decrypted, plaintext);

    // CBC without padding: a complete block succeeds, a partial block is
    // discarded by default or rejected when padding is explicitly none.
    let mut ops = Vec::new();
    let mut kinds = Vec::new();
    push_init(&mut ops, &mut kinds, "aes_192_cbc", key(24), iv16.clone(), atom("true"));
    push_update(&mut ops, &mut kinds, 0, binary(&plaintext[..16]));
    push_final(&mut ops, &mut kinds, 0);
    push_init(&mut ops, &mut kinds, "aes_192_cbc", key(24), iv16.clone(), atom("true"));
    push_update(&mut ops, &mut kinds, 1, binary(&plaintext[..5]));
    push_final(&mut ops, &mut kinds, 1);
    push_init(
        &mut ops,
        &mut kinds,
        "aes_192_cbc",
        key(24),
        iv16.clone(),
        options(vec![prop("padding", atom("none"))]),
    );
    push_update(&mut ops, &mut kinds, 2, binary(&plaintext[..5]));
    push_final(&mut ops, &mut kinds, 2);
    let results = run(&ops, &kinds);
    assert_eq!(results[0], Ok(None));
    assert_eq!(results[1].as_ref().unwrap().as_ref().unwrap().len(), 16);
    assert_eq!(results[2], Ok(Some(Vec::new())));
    assert_eq!(results[3], Ok(None));
    assert_eq!(results[4].as_ref().unwrap().as_ref().unwrap().len(), 0);
    assert_eq!(results[5], Ok(Some(Vec::new())));
    assert_eq!(results[6], Ok(None));
    assert_eq!(results[7], Ok(Some(Vec::new())));
    match &results[8] {
        Err(term) => {
            match term {
                CompareTerm::Tuple(items) => {
                    assert_eq!(items[0], atom("error"), "term={term:?}");
                }
                other => panic!("unexpected error term {other:?}"),
            }
            assert_eq!(
                message(term).as_deref(),
                Some("Padding 'none' but unfilled last block")
            );
        }
        other => panic!("expected error, got {other:?}"),
    }
}

#[test]
fn streaming_cipher_false_shorthand_and_invalid_updates() {
    let mut ops = Vec::new();
    let mut kinds = Vec::new();
    push_init(
        &mut ops,
        &mut kinds,
        "aes_256_ofb",
        key(32),
        iv(),
        atom("false"),
    );
    // Empty input exercises the zero-size update output buffer branch.
    push_update(&mut ops, &mut kinds, 0, binary(b""));
    push_update(&mut ops, &mut kinds, 0, int(1));
    push_update(
        &mut ops,
        &mut kinds,
        0,
        CompareTerm::List(vec![int(1)], Box::new(atom("tail"))),
    );
    push_final(&mut ops, &mut kinds, 0);
    let results = run(&ops, &kinds);
    assert_eq!(results[0], Ok(None));
    assert_eq!(results[1], Ok(Some(Vec::new())));
    assert_error_message(&results[2], "expected binary");
    assert_error_message(&results[3], "expected binary");
    assert_eq!(results[4], Ok(Some(Vec::new())));
}
