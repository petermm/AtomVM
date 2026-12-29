//! Properties for `zlib:compress/1` in `src/libAtomVM/nifs.c`, driven
//! through the registered NIF under a real process context.
//!
//! The shim inflates the compressed output again with libz, so the test
//! checks the round trip (inflated == flattened iodata), the zlib header
//! and Adler-32 trailer, and — for fixed deterministic inputs — the exact
//! compressed bytes produced by the system zlib (matching Python's
//! `zlib.compress` at the default level).

use atomvm_ephyra::{
    assert_crypto_error_atom, encode_zlib_ops, ffi, parse_compare_desc_prefix, zlib_cases,
    CompareTerm, CryptoException, ZlibCase,
};

#[derive(Debug, PartialEq)]
enum ZlibResult {
    Compressed(Vec<u8>, Vec<u8>),
    Raise(CryptoException),
}

fn run_ops(case: &ZlibCase) -> Vec<ZlibResult> {
    let ops = encode_zlib_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_zlib_compress_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "zlib shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.datas.len());
    for _data in &case.datas {
        let status = out[pos];
        pos += 1;
        let result = match status {
            1 => {
                let clen = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let compressed = out[pos..pos + clen].to_vec();
                pos += clen;
                let ilen = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let inflated = out[pos..pos + ilen].to_vec();
                pos += ilen;
                ZlibResult::Compressed(compressed, inflated)
            }
            0 => {
                let (class, c1) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception class must parse");
                pos += c1;
                let (reason, c2) =
                    parse_compare_desc_prefix(&out[pos..]).expect("exception reason must parse");
                pos += c2;
                ZlibResult::Raise(CryptoException { class, reason })
            }
            other => panic!("unexpected zlib status byte {other}"),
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

fn adler32(data: &[u8]) -> u32 {
    let mut a: u32 = 1;
    let mut b: u32 = 0;
    for &byte in data {
        a = (a + byte as u32) % 65521;
        b = (b + a) % 65521;
    }
    (b << 16) | a
}

#[ephyra::test(gen = zlib_cases())]
fn zlib_compress_matches_model(case: ZlibCase) {
    let results = run_ops(&case);
    for (data, actual) in case.datas.iter().zip(results.iter()) {
        match flatten(data) {
            Some(bytes) => match actual {
                ZlibResult::Compressed(compressed, inflated) => {
                    assert_eq!(inflated, &bytes, "round trip for data={data:?}");
                    // zlib header: CMF 0x78 with a valid FCHECK.
                    assert_eq!(
                        compressed[0], 0x78,
                        "data={data:?} compressed={compressed:?}"
                    );
                    let header = u16::from_be_bytes([compressed[0], compressed[1]]);
                    assert_eq!(header % 31, 0, "zlib header check bits");
                    let trailer =
                        u32::from_be_bytes(compressed[compressed.len() - 4..].try_into().unwrap());
                    assert_eq!(trailer, adler32(&bytes), "adler for data={data:?}");
                }
                other => panic!("expected compressed output, got {other:?} data={data:?}"),
            },
            None => match actual {
                ZlibResult::Raise(exc) => assert_crypto_error_atom(exc, "badarg"),
                other => panic!("expected badarg raise, got {other:?} data={data:?}"),
            },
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
fn zlib_known_vectors() {
    // Python zlib.compress (default level) reference outputs.
    let vectors: &[(Vec<u8>, &str)] = &[
        (Vec::new(), "789c030000000001"),
        (b"hello".to_vec(), "789ccb48cdc9c90700062c0215"),
        (vec![b'a'; 100], "789c4b4ca43d00007a4725e5"),
    ];
    for (data, expected_hex) in vectors {
        let case = ZlibCase {
            datas: vec![CompareTerm::Binary(data.clone())],
        };
        assert_eq!(
            run_ops(&case)[0],
            ZlibResult::Compressed(hex_bytes(expected_hex), data.clone()),
            "data len={}",
            data.len()
        );
    }
    // Iolist inputs compress their flattening.
    let iolist = CompareTerm::List(
        vec![
            CompareTerm::Int(104),
            CompareTerm::Binary(b"ell".to_vec()),
            CompareTerm::List(vec![CompareTerm::Int(111)], Box::new(CompareTerm::Nil)),
        ],
        Box::new(CompareTerm::Nil),
    );
    let case = ZlibCase {
        datas: vec![iolist],
    };
    assert_eq!(
        run_ops(&case)[0],
        ZlibResult::Compressed(hex_bytes("789ccb48cdc9c90700062c0215"), b"hello".to_vec())
    );
}

#[test]
fn zlib_compress_oom_sweep() {
    let mut saw_oom = false;
    let mut saw_ok = false;
    for fail_at in 1..=12 {
        let mut oom = false;
        let mut ok_res = false;
        let mut leaked = false;
        assert!(unsafe {
            ffi::avm_shim_crypto_oom_sweep_run(8, fail_at, &mut oom, &mut ok_res, &mut leaked)
        });
        assert!(!leaked, "zlib_compress leaked at fail_at={fail_at}");
        saw_oom |= oom;
        saw_ok |= ok_res;
    }
    assert!(saw_oom && saw_ok, "saw_oom={saw_oom} saw_ok={saw_ok}");
}
