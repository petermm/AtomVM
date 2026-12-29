//! Properties for `memory_copy_term_tree` and `memory_estimate_usage` in
//! `src/libAtomVM/memory.c`.
//!
//! The shim builds a term from a descriptor on one heap, serializes it back,
//! estimates its usage, deep-copies it to a second heap, scribbles over the
//! source storage, and serializes the copy. The copy must serialize exactly
//! like the model term (proving independence from the source), and the
//! estimate must match a word-accounting model of AtomVM's term layout.

use atomvm_ephyra::{
    compare_term_values, encode_compare_desc, ffi, generated_terms, parse_compare_desc_prefix,
    CompareTerm,
};
use std::cmp::Ordering;

fn run_memory(term: &CompareTerm) -> (CompareTerm, u64, CompareTerm) {
    let desc = encode_compare_desc(term);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_memory_copy_run(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "memory copy shim failed for term={term:?}");
    out.truncate(out_len);

    let (original, consumed) = parse_compare_desc_prefix(&out).expect("original must parse");
    let estimate = u64::from_le_bytes(out[consumed..consumed + 8].try_into().unwrap());
    let (copied, consumed2) =
        parse_compare_desc_prefix(&out[consumed + 8..]).expect("copy must parse");
    assert_eq!(consumed + 8 + consumed2, out.len(), "trailing bytes");
    (original, estimate, copied)
}

fn binary_estimate(len: usize) -> u64 {
    let term_bytes = std::mem::size_of::<usize>();
    let refc_min = if term_bytes == 8 { 64 } else { 32 };
    if len >= refc_min {
        // Refc binary: six boxed words in the heap plus malloc'd data.
        6
    } else {
        // Heap binary: header plus ceil(len/term_bytes) + 1 data words.
        ((len + term_bytes - 1) / term_bytes + 2) as u64
    }
}

fn estimate_model(term: &CompareTerm) -> u64 {
    match term {
        CompareTerm::Nil | CompareTerm::Atom(_) | CompareTerm::Pid(_) | CompareTerm::Port(_) => 0,
        CompareTerm::Int(value) => {
            // Immediate range is the full i64 range shifted right by 4;
            // outside it the value is a one-word boxed integer (header+word).
            if (-(1i64 << 59)..(1i64 << 59)).contains(value) {
                0
            } else {
                2
            }
        }
        CompareTerm::BigInt { digits, .. } => {
            atomvm_ephyra::compare_bigint_heap_words(digits.len(), std::mem::size_of::<usize>())
        }
        CompareTerm::Float(_) => 2,
        CompareTerm::Ref(_) => 2,
        CompareTerm::Fun(_) => 4,
        CompareTerm::DistHandle => 4,
        CompareTerm::ExternalPid => {
            if std::mem::size_of::<usize>() == 8 {
                3
            } else {
                5
            }
        }
        CompareTerm::ExternalRef => {
            if std::mem::size_of::<usize>() == 8 {
                4
            } else {
                6
            }
        }
        CompareTerm::Binary(bytes) => binary_estimate(bytes.len()),
        CompareTerm::Bitstring { bytes, .. } => {
            // Sub-binary (header, length, packed offset, ref: 4 words) plus
            // the parent heap binary built from all the bytes.
            4 + binary_estimate(bytes.len())
        }
        CompareTerm::Tuple(items) => {
            // Header word plus one word per element (the empty tuple is a
            // boxed arity-0 tuple and counts its header word).
            items.len() as u64 + 1 + items.iter().map(estimate_model).sum::<u64>()
        }
        CompareTerm::List(heads, tail) => {
            2 * heads.len() as u64
                + heads.iter().map(estimate_model).sum::<u64>()
                + estimate_model(tail)
        }
        CompareTerm::Map(entries) => {
            3 + 2 * entries.len() as u64
                + entries
                    .iter()
                    .map(|(k, v)| estimate_model(k) + estimate_model(v))
                    .sum::<u64>()
        }
    }
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

#[ephyra::test(gen = generated_terms())]
fn memory_copy_and_estimate_match_model(term: CompareTerm) {
    let (original, estimate, copied) = run_memory(&term);
    assert!(exact_equal(&original, &term), "original term={term:?}");
    assert!(exact_equal(&copied, &term), "copied term={term:?}");
    assert_eq!(estimate, estimate_model(&term), "term={term:?}");
}

#[test]
fn function_reference_estimate_and_copy() {
    let arity = 3;
    let term = CompareTerm::Fun(arity);
    let (original, estimate, copied) = run_memory(&term);
    assert_eq!(estimate, 4);
    assert_eq!(original, copied);
    assert_eq!(
        original,
        CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_fun".to_vec()),
            CompareTerm::Atom(b"erlang".to_vec()),
            CompareTerm::Atom(b"self".to_vec()),
            CompareTerm::Int(i64::from(arity)),
        ])
    );
}

#[test]
fn memory_estimate_known_terms() {
    let cases: &[(CompareTerm, u64)] = &[
        (CompareTerm::Nil, 0),
        (CompareTerm::Atom(b"hello".to_vec()), 0),
        (CompareTerm::Int(0), 0),
        (CompareTerm::Int((1i64 << 59) - 1), 0),
        (CompareTerm::Int(1i64 << 59), 2),
        (CompareTerm::Int(i64::MIN), 2),
        (CompareTerm::Int(i64::MAX), 2),
        (CompareTerm::Float(1.5f64.to_bits()), 2),
        (CompareTerm::Ref(7), 2),
        (CompareTerm::Pid(3), 0),
        (CompareTerm::Port(4), 0),
        (CompareTerm::Tuple(vec![]), 1),
        (
            CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)]),
            3,
        ),
        (
            CompareTerm::List(vec![CompareTerm::Int(1)], Box::new(CompareTerm::Nil)),
            2,
        ),
        (CompareTerm::Binary(vec![]), binary_estimate(0)),
        (CompareTerm::Binary(vec![0u8; 8]), binary_estimate(8)),
        (CompareTerm::Binary(vec![0u8; 64]), 6),
        (CompareTerm::Binary(vec![0u8; 1024]), 6),
        (
            CompareTerm::Bitstring {
                bytes: vec![0u8; 64],
                bits: 64 * 8 - 3,
            },
            10,
        ),
        (
            CompareTerm::Map(vec![(
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Int(1),
            )]),
            5,
        ),
    ];
    for (term, expected) in cases {
        let (_, estimate, copied) = run_memory(term);
        assert_eq!(estimate, *expected, "term={term:?}");
        assert!(exact_equal(&copied, term), "term={term:?}");
    }
}

#[test]
fn nif_env_heap_ensure_free_failure_paths() {
    assert!(unsafe { ffi::avm_shim_memory_env_ensure_free_run() });
}

#[ephyra::test(gen = generated_terms())]
fn memory_copy_to_storage_exact_size_matches_model(term: CompareTerm) {
    let desc = encode_compare_desc(&term);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_memory_copy_to_storage_run(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "copy_to_storage failed for term={term:?}");
    out.truncate(out_len);
    let est = u64::from_le_bytes(out[0..8].try_into().unwrap());
    let used = u64::from_le_bytes(out[8..16].try_into().unwrap());
    let (copied, consumed) = parse_compare_desc_prefix(&out[16..]).expect("copied term");
    let refc_after =
        u64::from_le_bytes(out[16 + consumed..16 + consumed + 8].try_into().unwrap());
    assert_eq!(16 + consumed + 8, out.len());
    assert_eq!(est, estimate_model(&term), "term={term:?}");
    assert!(used <= est, "used={used} > est={est} term={term:?}");
    assert!(exact_equal(&copied, &term), "copied={copied:?} term={term:?}");
    assert_eq!(refc_after, 0, "refc leaked after sweep for term={term:?}");
}

#[test]
fn memory_fragments_mso_sweep_and_overflow_guard() {
    assert!(unsafe { ffi::avm_shim_memory_fragments_and_overflow_run() });
}
