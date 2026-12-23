//! Properties for the process dictionary in `src/libAtomVM/dictionary.c`.
//!
//! A generated operation sequence is encoded as descriptors and executed by
//! the shim against a real dictionary and `GlobalContext`. Dictionary keys
//! compare with exact term comparison, so the model is a vector of
//! key/value pairs searched with the exact ordering model: `1` and `1.0`, or
//! `-0.0` and `0.0`, are different keys, while a binary/bitstring with the same
//! bits is the same key. The shim reports, per operation, whether the key
//! was present and the previous value; the undefined atom is a storable
//! value and must not be confused with absence.

use atomvm_ephyra::{
    compare_term_values, dict_cases, encode_dict_ops, ffi, parse_compare_desc_prefix, CompareTerm,
    DictCase, DictOp,
};
use std::cmp::Ordering;

fn run_ops(case: &DictCase) -> Vec<Option<CompareTerm>> {
    let ops = encode_dict_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_dictionary_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "dictionary shim failed for case={case:?}");
    out.truncate(out_len);

    let mut results = Vec::with_capacity(case.ops.len());
    let mut pos = 0usize;
    while pos < out.len() {
        match out[pos] {
            0 => {
                results.push(None);
                pos += 1;
            }
            1 => {
                let (value, consumed) =
                    parse_compare_desc_prefix(&out[pos + 1..]).expect("old value must parse");
                results.push(Some(value));
                pos += 1 + consumed;
            }
            other => panic!("unexpected status byte {other}"),
        }
    }
    assert_eq!(results.len(), case.ops.len(), "case={case:?}");
    results
}

fn find<'a>(model: &'a [(CompareTerm, CompareTerm)], key: &CompareTerm) -> Option<&'a CompareTerm> {
    model
        .iter()
        .find(|(k, _)| compare_term_values(k, key, true) == Ordering::Equal)
        .map(|(_, v)| v)
}

#[ephyra::test(gen = dict_cases())]
fn dictionary_matches_model(case: DictCase) {
    let results = run_ops(&case);
    let mut model: Vec<(CompareTerm, CompareTerm)> = Vec::new();

    for (op, old) in case.ops.iter().zip(results.iter()) {
        match op {
            DictOp::Put { key, value } => {
                let expected = find(&model, key).cloned();
                assert_old(old, &expected, &case);
                match model
                    .iter_mut()
                    .find(|(k, _)| compare_term_values(k, key, true) == Ordering::Equal)
                {
                    Some((_, v)) => *v = value.clone(),
                    None => model.push((key.clone(), value.clone())),
                }
            }
            DictOp::Get { key } => {
                let expected = find(&model, key).cloned();
                assert_old(old, &expected, &case);
            }
            DictOp::Erase { key } => {
                let expected = find(&model, key).cloned();
                assert_old(old, &expected, &case);
                model.retain(|(k, _)| compare_term_values(k, key, true) != Ordering::Equal);
            }
        }
    }
}

fn assert_old(actual: &Option<CompareTerm>, expected: &Option<CompareTerm>, case: &DictCase) {
    match (actual, expected) {
        (None, None) => {}
        (Some(actual), Some(expected)) => {
            assert_eq!(
                compare_term_values(actual, expected, true),
                Ordering::Equal,
                "actual={actual:?} expected={expected:?} case={case:?}"
            );
        }
        _ => panic!("presence mismatch: actual={actual:?} expected={expected:?} case={case:?}"),
    }
}

fn run_single(ops: Vec<DictOp>) -> Vec<Option<CompareTerm>> {
    run_ops(&DictCase { ops })
}

#[test]
fn dictionary_exact_key_semantics() {
    let int_one = CompareTerm::Int(1);
    let float_one = CompareTerm::Float(1.0f64.to_bits());
    let results = run_single(vec![
        DictOp::Put {
            key: int_one.clone(),
            value: CompareTerm::Atom(b"int".to_vec()),
        },
        DictOp::Put {
            key: float_one.clone(),
            value: CompareTerm::Atom(b"float".to_vec()),
        },
        DictOp::Get {
            key: int_one.clone(),
        },
        DictOp::Get { key: float_one },
    ]);
    assert_eq!(results[0], None);
    assert_eq!(results[1], None, "1.0 is a different exact key than 1");
    assert_eq!(results[2], Some(CompareTerm::Atom(b"int".to_vec())));
    assert_eq!(results[3], Some(CompareTerm::Atom(b"float".to_vec())));
}

#[test]
fn dictionary_signed_zero_keys_differ() {
    let plus_zero = CompareTerm::Float(0.0f64.to_bits());
    let minus_zero = CompareTerm::Float((-0.0f64).to_bits());
    let results = run_single(vec![
        DictOp::Put {
            key: plus_zero.clone(),
            value: CompareTerm::Int(1),
        },
        DictOp::Get { key: minus_zero },
        DictOp::Erase { key: plus_zero },
        DictOp::Get {
            key: CompareTerm::Float(0.0f64.to_bits()),
        },
    ]);
    assert_eq!(results[0], None);
    assert_eq!(results[1], None, "-0.0 is a different exact key than 0.0");
    assert_eq!(results[2], Some(CompareTerm::Int(1)));
    assert_eq!(results[3], None);
}

#[test]
fn dictionary_undefined_value_is_present() {
    let key = CompareTerm::Atom(b"k".to_vec());
    let undefined = CompareTerm::Atom(b"undefined".to_vec());
    let results = run_single(vec![
        DictOp::Get { key: key.clone() },
        DictOp::Put {
            key: key.clone(),
            value: undefined.clone(),
        },
        DictOp::Get { key: key.clone() },
        DictOp::Put {
            key: key.clone(),
            value: CompareTerm::Int(7),
        },
        DictOp::Erase { key: key.clone() },
        DictOp::Erase { key },
    ]);
    assert_eq!(results[0], None);
    assert_eq!(results[1], None);
    assert_eq!(
        results[2],
        Some(undefined),
        "stored undefined must read back present"
    );
    assert_eq!(results[3], Some(CompareTerm::Atom(b"undefined".to_vec())));
    assert_eq!(results[4], Some(CompareTerm::Int(7)));
    assert_eq!(results[5], None);
}

#[test]
fn dictionary_structural_keys() {
    let list = CompareTerm::List(
        vec![CompareTerm::Int(1), CompareTerm::Int(2)],
        Box::new(CompareTerm::Nil),
    );
    let improper = CompareTerm::List(
        vec![CompareTerm::Int(1), CompareTerm::Int(2)],
        Box::new(CompareTerm::Int(3)),
    );
    let results = run_single(vec![
        DictOp::Put {
            key: list.clone(),
            value: CompareTerm::Atom(b"proper".to_vec()),
        },
        DictOp::Get {
            key: improper.clone(),
        },
        DictOp::Put {
            key: improper,
            value: CompareTerm::Atom(b"improper".to_vec()),
        },
        DictOp::Get { key: list },
    ]);
    assert_eq!(results[0], None);
    assert_eq!(results[1], None, "[1,2] and [1,2|3] are different keys");
    assert_eq!(results[2], None);
    assert_eq!(results[3], Some(CompareTerm::Atom(b"proper".to_vec())));
}
