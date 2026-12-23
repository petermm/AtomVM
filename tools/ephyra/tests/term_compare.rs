//! Properties for `term_compare` in `src/libAtomVM/term.c`.
//!
//! Terms are built from the same byte descriptor format used by the external
//! term shim, backed by a real `GlobalContext` so atoms are compared through
//! the atom table. The expected result comes from an independent ordering
//! model in `atomvm_ephyra`.

use atomvm_ephyra::{
    compare_term_values, encode_compare_desc, ffi, parse_compare_desc, term_compare_cases,
    CompareTerm, TermCompareCase,
};
use std::cmp::Ordering;
use std::ffi::c_void;

const TERM_EQUALS: i32 = 1;
const TERM_LESS_THAN: i32 = 2;
const TERM_GREATER_THAN: i32 = 4;

struct Global(*mut c_void);

impl Global {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null(), "globalcontext_new failed");
        Self(ptr)
    }
}

impl Drop for Global {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_global_destroy(self.0) };
    }
}

fn compare(global: &Global, a: &[u8], b: &[u8], exact: bool) -> i32 {
    let mut result = 0;
    let ok = unsafe {
        ffi::avm_shim_term_compare_desc(
            global.0,
            a.as_ptr(),
            a.len(),
            b.as_ptr(),
            b.len(),
            exact,
            &mut result,
        )
    };
    assert!(ok, "compare shim failed for a={a:?} b={b:?}");
    assert!(
        matches!(result, TERM_EQUALS | TERM_LESS_THAN | TERM_GREATER_THAN),
        "unexpected result {result}"
    );
    result
}

fn expected(ordering: Ordering) -> i32 {
    match ordering {
        Ordering::Less => TERM_LESS_THAN,
        Ordering::Equal => TERM_EQUALS,
        Ordering::Greater => TERM_GREATER_THAN,
    }
}

#[ephyra::test(gen = term_compare_cases())]
fn term_compare_matches_model(case: TermCompareCase) {
    let a = parse_compare_desc(&case.a).expect("generated a descriptor must parse");
    let b = parse_compare_desc(&case.b).expect("generated b descriptor must parse");
    let global = Global::new();

    for exact in [false, true] {
        let actual = compare(&global, &case.a, &case.b, exact);
        let reference = expected(compare_term_values(&a, &b, exact));
        assert_eq!(
            actual, reference,
            "a={a:?} b={b:?} exact={exact} a_desc={:?} b_desc={:?}",
            case.a, case.b
        );

        let reversed = compare(&global, &case.b, &case.a, exact);
        let reference_reversed = expected(compare_term_values(&b, &a, exact));
        assert_eq!(
            reversed, reference_reversed,
            "reversed a={a:?} b={b:?} exact={exact}"
        );

        assert_eq!(
            compare(&global, &case.a, &case.a, exact),
            TERM_EQUALS,
            "self comparison a={a:?} exact={exact}"
        );
        assert_eq!(
            compare(&global, &case.b, &case.b, exact),
            TERM_EQUALS,
            "self comparison b={b:?} exact={exact}"
        );
    }
}

#[test]
fn term_compare_known_orderings() {
    let global = Global::new();
    let cmp = |a: &CompareTerm, b: &CompareTerm, exact: bool| {
        compare(
            &global,
            &encode_compare_desc(a),
            &encode_compare_desc(b),
            exact,
        )
    };

    // Numbers compare by value unless exact comparison is requested.
    let one = CompareTerm::Int(1);
    let one_float = CompareTerm::Float(1.0f64.to_bits());
    assert_eq!(cmp(&one, &one_float, false), TERM_EQUALS);
    assert_eq!(cmp(&one, &one_float, true), TERM_LESS_THAN);
    assert_eq!(cmp(&one_float, &one, true), TERM_GREATER_THAN);

    // Integers are not rounded to compare them with floats.
    let limit_float = CompareTerm::Float(((1i64 << 53) as f64).to_bits());
    for (offset, expected) in [
        (-1, TERM_LESS_THAN),
        (0, TERM_EQUALS),
        (1, TERM_GREATER_THAN),
    ] {
        let int = CompareTerm::Int((1i64 << 53) + offset);
        assert_eq!(cmp(&int, &limit_float, false), expected);
    }

    // Only exact comparisons, such as those of map keys, distinguish zeros.
    let zero = CompareTerm::Float(0.0f64.to_bits());
    let minus_zero = CompareTerm::Float((-0.0f64).to_bits());
    let map = |key: &CompareTerm| CompareTerm::Map(vec![(key.clone(), one.clone())]);
    assert_eq!(cmp(&minus_zero, &zero, false), TERM_EQUALS);
    assert_eq!(cmp(&minus_zero, &zero, true), TERM_LESS_THAN);
    assert_eq!(cmp(&map(&minus_zero), &map(&zero), false), TERM_LESS_THAN);

    assert_eq!(cmp(&CompareTerm::Int(-1), &one, false), TERM_LESS_THAN);
    assert_eq!(
        cmp(
            &CompareTerm::Int(i64::MAX),
            &CompareTerm::Int(i64::MIN),
            false
        ),
        TERM_GREATER_THAN
    );

    // Type order: numbers < atoms < refs < ports < pids < tuples < maps <
    // nil < lists < bitstrings.
    let atom_a = CompareTerm::Atom(b"a".to_vec());
    let atom_aa = CompareTerm::Atom(b"aa".to_vec());
    assert_eq!(cmp(&one, &atom_a, false), TERM_LESS_THAN);
    assert_eq!(cmp(&atom_a, &atom_aa, false), TERM_LESS_THAN);
    assert_eq!(cmp(&atom_aa, &CompareTerm::Ref(0), false), TERM_LESS_THAN);
    // Reference words are little-endian: the low 32 bits dominate.
    assert_eq!(
        cmp(
            &CompareTerm::Ref(0x0000_0001_0000_0000),
            &CompareTerm::Ref(0x0000_0000_FFFF_FFFF),
            false
        ),
        TERM_LESS_THAN
    );
    assert_eq!(
        cmp(&CompareTerm::Ref(u64::MAX), &CompareTerm::Port(0), false),
        TERM_LESS_THAN
    );
    assert_eq!(
        cmp(&CompareTerm::Port(7), &CompareTerm::Pid(0), false),
        TERM_LESS_THAN
    );
    assert_eq!(
        cmp(&CompareTerm::Pid(0), &CompareTerm::Tuple(vec![]), false),
        TERM_LESS_THAN
    );
    assert_eq!(
        cmp(
            &CompareTerm::Tuple(vec![one.clone()]),
            &CompareTerm::Map(vec![]),
            false
        ),
        TERM_LESS_THAN
    );
    assert_eq!(
        cmp(&CompareTerm::Map(vec![]), &CompareTerm::Nil, false),
        TERM_LESS_THAN
    );

    // A nil tail sorts below any continuation, so [1] < [1, 2].
    let list_one = CompareTerm::List(vec![one.clone()], Box::new(CompareTerm::Nil));
    let list_one_two = CompareTerm::List(
        vec![one.clone(), CompareTerm::Int(2)],
        Box::new(CompareTerm::Nil),
    );
    assert_eq!(cmp(&CompareTerm::Nil, &list_one, false), TERM_LESS_THAN);
    assert_eq!(cmp(&list_one, &list_one_two, false), TERM_LESS_THAN);
    assert_eq!(
        cmp(&list_one_two, &CompareTerm::Binary(vec![]), false),
        TERM_LESS_THAN
    );

    // Improper tails are compared against nil by term order, so a numeric tail
    // (numbers < nil) sorts below the proper prefix, matching BEAM.
    let improper_two = CompareTerm::List(vec![one.clone()], Box::new(CompareTerm::Int(2)));
    assert_eq!(cmp(&improper_two, &list_one_two, false), TERM_LESS_THAN);
    assert_eq!(cmp(&list_one_two, &improper_two, false), TERM_GREATER_THAN);
    assert_eq!(
        cmp(
            &CompareTerm::List(vec![one.clone()], Box::new(CompareTerm::Nil)),
            &improper_two,
            false
        ),
        TERM_GREATER_THAN
    );

    // Binaries and bitstrings compare by their bit string.
    let bin_a = CompareTerm::Binary(vec![0xAA]);
    let bin_b = CompareTerm::Binary(vec![0xAB]);
    assert_eq!(cmp(&bin_a, &bin_b, false), TERM_LESS_THAN);
    let bits_a = CompareTerm::Bitstring {
        bytes: vec![0b1010_0000],
        bits: 4,
    };
    let bits_b = CompareTerm::Bitstring {
        bytes: vec![0b1011_0000],
        bits: 4,
    };
    assert_eq!(cmp(&bits_a, &bits_b, false), TERM_LESS_THAN);
    assert_eq!(cmp(&bits_a, &bin_a, false), TERM_LESS_THAN);

    // All the keys of maps are compared before any value, also in keys.
    let atom = |name: &str| CompareTerm::Atom(name.as_bytes().to_vec());
    let pair = |value: i64, key: &str| {
        CompareTerm::Map(vec![
            (atom("a"), CompareTerm::Int(value)),
            (atom(key), CompareTerm::Int(0)),
        ])
    };
    let (less, greater) = (pair(9, "b"), pair(1, "c"));
    for exact in [false, true] {
        assert_eq!(cmp(&less, &greater, exact), TERM_LESS_THAN);
        assert_eq!(cmp(&greater, &less, exact), TERM_GREATER_THAN);
        assert_eq!(cmp(&map(&less), &map(&greater), exact), TERM_LESS_THAN);
    }
    assert_eq!(cmp(&pair(1, "b"), &pair(9, "b"), false), TERM_LESS_THAN);

    // Map keys always use exact comparison, including int/float keys.
    let map_int = CompareTerm::Map(vec![(one.clone(), CompareTerm::Nil)]);
    let map_float = CompareTerm::Map(vec![(one_float.clone(), CompareTerm::Nil)]);
    assert_eq!(cmp(&map_int, &map_float, false), TERM_LESS_THAN);
    assert_eq!(cmp(&map_float, &map_int, false), TERM_GREATER_THAN);
}
