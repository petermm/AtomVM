//! Properties for `term_compare` in `src/libAtomVM/term.c`.
//!
//! Terms are built from the same byte descriptor format used by the external
//! term shim, backed by a real `GlobalContext` so atoms are compared through
//! the atom table. The expected result comes from an independent ordering
//! model in `atomvm_ephyra`.

use atomvm_ephyra::{
    compare_term_values, encode_compare_desc, encode_external_pid_desc, encode_external_port_desc,
    encode_external_ref_desc, encode_process_ref_desc,
    encode_unresolved_fun_desc, ffi, parse_compare_desc, term_compare_cases, CompareTerm,
    TermCompareCase,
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


#[test]
fn term_compare_external_pids_ports_and_references() {
    let global = Global::new();
    let cmp = |a: &[u8], b: &[u8]| compare(&global, a, b, false);

    let local_pid = encode_compare_desc(&CompareTerm::Pid(5));
    let ext_pid = |local_node, pid, serial, creation| {
        encode_external_pid_desc(local_node, pid, serial, creation)
    };
    assert_eq!(cmp(&ext_pid(true, 5, 0, 0), &local_pid), TERM_EQUALS);
    assert_eq!(cmp(&local_pid, &ext_pid(true, 5, 0, 0)), TERM_EQUALS);
    assert_eq!(cmp(&ext_pid(true, 5, 1, 0), &local_pid), TERM_GREATER_THAN);
    assert_eq!(cmp(&local_pid, &ext_pid(true, 5, 1, 0)), TERM_LESS_THAN);
    assert_eq!(cmp(&ext_pid(true, 6, 0, 0), &local_pid), TERM_GREATER_THAN);
    assert_eq!(cmp(&ext_pid(true, 4, 0, 0), &local_pid), TERM_LESS_THAN);
    assert_eq!(cmp(&ext_pid(true, 5, 0, 2), &local_pid), TERM_GREATER_THAN);
    assert_eq!(cmp(&ext_pid(true, 5, 0, 0), &ext_pid(true, 5, 0, 0)), TERM_EQUALS);
    assert_eq!(cmp(&ext_pid(true, 5, 0, 0), &ext_pid(true, 5, 1, 0)), TERM_LESS_THAN);
    assert_eq!(cmp(&ext_pid(false, 5, 0, 0), &local_pid), TERM_LESS_THAN);
    assert_eq!(
        cmp(&ext_pid(true, 5, 0, 0), &ext_pid(false, 5, 0, 0)),
        TERM_GREATER_THAN
    );

    let local_port = encode_compare_desc(&CompareTerm::Port(5));
    let ext_port = |local_node, number, creation| {
        encode_external_port_desc(local_node, number, creation)
    };
    assert_eq!(cmp(&ext_port(true, 5, 0), &local_port), TERM_EQUALS);
    assert_eq!(cmp(&ext_port(true, 6, 0), &local_port), TERM_GREATER_THAN);
    assert_eq!(cmp(&ext_port(true, 5, 2), &local_port), TERM_GREATER_THAN);
    assert_eq!(cmp(&ext_port(false, 5, 0), &local_port), TERM_LESS_THAN);
    assert_eq!(cmp(&ext_port(true, 5, 0), &ext_port(true, 5, 2)), TERM_LESS_THAN);

    let ticks = 0x1122_3344_5566_7788u64;
    let local_ref = encode_compare_desc(&CompareTerm::Ref(ticks));
    let ext_ref = |local_node, creation, words: &[u32]| {
        encode_external_ref_desc(local_node, creation, words)
    };
    let local_words = [(ticks >> 32) as u32, ticks as u32];
    assert_eq!(cmp(&local_ref, &ext_ref(true, 0, &local_words)), TERM_EQUALS);
    let mut changed = local_words;
    changed[1] += 1;
    assert_eq!(cmp(&local_ref, &ext_ref(true, 0, &changed)), TERM_LESS_THAN);
    assert_eq!(cmp(&local_ref, &ext_ref(true, 1, &local_words)), TERM_LESS_THAN);
    assert_eq!(cmp(&local_ref, &ext_ref(true, 0, &[0, 0, 0])), TERM_LESS_THAN);
    assert_eq!(cmp(&local_ref, &ext_ref(false, 0, &local_words)), TERM_GREATER_THAN);
    assert_eq!(cmp(&local_ref, &local_ref), TERM_EQUALS);
    assert_eq!(cmp(&local_ref, &ext_ref(true, 0, &local_words)), TERM_EQUALS);

    let process_ref = encode_process_ref_desc(ticks, 42);
    let same_ticks = encode_process_ref_desc(ticks, 43);
    let other_ticks = encode_process_ref_desc(ticks + 1, 42);
    assert_eq!(cmp(&process_ref, &encode_process_ref_desc(ticks, 42)), TERM_EQUALS);
    assert_eq!(cmp(&process_ref, &same_ticks), TERM_LESS_THAN);
    assert_eq!(cmp(&process_ref, &other_ticks), TERM_LESS_THAN);
    assert_eq!(cmp(&process_ref, &local_ref), TERM_GREATER_THAN);
    let process_words = [(ticks >> 32) as u32, ticks as u32, 42];
    assert_eq!(cmp(&process_ref, &ext_ref(true, 0, &process_words)), TERM_EQUALS);
    assert_eq!(
        cmp(&process_ref, &ext_ref(true, 0, &[local_words[0], local_words[1], 43])),
        TERM_LESS_THAN
    );

    // The same comparisons in the opposite direction use the local image of
    // the second reference, including process references and resource refs.
    assert_eq!(cmp(&ext_ref(true, 0, &local_words), &local_ref), TERM_EQUALS);
    assert_eq!(cmp(&ext_ref(true, 0, &changed), &local_ref), TERM_GREATER_THAN);
    assert_eq!(cmp(&ext_ref(true, 0, &process_words), &process_ref), TERM_EQUALS);
    assert_eq!(
        cmp(
            &ext_ref(true, 0, &[local_words[0], local_words[1], 43]),
            &process_ref
        ),
        TERM_GREATER_THAN
    );
    assert_eq!(
        cmp(
            &ext_ref(true, 0, &[process_words[0], process_words[1], 41]),
            &process_ref
        ),
        TERM_LESS_THAN
    );

    let mut words_a = [0u32; 4];
    let mut words_b = [0u32; 4];
    let mut results = [0i32; 7];
    let ok = unsafe {
        ffi::avm_shim_term_compare_resource_refs(
            global.0,
            words_a.as_mut_ptr(),
            words_b.as_mut_ptr(),
            results.as_mut_ptr(),
        )
    };
    assert!(ok, "resource ref compare shim failed");
    let ord_to_term = |ord: std::cmp::Ordering| match ord {
        std::cmp::Ordering::Less => TERM_LESS_THAN,
        std::cmp::Ordering::Equal => TERM_EQUALS,
        std::cmp::Ordering::Greater => TERM_GREATER_THAN,
    };
    let rev = |w: [u32; 4]| [w[3], w[2], w[1], w[0]];
    let ab = ord_to_term(rev(words_a).cmp(&rev(words_b)));
    let ba = ord_to_term(rev(words_b).cmp(&rev(words_a)));
    assert_eq!(results[0], TERM_EQUALS);
    assert_eq!(results[1], ab, "words_a={words_a:?} words_b={words_b:?}");
    assert_eq!(results[2], ba, "words_a={words_a:?} words_b={words_b:?}");
    assert_eq!(results[3], TERM_GREATER_THAN);
    assert_eq!(results[4], TERM_LESS_THAN);
    assert_eq!(results[5], TERM_EQUALS);
    assert_eq!(results[6], TERM_EQUALS);
}

#[test]
fn term_compare_external_and_local_funs() {
    let global = Global::new();
    let cmp_term = |a: &CompareTerm, b: &CompareTerm| {
        let a = encode_compare_desc(a);
        let b = encode_compare_desc(b);
        compare(&global, &a, &b, false)
    };
    let fun1 = CompareTerm::Fun(1);
    let fun2 = CompareTerm::Fun(2);
    assert_eq!(cmp_term(&fun1, &CompareTerm::Fun(1)), TERM_EQUALS);
    assert_eq!(cmp_term(&fun1, &fun2), TERM_LESS_THAN);
    assert_eq!(cmp_term(&fun2, &fun1), TERM_GREATER_THAN);

    let local = |module: &[u8], index, old_index, old_uniq, free: &[CompareTerm]| {
        encode_unresolved_fun_desc(module, index, 2, old_index, old_uniq, free)
    };
    let cmp_raw = |a: &[u8], b: &[u8]| compare(&global, a, b, false);
    let base = local(b"mod", 5, 7, 9, &[]);
    assert_eq!(cmp_raw(&base, &local(b"mod", 5, 7, 9, &[])), TERM_EQUALS);
    assert_eq!(cmp_raw(&base, &local(b"mod2", 5, 7, 9, &[])), TERM_LESS_THAN);
    assert_eq!(cmp_raw(&base, &local(b"mod", 6, 7, 9, &[])), TERM_LESS_THAN);
    assert_eq!(cmp_raw(&base, &local(b"mod", 5, 8, 9, &[])), TERM_EQUALS);
    assert_eq!(cmp_raw(&base, &local(b"mod", 5, 7, 10, &[])), TERM_LESS_THAN);
    assert_eq!(
        cmp_raw(&base, &local(b"mod", 5, 7, 9, &[CompareTerm::Int(1)])),
        TERM_LESS_THAN
    );
    let one_freeze = local(b"mod", 5, 7, 9, &[CompareTerm::Int(1)]);
    let two_freeze_a = local(b"mod", 5, 7, 9, &[CompareTerm::Int(1), CompareTerm::Int(2)]);
    let two_freeze_b = local(b"mod", 5, 7, 9, &[CompareTerm::Int(1), CompareTerm::Int(3)]);
    assert_eq!(cmp_raw(&two_freeze_a, &two_freeze_b), TERM_LESS_THAN);
    assert_eq!(cmp_raw(&one_freeze, &two_freeze_a), TERM_LESS_THAN);

    let fun1_desc = encode_compare_desc(&fun1);
    assert_eq!(cmp_raw(&fun1_desc, &base), TERM_GREATER_THAN);
    assert_eq!(cmp_raw(&base, &fun1_desc), TERM_LESS_THAN);
}

fn check_compare_oom_sweep(global: &Global, a: &[u8], b: &[u8], exact: bool, expected_ord: i32) {
    let mut base_result = -99;
    let mut leaked = true;
    let mut total_calls = -1i32;
    let ok = unsafe {
        ffi::avm_shim_term_compare_fail(
            global.0,
            a.as_ptr(),
            a.len(),
            b.as_ptr(),
            b.len(),
            exact,
            0,
            &mut base_result,
            &mut leaked,
            &mut total_calls,
        )
    };
    assert!(ok, "baseline compare failed");
    assert!(!leaked, "baseline compare leaked");
    assert_eq!(base_result, expected_ord, "baseline ordering mismatch");
    for fail_at in 1..=total_calls {
        let mut result = -99;
        let mut leaked = true;
        let mut calls = -1i32;
        let ok = unsafe {
            ffi::avm_shim_term_compare_fail(
                global.0,
                a.as_ptr(),
                a.len(),
                b.as_ptr(),
                b.len(),
                exact,
                fail_at,
                &mut result,
                &mut leaked,
                &mut calls,
            )
        };
        assert!(ok, "compare fail_at={fail_at}/{total_calls}");
        assert!(!leaked, "compare leaked at fail_at={fail_at}/{total_calls}");
        assert_eq!(
            result, 0,
            "expected TermCompareMemoryAllocFail at fail_at={fail_at}/{total_calls}, got {result}"
        );
    }
    let mut result = -99;
    let mut leaked = true;
    let mut calls = -1i32;
    let ok = unsafe {
        ffi::avm_shim_term_compare_fail(
            global.0,
            a.as_ptr(),
            a.len(),
            b.as_ptr(),
            b.len(),
            exact,
            total_calls + 1,
            &mut result,
            &mut leaked,
            &mut calls,
        )
    };
    assert!(ok, "compare fail_at={}", total_calls + 1);
    assert!(!leaked, "compare leaked at fail_at={}", total_calls + 1);
    assert_eq!(
        result, expected_ord,
        "expected {expected_ord} at fail_at={}, got {result}",
        total_calls + 1
    );
}

#[test]
fn term_compare_allocation_failure_paths() {
    let global = Global::new();
    let nested_list = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::List(vec![term, CompareTerm::Int(1)], Box::new(CompareTerm::Nil));
        }
        term
    };
    let nested_tuple = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for i in 0..depth {
            term = CompareTerm::Tuple(vec![
                term,
                CompareTerm::Int(i as i64),
                CompareTerm::Int(7),
            ]);
        }
        term
    };
    let nested_map = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::Map(vec![
                (CompareTerm::Int(1), term),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
            ]);
        }
        term
    };
    let mut pairs: Vec<(Vec<u8>, Vec<u8>)> = Vec::new();
    for depth in 1..=12 {
        pairs.push((
            encode_compare_desc(&nested_list(depth, CompareTerm::Int(1))),
            encode_compare_desc(&nested_list(depth, CompareTerm::Int(2))),
        ));
        pairs.push((
            encode_compare_desc(&nested_tuple(depth, CompareTerm::Int(1))),
            encode_compare_desc(&nested_tuple(depth, CompareTerm::Int(2))),
        ));
        pairs.push((
            encode_compare_desc(&nested_map(depth, CompareTerm::Int(1))),
            encode_compare_desc(&nested_map(depth, CompareTerm::Int(2))),
        ));
    }
    for entries in 1..=8i64 {
        let left: Vec<_> = (0..entries)
            .map(|i| (CompareTerm::Int(i + 1), CompareTerm::Int(1)))
            .collect();
        let right: Vec<_> = (0..entries)
            .map(|i| (CompareTerm::Int(i + 1), CompareTerm::Int(2)))
            .collect();
        pairs.push((
            encode_compare_desc(&CompareTerm::Map(left)),
            encode_compare_desc(&CompareTerm::Map(right)),
        ));
    }
    for free in 2..=6 {
        let left: Vec<_> = (0..free).map(|i| CompareTerm::Int(i)).collect();
        let mut right = left.clone();
        if let Some(last) = right.last_mut() {
            *last = CompareTerm::Int(99);
        }
        pairs.push((
            encode_unresolved_fun_desc(b"mod", 1, free as u8, 0, 0, &left),
            encode_unresolved_fun_desc(b"mod", 1, free as u8, 0, 0, &right),
        ));
    }
    let mut arity_pairs: Vec<(Vec<u8>, Vec<u8>, i32)> = Vec::new();
    for arity_l in 0..=3u8 {
        for arity_r in 0..=3u8 {
            if arity_l == arity_r {
                continue;
            }
            let expected = if arity_l < arity_r {
                TERM_LESS_THAN
            } else {
                TERM_GREATER_THAN
            };
            let left = CompareTerm::Tuple(vec![
                CompareTerm::Fun(arity_l),
                CompareTerm::Int(1),
                CompareTerm::Int(2),
                CompareTerm::Int(3),
            ]);
            let right = CompareTerm::Tuple(vec![
                CompareTerm::Fun(arity_r),
                CompareTerm::Int(1),
                CompareTerm::Int(2),
                CompareTerm::Int(3),
            ]);
            arity_pairs.push((encode_compare_desc(&left), encode_compare_desc(&right), expected));
            let left_map = CompareTerm::Map(vec![
                (CompareTerm::Int(1), CompareTerm::Fun(arity_l)),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
            ]);
            let right_map = CompareTerm::Map(vec![
                (CompareTerm::Int(1), CompareTerm::Fun(arity_r)),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
            ]);
            arity_pairs.push((
                encode_compare_desc(&left_map),
                encode_compare_desc(&right_map),
                expected,
            ));
        }
    }
    for (a, b) in &pairs {
        check_compare_oom_sweep(&global, a, b, false, TERM_LESS_THAN);
    }
    for (a, b, expected) in &arity_pairs {
        check_compare_oom_sweep(&global, a, b, false, *expected);
    }
}


#[test]
fn term_compare_push_failures_at_deeper_nesting() {
    let global = Global::new();
    let nested_list = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::List(vec![term, CompareTerm::Int(1)], Box::new(CompareTerm::Nil));
        }
        term
    };
    let nested_tuple = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for i in 0..depth {
            term = CompareTerm::Tuple(vec![
                term,
                CompareTerm::Int(i as i64),
                CompareTerm::Int(7),
            ]);
        }
        term
    };
    let nested_map = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::Map(vec![
                (CompareTerm::Int(1), term),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
            ]);
        }
        term
    };
    let mut pairs = Vec::new();
    pairs.push((
        encode_compare_desc(&nested_list(20, CompareTerm::Int(1))),
        encode_compare_desc(&nested_list(20, CompareTerm::Int(2))),
    ));
    pairs.push((
        encode_compare_desc(&nested_tuple(12, CompareTerm::Int(1))),
        encode_compare_desc(&nested_tuple(12, CompareTerm::Int(2))),
    ));
    pairs.push((
        encode_compare_desc(&nested_map(8, CompareTerm::Int(1))),
        encode_compare_desc(&nested_map(8, CompareTerm::Int(2))),
    ));
    let left: Vec<_> = (0..24i64)
        .map(|i| (CompareTerm::Int(i + 1), CompareTerm::Int(1)))
        .collect();
    let right: Vec<_> = (0..24i64)
        .map(|i| (CompareTerm::Int(i + 1), CompareTerm::Int(2)))
        .collect();
    pairs.push((
        encode_compare_desc(&CompareTerm::Map(left)),
        encode_compare_desc(&CompareTerm::Map(right)),
    ));
    let free_left: Vec<CompareTerm> = (0..8).map(CompareTerm::Int).collect();
    let free_right: Vec<CompareTerm> = (0..8).map(|i| CompareTerm::Int(i + 100)).collect();
    pairs.push((
        encode_unresolved_fun_desc(b"mod", 5, 8, 7, 9, &free_left),
        encode_unresolved_fun_desc(b"mod", 5, 8, 7, 9, &free_right),
    ));
    for (a, b) in &pairs {
        check_compare_oom_sweep(&global, a, b, false, TERM_LESS_THAN);
    }
}

#[ephyra::test(gen = atomvm_ephyra::term_compare_cases())]
fn term_compare_oom_matches_model(case: atomvm_ephyra::TermCompareCase) {
    let global = Global::new();
    let a = atomvm_ephyra::parse_compare_desc_prefix(&case.a).unwrap().0;
    let b = atomvm_ephyra::parse_compare_desc_prefix(&case.b).unwrap().0;
    for exact in [false, true] {
        let expected = match atomvm_ephyra::compare_term_values(&a, &b, exact) {
            std::cmp::Ordering::Less => TERM_LESS_THAN,
            std::cmp::Ordering::Equal => TERM_EQUALS,
            std::cmp::Ordering::Greater => TERM_GREATER_THAN,
        };
        check_compare_oom_sweep(&global, &case.a, &case.b, exact, expected);
    }
}

#[test]
fn term_compare_bigint_vs_bigint_and_float() {
    let global = Global::new();
    let cmp = |a: &CompareTerm, b: &CompareTerm, exact: bool| {
        compare(&global, &encode_compare_desc(a), &encode_compare_desc(b), exact)
    };
    let pow64_m1 = CompareTerm::BigInt { neg: false, digits: vec![u32::MAX, u32::MAX] };
    let pow64 = CompareTerm::BigInt { neg: false, digits: vec![0, 0, 1] };
    let pow64_p1 = CompareTerm::BigInt { neg: false, digits: vec![1, 0, 1] };
    let f_pow64 = CompareTerm::Float((2f64.powi(64)).to_bits());
    assert_eq!(cmp(&pow64_m1, &pow64, false), TERM_LESS_THAN);
    assert_eq!(cmp(&pow64, &pow64_p1, false), TERM_LESS_THAN);
    assert_eq!(cmp(&pow64_m1, &f_pow64, false), TERM_LESS_THAN);
    assert_eq!(cmp(&pow64, &f_pow64, false), TERM_EQUALS);
    assert_eq!(cmp(&pow64_p1, &f_pow64, false), TERM_GREATER_THAN);
    assert_eq!(cmp(&pow64, &f_pow64, true), TERM_LESS_THAN);

    let neg_pow100 = CompareTerm::BigInt { neg: true, digits: vec![0, 0, 0, 1 << 4] };
    let neg_pow100_m1 = CompareTerm::BigInt { neg: true, digits: vec![1, 0, 0, 1 << 4] };
    let neg_pow100_p1 = CompareTerm::BigInt { neg: true, digits: vec![u32::MAX, u32::MAX, u32::MAX, (1 << 4) - 1] };
    let f_neg_pow100 = CompareTerm::Float((-2f64.powi(100)).to_bits());
    assert_eq!(cmp(&neg_pow100_m1, &f_neg_pow100, false), TERM_LESS_THAN);
    assert_eq!(cmp(&neg_pow100, &f_neg_pow100, false), TERM_EQUALS);
    assert_eq!(cmp(&neg_pow100_p1, &f_neg_pow100, false), TERM_GREATER_THAN);
    assert_eq!(cmp(&f_neg_pow100, &neg_pow100, true), TERM_GREATER_THAN);
}

#[ephyra::test(gen = atomvm_ephyra::intn_int64_pair_cases())]
fn term_compare_special_types_total_order(case: atomvm_ephyra::IntnInt64PairCase) {
    let global = Global::new();
    let s1 = case.a as u64;
    let s2 = case.b as u64;
    let pids = [
        encode_external_pid_desc(s1 & 1 == 0, (s1 & 0xFFFF) as u32, ((s1 >> 16) & 3) as u32, ((s1 >> 18) & 3) as u32),
        encode_external_pid_desc(s2 & 1 == 0, (s2 & 0xFFFF) as u32, ((s2 >> 16) & 3) as u32, ((s2 >> 18) & 3) as u32),
        encode_compare_desc(&CompareTerm::Pid((s1 & 0xFF) as u32)),
    ];
    let ports = [
        encode_external_port_desc(s1 & 1 == 0, s1 & 0xFFFF, ((s1 >> 18) & 3) as u32),
        encode_external_port_desc(s2 & 1 == 0, s2 & 0xFFFF, ((s2 >> 18) & 3) as u32),
        encode_compare_desc(&CompareTerm::Port((s1 & 0xFF) as u32)),
    ];
    let refs = [
        encode_external_ref_desc(s1 & 1 == 0, ((s1 >> 18) & 3) as u32, &[s1 as u32, (s1 >> 32) as u32]),
        encode_process_ref_desc(s1, (s2 & 0xFF) as i32),
        encode_compare_desc(&CompareTerm::Ref(s2)),
    ];
    let funs = [
        encode_unresolved_fun_desc(b"m1", (s1 & 3) as u8, 1, 0, (s1 >> 2) as u32 & 7, &[CompareTerm::Int(s1 as i8 as i64)]),
        encode_unresolved_fun_desc(b"m2", (s2 & 3) as u8, 1, 0, (s2 >> 2) as u32 & 7, &[CompareTerm::Int(s2 as i8 as i64)]),
        encode_compare_desc(&CompareTerm::Fun((s1 & 3) as u8)),
    ];
    let flip = |r: i32| match r {
        TERM_LESS_THAN => TERM_GREATER_THAN,
        TERM_GREATER_THAN => TERM_LESS_THAN,
        other => other,
    };
    for group in [&pids, &ports, &refs, &funs] {
        for exact in [false, true] {
            for i in 0..3 {
                assert_eq!(compare(&global, &group[i], &group[i], exact), TERM_EQUALS);
                for j in 0..3 {
                    let ab = compare(&global, &group[i], &group[j], exact);
                    let ba = compare(&global, &group[j], &group[i], exact);
                    assert_eq!(ab, flip(ba), "antisymmetry i={i} j={j} exact={exact}");
                }
            }
            for i in 0..3 {
                for j in 0..3 {
                    let ij = compare(&global, &group[i], &group[j], exact);
                    for k in 0..3 {
                        let jk = compare(&global, &group[j], &group[k], exact);
                        let ik = compare(&global, &group[i], &group[k], exact);
                        if ij == TERM_LESS_THAN && jk == TERM_LESS_THAN {
                            assert_eq!(ik, TERM_LESS_THAN, "transitivity <");
                        } else if ij == TERM_EQUALS && jk == TERM_EQUALS {
                            assert_eq!(ik, TERM_EQUALS, "transitivity ==");
                        } else if ij == TERM_GREATER_THAN && jk == TERM_GREATER_THAN {
                            assert_eq!(ik, TERM_GREATER_THAN, "transitivity >");
                        }
                    }
                }
            }
        }
    }
}
