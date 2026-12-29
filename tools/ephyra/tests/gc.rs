//! Properties for actual GC runs through `memory_ensure_free_with_roots`:
//! root relocation/compaction, heap growth and shrink strategies, unrooted
//! garbage collection, refc binary survival and MSO-list cleanup.

use atomvm_ephyra::{
    compare_term_heap_words, compare_term_refc_count, compare_term_values, encode_gc_case, ffi,
    gc_cases, parse_compare_desc, parse_compare_desc_prefix, CompareTerm, GcCase, GcOpSpec,
};
use std::cmp::Ordering;

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct GcState {
    memory_size: u64,
    free_space: u64,
    fragments: u64,
    refc_count: u64,
}

#[derive(Debug)]
struct GcOpResult {
    status: u8,
    state: GcState,
    roots: Vec<CompareTerm>,
}

#[derive(Debug)]
struct GcRun {
    initial: GcState,
    ops: Vec<GcOpResult>,
}

fn read_u64le(bytes: &[u8], pos: &mut usize) -> u64 {
    let value = u64::from_le_bytes(bytes[*pos..*pos + 8].try_into().unwrap());
    *pos += 8;
    value
}

fn run_gc_case(case: &GcCase) -> GcRun {
    let input = encode_gc_case(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_memory_gc_run(
            input.as_ptr(),
            input.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "gc shim failed: {case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let initial = GcState {
        memory_size: read_u64le(&out, &mut pos),
        free_space: read_u64le(&out, &mut pos),
        fragments: read_u64le(&out, &mut pos),
        refc_count: read_u64le(&out, &mut pos),
    };
    let mut ops = Vec::new();
    for _ in &case.ops {
        let status = out[pos];
        pos += 1;
        let state = GcState {
            memory_size: read_u64le(&out, &mut pos),
            free_space: read_u64le(&out, &mut pos),
            fragments: read_u64le(&out, &mut pos),
            refc_count: read_u64le(&out, &mut pos),
        };
        let mut roots = Vec::new();
        for _ in &case.roots {
            let (root, used) =
                parse_compare_desc_prefix(&out[pos..]).expect("valid root descriptor");
            pos += used;
            roots.push(root);
        }
        ops.push(GcOpResult { status, state, roots });
    }
    assert_eq!(pos, out.len(), "trailing shim output");
    GcRun { initial, ops }
}

// Copy GC canonicalizes empty tuples (including the implicit empty keys tuple
// of an empty map) to the global `empty_tuple` constant, so those words are
// not present in the new heap.
fn empty_tuple_savings(term: &CompareTerm) -> u64 {
    match term {
        CompareTerm::Tuple(items) => {
            if items.is_empty() {
                1
            } else {
                items.iter().map(empty_tuple_savings).sum()
            }
        }
        CompareTerm::List(heads, tail) => {
            heads.iter().map(empty_tuple_savings).sum::<u64>() + empty_tuple_savings(tail)
        }
        CompareTerm::Map(entries) => {
            let empty_keys = if entries.is_empty() { 1 } else { 0 };
            empty_keys
                + entries
                    .iter()
                    .map(|(key, value)| empty_tuple_savings(key) + empty_tuple_savings(value))
                    .sum::<u64>()
        }
        _ => 0,
    }
}

fn next_fibonacci_heap_size(size: u64) -> u64 {
    const FIB: &[u64] = &[
        12, 38, 51, 90, 142, 233, 376, 610, 987, 1598, 2586, 4185, 6772, 10958, 17731, 28690,
        46422, 75113, 121536, 196650, 318187, 514838, 833026, 1347865, 2180892, 3528758,
        5709651,
    ];
    for &value in FIB {
        if size <= value {
            return value;
        }
    }
    size + size / 5
}

fn simulate_ensure(
    state: &mut GcState,
    live_used: u64,
    live_refc: u64,
    op: GcOpSpec,
    case: &GcCase,
) -> u8 {
    let size = op.size;
    let mode = op.mode;
    if mode == 3 {
        // MEMORY_NO_GC
        if state.free_space < size {
            state.memory_size += size;
            state.free_space = size;
            state.fragments += 1;
        }
        return 0;
    }
    let strategy = case.strategy;
    let mut should_gc = state.free_space < size || mode == 2 || state.fragments > 1;
    if !should_gc {
        should_gc = match strategy {
            0 => mode == 1 && state.free_space - size > 2 * (size + 16),
            1 => mode == 1 && state.free_space > size,
            2 => mode == 1 && state.free_space - size > 3 * state.memory_size / 4,
            _ => unreachable!(),
        };
    }
    if !should_gc {
        return 0;
    }
    let mut target = match strategy {
        0 => {
            if state.free_space < size {
                state.memory_size + size + 16
            } else {
                state.memory_size - state.free_space + 2 * (size + 16)
            }
        }
        1 => state.memory_size - state.free_space + size,
        2 => next_fibonacci_heap_size(state.memory_size - state.free_space + size),
        _ => unreachable!(),
    };
    if case.has_min_heap_size {
        target = target.max(case.min_heap_size);
    }
    if case.has_max_heap_size && target > case.max_heap_size {
        return 2;
    }
    state.memory_size = target;
    state.free_space = target - live_used;
    state.fragments = 1;
    state.refc_count = live_refc;

    let new_memory_size = state.memory_size;
    let new_free_space = state.free_space;
    let (shrink, mut new_target) = match strategy {
        0 => {
            let max_free = 2 * (size + 16);
            let shrink = mode == 2 || (mode != 0 && new_free_space > max_free);
            let target = new_memory_size - new_free_space + max_free;
            (shrink, target)
        }
        1 => {
            let shrink = mode == 2 || (mode != 0 && new_free_space > 0);
            let target = new_memory_size - new_free_space + size;
            (shrink, target)
        }
        2 => {
            let shrink = mode == 2
                || (new_memory_size > 10000 && new_free_space >= 3 * new_memory_size / 4);
            let target = next_fibonacci_heap_size(new_memory_size - new_free_space + size);
            (shrink, target)
        }
        _ => unreachable!(),
    };
    if case.has_min_heap_size {
        new_target = new_target.max(case.min_heap_size);
    }
    if shrink {
        state.memory_size = new_target;
        state.free_space = new_target - live_used;
        state.fragments = 1;
        state.refc_count = live_refc;
    }
    0
}

#[ephyra::test(gen = gc_cases())]
fn memory_gc_matches_model(case: GcCase) {
    let root_terms: Vec<CompareTerm> = case
        .roots
        .iter()
        .map(|desc| parse_compare_desc(desc).expect("valid root descriptor"))
        .collect();
    let garbage_terms: Vec<CompareTerm> = case
        .garbage
        .iter()
        .map(|desc| parse_compare_desc(desc).expect("valid garbage descriptor"))
        .collect();
    let term_bytes = std::mem::size_of::<usize>();
    let live_used_raw: u64 = root_terms
        .iter()
        .map(|term| compare_term_heap_words(term, term_bytes))
        .sum();
    let live_used: u64 = live_used_raw
        - root_terms
            .iter()
            .map(empty_tuple_savings)
            .sum::<u64>();
    let live_refc: u64 = root_terms
        .iter()
        .map(|term| compare_term_refc_count(term, term_bytes))
        .sum();
    let garbage_used: u64 = garbage_terms
        .iter()
        .map(|term| compare_term_heap_words(term, term_bytes))
        .sum();
    let garbage_refc: u64 = garbage_terms
        .iter()
        .map(|term| compare_term_refc_count(term, term_bytes))
        .sum();

    let run = run_gc_case(&case);
    assert_eq!(run.initial.fragments, 1, "case={case:?}");
    assert_eq!(
        run.initial.memory_size - run.initial.free_space,
        live_used_raw + garbage_used,
        "initial used words mismatch: case={case:?}"
    );
    assert_eq!(
        run.initial.refc_count,
        live_refc + garbage_refc,
        "initial refc count mismatch: case={case:?}"
    );

    let mut state = run.initial;
    for (i, (&op, result)) in case.ops.iter().zip(&run.ops).enumerate() {
        let expected_status = simulate_ensure(&mut state, live_used, live_refc, op, &case);
        assert_eq!(
            result.status, expected_status,
            "op={i} op={op:?} case={case:?}"
        );
        assert_eq!(result.state, state, "op={i} op={op:?} case={case:?}");
        assert_eq!(result.roots.len(), root_terms.len());
        for (j, (actual, expected)) in result.roots.iter().zip(&root_terms).enumerate() {
            assert!(
                exact_equal(actual, expected),
                "op={i} root={j} actual={actual:?} expected={expected:?} case={case:?}"
            );
        }
        // Successful GC always removes all unrooted garbage refc binaries.
        if result.state.refc_count != run.initial.refc_count {
            assert_eq!(
                result.state.refc_count, live_refc,
                "op={i} case={case:?}"
            );
        }
    }
}

#[test]
fn memory_gc_keeps_rooted_refc_and_sweeps_garbage() {
    let root_binary = vec![7u8; 80];
    let garbage_binary = vec![9u8; 96];
    let root = atomvm_ephyra::encode_compare_desc(&CompareTerm::Tuple(vec![
        CompareTerm::Binary(root_binary.clone()),
    ]));
    let garbage = atomvm_ephyra::encode_compare_desc(&CompareTerm::Binary(garbage_binary));
    let case = GcCase {
        strategy: 1,
        has_min_heap_size: false,
        min_heap_size: 0,
        has_max_heap_size: false,
        max_heap_size: 0,
        roots: vec![root],
        garbage: vec![garbage],
        ops: vec![GcOpSpec { mode: 2, size: 0 }],
    };
    let run = run_gc_case(&case);
    assert_eq!(run.initial.refc_count, 2);
    assert_eq!(run.ops[0].status, 0);
    assert_eq!(run.ops[0].state.refc_count, 1);
    assert_eq!(run.ops[0].state.fragments, 1);
    assert!(exact_equal(
        &run.ops[0].roots[0],
        &CompareTerm::Tuple(vec![CompareTerm::Binary(root_binary)])
    ));
}

#[test]
fn memory_gc_max_heap_size_denies_without_moving_roots() {
    let root = atomvm_ephyra::encode_compare_desc(&CompareTerm::Tuple(vec![
        CompareTerm::Int(1),
        CompareTerm::Int(2),
    ]));
    let case = GcCase {
        strategy: 1,
        has_min_heap_size: false,
        min_heap_size: 0,
        has_max_heap_size: true,
        max_heap_size: 1,
        roots: vec![root],
        garbage: vec![],
        ops: vec![GcOpSpec { mode: 2, size: 0 }],
    };
    let run = run_gc_case(&case);
    assert_eq!(run.ops[0].status, 2);
    assert_eq!(run.ops[0].state, run.initial);
    assert!(exact_equal(
        &run.ops[0].roots[0],
        &CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)])
    ));
}

#[test]
fn memory_gc_grows_and_shrinks_heap() {
    let root = atomvm_ephyra::encode_compare_desc(&CompareTerm::Tuple(vec![
        CompareTerm::Int(1),
        CompareTerm::Int(2),
    ]));
    let case = GcCase {
        strategy: 1, // MinimumHeapGrowth
        has_min_heap_size: false,
        min_heap_size: 0,
        has_max_heap_size: false,
        max_heap_size: 0,
        roots: vec![root],
        garbage: vec![],
        ops: vec![
            GcOpSpec { mode: 1, size: 64 },    // grow to live + 64
            GcOpSpec { mode: 2, size: 0 },     // force shrink to live
            GcOpSpec { mode: 3, size: 128 },   // allocate a fragment without GC
            GcOpSpec { mode: 1, size: 0 },     // gc consolidates the fragments
        ],
    };
    let run = run_gc_case(&case);
    let expected_root = CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)]);
    for (i, op) in run.ops.iter().enumerate() {
        assert_eq!(op.status, 0, "op {i} status");
        assert_eq!(op.state.refc_count, 0, "op {i} refc_count");
        assert!(exact_equal(&op.roots[0], &expected_root), "op {i} root");
    }
    let live_used = 3; // tuple {1, 2}
    assert_eq!(run.initial.memory_size - run.initial.free_space, live_used);
    assert_eq!(run.ops[0].state.memory_size, live_used + 64);
    assert_eq!(run.ops[1].state.memory_size, live_used);
    assert_eq!(run.ops[1].state.free_space, 0);
    assert_eq!(run.ops[2].state.fragments, 2);
    assert_eq!(run.ops[2].state.free_space, 128);
    assert_eq!(run.ops[3].state.fragments, 1);
    assert_eq!(run.ops[3].state.memory_size, live_used);
}

#[test]
fn memory_gc_fibonacci_auto_shrink_above_10000() {
    let root = atomvm_ephyra::encode_compare_desc(&CompareTerm::Tuple(vec![
        CompareTerm::Int(1),
        CompareTerm::Int(2),
    ]));
    let case = GcCase {
        strategy: 2, // FibonacciHeapGrowth
        has_min_heap_size: false,
        min_heap_size: 0,
        has_max_heap_size: false,
        max_heap_size: 0,
        roots: vec![root],
        garbage: vec![],
        ops: vec![
            GcOpSpec { mode: 1, size: 12_000 }, // grow past 10000 threshold
            GcOpSpec { mode: 1, size: 0 },      // auto-shrink under MEMORY_CAN_SHRINK
        ],
    };
    let run = run_gc_case(&case);
    let expected_root = CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)]);
    for (i, op) in run.ops.iter().enumerate() {
        assert_eq!(op.status, 0, "op {i} status");
        assert_eq!(op.state.refc_count, 0, "op {i} refc_count");
        assert!(exact_equal(&op.roots[0], &expected_root), "op {i} root");
    }
    assert!(run.ops[0].state.memory_size > 10_000);
    assert_eq!(run.ops[0].state.memory_size, next_fibonacci_heap_size(3 + 12_000));
    assert_eq!(run.ops[1].state.memory_size, next_fibonacci_heap_size(3));
    assert_eq!(run.ops[1].state.fragments, 1);
}

#[ephyra::test(gen = atomvm_ephyra::gc_stack_dag_cases())]
fn memory_gc_stack_and_dag_matches_model(case: atomvm_ephyra::GcStackDagCase) {
    let input = atomvm_ephyra::encode_gc_stack_dag_case(&case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_memory_gc_stack_and_dag_run(
                input.as_ptr(),
                input.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "stack/dag gc shim failed: {case:?}"
    );
    out.truncate(out_len);
    let mut pos = 0usize;
    let leaf = parse_compare_desc(&case.shared_leaf).expect("valid leaf");
    let expected_dag = CompareTerm::Tuple(vec![
        leaf.clone(),
        CompareTerm::List(vec![leaf.clone()], Box::new(leaf.clone())),
        leaf.clone(),
    ]);
    let expected_stack_terms: Vec<CompareTerm> = case
        .stack
        .iter()
        .filter_map(|e| match e {
            atomvm_ephyra::GcStackEntry::Term(d) => Some(parse_compare_desc(d).unwrap()),
            _ => None,
        })
        .collect();
    let garbage_terms: Vec<CompareTerm> = case
        .garbage
        .iter()
        .map(|d| parse_compare_desc(d).unwrap())
        .collect();
    let term_bytes = std::mem::size_of::<usize>();
    let live_refc = compare_term_refc_count(&leaf, term_bytes)
        + expected_stack_terms
            .iter()
            .map(|t| compare_term_refc_count(t, term_bytes))
            .sum::<u64>();
    let garbage_refc = garbage_terms
        .iter()
        .map(|t| compare_term_refc_count(t, term_bytes))
        .sum::<u64>();

    let _init_mem = read_u64le(&out, &mut pos);
    let _init_free = read_u64le(&out, &mut pos);
    let init_frags = read_u64le(&out, &mut pos);
    let init_refc = read_u64le(&out, &mut pos);
    assert_eq!(init_frags, 1);
    assert_eq!(init_refc, live_refc + garbage_refc);

    for (opi, op) in case.ops.iter().enumerate() {
        let status = out[pos];
        pos += 1;
        let _mem = read_u64le(&out, &mut pos);
        let _free = read_u64le(&out, &mut pos);
        let _frags = read_u64le(&out, &mut pos);
        let refc = read_u64le(&out, &mut pos);
        let slen = read_u64le(&out, &mut pos);
        let dag_shared = out[pos] != 0;
        pos += 1;
        let stack_ok = out[pos] != 0;
        pos += 1;
        let (root0, used0) = parse_compare_desc_prefix(&out[pos..]).expect("root0");
        pos += used0;
        let (root1, used1) = parse_compare_desc_prefix(&out[pos..]).expect("root1");
        pos += used1;
        assert_eq!(status, 0, "op={opi} op={op:?}");
        assert_eq!(slen, case.stack.len() as u64, "op={opi}");
        assert!(dag_shared, "DAG pointer sharing lost at op={opi} case={case:?}");
        assert!(stack_ok, "stack CP/catch/leaf corrupted at op={opi} case={case:?}");
        assert!(exact_equal(&root0, &expected_dag), "op={opi} root0={root0:?}");
        assert!(exact_equal(&root1, &leaf), "op={opi} root1={root1:?}");
        for (si, expected_st) in expected_stack_terms.iter().enumerate() {
            let (st, used) = parse_compare_desc_prefix(&out[pos..]).expect("stack term");
            pos += used;
            assert!(
                exact_equal(&st, expected_st),
                "op={opi} stack_term={si} st={st:?} expected={expected_st:?}"
            );
        }
        assert!(
            refc == live_refc || refc == live_refc + garbage_refc,
            "unexpected refc={refc} live={live_refc} garbage={garbage_refc}"
        );
    }
    assert_eq!(pos, out.len());
}

#[test]
fn memory_gc_oom_sweep_paths() {
    assert!(unsafe { ffi::avm_shim_memory_gc_oom_sweep_run() });
}
