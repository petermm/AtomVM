//! Properties for map representation and term operations:
//! `term_set_map_assoc`, `term_set_map_value`, `term_get_map_assoc`,
//! exact-key lookups over complex keys, shared keys tuples, map ordering and
//! GC heap-size accounting after updates.

use atomvm_ephyra::{
    compare_term_empty_tuple_savings, compare_term_heap_words, compare_term_values,
    encode_compare_desc, encode_map_case, ffi, map_cases, parse_compare_desc_prefix, CompareTerm,
    MapCase, MapOp,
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

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

fn expected_result(ordering: Ordering) -> i32 {
    match ordering {
        Ordering::Less => TERM_LESS_THAN,
        Ordering::Equal => TERM_EQUALS,
        Ordering::Greater => TERM_GREATER_THAN,
    }
}

fn compare_desc(global: &Global, a: &[u8], b: &[u8], exact: bool) -> i32 {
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
    assert!(ok, "compare shim failed");
    result
}

struct LookupOutput {
    pos: i64,
    assoc: Option<CompareTerm>,
    default_result: CompareTerm,
    is_key: u8,
    bif_get: Option<CompareTerm>,
    map_size: i64,
}

enum StepOutput {
    Lookup(LookupOutput),
    Mutation {
        keys_shared: bool,
        maps: [CompareTerm; 2],
    },
    Gc {
        status: u8,
        memory_size: u64,
        free_space: u64,
        keys_shared: bool,
        maps: [CompareTerm; 2],
    },
}

struct MapRun {
    initial_keys_shared: bool,
    initial_maps: [CompareTerm; 2],
    steps: Vec<StepOutput>,
}

fn read_u8(bytes: &[u8], pos: &mut usize) -> u8 {
    let value = bytes[*pos];
    *pos += 1;
    value
}

fn read_u64(bytes: &[u8], pos: &mut usize) -> u64 {
    let value = u64::from_le_bytes(bytes[*pos..*pos + 8].try_into().unwrap());
    *pos += 8;
    value
}

fn read_desc(bytes: &[u8], pos: &mut usize) -> CompareTerm {
    let (term, used) =
        parse_compare_desc_prefix(&bytes[*pos..]).expect("valid output descriptor");
    *pos += used;
    term
}

fn run_map_case(case: &MapCase) -> MapRun {
    let input = encode_map_case(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_map_run(
            input.as_ptr(),
            input.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "map shim failed: case={case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let initial_keys_shared = read_u8(&out, &mut pos) != 0;
    let initial_map0 = read_desc(&out, &mut pos);
    let initial_map1 = read_desc(&out, &mut pos);
    let mut steps = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        match op {
            MapOp::Lookup { .. } => {
                let pos_out = read_u64(&out, &mut pos) as i64;
                let assoc_valid = read_u8(&out, &mut pos) != 0;
                let assoc = if assoc_valid {
                    Some(read_desc(&out, &mut pos))
                } else {
                    None
                };
                let default_result = read_desc(&out, &mut pos);
                let is_key = read_u8(&out, &mut pos);
                let bif_get_valid = read_u8(&out, &mut pos) != 0;
                let bif_get = if bif_get_valid {
                    Some(read_desc(&out, &mut pos))
                } else {
                    None
                };
                let map_size = read_u64(&out, &mut pos) as i64;
                steps.push(StepOutput::Lookup(LookupOutput {
                    pos: pos_out,
                    assoc,
                    default_result,
                    is_key,
                    bif_get,
                    map_size,
                }));
            }
            MapOp::SetAssoc { .. } | MapOp::SetValue { .. } => {
                let keys_shared = read_u8(&out, &mut pos) != 0;
                let map0 = read_desc(&out, &mut pos);
                let map1 = read_desc(&out, &mut pos);
                steps.push(StepOutput::Mutation {
                    keys_shared,
                    maps: [map0, map1],
                });
            }
            MapOp::Gc => {
                let status = read_u8(&out, &mut pos);
                let memory_size = read_u64(&out, &mut pos);
                let free_space = read_u64(&out, &mut pos);
                let keys_shared = read_u8(&out, &mut pos) != 0;
                let map0 = read_desc(&out, &mut pos);
                let map1 = read_desc(&out, &mut pos);
                steps.push(StepOutput::Gc {
                    status,
                    memory_size,
                    free_space,
                    keys_shared,
                    maps: [map0, map1],
                });
            }
        }
    }
    assert_eq!(pos, out.len(), "trailing shim output");
    MapRun {
        initial_keys_shared,
        initial_maps: [initial_map0, initial_map1],
        steps,
    }
}

fn build_model_map(keys: &[CompareTerm], values: &[CompareTerm]) -> CompareTerm {
    CompareTerm::Map(
        keys.iter()
            .cloned()
            .zip(values.iter().cloned())
            .collect(),
    )
}

fn map_live_words(
    keys0: &[CompareTerm],
    keys1: &[CompareTerm],
    values0: &[CompareTerm],
    values1: &[CompareTerm],
    keys_shared: bool,
    term_bytes: usize,
) -> u64 {
    let n = keys0.len();
    if n == 0 {
        // Both map boxes remain; their empty keys tuples canonicalize to the
        // global empty_tuple constant and are no longer stored on the heap.
        return 4;
    }
    let term_words = |term: &CompareTerm| {
        compare_term_heap_words(term, term_bytes)
            .saturating_sub(compare_term_empty_tuple_savings(term))
    };
    let map_boxes = 2 * (2 + n as u64);
    let keys_words = if keys_shared {
        (1 + n as u64) + keys0.iter().map(term_words).sum::<u64>()
    } else {
        ((1 + n as u64) + keys0.iter().map(term_words).sum::<u64>())
            + ((1 + n as u64) + keys1.iter().map(term_words).sum::<u64>())
    };
    let value_words: u64 = values0.iter().chain(values1.iter()).map(term_words).sum();
    map_boxes + keys_words + value_words
}

fn assert_maps_match(
    global: &Global,
    context: &str,
    actual: &[CompareTerm; 2],
    model: &[CompareTerm; 2],
) {
    for slot in 0..2 {
        assert!(
            exact_equal(&actual[slot], &model[slot]),
            "{context} slot={slot} actual={:?} expected={:?}",
            actual[slot],
            model[slot]
        );
    }
    let actual0 = encode_compare_desc(&actual[0]);
    let actual1 = encode_compare_desc(&actual[1]);
    for exact in [false, true] {
        let actual_cmp = compare_desc(global, &actual0, &actual1, exact);
        let expected_cmp = expected_result(compare_term_values(
            &model[0], &model[1], exact,
        ));
        assert_eq!(
            actual_cmp, expected_cmp,
            "{context} ordering exact={exact} map0={:?} map1={:?}",
            model[0], model[1]
        );
    }
}

fn check_map_case(case: &MapCase) {
    let run = run_map_case(case);
    let global = Global::new();
    let term_bytes = std::mem::size_of::<usize>();
    let mut model_keys = [case.keys.clone(), case.keys.clone()];
    let mut model_values = [case.values0.clone(), case.values1.clone()];
    let mut model_shared = case.shared_keys;

    assert_eq!(
        run.initial_keys_shared, model_shared,
        "initial shared flag case={case:?}"
    );
    let model_maps = [
        build_model_map(&model_keys[0], &model_values[0]),
        build_model_map(&model_keys[1], &model_values[1]),
    ];
    assert_maps_match(&global, "initial", &run.initial_maps, &model_maps);

    for (step_index, (op, step)) in case.ops.iter().zip(&run.steps).enumerate() {
        let context = format!("step={step_index} op={op:?} case={case:?}");
        match (op, step) {
            (
                MapOp::Lookup {
                    slot,
                    key,
                    default,
                },
                StepOutput::Lookup(output),
            ) => {
                let slot_index = *slot as usize;
                let found = model_keys[slot_index]
                    .iter()
                    .position(|model_key| {
                        compare_term_values(key, model_key, true) == Ordering::Equal
                    });
                let expected_pos = found.map(|pos| pos as i64).unwrap_or(-1);
                assert_eq!(output.pos, expected_pos, "{context}");
                assert_eq!(output.assoc.is_some(), found.is_some(), "{context}");
                if let Some(found_pos) = found {
                    let expected_value = &model_values[slot_index][found_pos];
                    assert!(
                        exact_equal(output.assoc.as_ref().unwrap(), expected_value),
                        "{context} assoc={:?} expected={expected_value:?}",
                        output.assoc
                    );
                    assert!(
                        exact_equal(&output.default_result, expected_value),
                        "{context} default={:?} expected={expected_value:?}",
                        output.default_result
                    );
                } else {
                    assert!(
                        exact_equal(&output.default_result, default),
                        "{context} default={:?} expected={default:?}",
                        output.default_result
                    );
                }
                assert_eq!(
                    output.is_key,
                    if found.is_some() { 1 } else { 0 },
                    "{context}"
                );
                assert_eq!(output.bif_get.is_some(), found.is_some(), "{context}");
                if let Some(found_pos) = found {
                    assert!(
                        exact_equal(
                            output.bif_get.as_ref().unwrap(),
                            &model_values[slot_index][found_pos]
                        ),
                        "{context} bif get mismatch"
                    );
                }
                assert_eq!(output.map_size, case.keys.len() as i64, "{context}");
            }
            (
                MapOp::SetValue { slot, pos, value },
                StepOutput::Mutation {
                    keys_shared,
                    maps,
                },
            ) => {
                model_values[*slot as usize][*pos as usize] = value.clone();
                assert_eq!(*keys_shared, model_shared, "{context}");
                let model_maps = [
                    build_model_map(&model_keys[0], &model_values[0]),
                    build_model_map(&model_keys[1], &model_values[1]),
                ];
                assert_maps_match(&global, &context, maps, &model_maps);
            }
            (
                MapOp::SetAssoc {
                    slot,
                    pos,
                    key,
                    value,
                },
                StepOutput::Mutation {
                    keys_shared,
                    maps,
                },
            ) => {
                if case.shared_keys {
                    // Replacing keys on a shared map is only valid with an
                    // equivalent key, and the shared keys tuple still holds
                    // the same entry for both maps.
                    model_keys[0][*pos as usize] = key.clone();
                    model_keys[1][*pos as usize] = key.clone();
                } else {
                    model_keys[*slot as usize][*pos as usize] = key.clone();
                }
                model_values[*slot as usize][*pos as usize] = value.clone();
                assert_eq!(*keys_shared, model_shared, "{context}");
                let model_maps = [
                    build_model_map(&model_keys[0], &model_values[0]),
                    build_model_map(&model_keys[1], &model_values[1]),
                ];
                assert_maps_match(&global, &context, maps, &model_maps);
            }
            (
                MapOp::Gc,
                StepOutput::Gc {
                    status,
                    memory_size,
                    free_space,
                    keys_shared,
                    maps,
                },
            ) => {
                assert_eq!(*status, 0, "{context}");
                assert_eq!(*free_space, 0, "{context}");
                let expected_shared = case.shared_keys || model_keys[0].is_empty();
                model_shared = expected_shared;
                assert_eq!(*keys_shared, expected_shared, "{context}");
                let model_maps = [
                    build_model_map(&model_keys[0], &model_values[0]),
                    build_model_map(&model_keys[1], &model_values[1]),
                ];
                assert_maps_match(&global, &context, maps, &model_maps);
                let expected_words = map_live_words(
                    &model_keys[0],
                    &model_keys[1],
                    &model_values[0],
                    &model_values[1],
                    expected_shared,
                    term_bytes,
                );
                assert_eq!(
                    *memory_size, expected_words,
                    "{context} live heap words mismatch"
                );
            }
            _ => panic!("operation/output mismatch in {context}"),
        }
    }
}

#[ephyra::test(gen = map_cases())]
fn map_operations_match_model(case: MapCase) {
    check_map_case(&case);
}

#[test]
fn map_lookup_uses_exact_key_comparison() {
    let case = MapCase {
        shared_keys: false,
        keys: vec![CompareTerm::Int(1)],
        values0: vec![CompareTerm::Int(10)],
        values1: vec![CompareTerm::Float(1.0f64.to_bits())],
        ops: vec![
            MapOp::Lookup {
                slot: 0,
                key: CompareTerm::Float(1.0f64.to_bits()),
                default: CompareTerm::Int(99),
            },
            MapOp::Lookup {
                slot: 0,
                key: CompareTerm::Int(1),
                default: CompareTerm::Int(99),
            },
            MapOp::Lookup {
                slot: 1,
                key: CompareTerm::Int(1),
                default: CompareTerm::Int(99),
            },
        ],
    };
    check_map_case(&case);
}

#[test]
fn map_shared_clone_is_independent_after_value_updates_and_gc() {
    let case = MapCase {
        shared_keys: true,
        keys: vec![CompareTerm::Int(0), CompareTerm::Int(1)],
        values0: vec![CompareTerm::Int(10), CompareTerm::Int(11)],
        values1: vec![CompareTerm::Int(20), CompareTerm::Int(21)],
        ops: vec![
            MapOp::SetValue {
                slot: 1,
                pos: 0,
                value: CompareTerm::Int(200),
            },
            MapOp::SetAssoc {
                slot: 1,
                pos: 1,
                key: CompareTerm::Int(1),
                value: CompareTerm::Float(1.0f64.to_bits()),
            },
            MapOp::Gc,
        ],
    };
    check_map_case(&case);
}

#[test]
fn map_unshared_key_replacement_keeps_order_and_heap_accounting() {
    let case = MapCase {
        shared_keys: false,
        keys: vec![
            CompareTerm::Int(0),
            CompareTerm::Int(1),
            CompareTerm::Int(3),
        ],
        values0: vec![CompareTerm::Int(10), CompareTerm::Int(11), CompareTerm::Int(13)],
        values1: vec![
            CompareTerm::Atom(b"a".to_vec()),
            CompareTerm::Tuple(vec![CompareTerm::Int(0)]),
            CompareTerm::Binary(vec![0; 64]),
        ],
        ops: vec![
            MapOp::SetAssoc {
                slot: 0,
                pos: 1,
                key: CompareTerm::Int(2),
                value: CompareTerm::Tuple(Vec::new()),
            },
            MapOp::Gc,
        ],
    };
    check_map_case(&case);
}

#[test]
fn map_empty_keys_gc_canonicalizes_shared_empty_tuple() {
    let case = MapCase {
        shared_keys: false,
        keys: Vec::new(),
        values0: Vec::new(),
        values1: Vec::new(),
        ops: vec![
            MapOp::Lookup {
                slot: 0,
                key: CompareTerm::Int(0),
                default: CompareTerm::Nil,
            },
            MapOp::Gc,
        ],
    };
    check_map_case(&case);
}

#[test]
fn map_find_pos_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_map_find_pos_oom_sweep() }, 0);
}
