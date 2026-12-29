//! Properties for ETS tables in `src/libAtomVM/ets.c` (backed by
//! `ets_multimap.c`), exercised through a real `GlobalContext` and process
//! `Context` in the shim.
//!
//! The generator simulates tables to pick sensible operations; the test
//! replays the same operations against an independent model: set/ordered
//! tables replace by key, bags ignore exact duplicate tuples, duplicate
//! bags keep everything, `insert_new` fails on any existing key, lookups
//! return matches in insertion order, and operations on deleted tables fail
//! with BadAccess. Keys compare with exact term equality.

use atomvm_ephyra::{
    compare_term_values, encode_ets_ops, ets_cases, ffi, parse_compare_desc_prefix, CompareTerm,
    EtsCase, EtsOp,
};
use std::cmp::Ordering;

const ETS_OK: u8 = 0;
const ETS_KEY_EXISTS: u8 = 1;
const ETS_TABLE_NAME_EXISTS: u8 = 2;
const ETS_TUPLE_NOT_EXISTS: u8 = 3;
const ETS_BAD_ENTRY: u8 = 4;
const ETS_BAD_ACCESS: u8 = 5;
const ETS_BAD_INDEX: u8 = 6;

#[derive(Debug, PartialEq)]
enum EtsResult {
    /// (code, ret term) for create/lookup/take; ret is Nil on failure.
    WithRet(u8, CompareTerm),
    Code(u8),
}

fn normalize_external(term: CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Tuple(items) if items.first() == Some(&atom("ext_pid")) => {
            assert_eq!(
                items,
                vec![
                    atom("ext_pid"),
                    atom("ephyra@nohost"),
                    CompareTerm::Int(77),
                    CompareTerm::Int(1),
                    CompareTerm::Int(7),
                ],
                "unexpected ext_pid payload"
            );
            CompareTerm::ExternalPid
        }
        CompareTerm::Tuple(items) if items.first() == Some(&atom("ext_ref")) => {
            assert_eq!(
                items,
                vec![
                    atom("ext_ref"),
                    atom("ephyra@nohost"),
                    CompareTerm::Int(7),
                    CompareTerm::Int(3),
                    CompareTerm::Int(1),
                    CompareTerm::Int(2),
                    CompareTerm::Int(3),
                ],
                "unexpected ext_ref payload"
            );
            CompareTerm::ExternalRef
        }
        CompareTerm::Tuple(items) => {
            CompareTerm::Tuple(items.into_iter().map(normalize_external).collect())
        }
        CompareTerm::List(heads, tail) => CompareTerm::List(
            heads.into_iter().map(normalize_external).collect(),
            Box::new(normalize_external(*tail)),
        ),
        CompareTerm::Map(entries) => CompareTerm::Map(
            entries
                .into_iter()
                .map(|(key, value)| (normalize_external(key), normalize_external(value)))
                .collect(),
        ),
        other => other,
    }
}

fn run_ops(case: &EtsCase) -> Vec<EtsResult> {
    let ops = encode_ets_ops(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_ets_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "ets shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let code = out[pos];
        pos += 1;
        let result = match op {
            EtsOp::LookupElement { .. } => {
                let (term, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("result term must parse");
                pos += consumed;
                EtsResult::WithRet(code, normalize_external(term))
            }
            EtsOp::Create { .. }
            | EtsOp::Lookup { .. }
            | EtsOp::Take { .. }
            | EtsOp::UpdateCounter { .. } => {
                let (ret, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("ret term must parse");
                pos += consumed;
                EtsResult::WithRet(code, normalize_external(ret))
            }
            _ => EtsResult::Code(code),
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

struct TableModel {
    table_type: u8,
    key_index: u32,
    named: bool,
    name: Vec<u8>,
    alive: bool,
    entries: Vec<CompareTerm>,
}

fn entry_key<'a>(entry: &'a CompareTerm, key_index: u32) -> Option<&'a CompareTerm> {
    match entry {
        CompareTerm::Tuple(items) => items.get(key_index as usize),
        _ => None,
    }
}

fn matching<'a>(table: &'a TableModel, key: &CompareTerm) -> Vec<&'a CompareTerm> {
    // Insertion order: the multimap stores newest first, but lookup builds
    // its result list by prepending, restoring insertion order.
    table
        .entries
        .iter()
        .filter(|e| entry_key(e, table.key_index).is_some_and(|k| exact_equal(k, key)))
        .collect()
}

fn as_list(items: Vec<CompareTerm>) -> CompareTerm {
    if items.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(items, Box::new(CompareTerm::Nil))
    }
}

#[ephyra::test(gen = ets_cases())]
fn ets_matches_model(case: EtsCase) {
    let results = run_ops(&case);
    let mut tables: Vec<TableModel> = Vec::new();
    let mut next_ref_ticks = 1u64;

    for (op, result) in case.ops.iter().zip(results.iter()) {
        match op {
            EtsOp::Create {
                name,
                named,
                table_type,
                access: _,
                key_index,
            } => {
                let duplicate = *named
                    && tables
                        .iter()
                        .any(|t| t.alive && t.named && t.name == name_bytes(name));
                if duplicate {
                    assert_eq!(
                        result,
                        &EtsResult::WithRet(ETS_TABLE_NAME_EXISTS, CompareTerm::Nil),
                        "op={op:?}"
                    );
                } else {
                    let ticks = next_ref_ticks;
                    next_ref_ticks += 1;
                    if *named {
                        assert_eq!(
                            result,
                            &EtsResult::WithRet(ETS_OK, CompareTerm::Atom(name_bytes(name))),
                            "op={op:?}"
                        );
                    } else {
                        assert_eq!(
                            result,
                            &EtsResult::WithRet(ETS_OK, CompareTerm::Ref(ticks)),
                            "op={op:?}"
                        );
                    }
                    tables.push(TableModel {
                        table_type: *table_type,
                        key_index: *key_index,
                        named: *named,
                        name: name_bytes(name),
                        alive: true,
                        entries: Vec::new(),
                    });
                }
            }
            EtsOp::Insert {
                slot,
                entry,
                as_new,
            } => {
                let table = &mut tables[*slot as usize];
                let expected = insert_expected(table, entry, *as_new);
                assert_eq!(
                    result,
                    &EtsResult::Code(expected),
                    "op={op:?} case={case:?}"
                );
                if expected == ETS_OK {
                    apply_insert(table, entry);
                }
            }
            EtsOp::Lookup { slot, key } => {
                let table = &tables[*slot as usize];
                let expected = if !table.alive {
                    EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
                } else {
                    let found: Vec<CompareTerm> =
                        matching(table, key).into_iter().cloned().collect();
                    if found.is_empty() {
                        EtsResult::WithRet(ETS_TUPLE_NOT_EXISTS, CompareTerm::Nil)
                    } else {
                        EtsResult::WithRet(ETS_OK, as_list(found))
                    }
                };
                assert_result_eq(result, &expected, op, &case);
            }
            EtsOp::Member { slot, key } => {
                let table = &tables[*slot as usize];
                let expected = if !table.alive {
                    ETS_BAD_ACCESS
                } else if matching(table, key).is_empty() {
                    ETS_TUPLE_NOT_EXISTS
                } else {
                    ETS_OK
                };
                assert_eq!(result, &EtsResult::Code(expected), "op={op:?}");
            }
            EtsOp::Take { slot, key } => {
                let table = &mut tables[*slot as usize];
                let expected = if !table.alive {
                    EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
                } else {
                    let found: Vec<CompareTerm> =
                        matching(table, key).into_iter().cloned().collect();
                    if found.is_empty() {
                        EtsResult::WithRet(ETS_TUPLE_NOT_EXISTS, CompareTerm::Nil)
                    } else {
                        let key_index = table.key_index;
                        table.entries.retain(|e| {
                            entry_key(e, key_index).is_none_or(|k| !exact_equal(k, key))
                        });
                        EtsResult::WithRet(ETS_OK, as_list(found))
                    }
                };
                assert_result_eq(result, &expected, op, &case);
            }
            EtsOp::Delete { slot, key } => {
                let table = &mut tables[*slot as usize];
                let expected = if !table.alive {
                    ETS_BAD_ACCESS
                } else {
                    let key_index = table.key_index;
                    table
                        .entries
                        .retain(|e| entry_key(e, key_index).is_none_or(|k| !exact_equal(k, key)));
                    ETS_OK
                };
                assert_eq!(result, &EtsResult::Code(expected), "op={op:?}");
            }
            EtsOp::DeleteObject { slot, tuple } => {
                let table = &mut tables[*slot as usize];
                let expected = if !table.alive {
                    ETS_BAD_ACCESS
                } else if entry_key(tuple, table.key_index).is_none() {
                    ETS_BAD_ENTRY
                } else {
                    table.entries.retain(|e| !exact_equal(e, tuple));
                    ETS_OK
                };
                assert_eq!(result, &EtsResult::Code(expected), "op={op:?}");
            }
            EtsOp::UpdateElement {
                slot,
                key,
                spec,
                default,
            } => {
                let table = &mut tables[*slot as usize];
                let expected = update_element_expected(table, key, spec, default.as_ref());
                assert_eq!(
                    result,
                    &EtsResult::Code(expected),
                    "op={op:?} case={case:?}"
                );
            }
            EtsOp::UpdateCounter {
                slot,
                key,
                op: counter_op,
                default,
            } => {
                let table = &mut tables[*slot as usize];
                let expected = update_counter_expected(table, key, counter_op, default.as_ref());
                assert_result_eq(result, &expected, op, &case);
            }
            EtsOp::LookupElement { slot, key, index } => {
                let table = &tables[*slot as usize];
                let expected = lookup_element_expected(table, key, index);
                assert_result_eq(result, &expected, op, &case);
            }
            EtsOp::DeleteTable { slot } => {
                let table = &mut tables[*slot as usize];
                let expected = if table.alive {
                    table.alive = false;
                    ETS_OK
                } else {
                    ETS_BAD_ACCESS
                };
                assert_eq!(result, &EtsResult::Code(expected), "op={op:?}");
            }
        }
    }
}

fn cons_cells(term: &CompareTerm) -> (Vec<&CompareTerm>, &CompareTerm) {
    let mut heads = Vec::new();
    let mut current = term;
    loop {
        match current {
            CompareTerm::List(cell_heads, tail) => {
                heads.extend(cell_heads.iter());
                current = tail;
            }
            other => return (heads, other),
        }
    }
}

fn immediate_int(term: &CompareTerm) -> Option<i64> {
    match term {
        CompareTerm::Int(v) if (-(1i64 << 59)..(1i64 << 59)).contains(v) => Some(*v),
        _ => None,
    }
}

/// Mirrors lookup_or_default: set tables only; existing entry copy, or the
/// default tuple with the key element overwritten.
fn lookup_or_default_items(
    table: &TableModel,
    key: &CompareTerm,
    default: Option<&CompareTerm>,
) -> Result<Vec<CompareTerm>, u8> {
    if table.table_type != 0 {
        return Err(ETS_BAD_ACCESS);
    }
    if let Some(default) = default {
        let CompareTerm::Tuple(items) = default else {
            return Err(4); // EtsBadEntry
        };
        if items.len() <= table.key_index as usize {
            return Err(4);
        }
    }
    if let Some(entry) = table
        .entries
        .iter()
        .find(|e| entry_key(e, table.key_index).is_some_and(|k| exact_equal(k, key)))
    {
        return Ok(match entry {
            CompareTerm::Tuple(items) => items.clone(),
            _ => unreachable!("entries are tuples"),
        });
    }
    let Some(default) = default else {
        return Err(3); // EtsTupleNotExists
    };
    let CompareTerm::Tuple(items) = default else {
        unreachable!("default checked above")
    };
    let mut items = items.clone();
    items[table.key_index as usize] = key.clone();
    Ok(items)
}

fn replace_entry(table: &mut TableModel, key: &CompareTerm, items: Vec<CompareTerm>) {
    let key_index = table.key_index;
    table
        .entries
        .retain(|e| entry_key(e, key_index).is_none_or(|k| !exact_equal(k, key)));
    table.entries.push(CompareTerm::Tuple(items));
}

fn apply_spec(items: &mut Vec<CompareTerm>, spec: &CompareTerm, key_index: u32) -> Result<(), u8> {
    let CompareTerm::Tuple(spec_items) = spec else {
        return Err(4);
    };
    if spec_items.len() != 2 {
        return Err(4);
    }
    let Some(pos) = immediate_int(&spec_items[0]) else {
        return Err(4);
    };
    let index = pos - 1;
    if index < 0 || index as usize >= items.len() || index as u32 == key_index {
        return Err(4);
    }
    items[index as usize] = spec_items[1].clone();
    Ok(())
}

fn apply_op(items: &mut Vec<CompareTerm>, op: &CompareTerm, key_index: u32) -> Result<i64, u8> {
    let CompareTerm::Tuple(op_items) = op else {
        return Err(4);
    };
    if op_items.len() != 2 && op_items.len() != 4 {
        return Err(4);
    }
    let (Some(pos), Some(delta)) = (immediate_int(&op_items[0]), immediate_int(&op_items[1]))
    else {
        return Err(4);
    };
    let index = pos - 1;
    if index < 0 || index as usize >= items.len() || index as u32 == key_index {
        return Err(4);
    }
    let Some(current) = immediate_int(&items[index as usize]) else {
        return Err(4);
    };
    let mut new_value = current + delta;
    if op_items.len() == 4 {
        let (Some(threshold), Some(setvalue)) =
            (immediate_int(&op_items[2]), immediate_int(&op_items[3]))
        else {
            return Err(4);
        };
        if (delta >= 0 && new_value > threshold) || (delta < 0 && new_value < threshold) {
            new_value = setvalue;
        }
    }
    // Counters are unboxed integers
    if immediate_int(&CompareTerm::Int(new_value)).is_none() {
        return Err(8);
    }
    items[index as usize] = CompareTerm::Int(new_value);
    Ok(new_value)
}

fn update_element_expected(
    table: &mut TableModel,
    key: &CompareTerm,
    spec: &CompareTerm,
    default: Option<&CompareTerm>,
) -> u8 {
    if !table.alive {
        return ETS_BAD_ACCESS;
    }
    let mut items = match lookup_or_default_items(table, key, default) {
        Ok(items) => items,
        Err(code) => return code,
    };
    let key_index = table.key_index;
    let specs: Vec<&CompareTerm> = match spec {
        CompareTerm::Tuple(_) => vec![spec],
        CompareTerm::List(_, _) => {
            let (heads, tail) = cons_cells(spec);
            if !matches!(tail, CompareTerm::Nil) {
                return 4;
            }
            heads
        }
        _ => return 4,
    };
    for one in specs {
        if let Err(code) = apply_spec(&mut items, one, key_index) {
            return code;
        }
    }
    replace_entry(table, key, items);
    ETS_OK
}

fn update_counter_expected(
    table: &mut TableModel,
    key: &CompareTerm,
    op: &CompareTerm,
    default: Option<&CompareTerm>,
) -> EtsResult {
    if !table.alive {
        return EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil);
    }
    let mut items = match lookup_or_default_items(table, key, default) {
        Ok(items) => items,
        Err(code) => return EtsResult::WithRet(code, CompareTerm::Nil),
    };
    let key_index = table.key_index;
    let ret = match op {
        CompareTerm::Int(_delta) => {
            // Integer-increment form targets the element after the key.
            let Some(delta) = immediate_int(op) else {
                return EtsResult::WithRet(4, CompareTerm::Nil);
            };
            let index = key_index as usize + 1;
            if index >= items.len() {
                return EtsResult::WithRet(4, CompareTerm::Nil);
            }
            let Some(current) = immediate_int(&items[index]) else {
                return EtsResult::WithRet(4, CompareTerm::Nil);
            };
            let new_value = current + delta;
            // Counters are unboxed integers
            if immediate_int(&CompareTerm::Int(new_value)).is_none() {
                return EtsResult::WithRet(8, CompareTerm::Nil);
            }
            items[index] = CompareTerm::Int(new_value);
            CompareTerm::Int(new_value)
        }
        CompareTerm::Tuple(_) => match apply_op(&mut items, op, key_index) {
            Ok(value) => CompareTerm::Int(value),
            Err(code) => return EtsResult::WithRet(code, CompareTerm::Nil),
        },
        CompareTerm::List(_, _) => {
            let (heads, tail) = cons_cells(op);
            if !matches!(tail, CompareTerm::Nil) {
                return EtsResult::WithRet(4, CompareTerm::Nil);
            }
            let mut values = Vec::new();
            for one in heads {
                match apply_op(&mut items, one, key_index) {
                    Ok(value) => values.push(value),
                    Err(code) => return EtsResult::WithRet(code, CompareTerm::Nil),
                }
            }
            let value_terms: Vec<CompareTerm> = values.into_iter().map(CompareTerm::Int).collect();
            as_list(value_terms)
        }
        _ => return EtsResult::WithRet(4, CompareTerm::Nil),
    };
    replace_entry(table, key, items);
    EtsResult::WithRet(ETS_OK, ret)
}

fn lookup_element_expected(
    table: &TableModel,
    key: &CompareTerm,
    index_term: &CompareTerm,
) -> EtsResult {
    let Some(pos) = immediate_int(index_term) else {
        return EtsResult::WithRet(ETS_BAD_INDEX, CompareTerm::Nil);
    };
    if pos < 1 {
        return EtsResult::WithRet(ETS_BAD_INDEX, CompareTerm::Nil);
    }
    if !table.alive {
        return EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil);
    }
    let idx = (pos - 1) as usize;
    let matched: Vec<&CompareTerm> = matching(table, key);
    if matched.is_empty() {
        return EtsResult::WithRet(ETS_TUPLE_NOT_EXISTS, CompareTerm::Nil);
    }
    let mut elements = Vec::new();
    for entry in &matched {
        match entry {
            CompareTerm::Tuple(items) if idx < items.len() => {
                elements.push(items[idx].clone());
            }
            _ => return EtsResult::WithRet(ETS_BAD_INDEX, CompareTerm::Nil),
        }
    }
    let ret = if matches!(table.table_type, 2 | 3) {
        as_list(elements)
    } else {
        elements.into_iter().next().unwrap()
    };
    EtsResult::WithRet(ETS_OK, ret)
}

fn name_bytes(name: &CompareTerm) -> Vec<u8> {
    match name {
        CompareTerm::Atom(bytes) => bytes.clone(),
        _ => Vec::new(),
    }
}

fn insert_expected(table: &TableModel, entry: &CompareTerm, as_new: bool) -> u8 {
    if !table.alive {
        return ETS_BAD_ACCESS;
    }
    let Some(key) = entry_key(entry, table.key_index) else {
        return ETS_BAD_ENTRY;
    };
    if as_new
        && table
            .entries
            .iter()
            .any(|e| entry_key(e, table.key_index).is_some_and(|k| exact_equal(k, key)))
    {
        return ETS_KEY_EXISTS;
    }
    ETS_OK
}

fn apply_insert(table: &mut TableModel, entry: &CompareTerm) {
    let key = entry_key(entry, table.key_index).unwrap().clone();
    match table.table_type {
        2 => {
            // bag: exact duplicates are ignored
            if !table.entries.iter().any(|e| exact_equal(e, entry)) {
                table.entries.push(entry.clone());
            }
        }
        3 => table.entries.push(entry.clone()),
        _ => {
            // set / ordered_set: replace by key
            let key_index = table.key_index;
            table
                .entries
                .retain(|e| entry_key(e, key_index).is_none_or(|k| !exact_equal(k, &key)));
            table.entries.push(entry.clone());
        }
    }
}

fn assert_result_eq(actual: &EtsResult, expected: &EtsResult, op: &EtsOp, case: &EtsCase) {
    let equal = match (actual, expected) {
        (EtsResult::WithRet(a_code, a_ret), EtsResult::WithRet(e_code, e_ret)) => {
            a_code == e_code && exact_equal(a_ret, e_ret)
        }
        _ => actual == expected,
    };
    assert!(
        equal,
        "op={op:?} actual={actual:?} expected={expected:?} case={case:?}"
    );
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

#[test]
fn ets_table_type_semantics() {
    let entry_a = tuple(vec![CompareTerm::Int(1), atom("a")]);
    let entry_b = tuple(vec![CompareTerm::Int(1), atom("b")]);
    let mut ops = Vec::new();
    for table_type in [0u8, 2, 3] {
        let slot = (ops
            .iter()
            .filter(|op| matches!(op, EtsOp::Create { .. }))
            .count()) as u8;
        ops.push(EtsOp::Create {
            name: atom("t"),
            named: false,
            table_type,
            access: 1,
            key_index: 0,
        });
        ops.push(EtsOp::Insert {
            slot,
            entry: entry_a.clone(),
            as_new: false,
        });
        ops.push(EtsOp::Insert {
            slot,
            entry: entry_a.clone(),
            as_new: false,
        });
        ops.push(EtsOp::Insert {
            slot,
            entry: entry_b.clone(),
            as_new: false,
        });
        ops.push(EtsOp::Lookup {
            slot,
            key: CompareTerm::Int(1),
        });
    }
    // set: [b]; bag: [a, b] (duplicate a ignored);
    // duplicate_bag: [a, a, b].
    let expected: Vec<Vec<CompareTerm>> = vec![
        vec![entry_b.clone()],
        vec![entry_a.clone(), entry_b.clone()],
        vec![entry_a.clone(), entry_a.clone(), entry_b.clone()],
    ];
    let results = run_ops(&EtsCase { ops: ops.clone() });
    let mut next_ref = 1u64;
    let mut lookup_idx = 0usize;
    for (op, actual) in ops.iter().zip(results.iter()) {
        match op {
            EtsOp::Create { .. } => {
                assert_eq!(actual, &EtsResult::WithRet(ETS_OK, CompareTerm::Ref(next_ref)));
                next_ref += 1;
            }
            EtsOp::Insert { .. } => {
                assert_eq!(actual, &EtsResult::Code(ETS_OK));
            }
            EtsOp::Lookup { .. } => {
                assert_eq!(
                    actual,
                    &EtsResult::WithRet(ETS_OK, as_list(expected[lookup_idx].clone()))
                );
                lookup_idx += 1;
            }
            other => panic!("unexpected op {other:?}"),
        }
    }
    assert_eq!(lookup_idx, expected.len());
}

#[test]
fn ets_named_table_and_deleted_table_access() {
    let ops = vec![
        EtsOp::Create {
            name: atom("named_t"),
            named: true,
            table_type: 0,
            access: 2,
            key_index: 0,
        },
        EtsOp::Create {
            name: atom("named_t"),
            named: true,
            table_type: 0,
            access: 2,
            key_index: 0,
        },
        EtsOp::Insert {
            slot: 0,
            entry: tuple(vec![CompareTerm::Int(1)]),
            as_new: true,
        },
        EtsOp::Insert {
            slot: 0,
            entry: tuple(vec![CompareTerm::Int(1), atom("x")]),
            as_new: true,
        },
        EtsOp::DeleteTable { slot: 0 },
        EtsOp::Lookup {
            slot: 0,
            key: CompareTerm::Int(1),
        },
        EtsOp::Create {
            name: atom("named_t"),
            named: true,
            table_type: 0,
            access: 2,
            key_index: 0,
        },
    ];
    let results = run_ops(&EtsCase { ops });
    assert_eq!(
        results[0],
        EtsResult::WithRet(ETS_OK, CompareTerm::Atom(b"named_t".to_vec())),
        "named create returns the name atom"
    );
    assert_eq!(
        results[1],
        EtsResult::WithRet(ETS_TABLE_NAME_EXISTS, CompareTerm::Nil)
    );
    assert_eq!(
        results[2],
        EtsResult::Code(ETS_OK),
        "first insert_new succeeds"
    );
    assert_eq!(
        results[3],
        EtsResult::Code(ETS_KEY_EXISTS),
        "insert_new on existing key"
    );
    assert_eq!(results[4], EtsResult::Code(ETS_OK));
    assert_eq!(
        results[5],
        EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
    );
    assert_eq!(
        results[6],
        EtsResult::WithRet(ETS_OK, CompareTerm::Atom(b"named_t".to_vec())),
        "name reusable after delete"
    );
}

#[test]
fn ets_update_element_and_counter() {
    let counter =
        |slot: u8, key: i64, op: CompareTerm, default: Option<CompareTerm>| EtsOp::UpdateCounter {
            slot,
            key: CompareTerm::Int(key),
            op,
            default,
        };
    let ops = vec![
        EtsOp::Create {
            name: atom("counters"),
            named: false,
            table_type: 0,
            access: 1,
            key_index: 0,
        },
        // Default-tuple insert via update_counter with an integer increment
        // targeting element 2 (key_index + 1): {k, 41} + 1 = {k, 42}.
        counter(
            0,
            7,
            CompareTerm::Int(1),
            Some(tuple(vec![CompareTerm::Int(0), CompareTerm::Int(41)])),
        ),
        EtsOp::Lookup {
            slot: 0,
            key: CompareTerm::Int(7),
        },
        // update_element replaces element 2.
        EtsOp::UpdateElement {
            slot: 0,
            key: CompareTerm::Int(7),
            spec: tuple(vec![CompareTerm::Int(2), CompareTerm::Int(100)]),
            default: None,
        },
        EtsOp::Lookup {
            slot: 0,
            key: CompareTerm::Int(7),
        },
        // Specs may not touch the key position (1).
        EtsOp::UpdateElement {
            slot: 0,
            key: CompareTerm::Int(7),
            spec: tuple(vec![CompareTerm::Int(1), CompareTerm::Int(0)]),
            default: None,
        },
        // Threshold form: 100 + 5 > 104? No: stays 105... value becomes 105.
        counter(
            0,
            7,
            tuple(vec![
                CompareTerm::Int(2),
                CompareTerm::Int(5),
                CompareTerm::Int(104),
                CompareTerm::Int(0),
            ]),
            None,
        ),
        // A boxed (non-immediate) increment is rejected as a bad entry
        // before any addition happens.
        counter(
            0,
            7,
            CompareTerm::Tuple(vec![CompareTerm::Int(2), CompareTerm::Int(i64::MAX)]),
            None,
        ),
    ];
    let results = run_ops(&EtsCase { ops });
    assert_eq!(results[0], EtsResult::WithRet(ETS_OK, CompareTerm::Ref(1)));
    assert_eq!(results[1], EtsResult::WithRet(ETS_OK, CompareTerm::Int(42)));
    assert_eq!(
        results[2],
        EtsResult::WithRet(
            ETS_OK,
            as_list(vec![tuple(vec![CompareTerm::Int(7), CompareTerm::Int(42)])])
        )
    );
    assert_eq!(results[3], EtsResult::Code(ETS_OK));
    assert_eq!(
        results[4],
        EtsResult::WithRet(
            ETS_OK,
            as_list(vec![tuple(vec![
                CompareTerm::Int(7),
                CompareTerm::Int(100)
            ])])
        )
    );
    assert_eq!(results[5], EtsResult::Code(4), "key position is immutable");
    assert_eq!(results[6], EtsResult::WithRet(ETS_OK, CompareTerm::Int(0)));
    assert_eq!(results[7], EtsResult::WithRet(4, CompareTerm::Nil));
}

struct TwoProcTable {
    owner: u8,
    access: u8,
    table_type: u8,
    key_index: u32,
    named: bool,
    name: Vec<u8>,
    alive: bool,
    entries: Vec<CompareTerm>,
}

impl TwoProcTable {
    fn as_table_model(&self) -> TableModel {
        TableModel {
            table_type: self.table_type,
            key_index: self.key_index,
            named: self.named,
            name: self.name.clone(),
            alive: self.alive,
            entries: self.entries.clone(),
        }
    }
    fn can_read(&self, proc: u8) -> bool {
        self.alive && (self.access != 0 || self.owner == proc)
    }
    fn can_write(&self, proc: u8) -> bool {
        self.alive && (self.access == 2 || self.owner == proc)
    }
    fn can_delete(&self, proc: u8) -> bool {
        self.alive && (self.access == 2 || self.owner == proc)
    }
}

#[ephyra::test(gen = atomvm_ephyra::ets_two_proc_cases())]
fn ets_two_process_and_batch_matches_model(case: atomvm_ephyra::EtsTwoProcCase) {
    use atomvm_ephyra::EtsTwoProcOp;
    let encoded = atomvm_ephyra::encode_ets_two_proc_ops(&case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_ets_two_proc_run(
                encoded.as_ptr(),
                encoded.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "ets_two_proc shim failed: {case:?}"
    );
    out.truncate(out_len);

    let term_bytes = std::mem::size_of::<usize>();
    let mut tables: Vec<TwoProcTable> = Vec::new();
    let mut next_ref = 1u64;
    let mut pos = 0usize;

    let resolve_slot = |tables: &[TwoProcTable], slot: usize| -> Option<usize> {
        let t = &tables[slot];
        if !t.named {
            Some(slot)
        } else {
            tables.iter().position(|cand| cand.alive && cand.named && cand.name == t.name)
        }
    };

    for (step, op) in case.ops.iter().enumerate() {
        match op {
            EtsTwoProcOp::Create {
                proc,
                name,
                named,
                table_type,
                access,
                key_index,
            } => {
                let code = out[pos];
                pos += 1;
                let (ret, used) = parse_compare_desc_prefix(&out[pos..]).expect("create ret");
                pos += used;
                let dup = *named && tables.iter().any(|t| t.alive && t.named && t.name == *name);
                if dup {
                    assert_eq!((code, ret), (ETS_TABLE_NAME_EXISTS, CompareTerm::Nil), "step={step}");
                } else {
                    let ticks = next_ref;
                    next_ref += 1;
                    let exp_ret = if *named {
                        CompareTerm::Atom(name.clone())
                    } else {
                        CompareTerm::Ref(ticks)
                    };
                    assert_eq!((code, ret), (ETS_OK, exp_ret), "step={step}");
                    tables.push(TwoProcTable {
                        owner: *proc,
                        access: *access,
                        table_type: *table_type,
                        key_index: *key_index,
                        named: *named,
                        name: name.clone(),
                        alive: true,
                        entries: Vec::new(),
                    });
                }
            }
            EtsTwoProcOp::Insert {
                proc,
                slot,
                entry,
                as_new,
            } => {
                let code = out[pos];
                pos += 1;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => ETS_BAD_ACCESS,
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if !t.can_write(*proc) {
                            ETS_BAD_ACCESS
                        } else {
                            let mut m = t.as_table_model();
                            let r = insert_expected(&m, entry, *as_new);
                            if r == ETS_OK {
                                apply_insert(&mut m, entry);
                                t.entries = m.entries;
                            }
                            r
                        }
                    }
                };
                assert_eq!(code, exp, "insert step={step} op={op:?}");
            }
            EtsTwoProcOp::InsertMany {
                proc,
                slot,
                entries,
                improper_tail,
                as_new,
            } => {
                let code = out[pos];
                pos += 1;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => ETS_BAD_ACCESS,
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if !t.can_write(*proc) {
                            ETS_BAD_ACCESS
                        } else if entries.is_empty() && improper_tail.is_none() {
                            ETS_OK
                        } else if entries
                            .iter()
                            .any(|e| entry_key(e, t.key_index).is_none())
                            || improper_tail.is_some()
                        {
                            ETS_BAD_ENTRY
                        } else if *as_new
                            && entries.iter().any(|e| {
                                let k = entry_key(e, t.key_index).unwrap();
                                t.entries
                                    .iter()
                                    .any(|old| entry_key(old, t.key_index).is_some_and(|ok| exact_equal(ok, k)))
                            })
                        {
                            ETS_KEY_EXISTS
                        } else {
                            let mut m = t.as_table_model();
                            for e in entries {
                                apply_insert(&mut m, e);
                            }
                            t.entries = m.entries;
                            ETS_OK
                        }
                    }
                };
                assert_eq!(code, exp, "insert_many step={step} op={op:?}");
            }
            EtsTwoProcOp::Lookup { proc, slot, key } => {
                let code = out[pos];
                pos += 1;
                let (ret, used) = parse_compare_desc_prefix(&out[pos..]).expect("lookup ret");
                pos += used;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil),
                    Some(idx) => {
                        let t = &tables[idx];
                        let m = t.as_table_model();
                        if !t.can_read(*proc) {
                            EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
                        } else {
                            let found: Vec<CompareTerm> = matching(&m, key).into_iter().cloned().collect();
                            if found.is_empty() {
                                EtsResult::WithRet(ETS_TUPLE_NOT_EXISTS, CompareTerm::Nil)
                            } else {
                                EtsResult::WithRet(ETS_OK, as_list(found))
                            }
                        }
                    }
                };
                let act = EtsResult::WithRet(code, normalize_external(ret));
                assert!(
                    matches!((&act, &exp), (EtsResult::WithRet(a, ar), EtsResult::WithRet(e, er)) if a == e && exact_equal(ar, er)),
                    "lookup step={step} act={act:?} exp={exp:?}"
                );
            }
            EtsTwoProcOp::Take { proc, slot, key } => {
                let code = out[pos];
                pos += 1;
                let (ret, used) = parse_compare_desc_prefix(&out[pos..]).expect("take ret");
                pos += used;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil),
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if !t.can_write(*proc) {
                            EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
                        } else {
                            let m = t.as_table_model();
                            let found: Vec<CompareTerm> = matching(&m, key).into_iter().cloned().collect();
                            if found.is_empty() {
                                EtsResult::WithRet(ETS_TUPLE_NOT_EXISTS, CompareTerm::Nil)
                            } else {
                                let ki = t.key_index;
                                t.entries.retain(|e| entry_key(e, ki).is_none_or(|k| !exact_equal(k, key)));
                                EtsResult::WithRet(ETS_OK, as_list(found))
                            }
                        }
                    }
                };
                let act = EtsResult::WithRet(code, normalize_external(ret));
                assert!(
                    matches!((&act, &exp), (EtsResult::WithRet(a, ar), EtsResult::WithRet(e, er)) if a == e && exact_equal(ar, er)),
                    "take step={step} act={act:?} exp={exp:?}"
                );
            }
            EtsTwoProcOp::Member { proc, slot, key } => {
                let code = out[pos];
                pos += 1;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => ETS_BAD_ACCESS,
                    Some(idx) => {
                        let t = &tables[idx];
                        let m = t.as_table_model();
                        if !t.can_read(*proc) {
                            ETS_BAD_ACCESS
                        } else if matching(&m, key).is_empty() {
                            ETS_TUPLE_NOT_EXISTS
                        } else {
                            ETS_OK
                        }
                    }
                };
                assert_eq!(code, exp, "member step={step}");
            }
            EtsTwoProcOp::Delete { proc, slot, key } => {
                let code = out[pos];
                pos += 1;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => ETS_BAD_ACCESS,
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if !t.can_write(*proc) {
                            ETS_BAD_ACCESS
                        } else {
                            let ki = t.key_index;
                            t.entries.retain(|e| entry_key(e, ki).is_none_or(|k| !exact_equal(k, key)));
                            ETS_OK
                        }
                    }
                };
                assert_eq!(code, exp, "delete step={step}");
            }
            EtsTwoProcOp::DeleteTable { proc, slot } => {
                let code = out[pos];
                pos += 1;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => ETS_BAD_ACCESS,
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if t.can_delete(*proc) {
                            t.alive = false;
                            ETS_OK
                        } else {
                            ETS_BAD_ACCESS
                        }
                    }
                };
                assert_eq!(code, exp, "delete_table step={step}");
            }
            EtsTwoProcOp::DeleteOwnedTables { proc } => {
                for t in tables.iter_mut() {
                    if t.alive && t.owner == *proc {
                        t.alive = false;
                    }
                }
            }
            EtsTwoProcOp::CheckRefc => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                let expected: u64 = tables
                    .iter()
                    .filter(|t| t.alive)
                    .flat_map(|t| t.entries.iter())
                    .map(|e| atomvm_ephyra::compare_term_refc_count(e, term_bytes))
                    .sum();
                assert_eq!(actual, expected, "check_refc step={step} case={case:?}");
            }
            EtsTwoProcOp::UpdateCounter {
                proc,
                slot,
                key,
                op: uop,
                default,
            } => {
                let code = out[pos];
                pos += 1;
                let (ret, used) = parse_compare_desc_prefix(&out[pos..]).expect("uc ret");
                pos += used;
                let exp = match resolve_slot(&tables, *slot as usize) {
                    None => EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil),
                    Some(idx) => {
                        let t = &mut tables[idx];
                        if !t.can_write(*proc) {
                            EtsResult::WithRet(ETS_BAD_ACCESS, CompareTerm::Nil)
                        } else {
                            let mut m = t.as_table_model();
                            let r = update_counter_expected(&mut m, key, uop, default.as_ref());
                            t.entries = m.entries;
                            r
                        }
                    }
                };
                let act = EtsResult::WithRet(code, normalize_external(ret));
                assert!(
                    matches!((&act, &exp), (EtsResult::WithRet(a, ar), EtsResult::WithRet(e, er)) if a == e && exact_equal(ar, er)),
                    "update_counter step={step} act={act:?} exp={exp:?}"
                );
            }
        }
    }
    assert_eq!(pos, out.len());
}

#[test]
fn ets_overflow_boundaries_and_multi_op_atomicity() {
    let bits = usize::BITS - 5;
    let max_immed = (1i64 << bits) - 1;
    let min_immed = -(1i64 << bits);
    let ops = vec![
        EtsOp::Create {
            name: atom("ovf"),
            named: false,
            table_type: 0,
            access: 2,
            key_index: 0,
        },
        EtsOp::Insert {
            slot: 0,
            entry: tuple(vec![
                CompareTerm::Int(1),
                CompareTerm::Int(max_immed),
                CompareTerm::Int(min_immed),
            ]),
            as_new: false,
        },
        // Integer increment overflow on element 2
        EtsOp::UpdateCounter {
            slot: 0,
            key: CompareTerm::Int(1),
            op: CompareTerm::Int(1),
            default: None,
        },
        // Tuple op overflow on max_immed + 1
        EtsOp::UpdateCounter {
            slot: 0,
            key: CompareTerm::Int(1),
            op: tuple(vec![CompareTerm::Int(2), CompareTerm::Int(1)]),
            default: None,
        },
        // Tuple op underflow on min_immed - 1
        EtsOp::UpdateCounter {
            slot: 0,
            key: CompareTerm::Int(1),
            op: tuple(vec![CompareTerm::Int(3), CompareTerm::Int(-1)]),
            default: None,
        },
        // Multi-op list where second op overflows: element 2 must remain unchanged!
        EtsOp::Insert {
            slot: 0,
            entry: tuple(vec![
                CompareTerm::Int(2),
                CompareTerm::Int(10),
                CompareTerm::Int(max_immed),
            ]),
            as_new: false,
        },
        EtsOp::UpdateCounter {
            slot: 0,
            key: CompareTerm::Int(2),
            op: CompareTerm::List(
                vec![
                    tuple(vec![CompareTerm::Int(2), CompareTerm::Int(1)]),
                    tuple(vec![CompareTerm::Int(3), CompareTerm::Int(1)]),
                ],
                Box::new(CompareTerm::Nil),
            ),
            default: None,
        },
        EtsOp::Lookup {
            slot: 0,
            key: CompareTerm::Int(2),
        },
        // Multi-op list where second op is bad entry (non-int target)
        EtsOp::UpdateCounter {
            slot: 0,
            key: CompareTerm::Int(2),
            op: CompareTerm::List(
                vec![
                    tuple(vec![CompareTerm::Int(2), CompareTerm::Int(5)]),
                    tuple(vec![CompareTerm::Int(1), CompareTerm::Int(1)]),
                ],
                Box::new(CompareTerm::Nil),
            ),
            default: None,
        },
        EtsOp::Lookup {
            slot: 0,
            key: CompareTerm::Int(2),
        },
    ];
    let results = run_ops(&EtsCase { ops });
    assert_eq!(results[2], EtsResult::WithRet(8, CompareTerm::Nil));
    assert_eq!(results[3], EtsResult::WithRet(8, CompareTerm::Nil));
    assert_eq!(results[4], EtsResult::WithRet(8, CompareTerm::Nil));
    assert_eq!(results[6], EtsResult::WithRet(8, CompareTerm::Nil));
    assert_eq!(
        results[7],
        EtsResult::WithRet(
            ETS_OK,
            as_list(vec![tuple(vec![
                CompareTerm::Int(2),
                CompareTerm::Int(10),
                CompareTerm::Int(max_immed),
            ])])
        )
    );
    assert_eq!(results[8], EtsResult::WithRet(4, CompareTerm::Nil));
    assert_eq!(
        results[9],
        EtsResult::WithRet(
            ETS_OK,
            as_list(vec![tuple(vec![
                CompareTerm::Int(2),
                CompareTerm::Int(10),
                CompareTerm::Int(max_immed),
            ])])
        )
    );
}
