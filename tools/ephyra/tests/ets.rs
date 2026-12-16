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

#[derive(Debug, PartialEq)]
enum EtsResult {
    /// (code, ret term) for create/lookup/take; ret is Nil on failure.
    WithRet(u8, CompareTerm),
    Code(u8),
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
            EtsOp::Create { .. } | EtsOp::Lookup { .. } | EtsOp::Take { .. } => {
                let (ret, consumed) =
                    parse_compare_desc_prefix(&out[pos..]).expect("ret term must parse");
                pos += consumed;
                EtsResult::WithRet(code, ret)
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
                    if *named {
                        assert_eq!(
                            result,
                            &EtsResult::WithRet(ETS_OK, CompareTerm::Atom(name_bytes(name))),
                            "op={op:?}"
                        );
                    } else {
                        match result {
                            EtsResult::WithRet(ETS_OK, CompareTerm::Ref(_)) => {}
                            other => panic!("create expected Ok ref, got {other:?} op={op:?}"),
                        }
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
    let lookups: Vec<&EtsResult> = results
        .iter()
        .zip(ops.iter())
        .filter(|(_, op)| matches!(op, EtsOp::Lookup { .. }))
        .map(|(r, _)| r)
        .collect();
    for (actual, expected_entries) in lookups.iter().zip(expected.iter()) {
        assert_eq!(
            *actual,
            &EtsResult::WithRet(ETS_OK, as_list(expected_entries.clone()))
        );
    }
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
