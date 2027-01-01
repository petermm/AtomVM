//! Properties for the `term.h` inline predicates and conversions
//! (`term_is_*`, `term_list_length`, `term_conv_to_float`, `term_to_int64`,
//! `term_get_tuple_arity`) over descriptor-built terms.
//!
//! The subtle cases are the integer predicates: immediates are the i64
//! range shifted right by 4, so sign/uint8 predicates only see immediate
//! integers, boxed integers are the complement, and int32/int64 range
//! predicates span both representations. Descriptors can also build
//! function references and refc binaries, so those predicates are modeled
//! explicitly.

use atomvm_ephyra::{
    encode_external_port_desc, encode_process_ref_desc, encode_resource_ref_desc,
    encode_term_query_ops, encode_unresolved_fun_desc, ffi, term_query_cases, CompareTerm,
    TermQueryCase, TermQueryOp, TQ_IS_ANY_INTEGER, TQ_IS_ANY_NEG_INTEGER,
    TQ_IS_ANY_NON_NEG_INTEGER, TQ_IS_ANY_POS_INTEGER, TQ_IS_ATOM, TQ_IS_BINARY, TQ_IS_BITSTRING,
    TQ_IS_BOXED, TQ_IS_BOXED_INTEGER, TQ_IS_CATCH_LABEL, TQ_IS_EXTERNAL, TQ_IS_EXTERNAL_FUN,
    TQ_IS_EXTERNAL_PID, TQ_IS_EXTERNAL_PORT, TQ_IS_EXTERNAL_REFERENCE, TQ_IS_FLOAT, TQ_IS_FUN,
    TQ_IS_FUNCTION, TQ_IS_HEAP_BINARY, TQ_IS_INT, TQ_IS_INT32, TQ_IS_INT64, TQ_IS_INTEGER,
    TQ_IS_LIST, TQ_IS_LOCAL_PID, TQ_IS_LOCAL_PID_OR_PORT, TQ_IS_LOCAL_PORT, TQ_IS_LOCAL_REFERENCE,
    TQ_IS_MAP, TQ_IS_NEG_BOXED_INTEGER, TQ_IS_NEG_INT, TQ_IS_NIL, TQ_IS_NONEMPTY_LIST,
    TQ_IS_NON_NEG_INT, TQ_IS_PID, TQ_IS_PORT, TQ_IS_POS_BOXED_INTEGER, TQ_IS_POS_INT,
    TQ_IS_PROCESS_REFERENCE, TQ_IS_REFERENCE, TQ_IS_REFC_BINARY, TQ_IS_RESOURCE_REFERENCE,
    TQ_IS_SUB_BINARY, TQ_IS_TUPLE, TQ_IS_UINT8,
};

const IMMEDIATE_MIN: i64 = -(1i64 << 59);
const IMMEDIATE_MAX: i64 = (1i64 << 59) - 1;

fn is_immediate(value: i64) -> bool {
    (IMMEDIATE_MIN..=IMMEDIATE_MAX).contains(&value)
}

#[derive(Debug, PartialEq, Eq)]
enum QueryResult {
    Bool(bool),
    ListLength(u64, u64),
    Bits(u64),
    Arity(i64),
}

fn run_ops(case: &TermQueryCase) -> Vec<QueryResult> {
    let ops = encode_term_query_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_term_query_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "term query shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            TermQueryOp::Predicate { .. } => {
                let v = out[pos];
                pos += 1;
                QueryResult::Bool(v != 0)
            }
            TermQueryOp::ListLength { .. } => {
                let len = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                let proper = u64::from_le_bytes(out[pos + 8..pos + 16].try_into().unwrap());
                pos += 16;
                QueryResult::ListLength(len, proper)
            }
            TermQueryOp::ConvToFloat { .. }
            | TermQueryOp::ToInt64 { .. }
            | TermQueryOp::ToInt32 { .. }
            | TermQueryOp::ToUint32 { .. }
            | TermQueryOp::ToUint64 { .. }
            | TermQueryOp::MaybeUnboxInt64 { .. } => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                QueryResult::Bits(v)
            }
            TermQueryOp::TupleArity { .. } => {
                let v = i64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                QueryResult::Arity(v)
            }
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

fn predicate(kind: u8, term: &CompareTerm) -> bool {
    match term {
        CompareTerm::Nil => matches!(kind, TQ_IS_NIL | TQ_IS_LIST),
        CompareTerm::Int(value) => {
            let immediate = is_immediate(*value);
            match kind {
                TQ_IS_INT | TQ_IS_INTEGER => immediate,
                TQ_IS_UINT8 => immediate && (0..=255).contains(value),
                TQ_IS_BOXED_INTEGER => !immediate,
                TQ_IS_ANY_INTEGER | TQ_IS_INT64 => true,
                TQ_IS_INT32 => i32::try_from(*value).is_ok(),
                TQ_IS_NON_NEG_INT => immediate && *value >= 0,
                TQ_IS_POS_INT => immediate && *value > 0,
                TQ_IS_NEG_INT => immediate && *value < 0,
                TQ_IS_POS_BOXED_INTEGER => !immediate && *value > 0,
                TQ_IS_NEG_BOXED_INTEGER => !immediate && *value < 0,
                TQ_IS_ANY_POS_INTEGER => *value > 0,
                TQ_IS_ANY_NEG_INTEGER => *value < 0,
                TQ_IS_ANY_NON_NEG_INTEGER => *value >= 0,
                TQ_IS_BOXED => !immediate,
                _ => false,
            }
        }
        CompareTerm::BigInt { neg, .. } => matches!(
            kind,
            TQ_IS_BOXED | TQ_IS_BOXED_INTEGER | TQ_IS_ANY_INTEGER
        ) || (kind == TQ_IS_POS_BOXED_INTEGER && !neg)
            || (kind == TQ_IS_NEG_BOXED_INTEGER && *neg)
            || (kind == TQ_IS_ANY_POS_INTEGER && !neg)
            || (kind == TQ_IS_ANY_NEG_INTEGER && *neg)
            || (kind == TQ_IS_ANY_NON_NEG_INTEGER && !neg),
        CompareTerm::Float(_) => matches!(kind, TQ_IS_FLOAT | TQ_IS_BOXED),
        CompareTerm::Atom(_) => matches!(kind, TQ_IS_ATOM),
        CompareTerm::Ref(_) => {
            matches!(kind, TQ_IS_LOCAL_REFERENCE | TQ_IS_REFERENCE | TQ_IS_BOXED)
        }
        CompareTerm::Pid(_) => {
            matches!(kind, TQ_IS_LOCAL_PID | TQ_IS_PID | TQ_IS_LOCAL_PID_OR_PORT)
        }
        CompareTerm::Port(_) => {
            matches!(
                kind,
                TQ_IS_LOCAL_PORT | TQ_IS_PORT | TQ_IS_LOCAL_PID_OR_PORT
            )
        }
        CompareTerm::Binary(bytes) => {
            let term_bytes = std::mem::size_of::<usize>();
            let refc_min = if term_bytes == 8 { 64 } else { 32 };
            let heap_binary = bytes.len() < refc_min;
            matches!(kind, TQ_IS_BITSTRING | TQ_IS_BINARY | TQ_IS_BOXED)
                || (kind == TQ_IS_HEAP_BINARY && heap_binary)
                || (kind == TQ_IS_REFC_BINARY && !heap_binary)
        }
        CompareTerm::Bitstring { .. } => {
            matches!(kind, TQ_IS_BITSTRING | TQ_IS_SUB_BINARY | TQ_IS_BOXED)
        }
        CompareTerm::Tuple(_) => matches!(kind, TQ_IS_TUPLE | TQ_IS_BOXED),
        CompareTerm::List(_, _) => matches!(kind, TQ_IS_NONEMPTY_LIST | TQ_IS_LIST),
        CompareTerm::Map(_) => matches!(kind, TQ_IS_MAP | TQ_IS_BOXED),
        CompareTerm::Fun(_) => {
            matches!(kind, TQ_IS_FUNCTION | TQ_IS_FUN | TQ_IS_EXTERNAL_FUN | TQ_IS_BOXED)
        }
        CompareTerm::DistHandle | CompareTerm::Record { .. } => matches!(kind, TQ_IS_BOXED),
        CompareTerm::ExternalPid => {
            matches!(kind, TQ_IS_PID | TQ_IS_EXTERNAL | TQ_IS_EXTERNAL_PID | TQ_IS_BOXED)
        }
        CompareTerm::ExternalRef => matches!(
            kind,
            TQ_IS_REFERENCE | TQ_IS_EXTERNAL | TQ_IS_EXTERNAL_REFERENCE | TQ_IS_BOXED
        ),
    }
}

fn expected(op: &TermQueryOp) -> QueryResult {
    match op {
        TermQueryOp::Predicate { kind, term } => QueryResult::Bool(predicate(*kind, term)),
        TermQueryOp::ListLength { term } => {
            let mut len = 0u64;
            let mut current = term;
            while let CompareTerm::List(heads, tail) = current {
                len += heads.len() as u64;
                current = tail;
            }
            QueryResult::ListLength(len, u64::from(matches!(current, CompareTerm::Nil)))
        }
        TermQueryOp::ConvToFloat { term } => {
            let value = match term {
                CompareTerm::Int(v) => *v as f64,
                CompareTerm::BigInt { neg, digits } => atomvm_ephyra::big::Big {
                    neg: *neg,
                    mag: digits.clone(),
                }
                .to_f64(),
                CompareTerm::Float(bits) => f64::from_bits(*bits),
                _ => unreachable!("generator restricts conv terms to numbers"),
            };
            QueryResult::Bits(value.to_bits())
        }
        TermQueryOp::ToInt64 { term } | TermQueryOp::MaybeUnboxInt64 { term } => match term {
            CompareTerm::Int(v) => QueryResult::Bits(*v as u64),
            _ => unreachable!("generator restricts to_int64 terms to ints"),
        },
        TermQueryOp::ToInt32 { term } => match term {
            CompareTerm::Int(v) => QueryResult::Bits((*v as i32) as i64 as u64),
            _ => unreachable!(),
        },
        TermQueryOp::ToUint32 { term } => match term {
            CompareTerm::Int(v) => QueryResult::Bits(*v as u32 as u64),
            _ => unreachable!(),
        },
        TermQueryOp::ToUint64 { term } => match term {
            CompareTerm::Int(v) => QueryResult::Bits(*v as u64),
            CompareTerm::BigInt { digits, .. } => {
                QueryResult::Bits((digits[0] as u64) | ((digits[1] as u64) << 32))
            }
            _ => unreachable!(),
        },
        TermQueryOp::TupleArity { term } => match term {
            CompareTerm::Tuple(items) => QueryResult::Arity(items.len() as i64),
            _ => unreachable!("generator restricts arity terms to tuples"),
        },
    }
}

#[ephyra::test(gen = term_query_cases())]
fn term_queries_match_model(case: TermQueryCase) {
    let results = run_ops(&case);
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        assert_eq!(actual, &expected(op), "op={op:?} case={case:?}");
    }
}

fn int(value: i64) -> CompareTerm {
    CompareTerm::Int(value)
}

#[test]
fn function_predicates_match_model() {
    for term in [CompareTerm::Fun(0), CompareTerm::Fun(4)] {
        let ops = (0..=TQ_IS_MAP)
            .map(|kind| TermQueryOp::Predicate {
                kind,
                term: term.clone(),
            })
            .collect::<Vec<_>>();
        let case = TermQueryCase { ops };
        let results = run_ops(&case);
        for (op, actual) in case.ops.iter().zip(results.iter()) {
            assert_eq!(actual, &expected(op), "op={op:?}");
        }
    }
}

#[test]
fn integer_predicate_boundaries() {
    let terms = [
        int(0),
        int(255),
        int(256),
        int(-1),
        int(IMMEDIATE_MAX),
        int(IMMEDIATE_MAX + 1),
        int(IMMEDIATE_MIN),
        int(IMMEDIATE_MIN - 1),
        int(i32::MAX as i64),
        int(i32::MAX as i64 + 1),
        int(i64::MIN),
        int(i64::MAX),
    ];
    let mut ops = Vec::new();
    for term in &terms {
        for kind in [
            TQ_IS_INT,
            TQ_IS_BOXED_INTEGER,
            TQ_IS_ANY_INTEGER,
            TQ_IS_UINT8,
            TQ_IS_INT32,
            TQ_IS_INT64,
            TQ_IS_NON_NEG_INT,
            TQ_IS_POS_INT,
            TQ_IS_NEG_INT,
            TQ_IS_POS_BOXED_INTEGER,
            TQ_IS_NEG_BOXED_INTEGER,
        ] {
            ops.push(TermQueryOp::Predicate {
                kind,
                term: term.clone(),
            });
        }
        ops.push(TermQueryOp::ToInt64 { term: term.clone() });
        ops.push(TermQueryOp::ConvToFloat { term: term.clone() });
    }
    let case = TermQueryCase { ops };
    let results = run_ops(&case);
    // Spot-check the boundary semantics explicitly (the model loop below
    // verifies every result).
    for (op, actual) in case.ops.iter().zip(results.iter()) {
        assert_eq!(actual, &expected(op), "op={op:?}");
    }
    // 2^53+1 rounds to 2^53 as a double.
    let case = TermQueryCase {
        ops: vec![TermQueryOp::ConvToFloat {
            term: int((1i64 << 53) + 1),
        }],
    };
    assert_eq!(
        run_ops(&case)[0],
        QueryResult::Bits(((1i64 << 53) as f64).to_bits())
    );
}

#[test]
fn structural_predicates_and_list_length() {
    let list = CompareTerm::List(vec![int(1), int(2)], Box::new(CompareTerm::Nil));
    let improper = CompareTerm::List(vec![int(1)], Box::new(int(2)));
    let case = TermQueryCase {
        ops: vec![
            TermQueryOp::ListLength { term: list.clone() },
            TermQueryOp::ListLength { term: improper },
            TermQueryOp::ListLength {
                term: CompareTerm::Nil,
            },
            TermQueryOp::ListLength { term: int(5) },
            TermQueryOp::Predicate {
                kind: TQ_IS_LIST,
                term: list,
            },
            TermQueryOp::Predicate {
                kind: TQ_IS_NONEMPTY_LIST,
                term: CompareTerm::Nil,
            },
            TermQueryOp::TupleArity {
                term: CompareTerm::Tuple(vec![]),
            },
            TermQueryOp::TupleArity {
                term: CompareTerm::Tuple(vec![int(1), int(2), int(3)]),
            },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], QueryResult::ListLength(2, 1));
    assert_eq!(results[1], QueryResult::ListLength(1, 0));
    assert_eq!(results[2], QueryResult::ListLength(0, 1));
    assert_eq!(results[3], QueryResult::ListLength(0, 0));
    assert_eq!(results[4], QueryResult::Bool(true));
    assert_eq!(results[5], QueryResult::Bool(false));
    assert_eq!(results[6], QueryResult::Arity(0));
    assert_eq!(results[7], QueryResult::Arity(3));
}

#[test]
fn term_inline_helpers() {
    assert_eq!(unsafe { ffi::avm_shim_term_inline_helpers_run() }, 0);
}

#[test]
fn external_and_catch_label_predicates_match_model() {
    for term in [CompareTerm::ExternalPid, CompareTerm::ExternalRef] {
        let ops = (0..=TQ_IS_MAP)
            .map(|kind| TermQueryOp::Predicate {
                kind,
                term: term.clone(),
            })
            .collect::<Vec<_>>();
        let case = TermQueryCase { ops };
        let results = run_ops(&case);
        for (op, actual) in case.ops.iter().zip(results.iter()) {
            assert_eq!(actual, &expected(op), "op={op:?}");
        }
    }
    let catch_ops = vec![
        TermQueryOp::Predicate {
            kind: TQ_IS_CATCH_LABEL,
            term: int(0),
        },
        TermQueryOp::Predicate {
            kind: TQ_IS_CATCH_LABEL,
            term: CompareTerm::Atom(b"ok".to_vec()),
        },
        TermQueryOp::Predicate {
            kind: TQ_IS_CATCH_LABEL,
            term: CompareTerm::ExternalPid,
        },
    ];
    assert_eq!(
        run_ops(&TermQueryCase { ops: catch_ops }),
        vec![
            QueryResult::Bool(false),
            QueryResult::Bool(false),
            QueryResult::Bool(false),
        ]
    );
    assert!(unsafe { ffi::avm_shim_term_query_catch_label_check() });
}

#[test]
fn header_inline_edge_helpers() {
    assert_eq!(unsafe { ffi::avm_shim_header_inline_extra_run() }, 0);
}

#[test]
fn special_descriptor_predicates() {
    let mut ops = Vec::new();
    let mut expected_bools = Vec::new();
    let mut push = |kind: u8, desc: &[u8], exp: bool| {
        ops.push(kind);
        ops.extend_from_slice(desc);
        expected_bools.push(exp);
    };
    let ext_port = encode_external_port_desc(false, 7, 1);
    push(TQ_IS_EXTERNAL_PORT, &ext_port, true);
    push(TQ_IS_PORT, &ext_port, true);
    push(TQ_IS_LOCAL_PORT, &ext_port, false);
    push(TQ_IS_EXTERNAL, &ext_port, true);

    let proc_ref = encode_process_ref_desc(42, 3);
    push(TQ_IS_PROCESS_REFERENCE, &proc_ref, true);
    push(TQ_IS_RESOURCE_REFERENCE, &proc_ref, false);
    push(TQ_IS_REFERENCE, &proc_ref, true);
    push(TQ_IS_LOCAL_REFERENCE, &proc_ref, true);

    let res_ref = encode_resource_ref_desc(16, 0x5A);
    push(TQ_IS_RESOURCE_REFERENCE, &res_ref, true);
    push(TQ_IS_PROCESS_REFERENCE, &res_ref, false);
    push(TQ_IS_REFERENCE, &res_ref, true);

    let local_fun = encode_unresolved_fun_desc(b"mod", 1, 0, 0, 0, &[]);
    push(TQ_IS_FUN, &local_fun, true);
    push(TQ_IS_EXTERNAL_FUN, &local_fun, false);

    let mut out = vec![0u8; 64];
    let mut out_len = 0usize;
    assert!(unsafe {
        ffi::avm_shim_term_query_run(ops.as_ptr(), ops.len(), out.as_mut_ptr(), out.len(), &mut out_len)
    });
    assert_eq!(out_len, expected_bools.len());
    for (i, exp) in expected_bools.into_iter().enumerate() {
        assert_eq!(out[i] != 0, exp, "check {i}");
    }
}
