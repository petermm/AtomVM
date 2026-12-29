//! Exception-handling bytecode fuzzing (`try`, `try_end`, `try_case`,
//! `try_case_end`, `raise`, `raw_raise`, `catch`, `catch_end`, `badmatch`,
//! `case_end`, `if_end`, `build_stacktrace`) across interpreter and JIT.

use super::{Arg, Module};
use crate::CompareTerm;
use ephyra::{Gen, GenExt, Source};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExceptionTrigger {
    Normal(i32),
    Badmatch(i32),
    CaseClause(i32),
    IfClause,
    Raise { class: u8, reason: i32 }, // 0 = error, 1 = exit, 2 = throw
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExceptionHandler {
    /// `try` / `try_end` / `try_case` / `build_stacktrace`.
    /// `re_raise`: 0 = return `{caught, Class, Reason, HasStack}`,
    ///             1 = `raise(x2, x1)`,
    ///             2 = `raw_raise(class, reason, built_stack)`,
    ///             3 = `try_case_end(reason)`.
    TryCatch { re_raise: u8 },
    /// Old-style `catch` / `catch_end`.
    OldCatch,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExceptionCase {
    pub strategy: u8,
    pub outer: ExceptionHandler,
    pub inner: Option<ExceptionHandler>,
    pub in_helper_call: bool,
    pub with_line_info: bool,
    pub trigger: ExceptionTrigger,
}

fn emit_tuple(m: &mut Module, dst: Arg, elems: &[Arg]) {
    let mut args = Vec::with_capacity(elems.len() + 2);
    args.push(dst);
    args.push(Arg::List(elems.len() as u32));
    args.extend_from_slice(elems);
    m.op(16, &[Arg::U((elems.len() + 1) as u32), Arg::U(3)]); // test_heap
    m.op(164, &args); // put_tuple2
}

fn emit_trigger(
    m: &mut Module,
    trigger: ExceptionTrigger,
    imp_error: Arg,
    imp_exit: Arg,
    imp_throw: Arg,
) {
    match trigger {
        ExceptionTrigger::Normal(v) => {
            m.op(64, &[Arg::Int(v as i64), Arg::X(0)]); // move
        }
        ExceptionTrigger::Badmatch(v) => {
            m.op(64, &[Arg::Int(v as i64), Arg::X(0)]);
            m.op(72, &[Arg::X(0)]); // badmatch
        }
        ExceptionTrigger::CaseClause(v) => {
            m.op(64, &[Arg::Int(v as i64), Arg::X(0)]);
            m.op(74, &[Arg::X(0)]); // case_end
        }
        ExceptionTrigger::IfClause => {
            m.op(73, &[]); // if_end
        }
        ExceptionTrigger::Raise { class, reason } => {
            m.op(64, &[Arg::Int(reason as i64), Arg::X(0)]);
            let imp = match class {
                0 => imp_error,
                1 => imp_exit,
                _ => imp_throw,
            };
            m.op(7, &[Arg::U(1), imp]); // call_ext 1, imp
        }
    }
}

/// Emits a handler body wrapped around `body(m)`.
/// On normal completion, leaves `x0` as returned by `body` (wrapped as `{ok, Val}`
/// when `wrap_ok` is true).
/// Uses Y slots starting at `y_base` (reserving 3 slots: `y_base` catch tag,
/// `y_base + 1` class, `y_base + 2` reason).
fn emit_handler(
    m: &mut Module,
    handler: ExceptionHandler,
    y_base: u32,
    wrap_ok: bool,
    body: impl FnOnce(&mut Module),
) {
    let catch_lbl = m.new_label();
    let done_lbl = m.new_label();
    match handler {
        ExceptionHandler::TryCatch { re_raise } => {
            m.op(104, &[Arg::Y(y_base), catch_lbl]); // try
            body(m);
            m.op(105, &[Arg::Y(y_base)]); // try_end
            if wrap_ok {
                emit_tuple(m, Arg::X(0), &[Arg::Atom("ok"), Arg::X(0)]);
            }
            m.op(61, &[done_lbl]); // jump
            m.label(catch_lbl);
            m.op(106, &[Arg::Y(y_base)]); // try_case (x0=class, x1=reason, x2=raw_stack)
            match re_raise {
                1 => {
                    m.op(108, &[Arg::X(2), Arg::X(1)]); // raise x2, x1
                }
                2 => {
                    // Save class/reason, build stacktrace into x2, then raw_raise.
                    m.op(64, &[Arg::X(0), Arg::Y(y_base + 1)]);
                    m.op(64, &[Arg::X(1), Arg::Y(y_base + 2)]);
                    m.op(64, &[Arg::X(2), Arg::X(0)]);
                    m.op(160, &[]); // build_stacktrace -> x0
                    m.op(64, &[Arg::X(0), Arg::X(2)]);
                    m.op(64, &[Arg::Y(y_base + 1), Arg::X(0)]);
                    m.op(64, &[Arg::Y(y_base + 2), Arg::X(1)]);
                    m.op(161, &[]); // raw_raise
                }
                3 => {
                    m.op(107, &[Arg::X(1)]); // try_case_end x1
                }
                _ => {
                    // Return {caught, Class, Reason, StackLen} where StackLen is 0 or 1+ via tag.
                    // For clean deterministic cross-target checking, return {caught, Class, Reason}.
                    m.op(64, &[Arg::X(0), Arg::Y(y_base + 1)]);
                    m.op(64, &[Arg::X(1), Arg::Y(y_base + 2)]);
                    m.op(64, &[Arg::X(2), Arg::X(0)]);
                    m.op(160, &[]); // build_stacktrace -> x0 (validates stacktrace construction!)
                    // Check list vs nil: if nil -> 0 else 1
                    let not_nil = m.new_label();
                    let after_len = m.new_label();
                    m.op(52, &[not_nil, Arg::X(0)]); // is_nil
                    m.op(64, &[Arg::Int(0), Arg::X(3)]);
                    m.op(61, &[after_len]);
                    m.label(not_nil);
                    m.op(64, &[Arg::Int(1), Arg::X(3)]);
                    m.label(after_len);
                    emit_tuple(
                        m,
                        Arg::X(0),
                        &[
                            Arg::Atom("caught"),
                            Arg::Y(y_base + 1),
                            Arg::Y(y_base + 2),
                            Arg::X(3),
                        ],
                    );
                }
            }
            m.label(done_lbl);
        }
        ExceptionHandler::OldCatch => {
            m.op(62, &[Arg::Y(y_base), catch_lbl]); // catch
            body(m);
            // Keep a helper's return PC distinct from the catch target. Native
            // labels emit no code, so stacktrace deduplication would otherwise
            // merge the two frames that the interpreter reports separately.
            m.op(61, &[catch_lbl]); // jump
            m.label(catch_lbl);
            m.op(63, &[Arg::Y(y_base)]); // catch_end
            if wrap_ok {
                emit_tuple(m, Arg::X(0), &[Arg::Atom("old_catch"), Arg::X(0)]);
            }
        }
    }
}

pub fn encode_exception_module(case: &ExceptionCase) -> Vec<u8> {
    let mut m = Module::new("ephyra_exc");
    if case.with_line_info {
        m.set_line_info(b"exc.erl", 42);
    }
    let imp_error = m.import("erlang", "error", 1);
    let imp_exit = m.import("erlang", "exit", 1);
    let imp_throw = m.import("erlang", "throw", 1);

    let helper_lbl = if case.in_helper_call {
        let lbl = m.function("helper", 0);
        m.op(12, &[Arg::U(0), Arg::U(0)]); // allocate 0, 0
        emit_trigger(&mut m, case.trigger, imp_error, imp_exit, imp_throw);
        m.op(18, &[Arg::U(0)]); // deallocate 0
        m.op(19, &[]); // return
        Some(lbl)
    } else {
        None
    };

    m.function("start", 0);
    // Reserve 6 Y slots (0..3 outer, 3..6 inner), initialized to nil so GC is happy.
    m.op(12, &[Arg::U(6), Arg::U(0)]);
    for y in 0..6 {
        m.op(64, &[Arg::Nil, Arg::Y(y)]);
    }

    let trigger = case.trigger;
    let run_trigger = |m: &mut Module| {
        if let Some(lbl) = helper_lbl {
            m.op(4, &[Arg::U(0), lbl]); // call 0, helper
        } else {
            emit_trigger(m, trigger, imp_error, imp_exit, imp_throw);
        }
    };

    match case.inner {
        None => {
            emit_handler(&mut m, case.outer, 3, true, run_trigger);
        }
        Some(inner) => {
            emit_handler(&mut m, case.outer, 3, true, |m| {
                emit_handler(m, inner, 0, false, run_trigger);
            });
        }
    }

    m.op(18, &[Arg::U(6)]); // deallocate 6
    m.op(19, &[]); // return
    m.encode()
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn trigger_result(trigger: ExceptionTrigger) -> Result<CompareTerm, (CompareTerm, CompareTerm)> {
    match trigger {
        ExceptionTrigger::Normal(v) => Ok(CompareTerm::Int(v as i64)),
        ExceptionTrigger::Badmatch(v) => Err((
            atom("error"),
            CompareTerm::Tuple(vec![atom("badmatch"), CompareTerm::Int(v as i64)]),
        )),
        ExceptionTrigger::CaseClause(v) => Err((
            atom("error"),
            CompareTerm::Tuple(vec![atom("case_clause"), CompareTerm::Int(v as i64)]),
        )),
        ExceptionTrigger::IfClause => Err((atom("error"), atom("if_clause"))),
        ExceptionTrigger::Raise { class, reason } => {
            let cls = match class {
                0 => atom("error"),
                1 => atom("exit"),
                _ => atom("throw"),
            };
            Err((cls, CompareTerm::Int(reason as i64)))
        }
    }
}

/// Expected outcome of `encode_exception_module`, ignoring stacktrace list
/// contents (checked structurally separately or via `has_stack` 0/1 flag).
pub fn exception_expected(case: &ExceptionCase) -> CompareTerm {
    let apply_handler = |h: ExceptionHandler,
                         val: Result<CompareTerm, (CompareTerm, CompareTerm)>,
                         wrap_ok: bool|
     -> Result<CompareTerm, (CompareTerm, CompareTerm)> {
        match (h, val) {
            (ExceptionHandler::TryCatch { .. }, Ok(v)) => Ok(if wrap_ok {
                CompareTerm::Tuple(vec![atom("ok"), v])
            } else {
                v
            }),
            (ExceptionHandler::TryCatch { re_raise }, Err((cls, reason))) => match re_raise {
                1 | 2 => Err((cls, reason)),
                3 => Err((atom("error"), CompareTerm::Tuple(vec![atom("try_clause"), reason]))),
                _ => Ok(CompareTerm::Tuple(vec![
                    atom("caught"),
                    cls,
                    reason,
                    CompareTerm::Int(1), // non-empty stacktrace
                ])),
            },
            (ExceptionHandler::OldCatch, Ok(v)) => Ok(if wrap_ok {
                CompareTerm::Tuple(vec![atom("old_catch"), v])
            } else {
                v
            }),
            (ExceptionHandler::OldCatch, Err((cls, reason))) => {
                let inner_val = if cls == atom("throw") {
                    reason
                } else if cls == atom("exit") {
                    CompareTerm::Tuple(vec![atom("EXIT"), reason])
                } else {
                    // error -> {'EXIT', {Reason, Stack}} (we normalize stack when checking)
                    CompareTerm::Tuple(vec![atom("EXIT"), CompareTerm::Tuple(vec![reason, atom("STACK")])])
                };
                Ok(if wrap_ok {
                    CompareTerm::Tuple(vec![atom("old_catch"), inner_val])
                } else {
                    inner_val
                })
            }
        }
    };

    let res = trigger_result(case.trigger);
    let after_inner = match case.inner {
        None => res,
        Some(inner) => apply_handler(inner, res, false),
    };
    match apply_handler(case.outer, after_inner, true) {
        Ok(v) => v,
        Err(_) => unreachable!("outer handler always catches in generated cases"),
    }
}

/// Replaces stacktrace lists inside `{'EXIT', {Reason, Stack}}` with the
/// sentinel atom `STACK` after validating list shape.
pub fn normalize_catch_stacktrace(term: CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Tuple(mut items) => {
            if items.len() == 2 && items[0] == atom("EXIT") {
                if let CompareTerm::Tuple(mut pair) = items[1].clone() {
                    if pair.len() == 2
                        && matches!(&pair[1], CompareTerm::Nil | CompareTerm::List(_, _))
                    {
                        pair[1] = atom("STACK");
                        items[1] = CompareTerm::Tuple(pair);
                        return CompareTerm::Tuple(items);
                    }
                }
            }
            for item in &mut items {
                let old = std::mem::replace(item, CompareTerm::Nil);
                *item = normalize_catch_stacktrace(old);
            }
            CompareTerm::Tuple(items)
        }
        other => other,
    }
}

#[cfg(test)]
fn exception_case_support(case: &ExceptionCase) -> bool {
    if case.strategy > 2 {
        return false;
    }
    if let ExceptionHandler::TryCatch { re_raise } = case.outer {
        if re_raise != 0 {
            return false; // outer must catch cleanly
        }
    }
    if let Some(ExceptionHandler::TryCatch { re_raise }) = case.inner {
        if re_raise > 3 {
            return false;
        }
    }
    if let ExceptionTrigger::Raise { class, .. } = case.trigger {
        if class > 2 {
            return false;
        }
    }
    true
}

#[cfg(test)]
fn exception_case_metrics(case: &ExceptionCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("strategy", case.strategy as f64),
        ("nested", usize::from(case.inner.is_some()) as f64),
        ("helper", usize::from(case.in_helper_call) as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_exception_case(case: &ExceptionCase) -> Vec<ExceptionCase> {
    let mut out = Vec::new();
    if case.inner.is_some() {
        out.push(ExceptionCase {
            inner: None,
            ..case.clone()
        });
    }
    if case.in_helper_call {
        out.push(ExceptionCase {
            in_helper_call: false,
            ..case.clone()
        });
    }
    if case.with_line_info {
        out.push(ExceptionCase {
            with_line_info: false,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(exception_case_support, metrics = exception_case_metrics)]
pub fn exception_cases() -> impl Gen<Value = ExceptionCase> {
    (|g: &mut Source| {
        let strategy = g.int(0u8..=2);
        let outer = if g.bool_with(0.6) {
            ExceptionHandler::TryCatch { re_raise: 0 }
        } else {
            ExceptionHandler::OldCatch
        };
        let inner = if g.bool_with(0.5) {
            Some(if g.bool_with(0.7) {
                ExceptionHandler::TryCatch {
                    re_raise: g.int(0u8..=3),
                }
            } else {
                ExceptionHandler::OldCatch
            })
        } else {
            None
        };
        let trigger = match g.index(5) {
            0 => ExceptionTrigger::Normal(g.int(-50i32..=50)),
            1 => ExceptionTrigger::Badmatch(g.int(-50i32..=50)),
            2 => ExceptionTrigger::CaseClause(g.int(-50i32..=50)),
            3 => ExceptionTrigger::IfClause,
            _ => ExceptionTrigger::Raise {
                class: g.int(0u8..=2),
                reason: g.int(-50i32..=50),
            },
        };
        ExceptionCase {
            strategy,
            outer,
            inner,
            in_helper_call: g.bool_with(0.5),
            with_line_info: g.bool_with(0.5),
            trigger,
        }
    })
    .with_shrink(shrink_exception_case)
}
