//! Calls of functions, with arguments in registers and frames on the stack.

use super::data::encode_etf;
use super::{Arg, Module};
use crate::CompareTerm;
use ephyra::{Gen, GenExt, Source};

const NAMES: [&str; 6] = ["start", "f1", "f2", "f3", "f4", "f5"];
const MAX_ARITY: usize = 20;
/// Registers where arguments are prepared
const PREPARE: u32 = MAX_ARITY as u32 + 2;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Value {
    /// Argument of the function
    Argument(u8),
    Constant(CompareTerm),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Callee {
    /// The next function
    Local,
    /// The next function, with its module
    Exported,
    External(&'static str, &'static str),
    /// Returns a tuple with the arguments
    Tuple,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Frame {
    /// A tail call without a frame
    None,
    /// The frame is removed by the call
    Last { saved: Vec<Value> },
    /// Returns a tuple with the result, or `{error, Reason}` if the call is in
    /// a `try`, and then the values that `trim` does not remove
    Kept { saved: Vec<Value>, trim: u8, catch: bool },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Function {
    pub frame: Frame,
    pub callee: Callee,
    /// Uses `apply`
    pub apply: bool,
    pub args: Vec<Value>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CallsCase {
    /// Calls before the others, so that the process may be scheduled out in
    /// any of them
    pub calls_before: u32,
    /// The first one is `start/0`
    pub functions: Vec<Function>,
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn arity(case: &CallsCase, index: usize) -> usize {
    match index {
        0 => 0,
        _ => case.functions[index - 1].args.len(),
    }
}

/// The value or the reason of the error.
fn call_external(
    module: &str,
    function: &str,
    args: &[CompareTerm],
) -> Result<CompareTerm, CompareTerm> {
    use CompareTerm::{Int, List, Nil, Pid, Tuple};
    let boolean = |value: bool| Ok(atom(if value { "true" } else { "false" }));
    match (module, function, args) {
        ("erlang", "self", []) => Ok(Pid(1)),
        ("erlang", "is_tuple", [value]) => boolean(matches!(value, Tuple(_))),
        ("erlang", "tuple_size", [Tuple(items)]) => Ok(Int(items.len() as i64)),
        ("erlang", "tuple_to_list", [Tuple(items)]) => Ok(match items.len() {
            0 => Nil,
            _ => List(items.clone(), Box::new(Nil)),
        }),
        ("erlang", "+", [Int(a), Int(b)]) => Ok(Int(a + b)),
        ("erlang", "+", [_, _]) => Err(atom("badarith")),
        ("erlang", "is_integer", [value, Int(min), Int(max)]) => {
            boolean(matches!(value, Int(value) if (min..=max).contains(&value)))
        }
        ("erlang", "setelement", [Int(index), Tuple(items), value])
            if (1..=items.len() as i64).contains(index) =>
        {
            let mut items = items.clone();
            items[*index as usize - 1] = value.clone();
            Ok(Tuple(items))
        }
        ("erlang", "tuple_size" | "tuple_to_list", [_])
        | ("erlang", "is_integer" | "setelement", [_, _, _]) => Err(atom("badarg")),
        _ => Err(atom("undef")),
    }
}

fn call(case: &CallsCase, index: usize, args: &[CompareTerm]) -> Result<CompareTerm, CompareTerm> {
    let function = &case.functions[index];
    let values = |values: &[Value]| -> Vec<CompareTerm> {
        let value = |value: &Value| match value {
            Value::Argument(i) => args[*i as usize].clone(),
            Value::Constant(value) => value.clone(),
        };
        values.iter().map(value).collect()
    };
    let call_args = values(&function.args);
    let result = match function.callee {
        Callee::Local | Callee::Exported => call(case, index + 1, &call_args),
        Callee::External(module, name) => call_external(module, name, &call_args),
        Callee::Tuple => Ok(CompareTerm::Tuple(call_args)),
    };
    let Frame::Kept { saved, trim, catch } = &function.frame else {
        return result;
    };
    let result = match result {
        Err(reason) if *catch => CompareTerm::Tuple(vec![atom("error"), reason]),
        result => result?,
    };
    let mut items = vec![result];
    items.extend(values(&saved[*trim as usize..]));
    Ok(CompareTerm::Tuple(items))
}

/// The value that `start/0` returns.
pub fn calls_expected(case: &CallsCase) -> CompareTerm {
    call(case, 0, &[]).expect("start/0 has a try")
}

fn value_arg(m: &mut Module, value: &Value) -> Arg {
    match value {
        Value::Argument(i) => Arg::X(*i as u32),
        Value::Constant(CompareTerm::Int(value)) => Arg::Int(*value),
        Value::Constant(value) => {
            let mut encoded = Vec::new();
            encode_etf(value, &mut encoded);
            m.literal(&encoded)
        }
    }
}

/// Calls the function, and returns from this one if it is a tail call.
fn emit_call(m: &mut Module, function: &Function, next: Option<Arg>, name: &'static str) {
    use Arg::{Atom, List, U, X};
    let count = function.args.len() as u32;
    let size = match &function.frame {
        Frame::None => None,
        Frame::Last { saved } => Some(U(saved.len() as u32)),
        Frame::Kept { .. } => None,
    };
    let tail = !matches!(function.frame, Frame::Kept { .. });
    let (module, name) = match function.callee {
        Callee::External(module, name) => (module, name),
        _ => ("m", name),
    };
    match function.callee {
        Callee::Tuple => {
            m.op(16, &[U(1 + count), U(count)]); // test_heap
            let mut args = vec![X(0), List(count)];
            args.extend((0..count).map(X));
            m.op(164, &args); // put_tuple2
            if let Some(size) = size {
                m.op(18, &[size]); // deallocate
            }
            if tail {
                m.op(19, &[]); // return
            }
        }
        _ if function.apply => {
            m.op(64, &[Atom(module), X(count)]); // move
            m.op(64, &[Atom(name), X(count + 1)]);
            match (tail, size) {
                (false, _) => m.op(112, &[U(count)]), // apply
                (true, size) => {
                    if size.is_none() {
                        m.op(12, &[U(0), U(count + 2)]); // allocate
                    }
                    m.op(113, &[U(count), size.unwrap_or(U(0))]); // apply_last
                }
            }
        }
        Callee::Local => {
            let label = next.unwrap();
            match (tail, size) {
                (false, _) => m.op(4, &[U(count), label]), // call
                (true, Some(size)) => m.op(5, &[U(count), label, size]), // call_last
                (true, None) => m.op(6, &[U(count), label]), // call_only
            }
        }
        Callee::Exported | Callee::External(..) => {
            let import = m.import(module, name, count);
            match (tail, size) {
                (false, _) => m.op(7, &[U(count), import]), // call_ext
                (true, Some(size)) => m.op(8, &[U(count), import, size]), // call_ext_last
                (true, None) => m.op(78, &[U(count), import]), // call_ext_only
            }
        }
    }
}

fn emit_function(m: &mut Module, case: &CallsCase, index: usize, next: Option<Arg>) {
    use Arg::{List, Nil, U, X, Y};
    let function = &case.functions[index];
    let name = NAMES.get(index + 1).copied().unwrap_or("");
    let saved: &[Value] = match &function.frame {
        Frame::None => &[],
        Frame::Last { saved } | Frame::Kept { saved, .. } => saved,
    };
    let size = saved.len() as u32;
    let live = arity(case, index) as u32;
    let kept = match function.frame {
        Frame::None => None,
        Frame::Last { .. } => {
            m.op(12, &[U(size), U(live)]); // allocate
            None
        }
        Frame::Kept { trim, catch, .. } => {
            m.op(12, &[U(size + 1), U(live)]);
            m.op(64, &[Nil, Y(size)]);
            Some((trim as u32, catch))
        }
    };
    for (i, value) in saved.iter().enumerate() {
        let value = value_arg(m, value);
        m.op(64, &[value, Y(i as u32)]); // move
    }
    for (i, value) in function.args.iter().enumerate() {
        let value = value_arg(m, value);
        m.op(64, &[value, X(PREPARE + i as u32)]);
    }
    for i in 0..function.args.len() as u32 {
        m.op(64, &[X(PREPARE + i), X(i)]);
    }
    let Some((trim, catch)) = kept else {
        return emit_call(m, function, next, name);
    };
    let (error, done) = (m.new_label(), m.new_label());
    if catch {
        m.op(104, &[Y(size), error]); // try
    }
    emit_call(m, function, next, name);
    if catch {
        m.op(105, &[Y(size)]); // try_end
        m.op(61, &[done]); // jump
        m.label(error);
        m.op(106, &[Y(size)]); // try_case
        m.op(16, &[U(3), U(2)]); // test_heap
        m.op(164, &[X(0), List(2), X(0), X(1)]); // put_tuple2
        m.label(done);
    }
    if trim > 0 {
        m.op(136, &[U(trim), U(size + 1 - trim)]); // trim
    }
    let rest = size - trim;
    m.op(16, &[U(2 + rest), U(1)]);
    let mut args = vec![X(0), List(1 + rest), X(0)];
    args.extend((0..rest).map(Y));
    m.op(164, &args);
    m.op(18, &[U(rest + 1)]); // deallocate
    m.op(19, &[]); // return
}

pub fn encode_calls_module(case: &CallsCase) -> Vec<u8> {
    use Arg::{Atom, Int, Label, U, X};
    let mut m = Module::new("m");
    m.set_line_info(b"probe.erl", 7);
    let subtract = m.import("erlang", "-", 2);
    let count_down = m.function("count_down", 1);
    let next = m.new_label();
    m.op(43, &[next, X(0), Int(0)]); // is_eq_exact
    m.op(64, &[Atom("ok"), X(0)]); // move
    m.op(19, &[]); // return
    m.label(next);
    m.op(125, &[Label(0), U(1), subtract, X(0), Int(1), X(0)]); // gc_bif2
    m.op(6, &[U(1), count_down]); // call_only
    let mut next = None;
    for index in (0..case.functions.len()).rev() {
        let entry = m.function(NAMES[index], arity(case, index) as u32);
        if index == 0 {
            m.op(12, &[U(0), U(0)]); // allocate
            m.op(64, &[Int(case.calls_before as i64), X(0)]);
            m.op(4, &[U(1), count_down]); // call
            m.op(18, &[U(0)]); // deallocate
        }
        emit_function(&mut m, case, index, next);
        next = Some(entry);
    }
    m.encode()
}

#[ephyra::generator]
pub fn calls_case_support(case: &CallsCase) -> bool {
    let count = case.functions.len();
    (1..=NAMES.len()).contains(&count)
        && case.calls_before <= 4096
        && matches!(case.functions[0].frame, Frame::Kept { catch: true, .. })
        && case.functions.iter().enumerate().all(|(index, function)| {
            let saved: &[Value] = match &function.frame {
                Frame::None => &[],
                Frame::Last { saved } | Frame::Kept { saved, .. } => saved,
            };
            let trim_support = match &function.frame {
                Frame::Kept { trim, .. } => *trim as usize <= saved.len(),
                _ => true,
            };
            let is_last = index + 1 == count;
            let callee_support = match function.callee {
                Callee::Local | Callee::Exported => !is_last,
                Callee::External(..) | Callee::Tuple => is_last,
            };
            let mut values = function.args.iter().chain(saved);
            trim_support
                && callee_support
                && function.args.len() <= MAX_ARITY
                && saved.len() <= MAX_ARITY
                && values.all(|value| match value {
                    Value::Argument(i) => (*i as usize) < arity(case, index),
                    Value::Constant(_) => true,
                })
        })
}

pub fn calls_case_metrics(case: &CallsCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("functions", case.functions.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_calls_case(case: &CallsCase) -> Vec<CallsCase> {
    let mut candidates = Vec::new();
    if case.calls_before > 0 {
        candidates.push(CallsCase { calls_before: 0, ..case.clone() });
    }
    for i in 0..case.functions.len() {
        let mut simpler = case.clone();
        let function = &mut simpler.functions[i];
        function.apply = false;
        if let Frame::Kept { saved, trim, .. } = &mut function.frame {
            saved.clear();
            *trim = 0;
        }
        if simpler != *case {
            candidates.push(simpler);
        }
    }
    candidates
}

fn gen_constant(g: &mut Source) -> CompareTerm {
    use CompareTerm::{Int, List, Nil, Tuple};
    match g.index(5) {
        0 => Nil,
        1 => atom(*g.pick(&["a", "b"])),
        2 => {
            let count = g.int(0i64..=3);
            Tuple((0..count).map(Int).collect())
        }
        3 => List(vec![Int(1), atom("a")], Box::new(Nil)),
        _ => Int(g.int(-2i64..=4)),
    }
}

fn gen_values(g: &mut Source, count: usize, arity: usize) -> Vec<Value> {
    (0..count)
        .map(|_| {
            if arity > 0 && g.bool_with(0.7) {
                Value::Argument(g.int(0..arity) as u8)
            } else {
                Value::Constant(gen_constant(g))
            }
        })
        .collect()
}

fn gen_arity(g: &mut Source) -> usize {
    // Up to 16 arguments are in registers of the process, the others are not
    if g.bool_with(0.6) { g.int(0usize..=4) } else { g.int(13usize..=MAX_ARITY) }
}

const EXTERNALS: [(&str, &str, usize); 11] = [
    ("erlang", "self", 0),
    ("erlang", "is_tuple", 1),
    ("erlang", "tuple_size", 1),
    ("erlang", "tuple_to_list", 1),
    ("erlang", "+", 2),
    ("erlang", "is_integer", 3),
    ("erlang", "setelement", 3),
    ("erlang", "missing", 1),
    ("m", "missing", 2),
    ("missing", "missing", 0),
    ("missing", "missing", 18),
];

#[ephyra::generator(calls_case_support, metrics = calls_case_metrics)]
pub fn calls_cases() -> impl Gen<Value = CallsCase> {
    (|g: &mut Source| {
        let count = g.int(1usize..=NAMES.len());
        let mut functions: Vec<Function> = Vec::new();
        for index in 0..count {
            let arity = functions.last().map_or(0, |function| function.args.len());
            let (callee, args) = if index + 1 < count {
                let callee = *g.pick(&[Callee::Local, Callee::Exported]);
                (callee, gen_arity(g))
            } else if g.bool_with(0.3) {
                (Callee::Tuple, gen_arity(g))
            } else {
                let (module, name, arity) = *g.pick(&EXTERNALS);
                (Callee::External(module, name), arity)
            };
            let args = gen_values(g, args, arity);
            let saved = g.int(0usize..=5);
            let saved = gen_values(g, saved, arity);
            let frame = match g.index(4) {
                0 if index > 0 => Frame::None,
                1 if index > 0 => Frame::Last { saved },
                _ => {
                    let trim = g.int(0..=saved.len()) as u8;
                    Frame::Kept { saved, trim, catch: index == 0 || g.bool_with(0.2) }
                }
            };
            functions.push(Function { frame, callee, apply: g.bool_with(0.4), args });
        }
        // A process is scheduled out after 1024 calls
        let calls_before = if g.bool() { 0 } else { g.int(1010u32..=1030) };
        CallsCase { calls_before, functions }
    })
    .with_shrink(shrink_calls_case)
}
