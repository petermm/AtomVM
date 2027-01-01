//! Sequences of instructions on native records of two modules, with the model
//! of the registers in [`super::data`].
//!
//! The instructions are those of the compiler of OTP 29, with the same tests
//! before them, or their variants with an id of OTP 30.

use super::data::{
    atom, boolean, emit_keep, emit_op, emit_protected, emit_return, emit_start, gen_op, gen_operand,
    gen_reg, gen_term, operand_arg, reg_arg, term_arg, tuple, DataOp, Operand, Reg,
    Registers, Test, OUTER_CATCH, SAVED, X_COUNT, Y_COUNT,
};
use super::{Arg, Module, RecordDefault};
use crate::{shrink_bif_case, BifArg, BifCall, BifCase, CompareTerm};
use ephyra::{Gen, GenExt, Source};

/// Module of the instructions, and module of the other records
const MODULES: [&str; 2] = ["m", "r"];
/// Some of them are atoms that the JIT compiler knows
const NAMES: [&str; 5] = ["pair", "point", "error", "true", "external"];
const FIELDS: [&str; 36] = [
    "a", "b", "ok", "true", "undefined", "badrecord", "f6", "f7", "f8", "f9", "f10", "f11", "f12",
    "f13", "f14", "f15", "f16", "f17", "f18", "f19", "f20", "f21", "f22", "f23", "f24", "f25",
    "f26", "f27", "f28", "f29", "f30", "f31", "f32", "f33", "f34", "f35",
];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Definition {
    pub module: &'static str,
    pub name: &'static str,
    pub exported: bool,
    /// Fields with their default values
    pub fields: Vec<(&'static str, Option<CompareTerm>)>,
}

/// How an instruction names a record
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Id {
    /// `#_{}`
    Any,
    /// `#name{}`
    Local(&'static str),
    /// `#module:name{}`
    Remote(&'static str, &'static str),
}

/// An instruction that jumps to a shared label in order to fail. `live` is as
/// in [`DataOp`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Step {
    Move(Operand, Reg),
    Create { id: Id, values: Vec<(&'static str, Operand)>, to: Reg, live: u8 },
    /// Fails if the register does not have a record with this id
    Update {
        id: Id,
        src: Reg,
        values: Vec<(&'static str, Operand)>,
        to: Reg,
        live: u8,
        otp30: bool,
    },
    /// Raises an error if it does not fail
    Get { id: Id, src: Operand, field: &'static str, fail: bool, to: Reg },
    Match { id: Id, src: Reg, elements: Vec<(&'static str, Reg)>, otp30: bool },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Copy {
    ExternalTerm,
    Message,
    Collect,
    /// As the key of an object of a table
    Ets,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RecordOp {
    Data(DataOp),
    /// Sets the register to `true`, or to `fail` or `{error, Reason}`. The steps
    /// have no label between them, so the JIT compiler knows types from the
    /// steps before.
    Steps(Vec<Step>, Reg),
    Call(&'static str, &'static str, Vec<Operand>, Reg),
    Copy(Copy, Operand, Reg),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RecordCase {
    pub definitions: Vec<Definition>,
    pub ops: Vec<RecordOp>,
}

enum Flow {
    Next,
    Fail,
    Raise(CompareTerm),
}

/// Module, name, `exported` and fields of a native record
type Parts<'a> = (&'a [u8], &'a [u8], bool, &'a [(Vec<u8>, CompareTerm)]);

fn parts(term: &CompareTerm) -> Option<Parts<'_>> {
    match term {
        CompareTerm::Record { module, name, exported, fields } => {
            Some((module, name, *exported, fields))
        }
        _ => None,
    }
}

fn is_record(term: &CompareTerm) -> bool {
    parts(term).is_some()
}

fn badrecord(value: CompareTerm) -> CompareTerm {
    tuple(&[atom("badrecord"), value])
}

fn field_error(tag: &str, module: &[u8], name: &[u8], field: &str) -> CompareTerm {
    let id = tuple(&[CompareTerm::Atom(module.to_vec()), CompareTerm::Atom(name.to_vec())]);
    tuple(&[atom(tag), tuple(&[id, atom(field)])])
}

/// The tests before an update or a match
fn matches_id(id: Id, term: &CompareTerm) -> bool {
    let Some((module, name, exported, _)) = parts(term) else {
        return false;
    };
    match id {
        Id::Any => exported || module == b"m",
        Id::Local(local) => module == b"m" && name == local.as_bytes(),
        Id::Remote(m, n) => exported && module == m.as_bytes() && name == n.as_bytes(),
    }
}

/// `None` if the compiler rejects the values.
fn read_values(
    registers: &Registers,
    values: &[(&'static str, Operand)],
    live: u8,
) -> Option<Vec<(&'static str, CompareTerm)>> {
    let is_repeated = |i: usize| values[..i].iter().any(|(field, _)| *field == values[i].0);
    if (0..values.len()).any(is_repeated) {
        return None;
    }
    let read = |(field, value): &(&'static str, Operand)| {
        Some((*field, registers.read_live(value, live)?))
    };
    values.iter().map(read).collect()
}

/// Replaces values, or returns the first field that does not exist.
fn replace(
    fields: &mut [(Vec<u8>, CompareTerm)],
    values: Vec<(&'static str, CompareTerm)>,
) -> Result<(), &'static str> {
    for (field, value) in values {
        let found = fields.iter_mut().find(|(name, _)| name == field.as_bytes());
        found.ok_or(field)?.1 = value;
    }
    Ok(())
}

impl RecordCase {
    fn find(&self, module: &str, name: &str) -> Option<&Definition> {
        self.definitions.iter().find(|def| def.module == module && def.name == name)
    }

    fn find_by_id(&self, id: Id) -> Option<&Definition> {
        match id {
            Id::Any => None,
            Id::Local(name) => self.find("m", name),
            Id::Remote(module, name) => self.find(module, name),
        }
    }

    /// The compiler rejects ids of local records that are not defined.
    fn is_valid(&self, id: Id) -> bool {
        !matches!(id, Id::Local(_)) || self.find_by_id(id).is_some()
    }

    /// Runs a step, or returns `None` if the compiler would not generate it.
    fn step(&self, registers: &mut Registers, step: &Step) -> Option<Flow> {
        match step {
            Step::Move(from, to) => {
                let value = registers.read(from);
                registers.set(*to, value)?;
            }
            Step::Create { id, values, to, live } => {
                let values = read_values(registers, values, *live)?;
                let definition = self.find_by_id(*id);
                let def = match (*id, definition) {
                    (Id::Any, _) | (Id::Local(_), None) => return None,
                    (Id::Remote(..), Some(def)) if def.exported => def,
                    (Id::Remote(module, name), _) => {
                        return Some(Flow::Raise(badrecord(tuple(&[atom(module), atom(name)]))));
                    }
                    (Id::Local(_), Some(def)) => def,
                };
                let is_set = |field: &str| values.iter().any(|(other, _)| *other == field);
                let missing =
                    def.fields.iter().find(|(field, value)| value.is_none() && !is_set(field));
                let missing = missing.map(|(field, _)| *field);
                let fields = def.fields.iter().map(|(field, value)| {
                    (field.as_bytes().to_vec(), value.clone().unwrap_or(CompareTerm::Nil))
                });
                let mut fields: Vec<_> = fields.collect();
                let error = match (replace(&mut fields, values), missing) {
                    (Err(field), _) => Some(("badfield", field)),
                    (_, Some(field)) => Some(("novalue", field)),
                    _ => None,
                };
                let (module, name) = (def.module.as_bytes(), def.name.as_bytes());
                if let Some((tag, field)) = error {
                    if matches!(id, Id::Local(_)) {
                        return None;
                    }
                    return Some(Flow::Raise(field_error(tag, module, name, field)));
                }
                let (module, name) = (module.to_vec(), name.to_vec());
                registers.keep(*live);
                registers.set(*to, CompareTerm::Record { module, name, exported: def.exported, fields })?;
            }
            Step::Update { id, src, values, to, live, .. } => {
                let values = read_values(registers, values, *live)?;
                let mut value = registers.read_live(&Operand::Reg(*src), *live)?;
                if !self.is_valid(*id) || values.is_empty() {
                    return None;
                }
                if !matches_id(*id, &value) {
                    return Some(Flow::Fail);
                }
                let CompareTerm::Record { module, name, fields, .. } = &mut value else {
                    unreachable!("not a record");
                };
                if let Err(field) = replace(fields, values) {
                    return Some(Flow::Raise(field_error("badfield", module, name, field)));
                }
                registers.keep(*live);
                registers.set(*to, value)?;
            }
            Step::Get { id, src, field, fail, to } => {
                if !self.is_valid(*id) {
                    return None;
                }
                let value = registers.read(src);
                let found = parts(&value).filter(|(module, name, exported, _)| match id {
                    Id::Any => true,
                    // As in OTP, a record with this name of another module too
                    Id::Local(local) => *name == local.as_bytes(),
                    Id::Remote(m, n) => {
                        *exported && *module == m.as_bytes() && *name == n.as_bytes()
                    }
                });
                let result = match found {
                    None => Err(badrecord(value.clone())),
                    Some((module, name, _, fields)) => fields
                        .iter()
                        .find(|(name, _)| name == field.as_bytes())
                        .map(|(_, value)| value.clone())
                        .ok_or_else(|| field_error("badfield", module, name, field)),
                };
                match result {
                    Ok(value) => registers.set(*to, value)?,
                    Err(_) if *fail => return Some(Flow::Fail),
                    Err(reason) => return Some(Flow::Raise(reason)),
                }
            }
            Step::Match { id, src, elements, .. } => {
                let is_repeated = |i: usize| {
                    let (field, to) = elements[i];
                    elements[..i].iter().any(|(name, reg)| *name == field || *reg == to)
                };
                if !self.is_valid(*id) || (0..elements.len()).any(is_repeated) {
                    return None;
                }
                let value = registers.get(*src).clone();
                let Some((_, _, _, fields)) = parts(&value).filter(|_| matches_id(*id, &value))
                else {
                    return Some(Flow::Fail);
                };
                let mut found = Vec::new();
                for (field, to) in elements {
                    match fields.iter().find(|(name, _)| name == field.as_bytes()) {
                        Some((_, value)) => found.push((*to, value.clone())),
                        None => return Some(Flow::Fail),
                    }
                }
                for (to, value) in found {
                    registers.set(to, value)?;
                }
            }
        }
        Some(Flow::Next)
    }

    fn call(&self, module: &str, function: &str, args: &[CompareTerm]) -> Option<CompareTerm> {
        use CompareTerm::{Atom, Int, List, Map, Nil, Tuple};
        let ok = |value| Some(tuple(&[atom("ok"), value]));
        let error = |reason| Some(tuple(&[atom("error"), reason]));
        let badarg = || error(atom("badarg"));
        let list = |items: Vec<CompareTerm>| match items[..] {
            [] => Nil,
            _ => List(items, Box::new(Nil)),
        };
        match (module, function, args) {
            ("erlang", "is_record", [value]) => ok(boolean(is_record(value))),
            ("erlang", "is_record", [value, Atom(tag)]) => ok(boolean(match value {
                Tuple(items) => items.first() == Some(&args[1]),
                _ => parts(value).is_some_and(|(_, name, ..)| name == tag),
            })),
            ("erlang", "is_record", [value, Atom(module), Atom(name)]) => {
                ok(boolean(parts(value).is_some_and(|(m, n, ..)| m == module && n == name)))
            }
            ("erlang", "is_record", [value, Atom(_), Int(size)]) => ok(boolean(match value {
                Tuple(items) => items.first() == Some(&args[1]) && items.len() as i64 == *size,
                _ => false,
            })),
            ("records", "get", [Atom(field), value]) => {
                let fields = parts(value).map_or(&[][..], |(.., fields)| fields);
                match fields.iter().find(|(name, _)| name == field) {
                    Some((_, value)) => ok(value.clone()),
                    None => badarg(),
                }
            }
            ("records", "get_module", [value]) => match parts(value) {
                Some((module, ..)) => ok(Atom(module.to_vec())),
                None => badarg(),
            },
            ("records", "get_name", [value]) => match parts(value) {
                Some((_, name, ..)) => ok(Atom(name.to_vec())),
                None => badarg(),
            },
            ("records", "get_field_names", [value]) => match parts(value) {
                Some((.., fields)) => {
                    ok(list(fields.iter().map(|(name, _)| Atom(name.clone())).collect()))
                }
                None => error(badrecord(value.clone())),
            },
            ("records", "is_exported", [value]) => match parts(value) {
                Some((_, _, exported, _)) => ok(boolean(exported)),
                None => error(badrecord(value.clone())),
            },
            ("records", "get_definition", [Atom(module), Atom(name)]) => {
                let found = self.definitions.iter().find(|def| {
                    def.module.as_bytes() == module.as_slice()
                        && def.name.as_bytes() == name.as_slice()
                });
                let Some(def) = found else {
                    return badarg();
                };
                let field = |(name, value): &(&str, Option<CompareTerm>)| match value {
                    Some(value) => tuple(&[atom(name), value.clone()]),
                    None => atom(name),
                };
                let options = Map(vec![(atom("is_exported"), boolean(def.exported))]);
                ok(tuple(&[options, list(def.fields.iter().map(field).collect())]))
            }
            ("erlang", "is_record", _) | ("records", _, _) => badarg(),
            _ => None,
        }
    }

    fn run(&self, registers: &mut Registers, op: &RecordOp) -> Option<()> {
        match op {
            RecordOp::Data(op) => {
                // The model of arithmetic only has small integers
                let args: &[Operand] = match op {
                    DataOp::Bif { args, .. } => args,
                    DataOp::Float { args, .. } => args,
                    _ => &[],
                };
                let is_big = |arg: &Operand| {
                    matches!(registers.read(arg), CompareTerm::BigInt { .. })
                };
                if args.iter().any(is_big) {
                    return None;
                }
                registers.step(op)
            }
            RecordOp::Steps(steps, to) => {
                for step in steps {
                    match self.step(registers, step)? {
                        Flow::Next => {}
                        Flow::Fail => return registers.set(*to, atom("fail")),
                        Flow::Raise(reason) => {
                            registers.keep(0);
                            return registers.set(*to, tuple(&[atom("error"), reason]));
                        }
                    }
                }
                registers.set(*to, atom("true"))
            }
            RecordOp::Call(module, function, args, to) => {
                let args = registers.read_all(args, X_COUNT as u8)?;
                let value = self.call(module, function, &args)?;
                registers.keep(0);
                registers.set(*to, value)
            }
            RecordOp::Copy(copy, src, to) => {
                let value = registers.read(src);
                registers.keep(0);
                let value = match copy {
                    Copy::Ets => {
                        CompareTerm::List(vec![tuple(&[value])], Box::new(CompareTerm::Nil))
                    }
                    _ => value,
                };
                registers.set(*to, value)
            }
        }
    }
}

/// Values of the X and then the Y registers after all the instructions.
pub fn record_expected(case: &RecordCase) -> Option<CompareTerm> {
    for (i, def) in case.definitions.iter().enumerate() {
        let is_same = |other: &Definition| (other.module, other.name) == (def.module, def.name);
        let is_repeated = |j: usize| def.fields[..j].iter().any(|(f, _)| *f == def.fields[j].0);
        if case.definitions[..i].iter().any(is_same) || (0..def.fields.len()).any(is_repeated) {
            return None;
        }
    }
    let mut registers = Registers::default();
    for op in &case.ops {
        case.run(&mut registers, op)?;
    }
    Some(CompareTerm::Tuple([registers.x, registers.y].concat()))
}

fn id_arg(m: &mut Module, id: Id) -> Arg {
    match id {
        Id::Any => Arg::Atom("_"),
        Id::Local(name) => Arg::Atom(name),
        Id::Remote(module, name) => term_arg(m, &tuple(&[atom(module), atom(name)])),
    }
}

/// Jumps to the label unless the register has a record with the id.
fn emit_id_tests(m: &mut Module, id: Id, src: Reg, fail: Arg) {
    let typed = match src {
        Reg::X(i) => Arg::TypedX(i as u32),
        Reg::Y(i) => Arg::TypedY(i as u32),
    };
    let src = reg_arg(src);
    m.op(186, &[fail, src]); // is_any_native_record
    match id {
        Id::Any => m.op(190, &[fail, src, Arg::Atom("auto_local")]), // is_record_accessible
        Id::Local(name) => m.op(187, &[fail, src, Arg::Atom("m"), Arg::Atom(name)]), // is_native_record
        Id::Remote(module, name) => {
            m.op(187, &[fail, typed, Arg::Atom(module), Arg::Atom(name)]);
            m.op(190, &[fail, src, Arg::Atom("external")]);
        }
    }
}

fn value_args(m: &mut Module, values: &[(&'static str, Operand)]) -> Vec<Arg> {
    let mut args = vec![Arg::List(2 * values.len() as u32)];
    for (field, value) in values {
        args.extend([Arg::Atom(field), operand_arg(m, value)]);
    }
    args
}

fn emit_step(m: &mut Module, step: &Step, fail_label: Arg) {
    use Arg::{Atom, Label, List, Nil, U};
    match step {
        Step::Move(from, to) => {
            let from = operand_arg(m, from);
            m.op(64, &[from, reg_arg(*to)]);
        }
        Step::Create { id, values, to, live } => {
            let mut args = vec![Label(0), id_arg(m, *id), Nil, reg_arg(*to), U(*live as u32)];
            args.extend(value_args(m, values));
            m.op(189, &args); // put_record
            emit_keep(m, *live, *to);
        }
        Step::Update { id, src, values, to, live, otp30 } => {
            emit_id_tests(m, *id, *src, fail_label);
            let mut args = vec![Label(0)];
            if *otp30 {
                args.push(Atom("copy"));
            }
            args.extend([id_arg(m, *id), reg_arg(*src), reg_arg(*to), U(*live as u32)]);
            args.extend(value_args(m, values));
            m.op(if *otp30 { 193 } else { 189 }, &args); // update_record_id or put_record
            emit_keep(m, *live, *to);
        }
        Step::Get { id, src, field, fail, to } => {
            let fail_label = if *fail { fail_label } else { Label(0) };
            let args = [
                fail_label,
                operand_arg(m, src),
                id_arg(m, *id),
                Atom(field),
                reg_arg(*to),
            ];
            m.op(191, &args); // get_record_field
        }
        Step::Match { id, src, elements, otp30 } => {
            emit_id_tests(m, *id, *src, fail_label);
            if elements.is_empty() {
                return;
            }
            let mut args = vec![fail_label];
            if *otp30 {
                args.push(id_arg(m, *id));
            }
            args.extend([reg_arg(*src), List(2 * elements.len() as u32)]);
            for (field, to) in elements {
                args.extend([Atom(field), reg_arg(*to)]);
            }
            m.op(if *otp30 { 192 } else { 188 }, &args); // get_record_elements(_id)
        }
    }
}

fn emit_record_op(m: &mut Module, op: &RecordOp) {
    use Arg::{Atom, List, Nil, U, X};
    let call = |m: &mut Module, module, function, arity| {
        let import = m.import(module, function, arity);
        m.op(7, &[U(arity), import]); // call_ext
    };
    match op {
        RecordOp::Data(_) => unreachable!("needs the values of the registers"),
        RecordOp::Steps(steps, to) => emit_protected(m, *to, X_COUNT as u8, |m, fail| {
            steps.iter().for_each(|step| emit_step(m, step, fail));
            m.op(64, &[Atom("true"), reg_arg(*to)]); // move
        }),
        RecordOp::Call(module, function, args, to) => emit_protected(m, *to, 0, |m, _| {
            // The arguments may be in the registers of other arguments
            let args: Vec<Arg> = args.iter().map(|arg| operand_arg(m, arg)).collect();
            let places = [OUTER_CATCH, SAVED, X(2)];
            args.iter().zip(places).for_each(|(arg, place)| m.op(64, &[*arg, place]));
            for i in 0..args.len().min(2) {
                m.op(64, &[places[i], X(i as u32)]);
            }
            call(m, module, function, args.len() as u32);
            m.op(16, &[U(3), U(1)]); // test_heap
            m.op(164, &[X(0), List(2), Atom("ok"), X(0)]); // put_tuple2
            m.op(64, &[X(0), reg_arg(*to)]);
        }),
        RecordOp::Copy(copy, src, to) => {
            let src = operand_arg(m, src);
            m.op(64, &[src, SAVED]);
            m.op(64, &[SAVED, X(0)]);
            match copy {
                Copy::ExternalTerm => {
                    call(m, "erlang", "term_to_binary", 1);
                    call(m, "erlang", "binary_to_term", 1);
                }
                Copy::Message => {
                    let [next, wait, done] = std::array::from_fn(|_| m.new_label());
                    let self_bif = m.import("erlang", "self", 0);
                    m.op(64, &[X(0), X(1)]);
                    m.op(9, &[self_bif, X(0)]); // bif0
                    m.op(20, &[]); // send
                    m.label(next);
                    m.op(23, &[wait, X(0)]); // loop_rec
                    m.op(21, &[]); // remove_message
                    m.op(61, &[done]); // jump
                    m.label(wait);
                    m.op(25, &[next]); // wait
                    m.label(done);
                }
                Copy::Collect => {
                    call(m, "erlang", "garbage_collect", 0);
                    m.op(64, &[SAVED, X(0)]);
                }
                Copy::Ets => {
                    m.op(64, &[Atom("table"), X(0)]);
                    m.op(64, &[Nil, X(1)]);
                    call(m, "ets", "new", 2);
                    m.op(64, &[X(0), OUTER_CATCH]);
                    m.op(16, &[U(2), U(1)]); // test_heap
                    m.op(164, &[X(1), List(1), SAVED]); // put_tuple2
                    call(m, "ets", "insert", 2);
                    m.op(64, &[OUTER_CATCH, X(0)]);
                    m.op(64, &[SAVED, X(1)]);
                    call(m, "ets", "lookup", 2);
                    m.op(64, &[X(0), SAVED]);
                    m.op(64, &[OUTER_CATCH, X(0)]);
                    call(m, "ets", "delete", 1);
                    m.op(64, &[SAVED, X(0)]);
                }
            }
            m.op(64, &[X(0), reg_arg(*to)]);
            emit_keep(m, 0, *to);
        }
    }
}

fn default_arg(m: &mut Module, value: &Option<CompareTerm>) -> RecordDefault {
    let value = match value {
        None => return RecordDefault::None,
        Some(value) => value,
    };
    match value {
        CompareTerm::BigInt { neg, digits } => {
            // Two's complement, with as few bytes as possible
            let mut bytes = vec![0];
            bytes.extend(digits.iter().rev().flat_map(|digit| digit.to_be_bytes()));
            if *neg {
                let mut carry = true;
                for byte in bytes.iter_mut().rev() {
                    (*byte, carry) = (!*byte).overflowing_add(u8::from(carry));
                }
            }
            while bytes[0] == if bytes[1] & 0x80 == 0 { 0 } else { 0xff } {
                bytes.remove(0);
            }
            RecordDefault::BigInt(bytes)
        }
        CompareTerm::Atom(name) => {
            match FIELDS.into_iter().chain(NAMES).find(|atom| atom.as_bytes() == name) {
                Some(name) => RecordDefault::Arg(Arg::Atom(name)),
                None => RecordDefault::Arg(term_arg(m, value)),
            }
        }
        _ => RecordDefault::Arg(term_arg(m, value)),
    }
}

/// A module whose `start/0` returns a tuple with all the registers, and the
/// other module.
pub fn encode_record_modules(case: &RecordCase) -> [Vec<u8>; 2] {
    record_modules(case).map(Module::encode)
}

fn record_modules(case: &RecordCase) -> [Module; 2] {
    let mut modules = MODULES.map(|name| {
        let mut m = Module::new(name);
        m.set_line_info(b"probe.erl", 7);
        for def in case.definitions.iter().filter(|def| def.module == name) {
            let default = |(field, value): &(&'static str, _)| (*field, default_arg(&mut m, value));
            let fields: Vec<_> = def.fields.iter().map(default).collect();
            m.record(def.name, def.exported, &fields);
        }
        m
    });
    let [m, other] = &mut modules;
    let mut registers = Registers::default();
    emit_start(m);
    for op in &case.ops {
        match op {
            RecordOp::Data(op) => emit_op(m, op, &registers),
            _ => emit_record_op(m, op),
        }
        // Corrupt modules are not limited to the terms of the model
        let _ = case.run(&mut registers, op);
    }
    emit_return(m);
    other.function("none", 0);
    other.op(19, &[]); // return
    modules
}

#[ephyra::generator]
pub fn record_case_support(case: &RecordCase) -> bool {
    case.definitions.len() <= 6 && case.ops.len() <= 48 && record_expected(case).is_some()
}

pub fn record_case_metrics(case: &RecordCase, _size: usize) -> Vec<(&'static str, f64)> {
    let Some(CompareTerm::Tuple(registers)) = record_expected(case) else {
        return Vec::new();
    };
    let count = |matches: fn(&CompareTerm) -> bool| {
        registers.iter().filter(|value| matches(value)).count() as f64
    };
    vec![("ops", case.ops.len() as f64), ("records", count(is_record))]
}

#[ephyra::shrinker]
fn shrink_record_case(case: &RecordCase) -> Vec<RecordCase> {
    let len = case.ops.len();
    let with_ops = |ops| RecordCase { definitions: case.definitions.clone(), ops };
    let mut candidates = vec![];
    if len > 1 {
        candidates.push(with_ops(case.ops[..len / 2].to_vec()));
        candidates.push(with_ops(case.ops[len / 2..].to_vec()));
    }
    for i in 0..len {
        candidates.push(with_ops([&case.ops[..i], &case.ops[i + 1..]].concat()));
        if let RecordOp::Steps(steps, to) = &case.ops[i] {
            for j in 0..steps.len() {
                let mut ops = case.ops.clone();
                let steps = [&steps[..j], &steps[j + 1..]].concat();
                ops[i] = RecordOp::Steps(steps, *to);
                candidates.push(with_ops(ops));
            }
        }
    }
    for i in 0..case.definitions.len() {
        let mut fewer = case.clone();
        fewer.definitions.remove(i);
        candidates.push(fewer);
        for j in 0..case.definitions[i].fields.len() {
            let mut smaller = case.clone();
            smaller.definitions[i].fields.remove(j);
            candidates.push(smaller);
        }
    }
    candidates.into_iter().filter(record_case_support).collect()
}

fn gen_definition(g: &mut Source, module: &'static str, name: &'static str) -> Definition {
    let count = match g.index(8) {
        0 => 0,
        1 => g.int(14usize..=FIELDS.len()),
        _ => g.int(1usize..=5),
    };
    let first = g.int(0..=FIELDS.len() - count).min(g.int(0usize..=4));
    let mut names = FIELDS[first..first + count].to_vec();
    if g.bool() {
        names.reverse();
    }
    let all_defaults = g.bool_with(0.3);
    let mut default = |name| {
        let value = match g.index(5) {
            _ if !all_defaults && g.bool_with(0.4) => None,
            0 => {
                let len = *g.pick(&[3usize, 3, 4, 8]);
                let mut digits: Vec<u32> = (0..len).map(|_| g.int(0u32..=u32::MAX)).collect();
                digits[len - 1] = *g.pick(&[1, 0x7fff_ffff, 0x8000_0000, u32::MAX]);
                Some(CompareTerm::BigInt { neg: g.bool(), digits })
            }
            1 => Some(atom(*g.pick(&FIELDS))),
            _ => Some(gen_term(g, if count > 5 { 2 } else { 1 })),
        };
        (name, value)
    };
    let fields = names.into_iter().map(&mut default).collect();
    Definition { module, name, exported: g.bool_with(0.7), fields }
}

fn gen_id(g: &mut Source, definitions: &[Definition]) -> Id {
    if definitions.is_empty() || g.bool_with(0.1) {
        let modules = ["m", "r"];
        return Id::Remote(*g.pick(&modules), *g.pick(&NAMES));
    }
    let def = g.pick(definitions);
    if def.module == "m" && g.bool_with(0.7) {
        Id::Local(def.name)
    } else {
        Id::Remote(def.module, def.name)
    }
}

/// An id that often is that of the record.
fn gen_id_of(g: &mut Source, definitions: &[Definition], value: &CompareTerm) -> Id {
    let found = parts(value).and_then(|(module, name, ..)| {
        let is_same =
            |def: &&Definition| def.module.as_bytes() == module && def.name.as_bytes() == name;
        definitions.iter().find(is_same)
    });
    match found {
        _ if g.bool_with(0.2) => Id::Any,
        Some(def) if g.bool_with(0.8) => gen_id(g, std::slice::from_ref(def)),
        _ => gen_id(g, definitions),
    }
}

/// A field that often is in the record.
fn gen_field(g: &mut Source, value: &CompareTerm) -> &'static str {
    let fields = parts(value).map_or(&[][..], |(.., fields)| fields);
    if fields.is_empty() || g.bool_with(0.05) {
        return *g.pick(&FIELDS[..8]);
    }
    let name = &g.pick(fields).0;
    FIELDS.into_iter().find(|field| field.as_bytes() == name).unwrap()
}

/// A register that often has a record.
fn gen_record_reg(g: &mut Source, registers: &Registers) -> Reg {
    let mut found: Vec<Reg> = (0..X_COUNT as u8).map(Reg::X).collect();
    found.extend((0..Y_COUNT as u8).map(Reg::Y));
    found.retain(|reg| is_record(registers.get(*reg)));
    if found.is_empty() || g.bool_with(0.1) {
        return gen_reg(g);
    }
    *g.pick(&found)
}

fn gen_live(g: &mut Source) -> u8 {
    if g.bool() { X_COUNT as u8 } else { g.int(0u8..=X_COUNT as u8) }
}

fn gen_create(g: &mut Source, case: &RecordCase) -> Step {
    let id = gen_id(g, &case.definitions);
    let mut values = Vec::new();
    for (field, default) in case.find_by_id(id).map_or(&[][..], |def| &def.fields) {
        let missing = default.is_some() || (matches!(id, Id::Remote(..)) && g.bool_with(0.05));
        if !missing || g.bool_with(0.3) {
            values.push((*field, gen_operand(g)));
        }
    }
    if matches!(id, Id::Remote(..)) && g.bool_with(0.1) {
        values.push((*g.pick(&FIELDS[..8]), gen_operand(g)));
    }
    if !values.is_empty() {
        let first = g.int(0..values.len());
        values.rotate_left(first);
    }
    Step::Create { id, values, to: gen_reg(g), live: gen_live(g) }
}

/// A step that often does not fail.
fn gen_step(g: &mut Source, case: &RecordCase, registers: &Registers, last: Option<Reg>) -> Step {
    for _ in 0..5 {
        let has_record = registers.x.iter().chain(&registers.y).any(is_record);
        let step = if has_record || g.bool_with(0.1) {
            gen_any_step(g, case, registers, last)
        } else {
            gen_create(g, case)
        };
        let flow = case.step(&mut registers.clone(), &step);
        if matches!(flow, Some(Flow::Next)) || (flow.is_some() && g.bool_with(0.15)) {
            return step;
        }
    }
    gen_create(g, case)
}

fn gen_any_step(
    g: &mut Source,
    case: &RecordCase,
    registers: &Registers,
    last: Option<Reg>,
) -> Step {
    let to = gen_reg(g);
    // Use the register of the previous step, whose type may be known
    let src = match last {
        Some(reg) if g.bool_with(0.6) => reg,
        _ => gen_record_reg(g, registers),
    };
    let value = registers.get(src);
    match g.index(9) {
        0 => {
            let to = last.filter(|_| g.bool()).unwrap_or(to);
            let from = gen_record_reg(g, registers);
            Step::Move(Operand::Reg(from), to)
        }
        1 => gen_create(g, case),
        2 | 3 => {
            let id = gen_id_of(g, &case.definitions, value);
            let count = g.int(1usize..=3);
            let values = (0..count).map(|_| (gen_field(g, value), gen_operand(g))).collect();
            Step::Update { id, src, values, to, live: gen_live(g), otp30: g.bool_with(0.3) }
        }
        4 | 5 => {
            let id = gen_id_of(g, &case.definitions, value);
            let src = match g.index(10) {
                0 => gen_operand(g),
                1 | 2 => Operand::Typed(src),
                _ => Operand::Reg(src),
            };
            Step::Get { id, src, field: gen_field(g, value), fail: g.bool(), to }
        }
        _ => {
            let id = gen_id_of(g, &case.definitions, value);
            let count = g.int(0usize..=3);
            let element = |g: &mut Source| {
                let to = if g.bool_with(0.2) { src } else { gen_reg(g) };
                (gen_field(g, value), to)
            };
            let elements = (0..count).map(|_| element(g)).collect();
            Step::Match { id, src, elements, otp30: g.bool_with(0.3) }
        }
    }
}

fn gen_steps(g: &mut Source, case: &RecordCase, registers: &Registers) -> RecordOp {
    let mut registers = registers.clone();
    let mut steps = Vec::new();
    let mut last = None;
    for _ in 0..g.int(1usize..=6) {
        let step = gen_step(g, case, &registers, last);
        let mut next = registers.clone();
        match case.step(&mut next, &step) {
            None => continue,
            Some(Flow::Next) => {}
            Some(_) => {
                // The next steps would not run
                steps.push(step);
                break;
            }
        }
        last = match &step {
            Step::Match { src, .. } => Some(*src),
            Step::Move(_, to) | Step::Create { to, .. } | Step::Update { to, .. } => Some(*to),
            Step::Get { .. } => last,
        };
        registers = next;
        steps.push(step);
    }
    RecordOp::Steps(steps, gen_reg(g))
}

fn gen_call(g: &mut Source, case: &RecordCase, registers: &Registers) -> RecordOp {
    let reg = gen_record_reg(g, registers);
    let value = registers.get(reg);
    let record = Operand::Reg(reg);
    let term = |name: &str| Operand::Term(atom(name));
    let (module, name) = match gen_id_of(g, &case.definitions, value) {
        Id::Any => ("m", "missing"),
        Id::Local(name) => ("m", name),
        Id::Remote(module, name) => (module, name),
    };
    let (module, function, args) = match g.index(9) {
        0 => ("erlang", "is_record", vec![record]),
        1 => ("erlang", "is_record", vec![record, term(name)]),
        2 => ("erlang", "is_record", vec![record, term(module), term(name)]),
        3 => ("records", "get", vec![term(gen_field(g, value)), record]),
        4 | 5 => ("records", "get_definition", vec![term(module), term(name)]),
        6 => ("records", "get_field_names", vec![record]),
        7 => ("records", "is_exported", vec![record]),
        _ => ("records", *g.pick(&["get_module", "get_name"]), vec![record]),
    };
    RecordOp::Call(module, function, args, gen_reg(g))
}

#[ephyra::generator(record_case_support, metrics = record_case_metrics)]
pub fn record_cases() -> impl Gen<Value = RecordCase> {
    (|g: &mut Source| {
        let mut case = RecordCase { definitions: Vec::new(), ops: Vec::new() };
        for module in MODULES {
            // The other module has records with the same names
            for name in &NAMES[..g.int(1usize..=3)] {
                let name = if g.bool_with(0.2) { *g.pick(&NAMES[3..]) } else { *name };
                if case.find(module, name).is_none() {
                    let definition = gen_definition(g, module, name);
                    case.definitions.push(definition);
                }
            }
        }
        let mut registers = Registers::default();
        for _ in 0..g.int(1usize..=24) {
            let mut before = Vec::new();
            let has_record = registers.x.iter().chain(&registers.y).any(is_record);
            let op = match g.index(12) {
                _ if !has_record && g.bool_with(0.8) => gen_steps(g, &case, &registers),
                0..=5 => gen_steps(g, &case, &registers),
                6 => gen_call(g, &case, &registers),
                7 => {
                    let copies = [Copy::ExternalTerm, Copy::Message, Copy::Collect, Copy::Ets];
                    let src = Operand::Reg(gen_record_reg(g, &registers));
                    RecordOp::Copy(*g.pick(&copies), src, gen_reg(g))
                }
                8 | 9 => {
                    let [a, b] = [(); 2].map(|_| Operand::Reg(gen_record_reg(g, &registers)));
                    let test = Test::Compare(g.int(39u8..=44), a, b);
                    RecordOp::Data(DataOp::Test(test, gen_reg(g)))
                }
                _ => RecordOp::Data(gen_op(g, &mut registers, &mut before)),
            };
            case.ops.extend(before.into_iter().map(RecordOp::Data));
            let mut next = registers.clone();
            if case.run(&mut next, &op).is_some() {
                registers = next;
                case.ops.push(op);
            }
        }
        case.ops.truncate(48);
        case
    })
    .with_shrink(shrink_record_case)
}

/// A module whose table of records is corrupt.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CorruptRecordsCase {
    pub definitions: Vec<Definition>,
    /// Number of bytes that are left of the table after its header
    pub len: Option<usize>,
    /// Offsets in the table after its header, with other bytes
    pub edits: Vec<(usize, u8)>,
    /// Added to the number of records
    pub more_records: u32,
}

/// The module, whose `start/0` gets all the definitions, if there are bytes at
/// all the offsets.
pub fn encode_corrupt_records_module(case: &CorruptRecordsCase) -> Option<Vec<u8>> {
    let call = |def: &Definition| {
        let args = [def.module, def.name].map(|name| Operand::Term(atom(name)));
        RecordOp::Call("records", "get_definition", args.to_vec(), Reg::Y(0))
    };
    let ops = case.definitions.iter().map(call).collect();
    let [mut m, _] = record_modules(&RecordCase { definitions: case.definitions.clone(), ops });
    for (offset, byte) in &case.edits {
        *m.records.2.get_mut(*offset)? = *byte;
    }
    if let Some(len) = case.len {
        if len >= m.records.2.len() {
            return None;
        }
        m.records.2.truncate(len);
    }
    m.records.0 += case.more_records;
    Some(m.encode())
}

#[ephyra::generator]
pub fn corrupt_records_case_support(case: &CorruptRecordsCase) -> bool {
    let definitions = case.definitions.clone();
    (1..=3).contains(&definitions.len())
        && definitions.iter().all(|def| def.module == "m")
        && record_case_support(&RecordCase { definitions, ops: Vec::new() })
        && encode_corrupt_records_module(case).is_some()
}

#[ephyra::shrinker]
fn shrink_corrupt_records_case(case: &CorruptRecordsCase) -> Vec<CorruptRecordsCase> {
    let mut candidates = Vec::new();
    for i in 0..case.edits.len() {
        let mut fewer = case.clone();
        fewer.edits.remove(i);
        candidates.push(fewer);
    }
    for i in 0..case.definitions.len() {
        let mut fewer = case.clone();
        fewer.definitions.remove(i);
        candidates.push(fewer);
    }
    candidates.into_iter().filter(corrupt_records_case_support).collect()
}

#[ephyra::generator(corrupt_records_case_support)]
pub fn corrupt_records_cases() -> impl Gen<Value = CorruptRecordsCase> {
    (|g: &mut Source| {
        let names = &NAMES[..g.int(1usize..=3)];
        let definitions: Vec<_> = names.iter().map(|name| gen_definition(g, "m", name)).collect();
        let case = RecordCase { definitions: definitions.clone(), ops: Vec::new() };
        let size = record_modules(&case)[0].records.2.len();
        let mut case = CorruptRecordsCase { definitions, len: None, edits: vec![], more_records: 0 };
        match g.index(8) {
            0 => case.len = Some(g.int(0..size)),
            1 => case.more_records = *g.pick(&[1, 2, 1000, u32::MAX - 3]),
            _ => {
                let limits = [0, 0x08, 0x17, 0x19, 0x1a, 0x47, 0xf2, 0xea, 0xf9, 0xff];
                for _ in 0..g.int(1usize..=3) {
                    let byte = if g.bool() { *g.pick(&limits) } else { g.int(0u8..=255) };
                    case.edits.push((g.int(0..size), byte));
                }
            }
        }
        case
    })
    .with_shrink(shrink_corrupt_records_case)
}

/// A module that only has records, whose table sometimes is corrupt, and the
/// names of its records.
fn gen_records_module(g: &mut Source, name: &'static str) -> (Module, Vec<&'static str>) {
    let mut m = Module::new(name);
    let mut names = Vec::new();
    for _ in 0..g.int(0usize..=4) {
        // Names can be repeated
        let record = *g.pick(&NAMES);
        let def = gen_definition(g, name, record);
        let default = |(field, value): &(&'static str, _)| (*field, default_arg(&mut m, value));
        let fields: Vec<_> = def.fields.iter().map(default).collect();
        m.record(def.name, def.exported, &fields);
        names.push(record);
    }
    let atoms = m.atoms.len();
    let (count, _, table) = &mut m.records;
    if *count > 0 && g.bool_with(0.3) {
        // The first record has its name and `exported` after one byte
        match g.index(5) {
            0 => table.truncate(g.int(0..table.len())),
            1 => *count += g.int(1u32..=2),
            2 if atoms < 15 => table[g.int(1usize..=2)] = 0xf2,
            3 if table[1] & 0x08 == 0 => table[1] = 0x02,
            // Any atom but `true` is as `false`
            _ if table[1] & 0x08 == 0 && table[2] & 0x08 == 0 => table[2] = table[1],
            _ => {}
        }
    }
    (m, names)
}

/// Modules loaded through `code:load_binary/3`, whose records are queried
/// through `code_server:record_resolver/2`, also after loading a module again.
#[ephyra::generator(crate::bif_case_support, metrics = crate::bif_case_metrics)]
pub fn code_server_record_resolver_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=3) {
            let loaded = MODULES[usize::from(g.bool_with(0.3))];
            let (m, names) = gen_records_module(g, loaded);
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(loaded.as_bytes()),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(m.encode())),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let not_atom = |g: &mut Source, name: &str| {
                    BifArg::Term(match g.index(4) {
                        0 => CompareTerm::Nil,
                        1 => CompareTerm::Int(g.int(-2i64..=2)),
                        2 => CompareTerm::Binary(name.as_bytes().to_vec()),
                        _ => tuple(&[atom(name)]),
                    })
                };
                let module = match g.index(20) {
                    0 => not_atom(g, loaded),
                    1 => BifArg::atom(b"missing"),
                    2..=4 => BifArg::atom(g.pick(&MODULES).as_bytes()),
                    _ => BifArg::atom(loaded.as_bytes()),
                };
                let name = match g.index(20) {
                    0 => not_atom(g, NAMES[0]),
                    // Atoms of the module that are not names of records
                    1 => BifArg::atom(g.pick(&FIELDS).as_bytes()),
                    2..=14 if !names.is_empty() => BifArg::atom(g.pick(&names).as_bytes()),
                    _ => BifArg::atom(g.pick(&NAMES).as_bytes()),
                };
                calls.push(BifCall::new("code_server:record_resolver/2", vec![module, name]));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}
