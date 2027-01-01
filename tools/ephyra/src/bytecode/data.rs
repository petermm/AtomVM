//! Sequences of instructions on terms, with a model of all the registers.

use super::{Arg, Module};
use crate::{compare_term_values, CompareTerm};
use ephyra::{Gen, GenExt, Source};
use std::cmp::Ordering;

/// Registers from `x16` are not in the array of registers of the process.
pub const X_COUNT: usize = 19;
pub const Y_COUNT: usize = 20;

/// Y registers after those of the model: for `catch` and for a result.
pub(super) const CATCH: Arg = Arg::Y(20);
pub(super) const OUTER_CATCH: Arg = Arg::Y(21);
pub(super) const SAVED: Arg = Arg::Y(22);
const FRAME: u32 = 23;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Reg {
    X(u8),
    Y(u8),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Operand {
    Reg(Reg),
    /// A register with a type, as the compiler adds since OTP 25
    Typed(Reg),
    Term(CompareTerm),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Test {
    /// Opcode of a type test with one operand
    Type(u8, Operand),
    /// Opcode of a comparison
    Compare(u8, Operand, Operand),
    TaggedTuple(Operand, u32, &'static str),
    Arity(Reg, u32),
    MapFields(Reg, Vec<Operand>),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RaiseBy {
    /// Opcode with a value as its operand
    Op(u8),
    IfEnd,
    /// `erlang:Class/1`
    Call(&'static str),
    /// `raw_raise` with a class and an empty stacktrace
    Raw(&'static str),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CatchBy {
    Try,
    /// Raised again by the first `try`
    Rethrow,
    Catch,
}

/// `live` is the number of X registers that are kept, others are set to 0
/// after the instruction. Everything is set to 0 after an exception.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DataOp {
    Move(Operand, Reg),
    Swap(Reg, Reg),
    PutList(Operand, Operand, Reg, u8),
    PutTuple(Vec<Operand>, Reg, u8),
    /// `put_tuple2` and then `set_tuple_element`
    SetElement(Vec<Operand>, u32, Operand, Reg, u8),
    GetList(Reg, Reg, Reg),
    /// `get_hd` or `get_tl`
    GetHead(Reg, Reg),
    GetTail(Reg, Reg),
    GetElement(Reg, u32, Reg),
    UpdateRecord { reuse: bool, src: Reg, updates: Vec<(u32, Operand)>, to: Reg, live: u8 },
    /// Sets the register to `true` or `false`
    Test(Test, Reg),
    /// Sets the register to the index of the value, or -1
    SelectVal(Operand, Vec<CompareTerm>, Reg),
    SelectArity(Reg, Vec<u32>, Reg),
    /// Sets the last register to `true`, or to `false` and the others to 0
    GetMapElements(Reg, Vec<(Operand, Reg)>, Reg),
    /// `put_map_exact` or `put_map_assoc`
    UpdateMap { exact: bool, src: Operand, pairs: Vec<(Operand, Operand)>, to: Reg, live: u8 },
    /// With a fail label, sets the register to `fail` if the BIF fails.
    Bif { name: &'static str, args: Vec<Operand>, fail: bool, to: Reg, live: u8 },
    /// `None` is `fnegate` of the first operand.
    Float { op: Option<char>, args: [Operand; 2], fail: bool, to: Reg, live: u8 },
    Raise { by: RaiseBy, catch: CatchBy, value: Operand, to: Reg },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DataCase {
    pub ops: Vec<DataOp>,
}

pub(super) fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

pub(super) fn boolean(value: bool) -> CompareTerm {
    atom(if value { "true" } else { "false" })
}

pub(super) fn tuple(items: &[CompareTerm]) -> CompareTerm {
    CompareTerm::Tuple(items.to_vec())
}

pub(super) fn equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

/// Terms in a term, and its depth.
fn term_size(term: &CompareTerm) -> (usize, usize) {
    let add = |(size, depth): (usize, usize), item: &CompareTerm| {
        let (item_size, item_depth) = term_size(item);
        (size + item_size, depth.max(item_depth + 1))
    };
    match term {
        CompareTerm::Tuple(items) => items.iter().fold((1, 1), add),
        CompareTerm::List(heads, tail) => heads.iter().chain([&**tail]).fold((1, 1), add),
        CompareTerm::Map(entries) => {
            entries.iter().flat_map(|(key, value)| [key, value]).fold((1, 1), add)
        }
        CompareTerm::Record { fields, .. } => {
            fields.iter().map(|(_, value)| value).fold((1, 1), add)
        }
        _ => (1, 1),
    }
}

/// Encodes a term in the external term format, without its version.
pub fn encode_etf(term: &CompareTerm, out: &mut Vec<u8>) {
    let count = |len: usize| (len as u32).to_be_bytes();
    match term {
        CompareTerm::Nil => out.push(106),
        CompareTerm::Int(value) => match i32::try_from(*value) {
            Ok(value) => {
                out.push(98);
                out.extend(value.to_be_bytes());
            }
            Err(_) => {
                out.extend([110, 8, u8::from(*value < 0)]);
                out.extend(value.unsigned_abs().to_le_bytes());
            }
        },
        CompareTerm::Float(bits) => {
            out.push(70);
            out.extend(bits.to_be_bytes());
        }
        CompareTerm::Atom(name) => {
            out.extend([119, name.len() as u8]);
            out.extend(name);
        }
        CompareTerm::Binary(bytes) => {
            out.push(109);
            out.extend(count(bytes.len()));
            out.extend(bytes);
        }
        CompareTerm::Bitstring { bytes, bits } => {
            out.push(77);
            out.extend(count(bytes.len()));
            out.push((bits % 8) as u8);
            out.extend(bytes);
        }
        CompareTerm::Tuple(items) => {
            out.extend([104, items.len() as u8]);
            items.iter().for_each(|item| encode_etf(item, out));
        }
        CompareTerm::List(heads, tail) => {
            out.push(108);
            out.extend(count(heads.len()));
            heads.iter().chain([&**tail]).for_each(|item| encode_etf(item, out));
        }
        CompareTerm::Map(entries) => {
            out.push(116);
            out.extend(count(entries.len()));
            for (key, value) in entries {
                encode_etf(key, out);
                encode_etf(value, out);
            }
        }
        CompareTerm::BigInt { neg, digits } => {
            out.extend([110, 4 * digits.len() as u8, u8::from(*neg)]);
            out.extend(digits.iter().flat_map(|digit| digit.to_le_bytes()));
        }
        CompareTerm::Record { module, name, exported, fields } => {
            out.push(67);
            out.extend(count(fields.len()));
            out.push(u8::from(*exported));
            let names = [module, name].into_iter().chain(fields.iter().map(|(name, _)| name));
            names.for_each(|name| encode_etf(&CompareTerm::Atom(name.clone()), out));
            fields.iter().for_each(|(_, value)| encode_etf(value, out));
        }
        CompareTerm::Ref(_)
        | CompareTerm::Fun(_)
        | CompareTerm::Pid(_)
        | CompareTerm::Port(_)
        | CompareTerm::DistHandle
        | CompareTerm::ExternalPid
        | CompareTerm::ExternalRef => {
            unreachable!("not a literal: {term:?}")
        }
    }
}

/// Result of an instruction. `Fail` is a jump to its fail label.
enum Outcome {
    Value(CompareTerm),
    Raise(CompareTerm),
    Fail,
}

use Outcome::{Fail, Raise, Value};

/// Values of the registers.
#[derive(Clone)]
pub struct Registers {
    pub(super) x: Vec<CompareTerm>,
    pub(super) y: Vec<CompareTerm>,
}

impl Default for Registers {
    fn default() -> Self {
        Registers {
            x: vec![CompareTerm::Int(0); X_COUNT],
            y: vec![CompareTerm::Nil; Y_COUNT],
        }
    }
}

impl Registers {
    pub(super) fn get(&self, reg: Reg) -> &CompareTerm {
        match reg {
            Reg::X(i) => &self.x[i as usize],
            Reg::Y(i) => &self.y[i as usize],
        }
    }

    pub(super) fn set(&mut self, reg: Reg, value: CompareTerm) -> Option<()> {
        let (size, depth) = term_size(&value);
        if size > 48 || depth > 5 {
            return None;
        }
        match reg {
            Reg::X(i) => self.x[i as usize] = value,
            Reg::Y(i) => self.y[i as usize] = value,
        }
        Some(())
    }

    pub(super) fn read(&self, operand: &Operand) -> CompareTerm {
        match operand {
            Operand::Reg(reg) | Operand::Typed(reg) => self.get(*reg).clone(),
            Operand::Term(term) => term.clone(),
        }
    }

    /// The value of an operand that is read after garbage collection.
    pub(super) fn read_live(&self, operand: &Operand, live: u8) -> Option<CompareTerm> {
        match operand {
            Operand::Reg(Reg::X(i)) | Operand::Typed(Reg::X(i)) if *i >= live => None,
            _ => Some(self.read(operand)),
        }
    }

    pub(super) fn read_all(&self, operands: &[Operand], live: u8) -> Option<Vec<CompareTerm>> {
        operands.iter().map(|operand| self.read_live(operand, live)).collect()
    }

    pub(super) fn keep(&mut self, live: u8) {
        self.x[live as usize..].fill(CompareTerm::Int(0));
    }

    fn finish(&mut self, outcome: Outcome, to: Reg, live: u8) -> Option<()> {
        match outcome {
            Value(value) => {
                self.keep(live);
                self.set(to, value)
            }
            Fail => {
                self.keep(live);
                self.set(to, atom("fail"))
            }
            Raise(reason) => {
                self.keep(0);
                self.set(to, tuple(&[atom("error"), reason]))
            }
        }
    }

    /// Runs an instruction, or returns `None` if the compiler would not
    /// generate it.
    pub(super) fn step(&mut self, op: &DataOp) -> Option<()> {
        match op {
            DataOp::Move(from, to) => self.set(*to, self.read(from)),
            DataOp::Swap(a, b) => {
                let (old_a, old_b) = (self.get(*a).clone(), self.get(*b).clone());
                self.set(*a, old_b)?;
                self.set(*b, old_a)
            }
            DataOp::PutList(head, tail, to, live) => {
                let mut heads = vec![self.read_live(head, *live)?];
                let tail = match self.read_live(tail, *live)? {
                    CompareTerm::List(more, tail) => {
                        heads.extend(more);
                        tail
                    }
                    tail => Box::new(tail),
                };
                self.finish(Value(CompareTerm::List(heads, tail)), *to, *live)
            }
            DataOp::PutTuple(items, to, live) => {
                let items = self.read_all(items, *live)?;
                self.finish(Value(CompareTerm::Tuple(items)), *to, *live)
            }
            DataOp::SetElement(items, index, value, to, live) => {
                let mut items = self.read_all(items, *live)?;
                if matches!(value, Operand::Reg(reg) | Operand::Typed(reg) if reg == to) {
                    return None;
                }
                *items.get_mut(*index as usize)? = self.read_live(value, *live)?;
                self.finish(Value(CompareTerm::Tuple(items)), *to, *live)
            }
            DataOp::GetList(from, head, tail) => {
                let (first, rest) = self.uncons(*from)?;
                self.set(*head, first)?;
                self.set(*tail, rest)
            }
            DataOp::GetHead(from, to) => {
                let (head, _) = self.uncons(*from)?;
                self.set(*to, head)
            }
            DataOp::GetTail(from, to) => {
                let (_, tail) = self.uncons(*from)?;
                self.set(*to, tail)
            }
            DataOp::GetElement(from, index, to) => {
                let item = self.items(*from)?.get(*index as usize)?.clone();
                self.set(*to, item)
            }
            DataOp::UpdateRecord { src, updates, to, live, .. } => {
                self.read_live(&Operand::Reg(*src), *live)?;
                let mut items = self.items(*src)?.to_vec();
                if updates.is_empty() {
                    return None;
                }
                for (i, (index, value)) in updates.iter().enumerate() {
                    if updates[..i].iter().any(|(other, _)| other == index) {
                        return None;
                    }
                    *items.get_mut(*index as usize)? = self.read_live(value, *live)?;
                }
                self.finish(Value(CompareTerm::Tuple(items)), *to, *live)
            }
            DataOp::Test(test, to) => {
                let result = self.test(test)?;
                self.set(*to, boolean(result))
            }
            DataOp::SelectVal(value, choices, to) => {
                let value = self.read(value);
                let index = choices.iter().position(|choice| equal(choice, &value));
                self.set(*to, CompareTerm::Int(index.map_or(-1, |index| index as i64)))
            }
            DataOp::SelectArity(from, choices, to) => {
                let arity = self.items(*from)?.len() as u32;
                let index = choices.iter().position(|choice| *choice == arity);
                self.set(*to, CompareTerm::Int(index.map_or(-1, |index| index as i64)))
            }
            DataOp::GetMapElements(from, elements, to) => {
                let entries = self.entries(*from)?.to_vec();
                let written = |reg: &Reg| elements.iter().any(|(_, to)| to == reg);
                let mut values = Vec::new();
                for (i, (key, element_to)) in elements.iter().enumerate() {
                    let is_last = i + 1 == elements.len();
                    if elements[..i].iter().any(|(_, other)| other == element_to)
                        || (element_to == from && !is_last)
                        || matches!(key, Operand::Reg(reg) | Operand::Typed(reg) if written(reg))
                    {
                        return None;
                    }
                    let key = self.read(key);
                    values.push(entries.iter().find(|(k, _)| equal(k, &key)).map(|(_, v)| v));
                }
                let found = !values.is_empty() && values.iter().all(Option::is_some);
                if values.is_empty() {
                    return None;
                }
                for ((_, element_to), value) in elements.iter().zip(values) {
                    let value = value.filter(|_| found).cloned();
                    self.set(*element_to, value.unwrap_or(CompareTerm::Int(0)))?;
                }
                self.set(*to, boolean(found))
            }
            DataOp::UpdateMap { exact, src, pairs, to, live } => {
                let CompareTerm::Map(mut entries) = self.read_live(src, *live)? else {
                    return None;
                };
                let mut keys: Vec<CompareTerm> = Vec::new();
                let mut missing = None;
                for (key, value) in pairs {
                    let (key, value) =
                        (self.read_live(key, *live)?, self.read_live(value, *live)?);
                    if keys.iter().any(|other| equal(other, &key)) {
                        return None;
                    }
                    keys.push(key.clone());
                    match entries.iter_mut().find(|(k, _)| equal(k, &key)) {
                        Some((_, old)) => *old = value,
                        None if *exact => missing = missing.or(Some(key)),
                        None => entries.push((key, value)),
                    }
                }
                if keys.is_empty() {
                    return None;
                }
                entries.sort_by(|(a, _), (b, _)| compare_term_values(a, b, true));
                let outcome = match missing {
                    Some(key) => Raise(tuple(&[atom("badkey"), key])),
                    None => Value(CompareTerm::Map(entries)),
                };
                self.finish(outcome, *to, *live)
            }
            DataOp::Bif { name, args, fail, to, live } => {
                let is_gc = bif(name)?.2;
                let live = if is_gc { *live } else { X_COUNT as u8 };
                let args = self.read_all(args, live)?;
                let outcome = match bif_outcome(name, &args)? {
                    Raise(_) if *fail => Fail,
                    outcome => outcome,
                };
                self.finish(outcome, *to, live)
            }
            DataOp::Float { op, args, fail, to, live } => {
                let args = [self.read(&args[0]), self.read(&args[1])];
                let badarith = Raise(atom("badarith"));
                let outcome = match (as_float(&args[0]), as_float(&args[1])) {
                    (Some(a), Some(b)) => {
                        let result = match op {
                            Some('+') => a + b,
                            Some('-') => a - b,
                            Some('*') => a * b,
                            Some(_) => a / b,
                            None => -a,
                        };
                        match result.is_finite() {
                            true => Value(CompareTerm::Float(result.to_bits())),
                            false if *fail => Fail,
                            false => badarith,
                        }
                    }
                    _ => badarith,
                };
                self.finish(outcome, *to, *live)
            }
            DataOp::Raise { by, catch, value, to } => {
                let value = self.read(value);
                let tagged = |tag: &str| ("error", tuple(&[atom(tag), value.clone()]));
                let (class, reason) = match by {
                    RaiseBy::Op(72) => tagged("badmatch"),
                    RaiseBy::Op(74) => tagged("case_clause"),
                    RaiseBy::Op(107) => tagged("try_clause"),
                    RaiseBy::Op(180) => tagged("badrecord"),
                    RaiseBy::Op(_) => return None,
                    RaiseBy::IfEnd => ("error", atom("if_clause")),
                    RaiseBy::Call(class) | RaiseBy::Raw(class) => (*class, value.clone()),
                };
                self.keep(0);
                match catch {
                    CatchBy::Catch => self.set(*to, reason),
                    _ => self.set(*to, tuple(&[atom(class), reason])),
                }
            }
        }
    }

    fn uncons(&self, reg: Reg) -> Option<(CompareTerm, CompareTerm)> {
        let CompareTerm::List(heads, tail) = self.get(reg) else {
            return None;
        };
        let rest = match &heads[1..] {
            [] => (**tail).clone(),
            rest => CompareTerm::List(rest.to_vec(), tail.clone()),
        };
        Some((heads[0].clone(), rest))
    }

    fn items(&self, reg: Reg) -> Option<&[CompareTerm]> {
        match self.get(reg) {
            CompareTerm::Tuple(items) => Some(items),
            _ => None,
        }
    }

    fn entries(&self, reg: Reg) -> Option<&[(CompareTerm, CompareTerm)]> {
        match self.get(reg) {
            CompareTerm::Map(entries) => Some(entries),
            _ => None,
        }
    }

    fn test(&self, test: &Test) -> Option<bool> {
        Some(match test {
            Test::Type(opcode, value) => {
                use CompareTerm::{
                    Atom, BigInt, Binary, Bitstring, Float, Int, List, Map, Nil, Tuple,
                };
                let value = self.read(value);
                match opcode {
                    45 => matches!(value, Int(_) | BigInt { .. }),
                    46 => matches!(value, Float(_)),
                    47 => matches!(value, Int(_) | BigInt { .. } | Float(_)),
                    48 => matches!(value, Atom(_)),
                    // is_pid, is_reference, is_port and is_function
                    49 | 50 | 51 | 77 => false,
                    52 => value == Nil,
                    53 => matches!(value, Binary(_)),
                    55 => matches!(value, Nil | List(..)),
                    56 => matches!(value, List(..)),
                    57 => matches!(value, Tuple(_)),
                    114 => value == boolean(true) || value == boolean(false),
                    129 => matches!(value, Binary(_) | Bitstring { .. }),
                    156 => matches!(value, Map(_)),
                    _ => return None,
                }
            }
            Test::Compare(opcode, a, b) => {
                let (a, b) = (self.read(a), self.read(b));
                let ordering = compare_term_values(&a, &b, *opcode >= 43);
                match opcode {
                    39 => ordering.is_lt(),
                    40 => ordering.is_ge(),
                    41 | 43 => ordering.is_eq(),
                    42 | 44 => ordering.is_ne(),
                    _ => return None,
                }
            }
            Test::TaggedTuple(value, arity, tag) => match self.read(value) {
                _ if *arity == 0 => return None,
                CompareTerm::Tuple(items) => {
                    items.len() == *arity as usize && items[0] == atom(tag)
                }
                _ => false,
            },
            Test::Arity(reg, arity) => self.items(*reg)?.len() == *arity as usize,
            Test::MapFields(reg, keys) => {
                let entries = self.entries(*reg)?;
                if keys.is_empty() {
                    return None;
                }
                keys.iter().all(|key| {
                    let key = self.read(key);
                    entries.iter().any(|(k, _)| equal(k, &key))
                })
            }
        })
    }
}

fn as_float(term: &CompareTerm) -> Option<f64> {
    match term {
        CompareTerm::Int(value) => Some(*value as f64),
        CompareTerm::Float(bits) => Some(f64::from_bits(*bits)),
        _ => None,
    }
}

/// BIFs with their arity, and whether they may collect garbage. Their results
/// are covered by the tests of `bif.c`.
const BIFS: [(&str, usize, bool); 14] = [
    ("node", 0, false),
    ("hd", 1, false),
    ("tuple_size", 1, false),
    ("not", 1, false),
    ("element", 2, false),
    ("map_get", 2, false),
    ("=:=", 2, false),
    ("is_integer", 3, false),
    ("length", 1, true),
    ("map_size", 1, true),
    ("+", 2, true),
    ("div", 2, true),
    ("bit_size", 1, true),
    ("binary_part", 3, true),
];

fn bif(name: &str) -> Option<(&'static str, usize, bool)> {
    BIFS.into_iter().find(|(other, _, _)| *other == name)
}

fn bif_outcome(name: &str, args: &[CompareTerm]) -> Option<Outcome> {
    use CompareTerm::{Binary, Bitstring, Int, List, Map, Nil, Tuple};
    let badarg = Raise(atom("badarg"));
    let badarith = Raise(atom("badarith"));
    let size = |value: usize| Value(Int(value as i64));
    Some(match (name, args) {
        ("node", []) => Value(atom("nonode@nohost")),
        ("hd", [List(heads, _)]) => Value(heads[0].clone()),
        ("tuple_size", [Tuple(items)]) => size(items.len()),
        ("not", [value]) if *value == boolean(true) => Value(boolean(false)),
        ("not", [value]) if *value == boolean(false) => Value(boolean(true)),
        ("element", [Int(index), Tuple(items)]) => {
            let index = usize::try_from(*index).ok().and_then(|index| index.checked_sub(1));
            match index.and_then(|index| items.get(index)) {
                Some(item) => Value(item.clone()),
                None => badarg,
            }
        }
        ("map_get", [key, Map(entries)]) => match entries.iter().find(|(k, _)| equal(k, key)) {
            Some((_, value)) => Value(value.clone()),
            None => Raise(tuple(&[atom("badkey"), key.clone()])),
        },
        ("=:=", [a, b]) => Value(boolean(equal(a, b))),
        ("is_integer", [value, Int(min), Int(max)]) => Value(boolean(match value {
            Int(value) => min <= value && value <= max,
            _ => false,
        })),
        ("length", [Nil]) => size(0),
        ("length", [List(heads, tail)]) if **tail == Nil => size(heads.len()),
        ("map_size", [Map(entries)]) => size(entries.len()),
        ("map_get", [_, value]) | ("map_size", [value]) => {
            Raise(tuple(&[atom("badmap"), value.clone()]))
        }
        ("+", [Int(a), Int(b)]) => Value(Int(a.checked_add(*b)?)),
        ("+", [a, b]) => match (as_float(a), as_float(b)) {
            (Some(a), Some(b)) if (a + b).is_finite() => {
                Value(CompareTerm::Float((a + b).to_bits()))
            }
            _ => badarith,
        },
        ("div", [Int(a), Int(b)]) if *b != 0 => Value(Int(a.checked_div(*b)?)),
        ("div", [_, _]) => badarith,
        ("bit_size", [Binary(bytes)]) => size(bytes.len() * 8),
        ("bit_size", [Bitstring { bits, .. }]) => size(*bits),
        ("binary_part", [Binary(bytes), Int(pos), Int(len)]) => {
            let end = pos.checked_add(*len);
            let len_ok = |value: i64| (0..=bytes.len() as i64).contains(&value);
            match end {
                Some(end) if len_ok(*pos) && len_ok(end) => {
                    let (from, to) = (*pos.min(&end), *pos.max(&end));
                    Value(Binary(bytes[from as usize..to as usize].to_vec()))
                }
                _ => badarg,
            }
        }
        _ => badarg,
    })
}

/// Values of the X and then the Y registers after all the instructions.
pub fn data_expected(case: &DataCase) -> Option<CompareTerm> {
    let mut registers = Registers::default();
    for op in &case.ops {
        registers.step(op)?;
    }
    Some(CompareTerm::Tuple([registers.x, registers.y].concat()))
}

pub(super) fn reg_arg(reg: Reg) -> Arg {
    match reg {
        Reg::X(i) => Arg::X(i as u32),
        Reg::Y(i) => Arg::Y(i as u32),
    }
}

pub(super) fn term_arg(m: &mut Module, term: &CompareTerm) -> Arg {
    match term {
        CompareTerm::Nil => Arg::Nil,
        CompareTerm::Int(value) => Arg::Int(*value),
        _ => {
            let mut encoded = Vec::new();
            encode_etf(term, &mut encoded);
            m.literal(&encoded)
        }
    }
}

pub(super) fn operand_arg(m: &mut Module, operand: &Operand) -> Arg {
    match operand {
        Operand::Reg(reg) => reg_arg(*reg),
        Operand::Typed(Reg::X(i)) => Arg::TypedX(*i as u32),
        Operand::Typed(Reg::Y(i)) => Arg::TypedY(*i as u32),
        Operand::Term(term) => term_arg(m, term),
    }
}

pub(super) fn operand_args(m: &mut Module, operands: &[Operand]) -> Vec<Arg> {
    operands.iter().map(|operand| operand_arg(m, operand)).collect()
}

/// Sets the X registers that are not live to 0.
pub(super) fn emit_keep(m: &mut Module, live: u8, to: Reg) {
    for i in live..X_COUNT as u8 {
        if to != Reg::X(i) {
            m.op(64, &[Arg::Int(0), Arg::X(i as u32)]); // move
        }
    }
}

/// Emits instructions that may raise. `emit` gets the label to jump to in
/// order to fail.
pub(super) fn emit_protected(m: &mut Module, to: Reg, live: u8, emit: impl FnOnce(&mut Module, Arg)) {
    let [catch, fail, done] = std::array::from_fn(|_| m.new_label());
    m.op(104, &[CATCH, catch]); // try
    emit(m, fail);
    m.op(105, &[CATCH]); // try_end
    emit_keep(m, live, to);
    m.op(61, &[done]); // jump
    m.label(fail);
    m.op(105, &[CATCH]);
    m.op(64, &[Arg::Atom("fail"), reg_arg(to)]);
    emit_keep(m, live, to);
    m.op(61, &[done]);
    m.label(catch);
    emit_try_case(m, CATCH, to);
    m.label(done);
}

/// Sets the register to the class and the reason of an exception.
fn emit_try_case(m: &mut Module, catch: Arg, to: Reg) {
    use Arg::{List, U, X};
    let (list, done) = (m.new_label(), m.new_label());
    m.op(106, &[catch]); // try_case
    m.op(16, &[U(3), U(3)]); // test_heap
    m.op(164, &[SAVED, List(2), X(0), X(1)]); // put_tuple2
    m.op(64, &[X(2), X(0)]);
    m.op(160, &[]); // build_stacktrace
    m.op(55, &[list, X(0)]); // is_list
    m.op(61, &[done]);
    m.label(list);
    m.op(64, &[Arg::Atom("no_stacktrace"), SAVED]);
    m.label(done);
    m.op(64, &[SAVED, reg_arg(to)]);
    emit_keep(m, 0, to);
}

/// Sets the register to `true` or `false`.
fn emit_test(m: &mut Module, to: Reg, emit: impl FnOnce(&mut Module, Arg)) {
    let (fail, done) = (m.new_label(), m.new_label());
    emit(m, fail);
    m.op(64, &[Arg::Atom("true"), reg_arg(to)]);
    m.op(61, &[done]);
    m.label(fail);
    m.op(64, &[Arg::Atom("false"), reg_arg(to)]);
    m.label(done);
}

fn emit_select(
    m: &mut Module,
    opcode: u8,
    value: Arg,
    choices: Vec<Arg>,
    to: Reg,
) {
    let (default, done) = (m.new_label(), m.new_label());
    let labels: Vec<Arg> = choices.iter().map(|_| m.new_label()).collect();
    let mut args = vec![value, default, Arg::List(2 * choices.len() as u32)];
    args.extend(choices.into_iter().zip(&labels).flat_map(|(choice, label)| [choice, *label]));
    m.op(opcode, &args);
    for (i, label) in labels.into_iter().enumerate() {
        m.label(label);
        m.op(64, &[Arg::Int(i as i64), reg_arg(to)]);
        m.op(61, &[done]);
    }
    m.label(default);
    m.op(64, &[Arg::Int(-1), reg_arg(to)]);
    m.label(done);
}

fn emit(m: &mut Module, op: &DataOp) {
    use Arg::{Atom, List, Nil, U, X};
    match op {
        DataOp::Move(from, to) => {
            let from = operand_arg(m, from);
            m.op(64, &[from, reg_arg(*to)]);
        }
        DataOp::Swap(a, b) => m.op(169, &[reg_arg(*a), reg_arg(*b)]),
        DataOp::PutList(head, tail, to, live) => {
            let (head, tail) = (operand_arg(m, head), operand_arg(m, tail));
            m.op(16, &[U(2), U(*live as u32)]); // test_heap
            m.op(69, &[head, tail, reg_arg(*to)]);
            emit_keep(m, *live, *to);
        }
        DataOp::PutTuple(items, to, live) => {
            emit_put_tuple(m, items, *to, *live);
            emit_keep(m, *live, *to);
        }
        DataOp::SetElement(items, index, value, to, live) => {
            emit_put_tuple(m, items, *to, *live);
            let value = operand_arg(m, value);
            m.op(67, &[value, reg_arg(*to), U(*index)]);
            emit_keep(m, *live, *to);
        }
        DataOp::GetList(from, head, tail) => {
            m.op(65, &[reg_arg(*from), reg_arg(*head), reg_arg(*tail)]);
        }
        DataOp::GetHead(from, to) => m.op(162, &[reg_arg(*from), reg_arg(*to)]),
        DataOp::GetTail(from, to) => m.op(163, &[reg_arg(*from), reg_arg(*to)]),
        DataOp::GetElement(from, index, to) => {
            m.op(66, &[reg_arg(*from), U(*index), reg_arg(*to)]);
        }
        DataOp::UpdateRecord { .. } => unreachable!("needs the size of the record"),
        DataOp::Test(test, to) => {
            let (opcode, args) = match test {
                Test::Type(opcode, value) => (*opcode, vec![operand_arg(m, value)]),
                Test::Compare(opcode, a, b) => {
                    (*opcode, vec![operand_arg(m, a), operand_arg(m, b)])
                }
                Test::TaggedTuple(value, arity, tag) => {
                    (159, vec![operand_arg(m, value), U(*arity), Atom(tag)])
                }
                Test::Arity(reg, arity) => (58, vec![reg_arg(*reg), U(*arity)]),
                Test::MapFields(reg, keys) => {
                    let mut args = vec![reg_arg(*reg), List(keys.len() as u32)];
                    args.extend(operand_args(m, keys));
                    (157, args)
                }
            };
            emit_test(m, *to, |m, fail| m.op(opcode, &[&[fail], &args[..]].concat()));
        }
        DataOp::SelectVal(value, choices, to) => {
            let value = operand_arg(m, value);
            let choices = choices.iter().map(|choice| term_arg(m, choice)).collect();
            emit_select(m, 59, value, choices, *to);
        }
        DataOp::SelectArity(from, choices, to) => {
            let choices = choices.iter().map(|arity| U(*arity)).collect();
            emit_select(m, 60, reg_arg(*from), choices, *to);
        }
        DataOp::GetMapElements(from, elements, to) => {
            let mut args = vec![reg_arg(*from), List(2 * elements.len() as u32)];
            for (key, element_to) in elements {
                args.extend([operand_arg(m, key), reg_arg(*element_to)]);
            }
            let (fail, done) = (m.new_label(), m.new_label());
            m.op(158, &[&[fail], &args[..]].concat());
            m.op(64, &[Atom("true"), reg_arg(*to)]);
            m.op(61, &[done]);
            m.label(fail);
            for (_, element_to) in elements {
                m.op(64, &[Arg::Int(0), reg_arg(*element_to)]);
            }
            m.op(64, &[Atom("false"), reg_arg(*to)]);
            m.label(done);
        }
        DataOp::UpdateMap { exact, src, pairs, to, live } => {
            let opcode = if *exact { 155 } else { 154 };
            let src = operand_arg(m, src);
            let count = 2 * pairs.len() as u32;
            let mut args = vec![Arg::Label(0), src, reg_arg(*to), U(*live as u32), List(count)];
            for (key, value) in pairs {
                args.extend([operand_arg(m, key), operand_arg(m, value)]);
            }
            emit_protected(m, *to, *live, |m, _| m.op(opcode, &args));
        }
        DataOp::Bif { name, args, fail, to, live } => {
            let (name, arity, is_gc) = bif(name).unwrap();
            let import = m.import("erlang", name, arity as u32);
            let args = operand_args(m, args);
            let live = if is_gc { *live } else { X_COUNT as u8 };
            emit_protected(m, *to, live, |m, fail_label| {
                let fail_label = if *fail { fail_label } else { Arg::Label(0) };
                let mut operands = Vec::new();
                if arity > 0 {
                    operands.push(fail_label);
                }
                if is_gc {
                    operands.push(U(live as u32));
                }
                operands.push(import);
                operands.extend(args);
                operands.push(reg_arg(*to));
                let opcodes = if is_gc { [0, 124, 125, 152] } else { [9, 10, 11, 185] };
                m.op(opcodes[arity], &operands);
            });
        }
        DataOp::Float { op, args, fail, to, live } => {
            let operands = [operand_arg(m, &args[0]), operand_arg(m, &args[1])];
            emit_protected(m, *to, *live, |m, fail_label| {
                let fail_label = if *fail { fail_label } else { Arg::Label(0) };
                for (i, operand) in operands.into_iter().enumerate() {
                    // Only fconv accepts an integer or another term
                    let is_float = matches!(&args[i], Operand::Term(CompareTerm::Float(_)));
                    m.op(if is_float { 96 } else { 97 }, &[operand, Arg::Fr(i as u32)]);
                }
                let (a, b, result) = (Arg::Fr(0), Arg::Fr(1), Arg::Fr(15));
                match op {
                    Some('+') => m.op(98, &[fail_label, a, b, result]),
                    Some('-') => m.op(99, &[fail_label, a, b, result]),
                    Some('*') => m.op(100, &[fail_label, a, b, result]),
                    Some(_) => m.op(101, &[fail_label, a, b, result]),
                    None => m.op(102, &[fail_label, a, result]),
                }
                m.op(16, &[Arg::Alloc { words: 0, floats: 1 }, U(*live as u32)]);
                m.op(96, &[result, reg_arg(*to)]); // fmove
            });
        }
        DataOp::Raise { by, catch, value, to } => {
            let value = operand_arg(m, value);
            let (handler, outer) = (m.new_label(), m.new_label());
            if *catch == CatchBy::Rethrow {
                m.op(104, &[OUTER_CATCH, outer]); // try
            }
            let opcode = if *catch == CatchBy::Catch { 62 } else { 104 };
            m.op(opcode, &[CATCH, handler]);
            match by {
                RaiseBy::Op(opcode) => m.op(*opcode, &[value]),
                RaiseBy::IfEnd => m.op(73, &[]),
                RaiseBy::Call(class) => {
                    let import = m.import("erlang", class, 1);
                    m.op(64, &[value, X(0)]);
                    m.op(7, &[U(1), import]); // call_ext
                }
                RaiseBy::Raw(class) => {
                    m.op(64, &[value, X(1)]);
                    m.op(64, &[Atom(class), X(0)]);
                    m.op(64, &[Nil, X(2)]);
                    m.op(161, &[]); // raw_raise
                }
            }
            m.label(handler);
            match catch {
                CatchBy::Try => emit_try_case(m, CATCH, *to),
                CatchBy::Rethrow => {
                    m.op(106, &[CATCH]); // try_case
                    m.op(108, &[X(2), X(1)]); // raise
                    m.label(outer);
                    emit_try_case(m, OUTER_CATCH, *to);
                }
                CatchBy::Catch => {
                    // The reason, or `{'EXIT', Reason}`, or `{'EXIT', {Reason, Stacktrace}}`
                    m.op(63, &[CATCH]); // catch_end
                    let indexes: &[u32] = match by {
                        RaiseBy::Call("throw") | RaiseBy::Raw("throw") => &[],
                        RaiseBy::Call("exit") | RaiseBy::Raw("exit") => &[1],
                        _ => &[1, 0],
                    };
                    for index in indexes {
                        m.op(66, &[X(0), U(*index), X(0)]); // get_tuple_element
                    }
                    m.op(64, &[X(0), reg_arg(*to)]);
                    emit_keep(m, 0, *to);
                }
            }
        }
    }
}

fn emit_put_tuple(m: &mut Module, items: &[Operand], to: Reg, live: u8) {
    let args = operand_args(m, items);
    let count = args.len() as u32;
    m.op(16, &[Arg::U(1 + count), Arg::U(live as u32)]); // test_heap
    m.op(164, &[&[reg_arg(to), Arg::List(count)], &args[..]].concat());
}

/// Starts `start/0`, with the initial values of the registers.
pub(super) fn emit_start(m: &mut Module) {
    use Arg::{List, U, Y};
    m.function("start", 0);
    m.op(12, &[U(FRAME), U(0)]); // allocate
    let mut init = vec![List(FRAME)];
    init.extend((0..FRAME).map(Y));
    m.op(172, &init); // init_yregs
    emit_keep(m, 0, Reg::Y(0));
}

/// Emits an operation, that starts with the values of the registers.
pub(super) fn emit_op(m: &mut Module, op: &DataOp, registers: &Registers) {
    let DataOp::UpdateRecord { reuse, src, updates, to, live } = op else {
        return emit(m, op);
    };
    use Arg::{List, U};
    let size = registers.items(*src).unwrap().len() as u32;
    m.op(16, &[U(1 + size), U(*live as u32)]);
    let hint = Arg::Atom(if *reuse { "reuse" } else { "copy" });
    let mut args = vec![hint, U(size), reg_arg(*src), reg_arg(*to)];
    args.push(List(2 * updates.len() as u32));
    for (index, value) in updates {
        args.extend([U(*index + 1), operand_arg(m, value)]);
    }
    m.op(181, &args);
    emit_keep(m, *live, *to);
}

/// Returns a tuple with all the registers.
pub(super) fn emit_return(m: &mut Module) {
    use Arg::{List, U, X, Y};
    let count = (X_COUNT + Y_COUNT) as u32;
    m.op(16, &[U(1 + count), U(X_COUNT as u32)]);
    let mut result = vec![X(0), List(count)];
    result.extend((0..X_COUNT as u32).map(X));
    result.extend((0..Y_COUNT as u32).map(Y));
    m.op(164, &result); // put_tuple2
    m.op(18, &[U(FRAME)]); // deallocate
    m.op(19, &[]); // return
}

/// A module whose `start/0` returns a tuple with all the registers.
pub fn encode_data_module(case: &DataCase) -> Vec<u8> {
    let mut m = Module::new("m");
    m.set_line_info(b"probe.erl", 7);
    let mut registers = Registers::default();
    emit_start(&mut m);
    for op in &case.ops {
        emit_op(&mut m, op, &registers);
        registers.step(op).unwrap();
    }
    emit_return(&mut m);
    m.encode()
}

#[ephyra::generator]
pub fn data_case_support(case: &DataCase) -> bool {
    case.ops.len() <= 48 && data_expected(case).is_some()
}

pub fn data_case_metrics(case: &DataCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_data_case(case: &DataCase) -> Vec<DataCase> {
    let len = case.ops.len();
    let mut candidates = vec![case.ops[..len / 2].to_vec(), case.ops[len / 2..].to_vec()];
    candidates.extend((0..len).map(|i| [&case.ops[..i], &case.ops[i + 1..]].concat()));
    candidates
        .into_iter()
        .map(|ops| DataCase { ops })
        .filter(|smaller| smaller.ops.len() < len && data_case_support(smaller))
        .collect()
}

const ATOMS: [&str; 6] = ["a", "b", "true", "false", "reuse", "a_longer_atom"];

fn gen_leaf(g: &mut Source) -> CompareTerm {
    match g.index(7) {
        0 | 1 => CompareTerm::Int(match g.index(4) {
            0 => g.int(-3i64..=17),
            // Limits of the encodings of operands and of integers without a box
            1 => (1i64 << *g.pick(&[4u32, 11, 15, 23, 31, 39, 47, 55, 59, 60])) + g.int(-1i64..=1),
            2 => -(1i64 << *g.pick(&[4u32, 11, 15, 23, 31, 39, 47, 55, 59, 60])) + g.int(-1i64..=1),
            _ => *g.pick(&[i64::MIN, i64::MAX, 255, 256]),
        }),
        2 => {
            let floats = [0.0f64, -0.0, 1.0, -1.5, 3.0, 1e308, -1e308, 5e-324];
            CompareTerm::Float(g.pick(&floats).to_bits())
        }
        3 | 4 => atom(*g.pick(&ATOMS)),
        5 => CompareTerm::Nil,
        _ => {
            let len = *g.pick(&[0usize, 1, 3, 9, 63, 64, 65]);
            let mut bytes: Vec<u8> = (0..len).map(|_| g.int(0u8..=255)).collect();
            let trailing = g.int(1usize..=7);
            if len == 0 || g.bool() {
                return CompareTerm::Binary(bytes);
            }
            bytes[len - 1] &= !(0xffu8 >> trailing);
            CompareTerm::Bitstring { bytes, bits: 8 * (len - 1) + trailing }
        }
    }
}

fn gen_map(g: &mut Source, depth: usize) -> CompareTerm {
    let mut entries: Vec<(CompareTerm, CompareTerm)> = Vec::new();
    for _ in 0..g.int(0usize..=5) {
        let (key, value) = (gen_term(g, depth + 1), gen_term(g, depth + 1));
        if !entries.iter().any(|(k, _)| equal(k, &key)) {
            entries.push((key, value));
        }
    }
    entries.sort_by(|(a, _), (b, _)| compare_term_values(a, b, true));
    CompareTerm::Map(entries)
}

fn gen_items(g: &mut Source, depth: usize, min: usize) -> Vec<CompareTerm> {
    (0..g.int(min..=4)).map(|_| gen_term(g, depth + 1)).collect()
}

fn gen_list(g: &mut Source, depth: usize) -> CompareTerm {
    let heads = gen_items(g, depth, 1);
    let tail = if g.bool_with(0.7) { CompareTerm::Nil } else { gen_leaf(g) };
    CompareTerm::List(heads, Box::new(tail))
}

pub(super) fn gen_term(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 2 || g.bool_with(0.6) {
        return gen_leaf(g);
    }
    match g.index(3) {
        0 => CompareTerm::Tuple(gen_items(g, depth, 0)),
        1 => gen_list(g, depth),
        _ => gen_map(g, depth),
    }
}

pub(super) fn gen_reg(g: &mut Source) -> Reg {
    // Reuse a few registers, that have other ways to be encoded or to be kept
    match g.index(4) {
        0 => Reg::X(g.int(0u8..X_COUNT as u8)),
        1 => Reg::Y(g.int(0u8..Y_COUNT as u8)),
        2 => Reg::X(*g.pick(&[0u8, 1, 15, 16, 17, 18])),
        _ => Reg::Y(*g.pick(&[0u8, 15, 16, 19])),
    }
}

/// A register with a value of some type, that may be loaded before.
fn gen_reg_with(
    g: &mut Source,
    registers: &mut Registers,
    ops: &mut Vec<DataOp>,
    matches: impl Fn(&CompareTerm) -> bool,
    gen: impl Fn(&mut Source) -> CompareTerm,
) -> Reg {
    let mut found: Vec<Reg> = (0..X_COUNT as u8).map(Reg::X).collect();
    found.extend((0..Y_COUNT as u8).map(Reg::Y));
    found.retain(|reg| matches(registers.get(*reg)));
    if !found.is_empty() && g.bool_with(0.7) {
        return *g.pick(&found);
    }
    let reg = gen_reg(g);
    let op = DataOp::Move(Operand::Term(gen(g)), reg);
    registers.step(&op).unwrap();
    ops.push(op);
    reg
}

pub(super) fn gen_operand(g: &mut Source) -> Operand {
    match g.index(5) {
        0 => Operand::Term(gen_term(g, 0)),
        1 => Operand::Typed(gen_reg(g)),
        _ => Operand::Reg(gen_reg(g)),
    }
}

/// Whether a term can be a literal operand of a module. Records only exist
/// at runtime in generated modules, since older OTP releases cannot decode
/// their external term format in the compiler.
fn is_literal_term(term: &CompareTerm) -> bool {
    match term {
        CompareTerm::Record { .. } => false,
        CompareTerm::Tuple(items) => items.iter().all(is_literal_term),
        CompareTerm::List(heads, tail) => {
            heads.iter().all(is_literal_term) && is_literal_term(tail)
        }
        CompareTerm::Map(entries) => entries
            .iter()
            .all(|(key, value)| is_literal_term(key) && is_literal_term(value)),
        _ => true,
    }
}

/// A key that is often in the map.
fn gen_key(g: &mut Source, entries: &[(CompareTerm, CompareTerm)], found: f64) -> Operand {
    if !entries.is_empty() && g.bool_with(found) {
        let key = g.pick(entries).0.clone();
        if is_literal_term(&key) {
            return Operand::Term(key);
        }
    }
    gen_operand(g)
}

fn is_list(term: &CompareTerm) -> bool {
    matches!(term, CompareTerm::List(..))
}

fn is_tuple(term: &CompareTerm) -> bool {
    matches!(term, CompareTerm::Tuple(_))
}

pub(super) fn gen_op(g: &mut Source, registers: &mut Registers, ops: &mut Vec<DataOp>) -> DataOp {
    let to = gen_reg(g);
    let live = if g.bool() { X_COUNT as u8 } else { g.int(0u8..=X_COUNT as u8) };
    let gen_tuple = |g: &mut Source| CompareTerm::Tuple(gen_items(g, 0, 0));
    let kind = g.index(20);
    match kind {
        0 | 1 => DataOp::Move(gen_operand(g), to),
        2 => DataOp::Swap(to, gen_reg(g)),
        3 => DataOp::PutList(gen_operand(g), gen_operand(g), to, live),
        4 => {
            let count = g.int(0usize..=5);
            DataOp::PutTuple((0..count).map(|_| gen_operand(g)).collect(), to, live)
        }
        5 => {
            let count = g.int(1usize..=4);
            let items = (0..count).map(|_| gen_operand(g)).collect();
            DataOp::SetElement(items, g.int(0..count as u32), gen_operand(g), to, live)
        }
        6 | 7 => {
            let from = gen_reg_with(g, registers, ops, is_list, |g| gen_list(g, 0));
            match g.index(3) {
                0 => DataOp::GetHead(from, to),
                1 => DataOp::GetTail(from, to),
                _ => DataOp::GetList(from, to, gen_reg(g)),
            }
        }
        8 => {
            let from = gen_reg_with(g, registers, ops, is_tuple, gen_tuple);
            let arity = registers.items(from).unwrap().len() as u32;
            DataOp::GetElement(from, g.int(0..arity.max(1)), to)
        }
        9 => {
            let src = gen_reg_with(g, registers, ops, is_tuple, gen_tuple);
            let items = registers.items(src).unwrap().to_vec();
            let mut updates = Vec::new();
            for (i, item) in items.into_iter().enumerate() {
                if g.bool() {
                    // The hint matters if values do not change
                    let same = g.bool();
                    let value = if same && is_literal_term(&item) {
                        Operand::Term(item)
                    } else {
                        gen_operand(g)
                    };
                    updates.push((i as u32, value));
                }
            }
            DataOp::UpdateRecord { reuse: g.bool(), src, updates, to, live }
        }
        10 | 11 => {
            let test = match g.index(6) {
                0 | 1 => {
                    let opcodes =
                        [45u8, 46, 47, 48, 49, 50, 51, 52, 53, 55, 56, 57, 77, 114, 129, 156];
                    Test::Type(*g.pick(&opcodes), gen_operand(g))
                }
                2 | 3 => {
                    let a = gen_operand(g);
                    let b = match (g.index(3), registers.read(&a)) {
                        (0, value) if is_literal_term(&value) => Operand::Term(value),
                        (1, CompareTerm::Int(value)) => {
                            Operand::Term(CompareTerm::Float((value as f64).to_bits()))
                        }
                        _ => gen_operand(g),
                    };
                    Test::Compare(g.int(39u8..=44), a, b)
                }
                4 => {
                    let reg = gen_reg_with(g, registers, ops, is_tuple, gen_tuple);
                    let items = registers.items(reg).unwrap();
                    let arity = (items.len() as i64 + g.int(-1i64..=1)).max(0) as u32;
                    let tag = ATOMS.into_iter().find(|name| items.first() == Some(&atom(name)));
                    if arity > 0 && g.bool() {
                        let tag = tag.unwrap_or_else(|| *g.pick(&ATOMS));
                        Test::TaggedTuple(Operand::Reg(reg), arity, tag)
                    } else {
                        Test::Arity(reg, arity)
                    }
                }
                _ => {
                    let map = gen_map_reg(g, registers, ops);
                    let entries = registers.entries(map).unwrap().to_vec();
                    let count = g.int(1usize..=4);
                    Test::MapFields(map, (0..count).map(|_| gen_key(g, &entries, 0.9)).collect())
                }
            };
            DataOp::Test(test, to)
        }
        12 => {
            let value = gen_operand(g);
            let mut choices = Vec::new();
            for _ in 0..g.int(0usize..=4) {
                choices.push(gen_leaf(g));
            }
            if !choices.is_empty() && g.bool() {
                let i = g.int(0..choices.len());
                let choice = registers.read(&value);
                if is_literal_term(&choice) {
                    choices[i] = choice;
                }
            }
            DataOp::SelectVal(value, choices, to)
        }
        13 => {
            let from = gen_reg_with(g, registers, ops, is_tuple, gen_tuple);
            let first = g.int(0u32..=3);
            let choices = (first..first + g.int(0u32..=3)).collect();
            DataOp::SelectArity(from, choices, to)
        }
        14 => {
            let from = gen_map_reg(g, registers, ops);
            let entries = registers.entries(from).unwrap().to_vec();
            let count = g.int(1usize..=4);
            let elements = (0..count).map(|_| (gen_key(g, &entries, 0.95), gen_reg(g))).collect();
            DataOp::GetMapElements(from, elements, to)
        }
        15 | 16 => {
            let src = gen_map_reg(g, registers, ops);
            let entries = registers.entries(src).unwrap().to_vec();
            let exact = g.bool();
            let count = g.int(1usize..=5);
            let pairs = (0..count)
                .map(|_| (gen_key(g, &entries, if exact { 0.95 } else { 0.5 }), gen_operand(g)))
                .collect();
            let entries = CompareTerm::Map(entries);
            let src = if g.bool_with(0.8) || !is_literal_term(&entries) {
                Operand::Reg(src)
            } else {
                Operand::Term(entries)
            };
            DataOp::UpdateMap { exact, src, pairs, to, live }
        }
        17 => {
            let (name, arity, _) = *g.pick(&BIFS);
            let mut args: Vec<Operand> = (0..arity).map(|_| gen_operand(g)).collect();
            if g.bool_with(0.7) {
                let small = |g: &mut Source| Operand::Term(CompareTerm::Int(g.int(-1i64..=5)));
                match name {
                    "hd" | "length" => args[0] = Operand::Term(gen_list(g, 0)),
                    "tuple_size" => args[0] = Operand::Term(gen_tuple(g)),
                    "not" => args[0] = Operand::Term(boolean(g.bool())),
                    "element" => args = vec![small(g), Operand::Term(gen_tuple(g))],
                    "map_size" => args[0] = Operand::Reg(gen_map_reg(g, registers, ops)),
                    "map_get" => {
                        let map = gen_map_reg(g, registers, ops);
                        let entries = registers.entries(map).unwrap().to_vec();
                        args = vec![gen_key(g, &entries, 0.7), Operand::Reg(map)];
                    }
                    "+" | "div" | "is_integer" => args.iter_mut().for_each(|arg| *arg = small(g)),
                    "binary_part" => {
                        let len = g.int(0usize..=5);
                        let bytes = CompareTerm::Binary(vec![7; 60 + len]);
                        args = vec![Operand::Term(bytes), small(g), small(g)];
                    }
                    _ => {}
                }
            }
            DataOp::Bif { name, args, fail: g.bool_with(0.4), to, live }
        }
        18 => {
            let number = |g: &mut Source| {
                if g.bool_with(0.2) {
                    return gen_operand(g);
                }
                let floats = [0.0f64, -0.0, 1.0, -2.5, f64::MAX, f64::MIN, 5e-324, 1e200];
                Operand::Term(if g.bool_with(0.7) {
                    CompareTerm::Float(g.pick(&floats).to_bits())
                } else {
                    CompareTerm::Int(*g.pick(&[0i64, 1, -7, i64::MAX, i64::MIN, (1 << 53) + 1]))
                })
            };
            let args = [number(g), number(g)];
            let op = *g.pick(&[Some('+'), Some('-'), Some('*'), Some('/'), Some('/'), None]);
            DataOp::Float { op, args, fail: g.bool_with(0.3), to, live }
        }
        _ => {
            let class = *g.pick(&["error", "exit", "throw"]);
            let by = match g.index(4) {
                0 => RaiseBy::Op(*g.pick(&[72u8, 74, 107, 180])),
                1 => RaiseBy::Raw(class),
                2 => RaiseBy::IfEnd,
                _ => RaiseBy::Call(class),
            };
            let catch = *g.pick(&[CatchBy::Try, CatchBy::Rethrow, CatchBy::Catch]);
            DataOp::Raise { by, catch, value: gen_operand(g), to }
        }
    }
}

fn gen_map_reg(g: &mut Source, registers: &mut Registers, ops: &mut Vec<DataOp>) -> Reg {
    let is_map = |term: &CompareTerm| matches!(term, CompareTerm::Map(_));
    gen_reg_with(g, registers, ops, is_map, |g| gen_map(g, 1))
}

#[ephyra::generator(data_case_support, metrics = data_case_metrics)]
pub fn data_cases() -> impl Gen<Value = DataCase> {
    (|g: &mut Source| {
        let mut registers = Registers::default();
        let mut ops = Vec::new();
        for _ in 0..g.int(0usize..=24) {
            let op = gen_op(g, &mut registers, &mut ops);
            let mut next = registers.clone();
            if next.step(&op).is_some() {
                registers = next;
                ops.push(op);
            }
        }
        DataCase { ops }
    })
    .with_shrink(shrink_data_case)
}
