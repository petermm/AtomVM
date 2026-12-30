//! Construction and matching of binaries, with a model on vectors of bits.

use super::data::encode_etf;
use super::{Arg, Module};
use crate::big::Big;
use crate::{encode_bif_big, encode_compare_desc, BifArg, CompareTerm};
use ephyra::{Gen, GenExt, Source};

const MAX_BUILDS: usize = 3;
const MAX_MATCHES: usize = 10;
/// Largest integer that a binary can be matched with
const MAX_INTEGER_BITS: usize = 256;

/// Y registers: binaries, results of matches, and others
const MATCHES: u32 = MAX_BUILDS as u32;
const CONTEXT: Arg = Arg::Y(MATCHES + MAX_MATCHES as u32);
const POSITION: Arg = Arg::Y(MATCHES + MAX_MATCHES as u32 + 1);
const CATCH: Arg = Arg::Y(MATCHES + MAX_MATCHES as u32 + 2);
const FRAME: u32 = MATCHES + MAX_MATCHES as u32 + 3;

const LITTLE: u32 = 2;
const SIGNED: u32 = 4;
const NATIVE: u32 = 16;

fn is_little(flags: u32) -> bool {
    flags & LITTLE != 0 || (flags & NATIVE != 0 && cfg!(target_endian = "little"))
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Kind {
    Integer,
    Float,
    Utf8,
    Utf16,
    Utf32,
    Binary,
    /// The size is `all`
    WholeBinary,
    /// Bytes of the strings of the module
    String(Vec<u8>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Segment {
    pub kind: Kind,
    /// Not used by strings
    pub value: BifArg,
    /// Not used by strings, UTF and whole binaries
    pub size: BifArg,
    pub unit: u32,
    pub flags: u32,
    /// The value and the size are in registers
    pub in_registers: bool,
}

/// Which binary the first segment is
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Start {
    Empty,
    /// The previous one, that must not change
    Append,
    /// The previous one, that is not used again
    PrivateAppend,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Build {
    pub start: Start,
    pub segments: Vec<Segment>,
    pub fail: bool,
    /// Live registers before the operands: the registers from x16 are not in an array
    pub base: u8,
    /// Dead registers before the destination
    pub gap: u8,
}

/// Command of `bs_match`. Sizes are in bits.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Command {
    Integer { size: u32, unit: u32, flags: u32 },
    Binary { size: u32, unit: u32 },
    Skip(u32),
    /// Compares up to 31 bits with an integer, as the compiler does
    Equal { size: u32, value: u32 },
    GetTail,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Match {
    Integer { size: BifArg, unit: u32, flags: u32 },
    Float { size: BifArg, unit: u32, flags: u32 },
    Binary { size: BifArg, unit: u32 },
    Skip { size: BifArg, unit: u32 },
    /// 8, 16 or 32, and whether the character is skipped
    Utf(u32, u32, bool),
    TestTail(u32),
    TestUnit(u32),
    /// Some bits of a string
    String(Vec<u8>, u32),
    /// Does not change the position
    GetTail,
    /// Restarts with the binary, or with the match context
    Restart { resume: bool },
    /// `bs_match` that starts with `ensure_exactly`, or with `ensure_at_least`
    /// and a unit
    Commands { unit: Option<u32>, commands: Vec<Command> },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BinaryCase {
    pub initial: CompareTerm,
    pub builds: Vec<Build>,
    pub matches: Vec<Match>,
    /// Register of the sizes of the matches, from 1
    pub size_register: u8,
}

impl BinaryCase {
    /// Freeze native byte order when the same bytecode and expected output
    /// will be replayed on both little- and big-endian interpreters.
    pub fn resolve_native_endian(&mut self) {
        let resolve = |flags: &mut u32| {
            if *flags & NATIVE != 0 {
                *flags &= !NATIVE;
                if cfg!(target_endian = "little") {
                    *flags |= LITTLE;
                }
            }
        };
        for build in &mut self.builds {
            for segment in &mut build.segments {
                resolve(&mut segment.flags);
            }
        }
        for op in &mut self.matches {
            match op {
                Match::Integer { flags, .. } | Match::Float { flags, .. } | Match::Utf(_, flags, _) => resolve(flags),
                Match::Commands { commands, .. } => {
                    for command in commands {
                        if let Command::Integer { flags, .. } = command {
                            resolve(flags);
                        }
                    }
                }
                _ => {}
            }
        }
    }
}

type Bits = Vec<bool>;

fn atom(name: &str) -> BifArg {
    BifArg::atom(name.as_bytes())
}

fn int(value: i64) -> BifArg {
    BifArg::Term(CompareTerm::Int(value))
}

fn bytes_to_bits(bytes: &[u8]) -> Bits {
    bytes.iter().flat_map(|byte| (0..8).rev().map(move |i| byte >> i & 1 != 0)).collect()
}

fn term_bits(term: &BifArg) -> Option<Bits> {
    match term {
        BifArg::Term(CompareTerm::Binary(bytes)) => Some(bytes_to_bits(bytes)),
        BifArg::Term(CompareTerm::Bitstring { bytes, bits }) => {
            let mut all = bytes_to_bits(bytes);
            all.truncate(*bits);
            Some(all)
        }
        _ => None,
    }
}

fn bits_term(bits: &[bool]) -> BifArg {
    let mut bytes = vec![0u8; bits.len().div_ceil(8)];
    for (i, _) in bits.iter().enumerate().filter(|(_, bit)| **bit) {
        bytes[i / 8] |= 0x80 >> (i % 8);
    }
    BifArg::Term(if bits.len() % 8 == 0 {
        CompareTerm::Binary(bytes)
    } else {
        CompareTerm::Bitstring { bytes, bits: bits.len() }
    })
}

/// For each bit of a field, its weight in the integer, as a power of two.
fn field_weights(size: usize, flags: u32) -> Vec<usize> {
    if !is_little(flags) {
        return (0..size).rev().collect();
    }
    let whole = size / 8 * 8;
    let mut weights: Vec<usize> = (0..whole).map(|i| i / 8 * 8 + 7 - i % 8).collect();
    weights.extend((whole..size).rev());
    weights
}

fn integer_bits(value: &Big, size: usize, flags: u32) -> Bits {
    let words = value.to_twos_words(size / 32 + 10);
    let bit = |i: usize| words[i / 32] >> (i % 32) & 1 != 0;
    field_weights(size, flags).into_iter().map(bit).collect()
}

fn bits_integer(bits: &[bool], flags: u32) -> BifArg {
    let mut mag = vec![0u32; bits.len() / 32 + 1];
    let mut is_negative = false;
    for (weight, bit) in field_weights(bits.len(), flags).into_iter().zip(bits) {
        if *bit {
            mag[weight / 32] |= 1 << (weight % 32);
            is_negative |= flags & SIGNED != 0 && weight + 1 == bits.len();
        }
    }
    let value = Big::from_parts(&crate::big::normalize(mag), 1);
    let value = Big { neg: false, ..value };
    BifArg::int(if is_negative {
        value.sub(&Big::power_of_two(bits.len(), 0))
    } else {
        value
    })
}

/// The nearest half precision float, or an infinity.
fn f64_to_f16(value: f64) -> u16 {
    let sign = if value.is_sign_negative() { 0x8000 } else { 0 };
    // Units of the last place are 2^-24 below 2^-14
    let magnitude = value.abs();
    let exponent = ((magnitude.to_bits() >> 52) as i32 - 1023).max(-14);
    if exponent > 15 {
        return sign | 0x7c00;
    }
    let units = (magnitude * 2f64.powi(10 - exponent)).round_ties_even() as u16;
    // A subnormal has no implicit bit, and rounding up may increase the exponent
    sign | (((exponent + 14) as u16) << 10) + units
}

fn f16_to_f64(raw: u16) -> f64 {
    let (exponent, mantissa) = ((raw >> 10 & 0x1f) as i32, (raw & 0x3ff) as f64);
    let magnitude = match exponent {
        0 => mantissa * 2f64.powi(-24),
        31 => f64::INFINITY,
        _ => (1024.0 + mantissa) * 2f64.powi(exponent - 25),
    };
    if raw & 0x8000 != 0 { -magnitude } else { magnitude }
}

fn float_bits(value: &BifArg, size: usize, flags: u32) -> Option<Bits> {
    let double = match value {
        BifArg::Term(CompareTerm::Float(bits)) => f64::from_bits(*bits),
        _ => value.as_int()?.to_f64(),
    };
    let raw = match size {
        16 => f64_to_f16(double) as u64,
        32 => {
            // An integer without a box is not converted to a double first
            let single = match value {
                BifArg::Term(CompareTerm::Int(value)) if (value << 4) >> 4 == *value => {
                    *value as f32
                }
                _ => double as f32,
            };
            single.to_bits() as u64
        }
        64 => double.to_bits(),
        _ => return None,
    };
    let raw = Big::from_i128(raw as i128);
    Some(integer_bits(&raw, size, flags))
}

fn bits_float(bits: &[bool], flags: u32) -> Option<BifArg> {
    if bits.is_empty() {
        return Some(BifArg::Term(CompareTerm::Float(0)));
    }
    let raw = bits_integer(bits, flags & !SIGNED).as_int().unwrap();
    let raw = raw.to_twos_words(2);
    let value = match bits.len() {
        16 => f16_to_f64(raw[0] as u16),
        32 => f32::from_bits(raw[0]) as f64,
        64 => f64::from_bits((raw[1] as u64) << 32 | raw[0] as u64),
        _ => return None,
    };
    value.is_finite().then(|| BifArg::Term(CompareTerm::Float(value.to_bits())))
}

fn utf_bytes(value: char, width: u32, flags: u32) -> Vec<u8> {
    let mut units = [0u16; 2];
    match (width, is_little(flags)) {
        (8, _) => value.to_string().into_bytes(),
        (16, little) => {
            let to_bytes = if little { u16::to_le_bytes } else { u16::to_be_bytes };
            value.encode_utf16(&mut units).iter().flat_map(|unit| to_bytes(*unit)).collect()
        }
        (_, true) => (value as u32).to_le_bytes().to_vec(),
        (_, false) => (value as u32).to_be_bytes().to_vec(),
    }
}

/// The character at the start, and its size in bits.
fn match_utf(bits: &[bool], width: u32, flags: u32) -> Option<(char, usize)> {
    let mut bytes = [0u8; 4];
    for (i, bit) in bits.iter().take(32).enumerate() {
        bytes[i / 8] |= (*bit as u8) << (7 - i % 8);
    }
    // The encoding of a character determines how many bytes it has
    let sizes: &[usize] = match width {
        8 => &[1, 2, 3, 4],
        16 => &[2, 4],
        _ => &[4],
    };
    let sizes = sizes.iter().filter(|size| **size * 8 <= bits.len());
    for size in sizes {
        let bytes = &bytes[..*size];
        let value = match width {
            8 => std::str::from_utf8(bytes).ok().and_then(|text| text.chars().next()),
            16 => {
                let units = bytes.chunks(2).map(|unit| [unit[0], unit[1]]);
                let units: Vec<u16> = if is_little(flags) {
                    units.map(u16::from_le_bytes).collect()
                } else {
                    units.map(u16::from_be_bytes).collect()
                };
                String::from_utf16(&units).ok().and_then(|text| text.chars().next())
            }
            _ => {
                let bytes = [bytes[0], bytes[1], bytes[2], bytes[3]];
                char::from_u32(if is_little(flags) {
                    u32::from_le_bytes(bytes)
                } else {
                    u32::from_be_bytes(bytes)
                })
            }
        };
        if let Some(value) = value {
            return Some((value, size * 8));
        }
    }
    None
}

/// A size in bits, unless it is not valid.
fn scaled_size(size: &BifArg, unit: u32) -> Option<usize> {
    match size {
        BifArg::Term(CompareTerm::Int(size)) => {
            usize::try_from(*size).ok()?.checked_mul(unit as usize)
        }
        _ => None,
    }
}

/// Larger than any binary of a test
fn is_huge(size: &BifArg) -> bool {
    match size {
        BifArg::Term(CompareTerm::Int(size)) => *size > 1 << 30,
        BifArg::Big(size) => !size.neg,
        _ => false,
    }
}

/// There is no memory for a huge integer.
fn integer_size_support(size: &BifArg, unit: u32) -> bool {
    !is_huge(size) && scaled_size(size, unit).unwrap_or(0) <= 640
}

fn matched_integer_support(size: &BifArg, unit: u32) -> bool {
    is_huge(size) || scaled_size(size, unit).unwrap_or(0) <= MAX_INTEGER_BITS
}

/// The bits of a segment, or `None` if it raises `badarg`.
fn segment_bits(segment: &Segment) -> Option<Bits> {
    let Segment { kind, value, size, unit, flags, .. } = segment;
    let utf = |width| {
        let value = value.as_int()?.to_i64()?;
        let value = char::from_u32(u32::try_from(value).ok()?)?;
        Some(bytes_to_bits(&utf_bytes(value, width, *flags)))
    };
    match kind {
        Kind::Integer => Some(integer_bits(&value.as_int()?, scaled_size(size, *unit)?, *flags)),
        Kind::Float => float_bits(value, scaled_size(size, *unit)?, *flags),
        Kind::Utf8 => utf(8),
        Kind::Utf16 => utf(16),
        Kind::Utf32 => utf(32),
        Kind::Binary => {
            let bits = term_bits(value)?;
            bits.get(..scaled_size(size, *unit)?).map(<[bool]>::to_vec)
        }
        Kind::WholeBinary => term_bits(value).filter(|bits| bits.len() % *unit as usize == 0),
        Kind::String(bytes) => Some(bytes_to_bits(bytes)),
    }
}

/// Result of a match, that fails or continues at another position.
fn match_bits(op: &Match, bits: &[bool], position: usize) -> Option<(BifArg, usize)> {
    let rest = &bits[position..];
    let take = |size: &BifArg, unit: u32| rest.get(..scaled_size(size, unit)?);
    let ok = |size: usize| Some((atom("ok"), position + size));
    match op {
        Match::Integer { size, unit, flags } => {
            let field = take(size, *unit)?;
            Some((bits_integer(field, *flags), position + field.len()))
        }
        Match::Float { size, unit, flags } => {
            let field = take(size, *unit)?;
            Some((bits_float(field, *flags)?, position + field.len()))
        }
        Match::Binary { size, unit } if *size == atom("all") => {
            (rest.len() % *unit as usize == 0).then(|| (bits_term(rest), bits.len()))
        }
        Match::Binary { size, unit } => {
            let field = take(size, *unit)?;
            Some((bits_term(field), position + field.len()))
        }
        Match::Skip { size, unit } => ok(take(size, *unit)?.len()),
        Match::Utf(width, flags, skip) => {
            let (value, size) = match_utf(rest, *width, *flags)?;
            Some((if *skip { atom("ok") } else { int(value as i64) }, position + size))
        }
        Match::TestTail(size) => (rest.len() == *size as usize).then(|| (atom("ok"), position)),
        Match::TestUnit(unit) => {
            (rest.len() % *unit as usize == 0).then(|| (atom("ok"), position))
        }
        Match::String(bytes, size) => {
            let expected = &bytes_to_bits(bytes)[..*size as usize];
            rest.starts_with(expected).then(|| (atom("ok"), position + expected.len()))
        }
        Match::GetTail => Some((bits_term(rest), position)),
        Match::Restart { resume } => Some((atom("ok"), if *resume { position } else { 0 })),
        Match::Commands { unit, commands } => {
            let stride = commands_size(commands);
            let extra = rest.len().checked_sub(stride)?;
            if extra % unit.map_or(usize::MAX, |unit| unit as usize) != 0 {
                return None;
            }
            // The value of the last command that has one
            let mut result = atom("ok");
            let mut position = position;
            for command in commands {
                let field = &bits[position..position + command_size(command)];
                match command {
                    Command::Integer { flags, .. } => result = bits_integer(field, *flags),
                    Command::Binary { .. } => result = bits_term(field),
                    Command::Equal { value, .. } => {
                        if bits_integer(field, 0).as_int() != Some(Big::from_i128(*value as i128)) {
                            return None;
                        }
                    }
                    Command::Skip(_) => {}
                    Command::GetTail => result = bits_term(&bits[position..]),
                }
                position += field.len();
            }
            Some((result, position))
        }
    }
}

fn command_size(command: &Command) -> usize {
    (match command {
        Command::Integer { size, unit, .. } | Command::Binary { size, unit } => size * unit,
        Command::Skip(size) | Command::Equal { size, .. } => *size,
        Command::GetTail => 0,
    }) as usize
}

fn commands_size(commands: &[Command]) -> usize {
    commands.iter().map(command_size).sum()
}

struct Expected {
    /// Results of the instructions that run, until one fails
    builds: Vec<BifArg>,
    /// The last build raises
    raises: bool,
    matches: Vec<BifArg>,
}

fn run_model(case: &BinaryCase) -> Expected {
    let mut expected = Expected { builds: Vec::new(), raises: false, matches: Vec::new() };
    let mut current = term_bits(&BifArg::Term(case.initial.clone())).unwrap();
    for (i, build) in case.builds.iter().enumerate() {
        let segments: Option<Vec<Bits>> = build.segments.iter().map(segment_bits).collect();
        let Some(segments) = segments else {
            if build.start == Start::PrivateAppend {
                expected.builds[i - 1] = CompareTerm::Nil.into_arg();
            }
            expected.builds.push(atom(if build.fail { "fail" } else { "badarg" }));
            expected.raises = !build.fail;
            return expected;
        };
        match build.start {
            Start::Empty => current.clear(),
            Start::Append => {}
            Start::PrivateAppend => expected.builds[i - 1] = CompareTerm::Nil.into_arg(),
        }
        current.extend(segments.concat());
        expected.builds.push(bits_term(&current));
    }
    let mut position = 0;
    for op in &case.matches {
        match match_bits(op, &current, position) {
            Some((result, next)) => {
                expected.matches.push(result);
                position = next;
            }
            None => expected.matches.push(atom("fail")),
        }
    }
    expected
}

trait IntoArg {
    fn into_arg(self) -> BifArg;
}

impl IntoArg for CompareTerm {
    fn into_arg(self) -> BifArg {
        BifArg::Term(self)
    }
}

/// The results in all the registers, others are `[]`.
pub fn binary_expected_items(case: &BinaryCase) -> Vec<BifArg> {
    let Expected { mut builds, mut matches, .. } = run_model(case);
    builds.resize(MAX_BUILDS, CompareTerm::Nil.into_arg());
    matches.resize(MAX_MATCHES, CompareTerm::Nil.into_arg());
    [builds, matches].concat()
}

/// The descriptor of the tuple that `start/0` returns.
pub fn binary_expected(case: &BinaryCase) -> Vec<u8> {
    let items = binary_expected_items(case);
    let mut out = encode_compare_desc(&CompareTerm::Tuple(vec![CompareTerm::Nil; items.len()]));
    out.truncate(3);
    for item in items {
        match item {
            BifArg::Term(term) => out.extend(encode_compare_desc(&term)),
            BifArg::Big(value) => encode_bif_big(&value, &mut out),
            BifArg::LastRef
            | BifArg::ExternalPort(_)
            | BifArg::Fun(_)
            | BifArg::LocalFun { .. }
            | BifArg::UnresolvedFun { .. }
            | BifArg::SubBinary { .. }
            | BifArg::JitStream(_)
            | BifArg::ConstBinary(_) => unreachable!(),
        }
    }
    out
}

pub fn encode_arg_etf(value: &BifArg, out: &mut Vec<u8>) {
    match value {
        BifArg::Term(term) => encode_etf(term, out),
        BifArg::Big(value) => {
            out.extend([110, 4 * value.mag.len() as u8, u8::from(value.neg)]);
            out.extend(value.mag.iter().flat_map(|limb| limb.to_le_bytes()));
        }
        BifArg::LastRef
        | BifArg::ExternalPort(_)
        | BifArg::Fun(_)
        | BifArg::LocalFun { .. }
        | BifArg::UnresolvedFun { .. }
        | BifArg::SubBinary { .. }
        | BifArg::JitStream(_) => unreachable!(),
        BifArg::ConstBinary(bytes) => encode_etf(&CompareTerm::Binary(bytes.clone()), out),
    }
}

fn literal(m: &mut Module, value: &BifArg) -> Arg {
    if let BifArg::Term(CompareTerm::Int(value)) = value {
        return Arg::Int(*value);
    }
    let mut encoded = Vec::new();
    encode_arg_etf(value, &mut encoded);
    m.literal(&encoded)
}

fn flags_list(m: &mut Module, flags: u32) -> Arg {
    let names = [(LITTLE, "little"), (SIGNED, "signed"), (NATIVE, "native")];
    let names: Vec<CompareTerm> = names
        .iter()
        .filter(|(flag, _)| flags & flag != 0)
        .map(|(_, name)| CompareTerm::Atom(name.as_bytes().to_vec()))
        .collect();
    if names.is_empty() {
        return Arg::Nil;
    }
    literal(m, &BifArg::Term(CompareTerm::List(names, Box::new(CompareTerm::Nil))))
}

/// OTP replaces segments that have another literal as a size by an exception.
/// The JIT compiler does not support literal sizes that no memory can hold.
fn is_literal_size(size: &BifArg) -> bool {
    matches!(size, BifArg::Term(CompareTerm::Int(0..=0xff_ffff)))
}

/// All the registers below the number of live ones must hold terms
fn fill_registers(m: &mut Module, from: u32, to: u32) {
    for i in from..to {
        m.op(64, &[Arg::Int(i as i64), Arg::X(i)]); // move
    }
}

fn emit_build(m: &mut Module, i: usize, build: &Build, end: Arg) {
    use Arg::{Atom, Int, List, Nil, U, X, Y};
    let result = Y(i as u32);
    let mut live = build.base as u32;
    fill_registers(m, 0, live);
    let mut segments = Vec::new();
    if build.start != Start::Empty {
        let previous = Y(i as u32 - 1);
        let kind = if build.start == Start::Append { "append" } else { "private_append" };
        segments.extend([Atom(kind), U(1), U(1), Nil, previous, Atom("all")]);
    }
    for segment in &build.segments {
        let kind = match segment.kind {
            Kind::Integer => "integer",
            Kind::Float => "float",
            Kind::Utf8 => "utf8",
            Kind::Utf16 => "utf16",
            Kind::Utf32 => "utf32",
            Kind::Binary | Kind::WholeBinary => "binary",
            Kind::String(_) => "string",
        };
        let mut operand = |m: &mut Module, value: &BifArg, literal_allowed: bool| {
            let value = literal(m, value);
            if literal_allowed && !segment.in_registers {
                return value;
            }
            m.op(64, &[value, X(live)]); // move
            live += 1;
            X(live - 1)
        };
        let (value, size) = match &segment.kind {
            Kind::String(bytes) => (U(m.string(bytes)), Int(bytes.len() as i64)),
            Kind::WholeBinary => (operand(m, &segment.value, true), Atom("all")),
            Kind::Integer | Kind::Float | Kind::Binary => {
                let value = operand(m, &segment.value, true);
                (value, operand(m, &segment.size, is_literal_size(&segment.size)))
            }
            _ => (operand(m, &segment.value, true), Atom("undefined")),
        };
        let unit = match segment.kind {
            Kind::String(_) => 8,
            Kind::Utf8 | Kind::Utf16 | Kind::Utf32 => 0,
            _ => segment.unit,
        };
        let flags = flags_list(m, segment.flags);
        let number = segments.len() as u32 / 6 + 1;
        segments.extend([Atom(kind), U(number), U(unit), flags, value, size]);
    }
    let [catch, fail, done] = std::array::from_fn(|_| m.new_label());
    m.op(104, &[CATCH, catch]); // try
    let to = X(live + build.gap as u32);
    let fail_label = if build.fail { fail } else { Arg::Label(0) };
    let mut args = vec![fail_label, U(0), U(live), U(1), to, List(segments.len() as u32)];
    args.extend(segments);
    m.op(177, &args); // bs_create_bin
    m.op(105, &[CATCH]); // try_end
    m.op(64, &[to, result]);
    if build.start == Start::PrivateAppend {
        m.op(64, &[Nil, Y(i as u32 - 1)]);
    }
    m.op(61, &[done]); // jump
    m.label(fail);
    m.op(105, &[CATCH]);
    m.op(64, &[Atom("fail"), result]);
    if build.start == Start::PrivateAppend {
        m.op(64, &[Nil, Y(i as u32 - 1)]);
    }
    m.op(61, &[end]);
    m.label(catch);
    m.op(106, &[CATCH]); // try_case
    m.op(64, &[X(1), result]);
    if build.start == Start::PrivateAppend {
        m.op(64, &[Nil, Y(i as u32 - 1)]);
    }
    m.op(61, &[end]);
    m.label(done);
}

fn emit_match(m: &mut Module, op: &Match, binary: Arg, result: Arg, size_register: u32) {
    use Arg::{Atom, List, Nil, U, X};
    let (fail, done) = (m.new_label(), m.new_label());
    m.op(167, &[CONTEXT, X(0), U(0)]); // bs_get_position
    m.op(64, &[X(0), POSITION]);
    m.op(64, &[Atom("ok"), X(0)]);
    let live = U(size_register + 1);
    // The result is in x0
    let sized = |m: &mut Module, size: &BifArg| {
        let size = literal(m, size);
        fill_registers(m, 1, size_register);
        m.op(64, &[size, X(size_register)]);
        X(size_register)
    };
    match op {
        Match::Integer { size, unit, flags } => {
            let size = sized(m, size);
            m.op(117, &[fail, CONTEXT, live, size, U(*unit), U(*flags), X(0)]);
        }
        Match::Float { size, unit, flags } => {
            let size = sized(m, size);
            m.op(118, &[fail, CONTEXT, live, size, U(*unit), U(*flags), X(0)]);
        }
        Match::Binary { size, unit } => {
            let size = sized(m, size);
            m.op(119, &[fail, CONTEXT, live, size, U(*unit), U(0), X(0)]);
        }
        Match::Skip { size, unit } => {
            let size = sized(m, size);
            m.op(120, &[fail, CONTEXT, size, U(*unit), U(0)]);
        }
        Match::Utf(width, flags, skip) => {
            let opcode = 138 + 2 * (width / 16) as u8;
            if *skip {
                m.op(opcode + 1, &[fail, CONTEXT, U(1), U(*flags)]);
            } else {
                m.op(opcode, &[fail, CONTEXT, U(1), U(*flags), X(0)]);
            }
        }
        Match::TestTail(size) => m.op(121, &[fail, CONTEXT, U(*size)]),
        Match::TestUnit(unit) => m.op(131, &[fail, CONTEXT, U(*unit)]),
        Match::String(bytes, size) => {
            let offset = m.string(bytes);
            m.op(132, &[fail, CONTEXT, U(*size), U(offset)]);
        }
        Match::GetTail => m.op(165, &[CONTEXT, X(16), U(0)]),
        Match::Restart { resume: true } => {
            m.op(170, &[Atom("resume"), U(1), CONTEXT, CONTEXT]); // bs_start_match4
        }
        Match::Restart { resume: false } => {
            m.op(170, &[Atom("no_fail"), U(1), binary, CONTEXT]);
        }
        Match::Commands { unit, commands } => {
            let stride = U(commands_size(commands) as u32);
            let mut args = match unit {
                Some(unit) => vec![Atom("ensure_at_least"), stride, U(*unit)],
                None => vec![Atom("ensure_exactly"), stride],
            };
            for command in commands {
                match command {
                    Command::Integer { size, unit, flags } => {
                        let flags = flags_list(m, *flags);
                        let size = U(*size);
                        args.extend([Atom("integer"), U(1), flags, size, U(*unit), X(0)]);
                    }
                    Command::Binary { size, unit } => {
                        args.extend([Atom("binary"), U(1), Nil, U(*size), U(*unit), X(0)]);
                    }
                    Command::Skip(size) => args.extend([Atom("skip"), U(*size)]),
                    Command::Equal { size, value } => {
                        args.extend([Atom("=:="), Nil, U(*size), U(*value)]);
                    }
                    Command::GetTail => args.extend([Atom("get_tail"), U(1), U(1), X(0)]),
                }
            }
            let mut operands = vec![fail, CONTEXT, List(args.len() as u32)];
            operands.extend(args);
            m.op(182, &operands); // bs_match
        }
    }
    let value = if *op == Match::GetTail { X(16) } else { X(0) };
    m.op(64, &[value, result]);
    m.op(61, &[done]); // jump
    m.label(fail);
    m.op(168, &[CONTEXT, POSITION]); // bs_set_position
    m.op(64, &[Atom("fail"), result]);
    m.label(done);
}

/// A module whose `start/0` returns a tuple with the binaries that it makes
/// and the results of the matches with the last one.
pub fn encode_binary_module(case: &BinaryCase) -> Vec<u8> {
    use Arg::{List, U, X, Y};
    let mut m = Module::new("m");
    m.set_line_info(b"probe.erl", 7);
    m.function("start", 0);
    m.op(12, &[U(FRAME), U(0)]); // allocate
    let mut init = vec![List(FRAME)];
    init.extend((0..FRAME).map(Y));
    m.op(172, &init); // init_yregs
    let end = m.new_label();
    let expected = run_model(case);
    for i in 0..expected.builds.len() {
        emit_build(&mut m, i, &case.builds[i], end);
    }
    if !expected.matches.is_empty() {
        let binary = match case.builds.len() {
            0 => literal(&mut m, &BifArg::Term(case.initial.clone())),
            count => Y(count as u32 - 1),
        };
        let start = m.new_label();
        m.op(64, &[binary, X(0)]);
        m.op(166, &[end, X(0), U(1), CONTEXT]); // bs_start_match3
        m.op(61, &[start]);
        m.label(start);
        for (i, op) in case.matches.iter().enumerate() {
            let result = Y(MATCHES + i as u32);
            emit_match(&mut m, op, binary, result, case.size_register as u32);
        }
    }
    m.label(end);
    let count = MATCHES + MAX_MATCHES as u32;
    m.op(16, &[U(1 + count), U(0)]); // test_heap
    let mut result = vec![X(0), List(count)];
    result.extend((0..count).map(Y));
    m.op(164, &result); // put_tuple2
    m.op(18, &[U(FRAME)]); // deallocate
    m.op(19, &[]); // return
    m.encode()
}

#[ephyra::generator]
pub fn binary_case_support(case: &BinaryCase) -> bool {
    let builds = case.builds.iter().enumerate().all(|(i, build)| {
        build.segments.len() <= 6
            && (build.start != Start::Empty || !build.segments.is_empty())
            // Only a binary made by an append is writable
            && (build.start == Start::Empty || i > 0)
            && (build.start != Start::PrivateAppend || case.builds[i - 1].start != Start::Empty)
            && build.segments.iter().all(|segment| {
                (1..=256).contains(&segment.unit)
                    && (segment.kind != Kind::Integer
                        || integer_size_support(&segment.size, segment.unit))
            })
    });
    let matches = case.matches.iter().all(|op| match op {
        Match::Integer { size, unit, .. } => {
            matched_integer_support(size, *unit)
        }
        Match::Commands { commands, .. } => {
            let last = commands.len().saturating_sub(1);
            !commands.is_empty()
                && commands.iter().enumerate().all(|(i, command)| match command {
                    Command::Integer { size, unit, .. } => {
                        (*size * *unit) as usize <= MAX_INTEGER_BITS
                    }
                    Command::Equal { size, value } => {
                        (1..=31).contains(size) && value >> size == 0
                    }
                    Command::GetTail => i == last,
                    _ => true,
                })
        }
        Match::String(bytes, size) => *size > 0 && bytes.len() == size.div_ceil(8) as usize,
        _ => true,
    });
    term_bits(&BifArg::Term(case.initial.clone())).is_some()
        && case.builds.len() <= MAX_BUILDS
        && (1..=32).contains(&case.size_register)
        && case.matches.len() <= MAX_MATCHES
        && builds
        && matches
}

pub fn binary_case_metrics(case: &BinaryCase, _size: usize) -> Vec<(&'static str, f64)> {
    let expected = run_model(case);
    let fail = atom("fail");
    let failed = expected.matches.iter().filter(|result| **result == fail).count();
    vec![
        ("builds", expected.builds.len() as f64),
        ("raises", f64::from(u8::from(expected.raises))),
        ("matched", (expected.matches.len() - failed) as f64),
        ("failed", failed as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_binary_case(case: &BinaryCase) -> Vec<BinaryCase> {
    smaller_binary_cases(case).into_iter().filter(binary_case_support).collect()
}

fn smaller_binary_cases(case: &BinaryCase) -> Vec<BinaryCase> {
    let mut candidates = Vec::new();
    for i in 0..case.matches.len() {
        let mut smaller = case.clone();
        smaller.matches.remove(i);
        candidates.push(smaller);
        if let Match::Commands { commands, .. } = &case.matches[i] {
            for j in 0..commands.len() {
                let mut smaller = case.clone();
                if let Match::Commands { commands, .. } = &mut smaller.matches[i] {
                    commands.remove(j);
                }
                candidates.push(smaller);
            }
        }
    }
    for i in 0..case.builds.len() {
        let mut smaller = case.clone();
        smaller.builds.remove(i);
        candidates.push(smaller);
        if case.builds[i].base > 0 {
            let mut smaller = case.clone();
            smaller.builds[i].base = 0;
            candidates.push(smaller);
        }
        for j in 0..case.builds[i].segments.len() {
            let mut smaller = case.clone();
            smaller.builds[i].segments.remove(j);
            candidates.push(smaller);
        }
    }
    if case.size_register > 1 {
        candidates.push(BinaryCase { size_register: 1, ..case.clone() });
    }
    let mut shorter = case.clone();
    shorter.initial = CompareTerm::Binary(Vec::new());
    if shorter != *case {
        candidates.push(shorter);
    }
    candidates
}

fn gen_bits(g: &mut Source) -> CompareTerm {
    let len = match g.index(3) {
        0 => g.int(0usize..=4),
        1 => g.int(0usize..=40),
        // Around the size of binaries that are not on the heap
        _ => *g.pick(&[62usize, 63, 64, 65, 80]),
    };
    let bytes: Vec<u8> = (0..len)
        .map(|_| match g.index(4) {
            0 => 0,
            1 => 0xff,
            _ => g.int(0u8..=255),
        })
        .collect();
    let mut bits = bytes_to_bits(&bytes);
    if g.bool_with(0.4) {
        bits.truncate(bits.len().saturating_sub(g.int(0usize..=7)));
    }
    match bits_term(&bits) {
        BifArg::Term(term) => term,
        _ => unreachable!(),
    }
}

fn gen_integer(g: &mut Source) -> BifArg {
    let exponents = [7usize, 8, 15, 16, 31, 32, 59, 60, 63, 64, 100, 127, 128, 200, 255];
    let value = match g.index(4) {
        0 => Big::from_i128(g.int(-2i64..=300) as i128),
        1 => Big::from_i128(g.int(i64::MIN..=i64::MAX) as i128),
        _ => Big::power_of_two(*g.pick(&exponents), g.int(-1i64..=1)),
    };
    BifArg::int(if g.bool_with(0.4) { value.negate() } else { value })
}

fn gen_float(g: &mut Source) -> BifArg {
    let value = match g.index(6) {
        0 => *g.pick(&[0.0f64, -0.0, 1.0, -2.5, f64::MAX, f64::MIN_POSITIVE, 5e-324, 1e-45, 1e39]),
        // Limits and ties of half and single precision
        1 => {
            let value = g.int(0u32..=2047) as f64 / 2.0 * 2f64.powi(-24);
            value + *g.pick(&[0.0, 1e-20, -1e-20])
        }
        2 => (1024.0 + g.int(0u32..=2047) as f64 / 2.0) * 2f64.powi(g.int(-24i32..=6)),
        3 => *g.pick(&[65504.0f64, 65519.0, 65519.999999, 65520.0, 65536.0, -65520.0]),
        4 => {
            let single = f32::from_bits(g.int(0u32..0x7f80_0000)) as f64;
            single * (1.0 + *g.pick(&[0.0f64, 1.0, 1.5, -1.0]) * 2f64.powi(-24))
        }
        _ => f64::from_bits(g.int(0u64..0x7ff0_0000_0000_0000)),
    };
    BifArg::Term(CompareTerm::Float((if g.bool() { value } else { -value }).to_bits()))
}

fn gen_character(g: &mut Source) -> i64 {
    match g.index(3) {
        0 => *g.pick(&[0i64, 0x7f, 0x80, 0x7ff, 0x800, 0xd7ff, 0xe000, 0xffff, 0x10000, 0x10ffff]),
        1 => g.int(0i64..=0xd7ff),
        _ => g.int(0xe000i64..=0x10ffff),
    }
}

/// Another term than the instruction expects.
fn gen_wrong(g: &mut Source) -> BifArg {
    match g.index(5) {
        0 => BifArg::Term(gen_bits(g)),
        1 => gen_float(g),
        2 => gen_integer(g),
        3 => CompareTerm::Nil.into_arg(),
        // Unlike OTP, a size in a register can be `all`
        _ => atom(*g.pick(&["undefined", "a"])),
    }
}

fn gen_flags(g: &mut Source) -> u32 {
    *g.pick(&[0, 0, LITTLE, NATIVE]) | *g.pick(&[0, SIGNED])
}

fn gen_size(g: &mut Source, bits: usize, unit: u32) -> BifArg {
    match g.index(30) {
        0 => int(-1),
        1 => gen_wrong(g),
        // Truncated to 32 bits, or scaled, this is a valid size
        2 => int(*g.pick(&[1i64 << 32, (1 << 32) + 8, 1 << 58, i64::MAX, i64::MIN])),
        _ => int((bits / unit as usize) as i64),
    }
}

fn gen_unit(g: &mut Source) -> u32 {
    *g.pick(&[1u32, 1, 1, 8, 2, 7, 16, 32, 64, 256])
}

fn gen_segment(g: &mut Source) -> Segment {
    let mut segment = Segment {
        kind: Kind::Integer,
        value: int(0),
        size: int(0),
        unit: gen_unit(g),
        flags: gen_flags(g),
        in_registers: g.bool(),
    };
    match g.index(9) {
        0..=2 => {
            segment.value = gen_integer(g);
            let bits = *g.pick(&[0usize, 1, 7, 8, 12, 16, 31, 32, 33, 63, 64, 65, 100, 256, 300]);
            segment.size = gen_size(g, bits, segment.unit);
            if !integer_size_support(&segment.size, segment.unit) {
                segment.size = int(i64::MIN);
            }
        }
        3 | 4 => {
            segment.kind = Kind::Float;
            segment.value = if g.bool_with(0.7) { gen_float(g) } else { gen_integer(g) };
            segment.unit = *g.pick(&[1u32, 1, 1, 2, 8, 16, 64]);
            let bits = *g.pick(&[16usize, 32, 32, 64, 64, 0, 8, 24, 128]);
            segment.size = gen_size(g, bits, segment.unit);
        }
        5 => {
            segment.kind = g.pick(&[Kind::Utf8, Kind::Utf16, Kind::Utf32]).clone();
            let character = gen_character(g);
            segment.value = int(match g.index(12) {
                0 => *g.pick(&[-1i64, 0xd800, 0xdfff, 0x110000]),
                1 => character + (1 << 32),
                _ => character,
            });
            segment.flags &= !SIGNED;
        }
        6 | 7 => {
            let bits = gen_bits(g);
            let len = term_bits(&BifArg::Term(bits.clone())).unwrap().len();
            segment.value = BifArg::Term(bits);
            segment.flags = 0;
            if g.bool() {
                segment.kind = Kind::WholeBinary;
                segment.unit = *g.pick(&[1u32, 1, 8]);
            } else {
                segment.kind = Kind::Binary;
                let size = g.int(0usize..=len + 1);
                segment.size = gen_size(g, size, segment.unit);
            }
        }
        _ => {
            let len = g.int(1usize..=9);
            segment.kind = Kind::String((0..len).map(|_| g.int(0u8..=255)).collect());
            segment.flags = 0;
        }
    }
    if g.bool_with(0.02) {
        segment.value = gen_wrong(g);
    }
    segment
}

fn gen_command(g: &mut Source, rest: &[bool]) -> Command {
    let unit = gen_unit(g);
    let max = rest.len().min(MAX_INTEGER_BITS);
    let size = match g.index(3) {
        0 => max.min(*g.pick(&[8usize, 16, 32, 64, 65, 128, 256])),
        _ => g.int(0usize..=max.min(80)),
    };
    let scaled = (size / unit as usize) as u32;
    match g.index(5) {
        0 | 1 => Command::Integer { size: scaled, unit, flags: gen_flags(g) },
        2 => Command::Binary { size: scaled, unit },
        3 => Command::Skip(size as u32),
        _ => {
            let size = size.clamp(1, 31);
            let mut value = match rest.get(..size).map(|field| bits_integer(field, 0)) {
                Some(value) => value.as_int().unwrap().to_twos_words(1)[0],
                None => 0,
            };
            if g.bool_with(0.2) {
                value ^= 1;
            }
            Command::Equal { size: size as u32, value }
        }
    }
}

fn gen_match(g: &mut Source, bits: &[bool], position: usize) -> Match {
    let rest = &bits[position..];
    let unit = gen_unit(g);
    let field = |g: &mut Source, max: usize| {
        let max = max.min(rest.len() + 1);
        if g.bool() { max.min(*g.pick(&[8usize, 16, 32, 64, 256])) } else { g.int(0usize..=max) }
    };
    match g.index(16) {
        0 | 1 => {
            let size = field(g, MAX_INTEGER_BITS);
            let mut size = gen_size(g, size, unit);
            if !matched_integer_support(&size, unit) {
                size = int(-1);
            }
            Match::Integer { size, unit, flags: gen_flags(g) }
        }
        2 | 3 => {
            let unit = *g.pick(&[1u32, 1, 1, 2, 16]);
            let size = *g.pick(&[16usize, 32, 64, 64, 0, 8, 48]);
            Match::Float { size: gen_size(g, size, unit), unit, flags: gen_flags(g) & !SIGNED }
        }
        4 => {
            let size = field(g, 600);
            Match::Binary { size: gen_size(g, size, unit), unit }
        }
        5 => Match::Binary { size: atom("all"), unit: *g.pick(&[1u32, 1, 8, 2]) },
        6 => {
            let size = field(g, 600);
            Match::Skip { size: gen_size(g, size, unit), unit }
        }
        7 | 8 => {
            let flags = gen_flags(g) & !SIGNED;
            Match::Utf(*g.pick(&[8u32, 8, 16, 32]), flags, g.bool())
        }
        9 => {
            let len = rest.len() as i64 + *g.pick(&[0i64, 0, 1, -1, 8]);
            Match::TestTail(len.max(0) as u32)
        }
        10 => Match::TestUnit(unit),
        11 => {
            let size = g.int(1usize..=rest.len().clamp(1, 40));
            let mut expected = rest.get(..size).unwrap_or(&[]).to_vec();
            expected.resize(size, false);
            if g.bool_with(0.2) {
                let i = g.int(0..size);
                expected[i] ^= true;
            }
            let bytes = match bits_term(&expected) {
                BifArg::Term(CompareTerm::Binary(bytes)) => bytes,
                BifArg::Term(CompareTerm::Bitstring { bytes, .. }) => bytes,
                _ => unreachable!(),
            };
            Match::String(bytes, size as u32)
        }
        12 => Match::GetTail,
        13 => Match::Restart { resume: g.bool_with(0.3) },
        _ => {
            let mut commands = Vec::new();
            for _ in 0..g.int(1usize..=4) {
                let rest = rest.get(commands_size(&commands)..).unwrap_or(&[]);
                commands.push(gen_command(g, rest));
            }
            let extra = rest.len().saturating_sub(commands_size(&commands));
            if g.bool_with(0.3) {
                commands.push(Command::GetTail);
            }
            let unit = if extra == 0 && g.bool() {
                None
            } else {
                Some(if g.bool_with(0.7) { 1 } else { *g.pick(&[8u32, 2, 16]) })
            };
            Match::Commands { unit, commands }
        }
    }
}

#[ephyra::generator(binary_case_support, metrics = binary_case_metrics)]
pub fn binary_cases() -> impl Gen<Value = BinaryCase> {
    (|g: &mut Source| {
        let mut case = BinaryCase {
            initial: gen_bits(g),
            builds: Vec::new(),
            matches: Vec::new(),
            size_register: *g.pick(&[1u8, 1, 15, 16, 17]),
        };
        for i in 0..g.int(0usize..=MAX_BUILDS) {
            let mut start = *g.pick(&[Start::Empty, Start::Append, Start::PrivateAppend]);
            if i == 0 {
                start = Start::Empty;
            } else if start == Start::PrivateAppend && case.builds[i - 1].start == Start::Empty {
                start = Start::Append;
            }
            let count = g.int(1usize..=4);
            case.builds.push(Build {
                start,
                segments: (0..count).map(|_| gen_segment(g)).collect(),
                fail: g.bool_with(0.3),
                base: *g.pick(&[0u8, 0, 0, 14, 15, 16]),
                gap: *g.pick(&[0u8, 0, 1, 16]),
            });
        }
        let expected = run_model(&case);
        let last = expected.builds.last().cloned();
        let last = last.unwrap_or(BifArg::Term(case.initial.clone()));
        if let Some(bits) = term_bits(&last) {
            let mut position = 0;
            for _ in 0..g.int(0usize..=MAX_MATCHES) {
                let op = gen_match(g, &bits, position);
                if let Some((_, next)) = match_bits(&op, &bits, position) {
                    position = next;
                }
                case.matches.push(op);
            }
        }
        case
    })
    .with_shrink(shrink_binary_case)
}
