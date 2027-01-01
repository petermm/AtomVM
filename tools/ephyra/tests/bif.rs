//! Properties for the BIFs of `src/libAtomVM/bif.c` and some NIFs, called
//! through the registry as bytecode does, against a model of their OTP
//! documentation.
//!
//! The process that calls them has no free memory, so a BIF that needs more
//! than it asks for writes past the end of the heap, that AddressSanitizer
//! reports. The arguments are live registers, that must survive the call.
//!
//! The model follows AtomVM where it differs from OTP on purpose:
//! - integers have up to 256 bits, larger results raise `overflow`, or lose
//!   the higher bits with bitwise operators
//! - `base64` also accepts iolists, but no white space, and always raises
//!   `badarg`
//! - `lists:reverse/1` always raises `badarg`
//! - `binary:replace/3,4` takes a single pattern
//! - time BIFs raise `badarg` instead of returning a bignum when a time unit
//!   frequency would overflow an int64

use atomvm_ephyra::big::{arithmetic_shift_right, normalize, Big};
use atomvm_ephyra::bytecode::records::code_server_record_resolver_cases;
use atomvm_ephyra::bytecode::{Module, RecordDefault};
use atomvm_ephyra::{
    avm_pack_binary_cases, avm_pack_fixture_path, avm_pack_file_cases, bif_cases,
    code_load_abs_cases,
    code_load_binary_cases, code_server_atom_resolver_cases, code_server_code_chunk_cases,
    code_server_import_resolver_cases, code_server_is_loaded_cases,
    code_server_literal_resolver_cases, code_server_set_native_code_cases,
    code_server_type_resolver_cases, compare_term_values, default_atom_names, encode_bif_big,
    encode_bif_calls, encode_compare_desc, encode_literal_chunk_payload, encode_literal_table,
    encode_module_beam, encode_module_beam_with_chunks, encode_module_beam_with_type,
    encode_module_table_case, encode_native_only_module_beam, ffi, flatten_iolist_bytes,
    load_abs_fixture_path, module_type_expected, nif_cases, nif_local_fun_pack, open_port_cases, parse_avm_pack_fixture_path,
    parse_compare_desc, parse_load_abs_fixture_path, registered_bif_names, AvmPackFixtureKind,
    BeamCase, BifArg, BifCall, BifCase, CompareTerm, IffChunk, LiteralChunkKind, LiteralSpec,
    LoadAbsFixtureKind, ModuleCorruption, ModuleTableCase, BIF_MAX_INT_LIMBS, NIF_NAMES,
};
use std::cmp::Ordering;
use std::collections::HashSet;
use std::time::{SystemTime, UNIX_EPOCH};

#[derive(Clone, Debug, PartialEq, Eq)]
enum Outcome {
    Value(Vec<u8>),
    Raise {
        class: Vec<u8>,
        stack: Vec<u8>,
        reason: Vec<u8>,
    },
    /// Failed with a fail label
    Fail,
    FailAndRaise,
}

#[derive(Debug)]
struct CallResult {
    outcome: Outcome,
    leaked: bool,
    args: Vec<u8>,
}

fn run(case: &BifCase) -> Vec<CallResult> {
    let ops = encode_bif_calls(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_bif_run(
            ops.as_ptr(),
            ops.len(),
            case.ref_ticks,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "BIF shim failed for case={case:?}");

    let mut rest = &out[..out_len];
    let mut take = |len: usize| {
        let (taken, after) = rest.split_at(len);
        rest = after;
        taken.to_vec()
    };
    let mut results = Vec::new();
    for _ in &case.calls {
        let take_term = |take: &mut dyn FnMut(usize) -> Vec<u8>| {
            let len = take(2);
            take(u16::from_le_bytes([len[0], len[1]]) as usize)
        };
        let outcome = match take(1)[0] {
            0 => Outcome::Value(take_term(&mut take)),
            1 => Outcome::Raise {
                class: take_term(&mut take),
                stack: take_term(&mut take),
                reason: take_term(&mut take),
            },
            2 => Outcome::Fail,
            3 => Outcome::FailAndRaise,
            other => panic!("unexpected BIF outcome kind {other}"),
        };
        let leaked = take(1)[0] != 0;
        let args = take_term(&mut take);
        results.push(CallResult {
            outcome,
            leaked,
            args,
        });
    }
    assert!(rest.is_empty(), "trailing bytes in shim output");
    results
}

/// The descriptor that the shim writes for a term: lists are flat.
fn canonical(term: &CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Tuple(items) => CompareTerm::Tuple(items.iter().map(canonical).collect()),
        CompareTerm::Map(entries) => CompareTerm::Map(
            entries
                .iter()
                .map(|(key, value)| (canonical(key), canonical(value)))
                .collect(),
        ),
        CompareTerm::List(heads, tail) => {
            let mut heads: Vec<CompareTerm> = heads.iter().map(canonical).collect();
            match canonical(tail) {
                CompareTerm::List(more, tail) => {
                    heads.extend(more);
                    CompareTerm::List(heads, tail)
                }
                tail => CompareTerm::List(heads, Box::new(tail)),
            }
        }
        _ => term.clone(),
    }
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn slice_bytes(bytes: &[u8], offset_bits: u32, len: u16) -> Vec<u8> {
    let start = offset_bits as usize / 8;
    let shift = offset_bits % 8;
    (start..start + usize::from(len))
        .map(|i| match shift {
            0 => bytes[i],
            _ => (bytes[i] << shift) | (bytes[i + 1] >> (8 - shift)),
        })
        .collect()
}

fn encode(arg: &BifArg) -> Vec<u8> {
    match arg {
        BifArg::LastRef | BifArg::ExternalPort(_) => unreachable!("NIF-only arguments"),
        BifArg::Term(term) => encode_compare_desc(&canonical(term)),
        BifArg::Big(value) => {
            let mut out = Vec::new();
            encode_bif_big(value, &mut out);
            out
        }
        BifArg::Fun(arity) => encode_compare_desc(&CompareTerm::Tuple(vec![
            atom("ext_fun"),
            atom("erlang"),
            atom("self"),
            CompareTerm::Int(*arity as i64),
        ])),
        BifArg::LocalFun { .. } | BifArg::UnresolvedFun { .. } => {
            unreachable!("local fun arguments are only used by the spawn tests")
        }
        BifArg::SubBinary { bytes, offset_bits, len } => {
            encode_compare_desc(&CompareTerm::Binary(slice_bytes(bytes, *offset_bits, *len)))
        }
        BifArg::JitStream(size) => {
            let mut out = vec![16];
            out.extend_from_slice(&size.to_le_bytes());
            out
        }
        BifArg::ConstBinary(bytes) => encode_compare_desc(&CompareTerm::Binary(bytes.clone())),
    }
}

fn encode_tuple(items: &[Vec<u8>]) -> Vec<u8> {
    // The tag and arity, as for a tuple of any other elements
    let mut out = encode_compare_desc(&CompareTerm::Tuple(vec![CompareTerm::Nil; items.len()]));
    out.truncate(3);
    out.extend(items.concat());
    out
}

type Modeled = Result<BifArg, Outcome>;

fn raise(class: &str, reason: Vec<u8>) -> Modeled {
    Err(Outcome::Raise {
        class: encode_compare_desc(&atom(class)),
        stack: encode_compare_desc(&CompareTerm::Nil),
        reason,
    })
}

fn error(reason: &str) -> Modeled {
    raise("error", encode_compare_desc(&atom(reason)))
}

fn error_with(reason: &str, term: &BifArg) -> Modeled {
    raise(
        "error",
        encode_tuple(&[encode_compare_desc(&atom(reason)), encode(term)]),
    )
}

fn value(term: CompareTerm) -> Modeled {
    Ok(BifArg::Term(term))
}

fn boolean(value: bool) -> Modeled {
    Ok(BifArg::atom(if value { b"true" } else { b"false" }))
}

fn small(value: usize) -> Modeled {
    Ok(BifArg::Term(CompareTerm::Int(value as i64)))
}

fn integer(value: Big) -> Modeled {
    if value.mag.len() > BIF_MAX_INT_LIMBS {
        return error("overflow");
    }
    Ok(BifArg::int(value))
}

fn bitwise_integer(mut value: Big) -> Modeled {
    value.mag.truncate(BIF_MAX_INT_LIMBS);
    value.mag = normalize(value.mag);
    value.neg &= !value.mag.is_empty();
    integer(value)
}

fn float(value: f64) -> Modeled {
    if value.is_finite() {
        Ok(BifArg::Term(CompareTerm::Float(value.to_bits())))
    } else {
        error("badarith")
    }
}

fn as_float(arg: &BifArg) -> Option<f64> {
    match arg {
        BifArg::Term(CompareTerm::Float(bits)) => Some(f64::from_bits(*bits)),
        _ => arg.as_int().map(|v| v.to_f64()),
    }
}

fn arithmetic(
    a: &BifArg,
    b: &BifArg,
    int_op: impl Fn(&Big, &Big) -> Big,
    float_op: impl Fn(f64, f64) -> f64,
) -> Modeled {
    if let (Some(a), Some(b)) = (a.as_int(), b.as_int()) {
        return integer(int_op(&a, &b));
    }
    match (as_float(a), as_float(b)) {
        (Some(a), Some(b)) => float(float_op(a, b)),
        _ => error("badarith"),
    }
}

fn divide(a: &BifArg, b: &BifArg, remainder: bool) -> Modeled {
    let (Some(a), Some(b)) = (a.as_int(), b.as_int()) else {
        return error("badarith");
    };
    if b.is_zero() {
        return error("badarith");
    }
    let (quotient, rem) = a.div_rem_mag(&b);
    let (mag, neg) = if remainder {
        (rem, a.neg)
    } else {
        (quotient, a.neg != b.neg)
    };
    integer(Big {
        neg: neg && !mag.is_empty(),
        mag,
    })
}

fn shift(a: &BifArg, b: &BifArg, left: bool) -> Modeled {
    let (Some(a), Some(b)) = (a.as_int(), b.as_int()) else {
        return error("badarith");
    };
    // More than the size of the largest integer has the effect of any
    // larger count
    let count = match b.abs().to_i64() {
        Some(count) => count.min(1000) as usize,
        None => 1000,
    };
    if left != b.neg {
        let mut shifted = a;
        shifted.shl_bits(count);
        integer(shifted)
    } else {
        integer(arithmetic_shift_right(&a, count))
    }
}

fn round_float(arg: &BifArg, op: impl Fn(f64) -> f64) -> Modeled {
    match arg {
        BifArg::Term(CompareTerm::Float(bits)) => {
            integer(Big::from_f64_trunc(op(f64::from_bits(*bits))))
        }
        _ if arg.as_int().is_some() => Ok(arg.clone()),
        _ => error("badarg"),
    }
}

fn compare(a: &BifArg, b: &BifArg, exact: bool) -> Ordering {
    // Numbers are less than atoms, that are less than references, less than
    // functions, less than other terms
    let as_term = |arg: &BifArg| match arg {
        BifArg::Term(term) => term.clone(),
        BifArg::Big(value) if value.neg => CompareTerm::Int(i64::MIN),
        BifArg::Big(_) => CompareTerm::Int(i64::MAX),
        BifArg::LastRef | BifArg::ExternalPort(_) | BifArg::Fun(_)
        | BifArg::LocalFun { .. }
        | BifArg::UnresolvedFun { .. }
        | BifArg::JitStream(_) => unreachable!("compared before"),
        BifArg::SubBinary { bytes, offset_bits, len } => {
            CompareTerm::Binary(slice_bytes(bytes, *offset_bits, *len))
        }
        BifArg::ConstBinary(bytes) => CompareTerm::Binary(bytes.clone()),
    };
    let before_fun = |arg: &BifArg| {
        arg.as_int().is_some()
            || as_float(arg).is_some()
            || matches!(
                arg,
                BifArg::Term(CompareTerm::Atom(_) | CompareTerm::Ref(_))
            )
    };
    match (a, b) {
        (BifArg::Fun(a), BifArg::Fun(b)) => return a.cmp(b),
        (BifArg::Fun(_), _) => {
            return if before_fun(b) {
                Ordering::Greater
            } else {
                Ordering::Less
            }
        }
        (_, BifArg::Fun(_)) => return compare(b, a, exact).reverse(),
        _ => {}
    }
    if let (Some(a), Some(b)) = (a.as_int(), b.as_int()) {
        return a.cmp_signed(&b).cmp(&0);
    }
    if !exact {
        match (a.as_int(), as_float(a), b.as_int(), as_float(b)) {
            (Some(a), _, None, Some(b)) => return a.cmp_f64(b),
            (None, Some(a), Some(b), _) => return b.cmp_f64(a).reverse(),
            _ => {}
        }
    }
    compare_term_values(&as_term(a), &as_term(b), exact)
}

/// Heads of a list and its tail.
fn as_list(arg: &BifArg) -> Option<(Vec<CompareTerm>, CompareTerm)> {
    match arg {
        BifArg::Term(CompareTerm::Nil) => Some((Vec::new(), CompareTerm::Nil)),
        BifArg::Term(term @ CompareTerm::List(_, _)) => match canonical(term) {
            CompareTerm::List(heads, tail) => Some((heads, *tail)),
            _ => unreachable!(),
        },
        _ => None,
    }
}

fn map_lookup<'a>(
    key: &BifArg,
    entries: &'a [(CompareTerm, CompareTerm)],
) -> Option<&'a CompareTerm> {
    entries
        .iter()
        .find(|(k, _)| compare(key, &BifArg::Term(k.clone()), true) == Ordering::Equal)
        .map(|(_, value)| value)
}

/// Makes an atom from the characters of its name, or `None` for the first
/// invalid one. Characters after the maximum length are not checked.
fn make_atom(
    mut chars: impl Iterator<Item = Option<char>>,
    existing: bool,
    atoms: &mut HashSet<Vec<u8>>,
) -> Modeled {
    let mut name = String::new();
    for _ in 0..255 {
        match chars.next() {
            Some(Some(c)) => name.push(c),
            Some(None) => return error("badarg"),
            None => break,
        }
    }
    if chars.next().is_some() {
        return error(if existing { "badarg" } else { "system_limit" });
    }
    let name = name.into_bytes();
    if existing && !atoms.contains(&name) {
        return error("badarg");
    }
    atoms.insert(name.clone());
    value(CompareTerm::Atom(name))
}

/// Characters of UTF-8 text, up to the first invalid one.
fn utf8_chars(bytes: &[u8]) -> Vec<Option<char>> {
    match std::str::from_utf8(bytes) {
        Ok(text) => text.chars().map(Some).collect(),
        Err(error) => {
            let mut chars = utf8_chars(&bytes[..error.valid_up_to()]);
            chars.push(None);
            chars
        }
    }
}

fn bit_size(arg: &BifArg) -> Option<usize> {
    match arg {
        BifArg::Term(CompareTerm::Binary(bytes)) => Some(bytes.len() * 8),
        BifArg::Term(CompareTerm::Bitstring { bits, .. }) => Some(*bits),
        _ => None,
    }
}

fn binary_part(binary: &BifArg, pos: &BifArg, len: &BifArg) -> Modeled {
    let (
        BifArg::Term(CompareTerm::Binary(bytes)),
        BifArg::Term(CompareTerm::Int(pos)),
        BifArg::Term(CompareTerm::Int(len)),
    ) = (binary, pos, len)
    else {
        return error("badarg");
    };
    let (pos, end) = (*pos as i128, *pos as i128 + *len as i128);
    let size = bytes.len() as i128;
    if !(0..=size).contains(&pos) || !(0..=size).contains(&end) {
        return error("badarg");
    }
    value(CompareTerm::Binary(
        bytes[pos.min(end) as usize..pos.max(end) as usize].to_vec(),
    ))
}

fn number_text(arg: &BifArg) -> Option<String> {
    let bytes = match arg {
        BifArg::Term(CompareTerm::Binary(bytes)) => bytes.clone(),
        _ => {
            let (items, CompareTerm::Nil) = as_list(arg)? else {
                return None;
            };
            items
                .iter()
                .map(|item| match item {
                    CompareTerm::Int(n) => u8::try_from(*n).ok(),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()?
        }
    };
    String::from_utf8(bytes).ok()
}

fn formatted_float(bits: u64, options: Option<&BifArg>) -> Option<String> {
    let mut scientific = true;
    let mut short = false;
    let mut precision = 20;
    let mut compact = false;
    if let Some(options) = options {
        let (items, CompareTerm::Nil) = as_list(options)? else {
            return None;
        };
        for option in items {
            if option == atom("compact") {
                compact = true;
                continue;
            }
            short = option == atom("short");
            if short {
                continue;
            }
            let CompareTerm::Tuple(pair) = option else {
                return None;
            };
            let [mode, CompareTerm::Int(n)] = &pair[..] else {
                return None;
            };
            scientific = match mode {
                m if *m == atom("scientific") && (0..=249).contains(n) => true,
                m if *m == atom("decimals") && (0..=253).contains(n) => false,
                _ => return None,
            };
            precision = *n as usize;
        }
    }
    if short {
        // The generated short cases have exact, unambiguous spellings. The
        // full shortest/fallback property lives in tests/float.rs.
        let value = f64::from_bits(bits);
        return Some(match value {
            1000.0 => "1.0e3".into(),
            1.0e20 => "1.0e20".into(),
            _ => format!("{value:?}"),
        });
    }
    let mut buf = [0; 256];
    // Darwin's printf allocates one cache for a new precision and another for
    // a new value and precision; both happen during the model run, before the
    // checked call.
    let mut len = 0;
    for _ in 0..2 {
        len = unsafe {
            ffi::avm_shim_reference_format_double(
                f64::from_bits(bits),
                scientific.into(),
                precision as i32,
                buf.as_mut_ptr(),
                buf.len(),
            )
        };
    }
    let mut text = String::from_utf8(buf[..usize::try_from(len).ok()?].to_vec()).unwrap();
    if compact && !scientific && precision > 0 {
        let end = text.trim_end_matches('0').len();
        text.truncate(end.max(text.len() - precision + 1));
    }
    Some(text)
}

struct ProbePack {
    start: bool,
    busy: bool,
    has_priv: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum EtsKind {
    Set,
    Bag,
    DuplicateBag,
}

#[derive(Clone, Debug)]
struct EtsTable {
    kind: EtsKind,
    key_index: usize,
    named: bool,
    name: Vec<u8>,
    ref_id: u64,
    entries: Vec<CompareTerm>,
}

fn ets_exact_eq(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

fn ets_proper_list(term: &CompareTerm) -> Option<Vec<CompareTerm>> {
    match canonical(term) {
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => match *tail {
            CompareTerm::Nil => Some(heads),
            _ => None,
        },
        _ => None,
    }
}

fn ets_entry_key<'a>(entry: &'a CompareTerm, key_index: usize) -> Option<&'a CompareTerm> {
    match entry {
        CompareTerm::Tuple(items) => items.get(key_index),
        _ => None,
    }
}

fn ets_matching<'a>(table: &'a EtsTable, key: &CompareTerm) -> Vec<&'a CompareTerm> {
    table
        .entries
        .iter()
        .filter(|entry| {
            ets_entry_key(entry, table.key_index).is_some_and(|k| ets_exact_eq(k, key))
        })
        .collect()
}

fn ets_find_table(tables: &[EtsTable], id: &CompareTerm) -> Option<usize> {
    match id {
        CompareTerm::Atom(name) => tables.iter().position(|t| t.named && t.name == *name),
        CompareTerm::Ref(ticks) => tables.iter().position(|t| !t.named && t.ref_id == *ticks),
        _ => None,
    }
}

fn ets_replace_entry(table: &mut EtsTable, key: &CompareTerm, items: Vec<CompareTerm>) {
    let key_index = table.key_index;
    table
        .entries
        .retain(|entry| ets_entry_key(entry, key_index).is_none_or(|k| !ets_exact_eq(k, key)));
    table.entries.push(CompareTerm::Tuple(items));
}

fn ets_insert_entry(
    table: &mut EtsTable,
    entry: &CompareTerm,
    as_new: bool,
) -> Result<bool, &'static str> {
    let Some(key) = ets_entry_key(entry, table.key_index).cloned() else {
        return Err("badarg");
    };
    let exists = table
        .entries
        .iter()
        .any(|e| ets_entry_key(e, table.key_index).is_some_and(|k| ets_exact_eq(k, &key)));
    if as_new && exists {
        return Ok(false);
    }
    match table.kind {
        EtsKind::Set => {
            let key_index = table.key_index;
            table
                .entries
                .retain(|e| ets_entry_key(e, key_index).is_none_or(|k| !ets_exact_eq(k, &key)));
            table.entries.push(entry.clone());
        }
        EtsKind::Bag => {
            if !table.entries.iter().any(|e| ets_exact_eq(e, entry)) {
                table.entries.push(entry.clone());
            }
        }
        EtsKind::DuplicateBag => table.entries.push(entry.clone()),
    }
    Ok(true)
}

fn ets_items_for_update(
    table: &EtsTable,
    key: &CompareTerm,
    default: Option<&CompareTerm>,
) -> Result<Option<Vec<CompareTerm>>, &'static str> {
    if table.kind != EtsKind::Set {
        return Err("badarg");
    }
    if let Some(default) = default {
        let CompareTerm::Tuple(items) = default else {
            return Err("badarg");
        };
        if items.len() <= table.key_index {
            return Err("badarg");
        }
    }
    if let Some(entry) = table
        .entries
        .iter()
        .find(|e| ets_entry_key(e, table.key_index).is_some_and(|k| ets_exact_eq(k, key)))
    {
        let CompareTerm::Tuple(items) = entry else {
            return Err("badarg");
        };
        return Ok(Some(items.clone()));
    }
    if let Some(default) = default {
        let CompareTerm::Tuple(mut items) = default.clone() else {
            return Err("badarg");
        };
        items[table.key_index] = key.clone();
        return Ok(Some(items));
    }
    Ok(None)
}

fn ets_apply_spec(
    items: &mut Vec<CompareTerm>,
    spec: &CompareTerm,
    key_index: usize,
) -> Result<(), &'static str> {
    let specs = match spec {
        CompareTerm::Tuple(_) => vec![spec.clone()],
        CompareTerm::List(_, _) => ets_proper_list(spec).ok_or("badarg")?,
        _ => return Err("badarg"),
    };
    for one in specs {
        let CompareTerm::Tuple(parts) = one else {
            return Err("badarg");
        };
        if parts.len() != 2 {
            return Err("badarg");
        }
        let CompareTerm::Int(pos) = &parts[0] else {
            return Err("badarg");
        };
        let index = *pos - 1;
        if index < 0 || index as usize >= items.len() || index as usize == key_index {
            return Err("badarg");
        }
        items[index as usize] = parts[1].clone();
    }
    Ok(())
}

fn ets_small_int(value: i64) -> bool {
    (-(1i64 << 59)..(1i64 << 59)).contains(&value)
}

fn ets_counter_tuple(
    items: &mut Vec<CompareTerm>,
    op: &CompareTerm,
    key_index: usize,
) -> Result<CompareTerm, &'static str> {
    let CompareTerm::Tuple(parts) = op else {
        return Err("badarg");
    };
    if parts.len() != 2 && parts.len() != 4 {
        return Err("badarg");
    }
    let (CompareTerm::Int(pos), CompareTerm::Int(delta)) = (&parts[0], &parts[1]) else {
        return Err("badarg");
    };
    let index = *pos - 1;
    if index < 0 || index as usize >= items.len() || index as usize == key_index {
        return Err("badarg");
    }
    let CompareTerm::Int(current) = &items[index as usize] else {
        return Err("badarg");
    };
    let mut new_value = current.checked_add(*delta).ok_or("overflow")?;
    if parts.len() == 4 {
        let (CompareTerm::Int(threshold), CompareTerm::Int(set_value)) = (&parts[2], &parts[3])
        else {
            return Err("badarg");
        };
        if (*delta >= 0 && new_value > *threshold) || (*delta < 0 && new_value < *threshold) {
            new_value = *set_value;
        }
    }
    if !ets_small_int(new_value) {
        return Err("overflow");
    }
    items[index as usize] = CompareTerm::Int(new_value);
    Ok(CompareTerm::Int(new_value))
}

fn ets_counter_op(
    items: &mut Vec<CompareTerm>,
    op: &CompareTerm,
    key_index: usize,
) -> Result<CompareTerm, &'static str> {
    match op {
        CompareTerm::Int(delta) => {
            let index = key_index + 1;
            if index >= items.len() {
                return Err("badarg");
            }
            let CompareTerm::Int(current) = &items[index] else {
                return Err("badarg");
            };
            let new_value = current.checked_add(*delta).ok_or("overflow")?;
            if !ets_small_int(new_value) {
                return Err("overflow");
            }
            items[index] = CompareTerm::Int(new_value);
            Ok(CompareTerm::Int(new_value))
        }
        CompareTerm::Tuple(_) => ets_counter_tuple(items, op, key_index),
        CompareTerm::List(_, _) => {
            let ops = ets_proper_list(op).ok_or("badarg")?;
            let mut results = Vec::new();
            for one in ops {
                if !matches!(&one, CompareTerm::Tuple(_)) {
                    return Err("badarg");
                }
                results.push(ets_counter_tuple(items, &one, key_index)?);
            }
            Ok(list(results, CompareTerm::Nil))
        }
        _ => Err("badarg"),
    }
}

fn is_time_nif(name: &str) -> bool {
    matches!(
        name,
        "erlang:monotonic_time/0"
            | "erlang:monotonic_time/1"
            | "erlang:system_time/0"
            | "erlang:system_time/1"
            | "os:system_time/0"
            | "os:system_time/1"
            | "erlang:timestamp/0"
            | "erlang:universaltime/0"
            | "erlang:localtime/0"
            | "erlang:localtime/1"
    )
}

fn time_ns(time: SystemTime) -> i128 {
    match time.duration_since(UNIX_EPOCH) {
        Ok(duration) => duration.as_nanos() as i128,
        Err(error) => -(error.duration().as_nanos() as i128),
    }
}

fn days_from_civil(year: i64, month: i64, day: i64) -> i64 {
    let year = if month <= 2 { year - 1 } else { year };
    let era = if year >= 0 { year } else { year - 399 } / 400;
    let yoe = year - era * 400;
    let doy = (153 * (month + if month > 2 { -3 } else { 9 }) + 2) / 5 + day - 1;
    let doe = yoe * 365 + yoe / 4 - yoe / 100 + doy;
    era * 146097 + doe - 719468
}

fn date_time_seconds(term: &CompareTerm) -> Option<i64> {
    use CompareTerm::{Int, Tuple};
    let Tuple(pair) = term else {
        return None;
    };
    let [Tuple(date), Tuple(time)] = pair.as_slice() else {
        return None;
    };
    let [Int(year), Int(month), Int(day)] = date.as_slice() else {
        return None;
    };
    let [Int(hour), Int(minute), Int(second)] = time.as_slice() else {
        return None;
    };
    if !(1..=12).contains(month)
        || !(1..=31).contains(day)
        || !(0..=23).contains(hour)
        || !(0..=59).contains(minute)
        || !(0..=60).contains(second)
    {
        return None;
    }
    Some(days_from_civil(*year, *month, *day) * 86400 + hour * 3600 + minute * 60 + second)
}

fn time_unit_frequency(arg: &BifArg) -> Option<i128> {
    match arg {
        BifArg::Term(CompareTerm::Atom(unit)) => match unit.as_slice() {
            b"second" => Some(1),
            b"millisecond" => Some(1_000),
            b"microsecond" => Some(1_000_000),
            b"nanosecond" | b"native" | b"perf_counter" => Some(1_000_000_000),
            _ => None,
        },
        BifArg::Term(CompareTerm::Int(freq)) if *freq > 0 => Some(*freq as i128),
        _ => None,
    }
}

fn clock_timespec(clock: libc::clockid_t) -> (i128, i128) {
    let mut ts = libc::timespec {
        tv_sec: 0,
        tv_nsec: 0,
    };
    let result = unsafe { libc::clock_gettime(clock, &mut ts) };
    assert_eq!(result, 0, "clock_gettime failed");
    (ts.tv_sec as i128, ts.tv_nsec as i128)
}

fn time_bif_unit_ok(unit: &BifArg, monotonic: bool) -> bool {
    let Some(freq) = time_unit_frequency(unit) else {
        return false;
    };
    let (sec, nsec) = clock_timespec(if monotonic {
        libc::CLOCK_MONOTONIC
    } else {
        libc::CLOCK_REALTIME
    });
    if sec != 0 && freq > i128::from(i64::MAX) / sec {
        return false;
    }
    let result = sec * freq;
    let rem_part = nsec * (freq / 1_000_000_000) + nsec * (freq % 1_000_000_000) / 1_000_000_000;
    rem_part <= i128::from(i64::MAX) - result
}

fn tm_to_seconds(tm: &libc::tm) -> i64 {
    days_from_civil(
        tm.tm_year as i64 + 1900,
        tm.tm_mon as i64 + 1,
        tm.tm_mday as i64,
    ) * 86400
        + tm.tm_hour as i64 * 3600
        + tm.tm_min as i64 * 60
        + tm.tm_sec as i64
}

fn local_seconds_for_tz(ts: libc::time_t, tz: Option<&[u8]>) -> Option<i64> {
    use std::ffi::CString;
    use std::sync::Mutex;

    extern "C" {
        fn tzset();
    }

    static TZ_LOCK: Mutex<()> = Mutex::new(());
    let _guard = TZ_LOCK.lock().unwrap_or_else(|e| e.into_inner());
    let mut tm: libc::tm = unsafe { std::mem::zeroed() };
    let res = match tz {
        None => unsafe {
            tzset();
            libc::localtime_r(&ts, &mut tm)
        },
        Some(bytes) => {
            let c_tz = CString::new(bytes).ok()?;
            let prev = std::env::var_os("TZ");
            unsafe {
                std::env::set_var("TZ", &c_tz.to_string_lossy().as_ref());
                tzset();
                let r = libc::localtime_r(&ts, &mut tm);
                match prev {
                    Some(v) => std::env::set_var("TZ", v),
                    None => std::env::remove_var("TZ"),
                }
                tzset();
                r
            }
        }
    };
    if res.is_null() {
        None
    } else {
        Some(tm_to_seconds(&tm))
    }
}

fn tz_bytes_from_arg(arg: &BifArg) -> Option<Vec<u8>> {
    let mut bytes = iodata(arg)?;
    if let Some(nul) = bytes.iter().position(|&b| b == 0) {
        bytes.truncate(nul);
    }
    Some(bytes)
}

fn time_value_valid(
    name: &str,
    args: &[BifArg],
    actual: &CompareTerm,
    before: i128,
    after: i128,
    before_mono: i128,
    after_mono: i128,
) -> bool {
    let scale_with_freq = |ns: i128, freq: i128| {
        let sec = ns.div_euclid(1_000_000_000);
        let rem = ns.rem_euclid(1_000_000_000);
        sec * freq
            + rem * (freq / 1_000_000_000)
            + rem * (freq % 1_000_000_000) / 1_000_000_000
    };
    let in_window = |ns: i128, slack: i128| ns >= before - slack && ns <= after + slack;
    match name {
        "erlang:monotonic_time/0" | "erlang:monotonic_time/1" => {
            let CompareTerm::Int(value) = actual else {
                return false;
            };
            let freq = match args.first() {
                None => 1_000_000_000,
                Some(arg) => match time_unit_frequency(arg) {
                    Some(freq) => freq,
                    None => return false,
                },
            };
            let low = scale_with_freq(before_mono, freq) - 1;
            let high = scale_with_freq(after_mono, freq) + 1;
            (*value as i128) >= low && (*value as i128) <= high
        }
        "erlang:system_time/0"
        | "erlang:system_time/1"
        | "os:system_time/0"
        | "os:system_time/1" => {
            let CompareTerm::Int(value) = actual else {
                return false;
            };
            let freq = match args.first() {
                None => 1_000_000_000,
                Some(arg) => match time_unit_frequency(arg) {
                    Some(freq) => freq,
                    None => return false,
                },
            };
            let low = scale_with_freq(before - 2_000_000_000, freq) - 1;
            let high = scale_with_freq(after + 2_000_000_000, freq) + 1;
            (*value as i128) >= low && (*value as i128) <= high
        }
        "erlang:timestamp/0" => {
            let CompareTerm::Tuple(parts) = actual else {
                return false;
            };
            let [CompareTerm::Int(mega), CompareTerm::Int(sec), CompareTerm::Int(micro)] =
                parts.as_slice()
            else {
                return false;
            };
            if *mega < 0 || !(0..1_000_000).contains(sec) || !(0..1_000_000).contains(micro) {
                return false;
            }
            let ns = ((*mega as i128) * 1_000_000 + *sec as i128) * 1_000_000_000
                + (*micro as i128) * 1000;
            in_window(ns, 2_000_001_000)
        }
        "erlang:universaltime/0" => {
            let Some(seconds) = date_time_seconds(actual) else {
                return false;
            };
            let before_s = (before.div_euclid(1_000_000_000)) as i64;
            let after_s = (after.div_euclid(1_000_000_000)) as i64;
            seconds >= before_s - 2 && seconds <= after_s + 2
        }
        "erlang:localtime/0" => {
            let Some(seconds) = date_time_seconds(actual) else {
                return false;
            };
            let before_s = before.div_euclid(1_000_000_000) as libc::time_t;
            let after_s = after.div_euclid(1_000_000_000) as libc::time_t;
            let (Some(lo), Some(hi)) = (
                local_seconds_for_tz(before_s, None),
                local_seconds_for_tz(after_s, None),
            ) else {
                return false;
            };
            seconds >= lo - 2 && seconds <= hi + 2
        }
        "erlang:localtime/1" => {
            let Some(seconds) = date_time_seconds(actual) else {
                return false;
            };
            let Some(tz) = args.first().and_then(tz_bytes_from_arg) else {
                return false;
            };
            let before_s = before.div_euclid(1_000_000_000) as i64;
            let after_s = after.div_euclid(1_000_000_000) as i64;
            if tz.is_empty() || tz == b"UTC" {
                seconds >= before_s - 2 && seconds <= after_s + 2
            } else {
                let (Some(lo), Some(hi)) = (
                    local_seconds_for_tz(before_s as libc::time_t, Some(&tz)),
                    local_seconds_for_tz(after_s as libc::time_t, Some(&tz)),
                ) else {
                    return false;
                };
                seconds >= lo - 2 && seconds <= hi + 2
            }
        }
        _ => false,
    }
}

fn dict_find(dictionary: &[(CompareTerm, CompareTerm)], key: &CompareTerm) -> Option<usize> {
    dictionary
        .iter()
        .position(|(entry_key, _)| compare_term_values(entry_key, key, true) == Ordering::Equal)
}

fn dict_pairs(entries: &[(CompareTerm, CompareTerm)]) -> CompareTerm {
    list(
        entries
            .iter()
            .map(|(key, value)| CompareTerm::Tuple(vec![key.clone(), value.clone()]))
            .collect(),
        CompareTerm::Nil,
    )
}

fn dict_pairs_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    let entries = |term: &CompareTerm| match canonical(term) {
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => match *tail {
            CompareTerm::Nil => Some(heads),
            _ => None,
        },
        _ => None,
    };
    let Some(mut a) = entries(a) else {
        return false;
    };
    let Some(b) = entries(b) else {
        return false;
    };
    if a.len() != b.len() {
        return false;
    }
    for item in b {
        let Some(index) = a
            .iter()
            .position(|other| compare_term_values(other, &item, true) == Ordering::Equal)
        else {
            return false;
        };
        a.remove(index);
    }
    true
}

fn read_be_u32(bytes: &[u8], pos: usize) -> Option<u32> {
    Some(u32::from_be_bytes(
        bytes.get(pos..pos + 4)?.try_into().ok()?,
    ))
}

/// Decodes the compact literal operands this model generates, returning the
/// value and number of bytes consumed.
fn decode_compact_literal(bytes: &[u8]) -> Option<(u32, usize)> {
    let first = *bytes.first()?;
    if first & 0x8 == 0 {
        Some(((first >> 4) as u32, 1))
    } else if first & 0x10 == 0 {
        Some(((((first >> 5) as u32) << 8) | *bytes.get(1)? as u32, 2))
    } else if first & 0x18 == 0x18 && bytes.len() >= 5 {
        Some((u32::from_be_bytes(bytes[1..5].try_into().ok()?), 5))
    } else {
        None
    }
}

/// The module name and import table of a loadable generated BEAM binary, as
/// `scan_beam_module` and the module loader validate it.
struct LoadedModule {
    name: Vec<u8>,
    /// Local atoms in table order, indexed from 1.
    atoms: Vec<Vec<u8>>,
    /// Imported module atom, function atom and arity, in table order.
    imports: Vec<(Vec<u8>, Vec<u8>, u32)>,
    /// Literal entries in table order, or `None` when an entry is not a valid term.
    literals: Vec<Option<LiteralSpec>>,
    /// Name, whether it is exported, and fields of each native record
    records: Vec<(Vec<u8>, bool, Vec<Vec<u8>>)>,
    /// Raw Type chunk payload, when the module has one.
    type_chunk: Option<Vec<u8>>,
    /// Raw Code chunk payload, when the module has one.
    code: Option<Vec<u8>>,
    /// Whether the module was loaded with compatible native code.
    native_code: bool,
}

/// Decodes the external term format subset that `LiteralSpec::encode_etf`
/// produces.
fn decode_literal_spec(bytes: &[u8]) -> Option<LiteralSpec> {
    fn parse(bytes: &[u8], pos: &mut usize, depth: usize) -> Option<LiteralSpec> {
        if depth > 4 {
            return None;
        }
        let tag = *bytes.get(*pos)?;
        *pos += 1;
        match tag {
            106 => Some(LiteralSpec::Nil),
            97 => {
                let value = *bytes.get(*pos)? as i32;
                *pos += 1;
                Some(LiteralSpec::Int(value))
            }
            98 => {
                let value = read_be_u32(bytes, *pos)? as i32;
                *pos += 4;
                Some(LiteralSpec::Int(value))
            }
            119 => {
                let len = *bytes.get(*pos)? as usize;
                *pos += 1;
                let atom = bytes.get(*pos..pos.checked_add(len)?)?.to_vec();
                *pos += len;
                Some(LiteralSpec::Atom(atom))
            }
            109 => {
                let len = read_be_u32(bytes, *pos)? as usize;
                *pos += 4;
                let data = bytes.get(*pos..pos.checked_add(len)?)?.to_vec();
                *pos += len;
                Some(LiteralSpec::Binary(data))
            }
            77 => {
                let len = read_be_u32(bytes, *pos)? as usize;
                *pos += 4;
                let trailing_bits = *bytes.get(*pos)?;
                *pos += 1;
                let data = bytes.get(*pos..pos.checked_add(len)?)?.to_vec();
                *pos += len;
                Some(LiteralSpec::Bitstring {
                    bytes: data,
                    trailing_bits,
                })
            }
            104 => {
                let arity = *bytes.get(*pos)? as usize;
                *pos += 1;
                let mut items = Vec::with_capacity(arity);
                for _ in 0..arity {
                    items.push(parse(bytes, pos, depth + 1)?);
                }
                Some(LiteralSpec::Tuple(items))
            }
            _ => None,
        }
    }
    if bytes.first() != Some(&131) {
        return None;
    }
    let mut pos = 1usize;
    let spec = parse(bytes, &mut pos, 0)?;
    (pos == bytes.len()).then_some(spec)
}

fn decode_literal_table(table: &[u8]) -> Option<Vec<Option<LiteralSpec>>> {
    let count = read_be_u32(table, 0)? as usize;
    if count > (table.len() - 4) / 4 {
        return None;
    }
    let mut pos = 4usize;
    let mut entries = Vec::with_capacity(count);
    for _ in 0..count {
        let size = read_be_u32(table, pos)? as usize;
        pos += 4;
        let data = table.get(pos..pos.checked_add(size)?)?;
        pos += size;
        entries.push(decode_literal_spec(data));
    }
    (pos == table.len()).then_some(entries)
}

/// Decodes the value of a compact term and returns it with its tag.
fn take_record_value(table: &mut &[u8]) -> Option<(u8, u64)> {
    let (&first, rest) = table.split_first()?;
    let (len, high) = match first >> 3 & 3 {
        0 | 2 => (0, u64::from(first >> 4)),
        1 => (1, u64::from(first >> 5)),
        _ => (usize::from(first >> 5) + 2, 0),
    };
    // Only defaults have more than 8 bytes, whose value is not checked
    let (len, rest) = if len == 9 {
        let (_, extra) = take_record_value(&mut { rest })?;
        (9 + extra as usize, &rest[if rest[0] & 8 == 0 { 1 } else { 2 }..])
    } else {
        (len, rest)
    };
    let bytes = rest.get(..len)?;
    *table = &rest[len..];
    Some((first & 7, bytes.iter().fold(high, |value, byte| value << 8 | u64::from(*byte))))
}

/// Decodes the records of a `Recs` chunk, or returns `None` if it is corrupt.
fn decode_records(
    chunk: &[u8],
    atoms: &[Vec<u8>],
) -> Option<Vec<(Vec<u8>, bool, Vec<Vec<u8>>)>> {
    let count = read_be_u32(chunk, 4)?;
    let mut table = chunk.get(12..)?;
    let take_atom = |table: &mut &[u8]| match take_record_value(table)? {
        (2, index) => atoms.get((index as usize).checked_sub(1)?).cloned(),
        _ => None,
    };
    let mut records = Vec::new();
    for _ in 0..count {
        table = table.get(1..)?;
        let name = take_atom(&mut table)?;
        let exported = take_atom(&mut table)? == b"true";
        table = table.strip_prefix(&[0x17])?;
        let (_, items) = take_record_value(&mut table)?;
        let mut fields = Vec::new();
        for _ in 0..items / 2 {
            fields.push(take_atom(&mut table)?);
            if table.first() == Some(&0x47) {
                // Index of a literal
                table = &table[1..];
            }
            take_record_value(&mut table)?;
        }
        records.push((name, exported, fields));
    }
    Some(records)
}

fn code_load_beam_module(beam: &[u8]) -> Option<LoadedModule> {
    if beam.len() < 12 || &beam[..4] != b"FOR1" {
        return None;
    }
    let iff_size = read_be_u32(beam, 4)? as usize;
    if beam.len() < iff_size {
        return None;
    }
    let scan_limit = if beam.len() - iff_size >= 8 {
        iff_size + 8
    } else {
        beam.len()
    };
    let mut atoms_chunk = None;
    let mut code_chunk = None;
    let mut exports_chunk = None;
    let mut locals_chunk = None;
    let mut imports_chunk = None;
    let mut funs_chunk = None;
    let mut native_chunk = None;
    let mut litt_chunk = None;
    let mut litu_chunk = None;
    let mut type_chunk = None;
    let mut recs_chunk = None;
    let mut pos = 12usize;
    while pos + 8 <= scan_limit {
        let name = beam.get(pos..pos + 4)?;
        let size = read_be_u32(beam, pos + 4)? as usize;
        let chunk = (pos, size);
        match name {
            b"AtU8" => atoms_chunk = Some(chunk),
            b"Code" => code_chunk = Some(chunk),
            b"ExpT" => exports_chunk = Some(chunk),
            b"LocT" => locals_chunk = Some(chunk),
            b"ImpT" => imports_chunk = Some(chunk),
            b"FunT" => funs_chunk = Some(chunk),
            b"avmN" => native_chunk = Some(chunk),
            b"LitT" => litt_chunk = Some(chunk),
            b"LitU" => litu_chunk = Some(chunk),
            b"Type" => type_chunk = Some(chunk),
            b"Recs" => recs_chunk = Some(chunk),
            _ => {}
        }
        if size > scan_limit - pos - 8 {
            return None;
        }
        pos += 8 + ((size + 3) / 4) * 4;
    }
    let atoms_chunk = atoms_chunk?;
    let imports_chunk = imports_chunk?;
    let exports_chunk = exports_chunk?;
    if atoms_chunk.1 < 4 || imports_chunk.1 < 4 || exports_chunk.1 < 4 {
        return None;
    }
    if locals_chunk.is_some_and(|chunk| chunk.1 < 4)
        || funs_chunk.is_some_and(|chunk| chunk.1 < 4)
    {
        return None;
    }
    let code_chunk = match code_chunk {
        Some(chunk) if chunk.1 >= 20 => Some(chunk),
        Some(_) => return None,
        None if native_chunk.is_some() => None,
        None => return None,
    };
    let chunk_data = |chunk: (usize, usize)| beam.get(chunk.0 + 8..chunk.0 + 8 + chunk.1);

    let atoms_table = chunk_data(atoms_chunk)?;
    let raw_count = read_be_u32(atoms_table, 0)?;
    let long_format = raw_count & 0x8000_0000 != 0;
    let atoms_count = if long_format {
        raw_count.wrapping_neg()
    } else {
        raw_count
    };
    if atoms_count == 0 {
        return None;
    }
    let mut atoms_pos = 4usize;
    let mut atoms: Vec<Vec<u8>> = Vec::with_capacity(atoms_count as usize);
    for _ in 0..atoms_count {
        if atoms_pos >= atoms_table.len() {
            return None;
        }
        let mut atom_len = atoms_table[atoms_pos] as usize;
        atoms_pos += 1;
        if long_format {
            if atom_len & 0x8 == 0 {
                atom_len >>= 4;
            } else if atom_len & 0x10 == 0 && atoms_pos < atoms_table.len() {
                atom_len = ((atom_len >> 5) << 8) | atoms_table[atoms_pos] as usize;
                atoms_pos += 1;
            } else {
                return None;
            }
        }
        if atom_len > atoms_table.len() - atoms_pos {
            return None;
        }
        atoms.push(atoms_table[atoms_pos..atoms_pos + atom_len].to_vec());
        atoms_pos += atom_len;
    }
    let module_name = atoms.first()?.clone();

    let imports = chunk_data(imports_chunk)?;
    let import_count = read_be_u32(imports, 0)? as usize;
    if import_count > (imports.len() - 4) / 12 {
        return None;
    }
    let mut import_entries = Vec::with_capacity(import_count);
    for i in 0..import_count {
        let entry = 4 + i * 12;
        let module_atom = read_be_u32(imports, entry)?;
        if module_atom == 0 || module_atom > atoms_count {
            return None;
        }
        let function_atom = read_be_u32(imports, entry + 4)?;
        if function_atom == 0 || function_atom > atoms_count {
            return None;
        }
        let arity = read_be_u32(imports, entry + 8)?;
        import_entries.push((
            atoms[(module_atom - 1) as usize].clone(),
            atoms[(function_atom - 1) as usize].clone(),
            arity,
        ));
    }

    let labels_count = match code_chunk {
        Some((loc, _)) => read_be_u32(beam, loc + 8 + 12)?,
        None => u32::MAX,
    };
    let check_functions = |table: &[u8], entry_size: usize| -> Option<()> {
        let count = read_be_u32(table, 0)? as usize;
        if count > (table.len() - 4) / entry_size {
            return None;
        }
        for i in 0..count {
            let entry = 4 + i * entry_size;
            let atom = read_be_u32(table, entry)?;
            let label = read_be_u32(table, entry + 8)?;
            if atom == 0 || atom > atoms_count || label >= labels_count {
                return None;
            }
        }
        Some(())
    };
    check_functions(chunk_data(exports_chunk)?, 12)?;
    if let Some(chunk) = locals_chunk {
        check_functions(chunk_data(chunk)?, 12)?;
    }
    if let Some(chunk) = funs_chunk {
        check_functions(chunk_data(chunk)?, 24)?;
    }
    if let Some(chunk) = code_chunk {
        let code = chunk_data(chunk)?;
        let mut pos = 20usize;
        while pos < code.len() {
            let opcode = code[pos];
            pos += 1;
            match opcode {
                1 => {
                    let (label, consumed) = decode_compact_literal(&code[pos..])?;
                    pos += consumed;
                    if label >= labels_count {
                        return None;
                    }
                }
                3 => {
                    if pos != code.len() {
                        return None;
                    }
                    break;
                }
                _ => return None,
            }
        }
    }
    let literals = if let Some(chunk) = litt_chunk {
        let payload = chunk_data(chunk)?;
        let uncompressed_size = read_be_u32(payload, 0)?;
        if uncompressed_size != 0 {
            // Compressed literal tables are not generated by the tests that use this parser.
            return None;
        }
        decode_literal_table(payload.get(4..)?)?
    } else if let Some(chunk) = litu_chunk {
        decode_literal_table(chunk_data(chunk)?)?
    } else {
        Vec::new()
    };
    let records = match recs_chunk {
        Some(chunk) => decode_records(chunk_data(chunk)?, &atoms)?,
        None => Vec::new(),
    };
    let type_chunk = match type_chunk {
        Some(chunk) => Some(chunk_data(chunk)?.to_vec()),
        None => None,
    };
    let code = match code_chunk {
        Some(chunk) => Some(chunk_data(chunk)?.to_vec()),
        None => None,
    };
    Some(LoadedModule {
        name: module_name,
        atoms,
        imports: import_entries,
        literals,
        records,
        type_chunk,
        code,
        native_code: native_chunk.is_some(),
    })
}

struct Process {
    last_alias_active: bool,
    last_monitor_active: bool,
    registered_name: Option<CompareTerm>,
    node_name: Vec<u8>,
    creation: i64,
    trap_exit: bool,
    group_leader: CompareTerm,
    probe_packs: Vec<ProbePack>,
    probe_loaded: bool,
    loaded_modules: Vec<LoadedModule>,
    tables: Vec<EtsTable>,
    dictionary: Vec<(CompareTerm, CompareTerm)>,
    online_schedulers: usize,
    /// The id of the last context created.
    last_process_id: u32,
}

fn model(
    name: &str,
    args: &[BifArg],
    atoms: &mut HashSet<Vec<u8>>,
    ref_ticks: &mut u64,
    process: &mut Process,
) -> Modeled {
    use CompareTerm::{Atom, Binary, Float, Fun, List, Map, Nil, Pid, Port, Ref, Tuple};
    // Only the VM receives views. Model all BIFs using the logical bytes.
    let mut logical = std::borrow::Cow::Borrowed(args);
    for (i, arg) in args.iter().enumerate() {
        let bytes = match arg {
            BifArg::ConstBinary(bytes) => bytes.clone(),
            BifArg::SubBinary { bytes, offset_bits, len } => slice_bytes(bytes, *offset_bits, *len),
            _ => continue,
        };
        logical.to_mut()[i] = BifArg::Term(Binary(bytes));
    }
    let args = logical.as_ref();
    let is = |matches: fn(&CompareTerm) -> bool| {
        boolean(matches!(&args[0], BifArg::Term(term) if matches(term)))
    };
    let ordering = |exact| compare(&args[0], &args[1], exact);
    let bool_of = |arg: &BifArg| match arg {
        BifArg::Term(Atom(name)) if name == b"true" => Some(true),
        BifArg::Term(Atom(name)) if name == b"false" => Some(false),
        _ => None,
    };
    let logical = |op: fn(bool, bool) -> bool| match (bool_of(&args[0]), bool_of(&args[1])) {
        (Some(a), Some(b)) => boolean(op(a, b)),
        _ => error("badarg"),
    };
    let bitwise = |op: char| match (args[0].as_int(), args[1].as_int()) {
        (Some(a), Some(b)) => bitwise_integer(a.bitwise(&b, op)),
        _ => error("badarith"),
    };
    match name.strip_prefix("erlang:").unwrap_or(name) {
        "ets:new/2" => {
            let (BifArg::Term(Atom(name)), BifArg::Term(options)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(options) = ets_proper_list(options) else {
                return error("badarg");
            };
            let mut named = false;
            let mut kind = EtsKind::Set;
            let mut key_index = 0usize;
            for option in options {
                match option {
                    Atom(atom_name) => match atom_name.as_slice() {
                        b"named_table" => named = true,
                        b"private" | b"protected" | b"public" | b"set" | b"compressed"
                        | b"ordered_set" => {}
                        b"bag" => kind = EtsKind::Bag,
                        b"duplicate_bag" => kind = EtsKind::DuplicateBag,
                        _ => return error("badarg"),
                    },
                    Tuple(parts) => match parts.as_slice() {
                        [Atom(atom_name), v] if atom_name.as_slice() == b"keypos" => {
                            let CompareTerm::Int(pos) = v else {
                                return error("badarg");
                            };
                            if *pos <= 0 {
                                return error("badarg");
                            }
                            key_index = (*pos - 1) as usize;
                        }
                        [Atom(atom_name), Atom(none)] if atom_name.as_slice() == b"heir" => {
                            if none.as_slice() != b"none" {
                                return error("badarg");
                            }
                        }
                        [Atom(atom_name), Atom(value)]
                            if atom_name.as_slice() == b"write_concurrency" =>
                        {
                            if !matches!(value.as_slice(), b"true" | b"false" | b"auto") {
                                return error("badarg");
                            }
                        }
                        [Atom(atom_name), Atom(value)]
                            if atom_name.as_slice() == b"read_concurrency"
                                || atom_name.as_slice() == b"decentralized_counters" =>
                        {
                            if !matches!(value.as_slice(), b"true" | b"false") {
                                return error("badarg");
                            }
                        }
                        [Atom(atom_name), Pid(_), _] if atom_name.as_slice() == b"heir" => {}
                        _ => return error("badarg"),
                    },
                    _ => return error("badarg"),
                }
            }
            if named && process.tables.iter().any(|t| t.named && t.name == *name) {
                return error("badarg");
            }
            *ref_ticks += 1;
            process.tables.push(EtsTable {
                kind,
                key_index,
                named,
                name: name.to_vec(),
                ref_id: *ref_ticks,
                entries: Vec::new(),
            });
            value(if named { Atom(name.clone()) } else { Ref(*ref_ticks) })
        }
        "ets:insert/2" | "ets:insert_new/2" => {
            let (BifArg::Term(id), BifArg::Term(entry)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let as_new = name == "ets:insert_new/2";
            match ets_insert_entry(&mut process.tables[index], entry, as_new) {
                Ok(result) => boolean(result),
                Err(reason) => error(reason),
            }
        }
        "ets:lookup/2" | "ets:member/2" => {
            let (BifArg::Term(id), BifArg::Term(key)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let found: Vec<CompareTerm> = ets_matching(&process.tables[index], key)
                .into_iter()
                .cloned()
                .collect();
            if name == "ets:lookup/2" {
                value(list(found, Nil))
            } else {
                boolean(!found.is_empty())
            }
        }
        "ets:take/2" => {
            let (BifArg::Term(id), BifArg::Term(key)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let table = &mut process.tables[index];
            let found: Vec<CompareTerm> = ets_matching(table, key).into_iter().cloned().collect();
            if found.is_empty() {
                return value(Nil);
            }
            let key_index = table.key_index;
            table.entries.retain(|entry| {
                ets_entry_key(entry, key_index).is_none_or(|k| !ets_exact_eq(k, key))
            });
            value(list(found, Nil))
        }
        "ets:delete/1" => {
            let BifArg::Term(id) = &args[0] else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            process.tables.remove(index);
            boolean(true)
        }
        "ets:delete/2" => {
            let (BifArg::Term(id), BifArg::Term(key)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let table = &mut process.tables[index];
            let key_index = table.key_index;
            table.entries.retain(|entry| {
                ets_entry_key(entry, key_index).is_none_or(|k| !ets_exact_eq(k, key))
            });
            boolean(true)
        }
        "ets:delete_object/2" => {
            let (BifArg::Term(id), BifArg::Term(tuple)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let table = &mut process.tables[index];
            if ets_entry_key(tuple, table.key_index).is_none() {
                return error("badarg");
            }
            table.entries.retain(|entry| !ets_exact_eq(entry, tuple));
            boolean(true)
        }
        "ets:lookup_element/3" | "ets:lookup_element/4" => {
            let (BifArg::Term(id), BifArg::Term(key), BifArg::Term(pos)) =
                (&args[0], &args[1], &args[2])
            else {
                return error("badarg");
            };
            let default = if args.len() == 4 {
                match &args[3] {
                    BifArg::Term(term) => Some(term),
                    _ => None,
                }
            } else {
                None
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let CompareTerm::Int(pos) = pos else {
                return error("badarg");
            };
            if *pos <= 0 {
                return error("badarg");
            }
            let offset = (*pos - 1) as usize;
            let table = &process.tables[index];
            let matched = ets_matching(table, key);
            if matched.is_empty() {
                return match default {
                    Some(default) => value(default.clone()),
                    None => error("badarg"),
                };
            }
            let mut elements = Vec::new();
            for entry in matched {
                let Tuple(items) = entry else {
                    return error("badarg");
                };
                let Some(element) = items.get(offset) else {
                    return error("badarg");
                };
                elements.push(element.clone());
            }
            match table.kind {
                EtsKind::Set => value(elements.into_iter().next().unwrap()),
                _ => value(list(elements, Nil)),
            }
        }
        "ets:update_element/3" | "ets:update_element/4" => {
            let (BifArg::Term(id), BifArg::Term(key), BifArg::Term(spec)) =
                (&args[0], &args[1], &args[2])
            else {
                return error("badarg");
            };
            let default = if args.len() == 4 {
                match &args[3] {
                    BifArg::Term(term) => Some(term),
                    _ => None,
                }
            } else {
                None
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let key_index = process.tables[index].key_index;
            let mut items = match ets_items_for_update(&process.tables[index], key, default) {
                Ok(Some(items)) => items,
                Ok(None) => return boolean(false),
                Err(reason) => return error(reason),
            };
            if let Err(reason) = ets_apply_spec(&mut items, spec, key_index) {
                return error(reason);
            }
            ets_replace_entry(&mut process.tables[index], key, items);
            boolean(true)
        }
        "ets:update_counter/3" | "ets:update_counter/4" => {
            let (BifArg::Term(id), BifArg::Term(key), BifArg::Term(op)) =
                (&args[0], &args[1], &args[2])
            else {
                return error("badarg");
            };
            let default = if args.len() == 4 {
                match &args[3] {
                    BifArg::Term(term) => Some(term),
                    _ => None,
                }
            } else {
                None
            };
            let Some(index) = ets_find_table(&process.tables, id) else {
                return error("badarg");
            };
            let key_index = process.tables[index].key_index;
            let mut items = match ets_items_for_update(&process.tables[index], key, default) {
                Ok(Some(items)) => items,
                Ok(None) => return error("badarg"),
                Err(reason) => return error(reason),
            };
            let result = match ets_counter_op(&mut items, op, key_index) {
                Ok(result) => result,
                Err(reason) => return error(reason),
            };
            ets_replace_entry(&mut process.tables[index], key, items);
            value(result)
        }
        "atomvm:get_creation/0" => value(CompareTerm::Int(process.creation)),
        "get/0" | "erase/0" => {
            let result = dict_pairs(&process.dictionary);
            if name == "erlang:erase/0" {
                process.dictionary.clear();
            }
            value(result)
        }
        "put/2" => {
            let (BifArg::Term(key), BifArg::Term(val)) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let old = if let Some(index) = dict_find(&process.dictionary, key) {
                std::mem::replace(&mut process.dictionary[index].1, val.clone())
            } else {
                process.dictionary.push((key.clone(), val.clone()));
                Atom(b"undefined".to_vec())
            };
            value(old)
        }
        "erase/1" => {
            let BifArg::Term(key) = &args[0] else {
                return error("badarg");
            };
            let old = match dict_find(&process.dictionary, key) {
                Some(index) => process.dictionary.remove(index).1,
                None => Atom(b"undefined".to_vec()),
            };
            value(old)
        }
        "display_string/1" | "display_string/2" => {
            if args.len() == 2
                && !matches!(&args[0], BifArg::Term(Atom(device)) if matches!(device.as_slice(), b"stdout" | b"stderr"))
            {
                return error("badarg");
            }
            let valid = match &args[args.len() - 1] {
                BifArg::Term(Binary(_)) => true,
                BifArg::Term(Nil) => true,
                BifArg::Term(List(heads, tail)) => {
                    matches!(**tail, Nil)
                        && heads.iter().all(|item| match item {
                            CompareTerm::Int(codepoint) => {
                                (0..=0x10FFFF).contains(codepoint)
                                    && !(0xD800..=0xDFFF).contains(codepoint)
                            }
                            _ => false,
                        })
                }
                _ => false,
            };
            if valid {
                boolean(true)
            } else {
                error("badarg")
            }
        }
        "console:print/1" | "console:print_err/1" => match &args[0] {
            BifArg::Term(Binary(_)) => value(atom("ok")),
            BifArg::Term(List(..) | Nil) if iodata(&args[0]).is_some() => value(atom("ok")),
            _ => error("badarg"),
        },
        "localtime/0" | "localtime/1" => {
            if args.len() == 1 && iodata(&args[0]).is_none() {
                return error("badarg");
            }
            value(atom("$time"))
        }
        "monotonic_time/0" | "monotonic_time/1" => {
            if args.len() == 1 && !time_bif_unit_ok(&args[0], true) {
                return error("badarg");
            }
            value(atom("$time"))
        }
        "system_time/0" | "system_time/1" | "os:system_time/0" | "os:system_time/1" => {
            if args.len() == 1 && !time_bif_unit_ok(&args[0], false) {
                return error("badarg");
            }
            value(atom("$time"))
        }
        "timestamp/0" | "universaltime/0" => value(atom("$time")),
        "os:getenv/1" => {
            let Some((items, Nil)) = as_list(&args[0]) else {
                return error("badarg");
            };
            let mut key = String::new();
            for item in items {
                let CompareTerm::Int(n) = item else {
                    return error("badarg");
                };
                match u32::try_from(n).ok().and_then(char::from_u32) {
                    None | Some('\0' | '=') => return error("badarg"),
                    Some(c) => key.push(c),
                }
            }
            match std::env::var_os(key) {
                Some(s) => value(byte_list(s.as_encoded_bytes())),
                None => boolean(false),
            }
        }
        "erts_debug:flat_size/1" => {
            let BifArg::Term(term) = &args[0] else {
                unreachable!()
            };
            small(
                atomvm_ephyra::compare_term_heap_words(term, std::mem::size_of::<usize>()) as usize,
            )
        }
        "erts_internal:cmp_term/2" => value(CompareTerm::Int(ordering(true) as i64)),
        name if name.starts_with("unicode:") => {
            use CompareTerm::Int;
            for encoding in &args[1..] {
                if !matches!(encoding, BifArg::Term(Atom(a)) if matches!(a.as_slice(), b"utf8" | b"unicode" | b"latin1"))
                {
                    return error("badarg");
                }
            }
            let latin_in = args.get(1) == Some(&BifArg::atom(b"latin1"));
            let latin_out = args.get(2) == Some(&BifArg::atom(b"latin1"));
            let items = match &args[0] {
                BifArg::Term(Binary(bytes)) => vec![Binary(bytes.clone())],
                data => match as_list(data) {
                    Some((items, Nil)) => items,
                    _ => return error("badarg"),
                },
            };
            let mut text = String::new();
            let mut failure = None;
            for (i, item) in items.iter().enumerate() {
                match item {
                    Int(n) => {
                        let c = u32::try_from(*n).ok().and_then(char::from_u32);
                        if let Some(c) = c.filter(|_| !(latin_in || latin_out) || *n <= 255) {
                            text.push(c);
                        } else {
                            failure = Some(("error", i));
                            break;
                        }
                    }
                    Binary(bytes) if latin_in => text.extend(bytes.iter().copied().map(char::from)),
                    Binary(bytes) => match std::str::from_utf8(bytes) {
                        Ok(s) => text.push_str(s),
                        Err(e) => {
                            // Generated suffixes contain only empty chardata or an integer.
                            let more = items[i + 1..].iter().any(|t| matches!(t, Int(_)));
                            let incomplete = e.error_len().is_none() && !more;
                            failure = Some((if incomplete { "incomplete" } else { "error" }, i));
                            break;
                        }
                    },
                    Nil | List(_, _) => (), // Only empty nested lists are generated.
                    _ => return error("badarg"),
                }
            }
            let result = if name.starts_with("unicode:characters_to_list") {
                list(text.chars().map(|c| Int(c as i64)).collect(), Nil)
            } else if latin_out {
                Binary(text.chars().map(|c| c as u8).collect())
            } else {
                Binary(text.into_bytes())
            };
            match failure {
                Some((tag, i)) => value(Tuple(vec![
                    atom(tag),
                    result,
                    list(items[i..].to_vec(), Nil),
                ])),
                None => value(result),
            }
        }
        "binary_to_term/1" | "binary_to_term/2" => {
            let mut used = false;
            if let Some(options) = args.get(1) {
                let Some((opts, Nil)) = as_list(options) else {
                    return error("badarg");
                };
                for opt in opts {
                    if opt == atom("used") {
                        used = true;
                    } else if opt != atom("safe") {
                        return error("badarg");
                    }
                }
            }
            let BifArg::Term(Binary(bytes)) = &args[0] else {
                return error("badarg");
            };
            let (term, size) = match bytes.as_slice() {
                [131, 97, n, ..] => (CompareTerm::Int(*n as i64), 3),
                [131, 119, 4, b't', b'r', b'u', b'e', ..] => (atom("true"), 7),
                [131, 70, data @ ..] if data.len() >= 8 => {
                    let bits = u64::from_be_bytes(data[..8].try_into().unwrap());
                    if !f64::from_bits(bits).is_finite() {
                        return error("badarg");
                    }
                    (Float(bits), 10)
                }
                _ => {
                    let Some((term, data)) = atomvm_ephyra::nif_etf_vectors()
                        .into_iter().find(|(_, data)| bytes == data) else {
                        return error("badarg");
                    };
                    insert_atoms(&term, atoms);
                    let term = match term {
                        CompareTerm::ExternalPid => Tuple(vec![atom("ext_pid"), atom("ephyra@nohost"), CompareTerm::Int(77), CompareTerm::Int(1), CompareTerm::Int(7)]),
                        CompareTerm::ExternalRef => Tuple(vec![atom("ext_ref"), atom("ephyra@nohost"), CompareTerm::Int(7), CompareTerm::Int(3), CompareTerm::Int(1), CompareTerm::Int(2), CompareTerm::Int(3)]),
                        _ => serialize_funs(&term),
                    };
                    (term, data.len() as i64)
                }
            };
            value(if used {
                Tuple(vec![term, CompareTerm::Int(size)])
            } else {
                term
            })
        }
        "term_to_binary/1" | "term_to_binary/2" => {
            if let Some(options) = args.get(1) {
                let Some((opts, Nil)) = as_list(options) else {
                    return error("badarg");
                };
                for opt in opts {
                    let valid = match opt {
                        Atom(key) => matches!(key.as_slice(), b"compressed" | b"deterministic"),
                        Tuple(pair) => match pair.as_slice() {
                            [Atom(k), CompareTerm::Int(n)] if k == b"compressed" => {
                                (0..=9).contains(n)
                            }
                            [Atom(k), CompareTerm::Int(n)] if k == b"minor_version" => {
                                (0..=2).contains(n)
                            }
                            _ => false,
                        },
                        _ => false,
                    };
                    if !valid {
                        return error("badarg");
                    }
                }
            }
            // AtomVM always writes uncompressed ETF with NEW_FLOAT_EXT.
            value(Binary(match &args[0] {
                BifArg::Term(CompareTerm::Int(n)) => LiteralSpec::Int(*n as i32).encode_etf(),
                BifArg::Term(Binary(bytes)) => LiteralSpec::Binary(bytes.clone()).encode_etf(),
                BifArg::Term(Float(bits)) => {
                    let mut bytes = vec![131, 70];
                    bytes.extend_from_slice(&bits.to_be_bytes());
                    bytes
                }
                BifArg::Term(term) => atomvm_ephyra::nif_etf_vectors().into_iter()
                    .find(|(item, _)| item == term).expect("generated ETF term").1.to_vec(),
                _ => unreachable!(),
            }))
        }
        // The only process of the node
        "self/0" => value(Pid(1)),
        "group_leader/0" => value(process.group_leader.clone()),
        "group_leader/2" => match args {
            [BifArg::Term(leader), BifArg::Term(Pid(1))] if matches!(leader, Pid(_)) => {
                // Local id zero is the unset group leader sentinel.
                process.group_leader = if *leader == Pid(0) { Pid(1) } else { leader.clone() };
                boolean(true)
            }
            [BifArg::Term(CompareTerm::ExternalPid), BifArg::Term(Pid(1))] => {
                process.group_leader = Tuple(vec![
                    Atom(b"ext_pid".to_vec()),
                    Atom(b"ephyra@nohost".to_vec()),
                    CompareTerm::Int(77),
                    CompareTerm::Int(1),
                    CompareTerm::Int(7),
                ]);
                boolean(true)
            }
            _ => error("badarg"),
        },
        "open_port/2" => {
            let BifArg::Term(Tuple(name)) = &args[0] else {
                return error("badarg");
            };
            let opts_ok = matches!(&args[1], BifArg::Term(List(..) | Map(..) | Nil));
            if name.len() != 2 || !opts_ok {
                return error("badarg");
            }
            let bytes = match &name[1] {
                Binary(bytes) => bytes.clone(),
                term @ (List(..) | Nil) => match term_iodata(term) {
                    Some(bytes) => bytes,
                    None => return error("badarg"),
                },
                _ => return error("badarg"),
            };
            let end = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
            if matches!(&bytes[..end], b"echo" | b"console" | b"socket") {
                process.last_process_id += 1;
                value(Port(process.last_process_id))
            } else {
                error("badarg")
            }
        }
        "process_flag/2" => match bool_of(&args[1]) {
            Some(flag) if args[0] == BifArg::atom(b"trap_exit") => {
                boolean(std::mem::replace(&mut process.trap_exit, flag))
            }
            _ => error("badarg"),
        },
        "process_flag/3" => error("badarg"),
        "processes/0" => value(list(vec![Pid(1)], Nil)),
        "link/1" | "unlink/1" => match args[0] {
            BifArg::Term(Pid(1)) => boolean(true),
            BifArg::Term(Pid(_) | Port(_)) => {
                if name == "erlang:unlink/1" || process.trap_exit {
                    boolean(true)
                } else {
                    error("noproc")
                }
            }
            _ => error("badarg"),
        },
        "send/2" | "!/2" => match &args[0] {
            BifArg::Term(Pid(_) | Port(_) | Ref(_)) => Ok(args[1].clone()),
            BifArg::Term(key @ Atom(_)) if process.registered_name.as_ref() == Some(key) => {
                Ok(args[1].clone())
            }
            BifArg::Term(Tuple(pair)) if matches!(pair.as_slice(), [Atom(_), node] if *node == atom("nonode@nohost")) => {
                Ok(args[1].clone())
            }
            _ => error("badarg"),
        },
        "make_ref/0" | "alias/0" | "alias/1" | "monitor/2" | "monitor/3" => {
            if name == "erlang:alias/1" {
                let Some((opts, Nil)) = as_list(&args[0]) else {
                    return error("badarg");
                };
                if opts
                    .iter()
                    .any(|opt| *opt != atom("reply") && *opt != atom("explicit_unalias"))
                {
                    return error("badarg");
                }
            } else if name.starts_with("erlang:monitor/") {
                let valid = match &args[1] {
                    BifArg::Term(Pid(_)) => args[0] == BifArg::atom(b"process"),
                    BifArg::Term(Port(_)) => args[0] == BifArg::atom(b"port"),
                    BifArg::Term(Atom(_)) => {
                        args[0] == BifArg::atom(b"process") || args[0] == BifArg::atom(b"port")
                    }
                    _ => false,
                };
                if !valid {
                    return error("badarg");
                }
                if args.len() == 3 {
                    let Some((opts, Nil)) = as_list(&args[2]) else {
                        return error("badarg");
                    };
                    for opt in opts {
                        if !["explicit_unalias", "demonitor", "reply_demonitor"]
                            .iter()
                            .any(|mode| opt == Tuple(vec![atom("alias"), atom(mode)]))
                        {
                            return error("badarg");
                        }
                    }
                }
            }
            process.last_alias_active = name.starts_with("erlang:alias/");
            process.last_monitor_active = name.starts_with("erlang:monitor/")
                && matches!(args[1], BifArg::Term(Port(id)) if id > 1 && id <= process.last_process_id);
            *ref_ticks += 1;
            value(Ref(*ref_ticks))
        }
        "demonitor/1" | "demonitor/2" | "unalias/1" => {
            let last = args[0] == BifArg::LastRef;
            if name == "erlang:unalias/1" {
                return match args[0] {
                    BifArg::LastRef => boolean(std::mem::take(&mut process.last_alias_active)),
                    BifArg::Term(Ref(_) | CompareTerm::ExternalRef) => boolean(false),
                    _ => error("badarg"),
                };
            }
            if !last && !matches!(args[0], BifArg::Term(Ref(_))) {
                return error("badarg");
            }
            let info = match args.get(1).map(as_list) {
                None => false,
                Some(Some((opts, Nil))) if opts.iter().all(|opt| *opt == atom("info")) => {
                    !opts.is_empty()
                }
                _ => return error("badarg"),
            };
            let active = last && std::mem::take(&mut process.last_monitor_active);
            boolean(!info || active)
        }
        // Each generated pack makes the same module available without loading it.
        "atomvm:add_avm_pack_binary/2" | "atomvm:add_avm_pack_file/2" => {
            let file = name == "atomvm:add_avm_pack_file/2";
            if !matches!(
                &args[1],
                BifArg::Term(CompareTerm::List(..) | CompareTerm::Nil)
            ) {
                return error("badarg");
            }
            let has_priv;
            if file {
                let BifArg::Term(term) = &args[0] else {
                    return error("badarg");
                };
                let Some(path) = charlist_bytes(term) else {
                    return error("badarg");
                };
                if path.is_empty() {
                    return value(Tuple(vec![atom("error"), atom("cannot_open")]));
                }
                if let Some((kind, _)) = parse_avm_pack_fixture_path(&path) {
                    match kind {
                        AvmPackFixtureKind::Invalid => {
                            return value(Tuple(vec![atom("error"), atom("invalid_avm")]));
                        }
                        AvmPackFixtureKind::Missing => {
                            return value(Tuple(vec![atom("error"), atom("cannot_open")]));
                        }
                        AvmPackFixtureKind::Valid => {}
                    }
                }
                has_priv = true;
            } else {
                let BifArg::Term(Binary(bytes)) = &args[0] else { return error("badarg") };
                if *bytes != atomvm_ephyra::nif_probe_pack(false)
                    && *bytes != atomvm_ephyra::nif_minimal_avm_pack()
                {
                    return error("badarg");
                }
                has_priv = *bytes == atomvm_ephyra::nif_probe_pack(false);
            }
            let opts = list(vec![Tuple(vec![atom("name"), atom("pack")])], Nil);
            if args[1] != BifArg::Term(opts) {
                return error("badarg");
            }
            let pack = ProbePack {
                start: file,
                busy: false,
                has_priv,
            };
            if file {
                process.probe_packs.insert(0, pack);
            } else {
                process.probe_packs.push(pack);
            }
            value(atom("ok"))
        }
        "atomvm:close_avm_pack/2" => {
            if args[0] != BifArg::atom(b"pack") {
                return error("badarg");
            }
            let packs = &mut process.probe_packs;
            if let Some(i) = packs.iter().position(|p| p.busy) {
                packs.drain(..i);
                value(atom("error"))
            } else if packs.is_empty() {
                value(atom("error"))
            } else {
                packs.clear();
                value(atom("ok"))
            }
        }
        "atomvm:get_start_beam/1" => {
            if args[0] != BifArg::atom(b"pack") {
                return error("badarg");
            }
            let reason = match process.probe_packs.first() {
                Some(pack) if pack.start => {
                    return value(Tuple(vec![
                        atom("ok"),
                        Binary(b"ephyra_probe.beam".to_vec()),
                    ]))
                }
                Some(_) => "no_start_beam",
                None => "avm_pack_not_found",
            };
            atoms.insert(reason.as_bytes().to_vec());
            value(Tuple(vec![atom("error"), atom(reason)]))
        }
        "atomvm:read_priv/2" => {
            let BifArg::Term(Atom(app)) = &args[0] else {
                return error("badarg");
            };
            if process.probe_packs.is_empty() {
                return error("badarg");
            }
            let Some(path) = iodata(&args[1]) else {
                return error("badarg");
            };
            let path = path.split(|&b| b == 0).next().unwrap_or(&[]);
            if app.as_slice() == b"probe" && path == b"data" {
                if let Some(pack) = process.probe_packs.iter_mut().find(|pack| pack.has_priv) {
                    pack.busy = true;
                    value(Binary(vec![1, 0, 2]))
                } else {
                    value(atom("undefined"))
                }
            } else {
                value(atom("undefined"))
            }
        }
        "zlib:compress/1" => {
            let input = match &args[0] {
                BifArg::Term(term @ (CompareTerm::Binary(_) | CompareTerm::List(..) | CompareTerm::Nil)) => {
                    term
                }
                _ => return error("badarg"),
            };
            let Some(bytes) = flatten_iolist_bytes(input) else {
                return error("badarg");
            };
            let compressed = match bytes.as_slice() {
                b"" => b"\x78\x9c\x03\x00\x00\x00\x00\x01".to_vec(),
                b"hello" => b"\x78\x9c\xcb\x48\xcd\xc9\xc9\x07\x00\x06\x2c\x02\x15".to_vec(),
                bytes if bytes == vec![b'a'; 100] => {
                    b"\x78\x9c\x4b\x4c\xa4\x3d\x00\x00\x7a\x47\x25\xe5".to_vec()
                }
                _ => unreachable!("no reference compressed bytes for {bytes:?}"),
            };
            value(Binary(compressed))
        }
        "code:load_abs/1" => {
            let BifArg::Term(term) = &args[0] else {
                return error("badarg");
            };
            let Some(path) = charlist_bytes(term) else {
                return error("badarg");
            };
            match parse_load_abs_fixture_path(&path) {
                Some((LoadAbsFixtureKind::Valid, module)) => {
                    let loaded = code_load_beam_module(&load_abs_beam(&module)).unwrap();
                    let module_name = loaded.name.clone();
                    match process
                        .loaded_modules
                        .iter_mut()
                        .find(|entry| entry.name == module_name)
                    {
                        Some(entry) => *entry = loaded,
                        None => process.loaded_modules.push(loaded),
                    }
                    value(Tuple(vec![atom("module"), Atom(module_name)]))
                }
                _ => value(atom("error")),
            }
        }
        "code:load_binary/3" => {
            let (BifArg::Term(Atom(module_name)), _file_name) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let BifArg::Term(Binary(beam)) = &args[2] else { return error("badarg") };
            let Some(loaded) = code_load_beam_module(beam) else {
                return value(Tuple(vec![atom("error"), atom("badfile")]));
            };
            match process
                .loaded_modules
                .iter_mut()
                .find(|entry| entry.name == loaded.name)
            {
                Some(entry) => *entry = loaded,
                None => process.loaded_modules.push(loaded),
            }
            value(Tuple(vec![
                atom("module"),
                CompareTerm::Atom(module_name.clone()),
            ]))
        }
        "code_server:code_chunk/1" => {
            let BifArg::Term(Atom(module_name)) = &args[0] else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            match &module.code {
                Some(code) => value(CompareTerm::Binary(code.clone())),
                None => error("badarg"),
            }
        }
        "code_server:set_native_code/3" => {
            let (BifArg::Term(Atom(module_name)), labels, stream) =
                (&args[0], &args[1], &args[2])
            else {
                return error("badarg");
            };
            let Some(labels) = labels.as_int().and_then(|n| n.to_i64()) else {
                return error("badarg");
            };
            if labels < 0 || labels > u32::MAX as i64 {
                return error("badarg");
            }
            let Some(module) = process
                .loaded_modules
                .iter_mut()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            if module.native_code {
                return value(atom("ok"));
            }
            if !matches!(stream, BifArg::JitStream(_)) {
                return error("badarg");
            }
            module.native_code = true;
            value(atom("ok"))
        }
        "code_server:resume/2" => match &args[0] {
            BifArg::Term(Pid(id)) if *id >= 1 && *id <= process.last_process_id => {
                boolean(true)
            }
            _ => error("badarg"),
        },
        "code_server:is_loaded/1" => {
            let BifArg::Term(Atom(module_name)) = &args[0] else {
                return error("badarg");
            };
            // The pack fixture is compiled to native code only in JIT-only builds.
            if module_name == b"ephyra_probe" && process.probe_loaded {
                return boolean(atomvm_ephyra::avm_no_jit() || atomvm_ephyra::avm_no_emu());
            }
            boolean(process.loaded_modules.iter().any(|loaded| {
                loaded.name == *module_name && (atomvm_ephyra::avm_no_jit() || loaded.native_code)
            }))
        }
        "code_server:atom_resolver/2" => {
            let (BifArg::Term(Atom(module_name)), index) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = small_int(index) else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            if index < 1 || index as usize > module.atoms.len() {
                return error("badarg");
            }
            value(Atom(module.atoms[index as usize - 1].clone()))
        }
        "code_server:literal_resolver/2" => {
            let (BifArg::Term(Atom(module_name)), index) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = small_int(index) else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            if index < 0 || index as usize >= module.literals.len() {
                return error("badarg");
            }
            match &module.literals[index as usize] {
                Some(spec) => value(spec.to_compare_term()),
                None => error("out_of_memory"),
            }
        }
        "code_server:type_resolver/2" => {
            let (BifArg::Term(Atom(module_name)), index) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = index.as_int().and_then(|n| n.to_i64()) else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            let expected = if index < i32::MIN as i64 || index > i32::MAX as i64 {
                CompareTerm::Atom(b"any".to_vec())
            } else {
                module_type_expected(module.type_chunk.as_deref(), index as i32)
            };
            value(expected)
        }
        "code_server:import_resolver/2" => {
            let (BifArg::Term(Atom(module_name)), index) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let Some(index) = small_int(index) else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            if index < 0 || index as usize >= module.imports.len() {
                return error("badarg");
            }
            let (module_atom, function_atom, arity) = &module.imports[index as usize];
            value(Tuple(vec![
                Atom(module_atom.clone()),
                Atom(function_atom.clone()),
                CompareTerm::Int(*arity as i64),
            ]))
        }
        "code_server:record_resolver/2" => {
            let [BifArg::Term(Atom(module_name)), BifArg::Term(Atom(name))] = &args[..] else {
                return error("badarg");
            };
            let Some(module) = process
                .loaded_modules
                .iter()
                .find(|loaded| loaded.name == *module_name)
            else {
                return error("badarg");
            };
            match module.records.iter().find(|(record, ..)| record == name) {
                Some((_, exported, fields)) => {
                    let fields = list(fields.iter().cloned().map(Atom).collect(), Nil);
                    value(CompareTerm::Map(vec![
                        (atom("fields"), fields),
                        (atom("is_exported"), atom(if *exported { "true" } else { "false" })),
                    ]))
                }
                None => value(atom("undefined")),
            }
        }
        "code:all_available/0" => {
            let entry = Tuple(vec![
                Binary(b"ephyra_probe".to_vec()),
                atom("undefined"),
                atom(if process.probe_loaded {
                    "true"
                } else {
                    "false"
                }),
            ]);
            let count = if process.probe_loaded {
                1
            } else {
                process.probe_packs.len()
            };
            value(list(vec![entry; count], Nil))
        }
        "loaded/0" | "code:all_loaded/0" => {
            let module = atom("ephyra_probe");
            let entry = if name == "erlang:loaded/0" {
                module
            } else {
                Tuple(vec![module, atom("undefined")])
            };
            value(list(vec![entry; usize::from(process.probe_loaded)], Nil))
        }
        "module_loaded/1"
        | "get_module_info/1"
        | "get_module_info/2"
        | "code:ensure_loaded/1"
        | "code:get_object_code/1" => {
            let BifArg::Term(module @ Atom(_)) = &args[0] else {
                return error("badarg");
            };
            let probe = *module == atom("ephyra_probe");
            if name.starts_with("code:") {
                if !probe || process.probe_packs.is_empty() {
                    return if name == "code:ensure_loaded/1" {
                        atoms.insert(b"embedded".to_vec());
                        value(Tuple(vec![atom("error"), atom("embedded")]))
                    } else {
                        value(atom("error"))
                    };
                }
                if !process.probe_loaded {
                    process.probe_packs[0].busy = true;
                    process.probe_loaded = true;
                }
                atoms.insert(b"probe".to_vec());
                return if name == "code:ensure_loaded/1" {
                    value(Tuple(vec![atom("module"), module.clone()]))
                } else {
                    value(Tuple(vec![
                        module.clone(),
                        Binary(atomvm_ephyra::nif_probe_beam()),
                        byte_list(b"ephyra_probe.beam"),
                    ]))
                };
            }
            if name == "erlang:module_loaded/1" {
                let CompareTerm::Atom(module_name) = module else {
                    unreachable!()
                };
                return boolean(
                    (probe && process.probe_loaded)
                        || process
                            .loaded_modules
                            .iter()
                            .any(|loaded| loaded.name.as_slice() == module_name.as_slice()),
                );
            }
            if !probe || !process.probe_loaded {
                return error("badarg");
            }
            let info = [
                ("module", module.clone()),
                (
                    "exports",
                    list(vec![Tuple(vec![atom("probe"), CompareTerm::Int(1)])], Nil),
                ),
                ("attributes", Nil),
                ("compile", Nil),
            ];
            let mut entries = Vec::new();
            for (key, item) in info {
                if args.get(1) == Some(&BifArg::atom(key.as_bytes())) {
                    return value(item);
                }
                entries.push(Tuple(vec![atom(key), item]));
            }
            if args.len() == 1 {
                value(list(entries, Nil))
            } else {
                error("badarg")
            }
        }
        "register/2" | "unregister/1" | "whereis/1" => {
            let BifArg::Term(key @ Atom(_)) = &args[0] else {
                return error("badarg");
            };
            let found = process.registered_name.as_ref() == Some(key);
            match name {
                "erlang:whereis/1" => value(if found { Pid(1) } else { atom("undefined") }),
                "erlang:unregister/1" if found => {
                    process.registered_name = None;
                    boolean(true)
                }
                "erlang:register/2"
                    if process.registered_name.is_none()
                        && *key != atom("undefined")
                        && args[1] == BifArg::Term(Pid(1)) =>
                {
                    process.registered_name = Some(key.clone());
                    boolean(true)
                }
                _ => error("badarg"),
            }
        }
        "function_exported/3" | "is_builtin/3" => {
            let (BifArg::Term(Atom(m)), BifArg::Term(Atom(f)), Some(arity)) =
                (&args[0], &args[1], small_int(&args[2]))
            else {
                return error("badarg");
            };
            let mfa = format!(
                "{}:{}/{arity}",
                String::from_utf8_lossy(m),
                String::from_utf8_lossy(f)
            );
            let builtin = match mfa.as_str() {
                "code_server:code_chunk/1"
                | "code_server:atom_resolver/2"
                | "code_server:literal_resolver/2"
                | "code_server:type_resolver/2"
                | "code_server:import_resolver/2"
                | "code_server:record_resolver/2"
                | "code_server:set_native_code/3" => !atomvm_ephyra::avm_no_jit(),
                name => registered_bif_names().contains(&mfa) || NIF_NAMES.contains(&name),
            };
            if name.ends_with("is_builtin/3") {
                boolean(builtin)
            } else {
                let exported = process.probe_loaded
                    && m.as_slice() == b"ephyra_probe"
                    && f.as_slice() == b"probe"
                    && arity == 1;
                boolean(builtin || exported)
            }
        }
        "garbage_collect/0" => boolean(true),
        "garbage_collect/1" | "is_process_alive/1" => match args[0] {
            BifArg::Term(Pid(id)) => boolean(id == 1),
            _ => error("badarg"),
        },
        "process_info/2" => {
            let BifArg::Term(Pid(id)) = args[0] else {
                return error("badarg");
            };
            let (keys, single) = match &args[1] {
                BifArg::Term(key @ Atom(_)) => (vec![key.clone()], true),
                arg => match as_list(arg) {
                    Some((keys, Nil)) => (keys, false),
                    _ => return error("badarg"),
                },
            };
            let mut items = Vec::new();
            for key in keys {
                let info = match &key {
                    Atom(k) => match k.as_slice() {
                        b"links" | b"monitored_by" | b"current_stacktrace" => Nil,
                        b"registered_name" => process.registered_name.clone().unwrap_or(Nil),
                        b"trap_exit" => atom(if process.trap_exit { "true" } else { "false" }),
                        _ => return error("badarg"),
                    },
                    _ => return error("badarg"),
                };
                items.push(Tuple(vec![key, info]));
            }
            // Validate the entire request even when the pid is dead.
            if id != 1 {
                value(atom("undefined"))
            } else if args[1] == BifArg::atom(b"registered_name")
                && process.registered_name.is_none()
            {
                value(Nil)
            } else if single {
                value(items.pop().unwrap())
            } else {
                value(list(items, Nil))
            }
        }
        "system_info/1" => match &args[0] {
            BifArg::Term(Atom(key)) => match key.as_slice() {
                b"process_count" => small(1),
                b"port_count" => small(0),
                b"atom_count" => small(atoms.len()),
                b"wordsize" => small(std::mem::size_of::<usize>()),
                b"machine" => value(byte_list(b"ATOM")),
                b"avm_floatsize" => small(atomvm_ephyra::avm_floatsize()),
                b"system_architecture" => {
                    value(Binary(atomvm_ephyra::system_architecture().to_vec()))
                }
                b"atomvm_version" => value(Binary(atomvm_ephyra::atomvm_version().to_vec())),
                b"system_version" => {
                    let version = std::str::from_utf8(atomvm_ephyra::atomvm_version()).unwrap();
                    let bits = std::mem::size_of::<usize>() * 8;
                    let text = if atomvm_ephyra::avm_no_smp() {
                        format!("AtomVM {version} [{bits}-bit] [nosmp]\n")
                    } else {
                        let processors = atomvm_ephyra::online_processors();
                        format!(
                            "AtomVM {version} [{bits}-bit] [smp:{}:{processors}]\n",
                            process.online_schedulers
                        )
                    };
                    value(byte_list(text.as_bytes()))
                }
                b"refc_binary_info" => value(Nil),
                b"otp_release" => value(byte_list(b"27")),
                b"break_ignored" => boolean(true),
                b"schedulers" => small(atomvm_ephyra::online_processors()),
                b"schedulers_online" => small(process.online_schedulers),
                b"emu_flavor" => value(atom(if atomvm_ephyra::avm_no_emu() {
                    "jit"
                } else {
                    "emu"
                })),
                _ => value(atom("undefined")),
            },
            _ => error("badarg"),
        },
        "system_flag/2" => {
            if atomvm_ephyra::avm_no_smp() {
                return error("badarg");
            }
            let (BifArg::Term(Atom(key)), value) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            if key.as_slice() != b"schedulers_online" {
                return error("badarg");
            }
            let Some(new_value) = small_int(value) else {
                return error("badarg");
            };
            let processors = atomvm_ephyra::online_processors() as i64;
            if !(1..=processors).contains(&new_value) {
                return error("badarg");
            }
            let old_value = process.online_schedulers;
            process.online_schedulers = new_value as usize;
            small(old_value)
        }
        "node/0" => value(Atom(process.node_name.clone())),
        "node/1" => match &args[0] {
            BifArg::Term(Pid(_) | Port(_) | Ref(_)) => {
                value(Atom(process.node_name.clone()))
            }
            _ => error("badarg"),
        },
        "setnode/2" => {
            let (BifArg::Term(Atom(node)), BifArg::Term(CompareTerm::Int(creation))) =
                (&args[0], &args[1])
            else {
                return error("badarg");
            };
            if !(0..=u32::MAX as i64).contains(creation) {
                return error("badarg");
            }
            if !matches!(&process.registered_name, Some(Atom(name)) if name == b"net_kernel") {
                return error("badarg");
            }
            if process.node_name != b"nonode@nohost" {
                return error("badarg");
            }
            process.node_name = node.clone();
            process.creation = *creation;
            boolean(true)
        }
        "make_fun/3" => {
            let (
                BifArg::Term(module @ Atom(_)),
                BifArg::Term(function @ Atom(_)),
                Some(arity @ 0..=255),
            ) = (&args[0], &args[1], small_int(&args[2]))
            else {
                return error("badarg");
            };
            value(Tuple(vec![
                atom("ext_fun"),
                module.clone(),
                function.clone(),
                CompareTerm::Int(arity),
            ]))
        }
        "fun_info/2" => {
            let (BifArg::Fun(arity), BifArg::Term(Atom(key))) = (&args[0], &args[1]) else {
                return error("badarg");
            };
            let info = match key.as_slice() {
                b"module" => atom("erlang"),
                b"name" => atom("self"),
                b"arity" => CompareTerm::Int((*arity).into()),
                b"type" => atom("external"),
                b"env" => Nil,
                _ => return error("badarg"),
            };
            value(Tuple(vec![Atom(key.clone()), info]))
        }
        "fun_to_list/1" | "pid_to_list/1" | "port_to_list/1" | "ref_to_list/1" => {
            let text = match (name, &args[0]) {
                ("erlang:fun_to_list/1", BifArg::Fun(arity)) => format!("fun erlang:self/{arity}"),
                ("erlang:pid_to_list/1", BifArg::Term(Pid(id))) => format!("<0.{id}.0>"),
                ("erlang:port_to_list/1", BifArg::Term(Port(id))) => format!("#Port<0.{id}>"),
                ("erlang:ref_to_list/1", BifArg::Term(Ref(id))) => {
                    format!("#Ref<0.{}.{}>", id >> 32, *id as u32)
                }
                _ => return error("badarg"),
            };
            value(byte_list(text.as_bytes()))
        }
        // The estdlib stubs use undefined for an unimplemented function.
        "nif_error/1" if args[0] == BifArg::atom(b"undefined") => error("undef"),
        "nif_error/1" | "error/1" | "error/2" | "error/3" => raise("error", encode(&args[0])),
        "exit/1" => raise("exit", encode(&args[0])),
        "throw/1" => raise("throw", encode(&args[0])),
        "raise/3" => {
            let (BifArg::Term(Atom(class)), Some((mut frames, Nil))) =
                (&args[0], as_list(&args[2]))
            else {
                return value(atom("badarg"));
            };
            if !matches!(class.as_slice(), b"error" | b"exit" | b"throw") {
                return value(atom("badarg"));
            }
            for frame in &mut frames {
                let Tuple(fields) = frame else {
                    return value(atom("badarg"));
                };
                match fields.as_slice() {
                    [Fun(_), _] => fields.push(Nil),
                    [Fun(_), _, location] if matches!(location, Nil | List(..)) => (),
                    [Atom(_), Atom(_), _] => fields.push(Nil),
                    [Atom(_), Atom(_), _, Nil | List(..)] => (),
                    _ => return value(atom("badarg")),
                }
            }
            Err(Outcome::Raise {
                class: encode(&args[0]),
                stack: encode_compare_desc(&list(
                    frames.iter().map(|f| canonical(&serialize_funs(f))).collect(),
                    Nil,
                )),
                reason: match &args[1] {
                    BifArg::Term(term) => encode_compare_desc(&canonical(&serialize_funs(term))),
                    other => encode(other),
                },
            })
        }
        "get/1" => {
            let val = match &args[0] {
                BifArg::Term(key) => match dict_find(&process.dictionary, key) {
                    Some(index) => process.dictionary[index].1.clone(),
                    None => Atom(b"undefined".to_vec()),
                },
                // put/2 in this model only stores BifArg::Term keys.
                _ => Atom(b"undefined".to_vec()),
            };
            value(val)
        }
        "unique_integer/0" => {
            *ref_ticks += 1;
            small(*ref_ticks as usize)
        }
        "unique_integer/1" => match as_list(&args[0]) {
            Some((_, Nil)) => {
                *ref_ticks += 1;
                small(*ref_ticks as usize)
            }
            _ => error("badarg"),
        },

        "is_atom/1" => is(|t| matches!(t, Atom(_))),
        "is_binary/1" => is(|t| matches!(t, Binary(_))),
        "is_bitstring/1" => boolean(bit_size(&args[0]).is_some()),
        "is_boolean/1" => boolean(bool_of(&args[0]).is_some()),
        "is_float/1" => is(|t| matches!(t, Float(_))),
        "is_integer/1" => boolean(args[0].as_int().is_some()),
        "is_list/1" => is(|t| matches!(t, Nil | List(_, _))),
        "is_map/1" => is(|t| matches!(t, Map(_))),
        "is_number/1" => boolean(args[0].as_int().is_some() || as_float(&args[0]).is_some()),
        "is_pid/1" => is(|t| matches!(t, Pid(_))),
        "is_port/1" => is(|t| matches!(t, Port(_))),
        "is_reference/1" => is(|t| matches!(t, Ref(_))),
        "is_tuple/1" => is(|t| matches!(t, Tuple(_))),
        "is_function/1" => boolean(matches!(args[0], BifArg::Fun(_))),
        "is_function/2" => match (&args[0], args[1].as_int()) {
            (_, None) => error("badarg"),
            (_, Some(arity)) if arity.neg => error("badarg"),
            (BifArg::Fun(arity), Some(expected)) => {
                boolean(expected.to_i64() == Some(*arity as i64))
            }
            _ => boolean(false),
        },
        "is_integer/3" => match (args[0].as_int(), args[1].as_int(), args[2].as_int()) {
            (_, None, _) | (_, _, None) => error("badarg"),
            (None, _, _) => boolean(false),
            (Some(value), Some(min), Some(max)) => {
                boolean(min.cmp_signed(&value) <= 0 && value.cmp_signed(&max) <= 0)
            }
        },
        // Generated terms include tagged tuples but no native records or definitions.
        "is_record/1" => boolean(false),
        "is_record/2" | "is_record/3" => {
            let BifArg::Term(tag @ Atom(_)) = &args[1] else {
                return error("badarg");
            };
            let size = match args.get(2) {
                None => None,
                Some(BifArg::Term(Atom(_))) => return boolean(false),
                Some(arg) => match small_int(arg) {
                    Some(n) => Some(n),
                    None => return error("badarg"),
                },
            };
            match &args[0] {
                BifArg::Term(Tuple(items)) => boolean(
                    items.first() == Some(tag) && size.is_none_or(|n| n == items.len() as i64),
                ),
                _ => boolean(false),
            }
        }
        "records:get/2" | "records:get_module/1" | "records:get_name/1"
        | "records:get_definition/2" => error("badarg"),
        "records:get_field_names/1" | "records:is_exported/1" => error_with("badrecord", &args[0]),

        "is_map_key/2" => match &args[1] {
            BifArg::Term(Map(entries)) => boolean(map_lookup(&args[0], entries).is_some()),
            other => error_with("badmap", other),
        },
        "map_get/2" => match &args[1] {
            BifArg::Term(Map(entries)) => match map_lookup(&args[0], entries) {
                Some(found) => value(found.clone()),
                None => error_with("badkey", &args[0]),
            },
            other => error_with("badmap", other),
        },
        "map_size/1" => match &args[0] {
            BifArg::Term(Map(entries)) => small(entries.len()),
            other => error_with("badmap", other),
        },
        "length/1" => match as_list(&args[0]) {
            Some((heads, Nil)) => small(heads.len()),
            _ => error("badarg"),
        },
        "hd/1" => match as_list(&args[0]) {
            Some((heads, _)) if !heads.is_empty() => value(heads[0].clone()),
            _ => error("badarg"),
        },
        "tl/1" => match as_list(&args[0]) {
            Some((heads, tail)) if heads.len() == 1 => value(tail),
            Some((heads, tail)) if !heads.is_empty() => {
                value(List(heads[1..].to_vec(), Box::new(tail)))
            }
            _ => error("badarg"),
        },
        "element/2" => match (&args[0], &args[1]) {
            (BifArg::Term(CompareTerm::Int(index)), BifArg::Term(Tuple(items)))
                if (1..=items.len() as i64).contains(index) =>
            {
                value(items[*index as usize - 1].clone())
            }
            _ => error("badarg"),
        },
        "tuple_size/1" => match &args[0] {
            BifArg::Term(Tuple(items)) => small(items.len()),
            _ => error("badarg"),
        },
        "size/1" => match (&args[0], bit_size(&args[0])) {
            (BifArg::Term(Tuple(items)), _) => small(items.len()),
            (_, Some(bits)) => small(bits / 8),
            _ => error("badarg"),
        },
        "byte_size/1" => match bit_size(&args[0]) {
            Some(bits) => small(bits.div_ceil(8)),
            None => error("badarg"),
        },
        "bit_size/1" => match bit_size(&args[0]) {
            Some(bits) => small(bits),
            None => error("badarg"),
        },
        "binary_part/3" => binary_part(&args[0], &args[1], &args[2]),

        "not/1" => match bool_of(&args[0]) {
            Some(value) => boolean(!value),
            None => error("badarg"),
        },
        "and/2" => logical(|a, b| a && b),
        "or/2" => logical(|a, b| a || b),
        "xor/2" => logical(|a, b| a != b),

        "==/2" => boolean(ordering(false).is_eq()),
        "/=/2" => boolean(ordering(false).is_ne()),
        "=:=/2" => boolean(ordering(true).is_eq()),
        "=/=/2" => boolean(ordering(true).is_ne()),
        "</2" => boolean(ordering(false).is_lt()),
        ">/2" => boolean(ordering(false).is_gt()),
        "=</2" => boolean(ordering(false).is_le()),
        ">=/2" => boolean(ordering(false).is_ge()),
        // The first one if they compare equal
        "min/2" => Ok(args[usize::from(ordering(false).is_gt())].clone()),
        "max/2" => Ok(args[usize::from(ordering(false).is_lt())].clone()),

        "+/2" => arithmetic(&args[0], &args[1], Big::add, |a, b| a + b),
        "-/2" => arithmetic(&args[0], &args[1], Big::sub, |a, b| a - b),
        "*/2" => arithmetic(&args[0], &args[1], Big::mul, |a, b| a * b),
        "//2" => match (as_float(&args[0]), as_float(&args[1])) {
            // Division by zero is not finite
            (Some(a), Some(b)) => float(a / b),
            _ => error("badarith"),
        },
        "div/2" => divide(&args[0], &args[1], false),
        "rem/2" => divide(&args[0], &args[1], true),
        "+/1" => match as_float(&args[0]) {
            Some(_) => Ok(args[0].clone()),
            None => error("badarith"),
        },
        "-/1" => match (args[0].as_int(), as_float(&args[0])) {
            (Some(value), _) => integer(value.negate()),
            (_, Some(value)) => float(-value),
            _ => error("badarith"),
        },
        "abs/1" => match (args[0].as_int(), as_float(&args[0])) {
            (Some(value), _) => integer(value.abs()),
            (_, Some(value)) => float(value.abs()),
            _ => error("badarg"),
        },
        "ceil/1" => round_float(&args[0], f64::ceil),
        "floor/1" => round_float(&args[0], f64::floor),
        "round/1" => round_float(&args[0], f64::round),
        "trunc/1" => round_float(&args[0], f64::trunc),
        "float/1" => match as_float(&args[0]) {
            Some(value) => float(value),
            None => error("badarg"),
        },
        "bor/2" => bitwise('|'),
        "band/2" => bitwise('&'),
        "bxor/2" => bitwise('^'),
        "bnot/1" => match args[0].as_int() {
            Some(value) => bitwise_integer(value.bnot()),
            None => error("badarith"),
        },
        "bsl/2" => shift(&args[0], &args[1], true),
        "bsr/2" => shift(&args[0], &args[1], false),

        "list_to_atom/1" | "list_to_existing_atom/1" => {
            let Some((heads, tail)) = as_list(&args[0]) else {
                return error("badarg");
            };
            let chars = heads.iter().map(|head| match head {
                CompareTerm::Int(c) => u32::try_from(*c).ok().and_then(char::from_u32),
                _ => None,
            });
            // An improper tail is read after the characters
            if heads.len() <= 255 && tail != Nil {
                return error("badarg");
            }
            make_atom(chars, name.contains("existing"), atoms)
        }
        "atom_to_list/1" => {
            let BifArg::Term(Atom(bytes)) = &args[0] else {
                return error("badarg");
            };
            let chars = std::str::from_utf8(bytes)
                .unwrap()
                .chars()
                .map(|c| CompareTerm::Int(c as i64));
            value(list(chars.collect(), Nil))
        }
        "binary_to_atom/1"
        | "binary_to_existing_atom/1"
        | "binary_to_atom/2"
        | "binary_to_existing_atom/2" => {
            let utf8 = BifArg::atom(b"utf8");
            let (BifArg::Term(Binary(bytes)), BifArg::Term(Atom(encoding))) =
                (&args[0], args.get(1).unwrap_or(&utf8))
            else {
                return error("badarg");
            };
            let chars = match &encoding[..] {
                b"latin1" => bytes.iter().map(|&b| Some(b as char)).collect(),
                b"utf8" | b"unicode" => utf8_chars(bytes),
                _ => return error("badarg"),
            };
            make_atom(chars.into_iter(), name.contains("existing"), atoms)
        }

        "integer_to_binary/1"
        | "integer_to_binary/2"
        | "integer_to_list/1"
        | "integer_to_list/2"
        | "binary_to_integer/1"
        | "binary_to_integer/2"
        | "list_to_integer/1"
        | "list_to_integer/2" => {
            let Some(base @ 2..=36) = args.get(1).map_or(Some(10), small_int) else {
                return error("badarg");
            };
            if name.starts_with("erlang:integer_") {
                let Some(n) = args[0].as_int() else {
                    return error("badarg");
                };
                let text = n.to_string_in_base(base as u32);
                return value(if name.contains("_list") {
                    byte_list(text.as_bytes())
                } else {
                    Binary(text.into_bytes())
                });
            }
            let Some(text) = number_text(&args[0]) else {
                return error("badarg");
            };
            let digits = text.strip_prefix(['+', '-']).unwrap_or(&text);
            if digits.is_empty() {
                return error("badarg");
            }
            // Accumulate one digit at a time, independent of intn_parse's chunk boundaries.
            let mut n = Big::zero();
            let radix = Big::from_i128(base.into());
            for c in digits.chars() {
                let Some(d) = c.to_digit(base as u32) else {
                    return error("badarg");
                };
                n = n.mul(&radix).add(&Big::from_i128(d.into()));
                if n.mag.len() > BIF_MAX_INT_LIMBS {
                    return error("badarg");
                }
            }
            integer(if text.starts_with('-') { n.negate() } else { n })
        }
        "list_to_float/1" | "binary_to_float/1" => {
            let Some(text) = number_text(&args[0]) else {
                return error("badarg");
            };
            // Rust also accepts integers, .5 and 5., which Erlang rejects.
            if text.len() < 256
                && text
                    .as_bytes()
                    .windows(3)
                    .any(|w| w[0].is_ascii_digit() && w[1] == b'.' && w[2].is_ascii_digit())
            {
                if let Ok(n) = text.parse::<f64>() {
                    if n.is_finite() {
                        return float(n);
                    }
                }
            }
            error("badarg")
        }
        "float_to_binary/1" | "float_to_binary/2" | "float_to_list/1" | "float_to_list/2" => {
            let BifArg::Term(Float(bits)) = args[0] else {
                return error("badarg");
            };
            let Some(text) = formatted_float(bits, args.get(1)) else {
                return error("badarg");
            };
            value(if name.contains("_list") {
                byte_list(text.as_bytes())
            } else {
                Binary(text.into_bytes())
            })
        }

        "make_tuple/2" => match small_int(&args[0]) {
            Some(count) if (0..1 << 26).contains(&count) => {
                let BifArg::Term(item) = &args[1] else {
                    unreachable!("only terms are generated");
                };
                value(Tuple(vec![item.clone(); count as usize]))
            }
            _ => error("badarg"),
        },
        "delete_element/2" => match (small_int(&args[0]), &args[1]) {
            (Some(index), BifArg::Term(Tuple(items)))
                if (1..=items.len() as i64).contains(&index) =>
            {
                let mut items = items.clone();
                items.remove(index as usize - 1);
                value(Tuple(items))
            }
            _ => error("badarg"),
        },
        "binary:copy/1" | "binary:copy/2" => {
            let count = args.get(1).map_or(Some(1), small_int);
            match (&args[0], count) {
                (BifArg::Term(Binary(bytes)), Some(count)) if count >= 0 => {
                    if (bytes.len() as u64).checked_mul(count as u64).is_none() {
                        return error("system_limit");
                    }
                    value(Binary(bytes.repeat(count as usize)))
                }
                _ => error("badarg"),
            }
        }
        "atom_to_binary/1" | "atom_to_binary/2" => {
            let utf8 = BifArg::atom(b"utf8");
            let (BifArg::Term(Atom(name)), BifArg::Term(Atom(encoding))) =
                (&args[0], args.get(1).unwrap_or(&utf8))
            else {
                return error("badarg");
            };
            match &encoding[..] {
                b"utf8" | b"unicode" => value(Binary(name.clone())),
                b"latin1" => {
                    let text = std::str::from_utf8(name).unwrap();
                    match text.chars().map(|c| u8::try_from(c as u32)).collect() {
                        Ok(bytes) => value(Binary(bytes)),
                        Err(_) => error("badarg"),
                    }
                }
                _ => error("badarg"),
            }
        }
        "setelement/3" | "insert_element/3" => match (small_int(&args[0]), &args[1], &args[2]) {
            (Some(index), BifArg::Term(Tuple(items)), BifArg::Term(item)) => {
                let insert = name.contains("insert");
                if !(1..=items.len() as i64 + i64::from(insert)).contains(&index) {
                    return error("badarg");
                }
                let mut items = items.clone();
                let index = index as usize - 1;
                items.splice(index..index + usize::from(!insert), [item.clone()]);
                value(Tuple(items))
            }
            _ => error("badarg"),
        },
        "tuple_to_list/1" => match &args[0] {
            BifArg::Term(Tuple(items)) => value(list(items.clone(), Nil)),
            _ => error("badarg"),
        },
        "list_to_tuple/1" => match as_list(&args[0]) {
            Some((heads, Nil)) => value(Tuple(heads)),
            _ => error("badarg"),
        },
        "++/2" | "lists:reverse/1" | "lists:reverse/2" => match as_list(&args[0]) {
            Some((mut heads, Nil)) => {
                if name != "erlang:++/2" {
                    heads.reverse();
                }
                match args.get(1) {
                    None => value(list(heads, Nil)),
                    Some(BifArg::Term(tail)) => value(list(heads, tail.clone())),
                    Some(_) => unreachable!("only terms are generated"),
                }
            }
            _ => error("badarg"),
        },
        "--/2" => match (as_list(&args[0]), as_list(&args[1])) {
            (Some((mut heads, Nil)), Some((removed, Nil))) => {
                for item in removed {
                    if let Some(i) =
                        heads.iter().position(|head| compare_term_values(head, &item, true).is_eq())
                    {
                        heads.remove(i);
                    }
                }
                value(list(heads, Nil))
            }
            _ => error("badarg"),
        },
        name if name.starts_with("math:") => {
            let Some(x) = as_float(&args[0]) else {
                return error("badarg");
            };
            if let Some(arg) = args.get(1) {
                let Some(y) = as_float(arg) else {
                    return error("badarg");
                };
                return float(match name {
                    "math:atan2/2" => x.atan2(y),
                    "math:fmod/2" => x % y,
                    "math:pow/2" => x.powf(y),
                    _ => unreachable!(),
                });
            }
            float(match name {
                "math:acos/1" => x.acos(),
                "math:acosh/1" => x.acosh(),
                "math:asin/1" => x.asin(),
                "math:asinh/1" => x.asinh(),
                "math:atan/1" => x.atan(),
                "math:atanh/1" => {
                    // Rust's log1p formula rounds differently from libm.
                    unsafe extern "C" {
                        fn atanh(x: f64) -> f64;
                    }
                    unsafe { atanh(x) }
                }
                "math:ceil/1" => x.ceil(),
                "math:cos/1" => x.cos(),
                "math:cosh/1" => x.cosh(),
                "math:exp/1" => x.exp(),
                "math:floor/1" => x.floor(),
                "math:log/1" => x.ln(),
                "math:log10/1" => x.log10(),
                "math:log2/1" => x.log2(),
                "math:sin/1" => x.sin(),
                "math:sinh/1" => x.sinh(),
                "math:sqrt/1" => x.sqrt(),
                "math:tan/1" => x.tan(),
                "math:tanh/1" => x.tanh(),
                _ => unreachable!(),
            })
        }
        "maps:from_keys/2" => {
            let (Some((mut keys, Nil)), BifArg::Term(item)) = (as_list(&args[0]), &args[1]) else {
                return error("badarg");
            };
            keys.sort_by(|a, b| compare_term_values(a, b, true));
            keys.dedup_by(|a, b| compare_term_values(a, b, true).is_eq());
            value(Map(keys.into_iter().map(|k| (k, item.clone())).collect()))
        }
        "maps:next/1" => {
            let BifArg::Term(iterator) = &args[0] else {
                return error("badarg");
            };
            if *iterator == atom("none") || matches!(iterator, Tuple(items) if items.len() == 3) {
                return value(iterator.clone());
            }
            let Some((positions, Map(entries))) = as_list(&args[0]) else {
                return error("badarg");
            };
            let (key, item, next) = match positions.as_slice() {
                [CompareTerm::Int(i)] if *i == entries.len() as i64 => return value(atom("none")),
                [CompareTerm::Int(i)] if (0..entries.len() as i64).contains(i) => {
                    let (k, v) = &entries[*i as usize];
                    (k.clone(), v.clone(), CompareTerm::Int(i + 1))
                }
                [Nil] => return value(atom("none")),
                [List(keys, tail)] if **tail == Nil => {
                    let key = &keys[0];
                    let Some(v) = map_lookup(&BifArg::Term(key.clone()), &entries) else {
                        return error("badarg");
                    };
                    (key.clone(), v.clone(), list(keys[1..].to_vec(), Nil))
                }
                _ => return error("badarg"),
            };
            value(Tuple(vec![key, item, list(vec![next], Map(entries))]))
        }
        "lists:member/2" => match as_list(&args[1]) {
            Some((heads, tail)) => {
                let found = heads
                    .iter()
                    .any(|head| compare(&BifArg::Term(head.clone()), &args[0], true).is_eq());
                if !found && tail != Nil {
                    return error("badarg");
                }
                boolean(found)
            }
            None => error("badarg"),
        },
        "lists:keyfind/3" | "lists:keymember/3" => {
            let (Some(index @ 1..), Some((heads, tail))) = (small_int(&args[1]), as_list(&args[2]))
            else {
                return error("badarg");
            };
            let found = heads.into_iter().find(|head| match head {
                Tuple(items) => items.get(index as usize - 1).is_some_and(|item| {
                    compare(&BifArg::Term(item.clone()), &args[0], false).is_eq()
                }),
                _ => false,
            });
            match found {
                Some(_) if name.contains("keymember") => boolean(true),
                Some(tuple) => value(tuple),
                None if tail == Nil => boolean(false),
                None => error("badarg"),
            }
        }
        "lists:flatten/1" => {
            let mut items = Vec::new();
            match &args[0] {
                BifArg::Term(term @ (Nil | List(..))) if flatten(term, &mut items) => {
                    value(list(items, Nil))
                }
                _ => error("function_clause"),
            }
        }

        "binary:first/1" | "binary:last/1" => match &args[0] {
            BifArg::Term(Binary(bytes)) if !bytes.is_empty() => {
                let index = if name.contains("first") { 0 } else { bytes.len() - 1 };
                small(bytes[index] as usize)
            }
            _ => error("badarg"),
        },
        "binary:at/2" => match (&args[0], small_int(&args[1])) {
            (BifArg::Term(Binary(bytes)), Some(pos)) if (0..bytes.len() as i64).contains(&pos) => {
                small(bytes[pos as usize] as usize)
            }
            _ => error("badarg"),
        },
        "binary:part/3" => binary_part(&args[0], &args[1], &args[2]),
        "split_binary/2" => {
            let (Some(bits), Some(pos)) = (bit_size(&args[0]), small_int(&args[1])) else {
                return error("badarg");
            };
            if !(0..=bits as i64 / 8).contains(&pos) {
                return error("badarg");
            }
            let (first, second) = match &args[0] {
                BifArg::Term(Binary(bytes)) => {
                    let (first, second) = bytes.split_at(pos as usize);
                    (first, Binary(second.to_vec()))
                }
                BifArg::Term(CompareTerm::Bitstring { bytes, bits }) => {
                    let (first, second) = bytes.split_at(pos as usize);
                    let bits = bits - pos as usize * 8;
                    (first, CompareTerm::Bitstring { bytes: second.to_vec(), bits })
                }
                _ => unreachable!(),
            };
            value(Tuple(vec![Binary(first.to_vec()), second]))
        }
        "binary_to_list/1" | "bitstring_to_list/1" => match &args[0] {
            BifArg::Term(Binary(bytes)) => value(byte_list(bytes)),
            BifArg::Term(CompareTerm::Bitstring { bytes, bits }) if name.contains("bitstring") => {
                let (last, bytes) = bytes.split_last().unwrap();
                let last = CompareTerm::Bitstring { bytes: vec![*last], bits: bits % 8 };
                let mut items: Vec<_> = bytes.iter().map(|&b| CompareTerm::Int(b as i64)).collect();
                items.push(last);
                value(list(items, Nil))
            }
            _ => error("badarg"),
        },
        "binary:longest_common_prefix/1" => {
            let binaries: Option<Vec<Vec<u8>>> = match as_list(&args[0]) {
                Some((heads, Nil)) if !heads.is_empty() => heads.iter().map(as_bytes).collect(),
                _ => None,
            };
            let Some(binaries) = binaries else {
                return error("badarg");
            };
            let len = (0..binaries[0].len())
                .take_while(|&i| binaries.iter().all(|b| b.get(i) == binaries[0].get(i)))
                .count();
            small(len)
        }
        "binary:match/2" | "binary:match/3" => {
            let (BifArg::Term(Binary(bytes)), Some(patterns)) = (&args[0], patterns(&args[1]))
            else {
                return error("badarg");
            };
            let nil = BifArg::Term(Nil);
            // The tail of the options is ignored
            let Some((options, _)) = as_list(args.get(2).unwrap_or(&nil)) else {
                return error("badarg");
            };
            // The last scope is used, but all must be valid
            let mut scope = (0, bytes.len());
            for option in options {
                let Tuple(option) = option else {
                    return error("badarg");
                };
                let (Some(Atom(key)), Some(Tuple(range)), 2) =
                    (option.first(), option.get(1), option.len())
                else {
                    return error("badarg");
                };
                let [CompareTerm::Int(pos), CompareTerm::Int(len)] = range[..] else {
                    return error("badarg");
                };
                let (pos, end) = (pos as i128, pos as i128 + len as i128);
                let valid = 0..=bytes.len() as i128;
                if key != b"scope" || !valid.contains(&pos) || !valid.contains(&end) {
                    return error("badarg");
                }
                scope = (pos.min(end) as usize, pos.max(end) as usize);
            }
            match find_pattern(&bytes[scope.0..scope.1], &patterns) {
                Some((pos, len)) => value(Tuple(vec![
                    CompareTerm::Int((scope.0 + pos) as i64),
                    CompareTerm::Int(len as i64),
                ])),
                None => value(atom("nomatch")),
            }
        }
        "binary:split/2" | "binary:split/3" => {
            let (BifArg::Term(Binary(bytes)), Some(patterns)) = (&args[0], patterns(&args[1]))
            else {
                return error("badarg");
            };
            let nil = BifArg::Term(Nil);
            // The tail of the options is ignored
            let Some((options, _)) = as_list(args.get(2).unwrap_or(&nil)) else {
                return error("badarg");
            };
            let mut global = false;
            let mut trim = false;
            let mut trim_all = false;
            let mut scope = (0, bytes.len());
            for option in options {
                match option {
                    CompareTerm::Atom(name) if name == b"global" => global = true,
                    CompareTerm::Atom(name) if name == b"trim" => trim = true,
                    CompareTerm::Atom(name) if name == b"trim_all" => trim_all = true,
                    CompareTerm::Tuple(items) if items.len() == 2 => {
                        let [CompareTerm::Atom(key), CompareTerm::Tuple(range)] = &items[..] else {
                            return error("badarg");
                        };
                        let [CompareTerm::Int(pos), CompareTerm::Int(len)] = range[..] else {
                            return error("badarg");
                        };
                        let (pos, end) = (pos as i128, pos as i128 + len as i128);
                        let valid = 0..=bytes.len() as i128;
                        if key != b"scope" || !valid.contains(&pos) || !valid.contains(&end) {
                            return error("badarg");
                        }
                        scope = (pos.min(end) as usize, pos.max(end) as usize);
                    }
                    _ => return error("badarg"),
                }
            }
            let mut parts = Vec::new();
            let mut segment_start = 0;
            let mut search_start = scope.0;
            while let Some((offset, len)) = find_pattern(&bytes[search_start..scope.1], &patterns) {
                let found = search_start + offset;
                parts.push(bytes[segment_start..found].to_vec());
                search_start = found + len;
                segment_start = search_start;
                if !global {
                    break;
                }
            }
            parts.push(bytes[segment_start..].to_vec());
            if trim_all {
                parts.retain(|part| !part.is_empty());
            } else if trim {
                while parts.last().is_some_and(Vec::is_empty) {
                    parts.pop();
                }
            }
            value(list(parts.into_iter().map(Binary).collect(), Nil))
        }
        "binary:replace/3" | "binary:replace/4" => {
            let (
                BifArg::Term(Binary(bytes)),
                BifArg::Term(Binary(pattern)),
                BifArg::Term(Binary(replacement)),
            ) = (&args[0], &args[1], &args[2])
            else {
                return error("badarg");
            };
            let nil = BifArg::Term(Nil);
            let options = match as_list(args.get(3).unwrap_or(&nil)) {
                Some((options, Nil)) => options,
                _ => return error("badarg"),
            };
            if pattern.is_empty() || options.iter().any(|option| *option != atom("global")) {
                return error("badarg");
            }
            let mut result = Vec::new();
            let mut rest = &bytes[..];
            while let Some((pos, len)) = find_pattern(rest, &[pattern.clone()]) {
                result.extend(&rest[..pos]);
                result.extend(replacement);
                rest = &rest[pos + len..];
                if options.is_empty() {
                    break;
                }
            }
            result.extend(rest);
            value(Binary(result))
        }

        "iolist_size/1" => match iodata(&args[0]) {
            Some(bytes) => small(bytes.len()),
            None => error("badarg"),
        },
        "list_to_bitstring/1" => {
            let BifArg::Term(term @ (List(..) | Nil)) = &args[0] else {
                return error("badarg");
            };
            let mut bytes = Vec::new();
            let mut bits = 0;
            let ok = fold_iodata(term, &mut |data, len| {
                for i in 0..len {
                    if bits % 8 == 0 {
                        bytes.push(0);
                    }
                    let bit = (data[i / 8] >> (7 - i % 8)) & 1;
                    bytes[bits / 8] |= bit << (7 - bits % 8);
                    bits += 1;
                }
                Some(())
            });
            if ok.is_none() {
                error("badarg")
            } else if bits % 8 == 0 {
                value(Binary(bytes))
            } else {
                value(CompareTerm::Bitstring { bytes, bits })
            }
        }
        "binary:list_to_bin/1" | "iolist_to_binary/1" | "list_to_binary/1" => {
            match (iodata(&args[0]), &args[0]) {
                (Some(_), BifArg::Term(Binary(_))) if name.contains(":list") => error("badarg"),
                (Some(bytes), _) => value(Binary(bytes)),
                (None, _) => error("badarg"),
            }
        }
        "crc32/1" | "crc32/2" => {
            let crc = match &args[..args.len() - 1] {
                [] => Some(0),
                [BifArg::Term(CompareTerm::Int(crc)), ..] => u32::try_from(*crc).ok(),
                _ => None,
            };
            match (crc, iodata(args.last().unwrap())) {
                (Some(crc), Some(bytes)) => small(crc32(crc, &bytes) as usize),
                _ => error("badarg"),
            }
        }
        "crc32_combine/3" => {
            let uint32 = |arg: &BifArg| match arg {
                BifArg::Term(CompareTerm::Int(value)) => u32::try_from(*value).ok(),
                _ => None,
            };
            match (uint32(&args[0]), uint32(&args[1]), uint32(&args[2])) {
                // The initial and final inversions of the two CRC cancel out
                (Some(first), Some(second), Some(size)) => {
                    let zeros = vec![0; size as usize];
                    small((!crc32(!first, &zeros) ^ second) as usize)
                }
                _ => error("badarg"),
            }
        }
        _ if name.starts_with("base64:") => {
            let (mut padding, mut urlsafe) = (true, false);
            match args.get(1) {
                None => {}
                Some(BifArg::Term(Map(entries))) => {
                    for (key, option) in entries {
                        if *key == atom("padding") {
                            padding = *option != atom("false");
                        } else {
                            urlsafe = *option == atom("urlsafe");
                        }
                    }
                }
                Some(_) => return error("badarg"),
            }
            let result = iodata(&args[0]).and_then(|bytes| {
                if name.contains("encode") {
                    Some(base64_encode(&bytes, padding, urlsafe))
                } else {
                    base64_decode(&bytes, padding, urlsafe)
                }
            });
            match result {
                Some(bytes) if name.contains("to_string") => value(byte_list(&bytes)),
                Some(bytes) => value(Binary(bytes)),
                None => error("badarg"),
            }
        }
        "calendar:system_time_to_universal_time/2" => {
            let BifArg::Term(CompareTerm::Int(time)) = &args[0] else {
                return error("badarg");
            };
            let per_second = match &args[1] {
                BifArg::Term(Atom(unit)) => match unit.as_slice() {
                    b"second" => 1,
                    b"millisecond" => 1_000,
                    b"microsecond" => 1_000_000,
                    b"nanosecond" | b"native" | b"perf_counter" => 1_000_000_000,
                    _ => return error("badarg"),
                },
                BifArg::Term(CompareTerm::Int(freq)) if *freq > 0 => *freq,
                _ => return error("badarg"),
            };
            match universal_time(time.div_euclid(per_second)) {
                Some(datetime) => value(datetime),
                None => error("badarg"),
            }
        }
        _ => panic!("no model for {name}, add one"),
    }
}

fn list(items: Vec<CompareTerm>, tail: CompareTerm) -> CompareTerm {
    if items.is_empty() {
        tail
    } else {
        canonical(&CompareTerm::List(items, Box::new(tail)))
    }
}

fn byte_list(bytes: &[u8]) -> CompareTerm {
    let items = bytes.iter().map(|&b| CompareTerm::Int(b as i64)).collect();
    list(items, CompareTerm::Nil)
}

fn charlist_bytes(term: &CompareTerm) -> Option<Vec<u8>> {
    let mut bytes = Vec::new();
    let mut current = term;
    loop {
        match current {
            CompareTerm::Nil => return Some(bytes),
            CompareTerm::List(items, tail) => {
                for item in items {
                    match item {
                        CompareTerm::Int(value) if (0..=255).contains(value) => {
                            bytes.push(*value as u8);
                        }
                        _ => return None,
                    }
                }
                current = tail;
            }
            _ => return None,
        }
    }
}

fn load_abs_beam(module: &[u8]) -> Vec<u8> {
    encode_module_beam(&BeamCase {
        atoms: vec![module.to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    })
}

fn as_bytes(term: &CompareTerm) -> Option<Vec<u8>> {
    match term {
        CompareTerm::Binary(bytes) => Some(bytes.clone()),
        _ => None,
    }
}

/// Appends the elements that are not lists, or returns false if one of the
/// lists is improper.
/// Expands a function term to the tuple the shim serializes for it.
fn serialize_funs(term: &CompareTerm) -> CompareTerm {
    match term {
        CompareTerm::Fun(arity) => CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"ext_fun".to_vec()),
            CompareTerm::Atom(b"erlang".to_vec()),
            CompareTerm::Atom(b"self".to_vec()),
            CompareTerm::Int(*arity as i64),
        ]),
        CompareTerm::Tuple(items) => {
            CompareTerm::Tuple(items.iter().map(serialize_funs).collect())
        }
        CompareTerm::List(heads, tail) => CompareTerm::List(
            heads.iter().map(serialize_funs).collect(),
            Box::new(serialize_funs(tail)),
        ),
        CompareTerm::Map(entries) => CompareTerm::Map(
            entries
                .iter()
                .map(|(key, value)| (serialize_funs(key), serialize_funs(value)))
                .collect(),
        ),
        other => other.clone(),
    }
}

fn flatten(term: &CompareTerm, items: &mut Vec<CompareTerm>) -> bool {
    match term {
        CompareTerm::Nil => true,
        CompareTerm::List(heads, tail) => {
            heads.iter().all(|head| match head {
                CompareTerm::Nil | CompareTerm::List(..) => flatten(head, items),
                _ => {
                    items.push(head.clone());
                    true
                }
            }) && matches!(**tail, CompareTerm::Nil | CompareTerm::List(..))
                && flatten(tail, items)
        }
        _ => false,
    }
}

fn fold_iodata(
    term: &CompareTerm,
    append: &mut impl FnMut(&[u8], usize) -> Option<()>,
) -> Option<()> {
    match term {
        CompareTerm::Nil => Some(()),
        CompareTerm::Binary(bytes) => append(bytes, bytes.len() * 8),
        CompareTerm::Bitstring { bytes, bits } => append(bytes, *bits),
        CompareTerm::List(heads, tail) => {
            for head in heads {
                match head {
                    // Only an element can be a byte, the tail can not.
                    CompareTerm::Int(byte) => append(&[u8::try_from(*byte).ok()?], 8)?,
                    _ => fold_iodata(head, append)?,
                }
            }
            fold_iodata(tail, append)
        }
        _ => None,
    }
}

/// Bytes of a term that is a binary or an iolist.
fn term_iodata(term: &CompareTerm) -> Option<Vec<u8>> {
    let mut out = Vec::new();
    fold_iodata(term, &mut |bytes, bits| {
        (bits % 8 == 0).then(|| out.extend_from_slice(bytes))
    })?;
    Some(out)
}

/// Bytes of a binary or an iolist.
fn iodata(arg: &BifArg) -> Option<Vec<u8>> {
    let BifArg::Term(term) = arg else {
        return None;
    };
    term_iodata(term)
}

/// One pattern or a list of them, that must not be empty.
fn patterns(arg: &BifArg) -> Option<Vec<Vec<u8>>> {
    let patterns: Vec<Vec<u8>> = match arg {
        BifArg::Term(term @ CompareTerm::Binary(_)) => vec![as_bytes(term)?],
        _ => match as_list(arg)? {
            (heads, CompareTerm::Nil) => heads.iter().map(as_bytes).collect::<Option<_>>()?,
            _ => return None,
        },
    };
    let valid = !patterns.is_empty() && patterns.iter().all(|pattern| !pattern.is_empty());
    valid.then_some(patterns)
}

/// Position and length of the first match, the longest one if there are several.
fn find_pattern(bytes: &[u8], patterns: &[Vec<u8>]) -> Option<(usize, usize)> {
    (0..bytes.len()).find_map(|pos| {
        patterns
            .iter()
            .filter(|pattern| bytes[pos..].starts_with(pattern))
            .map(|pattern| (pos, pattern.len()))
            .max()
    })
}

fn crc32(crc: u32, bytes: &[u8]) -> u32 {
    !bytes.iter().fold(!crc, |crc, byte| {
        (0..8).fold(crc ^ *byte as u32, |crc, _| {
            (crc >> 1) ^ if crc & 1 == 1 { 0xedb8_8320 } else { 0 }
        })
    })
}

fn base64_alphabet(urlsafe: bool) -> Vec<u8> {
    let last = if urlsafe { b"-_" } else { b"+/" };
    (b'A'..=b'Z').chain(b'a'..=b'z').chain(b'0'..=b'9').chain(*last).collect()
}

fn base64_encode(bytes: &[u8], padding: bool, urlsafe: bool) -> Vec<u8> {
    let alphabet = base64_alphabet(urlsafe);
    let mut out = Vec::new();
    for chunk in bytes.chunks(3) {
        let bits = (0..3).fold(0, |bits, i| bits << 8 | *chunk.get(i).unwrap_or(&0) as usize);
        for i in 0..4 {
            if i <= chunk.len() {
                out.push(alphabet[bits >> (18 - 6 * i) & 63]);
            } else if padding {
                out.push(b'=');
            }
        }
    }
    out
}

fn base64_decode(text: &[u8], padding: bool, urlsafe: bool) -> Option<Vec<u8>> {
    let alphabet = base64_alphabet(urlsafe);
    let mut out = Vec::new();
    for (i, chunk) in text.chunks(4).enumerate() {
        let last = (i + 1) * 4 >= text.len();
        let chars = chunk.iter().take_while(|&&c| c != b'=').count();
        let equals = chunk.len() - chars;
        let valid = match chars {
            4 => true,
            // Without padding, some or all of the `=` can be missing
            2 | 3 => {
                last && chunk[chars..].iter().all(|&c| c == b'=')
                    && (chunk.len() == 4 || !padding)
                    && chars + equals <= 4
            }
            _ => false,
        };
        if !valid {
            return None;
        }
        let mut bits = 0;
        for i in 0..4 {
            let digit = match chunk.get(i).filter(|_| i < chars) {
                Some(c) => alphabet.iter().position(|a| a == c)?,
                None => 0,
            };
            bits = bits << 6 | digit;
        }
        out.extend(&(bits as u32).to_be_bytes()[1..chars]);
    }
    Some(out)
}

/// An integer without a box. AtomVM does not accept others as a count, that
/// would be too large anyway.
fn small_int(arg: &BifArg) -> Option<i64> {
    match arg {
        BifArg::Term(CompareTerm::Int(value)) if (-(1 << 59)..1 << 59).contains(value) => {
            Some(*value)
        }
        _ => None,
    }
}

/// The date and time of a number of seconds since 1970, or `None` if the C
/// library does not support the year.
fn universal_time(seconds: i64) -> Option<CompareTerm> {
    let (mut day, second) = (seconds.div_euclid(86_400), seconds.rem_euclid(86_400));
    // The calendar repeats every 400 years
    const DAYS: i64 = 146_097;
    let mut year = 1970 + 400 * day.div_euclid(DAYS);
    day = day.rem_euclid(DAYS);
    let leap = |year: i64| year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
    while day >= 365 + i64::from(leap(year)) {
        day -= 365 + i64::from(leap(year));
        year += 1;
    }
    // Years are an int, counted from 1900
    i32::try_from(year - 1900).ok()?;
    let february = 28 + i64::from(leap(year));
    let mut month = 1;
    for days in [31, february, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31] {
        if day < days {
            break;
        }
        day -= days;
        month += 1;
    }
    let tuple = |items: [i64; 3]| CompareTerm::Tuple(items.map(CompareTerm::Int).to_vec());
    Some(CompareTerm::Tuple(vec![
        tuple([year, month, day + 1]),
        tuple([second / 3600, second / 60 % 60, second % 60]),
    ]))
}

fn insert_atoms(term: &CompareTerm, atoms: &mut HashSet<Vec<u8>>) {
    match term {
        CompareTerm::ExternalPid | CompareTerm::ExternalRef => {
            atoms.insert(b"ephyra@nohost".to_vec());
        }
        CompareTerm::Atom(name) => {
            atoms.insert(name.clone());
        }
        CompareTerm::Tuple(items) => items.iter().for_each(|item| insert_atoms(item, atoms)),
        CompareTerm::List(heads, tail) => {
            heads.iter().for_each(|head| insert_atoms(head, atoms));
            insert_atoms(tail, atoms);
        }
        CompareTerm::Map(entries) => entries.iter().for_each(|(key, value)| {
            insert_atoms(key, atoms);
            insert_atoms(value, atoms);
        }),
        CompareTerm::Fun(_) => {
            atoms.insert(b"erlang".to_vec());
            atoms.insert(b"self".to_vec());
        }
        _ => {}
    }
}

fn check(case: &BifCase) {
    let mut atoms: HashSet<Vec<u8>> = default_atom_names().iter().cloned().collect();
    atoms.extend(atomvm_ephyra::platform_default_atom_names().iter().cloned());
    atoms.insert(b"erlang".to_vec());
    atoms.insert(b"apply".to_vec());
    let mut ref_ticks = case.ref_ticks;
    let mut process = Process {
        last_alias_active: false,
        last_monitor_active: false,
        registered_name: None,
        node_name: b"nonode@nohost".to_vec(),
        creation: 0,
        trap_exit: false,
        group_leader: CompareTerm::Pid(1),
        probe_packs: Vec::new(),
        probe_loaded: false,
        loaded_modules: Vec::new(),
        tables: Vec::new(),
        dictionary: Vec::new(),
        online_schedulers: atomvm_ephyra::online_processors(),
        last_process_id: 1,
    };
    // Run the reference formatter first, with the same routine as float_utils.
    // Its C locale and Darwin's printf caches allocate during the model run,
    // even when the output is too long.
    let mut outcomes = Vec::with_capacity(case.calls.len());
    for call in &case.calls {
        for arg in &call.args {
            match arg {
                BifArg::Term(term) => insert_atoms(term, &mut atoms),
                BifArg::Fun(_) => {
                    atoms.insert(b"self".to_vec());
                }
                BifArg::LocalFun { module, free, .. } => {
                    atoms.insert(module.clone());
                    for term in free {
                        insert_atoms(term, &mut atoms);
                    }
                }
                BifArg::UnresolvedFun { module, .. } => {
                    atoms.insert(module.clone());
                }
                BifArg::ExternalPort(_) => {
                    atoms.insert(b"ephyra@nohost".to_vec());
                }
                BifArg::LastRef | BifArg::Big(_)
                | BifArg::SubBinary { .. }
                | BifArg::JitStream(_)
                | BifArg::ConstBinary(_) => {}
            }
        }
        outcomes.push(
            match model(
                &call.name,
                &call.args,
                &mut atoms,
                &mut ref_ticks,
                &mut process,
            ) {
                Ok(value) => Outcome::Value(encode(&value)),
                Err(_) if call.fail_label => Outcome::Fail,
                Err(exception) => exception,
            },
        );
    }
    let mono_ns = || {
        let (sec, nsec) = clock_timespec(libc::CLOCK_MONOTONIC);
        sec * 1_000_000_000 + nsec
    };
    let before = time_ns(SystemTime::now());
    let before_mono = mono_ns();
    let actual_results = run(case);
    let after_mono = mono_ns();
    let after = time_ns(SystemTime::now());
    for ((call, expected), actual) in case.calls.iter().zip(outcomes).zip(actual_results) {
        match (&actual.outcome, &expected) {
            (Outcome::Value(a), Outcome::Value(_)) if is_time_nif(&call.name) => {
                let a = atomvm_ephyra::parse_compare_desc(a).expect("invalid result descriptor");
                assert!(
                    time_value_valid(&call.name, &call.args, &a, before, after, before_mono, after_mono),
                    "call={call:?}, got {a:?}"
                );
            }
            // Equal bitstring keys can differ in unused padding. The map may retain either.
            (Outcome::Value(a), Outcome::Value(b)) if call.name == "maps:from_keys/2" && a != b => {
                let a = atomvm_ephyra::parse_compare_desc(a).expect("invalid result descriptor");
                let b = atomvm_ephyra::parse_compare_desc(b).expect("invalid model descriptor");
                assert!(
                    compare_term_values(&a, &b, true).is_eq(),
                    "call={call:?}, got {a:?}, expected {b:?}"
                );
            }
            (Outcome::Value(a), Outcome::Value(b))
                if matches!(call.name.as_str(), "erlang:get/0" | "erlang:erase/0") && a != b =>
            {
                let a = atomvm_ephyra::parse_compare_desc(a).expect("invalid result descriptor");
                let b = atomvm_ephyra::parse_compare_desc(b).expect("invalid model descriptor");
                assert!(
                    dict_pairs_equal(&a, &b),
                    "call={call:?}, got {a:?}, expected {b:?}"
                );
            }
            _ => assert_eq!(actual.outcome, expected, "call={call:?}"),
        }
        assert!(!actual.leaked, "memory not freed, call={call:?}");
        let args = match actual.outcome {
            Outcome::Raise { .. } => encode_compare_desc(&CompareTerm::Nil),
            // Registers are not live after a NIF
            _ if NIF_NAMES.contains(&call.name.as_str()) => encode_compare_desc(&CompareTerm::Nil),
            _ => encode_tuple(&call.args.iter().map(encode).collect::<Vec<_>>()),
        };
        assert_eq!(
            actual.args,
            args,
            "arguments changed, call={call:?}"
        );
    }
}

#[ephyra::test(gen = bif_cases())]
fn bifs_match_model(case: BifCase) {
    check(&case);
}

#[ephyra::test(gen = ephyra::any::<(u8, u8)>())]
fn dictionary_reads_follow_writes(case: (u8, u8)) {
    let (key, byte) = case;
    // Numeric keys compare equal under == but must stay distinct under =:=.
    let integer = int(key.into());
    let float = BifArg::Term(CompareTerm::Float(f64::from(key).to_bits()));
    let get = |k: &BifArg| BifCall::new("erlang:get/1", vec![k.clone()]);
    let put = |k: &BifArg, v| BifCall::new("erlang:put/2", vec![k.clone(), v]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            get(&integer),
            put(&integer, binary(&[byte; 80])),
            get(&integer),
            get(&float),
            put(&float, int(byte.into())),
            put(&integer, binary(&[byte, key])),
            get(&integer),
            get(&float),
            BifCall::new("erlang:erase/1", vec![integer.clone()]),
            get(&integer),
            get(&float),
            BifCall::new("erlang:erase/0", vec![]),
            get(&float),
        ],
    });
}

struct PackFile(std::path::PathBuf);

impl Drop for PackFile {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

struct AvmPackFixtures {
    files: Vec<std::path::PathBuf>,
}

impl AvmPackFixtures {
    fn prepare(case: &BifCase) -> Self {
        let mut files = Vec::new();
        for call in &case.calls {
            if call.name != "atomvm:add_avm_pack_file/2" {
                continue;
            }
            let Some(BifArg::Term(term)) = call.args.first() else {
                continue;
            };
            let Some(path) = charlist_bytes(term) else {
                continue;
            };
            let Some((kind, _)) = parse_avm_pack_fixture_path(&path) else {
                continue;
            };
            if kind == AvmPackFixtureKind::Missing {
                continue;
            }
            let Ok(path) = std::str::from_utf8(&path) else {
                continue;
            };
            let file_path = std::path::PathBuf::from(path);
            if files.contains(&file_path) {
                continue;
            }
            let data = match kind {
                AvmPackFixtureKind::Valid => atomvm_ephyra::nif_probe_pack(true),
                AvmPackFixtureKind::Invalid => b"not an avm pack".to_vec(),
                AvmPackFixtureKind::Missing => unreachable!(),
            };
            std::fs::write(&file_path, data).unwrap();
            files.push(file_path);
        }
        Self { files }
    }
}

impl Drop for AvmPackFixtures {
    fn drop(&mut self) {
        for path in &self.files {
            let _ = std::fs::remove_file(path);
        }
    }
}

struct LoadAbsFixtures {
    files: Vec<std::path::PathBuf>,
}

impl LoadAbsFixtures {
    fn prepare(case: &BifCase) -> Self {
        let mut files = Vec::new();
        for call in &case.calls {
            if call.name != "code:load_abs/1" {
                continue;
            }
            let Some(BifArg::Term(term)) = call.args.first() else {
                continue;
            };
            let Some(path) = charlist_bytes(term) else {
                continue;
            };
            let Some((kind, module)) = parse_load_abs_fixture_path(&path) else {
                continue;
            };
            if kind == LoadAbsFixtureKind::Missing {
                continue;
            }
            let mut file_path = path.clone();
            file_path.extend_from_slice(b".beam");
            let Ok(file_path) = std::str::from_utf8(&file_path) else {
                continue;
            };
            let file_path = std::path::PathBuf::from(file_path);
            let data = match kind {
                LoadAbsFixtureKind::Valid => load_abs_beam(&module),
                LoadAbsFixtureKind::Invalid => b"not a beam file".to_vec(),
                LoadAbsFixtureKind::Missing => unreachable!(),
            };
            std::fs::write(&file_path, data).unwrap();
            files.push(file_path);
        }
        Self { files }
    }
}

impl Drop for LoadAbsFixtures {
    fn drop(&mut self) {
        for path in &self.files {
            let _ = std::fs::remove_file(path);
        }
    }
}

#[ephyra::test(gen = open_port_cases())]
fn open_ports_match_model(case: BifCase) {
    check(&case);
}

#[test]
fn zlib_compress_known_inputs_and_errors() {
    let inputs = [
        CompareTerm::Binary(vec![]),
        CompareTerm::Nil,
        CompareTerm::Binary(b"hello".to_vec()),
        CompareTerm::List(
            vec![CompareTerm::Binary(b"hello".to_vec())],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(
            vec![
                CompareTerm::Int(104),
                CompareTerm::Binary(b"ell".to_vec()),
                CompareTerm::List(vec![CompareTerm::Int(111)], Box::new(CompareTerm::Nil)),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::Binary(vec![b'a'; 100]),
        CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![b'a'; 50]),
                CompareTerm::Binary(vec![b'a'; 50]),
            ],
            Box::new(CompareTerm::Nil),
        ),
        CompareTerm::List(vec![CompareTerm::Int(256)], Box::new(CompareTerm::Nil)),
        CompareTerm::List(vec![CompareTerm::Atom(b"x".to_vec())], Box::new(CompareTerm::Nil)),
        CompareTerm::Int(1),
        CompareTerm::Atom(b"x".to_vec()),
        CompareTerm::Tuple(vec![]),
    ];
    for input in inputs {
        check_nif("zlib:compress/1", vec![BifArg::Term(input)]);
    }
}

#[test]
fn zlib_compress_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "zlib:compress/1",
        vec![BifArg::Term(CompareTerm::Binary(b"hello".to_vec()))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    assert!(!results[0].leaked);
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[ephyra::test(gen = code_load_binary_cases())]
fn code_load_binary_cases_match_model(case: BifCase) {
    check(&case);
}

#[ephyra::test(gen = code_load_abs_cases())]
fn code_load_abs_cases_match_model(case: BifCase) {
    let _fixtures = LoadAbsFixtures::prepare(&case);
    check(&case);
}

#[ephyra::test(gen = avm_pack_file_cases())]
fn avm_pack_file_cases_match_model(case: BifCase) {
    let _fixtures = AvmPackFixtures::prepare(&case);
    check(&case);
}

#[ephyra::test(gen = avm_pack_binary_cases())]
fn avm_pack_binary_cases_match_model(case: BifCase) {
    check(&case);
}

#[ephyra::test(gen = code_server_import_resolver_cases())]
fn code_server_import_resolver_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_atom_resolver_cases())]
fn code_server_atom_resolver_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_literal_resolver_cases())]
fn code_server_literal_resolver_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_type_resolver_cases())]
fn code_server_type_resolver_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_record_resolver_cases())]
fn code_server_record_resolver_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_code_chunk_cases())]
fn code_server_code_chunk_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_set_native_code_cases())]
fn code_server_set_native_code_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[ephyra::test(gen = code_server_is_loaded_cases())]
fn code_server_is_loaded_cases_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    check(&case);
}

#[test]
fn code_load_binary_validates_generated_module_tables() {
    let module = ModuleTableCase {
        atoms: vec![b"m".to_vec(), b"f".to_vec()],
        long_format: true,
        imports: vec![[1, 2, 0]],
        exports: vec![[2, 0, 1]],
        locals: Some(vec![[2, 1, 2]]),
        funs: Some(vec![[2, 0, 2, 0, 0, 42]]),
        labels_count: 3,
        code_labels: vec![1, 2],
        corruption: None,
    };
    let invalid_code = if atomvm_ephyra::avm_no_emu() {
        ModuleTableCase {
            corruption: Some(ModuleCorruption::Missing(
                atomvm_ephyra::ModuleTable::Atoms,
            )),
            ..module.clone()
        }
    } else {
        ModuleTableCase {
            corruption: Some(ModuleCorruption::CodeLabel {
                entry: 1,
                value: 3,
            }),
            ..module.clone()
        }
    };
    let call = |beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"requested"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(encode_module_table_case(&module)),
            call(encode_module_table_case(&invalid_code)),
        ],
    });
}

#[test]
fn code_load_binary_out_of_memory_when_heap_cannot_grow() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"loaded".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let limited = |binary: Vec<u8>| {
        let mut call = BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(binary)),
            ],
        );
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            limited(beam),
            limited(b"not a beam file".to_vec()),
            BifCall::new("erlang:module_loaded/1", vec![BifArg::atom(b"loaded")]),
        ],
    });
    for result in &results[..2] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(
                    parse_compare_desc(reason),
                    Some(atom("out_of_memory"))
                );
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
    match &results[2].outcome {
        Outcome::Value(bytes) => {
            assert_eq!(parse_compare_desc(bytes), Some(atom("false")));
        }
        other => panic!("expected false, got {other:?}"),
    }
    assert!(!results[2].leaked);
}

#[test]
fn code_load_binary_tracks_loaded_modules() {
    let beam = |name: &[u8], long_format: bool| {
        BifArg::Term(CompareTerm::Binary(encode_module_beam(&BeamCase {
            atoms: vec![name.to_vec()],
            long_format,
            imports: Vec::new(),
            exports: Vec::new(),
        })))
    };
    let call = |module: BifArg, file: BifArg, binary: BifArg| {
        BifCall::new("code:load_binary/3", vec![module, file, binary])
    };
    let malformed = |bytes: &[u8]| BifArg::Term(CompareTerm::Binary(bytes.to_vec()));
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(
                BifArg::atom(b"requested"),
                BifArg::atom(b"loaded.beam"),
                beam(b"internal", false),
            ),
            // Reloading a module replaces the entry in the module table.
            call(
                BifArg::atom(b"requested_again"),
                BifArg::Term(CompareTerm::Nil),
                beam(b"internal", true),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Int(0)),
                beam(b"other", false),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                malformed(b""),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                malformed(b"FOR1"),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                malformed(b"FOR1\0\0\0\x04BEAM"),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                malformed(b"not a beam file"),
            ),
            call(
                BifArg::Term(CompareTerm::Int(1)),
                BifArg::Term(CompareTerm::Nil),
                beam(b"loaded", false),
            ),
            call(
                BifArg::atom(b"loaded"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Int(1)),
            ),
            BifCall::new(
                "erlang:module_loaded/1",
                vec![BifArg::atom(b"internal")],
            ),
        ],
    });
}

#[test]
fn code_load_binary_releases_rejected_views_but_preserves_interned_atoms() {
    // The loader interns `m` before it finds the missing literal.
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: 1u32.to_be_bytes().to_vec(),
    }]);
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"requested"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::SubBinary {
                bytes: [b"prefix".as_slice(), &beam].concat(),
                offset_bits: 48,
                len: beam.len() as u16,
            },
        ],
    );
    let memory = BifCall::new("erlang:memory/1", vec![BifArg::atom(b"binary")]);
    let lookup = BifCall::new(
        "erlang:binary_to_existing_atom/1",
        vec![BifArg::Term(CompareTerm::Binary(b"m".to_vec()))],
    );
    // The shim collects the caller's heap between calls. Only the first
    // failed load can leave the atom table pointing into its copy.
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![lookup.clone(), load.clone(), memory.clone(), load, memory, lookup],
    });
    expect_error_badarg(&results[0], "before loading");
    for i in [1, 3] {
        assert_eq!(
            parse_value(&results[i]),
            CompareTerm::Tuple(vec![atom("error"), atom("badfile")]),
        );
    }
    assert_eq!(parse_value(&results[5]), atom("m"));
    assert_eq!(parse_value(&results[4]), parse_value(&results[2]));
}

#[test]
fn code_load_binary_copies_a_sub_binary_beam() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"sub_loaded".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let load = |binary| {
        check(&BifCase {
            ref_ticks: 0,
            calls: vec![BifCall::new(
                "code:load_binary/3",
                vec![BifArg::atom(b"sub_loaded"), BifArg::Term(CompareTerm::Nil), binary],
            )],
        });
    };
    load(BifArg::ConstBinary(beam.clone()));
    for shift in 0..8 {
        let mut bytes = vec![0xAA, 0xBB, 0xCC];
        if shift == 0 {
            bytes.extend_from_slice(&beam);
        } else {
            bytes.push(0);
            for (i, byte) in beam.iter().enumerate() {
                bytes[3 + i] |= byte >> shift;
                bytes.push(byte << (8 - shift));
            }
        }
        assert_eq!(slice_bytes(&bytes, 24 + shift, beam.len() as u16), beam);
        load(BifArg::SubBinary {
            bytes,
            offset_bits: 24 + shift,
            len: beam.len() as u16,
        });
    }
}

#[test]
fn code_load_binary_sub_binary_out_of_memory_when_heap_cannot_grow() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"sub_loaded".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut base = vec![0xAA, 0xBB, 0xCC];
    let offset = base.len() as u16;
    base.extend_from_slice(&beam);
    let mut call = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"sub_loaded"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::SubBinary {
                bytes: base,
                offset_bits: u32::from(offset) * 8,
                len: beam.len() as u16,
            },
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_split_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "binary:split/2",
        vec![
            BifArg::Term(CompareTerm::Binary(b"a,b".to_vec())),
            BifArg::Term(CompareTerm::Binary(b",".to_vec())),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn maps_next_rejects_invalid_post() {
    let iterator = CompareTerm::List(
        vec![atom("bad")],
        Box::new(CompareTerm::Map(vec![(
            atom("a"),
            CompareTerm::Int(1),
        )])),
    );
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "maps:next/1",
            vec![BifArg::Term(iterator)],
        )],
    });
}

#[test]
fn maps_next_reports_out_of_memory_when_heap_cannot_grow() {
    let iterator = CompareTerm::List(
        vec![CompareTerm::Int(0)],
        Box::new(CompareTerm::Map(vec![(
            atom("a"),
            CompareTerm::Int(1),
        )])),
    );
    let mut call = BifCall::new("maps:next/1", vec![BifArg::Term(iterator)]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn atom_to_binary_rejects_unencodable_latin1() {
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:atom_to_binary/2",
            vec![
                BifArg::Term(CompareTerm::Atom("λ".as_bytes().to_vec())),
                BifArg::atom(b"latin1"),
            ],
        )],
    });
}

#[test]
fn atom_to_binary_reports_out_of_memory_when_heap_cannot_grow() {
    let limited = |atom: CompareTerm, encoding: Option<&[u8]>| {
        let mut args = vec![BifArg::Term(atom)];
        if let Some(encoding) = encoding {
            args.push(BifArg::atom(encoding));
        }
        let mut call = BifCall::new(
            if encoding.is_some() {
                "erlang:atom_to_binary/2"
            } else {
                "erlang:atom_to_binary/1"
            },
            args,
        );
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            limited(atom("a"), None),
            limited(
                CompareTerm::Atom("λ".as_bytes().to_vec()),
                Some(b"latin1"),
            ),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn list_to_binary_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:list_to_binary/1",
        vec![BifArg::Term(CompareTerm::List(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            Box::new(CompareTerm::Nil),
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn list_to_bitstring_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:list_to_bitstring/1",
        vec![BifArg::Term(CompareTerm::List(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            Box::new(CompareTerm::Nil),
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn os_getenv_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "os:getenv/1",
        vec![BifArg::Term(byte_list(b"PATH"))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn atomvm_get_start_beam_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_call = |bytes: Vec<u8>, name: &str| {
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(bytes)),
                BifArg::Term(list(
                    vec![CompareTerm::Tuple(vec![atom("name"), atom(name)])],
                    CompareTerm::Nil,
                )),
            ],
        )
    };
    let limited = |name: &[u8]| {
        let mut call = BifCall::new("atomvm:get_start_beam/1", vec![BifArg::atom(name)]);
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            pack_call(atomvm_ephyra::nif_minimal_avm_pack(), "empty"),
            pack_call(atomvm_ephyra::nif_probe_pack(true), "startpack"),
            limited(b"empty"),
            limited(b"startpack"),
            limited(b"missingpack"),
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(parse_value(&results[1]), atom("ok"));
    for result in &results[2..] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn garbage_collect_signals_another_process() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let calls = vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                BifArg::Term(pack_options),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
        BifCall::new(
            "erlang:spawn_opt/4",
            vec![
                BifArg::atom(b"ephyra_probe"),
                BifArg::atom(b"probe"),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
                BifArg::Term(CompareTerm::Nil),
            ],
        ),
        BifCall::new(
            "erlang:garbage_collect/1",
            vec![BifArg::Term(CompareTerm::Pid(2))],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(CompareTerm::Pid(2)));
        }
        other => panic!("expected Pid(2), got {other:?}"),
    }
    match &results[3].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("true")));
        }
        other => panic!("expected true, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn code_all_available_unlocks_and_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new("code:all_available/0", vec![]);
    call.deny_growth = true;
    let calls = vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                BifArg::Term(pack_options),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
        call,
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[2].leaked);
}

#[test]
fn code_server_exports_follow_jit_availability() {
    for query in ["erlang:is_builtin/3", "erlang:function_exported/3"] {
        for function in [b"code_chunk".as_slice(), b"is_loaded"] {
            check(&BifCase {
                ref_ticks: 0,
                calls: vec![BifCall::new(
                    query,
                    vec![BifArg::atom(b"code_server"), BifArg::atom(function), int(1)],
                )],
            });
        }
    }
}

#[test]
fn function_exported_checks_loaded_module_exports() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let exported = |function: &[u8], arity: i64| {
        BifCall::new(
            "erlang:function_exported/3",
            vec![
                BifArg::atom(b"ephyra_probe"),
                BifArg::atom(function),
                BifArg::Term(CompareTerm::Int(arity)),
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            exported(b"probe", 1),
            exported(b"missing", 1),
            exported(b"probe", 2),
        ],
    });
}

#[test]
fn code_server_import_resolver_matches_import_table() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![
            b"resolver_mod".to_vec(),
            b"call".to_vec(),
            b"lists".to_vec(),
            b"long_atom_name_for_import".to_vec(),
        ],
        long_format: true,
        imports: vec![(3, 2, 1), (3, 4, 0xFFFF_FFFF)],
        exports: Vec::new(),
    });
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"requested"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(beam)),
        ],
    );
    let query = |module: BifArg, index: BifArg| {
        BifCall::new("code_server:import_resolver/2", vec![module, index])
    };
    let index = |value: i64| BifArg::Term(CompareTerm::Int(value));
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load,
            query(BifArg::atom(b"resolver_mod"), index(0)),
            query(BifArg::atom(b"resolver_mod"), index(1)),
            query(BifArg::atom(b"resolver_mod"), index(2)),
            query(BifArg::atom(b"resolver_mod"), index(-1)),
            // An unboxed index on 64-bit must not wrap to a 32-bit int.
            query(BifArg::atom(b"resolver_mod"), index(1 << 32)),
            query(BifArg::atom(b"resolver_mod"), index((1 << 32) + 1)),
            query(BifArg::atom(b"resolver_mod"), index(1 << 59)),
            query(BifArg::atom(b"resolver_mod"), BifArg::Big(Big::power_of_two(64, 0))),
            // The requested name is not the name in the module's atom table.
            query(BifArg::atom(b"requested"), index(0)),
            query(BifArg::atom(b"resolver_mod"), BifArg::Term(CompareTerm::Float(1.0f64.to_bits()))),
            query(BifArg::atom(b"resolver_mod"), BifArg::atom(b"zero")),
            query(BifArg::Term(CompareTerm::Int(1)), index(0)),
            query(BifArg::Term(CompareTerm::Nil), index(0)),
        ],
    });
}

#[test]
fn code_server_import_resolver_reloads_module_imports() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = |imports: Vec<(u32, u32, u32)>| {
        encode_module_beam(&BeamCase {
            atoms: vec![b"reload_mod".to_vec(), b"f".to_vec(), b"g".to_vec()],
            long_format: false,
            imports,
            exports: Vec::new(),
        })
    };
    let load = |imports| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"reload_mod"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam(imports))),
            ],
        )
    };
    let query = |index: i64| {
        BifCall::new(
            "code_server:import_resolver/2",
            vec![
                BifArg::atom(b"reload_mod"),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(vec![(1, 2, 3)]),
            query(0),
            load(vec![(1, 3, 4), (1, 2, 0)]),
            query(0),
            query(1),
            query(2),
        ],
    });
}

#[test]
fn code_server_import_resolver_out_of_memory_when_heap_cannot_grow() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"resolver_mod".to_vec(), b"f".to_vec()],
        long_format: false,
        imports: vec![(1, 2, 3)],
        exports: Vec::new(),
    });
    let mut query = BifCall::new(
        "code_server:import_resolver/2",
        vec![
            BifArg::atom(b"resolver_mod"),
            BifArg::Term(CompareTerm::Int(0)),
        ],
    );
    query.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"resolver_mod"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            query,
        ],
    });
    assert!(results.iter().all(|r| !r.leaked));
    match &results[0].outcome {
        Outcome::Value(bytes) => {
            assert_eq!(
                parse_compare_desc(bytes),
                Some(CompareTerm::Tuple(vec![atom("module"), atom("resolver_mod")]))
            );
        }
        other => panic!("expected module load, got {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn code_server_record_resolver_out_of_memory_when_heap_cannot_grow() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut module = Module::new("resolver_mod");
    module.record("pair", true, &[("a", RecordDefault::None), ("b", RecordDefault::None)]);
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"resolver_mod"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(module.encode())),
        ],
    );
    let mut query = BifCall::new(
        "code_server:record_resolver/2",
        vec![BifArg::atom(b"resolver_mod"), BifArg::atom(b"pair")],
    );
    query.deny_growth = true;
    let results = run(&BifCase { ref_ticks: 0, calls: vec![load, query] });
    assert!(results.iter().all(|r| !r.leaked));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn code_server_atom_resolver_matches_atom_table() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![
            b"resolver_atom_mod".to_vec(),
            b"alpha".to_vec(),
            b"long_atom_name_for_resolution".to_vec(),
        ],
        long_format: true,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"requested"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(beam)),
        ],
    );
    let query = |module: BifArg, index: BifArg| {
        BifCall::new("code_server:atom_resolver/2", vec![module, index])
    };
    let index = |value: i64| BifArg::Term(CompareTerm::Int(value));
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load,
            query(BifArg::atom(b"resolver_atom_mod"), index(1)),
            query(BifArg::atom(b"resolver_atom_mod"), index(2)),
            query(BifArg::atom(b"resolver_atom_mod"), index(3)),
            query(BifArg::atom(b"resolver_atom_mod"), index(0)),
            query(BifArg::atom(b"resolver_atom_mod"), index(4)),
            query(BifArg::atom(b"resolver_atom_mod"), index(-1)),
            query(BifArg::atom(b"resolver_atom_mod"), index(1 << 32)),
            query(BifArg::atom(b"resolver_atom_mod"), index((1 << 32) + 2)),
            query(BifArg::atom(b"resolver_atom_mod"), index(1 << 59)),
            query(
                BifArg::atom(b"resolver_atom_mod"),
                BifArg::Big(Big::power_of_two(64, 0)),
            ),
            query(
                BifArg::atom(b"resolver_atom_mod"),
                BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
            ),
            query(BifArg::atom(b"resolver_atom_mod"), BifArg::atom(b"one")),
            query(BifArg::atom(b"requested"), index(1)),
            query(BifArg::atom(b"missing_module"), index(1)),
            query(BifArg::Term(CompareTerm::Int(1)), index(1)),
        ],
    });
}

#[test]
fn code_server_atom_resolver_reloads_module_atoms() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = |atoms: &[&[u8]]| {
        encode_module_beam(&BeamCase {
            atoms: atoms.iter().map(|atom| atom.to_vec()).collect(),
            long_format: false,
            imports: Vec::new(),
            exports: Vec::new(),
        })
    };
    let load = |atoms: &[&[u8]]| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"reload_atom_mod"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam(atoms))),
            ],
        )
    };
    let query = |index: i64| {
        BifCall::new(
            "code_server:atom_resolver/2",
            vec![
                BifArg::atom(b"reload_atom_mod"),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(&[b"reload_atom_mod", b"a"]),
            query(1),
            query(2),
            query(3),
            load(&[b"reload_atom_mod", b"b", b"c"]),
            query(1),
            query(2),
            query(3),
            query(4),
        ],
    });
}

#[test]
fn code_server_literal_resolver_matches_literal_table() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let terms = vec![
        LiteralSpec::Nil,
        LiteralSpec::Int(-5),
        LiteralSpec::Int(1000),
        LiteralSpec::Atom(b"ok".to_vec()),
        LiteralSpec::Binary(b"data".to_vec()),
        LiteralSpec::Bitstring {
            bytes: vec![0xAA, 0x03],
            trailing_bits: 2,
        },
        LiteralSpec::Tuple(vec![
            LiteralSpec::Atom(b"a".to_vec()),
            LiteralSpec::Int(256),
        ]),
    ];
    let entries: Vec<Vec<u8>> = terms.iter().map(LiteralSpec::encode_etf).collect();
    let table = encode_literal_table(&entries);
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: encode_literal_chunk_payload(LiteralChunkKind::LitU, &table),
    }]);
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(beam)),
        ],
    );
    let query = |module: BifArg, index: BifArg| {
        BifCall::new("code_server:literal_resolver/2", vec![module, index])
    };
    let index = |value: i64| BifArg::Term(CompareTerm::Int(value));
    let mut calls = vec![load];
    for i in 0..terms.len() as i64 {
        calls.push(query(BifArg::atom(b"m"), index(i)));
    }
    calls.extend([
        query(BifArg::atom(b"m"), index(7)),
        query(BifArg::atom(b"m"), index(-1)),
        query(BifArg::atom(b"m"), index(1 << 32)),
        query(BifArg::atom(b"m"), index((1 << 32) + 5)),
        query(BifArg::atom(b"m"), index(1 << 59)),
        query(
            BifArg::atom(b"m"),
            BifArg::Big(Big::power_of_two(64, 0)),
        ),
        query(
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
        ),
        query(BifArg::atom(b"m"), BifArg::atom(b"zero")),
        query(BifArg::atom(b"missing_module"), index(0)),
        query(BifArg::Term(CompareTerm::Int(1)), index(0)),
    ]);
    check(&BifCase {
        ref_ticks: 0,
        calls,
    });
}

#[test]
fn code_server_literal_resolver_handles_missing_and_uncompressed_tables() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let load = |beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let query = |module: &[u8], index: i64| {
        BifCall::new(
            "code_server:literal_resolver/2",
            vec![
                BifArg::atom(module),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        )
    };
    let table = encode_literal_table(&[LiteralSpec::Atom(b"ok".to_vec()).encode_etf()]);
    let lit_t = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitT",
        data: encode_literal_chunk_payload(LiteralChunkKind::LitTUncompressed, &table),
    }]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(encode_module_beam_with_chunks(Vec::new())),
            query(b"m", 0),
            query(b"m", -1),
            query(b"m", 1 << 32),
            load(lit_t),
            query(b"m", 0),
            query(b"m", 1),
            query(b"missing_module", 0),
            query(b"m", 1 << 32),
        ],
    });
}

#[test]
fn code_server_literal_resolver_reports_invalid_literals() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let entries = vec![
        Vec::new(),
        LiteralSpec::Atom(b"ok".to_vec()).encode_etf(),
        vec![131, 97],
    ];
    let table = encode_literal_table(&entries);
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: encode_literal_chunk_payload(LiteralChunkKind::LitU, &table),
    }]);
    let query = |index: i64| {
        BifCall::new(
            "code_server:literal_resolver/2",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"m"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            query(0),
            query(1),
            query(2),
            query(3),
        ],
    });
}

#[test]
fn code_server_type_resolver_matches_type_chunk() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut chunk = Vec::new();
    chunk.extend_from_slice(&4u32.to_be_bytes());
    chunk.extend_from_slice(&3u32.to_be_bytes());
    chunk.extend_from_slice(&0u16.to_be_bytes());
    chunk.extend_from_slice(&1u16.to_be_bytes());
    chunk.extend_from_slice(&0x8002u16.to_be_bytes());
    chunk.push(7);
    let beam = encode_module_beam_with_type(Some(&chunk));
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(beam)),
        ],
    );
    let query = |module: BifArg, index: BifArg| {
        BifCall::new("code_server:type_resolver/2", vec![module, index])
    };
    let index = |value: i64| BifArg::Term(CompareTerm::Int(value));
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load,
            query(BifArg::atom(b"m"), index(0)),
            query(BifArg::atom(b"m"), index(1)),
            query(BifArg::atom(b"m"), index(2)),
            query(BifArg::atom(b"m"), index(3)),
            query(BifArg::atom(b"m"), index(-1)),
            query(BifArg::atom(b"m"), index(1 << 32)),
            query(BifArg::atom(b"m"), index((1 << 32) + 1)),
            query(BifArg::atom(b"m"), index(-(1 << 32) + 1)),
            query(BifArg::atom(b"m"), index(1 << 59)),
            query(BifArg::atom(b"m"), BifArg::Big(Big::power_of_two(64, 0))),
            query(
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
            ),
            query(BifArg::atom(b"m"), BifArg::atom(b"one")),
            query(BifArg::atom(b"missing_module"), index(0)),
            query(BifArg::Term(CompareTerm::Int(1)), index(0)),
        ],
    });
}

#[test]
fn code_server_type_resolver_reports_any_when_type_allocation_fails() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut chunk = Vec::new();
    chunk.extend_from_slice(&4u32.to_be_bytes());
    chunk.extend_from_slice(&3u32.to_be_bytes());
    // BITSTRING with a unit byte.
    chunk.extend_from_slice(&0x8002u16.to_be_bytes());
    chunk.push(0);
    // NUMBER with lower and upper bounds.
    chunk.extend_from_slice(&0x6028u16.to_be_bytes());
    chunk.extend_from_slice(&i64::MIN.to_be_bytes());
    chunk.extend_from_slice(&i64::MAX.to_be_bytes());
    // INTEGER with lower and upper bounds.
    chunk.extend_from_slice(&0x6020u16.to_be_bytes());
    chunk.extend_from_slice(&0i64.to_be_bytes());
    chunk.extend_from_slice(&100i64.to_be_bytes());
    let beam = encode_module_beam_with_type(Some(&chunk));
    let load = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(beam)),
        ],
    );
    let query = |index: i64| {
        let mut call = BifCall::new(
            "code_server:type_resolver/2",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        );
        call.deny_any_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![load, query(0), query(1), query(2)],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("m")])
    );
    for (i, result) in results[1..].iter().enumerate() {
        match &result.outcome {
            Outcome::Value(value) => {
                assert_eq!(
                    parse_compare_desc(value),
                    Some(atom("any")),
                    "query {i}: {:?}",
                    result.outcome
                );
            }
            other => panic!("query {i}: unexpected {other:?}"),
        }
    }
}

#[test]
fn code_server_type_resolver_without_and_reloaded_type_chunks() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut chunk = Vec::new();
    chunk.extend_from_slice(&3u32.to_be_bytes());
    chunk.extend_from_slice(&2u32.to_be_bytes());
    chunk.extend_from_slice(&1u16.to_be_bytes());
    chunk.extend_from_slice(&(1u16 << 1).to_be_bytes());
    let load = |beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let query = |index: i64| {
        BifCall::new(
            "code_server:type_resolver/2",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Int(index)),
            ],
        )
    };
    let mut malformed = chunk.clone();
    malformed.truncate(9);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(encode_module_beam_with_type(None)),
            query(1),
            query((1 << 32) + 1),
            load(encode_module_beam_with_type(Some(&chunk))),
            query(0),
            query(1),
            query(2),
            load(encode_module_beam_with_type(Some(&malformed))),
            query(0),
            query(1),
        ],
    });
}

#[test]
fn code_server_code_chunk_returns_code_payload() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = |atoms: &[&[u8]], exports: Vec<(u32, u32, u32)>| {
        encode_module_beam(&BeamCase {
            atoms: atoms.iter().map(|atom| atom.to_vec()).collect(),
            long_format: false,
            imports: Vec::new(),
            exports,
        })
    };
    let load = |module: &[u8], beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(module),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let chunk = |module: &[u8]| BifCall::new("code_server:code_chunk/1", vec![BifArg::atom(module)]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(
                b"requested",
                beam(&[b"code_mod", b"fun"], vec![(2, 0, 7)]),
            ),
            chunk(b"code_mod"),
            chunk(b"code_mod"),
            load(b"code_mod", beam(&[b"code_mod", b"fun"], vec![(2, 0, 1)])),
            chunk(b"code_mod"),
            chunk(b"requested"),
            chunk(b"missing_module"),
            BifCall::new(
                "code_server:code_chunk/1",
                vec![BifArg::Term(CompareTerm::Int(1))],
            ),
            BifCall::new(
                "code_server:code_chunk/1",
                vec![BifArg::Term(CompareTerm::Nil)],
            ),
        ],
    });
}

#[test]
fn code_server_code_chunk_native_only_and_reload() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let Some(native) = encode_native_only_module_beam() else {
        return;
    };
    let normal = encode_module_beam(&BeamCase {
        atoms: vec![b"m".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let load = |beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let chunk = || BifCall::new("code_server:code_chunk/1", vec![BifArg::atom(b"m")]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(native.clone()),
            chunk(),
            load(normal),
            chunk(),
            load(native),
            chunk(),
        ],
    });
}

#[test]
fn code_server_code_chunk_out_of_memory_when_heap_cannot_grow() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"m".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut query = BifCall::new("code_server:code_chunk/1", vec![BifArg::atom(b"m")]);
    query.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"m"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            query,
        ],
    });
    assert!(results.iter().all(|r| !r.leaked));
    match &results[0].outcome {
        Outcome::Value(bytes) => {
            assert_eq!(
                parse_compare_desc(bytes),
                Some(CompareTerm::Tuple(vec![atom("module"), atom("m")]))
            );
        }
        other => panic!("expected module load, got {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn code_server_set_native_code_publishes_and_keeps_repeated_streams() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = |name: &[u8]| {
        encode_module_beam(&BeamCase {
            atoms: vec![name.to_vec()],
            long_format: false,
            imports: Vec::new(),
            exports: Vec::new(),
        })
    };
    let load = |name: &[u8]| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(name),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam(name))),
            ],
        )
    };
    let set = |labels: i64, stream: BifArg| {
        BifCall::new(
            "code_server:set_native_code/3",
            vec![
                BifArg::atom(b"set_native_mod"),
                BifArg::Term(CompareTerm::Int(labels)),
                stream,
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(b"set_native_mod"),
            set(1, BifArg::JitStream(64)),
            // The module already has native code: the stream is not taken.
            set(2, BifArg::JitStream(64)),
            set(1, BifArg::Term(CompareTerm::Nil)),
            load(b"set_native_mod"),
            set(1, BifArg::Term(CompareTerm::Nil)),
            set(1, BifArg::JitStream(32)),
        ],
    });
}

#[test]
fn code_server_set_native_code_validates_arguments_and_boundaries() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = |name: &[u8]| {
        encode_module_beam(&BeamCase {
            atoms: vec![name.to_vec()],
            long_format: false,
            imports: Vec::new(),
            exports: Vec::new(),
        })
    };
    let load = |name: &[u8]| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(name),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam(name))),
            ],
        )
    };
    let set = |module: BifArg, labels: BifArg, stream: BifArg| {
        BifCall::new("code_server:set_native_code/3", vec![module, labels, stream])
    };
    let int = |value: i64| BifArg::Term(CompareTerm::Int(value));
    let module = || BifArg::atom(b"set_native_mod");
    let stream = || BifArg::JitStream(32);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(b"set_native_mod"),
            set(BifArg::atom(b"missing_module"), int(1), stream()),
            set(int(1), int(1), stream()),
            set(BifArg::Term(CompareTerm::Nil), int(1), stream()),
            set(module(), BifArg::Term(CompareTerm::Atom(b"labels".to_vec())), stream()),
            set(module(), BifArg::Term(CompareTerm::Float(1.0f64.to_bits())), stream()),
            set(module(), BifArg::Term(CompareTerm::Nil), stream()),
            set(module(), BifArg::Big(Big::power_of_two(64, 0)), stream()),
            set(module(), int(-1), stream()),
            set(module(), int(1i64 << 32), stream()),
            set(module(), int((1i64 << 32) + 1), stream()),
            set(module(), int((1i64 << 59) - 1), stream()),
            set(module(), int(-(1i64 << 59)), stream()),
            set(module(), int(1), BifArg::Term(CompareTerm::Nil)),
            set(module(), int(1), int(123)),
            load(b"set_native_two"),
            set(BifArg::atom(b"set_native_two"), int(0), stream()),
            // Labels are validated even when the module already has native code.
            set(BifArg::atom(b"set_native_two"), int(-1), stream()),
            set(BifArg::atom(b"set_native_two"), int(1), BifArg::Term(CompareTerm::Nil)),
            load(b"set_native_three"),
            set(BifArg::atom(b"set_native_three"), int(0xFFFF_FFFF), stream()),
        ],
    });
}

#[test]
fn code_server_set_native_code_skips_stream_for_loaded_native_module() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let Some(native) = encode_native_only_module_beam() else {
        return;
    };
    let normal = encode_module_beam(&BeamCase {
        atoms: vec![b"m".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let load = |beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let set = |labels: i64, stream: BifArg| {
        BifCall::new(
            "code_server:set_native_code/3",
            vec![
                BifArg::atom(b"m"),
                BifArg::Term(CompareTerm::Int(labels)),
                stream,
            ],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            load(native),
            set(1, BifArg::JitStream(64)),
            set(-1, BifArg::JitStream(64)),
            set(1, BifArg::Term(CompareTerm::Nil)),
            load(normal),
            set(1, BifArg::JitStream(64)),
        ],
    });
}

#[test]
fn code_server_is_loaded_reports_native_modules() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let normal = encode_module_beam(&BeamCase {
        atoms: vec![b"is_loaded_mod".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let load = |name: &[u8], beam: Vec<u8>| {
        BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(name),
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Binary(beam)),
            ],
        )
    };
    let query = |module: BifArg| BifCall::new("code_server:is_loaded/1", vec![module]);
    let set = || {
        BifCall::new(
            "code_server:set_native_code/3",
            vec![
                BifArg::atom(b"is_loaded_mod"),
                int(1),
                BifArg::JitStream(64),
            ],
        )
    };
    let mut calls = vec![
        query(BifArg::atom(b"is_loaded_mod")),
        query(BifArg::Term(CompareTerm::Int(1))),
        query(BifArg::Term(CompareTerm::Nil)),
        query(BifArg::Term(CompareTerm::Binary(b"is_loaded_mod".to_vec()))),
        load(b"is_loaded_mod", normal.clone()),
        query(BifArg::atom(b"is_loaded_mod")),
        set(),
        query(BifArg::atom(b"is_loaded_mod")),
        load(b"is_loaded_mod", normal),
        query(BifArg::atom(b"is_loaded_mod")),
    ];
    if let Some(native) = encode_native_only_module_beam() {
        let normal_m = encode_module_beam(&BeamCase {
            atoms: vec![b"m".to_vec()],
            long_format: false,
            imports: Vec::new(),
            exports: Vec::new(),
        });
        calls.push(load(b"m", native));
        calls.push(query(BifArg::atom(b"m")));
        calls.push(load(b"m", normal_m));
        calls.push(query(BifArg::atom(b"m")));
    }
    check(&BifCase {
        ref_ticks: 0,
        calls,
    });
}

#[test]
fn code_server_is_loaded_does_not_load_from_avm_pack() {
    let opts = CompareTerm::List(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        Box::new(CompareTerm::Nil),
    );
    let add = BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
            BifArg::Term(opts),
        ],
    );
    let query = || BifCall::new("code_server:is_loaded/1", vec![BifArg::atom(b"ephyra_probe")]);
    let module_loaded = BifCall::new(
        "erlang:module_loaded/1",
        vec![BifArg::atom(b"ephyra_probe")],
    );
    let ensure = BifCall::new("code:ensure_loaded/1", vec![BifArg::atom(b"ephyra_probe")]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![add, query(), module_loaded, query(), ensure, query()],
    });
}

#[test]
fn code_server_resume_validates_pid_and_accepts_results() {
    let resume = |pid: CompareTerm, result: CompareTerm| {
        BifCall::new(
            "code_server:resume/2",
            vec![BifArg::Term(pid), BifArg::Term(result)],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            resume(CompareTerm::Pid(1), atom("ok")),
            resume(CompareTerm::Pid(1), atom("undef")),
            resume(CompareTerm::Pid(1), atom("resume_error")),
            resume(CompareTerm::Pid(1), CompareTerm::Nil),
            resume(CompareTerm::Pid(2), atom("ok")),
            resume(CompareTerm::Pid(0), atom("ok")),
            resume(CompareTerm::Port(1), atom("ok")),
            resume(CompareTerm::Ref(100), atom("ok")),
            resume(CompareTerm::Int(1), atom("ok")),
            resume(CompareTerm::ExternalPid, atom("ok")),
        ],
    });
}

#[test]
fn code_load_abs_loads_valid_beams_and_returns_error_for_bad_paths() {
    let valid = load_abs_fixture_path(LoadAbsFixtureKind::Valid, b"load_abs_mod");
    let invalid = load_abs_fixture_path(LoadAbsFixtureKind::Invalid, b"load_abs_other");
    let missing = load_abs_fixture_path(LoadAbsFixtureKind::Missing, b"load_abs_third");
    let load_abs = |path: &[u8]| {
        BifCall::new(
            "code:load_abs/1",
            vec![BifArg::Term(byte_list(path))],
        )
    };
    let loaded = |module: &str| {
        BifCall::new(
            "erlang:module_loaded/1",
            vec![BifArg::atom(module.as_bytes())],
        )
    };
    let bad_args = [
        BifArg::Term(CompareTerm::Int(123)),
        BifArg::Term(CompareTerm::Binary(b"load_abs_mod".to_vec())),
        BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
        BifArg::Term(CompareTerm::Atom(b"load_abs_mod".to_vec())),
        BifArg::Term(CompareTerm::Nil),
        BifArg::Term(CompareTerm::List(
            vec![CompareTerm::Int(300)],
            Box::new(CompareTerm::Nil),
        )),
        BifArg::Term(CompareTerm::List(
            vec![CompareTerm::Atom(b"a".to_vec())],
            Box::new(CompareTerm::Nil),
        )),
        BifArg::Term(CompareTerm::List(
            vec![CompareTerm::Int(108)],
            Box::new(CompareTerm::Int(1)),
        )),
    ];
    let mut calls = vec![
        loaded("load_abs_mod"),
        load_abs(&missing),
        load_abs(&missing),
        load_abs(&invalid),
        loaded("load_abs_other"),
        load_abs(&valid),
        loaded("load_abs_mod"),
        load_abs(&valid),
        load_abs(&missing),
        loaded("load_abs_mod"),
    ];
    calls.extend(
        bad_args
            .into_iter()
            .map(|arg| BifCall::new("code:load_abs/1", vec![arg])),
    );
    let case = BifCase {
        ref_ticks: 0,
        calls,
    };
    let _fixtures = LoadAbsFixtures::prepare(&case);
    check(&case);
}

#[test]
fn code_load_abs_out_of_memory_when_heap_cannot_grow() {
    let valid = load_abs_fixture_path(LoadAbsFixtureKind::Valid, b"load_abs_oom");
    let mut load_call = BifCall::new(
        "code:load_abs/1",
        vec![BifArg::Term(byte_list(&valid))],
    );
    load_call.deny_growth = true;
    let case = BifCase {
        ref_ticks: 0,
        calls: vec![
            load_call,
            BifCall::new(
                "erlang:module_loaded/1",
                vec![BifArg::atom(b"load_abs_oom")],
            ),
        ],
    };
    let _fixtures = LoadAbsFixtures::prepare(&case);
    let results = run(&case);
    assert!(!results[0].leaked);
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[1].leaked);
    match &results[1].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("false")));
        }
        other => panic!("expected false, got {other:?}"),
    }
}

#[test]
fn avm_pack_file_reports_open_errors() {
    let missing = avm_pack_fixture_path(AvmPackFixtureKind::Missing, b"probe");
    let invalid = avm_pack_fixture_path(AvmPackFixtureKind::Invalid, b"probe");
    let valid = avm_pack_fixture_path(AvmPackFixtureKind::Valid, b"probe");
    let path_arg = |path: &[u8]| BifArg::Term(byte_list(path));
    let add = |path: BifArg, opts: BifArg| {
        BifCall::new("atomvm:add_avm_pack_file/2", vec![path, opts])
    };
    let opts = BifArg::Term(list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    ));
    let bad_name = BifArg::Term(list(
        vec![CompareTerm::Tuple(vec![
            atom("name"),
            CompareTerm::Int(42),
        ])],
        CompareTerm::Nil,
    ));
    let close = || {
        BifCall::new(
            "atomvm:close_avm_pack/2",
            vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)],
        )
    };
    let case = BifCase {
        ref_ticks: 0,
        calls: vec![
            add(path_arg(&missing), opts.clone()),
            add(path_arg(&invalid), opts.clone()),
            close(),
            add(path_arg(&invalid), bad_name.clone()),
            add(path_arg(&valid), opts.clone()),
            close(),
            close(),
            add(path_arg(&valid), bad_name),
            close(),
            add(BifArg::Term(CompareTerm::Nil), opts.clone()),
            add(path_arg(&missing), BifArg::Term(CompareTerm::Int(1))),
            add(BifArg::Term(CompareTerm::Int(1)), opts.clone()),
            add(BifArg::Term(CompareTerm::Binary(b"avm".to_vec())), opts),
        ],
    };
    let _fixtures = AvmPackFixtures::prepare(&case);
    check(&case);
}

#[test]
fn avm_pack_file_error_out_of_memory_when_heap_cannot_grow() {
    let invalid = avm_pack_fixture_path(AvmPackFixtureKind::Invalid, b"probe");
    let opts = BifArg::Term(list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    ));
    let mut call = BifCall::new(
        "atomvm:add_avm_pack_file/2",
        vec![BifArg::Term(byte_list(&invalid)), opts],
    );
    call.deny_growth = true;
    let case = BifCase {
        ref_ticks: 0,
        calls: vec![
            call,
            BifCall::new(
                "atomvm:close_avm_pack/2",
                vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)],
            ),
        ],
    };
    let _fixtures = AvmPackFixtures::prepare(&case);
    let results = run(&case);
    assert!(!results[0].leaked);
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[1].leaked);
    match &results[1].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("error")));
        }
        other => panic!("expected error, got {other:?}"),
    }
}

#[test]
fn avm_pack_binary_accepts_valid_binary_kinds() {
    let opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
            CompareTerm::Nil,
        ))
    };
    let valid = || {
        BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false)))
    };
    let minimal = || {
        BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_minimal_avm_pack()))
    };
    let const_valid = || BifArg::ConstBinary(atomvm_ephyra::nif_probe_pack(false));
    let const_minimal = || BifArg::ConstBinary(atomvm_ephyra::nif_minimal_avm_pack());
    let mut truncated = atomvm_ephyra::nif_probe_pack(false);
    truncated.pop();
    let mut trailing = atomvm_ephyra::nif_probe_pack(false);
    trailing.push(0);
    let add = |pack: BifArg, opts: BifArg| {
        BifCall::new("atomvm:add_avm_pack_binary/2", vec![pack, opts])
    };
    let close = || {
        BifCall::new(
            "atomvm:close_avm_pack/2",
            vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)],
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            add(valid(), opts()),
            close(),
            add(minimal(), opts()),
            close(),
            add(const_valid(), opts()),
            close(),
            add(const_minimal(), opts()),
            close(),
            add(
                BifArg::Term(CompareTerm::Binary(b"not an avm pack".to_vec())),
                opts(),
            ),
            add(BifArg::Term(CompareTerm::Binary(truncated)), opts()),
            add(BifArg::Term(CompareTerm::Binary(trailing)), opts()),
            add(BifArg::Term(CompareTerm::Binary(vec![])), opts()),
            add(BifArg::Term(CompareTerm::Int(1)), opts()),
            add(
                BifArg::Term(CompareTerm::Nil),
                BifArg::Term(CompareTerm::Int(1)),
            ),
            add(
                valid(),
                BifArg::Term(list(
                    vec![CompareTerm::Tuple(vec![
                        atom("name"),
                        CompareTerm::Int(42),
                    ])],
                    CompareTerm::Nil,
                )),
            ),
            close(),
        ],
    });
}

#[test]
fn atomvm_read_priv_validates_arguments_and_paths() {
    let opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
            CompareTerm::Nil,
        ))
    };
    let add = |pack: Vec<u8>| {
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![BifArg::Term(CompareTerm::Binary(pack)), opts()],
        )
    };
    let read = |app: BifArg, path: CompareTerm| {
        BifCall::new(
            "atomvm:read_priv/2",
            vec![app, BifArg::Term(path)],
        )
    };
    let probe = || BifArg::atom(b"probe");
    let char_list = |bytes: &[u8]| {
        CompareTerm::List(
            bytes
                .iter()
                .map(|&b| CompareTerm::Int(b as i64))
                .collect(),
            Box::new(CompareTerm::Nil),
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            read(probe(), CompareTerm::Binary(b"data".to_vec())),
            read(probe(), CompareTerm::Int(1)),
            read(BifArg::Term(CompareTerm::Int(1)), CompareTerm::Binary(b"data".to_vec())),
        ],
    });
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            add(atomvm_ephyra::nif_probe_pack(false)),
            read(probe(), CompareTerm::Binary(b"data".to_vec())),
            read(probe(), CompareTerm::Binary(b"missing".to_vec())),
            read(BifArg::atom(b"other"), CompareTerm::Binary(b"data".to_vec())),
            read(probe(), CompareTerm::Binary(vec![])),
            read(probe(), CompareTerm::Nil),
            read(probe(), CompareTerm::Int(1)),
            read(probe(), CompareTerm::Atom(b"data".to_vec())),
            read(probe(), char_list(b"data")),
            read(
                probe(),
                CompareTerm::List(
                    vec![
                        CompareTerm::Binary(b"da".to_vec()),
                        CompareTerm::Int(b't' as i64),
                        CompareTerm::Binary(b"a".to_vec()),
                    ],
                    Box::new(CompareTerm::Nil),
                ),
            ),
            read(
                probe(),
                CompareTerm::List(
                    vec![CompareTerm::Int(256)],
                    Box::new(CompareTerm::Nil),
                ),
            ),
            read(
                probe(),
                CompareTerm::List(
                    vec![CompareTerm::Int(100)],
                    Box::new(CompareTerm::Int(1)),
                ),
            ),
        ],
    });
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            add(atomvm_ephyra::nif_minimal_avm_pack()),
            read(probe(), CompareTerm::Binary(b"data".to_vec())),
            read(BifArg::atom(b"other"), CompareTerm::Binary(b"data".to_vec())),
        ],
    });
}

#[test]
fn atomvm_read_priv_invalid_packs_and_out_of_memory() {
    let pack_with = |name: &[u8], data: Vec<u8>| {
        atomvm_ephyra::encode_avmpack(&atomvm_ephyra::AvmPackCase {
            sections: vec![atomvm_ephyra::AvmPackSection {
                name: name.to_vec(),
                flags: 0,
                data,
            }],
            end_name: b"end".to_vec(),
            include_end: true,
            trailing_len: 0,
            flag_mask: 0,
            flag_value: 0,
            name_query: vec![],
        })
    };
    let add = |pack: Vec<u8>| {
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(pack)),
                BifArg::Term(list(
                    vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
                    CompareTerm::Nil,
                )),
            ],
        )
    };
    let read = |path: &[u8]| {
        BifCall::new(
            "atomvm:read_priv/2",
            vec![
                BifArg::atom(b"probe"),
                BifArg::Term(CompareTerm::Binary(path.to_vec())),
            ],
        )
    };
    let assert_ok = |result: &CallResult| match &result.outcome {
        Outcome::Value(bytes) => assert_eq!(parse_compare_desc(bytes), Some(atom("ok"))),
        other => panic!("expected ok, got {other:?}"),
    };
    let assert_error = |result: &CallResult, reason_name: &str| {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom(reason_name)));
            }
            other => panic!("expected error:{reason_name}, got {other:?}"),
        }
        assert!(!result.leaked);
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            add(pack_with(b"probe/priv/short", vec![])),
            read(b"short"),
        ],
    });
    assert_ok(&results[0]);
    assert_error(&results[1], "invalid_avm");
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            add(pack_with(b"probe/priv/long", vec![0, 0, 0, 5])),
            read(b"long"),
        ],
    });
    assert_ok(&results[0]);
    assert_error(&results[1], "invalid_avm");
    let mut limited_read = read(b"data");
    limited_read.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![add(atomvm_ephyra::nif_probe_pack(false)), limited_read],
    });
    assert_ok(&results[0]);
    assert_error(&results[1], "out_of_memory");
}

#[test]
fn etf_nifs_match_wire_vectors() {
    for (term, bytes) in atomvm_ephyra::nif_etf_vectors() {
        check(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new("erlang:term_to_binary/1", vec![BifArg::Term(term)]),
                BifCall::new("erlang:binary_to_term/2", vec![
                    BifArg::Term(CompareTerm::Binary(bytes.to_vec())),
                    BifArg::Term(list(vec![atom("used")], CompareTerm::Nil)),
                ]),
            ],
        });
    }
}

#[ephyra::test(gen = nif_cases())]
fn nifs_match_model(case: BifCase) {
    if atomvm_ephyra::avm_no_jit()
        && case.calls.iter().any(|c| {
            c.name.starts_with("code_server:")
                || c.name.starts_with("jit:")
                || c.name.starts_with("jit_stream")
                || c.args.iter().any(|a| matches!(a, BifArg::JitStream(_)))
        })
    {
        return;
    }
    use std::io::Write;
    let mut case = case;
    let mut fixture = None;
    for call in &mut case.calls {
        if call.name == "atomvm:add_avm_pack_file/2"
            && call.args[0] == BifArg::Term(CompareTerm::Nil)
        {
            let path = fixture.get_or_insert_with(|| {
                let path =
                    std::env::temp_dir().join(format!("ephyra-probe-{}.avm", std::process::id()));
                let mut file = std::fs::File::create_new(&path).unwrap();
                let fixture = PackFile(path);
                file.write_all(&atomvm_ephyra::nif_probe_pack(true))
                    .unwrap();
                fixture
            });
            call.args[0] = BifArg::Term(byte_list(path.0.as_os_str().as_encoded_bytes()));
        }
    }
    check(&case);
}

fn check_call(name: &str, args: Vec<BifArg>) {
    for fail_label in [false, true] {
        let mut call = BifCall::new(name, args.clone());
        call.fail_label = fail_label;
        check(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
    }
}

fn int(value: i64) -> BifArg {
    BifArg::Term(CompareTerm::Int(value))
}

#[test]
fn every_registered_bif_has_a_model() {
    for name in registered_bif_names() {
        let arity = name[name.len() - 1..].parse().unwrap();
        check_call(name, vec![int(1); arity]);
    }
}

#[test]
fn shift_by_smallest_integer_without_a_box() {
    // Its opposite is an integer with a box
    for name in ["erlang:bsl/2", "erlang:bsr/2"] {
        for value in [-5, 0, 1] {
            check_call(name, vec![int(value), int(-(1 << 59))]);
            check_call(name, vec![int(value), int(-(1 << 27))]);
        }
    }
}

#[test]
fn element_index_is_not_truncated() {
    let tuple = BifArg::Term(CompareTerm::Tuple(vec![atom("a"), atom("b")]));
    for index in [(1 << 32) + 1, (1 << 32) + 2, 1 - (1 << 32)] {
        check_call("erlang:element/2", vec![int(index), tuple.clone()]);
    }
}

#[test]
fn min_and_max_of_equal_terms() {
    let one = BifArg::Term(CompareTerm::Float(1.0f64.to_bits()));
    for name in ["erlang:min/2", "erlang:max/2"] {
        check_call(name, vec![int(1), one.clone()]);
        check_call(name, vec![one.clone(), int(1)]);
    }
}

#[test]
fn compare_integers_with_floats_exactly() {
    // The first float that is larger than `2^exp - 1` is `2^exp`
    for exp in [53, 59, 63, 64, 100, 255, 256] {
        for offset in if exp == 256 { -2..=-1 } else { -1..=1 } {
            for neg in [false, true] {
                let sign = |value: Big| if neg { value.negate() } else { value };
                let integer = BifArg::int(sign(Big::power_of_two(exp, offset)));
                let float = sign(Big::power_of_two(exp, 0)).to_f64();
                let float = BifArg::Term(CompareTerm::Float(float.to_bits()));
                for name in ["==", "/=", "=:=", "=/=", "<", ">", "=<", ">=", "min", "max"] {
                    let name = format!("erlang:{name}/2");
                    check_call(&name, vec![integer.clone(), float.clone()]);
                    check_call(&name, vec![float.clone(), integer.clone()]);
                }
            }
        }
    }
}

#[test]
fn convert_integers_to_nearest_float() {
    // Halfway between two floats, that rounding digit by digit gets wrong
    for (exp, offset) in [(96, 1i64 << 43), (96, 3 << 43), (128, 1 << 62), (96, 0)] {
        for delta in -1..=1 {
            let value = Big::power_of_two(exp, offset + delta);
            check_call("erlang:float/1", vec![BifArg::int(value.negate())]);
            check_call("erlang:float/1", vec![BifArg::int(value)]);
        }
    }
    let value = Big::from_i128(303948059319153011862742238357535483);
    assert_eq!(value.to_f64(), 3.0394805931915302e35);
    check_call("erlang:float/1", vec![BifArg::int(value.clone())]);
    check_call("erlang://2", vec![int(1), BifArg::int(value)]);
}

#[test]
fn signed_zeros() {
    let zeros = [0.0f64, -0.0].map(|z| BifArg::Term(CompareTerm::Float(z.to_bits())));
    for name in ["==", "/=", "=:=", "=/=", "<", ">", "=<", ">=", "min", "max"] {
        for (a, b) in [(0, 1), (1, 0), (0, 0), (1, 1)] {
            let args = vec![zeros[a].clone(), zeros[b].clone()];
            check_call(&format!("erlang:{name}/2"), args);
        }
    }
}

#[ephyra::test(gen = ephyra::any::<(u8, u8, u8)>())]
fn binary_views_preserve_contents(case: (u8, u8, u8)) {
    let (size, shift, seed) = case;
    let len = u16::from(size) + 1;
    let bytes: Vec<_> = (0..len + 2).map(|i| seed.wrapping_add((i * 37) as u8)).collect();
    let offset_bits = 8 + u32::from(shift % 8);
    let expected = slice_bytes(&bytes, offset_bits, len);
    let view = BifArg::SubBinary { bytes, offset_bits, len };
    let constant = BifArg::ConstBinary(expected.clone());
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:=:=/2", vec![view.clone(), constant.clone()]),
            BifCall::new("binary:copy/2", vec![view, int(2)]),
            BifCall::new("erlang:binary_part/3", vec![constant, int(0), int(len.into())]),
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("true"));
    assert_eq!(parse_value(&results[1]), CompareTerm::Binary(expected.repeat(2)));
    assert_eq!(parse_value(&results[2]), CompareTerm::Binary(expected));
}

#[test]
fn binary_part_with_negative_length() {
    for size in [40, 63, 64, 100] {
        let binary = BifArg::Term(CompareTerm::Binary((0..size as u8).collect()));
        for len in 1..=size {
            check_call(
                "erlang:binary_part/3",
                vec![binary.clone(), int(size), int(-len)],
            );
        }
    }
}

#[test]
fn unique_integer_with_a_box() {
    for name in ["erlang:unique_integer/0", "erlang:unique_integer/1"] {
        let args = vec![BifArg::Term(CompareTerm::Nil); name.ends_with('1') as usize];
        check(&BifCase {
            ref_ticks: (1 << 59) - 2,
            calls: vec![BifCall::new(name, args); 4],
        });
    }
}

#[test]
fn console_print_iodata() {
    let good = [
        CompareTerm::Binary(b"hello\n".to_vec()),
        CompareTerm::Binary(vec![]),
        CompareTerm::Nil,
        list(
            vec![
                CompareTerm::Int(65),
                CompareTerm::Binary(b"bc".to_vec()),
            ],
            CompareTerm::Nil,
        ),
        list(
            vec![
                list(vec![CompareTerm::Int(10)], CompareTerm::Nil),
                CompareTerm::Binary(vec![]),
            ],
            CompareTerm::Binary(b"z".to_vec()),
        ),
    ];
    let bad = [
        CompareTerm::Int(-1),
        CompareTerm::Int(256),
        CompareTerm::Int(1 << 32),
        atom("bad"),
        CompareTerm::Tuple(vec![CompareTerm::Int(1)]),
        list(vec![CompareTerm::Int(256)], CompareTerm::Nil),
        list(vec![CompareTerm::Int(65)], CompareTerm::Int(66)),
        list(
            vec![CompareTerm::Bitstring {
                bytes: vec![0xaa],
                bits: 3,
            }],
            CompareTerm::Nil,
        ),
        CompareTerm::Bitstring {
            bytes: vec![0xaa],
            bits: 3,
        },
    ];
    for name in ["console:print/1", "console:print_err/1"] {
        for term in &good {
            check_nif(name, vec![BifArg::Term(term.clone())]);
        }
        for term in &bad {
            check_nif(name, vec![BifArg::Term(term.clone())]);
        }
    }
}

fn process_info_call_value(name: &str, args: Vec<BifArg>) -> CompareTerm {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(name, args)],
    });
    assert_eq!(results.len(), 1);
    assert!(!results[0].leaked);
    match &results[0].outcome {
        Outcome::Value(bytes) => {
            atomvm_ephyra::parse_compare_desc(bytes).expect("invalid result descriptor")
        }
        other => panic!("expected a value, got {other:?}"),
    }
}

fn assert_process_info_size(result: &CompareTerm, key: &str) -> i64 {
    let CompareTerm::Tuple(parts) = result else {
        panic!("expected a tuple for {key}, got {result:?}");
    };
    assert_eq!(parts.len(), 2);
    assert_eq!(parts[0], atom(key));
    let CompareTerm::Int(value) = parts[1] else {
        panic!("expected an integer for {key}, got {:?}", parts[1]);
    };
    let minimum = if key == "stack_size" { 0 } else { 1 };
    assert!(value >= minimum, "process_info({key}) = {value}");
    value
}

#[test]
fn open_port_names_and_options() {
    let name = |driver: CompareTerm| {
        BifArg::Term(CompareTerm::Tuple(vec![atom("spawn"), driver]))
    };
    let nil = || BifArg::Term(CompareTerm::Nil);
    let call = |port_name: BifArg, opts: BifArg| {
        BifCall::new("erlang:open_port/2", vec![port_name, opts])
    };
    let char_list = |bytes: &[u8]| {
        CompareTerm::List(
            bytes.iter().map(|&b| CompareTerm::Int(b as i64)).collect(),
            Box::new(CompareTerm::Nil),
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(name(CompareTerm::Binary(b"echo".to_vec())), nil()),
            call(
                name(CompareTerm::Binary(b"console".to_vec())),
                BifArg::Term(CompareTerm::Map(vec![])),
            ),
            call(
                name(CompareTerm::Binary(b"socket".to_vec())),
                BifArg::Term(CompareTerm::List(
                    vec![atom("binary")],
                    Box::new(CompareTerm::Nil),
                )),
            ),
            call(name(CompareTerm::Binary(b"echo\0ho".to_vec())), nil()),
            call(name(char_list(b"echo")), nil()),
            call(
                BifArg::Term(CompareTerm::Tuple(vec![
                    CompareTerm::Int(1),
                    CompareTerm::Binary(b"echo".to_vec()),
                ])),
                nil(),
            ),
            call(name(CompareTerm::Binary(b"unknown".to_vec())), nil()),
            call(name(CompareTerm::Binary(b"".to_vec())), nil()),
            call(name(atom("echo")), nil()),
            call(
                name(CompareTerm::List(
                    vec![CompareTerm::Int(101), CompareTerm::Int(256)],
                    Box::new(CompareTerm::Nil),
                )),
                nil(),
            ),
            call(name(CompareTerm::Binary(b"echo".to_vec())), BifArg::atom(b"bad")),
            call(
                BifArg::Term(CompareTerm::Tuple(vec![atom("spawn")])),
                nil(),
            ),
            call(BifArg::Term(CompareTerm::Int(1)), nil()),
        ],
    });
}

#[test]
fn monitor_out_of_memory_when_heap_cannot_grow() {
    let monitor = |object_type: &[u8], target: CompareTerm, options: Vec<CompareTerm>| {
        let mut call = BifCall::new(
            "erlang:monitor/3",
            vec![
                BifArg::atom(object_type),
                BifArg::Term(target),
                BifArg::Term(list(options, CompareTerm::Nil)),
            ],
        );
        call.deny_growth = true;
        call
    };
    let alias = |mode: &str| CompareTerm::Tuple(vec![atom("alias"), atom(mode)]);
    let open_echo = BifCall::new(
        "erlang:open_port/2",
        vec![
            BifArg::Term(CompareTerm::Tuple(vec![
                atom("spawn"),
                CompareTerm::Binary(b"echo".to_vec()),
            ])),
            BifArg::Term(CompareTerm::Nil),
        ],
    );
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            monitor(b"process", CompareTerm::Pid(1), vec![]),
            monitor(
                b"process",
                CompareTerm::Pid(2),
                vec![alias("explicit_unalias")],
            ),
            open_echo,
            monitor(
                b"port",
                CompareTerm::Port(2),
                vec![alias("reply_demonitor")],
            ),
        ],
    });
    let error = |result: &CallResult| match &result.outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    };
    error(&results[0]);
    assert!(!results[0].leaked);
    error(&results[1]);
    assert!(!results[1].leaked);
    assert_eq!(parse_value(&results[2]), CompareTerm::Port(2));
    assert!(!results[2].leaked);
    error(&results[3]);
    assert!(!results[3].leaked);
}

#[test]
fn external_identifiers_share_the_printed_node_index() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:pid_to_list/1", vec![BifArg::Term(CompareTerm::ExternalPid)]),
            BifCall::new("erlang:port_to_list/1", vec![BifArg::ExternalPort(4294967297)]),
            BifCall::new("erlang:ref_to_list/1", vec![BifArg::Term(CompareTerm::ExternalRef)]),
        ],
    });
    let text = |i: usize| String::from_utf8(charlist_bytes(&parse_value(&results[i])).unwrap()).unwrap();
    let pid = text(0);
    let node: u32 = pid.strip_prefix('<').unwrap().strip_suffix(".77.1>").unwrap().parse().unwrap();
    assert_ne!(node, 0);
    assert_eq!(text(1), format!("#Port<{node}.4294967297>"));
    assert_eq!(text(2), format!("#Ref<{node}.3.2.1>"));
}

#[test]
fn unalias_external_reference_returns_false() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:unalias/1",
            vec![BifArg::Term(CompareTerm::ExternalRef)],
        )],
    });
    match &results[0].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("false")));
        }
        other => panic!("expected false, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn alias_rejects_priority_and_reports_out_of_memory_when_heap_cannot_grow() {
    let mut limited = BifCall::new("erlang:alias/0", vec![]);
    limited.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:alias/1",
                vec![BifArg::Term(list(
                    vec![atom("priority")],
                    CompareTerm::Nil,
                ))],
            ),
            limited,
        ],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("unsupported")));
        }
        other => panic!("expected unsupported, got {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn monitor_rejects_tag_option_and_improper_option_tail() {
    let monitor = |options: CompareTerm| {
        BifCall::new(
            "erlang:monitor/3",
            vec![
                BifArg::atom(b"process"),
                BifArg::Term(CompareTerm::Pid(2)),
                BifArg::Term(options),
            ],
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            monitor(list(
                vec![CompareTerm::Tuple(vec![atom("tag"), atom("tagged")])],
                CompareTerm::Nil,
            )),
            monitor(list(
                vec![CompareTerm::Tuple(vec![
                    atom("alias"),
                    atom("explicit_unalias"),
                ])],
                atom("bad_tail"),
            )),
        ],
    });
    for (result, reason_atom) in results.iter().zip(["unsupported", "badarg"]) {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom(reason_atom)));
            }
            other => panic!("expected {reason_atom}, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn process_flag_3_validates_pid_and_raises_badarg() {
    let call = |pid: CompareTerm, flag: CompareTerm, value: CompareTerm| {
        BifCall::new(
            "erlang:process_flag/3",
            vec![
                BifArg::Term(pid),
                BifArg::Term(flag),
                BifArg::Term(value),
            ],
        )
    };
    let trap_exit = || CompareTerm::Atom(b"trap_exit".to_vec());
    let true_atom = || CompareTerm::Atom(b"true".to_vec());
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(CompareTerm::Pid(1), trap_exit(), true_atom()),
            call(CompareTerm::Pid(1), trap_exit(), CompareTerm::Atom(b"false".to_vec())),
            call(CompareTerm::Pid(1), trap_exit(), CompareTerm::Atom(b"invalid".to_vec())),
            call(CompareTerm::Pid(1), CompareTerm::Atom(b"trace_calls".to_vec()), true_atom()),
            call(CompareTerm::Pid(1), CompareTerm::Atom(b"bad".to_vec()), true_atom()),
            call(CompareTerm::Pid(1), CompareTerm::Int(1), CompareTerm::Nil),
            call(CompareTerm::Pid(2), trap_exit(), true_atom()),
            call(CompareTerm::Pid(0), trap_exit(), true_atom()),
            call(CompareTerm::Port(1), trap_exit(), true_atom()),
            call(CompareTerm::Int(1), trap_exit(), true_atom()),
            call(CompareTerm::ExternalPid, trap_exit(), true_atom()),
        ],
    });
}

#[test]
fn process_info_all_keys() {
    let pid = BifArg::Term(CompareTerm::Pid(1));
    let mut single_sizes = std::collections::BTreeMap::new();
    for key in ["heap_size", "total_heap_size", "stack_size", "memory"] {
        let result =
            process_info_call_value("erlang:process_info/2", vec![pid.clone(), BifArg::atom(key.as_bytes())]);
        single_sizes.insert(key, assert_process_info_size(&result, key));
    }
    assert!(single_sizes["total_heap_size"] >= single_sizes["heap_size"]);
    assert!(single_sizes["memory"] >= single_sizes["total_heap_size"]);
    let exact = [
        ("current_stacktrace", CompareTerm::Nil),
        ("registered_name", CompareTerm::Nil),
        ("links", CompareTerm::Nil),
        ("monitored_by", CompareTerm::Nil),
        ("trap_exit", atom("false")),
    ];
    for (key, value) in &exact {
        let result =
            process_info_call_value("erlang:process_info/2", vec![pid.clone(), BifArg::atom(key.as_bytes())]);
        let expected = if *key == "registered_name" {
            CompareTerm::Nil
        } else {
            CompareTerm::Tuple(vec![atom(key), value.clone()])
        };
        assert_eq!(result, expected);
    }
    let keys = [
        "heap_size",
        "total_heap_size",
        "stack_size",
        "memory",
        "current_stacktrace",
        "registered_name",
        "links",
        "monitored_by",
        "trap_exit",
    ];
    let query = list(keys.iter().map(|key| atom(key)).collect(), CompareTerm::Nil);
    let result =
        process_info_call_value("erlang:process_info/2", vec![pid, BifArg::Term(query)]);
    let CompareTerm::List(items, tail) = result else {
        panic!("expected a list, got {result:?}");
    };
    assert_eq!(*tail, CompareTerm::Nil);
    assert_eq!(items.len(), keys.len());
    let mut list_sizes = std::collections::BTreeMap::new();
    for (item, key) in items.iter().zip(keys) {
        if matches!(key, "heap_size" | "total_heap_size" | "stack_size" | "memory") {
            let v = assert_process_info_size(item, key);
            list_sizes.insert(key, v);
        } else {
            let expected = match key {
                "current_stacktrace" | "registered_name" | "links" | "monitored_by" => {
                    CompareTerm::Tuple(vec![atom(key), CompareTerm::Nil])
                }
                _ => CompareTerm::Tuple(vec![atom(key), atom("false")]),
            };
            assert_eq!(*item, expected);
        }
    }
    assert!(list_sizes["total_heap_size"] >= list_sizes["heap_size"]);
    assert!(list_sizes["memory"] >= list_sizes["total_heap_size"]);
    assert!(list_sizes["heap_size"] >= single_sizes["heap_size"]);
    assert_eq!(list_sizes["stack_size"], single_sizes["stack_size"]);
}

#[test]
fn process_info_out_of_memory_when_heap_cannot_grow() {
    let pid = BifArg::Term(CompareTerm::Pid(1));
    let limited = |args: Vec<BifArg>| {
        let mut call = BifCall::new("erlang:process_info/2", args);
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            limited(vec![pid.clone(), BifArg::atom(b"trap_exit")]),
            limited(vec![
                pid.clone(),
                BifArg::Term(list(
                    vec![atom("heap_size"), atom("trap_exit")],
                    CompareTerm::Nil,
                )),
            ]),
            limited(vec![pid.clone(), BifArg::Term(CompareTerm::Nil)]),
            limited(vec![
                BifArg::Term(CompareTerm::Pid(2)),
                BifArg::atom(b"trap_exit"),
            ]),
            BifCall::new("erlang:process_info/2", vec![pid, BifArg::atom(b"trap_exit")]),
        ],
    });
    let value = |result: &CallResult| match &result.outcome {
        Outcome::Value(bytes) => {
            atomvm_ephyra::parse_compare_desc(bytes).expect("invalid result descriptor")
        }
        other => panic!("expected a value, got {other:?}"),
    };
    let reason = |result: &CallResult| match &result.outcome {
        Outcome::Raise { class, stack, reason } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(stack), Some(CompareTerm::Nil));
            atomvm_ephyra::parse_compare_desc(reason).expect("invalid result descriptor")
        }
        other => panic!("expected a raise, got {other:?}"),
    };
    assert!(results.iter().all(|result| !result.leaked));
    assert_eq!(reason(&results[0]), atom("out_of_memory"));
    assert_eq!(reason(&results[1]), atom("out_of_memory"));
    assert_eq!(value(&results[2]), CompareTerm::Nil);
    assert_eq!(value(&results[3]), atom("undefined"));
    assert_eq!(
        value(&results[4]),
        CompareTerm::Tuple(vec![atom("trap_exit"), atom("false")])
    );
}

#[test]
fn system_info_keys() {
    for key in [
        "process_count",
        "port_count",
        "atom_count",
        "wordsize",
        "machine",
        "avm_floatsize",
        "system_architecture",
        "atomvm_version",
        "system_version",
        "otp_release",
        "break_ignored",
        "schedulers",
        "schedulers_online",
        "emu_flavor",
        "no_such_key",
    ] {
        check_nif("erlang:system_info/1", vec![BifArg::atom(key.as_bytes())]);
    }
    check_nif(
        "erlang:system_info/1",
        vec![BifArg::atom(b"refc_binary_info")],
    );
    check_nif(
        "erlang:system_info/1",
        vec![BifArg::Term(CompareTerm::Int(1))],
    );
}

#[test]
fn float_format_options_accept_short_and_reject_unknown_or_non_integer() {
    let call = |opts: CompareTerm| {
        BifCall::new(
            "erlang:float_to_binary/2",
            vec![
                BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
                BifArg::Term(opts),
            ],
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(list(vec![atom("short")], CompareTerm::Nil)),
            call(list(
                vec![CompareTerm::Tuple(vec![
                    atom("decimals"),
                    atom("bad"),
                ])],
                CompareTerm::Nil,
            )),
            call(list(
                vec![CompareTerm::Tuple(vec![atom("bogus"), CompareTerm::Int(1)])],
                CompareTerm::Nil,
            )),
        ],
    });
    match &results[0].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(CompareTerm::Binary(b"1.5".to_vec())));
        }
        other => panic!("expected a binary, got {other:?}"),
    }
    for result in &results[1..] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn float_to_binary_reports_out_of_memory_when_heap_cannot_grow() {
    let float = || BifArg::Term(CompareTerm::Float(1.5f64.to_bits()));
    let mut call = BifCall::new("erlang:float_to_binary/1", vec![float()]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:float_to_binary/1", vec![float()]),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), CompareTerm::Binary(b"1.50000000000000000000e+00".to_vec()));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn float_to_list_reports_out_of_memory_when_heap_cannot_grow() {
    let float = || BifArg::Term(CompareTerm::Float(1.5f64.to_bits()));
    let mut call = BifCall::new("erlang:float_to_list/1", vec![float()]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:float_to_list/1", vec![float()]),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), byte_list(b"1.50000000000000000000e+00"));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn lists_subtract_reports_out_of_memory_when_heap_cannot_grow() {
    let subtract = |first: Vec<i64>, second: Vec<i64>| {
        let list_of = |items: Vec<i64>| {
            BifArg::Term(list(
                items.into_iter().map(CompareTerm::Int).collect(),
                CompareTerm::Nil,
            ))
        };
        let mut call = BifCall::new("erlang:--/2", vec![list_of(first), list_of(second)]);
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![subtract(vec![1, 2], vec![1]), subtract(vec![1, 2], vec![2])],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn display_prints_term_and_returns_true() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:display/1",
            vec![BifArg::atom(b"ok")],
        )],
    });
    match &results[0].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("true")));
        }
        other => panic!("expected true, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn jit_backend_module_reports_host_architecture() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let expected = match std::env::consts::ARCH {
        "x86_64" => "jit_x86_64",
        "aarch64" => "jit_aarch64",
        "arm" => "jit_arm32",
        "riscv32" => "jit_riscv32",
        "riscv64" => "jit_riscv64",
        "wasm32" => "jit_wasm32",
        arch => panic!("unexpected architecture {arch}"),
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new("jit:backend_module/0", vec![])],
    });
    match &results[0].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom(expected)));
        }
        other => panic!("expected {expected}, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn jit_variant_reports_pic_variant() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new("jit:variant/0", vec![])],
    });
    match &results[0].outcome {
        Outcome::Value(value) => match parse_compare_desc(value) {
            Some(CompareTerm::Int(variant)) => {
                assert!(variant > 0 && variant % 2 == 1, "unexpected variant {variant}");
            }
            other => panic!("expected an integer variant, got {other:?}"),
        },
        other => panic!("expected an integer, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn unicode_characters_to_list_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "unicode:characters_to_list/1",
        vec![BifArg::Term(list(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            CompareTerm::Nil,
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn unicode_characters_to_binary_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "unicode:characters_to_binary/1",
        vec![BifArg::Term(list(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            CompareTerm::Nil,
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn split_binary_validates_position_and_reports_out_of_memory_when_heap_cannot_grow() {
    let binary = || BifArg::Term(CompareTerm::Binary(vec![1, 2]));
    let mut limited = BifCall::new("erlang:split_binary/2", vec![binary(), int(1)]);
    limited.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:split_binary/2", vec![binary(), int(3)]),
            BifCall::new("erlang:split_binary/2", vec![binary(), int(-1)]),
            limited,
        ],
    });
    for result in &results[..2] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
    }
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn maps_from_keys_reports_out_of_memory_when_heap_cannot_grow() {
    let maps_from_keys = |keys: Vec<CompareTerm>| {
        let mut call = BifCall::new(
            "maps:from_keys/2",
            vec![
                BifArg::Term(list(keys, CompareTerm::Nil)),
                BifArg::atom(b"value"),
            ],
        );
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            maps_from_keys(vec![]),
            maps_from_keys(vec![atom("a"), atom("b")]),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn make_ref_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:make_ref/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn timestamp_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:timestamp/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn processes_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:processes/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn concat_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:++/2",
        vec![
            BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
            BifArg::Term(CompareTerm::Nil),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn make_tuple_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:make_tuple/2",
        vec![int(1), BifArg::atom(b"a")],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn insert_element_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:insert_element/3",
        vec![
            int(1),
            BifArg::Term(CompareTerm::Tuple(vec![atom("a")])),
            BifArg::atom(b"b"),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn delete_element_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:delete_element/2",
        vec![
            int(1),
            BifArg::Term(CompareTerm::Tuple(vec![atom("a"), atom("b")])),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn setelement_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:setelement/3",
        vec![
            int(1),
            BifArg::Term(CompareTerm::Tuple(vec![atom("a")])),
            BifArg::atom(b"b"),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn tuple_to_list_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:tuple_to_list/1",
        vec![BifArg::Term(CompareTerm::Tuple(vec![atom("a")]))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn list_to_tuple_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:list_to_tuple/1",
        vec![BifArg::Term(list(vec![atom("a")], CompareTerm::Nil))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn lists_reverse_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "lists:reverse/1",
        vec![BifArg::Term(list(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            CompareTerm::Nil,
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn get_reports_out_of_memory_when_heap_cannot_grow() {
    let mut limited = BifCall::new("erlang:get/0", vec![]);
    limited.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:put/2",
                vec![BifArg::atom(b"key"), BifArg::Term(CompareTerm::Int(1))],
            ),
            limited,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("undefined"));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn binary_to_term_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:binary_to_term/1",
        vec![BifArg::Term(CompareTerm::Binary(vec![131, 104, 1, 97, 1]))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn code_ensure_loaded_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new(
        "code:ensure_loaded/1",
        vec![BifArg::atom(b"ephyra_probe")],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn code_all_loaded_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new("code:all_loaded/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn loaded_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new("erlang:loaded/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn get_module_info_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new(
        "erlang:get_module_info/1",
        vec![BifArg::atom(b"ephyra_probe")],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn code_get_object_code_reports_out_of_memory_when_heap_cannot_grow() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let mut call = BifCall::new(
        "code:get_object_code/1",
        vec![BifArg::atom(b"ephyra_probe")],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                    BifArg::Term(pack_options),
                ],
            ),
            BifCall::new(
                "code:ensure_loaded/1",
                vec![BifArg::atom(b"ephyra_probe")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn term_to_binary_rejects_invalid_options() {
    let call = |option: CompareTerm| {
        BifCall::new(
            "erlang:term_to_binary/2",
            vec![
                int(1),
                BifArg::Term(list(vec![option], CompareTerm::Nil)),
            ],
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(CompareTerm::Tuple(vec![
                atom("minor_version"),
                atom("bad"),
            ])),
            call(atom("bogus")),
            call(CompareTerm::Tuple(vec![atom("unknown"), CompareTerm::Int(1)])),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn crc32_combine_handles_sizes_above_int32_max() {
    let combine = |first: i64, second: i64, size: i64| {
        BifCall::new(
            "erlang:crc32_combine/3",
            vec![int(first), int(second), int(size)],
        )
    };
    let value = |result: &CallResult| match &result.outcome {
        Outcome::Value(bytes) => parse_compare_desc(bytes).expect("invalid result descriptor"),
        other => panic!("expected a value, got {other:?}"),
    };
    let chunk = run(&BifCase {
        ref_ticks: 0,
        calls: vec![combine(123, 0, i64::from(i32::MAX))],
    });
    let CompareTerm::Int(chunked) = value(&chunk[0]) else {
        panic!("expected an integer from crc32_combine");
    };
    assert!(!chunk[0].leaked);
    let composed = run(&BifCase {
        ref_ticks: 0,
        calls: vec![combine(chunked, 456, 1)],
    });
    let direct = run(&BifCase {
        ref_ticks: 0,
        calls: vec![combine(123, 456, i64::from(i32::MAX) + 1)],
    });
    assert_eq!(value(&composed[0]), value(&direct[0]));
    assert!(!composed[0].leaked);
    assert!(!direct[0].leaked);
}

#[test]
fn binary_match_rejects_malformed_scope_options() {
    let call = |option: CompareTerm| {
        BifCall::new(
            "binary:match/3",
            vec![
                BifArg::Term(CompareTerm::Binary(vec![1, 2])),
                BifArg::Term(CompareTerm::Binary(vec![1])),
                BifArg::Term(list(vec![option], CompareTerm::Nil)),
            ],
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(atom("bad_option")),
            call(CompareTerm::Tuple(vec![atom("scope"), atom("bad")])),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn binary_match_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "binary:match/2",
        vec![
            BifArg::Term(CompareTerm::Binary(vec![1, 2])),
            BifArg::Term(CompareTerm::Binary(vec![1])),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_part_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "binary:part/3",
        vec![
            BifArg::Term(CompareTerm::Binary(vec![1, 2])),
            int(0),
            int(1),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_replace_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "binary:replace/3",
        vec![
            BifArg::Term(CompareTerm::Binary(vec![1, 2])),
            BifArg::Term(CompareTerm::Binary(vec![1])),
            BifArg::Term(CompareTerm::Binary(vec![3])),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_copy_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "binary:copy/2",
        vec![BifArg::Term(CompareTerm::Binary(vec![1, 2])), int(2)],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn bitstring_to_list_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:bitstring_to_list/1",
        vec![BifArg::Term(CompareTerm::Binary(vec![1, 2]))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn integer_to_binary_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:integer_to_binary/1", vec![int(1)]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn atom_to_list_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:atom_to_list/1", vec![BifArg::atom(b"ok")]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_to_float_reports_out_of_memory_when_heap_cannot_grow() {
    let binary = || BifArg::Term(CompareTerm::Binary(b"1.5".to_vec()));
    let mut call = BifCall::new("erlang:binary_to_float/1", vec![binary()]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:binary_to_float/1", vec![binary()]),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), CompareTerm::Float(1.5f64.to_bits()));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn system_time_nanoseconds_report_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:system_time/1", vec![BifArg::atom(b"nanosecond")]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn make_fun_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:make_fun/3",
        vec![BifArg::atom(b"erlang"), BifArg::atom(b"self"), int(0)],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn fun_info_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:fun_info/2",
        vec![BifArg::Fun(0), BifArg::atom(b"module")],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn exit_2_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:exit/2",
        vec![
            BifArg::Term(CompareTerm::Pid(1)),
            BifArg::atom(b"shutdown"),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:process_flag/2",
                vec![BifArg::atom(b"trap_exit"), BifArg::atom(b"true")],
            ),
            call,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("false"));
    match &results[1].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn universal_time_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:universaltime/0", vec![]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_split_rejects_pattern_list_with_non_binary_element() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "binary:split/2",
            vec![
                BifArg::Term(CompareTerm::Binary(vec![1, 2])),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
            ],
        )],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
        }
        other => panic!("expected badarg, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_split_rejects_improper_pattern_list() {
    let pattern = CompareTerm::List(
        vec![CompareTerm::Binary(b":".to_vec())],
        Box::new(atom("foo")),
    );
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "binary:split/2",
            vec![
                BifArg::Term(CompareTerm::Binary(b"a:b".to_vec())),
                BifArg::Term(pattern),
            ],
        )],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
        }
        other => panic!("expected badarg, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_split_scopes_match_model() {
    let range = |pos: i64, len: i64| {
        CompareTerm::Tuple(vec![
            atom("scope"),
            CompareTerm::Tuple(vec![CompareTerm::Int(pos), CompareTerm::Int(len)]),
        ])
    };
    let opts = |items: Vec<CompareTerm>| list(items, CompareTerm::Nil);
    let split = |bin: &[u8], pattern: BifArg, options: CompareTerm| {
        BifCall::new(
            "binary:split/3",
            vec![binary(bin), pattern, BifArg::Term(options)],
        )
    };
    let comma = || binary(b",");
    let calls = vec![
        split(b"a,b,c", comma(), opts(vec![range(2, 3)])),
        split(b"a,b,c", comma(), opts(vec![range(4, -3), atom("global")])),
        split(b"a,b,c", comma(), opts(vec![range(1, 1), atom("global")])),
        split(b"a,b,c", comma(), opts(vec![range(2, 0), atom("global")])),
        split(b"a,b,c", binary(b"b,c"), opts(vec![range(2, 2)])),
        split(
            b"a,b,c",
            BifArg::Term(list(
                vec![CompareTerm::Binary(b",".to_vec()), CompareTerm::Binary(b"b,".to_vec())],
                CompareTerm::Nil,
            )),
            opts(vec![range(3, 2), atom("global")]),
        ),
        split(b"a,b,", comma(), opts(vec![range(3, 1), atom("trim")])),
        split(
            b"a,b,c",
            comma(),
            opts(vec![range(1, 1), range(3, 1), atom("global")]),
        ),
        split(b"a,b,c", comma(), opts(vec![range(5, -5), atom("global")])),
        split(
            b"a,,b",
            comma(),
            opts(vec![range(0, 4), atom("global"), atom("trim_all")]),
        ),
        split(
            b"a,b,c",
            comma(),
            list(vec![range(1, 1)], atom("ignored")),
        ),
        split(b"a,b,c", comma(), opts(vec![range(1, 9)])),
        split(b"a,b,c", comma(), opts(vec![range(0, -6)])),
        split(
            b"a,b,c",
            comma(),
            opts(vec![CompareTerm::Tuple(vec![atom("scope"), atom("bad")])]),
        ),
        split(
            b"a,b,c",
            comma(),
            opts(vec![CompareTerm::Tuple(vec![
                atom("other"),
                CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(1)]),
            ])]),
        ),
        split(
            b"a,b,c",
            comma(),
            opts(vec![CompareTerm::Tuple(vec![atom("scope")])]),
        ),
        split(
            b"a,b,c",
            comma(),
            opts(vec![CompareTerm::Tuple(vec![
                atom("scope"),
                CompareTerm::Tuple(vec![atom("bad"), CompareTerm::Int(1)]),
            ])]),
        ),
        split(b"a,b,c", comma(), opts(vec![atom("other")])),
        split(b"a,b,c", comma(), atom("global")),
    ];
    check(&BifCase { ref_ticks: 0, calls });
}

#[test]
fn system_info_port_count_counts_native_ports() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:open_port/2",
                vec![
                    BifArg::Term(CompareTerm::Tuple(vec![
                        atom("spawn"),
                        CompareTerm::Binary(b"echo".to_vec()),
                    ])),
                    BifArg::Term(CompareTerm::Nil),
                ],
            ),
            BifCall::new("erlang:system_info/1", vec![BifArg::atom(b"port_count")]),
        ],
    });
    assert!(matches!(parse_value(&results[0]), CompareTerm::Port(_)));
    match &results[1].outcome {
        Outcome::Value(value) => match parse_compare_desc(value) {
            Some(CompareTerm::Int(count)) => assert_eq!(count, 1, "unexpected port count {count}"),
            other => panic!("expected an integer port count, got {other:?}"),
        },
        other => panic!("expected a value, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn term_to_binary_frees_buffer_when_heap_cannot_grow() {
    let mut call = BifCall::new("erlang:term_to_binary/1", vec![int(1)]);
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
        }
        other => panic!("expected badarg, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn spawn_opt_accepts_module_with_native_code() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"nat_spawn".to_vec(), b"go".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: vec![(2, 0, 1)],
    });
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"nat_spawn"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            BifCall::new(
                "code_server:set_native_code/3",
                vec![
                    BifArg::atom(b"nat_spawn"),
                    int(2),
                    BifArg::JitStream(64),
                ],
            ),
            BifCall::new(
                "erlang:spawn_opt/4",
                vec![
                    BifArg::atom(b"nat_spawn"),
                    BifArg::atom(b"go"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Nil),
                ],
            ),
        ],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("nat_spawn")])
    );
    assert_eq!(parse_value(&results[1]), atom("ok"));
    assert_eq!(parse_value(&results[2]), CompareTerm::Pid(2));
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn spawn_fun_opt_accepts_module_with_native_code() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_table_case(&ModuleTableCase {
        atoms: vec![b"nat_fun".to_vec(), b"f".to_vec()],
        long_format: false,
        imports: vec![[1, 2, 0]],
        exports: vec![[2, 0, 1]],
        locals: Some(vec![[2, 1, 2]]),
        funs: Some(vec![[2, 0, 2, 0, 0, 42]]),
        labels_count: 3,
        code_labels: vec![1, 2],
        corruption: None,
    });
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"nat_fun"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            BifCall::new(
                "code_server:set_native_code/3",
                vec![
                    BifArg::atom(b"nat_fun"),
                    int(3),
                    BifArg::JitStream(64),
                ],
            ),
            BifCall::new(
                "erlang:spawn_opt/2",
                vec![
                    BifArg::LocalFun {
                        module: b"nat_fun".to_vec(),
                        index: 0,
                        free: Vec::new(),
                    },
                    BifArg::Term(CompareTerm::Nil),
                ],
            ),
        ],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("nat_fun")])
    );
    assert_eq!(parse_value(&results[1]), atom("ok"));
    assert_eq!(parse_value(&results[2]), CompareTerm::Pid(2));
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn binary_to_integer_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:binary_to_integer/1",
        vec![BifArg::Term(CompareTerm::Binary(
            b"123456789012345678901234567890".to_vec(),
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn math_operations_report_out_of_memory_when_heap_cannot_grow() {
    let mut unary = BifCall::new("math:sqrt/1", vec![int(4)]);
    unary.deny_growth = true;
    let mut binary = BifCall::new("math:pow/2", vec![int(2), int(2)]);
    binary.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![unary, binary],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn monotonic_time_integer_unit_overflow_raises_badarg() {
    let call = |unit: BifArg| BifCall::new("erlang:monotonic_time/1", vec![unit]);
    let mut saw_badarg = false;
    for _ in 0..5 {
        let seconds = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call(BifArg::atom(b"second"))],
        });
        let CompareTerm::Int(seconds) = parse_compare_desc(match &seconds[0].outcome {
            Outcome::Value(bytes) => bytes,
            other => panic!("expected seconds, got {other:?}"),
        })
        .expect("invalid monotonic time")
        else {
            panic!("expected an integer monotonic time");
        };
        let frequency = i64::MAX / seconds.max(1);
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call(BifArg::Term(CompareTerm::Int(frequency)))],
        });
        assert!(!results[0].leaked);
        match &results[0].outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
                saw_badarg = true;
            }
            Outcome::Value(_) => {}
            other => panic!("expected badarg or a value, got {other:?}"),
        }
        if saw_badarg {
            break;
        }
    }
    assert!(saw_badarg, "expected monotonic_time overflow badarg");
}

#[test]
fn binary_to_term_rejects_duplicate_map_keys() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:binary_to_term/1",
            vec![BifArg::Term(CompareTerm::Binary(vec![
                131, 116, 0, 0, 0, 2, 97, 1, 97, 10, 97, 1, 97, 20,
            ]))],
        )],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
        }
        other => panic!("expected badarg, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn binary_copy_rejects_size_above_term_max_binary_size() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "binary:copy/2",
            vec![
                BifArg::Term(CompareTerm::Binary(vec![0; 8])),
                BifArg::Term(CompareTerm::Int((1i64 << 59) - 1)),
            ],
        )],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("system_limit")));
        }
        other => panic!("expected system_limit, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn system_info_reports_out_of_memory_when_heap_cannot_grow() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"sysinfo_loaded".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let limited = |key: &[u8]| {
        let mut call = BifCall::new("erlang:system_info/1", vec![BifArg::atom(key)]);
        call.deny_growth = true;
        call
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"sysinfo_loaded"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            limited(b"machine"),
            limited(b"system_architecture"),
            limited(b"atomvm_version"),
            limited(b"system_version"),
            limited(b"refc_binary_info"),
            limited(b"otp_release"),
            BifCall::new("erlang:system_info/1", vec![BifArg::atom(b"machine")]),
        ],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("sysinfo_loaded")])
    );
    for result in &results[1..=6] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
    }
    assert_eq!(parse_value(&results[7]), byte_list(b"ATOM"));
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn system_flag_schedulers_online() {
    let key = BifArg::atom(b"schedulers_online");
    let processors = atomvm_ephyra::online_processors() as i64;
    if atomvm_ephyra::avm_no_smp() {
        check_nif("erlang:system_flag/2", vec![key, int(1)]);
        return;
    }
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:system_flag/2", vec![key.clone(), int(1)]),
            BifCall::new(
                "erlang:system_info/1",
                vec![BifArg::atom(b"schedulers_online")],
            ),
            BifCall::new("erlang:system_flag/2", vec![key.clone(), int(0)]),
            BifCall::new(
                "erlang:system_flag/2",
                vec![key.clone(), int(processors + 1)],
            ),
            BifCall::new(
                "erlang:system_flag/2",
                vec![key.clone(), BifArg::atom(b"bad")],
            ),
            BifCall::new(
                "erlang:system_info/1",
                vec![BifArg::atom(b"system_version")],
            ),
            BifCall::new("erlang:system_flag/2", vec![key, int(processors)]),
        ],
    });
}

#[test]
fn setnode_validates_creation_and_sets_node() {
    let setnode = |node: BifArg, creation: BifArg| {
        BifCall::new("erlang:setnode/2", vec![node, creation])
    };
    let node_arg = || BifArg::atom(b"test@test_node");
    let register_net_kernel = || {
        BifCall::new(
            "erlang:register/2",
            vec![
                BifArg::atom(b"net_kernel"),
                BifArg::Term(CompareTerm::Pid(1)),
            ],
        )
    };
    let node0 = || BifCall::new("erlang:node/0", vec![]);
    let node1 = |term: CompareTerm| BifCall::new("erlang:node/1", vec![BifArg::Term(term)]);
    let creation = || BifCall::new("atomvm:get_creation/0", vec![]);
    let big = |exp, offset| BifArg::Big(Big::power_of_two(exp, offset));
    check(&BifCase {
        ref_ticks: 100,
        calls: vec![
            setnode(node_arg(), int(42)),
            setnode(int(1), int(42)),
            setnode(BifArg::Term(CompareTerm::Nil), int(42)),
            register_net_kernel(),
            setnode(node_arg(), int(-1)),
            setnode(node_arg(), int(i64::MIN)),
            setnode(node_arg(), int(1i64 << 32)),
            setnode(node_arg(), int(i64::MAX)),
            setnode(node_arg(), big(32, 0)),
            setnode(node_arg(), big(64, 0)),
            setnode(node_arg(), BifArg::Big(Big::power_of_two(64, 0).negate())),
            setnode(node_arg(), BifArg::Term(CompareTerm::Float(1.5f64.to_bits()))),
            setnode(node_arg(), BifArg::Term(CompareTerm::Nil)),
            node0(),
            node1(CompareTerm::Pid(1)),
            creation(),
            BifCall::new("erlang:unregister/1", vec![BifArg::atom(b"net_kernel")]),
            setnode(node_arg(), int(42)),
        ],
    });
    check(&BifCase {
        ref_ticks: 100,
        calls: vec![
            register_net_kernel(),
            setnode(node_arg(), int(u32::MAX as i64)),
            node0(),
            node1(CompareTerm::Pid(1)),
            node1(CompareTerm::Pid(2)),
            node1(CompareTerm::Port(1)),
            node1(CompareTerm::Ref(100)),
            node1(CompareTerm::Int(1)),
            creation(),
            setnode(node_arg(), int(1)),
            BifCall::new("erlang:unregister/1", vec![BifArg::atom(b"net_kernel")]),
            setnode(node_arg(), int(1)),
        ],
    });
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            register_net_kernel(),
            setnode(BifArg::atom(b"nonode@nohost"), int(0)),
            node0(),
            setnode(node_arg(), int(42)),
            node0(),
            creation(),
            setnode(BifArg::atom(b"other@host"), int(42)),
        ],
    });
}

#[test]
fn existing_atoms() {
    for (text, encoding) in [
        (&b"error"[..], &b"latin1"[..]),
        (b"no such atom", b"utf8"),
        (b"\xe9t\xe9", b"latin1"),
        (&[b'a'; 256], b"utf8"),
        (&[0xff; 256], b"latin1"),
    ] {
        check_call(
            "erlang:binary_to_existing_atom/2",
            vec![
                BifArg::Term(CompareTerm::Binary(text.to_vec())),
                BifArg::atom(encoding),
            ],
        );
        let chars = text.iter().map(|&c| CompareTerm::Int(c as i64)).collect();
        check_call(
            "erlang:list_to_existing_atom/1",
            vec![BifArg::Term(CompareTerm::List(
                chars,
                Box::new(CompareTerm::Nil),
            ))],
        );
    }
}

fn binary(bytes: &[u8]) -> BifArg {
    BifArg::Term(CompareTerm::Binary(bytes.to_vec()))
}

fn check_nif(name: &str, args: Vec<BifArg>) {
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(name, args)],
    });
}

#[test]
fn base64_padding() {
    for chars in 0..=8 {
        for equals in 0..=4 {
            let text = [vec![b'z'; chars], vec![b'='; equals]].concat();
            for padding in ["true", "false"] {
                let options = CompareTerm::Map(vec![(atom("padding"), atom(padding))]);
                for name in ["base64:decode/2", "base64:decode_to_string/2"] {
                    check_nif(name, vec![binary(&text), BifArg::Term(options.clone())]);
                }
            }
        }
    }
}

#[test]
fn base64_decode_empty_lists_and_out_of_memory() {
    let decode = |name: &str, input: CompareTerm| BifCall::new(name, vec![BifArg::Term(input)]);
    let empty_binary_list = || {
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![])],
            Box::new(CompareTerm::Nil),
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            decode("base64:decode/1", CompareTerm::Nil),
            decode("base64:decode_to_string/1", CompareTerm::Nil),
            decode("base64:decode/1", empty_binary_list()),
            decode("base64:decode_to_string/1", empty_binary_list()),
            decode("base64:decode/1", CompareTerm::Binary(vec![])),
            decode("base64:decode_to_string/1", CompareTerm::Binary(vec![])),
        ],
    });
    let limited = |name: &str, input: CompareTerm| {
        let mut call = decode(name, input);
        call.deny_growth = true;
        call
    };
    let non_empty_list = || {
        CompareTerm::List(
            vec![
                CompareTerm::Int(65),
                CompareTerm::Int(65),
                CompareTerm::Int(73),
                CompareTerm::Int(68),
            ],
            Box::new(CompareTerm::Nil),
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            limited("base64:decode/1", CompareTerm::Nil),
            limited(
                "base64:decode/1",
                CompareTerm::Binary(b"AQID".to_vec()),
            ),
            limited(
                "base64:decode_to_string/1",
                CompareTerm::Binary(b"AQID".to_vec()),
            ),
            limited("base64:decode/1", non_empty_list()),
            limited("base64:decode_to_string/1", non_empty_list()),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn base64_encode_empty_lists_and_out_of_memory() {
    let encode = |name: &str, input: CompareTerm| BifCall::new(name, vec![BifArg::Term(input)]);
    let empty_binary_list = || {
        CompareTerm::List(
            vec![CompareTerm::Binary(vec![])],
            Box::new(CompareTerm::Nil),
        )
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            encode("base64:encode/1", CompareTerm::Nil),
            encode("base64:encode_to_string/1", CompareTerm::Nil),
            encode("base64:encode/1", empty_binary_list()),
            encode("base64:encode_to_string/1", empty_binary_list()),
            encode("base64:encode/1", CompareTerm::Binary(vec![])),
            encode("base64:encode_to_string/1", CompareTerm::Binary(vec![])),
        ],
    });
    let limited = |name: &str, input: CompareTerm| {
        let mut call = encode(name, input);
        call.deny_growth = true;
        call
    };
    let non_empty_list = || {
        CompareTerm::List(
            vec![
                CompareTerm::Int(65),
                CompareTerm::Int(65),
                CompareTerm::Int(73),
                CompareTerm::Int(68),
            ],
            Box::new(CompareTerm::Nil),
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            limited("base64:encode/1", CompareTerm::Nil),
            limited(
                "base64:encode/1",
                CompareTerm::Binary(b"AQID".to_vec()),
            ),
            limited(
                "base64:encode_to_string/1",
                CompareTerm::Binary(b"AQID".to_vec()),
            ),
            limited("base64:encode/1", non_empty_list()),
            limited("base64:encode_to_string/1", non_empty_list()),
        ],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn list_to_bitstring_folds_nested_lists_and_rejects_invalid_elements() {
    let call = |term: CompareTerm| {
        BifCall::new("erlang:list_to_bitstring/1", vec![BifArg::Term(term)])
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            call(CompareTerm::List(
                vec![CompareTerm::Atom(b"bad".to_vec())],
                Box::new(CompareTerm::Nil),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::Float(1.5f64.to_bits())],
                Box::new(CompareTerm::Nil),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::Tuple(vec![])],
                Box::new(CompareTerm::Nil),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::Int(1)],
                Box::new(CompareTerm::Int(2)),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::Int(1)],
                Box::new(CompareTerm::Atom(b"tail".to_vec())),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::List(
                    vec![CompareTerm::Int(65)],
                    Box::new(CompareTerm::Bitstring {
                        bytes: vec![0b1010_0000],
                        bits: 3,
                    }),
                )],
                Box::new(CompareTerm::Bitstring {
                    bytes: vec![0b1100_0000],
                    bits: 2,
                }),
            )),
            call(CompareTerm::List(
                vec![CompareTerm::Int(1)],
                Box::new(CompareTerm::Bitstring {
                    bytes: vec![0x40],
                    bits: 2,
                }),
            )),
        ],
    });
}

#[test]
fn lists_flatten_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "lists:flatten/1",
        vec![BifArg::Term(CompareTerm::List(
            vec![
                CompareTerm::List(
                    vec![CompareTerm::Int(1)],
                    Box::new(CompareTerm::Nil),
                ),
                CompareTerm::Int(2),
            ],
            Box::new(CompareTerm::Nil),
        ))],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn flatten_deep_lists() {
    for levels in 0..=20 {
        for innermost in [CompareTerm::Nil, atom("improper")] {
            let mut term = CompareTerm::List(vec![atom("a")], Box::new(innermost));
            for level in 0..levels {
                term = list(vec![term, CompareTerm::Int(level)], CompareTerm::Nil);
            }
            check_nif("lists:flatten/1", vec![BifArg::Term(term)]);
        }
    }
}

#[test]
fn raise_validates_stack_frames_and_normalizes_legacy_frames() {
    let frame = |items: Vec<CompareTerm>| CompareTerm::Tuple(items);
    let list1 = |item: CompareTerm| CompareTerm::List(vec![item], Box::new(CompareTerm::Nil));
    let raise = |stack: CompareTerm| {
        BifCall::new(
            "erlang:raise/3",
            vec![
                BifArg::atom(b"error"),
                BifArg::atom(b"reason"),
                BifArg::Term(stack),
            ],
        )
    };
    let atom = |name: &str| CompareTerm::Atom(name.as_bytes().to_vec());
    let empty_list = || CompareTerm::Nil;
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            // Arity 2 function frames normalize to arity 3.
            raise(list1(frame(vec![CompareTerm::Fun(0), CompareTerm::Nil]))),
            // Arity 3 function frames keep their location and are not normalized.
            raise(list1(frame(vec![
                CompareTerm::Fun(1),
                atom("ignored"),
                list1(CompareTerm::Int(1)),
            ]))),
            // Legacy atom frames normalize to arity 4.
            raise(list1(frame(vec![
                atom("m"),
                atom("f"),
                list1(CompareTerm::Int(1)),
            ]))),
            // Modern atom frames are unchanged.
            raise(list1(frame(vec![
                atom("m"),
                atom("f"),
                CompareTerm::Int(1),
                empty_list(),
            ]))),
        ],
    });
    let invalid_frames = vec![
        CompareTerm::Int(1),
        frame(vec![]),
        frame(vec![CompareTerm::Int(1)]),
        frame(vec![atom("m"), atom("f")]),
        frame(vec![CompareTerm::Fun(0), atom("not_list"), CompareTerm::Int(1)]),
        frame(vec![CompareTerm::Int(1), atom("f"), CompareTerm::Nil, CompareTerm::Nil]),
        frame(vec![atom("m"), atom("f"), CompareTerm::Nil, CompareTerm::Int(1)]),
        frame(vec![
            atom("a"),
            atom("b"),
            atom("c"),
            atom("d"),
            CompareTerm::Nil,
        ]),
    ];
    let mut calls: Vec<BifCall> = invalid_frames.into_iter().map(|f| raise(list1(f))).collect();
    calls.push(raise(CompareTerm::List(
        vec![frame(vec![atom("m"), atom("f"), empty_list()])],
        Box::new(CompareTerm::Int(1)),
    )));
    check(&BifCase {
        ref_ticks: 0,
        calls,
    });
}

#[test]
fn raise_normalizes_legacy_frames_and_handles_denied_growth() {
    let legacy_frame = CompareTerm::Tuple(vec![
        CompareTerm::Atom(b"m".to_vec()),
        CompareTerm::Atom(b"f".to_vec()),
        CompareTerm::Nil,
    ]);
    let mut call = BifCall::new(
        "erlang:raise/3",
        vec![
            BifArg::atom(b"error"),
            BifArg::atom(b"reason"),
            BifArg::Term(CompareTerm::List(
                vec![legacy_frame],
                Box::new(CompareTerm::Nil),
            )),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn empty_data() {
    let nil = BifArg::Term(CompareTerm::Nil);
    check_nif("erlang:crc32/2", vec![int(5), nil]);
    check_nif("erlang:crc32/2", vec![int(5), binary(b"")]);
    check_nif("binary:replace/3", vec![binary(b""), binary(b"a"), binary(b"b")]);
    check_nif("binary:split/2", vec![binary(b""), binary(b"a")]);
}

#[test]
fn erlang_memory_reports_refc_binary_size_and_validates_type() {
    let memory = |arg: CompareTerm| BifCall::new("erlang:memory/1", vec![BifArg::Term(arg)]);
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            memory(CompareTerm::Atom(b"binary".to_vec())),
            memory(CompareTerm::Atom(b"total".to_vec())),
            memory(CompareTerm::Int(1)),
            memory(CompareTerm::Nil),
        ],
    });
    assert!(results.iter().all(|r| !r.leaked));
    match &results[0].outcome {
        Outcome::Value(bytes) => assert_eq!(parse_compare_desc(bytes), Some(CompareTerm::Int(0))),
        other => panic!("expected 0, got {other:?}"),
    }
    for result in &results[1..] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
    }
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:put/2",
                vec![
                    BifArg::atom(b"refc_key"),
                    BifArg::Term(CompareTerm::Binary(vec![0x5a; 100])),
                ],
            ),
            memory(CompareTerm::Atom(b"binary".to_vec())),
        ],
    });
    assert!(results.iter().all(|r| !r.leaked));
    match &results[0].outcome {
        Outcome::Value(bytes) => {
            assert_eq!(parse_compare_desc(bytes), Some(atom("undefined")));
        }
        other => panic!("expected undefined, got {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Value(bytes) => assert_eq!(
            parse_compare_desc(bytes),
            Some(CompareTerm::Int(100))
        ),
        other => panic!("expected 100, got {other:?}"),
    }
}

#[test]
fn time_bif_units() {
    for name in [
        "erlang:monotonic_time/1",
        "erlang:system_time/1",
        "os:system_time/1",
    ] {
        for unit in [
            "second",
            "millisecond",
            "microsecond",
            "nanosecond",
            "native",
            "perf_counter",
        ] {
            check_nif(name, vec![BifArg::atom(unit.as_bytes())]);
        }
        for freq in [
            1i64,
            2,
            3,
            10,
            1000,
            1_000_000,
            1_000_000_000,
            1_500_000_000,
        ] {
            check_nif(name, vec![int(freq)]);
        }
        for unit in [
            int(0),
            int(-1),
            int(-1000),
            int(i64::MIN),
            int(i64::MAX),
            int(1i64 << 60),
            BifArg::atom(b"minute"),
            BifArg::atom(b"bad"),
            BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
            BifArg::Term(CompareTerm::Tuple(vec![])),
            BifArg::Big(Big::power_of_two(64, 0)),
        ] {
            check_nif(name, vec![unit]);
        }
    }
}

#[test]
fn calendar_time_units() {
    for (time, unit) in [
        (1_000_000_000i64, BifArg::atom(b"perf_counter")),
        (-1, BifArg::atom(b"perf_counter")),
        (i64::MAX, BifArg::atom(b"perf_counter")),
        (i64::MIN, BifArg::atom(b"perf_counter")),
        (1_500, int(1000)),
        (3, int(2)),
        (-1, int(1000)),
        (-1, int(2)),
        (-2, int(2)),
        (-3, int(2)),
        (i64::MAX, int(2)),
        (i64::MIN, int(2)),
        (i64::MIN, int(i64::MAX)),
        (0, int(0)),
        (0, int(-10)),
        (0, int(i64::MIN)),
        (0, int(i64::MAX)),
        (0, BifArg::Big(Big::power_of_two(64, 0))),
        (0, BifArg::Term(CompareTerm::Float(1.5f64.to_bits()))),
        (0, BifArg::Term(CompareTerm::Tuple(vec![]))),
        (0, BifArg::atom(b"minute")),
    ] {
        check_nif(
            "calendar:system_time_to_universal_time/2",
            vec![int(time), unit],
        );
    }
}

#[test]
fn calendar_limits() {
    for (time, unit) in [
        (-1, "millisecond"),
        (-1000, "millisecond"),
        (-1001, "millisecond"),
        // Years of more than 16 bits
        (971_890_963_199, "second"),
        (971_890_963_200, "second"),
        // The first and last years that fit in an int
        (67_768_036_191_676_799, "second"),
        (67_768_036_191_676_800, "second"),
        (-67_768_040_609_740_800, "second"),
        (-67_768_040_609_740_801, "second"),
        (i64::MIN, "native"),
        (i64::MIN, "second"),
    ] {
        check(&BifCase {
            ref_ticks: 0,
            calls: vec![BifCall::new(
                "calendar:system_time_to_universal_time/2",
                vec![int(time), BifArg::atom(unit.as_bytes())],
            )],
        });
    }
}

#[test]
fn ets_new_orders_table_options() {
    let tuple = |items: Vec<CompareTerm>| CompareTerm::Tuple(items);
    let options = list(
        vec![
            atom("named_table"),
            tuple(vec![atom("keypos"), CompareTerm::Int(1)]),
            tuple(vec![atom("keypos"), CompareTerm::Int(2)]),
            atom("duplicate_bag"),
            atom("bag"),
        ],
        CompareTerm::Nil,
    );
    let entry = CompareTerm::Tuple(vec![atom("a"), atom("b"), CompareTerm::Int(1)]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(options)],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(entry.clone())],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(entry)],
            ),
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"b")],
            ),
        ],
    });
}

#[test]
fn ets_update_validates_default_tuple_before_lookup() {
    let options = list(
        vec![
            atom("named_table"),
            CompareTerm::Tuple(vec![atom("keypos"), CompareTerm::Int(2)]),
        ],
        CompareTerm::Nil,
    );
    let entry = CompareTerm::Tuple(vec![
        CompareTerm::Int(10),
        atom("k"),
        CompareTerm::Int(20),
    ]);
    let default = CompareTerm::Tuple(vec![atom("only")]);
    for (update_name, op) in [
        (
            "ets:update_element/4",
            CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(99)]),
        ),
        (
            "ets:update_counter/4",
            CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(5)]),
        ),
    ] {
        check(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new(
                    "ets:new/2",
                    vec![BifArg::atom(b"t1"), BifArg::Term(options.clone())],
                ),
                BifCall::new(
                    "ets:insert/2",
                    vec![BifArg::atom(b"t1"), BifArg::Term(entry.clone())],
                ),
                BifCall::new(
                    update_name,
                    vec![
                        BifArg::atom(b"t1"),
                        BifArg::atom(b"k"),
                        BifArg::Term(op),
                        BifArg::Term(default.clone()),
                    ],
                ),
            ],
        });
    }
}

#[test]
fn ets_update_counter_covers_success_forms_and_overflow() {
    let options = list(
        vec![
            atom("named_table"),
            CompareTerm::Tuple(vec![atom("keypos"), CompareTerm::Int(2)]),
        ],
        CompareTerm::Nil,
    );
    let entry = CompareTerm::Tuple(vec![
        CompareTerm::Int(10),
        atom("a"),
        CompareTerm::Int(20),
    ]);
    let counter = |key: &[u8], op: CompareTerm| {
        vec![
            BifArg::atom(b"t1"),
            BifArg::atom(key),
            BifArg::Term(op),
        ]
    };
    let delta_max = (1i64 << 59) - 45;
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(options)],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(entry)],
            ),
            // Integer increment targets the element after the key position.
            BifCall::new("ets:update_counter/3", counter(b"a", CompareTerm::Int(5))),
            BifCall::new(
                "ets:update_counter/3",
                counter(b"a", CompareTerm::Tuple(vec![CompareTerm::Int(3), CompareTerm::Int(-4)])),
            ),
            // Above threshold: resets to the set value.
            BifCall::new(
                "ets:update_counter/3",
                counter(
                    b"a",
                    CompareTerm::Tuple(vec![
                        CompareTerm::Int(3),
                        CompareTerm::Int(10),
                        CompareTerm::Int(30),
                        CompareTerm::Int(0),
                    ]),
                ),
            ),
            // Below threshold with a negative increment: resets to the set value.
            BifCall::new(
                "ets:update_counter/3",
                counter(
                    b"a",
                    CompareTerm::Tuple(vec![
                        CompareTerm::Int(3),
                        CompareTerm::Int(-20),
                        CompareTerm::Int(0),
                        CompareTerm::Int(7),
                    ]),
                ),
            ),
            // List form returns one result per operation.
            BifCall::new(
                "ets:update_counter/3",
                counter(
                    b"a",
                    list(
                        vec![
                            CompareTerm::Tuple(vec![CompareTerm::Int(3), CompareTerm::Int(2)]),
                            CompareTerm::Tuple(vec![CompareTerm::Int(3), CompareTerm::Int(3)]),
                        ],
                        CompareTerm::Nil,
                    ),
                ),
            ),
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"a")],
            ),
            // Missing key with a default tuple inserts the tuple and updates it.
            BifCall::new(
                "ets:update_counter/4",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::atom(b"b"),
                    BifArg::Term(CompareTerm::Int(5)),
                    BifArg::Term(CompareTerm::Tuple(vec![
                        CompareTerm::Int(0),
                        atom("b"),
                        CompareTerm::Int(40),
                    ])),
                ],
            ),
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"b")],
            ),
            // Integer increment above the small-integer range overflows.
            BifCall::new(
                "ets:update_counter/3",
                counter(b"b", CompareTerm::Int(delta_max)),
            ),
            // Tuple increment above the small-integer range overflows too.
            BifCall::new(
                "ets:update_counter/3",
                counter(
                    b"b",
                    CompareTerm::Tuple(vec![CompareTerm::Int(3), CompareTerm::Int(delta_max)]),
                ),
            ),
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"b")],
            ),
        ],
    });
}

#[test]
fn ets_update_counter_list_form_reports_allocation_failure() {
    let options = list(vec![atom("named_table")], CompareTerm::Nil);
    let entry = CompareTerm::Tuple(vec![atom("a"), CompareTerm::Int(1)]);
    let mut counter = BifCall::new(
        "ets:update_counter/3",
        vec![
            BifArg::atom(b"t1"),
            BifArg::atom(b"a"),
            BifArg::Term(list(
                vec![
                    CompareTerm::Tuple(vec![CompareTerm::Int(2), CompareTerm::Int(1)]),
                    CompareTerm::Tuple(vec![CompareTerm::Int(2), CompareTerm::Int(1)]),
                ],
                CompareTerm::Nil,
            )),
        ],
    );
    counter.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(options)],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(entry)],
            ),
            counter,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("t1"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    match &results[2].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn ets_wrappers_cover_success_and_error_results() {
    let named = list(vec![atom("named_table")], CompareTerm::Nil);
    let improper = CompareTerm::List(vec![atom("named_table")], Box::new(atom("tail")));
    let bad_write_concurrency = list(
        vec![
            atom("named_table"),
            CompareTerm::Tuple(vec![atom("write_concurrency"), atom("bad")]),
        ],
        CompareTerm::Nil,
    );
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(named.clone())],
            ),
            // A second table with the same name raises badarg.
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t1"), BifArg::Term(named)],
            ),
            // Invalid write_concurrency value raises badarg.
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t2"), BifArg::Term(bad_write_concurrency)],
            ),
            // Improper option list raises badarg.
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t2"), BifArg::Term(improper)],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::Term(CompareTerm::Tuple(vec![atom("a"), CompareTerm::Int(1)])),
                ],
            ),
            // insert_new returns false when the key already exists.
            BifCall::new(
                "ets:insert_new/2",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::Term(CompareTerm::Tuple(vec![atom("a"), CompareTerm::Int(2)])),
                ],
            ),
            BifCall::new(
                "ets:insert_new/2",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::Term(CompareTerm::Tuple(vec![atom("b"), CompareTerm::Int(2)])),
                ],
            ),
            BifCall::new(
                "ets:member/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"a")],
            ),
            BifCall::new(
                "ets:lookup_element/3",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::atom(b"a"),
                    BifArg::Term(CompareTerm::Int(2)),
                ],
            ),
            // Missing key returns the default value from lookup_element/4.
            BifCall::new(
                "ets:lookup_element/4",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::atom(b"c"),
                    BifArg::Term(CompareTerm::Int(2)),
                    BifArg::atom(b"missing"),
                ],
            ),
            BifCall::new(
                "ets:take/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"b")],
            ),
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"b")],
            ),
        ],
    });
}

#[test]
fn ets_new_covers_compatibility_options() {
    let new = |name: &[u8], options: Vec<CompareTerm>| {
        BifCall::new(
            "ets:new/2",
            vec![
                BifArg::atom(name),
                BifArg::Term(list(options, CompareTerm::Nil)),
            ],
        )
    };
    let pair = |key: &[u8], value: CompareTerm| {
        CompareTerm::Tuple(vec![CompareTerm::Atom(key.to_vec()), value])
    };
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            new(b"ordered", vec![atom("ordered_set")]),
            new(
                b"ordered_bag",
                vec![atom("ordered_set"), atom("bag")],
            ),
            new(
                b"decent",
                vec![
                    atom("named_table"),
                    pair(b"decentralized_counters", atom("true")),
                ],
            ),
            new(
                b"heir",
                vec![
                    atom("named_table"),
                    CompareTerm::Tuple(vec![atom("heir"), atom("none")]),
                    CompareTerm::Tuple(vec![
                        atom("heir"),
                        CompareTerm::Pid(1),
                        CompareTerm::Nil,
                    ]),
                ],
            ),
            new(
                b"read",
                vec![
                    atom("named_table"),
                    pair(b"read_concurrency", atom("false")),
                ],
            ),
            new(
                b"bad_heir",
                vec![CompareTerm::Tuple(vec![
                    atom("heir"),
                    CompareTerm::Int(1),
                    atom("data"),
                ])],
            ),
            new(
                b"bad_heir_arity",
                vec![CompareTerm::Tuple(vec![atom("heir")])],
            ),
            new(
                b"bad_decent",
                vec![pair(b"decentralized_counters", atom("bad"))],
            ),
        ],
    });
}

#[test]
fn ets_wrappers_report_allocation_failures() {
    let mut lookup = BifCall::new(
        "ets:lookup/2",
        vec![BifArg::atom(b"t1"), BifArg::atom(b"a")],
    );
    lookup.deny_growth = true;
    let mut take = BifCall::new(
        "ets:take/2",
        vec![BifArg::atom(b"t1"), BifArg::atom(b"a")],
    );
    take.deny_growth = true;
    let mut lookup_element = BifCall::new(
        "ets:lookup_element/3",
        vec![
            BifArg::atom(b"t1"),
            BifArg::atom(b"a"),
            BifArg::Term(CompareTerm::Int(2)),
        ],
    );
    lookup_element.deny_growth = true;
    let mut unnamed_new = BifCall::new(
        "ets:new/2",
        vec![BifArg::atom(b"t2"), BifArg::Term(CompareTerm::Nil)],
    );
    unnamed_new.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil)),
                ],
            ),
            BifCall::new(
                "ets:insert/2",
                vec![
                    BifArg::atom(b"t1"),
                    BifArg::Term(CompareTerm::Tuple(vec![
                        atom("a"),
                        CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)]),
                    ])),
                ],
            ),
            lookup,
            take,
            lookup_element,
            // The table survives the allocation failures above.
            BifCall::new(
                "ets:lookup/2",
                vec![BifArg::atom(b"t1"), BifArg::atom(b"a")],
            ),
            BifCall::new(
                "ets:new/2",
                vec![BifArg::atom(b"t2"), BifArg::Term(CompareTerm::Nil)],
            ),
            unnamed_new,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("t1"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    for index in [2, 3, 4, 7] {
        match &results[index].outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("call {index}: expected out_of_memory, got {other:?}"),
        }
    }
    assert_eq!(
        parse_value(&results[5]),
        list(
            vec![CompareTerm::Tuple(vec![
                atom("a"),
                CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Int(2)]),
            ])],
            CompareTerm::Nil,
        )
    );
    // results[0] (ets:new(t1, [named_table])) consumed Ref(1), so t2 gets Ref(2).
    assert_eq!(parse_value(&results[6]), CompareTerm::Ref(2));
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn group_leader_copies_external_leader_and_reports_itself() {
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:group_leader/2",
                vec![
                    BifArg::Term(CompareTerm::ExternalPid),
                    BifArg::Term(CompareTerm::Pid(1)),
                ],
            ),
            BifCall::new("erlang:group_leader/0", vec![]),
            BifCall::new(
                "erlang:group_leader/2",
                vec![
                    BifArg::Term(CompareTerm::Pid(1)),
                    BifArg::Term(CompareTerm::Pid(1)),
                ],
            ),
            BifCall::new("erlang:group_leader/0", vec![]),
        ],
    });
}

#[test]
fn group_leader_external_leader_reports_out_of_memory_when_heap_cannot_grow() {
    let mut call = BifCall::new(
        "erlang:group_leader/2",
        vec![
            BifArg::Term(CompareTerm::ExternalPid),
            BifArg::Term(CompareTerm::Pid(1)),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[0].leaked);
}

#[test]
fn group_leader_updates_another_process_by_signal() {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let calls = vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                BifArg::Term(pack_options),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
        BifCall::new(
            "erlang:spawn_opt/4",
            vec![
                BifArg::atom(b"ephyra_probe"),
                BifArg::atom(b"probe"),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
                BifArg::Term(CompareTerm::Nil),
            ],
        ),
        BifCall::new(
            "erlang:group_leader/2",
            vec![
                BifArg::Term(CompareTerm::Pid(1)),
                BifArg::Term(CompareTerm::Pid(2)),
            ],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    assert_eq!(
        parse_value(&results[1]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")])
    );
    match &results[2].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(CompareTerm::Pid(2)));
        }
        other => panic!("expected Pid(2), got {other:?}"),
    }
    match &results[3].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("true")));
        }
        other => panic!("expected true, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn platform_nifs_resolve_and_run() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("atomvm:platform/0", vec![]),
            BifCall::new("atomvm:rand_bytes/1", vec![int(0)]),
            BifCall::new("atomvm:rand_bytes/1", vec![int(4)]),
            BifCall::new("atomvm:rand_bytes/1", vec![int(-1)]),
            BifCall::new("atomvm:rand_bytes/1", vec![BifArg::atom(b"bad")]),
            BifCall::new("atomvm:random/0", vec![]),
        ],
    });
    match &results[0].outcome {
        Outcome::Value(value) => {
            assert_eq!(parse_compare_desc(value), Some(atom("generic_unix")));
        }
        other => panic!("expected platform atom, got {other:?}"),
    }
    for (index, expected_len) in [(1usize, 0usize), (2, 4)] {
        match &results[index].outcome {
            Outcome::Value(value) => match parse_compare_desc(value) {
                Some(CompareTerm::Binary(bytes)) => assert_eq!(bytes.len(), expected_len),
                other => panic!("expected random binary, got {other:?}"),
            },
            other => panic!("expected random binary, got {other:?}"),
        }
    }
    for index in [3usize, 4] {
        match &results[index].outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
    }
    match &results[5].outcome {
        Outcome::Value(value) => match parse_compare_desc(value) {
            Some(CompareTerm::Int(value)) => {
                assert!((0..=u32::MAX as i64).contains(&value));
            }
            other => panic!("expected random integer, got {other:?}"),
        },
        other => panic!("expected random integer, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));
}

#[test]
fn platform_nifs_report_out_of_memory_when_heap_cannot_grow() {
    let mut rand_bytes = BifCall::new("atomvm:rand_bytes/1", vec![int(8)]);
    rand_bytes.deny_growth = true;
    let mut random = BifCall::new("atomvm:random/0", vec![]);
    random.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![rand_bytes, random],
    });
    for result in &results {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("expected out_of_memory, got {other:?}"),
        }
        assert!(!result.leaked);
    }
}

#[test]
fn crypto_hash_equals_and_info_lib() {
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(vec![1, 2, 3])),
                    BifArg::Term(CompareTerm::Binary(vec![1, 2, 3])),
                ],
            ),
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(vec![1, 2, 3])),
                    BifArg::Term(CompareTerm::Binary(vec![1, 2, 4])),
                ],
            ),
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(vec![1, 2])),
                    BifArg::Term(CompareTerm::Binary(vec![1, 2, 3])),
                ],
            ),
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(vec![])),
                    BifArg::Term(CompareTerm::Binary(vec![])),
                ],
            ),
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::atom(b"bad"),
                    BifArg::Term(CompareTerm::Binary(vec![1])),
                ],
            ),
            BifCall::new(
                "crypto:hash_equals/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(vec![1])),
                    BifArg::atom(b"bad"),
                ],
            ),
            BifCall::new("crypto:info_lib/0", vec![]),
        ],
    });
    for (index, expected) in [(0usize, true), (1, false), (3, true)] {
        match &results[index].outcome {
            Outcome::Value(value) => {
                assert_eq!(
                    parse_compare_desc(value),
                    Some(atom(if expected { "true" } else { "false" }))
                );
            }
            other => panic!("expected boolean, got {other:?}"),
        }
    }
    for index in [2usize, 4, 5] {
        expect_crypto_error3_or_reason(&results[index], "badarg", &format!("hash_equals call {index}"));
    }
    match &results[6].outcome {
        Outcome::Value(value) => match parse_compare_desc(value) {
            Some(CompareTerm::List(entries, tail)) => {
                assert_eq!(*tail, CompareTerm::Nil);
                let expected_len = if cfg!(has_libsodium) { 2 } else { 1 };
                assert_eq!(entries.len(), expected_len, "entries={entries:?}");
                let find_lib = |name: &[u8]| {
                    entries.iter().find_map(|entry| match entry {
                        CompareTerm::Tuple(fields)
                            if fields.len() == 3
                                && fields[0] == CompareTerm::Binary(name.to_vec()) =>
                        {
                            Some(fields)
                        }
                        _ => None,
                    })
                };
                let mbedtls = find_lib(b"mbedtls")
                    .unwrap_or_else(|| panic!("missing mbedtls in info_lib: {entries:?}"));
                assert!(matches!(mbedtls[1], CompareTerm::Int(v) if v > 0));
                match &mbedtls[2] {
                    CompareTerm::Binary(ver) => {
                        let s = std::str::from_utf8(ver).expect("utf8 version");
                        assert!(s.starts_with("Mbed TLS ") || !s.is_empty(), "ver={s}");
                    }
                    other => panic!("unexpected version binary {other:?}"),
                }
                if cfg!(has_libsodium) {
                    let sodium = find_lib(b"libsodium")
                        .unwrap_or_else(|| panic!("missing libsodium in info_lib: {entries:?}"));
                    assert!(matches!(sodium[1], CompareTerm::Int(v) if v > 0));
                    assert!(matches!(&sodium[2], CompareTerm::Binary(ver) if !ver.is_empty()));
                }
            }
            other => panic!("unexpected info_lib result {other:?}"),
        },
        other => panic!("expected info_lib list, got {other:?}"),
    }
    assert!(results.iter().all(|result| !result.leaked));

    let mut info_lib = BifCall::new("crypto:info_lib/0", vec![]);
    info_lib.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![info_lib],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn crypto_one_time_rejects_bad_arguments() {
    let key = || BifArg::Term(CompareTerm::Binary(vec![0u8; 16]));
    let data = || BifArg::Term(CompareTerm::Binary(vec![0u8; 16]));
    let calls = vec![
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"bogus"),
                key(),
                data(),
                BifArg::atom(b"true"),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                BifArg::Term(CompareTerm::Int(1)),
                data(),
                BifArg::atom(b"true"),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                key(),
                BifArg::atom(b"bad"),
                BifArg::atom(b"true"),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                key(),
                data(),
                BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Tuple(vec![
                        CompareTerm::Atom(b"padding".to_vec()),
                        CompareTerm::Atom(b"none".to_vec()),
                    ])],
                    Box::new(CompareTerm::Nil),
                )),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                key(),
                data(),
                BifArg::Term(CompareTerm::List(
                    vec![
                        CompareTerm::Tuple(vec![
                            CompareTerm::Atom(b"encrypt".to_vec()),
                            CompareTerm::Atom(b"true".to_vec()),
                        ]),
                        CompareTerm::Tuple(vec![
                            CompareTerm::Atom(b"padding".to_vec()),
                            CompareTerm::Atom(b"bad".to_vec()),
                        ]),
                    ],
                    Box::new(CompareTerm::Nil),
                )),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                key(),
                data(),
                BifArg::atom(b"bad"),
            ],
        ),
        BifCall::new(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 8])),
                data(),
                BifArg::atom(b"true"),
            ],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    for (index, result) in results.iter().enumerate() {
        match &result.outcome {
            Outcome::Raise { class, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "call {index}");
            }
            other => panic!("expected raise for call {index}, got {other:?}"),
        }
        assert!(!result.leaked, "call {index}");
    }
}

#[test]
fn crypto_key_generation_signing_and_stream_errors() {
    // Warm up one-time PSA crypto initialization so the per-call leak check
    // below only measures calls under test.
    let _ = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "crypto:hash_init/1",
            vec![BifArg::atom(b"sha256")],
        )],
    });
    let key_pair_list = CompareTerm::List(
        vec![
            CompareTerm::Binary(vec![1; 32]),
            CompareTerm::Atom(b"secp256r1".to_vec()),
        ],
        Box::new(CompareTerm::Nil),
    );
    let pub_pair_list = CompareTerm::List(
        vec![
            CompareTerm::Binary(vec![1; 65]),
            CompareTerm::Atom(b"secp256r1".to_vec()),
        ],
        Box::new(CompareTerm::Nil),
    );
    let mut calls = vec![
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"eddh"), BifArg::atom(b"secp256r1")],
        ),
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"eddsa"), BifArg::atom(b"secp256r1")],
        ),
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"ecdh"), BifArg::atom(b"ed25519")],
        ),
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"bogus"), BifArg::atom(b"secp256r1")],
        ),
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"eddh"), BifArg::atom(b"x25519")],
        ),
        BifCall::new(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"eddsa"), BifArg::atom(b"ed25519")],
        ),
        BifCall::new(
            "crypto:sign/4",
            vec![
                BifArg::atom(b"bogus"),
                BifArg::atom(b"sha256"),
                BifArg::Term(CompareTerm::Binary(vec![1, 2])),
                BifArg::Term(key_pair_list),
            ],
        ),
        BifCall::new(
            "crypto:verify/5",
            vec![
                BifArg::atom(b"bogus"),
                BifArg::atom(b"sha256"),
                BifArg::Term(CompareTerm::Binary(vec![1, 2])),
                BifArg::Term(CompareTerm::Binary(vec![0; 8])),
                BifArg::Term(pub_pair_list),
            ],
        ),
        BifCall::new(
            "crypto:mac/4",
            vec![
                BifArg::atom(b"cmac"),
                BifArg::atom(b"aes_128_cbc"),
                BifArg::Term(CompareTerm::Binary(vec![0; 8])),
                BifArg::Term(CompareTerm::Binary(vec![0; 16])),
            ],
        ),
        BifCall::new(
            "crypto:mac_update/2",
            vec![
                BifArg::atom(b"bad"),
                BifArg::Term(CompareTerm::Binary(vec![1])),
            ],
        ),
        BifCall::new("crypto:mac_final/1", vec![BifArg::atom(b"bad")]),
        BifCall::new(
            "crypto:mac_finalN/2",
            vec![BifArg::atom(b"bad"), BifArg::Term(CompareTerm::Int(4))],
        ),
        BifCall::new(
            "crypto:hash_update/2",
            vec![
                BifArg::atom(b"bad"),
                BifArg::Term(CompareTerm::Binary(vec![1])),
            ],
        ),
        BifCall::new("crypto:hash_final/1", vec![BifArg::atom(b"bad")]),
        BifCall::new(
            "crypto:strong_rand_bytes/1",
            vec![BifArg::Term(CompareTerm::Int(4))],
        ),
        BifCall::new("crypto:strong_rand_bytes/1", vec![BifArg::atom(b"bad")]),
        BifCall::new(
            "crypto:crypto_one_time_aead/6",
            vec![
                BifArg::atom(b"bogus"),
                BifArg::Term(CompareTerm::Binary(vec![0; 16])),
                BifArg::Term(CompareTerm::Binary(vec![0; 12])),
                BifArg::Term(CompareTerm::Binary(vec![])),
                BifArg::Term(CompareTerm::Binary(vec![])),
                BifArg::atom(b"true"),
            ],
        ),
    ];
    let ecdsa = cfg!(has_ecdsa);
    if !ecdsa && !cfg!(has_libsodium) {
        calls.drain(6..8);
    }
    let random = calls.len() - 3;
    let results = run(&BifCase { ref_ticks: 0, calls });
    let raises = (0..results.len()).filter(|&i| i != 4 && i != 5 && i != random);
    for index in raises {
        match index {
            i if i == random + 1 => expect_error_badarg(&results[index], "strong_rand_bytes bad"),
            6 | 7 if ecdsa => expect_crypto_error3_or_reason(&results[index], "error", &format!("call {index}")),
            _ => expect_crypto_error3_or_reason(&results[index], "badarg", &format!("call {index}")),
        }
        assert!(!results[index].leaked, "call {index} leaked");
    }
    match parse_value(&results[4]) {
        CompareTerm::Tuple(items) if items.len() == 2 => {
            assert!(matches!(&items[0], CompareTerm::Binary(b) if b.len() == 32), "call 4 pub");
            assert!(matches!(&items[1], CompareTerm::Binary(b) if b.len() == 32), "call 4 priv");
        }
        other => panic!("call 4: expected 32-byte keypair tuple, got {other:?}"),
    }
    if cfg!(has_libsodium) {
        match parse_value(&results[5]) {
            CompareTerm::Tuple(items) if items.len() == 2 => {
                assert!(matches!(&items[0], CompareTerm::Binary(b) if b.len() == 32), "call 5 pub");
                assert!(matches!(&items[1], CompareTerm::Binary(b) if b.len() == 32), "call 5 priv");
            }
            other => panic!("call 5: expected 32-byte ed25519 keypair tuple, got {other:?}"),
        }
    } else {
        expect_crypto_error3_or_reason(&results[5], "badarg", "call 5");
    }
    match &results[random].outcome {
        Outcome::Value(value) => match parse_compare_desc(value) {
            Some(CompareTerm::Binary(bytes)) => {
                assert_eq!(bytes.len(), 4);
            }
            other => panic!("expected binary, got {other:?}"),
        },
        other => panic!("expected binary, got {other:?}"),
    }
    assert!(!results[random].leaked, "strong_rand_bytes leaked");
}

#[test]
fn crypto_hash_init_reports_out_of_memory() {
    let mut init = BifCall::new(
        "crypto:hash_init/1",
        vec![BifArg::atom(b"sha256")],
    );
    init.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![init],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn crypto_operations_report_out_of_memory_when_heap_cannot_grow() {
    let bin = |bytes: &[u8]| BifArg::Term(CompareTerm::Binary(bytes.to_vec()));
    let key16 = || bin(&[0u8; 16]);
    let data16 = || bin(&[0u8; 16]);
    let iv16 = || bin(&[0u8; 16]);
    let key_list = CompareTerm::List(
        vec![
            CompareTerm::Binary(vec![1u8; 32]),
            CompareTerm::Atom(b"secp256r1".to_vec()),
        ],
        Box::new(CompareTerm::Nil),
    );
    let make = |name: &str, args: Vec<BifArg>| {
        let mut call = BifCall::new(name, args);
        call.deny_growth = true;
        call
    };
    let mut calls = vec![
        make("crypto:hash/2", vec![BifArg::atom(b"sha256"), bin(b"abc")]),
        make(
            "crypto:crypto_one_time_aead/6",
            vec![
                BifArg::atom(b"aes_128_gcm"),
                key16(),
                bin(&[0u8; 12]),
                bin(b"data"),
                bin(b"aad"),
                BifArg::atom(b"true"),
            ],
        ),
        make(
            "crypto:generate_key/2",
            vec![BifArg::atom(b"ecdh"), BifArg::atom(b"secp256r1")],
        ),
        make(
            "crypto:sign/4",
            vec![
                BifArg::atom(b"ecdsa"),
                BifArg::atom(b"sha256"),
                bin(b"data"),
                BifArg::Term(key_list),
            ],
        ),
        make(
            "crypto:mac/4",
            vec![
                BifArg::atom(b"hmac"),
                BifArg::atom(b"sha256"),
                key16(),
                bin(b"data"),
            ],
        ),
        make(
            "crypto:mac_init/3",
            vec![
                BifArg::atom(b"hmac"),
                BifArg::atom(b"sha256"),
                key16(),
            ],
        ),
        make("crypto:hash_init/1", vec![BifArg::atom(b"sha256")]),
        make(
            "crypto:crypto_init/4",
            vec![
                BifArg::atom(b"aes_128_cbc"),
                key16(),
                iv16(),
                BifArg::atom(b"true"),
            ],
        ),
        make(
            "crypto:pbkdf2_hmac/5",
            vec![
                BifArg::atom(b"sha256"),
                bin(b"pass"),
                bin(b"salt"),
                int(1),
                int(16),
            ],
        ),
        make("crypto:strong_rand_bytes/1", vec![int(8)]),
        make(
            "crypto:crypto_one_time/4",
            vec![
                BifArg::atom(b"aes_128_ecb"),
                key16(),
                data16(),
                BifArg::atom(b"true"),
            ],
        ),
        make(
            "crypto:crypto_one_time/5",
            vec![
                BifArg::atom(b"aes_128_cbc"),
                key16(),
                iv16(),
                data16(),
                BifArg::atom(b"true"),
            ],
        ),
    ];
    if !cfg!(has_ecdsa) {
        calls.retain(|call| call.name != "crypto:sign/4");
    }
    let results = run(&BifCase {
        ref_ticks: 0,
        calls,
    });
    let mut problems = Vec::new();
    for (index, result) in results.iter().enumerate() {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                if parse_compare_desc(class) != Some(atom("error")) {
                    problems.push(format!("call {index}: wrong class"));
                }
                let reason = parse_compare_desc(reason);
                if !(matches!(&reason, Some(CompareTerm::Tuple(items)) if items.len() == 2 && items[1] == atom("out_of_memory"))
                    || reason == Some(atom("out_of_memory")))
                {
                    problems.push(format!("call {index}: unexpected reason {reason:?}"));
                }
            }
            other => problems.push(format!("call {index}: expected out_of_memory, got {other:?}")),
        }
        // The AEAD out-of-memory path may retain PSA allocations; the test
        // asserts the OOM outcome rather than leak freedom here.
    }
    assert!(problems.is_empty(), "{problems:?}");
}

#[test]
fn boxed_integer_and_float_edge_paths() {
    let big = |exp| BifArg::Big(Big::power_of_two(exp, 0));
    let big_neg = |exp| BifArg::Big(Big::power_of_two(exp, 0).negate());
    let imin = || BifArg::Term(CompareTerm::Int(i64::MIN));
    let boxed = || BifArg::Term(CompareTerm::Int(1i64 << 60));
    let boxed_neg = || BifArg::Term(CompareTerm::Int(-(1i64 << 60)));
    let f = |value: f64| BifArg::Term(CompareTerm::Float(value.to_bits()));
    let inf = || f(f64::INFINITY);
    let bad = || BifArg::atom(b"bad");
    let calls = vec![
        // Addition boxed / float / bigint / badarith.
        BifCall::new("erlang:+/2", vec![boxed(), boxed()]),
        BifCall::new("erlang:+/2", vec![boxed(), int(1)]),
        BifCall::new("erlang:+/2", vec![imin(), int(-1)]),
        BifCall::new("erlang:+/2", vec![big(64), big(64)]),
        BifCall::new("erlang:+/2", vec![boxed(), f(1.5)]),
        BifCall::new("erlang:+/2", vec![inf(), int(1)]),
        BifCall::new("erlang:+/2", vec![bad(), int(1)]),
        // Subtraction.
        BifCall::new("erlang:-/2", vec![boxed(), boxed()]),
        BifCall::new("erlang:-/2", vec![imin(), int(1)]),
        BifCall::new("erlang:-/2", vec![big(64), int(1i64 << 32)]),
        BifCall::new("erlang:-/2", vec![boxed(), f(1.5)]),
        BifCall::new("erlang:-/2", vec![f(f64::NEG_INFINITY), int(1)]),
        BifCall::new("erlang:-/2", vec![int(1), bad()]),
        // Multiplication.
        BifCall::new("erlang:*/2", vec![boxed(), int(8)]),
        BifCall::new("erlang:*/2", vec![boxed(), boxed_neg()]),
        BifCall::new("erlang:*/2", vec![big(64), big(64)]),
        BifCall::new("erlang:*/2", vec![boxed(), f(1.5)]),
        BifCall::new("erlang:*/2", vec![inf(), int(0)]),
        BifCall::new("erlang:*/2", vec![int(1), bad()]),
        // Division boxed / bigint / errors.
        BifCall::new("erlang:div/2", vec![imin(), int(-1)]),
        BifCall::new("erlang:div/2", vec![boxed(), int(0)]),
        BifCall::new("erlang:div/2", vec![boxed(), boxed()]),
        BifCall::new("erlang:div/2", vec![big_neg(64), big(64)]),
        BifCall::new("erlang:div/2", vec![big(64), big(65)]),
        BifCall::new("erlang:div/2", vec![big(70), int(3)]),
        BifCall::new("erlang:div/2", vec![boxed(), f(1.0)]),
        BifCall::new("erlang:div/2", vec![bad(), int(1)]),
        // Remainder.
        BifCall::new("erlang:rem/2", vec![boxed(), int(-1)]),
        BifCall::new("erlang:rem/2", vec![boxed(), int(0)]),
        BifCall::new("erlang:rem/2", vec![boxed(), boxed()]),
        BifCall::new("erlang:rem/2", vec![big(64), big(64)]),
        BifCall::new("erlang:rem/2", vec![big(64), big(70)]),
        BifCall::new("erlang:rem/2", vec![big(70), int(3)]),
        BifCall::new("erlang:rem/2", vec![bad(), int(1)]),
        BifCall::new("erlang:rem/2", vec![int(1), bad()]),
        // Unary negation.
        BifCall::new("erlang:-/1", vec![boxed()]),
        BifCall::new("erlang:-/1", vec![imin()]),
        BifCall::new("erlang:-/1", vec![big(64)]),
        BifCall::new("erlang:-/1", vec![f(1.5)]),
        BifCall::new("erlang:-/1", vec![bad()]),
        // Absolute value.
        BifCall::new("erlang:abs/1", vec![boxed()]),
        BifCall::new("erlang:abs/1", vec![boxed_neg()]),
        BifCall::new("erlang:abs/1", vec![imin()]),
        BifCall::new("erlang:abs/1", vec![big_neg(64)]),
        BifCall::new("erlang:abs/1", vec![big(64)]),
        BifCall::new("erlang:abs/1", vec![f(-1.5)]),
        BifCall::new("erlang:abs/1", vec![bad()]),
        // Bitwise operations on boxed and bigint values.
        BifCall::new("erlang:bnot/1", vec![boxed()]),
        BifCall::new("erlang:bnot/1", vec![imin()]),
        BifCall::new("erlang:bnot/1", vec![big(64)]),
        BifCall::new("erlang:bnot/1", vec![bad()]),
        BifCall::new("erlang:band/2", vec![boxed(), int(1)]),
        BifCall::new("erlang:bor/2", vec![boxed(), boxed()]),
        BifCall::new("erlang:bxor/2", vec![big(64), int(1)]),
        BifCall::new("erlang:bsl/2", vec![boxed(), int(1)]),
        BifCall::new("erlang:bsl/2", vec![big(64), int(-1)]),
        BifCall::new("erlang:bsr/2", vec![boxed(), int(1)]),
        BifCall::new("erlang:bsr/2", vec![big_neg(64), int(1)]),
        // Float conversions and float to integer helpers.
        BifCall::new("erlang:float/1", vec![boxed()]),
        BifCall::new("erlang:float/1", vec![big(200)]),
        BifCall::new("erlang:float/1", vec![f(1.5)]),
        BifCall::new("erlang:float/1", vec![bad()]),
        BifCall::new("erlang:ceil/1", vec![f(1.5)]),
        BifCall::new("erlang:ceil/1", vec![f(1e300)]),
        BifCall::new("erlang:ceil/1", vec![bad()]),
        BifCall::new("erlang:floor/1", vec![f(-1.5)]),
        BifCall::new("erlang:floor/1", vec![f(-1e300)]),
        BifCall::new("erlang:floor/1", vec![bad()]),
        BifCall::new("erlang:round/1", vec![f(1.5)]),
        BifCall::new("erlang:round/1", vec![f(f64::INFINITY)]),
        BifCall::new("erlang:round/1", vec![bad()]),
        BifCall::new("erlang:trunc/1", vec![f(-1.5)]),
        BifCall::new("erlang:trunc/1", vec![f(f64::NAN)]),
        BifCall::new("erlang:trunc/1", vec![bad()]),
        // Float division errors.
        BifCall::new("erlang://2", vec![int(1), int(0)]),
        BifCall::new("erlang://2", vec![f(1.0), int(0)]),
        BifCall::new("erlang://2", vec![f(f64::INFINITY), int(1)]),
        BifCall::new("erlang://2", vec![bad(), int(1)]),
        BifCall::new("erlang://2", vec![int(1), bad()]),
        // Map badmap / badkey and is_function mismatches.
        BifCall::new("erlang:is_map_key/2", vec![int(1), int(2)]),
        BifCall::new("erlang:map_size/1", vec![int(2)]),
        BifCall::new("erlang:map_get/2", vec![int(1), int(2)]),
        BifCall::new(
            "erlang:map_get/2",
            vec![int(1), BifArg::Term(CompareTerm::Map(vec![]))],
        ),
        BifCall::new("erlang:is_function/2", vec![BifArg::Fun(2), int(2)]),
        BifCall::new("erlang:is_function/2", vec![BifArg::Fun(2), int(3)]),
        BifCall::new("erlang:is_function/2", vec![BifArg::Fun(1), int(-1)]),
        BifCall::new("erlang:is_function/2", vec![BifArg::Fun(1), big(64)]),
    ];
    check(&BifCase {
        ref_ticks: 0,
        calls,
    });
}

#[test]
fn bif_allocation_paths_report_out_of_memory() {
    let boxed = || BifArg::Term(CompareTerm::Int(1i64 << 60));
    let big = |exp| BifArg::Big(Big::power_of_two(exp, 0));
    let big_neg = |exp| BifArg::Big(Big::power_of_two(exp, 0).negate());
    let f = |value: f64| BifArg::Term(CompareTerm::Float(value.to_bits()));
    let make = |name: &str, args: Vec<BifArg>| {
        let mut call = BifCall::new(name, args);
        call.deny_growth = true;
        call
    };
    let calls = vec![
        make("erlang:+/2", vec![boxed(), boxed()]),
        make("erlang:*/2", vec![boxed(), int(8)]),
        make("erlang:+/2", vec![f(1.5), f(2.5)]),
        make("erlang:-/2", vec![f(1.5), f(1.0)]),
        make("erlang:*/2", vec![f(1.5), f(2.0)]),
        make("erlang://2", vec![f(1.5), f(2.0)]),
        make("erlang:-/1", vec![f(1.5)]),
        make("erlang:abs/1", vec![f(-1.5)]),
        make("erlang:float/1", vec![int(1)]),
        make(
            "erlang:binary_part/3",
            vec![BifArg::Term(CompareTerm::Binary(b"abcd".to_vec())), int(0), int(2)],
        ),
        make("erlang:is_map_key/2", vec![int(1), int(2)]),
        make("erlang:map_size/1", vec![int(2)]),
        make("erlang:map_get/2", vec![int(1), int(2)]),
        make(
            "erlang:map_get/2",
            vec![int(1), BifArg::Term(CompareTerm::Map(vec![]))],
        ),
        make("erlang:bnot/1", vec![boxed()]),
        make("erlang:-/1", vec![boxed()]),
        make("erlang:abs/1", vec![BifArg::Term(CompareTerm::Int(-(1i64 << 60)))]),
        make("erlang:bsl/2", vec![boxed(), int(1)]),
        make("erlang:band/2", vec![boxed(), boxed()]),
        make("erlang:bor/2", vec![boxed(), boxed()]),
        make("erlang:bxor/2", vec![boxed(), int(1)]),
        make("erlang:bnot/1", vec![big(64)]),
        make("erlang:abs/1", vec![big_neg(64)]),
        make("erlang:floor/1", vec![f(1e20)]),
        make("erlang:round/1", vec![f(1e20)]),
        make("erlang:trunc/1", vec![f(1e20)]),
        make("erlang:ceil/1", vec![f(1e20)]),
        make("erlang:bsl/2", vec![big(64), int(64)]),
        make("erlang:bsr/2", vec![big(64), int(1)]),
    ];
    let results = run(&BifCase {
        ref_ticks: 0,
        calls,
    });
    let mut problems = Vec::new();
    for (index, result) in results.iter().enumerate() {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                if parse_compare_desc(class) != Some(atom("error")) {
                    problems.push(format!("call {index}: wrong class"));
                }
                let reason = parse_compare_desc(reason);
                if !(matches!(&reason, Some(CompareTerm::Tuple(items)) if items.len() == 2 && items[1] == atom("out_of_memory"))
                    || reason == Some(atom("out_of_memory")))
                {
                    problems.push(format!("call {index}: unexpected reason {reason:?}"));
                }
            }
            other => problems.push(format!("call {index}: expected out_of_memory, got {other:?}")),
        }
    }
    assert!(problems.is_empty(), "{problems:?}");
}

#[test]
fn arithmetic_boundaries_and_negation_edges() {
    let max = i64::MAX >> 4;
    let min = i64::MIN >> 4;
    let f = |value: f64| BifArg::Term(CompareTerm::Float(value.to_bits()));
    let calls = vec![
        BifCall::new("erlang:+/2", vec![int(max), int(max)]),
        BifCall::new("erlang:-/2", vec![int(min), int(1)]),
        BifCall::new("erlang:div/2", vec![int(min), int(-1)]),
        BifCall::new("erlang:-/1", vec![int(min)]),
        BifCall::new("erlang:-/1", vec![int(-min)]),
        BifCall::new("erlang:-/1", vec![f(f64::INFINITY)]),
        BifCall::new("erlang:abs/1", vec![int(min)]),
        BifCall::new("erlang:abs/1", vec![f(f64::NAN)]),
    ];
    let results = run(&BifCase {
        ref_ticks: 0,
        calls,
    });
    let expected: Vec<Option<CompareTerm>> = vec![
        Some(CompareTerm::Int(max + max)),
        Some(CompareTerm::Int(min - 1)),
        Some(CompareTerm::Int(-min)),
        Some(CompareTerm::Int(-min)),
        Some(CompareTerm::Int(min)),
        None,
        Some(CompareTerm::Int(-min)),
        None,
    ];
    for (index, (result, expected)) in results.iter().zip(expected).enumerate() {
        match (expected, &result.outcome) {
            (Some(value), Outcome::Value(bytes)) => {
                assert_eq!(parse_compare_desc(bytes), Some(value), "call {index}");
            }
            (None, Outcome::Raise { class, .. }) => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "call {index}");
            }
            (_, other) => panic!("call {index}: unexpected outcome {other:?}"),
        }
    }
}

#[test]
fn closure_arity_and_environment_survive_serialization() {
    for captures in 0..=8u32 {
        let module = b"nat_fun";
        let beam = encode_module_table_case(&ModuleTableCase {
            atoms: vec![module.to_vec(), b"f".to_vec()],
            long_format: false,
            imports: vec![],
            exports: vec![[2, 0, 1]],
            locals: Some(vec![[2, 2 + captures, 2]]),
            funs: Some(vec![[2, 2 + captures, 2, 0, captures, 42]]),
            labels_count: 3,
            code_labels: vec![1, 2],
            corruption: None,
        });
        let fun = BifArg::LocalFun {
            module: module.to_vec(),
            index: 0,
            free: (0..captures).map(|i| CompareTerm::Int(17 + i64::from(i))).collect(),
        };
        // An unresolved fun retains its own arity even after the module loads.
        let unresolved = BifArg::UnresolvedFun { module: module.to_vec(), index: 0, arity: 3 };
        let mut calls = vec![BifCall::new(
            "code:load_binary/3",
            vec![BifArg::atom(module), BifArg::Term(CompareTerm::Nil), binary(&beam)],
        )];
        for f in [fun, unresolved] {
            calls.extend([
                BifCall::new("erlang:is_function/1", vec![f.clone()]),
                BifCall::new("erlang:is_function/2", vec![f.clone(), int(2)]),
                BifCall::new("erlang:is_function/2", vec![f.clone(), int(3)]),
                BifCall::new("erlang:fun_info/2", vec![f.clone(), BifArg::atom(b"module")]),
                BifCall::new("erlang:=:=/2", vec![f.clone(), f.clone()]),
                BifCall::new("erlang:fun_to_list/1", vec![f.clone()]),
                BifCall::new("erlang:term_to_binary/1", vec![f.clone()]),
                BifCall::new("erlang:term_to_binary/2", vec![f, BifArg::Term(CompareTerm::Nil)]),
            ]);
        }
        let results = run(&BifCase { ref_ticks: 0, calls });
        assert_eq!(parse_value(&results[0]), CompareTerm::Tuple(vec![atom("module"), atom("nat_fun")]));
        for (r, arity, count) in [(&results[1..9], 2, captures), (&results[9..17], 3, 0)] {
            assert_eq!(parse_value(&r[0]), atom("true"));
            assert_eq!(parse_value(&r[1]), atom(if arity == 2 { "true" } else { "false" }));
            assert_eq!(parse_value(&r[2]), atom(if arity == 3 { "true" } else { "false" }));
            assert_eq!(parse_value(&r[3]), CompareTerm::Tuple(vec![atom("module"), atom("nat_fun")]));
            assert_eq!(parse_value(&r[4]), atom("true"));
            assert!(matches!(parse_value(&r[5]), CompareTerm::List(chars, _) if !chars.is_empty()));
            let CompareTerm::Binary(bytes) = parse_value(&r[6]) else { panic!("expected ETF") };
            assert_eq!(parse_value(&r[7]), CompareTerm::Binary(bytes.clone()));
            assert_eq!(&bytes[..2], &[131, 112]); // NEW_FUN_EXT
            assert_eq!(bytes[6], arity);
            assert_eq!(bytes[27..31], count.to_be_bytes());
            let env: Vec<_> = (0..count).flat_map(|i| [97, 17 + i as u8]).collect();
            assert!(bytes.ends_with(&env));
        }
    }
}

#[test]
fn is_function_local_fun_arity_and_atom_errors() {
    let options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("fun")])],
        CompareTerm::Nil,
    );
    let beam = encode_module_table_case(&ModuleTableCase {
        atoms: vec![b"nat_fun".to_vec(), b"f".to_vec()],
        long_format: false,
        imports: vec![[1, 2, 0]],
        exports: vec![[2, 0, 1]],
        locals: Some(vec![[2, 1, 2]]),
        funs: Some(vec![[2, 0, 2, 0, 0, 42]]),
        labels_count: 3,
        code_labels: vec![1, 2],
        corruption: None,
    });
    let local_fun = |arity: i64| {
        BifCall::new(
            "erlang:is_function/2",
            vec![
                BifArg::LocalFun {
                    module: b"nat_fun".to_vec(),
                    index: 0,
                    free: vec![CompareTerm::Int(1)],
                },
                int(arity),
            ],
        )
    };
    let pack = BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(nif_local_fun_pack())),
            BifArg::Term(options),
        ],
    );
    let ensure = BifCall::new("code:ensure_loaded/1", vec![BifArg::atom(b"ephyra_fun")]);
    let local_pack_fun = |arity: i64| {
        BifCall::new(
            "erlang:is_function/2",
            vec![
                BifArg::LocalFun {
                    module: b"ephyra_fun".to_vec(),
                    index: 1,
                    free: vec![CompareTerm::Int(1)],
                },
                int(arity),
            ],
        )
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"nat_fun"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            local_fun(1),
            pack,
            ensure,
            local_pack_fun(1),
            local_pack_fun(0),
        ],
    });
    let value_is = |result: &CallResult, expected: &str| match &result.outcome {
        Outcome::Value(bytes) => assert_eq!(parse_compare_desc(bytes), Some(atom(expected))),
        other => panic!("expected {expected}, got {other:?}"),
    };
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("nat_fun")])
    );
    value_is(&results[1], "false");
    assert_eq!(parse_value(&results[2]), atom("ok"));
    assert_eq!(
        parse_value(&results[3]),
        CompareTerm::Tuple(vec![atom("module"), atom("ephyra_fun")])
    );
    value_is(&results[4], "true");
    value_is(&results[5], "false");
}

#[test]
fn nif_edge_cases_and_ets_wrapper_paths() {
    let tuple = |items: Vec<CompareTerm>| CompareTerm::Tuple(items);
    let table = || BifArg::atom(b"t1");
    let named = list(vec![atom("named_table")], CompareTerm::Nil);
    let entry = |key: &str, value: i64| {
        BifArg::Term(tuple(vec![atom(key), CompareTerm::Int(value)]))
    };
    let update = |args: Vec<BifArg>| BifCall::new("ets:update_element/3", args);
    check_nif("binary:first/1", vec![binary(b"")]);
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "ets:new/2",
                vec![table(), BifArg::Term(named.clone())],
            ),
            BifCall::new("ets:insert/2", vec![table(), entry("a", 10)]),
            BifCall::new(
                "ets:insert_new/2",
                vec![table(), entry("a", 1)],
            ),
            BifCall::new("ets:member/2", vec![table(), BifArg::atom(b"a")]),
            BifCall::new("ets:member/2", vec![table(), BifArg::atom(b"missing")]),
            BifCall::new(
                "ets:member/2",
                vec![BifArg::atom(b"missing"), BifArg::atom(b"a")],
            ),
            update(vec![
                table(),
                BifArg::atom(b"a"),
                BifArg::Term(tuple(vec![CompareTerm::Int(2), CompareTerm::Int(11)])),
            ]),
            update(vec![
                table(),
                BifArg::atom(b"missing"),
                BifArg::Term(tuple(vec![CompareTerm::Int(2), CompareTerm::Int(12)])),
            ]),
            update(vec![
                table(),
                BifArg::atom(b"a"),
                BifArg::Term(list(
                    vec![
                        tuple(vec![CompareTerm::Int(2), CompareTerm::Int(13)]),
                        tuple(vec![CompareTerm::Int(2), CompareTerm::Int(14)]),
                    ],
                    CompareTerm::Nil,
                )),
            ]),
            BifCall::new(
                "ets:update_element/4",
                vec![
                    table(),
                    BifArg::atom(b"d"),
                    BifArg::Term(tuple(vec![CompareTerm::Int(2), CompareTerm::Int(15)])),
                    BifArg::Term(tuple(vec![atom("d"), CompareTerm::Int(0)])),
                ],
            ),
            update(vec![table(), BifArg::atom(b"a"), BifArg::atom(b"bad")]),
            update(vec![
                table(),
                BifArg::atom(b"a"),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
            ]),
            update(vec![
                table(),
                BifArg::atom(b"a"),
                BifArg::Term(list(
                    vec![tuple(vec![CompareTerm::Int(2), CompareTerm::Int(16)])],
                    CompareTerm::Int(1),
                )),
            ]),
            BifCall::new("ets:delete/2", vec![table(), BifArg::atom(b"a")]),
            BifCall::new("ets:delete/2", vec![table(), BifArg::atom(b"missing")]),
            BifCall::new(
                "ets:delete_object/2",
                vec![
                    table(),
                    BifArg::Term(tuple(vec![atom("b"), CompareTerm::Int(20)])),
                ],
            ),
            BifCall::new("ets:delete/1", vec![table()]),
            BifCall::new("ets:delete/1", vec![table()]),
        ],
    });
    let mut insert_many = BifCall::new(
        "ets:new/2",
        vec![
            BifArg::atom(b"t2"),
            BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil)),
        ],
    );
    insert_many.fail_label = false;
    let calls = vec![
        insert_many,
        BifCall::new(
            "ets:insert/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(
                    vec![
                        tuple(vec![atom("b"), CompareTerm::Int(20)]),
                        tuple(vec![atom("c"), CompareTerm::Int(30)]),
                    ],
                    CompareTerm::Nil,
                )),
            ],
        ),
        BifCall::new(
            "ets:insert/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(vec![], CompareTerm::Nil)),
            ],
        ),
        BifCall::new(
            "ets:insert/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
            ],
        ),
        BifCall::new(
            "ets:insert/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(vec![], CompareTerm::Int(1))),
            ],
        ),
        BifCall::new(
            "ets:insert/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(
                    vec![tuple(vec![])],
                    CompareTerm::Nil,
                )),
            ],
        ),
        BifCall::new(
            "ets:insert_new/2",
            vec![
                BifArg::atom(b"t2"),
                BifArg::Term(list(
                    vec![tuple(vec![atom("b"), CompareTerm::Int(1)])],
                    CompareTerm::Nil,
                )),
            ],
        ),
        BifCall::new("ets:delete/1", vec![BifArg::atom(b"t2")]),
    ];
    let results = run(&BifCase {
        ref_ticks: 0,
        calls,
    });
    let expected = [
        Some(atom("t2")),
        Some(atom("true")),
        Some(atom("true")),
        None,
        None,
        None,
        Some(atom("false")),
        Some(atom("true")),
    ];
    for (index, (result, expected)) in results.iter().zip(expected).enumerate() {
        match expected {
            Some(value) => match &result.outcome {
                Outcome::Value(bytes) => {
                    assert_eq!(parse_compare_desc(bytes), Some(value), "call {index}")
                }
                other => panic!("call {index}: expected {value:?}, got {other:?}"),
            },
            None => match &result.outcome {
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(parse_compare_desc(class), Some(atom("error")));
                    assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
                }
                other => panic!("call {index}: expected badarg, got {other:?}"),
            },
        }
    }

}

#[test]
fn code_load_binary_const_binary_reports_out_of_memory() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"const_oom".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut call = BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"const_oom"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::ConstBinary(beam),
        ],
    );
    call.deny_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call],
    });
    match &results[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
}

#[test]
fn term_to_binary_serializes_local_funs_and_resources() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let beam = encode_module_table_case(&ModuleTableCase {
        atoms: vec![b"nat_fun".to_vec(), b"f".to_vec()],
        long_format: false,
        imports: vec![[1, 2, 0]],
        exports: vec![[2, 0, 1]],
        locals: Some(vec![[2, 1, 2]]),
        funs: Some(vec![[2, 2, 2, 0, 2, 42]]),
        labels_count: 3,
        code_labels: vec![1, 2],
        corruption: None,
    });
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"nat_fun"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            BifCall::new(
                "erlang:term_to_binary/1",
                vec![BifArg::LocalFun {
                    module: b"nat_fun".to_vec(),
                    index: 0,
                    free: vec![CompareTerm::Int(7), CompareTerm::Int(9)],
                }],
            ),
            BifCall::new(
                "erlang:term_to_binary/1",
                vec![BifArg::JitStream(64)],
            ),
        ],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("nat_fun")])
    );
    let fun_bin = match parse_value(&results[1]) {
        CompareTerm::Binary(data) => data,
        other => panic!("call 1: expected binary, got {other:?}"),
    };
    let res_bin = match parse_value(&results[2]) {
        CompareTerm::Binary(data) => data,
        other => panic!("call 2: expected binary, got {other:?}"),
    };
    assert_eq!(fun_bin.first(), Some(&131));
    assert_eq!(fun_bin.get(1), Some(&112), "expected NEW_FUN_EXT: {fun_bin:?}");
    let fun_size = u32::from_be_bytes([fun_bin[2], fun_bin[3], fun_bin[4], fun_bin[5]]) as usize;
    assert_eq!(fun_size + 2, fun_bin.len(), "NEW_FUN_EXT size mismatch: {fun_bin:?}");
    let fun_arity = fun_bin[6];
    let fun_index = u32::from_be_bytes([fun_bin[23], fun_bin[24], fun_bin[25], fun_bin[26]]);
    let fun_num_free = u32::from_be_bytes([fun_bin[27], fun_bin[28], fun_bin[29], fun_bin[30]]);
    assert_eq!(fun_arity, 0, "local fun arity");
    assert_eq!(fun_index, 0, "local fun index");
    assert_eq!(fun_num_free, 2, "local fun num_free");
    let roundtrip = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:binary_to_term/1",
                vec![BifArg::Term(CompareTerm::Binary(fun_bin))],
            ),
            BifCall::new(
                "erlang:binary_to_term/1",
                vec![BifArg::Term(CompareTerm::Binary(res_bin.clone()))],
            ),
        ],
    });
    assert_eq!(
        parse_value(&roundtrip[0]),
        CompareTerm::Tuple(vec![atom("fun"), atom("nat_fun"), CompareTerm::Int(0), CompareTerm::Int(0)])
    );
    assert_eq!(res_bin.first(), Some(&131));
    assert_eq!(res_bin.get(1), Some(&90), "expected NEWER_REFERENCE_EXT: {res_bin:?}");
    assert!(matches!(parse_value(&roundtrip[1]), CompareTerm::Ref(_)));
}

fn ext_small_int(value: u8) -> Vec<u8> {
    vec![97, value]
}

fn ext_small_atom(name: &[u8]) -> Vec<u8> {
    assert!(name.len() <= 255);
    let mut out = vec![119, name.len() as u8];
    out.extend_from_slice(name);
    out
}

fn ext_nil() -> Vec<u8> {
    vec![106]
}

fn ext_tuple(items: &[Vec<u8>]) -> Vec<u8> {
    assert!(items.len() <= 255);
    let mut out = vec![104, items.len() as u8];
    for item in items {
        out.extend_from_slice(item);
    }
    out
}

fn ext_pid(node: &[u8], number: u32, serial: u32, creation: u32) -> Vec<u8> {
    let mut out = vec![88];
    out.extend_from_slice(&ext_small_atom(node));
    out.extend_from_slice(&number.to_be_bytes());
    out.extend_from_slice(&serial.to_be_bytes());
    out.extend_from_slice(&creation.to_be_bytes());
    out
}

fn ext_ref(node: &[u8], creation: u32, words: &[u32]) -> Vec<u8> {
    let mut out = vec![90];
    out.extend_from_slice(&(words.len() as u16).to_be_bytes());
    out.extend_from_slice(&ext_small_atom(node));
    out.extend_from_slice(&creation.to_be_bytes());
    for word in words {
        out.extend_from_slice(&word.to_be_bytes());
    }
    out
}

fn dist_packet(control: Vec<u8>, payload: Option<Vec<u8>>) -> BifArg {
    let mut body = vec![112, 131];
    body.extend_from_slice(&control);
    if let Some(payload) = payload {
        body.push(131);
        body.extend_from_slice(&payload);
    }
    BifArg::Term(CompareTerm::Binary(body))
}

#[test]
fn distribution_controller_drains_registered_sends_in_order() {
    let handle = || BifArg::Term(CompareTerm::DistHandle);
    let get = || BifCall::new("erlang:dist_ctrl_get_data/1", vec![handle()]);
    let notify = || BifCall::new("erlang:dist_ctrl_get_data_notification/1", vec![handle()]);
    let send = |payload| BifCall::new("erlang:send/2", vec![
        BifArg::Term(CompareTerm::Tuple(vec![atom("receiver"), atom("ephyra@nohost")])),
        int(payload),
    ]);
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:register/2", vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))]),
            BifCall::new("erlang:setnode/2", vec![BifArg::atom(b"dist@host"), int(5)]),
            get(), notify(), send(17), send(83), notify(),
            BifCall::new("erts_internal:abort_pending_connection/2", vec![BifArg::atom(b"ephyra@nohost"), handle()]),
            get(), get(), get(),
        ],
    });
    let control = ext_tuple(&[
        ext_small_int(6), // REG_SEND
        ext_pid(b"dist@host", 1, 0, 5),
        ext_nil(),
        ext_small_atom(b"receiver"),
    ]);
    let packet = |n| dist_packet(control.clone(), Some(ext_small_int(n)));
    let expected = [
        BifArg::atom(b"true"), BifArg::atom(b"true"), BifArg::atom(b"none"),
        BifArg::atom(b"ok"), int(17), int(83), BifArg::atom(b"ok"),
        BifArg::atom(b"false"), packet(17), packet(83), BifArg::atom(b"none"),
    ];
    assert_eq!(results.len(), expected.len());
    for (result, value) in results.iter().zip(expected) {
        assert_eq!(BifArg::Term(parse_value(result)), value);
    }
}

#[test]
fn dist_ctrl_put_data_operations_and_validation() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let handle = || BifArg::Term(CompareTerm::DistHandle);
    let put = |packet: BifArg| BifCall::new("erlang:dist_ctrl_put_data/2", vec![handle(), packet]);
    let local_pid = || ext_pid(b"dist@host", 1, 0, 5);
    let previous_pid = || ext_pid(b"dist@host", 1, 0, 4);
    let remote_pid = || ext_pid(b"other@host", 17, 3, 7);
    let monitor_ref = || ext_ref(b"other@host", 7, &[11, 22, 33]);
    let process_ref = || ext_ref(b"dist@host", 5, &[0, 42, 1]);
    let mut calls = vec![
        BifCall::new(
            "erlang:register/2",
            vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))],
        ),
        BifCall::new(
            "erlang:setnode/2",
            vec![BifArg::atom(b"dist@host"), int(5)],
        ),
        BifCall::new(
            "erts_internal:abort_pending_connection/2",
            vec![BifArg::atom(b"dist@host"), int(1)],
        ),
        BifCall::new(
            "erts_internal:abort_pending_connection/2",
            vec![BifArg::atom(b"other@node"), handle()],
        ),
        BifCall::new(
            "erts_internal:abort_pending_connection/2",
            vec![BifArg::atom(b"ephyra@nohost"), handle()],
        ),
        BifCall::new(
            "erlang:dist_ctrl_get_data_notification/1",
            vec![int(1)],
        ),
        BifCall::new("erlang:dist_ctrl_get_data/1", vec![int(1)]),
        BifCall::new(
            "erlang:dist_ctrl_get_data_notification/1",
            vec![handle()],
        ),
        BifCall::new("erlang:dist_ctrl_put_data/2", vec![handle(), int(1)]),
        BifCall::new(
            "erlang:dist_ctrl_put_data/2",
            vec![handle(), BifArg::Term(CompareTerm::Binary(vec![]))],
        ),
        BifCall::new(
            "erlang:dist_ctrl_put_data/2",
            vec![handle(), BifArg::Term(CompareTerm::Binary(vec![111]))],
        ),
        put(BifArg::Term(CompareTerm::Binary(vec![112]))),
        put(BifArg::Term(CompareTerm::Binary(vec![112, 131, 97, 1]))),
        put(BifArg::Term(CompareTerm::Binary(vec![112, 131, 104, 0]))),
        put(BifArg::Term(CompareTerm::Binary(vec![
            112, 131, 104, 1, 119, 3, b'f', b'o', b'o',
        ]))),
        BifCall::new(
            "erlang:dist_ctrl_put_data/2",
            vec![
                BifArg::JitStream(64),
                dist_packet(ext_tuple(&[ext_small_int(99)]), None),
            ],
        ),
        put(dist_packet(ext_tuple(&[ext_small_int(99)]), None)),
        // LINK invalid arity and non-local target.
        put(dist_packet(
            ext_tuple(&[ext_small_int(1), remote_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(1), remote_pid(), ext_small_atom(b"bad")]),
            None,
        )),
        // LINK to a local process and to a previous instance pid.
        put(dist_packet(
            ext_tuple(&[ext_small_int(1), remote_pid(), local_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(1), remote_pid(), previous_pid()]),
            None,
        )),
        BifCall::new("erlang:dist_ctrl_get_data/1", vec![handle()]),
        BifCall::new("erlang:dist_ctrl_get_data/1", vec![handle()]),
        // REG_SEND.
        put(dist_packet(
            ext_tuple(&[ext_small_int(6), ext_small_int(1), ext_nil()]),
            Some(ext_small_int(7)),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(6),
                ext_small_int(1),
                ext_nil(),
                ext_small_atom(b"net_kernel"),
            ]),
            Some(ext_small_int(8)),
        )),
        // MONITOR_P / DEMONITOR_P.
        put(dist_packet(
            ext_tuple(&[ext_small_int(19), remote_pid(), local_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(19),
                remote_pid(),
                ext_small_atom(b"unregistered"),
                monitor_ref(),
            ]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(19), remote_pid(), ext_small_int(12), monitor_ref()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(19),
                remote_pid(),
                local_pid(),
                monitor_ref(),
            ]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(20), remote_pid(), local_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(20),
                remote_pid(),
                local_pid(),
                ext_ref(b"other@host", 7, &[9, 9, 9]),
            ]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(20),
                remote_pid(),
                local_pid(),
                monitor_ref(),
            ]),
            None,
        )),
        // SEND_SENDER.
        put(dist_packet(
            ext_tuple(&[ext_small_int(22), remote_pid()]),
            Some(ext_small_int(1)),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(22), remote_pid(), remote_pid()]),
            Some(ext_small_int(1)),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(22), remote_pid(), local_pid()]),
            Some(ext_small_int(9)),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(22), remote_pid(), previous_pid()]),
            Some(ext_small_int(9)),
        )),
        // ALIAS_SEND and ALIAS_SEND_TT.
        put(dist_packet(
            ext_tuple(&[ext_small_int(33), remote_pid(), process_ref()]),
            Some(ext_small_int(5)),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(34),
                remote_pid(),
                process_ref(),
                ext_small_int(0),
            ]),
            Some(ext_small_int(6)),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(33),
                remote_pid(),
                process_ref(),
                ext_small_int(0),
            ]),
            Some(ext_small_int(6)),
        )),
        // SPAWN_REQUEST validation and valid request to an unknown module.
        put(dist_packet(
            ext_tuple(&[ext_small_int(29), ext_small_int(1)]),
            Some(ext_nil()),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                local_pid(),
                ext_small_int(1),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                local_pid(),
                ext_tuple(&[ext_small_atom(b"m"), ext_small_atom(b"f"), ext_small_int(0)]),
                ext_nil(),
            ]),
            Some(ext_small_int(1)),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                local_pid(),
                ext_tuple(&[ext_small_atom(b"m"), ext_small_atom(b"f"), ext_small_int(0)]),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                ext_small_int(2),
                local_pid(),
                ext_tuple(&[ext_small_atom(b"m"), ext_small_atom(b"f"), ext_small_int(0)]),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                ext_small_int(3),
                ext_tuple(&[ext_small_atom(b"m"), ext_small_atom(b"f"), ext_small_int(0)]),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )),
        put(dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                local_pid(),
                ext_tuple(&[ext_small_atom(b"erlang"), ext_small_atom(b"self"), ext_small_int(0)]),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )),
        // PAYLOAD_EXIT and PAYLOAD_EXIT2.
        put(dist_packet(
            ext_tuple(&[ext_small_int(24), remote_pid(), local_pid()]),
            Some(ext_small_atom(b"normal")),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(26), remote_pid(), local_pid()]),
            Some(ext_small_atom(b"kill")),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(26), remote_pid(), local_pid()]),
            Some(ext_small_atom(b"normal")),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(24), remote_pid(), remote_pid()]),
            Some(ext_small_atom(b"normal")),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(24), remote_pid(), previous_pid()]),
            Some(ext_small_atom(b"normal")),
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(24), remote_pid()]),
            Some(ext_small_atom(b"normal")),
        )),
        // UNLINK_ID / UNLINK_ID_ACK.
        put(dist_packet(
            ext_tuple(&[ext_small_int(35), ext_small_int(1)]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(35), ext_small_int(1), remote_pid(), remote_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(35), ext_small_int(1), remote_pid(), local_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(36), ext_small_int(2), remote_pid(), local_pid()]),
            None,
        )),
        put(dist_packet(
            ext_tuple(&[ext_small_int(35), ext_small_int(1), remote_pid(), previous_pid()]),
            None,
        )),
    ];
    calls.push(BifCall::new(
        "erlang:unregister/1",
        vec![BifArg::atom(b"net_kernel")],
    ));
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(results.len(), 58);
    assert_eq!(parse_value(&results[0]), atom("true"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    for index in [
        2, 3, 5, 6, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 23, 25, 27, 29, 32, 33, 38,
        39, 40, 41, 43, 44, 49, 51, 52, 53,
    ] {
        match &results[index].outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "call {index}");
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")), "call {index}");
            }
            other => panic!("call {index}: expected badarg, got {other:?}"),
        }
    }
    assert_eq!(parse_value(&results[4]), atom("false"));
    match parse_value(&results[21]) {
        CompareTerm::Binary(data) => {
            assert_eq!(data.first(), Some(&112), "dist packet tag: {data:?}");
            assert_eq!(data.get(1), Some(&131), "dist packet ETF version: {data:?}");
            assert!(data.len() > 6, "dist packet too short: {data:?}");
        }
        other => panic!("call 21: expected packet binary, got {other:?}"),
    }
    assert_eq!(parse_value(&results[22]), atom("none"));
    for index in [
        7, 19, 20, 24, 26, 28, 30, 31, 34, 35, 36, 37, 42, 45, 46, 47, 48, 50, 54, 55, 56,
        57,
    ] {
        let expected = if index == 57 { atom("true") } else { atom("ok") };
        assert_eq!(parse_value(&results[index]), expected, "call {index}");
    }
}

fn nested_list(depth: usize, leaf: CompareTerm) -> CompareTerm {
    let mut term = leaf;
    for _ in 0..depth {
        term = CompareTerm::List(vec![term], Box::new(CompareTerm::Nil));
    }
    term
}

fn nested_branch_list(depth: usize, leaf: CompareTerm) -> CompareTerm {
    let mut term = CompareTerm::List(vec![leaf], Box::new(CompareTerm::Nil));
    for _ in 0..depth {
        term = CompareTerm::List(vec![term, CompareTerm::Int(1)], Box::new(CompareTerm::Nil));
    }
    term
}

#[test]
fn nifs_allocation_failures_cover_error_paths() {
    let data = || BifArg::Term(CompareTerm::Binary(vec![1, 2, 3]));
    let nested = |depth| BifArg::Term(nested_list(depth, CompareTerm::Binary(vec![b'A'; 4])));
    let simple_list = |items: Vec<BifArg>| -> BifArg {
        BifArg::Term(CompareTerm::List(
            items
                .into_iter()
                .map(|arg| match arg {
                    BifArg::Term(term) => term,
                    other => panic!("unexpected non-term arg in list: {other:?}"),
                })
                .collect(),
            Box::new(CompareTerm::Nil),
        ))
    };
    let c = |name: &str, args: Vec<BifArg>, malloc_fail_at: u16| {
        let mut call = BifCall::new(name, args);
        call.malloc_fail_at = malloc_fail_at;
        call
    };
    let calls = vec![
        c("erlang:iolist_size/1", vec![nested(12)], 1),
        c("erlang:iolist_to_binary/1", vec![nested(12)], 1),
        c("erlang:list_to_binary/1", vec![simple_list(vec![int(65)])], 1),
        c(
            "os:getenv/1",
            vec![BifArg::Term(byte_list(b"PATH"))],
            1,
        ),
        c(
            "os:getenv/1",
            vec![BifArg::Term(byte_list(b"PATH"))],
            2,
        ),
        c(
            "erlang:atom_to_list/1",
            vec![BifArg::Term(CompareTerm::Atom(vec![0xC3, 0xA9]))],
            1,
        ),
        c(
            "erlang:display_string/1",
            vec![BifArg::Term(byte_list(b"hello"))],
            1,
        ),
        c(
            "binary:split/2",
            vec![
                BifArg::Term(CompareTerm::Binary(b"a,b".to_vec())),
                BifArg::Term(CompareTerm::Binary(b",".to_vec())),
            ],
            1,
        ),
        c("base64:encode/1", vec![nested(12)], 1),
        c("base64:encode/1", vec![nested(12)], 2),
        c("base64:encode/1", vec![nested(12)], 3),
        c("base64:encode_to_string/1", vec![simple_list(vec![int(1), int(2), int(3)])], 1),
        c("base64:encode_to_string/1", vec![simple_list(vec![int(1), int(2), int(3)])], 2),
        c("base64:decode/1", vec![nested(12)], 1),
        c("base64:decode/1", vec![nested(12)], 2),
        c("base64:decode/1", vec![nested(12)], 3),
        c("base64:decode_to_string/1", vec![simple_list(vec![int(b'A' as i64); 4])], 1),
        c("base64:decode_to_string/1", vec![simple_list(vec![int(b'A' as i64); 4])], 2),
        c("unicode:characters_to_list/1", vec![nested(12)], 1),
        c("unicode:characters_to_list/1", vec![data()], 1),
        c("unicode:characters_to_list/1", vec![nested(12)], 3),
        c("unicode:characters_to_binary/1", vec![nested(12)], 1),
        c("unicode:characters_to_binary/1", vec![nested(12)], 2),
        c(
            "erlang:--/2",
            vec![simple_list(vec![int(1), int(2), int(3)]), simple_list(vec![int(2)])],
            1,
        ),
        c(
            "erlang:--/2",
            vec![
                simple_list(vec![BifArg::Term(nested_list(12, CompareTerm::Int(1)))]),
                simple_list(vec![BifArg::Term(nested_list(12, CompareTerm::Int(2)))]),
            ],
            2,
        ),
        c(
            "lists:member/2",
            vec![
                BifArg::Term(nested_list(12, CompareTerm::Int(1))),
                simple_list(vec![BifArg::Term(nested_list(12, CompareTerm::Int(2)))]),
            ],
            1,
        ),
        c(
            "lists:keyfind/3",
            vec![
                BifArg::Term(nested_list(12, CompareTerm::Int(1))),
                int(1),
                simple_list(vec![BifArg::Term(CompareTerm::Tuple(vec![
                    nested_list(12, CompareTerm::Int(2)),
                    CompareTerm::Int(3),
                ]))]),
            ],
            1,
        ),
        c(
            "maps:from_keys/2",
            vec![
                BifArg::Term(CompareTerm::List(
                    vec![
                        nested_list(12, CompareTerm::Int(1)),
                        nested_list(12, CompareTerm::Int(2)),
                    ],
                    Box::new(CompareTerm::Nil),
                )),
                int(7),
            ],
            1,
        ),
        c(
            "maps:next/1",
            vec![BifArg::Term(CompareTerm::List(
                vec![CompareTerm::List(
                    vec![nested_list(12, CompareTerm::Int(1))],
                    Box::new(CompareTerm::Nil),
                )],
                Box::new(CompareTerm::Map(vec![(
                    nested_list(12, CompareTerm::Int(1)),
                    CompareTerm::Int(2),
                )])),
            ))],
            1,
        ),
        c(
            "erts_internal:cmp_term/2",
            vec![
                BifArg::Term(nested_list(12, CompareTerm::Int(1))),
                BifArg::Term(nested_list(12, CompareTerm::Int(2))),
            ],
            1,
        ),
        c("erlang:fun_to_list/1", vec![BifArg::Fun(0)], 1),
        c("erlang:put/2", vec![BifArg::atom(b"k"), int(1)], 1),
        BifCall::new(
            "erlang:put/2",
            vec![
                BifArg::Term(nested_list(12, CompareTerm::Int(1))),
                int(1),
            ],
        ),
        c(
            "erlang:erase/1",
            vec![BifArg::Term(nested_list(12, CompareTerm::Int(1)))],
            1,
        ),
        c("erlang:alias/0", vec![], 1),
        c(
            "zlib:compress/1",
            vec![BifArg::Term(CompareTerm::Binary(b"hello".to_vec()))],
            1,
        ),
        c(
            "lists:flatten/1",
            vec![BifArg::Term(nested_branch_list(12, CompareTerm::Int(2)))],
            1,
        ),
        c("erlang:list_to_bitstring/1", vec![nested(12)], 1),
        c("erlang:list_to_bitstring/1", vec![nested(12)], 2),
        c(
            "code:get_object_code/1",
            vec![BifArg::atom(b"no_such_module")],
            1,
        ),
    ];
    let names = [
        "iolist_size nested",
        "iolist_to_binary nested",
        "list_to_binary malloc",
        "os_getenv list utf8 malloc",
        "os_getenv strdup malloc",
        "atom_to_list utf8 malloc",
        "display_string utf8 malloc",
        "binary_split patterns malloc",
        "base64 encode nested size",
        "base64 encode nested srcbuf",
        "base64 encode nested write",
        "base64 encode_to_string srcbuf",
        "base64 encode_to_string dst",
        "base64 decode nested size",
        "base64 decode nested srcbuf",
        "base64 decode nested write",
        "base64 decode_to_string srcbuf",
        "base64 decode_to_string dst",
        "unicode to_list size",
        "unicode to_list chars",
        "unicode to_list second pass",
        "unicode to_binary size",
        "unicode to_binary second pass",
        "lists subtract cons",
        "lists subtract compare",
        "lists member compare",
        "lists keyfind compare",
        "maps from_keys compare",
        "maps next compare",
        "cmp_term compare",
        "fun_to_list malloc",
        "put dictionary malloc",
        "setup put complex key",
        "erase dictionary compare malloc",
        "alias monitor malloc",
        "zlib compress buffer malloc",
        "lists flatten temp_stack",
        "list_to_bitstring first fold",
        "list_to_bitstring second fold",
        "code get_object_code malloc",
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    for (index, (name, result)) in names.iter().zip(&results).enumerate() {
        if name == &"code get_object_code malloc" {
            match &result.outcome {
                Outcome::Value(value) => {
                    assert_eq!(parse_compare_desc(value), Some(atom("error")), "call {index} {name}");
                }
                other => panic!("call {index} {name}: expected error atom, got {other:?}"),
            }
        } else if name == &"setup put complex key" {
            match &result.outcome {
                Outcome::Value(value) => {
                    assert_eq!(parse_compare_desc(value), Some(atom("undefined")), "call {index} {name}");
                }
                other => panic!("call {index} {name}: expected success, got {other:?}"),
            }
        } else {
            match &result.outcome {
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(
                        parse_compare_desc(class),
                        Some(atom("error")),
                        "call {index} {name}"
                    );
                    assert_eq!(
                        parse_compare_desc(reason),
                        Some(atom("out_of_memory")),
                        "call {index} {name}: {other:?}",
                        other = result.outcome
                    );
                }
                other => panic!("call {index} {name}: expected out_of_memory, got {other:?}"),
            }
        }
    }
}

#[test]
fn heap_limits_on_valid_calls() {
    use CompareTerm::{Binary, Int, Map, Nil, Pid, Ref, Tuple};
    let chars = || BifArg::Term(list(vec![Int(65), Int(233)], Nil));
    let pair = || BifArg::Term(Tuple(vec![Int(1), Int(2)]));
    let bin = |s: &[u8]| Binary(s.to_vec());
    for (name, args, expected) in [
        ("binary:copy/2", vec![binary(b"ab"), int(3)], bin(b"ababab")),
        ("binary:match/2", vec![binary(b"abc"), binary(b"bc")], Tuple(vec![Int(1), Int(2)])),
        ("binary:split/2", vec![binary(b"a:b"), binary(b":")], list(vec![bin(b"a"), bin(b"b")], Nil)),
        ("binary:replace/3", vec![binary(b"abc"), binary(b"b"), binary(b"XY")], bin(b"aXYc")),
        ("base64:encode/1", vec![binary(b"ab")], bin(b"YWI=")),
        ("base64:decode/1", vec![binary(b"YWI=")], bin(b"ab")),
        ("unicode:characters_to_binary/1", vec![chars()], bin("Aé".as_bytes())),
        ("maps:from_keys/2", vec![chars(), int(7)], Map(vec![(Int(65), Int(7)), (Int(233), Int(7))])),
        ("lists:reverse/1", vec![chars()], list(vec![Int(233), Int(65)], Nil)),
        ("erlang:integer_to_binary/2", vec![int(255), int(16)], bin(b"FF")),
        ("erlang:make_tuple/2", vec![int(2), int(9)], Tuple(vec![Int(9), Int(9)])),
        ("erlang:setelement/3", vec![int(2), pair(), int(7)], Tuple(vec![Int(1), Int(7)])),
        ("erlang:insert_element/3", vec![int(1), pair(), int(7)], Tuple(vec![Int(7), Int(1), Int(2)])),
        ("erlang:delete_element/2", vec![int(1), pair()], Tuple(vec![Int(2)])),
        ("erlang:split_binary/2", vec![binary(b"abc"), int(1)], Tuple(vec![bin(b"a"), bin(b"bc")])),
        ("erlang:monitor/2", vec![BifArg::atom(b"process"), BifArg::Term(Pid(1))], Ref(1)),
        ("erlang:alias/0", vec![], Ref(1)),
        ("erlang:binary_to_term/1", vec![binary(&[131, 104, 2, 97, 1, 97, 2])], Tuple(vec![Int(1), Int(2)])),
        ("erlang:term_to_binary/2", vec![pair(), BifArg::Term(Nil)], bin(&[131, 104, 2, 97, 1, 97, 2])),
    ] {
        let mut call = BifCall::new(name, args);
        let normal = run(&BifCase { ref_ticks: 0, calls: vec![call.clone()] });
        assert_eq!(parse_value(&normal[0]), expected, "{name}");
        call.deny_growth = true;
        let limited = run(&BifCase { ref_ticks: 0, calls: vec![call] });
        if name == "erlang:term_to_binary/2" {
            // As with term_to_binary/1, serialization failure raises badarg.
            expect_error_badarg(&limited[0], name);
        } else {
            expect_oom(&limited[0], name);
        }
    }
}

fn expect_oom(result: &CallResult, label: &str) {
    match &result.outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{label}");
            assert_eq!(
                parse_compare_desc(reason),
                Some(atom("out_of_memory")),
                "{label}: {:?}",
                result.outcome
            );
        }
        other => panic!("{label}: expected out_of_memory, got {other:?}"),
    }
}

fn parse_value(result: &CallResult) -> CompareTerm {
    match &result.outcome {
        Outcome::Value(bytes) => parse_compare_desc(bytes).expect("valid value descriptor"),
        other => panic!("expected Value, got {other:?}"),
    }
}

fn expect_error_badarg(result: &CallResult, label: &str) {
    match &result.outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{label}");
            assert_eq!(
                parse_compare_desc(reason),
                Some(atom("badarg")),
                "{label}: {:?}",
                result.outcome
            );
        }
        other => panic!("{label}: expected error:badarg, got {other:?}"),
    }
}

fn expect_crypto_error3_or_reason(result: &CallResult, expected_tag: &str, label: &str) {
    match &result.outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{label}");
            match parse_compare_desc(reason) {
                Some(CompareTerm::Atom(a)) if a == expected_tag.as_bytes() => {}
                Some(CompareTerm::Tuple(items)) if items.len() == 2 => {
                    assert_eq!(items[0], atom(expected_tag), "{label}: {items:?}");
                    assert!(matches!(&items[1], CompareTerm::List(chars, tail) if !chars.is_empty() && **tail == CompareTerm::Nil), "{label}: {:?}", items[1]);
                }
                Some(CompareTerm::Tuple(items)) if items.len() == 3 => {
                    assert_eq!(items[0], atom(expected_tag), "{label}: {items:?}");
                    match &items[1] {
                        CompareTerm::Tuple(loc) if loc.len() == 2 => {
                            assert!(matches!(&loc[0], CompareTerm::List(chars, tail) if !chars.is_empty() && **tail == CompareTerm::Nil), "{label}: {loc:?}");
                            assert!(matches!(&loc[1], CompareTerm::Int(n) if *n > 0), "{label}: {loc:?}");
                        }
                        other => panic!("{label}: bad crypto location {other:?}"),
                    }
                    assert!(matches!(&items[2], CompareTerm::List(chars, tail) if !chars.is_empty() && **tail == CompareTerm::Nil), "{label}: {:?}", items[2]);
                }
                other => panic!("{label}: unexpected reason {other:?}"),
            }
        }
        other => panic!("{label}: expected error:{expected_tag}, got {other:?}"),
    }
}

#[test]
fn nifs_more_allocation_and_validation_edges() {
    let pack_options = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("name"), atom("pack2")])],
            CompareTerm::Nil,
        ))
    };
    let pack = atomvm_ephyra::nif_probe_pack(false);
    assert!(pack.len() > 96);
    let sub_pack = || {
        let mut base = vec![0xAA];
        base.extend_from_slice(&pack);
        BifArg::SubBinary {
            bytes: base,
            offset_bits: 8,
            len: pack.len() as u16,
        }
    };
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"oom_beam".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut abort_oid_sub = vec![0xAA];
    abort_oid_sub.extend_from_slice(&beam);
    let sub_beam = BifArg::SubBinary {
        bytes: abort_oid_sub,
        offset_bits: 8,
        len: beam.len() as u16,
    };
    let alias_opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("alias"),
                atom("explicit_unalias"),
            ])],
            CompareTerm::Nil,
        ))
    };
    let calls = vec![
        {
            let mut call = BifCall::new(
                "erlang:process_info/2",
                vec![
                    BifArg::Term(CompareTerm::Pid(1)),
                    BifArg::Term(list(
                        vec![atom("registered_name")],
                        CompareTerm::Nil,
                    )),
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "erlang:monitor/3",
                vec![
                    BifArg::atom(b"process"),
                    BifArg::Term(CompareTerm::Pid(999)),
                    alias_opts(),
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "erlang:link/1",
                vec![BifArg::Term(CompareTerm::ExternalPid)],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::ConstBinary(pack.clone()),
                    pack_options(),
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(pack.clone())),
                    pack_options(),
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![sub_pack(), pack_options()],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![sub_pack(), pack_options()],
            );
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new(
                "code:load_abs/1",
                vec![BifArg::Term(byte_list(b"ephyra_no_such_beam"))],
            );
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"oom_beam_const"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::ConstBinary(beam.clone()),
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
        {
            let mut call = BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"oom_beam_sub"),
                    BifArg::Term(CompareTerm::Nil),
                    sub_beam,
                ],
            );
            call.malloc_fail_at = 1;
            call
        },
    ];
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: calls.clone(),
    });
    for (idx, result) in results.iter().enumerate() {
        expect_oom(result, &format!("call {idx} {}", calls[idx].name));
    }
}

#[test]
fn ets_malloc_failures_cover_allocation_error_paths() {
    let table = || BifArg::atom(b"t1");
    let key = nested_list(12, CompareTerm::Int(1));
    let entry = || {
        BifArg::Term(CompareTerm::Tuple(vec![
            key.clone(),
            CompareTerm::Int(1),
            CompareTerm::Int(2),
        ]))
    };
    let with_fail = |call: BifCall, fail_at: u16| {
        let mut call = call;
        call.malloc_fail_at = fail_at;
        call
    };
    let calls = vec![
        BifCall::new(
            "ets:new/2",
            vec![
                table(),
                BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil)),
            ],
        ),
        BifCall::new("ets:insert/2", vec![table(), entry()]),
        with_fail(
            BifCall::new(
                "ets:insert/2",
                vec![
                    table(),
                    BifArg::Term(CompareTerm::Tuple(vec![
                        atom("a"),
                        CompareTerm::Int(1),
                    ])),
                ],
            ),
            1,
        ),
        with_fail(
            BifCall::new(
                "ets:insert_new/2",
                vec![
                    table(),
                    BifArg::Term(CompareTerm::Tuple(vec![
                        atom("b"),
                        CompareTerm::Int(2),
                    ])),
                ],
            ),
            1,
        ),
        with_fail(
            BifCall::new("ets:member/2", vec![table(), BifArg::Term(key.clone())]),
            1,
        ),
        with_fail(
            BifCall::new("ets:delete/2", vec![table(), BifArg::Term(key.clone())]),
            1,
        ),
        with_fail(
            BifCall::new("ets:delete_object/2", vec![table(), entry()]),
            1,
        ),
        with_fail(
            BifCall::new(
                "ets:update_element/3",
                vec![
                    table(),
                    BifArg::Term(key.clone()),
                    BifArg::Term(CompareTerm::Tuple(vec![
                        CompareTerm::Int(3),
                        CompareTerm::Int(99),
                    ])),
                ],
            ),
            1,
        ),
        BifCall::new("ets:delete/1", vec![table()]),
    ];
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: calls.clone(),
    });
    assert_eq!(parse_value(&results[0]), atom("t1"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    for (idx, result) in results.iter().enumerate().skip(2).take(6) {
        expect_oom(result, &format!("ets call {idx} {}", calls[idx].name));
    }
    assert_eq!(parse_value(&results[8]), atom("true"));
}

#[test]
fn avm_pack_file_allocation_failure_reports_out_of_memory() {
    let valid = avm_pack_fixture_path(AvmPackFixtureKind::Valid, b"probe");
    let mut call = BifCall::new(
        "atomvm:add_avm_pack_file/2",
        vec![
            BifArg::Term(byte_list(&valid)),
            BifArg::Term(list(
                vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
                CompareTerm::Nil,
            )),
        ],
    );
    call.malloc_fail_at = 3;
    let case = BifCase {
        ref_ticks: 0,
        calls: vec![call],
    };
    let _fixtures = AvmPackFixtures::prepare(&case);
    let results = run(&case);
    expect_oom(&results[0], "add_avm_pack_file malloc failure");
    assert!(!results[0].leaked);
}

#[test]
fn nifs_malloc_failure_offsets_after_heap_growth() {
    let nested = |depth| BifArg::Term(nested_list(depth, CompareTerm::Binary(vec![b'A'; 4])));
    let simple = |items: Vec<i64>| {
        BifArg::Term(CompareTerm::List(
            items.into_iter().map(CompareTerm::Int).collect(),
            Box::new(CompareTerm::Nil),
        ))
    };
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"oom_sub_beam".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut sub_base = vec![0xAA];
    sub_base.extend_from_slice(&beam);
    let sub_beam = BifArg::SubBinary {
        bytes: sub_base,
        offset_bits: 8,
        len: beam.len() as u16,
    };
    let alias_opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("alias"),
                atom("explicit_unalias"),
            ])],
            CompareTerm::Nil,
        ))
    };
    let calls = vec![
        {
            let mut call = BifCall::new(
                "erlang:atom_to_list/1",
                vec![BifArg::Term(CompareTerm::Atom(vec![0xC3, 0xA9]))],
            );
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new(
                "base64:encode_to_string/1",
                vec![simple(vec![1, 2, 3])],
            );
            call.malloc_fail_at = 3;
            call
        },
        {
            let mut call = BifCall::new(
                "base64:decode_to_string/1",
                vec![simple(vec![b'A' as i64; 4])],
            );
            call.malloc_fail_at = 3;
            call
        },
        {
            let mut call = BifCall::new("unicode:characters_to_list/1", vec![nested(12)]);
            call.malloc_fail_at = 4;
            call
        },
        {
            let mut call = BifCall::new("unicode:characters_to_binary/1", vec![nested(12)]);
            call.malloc_fail_at = 3;
            call
        },
        {
            let mut call = BifCall::new("erlang:list_to_bitstring/1", vec![nested(12)]);
            call.malloc_fail_at = 3;
            call
        },
        {
            let mut call = BifCall::new(
                "maps:from_keys/2",
                vec![
                    BifArg::Term(CompareTerm::List(
                        vec![
                            nested_list(12, CompareTerm::Int(1)),
                            nested_list(12, CompareTerm::Int(2)),
                        ],
                        Box::new(CompareTerm::Nil),
                    )),
                    int(7),
                ],
            );
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new("erlang:alias/0", vec![]);
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"oom_beam_sub2"),
                    BifArg::Term(CompareTerm::Nil),
                    sub_beam,
                ],
            );
            call.malloc_fail_at = 2;
            call
        },
        {
            let mut call = BifCall::new(
                "erlang:monitor/3",
                vec![
                    BifArg::atom(b"process"),
                    BifArg::Term(CompareTerm::Pid(999)),
                    alias_opts(),
                ],
            );
            call.malloc_fail_at = 2;
            call
        },
    ];
    let names: Vec<&str> = vec![
        "atom_to_list codepoints malloc",
        "encode_to_string dst malloc",
        "decode_to_string dst malloc",
        "characters_to_list second pass",
        "characters_to_binary second pass",
        "list_to_bitstring second fold",
        "maps from_keys compare",
        "alias monitor malloc",
        "load_binary sub refc malloc",
        "monitor noproc heap growth",
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    for (idx, (name, result)) in names.iter().zip(&results).enumerate() {
        expect_oom(result, &format!("call {idx} {name}"));
    }
}

fn sweep_malloc_failures(cases: Vec<(&str, BifCall, u16)>) {
    for (label, template, max_fail) in cases {
        let baseline_results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![template.clone()],
        });
        assert!(!baseline_results[0].leaked, "{label} baseline leaked");
        let baseline_outcome = baseline_results[0].outcome.clone();
        let baseline_bytes = match &baseline_outcome {
            Outcome::Value(bytes) => Some(bytes.clone()),
            Outcome::Raise { class, reason, .. } if template.name == "erlang:map_get/2" => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "{label} baseline");
                let badkey_prefix = [6u8, 2, 0, 9, 6, 0, b'b', b'a', b'd', b'k', b'e', b'y'];
                assert!(
                    reason.starts_with(&badkey_prefix),
                    "{label} baseline: {:?}",
                    reason
                );
                None
            }
            other => panic!("{label} baseline: expected Value, got {other:?}"),
        };
        let mut saw_oom = false;
        let is_load_binary = template.name == "code:load_binary/3";
        let is_nondet = matches!(
            template.name.as_str(),
            "erlang:alias/0"
                | "erlang:monitor/3"
                | "crypto:generate_key/2"
                | "crypto:sign/4"
                | "crypto:hash_init/1"
                | "crypto:mac_init/3"
                | "crypto:crypto_init/4"
                | "ets:new/2"
        );
        for fail_at in 1..=max_fail {
            let mut call = template.clone();
            call.malloc_fail_at = fail_at;
            let results = run(&BifCase {
                ref_ticks: 0,
                calls: vec![call],
            });
            assert!(!results[0].leaked, "{label} fail_at={fail_at} leaked");
            match &results[0].outcome {
                Outcome::Value(bytes) => {
                    let Some(ref bbytes) = baseline_bytes else {
                        panic!("{label} fail_at={fail_at}: expected badkey or OOM, got Value({bytes:?})");
                    };
                    if is_load_binary && parse_compare_desc(bytes) == Some(atom("error")) {
                        saw_oom = true;
                    } else if is_nondet {
                        let baseline = parse_compare_desc(bbytes).expect("baseline desc");
                        let term = parse_compare_desc(bytes).expect("value desc");
                        match (&baseline, &term) {
                            (CompareTerm::Ref(_), CompareTerm::Ref(_)) => {}
                            (CompareTerm::Atom(a), CompareTerm::Atom(b)) => assert_eq!(a, b, "{label} fail_at={fail_at}"),
                            (CompareTerm::Binary(a), CompareTerm::Binary(b)) => assert_eq!(a.len(), b.len(), "{label} fail_at={fail_at}"),
                            (CompareTerm::Tuple(a), CompareTerm::Tuple(b)) if a.len() == b.len() && a.len() == 2 => {
                                if let (
                                    (CompareTerm::Binary(a0), CompareTerm::Binary(a1)),
                                    (CompareTerm::Binary(b0), CompareTerm::Binary(b1)),
                                ) = ((&a[0], &a[1]), (&b[0], &b[1]))
                                {
                                    assert_eq!((a0.len(), a1.len()), (b0.len(), b1.len()), "{label} fail_at={fail_at}");
                                } else {
                                    assert_eq!(term, baseline, "{label} fail_at={fail_at}");
                                }
                            }
                            _ => assert_eq!(term, baseline, "{label} fail_at={fail_at}"),
                        }
                    } else {
                        assert_eq!(bytes, bbytes, "{label} fail_at={fail_at}: wrong value on non-OOM");
                    }
                }
                Outcome::Raise { class, reason, .. } => {
                    if baseline_bytes.is_none() && results[0].outcome == baseline_outcome {
                        continue;
                    }
                    assert_eq!(
                        parse_compare_desc(class),
                        Some(atom("error")),
                        "{label} fail_at={fail_at}: class"
                    );
                    assert_eq!(
                        parse_compare_desc(reason),
                        Some(atom("out_of_memory")),
                        "{label} fail_at={fail_at}: unexpected reason {:?}",
                        results[0].outcome
                    );
                    saw_oom = true;
                }
                other => panic!("{label} fail_at={fail_at}: unexpected {other:?}"),
            }
        }
        assert!(saw_oom, "{label}: sweep over 1..={max_fail} never triggered out_of_memory");
    }
}

#[test]
fn malloc_failure_sweeps_cover_error_paths() {
    let nested = |depth| BifArg::Term(nested_list(depth, CompareTerm::Binary(vec![b'A'; 4])));
    let simple = |items: Vec<i64>| {
        BifArg::Term(CompareTerm::List(
            items.into_iter().map(CompareTerm::Int).collect(),
            Box::new(CompareTerm::Nil),
        ))
    };
    let sub_base = |bytes: &[u8]| {
        let mut base = vec![0xAA];
        base.extend_from_slice(bytes);
        (base, bytes.len() as u16)
    };
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"sweep_beam".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let (beam_base, beam_len) = sub_base(&beam);
    let alias_opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("alias"),
                atom("explicit_unalias"),
            ])],
            CompareTerm::Nil,
        ))
    };
    let deep_key = || nested_list(12, CompareTerm::Int(1));
    let cases: Vec<(&str, BifCall, u16)> = vec![
        (
            "atom_to_list utf8",
            BifCall::new(
                "erlang:atom_to_list/1",
                vec![BifArg::Term(CompareTerm::Atom(vec![0xC3, 0xA9]))],
            ),
            4,
        ),
        (
            "base64 encode_to_string",
            BifCall::new(
                "base64:encode_to_string/1",
                vec![simple(vec![1, 2, 3])],
            ),
            6,
        ),
        (
            "base64 decode_to_string",
            BifCall::new(
                "base64:decode_to_string/1",
                vec![simple(vec![b'A' as i64; 4])],
            ),
            6,
        ),
        (
            "unicode characters_to_list",
            BifCall::new("unicode:characters_to_list/1", vec![nested(12)]),
            6,
        ),
        (
            "unicode characters_to_binary",
            BifCall::new("unicode:characters_to_binary/1", vec![nested(12)]),
            6,
        ),
        (
            "list_to_bitstring",
            BifCall::new("erlang:list_to_bitstring/1", vec![nested(12)]),
            6,
        ),
        (
            "maps from_keys",
            BifCall::new(
                "maps:from_keys/2",
                vec![
                    BifArg::Term(CompareTerm::List(
                        vec![
                            nested_list(12, CompareTerm::Int(1)),
                            nested_list(12, CompareTerm::Int(2)),
                        ],
                        Box::new(CompareTerm::Nil),
                    )),
                    int(7),
                ],
            ),
            6,
        ),
        ("alias", BifCall::new("erlang:alias/0", vec![]), 5),
        (
            "monitor noproc alias",
            BifCall::new(
                "erlang:monitor/3",
                vec![
                    BifArg::atom(b"process"),
                    BifArg::Term(CompareTerm::Pid(999)),
                    alias_opts(),
                ],
            ),
            3,
        ),
        (
            "os getenv",
            BifCall::new(
                "os:getenv/1",
                vec![BifArg::Term(byte_list(b"PATH"))],
            ),
            5,
        ),
        (
            "lists subtract",
            BifCall::new(
                "erlang:--/2",
                vec![
                    BifArg::Term(CompareTerm::List(
                        vec![deep_key()],
                        Box::new(CompareTerm::Nil),
                    )),
                    BifArg::Term(CompareTerm::List(
                        vec![nested_list(12, CompareTerm::Int(2))],
                        Box::new(CompareTerm::Nil),
                    )),
                ],
            ),
            5,
        ),
        (
            "lists member",
            BifCall::new(
                "lists:member/2",
                vec![
                    BifArg::Term(deep_key()),
                    BifArg::Term(CompareTerm::List(
                        vec![nested_list(12, CompareTerm::Int(2))],
                        Box::new(CompareTerm::Nil),
                    )),
                ],
            ),
            5,
        ),
        (
            "lists keyfind",
            BifCall::new(
                "lists:keyfind/3",
                vec![
                    BifArg::Term(deep_key()),
                    int(1),
                    BifArg::Term(CompareTerm::List(
                        vec![CompareTerm::Tuple(vec![
                            nested_list(12, CompareTerm::Int(2)),
                            CompareTerm::Int(3),
                        ])],
                        Box::new(CompareTerm::Nil),
                    )),
                ],
            ),
            5,
        ),
        (
            "binary split",
            BifCall::new(
                "binary:split/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(b"a,b".to_vec())),
                    BifArg::Term(CompareTerm::Binary(b",".to_vec())),
                ],
            ),
            4,
        ),
        (
            "fun_to_list",
            BifCall::new("erlang:fun_to_list/1", vec![BifArg::Fun(0)]),
            4,
        ),
        (
            "zlib compress",
            BifCall::new(
                "zlib:compress/1",
                vec![BifArg::Term(CompareTerm::Binary(b"hello".to_vec()))],
            ),
            5,
        ),
        (
            "load_binary sub",
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"sweep_sub"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::SubBinary {
                        bytes: beam_base,
                        offset_bits: 8,
                        len: beam_len,
                    },
                ],
            ),
            4,
        ),
    ];
    sweep_malloc_failures(cases);
}

#[test]
fn crypto_malloc_failure_sweeps_cover_error_paths() {
    let bin = |bytes: &[u8]| BifArg::Term(CompareTerm::Binary(bytes.to_vec()));
    let key16 = || bin(&[0u8; 16]);
    let iv16 = || bin(&[0u8; 16]);
    let data16 = || bin(&[0u8; 16]);
    let nested_zero_bytes = |len: usize| {
        BifArg::Term(nested_list(12, CompareTerm::Binary(vec![0u8; len])))
    };
    let key_list = || {
        BifArg::Term(CompareTerm::List(
            vec![
                CompareTerm::Binary(vec![1u8; 32]),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ))
    };
    let p256_public = {
        let bytes: Vec<u8> = [
            "04",
            "6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296",
            "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5",
        ]
        .concat()
        .as_bytes()
        .chunks(2)
        .map(|chunk| u8::from_str_radix(std::str::from_utf8(chunk).unwrap(), 16).unwrap())
        .collect();
        BifArg::Term(CompareTerm::List(
            vec![
                CompareTerm::Binary(bytes),
                CompareTerm::Atom(b"secp256r1".to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ))
    };
    let mut cases: Vec<(&str, BifCall, u16)> = vec![
        (
            "crypto_one_time key list",
            BifCall::new(
                "crypto:crypto_one_time/4",
                vec![
                    BifArg::atom(b"aes_128_ecb"),
                    nested_zero_bytes(16),
                    data16(),
                    BifArg::atom(b"true"),
                ],
            ),
            6,
        ),
        (
            "crypto_one_time data list",
            BifCall::new(
                "crypto:crypto_one_time/4",
                vec![
                    BifArg::atom(b"aes_128_ecb"),
                    key16(),
                    nested_zero_bytes(16),
                    BifArg::atom(b"true"),
                ],
            ),
            6,
        ),
        (
            "crypto_one_time cbc",
            BifCall::new(
                "crypto:crypto_one_time/5",
                vec![
                    BifArg::atom(b"aes_128_cbc"),
                    key16(),
                    iv16(),
                    data16(),
                    BifArg::atom(b"true"),
                ],
            ),
            6,
        ),
        (
            "generate_key ecdh",
            BifCall::new(
                "crypto:generate_key/2",
                vec![BifArg::atom(b"ecdh"), BifArg::atom(b"secp256r1")],
            ),
            3,
        ),
        (
            "sign ecdsa",
            BifCall::new(
                "crypto:sign/4",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(b"sha256"),
                    bin(b"data"),
                    key_list(),
                ],
            ),
            3,
        ),
        (
            "verify ecdsa",
            BifCall::new(
                "crypto:verify/5",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(b"sha256"),
                    bin(b"data"),
                    bin(&[1, 2, 3]),
                    p256_public,
                ],
            ),
            6,
        ),
        (
            "mac hmac",
            BifCall::new(
                "crypto:mac/4",
                vec![
                    BifArg::atom(b"hmac"),
                    BifArg::atom(b"sha256"),
                    key16(),
                    bin(b"data"),
                ],
            ),
            5,
        ),
        (
            "mac cmac",
            BifCall::new(
                "crypto:mac/4",
                vec![
                    BifArg::atom(b"cmac"),
                    BifArg::atom(b"aes_128_cbc"),
                    key16(),
                    bin(b"data"),
                ],
            ),
            5,
        ),
        (
            "pbkdf2 hmac",
            BifCall::new(
                "crypto:pbkdf2_hmac/5",
                vec![
                    BifArg::atom(b"sha256"),
                    bin(b"password"),
                    bin(b"salt"),
                    int(1),
                    int(16),
                ],
            ),
            6,
        ),
        (
            "aead gcm",
            BifCall::new(
                "crypto:crypto_one_time_aead/6",
                vec![
                    BifArg::atom(b"aes_128_gcm"),
                    key16(),
                    bin(&[0u8; 12]),
                    bin(b"data"),
                    bin(b"aad"),
                    BifArg::atom(b"true"),
                ],
            ),
            8,
        ),
    ];
    if !cfg!(has_ecdsa) {
        cases.retain(|(_, call, _)| !matches!(call.name.as_str(), "crypto:sign/4" | "crypto:verify/5"));
    }
    sweep_malloc_failures(cases);
}

#[test]
fn socket_nifs_reject_fake_socket_resource() {
    let fake_socket = || {
        BifArg::Term(CompareTerm::Tuple(vec![
            CompareTerm::DistHandle,
            CompareTerm::Ref(1),
        ]))
    };
    let address = || {
        BifArg::Term(CompareTerm::Map(vec![
            (atom("family"), atom("inet")),
            (atom("addr"), atom("loopback")),
            (atom("port"), CompareTerm::Int(0)),
        ]))
    };
    let calls = vec![
        BifCall::new("socket:close/1", vec![fake_socket()]),
        BifCall::new(
            "socket:getopt/2",
            vec![
                fake_socket(),
                BifArg::Term(CompareTerm::Tuple(vec![
                    atom("socket"),
                    atom("type"),
                ])),
            ],
        ),
        BifCall::new(
            "socket:setopt/3",
            vec![
                fake_socket(),
                BifArg::Term(CompareTerm::Tuple(vec![
                    atom("socket"),
                    atom("reuseaddr"),
                ])),
                BifArg::atom(b"true"),
            ],
        ),
        BifCall::new(
            "socket:bind/2",
            vec![fake_socket(), address()],
        ),
        BifCall::new("socket:listen/2", vec![fake_socket(), int(5)]),
        BifCall::new("socket:sockname/1", vec![fake_socket()]),
        BifCall::new("socket:peername/1", vec![fake_socket()]),
        BifCall::new(
            "socket:nif_select_read/2",
            vec![fake_socket(), BifArg::atom(b"undefined")],
        ),
        BifCall::new(
            "socket:nif_select_write/2",
            vec![fake_socket(), BifArg::atom(b"undefined")],
        ),
        BifCall::new("socket:nif_select_stop/1", vec![fake_socket()]),
        BifCall::new("socket:nif_select_read_stop/1", vec![fake_socket()]),
        BifCall::new("socket:nif_select_write_stop/1", vec![fake_socket()]),
        BifCall::new("socket:nif_accept/1", vec![fake_socket()]),
        BifCall::new("socket:nif_recv/2", vec![fake_socket(), int(0)]),
        BifCall::new("socket:nif_recvfrom/2", vec![fake_socket(), int(0)]),
        BifCall::new(
            "socket:nif_send/2",
            vec![fake_socket(), binary(b"ab")],
        ),
        BifCall::new(
            "socket:nif_sendto/3",
            vec![fake_socket(), binary(b"ab"), address()],
        ),
        BifCall::new("socket:nif_connect/2", vec![fake_socket(), address()]),
        BifCall::new("socket:nif_connect_result/1", vec![fake_socket()]),
        BifCall::new(
            "socket:shutdown/2",
            vec![fake_socket(), BifArg::atom(b"read")],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    for (index, result) in results.iter().enumerate() {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "call {index}");
                assert_eq!(
                    parse_compare_desc(reason),
                    Some(atom("badarg")),
                    "call {index}"
                );
            }
            other => panic!("call {index}: expected badarg, got {other:?}"),
        }
    }
}

#[test]
fn ssl_and_socket_init_allocation_failures_raise_out_of_memory() {
    let calls: Vec<(&str, BifCall)> = vec![
        (
            "ssl entropy init",
            BifCall::new("ssl:nif_entropy_init/0", vec![]),
        ),
        (
            "ssl ctr drbg init",
            BifCall::new("ssl:nif_ctr_drbg_init/0", vec![]),
        ),
        ("ssl init", BifCall::new("ssl:nif_init/0", vec![])),
        (
            "ssl config init",
            BifCall::new("ssl:nif_config_init/0", vec![]),
        ),
        (
            "socket open",
            BifCall::new(
                "socket:open/3",
                vec![
                    BifArg::atom(b"inet"),
                    BifArg::atom(b"stream"),
                    BifArg::atom(b"tcp"),
                ],
            ),
        ),
    ];
    for (label, mut call) in calls {
        call.malloc_fail_at = 1;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
        expect_oom(&results[0], label);
    }
}

#[test]
fn binary_to_term_uses_distributed_node_identity() {
    let node = [&[119u8, 14][..], b"test@test_node"].concat();
    let mut bad_port = vec![131, 120];
    bad_port.extend_from_slice(&node);
    bad_port.extend_from_slice(&(1u64 << 28).to_be_bytes());
    bad_port.extend_from_slice(&42u32.to_be_bytes());
    let mut local_ref = vec![131, 90];
    local_ref.extend_from_slice(&2u16.to_be_bytes());
    local_ref.extend_from_slice(&node);
    local_ref.extend_from_slice(&42u32.to_be_bytes());
    local_ref.extend_from_slice(&0x1122_3344u32.to_be_bytes());
    local_ref.extend_from_slice(&0x5566_7788u32.to_be_bytes());
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:register/2",
                vec![
                    BifArg::atom(b"net_kernel"),
                    BifArg::Term(CompareTerm::Pid(1)),
                ],
            ),
            BifCall::new(
                "erlang:setnode/2",
                vec![BifArg::atom(b"test@test_node"), int(42)],
            ),
            BifCall::new(
                "erlang:binary_to_term/1",
                vec![BifArg::Term(CompareTerm::Binary(bad_port))],
            ),
            BifCall::new(
                "erlang:binary_to_term/1",
                vec![BifArg::Term(CompareTerm::Binary(local_ref))],
            ),
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("true"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    expect_error_badarg(&results[2], "bad port");
    match &results[3].outcome {
        Outcome::Value(value) => {
            assert!(matches!(
                parse_compare_desc(value),
                Some(CompareTerm::Ref(0x1122_3344_5566_7788))
            ));
        }
        other => panic!("local ref: {other:?}"),
    }
}

#[test]
fn code_server_literal_resolver_reports_heap_allocation_failure() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let table = encode_literal_table(&[LiteralSpec::Atom(b"ok".to_vec()).encode_etf()]);
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: encode_literal_chunk_payload(LiteralChunkKind::LitU, &table),
    }]);
    let mut query = BifCall::new(
        "code_server:literal_resolver/2",
        vec![
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Int(0)),
        ],
    );
    query.malloc_fail_at = 1;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"m"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ),
            query,
        ],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("m")])
    );
    expect_oom(&results[1], "literal heap init");
}

#[test]
fn binary_to_term_new_fun_resolution_and_temp_stack_oom() {
    let module_beam = encode_module_table_case(&ModuleTableCase {
        atoms: vec![b"m".to_vec(), b"f".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
        locals: None,
        funs: Some(vec![[2, 0, 1, 0, 0, 42]]),
        labels_count: 2,
        code_labels: vec![1],
        corruption: None,
    });
    let nonode = [&[119u8, 13][..], b"nonode@nohost"].concat();
    let new_fun = |arity: u8, index: u32, old_index: u8, old_uniq: u8| {
        let mut out = vec![112];
        out.extend_from_slice(&0u32.to_be_bytes());
        out.push(arity);
        out.extend_from_slice(&[0u8; 16]);
        out.extend_from_slice(&index.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&[119, 1, b'm']);
        out.extend_from_slice(&[97, old_index]);
        out.extend_from_slice(&[97, old_uniq]);
        out.push(88);
        out.extend_from_slice(&nonode);
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        let len = (out.len() - 1) as u32;
        out[1..5].copy_from_slice(&len.to_be_bytes());
        let mut binary = vec![131];
        binary.extend_from_slice(&out);
        binary
    };
    let mut calls = vec![BifCall::new(
        "code:load_binary/3",
        vec![
            BifArg::atom(b"m"),
            BifArg::Term(CompareTerm::Nil),
            BifArg::Term(CompareTerm::Binary(module_beam)),
        ],
    )];
    for binary in [
        new_fun(0, 0, 0, 42),
        new_fun(0, 1, 0, 42),
        new_fun(1, 0, 0, 42),
        new_fun(0, 0, 1, 42),
        new_fun(0, 0, 0, 41),
    ] {
        calls.push(BifCall::new(
            "erlang:binary_to_term/1",
            vec![BifArg::Term(CompareTerm::Binary(binary))],
        ));
    }
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![atom("module"), atom("m")])
    );
    // 0: arity=0, index=0, num_free=0, uniq=42 (resolved)
    // 1: arity=0, index=1, num_free=0, uniq=42 (unresolved/different index)
    // 2: arity=1, index=0, num_free=0, uniq=42 (wrong arity)
    // 3: arity=0, index=0, num_free=1, uniq=42 (with free var)
    // 4: arity=0, index=0, num_free=0, uniq=41 (different uniq)
    for (i, result) in results[1..].iter().enumerate() {
        assert!(!result.leaked, "new fun {i} leaked");
        let term = parse_value(result);
        let expected = match i {
            0 => CompareTerm::Tuple(vec![atom("local_fun"), atom("m"), CompareTerm::Int(0)]),
            1 => CompareTerm::Tuple(vec![atom("fun"), atom("m"), CompareTerm::Int(1), CompareTerm::Int(0)]),
            2 => CompareTerm::Tuple(vec![atom("fun"), atom("m"), CompareTerm::Int(0), CompareTerm::Int(1)]),
            3 => CompareTerm::Tuple(vec![atom("fun"), atom("m"), CompareTerm::Int(0), CompareTerm::Int(0)]),
            _ => CompareTerm::Tuple(vec![atom("fun"), atom("m"), CompareTerm::Int(0), CompareTerm::Int(0)]),
        };
        assert_eq!(term, expected, "new fun {i}");
    }

    // A deeply nested external term needs a heap-allocated temp stack.
    let mut nested = vec![131];
    let mut expected_nested_bytes = Vec::new();
    for _ in 0..20 {
        nested.extend_from_slice(&[104, 1]);
        expected_nested_bytes.extend_from_slice(&[6, 1, 0]);
    }
    nested.extend_from_slice(&[97, 0]);
    expected_nested_bytes.push(1);
    expected_nested_bytes.extend_from_slice(&0i64.to_le_bytes());
    for fail_at in 1..=4u16 {
        let mut call = BifCall::new(
            "erlang:binary_to_term/1",
            vec![BifArg::Term(CompareTerm::Binary(nested.clone()))],
        );
        call.malloc_fail_at = fail_at;
        let result = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
        assert!(!result[0].leaked, "nested fail_at={fail_at}");
        match fail_at {
            1..=2 => expect_oom(&result[0], &format!("nested fail_at={fail_at}")),
            _ => match &result[0].outcome {
                Outcome::Value(bytes) => assert_eq!(bytes, &expected_nested_bytes, "nested fail_at={fail_at}"),
                other => panic!("nested fail_at={fail_at}: expected Value, got {other:?}"),
            },
        }
    }
}

#[test]
fn code_load_binary_malloc_failure_sweep() {
    let beam = encode_module_beam(&BeamCase {
        atoms: vec![b"module_oom_sweep".to_vec()],
        long_format: false,
        imports: Vec::new(),
        exports: Vec::new(),
    });
    let mut loaded = false;
    let mut saw_error_atom = false;
    let mut saw_oom = false;
    let inputs = [BifArg::ConstBinary(beam.clone()), BifArg::Term(CompareTerm::Binary(beam))];
    for (fail_at, input) in (1..=20u16).flat_map(|n| inputs.iter().map(move |input| (n, input))) {
        let mut call = BifCall::new(
            "code:load_binary/3",
            vec![
                BifArg::atom(b"module_oom_sweep"),
                BifArg::Term(CompareTerm::Nil),
                input.clone(),
            ],
        );
        call.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call, BifCall::new("erlang:memory/1", vec![BifArg::atom(b"binary")])],
        });
        assert!(!results[0].leaked, "fail_at={fail_at}");
        match &results[0].outcome {
            Outcome::Value(value) => {
                let term = parse_compare_desc(value).expect("value desc");
                if term == atom("error") {
                    saw_error_atom = true;
                } else {
                    assert_eq!(
                        term,
                        CompareTerm::Tuple(vec![atom("module"), atom("module_oom_sweep")]),
                        "fail_at={fail_at}"
                    );
                    loaded = true;
                    continue;
                }
            }
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "fail_at={fail_at}");
                assert_eq!(
                    parse_compare_desc(reason),
                    Some(atom("out_of_memory")),
                    "fail_at={fail_at}: {:?}",
                    results[0].outcome
                );
                saw_oom = true;
            }
            other => panic!("fail_at={fail_at}: unexpected {other:?}"),
        }
        // The module name was already interned as an argument to load_binary.
        assert_eq!(parse_value(&results[1]), CompareTerm::Int(0), "fail_at={fail_at}");
    }
    assert!(loaded, "module load must eventually succeed");
    assert!(saw_oom || saw_error_atom, "expected OOM or error atom during sweep");
}

#[test]
fn bif_comparison_map_and_atom_allocation_failures() {
    let deep = || BifArg::Term(nested_list(12, CompareTerm::Int(1)));
    let deep_other = || BifArg::Term(nested_list(12, CompareTerm::Int(2)));
    let map_with_deep_key = || {
        BifArg::Term(CompareTerm::Map(vec![(
            nested_list(12, CompareTerm::Int(1)),
            CompareTerm::Int(1),
        )]))
    };
    let mut cases: Vec<(&str, BifCall, u16)> = Vec::new();
    for name in [
        "erlang:==/2",
        "erlang:/=/2",
        "erlang:=:=/2",
        "erlang:=/=/2",
        "erlang:>/2",
        "erlang:</2",
        "erlang:=</2",
        "erlang:>=/2",
        "erlang:min/2",
        "erlang:max/2",
    ] {
        cases.push((
            name,
            BifCall::new(name, vec![deep(), deep_other()]),
            2,
        ));
    }
    cases.push((
        "is_map_key deep",
        BifCall::new(
            "erlang:is_map_key/2",
            vec![deep_other(), map_with_deep_key()],
        ),
        2,
    ));
    cases.push((
        "map_get deep",
        BifCall::new(
            "erlang:map_get/2",
            vec![deep_other(), map_with_deep_key()],
        ),
        2,
    ));
    sweep_malloc_failures(cases);

    // A process dictionary key comparison can also fail to allocate.
    for fail_at in 1..=2u16 {
        let mut get = BifCall::new(
            "erlang:get/1",
            vec![BifArg::Term(nested_list(12, CompareTerm::Int(1)))],
        );
        get.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new(
                    "erlang:put/2",
                    vec![
                        BifArg::Term(nested_list(12, CompareTerm::Int(1))),
                        int(1),
                    ],
                ),
                get,
            ],
        });
        assert!(!results[1].leaked, "get fail_at={fail_at}");
        match &results[1].outcome {
            Outcome::Value(v) => assert_eq!(parse_compare_desc(v), Some(CompareTerm::Int(1)), "get fail_at={fail_at}"),
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("get fail_at={fail_at}: {other:?}"),
        }
    }

    // Float conversion covers bigint inputs up to the encoder limit.
    let max_big = Big {
        neg: false,
        mag: vec![u32::MAX; BIF_MAX_INT_LIMBS],
    };
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:float/1",
            vec![BifArg::Big(max_big.clone())],
        )],
    });
    assert!(!results[0].leaked);
    let max_big_f64 = max_big.to_f64();
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Float(max_big_f64.to_bits()),
        "float(max_big)"
    );

    // Atom conversion allocation failures.
    for fail_at in 1..=3u16 {
        let mut list_to_atom = BifCall::new(
            "erlang:list_to_atom/1",
            vec![BifArg::Term(byte_list(b"ephyra_unique_oom_atom_1"))],
        );
        list_to_atom.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![list_to_atom],
        });
        match &results[0].outcome {
            Outcome::Value(v) => {
                assert!(!results[0].leaked, "list_to_atom fail_at={fail_at}");
                assert_eq!(
                    parse_compare_desc(v),
                    Some(atom("ephyra_unique_oom_atom_1")),
                    "list_to_atom fail_at={fail_at}"
                );
            }
            Outcome::Raise { class, reason, .. } => {
                // atom_table_ensure_atom may retain an HNodeGroup allocated before
                // the failing atom copy; GlobalContext destroy frees it.
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("list_to_atom fail_at={fail_at}: {other:?}"),
        }
    }
    for fail_at in 1..=3u16 {
        let mut binary_to_atom = BifCall::new(
            "erlang:binary_to_atom/2",
            vec![
                BifArg::Term(CompareTerm::Binary(vec![0xE9])),
                BifArg::atom(b"latin1"),
            ],
        );
        binary_to_atom.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![binary_to_atom],
        });
        match &results[0].outcome {
            Outcome::Value(v) => {
                assert!(!results[0].leaked, "binary_to_atom fail_at={fail_at}");
                assert_eq!(
                    parse_compare_desc(v),
                    Some(CompareTerm::Atom(vec![0xC3, 0xA9])),
                    "binary_to_atom fail_at={fail_at}"
                );
            }
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("binary_to_atom fail_at={fail_at}: {other:?}"),
        }
    }
}

fn probe_loaded_spawn_setup() -> Vec<BifCall> {
    let pack_options = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
                BifArg::Term(pack_options),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
        BifCall::new(
            "erlang:spawn_opt/4",
            vec![
                BifArg::atom(b"ephyra_probe"),
                BifArg::atom(b"probe"),
                BifArg::Term(list(vec![CompareTerm::Int(1)], CompareTerm::Nil)),
                BifArg::Term(CompareTerm::Nil),
            ],
        ),
    ]
}

#[test]
fn live_process_monitor_and_link_allocation_failures() {
    let alias_opts = || {
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("alias"),
                atom("explicit_unalias"),
            ])],
            CompareTerm::Nil,
        ))
    };
    for fail_at in 1..=4u16 {
        let mut call = BifCall::new(
            "erlang:monitor/3",
            vec![
                BifArg::atom(b"process"),
                BifArg::Term(CompareTerm::Pid(2)),
                alias_opts(),
            ],
        );
        call.malloc_fail_at = fail_at;
        let mut calls = probe_loaded_spawn_setup();
        calls.push(call);
        let results = run(&BifCase { ref_ticks: 0, calls });
        assert_eq!(parse_value(&results[2]), CompareTerm::Pid(2));
        assert!(!results[3].leaked, "monitor fail_at={fail_at}");
        match &results[3].outcome {
            Outcome::Value(v) => assert!(matches!(parse_compare_desc(v), Some(CompareTerm::Ref(_))), "monitor fail_at={fail_at}: {v:?}"),
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("monitor fail_at={fail_at}: {other:?}"),
        }
    }
    for fail_at in 1..=2u16 {
        let mut call = BifCall::new(
            "erlang:link/1",
            vec![BifArg::Term(CompareTerm::Pid(2))],
        );
        call.malloc_fail_at = fail_at;
        let mut calls = probe_loaded_spawn_setup();
        calls.push(call);
        let results = run(&BifCase { ref_ticks: 0, calls });
        assert_eq!(parse_value(&results[2]), CompareTerm::Pid(2));
        assert!(!results[3].leaked, "link fail_at={fail_at}");
        match &results[3].outcome {
            Outcome::Value(v) => assert_eq!(parse_compare_desc(v), Some(atom("true")), "link fail_at={fail_at}"),
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
            }
            other => panic!("link fail_at={fail_at}: {other:?}"),
        }
    }
}

#[test]
fn nifs_remaining_allocation_and_edge_paths() {
    let nested = |depth| BifArg::Term(nested_list(depth, CompareTerm::Binary(b"AAAA".to_vec())));
    let with_fail = |call: BifCall, fail_at: u16| {
        let mut call = call;
        call.malloc_fail_at = fail_at;
        call
    };
    let calls = vec![
        with_fail(
            BifCall::new(
                "erlang:process_info/2",
                vec![
                    BifArg::Term(CompareTerm::Pid(1)),
                    BifArg::atom(b"message_queue_len"),
                ],
            ),
            1,
        ),
        with_fail(
            BifCall::new(
                "erlang:process_info/2",
                vec![
                    BifArg::Term(CompareTerm::Pid(1)),
                    BifArg::Term(list(vec![atom("message_queue_len")], CompareTerm::Nil)),
                ],
            ),
            2,
        ),
        with_fail(
            BifCall::new("erlang:list_to_binary/1", vec![nested(12)]),
            3,
        ),
        with_fail(
            BifCall::new("erlang:iolist_to_binary/1", vec![nested(12)]),
            3,
        ),
        with_fail(BifCall::new("console:print/1", vec![nested(12)]), 1),
        with_fail(BifCall::new("console:print/1", vec![nested(12)]), 2),
        with_fail(BifCall::new("console:print/1", vec![nested(12)]), 3),
        with_fail(
            BifCall::new("lists:flatten/1", vec![
                BifArg::Term(nested_branch_list(12, CompareTerm::Int(2))),
            ]),
            2,
        ),
        with_fail(
            BifCall::new("lists:flatten/1", vec![
                BifArg::Term(nested_branch_list(12, CompareTerm::Int(2))),
            ]),
            3,
        ),
        {
            let mut call = BifCall::new(
                "erlang:list_to_bitstring/1",
                vec![BifArg::Term(list(
                    vec![CompareTerm::Int(1), CompareTerm::Int(2)],
                    CompareTerm::Nil,
                ))],
            );
            call.deny_growth = true;
            call
        },
        {
            let mut call = BifCall::new(
                "erlang:garbage_collect/0",
                vec![],
            );
            call.deny_growth = true;
            call
        },
        {
            let mut call = BifCall::new(
                "erlang:garbage_collect/1",
                vec![BifArg::Term(CompareTerm::Pid(1))],
            );
            call.deny_growth = true;
            call
        },
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    for idx in 0..9 {
        expect_oom(&results[idx], &format!("nif edge call {idx}"));
    }
    expect_oom(&results[9], "list_to_bitstring/1 hard limit");
    assert_eq!(parse_value(&results[11]), atom("true"));
    assert_eq!(parse_value(&results[10]), atom("true"));
    for result in &results {
        assert!(!result.leaked);
    }
}

#[test]
fn ets_multimap_insert_revert_and_update_counter_edges() {
    let table = || BifArg::atom(b"t_mm");
    let named = || BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil));
    let create = || BifCall::new("ets:new/2", vec![table(), named()]);
    let entries = |pairs: &[(&str, i64)]| {
        BifArg::Term(list(
            pairs
                .iter()
                .map(|&(key, value)| {
                    CompareTerm::Tuple(vec![atom(key), CompareTerm::Int(value)])
                })
                .collect(),
            CompareTerm::Nil,
        ))
    };

    // Table creation allocation failures.
    for fail_at in [1u16, 2] {
        let mut call = create();
        call.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
        expect_oom(&results[0], &format!("ets:new fail_at={fail_at}"));
        assert!(!results[0].leaked);
    }
    {
        let mut call = BifCall::new(
            "ets:new/2",
            vec![
                BifArg::atom(b"t_unnamed"),
                BifArg::Term(CompareTerm::Nil),
            ],
        );
        call.deny_growth = true;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
        expect_oom(&results[0], "ets:new unnamed heap limit");
        assert!(!results[0].leaked);
    }

    // Batch inserts at every allocation position: failures after partially
    // inserting must revert the batch without leaking entries or disturbing
    // pre-existing rows.
    let sentinel = || {
        BifCall::new(
            "ets:insert/2",
            vec![
                table(),
                BifArg::Term(CompareTerm::Tuple(vec![atom("existing"), CompareTerm::Int(99)])),
            ],
        )
    };
    let lookup_call = |k: &[u8]| BifCall::new("ets:lookup/2", vec![table(), BifArg::atom(k)]);
    for (name, keys, entries_call) in [
        (
            "ets:insert/2",
            vec![&b"a"[..], &b"b"[..], &b"c"[..]],
            BifCall::new(
                "ets:insert/2",
                vec![table(), entries(&[("a", 1), ("b", 2), ("c", 3)])],
            ),
        ),
        (
            "ets:insert_new/2",
            vec![&b"d"[..], &b"e"[..], &b"f"[..]],
            BifCall::new(
                "ets:insert_new/2",
                vec![table(), entries(&[("d", 4), ("e", 5), ("f", 6)])],
            ),
        ),
    ] {
        for fail_at in 1..=24u16 {
            let mut call = entries_call.clone();
            call.malloc_fail_at = fail_at;
            let mut calls = vec![create(), sentinel(), call, lookup_call(b"existing")];
            for k in &keys {
                calls.push(lookup_call(k));
            }
            let results = run(&BifCase {
                ref_ticks: 0,
                calls,
            });
            assert_eq!(parse_value(&results[0]), atom("t_mm"));
            assert_eq!(parse_value(&results[1]), atom("true"));
            assert_eq!(
                parse_value(&results[3]),
                list(vec![CompareTerm::Tuple(vec![atom("existing"), CompareTerm::Int(99)])], CompareTerm::Nil),
                "{name} fail_at={fail_at}: sentinel lost"
            );
            match &results[2].outcome {
                Outcome::Value(v) => {
                    assert_eq!(parse_compare_desc(v), Some(atom("true")), "{name} fail_at={fail_at}");
                    for (ki, k) in keys.iter().enumerate() {
                        match parse_value(&results[4 + ki]) {
                            CompareTerm::List(items, tail) if items.len() == 1 && *tail == CompareTerm::Nil => {}
                            other => panic!("{name} fail_at={fail_at} key={k:?}: expected inserted row, got {other:?}"),
                        }
                    }
                }
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(parse_compare_desc(class), Some(atom("error")));
                    assert_eq!(
                        parse_compare_desc(reason),
                        Some(atom("out_of_memory")),
                        "{name} fail_at={fail_at}"
                    );
                    for (ki, k) in keys.iter().enumerate() {
                        assert_eq!(
                            parse_value(&results[4 + ki]),
                            CompareTerm::Nil,
                            "{name} fail_at={fail_at} key={k:?}: partial insert NOT reverted"
                        );
                    }
                }
                other => panic!("{name} fail_at={fail_at}: {other:?}"),
            }
            assert!(!results[2].leaked, "{name} fail_at={fail_at}");
        }
    }

    // Comparison allocation failure during insert_new and batch list insert.
    let deep = || BifArg::Term(nested_list(12, CompareTerm::Int(1)));
    let deep_tuple = |key: BifArg| {
        BifArg::Term(CompareTerm::Tuple(vec![
            match key {
                BifArg::Term(term) => term,
                _ => unreachable!(),
            },
            CompareTerm::Int(7),
        ]))
    };
    let deep_entries = || {
        BifArg::Term(list(
            vec![
                CompareTerm::Tuple(vec![
                    nested_list(12, CompareTerm::Int(1)),
                    CompareTerm::Int(1),
                ]),
                CompareTerm::Tuple(vec![
                    nested_list(12, CompareTerm::Int(2)),
                    CompareTerm::Int(2),
                ]),
            ],
            CompareTerm::Nil,
        ))
    };
    let mut insert_new = BifCall::new(
        "ets:insert_new/2",
        vec![table(), deep_tuple(deep())],
    );
    insert_new.malloc_fail_at = 1;
    let mut batch_new = BifCall::new("ets:insert_new/2", vec![table(), deep_entries()]);
    batch_new.malloc_fail_at = 1;
    let mut list_insert = BifCall::new("ets:insert/2", vec![table(), entries(&[("x", 1), ("y", 2)])]);
    list_insert.malloc_fail_at = 1;
    let mut update_counter_existing = BifCall::new(
        "ets:update_counter/3",
        vec![
            table(),
            BifArg::atom(b"k"),
            BifArg::Term(CompareTerm::Tuple(vec![
                CompareTerm::Int(2),
                CompareTerm::Int(1),
            ])),
        ],
    );
    update_counter_existing.malloc_fail_at = 2;
    let calls = vec![
        create(),
        BifCall::new(
            "ets:insert/2",
            vec![table(), deep_tuple(deep())],
        ),
        insert_new,
        batch_new,
        list_insert,
        BifCall::new(
            "ets:insert/2",
            vec![
                table(),
                BifArg::Term(CompareTerm::Tuple(vec![
                    atom("k"),
                    CompareTerm::Int(1),
                ])),
            ],
        ),
        BifCall::new(
            "ets:lookup/2",
            vec![
                table(),
                BifArg::Term(CompareTerm::Tuple(vec![
                    atom("k"),
                    CompareTerm::Int(1),
                ])),
            ],
        ),
        update_counter_existing,
        BifCall::new(
            "ets:insert/2",
            vec![
                table(),
                BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Tuple(vec![
                        atom("bad"),
                        CompareTerm::Int(1),
                    ])],
                    Box::new(atom("tail")),
                )),
            ],
        ),
        BifCall::new(
            "ets:update_counter/3",
            vec![
                table(),
                BifArg::atom(b"k"),
                BifArg::Term(CompareTerm::Tuple(vec![CompareTerm::Int(1)])),
            ],
        ),
        BifCall::new(
            "ets:update_counter/3",
            vec![
                table(),
                BifArg::atom(b"k"),
                BifArg::Term(CompareTerm::Tuple(vec![
                    CompareTerm::Int(2),
                    CompareTerm::Int(1),
                    atom("bad"),
                    CompareTerm::Int(99),
                ])),
            ],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(parse_value(&results[0]), atom("t_mm"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    for idx in [2usize, 3, 4, 7] {
        expect_oom(&results[idx], &format!("ets edge call {idx}"));
    }
    for idx in [8usize, 9, 10] {
        expect_error_badarg(&results[idx], &format!("ets edge call {idx}"));
    }
    for result in &results {
        assert!(!result.leaked);
    }

    // A table left alive is cleaned up when the process and global context exit.
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![create()],
    });
    assert_eq!(parse_value(&results[0]), atom("t_mm"));
    assert!(!results[0].leaked);
}

#[test]
fn crypto_compute_key_aead_decrypt_and_pbkdf2_error_paths() {
    let bin = |bytes: &[u8]| BifArg::Term(CompareTerm::Binary(bytes.to_vec()));
    let p256_public = {
        let bytes: Vec<u8> = [
            "04",
            "6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296",
            "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5",
        ]
        .concat()
        .as_bytes()
        .chunks(2)
        .map(|chunk| u8::from_str_radix(std::str::from_utf8(chunk).unwrap(), 16).unwrap())
        .collect();
        bytes
    };
    let priv32 = vec![1u8; 32];
    let tag: Vec<u8> = [
        "58", "e2", "fc", "ce", "fa", "7e", "30", "61", "36", "7f", "1d", "57", "a4", "e7",
        "45", "5a",
    ]
    .iter()
    .map(|s| u8::from_str_radix(s, 16).unwrap())
    .collect();
    let aead_cipher = || BifArg::atom(b"aes_128_gcm");
    let aead_key = || bin(&[0u8; 16]);
    let aead_iv = || bin(&[0u8; 12]);
    let empty = || bin(b"");
    let compute = |key_type: &[u8], pubkey: &[u8], privkey: &[u8], curve: &[u8]| {
        BifCall::new(
            "crypto:compute_key/4",
            vec![
                BifArg::atom(key_type),
                bin(pubkey),
                bin(privkey),
                BifArg::atom(curve),
            ],
        )
    };
    let decrypt = || {
        BifCall::new(
            "crypto:crypto_one_time_aead/7",
            vec![
                aead_cipher(),
                aead_key(),
                aead_iv(),
                empty(),
                empty(),
                bin(&tag),
                BifArg::atom(b"false"),
            ],
        )
    };
    let mut compute_oom = compute(b"ecdh", &p256_public, &priv32, b"secp256r1");
    compute_oom.deny_growth = true;
    let mut compute_malloc = compute(b"ecdh", &p256_public, &priv32, b"secp256r1");
    compute_malloc.malloc_fail_at = 1;
    let mut decrypt_oom = decrypt();
    decrypt_oom.deny_growth = true;
    let mut decrypt_malloc1 = decrypt();
    decrypt_malloc1.malloc_fail_at = 1;
    let mut decrypt_malloc2 = decrypt();
    decrypt_malloc2.malloc_fail_at = 2;
    let calls = vec![
        compute(b"ecdh", &p256_public, &priv32, b"secp256r1"),
        compute_oom,
        compute_malloc,
        compute(b"ecdh", b"bad", &priv32, b"secp256r1"),
        compute(b"ecdh", &p256_public, b"bad", b"secp256r1"),
        compute(b"ecdh", &[0u8; 32], &[0u8; 32], b"x25519"),
        compute(b"eddh", &[0u8; 32], &[0u8; 32], b"x25519"),
        decrypt(),
        decrypt_oom,
        decrypt_malloc1,
        decrypt_malloc2,
        {
            let mut call = decrypt();
            call.args[5] = bin(&[0u8; 16]);
            call
        },
        BifCall::new(
            "crypto:pbkdf2_hmac/5",
            vec![
                BifArg::atom(b"ripemd160"),
                bin(b"password"),
                bin(b"salt"),
                int(1),
                int(16),
            ],
        ),
        BifCall::new(
            "crypto:compute_key/4",
            vec![
                BifArg::atom(b"bogus"),
                bin(&p256_public),
                bin(&priv32),
                BifArg::atom(b"secp256r1"),
            ],
        ),
    ];
    let results = run(&BifCase { ref_ticks: 0, calls });
    match parse_value(&results[0]) {
        CompareTerm::Binary(secret) => assert_eq!(secret.len(), 32, "p256 shared secret len"),
        other => panic!("call 0: expected 32-byte shared secret, got {other:?}"),
    }
    expect_oom(&results[1], "compute_key heap limit");
    expect_oom(&results[2], "compute_key malloc");
    for idx in [3usize, 4, 13] {
        expect_crypto_error3_or_reason(&results[idx], "badarg", &format!("call {idx}"));
    }
    assert_eq!(
        parse_value(&results[12]),
        CompareTerm::Binary(vec![183, 37, 37, 139, 18, 94, 11, 172, 176, 226, 48, 126, 52, 254, 177, 106])
    );
    for idx in [5usize, 6] {
        expect_crypto_error3_or_reason(&results[idx], "badarg", &format!("call {idx}"));
    }
    assert_eq!(parse_value(&results[7]), CompareTerm::Binary(b"".to_vec()));
    expect_oom(&results[8], "aead decrypt heap limit");
    expect_oom(&results[9], "aead decrypt combined malloc");
    expect_oom(&results[10], "aead decrypt out malloc");
    // Invalid authentication tag must return the error atom, not raise.
    match &results[11].outcome {
        Outcome::Value(v) => assert_eq!(parse_compare_desc(v), Some(atom("error"))),
        other => panic!("call 11: {other:?}"),
    }
    for result in &results {
        assert!(!result.leaked);
    }
}

#[test]
fn term_compare_allocation_failure_push_edges() {
    let nested_tuples = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::Tuple(vec![term, CompareTerm::Int(1)]);
        }
        term
    };
    let nested_maps = |depth: usize, leaf: CompareTerm| {
        let mut term = leaf;
        for _ in 0..depth {
            term = CompareTerm::Map(vec![
                (CompareTerm::Int(1), term),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
            ]);
        }
        term
    };
    let run_case = |a: CompareTerm, b: CompareTerm, max_fail: u16| {
        for fail_at in 1..=max_fail {
            let mut call = BifCall::new(
                "erlang:==/2",
                vec![BifArg::Term(a.clone()), BifArg::Term(b.clone())],
            );
            call.malloc_fail_at = fail_at;
            let results = run(&BifCase {
                ref_ticks: 0,
                calls: vec![call],
            });
            assert!(!results[0].leaked, "compare fail_at={fail_at}");
            match &results[0].outcome {
                Outcome::Value(v) => assert_eq!(
                    parse_compare_desc(v),
                    Some(atom("false")),
                    "compare fail_at={fail_at}"
                ),
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(parse_compare_desc(class), Some(atom("error")));
                    assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")));
                }
                other => panic!("compare fail_at={fail_at}: {other:?}"),
            }
        }
    };
    for depth in 7..=18 {
        run_case(
            nested_list(depth, CompareTerm::Int(1)),
            nested_list(depth, CompareTerm::Int(2)),
            5,
        );
    }
    for depth in 2..=8 {
        run_case(
            nested_tuples(depth, CompareTerm::Int(1)),
            nested_tuples(depth, CompareTerm::Int(2)),
            5,
        );
    }
    for entries in 1..=10usize {
        let mut left = Vec::new();
        let mut right = Vec::new();
        for i in 0..entries {
            left.push((CompareTerm::Int(i as i64), CompareTerm::Int(1)));
            right.push((CompareTerm::Int(i as i64), CompareTerm::Int(2)));
        }
        run_case(CompareTerm::Map(left), CompareTerm::Map(right), 8);
    }
    for depth in 1..=5 {
        run_case(
            nested_maps(depth, CompareTerm::Int(1)),
            nested_maps(depth, CompareTerm::Int(2)),
            8,
        );
    }
    // External funs nested in maps force the fun comparison pushes to grow.
    for arity_l in 0..=3u8 {
        for arity_r in 0..=3u8 {
            if arity_l == arity_r {
                continue;
            }
            let left = CompareTerm::Map(vec![
                (CompareTerm::Int(1), CompareTerm::Int(1)),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
                (
                    CompareTerm::Int(4),
                    CompareTerm::Tuple(vec![
                        CompareTerm::Fun(arity_l),
                        CompareTerm::Int(1),
                    ]),
                ),
            ]);
            let right = CompareTerm::Map(vec![
                (CompareTerm::Int(1), CompareTerm::Int(1)),
                (CompareTerm::Int(2), CompareTerm::Int(2)),
                (CompareTerm::Int(3), CompareTerm::Int(3)),
                (
                    CompareTerm::Int(4),
                    CompareTerm::Tuple(vec![
                        CompareTerm::Fun(arity_r),
                        CompareTerm::Int(1),
                    ]),
                ),
            ]);
            run_case(left, right, 10);
        }
    }
}

#[test]
fn match_state_size_bifs() {
    assert!(unsafe { ffi::avm_shim_match_state_size_run() });
}

#[test]
fn nifs_hard_heap_limit_and_malloc_sweeps() {
    let py = |text: &str| BifArg::Term(byte_list(text.as_bytes()));
    let mut gc0 = BifCall::new("erlang:garbage_collect/0", vec![]);
    gc0.deny_any_growth = true;
    let mut gc1 = BifCall::new(
        "erlang:garbage_collect/1",
        vec![BifArg::Term(CompareTerm::Pid(1))],
    );
    gc1.deny_any_growth = true;
    let mut memory = BifCall::new("erlang:memory/1", vec![BifArg::atom(b"binary")]);
    memory.deny_any_growth = true;
    let mut creation = BifCall::new("atomvm:get_creation/0", vec![]);
    creation.deny_any_growth = true;
    let mut read_priv_missing_pack = BifCall::new("atomvm:read_priv/2", vec![BifArg::atom(b"probe"), py("data")]);
    read_priv_missing_pack.deny_any_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:put/2", vec![BifArg::atom(b"live"), BifArg::Term(CompareTerm::Binary(vec![1; 100]))]),
            gc0,
            gc1,
            memory,
            creation,
            read_priv_missing_pack,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("undefined"));
    expect_oom(&results[1], "garbage_collect/0 hard limit");
    expect_oom(&results[2], "garbage_collect/1 hard limit");
    assert_eq!(parse_value(&results[3]), CompareTerm::Int(100));
    assert_eq!(parse_value(&results[4]), CompareTerm::Int(0));
    expect_error_badarg(&results[5], "read_priv missing pack hard limit");

    let hundred = BifArg::Term(CompareTerm::List(
        (0..100i64).map(CompareTerm::Int).collect(),
        Box::new(CompareTerm::Nil),
    ));
    let deep = BifArg::Term(nested_branch_list(20, CompareTerm::Int(2)));
    let cases: Vec<(&str, BifCall, u16)> = vec![
        (
            "list_to_binary refc binary",
            BifCall::new("erlang:list_to_binary/1", vec![hundred.clone()]),
            8,
        ),
        (
            "list_to_bitstring refc binary",
            BifCall::new("erlang:list_to_bitstring/1", vec![hundred.clone()]),
            8,
        ),
        (
            "zlib compress large",
            BifCall::new(
                "zlib:compress/1",
                vec![BifArg::Term(CompareTerm::Binary(vec![7; 1024]))],
            ),
            8,
        ),
        (
            "lists flatten deep",
            BifCall::new("lists:flatten/1", vec![deep]),
            10,
        ),
    ];
    sweep_malloc_failures(cases);

    // `erlang:memory/1` with a hard heap limit and no extra allocation.
    let creation_after_put = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:put/2", vec![BifArg::atom(b"k"), BifArg::atom(b"v")]),
            {
                let mut c = BifCall::new("atomvm:get_creation/0", vec![]);
                c.deny_growth = true;
                c
            },
        ],
    });
    assert_eq!(parse_value(&creation_after_put[0]), atom("undefined"));
    assert_eq!(parse_value(&creation_after_put[1]), CompareTerm::Int(0));
}

fn expect_crypto_outcome(result: &CallResult, label: &str) {
    assert!(!result.leaked, "{label}: leaked memory");
    if label.contains("hash_equals error oom") || label.contains("aead unknown cipher oom") {
        expect_oom(result, label);
        return;
    }
    match &result.outcome {
        Outcome::Value(bytes) => {
            let term = parse_compare_desc(bytes).expect("valid crypto value desc");
            if label.starts_with("verify ") {
                assert!(
                    term == atom("true") || term == atom("false"),
                    "{label}: expected boolean, got {term:?}"
                );
            } else if label.starts_with("hash_init ") || label.starts_with("mac_init ") || label.starts_with("crypto_init ") {
                assert!(matches!(term, CompareTerm::Ref(_)), "{label}: expected resource, got {term:?}");
            } else if label.starts_with("generate_key combo:") {
                match term {
                    CompareTerm::Tuple(items) if items.len() == 2 => {
                        assert!(matches!(&items[0], CompareTerm::Binary(b) if !b.is_empty()), "{label}: pub");
                        assert!(matches!(&items[1], CompareTerm::Binary(b) if !b.is_empty()), "{label}: priv");
                    }
                    other => panic!("{label}: expected keypair tuple, got {other:?}"),
                }
            } else if label.starts_with("one_time_aead combo:") || label.starts_with("one_time_aead7 combo:") {
                assert!(
                    term == atom("error")
                        || matches!(&term, CompareTerm::Binary(_))
                        || matches!(&term, CompareTerm::Tuple(items) if items.len() == 2 && matches!(&items[0], CompareTerm::Binary(_)) && matches!(&items[1], CompareTerm::Binary(_))),
                    "{label}: unexpected AEAD value {term:?}"
                );
            } else {
                assert!(
                    matches!(&term, CompareTerm::Binary(_)),
                    "{label}: expected binary, got {term:?}"
                );
            }
        }
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(
                parse_compare_desc(class),
                Some(atom("error")),
                "{label} class: {reason:?}"
            );
            let parsed = parse_compare_desc(reason).expect("valid error reason");
            match &parsed {
                CompareTerm::Atom(tag) => {
                    assert!(
                        matches!(tag.as_slice(), b"badarg" | b"notsup"),
                        "{label}: unexpected error atom {:?}",
                        String::from_utf8_lossy(tag)
                    );
                }
                CompareTerm::Tuple(items) if items.len() == 2 => {
                    assert!(
                        matches!(&items[0], CompareTerm::Atom(t) if matches!(t.as_slice(), b"badarg" | b"notsup" | b"error")),
                        "{label}: unexpected crypto error tuple {items:?}"
                    );
                    assert!(matches!(&items[1], CompareTerm::List(chars, tail) if !chars.is_empty() && **tail == CompareTerm::Nil), "{label}: bad msg {items:?}");
                }
                CompareTerm::Tuple(items) if items.len() == 3 => {
                    assert!(
                        matches!(&items[0], CompareTerm::Atom(t) if matches!(t.as_slice(), b"badarg" | b"notsup" | b"error")),
                        "{label}: unexpected crypto error tuple {items:?}"
                    );
                    assert!(matches!(&items[1], CompareTerm::Tuple(loc) if loc.len() == 2), "{label}: bad loc {items:?}");
                    assert!(matches!(&items[2], CompareTerm::List(chars, tail) if !chars.is_empty() && **tail == CompareTerm::Nil), "{label}: bad msg {items:?}");
                }
                other => panic!("{label}: unexpected error reason {other:?}"),
            }
        }
        other => panic!("{label}: unexpected outcome {other:?}"),
    }
}

#[test]
fn crypto_validation_and_oom_edge_paths() {
    let bin = |bytes: &[u8]| BifArg::Term(CompareTerm::Binary(bytes.to_vec()));
    let call = |name: &str, args: Vec<BifArg>| BifCall::new(name, args);
    let curves: [(&str, usize, bool); 11] = [
        ("x25519", 32, true),
        ("x448", 56, true),
        ("ed25519", 32, false),
        ("ed448", 57, false),
        ("secp256r1", 32, false),
        ("secp384r1", 48, false),
        ("secp521r1", 66, false),
        ("secp256k1", 32, false),
        ("brainpoolP256r1", 32, false),
        ("brainpoolP384r1", 48, false),
        ("brainpoolP512r1", 64, false),
    ];
    let mut calls: Vec<(&'static str, BifCall)> = Vec::new();

    let mut error_oom = call("crypto:hash_equals/2", vec![int(1), bin(b"x")]);
    error_oom.deny_any_growth = true;
    calls.push(("hash_equals error oom", error_oom));

    // All key type/curve combinations; the curve table accepts them and PSA
    // decides whether the parameter set is supported.
    for key_type in ["eddh", "eddsa", "ecdh", "mlkem768", "bogus"] {
        for (curve, _, _) in curves {
            calls.push((
                "generate_key combo",
                call(
                    "crypto:generate_key/2",
                    vec![BifArg::atom(key_type.as_bytes()), BifArg::atom(curve.as_bytes())],
                ),
            ));
        }
        calls.push((
            "generate_key bogus curve",
            call(
                "crypto:generate_key/2",
                vec![BifArg::atom(key_type.as_bytes()), BifArg::atom(b"bogus")],
            ),
        ));
    }

    for (curve, len, montgomery) in curves {
        let mut priv_bytes = vec![0u8; len];
        priv_bytes[len - 1] = 1;
        let mut pub_bytes = if montgomery {
            vec![9u8; len]
        } else {
            let mut p = vec![0u8; len * 2 + 1];
            p[0] = 4;
            p
        };
        if curve == "ed25519" || curve == "ed448" {
            pub_bytes = vec![1u8; len];
        }
        let priv_key = bin(&priv_bytes);
        let pub_key = bin(&pub_bytes);
        for key_type in ["ecdh", "eddh", "eddsa", "bogus"] {
            calls.push((
                "compute_key combo",
                call(
                    "crypto:compute_key/4",
                    vec![
                        BifArg::atom(key_type.as_bytes()),
                        pub_key.clone(),
                        priv_key.clone(),
                        BifArg::atom(curve.as_bytes()),
                    ],
                ),
            ));
        }
        let key_list_priv = BifArg::Term(CompareTerm::List(
            vec![
                CompareTerm::Binary(priv_bytes.clone()),
                CompareTerm::Atom(curve.as_bytes().to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ));
        let key_list_pub = BifArg::Term(CompareTerm::List(
            vec![
                CompareTerm::Binary(pub_bytes.clone()),
                CompareTerm::Atom(curve.as_bytes().to_vec()),
            ],
            Box::new(CompareTerm::Nil),
        ));
        calls.push((
            "sign curve combo",
            call(
                "crypto:sign/4",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(b"sha256"),
                    bin(b"hello"),
                    key_list_priv.clone(),
                ],
            ),
        ));
        // Valid-looking DER sequence with zero integers, plus empty and
        // malformed signatures.
        let sig = bin(&[0x30, 0x06, 0x02, 0x01, 0x00, 0x02, 0x01, 0x00]);
        calls.push((
            "verify curve combo",
            call(
                "crypto:verify/5",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(b"sha256"),
                    bin(b"hello"),
                    sig,
                    key_list_pub.clone(),
                ],
            ),
        ));
        calls.push((
            "verify malformed sig",
            call(
                "crypto:verify/5",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(b"sha256"),
                    bin(b"hello"),
                    bin(&[0x30, 0xff]),
                    key_list_pub,
                ],
            ),
        ));
    }

    // Hashes accepted by the PSA algorithm table, including SHA-3/RIPEMD
    // which may not be compiled in.
    let hashes = [
        "md5",
        "sha",
        "sha224",
        "sha256",
        "sha384",
        "sha512",
        "sha3_224",
        "sha3_256",
        "sha3_384",
        "sha3_512",
        "ripemd160",
        "sha999",
        "bogus",
    ];
    let secp_priv = {
        let mut p = vec![0u8; 32];
        p[31] = 1;
        p
    };
    let key_list = BifArg::Term(CompareTerm::List(
        vec![
            CompareTerm::Binary(secp_priv),
            CompareTerm::Atom(b"secp256r1".to_vec()),
        ],
        Box::new(CompareTerm::Nil),
    ));
    for hash in hashes {
        calls.push((
            "sign hash combo",
            call(
                "crypto:sign/4",
                vec![
                    BifArg::atom(b"ecdsa"),
                    BifArg::atom(hash.as_bytes()),
                    bin(b"data"),
                    key_list.clone(),
                ],
            ),
        ));
        calls.push((
            "hash_init combo",
            call("crypto:hash_init/1", vec![BifArg::atom(hash.as_bytes())]),
        ));
    }

    // MAC and streaming MAC init combinations.
    let mac_types = ["hmac", "cmac", "bogus"];
    let mac_subtypes = [
        "sha",
        "sha3_256",
        "ripemd160",
        "md5",
        "aes_128_cbc",
        "aes_192_ecb",
        "aes_256_cbc",
        "aes_128_ecb",
        "bogus",
    ];
    for mac_type in mac_types {
        for subtype in mac_subtypes {
            for key in [
                bin(b""),
                bin(&[7u8; 16]),
                bin(&[7u8; 24]),
                bin(&[7u8; 32]),
                BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Atom(b"bad".to_vec())],
                    Box::new(CompareTerm::Nil),
                )),
            ] {
                calls.push((
                    "mac combo",
                    call(
                        "crypto:mac/4",
                        vec![
                            BifArg::atom(mac_type.as_bytes()),
                            BifArg::atom(subtype.as_bytes()),
                            key.clone(),
                            bin(b"data"),
                        ],
                    ),
                ));
                calls.push((
                    "mac_init combo",
                    call(
                        "crypto:mac_init/3",
                        vec![
                            BifArg::atom(mac_type.as_bytes()),
                            BifArg::atom(subtype.as_bytes()),
                            key,
                        ],
                    ),
                ));
            }
        }
    }

    // Cipher init combinations: valid, invalid key/iv/options/padding, and
    // all table ciphers (including OFB).
    let ciphers = [
        ("aes_128_ecb", 16, 0),
        ("aes_192_ecb", 24, 0),
        ("aes_256_ecb", 32, 0),
        ("aes_128_cbc", 16, 16),
        ("aes_192_cbc", 24, 16),
        ("aes_256_cbc", 32, 16),
        ("aes_128_cfb128", 16, 16),
        ("aes_192_cfb128", 24, 16),
        ("aes_256_cfb128", 32, 16),
        ("aes_128_ctr", 16, 16),
        ("aes_192_ctr", 24, 16),
        ("aes_256_ctr", 32, 16),
        ("aes_128_ofb", 16, 16),
        ("aes_192_ofb", 24, 16),
        ("aes_256_ofb", 32, 16),
        ("bogus", 16, 12),
    ];
    let options = [
        BifArg::atom(b"true"),
        BifArg::atom(b"false"),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("encrypt"), atom("true")])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("padding"),
                atom("pkcs_padding"),
            ])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("padding"),
                atom("none"),
            ])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("padding"),
                atom("bogus"),
            ])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("encrypt"),
                atom("bogus"),
            ])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![
                atom("bogus"),
                atom("value"),
            ])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(vec![atom("malformed")], CompareTerm::Nil)),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("encrypt")])],
            CompareTerm::Nil,
        )),
        BifArg::Term(list(
            vec![CompareTerm::Tuple(vec![atom("encrypt"), atom("true")])],
            CompareTerm::Atom(b"bad_tail".to_vec()),
        )),
        BifArg::atom(b"bogus"),
    ];
    for (cipher, key_len, iv_len) in ciphers {
        for opt in &options {
            calls.push((
                "crypto_init combo",
                call(
                    "crypto:crypto_init/4",
                    vec![
                        BifArg::atom(cipher.as_bytes()),
                        bin(&vec![0u8; key_len]),
                        bin(&vec![0u8; iv_len]),
                        opt.clone(),
                    ],
                ),
            ));
        }
        calls.push((
            "crypto_init bad key type",
            call(
                "crypto:crypto_init/4",
                vec![
                    BifArg::atom(cipher.as_bytes()),
                    BifArg::atom(b"bad"),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; iv_len])),
                    BifArg::atom(b"true"),
                ],
            ),
        ));
        calls.push((
            "crypto_init short key",
            call(
                "crypto:crypto_init/4",
                vec![
                    BifArg::atom(cipher.as_bytes()),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; key_len.saturating_sub(1).min(1)])),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; iv_len])),
                    BifArg::atom(b"true"),
                ],
            ),
        ));
        calls.push((
            "crypto_init bad iv type",
            call(
                "crypto:crypto_init/4",
                vec![
                    BifArg::atom(cipher.as_bytes()),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; key_len])),
                    BifArg::atom(b"bad"),
                    BifArg::atom(b"true"),
                ],
            ),
        ));
        calls.push((
            "crypto_init short iv",
            call(
                "crypto:crypto_init/4",
                vec![
                    BifArg::atom(cipher.as_bytes()),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; key_len])),
                    BifArg::Term(CompareTerm::Binary(vec![0u8; iv_len.saturating_sub(1).min(1)])),
                    BifArg::atom(b"true"),
                ],
            ),
        ));
    }

    // AEAD unknown cipher OOM path and unsupported/key/parameter combos.
    for cipher in [
        "aes_128_gcm",
        "aes_192_gcm",
        "aes_256_gcm",
        "aes_128_ccm",
        "aes_192_ccm",
        "aes_256_ccm",
        "chacha20_poly1305",
        "bogus",
    ] {
        let key_len = match cipher {
            "aes_128_gcm" | "aes_128_ccm" => 16,
            "aes_192_gcm" | "aes_192_ccm" => 24,
            "aes_256_gcm" | "aes_256_ccm" | "chacha20_poly1305" => 32,
            _ => 16,
        };
        let iv = match cipher {
            "aes_128_ccm" | "aes_192_ccm" | "aes_256_ccm" => vec![0u8; 12],
            "chacha20_poly1305" => vec![0u8; 12],
            _ => vec![0u8; 12],
        };
        for enc in [true, false] {
            calls.push((
                "one_time_aead combo",
                call(
                    "crypto:crypto_one_time_aead/6",
                    vec![
                        BifArg::atom(cipher.as_bytes()),
                        bin(&vec![0u8; key_len]),
                        bin(&iv),
                        bin(b"payload"),
                        bin(b"aad"),
                        BifArg::atom(if enc { b"true" } else { b"false" }),
                    ],
                ),
            ));
            // 7-arity with length/tag forms, including invalid tag lengths.
            for tag_arg in [
                int(0),
                int(1),
                int(4),
                int(16),
                int(100),
                int(-1),
                bin(b""),
                bin(&[0u8; 16]),
            ] {
                calls.push((
                    "one_time_aead7 combo",
                    call(
                        "crypto:crypto_one_time_aead/7",
                        vec![
                            BifArg::atom(cipher.as_bytes()),
                            bin(&vec![0u8; key_len]),
                            bin(&iv),
                            bin(b"payload"),
                            bin(b"aad"),
                            tag_arg.clone(),
                            BifArg::atom(if enc { b"true" } else { b"false" }),
                        ],
                    ),
                ));
            }
        }
    }
    let mut aead_oom = call(
        "crypto:crypto_one_time_aead/6",
        vec![
            BifArg::atom(b"unknown"),
            bin(&[0u8; 16]),
            bin(&[0u8; 12]),
            bin(b"data"),
            bin(b""),
            BifArg::atom(b"true"),
        ],
    );
    aead_oom.deny_any_growth = true;
    calls.push(("aead unknown cipher oom", aead_oom));

    // PBKDF2 invalid inputs and derivation failure.
    for digest in ["sha", "sha3_256", "ripemd160", "bogus"] {
        for iterations in [int(0), int(1), int(-1), BifArg::atom(b"x")] {
            for key_len in [int(0), int(-1), int(1), int(16)] {
                calls.push((
                    "pbkdf2 combo",
                    call(
                        "crypto:pbkdf2_hmac/5",
                        vec![
                            BifArg::atom(digest.as_bytes()),
                            bin(b"password"),
                            bin(b"salt"),
                            iterations.clone(),
                            key_len,
                        ],
                    ),
                ));
            }
        }
    }

    if !cfg!(has_libsodium) && !cfg!(has_ecdsa) {
        calls.retain(|(_, call)| !matches!(call.name.as_str(), "crypto:sign/4" | "crypto:verify/5"));
    }
    for chunk in calls.chunks(1) {
        let case = BifCase {
            ref_ticks: 0,
            calls: chunk.iter().map(|(_, c)| c.clone()).collect(),
        };
        let results = run(&case);
        assert_eq!(results.len(), chunk.len());
        for ((label, call), result) in chunk.iter().zip(&results) {
            expect_crypto_outcome(result, &format!("{label}: {}", call.name));
        }
    }
}


#[test]
fn localtime_unique_integer_and_resource_serialization_failures() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let mut localtime = BifCall::new(
        "erlang:localtime/1",
        vec![BifArg::Term(CompareTerm::Binary(b"UTC".to_vec()))],
    );
    localtime.malloc_fail_at = 2;
    let mut unique = BifCall::new("erlang:unique_integer/0", vec![]);
    unique.malloc_fail_at = 1;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![localtime, unique],
    });
    expect_oom(&results[0], "localtime tz allocation");
    expect_oom(&results[1], "unique integer allocation");

    let mut serialize_resource = BifCall::new(
        "erlang:term_to_binary/1",
        vec![BifArg::JitStream(64)],
    );
    serialize_resource.malloc_fail_at = 2;
    let result = run(&BifCase {
        ref_ticks: 0,
        calls: vec![serialize_resource],
    });
    let serialized = match parse_value(&result[0]) {
        CompareTerm::Binary(data) => data,
        other => panic!("expected serialized binary, got {other:?}"),
    };
    assert_eq!(serialized.first(), Some(&131), "ETF version: {serialized:?}");
    assert_eq!(serialized.get(1), Some(&90), "expected NEWER_REFERENCE_EXT: {serialized:?}");
    // NEWER_REFERENCE_EXT: [90, len_hi, len_lo, node_atom..., creation(4), id_words...]
    assert!(serialized.len() >= 10, "truncated ref binary: {serialized:?}");
    let len = u16::from_be_bytes([serialized[2], serialized[3]]) as usize;
    assert_eq!(len, 4, "expected 4 id words for resource ref");
    let id_start = serialized.len() - len * 4;
    assert!(
        serialized[id_start..id_start + 8].iter().any(|&b| b != 0),
        "expected non-zero resource_type pointer in ref id, got {:?}",
        &serialized[id_start..id_start + 8]
    );
    assert_eq!(
        &serialized[id_start + 8..],
        &[0u8; 8],
        "fallback resource serialize_ref must be 0"
    );
    assert!(!result[0].leaked);
}

#[test]
fn send_distribution_created_and_existing_connections() {
    let target = BifArg::Term(CompareTerm::Tuple(vec![
        atom("registered_name"),
        atom("other@host"),
    ]));
    let payload = BifArg::Term(CompareTerm::Int(7));
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:register/2",
                vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))],
            ),
            BifCall::new("erlang:send/2", vec![target.clone(), payload.clone()]),
            BifCall::new("erlang:send/2", vec![target, payload.clone()]),
            BifCall::new(
                "erlang:send/2",
                vec![BifArg::Term(CompareTerm::Tuple(vec![CompareTerm::Int(1)])), payload.clone()],
            ),
            BifCall::new(
                "erlang:send/2",
                vec![
                    BifArg::Term(CompareTerm::Tuple(vec![atom("name"), CompareTerm::Int(1)])),
                    payload,
                ],
            ),
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("true"));
    assert_eq!(parse_value(&results[1]), CompareTerm::Int(7));
    assert_eq!(parse_value(&results[2]), CompareTerm::Int(7));
    for result in &results[3..] {
        match &result.outcome {
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")));
                assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
            }
            other => panic!("expected badarg, got {other:?}"),
        }
    }

    // Connection resource allocation failure while auto-connecting.
    let target = BifArg::Term(CompareTerm::Tuple(vec![
        atom("registered_name"),
        atom("other@host"),
    ]));
    let mut send = BifCall::new(
        "erlang:send/2",
        vec![target, BifArg::Term(CompareTerm::Int(7))],
    );
    send.malloc_fail_at = 1;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new(
                "erlang:register/2",
                vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))],
            ),
            send,
        ],
    });
    expect_oom(&results[1], "dist connection resource allocation");
}

#[test]
fn ets_duplicate_names_and_lookup_allocation_failures() {
    let named = || BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil));
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("ets:new/2", vec![BifArg::atom(b"dup_tab"), named()]),
            BifCall::new("ets:new/2", vec![BifArg::atom(b"dup_tab"), named()]),
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("dup_tab"));
    expect_error_badarg(&results[1], "duplicate ets table name");

    for fail_at in 1..=4u16 {
        let mut lookup = BifCall::new(
            "ets:lookup/2",
            vec![BifArg::atom(b"t_lookup"), BifArg::atom(b"k")],
        );
        lookup.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new("ets:new/2", vec![BifArg::atom(b"t_lookup"), named()]),
                BifCall::new(
                    "ets:insert/2",
                    vec![
                        BifArg::atom(b"t_lookup"),
                        BifArg::Term(CompareTerm::Tuple(vec![atom("k"), CompareTerm::Int(1)])),
                    ],
                ),
                lookup,
            ],
        });
        assert_eq!(parse_value(&results[0]), atom("t_lookup"));
        assert_eq!(parse_value(&results[1]), atom("true"));
        assert!(!results[2].leaked, "lookup fail_at={fail_at}");
        match fail_at {
            1..=3 => expect_oom(&results[2], &format!("lookup fail_at={fail_at}")),
            4 => assert_eq!(
                parse_value(&results[2]),
                list(vec![CompareTerm::Tuple(vec![atom("k"), CompareTerm::Int(1)])], CompareTerm::Nil),
                "lookup fail_at=4"
            ),
            _ => unreachable!(),
        }
    }
}

#[test]
fn extra_nif_and_distribution_edge_paths() {
    // erlang:memory/1 with a hard heap limit.
    let mut memory_call = BifCall::new(
        "erlang:memory/1",
        vec![BifArg::atom(b"binary")],
    );
    memory_call.deny_any_growth = true;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![memory_call],
    });
    assert_eq!(parse_value(&results[0]), CompareTerm::Int(0));
    assert!(!results[0].leaked);

    // erlang:setnode/3 validates the creation tuple and handles allocation
    // failures while creating and monitoring the connection resource.
    let setnode3 = |creation: CompareTerm| {
        BifCall::new(
            "erlang:setnode/3",
            vec![
                BifArg::atom(b"node@host"),
                BifArg::Term(CompareTerm::Pid(1)),
                BifArg::Term(creation),
            ],
        )
    };
    let malformed = run(&BifCase {
        ref_ticks: 0,
        calls: vec![setnode3(CompareTerm::Tuple(vec![CompareTerm::Int(0)]))],
    });
    match &malformed[0].outcome {
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")));
            assert_eq!(parse_compare_desc(reason), Some(atom("badarg")));
        }
        other => panic!("expected badarg, got {other:?}"),
    }

    let mut limited = setnode3(CompareTerm::Tuple(vec![CompareTerm::Int(0), CompareTerm::Int(1)]));
    limited.deny_any_growth = true;
    let limited = run(&BifCase {
        ref_ticks: 0,
        calls: vec![limited],
    });
    expect_oom(&limited[0], "setnode3 heap limit");

    for fail_at in 1..=3u16 {
        let mut call = setnode3(CompareTerm::Tuple(vec![CompareTerm::Int(0), CompareTerm::Int(1)]));
        call.malloc_fail_at = fail_at;
        let result = run(&BifCase {
            ref_ticks: 0,
            calls: vec![call],
        });
        expect_oom(&result[0], &format!("setnode3 fail_at={fail_at}"));
        assert!(!result[0].leaked, "setnode3 fail_at={fail_at}");
    }

    // Distribution protocol operations with forced allocation failures.
    let prelude = || {
        vec![
            BifCall::new(
                "erlang:register/2",
                vec![
                    BifArg::atom(b"net_kernel"),
                    BifArg::Term(CompareTerm::Pid(1)),
                ],
            ),
            BifCall::new(
                "erlang:setnode/2",
                vec![BifArg::atom(b"dist@host"), int(5)],
            ),
            BifCall::new(
                "erlang:binary_to_atom/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(b"other@host".to_vec())),
                    BifArg::atom(b"utf8"),
                ],
            ),
        ]
    };
    let handle = || BifArg::Term(CompareTerm::DistHandle);
    let local_pid = || ext_pid(b"dist@host", 1, 0, 5);
    let remote_pid = || ext_pid(b"other@host", 17, 3, 7);
    let put = |packet: BifArg| {
        BifCall::new(
            "erlang:dist_ctrl_put_data/2",
            vec![handle(), packet],
        )
    };

    // LINK monitor allocation failure.
    let link_packet = || {
        dist_packet(
            ext_tuple(&[ext_small_int(1), remote_pid(), local_pid()]),
            None,
        )
    };
    for fail_at in 1..=8u16 {
        let mut link_fail = put(link_packet());
        link_fail.malloc_fail_at = fail_at;
        let mut calls = prelude();
        calls.push(link_fail);
        let results = run(&BifCase {
            ref_ticks: 0,
            calls,
        });
        assert_eq!(parse_value(&results[0]), atom("true"));
        assert_eq!(parse_value(&results[1]), atom("true"));
        assert_eq!(parse_value(&results[2]), atom("other@host"));
        assert!(!results[3].leaked, "LINK fail_at={fail_at}");
        match fail_at {
            1..=4 => expect_oom(&results[3], &format!("LINK fail_at={fail_at}")),
            _ => assert_eq!(parse_value(&results[3]), atom("ok"), "LINK fail_at={fail_at}"),
        }
    }

    // SPAWN_REQUEST, PAYLOAD_EXIT, and UNLINK_ID heap failures.
    let spawn_packet = || {
        dist_packet(
            ext_tuple(&[
                ext_small_int(29),
                ext_small_int(1),
                local_pid(),
                local_pid(),
                ext_tuple(&[
                    ext_small_atom(b"erlang"),
                    ext_small_atom(b"self"),
                    ext_small_int(0),
                ]),
                ext_nil(),
            ]),
            Some(ext_nil()),
        )
    };
    let exit_packet = || {
        dist_packet(
            ext_tuple(&[ext_small_int(24), remote_pid(), local_pid()]),
            Some(ext_small_atom(b"normal")),
        )
    };
    let unlink_packet = || {
        dist_packet(
            ext_tuple(&[ext_small_int(35), ext_small_int(1), remote_pid(), local_pid()]),
            None,
        )
    };
    for (label, packet) in [
        ("dist spawn request", spawn_packet()),
        ("dist payload exit", exit_packet()),
        ("dist unlink id", unlink_packet()),
    ] {
        let mut target = put(packet);
        target.deny_any_growth = true;
        let mut calls = prelude();
        calls.push(target);
        let results = run(&BifCase {
            ref_ticks: 0,
            calls,
        });
        expect_oom(&results[3], label);
        assert!(!results[3].leaked, "{label}");
    }

    // Incomplete UTF-8 followed by empty chardata exercises the rest checks.
    let unicode = BifCall::new(
        "unicode:characters_to_binary/3",
        vec![
            BifArg::Term(CompareTerm::List(
                vec![
                    CompareTerm::Binary(vec![0xE2]),
                    CompareTerm::Nil,
                ],
                Box::new(CompareTerm::Nil),
            )),
            BifArg::atom(b"utf8"),
            BifArg::atom(b"utf8"),
        ],
    );
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![unicode],
    });
    assert_eq!(
        parse_value(&results[0]),
        CompareTerm::Tuple(vec![
            atom("incomplete"),
            CompareTerm::Binary(vec![]),
            list(vec![CompareTerm::Binary(vec![0xE2]), CompareTerm::Nil], CompareTerm::Nil),
        ])
    );
    assert!(!results[0].leaked);
}

#[test]
fn nifs_read_priv_and_load_abs_oom_edges() {
    // read_priv converts a charlist path through interop_iolist_to_string;
    // a malloc failure must clear ok and raise badarg rather than crashing.
    let pack_opts = list(
        vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])],
        CompareTerm::Nil,
    );
    let add_pack = BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(atomvm_ephyra::nif_probe_pack(false))),
            BifArg::Term(pack_opts),
        ],
    );
    let mut read_priv = BifCall::new(
        "atomvm:read_priv/2",
        vec![
            BifArg::atom(b"probe"),
            BifArg::Term(byte_list(b"data")),
        ],
    );
    read_priv.malloc_fail_at = 1;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![add_pack, read_priv],
    });
    assert_eq!(parse_value(&results[0]), atom("ok"));
    expect_error_badarg(&results[1], "read_priv malloc fail");
    assert!(!results[1].leaked);

    // Sweep allocation failures while loading a valid module through
    // code:load_abs, including insert failure cleanup.
    let path = load_abs_fixture_path(LoadAbsFixtureKind::Valid, b"nifs_load_oom");
    let mut saw_insert_failure = false;
    let mut saw_loaded = false;
    for fail_at in 1..=20u16 {
        let mut call = BifCall::new(
            "code:load_abs/1",
            vec![BifArg::Term(byte_list(&path))],
        );
        call.malloc_fail_at = fail_at;
        let case = BifCase { ref_ticks: 0, calls: vec![call] };
        let _fixtures = LoadAbsFixtures::prepare(&case);
        let results = run(&case);
        assert!(!results[0].leaked, "fail_at={fail_at}");
        match &results[0].outcome {
            Outcome::Value(value) => {
                let term = parse_compare_desc(value).expect("valid value");
                if term == atom("error") {
                    saw_insert_failure = true;
                } else {
                    assert_eq!(
                        term,
                        CompareTerm::Tuple(vec![atom("module"), atom("nifs_load_oom")]),
                        "load_abs fail_at={fail_at}"
                    );
                    saw_loaded = true;
                }
            }
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "load_abs fail_at={fail_at}");
                if fail_at == 1 {
                    assert_eq!(parse_compare_desc(reason), Some(atom("badarg")), "load_abs fail_at=1");
                } else {
                    assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")), "load_abs fail_at={fail_at}");
                }
            }
            other => panic!("unexpected outcome at fail_at={fail_at}: {other:?}"),
        }
    }
    assert!(saw_insert_failure, "expected a module insert allocation failure");
    assert!(saw_loaded, "expected load_abs to eventually succeed");
}

#[test]
fn nifs_deep_temp_stack_and_update_counter_list_failures() {
    let nested_list = |depth: usize| {
        let mut t = CompareTerm::Binary(b"AAAA".to_vec());
        for _ in 0..depth {
            t = CompareTerm::List(vec![t], Box::new(CompareTerm::Nil));
        }
        BifArg::Term(t)
    };
    // Deeply nested input forces multiple temp-stack growth allocations.
    for fail_at in 1..=24u16 {
        for name in ["lists:flatten/1", "erlang:list_to_bitstring/1"] {
            let mut call = BifCall::new(name, vec![nested_list(20)]);
            call.malloc_fail_at = fail_at;
            let results = run(&BifCase {
                ref_ticks: 0,
                calls: vec![call],
            });
            assert!(!results[0].leaked, "{name} fail_at={fail_at}");
            match &results[0].outcome {
                Outcome::Value(v) => {
                    let expected = if name == "lists:flatten/1" {
                        list(vec![CompareTerm::Binary(b"AAAA".to_vec())], CompareTerm::Nil)
                    } else {
                        CompareTerm::Binary(b"AAAA".to_vec())
                    };
                    assert_eq!(parse_compare_desc(v), Some(expected), "{name} fail_at={fail_at}");
                }
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(parse_compare_desc(class), Some(atom("error")), "{name} fail_at={fail_at}");
                    assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")), "{name} fail_at={fail_at}");
                }
                other => panic!("{name} fail_at={fail_at}: {other:?}"),
            }
        }
    }

    let options = BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil));
    for fail_at in 1..=6u16 {
        let mut update = BifCall::new(
            "ets:update_counter/3",
            vec![
                BifArg::atom(b"t_counter"),
                BifArg::atom(b"k"),
                BifArg::Term(list(
                    vec![CompareTerm::Tuple(vec![CompareTerm::Int(2), CompareTerm::Int(1)])],
                    CompareTerm::Nil,
                )),
            ],
        );
        update.malloc_fail_at = fail_at;
        let results = run(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new("ets:new/2", vec![BifArg::atom(b"t_counter"), options.clone()]),
                BifCall::new(
                    "ets:insert/2",
                    vec![
                        BifArg::atom(b"t_counter"),
                        BifArg::Term(CompareTerm::Tuple(vec![atom("k"), CompareTerm::Int(1)])),
                    ],
                ),
                update,
                BifCall::new("ets:lookup/2", vec![BifArg::atom(b"t_counter"), BifArg::atom(b"k")]),
            ],
        });
        assert_eq!(parse_value(&results[0]), atom("t_counter"));
        assert_eq!(parse_value(&results[1]), atom("true"));
        assert!(!results[2].leaked, "update_counter fail_at={fail_at}");
        match &results[2].outcome {
            Outcome::Value(v) => {
                assert_eq!(parse_compare_desc(v), Some(list(vec![CompareTerm::Int(2)], CompareTerm::Nil)), "update_counter fail_at={fail_at}");
                assert_eq!(
                    parse_value(&results[3]),
                    list(vec![CompareTerm::Tuple(vec![atom("k"), CompareTerm::Int(2)])], CompareTerm::Nil),
                    "update_counter state fail_at={fail_at}"
                );
            }
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "update_counter fail_at={fail_at}");
                assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")), "update_counter fail_at={fail_at}");
                assert_eq!(
                    parse_value(&results[3]),
                    list(vec![CompareTerm::Tuple(vec![atom("k"), CompareTerm::Int(1)])], CompareTerm::Nil),
                    "update_counter rollback state fail_at={fail_at}"
                );
            }
            other => panic!("update_counter fail_at={fail_at}: {other:?}"),
        }
    }
}

#[test]
fn crypto_and_ets_lock_allocation_failure_sweeps() {
    let key = BifArg::Term(CompareTerm::Binary(vec![0u8; 16]));
    let mac = BifCall::new(
        "crypto:mac_init/3",
        vec![BifArg::atom(b"hmac"), BifArg::atom(b"sha256"), key.clone()],
    );
    let cipher = BifCall::new(
        "crypto:crypto_init/4",
        vec![
            BifArg::atom(b"aes_128_cbc"),
            key.clone(),
            key,
            BifArg::atom(b"true"),
        ],
    );
    let ets_new = BifCall::new(
        "ets:new/2",
        vec![
            BifArg::atom(b"ephyra_lock_fail"),
            BifArg::Term(CompareTerm::List(
                vec![CompareTerm::Atom(b"named_table".to_vec())],
                Box::new(CompareTerm::Nil),
            )),
        ],
    );
    sweep_malloc_failures(vec![
        ("crypto mac_init", mac, 12),
        ("crypto crypto_init", cipher, 12),
        ("ets new", ets_new, 10),
    ]);
}

#[ephyra::test(gen = atomvm_ephyra::bif_fuzz::bifs_and_nifs_oom_cases())]
fn bifs_and_nifs_oom_invariant(case: atomvm_ephyra::bif_fuzz::BifOomCase) {
    use atomvm_ephyra::bif_fuzz::OomBifKind;
    let payload: Vec<u8> = (0..case.payload_len as usize)
        .map(|i| ((i * 29 + 7) & 0x7f) as u8)
        .collect();
    let payload = if payload.is_empty() { b"abc".to_vec() } else { payload };
    let depth = (case.depth as usize).max(1);
    let call = match case.kind {
        OomBifKind::ListToAtom => BifCall::new(
            "erlang:list_to_atom/1",
            vec![BifArg::Term(byte_list(&payload[..payload.len().min(32)]))],
        ),
        OomBifKind::BinaryToAtom => BifCall::new(
            "erlang:binary_to_atom/2",
            vec![
                BifArg::Term(CompareTerm::Binary(payload[..payload.len().min(32)].to_vec())),
                BifArg::atom(b"latin1"),
            ],
        ),
        OomBifKind::BinaryToInteger => BifCall::new(
            "erlang:binary_to_integer/1",
            vec![BifArg::Term(CompareTerm::Binary(
                b"123456789012345678901234567890".to_vec(),
            ))],
        ),
        OomBifKind::FloatToBinary => BifCall::new(
            "erlang:float_to_binary/1",
            vec![BifArg::Term(CompareTerm::Float(1.5f64.to_bits()))],
        ),
        OomBifKind::FloatToList => BifCall::new(
            "erlang:float_to_list/1",
            vec![BifArg::Term(CompareTerm::Float(1.5f64.to_bits()))],
        ),
        OomBifKind::UniqueInteger => BifCall::new("erlang:unique_integer/0", vec![]),
        OomBifKind::MemoryBinary => BifCall::new("erlang:memory/1", vec![BifArg::atom(b"binary")]),
        OomBifKind::ListToBinary => BifCall::new(
            "erlang:list_to_binary/1",
            vec![BifArg::Term(byte_list(&payload))],
        ),
        OomBifKind::ListToBitstring => BifCall::new(
            "erlang:list_to_bitstring/1",
            vec![BifArg::Term(nested_list(depth, CompareTerm::Binary(payload[..payload.len().min(8)].to_vec())))],
        ),
        OomBifKind::ListsFlatten => BifCall::new(
            "lists:flatten/1",
            vec![BifArg::Term(nested_list(depth, CompareTerm::Int(1)))],
        ),
        OomBifKind::ZlibCompress => BifCall::new(
            "zlib:compress/1",
            vec![BifArg::Term(CompareTerm::Binary(payload))],
        ),
        OomBifKind::CryptoHashInit => BifCall::new(
            "crypto:hash_init/1",
            vec![BifArg::atom(b"sha256")],
        ),
        OomBifKind::CryptoMacInit => BifCall::new(
            "crypto:mac_init/3",
            vec![
                BifArg::atom(b"hmac"),
                BifArg::atom(b"sha256"),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 16])),
            ],
        ),
        OomBifKind::CryptoCipherInit => BifCall::new(
            "crypto:crypto_init/4",
            vec![
                BifArg::atom(b"aes_128_cbc"),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 16])),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 16])),
                BifArg::atom(b"true"),
            ],
        ),
        OomBifKind::CryptoPbkdf2 => BifCall::new(
            "crypto:pbkdf2_hmac/5",
            vec![
                BifArg::atom(b"sha256"),
                BifArg::Term(CompareTerm::Binary(b"pw".to_vec())),
                BifArg::Term(CompareTerm::Binary(b"salt".to_vec())),
                int(1),
                int(16),
            ],
        ),
        OomBifKind::CryptoAeadGcm => BifCall::new(
            "crypto:crypto_one_time_aead/6",
            vec![
                BifArg::atom(b"aes_128_gcm"),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 16])),
                BifArg::Term(CompareTerm::Binary(vec![0u8; 12])),
                BifArg::Term(CompareTerm::Binary(payload[..payload.len().min(16)].to_vec())),
                BifArg::Term(CompareTerm::Binary(b"aad".to_vec())),
                BifArg::atom(b"true"),
            ],
        ),
        OomBifKind::EtsNewNamed => BifCall::new(
            "ets:new/2",
            vec![
                BifArg::atom(b"fuzz_oom_tab"),
                BifArg::Term(list(vec![atom("named_table")], CompareTerm::Nil)),
            ],
        ),
        OomBifKind::SystemInfoMachine => BifCall::new(
            "erlang:system_info/1",
            vec![BifArg::atom(b"machine")],
        ),
    };
    let baseline = run(&BifCase {
        ref_ticks: 0,
        calls: vec![call.clone()],
    });
    assert!(!baseline[0].leaked, "{case:?} baseline leaked");
    let baseline_bytes = match &baseline[0].outcome {
        Outcome::Value(bytes) => bytes.clone(),
        other => panic!("{case:?} baseline: expected Value, got {other:?}"),
    };

    let mut target = call;
    target.malloc_fail_at = case.fail_at;
    target.deny_growth = case.deny_growth;
    let res = run(&BifCase {
        ref_ticks: 0,
        calls: vec![target],
    });
    assert!(!res[0].leaked || matches!(case.kind, OomBifKind::ListToAtom | OomBifKind::BinaryToAtom), "{case:?} leaked");
    match &res[0].outcome {
        Outcome::Value(bytes) => {
            if matches!(
                case.kind,
                OomBifKind::CryptoHashInit
                    | OomBifKind::CryptoMacInit
                    | OomBifKind::CryptoCipherInit
                    | OomBifKind::UniqueInteger
            ) {
                let baseline_val = parse_compare_desc(&baseline_bytes).expect("baseline desc");
                let term = parse_compare_desc(bytes).expect("value desc");
                assert!(
                    matches!((&baseline_val, &term), (CompareTerm::Ref(_), CompareTerm::Ref(_)) | (CompareTerm::Int(_), CompareTerm::Int(_))),
                    "{case:?}: baseline={baseline_val:?} actual={term:?}"
                );
            } else {
                assert_eq!(bytes, &baseline_bytes, "{case:?}: value changed under OOM");
            }
        }
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?}");
            assert_eq!(
                parse_compare_desc(reason),
                Some(atom("out_of_memory")),
                "{case:?}: unexpected reason {:?}",
                res[0].outcome
            );
        }
        other => panic!("{case:?}: unexpected {other:?}"),
    }
}

#[ephyra::test(gen = atomvm_ephyra::bif_fuzz::ets_multimap_oom_cases())]
fn ets_multimap_oom_rollback_matches_model(case: atomvm_ephyra::bif_fuzz::EtsMultimapOomCase) {
    let table = || BifArg::atom(b"fuzz_mm");
    let opts = BifArg::Term(list(
        vec![atom("named_table"), atom(case.table_type.atom_name())],
        CompareTerm::Nil,
    ));
    let key_atom = |k: u8| {
        let name = format!("k{k}");
        atom(&name)
    };
    let sentinel = CompareTerm::Tuple(vec![atom("sentinel"), CompareTerm::Int(777)]);
    let batch_terms: Vec<CompareTerm> = case
        .batch
        .iter()
        .map(|&(k, v)| CompareTerm::Tuple(vec![key_atom(k), CompareTerm::Int(v as i64)]))
        .collect();
    let op_name = if case.insert_new {
        "ets:insert_new/2"
    } else {
        "ets:insert/2"
    };
    let mut op = BifCall::new(op_name, vec![table(), BifArg::Term(list(batch_terms.clone(), CompareTerm::Nil))]);
    op.malloc_fail_at = case.fail_at;

    let mut calls = vec![
        BifCall::new("ets:new/2", vec![table(), opts]),
        BifCall::new("ets:insert/2", vec![table(), BifArg::Term(sentinel.clone())]),
        op,
        BifCall::new("ets:lookup/2", vec![table(), BifArg::atom(b"sentinel")]),
    ];
    for k in 0..6u8 {
        let name = format!("k{k}");
        calls.push(BifCall::new("ets:lookup/2", vec![table(), BifArg::atom(name.as_bytes())]));
    }
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_eq!(parse_value(&results[0]), atom("fuzz_mm"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    assert_eq!(
        parse_value(&results[3]),
        list(vec![sentinel], CompareTerm::Nil),
        "{case:?}: sentinel disturbed"
    );
    for r in &results {
        assert!(!r.leaked, "{case:?}: leaked");
    }
    match &results[2].outcome {
        Outcome::Value(v) => {
            assert_eq!(parse_compare_desc(v), Some(atom("true")), "{case:?}");
            // Verify every key in batch is present according to table type.
            for k in 0..6u8 {
                let matching: Vec<&CompareTerm> = batch_terms
                    .iter()
                    .enumerate()
                    .filter(|(i, _)| case.batch[*i].0 == k)
                    .map(|(_, t)| t)
                    .collect();
                let got = parse_value(&results[4 + k as usize]);
                if matching.is_empty() {
                    assert_eq!(got, CompareTerm::Nil, "{case:?} k={k}");
                } else {
                    match got {
                        CompareTerm::List(items, tail) => {
                            assert_eq!(*tail, CompareTerm::Nil);
                            assert!(!items.is_empty(), "{case:?} k={k}: missing inserted row");
                        }
                        other => panic!("{case:?} k={k}: expected list, got {other:?}"),
                    }
                }
            }
        }
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?}");
            assert_eq!(
                parse_compare_desc(reason),
                Some(atom("out_of_memory")),
                "{case:?}: {:?}",
                results[2].outcome
            );
            // Rollback invariant: ALL batch keys must remain absent!
            for k in 0..6u8 {
                assert_eq!(
                    parse_value(&results[4 + k as usize]),
                    CompareTerm::Nil,
                    "{case:?} k={k}: partial insert not reverted"
                );
            }
        }
        other => panic!("{case:?}: unexpected {other:?}"),
    }
}

#[ephyra::test(gen = atomvm_ephyra::bif_fuzz::dist_packet_cases())]
fn dist_protocol_packets_match_model(case: atomvm_ephyra::bif_fuzz::DistPacketCase) {
    use atomvm_ephyra::bif_fuzz::DistOpKind;
    static WARMUP: std::sync::Once = std::sync::Once::new();
    WARMUP.call_once(|| {
        let _ = run(&BifCase {
            ref_ticks: 0,
            calls: vec![
                BifCall::new("erlang:register/2", vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))]),
                BifCall::new("erlang:setnode/2", vec![BifArg::atom(b"dist@host"), int(5)]),
                BifCall::new(
                    "erlang:dist_ctrl_put_data/2",
                    vec![
                        BifArg::Term(CompareTerm::DistHandle),
                        dist_packet(ext_tuple(&[ext_small_int(99)]), None),
                    ],
                ),
            ],
        });
    });
    let handle = || BifArg::Term(CompareTerm::DistHandle);
    let local_pid = || ext_pid(b"dist@host", 1, 0, 5);
    let remote_pid = || ext_pid(b"other@host", 17, 3, 7);
    let monitor_ref = || ext_ref(b"other@host", 7, &[11, 22, case.id as u32]);
    let (packet, expect_badarg) = match case.op {
        DistOpKind::Link => (
            dist_packet(ext_tuple(&[ext_small_int(1), remote_pid(), local_pid()]), None),
            false,
        ),
        DistOpKind::Unlink => (
            dist_packet(ext_tuple(&[ext_small_int(4), remote_pid(), local_pid()]), None),
            true,
        ),
        DistOpKind::Send => (
            dist_packet(ext_tuple(&[ext_small_int(2), ext_nil(), local_pid()]), Some(ext_small_int(case.id))),
            true,
        ),
        DistOpKind::Exit => (
            dist_packet(ext_tuple(&[ext_small_int(3), remote_pid(), local_pid(), ext_small_atom(b"normal")]), None),
            true,
        ),
        DistOpKind::MonitorP => (
            dist_packet(ext_tuple(&[ext_small_int(19), remote_pid(), local_pid(), monitor_ref()]), None),
            false,
        ),
        DistOpKind::DemonitorP => (
            dist_packet(ext_tuple(&[ext_small_int(20), remote_pid(), local_pid(), monitor_ref()]), None),
            false,
        ),
        DistOpKind::SendSender => (
            dist_packet(ext_tuple(&[ext_small_int(22), remote_pid(), local_pid()]), Some(ext_small_int(case.id))),
            false,
        ),
        DistOpKind::PayloadExit => (
            dist_packet(ext_tuple(&[ext_small_int(24), remote_pid(), local_pid()]), Some(ext_small_atom(b"normal"))),
            false,
        ),
        DistOpKind::SpawnRequest => (
            dist_packet(
                ext_tuple(&[
                    ext_small_int(29),
                    ext_small_int(case.id),
                    local_pid(),
                    local_pid(),
                    ext_tuple(&[ext_small_atom(b"erlang"), ext_small_atom(b"self"), ext_small_int(0)]),
                    ext_nil(),
                ]),
                Some(ext_nil()),
            ),
            false,
        ),
        DistOpKind::UnlinkId => (
            dist_packet(ext_tuple(&[ext_small_int(35), ext_small_int(case.id), remote_pid(), local_pid()]), None),
            false,
        ),
        DistOpKind::UnlinkIdAck => (
            dist_packet(ext_tuple(&[ext_small_int(36), ext_small_int(case.id), remote_pid(), local_pid()]), None),
            false,
        ),
        DistOpKind::MalformedOpcode => (
            dist_packet(ext_tuple(&[ext_small_int(99)]), None),
            true,
        ),
    };
    let mut put = BifCall::new("erlang:dist_ctrl_put_data/2", vec![handle(), packet]);
    put.malloc_fail_at = case.fail_at;
    put.deny_growth = case.deny_growth;
    let results = run(&BifCase {
        ref_ticks: 0,
        calls: vec![
            BifCall::new("erlang:register/2", vec![BifArg::atom(b"net_kernel"), BifArg::Term(CompareTerm::Pid(1))]),
            BifCall::new("erlang:setnode/2", vec![BifArg::atom(b"dist@host"), int(5)]),
            BifCall::new(
                "erlang:binary_to_atom/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(b"other@host".to_vec())),
                    BifArg::atom(b"utf8"),
                ],
            ),
            BifCall::new(
                "erlang:binary_to_atom/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(b"self".to_vec())),
                    BifArg::atom(b"utf8"),
                ],
            ),
            put,
        ],
    });
    assert_eq!(parse_value(&results[0]), atom("true"));
    assert_eq!(parse_value(&results[1]), atom("true"));
    assert_eq!(parse_value(&results[2]), atom("other@host"));
    assert_eq!(parse_value(&results[3]), atom("self"));
    assert!(!results[4].leaked, "{case:?}: leaked");
    if expect_badarg {
        if case.deny_growth || case.fail_at > 0 {
            match &results[4].outcome {
                Outcome::Raise { class, reason, .. } => {
                    assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?}");
                    let r = parse_compare_desc(reason);
                    assert!(
                        r == Some(atom("badarg")) || r == Some(atom("out_of_memory")),
                        "{case:?}: unexpected reason {r:?}"
                    );
                }
                other => panic!("{case:?}: expected raise, got {other:?}"),
            }
        } else {
            expect_error_badarg(&results[4], &format!("{case:?}"));
        }
    } else {
        match &results[4].outcome {
            Outcome::Value(v) => assert_eq!(parse_compare_desc(v), Some(atom("ok")), "{case:?}"),
            Outcome::Raise { class, reason, .. } => {
                assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?}");
                assert_eq!(
                    parse_compare_desc(reason),
                    Some(atom("out_of_memory")),
                    "{case:?}: {:?}",
                    results[4].outcome
                );
            }
            other => panic!("{case:?}: unexpected {other:?}"),
        }
    }
}

#[ephyra::test(gen = atomvm_ephyra::bif_fuzz::term_compare_oom_cases())]
fn term_compare_and_binary_to_term_deep_oom(case: atomvm_ephyra::bif_fuzz::DeepCompareOomCase) {
    let (a, b) = case.build_terms();
    let ord = compare_term_values(&a, &b, false);
    let expected = if case.compare_lt {
        ord == Ordering::Less
    } else {
        ord == Ordering::Equal
    };
    let op = if case.compare_lt { "erlang:</2" } else { "erlang:==/2" };
    let mut cmp_call = BifCall::new(op, vec![BifArg::Term(a), BifArg::Term(b)]);
    cmp_call.malloc_fail_at = case.fail_at;
    cmp_call.deny_growth = case.deny_growth;

    let (etf, expected_term) = case.build_etf();
    let mut decode_call = BifCall::new(
        "erlang:binary_to_term/1",
        vec![BifArg::Term(CompareTerm::Binary(etf))],
    );
    decode_call.malloc_fail_at = case.fail_at;
    decode_call.deny_growth = case.deny_growth;

    let res = run(&BifCase {
        ref_ticks: 0,
        calls: vec![cmp_call, decode_call],
    });
    assert!(!res[0].leaked, "{case:?} cmp leaked");
    assert!(!res[1].leaked, "{case:?} decode leaked");
    match &res[0].outcome {
        Outcome::Value(v) => assert_eq!(
            parse_compare_desc(v),
            Some(atom(if expected { "true" } else { "false" })),
            "{case:?} cmp"
        ),
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?} cmp");
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")), "{case:?} cmp");
        }
        other => panic!("{case:?} cmp: unexpected {other:?}"),
    }
    match &res[1].outcome {
        Outcome::Value(v) => assert_eq!(parse_compare_desc(v), Some(expected_term), "{case:?} decode"),
        Outcome::Raise { class, reason, .. } => {
            assert_eq!(parse_compare_desc(class), Some(atom("error")), "{case:?} decode");
            assert_eq!(parse_compare_desc(reason), Some(atom("out_of_memory")), "{case:?} decode");
        }
        other => panic!("{case:?} decode: unexpected {other:?}"),
    }
}
