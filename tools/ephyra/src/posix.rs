//! Sequences of calls of the NIFs of `posix_nifs.c`.

use crate::big::Big;
use crate::{encode_compare_desc, BifArg, CompareTerm};
use ephyra::{Gen, GenExt, Source};

/// Files and directories that are kept, `AVM_SHIM_POSIX_SLOTS` in the shim.
pub const SLOTS: u8 = 4;

const LIMIT: u8 = 1;
const REPEAT: u8 = 2;
const NO_SLOT: u8 = 0xFF;
const DESC_SLOT: u8 = 0xFE;
const DESC_SELF: u8 = 0xFD;

pub const ACCESS_FLAGS: [&str; 4] = ["o_rdonly", "o_wronly", "o_rdwr", "o_append"];
pub const OTHER_FLAGS: [&str; 13] = [
    "o_creat",
    "o_excl",
    "o_trunc",
    "o_directory",
    "o_nofollow",
    "o_cloexec",
    "o_sync",
    "o_noctty",
    "o_dsync",
    "o_rsync",
    "o_exec",
    "o_search",
    "o_tty_init",
];

/// Names in the directory of a test, that can be files, directories or fifos.
pub const PATHS: [&str; 11] = [
    "a", "b", "d", "e", "d/a", "d/b", "a/b", ".", "", "missing/a",
    "long-filename-that-uses-a-reference-counted-binary-even-with-a-short-temp-dir",
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Path {
    /// Index in `PATHS`
    Name(u8),
    DevNull,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PathForm {
    Binary,
    String,
    Iolist,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Op {
    Open { path: Path, flags: Vec<&'static str>, mode: Option<u16> },
    Close,
    Read(i64),
    Write(Vec<u8>),
    /// Offsets and lengths can have more than 64 bits
    Seek(i128, &'static str),
    Pread(i64, i128),
    Pwrite(Vec<u8>, i128),
    Fsync,
    Ftruncate(i128),
    Fstat,
    /// Selects the file and stops at once
    Select { write: bool },
    Tcgetattr,
    Tcflush(&'static str),
    Opendir(Path),
    /// Until the end of the directory
    Readdir,
    Closedir,
    Mkdir(Path, i64),
    Mkfifo(Path, i64),
    Rmdir(Path),
    Unlink(Path),
    Rename(Path, Path),
    Stat(Path),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Step {
    /// The file or directory that is used or opened
    pub slot: u8,
    /// The heap of the process cannot grow
    pub limit: bool,
    pub form: PathForm,
    pub op: Op,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PosixCase {
    pub steps: Vec<Step>,
}

enum Value {
    Slot,
    This,
    Term(BifArg),
}

fn atom(name: &str) -> Value {
    Value::Term(BifArg::atom(name.as_bytes()))
}

fn int(value: i128) -> Value {
    Value::Term(BifArg::int(Big::from_i128(value)))
}

fn binary(bytes: &[u8]) -> Value {
    Value::Term(BifArg::Term(CompareTerm::Binary(bytes.to_vec())))
}

fn list(items: Vec<CompareTerm>) -> CompareTerm {
    if items.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(items, Box::new(CompareTerm::Nil))
    }
}

impl Path {
    /// The path, for a test in the directory `root`.
    pub fn resolve(self, root: &str) -> String {
        match self {
            Path::Name(i) if PATHS[i as usize].is_empty() => String::new(),
            Path::Name(i) => format!("{root}/{}", PATHS[i as usize]),
            Path::DevNull => "/dev/null".to_string(),
        }
    }

    fn encode(self, root: &str, form: PathForm) -> Value {
        let path = self.resolve(root).into_bytes();
        let chars = |bytes: &[u8]| list(bytes.iter().map(|b| CompareTerm::Int(*b as i64)).collect());
        Value::Term(BifArg::Term(match form {
            PathForm::Binary => CompareTerm::Binary(path),
            PathForm::String => chars(&path),
            PathForm::Iolist => {
                let (start, end) = path.split_at(path.len() / 2);
                list(vec![CompareTerm::Binary(start.to_vec()), chars(end)])
            }
        }))
    }
}

fn encode_call(name: &str, flags: u8, slot: u8, step: &Step, args: &[Value], out: &mut Vec<u8>) {
    let name = format!("atomvm:posix_{name}/{}", args.len());
    out.push(name.len() as u8);
    out.extend_from_slice(name.as_bytes());
    out.extend_from_slice(&[flags | if step.limit { LIMIT } else { 0 }, slot, args.len() as u8]);
    for arg in args {
        match arg {
            Value::Slot => out.extend_from_slice(&[DESC_SLOT, step.slot]),
            Value::This => out.push(DESC_SELF),
            Value::Term(BifArg::Term(term)) => out.extend(encode_compare_desc(term)),
            Value::Term(term) => {
                if let BifArg::Big(value) = term {
                    crate::encode_bif_big(value, out);
                }
            }
        }
    }
}

/// The operations for the shim, in the directory `root`.
pub fn encode_posix_case(case: &PosixCase, root: &str) -> Vec<u8> {
    let mut out = Vec::new();
    for step in &case.steps {
        let path = |path: &Path| path.encode(root, step.form);
        let (name, args) = match &step.op {
            Op::Open { path: file, flags, mode } => {
                let flags = flags.iter().map(|f| CompareTerm::Atom(f.as_bytes().to_vec())).collect();
                let mut args = vec![path(file), Value::Term(BifArg::Term(list(flags)))];
                args.extend(mode.map(|mode| int(mode as i128)));
                ("open", args)
            }
            Op::Close => ("close", vec![Value::Slot]),
            Op::Read(count) => ("read", vec![Value::Slot, int(*count as i128)]),
            Op::Write(data) => ("write", vec![Value::Slot, binary(data)]),
            Op::Seek(offset, whence) => ("seek", vec![Value::Slot, int(*offset), atom(whence)]),
            Op::Pread(count, offset) => {
                ("pread", vec![Value::Slot, int(*count as i128), int(*offset)])
            }
            Op::Pwrite(data, offset) => ("pwrite", vec![Value::Slot, binary(data), int(*offset)]),
            Op::Fsync => ("fsync", vec![Value::Slot]),
            Op::Ftruncate(len) => ("ftruncate", vec![Value::Slot, int(*len)]),
            Op::Fstat => ("fstat", vec![Value::Slot]),
            Op::Select { write } => {
                let name = if *write { "select_write" } else { "select_read" };
                let args = [Value::Slot, Value::This, atom("undefined")];
                encode_call(name, 0, NO_SLOT, step, &args, &mut out);
                ("select_stop", vec![Value::Slot])
            }
            Op::Tcgetattr => ("tcgetattr", vec![Value::Slot]),
            Op::Tcflush(queue) => ("tcflush", vec![Value::Slot, atom(queue)]),
            Op::Opendir(dir) => ("opendir", vec![path(dir)]),
            Op::Readdir => {
                encode_call("readdir", REPEAT, step.slot, step, &[Value::Slot], &mut out);
                continue;
            }
            Op::Closedir => ("closedir", vec![Value::Slot]),
            Op::Mkdir(dir, mode) => ("mkdir", vec![path(dir), int(*mode as i128)]),
            Op::Mkfifo(file, mode) => ("mkfifo", vec![path(file), int(*mode as i128)]),
            Op::Rmdir(dir) => ("rmdir", vec![path(dir)]),
            Op::Unlink(file) => ("unlink", vec![path(file)]),
            Op::Rename(from, to) => ("rename", vec![path(from), path(to)]),
            Op::Stat(file) => ("stat", vec![path(file)]),
        };
        encode_call(name, 0, step.slot, step, &args, &mut out);
    }
    out
}

fn gen_path(g: &mut Source) -> Path {
    // Mostly a few names, so that they exist
    Path::Name(if g.bool_with(0.8) { g.int(0u8..=4) } else { g.int(0u8..PATHS.len() as u8) })
}

fn gen_mode(g: &mut Source) -> u16 {
    if g.bool_with(0.8) {
        0o755
    } else {
        g.int(0u16..=0o777)
    }
}

fn gen_data(g: &mut Source) -> Vec<u8> {
    // Binaries from 64 bytes on are not on the heap
    let len = if g.bool_with(0.8) { g.int(0usize..=12) } else { g.int(0usize..=100) };
    let first = g.int(0u8..=255);
    (0..len).map(|i| first.wrapping_add(i as u8)).collect()
}

fn gen_count(g: &mut Source) -> i64 {
    match g.index(10) {
        0 => -1,
        1 => 0,
        2 | 3 => g.int(60i64..=120),
        _ => g.int(1i64..=16),
    }
}

fn gen_offset(g: &mut Source) -> i128 {
    match g.index(12) {
        0 => -1,
        1 => i64::MAX as i128,
        2 => i64::MIN as i128,
        3 => 1 << 64,
        _ => g.int(0i64..=40) as i128,
    }
}

fn gen_op(g: &mut Source) -> Op {
    match g.index(34) {
        0..=7 => {
            let mut flags = vec![*g.pick(&ACCESS_FLAGS[..3])];
            if g.bool_with(0.2) {
                flags.push(g.pick(&ACCESS_FLAGS));
            }
            let mode = g.bool_with(0.7).then(|| gen_mode(g));
            if g.bool_with(0.6) {
                flags.push("o_creat");
            }
            if g.bool_with(0.3) {
                flags.push(g.pick(&OTHER_FLAGS));
            }
            let path = if g.index(12) == 0 { Path::DevNull } else { gen_path(g) };
            Op::Open { path, flags, mode }
        }
        8 | 9 => Op::Close,
        10..=12 => Op::Read(gen_count(g)),
        13..=15 => Op::Write(gen_data(g)),
        16 => {
            let whence = *g.pick(&["seek_set", "seek_cur", "seek_end", "seek_data"]);
            let offset = if g.bool_with(0.3) { -(g.int(0i64..=10) as i128) } else { gen_offset(g) };
            Op::Seek(offset, whence)
        }
        17 => Op::Pread(gen_count(g), gen_offset(g)),
        18 => Op::Pwrite(gen_data(g), gen_offset(g)),
        19 => Op::Fsync,
        20 => Op::Ftruncate(gen_offset(g)),
        21 => Op::Fstat,
        22 => Op::Select { write: g.bool_with(0.5) },
        23 => Op::Tcgetattr,
        24 => Op::Tcflush(g.pick(&["tciflush", "tcoflush", "tcioflush", "ok"])),
        25 => Op::Opendir(gen_path(g)),
        26 => Op::Readdir,
        27 => Op::Closedir,
        28 => Op::Mkdir(gen_path(g), if g.index(10) == 0 { -1 } else { gen_mode(g) as i64 }),
        29 => Op::Mkfifo(gen_path(g), if g.index(10) == 0 { -1 } else { gen_mode(g) as i64 }),
        30 => Op::Rmdir(gen_path(g)),
        31 => Op::Unlink(gen_path(g)),
        32 => Op::Rename(gen_path(g), gen_path(g)),
        _ => Op::Stat(gen_path(g)),
    }
}

pub fn posix_case_support(case: &PosixCase) -> bool {
    let in_range = |path: &Path| !matches!(path, Path::Name(i) if *i as usize >= PATHS.len());
    case.steps.len() <= 64
        && case.steps.iter().all(|step| {
            step.slot < SLOTS
                // The call would use an entry, that the next one does not return
                && !(step.limit && step.op == Op::Readdir)
                && match &step.op {
                    Op::Open { path, .. }
                    | Op::Opendir(path)
                    | Op::Mkdir(path, _)
                    | Op::Mkfifo(path, _)
                    | Op::Rmdir(path)
                    | Op::Unlink(path)
                    | Op::Stat(path) => in_range(path),
                    Op::Rename(from, to) => in_range(from) && in_range(to),
                    Op::Read(count) | Op::Pread(count, _) => *count <= 1024,
                    Op::Write(data) | Op::Pwrite(data, _) => data.len() <= 1024,
                    _ => true,
                }
        })
}

pub fn posix_case_metrics(case: &PosixCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("steps", case.steps.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_posix_case(case: &PosixCase) -> Vec<PosixCase> {
    let len = case.steps.len();
    let mut candidates = Vec::new();
    if len > 1 {
        candidates.push(PosixCase { steps: case.steps[..len / 2].to_vec() });
        candidates.push(PosixCase { steps: case.steps[len / 2..].to_vec() });
    }
    for i in 0..len {
        let mut steps = case.steps.clone();
        steps.remove(i);
        candidates.push(PosixCase { steps });
    }
    candidates
}

#[ephyra::generator(posix_case_support, metrics = posix_case_metrics)]
pub fn posix_cases() -> impl Gen<Value = PosixCase> {
    (|g: &mut Source| {
        let count = g.int(0usize..=40);
        let steps = (0..count)
            .map(|_| {
                let op = gen_op(g);
                Step {
                    slot: g.int(0u8..SLOTS),
                    limit: op != Op::Readdir && g.bool_with(0.08),
                    form: *g.pick(&[PathForm::Binary, PathForm::String, PathForm::Iolist]),
                    op,
                }
            })
            .collect();
        PosixCase { steps }
    })
    .with_shrink(shrink_posix_case)
}

// ---------------------------------------------------------------------------
// Additional generators for posix_extra.rs
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoStreamingExtraCase {
    Hash {
        algo: &'static str,
        chunks: Vec<Vec<u8>>,
        bad_update: bool,
    },
    Hmac {
        algo: &'static str,
        key: Vec<u8>,
        chunks: Vec<Vec<u8>>,
        trunc_len: Option<usize>,
        bad_update: bool,
    },
    AesCbc {
        key: Vec<u8>,
        iv: Vec<u8>,
        encrypt: bool,
        padding_none: bool,
        chunks: Vec<Vec<u8>>,
    },
}

pub fn crypto_streaming_extra_support(case: &CryptoStreamingExtraCase) -> bool {
    match case {
        CryptoStreamingExtraCase::Hash { chunks, .. } => {
            chunks.len() <= 6 && chunks.iter().all(|c| c.len() <= 128)
        }
        CryptoStreamingExtraCase::Hmac { key, chunks, .. } => {
            key.len() <= 128 && chunks.len() <= 6 && chunks.iter().all(|c| c.len() <= 128)
        }
        CryptoStreamingExtraCase::AesCbc {
            key, iv, chunks, ..
        } => {
            matches!(key.len(), 16 | 24 | 32)
                && iv.len() == 16
                && chunks.len() <= 4
                && chunks.iter().all(|c| c.len() <= 64)
        }
    }
}

pub fn crypto_streaming_extra_metrics(
    case: &CryptoStreamingExtraCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    let kind = match case {
        CryptoStreamingExtraCase::Hash { .. } => 1.0,
        CryptoStreamingExtraCase::Hmac { .. } => 2.0,
        CryptoStreamingExtraCase::AesCbc { .. } => 3.0,
    };
    vec![("kind", kind)]
}

#[ephyra::shrinker]
fn shrink_crypto_streaming_extra(case: &CryptoStreamingExtraCase) -> Vec<CryptoStreamingExtraCase> {
    let mut out = Vec::new();
    match case {
        CryptoStreamingExtraCase::Hash {
            algo,
            chunks,
            bad_update,
        } => {
            if chunks.len() > 1 {
                out.push(CryptoStreamingExtraCase::Hash {
                    algo,
                    chunks: chunks[..1].to_vec(),
                    bad_update: *bad_update,
                });
            }
        }
        CryptoStreamingExtraCase::Hmac {
            algo,
            key,
            chunks,
            trunc_len,
            bad_update,
        } => {
            if chunks.len() > 1 {
                out.push(CryptoStreamingExtraCase::Hmac {
                    algo,
                    key: key.clone(),
                    chunks: chunks[..1].to_vec(),
                    trunc_len: *trunc_len,
                    bad_update: *bad_update,
                });
            }
        }
        CryptoStreamingExtraCase::AesCbc {
            key,
            iv,
            encrypt,
            padding_none,
            chunks,
        } => {
            if chunks.len() > 1 {
                out.push(CryptoStreamingExtraCase::AesCbc {
                    key: key.clone(),
                    iv: iv.clone(),
                    encrypt: *encrypt,
                    padding_none: *padding_none,
                    chunks: chunks[..1].to_vec(),
                });
            }
        }
    }
    out
}

fn gen_bytes_patterned(g: &mut Source, min_len: usize, max_len: usize) -> Vec<u8> {
    let len = g.int(min_len..=max_len);
    let seed = g.int(0u8..=255);
    (0..len)
        .map(|i| seed.wrapping_add((i * 41 + 13) as u8))
        .collect()
}

#[ephyra::generator(crypto_streaming_extra_support, metrics = crypto_streaming_extra_metrics)]
pub fn crypto_streaming_extra_cases() -> impl Gen<Value = CryptoStreamingExtraCase> {
    (|g: &mut Source| match g.index(3) {
        0 => {
            let algo = *g.pick(&["md5", "sha", "sha256", "sha384", "sha512"]);
            let count = g.int(0usize..=4);
            let chunks = (0..count).map(|_| gen_bytes_patterned(g, 0, 48)).collect();
            CryptoStreamingExtraCase::Hash {
                algo,
                chunks,
                bad_update: g.bool_with(0.15),
            }
        }
        1 => {
            let algo = *g.pick(&["md5", "sha", "sha256", "sha384", "sha512"]);
            let key = gen_bytes_patterned(g, 1, 48);
            let count = g.int(0usize..=4);
            let chunks = (0..count).map(|_| gen_bytes_patterned(g, 0, 48)).collect();
            let trunc_len = if g.bool_with(0.5) {
                Some(g.int(1usize..=20))
            } else {
                None
            };
            CryptoStreamingExtraCase::Hmac {
                algo,
                key,
                chunks,
                trunc_len,
                bad_update: g.bool_with(0.15),
            }
        }
        _ => {
            let key_len = *g.pick(&[16usize, 24, 32]);
            let key = gen_bytes_patterned(g, key_len, key_len);
            let iv = gen_bytes_patterned(g, 16, 16);
            let padding_none = g.bool_with(0.5);
            let count = g.int(1usize..=3);
            let chunks = (0..count)
                .map(|_| {
                    let len = if padding_none && g.bool_with(0.7) {
                        *g.pick(&[0usize, 16, 32])
                    } else {
                        g.int(0usize..=35)
                    };
                    let seed = g.int(0u8..=255);
                    (0..len)
                        .map(|i| seed.wrapping_add((i * 17 + 5) as u8))
                        .collect()
                })
                .collect();
            CryptoStreamingExtraCase::AesCbc {
                key,
                iv,
                encrypt: g.bool_with(0.5),
                padding_none,
                chunks,
            }
        }
    })
    .with_shrink(shrink_crypto_streaming_extra)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PosixTtyCase {
    pub when: &'static str,
    pub raw: Option<bool>,
    pub data_bits: Option<i64>,
    pub stop_bits: Option<i64>,
    pub parity: Option<&'static str>,
    pub flow_control: Option<&'static str>,
    pub ispeed: Option<i64>,
    pub ospeed: Option<i64>,
    pub flush: &'static str,
}

pub fn posix_tty_support(case: &PosixTtyCase) -> bool {
    matches!(case.when, "tcsanow" | "tcsadrain" | "tcsaflush" | "bad")
        && matches!(case.flush, "tciflush" | "tcoflush" | "tcioflush" | "bad")
}

pub fn posix_tty_metrics(case: &PosixTtyCase, _size: usize) -> Vec<(&'static str, f64)> {
    let fields = u8::from(case.raw.is_some())
        + u8::from(case.data_bits.is_some())
        + u8::from(case.stop_bits.is_some())
        + u8::from(case.parity.is_some())
        + u8::from(case.flow_control.is_some())
        + u8::from(case.ispeed.is_some())
        + u8::from(case.ospeed.is_some());
    vec![("fields", fields as f64)]
}

#[ephyra::shrinker]
fn shrink_posix_tty(case: &PosixTtyCase) -> Vec<PosixTtyCase> {
    let mut out = Vec::new();
    if case.raw.is_some() {
        out.push(PosixTtyCase { raw: None, ..*case });
    }
    if case.data_bits.is_some() {
        out.push(PosixTtyCase {
            data_bits: None,
            ..*case
        });
    }
    if case.ispeed.is_some() {
        out.push(PosixTtyCase {
            ispeed: None,
            ..*case
        });
    }
    out
}

#[ephyra::generator(posix_tty_support, metrics = posix_tty_metrics)]
pub fn posix_tty_cases() -> impl Gen<Value = PosixTtyCase> {
    (|g: &mut Source| {
        let bauds = [
            0i64, 50, 75, 110, 134, 150, 200, 300, 600, 1200, 1800, 2400, 4800, 9600, 19200, 38400,
            57600, 115200, 230400, -1,
        ];
        PosixTtyCase {
            when: *g.pick(&["tcsanow", "tcsadrain", "tcsaflush", "bad"]),
            raw: g.bool_with(0.3).then(|| g.bool_with(0.5)),
            data_bits: g.bool_with(0.4).then(|| *g.pick(&[5i64, 6, 7, 8, 9])),
            stop_bits: g.bool_with(0.4).then(|| *g.pick(&[1i64, 2, 3])),
            parity: g
                .bool_with(0.4)
                .then(|| *g.pick(&["none", "even", "odd", "bad"])),
            flow_control: g
                .bool_with(0.3)
                .then(|| *g.pick(&["none", "hardware", "software", "bad"])),
            ispeed: g.bool_with(0.4).then(|| *g.pick(&bauds)),
            ospeed: g.bool_with(0.4).then(|| *g.pick(&bauds)),
            flush: *g.pick(&["tciflush", "tcoflush", "tcioflush", "bad"]),
        }
    })
    .with_shrink(shrink_posix_tty)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PosixExtraOpCase {
    Kill { pid_kind: u8, sig: i64 },
    ClockSettime { clock_valid: bool, nsec: i64 },
    SubprocessMissing { path: Vec<u8> },
    OpenMissing { fail_at: u16 },
    ReadEof { is_pread: bool, fail_at: u16 },
    ReaddirEmpty { fail_at: u16 },
}

pub fn posix_extra_op_support(case: &PosixExtraOpCase) -> bool {
    match case {
        PosixExtraOpCase::Kill { pid_kind, .. } => *pid_kind <= 3,
        PosixExtraOpCase::SubprocessMissing { path } => !path.is_empty() && path.len() <= 64,
        PosixExtraOpCase::OpenMissing { fail_at }
        | PosixExtraOpCase::ReadEof { fail_at, .. }
        | PosixExtraOpCase::ReaddirEmpty { fail_at } => *fail_at <= 12,
        PosixExtraOpCase::ClockSettime { .. } => true,
    }
}

pub fn posix_extra_op_metrics(case: &PosixExtraOpCase, _size: usize) -> Vec<(&'static str, f64)> {
    let kind = match case {
        PosixExtraOpCase::Kill { .. } => 1.0,
        PosixExtraOpCase::ClockSettime { .. } => 2.0,
        PosixExtraOpCase::SubprocessMissing { .. } => 3.0,
        PosixExtraOpCase::OpenMissing { .. } => 4.0,
        PosixExtraOpCase::ReadEof { .. } => 5.0,
        PosixExtraOpCase::ReaddirEmpty { .. } => 6.0,
    };
    vec![("kind", kind)]
}

#[ephyra::shrinker]
fn shrink_posix_extra_op(case: &PosixExtraOpCase) -> Vec<PosixExtraOpCase> {
    let mut out = Vec::new();
    match case {
        PosixExtraOpCase::OpenMissing { fail_at } if *fail_at > 0 => {
            out.push(PosixExtraOpCase::OpenMissing {
                fail_at: fail_at - 1,
            });
        }
        PosixExtraOpCase::ReadEof { is_pread, fail_at } if *fail_at > 0 => {
            out.push(PosixExtraOpCase::ReadEof {
                is_pread: *is_pread,
                fail_at: fail_at - 1,
            });
        }
        PosixExtraOpCase::ReaddirEmpty { fail_at } if *fail_at > 0 => {
            out.push(PosixExtraOpCase::ReaddirEmpty {
                fail_at: fail_at - 1,
            });
        }
        _ => {}
    }
    out
}

#[ephyra::generator(posix_extra_op_support, metrics = posix_extra_op_metrics)]
pub fn posix_extra_op_cases() -> impl Gen<Value = PosixExtraOpCase> {
    (|g: &mut Source| match g.index(6) {
        0 => PosixExtraOpCase::Kill {
            pid_kind: g.int(0u8..=3),
            sig: *g.pick(&[-1i64, 0, 1 << 40]),
        },
        1 => PosixExtraOpCase::ClockSettime {
            clock_valid: g.bool_with(0.7),
            nsec: *g.pick(&[-1i64, 1_000_000_000, 2_000_000_000]),
        },
        2 => PosixExtraOpCase::SubprocessMissing {
            path: b"/no/such/ephyra-bin".to_vec(),
        },
        3 => PosixExtraOpCase::OpenMissing {
            fail_at: g.int(0u16..=8),
        },
        4 => PosixExtraOpCase::ReadEof {
            is_pread: g.bool_with(0.5),
            fail_at: g.int(0u16..=8),
        },
        _ => PosixExtraOpCase::ReaddirEmpty {
            fail_at: g.int(0u16..=8),
        },
    })
    .with_shrink(shrink_posix_extra_op)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SocketEdgeOpCase {
    OpenPair {
        tcp: bool,
        fail_at: u16,
    },
    UdpRecvOom {
        from: bool,
        payload: Vec<u8>,
        fail_at: u16,
    },
    SelectOom {
        write: bool,
        fail_at: u16,
    },
    ClosedConnect,
}

pub fn socket_edge_op_support(case: &SocketEdgeOpCase) -> bool {
    match case {
        SocketEdgeOpCase::OpenPair { fail_at, .. }
        | SocketEdgeOpCase::SelectOom { fail_at, .. } => *fail_at <= 12,
        SocketEdgeOpCase::UdpRecvOom {
            payload, fail_at, ..
        } => payload.len() <= 64 && *fail_at <= 12,
        SocketEdgeOpCase::ClosedConnect => true,
    }
}

pub fn socket_edge_op_metrics(case: &SocketEdgeOpCase, _size: usize) -> Vec<(&'static str, f64)> {
    let kind = match case {
        SocketEdgeOpCase::OpenPair { .. } => 1.0,
        SocketEdgeOpCase::UdpRecvOom { .. } => 2.0,
        SocketEdgeOpCase::SelectOom { .. } => 3.0,
        SocketEdgeOpCase::ClosedConnect => 4.0,
    };
    vec![("kind", kind)]
}

#[ephyra::shrinker]
fn shrink_socket_edge_op(case: &SocketEdgeOpCase) -> Vec<SocketEdgeOpCase> {
    let mut out = Vec::new();
    match case {
        SocketEdgeOpCase::UdpRecvOom {
            from,
            payload,
            fail_at,
        } if payload.len() > 1 => {
            out.push(SocketEdgeOpCase::UdpRecvOom {
                from: *from,
                payload: payload[..1].to_vec(),
                fail_at: *fail_at,
            });
        }
        _ => {}
    }
    out
}

#[ephyra::generator(socket_edge_op_support, metrics = socket_edge_op_metrics)]
pub fn socket_edge_op_cases() -> impl Gen<Value = SocketEdgeOpCase> {
    (|g: &mut Source| match g.index(4) {
        0 => SocketEdgeOpCase::OpenPair {
            tcp: g.bool_with(0.5),
            fail_at: g.int(0u16..=8),
        },
        1 => SocketEdgeOpCase::UdpRecvOom {
            from: g.bool_with(0.5),
            payload: gen_bytes_patterned(g, 1, 16),
            fail_at: g.int(0u16..=6),
        },
        2 => SocketEdgeOpCase::SelectOom {
            write: g.bool_with(0.5),
            fail_at: g.int(0u16..=6),
        },
        _ => SocketEdgeOpCase::ClosedConnect,
    })
    .with_shrink(shrink_socket_edge_op)
}
