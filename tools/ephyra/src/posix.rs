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
pub const OTHER_FLAGS: [&str; 7] = [
    "o_creat",
    "o_excl",
    "o_trunc",
    "o_directory",
    "o_nofollow",
    "o_cloexec",
    "o_sync",
];

/// Names in the directory of a test, that can be files, directories or fifos.
pub const PATHS: [&str; 10] = ["a", "b", "d", "e", "d/a", "d/b", "a/b", ".", "", "missing/a"];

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
