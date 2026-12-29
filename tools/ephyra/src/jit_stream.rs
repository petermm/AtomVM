//! Generated operation sequences for `jit_stream_mmap` NIFs.

use ephyra::{Gen, GenExt, Source};

pub const SLOTS: u8 = 4;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum JitStreamOp {
    New { slot: u8, size: i64, limit: bool },
    NewBadArg { slot: u8 },
    Append { slot: u8, bytes: Vec<u8> },
    AppendBadTarget { slot: u8 },
    AppendBadData { slot: u8 },
    Replace { slot: u8, offset: i64, bytes: Vec<u8> },
    ReplaceBadTarget { slot: u8 },
    Read { slot: u8, offset: i64, len: i64, limit: bool },
    ReadBadTarget { slot: u8 },
    Offset { slot: u8 },
    OffsetBadTarget { slot: u8 },
    Flush { slot: u8 },
    FlushBadTarget { slot: u8 },
    StreamModule,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct JitStreamCase {
    pub ops: Vec<JitStreamOp>,
}

pub fn jit_stream_case_support(case: &JitStreamCase) -> bool {
    !case.ops.is_empty()
        && case.ops.len() <= 48
        && case.ops.iter().all(|op| match op {
            JitStreamOp::New { slot, size, .. } => *slot < SLOTS && *size <= 4096,
            JitStreamOp::Append { slot, bytes } => *slot < SLOTS && bytes.len() <= 512,
            JitStreamOp::Replace { slot, bytes, .. } => *slot < SLOTS && bytes.len() <= 512,
            JitStreamOp::Read { slot, len, .. } => *slot < SLOTS && *len <= 8192,
            JitStreamOp::NewBadArg { slot }
            | JitStreamOp::AppendBadTarget { slot }
            | JitStreamOp::AppendBadData { slot }
            | JitStreamOp::ReplaceBadTarget { slot }
            | JitStreamOp::ReadBadTarget { slot }
            | JitStreamOp::Offset { slot }
            | JitStreamOp::OffsetBadTarget { slot }
            | JitStreamOp::Flush { slot }
            | JitStreamOp::FlushBadTarget { slot } => *slot < SLOTS,
            JitStreamOp::StreamModule => true,
        })
}

pub fn jit_stream_case_metrics(case: &JitStreamCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_jit_stream_case(case: &JitStreamCase) -> Vec<JitStreamCase> {
    let mut out = Vec::new();
    let len = case.ops.len();
    if len > 1 {
        out.push(JitStreamCase {
            ops: case.ops[..len / 2].to_vec(),
        });
        out.push(JitStreamCase {
            ops: case.ops[len / 2..].to_vec(),
        });
        for i in 0..len {
            let mut ops = case.ops.clone();
            ops.remove(i);
            out.push(JitStreamCase { ops });
        }
    }
    out
}

#[ephyra::generator(jit_stream_case_support, metrics = jit_stream_case_metrics)]
pub fn jit_stream_cases() -> impl Gen<Value = JitStreamCase> {
    (|g: &mut Source| {
        let count = g.int(1usize..=28);
        let mut ops = Vec::with_capacity(count);
        // Seed slot 0 often so stateful append/replace/read/flush paths get deep coverage.
        if g.bool_with(0.8) {
            let size = *g.pick(&[0i64, 16, 64, 256, 512]);
            ops.push(JitStreamOp::New {
                slot: 0,
                size,
                limit: false,
            });
        }
        while ops.len() < count {
            let slot = g.int(0u8..SLOTS);
            let op = match g.index(20) {
                0..=2 => {
                    let size = match g.index(8) {
                        0 => -1,
                        1 => 0,
                        2 => 16,
                        3 => 64,
                        4 => 256,
                        5 => 512,
                        6 => -1024,
                        _ => 128,
                    };
                    JitStreamOp::New {
                        slot,
                        size,
                        limit: g.bool_with(0.15),
                    }
                }
                3 => JitStreamOp::NewBadArg { slot },
                4..=7 => {
                    let len = match g.index(6) {
                        0 => 0,
                        1 => 1,
                        2 => g.int(2usize..=16),
                        3 => g.int(17usize..=64),
                        4 => g.int(65usize..=160),
                        _ => g.int(1usize..=8),
                    };
                    let seed = g.int(0u8..=255);
                    let bytes = (0..len)
                        .map(|i| seed.wrapping_add((i * 29 + 7) as u8))
                        .collect();
                    JitStreamOp::Append { slot, bytes }
                }
                8 => JitStreamOp::AppendBadTarget { slot },
                9 => JitStreamOp::AppendBadData { slot },
                10..=12 => {
                    let offset = match g.index(6) {
                        0 => -1,
                        1 => 0,
                        2 => 1,
                        3 => g.int(0i64..=32),
                        4 => 500,
                        _ => g.int(-4i64..=12),
                    };
                    let len = g.int(0usize..=16);
                    let seed = g.int(0u8..=255);
                    let bytes = (0..len)
                        .map(|i| seed.wrapping_add((i * 13 + 3) as u8))
                        .collect();
                    JitStreamOp::Replace {
                        slot,
                        offset,
                        bytes,
                    }
                }
                13 => JitStreamOp::ReplaceBadTarget { slot },
                14..=16 => {
                    let offset = match g.index(6) {
                        0 => -1,
                        1 => 0,
                        2 => g.int(0i64..=16),
                        3 => 300,
                        _ => g.int(0i64..=8),
                    };
                    let len = match g.index(7) {
                        0 => -1,
                        1 => 0,
                        2 => 1,
                        3 => g.int(1i64..=32),
                        4 => 512,
                        5 => 4096,
                        _ => g.int(1i64..=8),
                    };
                    JitStreamOp::Read {
                        slot,
                        offset,
                        len,
                        limit: g.bool_with(0.15),
                    }
                }
                17 => JitStreamOp::ReadBadTarget { slot },
                18 => match g.index(4) {
                    0 => JitStreamOp::Offset { slot },
                    1 => JitStreamOp::OffsetBadTarget { slot },
                    2 => JitStreamOp::Flush { slot },
                    _ => JitStreamOp::FlushBadTarget { slot },
                },
                _ => JitStreamOp::StreamModule,
            };
            ops.push(op);
        }
        JitStreamCase { ops }
    })
    .with_shrink(shrink_jit_stream_case)
}
