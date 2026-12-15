//! Rust bridge and Ephyra generators for testing AtomVM's C code.
//!
//! The C entry points in `ffi` are implemented by `csrc/avm_shim.c`, which is
//! compiled with ASan/UBSan (and optional clang coverage) together with
//! AtomVM's host libraries by `build.rs`.
//!
//! Keep all generators in this crate, marked with `#[ephyra::generator]`, so
//! `ephyra check` can verify their support, shrinkers and mutators.

use ephyra::{Gen, GenExt, Source};

pub mod ffi {
    unsafe extern "C" {
        pub fn avm_shim_bitstring_copy_bits(
            dst: *mut u8,
            bits_offset: usize,
            src: *const u8,
            bits_count: usize,
        );
        pub fn avm_shim_bitstring_copy_bits_from(
            dst: *mut u8,
            src: *const u8,
            src_offset: usize,
            bits_count: usize,
        );
        pub fn avm_shim_unicode_utf8_decode(
            buf: *const u8,
            len: usize,
            c: *mut u32,
            out_size: *mut usize,
        ) -> i32;
        pub fn avm_shim_unicode_is_valid_utf8_buf(buf: *const u8, len: usize) -> bool;
    }
}

/// Number of bytes needed to hold `bits` bits.
#[inline]
pub fn bits_to_bytes(bits: usize) -> usize {
    (bits + 7) / 8
}

fn draw_edge_usize(g: &mut Source, max: usize) -> usize {
    if g.bool_with(0.5) {
        g.int(0usize..=max)
    } else {
        let edges = [0, 1, max.saturating_sub(1), max];
        edges[g.index(edges.len())]
    }
}

fn draw_bytes(g: &mut Source, len: usize) -> Vec<u8> {
    (0..len).map(|_| g.int(0u8..=255)).collect()
}

// ---------------------------------------------------------------------------
// bitstring_copy_bits
// ---------------------------------------------------------------------------

/// Input for `bitstring_copy_bits`: copy `bits_count` bits from the start of
/// `src` into `dst` at bit offset `bits_offset`, preserving the other bits of
/// `dst`.
///
/// Valid by construction: `src` and `dst` have exactly the bytes required for
/// the copy, with no slack that could hide an out-of-bounds read or write.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CopyBitsCase {
    pub bits_offset: usize,
    pub bits_count: usize,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl CopyBitsCase {
    pub fn size(&self) -> u64 {
        (self.bits_offset + self.bits_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn copy_bits_case_support(case: &CopyBitsCase) -> bool {
    case.bits_offset <= 63
        && case.bits_count <= 128
        && case.src.len() == bits_to_bytes(case.bits_count)
        && case.dst.len() == bits_to_bytes(case.bits_offset + case.bits_count)
}

pub fn copy_bits_case_metrics(case: &CopyBitsCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("bits_offset", case.bits_offset as f64),
        ("bits_count", case.bits_count as f64),
        ("src_len", case.src.len() as f64),
        ("dst_len", case.dst.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_copy_bits_case(case: &CopyBitsCase) -> Vec<CopyBitsCase> {
    let mut out = Vec::new();
    if case.bits_offset > 0 {
        out.push(CopyBitsCase {
            bits_offset: 0,
            bits_count: case.bits_count,
            src: case.src.clone(),
            dst: case.dst[..bits_to_bytes(case.bits_count)].to_vec(),
        });
        if case.bits_offset > 1 {
            let half = case.bits_offset / 2;
            out.push(CopyBitsCase {
                bits_offset: half,
                bits_count: case.bits_count,
                src: case.src.clone(),
                dst: case.dst[..bits_to_bytes(half + case.bits_count)].to_vec(),
            });
        }
    }
    if case.bits_count > 0 {
        out.push(CopyBitsCase {
            bits_offset: case.bits_offset,
            bits_count: 0,
            src: Vec::new(),
            dst: case.dst[..bits_to_bytes(case.bits_offset)].to_vec(),
        });
        if case.bits_count > 1 {
            let half = case.bits_count / 2;
            out.push(CopyBitsCase {
                bits_offset: case.bits_offset,
                bits_count: half,
                src: case.src[..bits_to_bytes(half)].to_vec(),
                dst: case.dst[..bits_to_bytes(case.bits_offset + half)].to_vec(),
            });
        }
    }
    out
}

#[ephyra::generator(
    copy_bits_case_support,
    metrics = copy_bits_case_metrics
)]
pub fn copy_bits_cases() -> impl Gen<Value = CopyBitsCase> {
    (|g: &mut Source| {
        let bits_offset = draw_edge_usize(g, 63);
        let bits_count = draw_edge_usize(g, 128);
        let src = draw_bytes(g, bits_to_bytes(bits_count));
        let dst = draw_bytes(g, bits_to_bytes(bits_offset + bits_count));
        CopyBitsCase {
            bits_offset,
            bits_count,
            src,
            dst,
        }
    })
    .with_shrink(shrink_copy_bits_case)
}

// ---------------------------------------------------------------------------
// bitstring_copy_bits_from
// ---------------------------------------------------------------------------

/// Input for `bitstring_copy_bits_from`: copy `bits_count` bits from
/// `src[src_offset..]` into a zeroed `dst`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CopyBitsFromCase {
    pub src_offset: usize,
    pub bits_count: usize,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl CopyBitsFromCase {
    pub fn size(&self) -> u64 {
        (self.src_offset + self.bits_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn copy_bits_from_case_support(case: &CopyBitsFromCase) -> bool {
    case.src_offset <= 63
        && case.bits_count <= 128
        && case.src.len() == bits_to_bytes(case.src_offset + case.bits_count)
        && case.dst.len() == bits_to_bytes(case.bits_count)
        && case.dst.iter().all(|&b| b == 0)
}

pub fn copy_bits_from_case_metrics(
    case: &CopyBitsFromCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("src_offset", case.src_offset as f64),
        ("bits_count", case.bits_count as f64),
        ("src_len", case.src.len() as f64),
        ("dst_len", case.dst.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_copy_bits_from_case(case: &CopyBitsFromCase) -> Vec<CopyBitsFromCase> {
    let mut out = Vec::new();
    if case.src_offset > 0 {
        out.push(CopyBitsFromCase {
            src_offset: 0,
            bits_count: case.bits_count,
            src: case.src[..bits_to_bytes(case.bits_count)].to_vec(),
            dst: case.dst.clone(),
        });
        if case.src_offset > 1 {
            let half = case.src_offset / 2;
            out.push(CopyBitsFromCase {
                src_offset: half,
                bits_count: case.bits_count,
                src: case.src[..bits_to_bytes(half + case.bits_count)].to_vec(),
                dst: case.dst.clone(),
            });
        }
    }
    if case.bits_count > 0 {
        out.push(CopyBitsFromCase {
            src_offset: case.src_offset,
            bits_count: 0,
            src: case.src[..bits_to_bytes(case.src_offset)].to_vec(),
            dst: Vec::new(),
        });
        if case.bits_count > 1 {
            let half = case.bits_count / 2;
            out.push(CopyBitsFromCase {
                src_offset: case.src_offset,
                bits_count: half,
                src: case.src[..bits_to_bytes(case.src_offset + half)].to_vec(),
                dst: case.dst[..bits_to_bytes(half)].to_vec(),
            });
        }
    }
    out
}

#[ephyra::generator(
    copy_bits_from_case_support,
    metrics = copy_bits_from_case_metrics
)]
pub fn copy_bits_from_cases() -> impl Gen<Value = CopyBitsFromCase> {
    (|g: &mut Source| {
        let src_offset = draw_edge_usize(g, 63);
        let bits_count = draw_edge_usize(g, 128);
        let src = draw_bytes(g, bits_to_bytes(src_offset + bits_count));
        let dst = vec![0u8; bits_to_bytes(bits_count)];
        CopyBitsFromCase {
            src_offset,
            bits_count,
            src,
            dst,
        }
    })
    .with_shrink(shrink_copy_bits_from_case)
}

// ---------------------------------------------------------------------------
// UTF-8 decode / validation
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Utf8DecodeResult {
    Success,
    Fail,
    Incomplete,
}

impl Utf8DecodeResult {
    pub fn from_raw(raw: i32) -> Self {
        match raw {
            0 => Self::Success,
            1 => Self::Fail,
            2 => Self::Incomplete,
            other => panic!("unknown UnicodeTransformDecodeResult: {other}"),
        }
    }
}

/// Generate byte sequences biased toward valid UTF-8, with a fifth of the
/// inputs drawn from arbitrary/interesting bytes to exercise failure paths.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Utf8Case {
    pub bytes: Vec<u8>,
}

#[ephyra::generator]
pub fn utf8_case_support(case: &Utf8Case) -> bool {
    case.bytes.len() <= 24
}

pub fn utf8_case_metrics(case: &Utf8Case, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        (
            "valid",
            f64::from(u8::from(std::str::from_utf8(&case.bytes).is_ok())),
        ),
    ]
}

#[ephyra::shrinker]
fn shrink_utf8_case(case: &Utf8Case) -> Vec<Utf8Case> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(Utf8Case { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(Utf8Case {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(Utf8Case {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

fn push_char(bytes: &mut Vec<u8>, codepoint: u32) {
    let ch = char::from_u32(codepoint).expect("generator draws valid scalar values");
    let mut buf = [0u8; 4];
    bytes.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
}

const INTERESTING_BYTES: [u8; 16] = [
    0x00, 0x01, 0x7F, 0x80, 0xBF, 0xC0, 0xC2, 0xDF, 0xE0, 0xED, 0xEF, 0xF0, 0xF4, 0xF5, 0xFE, 0xFF,
];

#[ephyra::generator(utf8_case_support, metrics = utf8_case_metrics)]
pub fn utf8_cases() -> impl Gen<Value = Utf8Case> {
    (|g: &mut Source| {
        let mut bytes = Vec::new();
        match g.index(6) {
            0 => {
                let count = g.int(0usize..=12);
                for _ in 0..count {
                    bytes.push(g.int(0x20u8..=0x7E));
                }
            }
            1 => {
                let count = g.int(0usize..=6);
                for _ in 0..count {
                    push_char(&mut bytes, g.int(0u32..=0x7FF));
                }
            }
            2 => {
                let count = g.int(0usize..=4);
                for _ in 0..count {
                    let codepoint = if g.bool_with(0.5) {
                        g.int(0x800u32..=0xD7FF)
                    } else {
                        g.int(0xE000u32..=0xFFFF)
                    };
                    push_char(&mut bytes, codepoint);
                }
            }
            3 => {
                let count = g.int(0usize..=2);
                for _ in 0..count {
                    push_char(&mut bytes, g.int(0x10000u32..=0x10FFFF));
                }
            }
            4 => {
                let count = g.int(0usize..=16);
                for _ in 0..count {
                    if g.bool_with(0.5) {
                        bytes.push(*g.pick(&INTERESTING_BYTES));
                    } else {
                        bytes.push(g.int(0u8..=255));
                    }
                }
            }
            _ => {
                let count = g.int(1usize..=8);
                for _ in 0..count {
                    let codepoint = if g.bool_with(0.5) {
                        g.int(0u32..=0x7F)
                    } else if g.bool_with(0.5) {
                        g.int(0x80u32..=0x7FF)
                    } else if g.bool_with(0.5) {
                        g.int(0x800u32..=0xD7FF)
                    } else {
                        g.int(0xE000u32..=0xFFFF)
                    };
                    push_char(&mut bytes, codepoint);
                }
            }
        }
        Utf8Case { bytes }
    })
    .with_shrink(shrink_utf8_case)
}
