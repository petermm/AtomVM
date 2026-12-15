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
        pub fn avm_shim_bitstring_copy_bits_incomplete_bytes(
            dst: *mut u8,
            bits_offset: usize,
            src: *const u8,
            bits_count: usize,
        );
        pub fn avm_shim_bitstring_extract_any_integer(
            src: *const u8,
            offset: usize,
            n: usize,
            bs_flags: i32,
            out: *mut u64,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_any_integer(
            dst: *mut u8,
            offset: usize,
            value: i64,
            n: usize,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_utf8_encode(c: u32, buf: *mut u8, out_size: *mut usize) -> bool;
        pub fn avm_shim_bitstring_utf16_encode(
            c: u32,
            buf: *mut u8,
            bs_flags: i32,
            out_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_utf16_decode(
            buf: *const u8,
            len: usize,
            c: *mut i32,
            out_size: *mut usize,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_utf32_encode(c: u32, buf: *mut u8, bs_flags: i32) -> bool;
        pub fn avm_shim_bitstring_utf32_decode(
            buf: *const u8,
            len: usize,
            c: *mut i32,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_unicode_utf8_decode(
            buf: *const u8,
            len: usize,
            c: *mut u32,
            out_size: *mut usize,
        ) -> i32;
        pub fn avm_shim_unicode_is_valid_utf8_buf(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_unicode_buf_utf8_len(buf: *const u8, len: usize) -> usize;
        pub fn avm_shim_unicode_buf_is_ascii(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_unicode_latin1_buf_size_as_utf8(buf: *const u8, len: usize) -> usize;
        pub fn avm_shim_intn_cmpu(a: *const u32, a_len: usize, b: *const u32, b_len: usize) -> i32;
        pub fn avm_shim_intn_cmp(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
        ) -> i32;
        pub fn avm_shim_intn_addu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_add(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_subu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_sub(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_mulu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        );
        pub fn avm_shim_intn_mul(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        );
        pub fn avm_shim_intn_divu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            q_out: *mut u32,
            r_out: *mut u32,
            r_out_len: *mut usize,
        ) -> usize;
        pub fn avm_shim_intn_div(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            q_out: *mut u32,
            q_sign: *mut i32,
            r_out: *mut u32,
            r_out_len: *mut usize,
        ) -> usize;
        pub fn avm_shim_intn_bor(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_band(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bxor(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bnot(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bsl(a: *const u32, a_len: usize, n: usize, out: *mut u32) -> usize;
        pub fn avm_shim_intn_bsr(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            n: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_count_digits(num: *const u32, num_len: usize) -> usize;
        pub fn avm_shim_intn_to_double(num: *const u32, num_len: usize, sign: i32) -> f64;
        pub fn avm_shim_intn_add_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32) -> usize;
        pub fn avm_shim_intn_sub_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32) -> usize;
        pub fn avm_shim_intn_mul_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32);
        pub fn avm_shim_intn_from_integer_bytes(
            input: *const u8,
            in_size: usize,
            opts: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> i32;
        pub fn avm_shim_intn_to_integer_bytes(
            input: *const u32,
            in_len: usize,
            in_sign: i32,
            opts: i32,
            out: *mut u8,
            out_len: usize,
        ) -> i32;
        pub fn avm_shim_intn_required_unsigned_integer_bytes(
            input: *const u32,
            in_len: usize,
        ) -> usize;
        pub fn avm_shim_intn_parse(
            buf: *const u8,
            buf_len: usize,
            base: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> i32;
        pub fn avm_shim_intn_to_string(
            num: *const u32,
            len: usize,
            sign: i32,
            base: i32,
            buf: *mut u8,
            buf_len: usize,
        ) -> i32;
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

fn draw_u64(g: &mut Source) -> u64 {
    ((g.int(0u32..=u32::MAX) as u64) << 32) | (g.int(0u32..=u32::MAX) as u64)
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
// bitstring integer fields
// ---------------------------------------------------------------------------

const INTEGER_FLAGS: [u32; 8] = [0, 2, 4, 6, 0x10, 0x12, 0x14, 0x16];

/// Input for `bitstring_extract_any_integer` and
/// `bitstring_insert_any_integer`.
///
/// The source and destination have exactly the bytes needed for the field, and
/// the destination starts zeroed as AtomVM binaries do when inserting.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntegerFieldCase {
    pub offset: usize,
    pub bit_count: usize,
    pub flags: u32,
    pub value: i64,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl IntegerFieldCase {
    pub fn size(&self) -> u64 {
        (self.offset + self.bit_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn integer_field_case_support(case: &IntegerFieldCase) -> bool {
    let total = bits_to_bytes(case.offset + case.bit_count);
    case.offset <= 63
        && case.bit_count <= 64
        && INTEGER_FLAGS.contains(&case.flags)
        && case.src.len() == total
        && case.dst.len() == total
        && case.dst.iter().all(|&b| b == 0)
}

pub fn integer_field_case_metrics(
    case: &IntegerFieldCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("offset", case.offset as f64),
        ("bit_count", case.bit_count as f64),
        ("flags", case.flags as f64),
    ]
}

fn trimmed_field_case(
    case: &IntegerFieldCase,
    offset: usize,
    bit_count: usize,
    flags: u32,
    value: i64,
) -> IntegerFieldCase {
    let total = bits_to_bytes(offset + bit_count);
    let mut src = case.src.clone();
    src.resize(total, 0);
    src.truncate(total);
    IntegerFieldCase {
        offset,
        bit_count,
        flags,
        value,
        src,
        dst: vec![0; total],
    }
}

#[ephyra::shrinker]
fn shrink_integer_field_case(case: &IntegerFieldCase) -> Vec<IntegerFieldCase> {
    let mut out = Vec::new();
    if case.offset > 0 {
        out.push(trimmed_field_case(
            case,
            0,
            case.bit_count,
            case.flags,
            case.value,
        ));
        if case.offset > 1 {
            let half = case.offset / 2;
            out.push(trimmed_field_case(
                case,
                half,
                case.bit_count,
                case.flags,
                case.value,
            ));
        }
    }
    if case.bit_count > 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            0,
            case.flags,
            case.value,
        ));
        if case.bit_count > 1 {
            out.push(trimmed_field_case(
                case,
                case.offset,
                case.bit_count / 2,
                case.flags,
                case.value,
            ));
        }
    }
    if case.flags != 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            case.bit_count,
            0,
            case.value,
        ));
    }
    if case.value != 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            case.bit_count,
            case.flags,
            0,
        ));
    }
    out
}

#[ephyra::generator(
    integer_field_case_support,
    metrics = integer_field_case_metrics
)]
pub fn integer_field_cases() -> impl Gen<Value = IntegerFieldCase> {
    (|g: &mut Source| {
        let offset = draw_edge_usize(g, 63);
        let bit_count = draw_edge_usize(g, 64);
        let flags = *g.pick(&INTEGER_FLAGS);
        let value = match g.index(6) {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MIN,
            4 => i64::MAX,
            _ => draw_u64(g) as i64,
        };
        let total = bits_to_bytes(offset + bit_count);
        IntegerFieldCase {
            offset,
            bit_count,
            flags,
            value,
            src: draw_bytes(g, total),
            dst: vec![0; total],
        }
    })
    .with_shrink(shrink_integer_field_case)
}

// ---------------------------------------------------------------------------
// UTF-8 / UTF-16 / UTF-32 bitstring helpers
// ---------------------------------------------------------------------------

const CODEPOINT_EDGES: [u32; 18] = [
    0,
    1,
    0x7F,
    0x80,
    0x7FF,
    0x800,
    0xD7FF,
    0xD800,
    0xDBFF,
    0xDC00,
    0xDFFF,
    0xE000,
    0xFFFF,
    0x10000,
    0x10FFFF,
    0x110000,
    0x10FFFF + 1,
    0xFFFF_FFFF,
];

const CODEPOINT_FLAGS: [u32; 4] = [0, 2, 0x10, 0x12];

/// Codepoint and endianness flags for the `bitstring_utf*_encode` helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CodepointCase {
    pub codepoint: u32,
    pub flags: u32,
}

impl CodepointCase {
    pub fn size(&self) -> u64 {
        self.codepoint as u64
    }
}

#[ephyra::generator]
pub fn codepoint_case_support(case: &CodepointCase) -> bool {
    CODEPOINT_FLAGS.contains(&case.flags)
}

pub fn codepoint_case_metrics(case: &CodepointCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("codepoint", case.codepoint as f64),
        ("flags", case.flags as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_codepoint_case(case: &CodepointCase) -> Vec<CodepointCase> {
    let mut out = Vec::new();
    if case.codepoint != 0 {
        out.push(CodepointCase {
            codepoint: 0,
            flags: case.flags,
        });
        if case.codepoint > 1 {
            out.push(CodepointCase {
                codepoint: case.codepoint / 2,
                flags: case.flags,
            });
        }
    }
    if case.flags != 0 {
        out.push(CodepointCase {
            codepoint: case.codepoint,
            flags: 0,
        });
    }
    out
}

#[ephyra::generator(
    codepoint_case_support,
    metrics = codepoint_case_metrics
)]
pub fn codepoint_cases() -> impl Gen<Value = CodepointCase> {
    (|g: &mut Source| {
        let codepoint = match g.index(5) {
            0 => CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())],
            1 => g.int(0u32..=0x10FFFF),
            2 => 0xD800 + g.int(0u32..=(0xDFFF - 0xD800)),
            3 => 0x10000 + g.int(0u32..=(0x10FFFF - 0x10000)),
            _ => g.int(0u32..=u32::MAX),
        };
        let flags = *g.pick(&CODEPOINT_FLAGS);
        CodepointCase { codepoint, flags }
    })
    .with_shrink(shrink_codepoint_case)
}

/// Bytes for decoding UTF-16/UTF-32 and for the unicode buffer helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EncodedBytesCase {
    pub bytes: Vec<u8>,
}

impl EncodedBytesCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn encoded_bytes_case_support(case: &EncodedBytesCase) -> bool {
    case.bytes.len() <= 12
}

pub fn encoded_bytes_case_metrics(
    case: &EncodedBytesCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_encoded_bytes_case(case: &EncodedBytesCase) -> Vec<EncodedBytesCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(EncodedBytesCase { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(EncodedBytesCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(EncodedBytesCase {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

fn push_u16(bytes: &mut Vec<u8>, unit: u16, little_endian: bool) {
    let hi = (unit >> 8) as u8;
    let lo = unit as u8;
    if little_endian {
        bytes.push(lo);
        bytes.push(hi);
    } else {
        bytes.push(hi);
        bytes.push(lo);
    }
}

fn push_u32(bytes: &mut Vec<u8>, value: u32, little_endian: bool) {
    let b = [
        (value >> 24) as u8,
        (value >> 16) as u8,
        (value >> 8) as u8,
        value as u8,
    ];
    if little_endian {
        bytes.extend_from_slice(&[b[3], b[2], b[1], b[0]]);
    } else {
        bytes.extend_from_slice(&b);
    }
}

fn encode_utf16_units(cp: u32) -> Option<[u16; 2]> {
    if cp > 0x10FFFF || (0xD800..=0xDFFF).contains(&cp) {
        return None;
    }
    let ch = char::from_u32(cp)?;
    let mut buf = [0u16; 2];
    let units = ch.encode_utf16(&mut buf);
    if units.len() == 1 {
        Some([units[0], 0])
    } else {
        Some([units[0], units[1]])
    }
}

#[ephyra::generator(
    encoded_bytes_case_support,
    metrics = encoded_bytes_case_metrics
)]
pub fn encoded_bytes_cases() -> impl Gen<Value = EncodedBytesCase> {
    (|g: &mut Source| {
        let mut bytes = Vec::new();
        match g.index(7) {
            0 => {}
            1 => {
                let len = g.int(0usize..=12);
                for _ in 0..len {
                    if g.bool_with(0.5) {
                        bytes.push(*g.pick(&INTERESTING_BYTES));
                    } else {
                        bytes.push(g.int(0u8..=255));
                    }
                }
            }
            2 => {
                let cp = match g.index(4) {
                    0 => CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())],
                    1 => g.int(0u32..=0x10FFFF),
                    2 => 0xD800 + g.int(0u32..=0x7FF),
                    _ => g.int(0u32..=0xFFFF),
                };
                let little = g.bool_with(0.5);
                if let Some(units) = encode_utf16_units(cp) {
                    push_u16(&mut bytes, units[0], little);
                    if units[1] != 0 || cp >= 0x10000 {
                        push_u16(&mut bytes, units[1], little);
                    }
                } else {
                    let unit = cp as u16;
                    push_u16(&mut bytes, unit, little);
                    push_u16(&mut bytes, g.int(0u16..=0xFFFF), little);
                    push_u16(&mut bytes, g.int(0u16..=0xFFFF), little);
                }
                if g.bool_with(0.25) {
                    bytes.push(g.int(0u8..=255));
                }
            }
            3 => {
                let little = g.bool_with(0.5);
                let unit = *g.pick(&[
                    0x0000u16, 0xD7FF, 0xD800, 0xDBFF, 0xDC00, 0xDFFF, 0xE000, 0xFFFF,
                ]);
                let second = *g.pick(&[0x0000u16, 0xDC00, 0xDFFF, 0xD800, 0xFFFF, 0x0041]);
                push_u16(&mut bytes, unit, little);
                push_u16(&mut bytes, second, little);
            }
            4 => {
                let little = g.bool_with(0.5);
                let cp = CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())];
                push_u32(&mut bytes, cp, little);
                let extra = g.int(0usize..=4);
                for _ in 0..extra {
                    bytes.push(g.int(0u8..=255));
                }
            }
            5 => {
                let little = g.bool_with(0.5);
                let word = if g.bool_with(0.5) {
                    CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())]
                } else {
                    g.int(0u32..=u32::MAX)
                };
                push_u32(&mut bytes, word, little);
                if g.bool_with(0.5) {
                    bytes.pop();
                }
            }
            _ => {
                let word = g.int(0u32..=0xFFFF);
                let little = g.bool_with(0.5);
                push_u32(&mut bytes, word, little);
            }
        }
        EncodedBytesCase { bytes }
    })
    .with_shrink(shrink_encoded_bytes_case)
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

// ---------------------------------------------------------------------------
// intn (multi-precision integers)
// ---------------------------------------------------------------------------

pub const INTN_POSITIVE: i32 = 0;
pub const INTN_NEGATIVE: i32 = 4;
pub const INTN_MAX_IN_LEN: usize = 8;
pub const INTN_MAX_RES_LEN: usize = 11;

fn draw_digits(g: &mut Source, len: usize) -> Vec<u32> {
    (0..len)
        .map(|_| match g.index(8) {
            0 => 0,
            1 => 1,
            2 => u32::MAX,
            3 => 0x8000_0000,
            4 => 0x7FFF_FFFF,
            5 => 0xFFFF,
            _ => g.int(0u32..=u32::MAX),
        })
        .collect()
}

fn draw_digit_len(g: &mut Source, max: usize) -> usize {
    if g.bool_with(0.5) {
        g.int(1usize..=max)
    } else {
        let edges = [1, 2, 3, 4, max - 1, max];
        edges[g.index(edges.len())]
    }
}

fn draw_sign(g: &mut Source) -> i32 {
    if g.bool_with(0.5) {
        INTN_POSITIVE
    } else {
        INTN_NEGATIVE
    }
}

/// Compare two digit arrays by magnitude, ignoring leading zero digits.
pub fn compare_magnitudes(a: &[u32], b: &[u32]) -> i32 {
    let mut a_len = a.len();
    while a_len > 0 && a[a_len - 1] == 0 {
        a_len -= 1;
    }
    let mut b_len = b.len();
    while b_len > 0 && b[b_len - 1] == 0 {
        b_len -= 1;
    }
    if a_len != b_len {
        return if a_len > b_len { 1 } else { -1 };
    }
    for i in (0..a_len).rev() {
        if a[i] != b[i] {
            return if a[i] > b[i] { 1 } else { -1 };
        }
    }
    0
}

/// Two signed multi-precision integers for binary arithmetic/bitwise operations.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnBinaryCase {
    pub a: Vec<u32>,
    pub a_sign: i32,
    pub b: Vec<u32>,
    pub b_sign: i32,
}

impl IntnBinaryCase {
    pub fn size(&self) -> u64 {
        ((self.a.len() + self.b.len()) * 32) as u64
    }
}

fn valid_sign(sign: i32) -> bool {
    sign == INTN_POSITIVE || sign == INTN_NEGATIVE
}

#[ephyra::generator]
pub fn intn_binary_case_support(case: &IntnBinaryCase) -> bool {
    !case.a.is_empty()
        && case.a.len() <= INTN_MAX_IN_LEN
        && !case.b.is_empty()
        && case.b.len() <= INTN_MAX_IN_LEN
        && valid_sign(case.a_sign)
        && valid_sign(case.b_sign)
        && (!magnitude_is_zero(&case.a) || case.a_sign == INTN_POSITIVE)
        && (!magnitude_is_zero(&case.b) || case.b_sign == INTN_POSITIVE)
}

pub fn intn_binary_case_metrics(case: &IntnBinaryCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
        ("a_sign", case.a_sign as f64),
        ("b_sign", case.b_sign as f64),
    ]
}

fn trimmed_digits(digits: &[u32]) -> Vec<u32> {
    let mut len = digits.len();
    while len > 1 && digits[len - 1] == 0 {
        len -= 1;
    }
    digits[..len].to_vec()
}

fn canonical_sign(digits: &[u32], sign: i32) -> i32 {
    if magnitude_is_zero(digits) {
        INTN_POSITIVE
    } else {
        sign
    }
}

#[ephyra::shrinker]
fn shrink_intn_binary_case(case: &IntnBinaryCase) -> Vec<IntnBinaryCase> {
    let mut out = Vec::new();
    let a_trim = trimmed_digits(&case.a);
    let b_trim = trimmed_digits(&case.b);
    if a_trim.len() < case.a.len() {
        out.push(IntnBinaryCase {
            a: a_trim.clone(),
            a_sign: canonical_sign(&a_trim, case.a_sign),
            ..case.clone()
        });
    }
    if a_trim.len() > 1 {
        let half = (a_trim.len() / 2).max(1);
        let a = a_trim[..half].to_vec();
        out.push(IntnBinaryCase {
            a_sign: canonical_sign(&a, case.a_sign),
            a,
            ..case.clone()
        });
    } else if a_trim[0] != 0 {
        out.push(IntnBinaryCase {
            a: vec![0],
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if b_trim.len() < case.b.len() {
        out.push(IntnBinaryCase {
            b: b_trim.clone(),
            b_sign: canonical_sign(&b_trim, case.b_sign),
            ..case.clone()
        });
    }
    if b_trim.len() > 1 {
        let half = (b_trim.len() / 2).max(1);
        let b = b_trim[..half].to_vec();
        out.push(IntnBinaryCase {
            b_sign: canonical_sign(&b, case.b_sign),
            b,
            ..case.clone()
        });
    } else if b_trim[0] != 0 {
        out.push(IntnBinaryCase {
            b: vec![0],
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.a_sign != INTN_POSITIVE {
        out.push(IntnBinaryCase {
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.b_sign != INTN_POSITIVE {
        out.push(IntnBinaryCase {
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_binary_case_support,
    metrics = intn_binary_case_metrics
)]
pub fn intn_binary_cases() -> impl Gen<Value = IntnBinaryCase> {
    (|g: &mut Source| {
        let a_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let b_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut a = draw_digits(g, a_len);
        let mut b = draw_digits(g, b_len);
        if g.bool_with(0.1) && a.len() > 1 {
            let last = a.len() - 1;
            a[last] = 0;
        }
        if g.bool_with(0.1) && b.len() > 1 {
            let last = b.len() - 1;
            b[last] = 0;
        }
        let mut a_sign = draw_sign(g);
        let mut b_sign = draw_sign(g);
        if magnitude_is_zero(&a) {
            a_sign = INTN_POSITIVE;
        }
        if magnitude_is_zero(&b) {
            b_sign = INTN_POSITIVE;
        }
        IntnBinaryCase {
            a,
            a_sign,
            b,
            b_sign,
        }
    })
    .with_shrink(shrink_intn_binary_case)
}

/// Signed division inputs with a non-zero divisor and |a| >= |b|.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnDivisionCase {
    pub a: Vec<u32>,
    pub a_sign: i32,
    pub b: Vec<u32>,
    pub b_sign: i32,
}

impl IntnDivisionCase {
    pub fn size(&self) -> u64 {
        ((self.a.len() + self.b.len()) * 32) as u64
    }
}

fn magnitude_is_zero(digits: &[u32]) -> bool {
    digits.iter().all(|&d| d == 0)
}

#[ephyra::generator]
pub fn intn_division_case_support(case: &IntnDivisionCase) -> bool {
    !case.a.is_empty()
        && case.a.len() <= INTN_MAX_IN_LEN
        && !case.b.is_empty()
        && case.b.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.a)
        && normalized_digits(&case.b)
        && valid_sign(case.a_sign)
        && valid_sign(case.b_sign)
        && !magnitude_is_zero(&case.b)
        && compare_magnitudes(&case.a, &case.b) >= 0
}

pub fn intn_division_case_metrics(
    case: &IntnDivisionCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_division_case(case: &IntnDivisionCase) -> Vec<IntnDivisionCase> {
    let mut out = Vec::new();
    if case.a != case.b {
        out.push(IntnDivisionCase {
            a: case.b.clone(),
            ..case.clone()
        });
    }
    let a_trim = trimmed_digits(&case.a);
    if a_trim.len() < case.a.len() && compare_magnitudes(&a_trim, &case.b) >= 0 {
        out.push(IntnDivisionCase {
            a: a_trim,
            ..case.clone()
        });
    }
    if case.a.len() > 1 {
        let half = (case.a.len() / 2).max(1);
        let a_half = trimmed_digits(&case.a[..half]);
        if compare_magnitudes(&a_half, &case.b) >= 0 && !(a_half == case.a) {
            out.push(IntnDivisionCase {
                a: a_half,
                ..case.clone()
            });
        }
    }
    if case.b != vec![1] {
        out.push(IntnDivisionCase {
            b: vec![1],
            ..case.clone()
        });
    }
    if case.a_sign != INTN_POSITIVE {
        out.push(IntnDivisionCase {
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.b_sign != INTN_POSITIVE {
        out.push(IntnDivisionCase {
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_division_case_support,
    metrics = intn_division_case_metrics
)]
pub fn intn_division_cases() -> impl Gen<Value = IntnDivisionCase> {
    (|g: &mut Source| {
        let a_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let b_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut a = trimmed_digits(&draw_digits(g, a_len));
        let mut b = trimmed_digits(&draw_digits(g, b_len));
        if magnitude_is_zero(&b) {
            b = vec![1];
        }
        let mut a_sign = draw_sign(g);
        let mut b_sign = draw_sign(g);
        if compare_magnitudes(&a, &b) < 0 {
            // Keep the divisor non-zero: set a to a value at least as large
            // as b instead of swapping a zero dividend into the divisor slot.
            a = b.clone();
            if g.bool_with(0.5) && a.len() < INTN_MAX_IN_LEN {
                a.push(g.int(0u32..=u32::MAX));
            }
        }
        if magnitude_is_zero(&a) {
            a_sign = INTN_POSITIVE;
        }
        if magnitude_is_zero(&b) {
            b_sign = INTN_POSITIVE;
        }
        IntnDivisionCase {
            a,
            a_sign,
            b,
            b_sign,
        }
    })
    .with_shrink(shrink_intn_division_case)
}

/// Non-zero multi-precision integer with a shift amount.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnUnaryCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub shift: usize,
}

impl IntnUnaryCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.shift) as u64
    }
}

#[ephyra::generator]
pub fn intn_unary_case_support(case: &IntnUnaryCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && valid_sign(case.sign)
        && case.shift <= 512
        && !magnitude_is_zero(&case.digits)
}

pub fn intn_unary_case_metrics(case: &IntnUnaryCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("sign", case.sign as f64),
        ("shift", case.shift as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_unary_case(case: &IntnUnaryCase) -> Vec<IntnUnaryCase> {
    let mut out = Vec::new();
    if case.shift != 0 {
        out.push(IntnUnaryCase {
            shift: 0,
            ..case.clone()
        });
        if case.shift > 1 {
            out.push(IntnUnaryCase {
                shift: case.shift / 2,
                ..case.clone()
            });
        }
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnUnaryCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.digits != vec![1] {
        out.push(IntnUnaryCase {
            digits: vec![1],
            ..case.clone()
        });
    }
    if case.digits.len() > 1 {
        let low = if case.digits[0] != 0 {
            case.digits[0]
        } else {
            case.digits.iter().copied().find(|&d| d != 0).unwrap_or(1)
        };
        out.push(IntnUnaryCase {
            digits: vec![low],
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_unary_case_support,
    metrics = intn_unary_case_metrics
)]
pub fn intn_unary_cases() -> impl Gen<Value = IntnUnaryCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        if magnitude_is_zero(&digits) {
            digits[0] = 1;
        }
        let shift = match g.index(4) {
            0 => draw_edge_usize(g, 300),
            1 => g.int(0usize..=64),
            2 => g.int(0usize..=512),
            _ => *g.pick(&[0usize, 1, 31, 32, 33, 63, 64, 127, 128, 255, 256, 257, 512]),
        };
        IntnUnaryCase {
            digits,
            sign: draw_sign(g),
            shift,
        }
    })
    .with_shrink(shrink_intn_unary_case)
}

/// Byte array and options for `intn_from_integer_bytes`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnByteInputCase {
    pub bytes: Vec<u8>,
    pub opts: u32,
}

impl IntnByteInputCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn intn_byte_input_case_support(case: &IntnByteInputCase) -> bool {
    !case.bytes.is_empty() && case.bytes.len() <= 32 && case.opts <= 3
}

pub fn intn_byte_input_case_metrics(
    case: &IntnByteInputCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64), ("opts", case.opts as f64)]
}

#[ephyra::shrinker]
fn shrink_intn_byte_input_case(case: &IntnByteInputCase) -> Vec<IntnByteInputCase> {
    let mut out = Vec::new();
    if case.bytes.len() > 1 {
        let half = (case.bytes.len() / 2).max(1);
        out.push(IntnByteInputCase {
            bytes: case.bytes[..half].to_vec(),
            opts: case.opts,
        });
        out.push(IntnByteInputCase {
            bytes: case.bytes[1..].to_vec(),
            opts: case.opts,
        });
    }
    if case.bytes.len() == 1 && case.bytes[0] != 0 {
        out.push(IntnByteInputCase {
            bytes: vec![0],
            opts: case.opts,
        });
    }
    if case.opts != 0 {
        out.push(IntnByteInputCase {
            bytes: case.bytes.clone(),
            opts: 0,
        });
    }
    out
}

#[ephyra::generator(
    intn_byte_input_case_support,
    metrics = intn_byte_input_case_metrics
)]
pub fn intn_byte_input_cases() -> impl Gen<Value = IntnByteInputCase> {
    (|g: &mut Source| {
        let len = if g.bool_with(0.5) {
            g.int(1usize..=32)
        } else {
            let edges = [1usize, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32];
            edges[g.index(edges.len())]
        };
        let bytes = match g.index(6) {
            0 => vec![0u8; len],
            1 => vec![0xFFu8; len],
            2 => {
                let mut bytes = vec![0u8; len];
                bytes[0] = 0x80;
                bytes
            }
            3 => {
                let mut bytes = vec![0xFFu8; len];
                bytes[0] = 0x7F;
                bytes
            }
            _ => draw_bytes(g, len),
        };
        IntnByteInputCase {
            bytes,
            opts: g.int(0u32..=3),
        }
    })
    .with_shrink(shrink_intn_byte_input_case)
}

/// Normalized integer and output length for `intn_to_integer_bytes`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnByteOutputCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub opts: u32,
    pub out_len: usize,
}

impl IntnByteOutputCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.out_len) as u64
    }
}

pub fn normalized_digits(digits: &[u32]) -> bool {
    if digits.is_empty() {
        return false;
    }
    if digits.len() > 1 && digits[digits.len() - 1] == 0 {
        return false;
    }
    true
}

#[ephyra::generator]
pub fn intn_byte_output_case_support(case: &IntnByteOutputCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.digits)
        && valid_sign(case.sign)
        && (!magnitude_is_zero(&case.digits) || case.sign == INTN_POSITIVE)
        && case.opts <= 3
        && case.out_len <= 64
}

pub fn intn_byte_output_case_metrics(
    case: &IntnByteOutputCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("out_len", case.out_len as f64),
    ]
}

fn required_unsigned_bytes(digits: &[u32]) -> usize {
    for i in (0..digits.len()).rev() {
        if digits[i] != 0 {
            return i * 4 + 4 - (digits[i].leading_zeros() as usize / 8);
        }
    }
    0
}

#[ephyra::shrinker]
fn shrink_intn_byte_output_case(case: &IntnByteOutputCase) -> Vec<IntnByteOutputCase> {
    let mut out = Vec::new();
    let trimmed = trimmed_digits(&case.digits);
    if trimmed != case.digits {
        out.push(IntnByteOutputCase {
            digits: trimmed.clone(),
            ..case.clone()
        });
    }
    if trimmed.len() > 1 {
        let half = (trimmed.len() / 2).max(1);
        let digits = trimmed_digits(&trimmed[..half]);
        out.push(IntnByteOutputCase {
            sign: canonical_sign(&digits, case.sign),
            digits,
            ..case.clone()
        });
    } else if trimmed[0] != 0 {
        out.push(IntnByteOutputCase {
            digits: vec![0],
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnByteOutputCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.opts != 0 {
        out.push(IntnByteOutputCase {
            opts: 0,
            ..case.clone()
        });
    }
    if case.out_len != 0 {
        out.push(IntnByteOutputCase {
            out_len: 0,
            ..case.clone()
        });
        if case.out_len > 1 {
            out.push(IntnByteOutputCase {
                out_len: case.out_len / 2,
                ..case.clone()
            });
        }
    }
    out
}

#[ephyra::generator(
    intn_byte_output_case_support,
    metrics = intn_byte_output_case_metrics
)]
pub fn intn_byte_output_cases() -> impl Gen<Value = IntnByteOutputCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        if magnitude_is_zero(&digits) {
            digits = vec![0];
        } else if g.bool_with(0.5) {
            digits = trimmed_digits(&digits);
        }
        // Ensure normalized.
        while digits.len() > 1 && digits[digits.len() - 1] == 0 {
            digits.pop();
        }
        let min_bytes = required_unsigned_bytes(&digits);
        let out_len = match g.index(6) {
            0 => min_bytes,
            1 => min_bytes.saturating_sub(1),
            2 => min_bytes + 1,
            3 => 32,
            4 => g.int(0usize..=40),
            _ => draw_edge_usize(g, 64),
        };
        let sign = if magnitude_is_zero(&digits) {
            INTN_POSITIVE
        } else {
            draw_sign(g)
        };
        IntnByteOutputCase {
            digits,
            sign,
            opts: g.int(0u32..=3),
            out_len,
        }
    })
    .with_shrink(shrink_intn_byte_output_case)
}

/// Non-zero normalized integer and base for string conversion.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnStringCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub base: u32,
}

impl IntnStringCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.base as usize) as u64
    }
}

#[ephyra::generator]
pub fn intn_string_case_support(case: &IntnStringCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.digits)
        && !magnitude_is_zero(&case.digits)
        && valid_sign(case.sign)
        && (2..=36).contains(&case.base)
}

pub fn intn_string_case_metrics(case: &IntnStringCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("sign", case.sign as f64),
        ("base", case.base as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_string_case(case: &IntnStringCase) -> Vec<IntnStringCase> {
    let mut out = Vec::new();
    if case.digits != vec![1] {
        out.push(IntnStringCase {
            digits: vec![1],
            ..case.clone()
        });
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnStringCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.base > 10 {
        out.push(IntnStringCase {
            base: 10,
            ..case.clone()
        });
    }
    if case.base > 2 {
        out.push(IntnStringCase {
            base: 2,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_string_case_support,
    metrics = intn_string_case_metrics
)]
pub fn intn_string_cases() -> impl Gen<Value = IntnStringCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        while digits.len() > 1 && digits[digits.len() - 1] == 0 {
            digits.pop();
        }
        if magnitude_is_zero(&digits) {
            digits[0] = 1;
        }
        let base = match g.index(5) {
            0 => *g.pick(&[2u32, 8, 10, 16, 36]),
            1 => g.int(2u32..=10),
            2 => g.int(10u32..=36),
            _ => g.int(2u32..=36),
        };
        IntnStringCase {
            digits,
            sign: draw_sign(g),
            base,
        }
    })
    .with_shrink(shrink_intn_string_case)
}
