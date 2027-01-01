//! Deterministic regression tests for bugs found by the Ephyra properties.
//!
//! Each test pins a minimal input that previously triggered undefined
//! behaviour, an out-of-bounds access, or an incorrect result in
//! `src/libAtomVM/atom_table.c`, `src/libAtomVM/bitstring.c`,
//! `src/libAtomVM/external_term.c`, `src/libAtomVM/iff.c`,
//! `src/libAtomVM/intn.c`, `src/libAtomVM/memory.c`, `src/libAtomVM/module.c`,
//! `src/libAtomVM/term.c`, `src/libAtomVM/term.h` or
//! `src/libAtomVM/unicode.h`.

use atomvm_ephyra::{
    encode_beam, encode_compare_desc, encode_literal_chunk_payload, encode_literal_table,
    encode_module_beam, encode_module_beam_with_chunks, encode_module_beam_with_line,
    encode_term_reuse_case, ffi, parse_compare_desc_prefix, BeamCase, CompareTerm, IffCase,
    IffChunk, LiteralChunkKind, LiteralSpec, TermReuseCase, BUF_TO_INT64_REJECT_SIGN,
    IFF_TABLE_LEN, INTN_NEGATIVE, INTN_POSITIVE,
};

const SENTINEL: u32 = 0xDEAD_BEEF;

// ---------------------------------------------------------------------------
// bitstring.c
// ---------------------------------------------------------------------------

#[test]
fn utf32_decode_high_bit_bytes_are_not_signed_shift_overflow() {
    // These words have bit 31 set (so they are invalid Unicode scalar values).
    // Shifting the high byte in signed `int` used to overflow before the
    // validity check rejected the value.
    let invalid: &[([u8; 4], i32)] = &[
        ([0x80, 0x00, 0x00, 0x00], 0), // big endian
        ([0x00, 0x00, 0x00, 0x80], 2), // little endian
        ([0xF4, 0xFF, 0xFF, 0xFF], 0), // big endian
        ([0xFF, 0xFF, 0xFF, 0xF4], 2), // little endian
    ];
    for &(bytes, flags) in invalid {
        let mut c = -1234i32;
        let ok = unsafe {
            ffi::avm_shim_bitstring_utf32_decode(bytes.as_ptr(), bytes.len(), &mut c, flags)
        };
        assert!(
            !ok,
            "bytes={bytes:?} flags={flags:#x} unexpectedly decoded to {c:#x}"
        );
        assert_eq!(c, -1234);
    }

    let native_invalid = if cfg!(target_endian = "little") {
        [0x00, 0x00, 0x00, 0x80]
    } else {
        [0x80, 0x00, 0x00, 0x00]
    };
    let mut c = -1234i32;
    let ok = unsafe {
        ffi::avm_shim_bitstring_utf32_decode(
            native_invalid.as_ptr(),
            native_invalid.len(),
            &mut c,
            0x10,
        )
    };
    assert!(!ok);
    assert_eq!(c, -1234);

    // Valid boundary values still decode correctly through the unsigned path.
    let valid: &[([u8; 4], i32, u32)] = &[
        ([0x00, 0x10, 0xFF, 0xFF], 0, 0x10_FFFF),
        ([0xFF, 0xFF, 0x10, 0x00], 2, 0x10_FFFF),
        ([0x00, 0x00, 0x00, 0x41], 0, 0x41),
        ([0x41, 0x00, 0x00, 0x00], 2, 0x41),
    ];
    for &(bytes, flags, expected) in valid {
        let mut c = 0i32;
        let ok = unsafe {
            ffi::avm_shim_bitstring_utf32_decode(bytes.as_ptr(), bytes.len(), &mut c, flags)
        };
        assert!(ok, "bytes={bytes:?} flags={flags:#x}");
        assert_eq!(c as u32, expected);
    }
}

// ---------------------------------------------------------------------------
// intn.c
// ---------------------------------------------------------------------------

#[test]
fn intn_division_does_not_overflow_signed_shifts() {
    // Single-limb divisor where a quotient limb multiplied by the divisor
    // exceeds INT_MAX (old `q[j] * v[0]` in divmnu16).
    let dividend = [0u32, 0xFFFE_FFFF];
    let divisor = [0xFFFFu32];
    let mut q = [SENTINEL; 3];
    let mut r = [SENTINEL; 2];
    let mut r_len = usize::MAX;
    let q_len = unsafe {
        ffi::avm_shim_intn_divu(
            dividend.as_ptr(),
            dividend.len(),
            divisor.as_ptr(),
            divisor.len(),
            q.as_mut_ptr(),
            r.as_mut_ptr(),
            &mut r_len,
        )
    };
    assert_eq!(q_len, 2);
    assert_eq!(&q[..q_len], &[0xFFFE_FFFE, 0x0000_FFFF]);
    assert_eq!(r_len, 1);
    assert_eq!(&r[..r_len], &[0xFFFE]);

    // Divisor with its top 16-bit limb already normalized (s == 0) so the
    // remainder unnormalization used to shift a 16-bit limb left by 16 in a
    // signed `int`.
    let dividend = [0x1FFF_FFFFu32, 1];
    let divisor = [0x9000_0000u32];
    let mut q = [SENTINEL; 3];
    let mut r = [SENTINEL; 2];
    let mut r_len = usize::MAX;
    let q_len = unsafe {
        ffi::avm_shim_intn_divu(
            dividend.as_ptr(),
            dividend.len(),
            divisor.as_ptr(),
            divisor.len(),
            q.as_mut_ptr(),
            r.as_mut_ptr(),
            &mut r_len,
        )
    };
    assert_eq!(q_len, 1);
    assert_eq!(&q[..q_len], &[1]);
    assert_eq!(r_len, 1);
    assert_eq!(&r[..r_len], &[0x8FFF_FFFF]);
}

#[test]
fn intn_subu_and_add_handle_longer_non_normalized_subtrahend() {
    // |a| >= |b|, but b has more (zero-padded) limbs than a. The old loop read
    // past the end of a.
    let a = [5u32];
    let b = [1u32, 0];
    let mut out = [SENTINEL; 3];
    let len = unsafe {
        ffi::avm_shim_intn_subu(a.as_ptr(), a.len(), b.as_ptr(), b.len(), out.as_mut_ptr())
    };
    assert_eq!(len, 2);
    assert_eq!(&out[..len], &[4, 0]);

    let mut out = [SENTINEL; 3];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_add(
            a.as_ptr(),
            a.len(),
            INTN_POSITIVE,
            b.as_ptr(),
            b.len(),
            INTN_NEGATIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 2);
    assert_eq!(sign, INTN_POSITIVE);
    assert_eq!(&out[..len], &[4, 0]);
}

#[test]
fn intn_bnot_handles_magnitude_that_needs_an_extra_digit() {
    // ~0xFFFF_FFFF == -0x1_0000_0000
    let a = [0xFFFF_FFFFu32];
    let mut out = [SENTINEL; 3];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bnot(
            a.as_ptr(),
            a.len(),
            INTN_POSITIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 2);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len], &[0, 1]);
    assert_eq!(out[2], SENTINEL);

    // ~0xFFFF_FFFF_FFFF_FFFF == -0x1_0000_0000_0000_0000
    let a = [0xFFFF_FFFFu32, 0xFFFF_FFFF];
    let mut out = [SENTINEL; 4];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bnot(
            a.as_ptr(),
            a.len(),
            INTN_POSITIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 3);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len], &[0, 0, 1]);
    assert_eq!(out[3], SENTINEL);

    // Negative operands: ~(-0xFFFF_FFFF) == 0xFFFF_FFFE.
    let a = [0xFFFF_FFFFu32];
    let mut out = [SENTINEL; 2];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bnot(
            a.as_ptr(),
            a.len(),
            INTN_NEGATIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 1);
    assert_eq!(sign, INTN_POSITIVE);
    assert_eq!(&out[..len], &[0xFFFF_FFFE]);
    assert_eq!(out[1], SENTINEL);
}

#[test]
fn intn_bitwise_operations_keep_sign_extension_digit() {
    // -0xFFFF_FFFF & -2 == -0x1_0000_0000
    let a = [0xFFFF_FFFFu32];
    let b = [2u32];
    let mut out = [SENTINEL; 4];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_band(
            a.as_ptr(),
            a.len(),
            INTN_NEGATIVE,
            b.as_ptr(),
            b.len(),
            INTN_NEGATIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 2);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len], &[0, 1]);

    // -2 ^ 0xFFFF_FFFE == -0x1_0000_0000
    let a = [2u32];
    let b = [0xFFFF_FFFEu32];
    let mut out = [SENTINEL; 4];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bxor(
            a.as_ptr(),
            a.len(),
            INTN_NEGATIVE,
            b.as_ptr(),
            b.len(),
            INTN_POSITIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 2);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len], &[0, 1]);

    // -2 | 1 == -1
    let a = [2u32];
    let b = [1u32];
    let mut out = [SENTINEL; 4];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bor(
            a.as_ptr(),
            a.len(),
            INTN_NEGATIVE,
            b.as_ptr(),
            b.len(),
            INTN_POSITIVE,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert_eq!(len, 1);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len], &[1]);
}

#[test]
fn intn_shift_handles_zero_and_non_normalized_inputs() {
    // Zero input used to index num[counted_digits - 1] out of bounds.
    let zero = [0u32, 0];
    let mut out = [SENTINEL; 3];
    let len = unsafe { ffi::avm_shim_intn_bsl(zero.as_ptr(), zero.len(), 5, out.as_mut_ptr()) };
    assert_eq!(len, 1);
    assert_eq!(out[0], 0);
    assert_eq!(out[1], SENTINEL);

    let mut out = [SENTINEL; 3];
    let len = unsafe {
        ffi::avm_shim_intn_bsr(
            zero.as_ptr(),
            zero.len(),
            INTN_POSITIVE,
            5,
            out.as_mut_ptr(),
        )
    };
    assert_eq!(len, 1);
    assert_eq!(out[0], 0);
    assert_eq!(out[1], SENTINEL);

    // Shift by a whole digit used to copy the unused trailing zero limb and
    // return length 3 instead of 2.
    let input = [1u32, 0];
    let mut out = [SENTINEL; 4];
    let len = unsafe { ffi::avm_shim_intn_bsl(input.as_ptr(), input.len(), 32, out.as_mut_ptr()) };
    assert_eq!(len, 2);
    assert_eq!(&out[..len], &[0, 1]);
    assert_eq!(out[2], SENTINEL);
}

#[test]
fn intn_bsr_negative_rounds_toward_negative_infinity() {
    // -(2^64 - 1) >> 32 == -2^32, whose magnitude needs two digits.
    let input = [0xFFFF_FFFFu32, 0xFFFF_FFFF];
    let mut out = [SENTINEL; 4];
    let len = unsafe {
        ffi::avm_shim_intn_bsr(
            input.as_ptr(),
            input.len(),
            INTN_NEGATIVE,
            32,
            out.as_mut_ptr(),
        )
    };
    assert_eq!(len, 2);
    assert_eq!(&out[..len], &[0, 1]);

    // Larger input from the original property failure.
    let input = [933_524_798u32, 2_147_483_647, 0xFFFF_FFFF, 0xFFFF_FFFF];
    let mut out = [SENTINEL; 5];
    let len = unsafe {
        ffi::avm_shim_intn_bsr(
            input.as_ptr(),
            input.len(),
            INTN_NEGATIVE,
            64,
            out.as_mut_ptr(),
        )
    };
    assert_eq!(len, 3);
    assert_eq!(&out[..len], &[0, 0, 1]);
}

#[test]
fn int64_parse_ascii_buf_rejects_invalid_edges() {
    fn parse(bytes: &[u8], base: u32, options: u32) -> (i32, i64) {
        let mut value = 0i64;
        let pos = unsafe {
            ffi::avm_shim_int64_parse_ascii_buf(
                bytes.as_ptr(),
                bytes.len(),
                base,
                options as i32,
                &mut value,
            )
        };
        (pos, value)
    }

    // Sign-only inputs used to read past the end of the buffer in base 10.
    assert_eq!(parse(b"-", 10, 0).0, -1);
    assert_eq!(parse(b"+", 10, 0).0, -1);
    assert_eq!(parse(b"-", 16, 0).0, -1);
    assert_eq!(parse(b"-", 8, 0).0, -1);
    assert_eq!(parse(b"-123", 10, BUF_TO_INT64_REJECT_SIGN).0, -1);
    assert_eq!(parse(b"123", 10, BUF_TO_INT64_REJECT_SIGN), (3, 123));

    // Invalid characters after the optimized 19-digit / 16-digit cap must
    // still report a format error.
    assert_eq!(parse(b"1000000000000000000x", 10, 0).0, -1);
    assert_eq!(parse(b"1000000000000000G", 16, 0).0, -1);

    // Fitting maximum values and overflow prefixes stay unchanged.
    assert_eq!(parse(b"9223372036854775807", 10, 0), (19, i64::MAX));
    assert_eq!(parse(b"-9223372036854775808", 10, 0), (20, i64::MIN));
    assert_eq!(
        parse(b"9223372036854775808", 10, 0),
        (18, 922_337_203_685_477_580)
    );
    assert_eq!(
        parse(b"10000000000000000000", 10, 0),
        (19, 1_000_000_000_000_000_000)
    );
}

#[test]
fn bitstring_unaligned_insert_overwrites_existing_bits() {
    let initial = [0xFFu8; 4];
    let mut out = [0u8; 4];
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_integer(
            initial.as_ptr(),
            initial.len(),
            1,
            0,
            24,
            0,
            out.as_mut_ptr(),
        )
    };
    assert!(ok);
    assert_eq!(out, [0x80, 0x00, 0x00, 0x7F]);
}

#[test]
fn bitstring_unaligned_reads_and_writes_are_safe() {
    let mut c = 0i32;
    let mut out_size = 0usize;
    let source = [0xAAu8, 0x12, 0x34, 0x55];
    let ok = unsafe {
        ffi::avm_shim_bitstring_match_utf16(
            source.as_ptr(),
            source.len(),
            8,
            &mut c,
            &mut out_size,
            0,
        )
    };
    assert!(ok);
    assert_eq!(c as u32, 0x1234);
    assert_eq!(out_size, 2);

    let bytes = [0x00u8, 0x00, 0x00, 0x80];
    let mut extracted = 0u64;
    let ok = unsafe {
        ffi::avm_shim_bitstring_extract_integer(
            bytes.as_ptr(),
            bytes.len(),
            0,
            32,
            2,
            &mut extracted,
        )
    };
    assert!(ok);
    assert_eq!(extracted, 0x8000_0000);

    let initial = [0u8; 9];
    let mut inserted = [0u8; 9];
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_integer(
            initial.as_ptr(),
            initial.len(),
            8,
            0x0102_0304_0506_0708,
            64,
            0,
            inserted.as_mut_ptr(),
        )
    };
    assert!(ok);
    assert_eq!(
        inserted,
        [0, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08]
    );
}

#[test]
fn atom_write_mfa_handles_multi_digit_arities() {
    for arity in [0u32, 9, 10, 99, 100, 9999, 10_000, u32::MAX] {
        let mut out = [0xAAu8; 64];
        let mut expected = b"mod:fun/".to_vec();
        expected.extend_from_slice(arity.to_string().as_bytes());
        expected.push(0);
        unsafe {
            ffi::avm_shim_atom_write_mfa(
                out.as_mut_ptr(),
                out.len(),
                b"mod".as_ptr(),
                3,
                b"fun".as_ptr(),
                3,
                arity,
            );
        }
        assert_eq!(&out[..expected.len()], expected.as_slice(), "arity={arity}");
        assert!(out[expected.len()..].iter().all(|&b| b == 0xAA));
    }
}

#[test]
fn intn_is_uint64_accepts_short_magnitudes() {
    let zero = [0u32, 0];
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(zero.as_ptr(), 2) });
    let short = [42u32, 0];
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(short.as_ptr(), 1) });
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(short.as_ptr(), 2) });
    let full = [0xFFFF_FFFFu32, 0xFFFF_FFFF];
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(full.as_ptr(), 2) });
    let wide = [0u32, 0, 1];
    assert!(!unsafe { ffi::avm_shim_intn_is_uint64(wide.as_ptr(), 3) });
}

#[test]
fn term_from_int_handles_negative_values_without_signed_shift_overflow() {
    let mut desc = vec![1];
    desc.extend_from_slice(&(-1i64).to_le_bytes());
    let mut out = [0u8; 64];
    let mut len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_roundtrip(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut len,
        )
    };
    assert!(ok);
    assert_eq!(&out[..len], &[98, 0xFF, 0xFF, 0xFF, 0xFF]);
}

#[test]
fn external_term_validator_handles_short_bigint_tag() {
    for bytes in [&[110u8][..], &[110u8, 8]] {
        let mut required_heap = 0usize;
        let mut required_stack = 0usize;
        let mut bytes_read = 0usize;
        let valid = unsafe {
            ffi::avm_shim_external_validate_raw(
                bytes.as_ptr(),
                bytes.len(),
                &mut required_heap,
                &mut required_stack,
                &mut bytes_read,
            )
        };
        assert!(!valid, "bytes={bytes:?}");
    }
}

#[test]
fn unicode_is_valid_codepoint_rejects_entire_surrogate_range() {
    for cp in [0u32, 0xD7FF, 0xE000, 0x10FFFF] {
        assert!(
            unsafe { ffi::avm_shim_unicode_is_valid_codepoint(cp) },
            "codepoint={cp:#x}"
        );
    }
    for cp in [0xD800u32, 0xDBFF, 0xDC00, 0xDFFF, 0x110000] {
        assert!(
            !unsafe { ffi::avm_shim_unicode_is_valid_codepoint(cp) },
            "codepoint={cp:#x}"
        );
    }
}

#[test]
fn intn_parse_handles_int64_min_without_negation_overflow() {
    let input = b"-9223372036854775808";
    let mut out = [SENTINEL; 11];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_parse(input.as_ptr(), input.len(), 10, out.as_mut_ptr(), &mut sign)
    };
    assert_eq!(len, 2);
    assert_eq!(sign, INTN_NEGATIVE);
    assert_eq!(&out[..len as usize], &[0, 0x8000_0000]);
}

// ---------------------------------------------------------------------------
// atom_table.c
// ---------------------------------------------------------------------------

struct AtomTableGuard(*mut core::ffi::c_void);

impl AtomTableGuard {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_atom_table_new() };
        assert!(!ptr.is_null());
        AtomTableGuard(ptr)
    }

    fn count(&self) -> usize {
        unsafe { ffi::avm_shim_atom_table_count(self.0) }
    }

    fn ensure_atom(&self, data: &[u8], opts: i32) -> (i32, u32) {
        let mut index = u32::MAX;
        let result = unsafe {
            ffi::avm_shim_atom_table_ensure_atom(
                self.0,
                data.as_ptr(),
                data.len(),
                opts,
                &mut index,
            )
        };
        (result, index)
    }

    fn ensure_atoms(&self, encoded: &[u8], count: usize, opts: i32) -> (i32, Vec<u32>) {
        let mut translate = vec![u32::MAX; count];
        let result = unsafe {
            ffi::avm_shim_atom_table_ensure_atoms(
                self.0,
                encoded.as_ptr(),
                count,
                translate.as_mut_ptr(),
                opts,
            )
        };
        (result, translate)
    }

    fn get(&self, index: u32) -> Option<Vec<u8>> {
        let mut out = vec![0u8; 4096];
        let mut len = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_atom_table_get_atom_string(
                self.0,
                index,
                out.as_mut_ptr(),
                out.len(),
                &mut len,
            )
        };
        if !ok {
            return None;
        }
        assert!(len <= out.len());
        out.truncate(len);
        Some(out)
    }

    fn get_ptr_len(&self, index: u32) -> Option<Vec<u8>> {
        let mut out = vec![0u8; 4096];
        let mut len = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_atom_table_get_ptr_and_len(
                self.0,
                index,
                out.as_mut_ptr(),
                out.len(),
                &mut len,
            )
        };
        if !ok {
            return None;
        }
        assert!(len <= out.len());
        out.truncate(len);
        Some(out)
    }
}

impl Drop for AtomTableGuard {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_atom_table_destroy(self.0) }
    }
}

#[test]
fn atom_table_preserves_long_atom_lengths() {
    let table = AtomTableGuard::new();
    for len in [1023usize, 1024, 1025, 2047, 4095] {
        let data: Vec<u8> = (0..len).map(|i| (i % 251) as u8).collect();
        let (result, index) = table.ensure_atom(&data, 1);
        assert_eq!(result, 0, "len={len}");
        assert_eq!(
            table.get(index).as_deref(),
            Some(data.as_slice()),
            "len={len}"
        );
    }
}

#[test]
fn atom_table_get_atom_ptr_and_len_uses_stored_length() {
    let table = AtomTableGuard::new();
    let (result, index) = table.ensure_atom(b"abc", 1);
    assert_eq!(result, 0);
    assert_eq!(table.get_ptr_len(index).as_deref(), Some(&b"abc"[..]));

    // An invalid index used to take a second read lock and leak the first one,
    // and the returned length used to be taken from the first atom byte.
    assert_eq!(table.get_ptr_len(index + 1), None);
    let (result, next) = table.ensure_atom(b"def", 1);
    assert_eq!(result, 0);
    assert_eq!(next, index + 1);
    assert_eq!(table.get(next).as_deref(), Some(&b"def"[..]));
}

#[test]
fn atom_table_bulk_insert_preserves_indices() {
    // Larger than the single-batch node group length used to be representable
    // by its uint16_t len field.
    const COUNT: usize = 70_000;

    let mut encoded = Vec::with_capacity(COUNT * 5);
    for i in 0..COUNT {
        encoded.push(4);
        encoded.extend_from_slice(&(i as u32).to_le_bytes());
    }

    let table = AtomTableGuard::new();
    let (result, translate) = table.ensure_atoms(&encoded, COUNT, 0);
    assert_eq!(result, 0);
    assert_eq!(table.count(), COUNT);
    for (i, &index) in translate.iter().enumerate() {
        assert_eq!(index, i as u32, "i={i}");
    }

    for &i in &[0usize, 1, 4463, 4464, 65_535, 69_999] {
        let expected = (i as u32).to_le_bytes();
        assert_eq!(table.get(i as u32).as_deref(), Some(&expected[..]), "i={i}");
    }

    let last = ((COUNT - 1) as u32).to_le_bytes();
    let (result, index) = table.ensure_atom(&last, 2);
    assert_eq!(result, 0);
    assert_eq!(index, (COUNT - 1) as u32);
}

#[test]
fn atom_table_bulk_insert_deduplicates_atoms_within_batch() {
    let mut encoded = Vec::new();
    for atom in [&b"dup"[..], &b"dup"[..], &b"other"[..]] {
        encoded.push(atom.len() as u8);
        encoded.extend_from_slice(atom);
    }

    let table = AtomTableGuard::new();
    let (result, translate) = table.ensure_atoms(&encoded, 3, 0);
    assert_eq!(result, 0);
    // Both occurrences of "dup" used to get a fresh index, leaving two
    // identical atoms in the table.
    assert_eq!(translate, vec![0, 0, 1]);
    assert_eq!(table.count(), 2);
    assert_eq!(table.get(0).as_deref(), Some(&b"dup"[..]));
    assert_eq!(table.get(1).as_deref(), Some(&b"other"[..]));
}

#[test]
fn atom_table_round_trips_empty_copied_atom() {
    let table = AtomTableGuard::new();
    let (result, index) = table.ensure_atom(b"", 1);
    assert_eq!(result, 0);
    // A copied zero length atom must remain distinguishable from an invalid
    // index, where malloc(0) may return NULL.
    assert_eq!(table.get(index).as_deref(), Some(&b""[..]));

    let (result, existing) = table.ensure_atom(b"", 2);
    assert_eq!(result, 0);
    assert_eq!(existing, index);
    assert_eq!(table.count(), 1);
}

// ---------------------------------------------------------------------------
// term.c
// ---------------------------------------------------------------------------

struct GlobalGuard(*mut core::ffi::c_void);

impl GlobalGuard {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null());
        GlobalGuard(ptr)
    }

    fn compare(&self, a: &CompareTerm, b: &CompareTerm, exact: bool) -> i32 {
        let a = encode_compare_desc(a);
        let b = encode_compare_desc(b);
        let mut result = 0;
        let ok = unsafe {
            ffi::avm_shim_term_compare_desc(
                self.0,
                a.as_ptr(),
                a.len(),
                b.as_ptr(),
                b.len(),
                exact,
                &mut result,
            )
        };
        assert!(ok);
        result
    }
}

impl Drop for GlobalGuard {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_global_destroy(self.0) };
    }
}

#[test]
fn term_compare_improper_list_tails_compare_against_nil() {
    // The list case used to substitute invalid-term (a bottom element) for nil
    // tails. That inverted improper tails: [1, 2 | 3] compared 3 against
    // bottom and sorted above [1, 2], while BEAM compares 3 against nil
    // (number < nil) and sorts it below.
    const LESS: i32 = 2;
    const GREATER: i32 = 4;
    let global = GlobalGuard::new();
    let improper = CompareTerm::List(
        vec![CompareTerm::Int(1), CompareTerm::Int(2)],
        Box::new(CompareTerm::Int(3)),
    );
    let proper = CompareTerm::List(
        vec![CompareTerm::Int(1), CompareTerm::Int(2)],
        Box::new(CompareTerm::Nil),
    );
    assert_eq!(global.compare(&improper, &proper, false), LESS);
    assert_eq!(global.compare(&proper, &improper, false), GREATER);
}

// ---------------------------------------------------------------------------
// iff.c
// ---------------------------------------------------------------------------

fn scan_iff_tables(buf: &[u8]) -> (bool, [usize; IFF_TABLE_LEN], [usize; IFF_TABLE_LEN]) {
    let mut offsets = [usize::MAX; IFF_TABLE_LEN];
    let mut sizes = [usize::MAX; IFF_TABLE_LEN];
    let ok = unsafe {
        ffi::avm_shim_scan_iff(
            buf.as_ptr(),
            buf.len(),
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        )
    };
    (ok, offsets, sizes)
}

#[test]
fn scan_iff_header_only_beam_does_not_read_past_buffer() {
    // The scan loop used to be a do-while that read a chunk header at offset
    // 12 unconditionally, reading past a header-only (zero-chunk) BEAM.
    let beam = encode_beam(&IffCase { chunks: Vec::new() });
    let boxed: Box<[u8]> = beam.into_boxed_slice();
    let (ok, offsets, sizes) = scan_iff_tables(&boxed);
    assert!(ok);
    assert_eq!(offsets, [0; IFF_TABLE_LEN]);
    assert_eq!(sizes, [0; IFF_TABLE_LEN]);
}

#[test]
fn scan_iff_wrapping_chunk_size_does_not_loop_forever() {
    // A chunk size whose +8 wraps in 32 bits used to make the scan advance by
    // (almost) nothing and rescan the same header forever.
    let mut beam = encode_beam(&IffCase {
        chunks: vec![IffChunk {
            name: *b"AtU8",
            data: vec![1, 2, 3, 4],
        }],
    });
    beam[12 + 4..12 + 8].copy_from_slice(&0xFFFF_FFF8u32.to_be_bytes());
    let (ok, offsets, sizes) = scan_iff_tables(&beam);
    assert!(!ok);
    assert_eq!(offsets[0], 12);
    assert_eq!(&offsets[1..], &[0; IFF_TABLE_LEN - 1]);
    assert_eq!(sizes[0], 0xFFFF_FFF8);
    assert_eq!(&sizes[1..], &[0; IFF_TABLE_LEN - 1]);
}

// ---------------------------------------------------------------------------
// memory.c
// ---------------------------------------------------------------------------

#[test]
fn memory_estimate_usage_counts_empty_tuple() {
    // The empty tuple is a boxed arity-0 tuple and counts its header word.
    let desc = encode_compare_desc(&CompareTerm::Tuple(vec![]));
    let mut out = vec![0u8; 1024];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_memory_copy_run(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok);
    // Original descriptor is the 3-byte empty-tuple encoding.
    assert_eq!(out_len, 14);
    assert_eq!(&out[..3], &desc[..]);
    let estimate = u64::from_le_bytes(out[3..11].try_into().unwrap());
    assert_eq!(estimate, 1);
    assert_eq!(&out[11..14], &desc[..]);
}

// ---------------------------------------------------------------------------
// module.c / atom.c
// ---------------------------------------------------------------------------

#[test]
fn module_load_unknown_import_does_not_deref_null_nif() {
    // module_build_imported_functions_table used to evaluate
    // &nifs_get(mfa)->base unconditionally, dereferencing NULL for imports
    // that are neither BIFs nor NIFs (the common unresolved-call case).
    let case = BeamCase {
        atoms: vec![b"somesuchmod".to_vec(), b"somefun".to_vec()],
        long_format: false,
        imports: vec![(1, 2, 3)],
        exports: vec![],
    };
    let beam = encode_module_beam(&case);
    let glb = unsafe { ffi::avm_shim_global_new() };
    assert!(!glb.is_null());
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_load(
            glb,
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    unsafe { ffi::avm_shim_global_destroy(glb) };
    assert!(ok);
    let mut expected = vec![1u8];
    let push_atom = |buf: &mut Vec<u8>, bytes: &[u8]| {
        buf.extend_from_slice(&(bytes.len() as u64).to_le_bytes());
        buf.extend_from_slice(bytes);
    };
    push_atom(&mut expected, b"somesuchmod");
    expected.extend_from_slice(&2u64.to_le_bytes());
    push_atom(&mut expected, b"somesuchmod");
    push_atom(&mut expected, b"somefun");
    expected.extend_from_slice(&1u64.to_le_bytes());
    push_atom(&mut expected, b"somesuchmod");
    push_atom(&mut expected, b"somefun");
    expected.extend_from_slice(&0u64.to_le_bytes());
    assert_eq!(&out[..out_len], &expected[..], "module with unresolved import must load");
}

#[test]
fn module_load_long_import_names_stay_unresolved() {
    // atom_write_mfa used to memcpy the module name before its bounds check
    // (stack overflow for >260-byte names) and the import builder aborted
    // the load for MFA strings that do not fit. Long imports now stay
    // unresolved and the module loads.
    let long_atom = vec![b'x'; 300];
    let case = BeamCase {
        atoms: vec![b"m".to_vec(), long_atom],
        long_format: true,
        imports: vec![(2, 1, 0)],
        exports: vec![],
    };
    let beam = encode_module_beam(&case);
    let glb = unsafe { ffi::avm_shim_global_new() };
    assert!(!glb.is_null());
    let mut out = vec![0u8; 16384];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_load(
            glb,
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    unsafe { ffi::avm_shim_global_destroy(glb) };
    assert!(ok);
    let mut expected = vec![1u8];
    let push_atom = |buf: &mut Vec<u8>, bytes: &[u8]| {
        buf.extend_from_slice(&(bytes.len() as u64).to_le_bytes());
        buf.extend_from_slice(bytes);
    };
    push_atom(&mut expected, b"m");
    expected.extend_from_slice(&2u64.to_le_bytes());
    push_atom(&mut expected, b"m");
    push_atom(&mut expected, &vec![b'x'; 300]);
    expected.extend_from_slice(&1u64.to_le_bytes());
    push_atom(&mut expected, &vec![b'x'; 300]);
    push_atom(&mut expected, b"m");
    expected.extend_from_slice(&0u64.to_le_bytes());
    assert_eq!(&out[..out_len], &expected[..], "module with long unresolved import must load");
}

#[test]
fn bitstring_f32_preserves_subnormal_values() {
    // On targets where libgcc/Pico SDK float casts flush denormals (RP2040),
    // extracting a float32 subnormal used to return 0.0 when widened to double.
    let cases: &[([u8; 4], u64)] = &[
        ([0x00, 0x00, 0x00, 0x01], 0x36A0_0000_0000_0000),
        ([0x00, 0x4F, 0x00, 0x00], 0x3803_C000_0000_0000),
        ([0x00, 0x7F, 0xFF, 0xFF], 0x380F_FFFF_C000_0000),
        ([0x80, 0x00, 0x00, 0x01], 0xB6A0_0000_0000_0000),
        ([0x00, 0x80, 0x00, 0x00], 0x3810_0000_0000_0000),
    ];
    for &(bytes, expected_bits) in cases {
        let mut out = 0.0f64;
        let ok = unsafe {
            ffi::avm_shim_bitstring_extract_float(
                32,
                bytes.as_ptr(),
                bytes.len(),
                0,
                32,
                0,
                &mut out,
            )
        };
        assert!(ok, "bytes={bytes:?}");
        assert_eq!(out.to_bits(), expected_bits, "bytes={bytes:?}");
    }
}


#[test]
fn module_line_table_truncated_line_refs_does_not_read_past_chunk() {
    // A Line chunk with num_refs = 1 but no line-ref bytes used to pass the
    // end-of-buffer check (pos - data > len) and read one byte past the chunk.
    let mut line_data = Vec::new();
    line_data.extend_from_slice(&0u32.to_be_bytes()); // version
    line_data.extend_from_slice(&0u32.to_be_bytes()); // flags
    line_data.extend_from_slice(&0u32.to_be_bytes()); // num_instr
    line_data.extend_from_slice(&1u32.to_be_bytes()); // num_refs
    line_data.extend_from_slice(&0u32.to_be_bytes()); // num_filenames
    let beam = encode_module_beam_with_line(&line_data);
    let offsets = [0u32, 1u32];
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_line_run(
            beam.as_ptr(),
            beam.len(),
            offsets.as_ptr(),
            offsets.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module line shim failed");
    out.truncate(out_len);
    assert_eq!(out, vec![1, 0, 0, 0], "expected loaded, no line chunk, two misses");
}

fn run_module_literal_beam(beam: &[u8], indices: &[i32]) -> Vec<u8> {
    let mut out = vec![0u8; 8192];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_literal_run(
            beam.as_ptr(),
            beam.len(),
            indices.as_ptr(),
            indices.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module literal shim failed");
    out.truncate(out_len);
    out
}

fn run_module_type_beam(beam: &[u8], indices: &[i32]) -> Vec<Option<CompareTerm>> {
    let mut out = vec![0u8; 8192];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_type_run(
            beam.as_ptr(),
            beam.len(),
            indices.as_ptr(),
            indices.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module type shim failed");
    out.truncate(out_len);
    assert_eq!(out[0], 1, "module must load");
    let mut pos = 1usize;
    let mut results = Vec::new();
    for _ in indices {
        let present = out[pos];
        pos += 1;
        if present == 0 {
            results.push(None);
        } else {
            assert_eq!(present, 1);
            let (term, used) = parse_compare_desc_prefix(&out[pos..]).expect("valid descriptor");
            pos += used;
            results.push(Some(term));
        }
    }
    assert_eq!(pos, out.len());
    results
}

#[test]
fn module_type_truncated_chunk_and_negative_index_are_safe() {
    let any = CompareTerm::Atom(b"any".to_vec());
    for chunk in [vec![], vec![0, 0, 0, 3, 0, 0, 0, 1]] {
        let beam = encode_module_beam_with_chunks(vec![IffChunk {
            name: *b"Type",
            data: chunk,
        }])
        .into_boxed_slice();
        let results = run_module_type_beam(&beam, &[0, -1]);
        assert_eq!(results, vec![Some(any.clone()), Some(any.clone())]);
    }

    // A valid one-entry Type chunk: only index 0 is t_atom; negative indices
    // used to fall through the unsigned bounds check and read entry 0.
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"Type",
        data: vec![0, 0, 0, 3, 0, 0, 0, 1, 0x00, 0x01],
    }])
    .into_boxed_slice();
    let results = run_module_type_beam(&beam, &[0, -1, 1, i32::MIN]);
    assert_eq!(
        results,
        vec![
            Some(CompareTerm::Atom(b"t_atom".to_vec())),
            Some(any.clone()),
            Some(any.clone()),
            Some(any),
        ]
    );

    // V4 bitstring type with unit encoded as 255 (meaning 256) used to wrap
    // in a uint8_t and decode as unit 0.
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"Type",
        data: vec![0, 0, 0, 4, 0, 0, 0, 1, 0x80, 0x02, 0xFF],
    }])
    .into_boxed_slice();
    let results = run_module_type_beam(&beam, &[0]);
    assert_eq!(
        results,
        vec![Some(CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"t_bs_matchable".to_vec()),
            CompareTerm::Int(256),
        ]))]
    );
}

#[test]
fn module_literal_truncated_or_bad_table_fails_load() {
    let cases: Vec<(&[u8; 4], Vec<u8>)> = vec![
        // LitU count = 1, but no entry size follows.
        (b"LitU", vec![0, 0, 0, 1]),
        // LitU count = 1, entry size = 100, but no entry data follows.
        (b"LitU", vec![0, 0, 0, 1, 0, 0, 0, 100]),
        // LitT shorter than its 4-byte uncompressed-size header.
        (b"LitT", vec![0, 0]),
        // Uncompressed LitT header with no literal table.
        (b"LitT", vec![0, 0, 0, 0]),
    ];
    for (name, data) in cases {
        let beam = encode_module_beam_with_chunks(vec![IffChunk {
            name: *name,
            data,
        }])
        .into_boxed_slice();
        let out = run_module_literal_beam(&beam, &[0]);
        assert_eq!(out, vec![0], "chunk={:?}", name);
    }
}

#[test]
fn module_literal_zero_size_entry_and_invalid_indices_are_safe() {
    // An entry with size 0 is in bounds for the table, but there is no term
    // byte to read. Invalid indices must not index literals_table either.
    let table = encode_literal_table(&[Vec::new()]);
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: table,
    }])
    .into_boxed_slice();
    let out = run_module_literal_beam(&beam, &[-1, 0, 1, i32::MIN, i32::MAX]);
    assert_eq!(out[0], 1, "table itself is structurally valid");
    assert_eq!(&out[1..9], &1u64.to_le_bytes());
    assert_eq!(&out[9..], &[0u8; 5]);
}

#[test]
fn module_lit_t_compressed_literal_loads() {
    let entry = LiteralSpec::Atom(b"ok".to_vec());
    let table = encode_literal_table(&[entry.encode_etf()]);
    let payload = encode_literal_chunk_payload(LiteralChunkKind::LitTCompressed, &table);
    let beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitT",
        data: payload,
    }])
    .into_boxed_slice();
    let out = run_module_literal_beam(&beam, &[0]);
    assert_eq!(out[0], 1, "compressed LitT must load");
    assert_eq!(&out[1..9], &1u64.to_le_bytes());
    assert_eq!(out[9], 1);
    let (term, used) = parse_compare_desc_prefix(&out[10..]).unwrap();
    assert_eq!(used, out.len() - 10);
    assert_eq!(term, CompareTerm::Atom(b"ok".to_vec()));
}

#[test]
fn external_term_safe_long_export_atoms_do_not_abort() {
    // EXPORT_EXT whose module and function are existing 255-byte atoms: the
    // MFA formatter's fixed buffer was too small, aborting the VM instead of
    // rejecting the unresolved export under [safe].
    let mut body = vec![113u8];
    body.push(119);
    body.push(255);
    body.extend_from_slice(&[b'm'; 255]);
    body.push(119);
    body.push(255);
    body.extend_from_slice(&[b'f'; 255]);
    body.extend_from_slice(&[97, 1]);
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_external_safe_run(
            body.as_ptr(),
            body.len(),
            true,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "external safe shim failed");
    out.truncate(out_len);
    assert_eq!(out[0], 1, "atoms exist, so validation succeeds");
    // bytes_read, required_stack_ok, descriptor_ok
    assert_eq!(u64::from_le_bytes(out[1..9].try_into().unwrap()), body.len() as u64);
    assert_eq!(out[9], 1, "required_stack must be >= 1");
    let mut pos = 1 + 8 + 1;
    assert_eq!(out[pos], 0, "unresolved export must fail deserialization");
    pos += 1;
    assert_eq!(out[pos], 0, "no atoms may be created");
    pos += 1;
    assert_eq!(pos, out.len());
}

#[test]
fn term_reuse_binary_rejects_size_overflow() {
    // A refc binary reused with an oversized target size wrapped
    // sizeof(RefcBinary) + size and then grew a negative memset length.
    let input = encode_term_reuse_case(&TermReuseCase {
        kind: 1,
        alias_refcount_gt1: false,
        trailing_bits: 0,
        data: vec![1, 2, 3, 4],
        new_size: u64::MAX,
    });
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_reuse_binary_run(
            input.as_ptr(),
            input.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "term reuse shim failed");
    assert_eq!(&out[..out_len], &[0]);
}

#[test]
fn module_rejects_chunk_size_past_end_of_binary() {
    let mut beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitU",
        data: vec![0, 0, 0, 1],
    }]);
    let mut pos = 12usize;
    let mut lit_pos = None;
    while pos + 8 <= beam.len() {
        let size = u32::from_be_bytes(beam[pos + 4..pos + 8].try_into().unwrap()) as usize;
        if &beam[pos..pos + 4] == b"LitU" {
            lit_pos = Some(pos);
            break;
        }
        pos += ((size + 8 + 3) / 4) * 4;
    }
    let pos = lit_pos.expect("LitU chunk");
    let oversized = (beam.len() - pos) as u32 + 1;
    beam[pos + 4..pos + 8].copy_from_slice(&oversized.to_be_bytes());
    let beam = beam.into_boxed_slice();
    let out = run_module_literal_beam(&beam, &[0]);
    assert_eq!(out, vec![0]);
}


#[test]
fn ssl_init_resource_cleanup_on_heap_limit_is_safe() {
    // Releasing the freshly allocated resources used to run their deinit
    // functions on uninitialized mbedTLS contexts when ensuring heap space
    // failed.
    for name in [
        "ssl:nif_entropy_init/0",
        "ssl:nif_ctr_drbg_init/0",
        "ssl:nif_init/0",
        "ssl:nif_config_init/0",
    ] {
        let mut ops = Vec::new();
        ops.push(name.len() as u8);
        ops.extend_from_slice(name.as_bytes());
        ops.push(1); // heap growth limit
        ops.push(0); // slot
        ops.push(0); // argc
        let mut out = vec![0u8; 4096];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_posix_run(
                ops.as_ptr(),
                ops.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        };
        assert!(ok, "{name}: shim failed");
        assert_eq!(out[0], 1, "{name}: expected a raised error");
        let len = u16::from_le_bytes([out[1], out[2]]) as usize;
        let (term, used) =
            parse_compare_desc_prefix(&out[3..3 + len]).expect("invalid reason descriptor");
        assert_eq!(used, len);
        assert_eq!(
            term,
            CompareTerm::Atom(b"out_of_memory".to_vec()),
            "{name}"
        );
        let trailer = 3 + len;
        assert_eq!(out_len, trailer + 9, "{name}: unexpected output length");
        assert_eq!(out[trailer], 0, "{name}: leaked resource or binary");
        let leaked_fds = i64::from_le_bytes(out[trailer + 1..out_len].try_into().unwrap());
        assert_eq!(leaked_fds, 0, "{name}: leaked {leaked_fds} file descriptors");
    }
}
