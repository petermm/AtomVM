//! Deterministic regression tests for bugs found by the Ephyra properties.
//!
//! Each test pins a minimal input that previously triggered undefined
//! behaviour, an out-of-bounds access, or an incorrect result in
//! `src/libAtomVM/bitstring.c`, `src/libAtomVM/external_term.c`,
//! `src/libAtomVM/intn.c`, `src/libAtomVM/term.h` or
//! `src/libAtomVM/unicode.h`.

use atomvm_ephyra::{ffi, BUF_TO_INT64_REJECT_SIGN, INTN_NEGATIVE, INTN_POSITIVE};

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
