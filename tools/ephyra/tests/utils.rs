//! Properties for `utils.c` and `utils.h` integer helpers.

use atomvm_ephyra::{
    align_cases, ffi, int_parse_cases, int_shift_cases, int_write_cases, AlignCase, IntParseCase,
    IntShiftCase, IntWriteCase, BUF_TO_INT64_REJECT_SIGN,
};

fn reference_write(value: i64, base: u32) -> String {
    const DIGITS: &[u8] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    if value == 0 {
        return "0".to_string();
    }
    let negative = value < 0;
    let mut magnitude = value.unsigned_abs();
    let mut out = Vec::new();
    while magnitude != 0 {
        out.push(DIGITS[(magnitude % base as u64) as usize]);
        magnitude /= base as u64;
    }
    if negative {
        out.push(b'-');
    }
    out.reverse();
    String::from_utf8(out).unwrap()
}

#[ephyra::test(gen = int_write_cases())]
fn int64_write_to_ascii_buf_matches_reference(case: IntWriteCase) {
    let mut out = [0xAAu8; 80];
    let len = unsafe {
        ffi::avm_shim_int64_write_to_ascii_buf(case.value, case.base, out.as_mut_ptr(), out.len())
    };
    let expected = reference_write(case.value, case.base);
    assert_ne!(len, usize::MAX);
    assert_eq!(
        len,
        expected.len(),
        "value={} base={}",
        case.value,
        case.base
    );
    assert_eq!(out[len], 0);
    assert!(
        out[len + 1..].iter().all(|&b| b == 0xAA),
        "tail overwritten for value={} base={}",
        case.value,
        case.base
    );
    let actual = std::str::from_utf8(&out[..len]).unwrap();
    assert_eq!(actual, expected, "value={} base={}", case.value, case.base);
}

#[ephyra::test(gen = int_write_cases())]
fn intptr_write_to_ascii_buf_matches_reference(case: IntWriteCase) {
    // intptr_t is the native pointer-sized integer; the generated i64 values
    // are truncated to that width before formatting.
    let truncated = case.value as isize as i64;
    let mut out = [0xAAu8; 80];
    let len = unsafe {
        ffi::avm_shim_intptr_write_to_ascii_buf(truncated, case.base, out.as_mut_ptr(), out.len())
    };
    let expected = reference_write(truncated, case.base);
    assert_ne!(len, usize::MAX);
    assert_eq!(
        len,
        expected.len(),
        "value={} base={}",
        truncated,
        case.base
    );
    assert_eq!(out[len], 0);
    assert!(
        out[len + 1..].iter().all(|&b| b == 0xAA),
        "tail overwritten for value={} base={}",
        truncated,
        case.base
    );
    let actual = std::str::from_utf8(&out[..len]).unwrap();
    assert_eq!(actual, expected, "value={} base={}", truncated, case.base);
}

fn char_to_base_n_digit(c: u8) -> u32 {
    if c.is_ascii_digit() {
        (c - b'0') as u32
    } else {
        let upper = c & 0xDF;
        if upper.is_ascii_uppercase() {
            10 + (upper - b'A') as u32
        } else {
            36
        }
    }
}

fn reference_parse(bytes: &[u8], base: u32, options: u32) -> Option<(usize, i64)> {
    if bytes.is_empty() {
        return None;
    }
    let mut i = 0usize;
    let mut negative = false;
    if options & BUF_TO_INT64_REJECT_SIGN == 0 {
        if bytes[0] == b'-' {
            negative = true;
            i = 1;
        } else if bytes[0] == b'+' {
            i = 1;
        }
    }
    if i >= bytes.len() {
        return None;
    }
    while i < bytes.len() - 1 && bytes[i] == b'0' {
        i += 1;
    }
    let mut acc = 0i128;
    for (idx, &byte) in bytes.iter().enumerate().skip(i) {
        let digit = char_to_base_n_digit(byte);
        if digit >= base {
            return None;
        }
        let signed_digit = if negative {
            -(digit as i128)
        } else {
            digit as i128
        };
        let next = acc * base as i128 + signed_digit;
        if !(i64::MIN as i128..=i64::MAX as i128).contains(&next) {
            return Some((idx, acc as i64));
        }
        acc = next;
    }
    Some((bytes.len(), acc as i64))
}

#[ephyra::test(gen = int_parse_cases())]
fn int64_parse_ascii_buf_matches_reference(case: IntParseCase) {
    let mut value = i64::from_le_bytes(*b"\xEF\xCD\xAB\x89\x67\x45\x23\x01");
    let pos = unsafe {
        ffi::avm_shim_int64_parse_ascii_buf(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.base,
            case.options as i32,
            &mut value,
        )
    };
    match reference_parse(&case.bytes, case.base, case.options) {
        None => assert_eq!(
            pos,
            -1,
            "bytes={:?} base={} options={} parsed value={value}",
            String::from_utf8_lossy(&case.bytes),
            case.base,
            case.options
        ),
        Some((expected_pos, expected_value)) => {
            assert_eq!(
                pos,
                expected_pos as i32,
                "bytes={:?} base={} options={}",
                String::from_utf8_lossy(&case.bytes),
                case.base,
                case.options
            );
            assert_eq!(
                value,
                expected_value,
                "bytes={:?} base={} options={}",
                String::from_utf8_lossy(&case.bytes),
                case.base,
                case.options
            );
        }
    }
}

#[ephyra::test(gen = align_cases())]
fn size_alignment_helpers_match_reference(case: AlignCase) {
    let expected_up = if case.align == 0 {
        case.n
    } else {
        ((case.n + case.align - 1) / case.align) * case.align
    };
    let expected_down = if case.align == 0 {
        case.n
    } else {
        (case.n / case.align) * case.align
    };
    let actual_up = unsafe { ffi::avm_shim_size_align_up(case.n, case.align) };
    let actual_down = unsafe { ffi::avm_shim_size_align_down(case.n, case.align) };
    assert_eq!(actual_up, expected_up, "n={} align={}", case.n, case.align);
    assert_eq!(
        actual_down, expected_down,
        "n={} align={}",
        case.n, case.align
    );
    if case.align != 0 && case.align.is_power_of_two() {
        let expected_pow2 = (case.n + (case.align - 1)) & !(case.align - 1);
        let actual_pow2 = unsafe { ffi::avm_shim_size_align_up_pow2(case.n, case.align) };
        assert_eq!(
            actual_pow2, expected_pow2,
            "n={} align={}",
            case.n, case.align
        );
    }
}

fn reference_bsr64(value: i64, shift: usize) -> i64 {
    if shift >= 64 {
        if value < 0 {
            -1
        } else {
            0
        }
    } else {
        value >> shift
    }
}

fn reference_bsr32(value: i32, shift: usize) -> i32 {
    if shift >= 32 {
        if value < 0 {
            -1
        } else {
            0
        }
    } else {
        value >> shift
    }
}

#[ephyra::test(gen = int_shift_cases())]
fn utils_integer_helpers_match_reference(case: IntShiftCase) {
    let value = case.value;
    let value32 = value as i32;
    let shift = case.shift;

    assert_eq!(
        unsafe { ffi::avm_shim_int64_safe_unsigned_abs(value) },
        value.unsigned_abs()
    );
    assert_eq!(
        unsafe { ffi::avm_shim_int32_safe_unsigned_abs(value32) },
        value32.unsigned_abs()
    );
    assert_eq!(
        unsafe { ffi::avm_shim_int64_is_int32(value) },
        (i32::MIN as i64..=i32::MAX as i64).contains(&value)
    );

    assert_eq!(
        unsafe { ffi::avm_shim_uint32_does_overflow_int32(value32 as u32, true) },
        (value32 as u32) > (i32::MAX as u32) + 1
    );
    assert_eq!(
        unsafe { ffi::avm_shim_uint32_does_overflow_int32(value32 as u32, false) },
        (value32 as u32) > i32::MAX as u32
    );
    assert_eq!(
        unsafe { ffi::avm_shim_uint64_does_overflow_int64(value as u64, true) },
        (value as u64) > (i64::MAX as u64) + 1
    );
    assert_eq!(
        unsafe { ffi::avm_shim_uint64_does_overflow_int64(value as u64, false) },
        (value as u64) > i64::MAX as u64
    );

    let u32_value = value as u32;
    let u64_value = value as u64;
    assert_eq!(
        unsafe { ffi::avm_shim_int32_neg_unsigned(u32_value) },
        u32_value.wrapping_neg() as i32
    );
    assert_eq!(
        unsafe { ffi::avm_shim_int64_neg_unsigned(u64_value) },
        u64_value.wrapping_neg() as i64
    );
    for negative in [false, true] {
        let expected32 = if negative {
            u32_value.wrapping_neg() as i32
        } else {
            u32_value as i32
        };
        let expected64 = if negative {
            u64_value.wrapping_neg() as i64
        } else {
            u64_value as i64
        };
        assert_eq!(
            unsafe { ffi::avm_shim_int32_cond_neg_unsigned(u32_value, negative) },
            expected32
        );
        assert_eq!(
            unsafe { ffi::avm_shim_int64_cond_neg_unsigned(u64_value, negative) },
            expected64
        );
    }

    assert_eq!(
        unsafe { ffi::avm_shim_int64_bsr_safe(value, shift) },
        reference_bsr64(value, shift),
        "value={value} shift={shift}"
    );
    assert_eq!(
        unsafe { ffi::avm_shim_int32_bsr_safe(value32, shift) },
        reference_bsr32(value32, shift),
        "value={value32} shift={shift}"
    );
    if shift < 64 {
        assert_eq!(
            unsafe { ffi::avm_shim_int64_bsr(value, shift) },
            value >> shift
        );
    }
    if shift < 32 {
        assert_eq!(
            unsafe { ffi::avm_shim_int32_bsr(value32, shift) },
            value32 >> shift
        );
    }

    let (expected_out64, expected_overflow64) = if shift >= 64 {
        (0i64, value != 0)
    } else {
        let result = ((value as u64) << shift) as i64;
        (result, (result >> shift) != value)
    };
    let mut out64 = 0x1234i64;
    let overflow64 = unsafe { ffi::avm_shim_int64_bsl_overflow(value, shift, &mut out64) };
    assert_eq!(out64, expected_out64, "value={value} shift={shift}");
    assert_eq!(
        overflow64, expected_overflow64,
        "value={value} shift={shift}"
    );

    let (expected_out32, expected_overflow32) = if shift >= 32 {
        (0i32, value32 != 0)
    } else {
        let result = ((value32 as u32) << shift) as i32;
        (result, (result >> shift) != value32)
    };
    let mut out32 = 0x1234i32;
    let overflow32 = unsafe { ffi::avm_shim_int32_bsl_overflow(value32, shift, &mut out32) };
    assert_eq!(out32, expected_out32, "value={value32} shift={shift}");
    assert_eq!(
        overflow32, expected_overflow32,
        "value={value32} shift={shift}"
    );
}

#[ephyra::test(gen = int_write_cases())]
fn utils_unaligned_and_endian_macros_match_reference(case: IntWriteCase) {
    let v64 = case.value as u64;
    let v32 = v64 as u32;
    let v16 = v64 as u16;
    for off in 0..8usize {
        let mut buf = [0xA5u8; 32];
        unsafe {
            ffi::avm_shim_write_64_unaligned(buf.as_mut_ptr().add(off), v64);
        }
        assert_eq!(&buf[off..off + 8], &v64.to_be_bytes());
        assert!(buf[..off].iter().all(|&b| b == 0xA5));
        assert!(buf[off + 8..].iter().all(|&b| b == 0xA5));
        assert_eq!(
            unsafe { ffi::avm_shim_read_64_unaligned(buf.as_ptr().add(off)) },
            v64
        );

        let mut buf32 = [0xA5u8; 24];
        unsafe {
            ffi::avm_shim_write_32_unaligned(buf32.as_mut_ptr().add(off), v32);
        }
        assert_eq!(&buf32[off..off + 4], &v32.to_be_bytes());
        assert!(buf32[..off].iter().all(|&b| b == 0xA5));
        assert!(buf32[off + 4..].iter().all(|&b| b == 0xA5));
        assert_eq!(
            unsafe { ffi::avm_shim_read_32_unaligned(buf32.as_ptr().add(off)) },
            v32
        );

        let mut buf16 = [0xA5u8; 16];
        unsafe {
            ffi::avm_shim_write_16_unaligned(buf16.as_mut_ptr().add(off), v16);
        }
        assert_eq!(&buf16[off..off + 2], &v16.to_be_bytes());
        assert!(buf16[..off].iter().all(|&b| b == 0xA5));
        assert!(buf16[off + 2..].iter().all(|&b| b == 0xA5));
        assert_eq!(
            unsafe { ffi::avm_shim_read_16_unaligned(buf16.as_ptr().add(off)) },
            v16
        );
    }

    let aligned_val: u32 = u32::from_ne_bytes(v32.to_be_bytes());
    assert_eq!(
        unsafe { ffi::avm_shim_read_32_aligned(&aligned_val) },
        v32
    );
    assert_eq!(
        unsafe { ffi::avm_shim_endian_swap_16(v16) },
        v16.to_be()
    );
    assert_eq!(
        unsafe { ffi::avm_shim_endian_swap_32(v32) },
        v32.to_be()
    );
}
