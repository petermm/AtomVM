//! Properties for `float_utils.c` and `unlocalized.c`.

use atomvm_ephyra::{
    bare_float_cases, ffi, float_format_cases, BareFloatCase, FloatFormatCase,
    FLOAT_FORMAT_DECIMALS, FLOAT_FORMAT_DECIMALS_COMPACT, FLOAT_FORMAT_SCIENTIFIC,
    FLOAT_FORMAT_SHORT,
};

const FORMAT_BUF_LEN: usize = 512;
const DOUBLE_WRITE_BUF_LEN: usize = 256;

fn trim_compact(reference: &str) -> String {
    let bytes = reference.as_bytes();
    let Some(dot) = bytes.iter().position(|&b| b == b'.') else {
        return reference.to_string();
    };
    let mut end = bytes.len();
    while end > dot + 2 && bytes[end - 1] == b'0' {
        end -= 1;
    }
    reference[..end].to_string()
}

fn reference_format(value: f64, format: u32, precision: i32) -> String {
    let scientific = i32::from(format == FLOAT_FORMAT_SCIENTIFIC);
    let mut buf = vec![0u8; FORMAT_BUF_LEN];
    let len = unsafe {
        ffi::avm_shim_reference_format_double(
            value,
            scientific,
            precision,
            buf.as_mut_ptr(),
            buf.len(),
        )
    };
    assert!(len >= 0, "reference formatting failed");
    String::from_utf8(buf[..len as usize].to_vec()).unwrap()
}

#[test]
fn reference_format_handles_output_longer_than_float_buffer() {
    let reference = reference_format(f64::MAX, FLOAT_FORMAT_DECIMALS, 30);
    assert!(reference.len() >= DOUBLE_WRITE_BUF_LEN);
    assert!(reference.starts_with("17976931348623157"));
    let mut out = [0u8; FORMAT_BUF_LEN];
    let len = unsafe {
        ffi::avm_shim_double_write_to_ascii_buf(
            f64::MAX,
            FLOAT_FORMAT_DECIMALS as i32,
            30,
            out.as_mut_ptr(),
            out.len(),
        )
    };
    assert_eq!(len, -1);
}

#[ephyra::test(gen = float_format_cases())]
fn double_write_to_ascii_buf_matches_reference(case: FloatFormatCase) {
    let value = f64::from_bits(case.bits);
    assert!(value.is_finite());
    let mut out = vec![0xAAu8; FORMAT_BUF_LEN];
    let len = unsafe {
        ffi::avm_shim_double_write_to_ascii_buf(
            value,
            case.format as i32,
            case.precision,
            out.as_mut_ptr(),
            out.len(),
        )
    };

    if case.format == FLOAT_FORMAT_SHORT {
        // Short formatting must roundtrip; exact Grisu3 fallback differences
        // from the shortest representation are pinned in
        // `known_grisu3_fallback_expected_failures`.
        assert!(
            len > 0,
            "short formatting failed for bits={:#018x}",
            case.bits
        );
        let len = len as usize;
        assert_eq!(out[len], 0);
        let actual = std::str::from_utf8(&out[..len]).unwrap();
        assert!(
            actual.contains('.'),
            "short output must have a decimal point: {actual:?} value={value:?}"
        );
        assert!(
            !actual.contains('E') && !actual.contains("e+"),
            "short output exponent format: {actual:?} value={value:?}"
        );
        let parsed: f64 = actual
            .parse()
            .unwrap_or_else(|err| panic!("cannot parse {actual:?} from {value:?}: {err}"));
        assert_eq!(
            parsed.to_bits(),
            case.bits,
            "short output {actual:?} does not roundtrip {value:?}"
        );
        if value.abs() >= 9_007_199_254_740_992.0 {
            assert!(
                actual.contains('e'),
                "short output for value >= 2^53 should be scientific: {actual:?} value={value:?}"
            );
        }
        return;
    }

    let raw_reference = reference_format(value, case.format, case.precision);
    if raw_reference.len() >= DOUBLE_WRITE_BUF_LEN {
        assert_eq!(
            len, -1,
            "expected truncation for value={value:?} format={} precision={}",
            case.format, case.precision
        );
        return;
    }
    let expected = if case.format == FLOAT_FORMAT_DECIMALS_COMPACT {
        trim_compact(&raw_reference)
    } else {
        raw_reference
    };
    assert_eq!(
        len,
        expected.len() as i32,
        "value={value:?} bits={:#018x} format={} precision={} expected={expected:?}",
        case.bits,
        case.format,
        case.precision
    );
    let len = len as usize;
    assert_eq!(out[len], 0);
    assert_eq!(out[len + 1], 0xAA);
    let actual = std::str::from_utf8(&out[..len]).unwrap();
    assert_eq!(
        actual, expected,
        "value={value:?} bits={:#018x} format={} precision={}",
        case.bits, case.format, case.precision
    );
}

#[test]
fn double_write_known_values_and_invalid_format() {
    fn format(value: f64, fmt: i32, precision: i32) -> String {
        let mut buf = vec![0u8; FORMAT_BUF_LEN];
        let len = unsafe {
            ffi::avm_shim_double_write_to_ascii_buf(
                value,
                fmt,
                precision,
                buf.as_mut_ptr(),
                buf.len(),
            )
        };
        assert!(len >= 0);
        String::from_utf8(buf[..len as usize].to_vec()).unwrap()
    }

    assert_eq!(format(1.5, FLOAT_FORMAT_SHORT as i32, 0), "1.5");
    assert_eq!(format(3.14, FLOAT_FORMAT_SHORT as i32, 0), "3.14");
    assert_eq!(format(0.1, FLOAT_FORMAT_SHORT as i32, 0), "0.1");
    assert_eq!(format(-0.0, FLOAT_FORMAT_SHORT as i32, 0), "-0.0");
    assert_eq!(format(1000.0, FLOAT_FORMAT_SHORT as i32, 0), "1.0e3");
    assert_eq!(format(1.0e20, FLOAT_FORMAT_SHORT as i32, 0), "1.0e20");
    assert_eq!(format(1.5, FLOAT_FORMAT_SCIENTIFIC as i32, 2), "1.50e+00");
    assert_eq!(format(1.5, FLOAT_FORMAT_DECIMALS as i32, 4), "1.5000");
    assert_eq!(format(1.5, FLOAT_FORMAT_DECIMALS_COMPACT as i32, 4), "1.5");
    assert_eq!(format(1.5, FLOAT_FORMAT_DECIMALS_COMPACT as i32, 1), "1.5");
    let mut buf = [0u8; FORMAT_BUF_LEN];
    let len =
        unsafe { ffi::avm_shim_double_write_to_ascii_buf(1.5, 99, 0, buf.as_mut_ptr(), buf.len()) };
    assert_eq!(len, -1);
    assert_eq!(buf[0], 0);
}

fn format_short(value: f64) -> String {
    let mut buf = vec![0u8; FORMAT_BUF_LEN];
    let len = unsafe {
        ffi::avm_shim_double_write_to_ascii_buf(
            value,
            FLOAT_FORMAT_SHORT as i32,
            0,
            buf.as_mut_ptr(),
            buf.len(),
        )
    };
    assert!(len > 0);
    String::from_utf8(buf[..len as usize].to_vec()).unwrap()
}

#[test]
fn known_grisu3_fallback_expected_failures() {
    // Grisu3 cannot always produce the shortest representation. These values
    // intentionally take the printf fallback, so a strict shortest-output
    // oracle fails on them. Pin the AtomVM output and the shorter canonical
    // spelling so a change in either is detected.
    let expected_failures: &[(f64, &str, &str)] = &[
        (1.0e23, "9.9999999999999992e22", "1.0e23"),
        (-1.0e23, "-9.9999999999999992e22", "-1.0e23"),
        (9.0e-265, "9.0000000000000006e-265", "9.0e-265"),
        (
            5.423717798060526e125,
            "5.4237177980605264e125",
            "5.423717798060526e125",
        ),
        (
            1.372371880954233e-288,
            "1.3723718809542329e-288",
            "1.372371880954233e-288",
        ),
        (
            1.979740120616623e16,
            "1.9797401206166232e16",
            "1.979740120616623e16",
        ),
        (
            2.204209551024847e16,
            "2.2042095510248472e16",
            "2.204209551024847e16",
        ),
    ];

    for &(value, expected, shortest) in expected_failures {
        let actual = format_short(value);
        assert_eq!(
            actual, expected,
            "Grisu3 fallback output changed for {value:?}"
        );
        assert_ne!(actual, shortest, "{value:?} unexpectedly became shortest");
        assert_eq!(actual.parse::<f64>().unwrap().to_bits(), value.to_bits());
        assert_eq!(shortest.parse::<f64>().unwrap().to_bits(), value.to_bits());
    }
}

#[test]
fn short_format_fixes_single_digit_exponents_and_roundtrips() {
    let fallback_bits = 0x3eec770d17c4dca7u64;
    assert_eq!(
        format_short(f64::from_bits(fallback_bits)),
        "1.3573190465450349e-5"
    );

    let mut buf = [0u8; FORMAT_BUF_LEN];
    let mut seed = 0x1234_5678_9abc_def0u64;
    for _ in 0..150_000 {
        seed = seed
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        let exp = if seed & 1 == 0 {
            (seed >> 52) & 0x7FF
        } else {
            ((seed >> 52) % 120) + 950
        };
        let bits = (exp << 52) | (seed & 0x000F_FFFF_FFFF_FFFF);
        let value = f64::from_bits(bits);
        if !value.is_finite() || value <= 0.0 {
            continue;
        }
        let len = unsafe {
            ffi::avm_shim_double_write_to_ascii_buf(
                value,
                FLOAT_FORMAT_SHORT as i32,
                0,
                buf.as_mut_ptr(),
                buf.len(),
            )
        };
        assert!(len > 0, "short format failed for bits={bits:#018x}");
        let text = std::str::from_utf8(&buf[..len as usize]).unwrap();
        assert!(text.contains('.'), "short output {text:?} for bits={bits:#018x}");
        assert!(
            !text.contains('E') && !text.contains("e+"),
            "short exponent format {text:?} for bits={bits:#018x}"
        );
        assert_eq!(
            text.parse::<f64>().unwrap().to_bits(),
            bits,
            "short output {text:?} does not roundtrip bits={bits:#018x}"
        );
    }
}

fn reference_valid_bare_float(bytes: &[u8]) -> bool {
    let mut pos = 0usize;
    let len = bytes.len();
    if len == 0 {
        return false;
    }
    if bytes[pos] == b'+' || bytes[pos] == b'-' {
        pos += 1;
    }
    if pos >= len || !bytes[pos].is_ascii_digit() {
        return false;
    }
    while pos < len && bytes[pos].is_ascii_digit() {
        pos += 1;
    }
    if pos >= len || bytes[pos] != b'.' {
        return false;
    }
    pos += 1;
    if pos >= len || !bytes[pos].is_ascii_digit() {
        return false;
    }
    while pos < len && bytes[pos].is_ascii_digit() {
        pos += 1;
    }
    if pos < len && (bytes[pos] == b'e' || bytes[pos] == b'E') {
        pos += 1;
        if pos < len && (bytes[pos] == b'+' || bytes[pos] == b'-') {
            pos += 1;
        }
        if pos >= len || !bytes[pos].is_ascii_digit() {
            return false;
        }
        while pos < len && bytes[pos].is_ascii_digit() {
            pos += 1;
        }
    }
    pos == len
}

#[ephyra::test(gen = bare_float_cases())]
fn unlocalized_float_validation_and_parse(case: BareFloatCase) {
    let bytes = &case.bytes;
    let actual_valid = unsafe {
        ffi::avm_shim_unlocalized_validate_bare_float_format(bytes.as_ptr(), bytes.len())
    };
    let expected_valid = reference_valid_bare_float(bytes);
    assert_eq!(
        actual_valid,
        expected_valid,
        "bytes={:?}",
        String::from_utf8_lossy(bytes)
    );

    let mut value = 123.25f64;
    let ret = unsafe { ffi::avm_shim_unlocalized_strtod(bytes.as_ptr(), bytes.len(), &mut value) };
    if !expected_valid || bytes.len() >= 256 {
        assert_eq!(ret, -1, "expected rejection for {:?}", bytes);
        return;
    }
    let text = std::str::from_utf8(bytes).unwrap();
    match text.parse::<f64>() {
        Ok(expected) if expected.is_finite() => {
            assert_eq!(ret, 0, "bytes={text:?}");
            assert_eq!(
                value.to_bits(),
                expected.to_bits(),
                "bytes={text:?} expected={expected:?} got={value:?}"
            );
        }
        _ => assert_eq!(ret, -1, "bytes={text:?}"),
    }
}

#[test]
fn unlocalized_float_edge_cases() {
    let valid = [
        b"1.0".as_slice(),
        b"-1.0",
        b"+1.0",
        b"0.0",
        b"-0.0",
        b"1.5e10",
        b"1.5E-10",
        b"000.000",
        b"-000.001",
    ];
    let invalid = [
        b"".as_slice(),
        b"-",
        b"+",
        b".",
        b"1.",
        b".1",
        b"1",
        b"1e1",
        b"1.0e",
        b"1.0e+",
        b"1.0e-",
        b" 1.0",
        b"1.0 ",
        b"1,0",
        b"0x1.0",
        b"inf",
        b"nan",
    ];
    for bytes in valid {
        let mut value = 0.0f64;
        assert_eq!(
            unsafe {
                ffi::avm_shim_unlocalized_validate_bare_float_format(bytes.as_ptr(), bytes.len())
            },
            true,
            "valid {bytes:?}"
        );
        assert_eq!(
            unsafe { ffi::avm_shim_unlocalized_strtod(bytes.as_ptr(), bytes.len(), &mut value) },
            0,
            "parse {bytes:?}"
        );
    }
    for bytes in invalid {
        assert_eq!(
            unsafe {
                ffi::avm_shim_unlocalized_validate_bare_float_format(bytes.as_ptr(), bytes.len())
            },
            false,
            "invalid {bytes:?}"
        );
        let mut value = 0.0f64;
        assert_eq!(
            unsafe { ffi::avm_shim_unlocalized_strtod(bytes.as_ptr(), bytes.len(), &mut value) },
            -1,
            "reject {bytes:?}"
        );
    }
    let too_long = vec![b'0'; 256];
    let mut value = 0.0f64;
    assert_eq!(
        unsafe { ffi::avm_shim_unlocalized_strtod(too_long.as_ptr(), too_long.len(), &mut value) },
        -1
    );
}

#[test]
fn double_write_short_integer_and_small_branch_values() {
    assert_eq!(format_short(15.0), "15.0");
    assert_eq!(format_short(150.0), "150.0");
    assert_eq!(format_short(1.0), "1.0");
    assert_eq!(format_short(-150.0), "-150.0");
}
