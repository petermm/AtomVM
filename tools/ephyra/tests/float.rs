//! Properties for `float_utils.c` and `unlocalized.c`.

use atomvm_ephyra::{
    bare_float_cases, ffi, float_format_cases, BareFloatCase, FloatFormatCase,
    FLOAT_FORMAT_DECIMALS, FLOAT_FORMAT_DECIMALS_COMPACT, FLOAT_FORMAT_SCIENTIFIC,
    FLOAT_FORMAT_SHORT,
};

const FORMAT_BUF_LEN: usize = 1024;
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
    let expected = format!("{:.30}", f64::MAX);
    assert_eq!(reference, expected);
    assert_eq!(reference.len(), 340);
    assert!(reference.len() >= DOUBLE_WRITE_BUF_LEN);
    let mut out = [0xA5u8; FORMAT_BUF_LEN];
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
    assert!(
        out.iter().all(|&b| b == 0xA5),
        "failed format must not touch destination buffer"
    );
}

fn fixup_g_format_model(raw: &str) -> String {
    let mut s = raw.to_string();
    if let Some(e_pos) = s.find(['e', 'E']) {
        s.replace_range(e_pos..e_pos + 1, "e");
        let mut e_pos = e_pos;
        if !s[..e_pos].contains('.') {
            s.insert_str(e_pos, ".0");
            e_pos += 2;
        }
        if s.as_bytes().get(e_pos + 1) == Some(&b'+') {
            s.remove(e_pos + 1);
        }
        let exp_start = if s.as_bytes().get(e_pos + 1) == Some(&b'-') {
            e_pos + 2
        } else {
            e_pos + 1
        };
        let bytes = s.as_bytes();
        let mut first_nz = exp_start;
        while first_nz + 1 < bytes.len() && bytes[first_nz] == b'0' {
            first_nz += 1;
        }
        if first_nz > exp_start {
            s.replace_range(exp_start..first_nz, "");
        }
    } else if !s.contains('.') {
        s.push_str(".0");
    }
    s
}

fn reference_short_shortest(value: f64) -> String {
    const TWO_POW_53: f64 = 9_007_199_254_740_992.0;
    let neg = value.is_sign_negative();
    let v = value.abs();
    if v == 0.0 {
        return if neg { "-0.0" } else { "0.0" }.to_string();
    }
    let raw = format!("{v}");
    let (mantissa, raw_exp) = match raw.find('e') {
        Some(pos) => (&raw[..pos], raw[pos + 1..].parse::<i32>().unwrap()),
        None => (raw.as_str(), 0),
    };
    let mut digits = String::new();
    let mut frac_len = 0i32;
    let mut seen_dot = false;
    for ch in mantissa.chars() {
        if ch == '.' {
            seen_dot = true;
        } else {
            digits.push(ch);
            if seen_dot {
                frac_len += 1;
            }
        }
    }
    let mut d_exp = raw_exp - frac_len;
    while digits.len() > 1 && digits.ends_with('0') {
        digits.pop();
        d_exp += 1;
    }
    while digits.len() > 1 && digits.starts_with('0') {
        digits.remove(0);
    }
    let len = digits.len() as i32;
    let force_scientific = v >= TWO_POW_53;
    let mut out = if neg { String::from("-") } else { String::new() };
    if d_exp < 0 && (len + d_exp) > 0 && !force_scientific {
        let split = (len + d_exp) as usize;
        out.push_str(&digits[..split]);
        out.push('.');
        out.push_str(&digits[split..]);
    } else if d_exp < 0 && (len + d_exp) >= -3 && !force_scientific {
        let lz = (-(len + d_exp)) as usize;
        out.push_str("0.");
        for _ in 0..lz {
            out.push('0');
        }
        out.push_str(&digits);
    } else if d_exp < 0 || d_exp > 2 || force_scientific {
        if digits.len() > 1 {
            out.push_str(&digits[..1]);
            out.push('.');
            out.push_str(&digits[1..]);
            d_exp += len - 1;
        } else {
            out.push_str(&digits);
            out.push_str(".0");
        }
        out.push('e');
        out.push_str(&d_exp.to_string());
    } else if d_exp > 0 {
        out.push_str(&digits);
        for _ in 0..d_exp {
            out.push('0');
        }
        out.push_str(".0");
    } else {
        out.push_str(&digits);
        out.push_str(".0");
    }
    out
}

fn reference_short_fallback(value: f64) -> String {
    const TWO_POW_53: f64 = 9_007_199_254_740_992.0;
    let neg = value.is_sign_negative();
    let v = value.abs();
    if v == 0.0 {
        return if neg { "-0.0" } else { "0.0" }.to_string();
    }
    let raw = if v >= TWO_POW_53 {
        reference_format(v, FLOAT_FORMAT_SCIENTIFIC, 16)
    } else {
        extern "C" {
            fn snprintf(buf: *mut u8, size: usize, fmt: *const u8, ...) -> i32;
        }
        let mut buf = [0u8; 64];
        let n = unsafe { snprintf(buf.as_mut_ptr(), buf.len(), b"%.17g\0".as_ptr(), v) };
        assert!(n > 0 && (n as usize) < buf.len());
        String::from_utf8(buf[..n as usize].to_vec()).unwrap()
    };
    let fixed = fixup_g_format_model(&raw);
    if neg {
        format!("-{fixed}")
    } else {
        fixed
    }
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
        assert!(
            len > 0,
            "short formatting failed for bits={:#018x}",
            case.bits
        );
        let len = len as usize;
        assert_eq!(out[len], 0);
        assert!(
            out[len + 1..].iter().all(|&b| b == 0xAA),
            "short output overwrote sentinel past NUL for bits={:#018x}",
            case.bits
        );
        let actual = std::str::from_utf8(&out[..len]).unwrap();
        let shortest = reference_short_shortest(value);
        let fallback = reference_short_fallback(value);
        assert!(
            actual == shortest || actual == fallback,
            "short output {actual:?} matched neither shortest {shortest:?} nor fallback {fallback:?} for bits={:#018x}",
            case.bits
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
        // snprintf writes up to DOUBLE_WRITE_BUF_LEN bytes (including NUL) and must never overrun.
        assert!(
            out[DOUBLE_WRITE_BUF_LEN..].iter().all(|&b| b == 0xAA),
            "truncated output overwrote sentinel past buffer for value={value:?}"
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
    let mut tested = 0usize;
    let mut fallback_hits = 0usize;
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
        let shortest = reference_short_shortest(value);
        let fallback = reference_short_fallback(value);
        if text != shortest {
            assert_eq!(
                text, fallback,
                "short output {text:?} matched neither shortest {shortest:?} nor fallback {fallback:?} for bits={bits:#018x}"
            );
            fallback_hits += 1;
        }
        assert_eq!(
            text.parse::<f64>().unwrap().to_bits(),
            bits,
            "short output {text:?} does not roundtrip bits={bits:#018x}"
        );
        tested += 1;
    }
    assert!(
        fallback_hits > 0 && fallback_hits * 100 < tested,
        "unexpected fallback ratio: {fallback_hits}/{tested}"
    );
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
    let valid: [(&[u8], f64); 9] = [
        (b"1.0", 1.0),
        (b"-1.0", -1.0),
        (b"+1.0", 1.0),
        (b"0.0", 0.0),
        (b"-0.0", -0.0),
        (b"1.5e10", 1.5e10),
        (b"1.5E-10", 1.5e-10),
        (b"000.000", 0.0),
        (b"-000.001", -0.001),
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
    let sentinel = f64::from_bits(0x7FF8_0000_DEAD_BEEFu64);
    for (bytes, expected) in valid {
        let mut value = sentinel;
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
        assert_eq!(
            value.to_bits(),
            expected.to_bits(),
            "value mismatch for {bytes:?}"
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
        let mut value = sentinel;
        assert_eq!(
            unsafe { ffi::avm_shim_unlocalized_strtod(bytes.as_ptr(), bytes.len(), &mut value) },
            -1,
            "reject {bytes:?}"
        );
        assert_eq!(
            value.to_bits(),
            sentinel.to_bits(),
            "rejected input mutated value for {bytes:?}"
        );
    }
    // Exercise PARSE_FLOAT_BUF_SIZE boundary with syntactically valid floats.
    let mut exact_255 = b"0.".to_vec();
    exact_255.resize(255, b'0');
    assert!(unsafe {
        ffi::avm_shim_unlocalized_validate_bare_float_format(exact_255.as_ptr(), exact_255.len())
    });
    let mut value = sentinel;
    assert_eq!(
        unsafe { ffi::avm_shim_unlocalized_strtod(exact_255.as_ptr(), exact_255.len(), &mut value) },
        0
    );
    assert_eq!(value.to_bits(), 0.0f64.to_bits());

    let mut too_long = b"0.".to_vec();
    too_long.resize(256, b'0');
    assert!(unsafe {
        ffi::avm_shim_unlocalized_validate_bare_float_format(too_long.as_ptr(), too_long.len())
    });
    let mut value = sentinel;
    assert_eq!(
        unsafe { ffi::avm_shim_unlocalized_strtod(too_long.as_ptr(), too_long.len(), &mut value) },
        -1
    );
    assert_eq!(value.to_bits(), sentinel.to_bits());
}

#[test]
fn double_write_short_integer_and_small_branch_values() {
    assert_eq!(format_short(15.0), "15.0");
    assert_eq!(format_short(150.0), "150.0");
    assert_eq!(format_short(1.0), "1.0");
    assert_eq!(format_short(-150.0), "-150.0");
}

#[test]
fn double_write_truncates_scientific_and_decimals_compact() {
    for (value, fmt, precision) in [
        (1.5f64, FLOAT_FORMAT_SCIENTIFIC as i32, 260),
        (1.5f64, FLOAT_FORMAT_DECIMALS_COMPACT as i32, 260),
        (f64::MAX, FLOAT_FORMAT_DECIMALS_COMPACT as i32, 10),
    ] {
        let mut out = vec![0xA5u8; FORMAT_BUF_LEN];
        let len = unsafe {
            ffi::avm_shim_double_write_to_ascii_buf(value, fmt, precision, out.as_mut_ptr(), out.len())
        };
        assert_eq!(len, -1, "expected truncation for value={value:?} fmt={fmt} precision={precision}");
        assert!(
            out[DOUBLE_WRITE_BUF_LEN..].iter().all(|&b| b == 0xA5),
            "truncated output overwrote sentinel past buffer"
        );
    }
}

#[test]
fn unlocalized_strtod_overflow_subnormals_and_comma_locale() {
    let sentinel = f64::from_bits(0x7FF8_0000_DEAD_BEEFu64);
    for overflow in [b"1.0e309".as_slice(), b"-1.0e309"] {
        let mut value = sentinel;
        assert_eq!(
            unsafe { ffi::avm_shim_unlocalized_strtod(overflow.as_ptr(), overflow.len(), &mut value) },
            -1,
            "overflow {overflow:?}"
        );
        assert_eq!(value.to_bits(), sentinel.to_bits());
    }
    for sub in [b"5.0e-324".as_slice(), b"-5.0e-324", b"-1.0e-324"] {
        let expected: f64 = std::str::from_utf8(sub).unwrap().parse().unwrap();
        let mut value = sentinel;
        assert_eq!(
            unsafe { ffi::avm_shim_unlocalized_strtod(sub.as_ptr(), sub.len(), &mut value) },
            0,
            "subnormal {sub:?}"
        );
        assert_eq!(value.to_bits(), expected.to_bits(), "subnormal {sub:?}");
    }

    struct LocaleGuard {
        saved: std::ffi::CString,
    }
    impl Drop for LocaleGuard {
        fn drop(&mut self) {
            unsafe {
                libc::setlocale(libc::LC_NUMERIC, self.saved.as_ptr());
            }
        }
    }
    let saved_ptr = unsafe { libc::setlocale(libc::LC_NUMERIC, std::ptr::null()) };
    assert!(!saved_ptr.is_null());
    let _guard = LocaleGuard {
        saved: unsafe { std::ffi::CStr::from_ptr(saved_ptr) }.to_owned(),
    };
    let mut found_comma = false;
    for candidate in [
        b"de_DE.UTF-8\0".as_slice(),
        b"fr_FR.UTF-8\0",
        b"it_IT.UTF-8\0",
        b"es_ES.UTF-8\0",
        b"pt_PT.UTF-8\0",
    ] {
        let res = unsafe { libc::setlocale(libc::LC_NUMERIC, candidate.as_ptr().cast()) };
        if !res.is_null() {
            let lc = unsafe { *libc::localeconv() };
            if !lc.decimal_point.is_null()
                && unsafe { *lc.decimal_point } == b',' as libc::c_char
            {
                found_comma = true;
                break;
            }
        }
    }
    assert!(found_comma, "no comma-decimal locale available");

    let mut value = sentinel;
    assert_eq!(
        unsafe { ffi::avm_shim_unlocalized_strtod(b"1.5".as_ptr(), 3, &mut value) },
        0
    );
    assert_eq!(value.to_bits(), 1.5f64.to_bits());
    let mut value = sentinel;
    assert_eq!(
        unsafe { ffi::avm_shim_unlocalized_strtod(b"1,5".as_ptr(), 3, &mut value) },
        -1
    );
    assert_eq!(value.to_bits(), sentinel.to_bits());

    let mut buf = vec![0u8; FORMAT_BUF_LEN];
    let len = unsafe {
        ffi::avm_shim_double_write_to_ascii_buf(
            1.5,
            FLOAT_FORMAT_DECIMALS as i32,
            2,
            buf.as_mut_ptr(),
            buf.len(),
        )
    };
    assert_eq!(len, 4);
    assert_eq!(&buf[..4], b"1.50");
}
