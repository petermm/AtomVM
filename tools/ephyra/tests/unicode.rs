//! Properties for `src/libAtomVM/unicode.c` compared with Rust's UTF-8
//! implementation.

use atomvm_ephyra::{codepoint_cases, ffi, utf8_cases, CodepointCase, Utf8Case, Utf8DecodeResult};

fn expected_decode(input: &[u8]) -> Option<(Utf8DecodeResult, u32, usize)> {
    if input.is_empty() {
        return Some((Utf8DecodeResult::Incomplete, 0, 0));
    }
    match std::str::from_utf8(input) {
        Ok(s) => {
            let ch = s.chars().next().expect("non-empty valid string");
            Some((Utf8DecodeResult::Success, ch as u32, ch.len_utf8()))
        }
        Err(err) if err.valid_up_to() > 0 => {
            let valid = std::str::from_utf8(&input[..err.valid_up_to()]).unwrap();
            let ch = valid.chars().next().expect("valid prefix is non-empty");
            Some((Utf8DecodeResult::Success, ch as u32, ch.len_utf8()))
        }
        Err(err) if err.error_len().is_none() => Some((Utf8DecodeResult::Incomplete, 0, 0)),
        Err(_) => Some((Utf8DecodeResult::Fail, 0, 0)),
    }
}

#[ephyra::test(gen = codepoint_cases())]
fn unicode_is_valid_codepoint_matches_reference(case: CodepointCase) {
    let expected = case.codepoint < 0x110000 && !(0xD800..=0xDFFF).contains(&case.codepoint);
    let actual = unsafe { ffi::avm_shim_unicode_is_valid_codepoint(case.codepoint) };
    assert_eq!(actual, expected, "codepoint={:#x}", case.codepoint);
}

#[ephyra::test(gen = utf8_cases())]
fn utf8_decode_matches_std(case: Utf8Case) {
    let actual_valid =
        unsafe { ffi::avm_shim_unicode_is_valid_utf8_buf(case.bytes.as_ptr(), case.bytes.len()) };
    let expected_valid = std::str::from_utf8(&case.bytes).is_ok();
    assert_eq!(actual_valid, expected_valid);

    let mut codepoint = 0xDEAD_BEEFu32;
    let mut out_size = usize::MAX;
    let raw = unsafe {
        ffi::avm_shim_unicode_utf8_decode(
            case.bytes.as_ptr(),
            case.bytes.len(),
            &mut codepoint,
            &mut out_size,
        )
    };
    let (expected_result, expected_codepoint, expected_size) =
        expected_decode(&case.bytes).unwrap();
    let actual_result = Utf8DecodeResult::from_raw(raw);
    assert_eq!(actual_result, expected_result);
    if expected_result == Utf8DecodeResult::Success {
        assert_eq!((codepoint, out_size), (expected_codepoint, expected_size));
    } else {
        assert_eq!(codepoint, 0xDEAD_BEEFu32);
        assert_eq!(out_size, usize::MAX);
    }

    // out_size is documented as nullable (unicode.h:59).
    let mut null_cp = 0xDEAD_BEEFu32;
    let raw_null = unsafe {
        ffi::avm_shim_unicode_utf8_decode(
            case.bytes.as_ptr(),
            case.bytes.len(),
            &mut null_cp,
            std::ptr::null_mut(),
        )
    };
    assert_eq!(Utf8DecodeResult::from_raw(raw_null), expected_result);
    if expected_result == Utf8DecodeResult::Success {
        assert_eq!(null_cp, expected_codepoint);
    } else {
        assert_eq!(null_cp, 0xDEAD_BEEFu32);
    }
}

#[ephyra::test(gen = utf8_cases())]
fn utf8_buffer_helpers_match_reference(case: Utf8Case) {
    let bytes = &case.bytes;
    let expected_utf8_len = bytes.iter().filter(|&&b| (b & 0xC0) != 0x80).count();
    let actual_utf8_len =
        unsafe { ffi::avm_shim_unicode_buf_utf8_len(bytes.as_ptr(), bytes.len()) };
    assert_eq!(actual_utf8_len, expected_utf8_len);

    let expected_ascii = bytes.iter().all(|&b| b <= 0x7F);
    let actual_ascii = unsafe { ffi::avm_shim_unicode_buf_is_ascii(bytes.as_ptr(), bytes.len()) };
    assert_eq!(actual_ascii, expected_ascii);

    let expected_latin1_size: usize = bytes.iter().map(|&b| if b > 0x7F { 2 } else { 1 }).sum();
    let actual_latin1_size =
        unsafe { ffi::avm_shim_unicode_latin1_buf_size_as_utf8(bytes.as_ptr(), bytes.len()) };
    assert_eq!(actual_latin1_size, expected_latin1_size);
}
