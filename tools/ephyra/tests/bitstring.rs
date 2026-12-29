//! Properties for `src/libAtomVM/bitstring.c`.
//!
//! Each property compares AtomVM's bit copy against a bit-at-a-time reference
//! implementation and brackets the destination with guard bytes so writes
//! outside the copied bits are caught even without a sanitizer.

use atomvm_ephyra::{
    bits_to_bytes, copy_bits_cases, copy_bits_from_cases, ffi, CopyBitsCase, CopyBitsFromCase,
};

const GUARD: u8 = 0x5A;
const PAD: usize = 4;

fn reference_copy_bits(dst: &mut [u8], bits_offset: usize, src: &[u8], bits_count: usize) {
    for i in 0..bits_count {
        let dst_bit = bits_offset + i;
        let mask = 1u8 << (7 - (dst_bit % 8));
        if src[i / 8] & (1u8 << (7 - (i % 8))) != 0 {
            dst[dst_bit / 8] |= mask;
        } else {
            dst[dst_bit / 8] &= !mask;
        }
    }
}

fn reference_copy_bits_from(dst: &mut [u8], src: &[u8], src_offset: usize, bits_count: usize) {
    for i in 0..bits_count {
        let src_bit = src_offset + i;
        if src[src_bit / 8] & (1u8 << (7 - (src_bit % 8))) != 0 {
            dst[i / 8] |= 1u8 << (7 - (i % 8));
        }
    }
}

fn guarded(data: &[u8]) -> Vec<u8> {
    let mut buf = vec![GUARD; PAD + data.len() + PAD];
    buf[PAD..PAD + data.len()].copy_from_slice(data);
    buf
}

/// Buffer placed so its last byte ends exactly at a guard page. Any access
/// one byte past either end faults, even if the access would leave the value
/// unchanged (which guard bytes cannot detect).
struct GuardPageBuffer {
    base: *mut u8,
    map_len: usize,
    ptr: *mut u8,
    len: usize,
}

impl GuardPageBuffer {
    fn new(data: &[u8]) -> Self {
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
        assert!(data.len() <= page);
        let map_len = page * 2;
        let base = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                map_len,
                libc::PROT_READ | libc::PROT_WRITE,
                libc::MAP_PRIVATE | libc::MAP_ANONYMOUS,
                -1,
                0,
            )
        };
        assert_ne!(base, libc::MAP_FAILED);
        let base = base as *mut u8;
        let guard = unsafe { base.add(page) };
        assert_eq!(
            unsafe { libc::mprotect(guard as *mut libc::c_void, page, libc::PROT_NONE) },
            0
        );
        let ptr = unsafe { base.add(page - data.len()) };
        if !data.is_empty() {
            unsafe { std::ptr::copy_nonoverlapping(data.as_ptr(), ptr, data.len()) };
        }
        Self {
            base,
            map_len,
            ptr,
            len: data.len(),
        }
    }

    fn data(&self) -> &[u8] {
        if self.len == 0 {
            &[]
        } else {
            unsafe { std::slice::from_raw_parts(self.ptr, self.len) }
        }
    }
}

impl Drop for GuardPageBuffer {
    fn drop(&mut self) {
        unsafe {
            libc::munmap(self.base as *mut libc::c_void, self.map_len);
        }
    }
}

#[test]
fn copy_helpers_do_not_touch_guard_pages() {
    let counts = [1usize, 2, 3, 7, 8, 9, 15, 16, 17, 24, 31, 32, 33, 64, 65, 128];
    let offsets = [0usize, 1, 2, 3, 7, 8, 9, 15, 16, 17, 63];

    for offset in offsets {
        for count in counts {
            let src: Vec<u8> = (0..bits_to_bytes(count))
                .map(|i| (i as u8).wrapping_mul(37).wrapping_add(0x5A))
                .collect();
            let dst_init: Vec<u8> = (0..bits_to_bytes(offset + count))
                .map(|i| (i as u8).wrapping_mul(11).wrapping_add(0xA5))
                .collect();
            let src_buf = GuardPageBuffer::new(&src);
            let mut expected = dst_init.clone();
            reference_copy_bits(&mut expected, offset, &src, count);

            let dst_buf = GuardPageBuffer::new(&dst_init);
            unsafe {
                ffi::avm_shim_bitstring_copy_bits(dst_buf.ptr, offset, src_buf.ptr, count);
            }
            assert_eq!(
                dst_buf.data(),
                expected.as_slice(),
                "copy_bits offset={offset} count={count}"
            );

            let incomplete_buf = GuardPageBuffer::new(&dst_init);
            unsafe {
                ffi::avm_shim_bitstring_copy_bits_incomplete_bytes(
                    incomplete_buf.ptr,
                    offset,
                    src_buf.ptr,
                    count,
                );
            }
            assert_eq!(
                incomplete_buf.data(),
                expected.as_slice(),
                "incomplete_bytes offset={offset} count={count}"
            );
        }
    }

    for src_offset in offsets {
        for count in counts {
            let src: Vec<u8> = (0..bits_to_bytes(src_offset + count))
                .map(|i| (i as u8).wrapping_mul(29).wrapping_add(0xC3))
                .collect();
            let dst_init = vec![0u8; bits_to_bytes(count)];
            let src_buf = GuardPageBuffer::new(&src);
            let dst_buf = GuardPageBuffer::new(&dst_init);
            let mut expected = dst_init.clone();
            reference_copy_bits_from(&mut expected, &src, src_offset, count);
            unsafe {
                ffi::avm_shim_bitstring_copy_bits_from(
                    dst_buf.ptr,
                    src_buf.ptr,
                    src_offset,
                    count,
                );
            }
            assert_eq!(
                dst_buf.data(),
                expected.as_slice(),
                "copy_bits_from offset={src_offset} count={count}"
            );
        }
    }
}

#[ephyra::test(gen = copy_bits_cases())]
fn copy_bits_matches_reference_and_keeps_guards(case: CopyBitsCase) {
    let mut actual = guarded(&case.dst);
    let mut expected = actual.clone();

    reference_copy_bits(
        &mut expected[PAD..PAD + case.dst.len()],
        case.bits_offset,
        &case.src,
        case.bits_count,
    );
    unsafe {
        ffi::avm_shim_bitstring_copy_bits(
            actual.as_mut_ptr().add(PAD),
            case.bits_offset,
            case.src.as_ptr(),
            case.bits_count,
        );
    }

    assert_eq!(actual, expected);
}

#[ephyra::test(gen = copy_bits_from_cases())]
fn copy_bits_from_matches_reference_and_keeps_guards(case: CopyBitsFromCase) {
    let mut actual = guarded(&case.dst);
    let mut expected = actual.clone();

    reference_copy_bits_from(
        &mut expected[PAD..PAD + case.dst.len()],
        &case.src,
        case.src_offset,
        case.bits_count,
    );
    unsafe {
        ffi::avm_shim_bitstring_copy_bits_from(
            actual.as_mut_ptr().add(PAD),
            case.src.as_ptr(),
            case.src_offset,
            case.bits_count,
        );
    }

    assert_eq!(actual, expected);
}

#[test]
fn known_boundaries() {
    // Smoke test for the FFI path, mirrored from tests/test-bitstring.c.
    for offset in 0..=16 {
        for count in 0..=64 {
            let src: Vec<u8> = (0..bits_to_bytes(count))
                .map(|i| (i as u8).wrapping_mul(37))
                .collect();
            let case = CopyBitsCase {
                bits_offset: offset,
                bits_count: count,
                src,
                dst: vec![0xA5; bits_to_bytes(offset + count)],
            };
            assert!(atomvm_ephyra::copy_bits_case_support(&case));
            let mut actual = guarded(&case.dst);
            let mut expected = actual.clone();
            reference_copy_bits(
                &mut expected[PAD..PAD + case.dst.len()],
                case.bits_offset,
                &case.src,
                case.bits_count,
            );
            unsafe {
                ffi::avm_shim_bitstring_copy_bits(
                    actual.as_mut_ptr().add(PAD),
                    case.bits_offset,
                    case.src.as_ptr(),
                    case.bits_count,
                );
            }
            assert_eq!(actual, expected, "offset={offset} count={count}");
        }
    }
}

// ---------------------------------------------------------------------------
// bitstring_copy_bits_incomplete_bytes
// ---------------------------------------------------------------------------

#[ephyra::test(gen = copy_bits_cases())]
fn copy_bits_incomplete_bytes_matches_reference_and_keeps_guards(case: CopyBitsCase) {
    let mut actual = guarded(&case.dst);
    let mut expected = actual.clone();
    reference_copy_bits(
        &mut expected[PAD..PAD + case.dst.len()],
        case.bits_offset,
        &case.src,
        case.bits_count,
    );
    unsafe {
        ffi::avm_shim_bitstring_copy_bits_incomplete_bytes(
            actual.as_mut_ptr().add(PAD),
            case.bits_offset,
            case.src.as_ptr(),
            case.bits_count,
        );
    }
    assert_eq!(actual, expected);
}

// ---------------------------------------------------------------------------
// bitstring_extract_any_integer / bitstring_insert_any_integer
// ---------------------------------------------------------------------------

use atomvm_ephyra::{
    bigint_field_extract_cases, bigint_field_insert_cases, codepoint_cases, encoded_bytes_cases,
    float_field_extract_cases, float_field_insert_cases, half_insert_cases, integer_field_cases,
    slice_cases, BigintFieldExtractCase, BigintFieldInsertCase, CodepointCase, EncodedBytesCase,
    FloatFieldExtractCase, FloatFieldInsertCase, HalfInsertCase, IntegerFieldCase, SliceCase,
    INTN_NEGATIVE,
};

const BIG_ENDIAN: u32 = 0;
const LITTLE_ENDIAN: u32 = 2;
const SIGNED: u32 = 4;
const NATIVE_ENDIAN: u32 = 0x10;

fn is_little_endian(flags: u32) -> bool {
    if cfg!(target_endian = "little") {
        flags & (LITTLE_ENDIAN | NATIVE_ENDIAN) != 0
    } else {
        flags & LITTLE_ENDIAN != 0
    }
}

fn reference_extract_any_integer(src: &[u8], offset: usize, n: usize, flags: u32) -> u64 {
    let mut out = 0u64;
    for i in 0..n {
        let bit_pos = offset + i;
        let byte_pos = bit_pos >> 3;
        let shift = 7 - (bit_pos & 7);
        if src[byte_pos] & (1u8 << shift) != 0 {
            out |= 1u64 << (n - i - 1);
        }
    }
    if is_little_endian(flags) {
        let rem = n & 7;
        let mask = if rem == 0 { 0 } else { (1u64 << rem) - 1 };
        let mut raw = out;
        let mut value = raw & mask;
        raw >>= rem;
        for _ in 0..(n >> 3) {
            value = (value << 8) | (raw & 0xFF);
            raw >>= 8;
        }
        out = value;
    }
    if flags & SIGNED != 0 && n > 0 && out & (1u64 << (n - 1)) != 0 && n < 64 {
        out |= u64::MAX << n;
    }
    out
}

fn reference_field_bits(value: i64, n: usize, flags: u32) -> Vec<bool> {
    let mut bits = Vec::with_capacity(n);
    if is_little_endian(flags) {
        let whole_bytes = n / 8;
        let rem = n % 8;
        let uvalue = value as u64;
        let sign_fill = if value < 0 { 0xFFu8 } else { 0x00u8 };
        for i in 0..whole_bytes {
            let byte = if i < 8 {
                ((uvalue >> (8 * i)) & 0xFF) as u8
            } else {
                sign_fill
            };
            for bit in (0..8).rev() {
                bits.push(byte & (1 << bit) != 0);
            }
        }
        if rem != 0 {
            let byte = if whole_bytes < 8 {
                ((uvalue >> (8 * whole_bytes)) & 0xFF) as u8
            } else {
                sign_fill
            };
            for bit in (0..rem).rev() {
                bits.push(byte & (1 << bit) != 0);
            }
        }
    } else if n <= 64 {
        let uvalue = value as u64;
        for bit in (0..n).rev() {
            bits.push(uvalue & (1u64 << bit) != 0);
        }
    } else {
        let high = n - 64;
        let neg = value < 0;
        for _ in 0..high {
            bits.push(neg);
        }
        for bit in (0..64).rev() {
            bits.push(value as u64 & (1u64 << bit) != 0);
        }
    }
    bits
}

fn reference_insert_any_integer(
    offset: usize,
    value: i64,
    n: usize,
    flags: u32,
    dst_len: usize,
) -> Vec<u8> {
    let mut dst = vec![0u8; dst_len];
    for (i, bit) in reference_field_bits(value, n, flags)
        .into_iter()
        .enumerate()
    {
        if bit {
            let bit_pos = offset + i;
            dst[bit_pos / 8] |= 1u8 << (7 - (bit_pos % 8));
        }
    }
    dst
}

fn guarded_integer_field_case(case: &IntegerFieldCase) -> (Vec<u8>, Vec<u8>) {
    (guarded(&case.src), guarded(&case.dst))
}

#[ephyra::test(gen = integer_field_cases())]
fn extract_any_integer_matches_reference(case: IntegerFieldCase) {
    let (src_guarded, _) = guarded_integer_field_case(&case);
    let mut out = !0u64;
    let ok = unsafe {
        ffi::avm_shim_bitstring_extract_any_integer(
            src_guarded.as_ptr().add(PAD),
            case.offset,
            case.bit_count,
            case.flags as i32,
            &mut out,
        )
    };
    assert!(ok);
    assert_eq!(
        out,
        reference_extract_any_integer(&case.src, case.offset, case.bit_count, case.flags),
        "offset={} n={} flags={} src={:?}",
        case.offset,
        case.bit_count,
        case.flags,
        case.src
    );
    // Guards around the source must be unchanged.
    assert!(src_guarded[..PAD].iter().all(|&b| b == GUARD));
    assert!(src_guarded[src_guarded.len() - PAD..]
        .iter()
        .all(|&b| b == GUARD));
}

#[ephyra::test(gen = integer_field_cases())]
fn insert_any_integer_matches_reference_and_keeps_guards(case: IntegerFieldCase) {
    let mut actual = guarded(&case.dst);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_any_integer(
            actual.as_mut_ptr().add(PAD),
            case.offset,
            case.value,
            case.bit_count,
            case.flags as i32,
        )
    };
    assert!(ok);
    let expected_data = reference_insert_any_integer(
        case.offset,
        case.value,
        case.bit_count,
        case.flags,
        case.dst.len(),
    );
    let expected = guarded(&expected_data);
    assert_eq!(
        actual, expected,
        "offset={} n={} flags={} value={:#x}",
        case.offset, case.bit_count, case.flags, case.value
    );
}

#[test]
fn known_integer_field_boundaries() {
    let flags_list = [
        BIG_ENDIAN,
        LITTLE_ENDIAN,
        SIGNED,
        SIGNED | LITTLE_ENDIAN,
        NATIVE_ENDIAN,
    ];
    let widths = [
        0usize, 1, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 72, 127, 128,
    ];
    let offsets = [0usize, 1, 7, 8, 9, 31, 63];
    let values = [0i64, 1, -1, 0x80, -0x80, i64::MIN, i64::MAX];
    for &flags in &flags_list {
        for &offset in &offsets {
            for &n in &widths {
                for &value in &values {
                    let total = atomvm_ephyra::bits_to_bytes(offset + n);
                    let mut actual = vec![0u8; total];
                    let ok = unsafe {
                        ffi::avm_shim_bitstring_insert_any_integer(
                            actual.as_mut_ptr(),
                            offset,
                            value,
                            n,
                            flags as i32,
                        )
                    };
                    assert!(ok);
                    let expected = reference_insert_any_integer(offset, value, n, flags, total);
                    assert_eq!(
                        actual, expected,
                        "insert offset={offset} n={n} flags={flags} value={value:#x}"
                    );
                    if n <= 64 {
                        let mut src = vec![0u8; total];
                        for (i, b) in src.iter_mut().enumerate() {
                            *b = (i as u8).wrapping_mul(37).wrapping_add(11);
                        }
                        let mut out = !0u64;
                        let ok = unsafe {
                            ffi::avm_shim_bitstring_extract_any_integer(
                                src.as_ptr(),
                                offset,
                                n,
                                flags as i32,
                                &mut out,
                            )
                        };
                        assert!(ok, "extract offset={offset} n={n} flags={flags}");
                        assert_eq!(
                            out,
                            reference_extract_any_integer(&src, offset, n, flags),
                            "extract offset={offset} n={n} flags={flags}"
                        );
                    }
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// UTF-8 / UTF-16 / UTF-32 encode/decode
// ---------------------------------------------------------------------------

fn is_valid_codepoint(cp: u32) -> bool {
    cp <= 0x10_FFFF && !(0xD800..=0xDFFF).contains(&cp)
}

fn reference_utf16_encode(cp: u32, flags: u32) -> Option<Vec<u8>> {
    let ch = char::from_u32(cp)?;
    let little = is_little_endian(flags);
    let mut units = [0u16; 2];
    let mut bytes = Vec::new();
    for &unit in ch.encode_utf16(&mut units).iter() {
        if little {
            bytes.push(unit as u8);
            bytes.push((unit >> 8) as u8);
        } else {
            bytes.push((unit >> 8) as u8);
            bytes.push(unit as u8);
        }
    }
    Some(bytes)
}

fn reference_utf32_encode(cp: u32, flags: u32) -> Option<[u8; 4]> {
    if !is_valid_codepoint(cp) {
        return None;
    }
    let b = [
        (cp >> 24) as u8,
        (cp >> 16) as u8,
        (cp >> 8) as u8,
        cp as u8,
    ];
    if is_little_endian(flags) {
        Some([b[3], b[2], b[1], b[0]])
    } else {
        Some(b)
    }
}

#[ephyra::test(gen = codepoint_cases())]
fn bitstring_utf8_encode_matches_rust(case: CodepointCase) {
    let mut buf = [0xA5u8; 8];
    let mut out_size = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_bitstring_utf8_encode(case.codepoint, buf.as_mut_ptr(), &mut out_size)
    };
    let size_only_buf = [0x5Au8; 8];
    let mut size_only = usize::MAX;
    let ok_size_only = unsafe {
        ffi::avm_shim_bitstring_utf8_encode(case.codepoint, std::ptr::null_mut(), &mut size_only)
    };
    let mut utf8_size = usize::MAX;
    let ok_utf8_size = unsafe { ffi::avm_shim_bitstring_utf8_size(case.codepoint, &mut utf8_size) };
    match char::from_u32(case.codepoint) {
        Some(ch) => {
            assert!(ok);
            assert!(ok_size_only);
            assert!(ok_utf8_size);
            let mut expected = [0u8; 4];
            let encoded = ch.encode_utf8(&mut expected);
            assert_eq!(out_size, encoded.len());
            assert_eq!(size_only, encoded.len());
            assert_eq!(utf8_size, encoded.len());
            assert_eq!(&buf[..encoded.len()], encoded.as_bytes());
            assert!(buf[encoded.len()..].iter().all(|&b| b == 0xA5));
            assert!(size_only_buf.iter().all(|&b| b == 0x5A));
        }
        None => {
            assert!(!ok);
            assert_eq!(out_size, usize::MAX);
            assert!(buf.iter().all(|&b| b == 0xA5));
            assert!(!ok_size_only);
            assert_eq!(size_only, usize::MAX);
            assert!(!ok_utf8_size);
            assert_eq!(utf8_size, usize::MAX);
            assert!(size_only_buf.iter().all(|&b| b == 0x5A));
        }
    }
}

#[ephyra::test(gen = codepoint_cases())]
fn bitstring_utf16_encode_matches_reference(case: CodepointCase) {
    let mut buf = [0xA5u8; 8];
    let mut out_size = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_bitstring_utf16_encode(
            case.codepoint,
            buf.as_mut_ptr(),
            case.flags as i32,
            &mut out_size,
        )
    };
    let mut size_only = usize::MAX;
    let ok_size_only = unsafe {
        ffi::avm_shim_bitstring_utf16_encode(
            case.codepoint,
            std::ptr::null_mut(),
            case.flags as i32,
            &mut size_only,
        )
    };
    let mut utf16_size = usize::MAX;
    let ok_utf16_size =
        unsafe { ffi::avm_shim_bitstring_utf16_size(case.codepoint, &mut utf16_size) };
    match reference_utf16_encode(case.codepoint, case.flags) {
        Some(expected) => {
            assert!(ok);
            assert!(ok_size_only);
            assert!(ok_utf16_size);
            assert_eq!(out_size, expected.len());
            assert_eq!(size_only, expected.len());
            assert_eq!(utf16_size, expected.len());
            assert_eq!(&buf[..expected.len()], expected.as_slice());
            assert!(buf[expected.len()..].iter().all(|&b| b == 0xA5));
        }
        None => {
            assert!(!ok);
            assert!(!ok_size_only);
            assert!(!ok_utf16_size);
            assert_eq!(out_size, usize::MAX);
            assert_eq!(size_only, usize::MAX);
            assert_eq!(utf16_size, usize::MAX);
            assert!(buf.iter().all(|&b| b == 0xA5));
        }
    }
}

#[ephyra::test(gen = codepoint_cases())]
fn bitstring_utf32_encode_matches_reference(case: CodepointCase) {
    let mut buf = [0xA5u8; 8];
    let ok = unsafe {
        ffi::avm_shim_bitstring_utf32_encode(case.codepoint, buf.as_mut_ptr(), case.flags as i32)
    };
    match reference_utf32_encode(case.codepoint, case.flags) {
        Some(expected) => {
            assert!(ok);
            assert_eq!(&buf[..4], &expected);
            assert!(buf[4..].iter().all(|&b| b == 0xA5));
        }
        None => {
            assert!(!ok);
            assert!(buf.iter().all(|&b| b == 0xA5));
        }
    }
}

fn decode_utf16_units(bytes: &[u8], units: usize, little: bool) -> Vec<u16> {
    (0..units)
        .map(|i| {
            let a = bytes[i * 2] as u16;
            let b = bytes[i * 2 + 1] as u16;
            if little {
                a | (b << 8)
            } else {
                (a << 8) | b
            }
        })
        .collect()
}

fn reference_utf16_decode(bytes: &[u8], flags: u32) -> Option<(u32, usize)> {
    if bytes.is_empty() {
        return None;
    }
    let little = is_little_endian(flags);
    if bytes.len() >= 4 {
        let units = decode_utf16_units(bytes, 2, little);
        if (0xD800..=0xDBFF).contains(&units[0]) && (0xDC00..=0xDFFF).contains(&units[1]) {
            let cp = 0x10000 + (((units[0] - 0xD800) as u32) << 10) + (units[1] - 0xDC00) as u32;
            return if is_valid_codepoint(cp) {
                Some((cp, 4))
            } else {
                None
            };
        }
    }
    if bytes.len() >= 2 {
        let units = decode_utf16_units(bytes, 1, little);
        let cp = units[0] as u32;
        if is_valid_codepoint(cp) {
            return Some((cp, 2));
        }
    }
    None
}

fn reference_utf32_decode(bytes: &[u8], flags: u32) -> Option<u32> {
    if bytes.len() < 4 {
        return None;
    }
    let little = is_little_endian(flags);
    let word = if little {
        u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]])
    } else {
        u32::from_be_bytes([bytes[0], bytes[1], bytes[2], bytes[3]])
    };
    if is_valid_codepoint(word) {
        Some(word)
    } else {
        None
    }
}

#[ephyra::test(gen = encoded_bytes_cases())]
fn bitstring_utf16_decode_matches_reference(case: EncodedBytesCase) {
    for flags in [
        0u32,
        LITTLE_ENDIAN,
        NATIVE_ENDIAN,
        LITTLE_ENDIAN | NATIVE_ENDIAN,
    ] {
        for len in 0..=case.bytes.len() {
            let mut c = -12345i32;
            let mut out_size = usize::MAX;
            let ok = unsafe {
                ffi::avm_shim_bitstring_utf16_decode(
                    case.bytes.as_ptr(),
                    len,
                    &mut c,
                    &mut out_size,
                    flags as i32,
                )
            };
            match reference_utf16_decode(&case.bytes[..len], flags) {
                Some((expected_c, expected_size)) => {
                    assert!(ok, "bytes={:?} len={len} flags={flags}", case.bytes);
                    assert_eq!(c as u32, expected_c);
                    assert_eq!(out_size, expected_size);
                }
                None => {
                    assert!(!ok, "bytes={:?} len={len} flags={flags}", case.bytes);
                    assert_eq!(c, -12345);
                    assert_eq!(out_size, usize::MAX);
                }
            }
        }
    }
}

#[ephyra::test(gen = encoded_bytes_cases())]
fn bitstring_utf32_decode_matches_reference(case: EncodedBytesCase) {
    for flags in [
        0u32,
        LITTLE_ENDIAN,
        NATIVE_ENDIAN,
        LITTLE_ENDIAN | NATIVE_ENDIAN,
    ] {
        for len in 0..=case.bytes.len() {
            let mut c = i32::MIN;
            let ok = unsafe {
                ffi::avm_shim_bitstring_utf32_decode(case.bytes.as_ptr(), len, &mut c, flags as i32)
            };
            match reference_utf32_decode(&case.bytes[..len], flags) {
                Some(expected_c) => {
                    assert!(ok, "bytes={:?} len={len} flags={flags}", case.bytes);
                    assert_eq!(c as u32, expected_c);
                }
                None => {
                    assert!(!ok, "bytes={:?} len={len} flags={flags}", case.bytes);
                    assert_eq!(c, i32::MIN);
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// term-backed bitstring helpers via stack-heap binaries
// ---------------------------------------------------------------------------

#[ephyra::test(gen = integer_field_cases())]
fn bitstring_extract_integer_fast_paths_match_reference(case: IntegerFieldCase) {
    let src_guarded = guarded(&case.src);
    let mut out = !0u64;
    let ok = unsafe {
        ffi::avm_shim_bitstring_extract_integer(
            src_guarded.as_ptr().add(PAD),
            case.src.len(),
            case.offset,
            case.bit_count,
            case.flags as i32,
            &mut out,
        )
    };
    assert!(ok);
    assert_eq!(
        out,
        reference_extract_any_integer(&case.src, case.offset, case.bit_count, case.flags),
        "offset={} n={} flags={}",
        case.offset,
        case.bit_count,
        case.flags
    );
    assert!(src_guarded[..PAD].iter().all(|&b| b == GUARD));
    assert!(src_guarded[src_guarded.len() - PAD..]
        .iter()
        .all(|&b| b == GUARD));
}

#[ephyra::test(gen = integer_field_cases())]
fn bitstring_insert_integer_fast_paths_match_reference(case: IntegerFieldCase) {
    let mut out = guarded(&case.dst);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_integer(
            case.dst.as_ptr(),
            case.dst.len(),
            case.offset,
            case.value,
            case.bit_count,
            case.flags as i32,
            out.as_mut_ptr().add(PAD),
        )
    };
    assert!(ok);
    let expected_data = reference_insert_any_integer(
        case.offset,
        case.value,
        case.bit_count,
        case.flags,
        case.dst.len(),
    );
    assert_eq!(out, guarded(&expected_data));
}

fn reference_write_bits(dst: &mut [u8], offset: usize, src: &[u8]) {
    for i in 0..src.len() * 8 {
        let dst_bit = offset + i;
        let mask = 1u8 << (7 - (dst_bit % 8));
        if src[i / 8] & (1u8 << (7 - (i % 8))) != 0 {
            dst[dst_bit / 8] |= mask;
        } else {
            dst[dst_bit / 8] &= !mask;
        }
    }
}

fn initial_binary(len: usize) -> Vec<u8> {
    (0..len)
        .map(|i| (i as u8).wrapping_mul(37).wrapping_add(0x5A))
        .collect()
}

#[ephyra::test(gen = codepoint_cases())]
fn bitstring_insert_utf_matches_reference(case: CodepointCase) {
    for &offset in &[0usize, 1, 7, 8, 9, 31] {
        let binary_size = bits_to_bytes(offset + 32);
        let initial = initial_binary(binary_size);

        let mut out = guarded(&initial);
        let mut out_size = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_bitstring_insert_utf8(
                initial.as_ptr(),
                initial.len(),
                offset,
                case.codepoint,
                &mut out_size,
                out.as_mut_ptr().add(PAD),
            )
        };
        if let Some(ch) = char::from_u32(case.codepoint) {
            let mut encoded = [0u8; 4];
            let encoded = ch.encode_utf8(&mut encoded).as_bytes();
            let mut expected = initial.clone();
            reference_write_bits(&mut expected, offset, encoded);
            assert!(ok, "cp={:#x} offset={offset}", case.codepoint);
            assert_eq!(out_size, encoded.len());
            assert_eq!(out, guarded(&expected));
        } else {
            assert!(!ok, "cp={:#x} offset={offset}", case.codepoint);
            assert_eq!(out_size, usize::MAX);
            assert_eq!(out, guarded(&initial));
        }

        let mut out = guarded(&initial);
        let mut out_size = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_bitstring_insert_utf16(
                initial.as_ptr(),
                initial.len(),
                offset,
                case.codepoint,
                case.flags as i32,
                &mut out_size,
                out.as_mut_ptr().add(PAD),
            )
        };
        match reference_utf16_encode(case.codepoint, case.flags) {
            Some(encoded) => {
                let mut expected = initial.clone();
                reference_write_bits(&mut expected, offset, &encoded);
                assert!(
                    ok,
                    "cp={:#x} flags={} offset={offset}",
                    case.codepoint, case.flags
                );
                assert_eq!(out_size, encoded.len());
                assert_eq!(out, guarded(&expected));
            }
            None => {
                assert!(!ok);
                assert_eq!(out_size, usize::MAX);
                assert_eq!(out, guarded(&initial));
            }
        }

        let mut out = guarded(&initial);
        let ok = unsafe {
            ffi::avm_shim_bitstring_insert_utf32(
                initial.as_ptr(),
                initial.len(),
                offset,
                case.codepoint,
                case.flags as i32,
                out.as_mut_ptr().add(PAD),
            )
        };
        match reference_utf32_encode(case.codepoint, case.flags) {
            Some(encoded) => {
                let mut expected = initial.clone();
                reference_write_bits(&mut expected, offset, &encoded);
                assert!(ok);
                assert_eq!(out, guarded(&expected));
            }
            None => {
                assert!(!ok);
                assert_eq!(out, guarded(&initial));
            }
        }
    }
}

fn unit_source(src: &[u8], offset: usize) -> Vec<u8> {
    let total_bits = src.len() * 8;
    if offset > total_bits {
        return Vec::new();
    }
    let mut avail = (total_bits - offset) / 8;
    if offset & 7 == 0 {
        return src[offset / 8..offset / 8 + avail].to_vec();
    }
    if avail > 4 {
        avail = 4;
    }
    let mut buf = vec![0u8; avail];
    reference_copy_bits_from(&mut buf, src, offset, avail * 8);
    buf
}

#[ephyra::test(gen = slice_cases())]
fn bitstring_slice_matches_reference_case(case: SliceCase) {
    let mut expected = vec![0u8; bits_to_bytes(case.len_bits)];
    for i in 0..case.len_bits {
        let src_bit = case.offset + i;
        if case.bytes[src_bit / 8] & (1u8 << (7 - (src_bit % 8))) != 0 {
            expected[i / 8] |= 1u8 << (7 - (i % 8));
        }
    }
    let mut out = vec![0xAAu8; 136];
    let mut out_size = usize::MAX;
    let mut out_bit_size = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_bitstring_slice(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.bit_len,
            case.offset,
            case.len_bits,
            out.as_mut_ptr(),
            out.len(),
            &mut out_size,
            &mut out_bit_size,
        )
    };
    assert!(
        ok,
        "bit_len={} offset={} len_bits={} bytes={:?}",
        case.bit_len, case.offset, case.len_bits, case.bytes
    );
    assert_eq!(
        out_bit_size, case.len_bits,
        "bit_len={} offset={} len_bits={}",
        case.bit_len, case.offset, case.len_bits
    );
    assert_eq!(
        out_size,
        expected.len(),
        "bit_len={} offset={} len_bits={}",
        case.bit_len,
        case.offset,
        case.len_bits
    );
    let mut actual = out[..out_size].to_vec();
    let mut expected = expected;
    let trailing = case.len_bits % 8;
    if trailing != 0 {
        // Bits past the bitstring's bit length in its trailing byte are
        // padding and may retain parent binary bits when the slice is shared.
        let mask = 0xFFu8 << (8 - trailing);
        *actual.last_mut().unwrap() &= mask;
        *expected.last_mut().unwrap() &= mask;
    }
    assert_eq!(
        actual, expected,
        "bit_len={} offset={} len_bits={} bytes={:?}",
        case.bit_len, case.offset, case.len_bits, case.bytes
    );
    assert!(
        out[out_size..].iter().all(|&b| b == 0xAA),
        "bit_len={} offset={} len_bits={}",
        case.bit_len,
        case.offset,
        case.len_bits
    );
}

#[test]
fn bitstring_slice_materializes_refc_backed_result() {
    // Unaligned offset prevents sharing; a result above REFC_BINARY_MIN must
    // be materialized into a refc binary instead of a shared sub-binary.
    let src: Vec<u8> = (0..80u8).collect();
    let offset = 1usize;
    let len_bits = 65 * 8;
    let mut expected = vec![0u8; 65];
    for i in 0..len_bits {
        let src_bit = offset + i;
        if src[src_bit / 8] & (1u8 << (7 - (src_bit % 8))) != 0 {
            expected[i / 8] |= 1u8 << (7 - (i % 8));
        }
    }
    let mut out = vec![0xAAu8; 65];
    let mut out_size = usize::MAX;
    let mut out_bit_size = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_bitstring_slice(
            src.as_ptr(),
            src.len(),
            src.len() * 8,
            offset,
            len_bits,
            out.as_mut_ptr(),
            out.len(),
            &mut out_size,
            &mut out_bit_size,
        )
    };
    assert!(ok);
    assert_eq!(out_bit_size, len_bits);
    assert_eq!(out_size, expected.len());
    assert_eq!(out, expected);
}

fn reference_write_integer(
    initial: &[u8],
    offset: usize,
    value: i64,
    n: usize,
    flags: u32,
) -> Vec<u8> {
    let mut dst = initial.to_vec();
    for (i, bit) in reference_field_bits(value, n, flags)
        .into_iter()
        .enumerate()
    {
        let bit_pos = offset + i;
        let mask = 1u8 << (7 - (bit_pos % 8));
        if bit {
            dst[bit_pos / 8] |= mask;
        } else {
            dst[bit_pos / 8] &= !mask;
        }
    }
    dst
}

fn reference_f16_to_f64(raw: u16) -> Option<f64> {
    let exp = (raw >> 10) & 0x1F;
    if exp == 0x1F {
        return None;
    }
    let sign = if raw & 0x8000 != 0 { -1.0f64 } else { 1.0f64 };
    let mantissa = (raw & 0x3FF) as f64;
    let value = if exp == 0 {
        mantissa * 2.0f64.powi(-24)
    } else {
        (1.0 + mantissa / 1024.0) * 2.0f64.powi(exp as i32 - 15)
    };
    Some(sign * value)
}

fn reference_extract_float_field(
    bytes: &[u8],
    offset: usize,
    width: u32,
    flags: u32,
) -> Option<f64> {
    let raw = reference_extract_any_integer(bytes, offset, width as usize, flags);
    match width {
        16 => reference_f16_to_f64(raw as u16),
        32 => {
            let value = f32::from_bits(raw as u32);
            if value.is_finite() {
                Some(value as f64)
            } else {
                None
            }
        }
        64 => {
            let value = f64::from_bits(raw);
            if value.is_finite() {
                Some(value)
            } else {
                None
            }
        }
        _ => None,
    }
}

#[ephyra::test(gen = float_field_extract_cases())]
fn bitstring_extract_float_matches_reference(case: FloatFieldExtractCase) {
    let mut out = 123.25f64;
    let ok = unsafe {
        ffi::avm_shim_bitstring_extract_float(
            case.width as i32,
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.offset,
            case.width as i32,
            case.flags as i32,
            &mut out,
        )
    };
    match reference_extract_float_field(&case.bytes, case.offset, case.width, case.flags) {
        Some(expected) => {
            assert!(
                ok,
                "bytes={:?} offset={} width={} flags={}",
                case.bytes, case.offset, case.width, case.flags
            );
            assert_eq!(
                out.to_bits(),
                expected.to_bits(),
                "bytes={:?} offset={} width={} flags={}",
                case.bytes,
                case.offset,
                case.width,
                case.flags
            );
        }
        None => {
            assert!(
                !ok,
                "bytes={:?} offset={} width={} flags={}",
                case.bytes, case.offset, case.width, case.flags
            );
            assert_eq!(out.to_bits(), 123.25f64.to_bits());
        }
    }
}

#[ephyra::test(gen = float_field_insert_cases())]
fn bitstring_insert_float_matches_reference(case: FloatFieldInsertCase) {
    let value = f64::from_bits(case.bits);
    let field_bits = if case.width == 32 {
        (value as f32).to_bits() as u64
    } else {
        case.bits
    };
    let expected = reference_write_integer(
        &case.initial,
        case.offset,
        field_bits as i64,
        case.width as usize,
        case.flags,
    );
    let mut out = guarded(&case.initial);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_float(
            case.width as i32,
            case.initial.as_ptr(),
            case.initial.len(),
            case.offset,
            value,
            case.flags as i32,
            out.as_mut_ptr().add(PAD),
        )
    };
    assert!(
        ok,
        "bits={:#018x} offset={} width={} flags={}",
        case.bits, case.offset, case.width, case.flags
    );
    assert_eq!(
        out,
        guarded(&expected),
        "bits={:#018x} offset={} width={} flags={}",
        case.bits,
        case.offset,
        case.width,
        case.flags
    );
}

#[ephyra::test(gen = half_insert_cases())]
fn bitstring_insert_f16_exact_half_roundtrips(case: HalfInsertCase) {
    let value = reference_f16_to_f64(case.raw).unwrap();
    let expected =
        reference_write_integer(&case.initial, case.offset, case.raw as i64, 16, case.flags);
    let mut out = guarded(&case.initial);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_float(
            16,
            case.initial.as_ptr(),
            case.initial.len(),
            case.offset,
            value,
            case.flags as i32,
            out.as_mut_ptr().add(PAD),
        )
    };
    assert!(
        ok,
        "raw={:#06x} offset={} flags={}",
        case.raw, case.offset, case.flags
    );
    assert_eq!(
        out,
        guarded(&expected),
        "raw={:#06x} offset={} flags={}",
        case.raw,
        case.offset,
        case.flags
    );
}

fn reference_insert_bigint_field(
    initial: &[u8],
    offset: usize,
    digits: &[u32],
    sign: i32,
    n: usize,
    flags: u32,
) -> Vec<u8> {
    let mut twos = vec![0u8; 32];
    for (i, &digit) in digits.iter().enumerate() {
        let base = i * 4;
        if base + 4 <= twos.len() {
            twos[base..base + 4].copy_from_slice(&digit.to_le_bytes());
        }
    }
    let negative = sign == INTN_NEGATIVE;
    if negative {
        for byte in &mut twos {
            *byte = !*byte;
        }
        let mut carry = 1u16;
        for byte in &mut twos {
            let sum = *byte as u16 + carry;
            *byte = sum as u8;
            carry = sum >> 8;
        }
    }
    let little = is_little_endian(flags);
    let mut dst = initial.to_vec();
    for p in 0..n {
        let value_bit = if little {
            let whole = n & !7;
            if p < whole {
                (p / 8) * 8 + (7 - (p % 8))
            } else {
                let rem = n - whole;
                whole + (rem - 1 - (p - whole))
            }
        } else {
            n - 1 - p
        };
        let bit = if value_bit < twos.len() * 8 {
            (twos[value_bit / 8] >> (value_bit % 8)) & 1
        } else if negative {
            1
        } else {
            0
        };
        let bit_pos = offset + p;
        let mask = 1u8 << (7 - (bit_pos % 8));
        if bit != 0 {
            dst[bit_pos / 8] |= mask;
        } else {
            dst[bit_pos / 8] &= !mask;
        }
    }
    dst
}

fn reference_extract_bigint_bytes(bytes: &[u8], offset: usize, n: usize, flags: u32) -> Vec<u8> {
    let nbytes = (n + 7) / 8;
    let rem = n & 7;
    let mut field = [0u8; 32];
    reference_copy_bits_from(&mut field, bytes, offset, n);
    let mut out = vec![0u8; nbytes];
    let little = is_little_endian(flags);
    let signed = flags & SIGNED != 0;
    if little {
        out[..n / 8].copy_from_slice(&field[..n / 8]);
        if rem != 0 {
            out[n / 8] = field[n / 8] >> (8 - rem);
        }
        let msb_shift = if rem != 0 { rem } else { 8 } - 1;
        let negative = n != 0 && (out[nbytes - 1] >> msb_shift) & 1 != 0;
        if negative && signed && rem != 0 {
            out[nbytes - 1] |= 0xFFu8 << rem;
        }
    } else {
        let pad = nbytes * 8 - n;
        reference_copy_bits(&mut out, pad, &field, n);
        let negative = n != 0 && (out[0] >> (7 - pad)) & 1 != 0;
        if negative && signed && pad != 0 {
            out[0] |= 0xFFu8 << (8 - pad);
        }
    }
    out
}

#[ephyra::test(gen = bigint_field_insert_cases())]
fn bitstring_insert_bigint_matches_reference(case: BigintFieldInsertCase) {
    let expected = reference_insert_bigint_field(
        &case.initial,
        case.offset,
        &case.digits,
        case.sign,
        case.n,
        case.flags,
    );
    let mut out = guarded(&case.initial);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_bigint(
            case.initial.as_ptr(),
            case.initial.len(),
            case.offset,
            case.digits.as_ptr(),
            case.digits.len(),
            case.sign,
            case.n,
            case.flags as i32,
            out.as_mut_ptr().add(PAD),
        )
    };
    assert!(
        ok,
        "offset={} n={} flags={} digits={:?} sign={}",
        case.offset, case.n, case.flags, case.digits, case.sign
    );
    assert_eq!(
        out,
        guarded(&expected),
        "offset={} n={} flags={} digits={:?} sign={}",
        case.offset,
        case.n,
        case.flags,
        case.digits,
        case.sign
    );
}

#[ephyra::test(gen = bigint_field_extract_cases())]
fn bitstring_extract_bigint_bytes_matches_reference(case: BigintFieldExtractCase) {
    let expected = reference_extract_bigint_bytes(&case.bytes, case.offset, case.n, case.flags);
    let mut out = vec![0xAAu8; 33];
    let mut out_size = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_bitstring_extract_bigint_bytes(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.offset,
            case.n,
            case.flags as i32,
            out.as_mut_ptr(),
            &mut out_size,
        )
    };
    assert!(
        ok,
        "bytes={:?} offset={} n={} flags={}",
        case.bytes, case.offset, case.n, case.flags
    );
    assert_eq!(out_size, expected.len());
    assert_eq!(
        &out[..expected.len()],
        expected.as_slice(),
        "bytes={:?} offset={} n={} flags={}",
        case.bytes,
        case.offset,
        case.n,
        case.flags
    );
    assert!(
        out[expected.len()..].iter().all(|&b| b == 0xAA),
        "bytes={:?} offset={} n={} flags={}",
        case.bytes,
        case.offset,
        case.n,
        case.flags
    );
}

#[test]
fn bitstring_flags_to_intn_opts_matches_reference() {
    for flags in 0..=0x1Fu32 {
        let mut expected = 0u32;
        if flags & LITTLE_ENDIAN != 0 {
            expected |= 2;
        }
        if flags & SIGNED != 0 {
            expected |= 1;
        }
        if cfg!(target_endian = "little") && flags & NATIVE_ENDIAN != 0 {
            expected |= 2;
        }
        let actual = unsafe { ffi::avm_shim_bitstring_flags_to_intn_opts(flags as i32) };
        assert_eq!(actual, expected as i32, "flags={flags:#x}");
    }
}

fn reference_match_utf8(bytes: &[u8]) -> Option<(u32, usize)> {
    if bytes.is_empty() {
        return None;
    }
    match std::str::from_utf8(bytes) {
        Ok(s) => {
            let ch = s.chars().next().unwrap();
            Some((ch as u32, ch.len_utf8()))
        }
        Err(err) if err.valid_up_to() > 0 => {
            let valid = std::str::from_utf8(&bytes[..err.valid_up_to()]).unwrap();
            let ch = valid.chars().next().unwrap();
            Some((ch as u32, ch.len_utf8()))
        }
        Err(_) => None,
    }
}

#[ephyra::test(gen = encoded_bytes_cases())]
fn bitstring_match_utf_matches_reference(case: EncodedBytesCase) {
    let total_bits = case.bytes.len() * 8;
    let mut offsets = vec![0usize, 1, 7, 8, 9, 15];
    offsets.retain(|&offset| offset <= total_bits);
    offsets.push(total_bits);
    offsets.sort_unstable();
    offsets.dedup();
    for &offset in &offsets {
        let source = unit_source(&case.bytes, offset);
        let mut codepoint = 0xDEAD_BEEFu32;
        let mut out_size = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_bitstring_match_utf8(
                case.bytes.as_ptr(),
                case.bytes.len(),
                offset,
                &mut codepoint,
                &mut out_size,
            )
        };
        match reference_match_utf8(&source) {
            Some((expected_cp, expected_size)) => {
                assert!(ok, "bytes={:?} offset={offset}", case.bytes);
                assert_eq!((codepoint, out_size), (expected_cp, expected_size));
            }
            None => {
                assert!(!ok, "bytes={:?} offset={offset}", case.bytes);
                assert_eq!(codepoint, 0xDEAD_BEEFu32);
                assert_eq!(out_size, usize::MAX);
            }
        }

        for flags in [
            0u32,
            LITTLE_ENDIAN,
            NATIVE_ENDIAN,
            LITTLE_ENDIAN | NATIVE_ENDIAN,
        ] {
            let mut c = -12345i32;
            let mut out_size = usize::MAX;
            let ok = unsafe {
                ffi::avm_shim_bitstring_match_utf16(
                    case.bytes.as_ptr(),
                    case.bytes.len(),
                    offset,
                    &mut c,
                    &mut out_size,
                    flags as i32,
                )
            };
            match reference_utf16_decode(&source, flags) {
                Some((expected_c, expected_size)) => {
                    assert!(ok, "bytes={:?} offset={offset} flags={flags}", case.bytes);
                    assert_eq!(c as u32, expected_c);
                    assert_eq!(out_size, expected_size);
                }
                None => {
                    assert!(!ok, "bytes={:?} offset={offset} flags={flags}", case.bytes);
                    assert_eq!(c, -12345i32);
                    assert_eq!(out_size, usize::MAX);
                }
            }

            let mut c = i32::MIN;
            let ok = unsafe {
                ffi::avm_shim_bitstring_match_utf32(
                    case.bytes.as_ptr(),
                    case.bytes.len(),
                    offset,
                    &mut c,
                    flags as i32,
                )
            };
            match reference_utf32_decode(&source, flags) {
                Some(expected_c) => {
                    assert!(ok, "bytes={:?} offset={offset} flags={flags}", case.bytes);
                    assert_eq!(c as u32, expected_c);
                }
                None => {
                    assert!(!ok, "bytes={:?} offset={offset} flags={flags}", case.bytes);
                    assert_eq!(c, i32::MIN);
                }
            }
        }
    }
}

#[test]
fn bitstring_edge_float_and_bigint_paths() {
    let src = [0u8; 4];
    let mut out = [0u8; 16];
    unsafe {
        // Non-finite floats are rejected by each float insert width.
        assert!(!ffi::avm_shim_bitstring_insert_float(
            16,
            src.as_ptr(),
            src.len(),
            0,
            f64::NAN,
            0,
            out.as_mut_ptr(),
        ));
        assert!(!ffi::avm_shim_bitstring_insert_float(
            32,
            src.as_ptr(),
            src.len(),
            0,
            f64::INFINITY,
            0,
            out.as_mut_ptr(),
        ));
        assert!(!ffi::avm_shim_bitstring_insert_float(
            64,
            src.as_ptr(),
            src.len(),
            0,
            f64::NAN,
            0,
            out.as_mut_ptr(),
        ));
        // Out-of-range destination for a float insert.
        let init_guarded = [0xA5u8; 16];
        let mut out_guarded = [0x5Au8; 16];
        assert!(!ffi::avm_shim_bitstring_insert_float(
            32,
            init_guarded.as_ptr(),
            1,
            0,
            1.0,
            0,
            out_guarded.as_mut_ptr(),
        ));
        assert_eq!(out_guarded[0], 0xA5, "rejected float insert must not write");
        assert_eq!(
            &out_guarded[1..],
            &[0x5Au8; 15],
            "rejected float insert must not write past destination"
        );
        // Offsets past the end of the source/destination must fail cleanly
        // without size_t underflow in bitstring.{h,c}.
        let mut ext_int = 0u64;
        assert!(!ffi::avm_shim_bitstring_extract_integer(
            src.as_ptr(),
            1,
            16,
            8,
            0,
            &mut ext_int,
        ));
        let mut utf_size = 0usize;
        let mut utf8_c = 0u32;
        assert!(!ffi::avm_shim_bitstring_match_utf8(
            src.as_ptr(),
            1,
            16,
            &mut utf8_c,
            &mut utf_size,
        ));
        let mut utf_c = 0i32;
        assert!(!ffi::avm_shim_bitstring_match_utf16(
            src.as_ptr(),
            1,
            16,
            &mut utf_c,
            &mut utf_size,
            0,
        ));
        assert!(!ffi::avm_shim_bitstring_match_utf32(
            src.as_ptr(),
            1,
            16,
            &mut utf_c,
            0,
        ));
        let mut ext_float = 0.0f64;
        assert!(!ffi::avm_shim_bitstring_extract_float(
            32,
            src.as_ptr(),
            1,
            16,
            32,
            0,
            &mut ext_float,
        ));
        let mut out_past = [0x5Au8; 16];
        assert!(!ffi::avm_shim_bitstring_insert_float(
            32,
            init_guarded.as_ptr(),
            1,
            16,
            1.0,
            0,
            out_past.as_mut_ptr(),
        ));
        assert_eq!(out_past[0], 0xA5);
        assert_eq!(&out_past[1..], &[0x5Au8; 15]);
        let mut big_bytes = [0u8; 64];
        let mut big_size = 0usize;
        assert!(!ffi::avm_shim_bitstring_extract_bigint_bytes(
            src.as_ptr(),
            1,
            16,
            8,
            0,
            big_bytes.as_mut_ptr(),
            &mut big_size,
        ));
        // f64 -> f32 rounding that overflows to infinity after mantissa carry.
        // ulp(f32::MAX) is 2^104, so +0.75*2^104 exceeds half-ulp and carries.
        let max_f32 = f32::MAX as f64;
        let round_to_inf = max_f32 + 0.75 * 2f64.powi(104);
        assert!(round_to_inf.is_finite());
        assert_eq!(round_to_inf as f32, f32::INFINITY);
        let mut out_inf = [0x5Au8; 16];
        assert!(ffi::avm_shim_bitstring_insert_float(
            32,
            src.as_ptr(),
            4,
            0,
            round_to_inf,
            0,
            out_inf.as_mut_ptr(),
        ));
        assert_eq!(&out_inf[..4], &f32::INFINITY.to_be_bytes());
        assert!(out_inf[4..].iter().all(|&b| b == 0x5A));
        // f64 -> f32 subnormal rounding that carries into the smallest normal.
        let min_normal = 2f64.powi(-126);
        let round_to_normal = min_normal - 0.75 * 2f64.powi(-150);
        let mut out_norm = [0x5Au8; 16];
        assert!(ffi::avm_shim_bitstring_insert_float(
            32,
            src.as_ptr(),
            4,
            0,
            round_to_normal,
            0,
            out_norm.as_mut_ptr(),
        ));
        assert_eq!(&out_norm[..4], &f32::MIN_POSITIVE.to_be_bytes());
        assert!(out_norm[4..].iter().all(|&b| b == 0x5A));
        // Extract float with an unsupported bit count reaches the default arm.
        let mut f_rej = 123.5f64;
        assert!(!ffi::avm_shim_bitstring_extract_float(
            32,
            src.as_ptr(),
            src.len(),
            0,
            8,
            0,
            &mut f_rej,
        ));
        assert_eq!(f_rej, 123.5);

        // Bigint insert out of bounds and oversized scratch conversion.
        // avm_shim_bitstring_insert_bigint copies `initial[..binary_size]` into `out`,
        // so pass 0xA5 sentinels to prove rejected calls leave `bin` untouched.
        let digits = [1u32];
        let src_sentinel = [0xA5u8; 1];
        let mut out_bi_rej = [0xA5u8; 16];
        assert!(!ffi::avm_shim_bitstring_insert_bigint(
            src_sentinel.as_ptr(),
            1,
            16,
            digits.as_ptr(),
            1,
            0,
            8,
            0,
            out_bi_rej.as_mut_ptr(),
        ));
        assert_eq!(out_bi_rej, [0xA5u8; 16]);
        let big_sentinel = [0xA5u8; 128];
        let mut big_out = [0x5Au8; 128];
        let huge_digits = vec![1u32; 64];
        assert!(!ffi::avm_shim_bitstring_insert_bigint(
            big_sentinel.as_ptr(),
            big_sentinel.len(),
            0,
            huge_digits.as_ptr(),
            huge_digits.len(),
            0,
            64,
            0,
            big_out.as_mut_ptr(),
        ));
        assert_eq!(big_out, big_sentinel);
        let big_init = [0u8; 128];
        // Little-endian negative insertion (-1) wider than the bigint bytes.
        let mut big_neg = [0x5Au8; 128];
        assert!(ffi::avm_shim_bitstring_insert_bigint(
            big_init.as_ptr(),
            big_init.len(),
            0,
            digits.as_ptr(),
            1,
            4,
            1024,
            18,
            big_neg.as_mut_ptr(),
        ));
        assert_eq!(big_neg, [0xFFu8; 128]);
        // Non-trivial negative LE bigint and non-byte-aligned 1021-bit width.
        let multi_digits = [0x1234_5678u32, 0x9ABC_DEF0u32];
        let mut big_multi = [0x5Au8; 128];
        assert!(ffi::avm_shim_bitstring_insert_bigint(
            big_init.as_ptr(),
            big_init.len(),
            0,
            multi_digits.as_ptr(),
            multi_digits.len(),
            4,
            1024,
            18,
            big_multi.as_mut_ptr(),
        ));
        let mut expected_multi = [0xFFu8; 128];
        let neg_val = -(0x9ABC_DEF0_1234_5678i128);
        expected_multi[..16].copy_from_slice(&neg_val.to_le_bytes());
        assert_eq!(big_multi, expected_multi);

        let mut big_unaligned = [0u8; 128];
        let init_unaligned = [0u8; 128];
        assert!(ffi::avm_shim_bitstring_insert_bigint(
            init_unaligned.as_ptr(),
            init_unaligned.len(),
            0,
            digits.as_ptr(),
            1,
            4,
            1021,
            18,
            big_unaligned.as_mut_ptr(),
        ));
        assert!(big_unaligned[..127].iter().all(|&b| b == 0xFF));
        assert_eq!(big_unaligned[127], 0xF8);

        // Bigint extraction past the 32-byte maximum.
        let mut extracted = [0xA5u8; 40];
        let mut extracted_size = 99usize;
        assert!(!ffi::avm_shim_bitstring_extract_bigint_bytes(
            src.as_ptr(),
            src.len(),
            0,
            4096,
            0,
            extracted.as_mut_ptr(),
            &mut extracted_size,
        ));
        assert!(extracted.iter().all(|&b| b == 0xA5));
        assert_eq!(extracted_size, 99);
        let _ = out;
    }
}

#[test]
fn bitstring_slice_refc_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_bitstring_slice_oom_sweep() }, 0);
}

fn reference_f64_to_f16(value: f64) -> u16 {
    let bits = value.to_bits();
    let sign = ((bits >> 63) as u16) << 15;
    if (bits & 0x7FFF_FFFF_FFFF_FFFF) == 0 {
        return sign;
    }
    let exp = ((bits >> 52) & 0x7FF) as i32 - 1023;
    let sig = (bits & ((1u64 << 52) - 1)) | (1u64 << 52);
    let round_shift = |v: u64, shift: u32| -> u64 {
        let q = v >> shift;
        let half = 1u64 << (shift - 1);
        let rem = v & ((1u64 << shift) - 1);
        if rem > half || (rem == half && (q & 1) == 1) {
            q + 1
        } else {
            q
        }
    };
    if exp > 15 {
        sign | 0x7C00
    } else if exp < -25 {
        sign
    } else if exp < -14 {
        let denorm = round_shift(sig, (28 - exp) as u32) as u16;
        sign | denorm
    } else {
        let f16_exp = (exp + 15) as u16;
        let rounded = round_shift(sig, 42);
        let mant = (rounded & 0x3FF) as u16;
        let next_exp = if rounded > 0x7FF { f16_exp + 1 } else { f16_exp };
        if next_exp > 30 {
            sign | 0x7C00
        } else {
            sign | (next_exp << 10) | mant
        }
    }
}

#[ephyra::test(gen = float_field_insert_cases())]
fn bitstring_insert_f16_general_matches_reference(case: FloatFieldInsertCase) {
    let value = f64::from_bits(case.bits);
    let f16_bits = reference_f64_to_f16(value) as u64;
    let len = case.initial.len().max(bits_to_bytes(case.offset + 16));
    let mut initial = case.initial.clone();
    initial.resize(len, 0x5A);
    let expected = reference_write_integer(&initial, case.offset, f16_bits as i64, 16, case.flags);
    let mut out = guarded(&initial);
    let ok = unsafe {
        ffi::avm_shim_bitstring_insert_float(
            16,
            initial.as_ptr(),
            initial.len(),
            case.offset,
            value,
            case.flags as i32,
            out.as_mut_ptr().add(PAD),
        )
    };
    assert!(ok, "bits={:#018x} offset={} flags={}", case.bits, case.offset, case.flags);
    assert_eq!(out, guarded(&expected), "bits={:#018x} offset={} flags={}", case.bits, case.offset, case.flags);
}

#[test]
fn bitstring_f16_rounding_boundaries() {
    let cases: &[(f64, u16)] = &[
        (65504.0, 0x7BFF),
        (65519.999, 0x7BFF),
        (65520.0, 0x7C00),
        (-65520.0, 0xFC00),
        (2f64.powi(-25), 0x0000),
        (f64::from_bits(2f64.powi(-25).to_bits() + 1), 0x0001),
        (3.0 * 2f64.powi(-25), 0x0002),
        (2f64.powi(-14) - 2f64.powi(-25), 0x0400),
        (1.0 + 2f64.powi(-11), 0x3C00),
        (1.0 + 2f64.powi(-11) + 2f64.powi(-52), 0x3C01),
        (0.0, 0x0000),
        (-0.0, 0x8000),
    ];
    for &(value, expected) in cases {
        assert_eq!(reference_f64_to_f16(value), expected, "oracle value={value:?}");
        let init = [0u8; 2];
        let mut out = [0xA5u8; 2];
        assert!(unsafe {
            ffi::avm_shim_bitstring_insert_float(16, init.as_ptr(), 2, 0, value, BIG_ENDIAN as i32, out.as_mut_ptr())
        });
        assert_eq!(out, expected.to_be_bytes(), "value={value:?}");
    }
}

#[ephyra::test(gen = atomvm_ephyra::intn_value_cases())]
fn bitstring_insert_float_term_integers_match_reference(case: atomvm_ephyra::IntnValueCase) {
    let mut vals = vec![case.value];
    if case.value == 0 {
        vals.extend([
            (1i64 << 53) + 1,
            (1i64 << 54) + 1,
            ((1i64 << 24) + 1) << 30 | 1,
            -((1i64 << 53) + 1),
            -((1i64 << 54) + 1),
            (1i64 << 59) - 1,
            -(1i64 << 59),
        ]);
    }
    for v in vals {
        for width in [16i32, 32, 64] {
            for flags in [BIG_ENDIAN, LITTLE_ENDIAN, NATIVE_ENDIAN] {
                let bits = match width {
                    16 => reference_f64_to_f16(v as f64) as u64,
                    32 => (v as f32).to_bits() as u64,
                    64 => (v as f64).to_bits(),
                    _ => unreachable!(),
                };
                let init = [0x5Au8; 10];
                let expected = reference_write_integer(&init, 3, bits as i64, width as usize, flags);
                let mut out = [0xA5u8; 10];
                assert!(unsafe {
                    ffi::avm_shim_bitstring_insert_float_term(
                        width,
                        init.as_ptr(),
                        init.len(),
                        3,
                        1,
                        v as u64,
                        std::ptr::null(),
                        0,
                        0,
                        flags as i32,
                        out.as_mut_ptr(),
                    )
                });
                assert_eq!(out, expected.as_slice(), "v={v} width={width} flags={flags}");
            }
        }
    }
    // Non-numeric term and invalid width must fail without mutating destination.
    let init = [0x5Au8; 8];
    let mut out = [0xA5u8; 8];
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_float_term(
            32, init.as_ptr(), init.len(), 0, 3, 0, std::ptr::null(), 0, 0, 0, out.as_mut_ptr()
        )
    });
    assert_eq!(out, init);
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_float_term(
            8, init.as_ptr(), init.len(), 0, 1, 42, std::ptr::null(), 0, 0, 0, out.as_mut_ptr()
        )
    });
    assert_eq!(out, init);
}

#[ephyra::test(gen = slice_cases())]
fn bitstring_get_tail_matches_reference(case: SliceCase) {
    let rem = case.bit_len - case.offset;
    let mut expected = vec![0u8; bits_to_bytes(rem)];
    for i in 0..rem {
        let src_bit = case.offset + i;
        if case.bytes[src_bit / 8] & (1u8 << (7 - (src_bit % 8))) != 0 {
            expected[i / 8] |= 1u8 << (7 - (i % 8));
        }
    }
    let mut out = vec![0xAAu8; 136];
    let mut out_size = usize::MAX;
    let mut out_bit_size = usize::MAX;
    assert!(unsafe {
        ffi::avm_shim_bitstring_get_tail(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.bit_len,
            case.offset,
            out.as_mut_ptr(),
            out.len(),
            &mut out_size,
            &mut out_bit_size,
        )
    });
    assert_eq!(out_bit_size, rem);
    assert_eq!(out_size, expected.len());
    let mut actual = out[..out_size].to_vec();
    let trailing = rem % 8;
    if trailing != 0 {
        let mask = 0xFFu8 << (8 - trailing);
        *actual.last_mut().unwrap() &= mask;
        *expected.last_mut().unwrap() &= mask;
    }
    assert_eq!(actual, expected);
    assert!(out[out_size..].iter().all(|&b| b == 0xAA));
}

#[test]
fn bitstring_slice_can_share_and_insert_capacity_failures() {
    let src: Vec<u8> = (0..80u8).collect();
    let mut out = vec![0u8; 128];
    let (mut out_size, mut out_bit_size) = (0usize, 0usize);
    let mut shared = false;
    // Refc source, byte-aligned offset, len_bits/8 >= SUB_BINARY_MIN (16) with trailing bits -> shared.
    assert!(unsafe {
        ffi::avm_shim_bitstring_slice_shared_check(
            src.as_ptr(), src.len(), src.len() * 8, 8, 20 * 8 + 5, true, &mut shared,
            out.as_mut_ptr(), out.len(), &mut out_size, &mut out_bit_size,
        )
    });
    assert!(shared, "expected aligned refc sub-binary slice to share");
    assert_eq!(out_bit_size, 20 * 8 + 5);

    // Unaligned offset -> cannot share.
    assert!(unsafe {
        ffi::avm_shim_bitstring_slice_shared_check(
            src.as_ptr(), src.len(), src.len() * 8, 9, 20 * 8 + 5, true, &mut shared,
            out.as_mut_ptr(), out.len(), &mut out_size, &mut out_bit_size,
        )
    });
    assert!(!shared, "unaligned slice must not share");

    // Too small (< SUB_BINARY_MIN) -> cannot share.
    assert!(unsafe {
        ffi::avm_shim_bitstring_slice_shared_check(
            src.as_ptr(), src.len(), src.len() * 8, 8, 4 * 8 + 3, true, &mut shared,
            out.as_mut_ptr(), out.len(), &mut out_size, &mut out_bit_size,
        )
    });
    assert!(!shared, "short slice must not share");

    // Capacity failures on integer, bigint, and float inserts leave destination intact.
    let small = [0x5Au8; 1];
    let mut dst = [0xA5u8; 4];
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_integer(small.as_ptr(), 1, 0, 0x1234, 16, 0, dst.as_mut_ptr())
    });
    assert_eq!(dst[0], 0x5A);
    let digits = [1u32, 0u32];
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_bigint(
            small.as_ptr(), 1, 0, digits.as_ptr(), digits.len(), atomvm_ephyra::INTN_POSITIVE, 16, 0, dst.as_mut_ptr(),
        )
    });
    assert_eq!(dst[0], 0x5A);
    for width in [16, 32, 64] {
        dst[0] = 0xA5;
        assert!(!unsafe {
            ffi::avm_shim_bitstring_insert_float(width, small.as_ptr(), 1, 0, 1.0, 0, dst.as_mut_ptr())
        }, "width={width} should fail capacity check");
        assert_eq!(dst[0], 0x5A, "width={width} modified destination on failure");
    }

    // Invalid codepoint (surrogate) failures on UTF inserts leave a 4-byte destination intact.
    let utf_buf = [0x5Au8; 4];
    let mut utf_dst = [0xA5u8; 4];
    let mut utf_size = 99usize;
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_utf8(utf_buf.as_ptr(), 4, 0, 0xD800, &mut utf_size, utf_dst.as_mut_ptr())
    });
    assert_eq!(utf_dst, utf_buf);
    utf_dst = [0xA5u8; 4];
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_utf16(utf_buf.as_ptr(), 4, 0, 0xD800, 0, &mut utf_size, utf_dst.as_mut_ptr())
    });
    assert_eq!(utf_dst, utf_buf);
    utf_dst = [0xA5u8; 4];
    assert!(!unsafe {
        ffi::avm_shim_bitstring_insert_utf32(utf_buf.as_ptr(), 4, 0, 0xD800, 0, utf_dst.as_mut_ptr())
    });
    assert_eq!(utf_dst, utf_buf);
}
