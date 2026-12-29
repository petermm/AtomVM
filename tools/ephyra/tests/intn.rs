//! Properties for `src/libAtomVM/intn.c` against a small reference model.
//!
//! The reference model uses arbitrary-length `u32` limbs; all generated inputs
//! stay within AtomVM's documented 8-limb / 256-bit limit.

use atomvm_ephyra::big::{arithmetic_shift_right, normalize, shift_left_mag, Big};
use atomvm_ephyra::{
    compare_magnitudes, ffi, intn_binary_cases, intn_byte_input_cases, intn_byte_output_cases,
    intn_division_cases, intn_double_cases, intn_string_cases, intn_unary_cases, intn_value_cases,
    IntnBinaryCase, IntnByteInputCase, IntnByteOutputCase, IntnDivisionCase, IntnDoubleCase,
    IntnStringCase, IntnUnaryCase, IntnValueCase, INTN_MAX_IN_LEN, INTN_MAX_RES_LEN, INTN_NEGATIVE,
    INTN_POSITIVE,
};

fn assert_big_result(actual_digits: &[u32], actual_sign: i32, expected: &Big, context: &str) {
    let actual = Big::from_parts(actual_digits, actual_sign);
    assert_eq!(
        actual, *expected,
        "{context}: actual seems {actual_digits:?} sign {actual_sign}, expected {expected:?}"
    );
}

fn parse_big_input(digits: &[u32], sign: i32) -> Big {
    Big::from_parts(digits, sign)
}

/// Signed bitwise operations truncate results to AtomVM's maximum 8-limb
/// magnitude; an overflow such as -2^256 therefore normalizes back to zero.
fn truncate_bitwise_result(mut value: Big) -> Big {
    if value.mag.len() > INTN_MAX_IN_LEN {
        value.mag.truncate(INTN_MAX_IN_LEN);
        value.mag = normalize(value.mag);
        if value.mag.is_empty() {
            value.neg = false;
        }
    }
    value
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_cmp_matches_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    assert_eq!(compare_magnitudes(&case.a, &case.b), a.cmp_mag(&b));
    let actual_cmpu = unsafe {
        ffi::avm_shim_intn_cmpu(case.a.as_ptr(), case.a.len(), case.b.as_ptr(), case.b.len())
    };
    assert_eq!(actual_cmpu, a.cmp_mag(&b));
    let actual_cmp = unsafe {
        ffi::avm_shim_intn_cmp(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
        )
    };
    assert_eq!(actual_cmp, a.cmp_signed(&b));
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_addu_and_add_match_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len().max(case.b.len()) + 1;
    let mut addu = vec![0xDEAD_BEEFu32; out_cap + 2];
    let addu_len = unsafe {
        ffi::avm_shim_intn_addu(
            case.a.as_ptr(),
            case.a.len(),
            case.b.as_ptr(),
            case.b.len(),
            addu.as_mut_ptr(),
        )
    };
    assert!(addu_len <= out_cap);
    assert_eq!(&addu[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    let expected_u = Big {
        neg: false,
        mag: Big::add_mag(&normalize(case.a.clone()), &normalize(case.b.clone())),
    };
    assert_big_result(&addu[..addu_len], INTN_POSITIVE, &expected_u, "intn_addu");

    let mut add_out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut add_sign = 123;
    let add_len = unsafe {
        ffi::avm_shim_intn_add(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            add_out.as_mut_ptr(),
            &mut add_sign,
        )
    };
    assert!(add_len <= out_cap);
    assert_eq!(&add_out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(&add_out[..add_len], add_sign, &a.add(&b), "intn_add");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_subu_and_sub_match_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len().max(case.b.len()) + 1;
    if a.cmp_mag(&b) >= 0 {
        let mut subu = vec![0xDEAD_BEEFu32; out_cap + 2];
        let subu_len = unsafe {
            ffi::avm_shim_intn_subu(
                case.a.as_ptr(),
                case.a.len(),
                case.b.as_ptr(),
                case.b.len(),
                subu.as_mut_ptr(),
            )
        };
        assert!(subu_len <= out_cap);
        assert_eq!(&subu[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
        let expected_u = Big {
            neg: false,
            mag: Big::sub_mag(&normalize(case.a.clone()), &normalize(case.b.clone())),
        };
        assert_big_result(&subu[..subu_len], INTN_POSITIVE, &expected_u, "intn_subu");
    }

    let mut sub_out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut sub_sign = 123;
    let sub_len = unsafe {
        ffi::avm_shim_intn_sub(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            sub_out.as_mut_ptr(),
            &mut sub_sign,
        )
    };
    assert!(sub_len <= out_cap);
    assert_eq!(&sub_out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(&sub_out[..sub_len], sub_sign, &a.sub(&b), "intn_sub");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_mul_matches_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len() + case.b.len();
    let mut mulu = vec![0xDEAD_BEEFu32; out_cap + 2];
    unsafe {
        ffi::avm_shim_intn_mulu(
            case.a.as_ptr(),
            case.a.len(),
            case.b.as_ptr(),
            case.b.len(),
            mulu.as_mut_ptr(),
        )
    };
    assert_eq!(&mulu[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    let expected_u = Big {
        neg: false,
        mag: Big {
            neg: false,
            mag: normalize(case.a.clone()),
        }
        .mul(&Big {
            neg: false,
            mag: normalize(case.b.clone()),
        })
        .mag,
    };
    assert_big_result(&mulu[..out_cap], INTN_POSITIVE, &expected_u, "intn_mulu");

    let mut mul = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut mul_sign = 123;
    unsafe {
        ffi::avm_shim_intn_mul(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            mul.as_mut_ptr(),
            &mut mul_sign,
        )
    };
    assert_eq!(&mul[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(&mul[..out_cap], mul_sign, &a.mul(&b), "intn_mul");
}

fn division_sign(a_sign: i32, b_sign: i32) -> i32 {
    if (a_sign == INTN_NEGATIVE) ^ (b_sign == INTN_NEGATIVE) {
        INTN_NEGATIVE
    } else {
        INTN_POSITIVE
    }
}

#[ephyra::test(gen = intn_division_cases())]
fn intn_div_matches_reference(case: IntnDivisionCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let (expected_q, expected_r) = a.div_rem_mag(&b);
    let q_cap = case.a.len() - case.b.len() + 2;

    let mut q = vec![0xDEAD_BEEFu32; q_cap + 2];
    let mut r = vec![0xDEAD_BEEFu32; case.b.len() + 2];
    let mut r_len = usize::MAX;
    let q_len = unsafe {
        ffi::avm_shim_intn_divu(
            case.a.as_ptr(),
            case.a.len(),
            case.b.as_ptr(),
            case.b.len(),
            q.as_mut_ptr(),
            r.as_mut_ptr(),
            &mut r_len,
        )
    };
    assert!(q_len <= q_cap);
    assert!(r_len <= case.b.len());
    assert_eq!(&q[q_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_eq!(&r[case.b.len()..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    let expected_q_big = Big {
        neg: false,
        mag: expected_q.clone(),
    };
    let expected_r_big = Big {
        neg: false,
        mag: expected_r.clone(),
    };
    assert_big_result(&q[..q_len], INTN_POSITIVE, &expected_q_big, "intn_divu q");
    assert_big_result(&r[..r_len], INTN_POSITIVE, &expected_r_big, "intn_divu r");

    // r_out == NULL path.
    let mut q_only = vec![0xDEAD_BEEFu32; q_cap + 2];
    let q_only_len = unsafe {
        ffi::avm_shim_intn_divu(
            case.a.as_ptr(),
            case.a.len(),
            case.b.as_ptr(),
            case.b.len(),
            q_only.as_mut_ptr(),
            std::ptr::null_mut(),
            std::ptr::null_mut(),
        )
    };
    assert_eq!(q_only_len, q_len);
    assert_eq!(&q_only[q_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(
        &q_only[..q_only_len],
        INTN_POSITIVE,
        &expected_q_big,
        "intn_divu q only",
    );

    let mut qs = vec![0xDEAD_BEEFu32; q_cap + 2];
    let mut rs = vec![0xDEAD_BEEFu32; case.b.len() + 2];
    let mut qs_sign = 123;
    let mut rs_len = usize::MAX;
    let qs_len = unsafe {
        ffi::avm_shim_intn_div(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            qs.as_mut_ptr(),
            &mut qs_sign,
            rs.as_mut_ptr(),
            &mut rs_len,
        )
    };
    assert!(qs_len <= q_cap);
    assert!(rs_len <= case.b.len());
    assert_eq!(&qs[q_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_eq!(&rs[case.b.len()..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_eq!(qs_sign, division_sign(case.a_sign, case.b_sign));
    let expected_q_signed = Big {
        neg: (case.a_sign == INTN_NEGATIVE) != (case.b_sign == INTN_NEGATIVE)
            && !expected_q.is_empty(),
        mag: expected_q,
    };
    assert_big_result(&qs[..qs_len], qs_sign, &expected_q_signed, "intn_div q");
    assert_big_result(&rs[..rs_len], INTN_POSITIVE, &expected_r_big, "intn_div r");

    // intn_div with r_out == NULL, r_len_out == NULL path.
    let mut qs_only = vec![0xDEAD_BEEFu32; q_cap + 2];
    let mut qs_only_sign = 123;
    let qs_only_len = unsafe {
        ffi::avm_shim_intn_div(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            qs_only.as_mut_ptr(),
            &mut qs_only_sign,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
        )
    };
    assert_eq!(qs_only_len, qs_len);
    assert_eq!(qs_only_sign, qs_sign);
    assert_eq!(&qs_only[q_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(&qs_only[..qs_only_len], qs_only_sign, &expected_q_signed, "intn_div q only");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_bitwise_matches_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len().max(case.b.len()) + 1;

    let mut out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bor(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert!(len <= out_cap);
    assert_eq!(&out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bitwise(&b, '|')),
        "intn_bor",
    );

    let mut out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_band(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert!(len <= out_cap);
    assert_eq!(&out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bitwise(&b, '&')),
        "intn_band",
    );

    let mut out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bxor(
            case.a.as_ptr(),
            case.a.len(),
            case.a_sign,
            case.b.as_ptr(),
            case.b.len(),
            case.b_sign,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert!(len <= out_cap);
    assert_eq!(&out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bitwise(&b, '^')),
        "intn_bxor",
    );
}

#[ephyra::test(gen = intn_unary_cases())]
fn intn_bnot_and_shifts_match_reference(case: IntnUnaryCase) {
    let a = parse_big_input(&case.digits, case.sign);
    let out_cap = case.digits.len() + 2;
    let mut out = vec![0xDEAD_BEEFu32; out_cap + 2];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_bnot(
            case.digits.as_ptr(),
            case.digits.len(),
            case.sign,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    assert!(len <= out_cap);
    assert_eq!(&out[out_cap..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bnot()),
        "intn_bnot",
    );

    let max_len: usize = 8;
    let mut bsl = vec![0xDEAD_BEEFu32; 16];
    let bsl_len = unsafe {
        ffi::avm_shim_intn_bsl(
            case.digits.as_ptr(),
            case.digits.len(),
            case.shift,
            bsl.as_mut_ptr(),
        )
    };
    if bsl_len > max_len {
        // Documented overflow sentinel: output was not written.
        let new_bits = {
            let effective_bits =
                (a.mag.len() - 1) * 32 + (32 - a.mag.last().unwrap().leading_zeros() as usize);
            effective_bits + case.shift
        };
        assert_eq!(bsl_len, new_bits.div_ceil(32));
        assert!(bsl.iter().all(|&d| d == 0xDEAD_BEEF));
    } else {
        let expected_bsl = Big {
            neg: case.sign == INTN_NEGATIVE && !a.mag.is_empty(),
            mag: shift_left_mag(&a.mag, case.shift),
        };
        assert_big_result(&bsl[..bsl_len], case.sign, &expected_bsl, "intn_bsl");
    }

    let out_cap2 = case.digits.len() + 2;
    let mut bsr = vec![0xDEAD_BEEFu32; out_cap2 + 2];
    let bsr_len = unsafe {
        ffi::avm_shim_intn_bsr(
            case.digits.as_ptr(),
            case.digits.len(),
            case.sign,
            case.shift,
            bsr.as_mut_ptr(),
        )
    };
    assert!(bsr_len <= out_cap2);
    assert_eq!(&bsr[out_cap2..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    let expected_bsr = arithmetic_shift_right(&a, case.shift);
    assert_big_result(&bsr[..bsr_len], case.sign, &expected_bsr, "intn_bsr");
}

#[ephyra::test(gen = intn_unary_cases())]
fn intn_count_digits_and_double_match_reference(case: IntnUnaryCase) {
    let a = parse_big_input(&case.digits, case.sign);
    let expected_len = a.mag.len();
    let actual_len =
        unsafe { ffi::avm_shim_intn_count_digits(case.digits.as_ptr(), case.digits.len()) };
    assert_eq!(actual_len, expected_len);
    let mut with_leading_zero = case.digits.clone();
    with_leading_zero.push(0);
    let actual_len_zero = unsafe {
        ffi::avm_shim_intn_count_digits(with_leading_zero.as_ptr(), with_leading_zero.len())
    };
    assert_eq!(actual_len_zero, expected_len);

    let actual_double =
        unsafe { ffi::avm_shim_intn_to_double(case.digits.as_ptr(), case.digits.len(), case.sign) };
    let expected_double = a.to_f64();
    assert_eq!(
        actual_double.to_bits(),
        expected_double.to_bits(),
        "digits={:?} sign={} got={actual_double} expected={expected_double}",
        case.digits,
        case.sign
    );
}

fn big_from_integer_bytes(bytes: &[u8], opts: u32) -> Big {
    let signed = opts & 1 != 0;
    let little = opts & 2 != 0;
    let msb = if little {
        bytes[bytes.len() - 1]
    } else {
        bytes[0]
    };
    let mut mag = vec![0u32; bytes.len().div_ceil(4)];
    for (i, &byte) in bytes.iter().enumerate() {
        let pos = if little { i } else { bytes.len() - 1 - i };
        mag[pos / 4] |= (byte as u32) << (8 * (pos % 4));
    }
    let mag = normalize(mag);
    if signed && msb & 0x80 != 0 {
        let bits = bytes.len() * 8;
        let mut pow = vec![0u32; (bits / 32) + 1];
        pow[bits / 32] = 1u32 << (bits % 32);
        let magnitude = Big::sub_mag(&pow, &mag);
        Big {
            neg: !magnitude.is_empty(),
            mag: magnitude,
        }
    } else {
        Big { neg: false, mag }
    }
}

#[ephyra::test(gen = intn_byte_input_cases())]
fn intn_from_integer_bytes_matches_reference(case: IntnByteInputCase) {
    let expected = big_from_integer_bytes(&case.bytes, case.opts);
    let mut out = vec![0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
    let mut out_sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.opts as i32,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    let should_overflow = case.bytes.len() >= INTN_MAX_RES_LEN * 4 || expected.mag.len() > INTN_MAX_IN_LEN;
    if should_overflow {
        assert_eq!(len, -1, "expected overflow for len={} opts={}", case.bytes.len(), case.opts);
        return;
    }
    assert!(len >= 0, "bytes={:?} opts={}", case.bytes, case.opts);
    let len = len as usize;
    assert!(len <= INTN_MAX_IN_LEN);
    assert_big_result(
        &out[..len],
        out_sign,
        &expected,
        &format!(
            "intn_from_integer_bytes bytes={:?} opts={}",
            case.bytes, case.opts
        ),
    );
    if case.opts & 1 == 0 {
        let mut out2 = vec![0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
        let len2 = unsafe {
            ffi::avm_shim_intn_from_integer_bytes(
                case.bytes.as_ptr(),
                case.bytes.len(),
                case.opts as i32,
                out2.as_mut_ptr(),
                std::ptr::null_mut(),
            )
        };
        assert_eq!(len2, len as i32);
        assert_eq!(&out2[..len], &out[..len]);
    }
}

#[test]
fn intn_from_integer_bytes_boundaries() {
    // Empty input returns 0 digits.
    let mut out = vec![0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
    let mut out_sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(std::ptr::null(), 0, 0, out.as_mut_ptr(), &mut out_sign)
    };
    assert_eq!((len, out_sign), (0, 0));

    // 33-byte positive unsigned input with leading zero byte fits in 256 bits.
    let mut fit_be = vec![0u8; 33];
    fit_be[1] = 1;
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(
            fit_be.as_ptr(),
            fit_be.len(),
            0,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    assert_eq!(len, 8);

    // 33-byte positive unsigned input exceeding 256 bits must return -1 (not truncate).
    let mut over_be = vec![0u8; 33];
    over_be[0] = 1;
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(
            over_be.as_ptr(),
            over_be.len(),
            0,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    assert_eq!(len, -1);

    // 33-byte positive little-endian input exceeding 256 bits must return -1.
    let mut over_le = vec![0u8; 33];
    over_le[32] = 1;
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(
            over_le.as_ptr(),
            over_le.len(),
            2,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    assert_eq!(len, -1);

    // 44-byte input exceeds INTN_MAX_RES_LEN * 4 and must return -1.
    let huge = vec![0u8; 44];
    let len = unsafe {
        ffi::avm_shim_intn_from_integer_bytes(
            huge.as_ptr(),
            huge.len(),
            0,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    assert_eq!(len, -1);

    // intn_parse must reject a multi-chunk >256-bit value on the multiply step.
    let too_big = b"1".repeat(80);
    let mut parse_out = vec![0u32; INTN_MAX_RES_LEN + 5];
    let mut parse_sign = 0;
    let parsed = unsafe {
        ffi::avm_shim_intn_parse(
            too_big.as_ptr(),
            too_big.len(),
            10,
            parse_out.as_mut_ptr(),
            &mut parse_sign,
        )
    };
    assert_eq!(parsed, -1);
}

#[ephyra::test(gen = intn_byte_output_cases())]
fn intn_to_integer_bytes_matches_reference(case: IntnByteOutputCase) {
    let value = parse_big_input(&case.digits, case.sign);
    let little = case.opts & 2 != 0;
    let mut out = vec![0xB7u8; case.out_len];
    let result = unsafe {
        ffi::avm_shim_intn_to_integer_bytes(
            case.digits.as_ptr(),
            case.digits.len(),
            case.sign,
            case.opts as i32,
            out.as_mut_ptr(),
            case.out_len,
        )
    };
    if value.is_zero() {
        assert_eq!(result, case.out_len as i32);
        assert!(out.iter().all(|&b| b == 0));
        return;
    }
    if case.out_len < minimal_required_bytes(&value) {
        assert_eq!(
            result, -1,
            "digits={:?} sign={} opts={} out_len={}",
            case.digits, case.sign, case.opts, case.out_len
        );
        return;
    }
    let mut bytes = vec![0u8; case.out_len];
    let mut work = value.mag.clone();
    let mut n = 0usize;
    while !work.is_empty() && n < case.out_len {
        bytes[n] = (work[0] & 0xFF) as u8;
        let mut carry = 0u64;
        for limb in work.iter_mut().rev() {
            let cur = (carry << 32) | *limb as u64;
            *limb = (cur >> 8) as u32;
            carry = cur & 0xFF;
        }
        while work.last() == Some(&0) {
            work.pop();
        }
        n += 1;
    }
    if value.neg {
        let mut carry = 1u16;
        for byte in &mut bytes[..n] {
            let t = (!*byte) as u16 + carry;
            *byte = t as u8;
            carry = t >> 8;
        }
        for byte in &mut bytes[n..] {
            *byte = 0xFF;
        }
    }
    if !little {
        bytes.reverse();
    }
    assert_eq!(
        result, case.out_len as i32,
        "digits={:?} sign={} opts={} out_len={}",
        case.digits, case.sign, case.opts, case.out_len
    );
    assert_eq!(
        out, bytes,
        "digits={:?} sign={} opts={} out_len={}",
        case.digits, case.sign, case.opts, case.out_len
    );
}

fn minimal_required_bytes(value: &Big) -> usize {
    for i in (0..value.mag.len()).rev() {
        if value.mag[i] != 0 {
            return i * 4 + 4 - (value.mag[i].leading_zeros() as usize / 8);
        }
    }
    0
}

#[ephyra::test(gen = intn_byte_output_cases())]
fn intn_required_unsigned_integer_bytes_matches_reference(case: IntnByteOutputCase) {
    let value = parse_big_input(&case.digits, case.sign);
    let expected = minimal_required_bytes(&value);
    let actual = unsafe {
        ffi::avm_shim_intn_required_unsigned_integer_bytes(case.digits.as_ptr(), case.digits.len())
    };
    assert_eq!(actual, expected);
}

#[ephyra::test(gen = intn_string_cases())]
fn intn_to_string_and_parse_roundtrip(case: IntnStringCase) {
    let value = parse_big_input(&case.digits, case.sign);
    let expected = value.to_string_in_base(case.base);
    let mut buf = vec![0u8; 300];
    let len = unsafe {
        ffi::avm_shim_intn_to_string(
            case.digits.as_ptr(),
            case.digits.len(),
            case.sign,
            case.base as i32,
            buf.as_mut_ptr(),
            buf.len(),
        )
    };
    assert!(
        len >= 0,
        "digits={:?} sign={} base={} returned {len}",
        case.digits,
        case.sign,
        case.base
    );
    let actual = std::str::from_utf8(&buf[..len as usize]).unwrap();
    assert_eq!(actual, expected);

    let mut out = vec![0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
    let mut out_sign = 123;
    let parsed_len = unsafe {
        ffi::avm_shim_intn_parse(
            buf.as_ptr(),
            len as usize,
            case.base as i32,
            out.as_mut_ptr(),
            &mut out_sign,
        )
    };
    assert!(parsed_len >= 0);
    let parsed_len = parsed_len as usize;
    assert!(parsed_len <= INTN_MAX_RES_LEN);
    let parsed = Big::from_parts(&out[..parsed_len], out_sign);
    assert_eq!(
        parsed, value,
        "string={actual} base={} sign={}",
        case.base, out_sign
    );
}

#[ephyra::test(gen = intn_double_cases())]
fn intn_from_double_matches_reference(case: IntnDoubleCase) {
    let value = f64::from_bits(case.bits);
    let expected = Big::from_f64_trunc(value);
    let mut out = [0xDEAD_BEEFu32; INTN_MAX_RES_LEN + 2];
    let mut sign = 123;
    let len = unsafe { ffi::avm_shim_intn_from_double(value, out.as_mut_ptr(), &mut sign) };
    if expected.mag.len() >= INTN_MAX_RES_LEN {
        assert_eq!(
            len,
            -1,
            "value={value:?} bits={:#018x} expected too many digits ({})",
            case.bits,
            expected.mag.len()
        );
        return;
    }
    assert_eq!(
        len,
        expected.mag.len() as i32,
        "value={value:?} bits={:#018x}",
        case.bits
    );
    if expected.is_zero() {
        let expected_sign = if value >= 0.0 {
            INTN_POSITIVE
        } else {
            INTN_NEGATIVE
        };
        assert_eq!(sign, expected_sign, "value={value:?}");
    } else {
        let expected_sign = if expected.neg {
            INTN_NEGATIVE
        } else {
            INTN_POSITIVE
        };
        assert_eq!(sign, expected_sign, "value={value:?}");
        assert_eq!(
            &out[..len as usize],
            expected.mag.as_slice(),
            "value={value:?} bits={:#018x}",
            case.bits
        );
    }
}

fn normalized_u64_digits(value: u64) -> Vec<u32> {
    normalize(vec![value as u32, (value >> 32) as u32])
}

#[ephyra::test(gen = intn_value_cases())]
fn intn_inline_conversion_helpers_match_reference(case: IntnValueCase) {
    let value = case.value;
    let magnitude = value.unsigned_abs();

    let mut out = [0xDEAD_BEEFu32; 4];
    let mut sign = 123;
    unsafe { ffi::avm_shim_intn_from_int64(value, out.as_mut_ptr(), &mut sign) };
    assert_eq!(
        sign,
        if value < 0 {
            INTN_NEGATIVE
        } else {
            INTN_POSITIVE
        }
    );
    assert_eq!(out[0], magnitude as u32);
    assert_eq!(out[1], (magnitude >> 32) as u32);
    assert_eq!(&out[2..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    let normalized = normalized_u64_digits(magnitude);
    let len = normalized.len();
    assert_eq!(
        unsafe { ffi::avm_shim_intn_to_int64(out.as_ptr(), len, sign) },
        value,
        "value={value}"
    );
    assert!(unsafe { ffi::avm_shim_intn_fits_int64(out.as_ptr(), len, sign) });

    let unsigned_value = value as u64;
    let mut out = [0xDEAD_BEEFu32; 4];
    unsafe { ffi::avm_shim_intn_from_uint64(unsigned_value, out.as_mut_ptr()) };
    assert_eq!(out[0], unsigned_value as u32);
    assert_eq!(out[1], (unsigned_value >> 32) as u32);
    assert_eq!(&out[2..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_eq!(
        unsafe { ffi::avm_shim_intn_to_uint64(out.as_ptr()) },
        unsigned_value
    );
    let normalized = normalized_u64_digits(unsigned_value);
    let len = normalized.len();
    assert_eq!(
        unsafe { ffi::avm_shim_intn_is_uint64(out.as_ptr(), 2) },
        true,
        "value={unsigned_value}"
    );
    assert_eq!(
        unsafe { ffi::avm_shim_intn_is_uint64(out.as_ptr(), 3) },
        false
    );
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(normalized.as_ptr(), len) });
    assert_eq!(
        unsafe { ffi::avm_shim_intn_fits_int64(normalized.as_ptr(), len, INTN_POSITIVE) },
        unsigned_value <= i64::MAX as u64
    );
    assert_eq!(
        unsafe { ffi::avm_shim_intn_fits_int64(normalized.as_ptr(), len, INTN_NEGATIVE) },
        unsigned_value <= (i64::MAX as u64) + 1
    );

    assert_eq!(
        unsafe { ffi::avm_shim_intn_negate_sign(INTN_POSITIVE) },
        INTN_NEGATIVE
    );
    assert_eq!(
        unsafe { ffi::avm_shim_intn_negate_sign(INTN_NEGATIVE) },
        INTN_POSITIVE
    );

    let src = [0x1111_2222u32, 0x3333_4444, 0x5555_6666];
    let mut copied = [0xDEAD_BEEFu32; 6];
    unsafe { ffi::avm_shim_intn_copy(src.as_ptr(), 2, copied.as_mut_ptr(), 5) };
    assert_eq!(&copied[..2], &src[..2]);
    assert!(copied[2..5].iter().all(|&d| d == 0));
    assert_eq!(copied[5], 0xDEAD_BEEF);
}

#[test]
fn intn_required_digits_for_bytes() {
    for size in [0usize, 1, 2, 3, 4, 5, 7, 8, 9, 31, 32, 33, 255, 256, 257] {
        let expected = size.div_ceil(4);
        let actual = unsafe { ffi::avm_shim_intn_required_digits_for_unsigned_integer(size) };
        assert_eq!(actual, expected, "size={size}");
    }
}

#[test]
fn intn_int64_helpers_match_reference() {
    let values = [
        0i64,
        1,
        -1,
        i64::MAX,
        i64::MIN,
        0x1_0000_0000,
        -0x1_0000_0000,
        123_456_789,
        -987_654_321,
    ];
    for &a in &values {
        for &b in &values {
            let mut out = [0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
            let mut sign = 123;
            let len = unsafe { ffi::avm_shim_intn_add_int64(a, b, out.as_mut_ptr(), &mut sign) };
            assert!(len <= 3);
            assert_big_result(
                &out[..len],
                sign,
                &Big::from_i128(a as i128 + b as i128),
                "intn_add_int64",
            );

            let mut out = [0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
            let mut sign = 123;
            let len = unsafe { ffi::avm_shim_intn_sub_int64(a, b, out.as_mut_ptr(), &mut sign) };
            assert!(len <= 3);
            assert_big_result(
                &out[..len],
                sign,
                &Big::from_i128(a as i128 - b as i128),
                "intn_sub_int64",
            );

            let mut out = [0xDEAD_BEEFu32; 4];
            let mut sign = 123;
            unsafe { ffi::avm_shim_intn_mul_int64(a, b, out.as_mut_ptr(), &mut sign) };
            assert_big_result(
                &out,
                sign,
                &Big::from_i128(a as i128 * b as i128),
                "intn_mul_int64",
            );
        }
    }
}

#[test]
fn intn_to_string_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_intn_to_string_oom_sweep() }, 0);
}

#[test]
fn intn_zero_string_and_non_normalized_is_uint64() {
    let zero = [0u32];
    for base in 2..=36 {
        for (limbs_len, sign) in [(1, INTN_POSITIVE), (1, INTN_NEGATIVE), (0, INTN_POSITIVE), (0, INTN_NEGATIVE)] {
            let mut buf = [0xA5u8; 8];
            let len = unsafe {
                ffi::avm_shim_intn_to_string(
                    zero.as_ptr(),
                    limbs_len,
                    sign,
                    base,
                    buf.as_mut_ptr(),
                    buf.len(),
                )
            };
            assert_eq!(len, 1, "base={base} limbs_len={limbs_len} sign={sign}");
            assert_eq!(buf[0], b'0', "base={base} limbs_len={limbs_len} sign={sign}");
            assert_eq!(buf[1], 0, "base={base} limbs_len={limbs_len} sign={sign}");
        }
    }
    let non_norm = [1u32, 0, 0, 0];
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(non_norm.as_ptr(), 4) });
    let non_norm_2 = [0x1111_2222u32, 0x3333_4444, 0];
    assert!(unsafe { ffi::avm_shim_intn_is_uint64(non_norm_2.as_ptr(), 3) });
    let too_wide = [0u32, 0, 1, 0];
    assert!(!unsafe { ffi::avm_shim_intn_is_uint64(too_wide.as_ptr(), 4) });
}

fn reference_intn_parse(bytes: &[u8], base: u32) -> Option<Big> {
    if bytes.is_empty() {
        return None;
    }
    let mut i = 0usize;
    let mut neg = false;
    if bytes[0] == b'-' {
        neg = true;
        i = 1;
    } else if bytes[0] == b'+' {
        i = 1;
    }
    if i >= bytes.len() {
        return None;
    }
    let mut mag: Vec<u32> = Vec::new();
    for &b in &bytes[i..] {
        let d = if b.is_ascii_digit() {
            (b - b'0') as u32
        } else {
            let up = b & 0xDF;
            if up.is_ascii_uppercase() {
                10 + (up - b'A') as u32
            } else {
                36
            }
        };
        if d >= base {
            return None;
        }
        let mut carry = d as u64;
        for limb in &mut mag {
            let v = (*limb as u64) * (base as u64) + carry;
            *limb = v as u32;
            carry = v >> 32;
        }
        if carry != 0 {
            mag.push(carry as u32);
        }
        if mag.len() > INTN_MAX_IN_LEN {
            return None;
        }
    }
    let mag = normalize(mag);
    if mag.is_empty() {
        neg = false;
    }
    Some(Big { neg, mag })
}

#[ephyra::test(gen = atomvm_ephyra::intn_parse_string_cases())]
fn intn_parse_arbitrary_strings_match_reference(case: atomvm_ephyra::IntnParseStringCase) {
    let mut out = vec![0xDEAD_BEEFu32; INTN_MAX_RES_LEN];
    let mut sign = 123;
    let len = unsafe {
        ffi::avm_shim_intn_parse(
            case.bytes.as_ptr(),
            case.bytes.len(),
            case.base as i32,
            out.as_mut_ptr(),
            &mut sign,
        )
    };
    match reference_intn_parse(&case.bytes, case.base) {
        None => assert!(len < 0, "expected error for {:?} base={}, got len={len}", String::from_utf8_lossy(&case.bytes), case.base),
        Some(expected) => {
            assert!(len >= 0, "expected {expected:?} for {:?} base={}, got {len}", String::from_utf8_lossy(&case.bytes), case.base);
            assert_big_result(&out[..len as usize], sign, &expected, "intn_parse_arbitrary");
        }
    }
}

#[ephyra::test(gen = atomvm_ephyra::intn_int64_pair_cases())]
fn intn_int64_pair_helpers_match_reference(case: atomvm_ephyra::IntnInt64PairCase) {
    let (a, b) = (case.a, case.b);
    let mut out = [0xDEAD_BEEFu32; INTN_MAX_RES_LEN + 2];
    let mut sign = 123;
    let len = unsafe { ffi::avm_shim_intn_add_int64(a, b, out.as_mut_ptr(), &mut sign) };
    assert!(len <= 3);
    assert_eq!(&out[3..], &[0xDEAD_BEEF; INTN_MAX_RES_LEN - 1]);
    assert_big_result(&out[..len], sign, &Big::from_i128(a as i128 + b as i128), "intn_add_int64");

    let mut out = [0xDEAD_BEEFu32; INTN_MAX_RES_LEN + 2];
    let mut sign = 123;
    let len = unsafe { ffi::avm_shim_intn_sub_int64(a, b, out.as_mut_ptr(), &mut sign) };
    assert!(len <= 3);
    assert_eq!(&out[3..], &[0xDEAD_BEEF; INTN_MAX_RES_LEN - 1]);
    assert_big_result(&out[..len], sign, &Big::from_i128(a as i128 - b as i128), "intn_sub_int64");

    let mut out = [0xDEAD_BEEFu32; 6];
    let mut sign = 123;
    unsafe { ffi::avm_shim_intn_mul_int64(a, b, out.as_mut_ptr(), &mut sign) };
    assert_eq!(&out[4..], &[0xDEAD_BEEF, 0xDEAD_BEEF]);
    assert_big_result(&out[..4], sign, &Big::from_i128(a as i128 * b as i128), "intn_mul_int64");
}
