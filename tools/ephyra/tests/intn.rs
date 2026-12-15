//! Properties for `src/libAtomVM/intn.c` against a small reference model.
//!
//! The reference model uses arbitrary-length `u32` limbs; all generated inputs
//! stay within AtomVM's documented 8-limb / 256-bit limit.

use atomvm_ephyra::{
    compare_magnitudes, ffi, intn_binary_cases, intn_byte_input_cases, intn_byte_output_cases,
    intn_division_cases, intn_double_cases, intn_string_cases, intn_unary_cases, intn_value_cases,
    IntnBinaryCase, IntnByteInputCase, IntnByteOutputCase, IntnDivisionCase, IntnDoubleCase,
    IntnStringCase, IntnUnaryCase, IntnValueCase, INTN_MAX_IN_LEN, INTN_MAX_RES_LEN, INTN_NEGATIVE,
    INTN_POSITIVE,
};

fn normalize(mut digits: Vec<u32>) -> Vec<u32> {
    while digits.last() == Some(&0) {
        digits.pop();
    }
    digits
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Big {
    neg: bool,
    mag: Vec<u32>,
}

impl Big {
    fn zero() -> Self {
        Self {
            neg: false,
            mag: Vec::new(),
        }
    }

    fn from_parts(digits: &[u32], sign: i32) -> Self {
        let mag = normalize(digits.to_vec());
        let neg = sign == INTN_NEGATIVE && !mag.is_empty();
        Self { neg, mag }
    }

    fn is_zero(&self) -> bool {
        self.mag.is_empty()
    }

    fn cmp_mag(&self, other: &Self) -> i32 {
        let a_len = self.mag.len();
        let b_len = other.mag.len();
        if a_len != b_len {
            return if a_len > b_len { 1 } else { -1 };
        }
        for i in (0..a_len).rev() {
            if self.mag[i] != other.mag[i] {
                return if self.mag[i] > other.mag[i] { 1 } else { -1 };
            }
        }
        0
    }

    fn cmp_signed(&self, other: &Self) -> i32 {
        if self.neg != other.neg {
            return if self.neg { -1 } else { 1 };
        }
        let cmp = self.cmp_mag(other);
        if self.neg {
            -cmp
        } else {
            cmp
        }
    }

    fn add_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
        let len = a.len().max(b.len());
        let mut out = Vec::with_capacity(len + 1);
        let mut carry = 0u64;
        for i in 0..len {
            let av = a.get(i).copied().unwrap_or(0) as u64;
            let bv = b.get(i).copied().unwrap_or(0) as u64;
            let sum = av + bv + carry;
            out.push(sum as u32);
            carry = sum >> 32;
        }
        if carry != 0 {
            out.push(carry as u32);
        }
        normalize(out)
    }

    /// Requires |a| >= |b|.
    fn sub_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
        let mut out = Vec::with_capacity(a.len());
        let mut borrow = 0i64;
        for i in 0..a.len() {
            let av = a[i] as i64;
            let bv = b.get(i).copied().unwrap_or(0) as i64;
            let mut diff = av - bv - borrow;
            if diff < 0 {
                diff += 1i64 << 32;
                borrow = 1;
            } else {
                borrow = 0;
            }
            out.push(diff as u32);
        }
        assert_eq!(borrow, 0);
        normalize(out)
    }

    fn add(&self, other: &Self) -> Self {
        if self.neg == other.neg {
            let mag = Self::add_mag(&self.mag, &other.mag);
            Self {
                neg: self.neg && !mag.is_empty(),
                mag,
            }
        } else {
            let cmp = self.cmp_mag(other);
            if cmp == 0 {
                return Self::zero();
            }
            if cmp > 0 {
                let mag = Self::sub_mag(&self.mag, &other.mag);
                Self {
                    neg: self.neg && !mag.is_empty(),
                    mag,
                }
            } else {
                let mag = Self::sub_mag(&other.mag, &self.mag);
                Self {
                    neg: other.neg && !mag.is_empty(),
                    mag,
                }
            }
        }
    }

    fn sub(&self, other: &Self) -> Self {
        let negated = Self {
            neg: !other.neg && !other.mag.is_empty(),
            mag: other.mag.clone(),
        };
        self.add(&negated)
    }

    fn mul(&self, other: &Self) -> Self {
        if self.is_zero() || other.is_zero() {
            return Self::zero();
        }
        let mut out = vec![0u32; self.mag.len() + other.mag.len()];
        for i in 0..self.mag.len() {
            let mut carry = 0u128;
            for j in 0..other.mag.len() {
                let idx = i + j;
                let t = out[idx] as u128 + self.mag[i] as u128 * other.mag[j] as u128 + carry;
                out[idx] = t as u32;
                carry = t >> 32;
            }
            let mut idx = i + other.mag.len();
            while carry != 0 {
                let t = out[idx] as u128 + carry;
                out[idx] = t as u32;
                carry = t >> 32;
                idx += 1;
                if idx >= out.len() && carry != 0 {
                    out.push(0);
                }
            }
        }
        Self {
            neg: (self.neg ^ other.neg) && !normalize(out.clone()).is_empty(),
            mag: normalize(out),
        }
    }

    fn shl1(&mut self, bit: u32) {
        let mut carry = bit;
        for limb in &mut self.mag {
            let next = *limb >> 31;
            *limb = (*limb << 1) | carry;
            carry = next;
        }
        if carry != 0 {
            self.mag.push(carry);
        }
    }

    /// Unsigned division of magnitudes; divisor must be non-zero.
    fn div_rem_mag(&self, divisor: &Big) -> (Vec<u32>, Vec<u32>) {
        assert!(!divisor.is_zero());
        if self.cmp_mag(divisor) < 0 {
            return (Vec::new(), self.mag.clone());
        }
        let bit_len =
            self.mag.len() * 32 - self.mag.last().copied().unwrap_or(0).leading_zeros() as usize;
        let mut rem = Big::zero();
        let mut quotient = vec![0u32; self.mag.len()];
        for bit_index in (0..bit_len).rev() {
            let bit = (self.mag[bit_index / 32] >> (bit_index % 32)) & 1;
            rem.shl1(bit);
            if rem.cmp_mag(divisor) >= 0 {
                rem.mag = Self::sub_mag(&rem.mag, &divisor.mag);
                quotient[bit_index / 32] |= 1u32 << (bit_index % 32);
            }
        }
        (normalize(quotient), rem.mag)
    }

    fn to_twos_words(&self, words: usize) -> Vec<u32> {
        let mut out = vec![0u32; words];
        for (i, &limb) in self.mag.iter().enumerate().take(words) {
            out[i] = limb;
        }
        if self.neg {
            let mut carry = 1u64;
            for limb in &mut out {
                let t = (!*limb) as u64 + carry;
                *limb = t as u32;
                carry = t >> 32;
            }
        }
        out
    }

    fn from_twos_words(words: &[u32]) -> Self {
        let negative = words.last().is_some_and(|w| w & 0x8000_0000 != 0);
        let mut mag = words.to_vec();
        if negative {
            let mut carry = 1u64;
            for limb in &mut mag {
                let t = (!*limb) as u64 + carry;
                *limb = t as u32;
                carry = t >> 32;
            }
        }
        let mag = normalize(mag);
        Self {
            neg: negative && !mag.is_empty(),
            mag,
        }
    }

    fn bitwise(&self, other: &Self, op: char) -> Self {
        let words = self.mag.len().max(other.mag.len()) + 1;
        let a = self.to_twos_words(words);
        let b = other.to_twos_words(words);
        let mut result = vec![0u32; words];
        for i in 0..words {
            result[i] = match op {
                '|' => a[i] | b[i],
                '&' => a[i] & b[i],
                '^' => a[i] ^ b[i],
                _ => unreachable!(),
            };
        }
        Self::from_twos_words(&result)
    }

    fn bnot(&self) -> Self {
        let words = self.mag.len() + 1;
        let mut a = self.to_twos_words(words);
        for limb in &mut a {
            *limb = !*limb;
        }
        Self::from_twos_words(&a)
    }

    fn from_i128(value: i128) -> Self {
        let neg = value < 0;
        let mag = value.unsigned_abs();
        let mut digits = vec![
            mag as u32,
            (mag >> 32) as u32,
            (mag >> 64) as u32,
            (mag >> 96) as u32,
        ];
        while digits.len() > 1 && digits.last() == Some(&0) {
            digits.pop();
        }
        Self {
            neg: neg && mag != 0,
            mag: normalize(digits),
        }
    }

    fn shl_bits(&mut self, shift: usize) {
        if self.mag.is_empty() || shift == 0 {
            return;
        }
        let word_shift = shift / 32;
        let bit_shift = shift % 32;
        let mut out = vec![0u32; word_shift + self.mag.len() + 1];
        for (i, &limb) in self.mag.iter().enumerate() {
            out[i + word_shift] |= limb << bit_shift;
            if bit_shift != 0 {
                out[i + word_shift + 1] |= limb >> (32 - bit_shift);
            }
        }
        self.mag = normalize(out);
    }

    fn from_f64_trunc(value: f64) -> Self {
        let bits = value.to_bits();
        let negative = bits >> 63 != 0;
        let exp_bits = ((bits >> 52) & 0x7FF) as i32;
        let fraction = bits & ((1u64 << 52) - 1);
        let mut mag = Vec::new();
        if exp_bits != 0 {
            let mantissa = fraction | (1u64 << 52);
            let exp = exp_bits - 1023 - 52;
            if exp >= 0 {
                let mut shifted = Big {
                    neg: false,
                    mag: normalize(vec![mantissa as u32, (mantissa >> 32) as u32]),
                };
                shifted.shl_bits(exp as usize);
                mag = shifted.mag;
            } else {
                let shift = (-exp) as u32;
                if shift < 64 {
                    let truncated = mantissa >> shift;
                    if truncated != 0 {
                        mag = normalize(vec![truncated as u32, (truncated >> 32) as u32]);
                    }
                }
            }
        }
        Self {
            neg: negative && !mag.is_empty(),
            mag,
        }
    }

    fn to_string_in_base(&self, base: u32) -> String {
        if self.is_zero() {
            return "0".to_string();
        }
        const DIGITS: &[u8] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        let mut work = self.mag.clone();
        let mut out = Vec::new();
        while !work.is_empty() {
            let mut rem = 0u64;
            for limb in work.iter_mut().rev() {
                let cur = (rem << 32) | *limb as u64;
                *limb = (cur / base as u64) as u32;
                rem = cur % base as u64;
            }
            out.push(DIGITS[rem as usize]);
            while work.last() == Some(&0) {
                work.pop();
            }
        }
        if self.neg {
            out.push(b'-');
        }
        out.reverse();
        String::from_utf8(out).unwrap()
    }
}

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
    let mut addu = vec![0xDEAD_BEEFu32; out_cap];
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
    let expected_u = Big {
        neg: false,
        mag: Big::add_mag(&normalize(case.a.clone()), &normalize(case.b.clone())),
    };
    assert_big_result(&addu[..addu_len], INTN_POSITIVE, &expected_u, "intn_addu");

    let mut add_out = vec![0xDEAD_BEEFu32; out_cap];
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
    assert_big_result(&add_out[..add_len], add_sign, &a.add(&b), "intn_add");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_subu_and_sub_match_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len().max(case.b.len()) + 1;
    if a.cmp_mag(&b) >= 0 {
        let mut subu = vec![0xDEAD_BEEFu32; out_cap];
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
        let expected_u = Big {
            neg: false,
            mag: Big::sub_mag(&normalize(case.a.clone()), &normalize(case.b.clone())),
        };
        assert_big_result(&subu[..subu_len], INTN_POSITIVE, &expected_u, "intn_subu");
    }

    let mut sub_out = vec![0xDEAD_BEEFu32; out_cap];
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
    assert_big_result(&sub_out[..sub_len], sub_sign, &a.sub(&b), "intn_sub");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_mul_matches_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len() + case.b.len();
    let mut mulu = vec![0xDEAD_BEEFu32; out_cap];
    unsafe {
        ffi::avm_shim_intn_mulu(
            case.a.as_ptr(),
            case.a.len(),
            case.b.as_ptr(),
            case.b.len(),
            mulu.as_mut_ptr(),
        )
    };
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
    assert_big_result(&mulu, INTN_POSITIVE, &expected_u, "intn_mulu");

    let mut mul = vec![0xDEAD_BEEFu32; out_cap];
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
    assert_big_result(&mul, mul_sign, &a.mul(&b), "intn_mul");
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

    let mut q = vec![0xDEAD_BEEFu32; q_cap];
    let mut r = vec![0xDEAD_BEEFu32; case.b.len()];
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
    let mut q_only = vec![0xDEAD_BEEFu32; q_cap];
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
    assert_big_result(
        &q_only[..q_only_len],
        INTN_POSITIVE,
        &expected_q_big,
        "intn_divu q only",
    );

    let mut qs = vec![0xDEAD_BEEFu32; q_cap];
    let mut rs = vec![0xDEAD_BEEFu32; case.b.len()];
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
    assert_eq!(qs_sign, division_sign(case.a_sign, case.b_sign));
    let expected_q_signed = Big {
        neg: (case.a_sign == INTN_NEGATIVE) != (case.b_sign == INTN_NEGATIVE)
            && !expected_q.is_empty(),
        mag: expected_q,
    };
    assert_big_result(&qs[..qs_len], qs_sign, &expected_q_signed, "intn_div q");
    assert_big_result(&rs[..rs_len], INTN_POSITIVE, &expected_r_big, "intn_div r");
}

#[ephyra::test(gen = intn_binary_cases())]
fn intn_bitwise_matches_reference(case: IntnBinaryCase) {
    let a = parse_big_input(&case.a, case.a_sign);
    let b = parse_big_input(&case.b, case.b_sign);
    let out_cap = case.a.len().max(case.b.len()) + 1;

    let mut out = vec![0xDEAD_BEEFu32; out_cap];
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
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bitwise(&b, '|')),
        "intn_bor",
    );

    let mut out = vec![0xDEAD_BEEFu32; out_cap];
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
    assert_big_result(
        &out[..len],
        sign,
        &truncate_bitwise_result(a.bitwise(&b, '&')),
        "intn_band",
    );

    let mut out = vec![0xDEAD_BEEFu32; out_cap];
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
    let mut out = vec![0xDEAD_BEEFu32; out_cap];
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
    let mut bsr = vec![0xDEAD_BEEFu32; out_cap2];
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
    let expected_bsr = arithmetic_shift_right(&a, case.shift);
    assert_big_result(&bsr[..bsr_len], case.sign, &expected_bsr, "intn_bsr");
}

fn shift_left_mag(mag: &[u32], shift: usize) -> Vec<u32> {
    let mut out = vec![0u32; mag.len() + shift / 32 + 1];
    let word_shift = shift / 32;
    let bit_shift = shift % 32;
    for (i, &limb) in mag.iter().enumerate() {
        out[i + word_shift] |= limb << bit_shift;
        if bit_shift != 0 {
            out[i + word_shift + 1] |= limb >> (32 - bit_shift);
        }
    }
    normalize(out)
}

fn shift_right_mag(mag: &[u32], shift: usize) -> Vec<u32> {
    let word_shift = shift / 32;
    let bit_shift = shift % 32;
    if word_shift >= mag.len() {
        return Vec::new();
    }
    let mut out = vec![0u32; mag.len() - word_shift];
    for i in word_shift..mag.len() {
        let mut limb = mag[i] >> bit_shift;
        if bit_shift != 0 && i + 1 < mag.len() {
            limb |= mag[i + 1] << (32 - bit_shift);
        }
        out[i - word_shift] = limb;
    }
    normalize(out)
}

fn has_dropped_bits(mag: &[u32], shift: usize) -> bool {
    let word_shift = shift / 32;
    let bit_shift = shift % 32;
    for &limb in mag.iter().take(word_shift.min(mag.len())) {
        if limb != 0 {
            return true;
        }
    }
    if word_shift < mag.len() && bit_shift != 0 {
        let mask = (1u32 << bit_shift) - 1;
        if mag[word_shift] & mask != 0 {
            return true;
        }
    }
    false
}

fn arithmetic_shift_right(value: &Big, shift: usize) -> Big {
    if value.neg {
        let q = shift_right_mag(&value.mag, shift);
        let magnitude = if has_dropped_bits(&value.mag, shift) {
            Big::add_mag(&q, &[1])
        } else {
            q
        };
        Big {
            neg: !magnitude.is_empty(),
            mag: magnitude,
        }
    } else {
        Big {
            neg: false,
            mag: shift_right_mag(&value.mag, shift),
        }
    }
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
    let mut magnitude = 0.0f64;
    for &limb in a.mag.iter().rev() {
        magnitude = magnitude * 4_294_967_296.0 + limb as f64;
    }
    let expected_double = if a.neg { -magnitude } else { magnitude };
    let tolerance = expected_double.abs() * f64::EPSILON * 4.0;
    assert!(
        (actual_double - expected_double).abs() <= tolerance || actual_double == expected_double,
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
    assert!(len >= 0, "bytes={:?} opts={}", case.bytes, case.opts);
    let len = len as usize;
    assert!(len <= INTN_MAX_RES_LEN);
    assert_big_result(
        &out[..len],
        out_sign,
        &expected,
        &format!(
            "intn_from_integer_bytes bytes={:?} opts={}",
            case.bytes, case.opts
        ),
    );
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
    assert_eq!(out[2], 0xDEAD_BEEF);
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
    assert_eq!(out[2], 0xDEAD_BEEF);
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
