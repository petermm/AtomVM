//! Reference model of signed integers of any size, for the tests of `intn.c`
//! and `bif.c`: a sign and `u32` limbs, least significant first and without
//! leading zeros.

use crate::INTN_NEGATIVE;

pub fn normalize(mut digits: Vec<u32>) -> Vec<u32> {
    while digits.last() == Some(&0) {
        digits.pop();
    }
    digits
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Big {
    pub neg: bool,
    pub mag: Vec<u32>,
}

impl Big {
    pub fn zero() -> Self {
        Self {
            neg: false,
            mag: Vec::new(),
        }
    }

    /// `2^exp + offset`.
    pub fn power_of_two(exp: usize, offset: i64) -> Self {
        let mut value = Self::from_i128(1);
        value.shl_bits(exp);
        value.add(&Self::from_i128(offset as i128))
    }

    pub fn negate(&self) -> Self {
        Self {
            neg: !self.neg && !self.is_zero(),
            mag: self.mag.clone(),
        }
    }

    pub fn abs(&self) -> Self {
        Self {
            neg: false,
            mag: self.mag.clone(),
        }
    }

    pub fn to_i64(&self) -> Option<i64> {
        if self.mag.len() > 2 {
            return None;
        }
        let limb = |i: usize| self.mag.get(i).copied().unwrap_or(0) as i128;
        let mag = limb(0) | (limb(1) << 32);
        i64::try_from(if self.neg { -mag } else { mag }).ok()
    }

    /// The nearest double, ties to even, as in OTP 29. Older versions round
    /// after each digit.
    pub fn to_f64(&self) -> f64 {
        // Parsing decimal digits rounds only once
        self.to_string_in_base(10).parse().unwrap()
    }

    /// Compares with the exact value of a finite double.
    pub fn cmp_f64(&self, value: f64) -> std::cmp::Ordering {
        self.cmp_signed(&Self::from_f64_trunc(value))
            .cmp(&0)
            .then_with(|| 0.0.partial_cmp(&value.fract()).unwrap())
    }

    pub fn from_parts(digits: &[u32], sign: i32) -> Self {
        let mag = normalize(digits.to_vec());
        let neg = sign == INTN_NEGATIVE && !mag.is_empty();
        Self { neg, mag }
    }

    pub fn is_zero(&self) -> bool {
        self.mag.is_empty()
    }

    pub fn cmp_mag(&self, other: &Self) -> i32 {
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

    pub fn cmp_signed(&self, other: &Self) -> i32 {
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

    pub fn add_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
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
    pub fn sub_mag(a: &[u32], b: &[u32]) -> Vec<u32> {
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

    pub fn add(&self, other: &Self) -> Self {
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

    pub fn sub(&self, other: &Self) -> Self {
        let negated = Self {
            neg: !other.neg && !other.mag.is_empty(),
            mag: other.mag.clone(),
        };
        self.add(&negated)
    }

    pub fn mul(&self, other: &Self) -> Self {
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

    pub fn shl1(&mut self, bit: u32) {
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
    pub fn div_rem_mag(&self, divisor: &Big) -> (Vec<u32>, Vec<u32>) {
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

    pub fn to_twos_words(&self, words: usize) -> Vec<u32> {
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

    pub fn from_twos_words(words: &[u32]) -> Self {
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

    pub fn bitwise(&self, other: &Self, op: char) -> Self {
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

    pub fn bnot(&self) -> Self {
        let words = self.mag.len() + 1;
        let mut a = self.to_twos_words(words);
        for limb in &mut a {
            *limb = !*limb;
        }
        Self::from_twos_words(&a)
    }

    pub fn from_i128(value: i128) -> Self {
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

    pub fn shl_bits(&mut self, shift: usize) {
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

    pub fn from_f64_trunc(value: f64) -> Self {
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

    pub fn to_string_in_base(&self, base: u32) -> String {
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

pub fn shift_left_mag(mag: &[u32], shift: usize) -> Vec<u32> {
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

pub fn shift_right_mag(mag: &[u32], shift: usize) -> Vec<u32> {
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

pub fn has_dropped_bits(mag: &[u32], shift: usize) -> bool {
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

pub fn arithmetic_shift_right(value: &Big, shift: usize) -> Big {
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
