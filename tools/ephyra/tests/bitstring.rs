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
