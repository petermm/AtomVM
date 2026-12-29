//! Properties for the `refc_binary` refcount word in
//! `src/libAtomVM/refc_binary.h`/`.c`.
//!
//! A generated sequence of add/sub/or/CAS/increment/decrement operations is
//! replayed against a plain (non-resource) refc binary and a wrapping word
//! model. Decrementing to zero frees the binary (reported by the shim), so
//! generation stops there. A deterministic test also covers the packed
//! resource layout, where `refc_binary_get_refcount` masks the count bits
//! out from under the monitor/dying flags.

use atomvm_ephyra::{ffi, refc_cases, RefcCase, RefcOp};
use std::ffi::c_void;

struct Refc(*mut c_void);

impl Refc {
    fn new(size: usize, resource: bool) -> Self {
        let ptr = unsafe { ffi::avm_shim_refc_new(size, resource) };
        assert!(!ptr.is_null(), "refc create failed");
        Self(ptr)
    }

    fn get(&self) -> u64 {
        unsafe { ffi::avm_shim_refc_get_refcount(self.0) }
    }

    fn raw(&self) -> u64 {
        unsafe { ffi::avm_shim_refc_raw_word(self.0) }
    }

    fn is_freed(&self) -> bool {
        unsafe { ffi::avm_shim_refc_is_freed(self.0) }
    }

    fn data_roundtrip(&self) -> bool {
        unsafe { ffi::avm_shim_refc_data_roundtrip(self.0) }
    }
}

impl Drop for Refc {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_refc_destroy(self.0) };
    }
}

#[ephyra::test(gen = refc_cases())]
fn refc_word_matches_model(case: RefcCase) {
    let refc = Refc::new(case.size, false);
    assert!(refc.data_roundtrip(), "data roundtrip case={case:?}");
    assert_eq!(refc.raw(), 0, "fresh refc word case={case:?}");
    assert!(!refc.is_freed());

    let mut word: u64 = 0;
    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            RefcOp::Add(delta) => {
                unsafe { ffi::avm_shim_refc_add_refcount(refc.0, delta) };
                word = word.wrapping_add(delta);
            }
            RefcOp::Sub(delta) => {
                let returned = unsafe { ffi::avm_shim_refc_sub_refcount(refc.0, delta) };
                word = word.wrapping_sub(delta);
                assert_eq!(returned, word, "step={step} case={case:?}");
            }
            RefcOp::Or(mask) => {
                unsafe { ffi::avm_shim_refc_or_refcount(refc.0, mask) };
                word |= mask;
            }
            RefcOp::Cas { expected, desired } => {
                let mut exp = expected;
                let ok = unsafe { ffi::avm_shim_refc_cas_refcount(refc.0, &mut exp, desired) };
                if word == expected {
                    assert!(ok, "step={step} case={case:?}");
                    assert_eq!(exp, expected, "step={step} case={case:?}");
                    word = desired;
                } else {
                    assert!(!ok, "step={step} case={case:?}");
                    assert_eq!(exp, word, "step={step} case={case:?}");
                }
            }
            RefcOp::Increment => {
                unsafe { ffi::avm_shim_refc_increment(refc.0) };
                word = word.wrapping_add(1);
            }
            RefcOp::Decrement => {
                let freed = unsafe { ffi::avm_shim_refc_decrement(refc.0) };
                word -= 1;
                assert_eq!(freed, word == 0, "step={step} case={case:?}");
                assert_eq!(refc.is_freed(), freed, "step={step} case={case:?}");
                if freed {
                    break;
                }
            }
            RefcOp::GetCount => {}
        }
        if !refc.is_freed() {
            assert_eq!(refc.raw(), word, "step={step} case={case:?}");
            assert_eq!(refc.get(), word, "plain get step={step} case={case:?}");
        }
    }
}

#[test]
fn refc_data_and_cas_semantics() {
    for size in [0usize, 1, 17, 64] {
        let refc = Refc::new(size, false);
        assert!(refc.data_roundtrip(), "size={size}");
        assert_eq!(refc.get(), 0);
    }

    let refc = Refc::new(8, false);
    unsafe { ffi::avm_shim_refc_increment(refc.0) };
    unsafe { ffi::avm_shim_refc_increment(refc.0) };
    assert_eq!(refc.get(), 2);

    // CAS failure leaves the word alone and reports the current value.
    let mut expected = 99u64;
    let ok = unsafe { ffi::avm_shim_refc_cas_refcount(refc.0, &mut expected, 7) };
    assert!(!ok);
    assert_eq!(expected, 2);
    assert_eq!(refc.get(), 2);

    // CAS success installs the desired value.
    let mut expected = 2u64;
    let ok = unsafe { ffi::avm_shim_refc_cas_refcount(refc.0, &mut expected, 7) };
    assert!(ok);
    assert_eq!(refc.get(), 7);

    // Decrement to zero frees exactly once, at the transition.
    for expected in (1..=6u64).rev() {
        let freed = unsafe { ffi::avm_shim_refc_decrement(refc.0) };
        assert!(!freed, "still {expected} refs left after decrement");
        assert_eq!(refc.get(), expected);
    }
    let freed = unsafe { ffi::avm_shim_refc_decrement(refc.0) };
    assert!(freed);
    assert!(refc.is_freed());
}

#[test]
fn refc_resource_count_masking() {
    // Resource layout: [dying:1 | monitor:15 | count:48] on 64-bit.
    let count_bits = std::mem::size_of::<usize>() * 6;
    let monitor_inc = 1u64 << count_bits;
    let dying = 1u64 << (usize::BITS - 1) as u64;

    let refc = Refc::new(16, true);
    let desired = dying | (3 * monitor_inc) | 5;
    let mut expected = 0u64;
    let ok = unsafe { ffi::avm_shim_refc_cas_refcount(refc.0, &mut expected, desired) };
    assert!(ok);
    assert_eq!(refc.raw(), desired);
    assert_eq!(refc.get(), 5, "get_refcount masks out monitor/dying bits");

    unsafe { ffi::avm_shim_refc_add_refcount(refc.0, 2) };
    assert_eq!(refc.get(), 7);
    assert_eq!(refc.raw(), desired + 2);
}

#[test]
fn refc_global_info_covers_empty_and_populated_lists() {
    let mut total_size = 0usize;
    let ok = unsafe { ffi::avm_shim_refc_info_run(&mut total_size) };
    assert!(ok);
    assert_eq!(total_size, 0 + 1 + 4 + 17 + 33 + 64 + 100 + 7 + 40 + 20);
}

#[ephyra::test(gen = atomvm_ephyra::refc_resource_cases())]
fn refc_resource_packed_decrement_matches_model(case: atomvm_ephyra::RefcResourceCase) {
    let encoded = atomvm_ephyra::encode_refc_resource_ops(&case);
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    assert!(unsafe {
        ffi::avm_shim_refc_resource_run(
            encoded.as_ptr(),
            encoded.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    });
    out.truncate(out_len);
    let count_bits = std::mem::size_of::<usize>() * 6;
    let monitor_inc = 1u64 << count_bits;
    let dying_bit = 1u64 << (usize::BITS - 1) as u64;
    let mut count: u64 = 1;
    let mut monitors: u64 = 0;
    let mut dying = false;
    let mut freed = false;
    let mut pos = 0usize;
    for (step, op) in case.ops.iter().enumerate() {
        if freed {
            break;
        }
        match op {
            atomvm_ephyra::RefcResourceOp::IncCount => count += 1,
            atomvm_ephyra::RefcResourceOp::DecCount => {
                count -= 1;
                let actual_freed = out[pos] != 0;
                pos += 1;
                if count == 0 {
                    dying = true;
                    let expected_freed = monitors == 0;
                    assert_eq!(actual_freed, expected_freed, "step={step} case={case:?}");
                    freed = expected_freed;
                } else {
                    assert!(!actual_freed, "step={step} case={case:?}");
                }
            }
            atomvm_ephyra::RefcResourceOp::AddMonitor => monitors += 1,
            atomvm_ephyra::RefcResourceOp::FireMonitor => {
                monitors -= 1;
                let actual_freed = out[pos] != 0;
                pos += 1;
                let expected_freed = dying && monitors == 0;
                assert_eq!(actual_freed, expected_freed, "step={step} case={case:?}");
                freed = expected_freed;
            }
            atomvm_ephyra::RefcResourceOp::GetCount => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                assert_eq!(actual, count, "step={step} case={case:?}");
            }
            atomvm_ephyra::RefcResourceOp::RawWord => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                let exp_word = (if dying { dying_bit } else { 0 })
                    | (monitors * monitor_inc)
                    | count;
                assert_eq!(actual, exp_word, "step={step} case={case:?}");
            }
        }
    }
    let dtor_calls = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
    pos += 8;
    assert_eq!(pos, out.len());
    assert_eq!(dtor_calls, 1, "dtor must run exactly once");
}
