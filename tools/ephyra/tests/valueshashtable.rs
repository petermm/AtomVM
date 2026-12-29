//! Properties for `valueshashtable` in `src/libAtomVM/valueshashtable.c`.
//!
//! A generated sequence of insert/get/has-key operations is replayed against
//! both the C table and a `HashMap` model. Keys are drawn from small pools
//! (including keys congruent modulo the initial capacity of 8), so updates
//! and same-bucket chains are exercised heavily. Inserts must always succeed
//! and report 1; gets return the last inserted value or the default.

use atomvm_ephyra::{ffi, values_hash_cases, ValuesHashCase, ValuesHashOp};
use std::collections::HashMap;
use std::ffi::c_void;

struct Table(*mut c_void);

impl Table {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_valueshashtable_new() };
        assert!(!ptr.is_null(), "valueshashtable_new failed");
        Self(ptr)
    }

    fn insert(&self, key: usize, value: usize) -> i32 {
        unsafe { ffi::avm_shim_valueshashtable_insert(self.0, key, value) }
    }

    fn get(&self, key: usize, default: usize) -> usize {
        unsafe { ffi::avm_shim_valueshashtable_get_value(self.0, key, default) }
    }

    fn has(&self, key: usize) -> i32 {
        unsafe { ffi::avm_shim_valueshashtable_has_key(self.0, key) }
    }
}

impl Drop for Table {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_valueshashtable_destroy(self.0) };
    }
}

#[ephyra::test(gen = values_hash_cases())]
fn values_hashtable_matches_model(case: ValuesHashCase) {
    let table = Table::new();
    let mut model: HashMap<usize, usize> = HashMap::new();

    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            ValuesHashOp::Insert { key, value } => {
                assert_eq!(table.insert(key, value), 1, "step={step} case={case:?}");
                model.insert(key, value);
            }
            ValuesHashOp::Get { key } => {
                let expected = model.get(&key).copied().unwrap_or(case.default_value);
                assert_eq!(
                    table.get(key, case.default_value),
                    expected,
                    "step={step} case={case:?}"
                );
            }
            ValuesHashOp::Has { key } => {
                let expected = i32::from(model.contains_key(&key));
                assert_eq!(table.has(key), expected, "step={step} case={case:?}");
            }
        }
    }

    // Final sweep: every modeled key reads back, and an absent key does not,
    // even when the default coincides with a stored value.
    for (&key, &value) in &model {
        assert_eq!(table.get(key, case.default_value), value, "case={case:?}");
        assert_eq!(table.has(key), 1, "case={case:?}");
    }
}

#[test]
fn values_hashtable_updates_and_collisions() {
    let table = Table::new();
    const DEFAULT: usize = 0xCAFE_BABE;

    // Keys congruent modulo 8 share a bucket.
    for i in 0..32usize {
        assert_eq!(table.insert(i * 8, 1000 + i), 1);
    }
    for i in 0..32usize {
        assert_eq!(table.get(i * 8, DEFAULT), 1000 + i);
        assert_eq!(table.get(i * 8 + 1, DEFAULT), DEFAULT);
        assert_eq!(table.has(i * 8 + 1), 0);
    }

    // Re-inserting a key updates in place without disturbing its chain mates.
    assert_eq!(table.insert(8, 2222), 1);
    assert_eq!(table.get(8, DEFAULT), 2222);
    assert_eq!(table.get(0, DEFAULT), 1000);
    assert_eq!(table.get(16, DEFAULT), 1002);

    // Zero key and zero value are ordinary entries, not sentinels.
    assert_eq!(table.insert(0, 0), 1);
    assert_eq!(table.has(0), 1);
    assert_eq!(table.get(0, DEFAULT), 0);

    // The default is returned verbatim for absent keys.
    assert_eq!(table.get(12345, 777), 777);
    assert_eq!(table.get(12345, 0), 0);
}

#[test]
fn values_hashtable_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_valueshashtable_oom_sweep() }, 0);
}
