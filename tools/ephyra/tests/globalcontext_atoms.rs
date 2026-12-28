//! Properties for the globalcontext atom helpers in
//! `src/libAtomVM/globalcontext.c`: inserting atoms (copied or borrowed),
//! looking them up by bytes without inserting, and comparing an atom index
//! against atom-string bytes. Indices are stable per byte string, distinct
//! byte strings get distinct indices, and the equality helper agrees with
//! byte identity.

use atomvm_ephyra::{ffi, global_atom_cases, GlobalAtomCase};
use std::collections::HashMap;
use std::ffi::c_void;

struct Global(*mut c_void);

impl Global {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null(), "globalcontext_new failed");
        Self(ptr)
    }

    fn insert(&self, bytes: &[u8], copy: bool) -> Option<u32> {
        let mut index = u32::MAX;
        let ok = unsafe {
            ffi::avm_shim_global_insert_atom(self.0, bytes.as_ptr(), bytes.len(), copy, &mut index)
        };
        ok.then_some(index)
    }

    fn existing(&self, bytes: &[u8]) -> Option<u32> {
        let mut index = u32::MAX;
        let ok = unsafe {
            ffi::avm_shim_global_existing_atom(self.0, bytes.as_ptr(), bytes.len(), &mut index)
        };
        ok.then_some(index)
    }

    fn is_equal(&self, index: u32, bytes: &[u8]) -> bool {
        let result = unsafe {
            ffi::avm_shim_global_is_atom_equal(self.0, index, bytes.as_ptr(), bytes.len())
        };
        assert!(
            result >= 0,
            "is_atom_equal shim failed for len={}",
            bytes.len()
        );
        result == 1
    }
}

impl Drop for Global {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_global_destroy(self.0) };
    }
}

#[ephyra::test(gen = global_atom_cases())]
fn global_atoms_match_model(case: GlobalAtomCase) {
    let global = Global::new();
    // Default atoms are pre-registered by globalcontext_new.
    // (Lookup must not insert: a miss stays a miss for a second lookup.)
    assert_eq!(global.existing(b"definitely_not_present_xyz"), None);
    assert_eq!(global.existing(b"definitely_not_present_xyz"), None);

    let mut model: HashMap<Vec<u8>, u32> = HashMap::new();
    // Seed the model with atoms that already exist in a fresh global context
    // (the default atoms), probed before any insertion.
    let mut probed: Vec<&Vec<u8>> = Vec::new();
    for bytes in case
        .inserts
        .iter()
        .map(|i| &i.bytes)
        .chain(case.queries.iter())
    {
        if !probed.contains(&bytes) {
            probed.push(bytes);
            if let Some(index) = global.existing(bytes) {
                model.insert(bytes.clone(), index);
            }
        }
    }
    for insert in &case.inserts {
        let index = global
            .insert(&insert.bytes, insert.copy)
            .unwrap_or_else(|| panic!("insert failed for {:?}", insert.bytes));
        match model.get(&insert.bytes) {
            Some(&existing) => assert_eq!(index, existing, "case={case:?}"),
            None => {
                assert!(
                    !model.values().any(|&v| v == index),
                    "distinct atoms share an index: case={case:?}"
                );
                model.insert(insert.bytes.clone(), index);
            }
        }
        assert!(global.is_equal(index, &insert.bytes), "case={case:?}");
        assert_eq!(global.existing(&insert.bytes), Some(index), "case={case:?}");
    }

    for query in &case.queries {
        match (global.existing(query), model.get(query)) {
            (Some(index), Some(&expected)) => assert_eq!(index, expected, "query={query:?}"),
            (None, None) => {}
            (actual, expected) => {
                panic!("query={query:?} actual={actual:?} expected={expected:?} case={case:?}")
            }
        }
    }

    // Cross-checks: an index is not equal to any other distinct atom's bytes.
    let distinct: Vec<(&Vec<u8>, &u32)> = model.iter().collect();
    if let Some((bytes, &index)) = distinct.first() {
        for (other, _) in distinct.iter().skip(1) {
            assert!(!global.is_equal(index, other), "case={case:?}");
            assert!(global.is_equal(index, bytes));
        }
    }
}

#[test]
fn global_atom_defaults_and_limits() {
    let global = Global::new();

    // Default atoms exist without any insertion.
    let true_index = global.existing(b"true").expect("true is a default atom");
    assert!(global.is_equal(true_index, b"true"));
    assert!(!global.is_equal(true_index, b"false"));
    assert!(global.existing(b"undefined").is_some());

    // Empty atom round-trips through copy and borrowed insertion.
    let empty = global.insert(b"", true).expect("insert empty");
    assert_eq!(global.existing(b""), Some(empty));
    assert_eq!(global.insert(b"", false), Some(empty));

    // Maximum length is accepted, one past it is rejected and not found.
    let max: Vec<u8> = vec![b'a'; 4095];
    let max_index = global.insert(&max, true).expect("insert 4095-byte atom");
    assert_eq!(global.existing(&max), Some(max_index));
    let over: Vec<u8> = vec![b'a'; 4096];
    assert_eq!(global.insert(&over, true), None);
    assert_eq!(global.existing(&over), None);
}

#[test]
fn globalcontext_new_returns_null_when_first_allocation_fails() {
    unsafe { ffi::avm_shim_set_malloc_fail_at(1) };
    let ptr = unsafe { ffi::avm_shim_global_new() };
    unsafe { ffi::avm_shim_clear_malloc_fail() };
    assert!(ptr.is_null());
}

#[test]
fn globalcontext_new_cleanup_paths_on_allocation_failure() {
    // Sweep every allocation until global context creation succeeds. Some
    // low-level hash table rehash failures are intentionally ignored, so a
    // non-null context is expected at those indices and must also be
    // destroyed cleanly.
    let mut saw_failure = false;
    let mut saw_success = false;
    for fail_at in 1..=160 {
        unsafe { ffi::avm_shim_set_malloc_fail_at(fail_at) };
        let ptr = unsafe { ffi::avm_shim_global_new() };
        unsafe { ffi::avm_shim_clear_malloc_fail() };
        if ptr.is_null() {
            saw_failure = true;
        } else {
            saw_success = true;
            unsafe { ffi::avm_shim_global_destroy(ptr) };
        }
    }
    assert!(saw_failure, "expected allocation failures to return null");
    assert!(saw_success, "expected some allocations to succeed");
}

#[test]
fn globalcontext_new_fail_at_worker() {
    if let Ok(value) = std::env::var("EPH_FAT") {
        let fail_at: i32 = value.parse().unwrap();
        unsafe { ffi::avm_shim_set_malloc_fail_at(fail_at) };
        let ptr = unsafe { ffi::avm_shim_global_new() };
        unsafe { ffi::avm_shim_clear_malloc_fail() };
        if ptr.is_null() {
            println!("RESULT=NULL");
        } else {
            println!("RESULT=OK");
            unsafe { ffi::avm_shim_global_destroy(ptr) };
        }
    }
}
