//! Properties for the globalcontext atom helpers in
//! `src/libAtomVM/globalcontext.c`: inserting atoms (copied or borrowed),
//! looking them up by bytes without inserting, and comparing an atom index
//! against atom-string bytes. Indices are stable per byte string, distinct
//! byte strings get distinct indices, and the equality helper agrees with
//! byte identity.

use atomvm_ephyra::{ffi, global_atom_cases, GlobalAtomCase};
use std::collections::HashMap;
use std::ffi::c_void;

struct Global {
    ptr: *mut c_void,
    // Keep borrowed AtomString buffers alive for globalcontext_make_atom (copy = false).
    borrowed: std::cell::RefCell<Vec<Box<[u8]>>>,
}

impl Global {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null(), "globalcontext_new failed");
        Self {
            ptr,
            borrowed: std::cell::RefCell::new(Vec::new()),
        }
    }

    fn insert(&self, bytes: &[u8], copy: bool) -> Option<u32> {
        let mut index = u32::MAX;
        let ok = unsafe {
            ffi::avm_shim_global_insert_atom(self.ptr, bytes.as_ptr(), bytes.len(), copy, &mut index)
        };
        ok.then_some(index)
    }

    fn existing(&self, bytes: &[u8]) -> Option<u32> {
        let mut index = u32::MAX;
        let ok = unsafe {
            ffi::avm_shim_global_existing_atom(self.ptr, bytes.as_ptr(), bytes.len(), &mut index)
        };
        ok.then_some(index)
    }

    fn existing_atom_string(&self, bytes: &[u8]) -> Option<u32> {
        let mut s = Vec::with_capacity(bytes.len() + 1);
        s.push(bytes.len() as u8);
        s.extend_from_slice(bytes);
        let mut index = u32::MAX;
        let ok = unsafe {
            ffi::avm_shim_global_existing_term_from_atom_string(self.ptr, s.as_ptr(), &mut index)
        };
        ok.then_some(index)
    }

    fn make_atom_string(&self, bytes: &[u8]) -> Option<u32> {
        let mut s = Vec::with_capacity(bytes.len() + 1);
        s.push(bytes.len() as u8);
        s.extend_from_slice(bytes);
        let boxed = s.into_boxed_slice();
        let ptr = boxed.as_ptr();
        self.borrowed.borrow_mut().push(boxed);
        let mut index = u32::MAX;
        let ok = unsafe { ffi::avm_shim_global_make_atom(self.ptr, ptr, &mut index) };
        ok.then_some(index)
    }

    fn is_term_equal_atom_string(&self, index: u32, bytes: &[u8], non_atom: bool) -> bool {
        let mut s = Vec::with_capacity(bytes.len() + 1);
        s.push(bytes.len() as u8);
        s.extend_from_slice(bytes);
        unsafe {
            ffi::avm_shim_global_is_term_equal_to_atom_string(self.ptr, index, s.as_ptr(), non_atom)
        }
    }

    fn is_equal(&self, index: u32, bytes: &[u8]) -> bool {
        let result = unsafe {
            ffi::avm_shim_global_is_atom_equal(self.ptr, index, bytes.as_ptr(), bytes.len())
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
        unsafe { ffi::avm_shim_global_destroy(self.ptr) };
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
        if insert.bytes.len() <= 255 {
            assert_eq!(global.existing_atom_string(&insert.bytes), Some(index));
            assert_eq!(global.make_atom_string(&insert.bytes), Some(index));
            assert!(global.is_term_equal_atom_string(index, &insert.bytes, false));
            assert!(!global.is_term_equal_atom_string(index, &insert.bytes, true));
        }
    }

    for query in &case.queries {
        match (global.existing(query), model.get(query)) {
            (Some(index), Some(&expected)) => {
                assert_eq!(index, expected, "query={query:?}");
                if query.len() <= 255 {
                    assert_eq!(global.existing_atom_string(query), Some(expected));
                }
            }
            (None, None) => {
                if query.len() <= 255 {
                    assert_eq!(global.existing_atom_string(query), None);
                }
            }
            (actual, expected) => {
                panic!("query={query:?} actual={actual:?} expected={expected:?} case={case:?}")
            }
        }
    }

    // Cross-checks: every index is equal only to its own atom's bytes.
    let distinct: Vec<(&Vec<u8>, &u32)> = model.iter().collect();
    for (i, (bytes, &index)) in distinct.iter().enumerate() {
        assert!(global.is_equal(index, bytes), "case={case:?}");
        for (j, (other, _)) in distinct.iter().enumerate() {
            if i != j {
                assert!(!global.is_equal(index, other), "case={case:?}");
            }
        }
    }
    let out_of_range = model.values().copied().max().unwrap_or(0).saturating_add(10_000);
    assert!(!global.is_equal(out_of_range, b"undefined"), "case={case:?}");
}

#[test]
fn global_atom_defaults_and_limits() {
    let global = Global::new();

    // Default atoms exist without any insertion.
    let true_index = global.existing(b"true").expect("true is a default atom");
    assert!(global.is_equal(true_index, b"true"));
    assert!(!global.is_equal(true_index, b"false"));
    let undef_index = global
        .existing(b"undefined")
        .expect("undefined is a default atom");
    assert!(global.is_equal(undef_index, b"undefined"));
    assert!(!global.is_equal(undef_index, b"true"));
    assert_ne!(undef_index, true_index);

    // Empty atom round-trips through copy and borrowed insertion.
    let empty = global.insert(b"", true).expect("insert empty");
    assert_eq!(global.existing(b""), Some(empty));
    assert_eq!(global.insert(b"", false), Some(empty));

    // Max AtomString payload (255 bytes) round-trips through is_equal; 256 is rejected by the shim.
    let len255: Vec<u8> = vec![b'b'; 255];
    let len255_index = global.insert(&len255, true).expect("insert 255-byte atom");
    assert!(global.is_equal(len255_index, &len255));
    let mut len255_other = len255.clone();
    len255_other[254] = b'c';
    assert!(!global.is_equal(len255_index, &len255_other));
    let len256: Vec<u8> = vec![b'b'; 256];
    let res256 = unsafe {
        ffi::avm_shim_global_is_atom_equal(global.ptr, len255_index, len256.as_ptr(), len256.len())
    };
    assert_eq!(res256, -1);

    // Maximum length is accepted, one past it is rejected and not found (both copy=true and copy=false).
    let max: Vec<u8> = vec![b'a'; 4095];
    let max_index = global.insert(&max, true).expect("insert 4095-byte atom");
    assert_eq!(global.existing(&max), Some(max_index));
    assert_eq!(global.insert(&max, false), Some(max_index));
    let max_borrow: Vec<u8> = vec![b'z'; 4095];
    let max_borrow_idx = global.insert(&max_borrow, false).expect("insert borrowed 4095-byte atom");
    assert_eq!(global.existing(&max_borrow), Some(max_borrow_idx));
    let over: Vec<u8> = vec![b'a'; 4096];
    assert_eq!(global.insert(&over, true), None);
    assert_eq!(global.insert(&over, false), None);
    assert_eq!(global.existing(&over), None);

    // AtomString helpers: missing, default, newly created, 255-byte, non-atom, invalid index.
    assert_eq!(global.existing_atom_string(b"missing_glb_atom_xyz"), None);
    assert_eq!(global.existing_atom_string(b"true"), Some(true_index));
    let created = global
        .make_atom_string(b"created_via_make_atom")
        .expect("make_atom");
    assert_eq!(global.existing_atom_string(b"created_via_make_atom"), Some(created));
    assert!(global.is_term_equal_atom_string(created, b"created_via_make_atom", false));
    assert!(!global.is_term_equal_atom_string(created, b"created_via_make_atom", true));
    assert!(!global.is_term_equal_atom_string(u32::MAX, b"true", false));
    assert_eq!(global.existing_atom_string(&len255), Some(len255_index));
    assert!(global.is_term_equal_atom_string(len255_index, &len255, false));
}

#[test]
fn globalcontext_insert_atom_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_global_insert_atom_oom_sweep() }, 0);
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
    // Baseline run (fail_at = 0) measures total allocations and records which
    // allocation indices are reallocs (hash table rehashes continue gracefully
    // when realloc fails).
    let mut base_ok = false;
    let mut base_trig = true;
    let mut total_allocs = 0i32;
    let mut reallocs = [0i32; 32];
    let mut realloc_count = 0usize;
    let mut base_leaked = true;
    let mut base_atoms_ok = false;
    let mut base_fd0_ok = false;
    assert!(unsafe {
        ffi::avm_shim_global_new_with_fail(
            0,
            &mut base_ok,
            &mut base_trig,
            &mut total_allocs,
            reallocs.as_mut_ptr(),
            reallocs.len(),
            &mut realloc_count,
            &mut base_leaked,
            &mut base_atoms_ok,
            &mut base_fd0_ok,
        )
    });
    assert!(base_ok && !base_trig && !base_leaked && base_atoms_ok && base_fd0_ok);
    assert!(total_allocs > 10, "unexpectedly few allocs: {total_allocs}");
    let realloc_set: std::collections::HashSet<i32> =
        reallocs[..realloc_count].iter().copied().collect();

    for fail_at in 1..=(total_allocs + 1) {
        let mut succeeded = false;
        let mut triggered = false;
        let mut calls = 0i32;
        let mut dummy_rc = 0usize;
        let mut leaked = true;
        let mut atoms_ok = false;
        let mut fd0_ok = false;
        assert!(unsafe {
            ffi::avm_shim_global_new_with_fail(
                fail_at,
                &mut succeeded,
                &mut triggered,
                &mut calls,
                std::ptr::null_mut(),
                0,
                &mut dummy_rc,
                &mut leaked,
                &mut atoms_ok,
                &mut fd0_ok,
            )
        });
        assert!(!leaked, "globalcontext_new leaked at fail_at={fail_at}");
        assert!(fd0_ok, "fd 0 was closed at fail_at={fail_at}");
        if fail_at > total_allocs {
            assert!(succeeded && atoms_ok && !triggered, "fail_at={fail_at} total={total_allocs}");
        } else if realloc_set.contains(&fail_at) {
            assert!(
                triggered,
                "expected realloc failure to trigger at fail_at={fail_at}"
            );
            if succeeded {
                assert!(atoms_ok, "atoms missing on realloc-tolerant success at fail_at={fail_at}");
            }
        } else {
            assert!(
                !succeeded && triggered,
                "expected failure at fail_at={fail_at}/{total_allocs}: succeeded={succeeded} triggered={triggered}"
            );
        }
    }
}
