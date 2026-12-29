//! Properties for the intrusive list helpers in `src/libAtomVM/list.h`.
//!
//! A generated sequence of prepend/append/remove/insert operations over a
//! fixed node pool is replayed against both the C list and a vector model.
//! After every operation the shim walks the list in both directions, so
//! next/prev link corruption, `list_is_empty`, and `list_first`/`list_last`
//! are all checked against the model. The generator only inserts free nodes
//! and only removes or anchors on live ones.

use atomvm_ephyra::{ffi, list_cases, ListCase, ListOp};
use std::ffi::c_void;

struct List(*mut c_void);

impl List {
    fn new(node_count: u32) -> Self {
        let ptr = unsafe { ffi::avm_shim_list_new(node_count) };
        assert!(!ptr.is_null(), "list session init failed");
        Self(ptr)
    }

    fn apply(&self, op: ListOp) -> bool {
        unsafe {
            match op {
                ListOp::Prepend(node) => ffi::avm_shim_list_prepend(self.0, node),
                ListOp::Append(node) => ffi::avm_shim_list_append(self.0, node),
                ListOp::Remove(node) => ffi::avm_shim_list_remove(self.0, node),
                ListOp::InsertAfter { anchor, node } => {
                    ffi::avm_shim_list_insert_after(self.0, anchor, node)
                }
                ListOp::InsertBefore { anchor, node } => {
                    ffi::avm_shim_list_insert_before(self.0, anchor, node)
                }
            }
        }
    }

    fn snapshot(&self, capacity: usize) -> (Vec<u64>, Vec<u64>, bool, u64, u64) {
        let mut forward = vec![0u64; capacity];
        let mut backward = vec![0u64; capacity];
        let mut forward_len = u32::MAX;
        let mut backward_len = u32::MAX;
        let mut is_empty = false;
        let (mut first, mut last) = (u64::MAX, u64::MAX);
        let ok = unsafe {
            ffi::avm_shim_list_snapshot(
                self.0,
                forward.as_mut_ptr(),
                capacity as u32,
                &mut forward_len,
                backward.as_mut_ptr(),
                capacity as u32,
                &mut backward_len,
                &mut is_empty,
                &mut first,
                &mut last,
            )
        };
        assert!(ok, "list snapshot failed (corrupt links or capacity)");
        forward.truncate(forward_len as usize);
        backward.truncate(backward_len as usize);
        (forward, backward, is_empty, first, last)
    }
}

impl Drop for List {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_list_destroy(self.0) };
    }
}

fn apply_model(model: &mut Vec<u32>, op: ListOp) {
    match op {
        ListOp::Prepend(node) => model.insert(0, node),
        ListOp::Append(node) => model.push(node),
        ListOp::Remove(node) => {
            let at = model.iter().position(|&n| n == node).expect("live node");
            model.remove(at);
        }
        ListOp::InsertAfter { anchor, node } => {
            let at = model
                .iter()
                .position(|&n| n == anchor)
                .expect("live anchor");
            model.insert(at + 1, node);
        }
        ListOp::InsertBefore { anchor, node } => {
            let at = model
                .iter()
                .position(|&n| n == anchor)
                .expect("live anchor");
            model.insert(at, node);
        }
    }
}

#[ephyra::test(gen = list_cases())]
fn intrusive_list_matches_model(case: ListCase) {
    let list = List::new(case.node_count);
    let capacity = (case.node_count as usize + 1).max(1);
    let mut model: Vec<u32> = Vec::new();

    let check = |list: &List, model: &[u32], step: usize| {
        let (forward, backward, is_empty, first, last) = list.snapshot(capacity);
        let expected: Vec<u64> = model.iter().map(|&n| n as u64).collect();
        assert_eq!(forward, expected, "step={step} case={case:?}");
        let reversed: Vec<u64> = expected.iter().rev().copied().collect();
        assert_eq!(backward, reversed, "backward step={step} case={case:?}");
        assert_eq!(is_empty, model.is_empty(), "step={step} case={case:?}");
        assert_eq!(
            first,
            model.first().map_or(u64::MAX, |&n| n as u64),
            "step={step} case={case:?}"
        );
        assert_eq!(
            last,
            model.last().map_or(u64::MAX, |&n| n as u64),
            "step={step} case={case:?}"
        );
    };

    check(&list, &model, 0);
    for (step, &op) in case.ops.iter().enumerate() {
        assert!(list.apply(op), "step={step} op={op:?} case={case:?}");
        apply_model(&mut model, op);
        check(&list, &model, step + 1);
    }
}

#[test]
fn intrusive_list_deterministic_sequence() {
    let list = List::new(6);
    let ops = [
        ListOp::Append(1),
        ListOp::Prepend(0),
        ListOp::Append(3),
        ListOp::InsertAfter { anchor: 1, node: 2 },
        ListOp::InsertBefore { anchor: 3, node: 4 },
        ListOp::InsertAfter { anchor: 4, node: 5 },
        ListOp::Remove(0),
        ListOp::Remove(5),
        ListOp::Prepend(5),
        ListOp::InsertBefore { anchor: 5, node: 0 },
    ];
    let mut model: Vec<u32> = Vec::new();
    for op in ops {
        assert!(list.apply(op), "op={op:?}");
        apply_model(&mut model, op);
        let (forward, backward, is_empty, first, last) = list.snapshot(8);
        let expected: Vec<u64> = model.iter().map(|&n| n as u64).collect();
        assert_eq!(forward, expected, "op={op:?}");
        assert_eq!(backward, expected.iter().rev().copied().collect::<Vec<_>>());
        assert_eq!(is_empty, model.is_empty());
        assert_eq!(first, expected.first().copied().unwrap_or(u64::MAX));
        assert_eq!(last, expected.last().copied().unwrap_or(u64::MAX));
    }
    assert_eq!(model, vec![0, 5, 1, 2, 4, 3], "deterministic end state");

    // Drain completely and confirm the empty state, then reuse a node.
    let remaining: Vec<u32> = model.clone();
    for node in remaining {
        assert!(list.apply(ListOp::Remove(node)));
    }
    let (forward, backward, is_empty, first, last) = list.snapshot(8);
    assert!(forward.is_empty() && backward.is_empty() && is_empty);
    assert_eq!((first, last), (u64::MAX, u64::MAX));
    assert!(list.apply(ListOp::Prepend(2)));
    let (forward, _, _, first, last) = list.snapshot(8);
    assert_eq!(forward, vec![2]);
    assert_eq!((first, last), (2, 2));
}

#[ephyra::test(gen = list_cases())]
fn mutable_list_for_each_conditional_remove_matches_model(case: ListCase) {
    let list = List::new(case.node_count);
    let capacity = (case.node_count as usize + 1).max(1);
    let mut model: Vec<u32> = Vec::new();
    for &op in &case.ops {
        assert!(list.apply(op));
        apply_model(&mut model, op);
    }
    let mut mask = 0u64;
    for (i, &id) in model.iter().enumerate() {
        if (i ^ (case.node_count as usize) ^ (id as usize)) & 1 == 0 && id < 64 {
            mask |= 1u64 << id;
        }
    }
    let mut visited = vec![0u64; capacity];
    let mut visited_len = u32::MAX;
    assert!(unsafe {
        ffi::avm_shim_list_remove_if_mask(
            list.0,
            mask,
            visited.as_mut_ptr(),
            capacity as u32,
            &mut visited_len,
        )
    });
    visited.truncate(visited_len as usize);
    let expected_visited: Vec<u64> = model.iter().map(|&n| n as u64).collect();
    assert_eq!(visited, expected_visited, "case={case:?}");

    model.retain(|&id| id >= 64 || (mask & (1u64 << id)) == 0);
    let (forward, backward, is_empty, first, last) = list.snapshot(capacity);
    let expected: Vec<u64> = model.iter().map(|&n| n as u64).collect();
    assert_eq!(forward, expected);
    assert_eq!(backward, expected.iter().rev().copied().collect::<Vec<_>>());
    assert_eq!(is_empty, model.is_empty());
    assert_eq!(first, expected.first().copied().unwrap_or(u64::MAX));
    assert_eq!(last, expected.last().copied().unwrap_or(u64::MAX));
}

#[test]
fn mutable_list_for_each_removal_patterns() {
    let patterns: &[(&str, &[u32])] = &[
        ("head", &[0]),
        ("middle", &[2, 3]),
        ("tail", &[5]),
        ("alternating", &[0, 2, 4]),
        ("all", &[0, 1, 2, 3, 4, 5]),
    ];
    for &(label, remove) in patterns {
        let list = List::new(6);
        let mut model = Vec::new();
        for id in 0..6u32 {
            assert!(list.apply(ListOp::Append(id)));
            model.push(id);
        }
        let mask = remove.iter().fold(0u64, |acc, &id| acc | (1u64 << id));
        let mut visited = [0u64; 8];
        let mut visited_len = 0u32;
        assert!(
            unsafe {
                ffi::avm_shim_list_remove_if_mask(
                    list.0,
                    mask,
                    visited.as_mut_ptr(),
                    visited.len() as u32,
                    &mut visited_len,
                )
            },
            "{label}"
        );
        assert_eq!(&visited[..visited_len as usize], &[0, 1, 2, 3, 4, 5], "{label}");
        model.retain(|id| !remove.contains(id));
        let (forward, backward, is_empty, first, last) = list.snapshot(8);
        let expected: Vec<u64> = model.iter().map(|&n| n as u64).collect();
        assert_eq!(forward, expected, "{label}");
        assert_eq!(backward, expected.iter().rev().copied().collect::<Vec<_>>(), "{label}");
        assert_eq!(is_empty, expected.is_empty(), "{label}");
        assert_eq!(first, expected.first().copied().unwrap_or(u64::MAX), "{label}");
        assert_eq!(last, expected.last().copied().unwrap_or(u64::MAX), "{label}");
        // Removed nodes must be cleanly re-insertable.
        for &id in remove {
            assert!(list.apply(ListOp::Append(id)), "re-insert {id} in {label}");
        }
    }
}
