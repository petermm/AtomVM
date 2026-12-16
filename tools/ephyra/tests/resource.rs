//! Properties for the NIF resource lifecycle in `src/libAtomVM/resources.c`
//! (`enif_alloc_resource`/`keep`/`release`, resource type destructors, and
//! the serialize/unserialize marking used for distribution).
//!
//! The model tracks a refcount per slot, whether the object is alive, its
//! learned serialize ref (refs are small sequential ticks, and serialize is
//! idempotent while marked), and destructor invocations. Destroying an
//! object unmarks it, so its old ref resolves to nothing afterwards.

use atomvm_ephyra::{encode_resource_ops, ffi, resource_cases, ResourceCase, ResourceOp};
use std::collections::HashMap;

#[derive(Debug, PartialEq)]
enum ResourceResult {
    /// (ok byte) for alloc
    Alloc(bool),
    /// u64le word for keep/release/refcount/dtor_count/serialize ref
    Word(u64),
    /// i64 slot index or -1
    Slot(i64),
    Unit,
}

fn run_ops(case: &ResourceCase) -> Vec<ResourceResult> {
    let ops = encode_resource_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_resource_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "resource shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            ResourceOp::Alloc { .. } => {
                let v = out[pos] != 0;
                pos += 1;
                ResourceResult::Alloc(v)
            }
            ResourceOp::Keep(_)
            | ResourceOp::Release(_)
            | ResourceOp::RefCount(_)
            | ResourceOp::DtorCount(_)
            | ResourceOp::Serialize(_) => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                ResourceResult::Word(v)
            }
            ResourceOp::Unserialize(_) | ResourceOp::Roundtrip(_) => {
                let v = i64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                ResourceResult::Slot(v)
            }
            ResourceOp::Unmark(_) => ResourceResult::Unit,
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

struct SlotModel {
    count: u64,
    alive: bool,
    serialize_ref: Option<u64>,
    dtor_calls: u64,
}

#[ephyra::test(gen = resource_cases())]
fn resources_match_model(case: ResourceCase) {
    let results = run_ops(&case);
    let mut slots: Vec<SlotModel> = Vec::new();
    let mut refs: HashMap<u64, usize> = HashMap::new();

    for (op, result) in case.ops.iter().zip(results.iter()) {
        match op {
            ResourceOp::Alloc { .. } => {
                assert_eq!(result, &ResourceResult::Alloc(true), "op={op:?}");
                slots.push(SlotModel {
                    count: 1,
                    alive: true,
                    serialize_ref: None,
                    dtor_calls: 0,
                });
            }
            ResourceOp::Keep(slot) => {
                let model = &mut slots[*slot as usize];
                assert!(model.alive, "generator keeps live slots only");
                model.count += 1;
                assert_eq!(result, &ResourceResult::Word(1), "op={op:?}");
            }
            ResourceOp::Release(slot) => {
                let model = &mut slots[*slot as usize];
                assert!(model.alive, "generator releases live slots only");
                model.count -= 1;
                if model.count == 0 {
                    model.alive = false;
                    model.dtor_calls += 1;
                    if let Some(reference) = model.serialize_ref.take() {
                        refs.remove(&reference);
                    }
                }
                assert_eq!(result, &ResourceResult::Word(1), "op={op:?}");
            }
            ResourceOp::Serialize(slot) => {
                let model = &mut slots[*slot as usize];
                assert!(model.alive, "generator serializes live slots only");
                match result {
                    ResourceResult::Word(reference) => {
                        assert_ne!(*reference, 0, "serialize ref must be nonzero");
                        match model.serialize_ref {
                            Some(u64::MAX) => {
                                // Learned lazily after a roundtrip-only mark.
                                model.serialize_ref = Some(*reference);
                                refs.insert(*reference, *slot as usize);
                            }
                            Some(existing) => assert_eq!(
                                *reference, existing,
                                "serialize must be idempotent while marked: op={op:?}"
                            ),
                            None => {
                                assert!(
                                    !refs.contains_key(reference),
                                    "distinct/live objects must not share a ref: op={op:?}"
                                );
                                model.serialize_ref = Some(*reference);
                                refs.insert(*reference, *slot as usize);
                            }
                        }
                    }
                    other => panic!("expected Word(ref), got {other:?} op={op:?}"),
                }
            }
            ResourceOp::Unserialize(reference) => {
                let expected = refs.get(reference).map(|&s| s as i64).unwrap_or(-1);
                assert_eq!(
                    result,
                    &ResourceResult::Slot(expected),
                    "op={op:?} case={case:?}"
                );
            }
            ResourceOp::Roundtrip(slot) => {
                assert_eq!(
                    result,
                    &ResourceResult::Slot(*slot as i64),
                    "op={op:?} case={case:?}"
                );
                let model = &mut slots[*slot as usize];
                if model.serialize_ref.is_none() {
                    // The ref value is unknown to the model; mark presence
                    // with a sentinel that collides with nothing (refs are
                    // small sequential ticks, and bogus queries use the top
                    // bit, which this sentinel deliberately avoids by being
                    // learned lazily on the next Serialize).
                    model.serialize_ref = Some(u64::MAX);
                }
            }
            ResourceOp::Unmark(slot) => {
                assert_eq!(result, &ResourceResult::Unit, "op={op:?}");
                let model = &mut slots[*slot as usize];
                if let Some(reference) = model.serialize_ref.take() {
                    if reference != u64::MAX {
                        refs.remove(&reference);
                    }
                }
            }
            ResourceOp::RefCount(slot) => {
                let model = &slots[*slot as usize];
                let expected = if model.alive { model.count } else { u64::MAX };
                assert_eq!(result, &ResourceResult::Word(expected), "op={op:?}");
            }
            ResourceOp::DtorCount(slot) => {
                let model = &slots[*slot as usize];
                assert_eq!(result, &ResourceResult::Word(model.dtor_calls), "op={op:?}");
            }
        }
    }
}

#[test]
fn resource_lifecycle_and_serialize() {
    let ops = vec![
        ResourceOp::Alloc { size: 32 },
        ResourceOp::RefCount(0),
        ResourceOp::Keep(0),
        ResourceOp::RefCount(0),
        ResourceOp::Release(0),
        ResourceOp::Serialize(0),
        ResourceOp::Serialize(0),
        ResourceOp::Roundtrip(0),
        ResourceOp::Release(0),
        ResourceOp::DtorCount(0),
        ResourceOp::Unserialize(0x8000_0000_0000_0001),
    ];
    let case = ResourceCase { ops };
    let results = run_ops(&case);
    assert_eq!(results[0], ResourceResult::Alloc(true));
    assert_eq!(results[1], ResourceResult::Word(1));
    assert_eq!(results[3], ResourceResult::Word(2));
    match (&results[5], &results[6]) {
        (ResourceResult::Word(a), ResourceResult::Word(b)) => {
            assert_ne!(*a, 0);
            assert_eq!(a, b, "serialize is idempotent while marked");
        }
        other => panic!("expected serialize refs, got {other:?}"),
    }
    assert_eq!(results[7], ResourceResult::Slot(0));
    assert_eq!(results[9], ResourceResult::Word(1), "dtor ran once at zero");
    assert_eq!(
        results[10],
        ResourceResult::Slot(-1),
        "bogus ref resolves nowhere"
    );
}
