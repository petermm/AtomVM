//! Properties for `TempStack` in `src/libAtomVM/tempstack.h`.
//!
//! The stack grows downward from an inline buffer into a heap buffer, and
//! `temp_stack_init_with_capacity` splices the two regions together with
//! boundary transitions on push and pop. A generated operation sequence is
//! replayed against a vector model, checking LIFO order and `is_empty`
//! after every operation; capacities cluster around the inline minimum
//! (8) where the transitions happen. Popping an empty stack is undefined
//! in C, so the generator only pops when the model is non-empty.

use atomvm_ephyra::{ffi, temp_stack_cases, TempStackCase, TempStackOp};
use std::ffi::c_void;

struct TempStack(*mut c_void);

impl TempStack {
    fn new(capacity: i64) -> Self {
        let ptr = unsafe { ffi::avm_shim_temp_stack_new(capacity) };
        assert!(!ptr.is_null(), "temp stack init failed");
        Self(ptr)
    }

    fn push(&self, value: u64) -> bool {
        unsafe { ffi::avm_shim_temp_stack_push(self.0, value) }
    }

    fn pop(&self) -> u64 {
        unsafe { ffi::avm_shim_temp_stack_pop(self.0) }
    }

    fn is_empty(&self) -> bool {
        unsafe { ffi::avm_shim_temp_stack_is_empty(self.0) }
    }
}

impl Drop for TempStack {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_temp_stack_destroy(self.0) };
    }
}

#[ephyra::test(gen = temp_stack_cases())]
fn temp_stack_matches_model(case: TempStackCase) {
    let stack = TempStack::new(case.capacity);
    assert!(stack.is_empty(), "new stack must be empty: {case:?}");
    let mut model: Vec<u64> = Vec::new();
    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            TempStackOp::Push(value) => {
                assert!(stack.push(value), "step={step} case={case:?}");
                model.push(value);
            }
            TempStackOp::Pop => {
                let expected = model.pop().expect("generator pops only when non-empty");
                assert_eq!(stack.pop(), expected, "step={step} case={case:?}");
            }
        }
        assert_eq!(
            stack.is_empty(),
            model.is_empty(),
            "step={step} case={case:?}"
        );
    }
    while let Some(expected) = model.pop() {
        assert_eq!(stack.pop(), expected, "drain case={case:?}");
    }
    assert!(stack.is_empty(), "drained stack must be empty: {case:?}");
}

#[test]
fn temp_stack_boundary_capacities() {
    for capacity in [-1i64, 0, 1, 7, 8, 9, 16, 17, 64] {
        let stack = TempStack::new(capacity);
        assert!(stack.is_empty());
        let mut pushed = Vec::new();
        // Cross every internal boundary several times over.
        for round in 0..40u64 {
            for i in 0..25u64 {
                let value = round * 1000 + i;
                assert!(stack.push(value), "capacity={capacity}");
                pushed.push(value);
            }
            assert!(!stack.is_empty());
            for _ in 0..20 {
                let expected = pushed.pop().unwrap();
                assert_eq!(stack.pop(), expected, "capacity={capacity}");
            }
            assert!(!stack.is_empty(), "capacity={capacity}");
            while let Some(expected) = pushed.pop() {
                assert_eq!(stack.pop(), expected, "capacity={capacity}");
            }
            assert!(stack.is_empty(), "capacity={capacity}");
        }
    }
}

#[test]
fn temp_stack_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_temp_stack_oom_sweep() }, 0);
}
