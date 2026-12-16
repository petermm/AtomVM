//! Properties for `timer_list` in `src/libAtomVM/timer_list.c`.
//!
//! Items are appended in insertion order; `timer_list_next(now)` fires every
//! item with `expiry <= now` in list order and recomputes the next expiry.
//! Removals do not update `next_timer`, so a scan at the removed item's
//! expiry finds nothing and recomputes — observationally the same as always
//! scanning, which is what the model does. A deterministic test also pins
//! reentrant insertion from inside the callback firing in the same pass.

use atomvm_ephyra::{ffi, timer_cases, TimerCase, TimerOp};
use std::ffi::c_void;

struct TimerList(*mut c_void);

impl TimerList {
    fn new(expiries: &[u64]) -> Self {
        let ptr = unsafe { ffi::avm_shim_timer_list_new(expiries.as_ptr(), expiries.len() as u32) };
        assert!(!ptr.is_null(), "timer list init failed");
        Self(ptr)
    }

    fn insert(&self, item: u32) {
        unsafe { ffi::avm_shim_timer_insert(self.0, item) };
    }

    fn remove(&self, item: u32) {
        unsafe { ffi::avm_shim_timer_remove(self.0, item) };
    }

    fn next(&self, now: u64, capacity: usize) -> Vec<u64> {
        unsafe { ffi::avm_shim_timer_next(self.0, now) };
        let mut fired = vec![0u64; capacity];
        let len =
            unsafe { ffi::avm_shim_timer_take_fired(self.0, fired.as_mut_ptr(), capacity as u32) };
        fired.truncate(len as usize);
        fired
    }

    fn count(&self) -> i32 {
        unsafe { ffi::avm_shim_timer_count(self.0) }
    }

    fn is_empty(&self) -> bool {
        unsafe { ffi::avm_shim_timer_is_empty(self.0) }
    }

    fn set_reenter(&self, on_id: i64, insert_id: u32) {
        unsafe { ffi::avm_shim_timer_set_reenter(self.0, on_id, insert_id) };
    }
}

impl Drop for TimerList {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_timer_list_destroy(self.0) };
    }
}

#[ephyra::test(gen = timer_cases())]
fn timer_list_matches_model(case: TimerCase) {
    let timers = TimerList::new(&case.expiries);
    let capacity = case.expiries.len() + 2;
    let mut live: Vec<u32> = Vec::new();

    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            TimerOp::Insert(item) => {
                assert!(
                    !live.contains(&item),
                    "generator must insert dead items only"
                );
                timers.insert(item);
                live.push(item);
            }
            TimerOp::Remove(item) => {
                timers.remove(item);
                live.retain(|&i| i != item);
            }
            TimerOp::Next(now) => {
                let expected: Vec<u64> = live
                    .iter()
                    .filter(|&&i| case.expiries[i as usize] <= now)
                    .map(|&i| i as u64)
                    .collect();
                let fired = timers.next(now, capacity);
                assert_eq!(fired, expected, "step={step} case={case:?}");
                live.retain(|&i| case.expiries[i as usize] > now);
            }
        }
        assert_eq!(
            timers.count(),
            live.len() as i32,
            "step={step} case={case:?}"
        );
        assert_eq!(
            timers.is_empty(),
            live.is_empty(),
            "step={step} case={case:?}"
        );
    }
}

#[test]
fn timer_list_firing_order_and_removal() {
    let timers = TimerList::new(&[5, 1, 3, 0]);
    timers.insert(0);
    timers.insert(1);
    timers.insert(2);
    timers.insert(3);
    assert_eq!(timers.count(), 4);
    assert_eq!(timers.next(0, 8), vec![3], "expiry 0 fires at now=0");
    // Fires in insertion order among expired items, not expiry order.
    assert_eq!(timers.next(3, 8), vec![1, 2]);
    assert_eq!(timers.next(3, 8), Vec::<u64>::new());
    timers.remove(0);
    assert_eq!(timers.count(), 0);
    assert!(timers.is_empty());
    // Double remove is a no-op.
    timers.remove(0);
    assert_eq!(timers.count(), 0);
    assert_eq!(timers.next(100, 8), Vec::<u64>::new());
}

#[test]
fn timer_list_reentrant_insert_fires_same_pass() {
    let timers = TimerList::new(&[5, 10, 5]);
    timers.insert(0);
    timers.insert(1);
    // Firing item 0 inserts item 2 (already expired at now=5).
    timers.set_reenter(0, 2);
    assert_eq!(timers.next(5, 8), vec![0, 2]);
    assert_eq!(timers.count(), 1, "only item 1 remains");
    assert_eq!(timers.next(10, 8), vec![1]);
}
