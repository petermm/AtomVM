//! Properties for `scheduler_set_timeout` / `scheduler_cancel_timeout` and
//! the scheduler timeout callback in `src/libAtomVM/scheduler.c`.
//!
//! Timeouts use a ladder of widely separated values so actual expiry order
//! follows timeout order despite the real monotonic clock. Ticks use one live
//! timer's recorded expiry, firing every due timer in TimerList insertion
//! order and exercising the real scheduler timeout callback.

use atomvm_ephyra::{
    encode_scheduler_timeout_ops, ffi, scheduler_timeout_cases, SchedulerTimeoutCase,
    SchedulerTimeoutOp,
};
use std::sync::Mutex;

/// The shim captures the scheduler timeout callback through a process-global
/// pointer (embedded targets are single-threaded), so serialize cases within
/// this test binary.
static RUN_LOCK: Mutex<()> = Mutex::new(());

const WAITING_TIMEOUT: u64 = 1;
const WAITING_TIMEOUT_EXPIRED: u64 = 2;
const READY: u64 = 8;

#[derive(Debug, PartialEq)]
enum TimeoutResult {
    Byte(u8),
    Flags(u64),
    Count(u64),
    Fired(Vec<u8>),
}

fn run_ops(case: &SchedulerTimeoutCase) -> Vec<TimeoutResult> {
    let _guard = RUN_LOCK.lock().unwrap();
    let ops = encode_scheduler_timeout_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_scheduler_timeout_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "scheduler timeout shim failed for case={case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            SchedulerTimeoutOp::Create
            | SchedulerTimeoutOp::SetTimeout { .. }
            | SchedulerTimeoutOp::CancelTimeout { .. } => {
                let v = out[pos];
                pos += 1;
                TimeoutResult::Byte(v)
            }
            SchedulerTimeoutOp::Tick { .. } => {
                let count = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                let fired = out[pos..pos + count as usize].to_vec();
                pos += count as usize;
                TimeoutResult::Fired(fired)
            }
            SchedulerTimeoutOp::Flags { .. } => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                TimeoutResult::Flags(v)
            }
            SchedulerTimeoutOp::TimerCount => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                TimeoutResult::Count(v)
            }
            SchedulerTimeoutOp::TimerEmpty => {
                let v = out[pos];
                pos += 1;
                TimeoutResult::Byte(v)
            }
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

#[ephyra::test(gen = scheduler_timeout_cases())]
fn scheduler_timeout_matches_model(case: SchedulerTimeoutCase) {
    let results = run_ops(&case);
    let mut flags: Vec<u64> = Vec::new();
    // Live timers in TimerList insertion order: (slot, timeout_ms).
    let mut live: Vec<(u8, i64)> = Vec::new();

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match *op {
            SchedulerTimeoutOp::Create => {
                assert_eq!(actual, &TimeoutResult::Byte(1), "op={op:?}");
                flags.push(0);
            }
            SchedulerTimeoutOp::SetTimeout { slot, timeout_ms } => {
                assert!(
                    !live.iter().any(|(s, _)| *s == slot),
                    "set while live: op={op:?} case={case:?}"
                );
                flags[slot as usize] |= WAITING_TIMEOUT;
                live.push((slot, timeout_ms));
                assert_eq!(actual, &TimeoutResult::Byte(1), "op={op:?}");
            }
            SchedulerTimeoutOp::CancelTimeout { slot } => {
                live.retain(|(s, _)| *s != slot);
                flags[slot as usize] &=
                    !(WAITING_TIMEOUT | WAITING_TIMEOUT_EXPIRED);
                assert_eq!(actual, &TimeoutResult::Byte(1), "op={op:?}");
            }
            SchedulerTimeoutOp::Tick { slot } => {
                let target_timeout = live
                    .iter()
                    .find(|(s, _)| *s == slot)
                    .map(|(_, timeout)| *timeout)
                    .expect("tick target must be live");
                let expected_fired: Vec<u8> = live
                    .iter()
                    .filter(|(_, timeout)| *timeout <= target_timeout)
                    .map(|(s, _)| *s)
                    .collect();
                live.retain(|(_, timeout)| *timeout > target_timeout);
                for &fired_slot in &expected_fired {
                    let f = &mut flags[fired_slot as usize];
                    *f &= !WAITING_TIMEOUT;
                    *f |= WAITING_TIMEOUT_EXPIRED | READY;
                }
                assert_eq!(
                    actual,
                    &TimeoutResult::Fired(expected_fired),
                    "op={op:?} case={case:?}"
                );
            }
            SchedulerTimeoutOp::Flags { slot } => {
                assert_eq!(
                    actual,
                    &TimeoutResult::Flags(flags[slot as usize]),
                    "op={op:?} case={case:?}"
                );
            }
            SchedulerTimeoutOp::TimerCount => {
                assert_eq!(
                    actual,
                    &TimeoutResult::Count(live.len() as u64),
                    "op={op:?} case={case:?}"
                );
            }
            SchedulerTimeoutOp::TimerEmpty => {
                assert_eq!(
                    actual,
                    &TimeoutResult::Byte(u8::from(live.is_empty())),
                    "op={op:?} case={case:?}"
                );
            }
        }
    }
}

#[test]
fn scheduler_timeout_fires_in_insertion_order() {
    let case = SchedulerTimeoutCase {
        ops: vec![
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::SetTimeout {
                slot: 0,
                timeout_ms: 3_000_000,
            },
            SchedulerTimeoutOp::SetTimeout {
                slot: 1,
                timeout_ms: 1_000_000,
            },
            SchedulerTimeoutOp::SetTimeout {
                slot: 2,
                timeout_ms: 2_000_000,
            },
            SchedulerTimeoutOp::TimerCount,
            SchedulerTimeoutOp::TimerEmpty,
            SchedulerTimeoutOp::Tick { slot: 0 },
            SchedulerTimeoutOp::TimerCount,
            SchedulerTimeoutOp::TimerEmpty,
            SchedulerTimeoutOp::Flags { slot: 0 },
            SchedulerTimeoutOp::Flags { slot: 1 },
            SchedulerTimeoutOp::Flags { slot: 2 },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[6], TimeoutResult::Count(3));
    assert_eq!(results[7], TimeoutResult::Byte(0));
    // Insertion order, not timeout order (which would be 1, 2, 0).
    assert_eq!(results[8], TimeoutResult::Fired(vec![0, 1, 2]));
    assert_eq!(results[9], TimeoutResult::Count(0));
    assert_eq!(results[10], TimeoutResult::Byte(1));
    for index in 11..=13 {
        assert_eq!(
            results[index],
            TimeoutResult::Flags(WAITING_TIMEOUT_EXPIRED | READY)
        );
    }
}

#[test]
fn scheduler_timeout_cancel_is_idempotent_and_clears_expired() {
    let case = SchedulerTimeoutCase {
        ops: vec![
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::SetTimeout {
                slot: 0,
                timeout_ms: 1_000_000,
            },
            SchedulerTimeoutOp::SetTimeout {
                slot: 1,
                timeout_ms: 2_000_000,
            },
            SchedulerTimeoutOp::CancelTimeout { slot: 0 },
            SchedulerTimeoutOp::CancelTimeout { slot: 0 },
            SchedulerTimeoutOp::TimerCount,
            SchedulerTimeoutOp::Flags { slot: 0 },
            SchedulerTimeoutOp::Tick { slot: 1 },
            SchedulerTimeoutOp::Flags { slot: 1 },
            SchedulerTimeoutOp::CancelTimeout { slot: 1 },
            SchedulerTimeoutOp::Flags { slot: 1 },
            SchedulerTimeoutOp::TimerEmpty,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[6], TimeoutResult::Count(1));
    assert_eq!(results[7], TimeoutResult::Flags(0));
    assert_eq!(results[8], TimeoutResult::Fired(vec![1]));
    assert_eq!(
        results[9],
        TimeoutResult::Flags(WAITING_TIMEOUT_EXPIRED | READY)
    );
    // Cancel clears timeout flags but leaves Ready set by the callback.
    assert_eq!(results[11], TimeoutResult::Flags(READY));
    assert_eq!(results[12], TimeoutResult::Byte(1));
}

#[test]
fn scheduler_timeout_set_after_expiry_preserves_expired_flag() {
    let case = SchedulerTimeoutCase {
        ops: vec![
            SchedulerTimeoutOp::Create,
            SchedulerTimeoutOp::SetTimeout {
                slot: 0,
                timeout_ms: 0,
            },
            SchedulerTimeoutOp::Tick { slot: 0 },
            SchedulerTimeoutOp::SetTimeout {
                slot: 0,
                timeout_ms: 1_000_000,
            },
            SchedulerTimeoutOp::Flags { slot: 0 },
            SchedulerTimeoutOp::Tick { slot: 0 },
            SchedulerTimeoutOp::Flags { slot: 0 },
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[2], TimeoutResult::Fired(vec![0]));
    assert_eq!(
        results[4],
        TimeoutResult::Flags(WAITING_TIMEOUT | WAITING_TIMEOUT_EXPIRED | READY)
    );
    assert_eq!(results[5], TimeoutResult::Fired(vec![0]));
    assert_eq!(
        results[6],
        TimeoutResult::Flags(WAITING_TIMEOUT_EXPIRED | READY)
    );
}
