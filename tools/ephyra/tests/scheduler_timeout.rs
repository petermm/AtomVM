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
    for (i, result) in results[..=5].iter().enumerate() {
        assert_eq!(result, &TimeoutResult::Byte(1), "setup op {i}");
    }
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
    for (i, result) in results[..=5].iter().enumerate() {
        assert_eq!(result, &TimeoutResult::Byte(1), "setup op {i}");
    }
    assert_eq!(results[6], TimeoutResult::Count(1));
    assert_eq!(results[7], TimeoutResult::Flags(0));
    assert_eq!(results[8], TimeoutResult::Fired(vec![1]));
    assert_eq!(
        results[9],
        TimeoutResult::Flags(WAITING_TIMEOUT_EXPIRED | READY)
    );
    assert_eq!(results[10], TimeoutResult::Byte(1));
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
    assert_eq!(results[0], TimeoutResult::Byte(1));
    assert_eq!(results[1], TimeoutResult::Byte(1));
    assert_eq!(results[2], TimeoutResult::Fired(vec![0]));
    assert_eq!(results[3], TimeoutResult::Byte(1));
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

#[ephyra::test(gen = atomvm_ephyra::scheduler_timeout_ext_cases())]
fn scheduler_timeout_edges_match_model(case: atomvm_ephyra::SchedulerTimeoutExtCase) {
    use atomvm_ephyra::SchedulerTimeoutExtOp;
    const KILLED: u64 = 16;
    let _guard = RUN_LOCK.lock().unwrap();
    let encoded = atomvm_ephyra::encode_scheduler_timeout_ext_ops(&case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_scheduler_timeout_ext_run(
                encoded.as_ptr(),
                encoded.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "scheduler_timeout_ext shim failed: {case:?}"
    );
    out.truncate(out_len);

    let mut flags: Vec<u64> = Vec::new();
    let mut leader: Vec<bool> = Vec::new();
    let mut live_timers: Vec<(u8, u64)> = Vec::new();
    let mut ready: Vec<u8> = Vec::new();
    let mut next_timer: u64 = 0;
    let mut pos = 0usize;

    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            SchedulerTimeoutExtOp::Create { leader: l } => {
                flags.push(0);
                leader.push(l);
            }
            SchedulerTimeoutExtOp::SetExactExpiry { slot, expiry } => {
                flags[slot as usize] |= WAITING_TIMEOUT;
                if live_timers.is_empty() || expiry < next_timer {
                    next_timer = expiry;
                }
                live_timers.push((slot, expiry));
            }
            SchedulerTimeoutExtOp::CancelTimeout(slot) => {
                live_timers.retain(|(s, _)| *s != slot);
                flags[slot as usize] &= !(WAITING_TIMEOUT | WAITING_TIMEOUT_EXPIRED);
            }
            SchedulerTimeoutExtOp::TickAt(now) => {
                let cnt = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
                pos += 8;
                let fired = out[pos..pos + cnt].to_vec();
                pos += cnt;
                let will_scan = !live_timers.is_empty() && now >= next_timer;
                let exp_fired: Vec<u8> = if will_scan {
                    live_timers
                        .iter()
                        .filter(|(_, exp)| *exp <= now)
                        .map(|(s, _)| *s)
                        .collect()
                } else {
                    Vec::new()
                };
                if will_scan {
                    live_timers.retain(|(_, exp)| *exp > now);
                    next_timer = live_timers.iter().map(|(_, exp)| *exp).min().unwrap_or(0);
                }
                for &s in &exp_fired {
                    let f = &mut flags[s as usize];
                    *f &= !WAITING_TIMEOUT;
                    *f |= WAITING_TIMEOUT_EXPIRED;
                    if *f & KILLED == 0 {
                        *f |= READY;
                        ready.retain(|&x| x != s);
                        ready.push(s);
                    }
                }
                assert_eq!(fired, exp_fired, "tick_at step={step} now={now} case={case:?}");
            }
            SchedulerTimeoutExtOp::Terminate(slot) => {
                let i = slot as usize;
                flags[i] |= KILLED;
                ready.retain(|&x| x != slot);
                if !leader[i] {
                    live_timers.retain(|(s, _)| *s != slot);
                }
            }
            SchedulerTimeoutExtOp::Flags(slot) => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                assert_eq!(actual, flags[slot as usize], "flags step={step} case={case:?}");
            }
            SchedulerTimeoutExtOp::TimerCount => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                assert_eq!(actual, live_timers.len() as u64, "count step={step} case={case:?}");
            }
            SchedulerTimeoutExtOp::ReadyQueue => {
                let cnt = out[pos] as usize;
                pos += 1;
                let actual = out[pos..pos + cnt].to_vec();
                pos += cnt;
                assert_eq!(actual, ready, "ready step={step} case={case:?}");
            }
        }
    }
    assert_eq!(pos, out.len());
}

#[test]
fn scheduler_timeout_zero_negative_ties_and_terminate() {
    use atomvm_ephyra::SchedulerTimeoutExtOp::*;
    let _guard = RUN_LOCK.lock().unwrap();
    let case = atomvm_ephyra::SchedulerTimeoutExtCase {
        ops: vec![
            Create { leader: false },
            Create { leader: true },
            Create { leader: false },
            SetExactExpiry { slot: 0, expiry: 100 },
            SetExactExpiry { slot: 1, expiry: 100 },
            SetExactExpiry { slot: 2, expiry: 50 },
            TickAt(49), // now < min_expiry
            TimerCount,
            Terminate(2), // non-leader cancels timer
            TimerCount,
            Terminate(1), // leader leaves timer armed
            TimerCount,
            TickAt(100), // fires 0 and 1 (ties in insertion order); only 0 becomes Ready
            Flags(0),
            Flags(1),
            ReadyQueue,
        ],
    };
    let encoded = atomvm_ephyra::encode_scheduler_timeout_ext_ops(&case);
    let mut out = vec![0u8; 4096];
    let mut out_len = 0usize;
    assert!(unsafe {
        ffi::avm_shim_scheduler_timeout_ext_run(
            encoded.as_ptr(),
            encoded.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    });
    let mut pos = 0usize;
    let take_u64 = |pos: &mut usize| {
        let v = u64::from_le_bytes(out[*pos..*pos + 8].try_into().unwrap());
        *pos += 8;
        v
    };
    assert_eq!(take_u64(&mut pos), 0, "now=49 fires 0");
    assert_eq!(take_u64(&mut pos), 3);
    assert_eq!(take_u64(&mut pos), 2, "non-leader terminate cancelled timer");
    assert_eq!(take_u64(&mut pos), 2, "leader terminate kept timer armed");
    assert_eq!(take_u64(&mut pos), 2, "both tied timers fired");
    assert_eq!(out[pos..pos + 2], [0, 1]);
    pos += 2;
    assert_eq!(take_u64(&mut pos), WAITING_TIMEOUT_EXPIRED | READY);
    assert_eq!(take_u64(&mut pos), 16 | WAITING_TIMEOUT_EXPIRED); // KILLED | EXPIRED, NOT READY
    assert_eq!(out[pos], 1);
    assert_eq!(out[pos + 1], 0);
    pos += 2;
    assert_eq!(pos, out_len);

    // Also test timeout_ms <= 0 via avm_shim_scheduler_timeout_ext_run opcode 1.
    let mut ops = vec![0u8, 0]; // Create non-leader
    ops.push(1);
    ops.push(0);
    ops.extend_from_slice(&(-1i64 as u64).to_le_bytes());
    ops.push(7); // TimerCount
    ops.push(3); // CancelTimeout(0)
    ops.push(0);
    ops.push(1);
    ops.push(0);
    ops.extend_from_slice(&0i64.to_le_bytes());
    ops.push(7);
    let mut out2 = vec![0u8; 128];
    let mut len2 = 0usize;
    assert!(unsafe {
        ffi::avm_shim_scheduler_timeout_ext_run(
            ops.as_ptr(),
            ops.len(),
            out2.as_mut_ptr(),
            out2.len(),
            &mut len2,
        )
    });
    assert_eq!(len2, 16);
    assert_eq!(u64::from_le_bytes(out2[0..8].try_into().unwrap()), 1);
    assert_eq!(u64::from_le_bytes(out2[8..16].try_into().unwrap()), 1);
}
