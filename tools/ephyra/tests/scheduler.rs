//! Properties for scheduler lifecycle flag transitions in
//! `src/libAtomVM/scheduler.c` over fresh process contexts.
//!
//! `scheduler_signal_message` (make-ready) sets the Ready flag unless the
//! context is Killed or Spawning; `scheduler_terminate` sets Killed and
//! frees non-leader contexts, after which the slot is dead. The model
//! tracks the flag word per slot (other bits are never set by these paths
//! from a fresh context).

use atomvm_ephyra::{encode_scheduler_ops, ffi, scheduler_cases, SchedulerCase, SchedulerOp};

const FLAG_READY: u64 = 8;
const FLAG_KILLED: u64 = 16;

#[derive(Debug, PartialEq)]
enum SchedResult {
    Ok(bool),
    Flags(u64),
    Queue(Vec<u8>),
}

fn run_ops(case: &SchedulerCase) -> Vec<SchedResult> {
    let ops = encode_scheduler_ops(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_scheduler_run(
            ops.as_ptr(),
            ops.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "scheduler shim failed for case={case:?}");
    out.truncate(out_len);

    let mut pos = 0usize;
    let mut results = Vec::with_capacity(case.ops.len());
    for op in &case.ops {
        let result = match op {
            SchedulerOp::Flags(_) => {
                let v = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                SchedResult::Flags(v)
            }
            SchedulerOp::ReadyQueue => {
                let count = out[pos] as usize;
                pos += 1;
                let slots = out[pos..pos + count].to_vec();
                pos += count;
                SchedResult::Queue(slots)
            }
            _ => {
                let v = out[pos] != 0;
                pos += 1;
                SchedResult::Ok(v)
            }
        };
        results.push(result);
    }
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    results
}

#[ephyra::test(gen = scheduler_cases())]
fn scheduler_lifecycle_matches_model(case: SchedulerCase) {
    let results = run_ops(&case);
    let mut flags: Vec<u64> = Vec::new();
    let mut alive: Vec<bool> = Vec::new();
    let mut is_leader: Vec<bool> = Vec::new();
    let mut ready_queue: Vec<u8> = Vec::new();

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match *op {
            SchedulerOp::Create => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?} case={case:?}");
                flags.push(0);
                alive.push(true);
                is_leader.push(false);
            }
            SchedulerOp::CreateLeader => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?} case={case:?}");
                flags.push(0);
                alive.push(true);
                is_leader.push(true);
            }
            SchedulerOp::MakeReady(slot) => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?}");
                let f = &mut flags[slot as usize];
                if *f & FLAG_KILLED == 0 {
                    *f |= FLAG_READY;
                    ready_queue.retain(|&s| s != slot);
                    ready_queue.push(slot);
                }
            }
            SchedulerOp::Terminate(slot) => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?}");
                flags[slot as usize] |= FLAG_KILLED;
                ready_queue.retain(|&s| s != slot);
                if !is_leader[slot as usize] {
                    alive[slot as usize] = false;
                }
            }
            SchedulerOp::Flags(slot) => {
                assert!(alive[slot as usize], "generator reads live slots only");
                assert_eq!(
                    actual,
                    &SchedResult::Flags(flags[slot as usize]),
                    "op={op:?} case={case:?}"
                );
            }
            SchedulerOp::ReadyQueue => {
                assert_eq!(
                    actual,
                    &SchedResult::Queue(ready_queue.clone()),
                    "op={op:?} case={case:?}"
                );
            }
        }
    }
}

#[test]
fn scheduler_flag_transitions() {
    let case = SchedulerCase {
        ops: vec![
            SchedulerOp::Create,
            SchedulerOp::Flags(0),
            SchedulerOp::MakeReady(0),
            SchedulerOp::Flags(0),
            SchedulerOp::MakeReady(0),
            SchedulerOp::Flags(0),
            SchedulerOp::ReadyQueue,
            SchedulerOp::Terminate(0),
            SchedulerOp::ReadyQueue,
            // Leader stays alive with FLAG_KILLED set so MakeReady is rejected.
            SchedulerOp::CreateLeader,
            SchedulerOp::MakeReady(1),
            SchedulerOp::ReadyQueue,
            SchedulerOp::Terminate(1),
            SchedulerOp::Flags(1),
            SchedulerOp::MakeReady(1),
            SchedulerOp::Flags(1),
            SchedulerOp::ReadyQueue,
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[0], SchedResult::Ok(true));
    assert_eq!(results[1], SchedResult::Flags(0));
    assert_eq!(results[2], SchedResult::Ok(true));
    assert_eq!(results[3], SchedResult::Flags(FLAG_READY));
    assert_eq!(results[4], SchedResult::Ok(true));
    assert_eq!(
        results[5],
        SchedResult::Flags(FLAG_READY),
        "make-ready is idempotent"
    );
    assert_eq!(results[6], SchedResult::Queue(vec![0]));
    assert_eq!(results[7], SchedResult::Ok(true));
    assert_eq!(results[8], SchedResult::Queue(vec![]));
    assert_eq!(results[9], SchedResult::Ok(true));
    assert_eq!(results[10], SchedResult::Ok(true));
    assert_eq!(results[11], SchedResult::Queue(vec![1]));
    assert_eq!(results[12], SchedResult::Ok(true));
    assert_eq!(results[13], SchedResult::Flags(FLAG_READY | FLAG_KILLED));
    assert_eq!(results[14], SchedResult::Ok(true));
    assert_eq!(results[15], SchedResult::Flags(FLAG_READY | FLAG_KILLED));
    assert_eq!(results[16], SchedResult::Queue(vec![]));
}

#[ephyra::test(gen = atomvm_ephyra::scheduler_ext_cases())]
fn scheduler_full_lifecycle_matches_model(case: atomvm_ephyra::SchedulerExtCase) {
    use atomvm_ephyra::SchedulerExtOp;
    const F_RUNNING: u64 = 4;
    const F_SPAWNING: u64 = 128;
    let encoded = atomvm_ephyra::encode_scheduler_ext_ops(&case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_scheduler_ext_run(
                encoded.as_ptr(),
                encoded.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "scheduler_ext shim failed: {case:?}"
    );
    out.truncate(out_len);

    let mut flags: Vec<u64> = Vec::new();
    let mut alive: Vec<bool> = Vec::new();
    let mut leader: Vec<bool> = Vec::new();
    let mut ready: Vec<u8> = Vec::new();
    let mut pos = 0usize;

    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            SchedulerExtOp::Create => {
                assert_eq!(out[pos], 1, "step={step}");
                pos += 1;
                flags.push(0);
                alive.push(true);
                leader.push(false);
            }
            SchedulerExtOp::CreateLeader => {
                assert_eq!(out[pos], 1, "step={step}");
                pos += 1;
                flags.push(0);
                alive.push(true);
                leader.push(true);
            }
            SchedulerExtOp::CreateSpawning => {
                assert_eq!(out[pos], 1, "step={step}");
                pos += 1;
                flags.push(F_SPAWNING);
                alive.push(true);
                leader.push(false);
            }
            SchedulerExtOp::InitReady(s) => {
                let idx = s as usize;
                flags[idx] &= !F_SPAWNING;
                if flags[idx] & FLAG_KILLED == 0 {
                    flags[idx] |= FLAG_READY;
                    ready.retain(|&x| x != s);
                    ready.push(s);
                }
            }
            SchedulerExtOp::MakeReady(s) => {
                let idx = s as usize;
                if flags[idx] & (FLAG_KILLED | F_SPAWNING) == 0 {
                    flags[idx] |= FLAG_READY;
                    ready.retain(|&x| x != s);
                    ready.push(s);
                }
            }
            SchedulerExtOp::RunOnce => {
                let actual = out[pos];
                pos += 1;
                let rpos = ready
                    .iter()
                    .position(|&x| flags[x as usize] & F_RUNNING == 0)
                    .expect("runnable");
                let chosen = ready.remove(rpos);
                flags[chosen as usize] = (flags[chosen as usize] & !FLAG_READY) | F_RUNNING;
                assert_eq!(actual, chosen, "run_once step={step} case={case:?}");
            }
            SchedulerExtOp::Next(s) => {
                let actual = out[pos];
                pos += 1;
                ready.retain(|&x| x != s);
                ready.push(s);
                flags[s as usize] &= !F_RUNNING;
                let rpos = ready
                    .iter()
                    .position(|&x| flags[x as usize] & F_RUNNING == 0)
                    .expect("runnable");
                let chosen = ready.remove(rpos);
                flags[chosen as usize] = (flags[chosen as usize] & !FLAG_READY) | F_RUNNING;
                assert_eq!(actual, chosen, "next step={step} case={case:?}");
            }
            SchedulerExtOp::Wait(s) => {
                let actual = out[pos];
                pos += 1;
                flags[s as usize] &= !F_RUNNING;
                let rpos = ready
                    .iter()
                    .position(|&x| flags[x as usize] & F_RUNNING == 0)
                    .expect("runnable");
                let chosen = ready.remove(rpos);
                flags[chosen as usize] = (flags[chosen as usize] & !FLAG_READY) | F_RUNNING;
                assert_eq!(actual, chosen, "wait step={step} case={case:?}");
            }
            SchedulerExtOp::Terminate(s) => {
                let idx = s as usize;
                flags[idx] |= FLAG_KILLED;
                ready.retain(|&x| x != s);
                if !leader[idx] {
                    alive[idx] = false;
                }
            }
            SchedulerExtOp::Flags(s) => {
                let actual = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                pos += 8;
                assert_eq!(actual, flags[s as usize], "flags step={step} case={case:?}");
            }
            SchedulerExtOp::ReadyQueue => {
                let cnt = out[pos] as usize;
                pos += 1;
                let actual = out[pos..pos + cnt].to_vec();
                pos += cnt;
                assert_eq!(actual, ready, "ready_queue step={step} case={case:?}");
            }
        }
    }
    assert_eq!(pos, out.len());
}

#[test]
fn scheduler_stop_all_returns_null() {
    assert!(unsafe { ffi::avm_shim_scheduler_stop_all_run() });
}
