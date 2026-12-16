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

    for (op, actual) in case.ops.iter().zip(results.iter()) {
        match *op {
            SchedulerOp::Create => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?} case={case:?}");
                flags.push(0);
                alive.push(true);
            }
            SchedulerOp::MakeReady(slot) => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?}");
                let flags = &mut flags[slot as usize];
                if *flags & FLAG_KILLED == 0 {
                    *flags |= FLAG_READY;
                }
            }
            SchedulerOp::Terminate(slot) => {
                assert_eq!(actual, &SchedResult::Ok(true), "op={op:?}");
                alive[slot as usize] = false;
            }
            SchedulerOp::Flags(slot) => {
                assert!(alive[slot as usize], "generator reads live slots only");
                assert_eq!(
                    actual,
                    &SchedResult::Flags(flags[slot as usize]),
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
            SchedulerOp::Terminate(0),
        ],
    };
    let results = run_ops(&case);
    assert_eq!(results[1], SchedResult::Flags(0));
    assert_eq!(results[3], SchedResult::Flags(FLAG_READY));
    assert_eq!(
        results[5],
        SchedResult::Flags(FLAG_READY),
        "make-ready is idempotent"
    );
    assert_eq!(results[6], SchedResult::Ok(true));
}
