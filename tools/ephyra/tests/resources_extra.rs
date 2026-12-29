//! Direct coverage for resource, monitor and select paths in resources.c.

use atomvm_ephyra::ffi;

#[test]
fn resource_monitors_serialization_and_select() {
    assert!(unsafe { ffi::avm_shim_resources_extra_run() });
}

use atomvm_ephyra::{encode_resources_extra_ops, resources_extra_cases, ResourcesExtraCase, ResourcesExtraOp};

const SEL_BADARG: i32 = -3;
const SEL_INVALID: i32 = -1;
const SEL_STOP_CALLED: i32 = 1;
const SEL_STOP_SCHEDULED: i32 = 2;
const SEL_READ_CANCELLED: i32 = 4;
const SEL_WRITE_CANCELLED: i32 = 8;

#[derive(Clone)]
struct ResModel {
    kind: u8,
    count: u32,
    alive: bool,
}

#[derive(Clone)]
struct MonModel {
    r: usize,
    p: usize,
    alive: bool,
    ingested: bool,
    valid: bool,
}

#[derive(Clone)]
struct SelModel {
    fd_slot: u8,
    r: usize,
    read: bool,
    write: bool,
    read_has_msg: bool,
    write_has_msg: bool,
    close: bool,
}

#[ephyra::test(gen = resources_extra_cases())]
fn resources_extra_matches_model(case: ResourcesExtraCase) {
    let encoded = encode_resources_extra_ops(&case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    assert!(
        unsafe {
            ffi::avm_shim_resources_extra_fuzz_run(
                encoded.as_ptr(),
                encoded.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        },
        "resources_extra_fuzz shim failed: {case:?}"
    );
    out.truncate(out_len);

    let mut resources: Vec<ResModel> = Vec::new();
    let mut proc_alive = [true; 3];
    let mut monitors: Vec<MonModel> = Vec::new();
    let mut selects: Vec<SelModel> = Vec::new();
    let mut dtor_count: u64 = 0;
    let mut down_count: u64 = 0;
    let mut stop_count: u64 = 0;
    let mut pos = 0usize;

    let release_one = |r: usize,
                       resources: &mut [ResModel],
                       monitors: &mut [MonModel],
                       dtor_count: &mut u64| {
        resources[r].count -= 1;
        if resources[r].count == 0 {
            resources[r].alive = false;
            for m in monitors.iter_mut() {
                if m.r == r && m.alive {
                    m.alive = false;
                }
            }
            if resources[r].kind != 1 {
                *dtor_count += 1;
            }
        }
    };

    for (step, op) in case.ops.iter().enumerate() {
        match *op {
            ResourcesExtraOp::Alloc { kind } => {
                let b = out[pos];
                pos += 1;
                assert_eq!(b, 1, "step={step}");
                resources.push(ResModel {
                    kind,
                    count: 1,
                    alive: true,
                });
            }
            ResourcesExtraOp::Keep { r } => {
                resources[r as usize].count += 1;
            }
            ResourcesExtraOp::Release { r } => {
                release_one(r as usize, &mut resources, &mut monitors, &mut dtor_count);
            }
            ResourcesExtraOp::Monitor { r, p } => {
                let actual = out[pos] as i8;
                pos += 1;
                let r = r as usize;
                let p = p as usize;
                let expected = if resources[r].kind == 1 {
                    -1
                } else if p >= 3 || !proc_alive[p] {
                    1
                } else {
                    0
                };
                assert_eq!(actual, expected, "monitor step={step} case={case:?}");
                monitors.push(MonModel {
                    r,
                    p,
                    alive: expected == 0,
                    ingested: false,
                    valid: expected == 0,
                });
            }
            ResourcesExtraOp::IngestSignals { p } => {
                let p = p as usize;
                if proc_alive[p] {
                    for m in monitors.iter_mut() {
                        if m.alive && m.p == p && !m.ingested {
                            m.ingested = true;
                        }
                    }
                }
            }
            ResourcesExtraOp::Demonitor { r, mon_idx, wrong_type } => {
                let actual = out[pos] as i8;
                pos += 1;
                let r = r as usize;
                let mi = mon_idx as usize;
                let expected = if resources[r].kind == 1
                    || wrong_type
                    || !monitors[mi].valid
                    || !monitors[mi].alive
                    || monitors[mi].r != r
                {
                    -1
                } else {
                    monitors[mi].alive = false;
                    0
                };
                assert_eq!(actual, expected, "demonitor step={step} case={case:?}");
            }
            ResourcesExtraOp::DestroyProcess { p } => {
                let p = p as usize;
                if proc_alive[p] {
                    proc_alive[p] = false;
                    for m in monitors.iter_mut() {
                        if m.p == p && m.alive {
                            m.alive = false;
                            if resources[m.r].alive {
                                down_count += 1;
                            }
                        }
                    }
                }
            }
            ResourcesExtraOp::Select { r, fd_slot, kind } => {
                let actual = i32::from_le_bytes(out[pos..pos + 4].try_into().unwrap());
                pos += 4;
                let r = r as usize;
                let expected = match kind {
                    9 => SEL_BADARG,
                    8 => {
                        if let Some(idx) = selects.iter().position(|s| s.fd_slot == fd_slot && s.r == r) {
                            let s = &mut selects[idx];
                            if !s.read && !s.write {
                                selects.remove(idx);
                                if resources[r].kind != 1 {
                                    stop_count += 1;
                                }
                                release_one(r, &mut resources, &mut monitors, &mut dtor_count);
                                SEL_STOP_CALLED
                            } else {
                                s.close = true;
                                s.read = false;
                                s.write = false;
                                SEL_STOP_SCHEDULED
                            }
                        } else {
                            SEL_INVALID
                        }
                    }
                    5 | 6 | 7 => {
                        let c_read = kind == 5 || kind == 7;
                        let c_write = kind == 6 || kind == 7;
                        let mut rc = 0;
                        if let Some(s) = selects.iter_mut().find(|s| s.fd_slot == fd_slot && s.r == r) {
                            if c_read && s.read {
                                s.read = false;
                                rc |= SEL_READ_CANCELLED;
                            }
                            if c_write && s.write {
                                s.write = false;
                                rc |= SEL_WRITE_CANCELLED;
                            }
                        }
                        rc
                    }
                    0 | 1 | 2 | 3 | 4 => {
                        let set_read = matches!(kind, 0 | 2 | 3);
                        let set_write = matches!(kind, 1 | 2 | 4);
                        let has_msg = matches!(kind, 3 | 4);
                        if let Some(s) = selects.iter_mut().find(|s| s.fd_slot == fd_slot && s.r == r) {
                            if set_read {
                                s.read = true;
                                s.read_has_msg = has_msg;
                            }
                            if set_write {
                                s.write = true;
                                s.write_has_msg = has_msg;
                            }
                            s.close = false;
                        } else {
                            resources[r].count += 1;
                            selects.push(SelModel {
                                fd_slot,
                                r,
                                read: set_read,
                                write: set_write,
                                read_has_msg: set_read && has_msg,
                                write_has_msg: set_write && has_msg,
                                close: false,
                            });
                        }
                        0
                    }
                    _ => unreachable!(),
                };
                assert_eq!(actual, expected, "select step={step} op={op:?} case={case:?}");
            }
            ResourcesExtraOp::Notify { fd_slot, is_read, is_write } => {
                let actual = out[pos] != 0;
                pos += 1;
                let mut expected = false;
                if let Some(s) = selects.iter_mut().find(|s| s.fd_slot == fd_slot) {
                    if is_read && s.read {
                        if !s.read_has_msg {
                            // Notification tuple in owner's mailbox keeps a refcount on the resource.
                            resources[s.r].count += 1;
                        }
                        s.read = false;
                        s.read_has_msg = false;
                        expected = true;
                    }
                    if is_write && s.write {
                        if !s.write_has_msg {
                            resources[s.r].count += 1;
                        }
                        s.write = false;
                        s.write_has_msg = false;
                        expected = true;
                    }
                }
                assert_eq!(actual, expected, "notify step={step} case={case:?}");
            }
            ResourcesExtraOp::SweepClosed => {
                let rc = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                let wc = u64::from_le_bytes(out[pos + 8..pos + 16].try_into().unwrap());
                let ec = u64::from_le_bytes(out[pos + 16..pos + 24].try_into().unwrap());
                pos += 24;
                let mut exp_r = 0u64;
                let mut exp_w = 0u64;
                let mut exp_e = 0u64;
                let mut kept = Vec::new();
                for s in selects.drain(..) {
                    if s.close {
                        if resources[s.r].kind != 1 {
                            stop_count += 1;
                        }
                        release_one(s.r, &mut resources, &mut monitors, &mut dtor_count);
                    } else {
                        if s.read {
                            exp_r += 1;
                        }
                        if s.write {
                            exp_w += 1;
                        }
                        if s.read || s.write {
                            exp_e += 1;
                        }
                        kept.push(s);
                    }
                }
                selects = kept;
                assert_eq!((rc, wc, ec), (exp_r, exp_w, exp_e), "sweep step={step} case={case:?}");
            }
            ResourcesExtraOp::Stats => {
                let dc = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
                let dw = u64::from_le_bytes(out[pos + 8..pos + 16].try_into().unwrap());
                let sc = u64::from_le_bytes(out[pos + 16..pos + 24].try_into().unwrap());
                let refc = u64::from_le_bytes(out[pos + 24..pos + 32].try_into().unwrap());
                pos += 32;
                let exp_refc = resources.iter().filter(|r| r.alive).count() as u64;
                assert_eq!(
                    (dc, dw, sc, refc),
                    (dtor_count, down_count, stop_count, exp_refc),
                    "stats step={step} case={case:?}"
                );
            }
        }
    }
    assert_eq!(pos, out.len());
}
