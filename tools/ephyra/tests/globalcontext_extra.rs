//! Direct coverage for globalcontext_run, module insertion and task queues.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn startup_beam() -> Vec<u8> {
    let mut m = Module::new("startup_probe");
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let raw = m.encode();
    if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&raw).expect("jit compile startup_probe")
    } else {
        raw
    }
}

fn init_beam() -> Vec<u8> {
    let mut m = Module::new("init");
    m.function("boot", 1);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let raw = m.encode();
    if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&raw).expect("jit compile init")
    } else {
        raw
    }
}

#[test]
fn globalcontext_run_and_task_queues() {
    let startup = startup_beam();
    let init = init_beam();
    assert!(unsafe {
        ffi::avm_shim_globalcontext_extra_run(
            startup.as_ptr(),
            startup.len(),
            init.as_ptr(),
            init.len(),
        )
    });
}

#[test]
fn process_table_lock_serializes_lookup_and_destroy() {
    if atomvm_ephyra::avm_no_smp() {
        return;
    }
    assert!(unsafe { ffi::avm_shim_process_lock_run() });
}
