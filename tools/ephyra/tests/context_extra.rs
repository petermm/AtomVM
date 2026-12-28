//! Direct coverage for context crash reporting and lifecycle helpers.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn module_beam() -> Vec<u8> {
    let mut m = Module::new("ctxmod");
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    m.encode()
}

#[test]
fn context_dump_reports_state_and_monitors() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_context_dump_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn context_lifecycle_and_monitor_paths() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_context_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn context_new_allocation_failure_cleanup() {
    assert!(unsafe { ffi::avm_shim_context_oom_cleanup() });
}

#[test]
fn display_string_write_and_flush_failures() {
    assert!(unsafe { ffi::avm_shim_display_string_closed_stdout_run() });
}

#[test]
fn context_oom_and_monitor_down_alias_edges() {
    assert!(unsafe { ffi::avm_shim_context_edges_run() });
}
