//! Direct coverage for stacktrace building and raw stacktrace creation.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn module_beam() -> Vec<u8> {
    let mut m = Module::new("erlang");
    m.set_line_info(b"probe.erl", 7);
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    m.encode()
}

#[test]
fn stacktrace_line_info_and_frames() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_stacktrace_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn stacktrace_module_default_filename_frames() {
    let mut m = Module::new("erlang");
    m.set_line_info_without_filename(3);
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    let beam = m.encode();
    assert!(unsafe { ffi::avm_shim_stacktrace_extra_run(beam.as_ptr(), beam.len()) });
}
