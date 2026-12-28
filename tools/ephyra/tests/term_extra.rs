//! Direct coverage for term.c helpers that need a loaded module or heap.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn module_beam() -> Vec<u8> {
    let mut m = Module::new("termmod");
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    m.encode()
}

#[test]
fn term_helpers_with_loaded_module() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_term_extra_run(beam.as_ptr(), beam.len()) });
}
