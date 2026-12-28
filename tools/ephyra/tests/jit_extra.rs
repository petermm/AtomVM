//! Direct coverage for the JIT primitives and native interface helpers.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn module_beam() -> Vec<u8> {
    use Arg::{Atom, Int, U, X};
    let mut m = Module::new("jitmod");
    // The import order is visible to the shim.
    m.import("erlang", "abs", 1);
    m.import("erlang", "length", 1);
    m.import("erlang", "+", 2);
    m.import("erlang", "binary_part", 3);
    m.import("erlang", "is_atom", 1);
    m.import("erlang", "is_function", 2);
    m.import("erlang", "is_integer", 3);
    m.import("erlang", "self", 0);
    m.import("erlang", "atom_to_list", 1);
    m.import("jitmod", "target", 0);
    m.import("missingmod", "f", 0);

    let target = m.function("target", 0);
    m.op(64, &[Atom("ok"), X(0)]);
    m.op(19, &[]);
    let start = m.function("start", 0);
    m.op(64, &[Int(0), X(0)]);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    m.fun(target, 0, 20);
    let _nil_literal = m.literal(&[106]);
    // Make sure the start label is used.
    let _ = (start, U(0));
    m.encode()
}

#[test]
fn jit_primitives_cover_helpers() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn jit_call_fun_apply_and_timeouts() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_callable_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn jit_oom_cleanup_paths() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_oom_run(beam.as_ptr(), beam.len()) });
}
