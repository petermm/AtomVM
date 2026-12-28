//! Direct coverage for scheduler_run and native process signal handling.

use atomvm_ephyra::ffi;

#[test]
fn scheduler_native_signal_and_run_paths() {
    assert!(unsafe { ffi::avm_shim_scheduler_extra_run() });
}
