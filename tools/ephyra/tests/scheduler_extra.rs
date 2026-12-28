//! Direct coverage for scheduler_run and native process signal handling.

use atomvm_ephyra::ffi;

#[test]
fn scheduler_native_signal_and_run_paths() {
    assert!(unsafe { ffi::avm_shim_scheduler_extra_run() });
}

#[test]
fn scheduler_wakes_waiting_thread_for_mailbox_message() {
    assert!(unsafe { ffi::avm_shim_scheduler_wakeup_run() });
}

#[test]
fn scheduler_runs_ready_processes_on_multiple_threads() {
    assert!(unsafe { ffi::avm_shim_scheduler_smp_run() });
}
