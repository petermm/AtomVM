//! Direct coverage for the ETS multimap implementation.

use atomvm_ephyra::ffi;

#[test]
fn ets_multimap_operations_and_hashes() {
    assert!(unsafe { ffi::avm_shim_ets_multimap_extra_run() });
}
