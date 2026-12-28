//! Direct coverage for resource, monitor and select paths in resources.c.

use atomvm_ephyra::ffi;

#[test]
fn resource_monitors_serialization_and_select() {
    assert!(unsafe { ffi::avm_shim_resources_extra_run() });
}
