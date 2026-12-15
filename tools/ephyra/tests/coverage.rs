//! Smoke test for clang C coverage read in-process by Ephyra.

#![cfg(feature = "coverage")]

use atomvm_ephyra::ffi;

#[test]
fn c_coverage_snapshot_sees_atomvm_functions() {
    assert!(ephyra::coverage::available());
    let functions = ephyra::coverage::Functions::get();
    assert!(
        functions
            .all()
            .iter()
            .any(|f| f.name.contains("bitstring_copy_bits_from")),
        "AtomVM's C functions must be present in the binary's coverage data"
    );

    let before = ephyra::coverage::snapshot().expect("coverage snapshot");
    let mut dst = [0u8; 2];
    let src = [0xffu8; 2];
    unsafe {
        ffi::avm_shim_bitstring_copy_bits_from(dst.as_mut_ptr(), src.as_ptr(), 0, 8);
    }
    let after = ephyra::coverage::snapshot().expect("coverage snapshot");
    let delta = before.delta(&after);
    assert!(
        functions
            .reached(&delta)
            .any(|f| f.name.contains("bitstring_copy_bits_from")),
        "the copy must increment the C function's counters"
    );
}
