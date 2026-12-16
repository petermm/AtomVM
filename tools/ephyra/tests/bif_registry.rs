//! Properties for the BIF registry lookup (`bif_registry_get_handler` in
//! `src/libAtomVM/bif.c`), backed by the gperf word set generated from
//! `src/libAtomVM/bifs.gperf`.
//!
//! The model is the name list parsed from that same gperf source at
//! compile time (shared with the generator via the library), so adding a
//! BIF to the registry automatically extends both sides.

use atomvm_ephyra::{bif_lookup_cases, ffi, registered_bif_names, BifLookupCase};
use std::collections::HashSet;

#[ephyra::test(gen = bif_lookup_cases())]
fn bif_registry_lookup_matches_model(case: BifLookupCase) {
    let registered: HashSet<&str> = registered_bif_names().iter().map(|s| s.as_str()).collect();
    assert!(!registered.is_empty(), "gperf parse must find entries");
    for name in &case.names {
        let expected = std::str::from_utf8(name)
            .map(|s| registered.contains(s))
            .unwrap_or(false);
        let actual = unsafe { ffi::avm_shim_bif_registry_has(name.as_ptr(), name.len()) };
        assert_eq!(actual, expected, "name={name:?} case={case:?}");
    }
}

#[test]
fn bif_registry_spot_checks() {
    for known in [b"erlang:self/0".as_slice(), b"erlang:node/0".as_slice()] {
        assert!(
            unsafe { ffi::avm_shim_bif_registry_has(known.as_ptr(), known.len()) },
            "expected {known:?} to be registered"
        );
    }
    for unknown in [
        b"erlang:self/1".as_slice(),
        b"erlang:bogus_function/2".as_slice(),
        b"lists:reverse/1".as_slice(),
        b"".as_slice(),
        b"erlang:length/1 ".as_slice(),
    ] {
        assert!(
            !unsafe { ffi::avm_shim_bif_registry_has(unknown.as_ptr(), unknown.len()) },
            "expected {unknown:?} to be unregistered"
        );
    }
}
