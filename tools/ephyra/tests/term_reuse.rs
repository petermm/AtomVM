//! Properties for `term_reuse_binary`: in-place refc reuse, fallback copies
//! for heap/const/shared refc binaries, shrink/grow, and offset-0 sub-binary
//! inputs.

use atomvm_ephyra::{
    encode_term_reuse_case, ffi, parse_compare_desc_prefix, term_reuse_cases, CompareTerm,
    TermReuseCase,
};

struct ReuseRun {
    valid: bool,
    result: Option<CompareTerm>,
    alias: Option<CompareTerm>,
    result_is_refc: bool,
    result_is_const: bool,
    result_reused: bool,
}

fn run_reuse(case: &TermReuseCase) -> ReuseRun {
    let input = encode_term_reuse_case(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_reuse_binary_run(
            input.as_ptr(),
            input.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "term_reuse shim failed: {case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;
    let valid = out[pos] != 0;
    pos += 1;
    if !valid {
        assert_eq!(pos, out.len());
        return ReuseRun {
            valid: false,
            result: None,
            alias: None,
            result_is_refc: false,
            result_is_const: false,
            result_reused: false,
        };
    }
    let (result, used) =
        parse_compare_desc_prefix(&out[pos..]).unwrap_or_else(|| panic!("bad result: {case:?}"));
    pos += used;
    let has_alias = out[pos] != 0;
    pos += 1;
    let alias = if has_alias {
        let (alias, used) =
            parse_compare_desc_prefix(&out[pos..]).unwrap_or_else(|| panic!("bad alias: {case:?}"));
        pos += used;
        Some(alias)
    } else {
        None
    };
    let result_is_refc = out[pos] != 0;
    let result_is_const = out[pos + 1] != 0;
    let result_reused = out[pos + 2] != 0;
    pos += 3;
    assert_eq!(pos, out.len(), "trailing shim output");
    ReuseRun {
        valid: true,
        result: Some(result),
        alias,
        result_is_refc,
        result_is_const,
        result_reused,
    }
}

fn expected_result_bytes(data: &[u8], new_size: usize) -> Vec<u8> {
    let mut out = vec![0u8; new_size];
    let copy = data.len().min(new_size);
    out[..copy].copy_from_slice(&data[..copy]);
    out
}

#[ephyra::test(gen = term_reuse_cases())]
fn term_reuse_binary_matches_model(case: TermReuseCase) {
    let run = run_reuse(&case);
    let term_bytes = std::mem::size_of::<usize>();
    let max_binary_size = (usize::MAX >> 3) as u64;
    if case.new_size > max_binary_size {
        assert!(!run.valid, "oversized binary must be rejected: {case:?}");
        return;
    }
    assert!(run.valid, "term reuse must succeed: {case:?}");

    let refc_min = if term_bytes == 8 { 64 } else { 32 };
    let src_len = case.data.len();
    let parent_is_refc_nonconst = match case.kind {
        0 | 3 => src_len >= refc_min,
        1 | 4 => true,
        2 | 5 | 6 | 7 => false,
        _ => unreachable!(),
    };
    let reused = parent_is_refc_nonconst && !case.alias_refcount_gt1;
    let new_size = case.new_size as usize;
    let result_bytes = expected_result_bytes(&case.data, new_size);
    assert_eq!(
        run.result,
        Some(CompareTerm::Binary(result_bytes)),
        "case={case:?}"
    );
    assert_eq!(run.result_is_refc, reused || new_size >= refc_min, "case={case:?}");
    assert!(!run.result_is_const, "case={case:?}");
    assert_eq!(run.result_reused, reused, "case={case:?}");

    if case.alias_refcount_gt1 {
        let is_sub = matches!(case.kind, 3 | 4 | 5 | 7);
        let expected_alias = if is_sub && case.trailing_bits != 0 {
            CompareTerm::Bitstring {
                bits: (src_len - 1) * 8 + case.trailing_bits as usize,
                bytes: case.data.clone(),
            }
        } else {
            CompareTerm::Binary(case.data.clone())
        };
        assert_eq!(run.alias, Some(expected_alias), "case={case:?}");
    } else {
        assert_eq!(run.alias, None, "case={case:?}");
    }
}

#[test]
fn term_reuse_binary_refc_reuses_in_place() {
    let case = TermReuseCase {
        kind: 1,
        alias_refcount_gt1: false,
        trailing_bits: 0,
        data: vec![1, 2, 3, 4, 5, 6, 7, 8],
        new_size: 12,
    };
    let run = run_reuse(&case);
    assert!(run.valid);
    assert!(run.result_reused);
    assert!(run.result_is_refc);
    assert!(!run.result_is_const);
    assert_eq!(
        run.result,
        Some(CompareTerm::Binary(vec![1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0]))
    );

    let mut shrink = case;
    shrink.new_size = 3;
    let run = run_reuse(&shrink);
    assert!(run.result_reused);
    assert_eq!(run.result, Some(CompareTerm::Binary(vec![1, 2, 3])));
}

#[test]
fn term_reuse_binary_rejects_oversized_result() {
    let case = TermReuseCase {
        kind: 1,
        alias_refcount_gt1: false,
        trailing_bits: 0,
        data: vec![1, 2, 3, 4],
        new_size: u64::MAX,
    };
    let run = run_reuse(&case);
    assert!(!run.valid);
}

#[test]
fn term_reuse_binary_never_reuses_resource_managed_binary() {
    for kind in [6u8, 7u8] {
        let case = TermReuseCase {
            kind,
            alias_refcount_gt1: false,
            trailing_bits: 0,
            data: vec![1, 2, 3, 4, 5, 6, 7, 8],
            new_size: 16,
        };
        let run = run_reuse(&case);
        assert!(run.valid, "kind={kind}");
        assert!(!run.result_reused, "kind={kind} must not reuse resource-managed binary");
        assert_eq!(
            run.result,
            Some(CompareTerm::Binary(vec![1, 2, 3, 4, 5, 6, 7, 8, 0, 0, 0, 0, 0, 0, 0, 0])),
            "kind={kind}"
        );
    }
}

#[test]
fn term_reuse_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_term_reuse_oom_sweep() }, 0);
}
