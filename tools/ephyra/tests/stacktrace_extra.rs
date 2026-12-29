//! Direct coverage for stacktrace building and raw stacktrace creation.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::{ffi, parse_compare_desc_prefix, CompareTerm};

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

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn list(items: Vec<CompareTerm>) -> CompareTerm {
    if items.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(items, Box::new(CompareTerm::Nil))
    }
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

fn loc(file: &[u8], line: i64) -> CompareTerm {
    list(vec![
        tuple(vec![atom("file"), list(file.iter().map(|&b| CompareTerm::Int(b as i64)).collect())]),
        tuple(vec![atom("line"), CompareTerm::Int(line)]),
    ])
}

fn verify_stacktrace_beam(beam: &[u8], expected_file: &[u8], expected_line: i64, uses_default_filename: bool) {
    let mut out = vec![0u8; 65536];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_stacktrace_extra_run(
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "avm_shim_stacktrace_extra_run failed");
    let data = &out[..out_len];
    let mut pos = 0usize;
    let read_u8 = |pos: &mut usize| {
        let v = data[*pos];
        *pos += 1;
        v
    };
    let read_u64le = |pos: &mut usize| {
        let v = u64::from_le_bytes(data[*pos..*pos + 8].try_into().unwrap());
        *pos += 8;
        v
    };
    let read_term = |pos: &mut usize| {
        let (t, n) = parse_compare_desc_prefix(&data[*pos..]).expect("valid term");
        *pos += n;
        t
    };

    let has_line_chunk = read_u8(&mut pos) != 0;
    let found_line = read_u8(&mut pos) != 0;
    let line_offset = read_u64le(&mut pos);
    assert!(has_line_chunk);
    assert!(found_line);

    let raw_live_arity = read_u8(&mut pos);
    let raw_live_is_error = read_u8(&mut pos) != 0;
    let err_atom_is_error = read_u8(&mut pos) != 0;
    assert_eq!(raw_live_arity, 6);
    assert!(raw_live_is_error);
    assert!(err_atom_is_error);
    let built_live = read_term(&mut pos);
    let frame_loc = loc(expected_file, expected_line);
    let expected_live = list(vec![
        tuple(vec![
            atom("erlang"),
            atom("target"),
            list(vec![CompareTerm::Int(0), CompareTerm::Int(1)]),
            frame_loc.clone(),
        ]),
        tuple(vec![
            atom("erlang"),
            atom("start"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
        tuple(vec![
            atom("erlang"),
            atom("undefined"),
            CompareTerm::Int(0),
            CompareTerm::Nil,
        ]),
        tuple(vec![
            atom("erlang"),
            atom("start"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
    ]);
    assert_eq!(built_live, expected_live, "line_offset={line_offset}");

    let raw_high_arity = read_u8(&mut pos);
    assert_eq!(raw_high_arity, 6);
    let built_high_arity = read_term(&mut pos);
    let expected_high_arity = list(vec![
        tuple(vec![
            atom("erlang"),
            atom("target"),
            CompareTerm::Int(40),
            frame_loc.clone(),
        ]),
        tuple(vec![
            atom("erlang"),
            atom("start"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
    ]);
    assert_eq!(built_high_arity, expected_high_arity);

    let raw_prebuilt_arity = read_u8(&mut pos);
    let raw_prebuilt_zero = read_u8(&mut pos) != 0;
    assert_eq!(raw_prebuilt_arity, 6);
    assert!(raw_prebuilt_zero);
    let built_prebuilt = read_term(&mut pos);
    assert_eq!(built_prebuilt, list(vec![CompareTerm::Int(1)]));

    let built_synth = read_term(&mut pos);
    let expected_synth = list(vec![
        tuple(vec![
            atom("erlang"),
            atom("missing_fn"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
        tuple(vec![
            atom("erlang"),
            atom("abs"),
            CompareTerm::Int(1),
            CompareTerm::Nil,
        ]),
        tuple(vec![
            atom("erlang"),
            atom("open_port"),
            CompareTerm::Int(2),
            CompareTerm::Nil,
        ]),
        tuple(vec![
            atom("other"),
            atom("abs"),
            list(vec![CompareTerm::Int(2), CompareTerm::Int(1)]),
            CompareTerm::Nil,
        ]),
        tuple(vec![
            atom("erlang"),
            atom("start"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
        tuple(vec![
            atom("erlang"),
            atom("start"),
            CompareTerm::Int(0),
            frame_loc.clone(),
        ]),
    ]);
    assert_eq!(built_synth, expected_synth);

    assert_eq!(read_term(&mut pos), atom("out_of_memory"));
    assert_eq!(read_term(&mut pos), atom("undefined"));
    assert_eq!(read_term(&mut pos), list(vec![CompareTerm::Int(1)]));

    let expected_oom_frame = list(vec![tuple(vec![
        atom("erlang"),
        atom("start"),
        CompareTerm::Int(0),
        frame_loc,
    ])]);
    let _ = uses_default_filename;
    for fail_at in 1..=4 {
        let same_as_input = read_u8(&mut pos) != 0;
        let leaked = read_u8(&mut pos) != 0;
        let ret = read_term(&mut pos);
        assert!(!leaked, "stacktrace_build leaked at fail_at={fail_at}");
        if fail_at == 1 {
            assert!(same_as_input, "fail_at={fail_at} expected raw input returned, got {ret:?}");
        } else if fail_at == 2 || fail_at == 3 {
            assert!(!same_as_input, "fail_at={fail_at} expected out_of_memory, got raw");
            assert_eq!(ret, atom("out_of_memory"), "fail_at={fail_at}");
        } else {
            assert!(!same_as_input, "fail_at={fail_at} expected built frame, got raw");
            assert_eq!(ret, expected_oom_frame, "fail_at={fail_at}");
        }
    }

    assert_eq!(read_term(&mut pos), atom("out_of_memory"));

    // All 5 raw_ctx OOM calls: prebuilt_oom, raw_oom, cp_fail, catch_fail, cur_fail.
    for label in ["prebuilt_oom", "raw_oom", "cp_fail", "catch_fail", "cur_fail"] {
        let leaked = read_u8(&mut pos) != 0;
        let ret = read_term(&mut pos);
        let reason = read_term(&mut pos);
        assert!(!leaked, "{label} leaked");
        assert_eq!(ret, atom("error"), "{label}");
        assert_eq!(reason, atom("badarg"), "{label}");
    }

    assert_eq!(pos, data.len(), "trailing bytes in stacktrace shim output");
}

#[test]
fn stacktrace_line_info_and_frames() {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    let beam = module_beam();
    verify_stacktrace_beam(&beam, b"probe.erl", 7, false);
}

#[test]
fn stacktrace_module_default_filename_frames() {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    let mut m = Module::new("erlang");
    m.set_line_info_without_filename(3);
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    let beam = m.encode();
    verify_stacktrace_beam(&beam, b"erlang.erl", 3, true);
}
