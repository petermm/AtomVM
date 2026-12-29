//! Direct coverage for context crash reporting and lifecycle helpers.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::{ffi, parse_compare_desc_prefix, CompareTerm};
use std::sync::Mutex;

static STDIO_LOCK: Mutex<()> = Mutex::new(());

fn module_beam() -> Vec<u8> {
    let mut m = Module::new("ctxmod");
    m.function("start", 0);
    m.op(64, &[Arg::Atom("ok"), Arg::X(0)]);
    m.op(19, &[]);
    let target = m.function("target", 0);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    let raw = m.encode();
    if atomvm_ephyra::avm_no_emu() {
        atomvm_ephyra::jit::compile_host(&raw).expect("jit compile ctxmod")
    } else {
        raw
    }
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

#[derive(Debug, PartialEq, Eq)]
enum Outcome {
    Value(CompareTerm),
    Raise { class: CompareTerm, reason: CompareTerm },
}

fn parse_outcome(bytes: &[u8]) -> (Outcome, usize) {
    let status = bytes[0];
    let mut pos = 1;
    match status {
        0 => {
            let (class, n1) = parse_compare_desc_prefix(&bytes[pos..]).expect("class");
            pos += n1;
            let (reason, n2) = parse_compare_desc_prefix(&bytes[pos..]).expect("reason");
            pos += n2;
            (Outcome::Raise { class, reason }, pos)
        }
        1 => {
            let (val, n1) = parse_compare_desc_prefix(&bytes[pos..]).expect("value");
            pos += n1;
            (Outcome::Value(val), pos)
        }
        other => panic!("unexpected outcome status {other}"),
    }
}

#[test]
fn context_dump_reports_state_and_monitors() {
    let _guard = STDIO_LOCK.lock().unwrap_or_else(|e| e.into_inner());
    let beam = module_beam();
    let mut out = vec![0u8; 16384];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_context_dump_run(
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "avm_shim_context_dump_run failed");
    let dump = String::from_utf8(out[..out_len].to_vec()).expect("utf8 dump");
    let cp_prefix = "cp: #CP<module: 0, label: 0, offset: ";
    let cp_pos = dump.find(cp_prefix).unwrap_or_else(|| panic!("missing cp line:\n{dump}"));
    let cp_rest = &dump[cp_pos + cp_prefix.len()..];
    let cp_end = cp_rest.find(">\n\n").unwrap_or_else(|| panic!("missing cp end:\n{dump}"));
    let offset_str = &cp_rest[..cp_end];
    assert!(
        !offset_str.is_empty() && offset_str.chars().all(|c| c.is_ascii_digit()),
        "invalid cp offset {offset_str:?} in dump:\n{dump}"
    );
    let cp_str = format!("#CP<module: 0, label: 0, offset: {offset_str}>");
    let expected_fragments = [
        "CRASH \n======\npid: <0.1.0>\n".to_string(),
        "\nStacktrace:\nundefined\n\n".to_string(),
        format!("cp: {cp_str}\n\n"),
        format!(
            "x[0]: error\nx[1]: out_of_memory\nx[2]: []\n\nStack \n-----\n\ncatch: 3:0\n{cp_str}\n77\n"
        ),
        "\n\nMailbox\n-------\n5\n".to_string(),
        "\n\nMonitors\n--------\n\
link to <0.101.0>\n\
link (inactive) to <0.102.0>\n\
remote link to remote\n\
remote link (inactive) to remote\n\
monitor to <0.103.0> ref=11\n\
monitored by <0.104.0> ref=12\n\
monitored by <0.105.0> ref=13\n\
monitor to name (<0.106.0>) ref=14\n\
has alias ref=15\n\
monitored by resource type ephyra_dump ref=16\n"
            .to_string(),
        "\n\nContext memory info\n-------------------\n".to_string(),
        "stack_size = 3\n".to_string(),
        "message_queue_len = 1\n".to_string(),
        "\n\nGlobal memory info\n------------------\n".to_string(),
        "process_count = 2\n".to_string(),
        "ports_count = 1\n".to_string(),
        "refc_binary_count = 1\n".to_string(),
        "refc_binary_total_size = 8\n".to_string(),
        "\n\n**End Of Crash Report**\n".to_string(),
    ];
    let mut cursor = 0usize;
    for frag in &expected_fragments {
        let rel = dump[cursor..]
            .find(frag.as_str())
            .unwrap_or_else(|| panic!("missing fragment {frag:?} in dump:\n{dump}"));
        cursor += rel + frag.len();
    }
    assert!(dump.ends_with("\n\n**End Of Crash Report**\n"), "dump:\n{dump}");
}

#[test]
fn context_lifecycle_and_monitor_paths() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_context_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn context_new_allocation_failure_cleanup() {
    for fail_at in [1i32, 2, 3] {
        let mut created = false;
        let mut leaked = true;
        let mut process_id = -1i32;
        let mut last_pid = -1i32;
        let mut table_count = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_context_oom_cleanup(
                fail_at,
                &mut created,
                &mut leaked,
                &mut process_id,
                &mut last_pid,
                &mut table_count,
            )
        };
        assert!(ok, "shim failed for fail_at={fail_at}");
        assert!(!leaked, "context_new leaked for fail_at={fail_at}");
        if fail_at <= 2 {
            assert!(!created, "expected NULL ctx for fail_at={fail_at}");
            assert_eq!(process_id, 0, "fail_at={fail_at}");
            assert_eq!(last_pid, 0, "fail_at={fail_at}");
            assert_eq!(table_count, 0, "fail_at={fail_at}");
        } else {
            assert!(created, "expected ctx created for fail_at={fail_at}");
            assert_eq!(process_id, 1, "fail_at={fail_at}");
            assert_eq!(last_pid, 1, "fail_at={fail_at}");
            assert_eq!(table_count, 1, "fail_at={fail_at}");
        }
    }
}

#[test]
fn display_string_write_and_flush_failures() {
    let _guard = STDIO_LOCK.lock().unwrap_or_else(|e| e.into_inner());
    let mut out = vec![0u8; 1024];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_display_string_closed_stdout_run(
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "avm_shim_display_string_closed_stdout_run failed");
    let data = &out[..out_len];
    let (write_fail, n1) = parse_outcome(data);
    let (flush_fail, n2) = parse_outcome(&data[n1..]);
    let (post_restore, n3) = parse_outcome(&data[n1 + n2..]);
    assert_eq!(n1 + n2 + n3, data.len(), "trailing bytes");
    assert_eq!(
        write_fail,
        Outcome::Raise {
            class: atom("error"),
            reason: atom("ebadf"),
        }
    );
    assert_eq!(
        flush_fail,
        Outcome::Raise {
            class: atom("error"),
            reason: atom("ebadf"),
        }
    );
    assert_eq!(post_restore, Outcome::Value(atom("true")));
}

#[test]
fn context_oom_and_monitor_down_alias_edges() {
    assert!(unsafe { ffi::avm_shim_context_edges_run() });
}
