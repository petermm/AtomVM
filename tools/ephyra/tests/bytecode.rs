//! Properties of instructions and of processes, with modules of generated
//! bytecode that run in the interpreter.

use atomvm_ephyra::bytecode::{
    encode_receive_module, receive_cases, receive_expected, Arg, Module, ReceiveCase,
};
use atomvm_ephyra::{ffi, parse_compare_desc_prefix, CompareTerm};
use std::sync::mpsc::{channel, RecvTimeoutError};
use std::time::Duration;

/// Runs `start/0` of a module and returns its value. A process that waits
/// forever cannot be stopped, so that aborts all the tests.
fn run(beam: &[u8], other_beam: &[u8], description: String) -> CompareTerm {
    let (_done, finished) = channel::<()>();
    std::thread::spawn(move || {
        if finished.recv_timeout(Duration::from_secs(30)) == Err(RecvTimeoutError::Timeout) {
            eprintln!("the process did not exit: {description}");
            std::process::abort();
        }
    });
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_module_run(
            beam.as_ptr(),
            beam.len(),
            other_beam.as_ptr(),
            other_beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module shim failed");
    let (value, consumed) = parse_compare_desc_prefix(&out[..out_len]).expect("invalid term");
    assert_eq!(consumed, out_len);
    value
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

#[ephyra::test(gen = receive_cases())]
fn receives_match_model(case: ReceiveCase) {
    let (results, mailbox) = receive_expected(&case).unwrap();
    let mut expected: Vec<CompareTerm> = results.iter().map(|result| atom(result)).collect();
    expected.extend(mailbox.iter().map(|&m| CompareTerm::Int(m as i64)));
    expected.reverse();
    let actual = match run(&encode_receive_module(&case), &[], format!("{case:?}")) {
        CompareTerm::Nil => Vec::new(),
        CompareTerm::List(items, tail) if *tail == CompareTerm::Nil => items,
        other => panic!("not a list: {other:?}"),
    };
    assert_eq!(actual, expected, "case={case:?}");
}

/// `erlang` with `apply/2`, for a fun without arguments.
fn erlang_module() -> Vec<u8> {
    use Arg::U;
    let mut m = Module::new("erlang");
    m.function("apply", 2);
    m.op(12, &[U(0), U(1)]); // allocate
    m.op(75, &[U(0)]); // call_fun
    m.op(18, &[U(0)]); // deallocate
    m.op(19, &[]); // return
    m.encode()
}

/// Spawns a fun with the `monitor` option and returns the reason of its exit.
/// `make_fun` moves the fun to `x0`, and gets the label of a function that fails
/// unless its three arguments are 1, 2 and 3.
fn spawn_reason(make_fun: impl FnOnce(&mut Module, Arg)) -> CompareTerm {
    use Arg::{Atom, Int, U, X};
    let mut m = Module::new("m");
    let spawn_opt = m.import("erlang", "spawn_opt", 2);
    let check = m.function("check", 3);
    let bad = m.new_label();
    for i in 0..3 {
        m.op(43, &[bad, X(i), Int(i + 1)]); // is_eq_exact
    }
    m.op(64, &[Atom("ok"), X(0)]); // move
    m.op(19, &[]); // return
    m.label(bad);
    m.op(72, &[X(0)]); // badmatch
    m.function("ok", 0);
    m.op(64, &[Atom("ok"), X(0)]);
    m.op(19, &[]);
    m.function("one", 1);
    m.op(19, &[]);

    m.function("start", 0);
    m.op(12, &[U(0), U(0)]); // allocate
    make_fun(&mut m, check);
    // [monitor]
    let options = m.literal(b"\x6c\0\0\0\x01\x77\x07monitor\x6a");
    m.op(64, &[options, X(1)]);
    m.op(7, &[U(2), spawn_opt]); // call_ext
    let (next, wait) = (m.new_label(), m.new_label());
    m.label(next);
    m.op(23, &[wait, X(0)]); // loop_rec
    m.op(21, &[]); // remove_message
    m.op(18, &[U(0)]); // deallocate
    m.op(19, &[]);
    m.label(wait);
    m.op(25, &[next]); // wait
    match run(&m.encode(), &erlang_module(), "spawn".to_string()) {
        CompareTerm::Tuple(items) if items.len() == 5 && items[0] == atom("DOWN") => {
            items[4].clone()
        }
        other => panic!("not a monitor message: {other:?}"),
    }
}

/// The reason of an error, without the stacktrace.
fn error_reason(reason: CompareTerm) -> CompareTerm {
    match reason {
        CompareTerm::Tuple(mut items) if items.len() == 2 => items.swap_remove(0),
        other => panic!("not an error: {other:?}"),
    }
}

/// Spawns `fun Module:Function/Arity`.
fn spawn_external(module: &str, function: &str, arity: u8) -> CompareTerm {
    let mut encoded = vec![113];
    for name in [module, function] {
        encoded.extend([119, name.len() as u8]);
        encoded.extend(name.as_bytes());
    }
    encoded.extend([97, arity]);
    spawn_reason(|m, _| {
        let fun = m.literal(&encoded);
        m.op(64, &[fun, Arg::X(0)]);
    })
}

#[test]
fn spawn_external_funs() {
    for (module, function) in [("m", "ok"), ("erlang", "self"), ("erlang", "make_ref")] {
        let reason = spawn_external(module, function, 0);
        assert_eq!(reason, atom("normal"), "{module}:{function}/0");
    }
    for (module, function) in [("m", "missing"), ("missing", "missing")] {
        let reason = error_reason(spawn_external(module, function, 0));
        assert_eq!(reason, atom("undef"), "{module}:{function}/0");
    }
    assert_eq!(error_reason(spawn_external("m", "one", 1)), atom("badarity"));
}

#[test]
fn spawn_local_funs() {
    // The function has three arguments, the last ones are free variables
    for free in 0..=3 {
        let reason = spawn_reason(|m, check| {
            let fun = m.fun(check, 3 - free, free);
            let mut args = vec![fun, Arg::X(0), Arg::List(free)];
            args.extend((4 - free..=3).map(Arg::Int));
            m.op(171, &args); // make_fun3
        });
        if free == 3 {
            assert_eq!(reason, atom("normal"));
        } else {
            assert_eq!(error_reason(reason), atom("badarity"), "free={free}");
        }
    }
}
