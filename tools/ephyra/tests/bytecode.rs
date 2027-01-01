//! Properties of instructions and of processes, with modules of generated
//! bytecode that run in the interpreter.

use atomvm_ephyra::bytecode::{
    encode_external_fun, encode_fun_call_module, encode_receive_module, fun_call_cases,
    fun_call_expected, receive_cases, receive_expected, Arg, FunCallCase, Module, ReceiveCase,
};
use atomvm_ephyra::bytecode::binary::{
    binary_cases, binary_expected, encode_binary_module, BinaryCase,
};
use atomvm_ephyra::bytecode::calls::{
    calls_cases, calls_expected, encode_calls_module, CallsCase,
};
use atomvm_ephyra::bytecode::data::{data_cases, data_expected, encode_data_module, DataCase};
use atomvm_ephyra::bytecode::records::{
    corrupt_records_cases, encode_corrupt_records_module, encode_record_modules, record_cases,
    record_expected, CorruptRecordsCase, RecordCase,
};
use atomvm_ephyra::{ffi, jit, parse_compare_desc_prefix, CompareTerm};
use std::sync::mpsc::{channel, RecvTimeoutError};
use std::time::Duration;

/// Runs `start/0` of a module and returns its value.
fn run(beam: &[u8], other_beam: &[u8], description: String) -> CompareTerm {
    let desc = run_desc(beam, other_beam, description);
    let (value, consumed) = parse_compare_desc_prefix(&desc).expect("invalid term");
    assert_eq!(consumed, desc.len());
    value
}

/// Runs `start/0` of a module in the interpreter and then as native code, and
/// returns the descriptor of its value, that must be the same. The module must
/// compile for every target.
fn run_desc(beam: &[u8], other_beam: &[u8], description: String) -> Vec<u8> {
    if atomvm_ephyra::avm_no_jit() {
        return run_module(beam, other_beam, &description);
    }
    let native = compile(beam, &description);
    let other_native = match other_beam {
        [] => Some(Vec::new()),
        _ => compile(other_beam, &description),
    };
    if atomvm_ephyra::avm_no_emu() {
        let native = native.expect("no host JIT target for AVM_NO_EMU");
        let other_native = other_native.expect("no host JIT target for AVM_NO_EMU");
        return run_module(&native, &other_native, &description);
    }
    let interpreted = run_module(beam, other_beam, &description);
    if let (Some(native), Some(other_native)) = (native, other_native) {
        let result = run_module(&native, &other_native, &description);
        assert_eq!(result, interpreted, "native code (left), interpreter (right), {description}");
    }
    interpreted
}

/// Compiles a module for every target, and returns the one that can run here.
fn compile(beam: &[u8], description: &str) -> Option<Vec<u8>> {
    let mut native = None;
    for (target, compiled) in jit::TARGETS.iter().zip(jit::compile(beam)) {
        match compiled {
            Ok(module) if Some(*target) == jit::HOST_TARGET => native = Some(module),
            Ok(_) => {}
            Err(error) => panic!("failed to compile for {target}: {error}, {description}"),
        }
    }
    native
}

/// Runs `start/0` of a module and returns the descriptor of its value. A
/// process that waits forever cannot be stopped, so that aborts all the tests.
fn run_module(beam: &[u8], other_beam: &[u8], description: &str) -> Vec<u8> {
    try_run_module(beam, other_beam, description).expect("module shim failed")
}

/// Returns `None` if a module is not valid.
fn try_run_module(beam: &[u8], other_beam: &[u8], description: &str) -> Option<Vec<u8>> {
    let (_done, finished) = channel::<()>();
    let desc_clone = description.to_string();
    std::thread::spawn(move || {
        if finished.recv_timeout(Duration::from_secs(30)) == Err(RecvTimeoutError::Timeout) {
            eprintln!("the process did not exit: {desc_clone}");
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
    out.truncate(out_len);
    ok.then_some(out)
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

#[ephyra::test(gen = fun_call_cases())]
fn fun_calls_match_model(case: FunCallCase) {
    let actual = run(&encode_fun_call_module(&case), &[], format!("{case:?}"));
    assert_eq!(actual, fun_call_expected(&case), "case={case:?}");
}

#[ephyra::test(gen = data_cases())]
fn data_instructions_match_model(case: DataCase) {
    let actual = run(&encode_data_module(&case), &[], format!("{case:?}"));
    let expected = data_expected(&case).unwrap();
    let (CompareTerm::Tuple(actual), CompareTerm::Tuple(expected)) = (&actual, &expected) else {
        panic!("not a tuple: {actual:?}");
    };
    assert_eq!(actual.len(), expected.len());
    // X and then Y registers
    for (i, (actual, expected)) in actual.iter().zip(expected).enumerate() {
        assert_eq!(actual, expected, "register={i} case={case:?}");
    }
}

#[ephyra::test(gen = record_cases())]
fn record_instructions_match_model(case: RecordCase) {
    let [beam, other_beam] = encode_record_modules(&case);
    let actual = run(&beam, &other_beam, format!("{case:?}"));
    let expected = record_expected(&case).unwrap();
    let (CompareTerm::Tuple(actual), CompareTerm::Tuple(expected)) = (&actual, &expected) else {
        panic!("not a tuple: {actual:?}");
    };
    assert_eq!(actual.len(), expected.len());
    // X and then Y registers
    for (i, (actual, expected)) in actual.iter().zip(expected).enumerate() {
        assert_eq!(actual, expected, "register={i} case={case:?}");
    }
}

/// The loader must reject a corrupt table of records, or else its records must
/// be safe to use.
#[ephyra::test(gen = corrupt_records_cases())]
fn corrupt_records_are_rejected_or_safe(case: CorruptRecordsCase) {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    let beam = encode_corrupt_records_module(&case).unwrap();
    let loaded = try_run_module(&beam, &[], &format!("{case:?}")).is_some();
    if case.len.is_some() || case.more_records > 0 {
        assert!(!loaded, "the table is truncated: case={case:?}");
    }
}

#[ephyra::test(gen = binary_cases())]
fn binary_instructions_match_model(case: BinaryCase) {
    let actual = run_desc(&encode_binary_module(&case), &[], format!("{case:?}"));
    let expected = binary_expected(&case);
    assert_eq!(actual, expected, "case={case:?}");
}

#[ephyra::test(gen = calls_cases())]
fn calls_match_model(case: CallsCase) {
    let actual = run(&encode_calls_module(&case), &[], format!("{case:?}"));
    assert_eq!(actual, calls_expected(&case), "case={case:?}");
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
        m.op(43, &[bad, X(i), Int(i as i64 + 1)]); // is_eq_exact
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
        CompareTerm::Tuple(items) if items.len() == 5 => {
            assert_eq!(items[0], atom("DOWN"));
            assert!(matches!(items[1], CompareTerm::Ref(_)), "bad monitor ref: {:?}", items[1]);
            assert_eq!(items[2], atom("process"));
            assert!(matches!(items[3], CompareTerm::Pid(_)), "bad monitor pid: {:?}", items[3]);
            items[4].clone()
        }
        other => panic!("not a monitor message: {other:?}"),
    }
}

/// The reason of an error, after validating its stacktrace list.
fn error_reason(reason: CompareTerm) -> CompareTerm {
    match reason {
        CompareTerm::Tuple(mut items) if items.len() == 2 => {
            let stack = items.pop().unwrap();
            match stack {
                CompareTerm::Nil => {}
                CompareTerm::List(frames, tail) => {
                    assert_eq!(*tail, CompareTerm::Nil, "improper stacktrace: {frames:?}");
                    for frame in &frames {
                        match frame {
                            CompareTerm::Tuple(parts) => {
                                assert!(
                                    matches!(parts.len(), 3 | 4),
                                    "bad stacktrace frame: {frame:?}"
                                );
                                assert!(
                                    matches!(parts[0], CompareTerm::Atom(_))
                                        && matches!(parts[1], CompareTerm::Atom(_)),
                                    "bad MFA in stacktrace frame: {frame:?}"
                                );
                            }
                            other => panic!("non-tuple stacktrace frame: {other:?}"),
                        }
                    }
                }
                other => panic!("invalid stacktrace: {other:?}"),
            }
            items.pop().unwrap()
        }
        other => panic!("not an error: {other:?}"),
    }
}

/// `{badarity, {Fun, []}}`
fn badarity(fun: Vec<CompareTerm>) -> CompareTerm {
    let call = CompareTerm::Tuple(vec![CompareTerm::Tuple(fun), CompareTerm::Nil]);
    CompareTerm::Tuple(vec![atom("badarity"), call])
}

/// Spawns `fun Module:Function/Arity`.
fn spawn_external(module: &str, function: &str, arity: u8) -> CompareTerm {
    spawn_reason(|m, _| {
        let fun = m.literal(&encode_external_fun(module, function, arity));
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
    for (module, function) in [("m", "one"), ("erlang", "is_tuple"), ("missing", "missing")] {
        let fun = vec![atom("ext_fun"), atom(module), atom(function), CompareTerm::Int(1)];
        let reason = error_reason(spawn_external(module, function, 1));
        assert_eq!(reason, badarity(fun), "{module}:{function}/1");
    }
}

#[test]
fn spawn_local_funs() {
    // The function has three arguments, the last ones are free variables
    for free in 0..=3 {
        let reason = spawn_reason(|m, check| {
            let fun = m.fun(check, 3 - free, free);
            let mut args = vec![fun, Arg::X(0), Arg::List(free)];
            args.extend((4 - free as i64..=3).map(Arg::Int));
            m.op(16, &[Arg::U(3 + free), Arg::U(0)]); // test_heap
            m.op(171, &args); // make_fun3
        });
        if free == 3 {
            assert_eq!(reason, atom("normal"));
        } else {
            let mut fun = vec![atom("local_fun"), atom("m"), CompareTerm::Int(0)];
            fun.extend((4 - free..=3).map(|value| CompareTerm::Int(value as i64)));
            assert_eq!(error_reason(reason), badarity(fun), "free={free}");
        }
    }
}

fn run_module_with_strategy(
    beam: &[u8],
    other_beam: &[u8],
    strategy: u8,
    description: &str,
) -> Vec<u8> {
    let (_done, finished) = channel::<()>();
    let desc_clone = description.to_string();
    std::thread::spawn(move || {
        if finished.recv_timeout(Duration::from_secs(30)) == Err(RecvTimeoutError::Timeout) {
            eprintln!("the process did not exit: {desc_clone}");
            std::process::abort();
        }
    });
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0;
    let ok = unsafe {
        ffi::avm_shim_module_run_with_strategy(
            beam.as_ptr(),
            beam.len(),
            other_beam.as_ptr(),
            other_beam.len(),
            strategy,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module shim (strategy={strategy}) failed: {description}");
    out.truncate(out_len);
    out
}

fn run_desc_with_strategy(
    beam: &[u8],
    other_beam: &[u8],
    strategy: u8,
    description: String,
) -> Vec<u8> {
    if atomvm_ephyra::avm_no_jit() {
        return run_module_with_strategy(beam, other_beam, strategy, &description);
    }
    let native = compile(beam, &description);
    let other_native = match other_beam {
        [] => Some(Vec::new()),
        _ => compile(other_beam, &description),
    };
    if atomvm_ephyra::avm_no_emu() {
        let native = native.expect("no host JIT target for AVM_NO_EMU");
        let other_native = other_native.expect("no host JIT target for AVM_NO_EMU");
        return run_module_with_strategy(&native, &other_native, strategy, &description);
    }
    let interpreted = run_module_with_strategy(beam, other_beam, strategy, &description);
    if let (Some(native), Some(other_native)) = (native, other_native) {
        let result = run_module_with_strategy(&native, &other_native, strategy, &description);
        assert_eq!(
            result, interpreted,
            "native (left) vs interp (right) strategy={strategy}, {description}"
        );
    }
    interpreted
}

#[ephyra::test(gen = atomvm_ephyra::bytecode::exceptions::exception_cases())]
fn exceptions_match_model(case: atomvm_ephyra::bytecode::exceptions::ExceptionCase) {
    use atomvm_ephyra::bytecode::exceptions::{
        encode_exception_module, exception_expected, normalize_catch_stacktrace,
    };
    let beam = encode_exception_module(&case);
    let desc = run_desc_with_strategy(&beam, &[], case.strategy, format!("{case:?}"));
    let (value, consumed) = parse_compare_desc_prefix(&desc).expect("invalid exception term");
    assert_eq!(consumed, desc.len());
    let actual = normalize_catch_stacktrace(value);
    let expected = exception_expected(&case);
    assert_eq!(actual, expected, "case={case:?}");
}

#[test]
fn heap_growth_strategies_match_across_interpreter_and_jit() {
    use atomvm_ephyra::bytecode::exceptions::{
        encode_exception_module, exception_expected, normalize_catch_stacktrace, ExceptionCase,
        ExceptionHandler, ExceptionTrigger,
    };
    let case = ExceptionCase {
        strategy: 0,
        outer: ExceptionHandler::TryCatch { re_raise: 0 },
        inner: Some(ExceptionHandler::TryCatch { re_raise: 2 }),
        in_helper_call: true,
        with_line_info: true,
        trigger: ExceptionTrigger::Badmatch(42),
    };
    let exc_beam = encode_exception_module(&case);
    let exc_expected = exception_expected(&case);
    for strategy in 0u8..=2 {
        let desc = run_desc_with_strategy(&exc_beam, &[], strategy, format!("exc strategy={strategy}"));
        let (val, used) = parse_compare_desc_prefix(&desc).unwrap();
        assert_eq!(used, desc.len());
        assert_eq!(normalize_catch_stacktrace(val), exc_expected, "strategy={strategy}");
    }
}
