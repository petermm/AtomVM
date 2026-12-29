//! Properties for `erlang:spawn_opt/2` and `erlang:spawn_opt/4` in
//! `src/libAtomVM/nifs.c`, called through the BIF shim against a model of OTP
//! option parsing and process allocation.
//!
//! The model follows AtomVM where it differs from OTP on purpose:
//! - `atomvm_heap_growth` is accepted as an extension.
//! - a missing module or function returns `undefined` instead of a pid whose
//!   process exits with `undef`.
//! - loaded `ephyra_probe` modules come from the generated AVM pack.
//! - an external fun needs the generated `erlang` module with `apply/2`, and
//!   raises `undef` without it.
//! - `{request, ...}` is AtomVM's internal spawn request option. A connection
//!   handle that is not a dist connection resource raises `badarg`; the shim
//!   provides one generated connection handle for valid requests.

use atomvm_ephyra::{
    compare_term_values, encode_bif_calls, ffi, nif_erlang_pack, nif_local_fun_pack,
    nif_probe_pack, parse_compare_desc_prefix, spawn_cases, spawn_oom_cases, BifArg, BifCall,
    BifCase, CompareTerm, SpawnOomCase,
};
use std::cmp::Ordering;

#[derive(Debug)]
enum Outcome {
    Value(CompareTerm),
    Raise { class: CompareTerm, reason: CompareTerm },
    Fail,
    FailAndRaise,
}

struct CallResult {
    outcome: Outcome,
    leaked: bool,
}

fn run(case: &BifCase) -> Vec<CallResult> {
    let ops = encode_bif_calls(case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_bif_run(
            ops.as_ptr(),
            ops.len(),
            case.ref_ticks,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "BIF shim failed for case={case:?}");
    let mut rest = &out[..out_len];
    let mut take = |len: usize| {
        let (taken, after) = rest.split_at(len);
        rest = after;
        taken.to_vec()
    };
    let take_term = |take: &mut dyn FnMut(usize) -> Vec<u8>| {
        let len = take(2);
        let len = u16::from_le_bytes([len[0], len[1]]) as usize;
        let bytes = take(len);
        parse_compare_desc_prefix(&bytes)
            .expect("invalid descriptor")
            .0
    };
    let mut results = Vec::new();
    for _ in &case.calls {
        let outcome = match take(1)[0] {
            0 => Outcome::Value(take_term(&mut take)),
            1 => Outcome::Raise {
                class: take_term(&mut take),
                reason: {
                    let _stack = take_term(&mut take);
                    take_term(&mut take)
                },
            },
            2 => Outcome::Fail,
            _ => Outcome::FailAndRaise,
        };
        let leaked = take(1)[0] != 0;
        let _args = take_term(&mut take);
        results.push(CallResult { outcome, leaked });
    }
    assert!(rest.is_empty(), "trailing bytes in shim output");
    results
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn tuple(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::Tuple(items)
}

fn proper_list(term: &CompareTerm) -> Option<Vec<CompareTerm>> {
    match term {
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => match **tail {
            CompareTerm::Nil => Some(heads.clone()),
            _ => None,
        },
        _ => None,
    }
}

fn non_negative(term: &CompareTerm) -> Option<i64> {
    match term {
        CompareTerm::Int(value) if *value >= 0 => Some(*value),
        _ => None,
    }
}

#[derive(PartialEq, Eq)]
enum Request {
    None,
    Invalid,
    Valid { remote_monitor: bool },
}

/// The value `interop_proplist_get_value` returns for `monitor`, with
/// `None` standing for the `[]` default.
fn proplist_monitor(term: &CompareTerm) -> Option<CompareTerm> {
    let mut t = term;
    loop {
        let CompareTerm::List(heads, tail) = t else {
            return None;
        };
        for head in heads {
            match head {
                CompareTerm::Atom(name) if name.as_slice() == b"monitor" => {
                    return Some(CompareTerm::Atom(b"true".to_vec()));
                }
                CompareTerm::Tuple(parts)
                    if matches!(
                        parts.as_slice(),
                        [CompareTerm::Atom(key), _] if key.as_slice() == b"monitor"
                    ) =>
                {
                    let [_, value] = parts.as_slice() else {
                        unreachable!()
                    };
                    return Some(value.clone());
                }
                _ => {}
            }
        }
        t = tail;
    }
}

fn request_has_monitor(request_opts: &CompareTerm) -> bool {
    match proplist_monitor(request_opts) {
        None | Some(CompareTerm::Nil) => false,
        Some(_) => true,
    }
}

struct SpawnOptions {
    monitor: bool,
    request: Request,
}

fn spawn_options(term: &CompareTerm) -> Result<SpawnOptions, &'static str> {
    let options = proper_list(term).ok_or("badarg")?;
    let mut monitor = false;
    let mut request = Request::None;
    let mut min_heap_size: Option<i64> = None;
    let mut max_heap_size: Option<i64> = None;
    for option in options {
        match option {
            CompareTerm::Atom(name) => match name.as_slice() {
                b"link" => {}
                b"monitor" => monitor = true,
                _ => return Err("badarg"),
            },
            CompareTerm::Tuple(parts) if parts.len() == 2 => {
                let (CompareTerm::Atom(key), value) = (&parts[0], &parts[1]) else {
                    return Err("badarg");
                };
                match key.as_slice() {
                    b"monitor" => {
                        let monitor_options = proper_list(value).ok_or("badarg")?;
                        for option in monitor_options {
                            let CompareTerm::Tuple(parts) = option else {
                                return Err("badarg");
                            };
                            let [CompareTerm::Atom(key), CompareTerm::Atom(mode)] =
                                parts.as_slice()
                            else {
                                return Err("badarg");
                            };
                            if key.as_slice() != b"alias" {
                                return Err("badarg");
                            }
                            if !matches!(
                                mode.as_slice(),
                                b"explicit_unalias" | b"demonitor" | b"reply_demonitor"
                            ) {
                                return Err("badarg");
                            }
                        }
                        monitor = true;
                    }
                    b"priority" => {
                        let CompareTerm::Atom(level) = value else {
                            return Err("badarg");
                        };
                        if !matches!(level.as_slice(), b"low" | b"normal" | b"high" | b"max") {
                            return Err("badarg");
                        }
                    }
                    b"min_heap_size" => {
                        let size = non_negative(value).ok_or("badarg")?;
                        if min_heap_size.is_none() {
                            min_heap_size = Some(size);
                        }
                    }
                    b"max_heap_size" => {
                        let size = non_negative(value).ok_or("badarg")?;
                        if max_heap_size.is_none() {
                            max_heap_size = Some(size);
                        }
                    }
                    b"fullsweep_after" | b"min_bin_vheap_size" => {
                        non_negative(value).ok_or("badarg")?;
                    }
                    b"atomvm_heap_growth" => {
                        let CompareTerm::Atom(strategy) = value else {
                            return Err("badarg");
                        };
                        if !matches!(
                            strategy.as_slice(),
                            b"bounded_free" | b"minimum" | b"fibonacci"
                        ) {
                            return Err("badarg");
                        }
                    }
                    b"message_queue_data" => {
                        let CompareTerm::Atom(mode) = value else {
                            return Err("badarg");
                        };
                        if !matches!(mode.as_slice(), b"off_heap" | b"on_heap") {
                            return Err("badarg");
                        }
                    }
                    b"async_dist" => {
                        let CompareTerm::Atom(flag) = value else {
                            return Err("badarg");
                        };
                        if !matches!(flag.as_slice(), b"true" | b"false") {
                            return Err("badarg");
                        }
                    }
                    b"request" => {
                        let CompareTerm::Tuple(parts) = value else {
                            return Err("badarg");
                        };
                        if parts.len() < 5 {
                            return Err("badarg");
                        }
                        if request == Request::None {
                            request = if matches!(parts.first(), Some(CompareTerm::DistHandle)) {
                                let remote_monitor = parts
                                    .get(4)
                                    .is_some_and(request_has_monitor);
                                Request::Valid { remote_monitor }
                            } else {
                                Request::Invalid
                            };
                        }
                    }
                    _ => return Err("badarg"),
                }
            }
            _ => return Err("badarg"),
        }
    }
    if let (Some(min), Some(max)) = (min_heap_size, max_heap_size) {
        if min > max {
            return Err("badarg");
        }
    }
    Ok(SpawnOptions { monitor, request })
}

fn has_dist_handle(term: &CompareTerm) -> bool {
    match term {
        CompareTerm::DistHandle => true,
        CompareTerm::Tuple(items) => items.iter().any(has_dist_handle),
        CompareTerm::List(heads, tail) => heads.iter().any(has_dist_handle) || has_dist_handle(tail),
        CompareTerm::Map(entries) => entries
            .iter()
            .any(|(key, value)| has_dist_handle(key) || has_dist_handle(value)),
        _ => false,
    }
}

struct State {
    probe_pack: bool,
    probe_loaded: bool,
    erlang_pack: bool,
    erlang_apply_export: bool,
    fun_pack: bool,
    dist_handle_created: bool,
    next_pid: u32,
    ref_ticks: u64,
}

impl State {
    fn new(ref_ticks: u64) -> Self {
        Self {
            probe_pack: false,
            probe_loaded: false,
            erlang_pack: false,
            erlang_apply_export: false,
            fun_pack: false,
            dist_handle_created: false,
            next_pid: 2,
            ref_ticks,
        }
    }

    fn prepare(&mut self, call: &BifCall) {
        if !self.dist_handle_created
            && call.args.iter().any(|arg| match arg {
                BifArg::Term(term) => has_dist_handle(term),
                _ => false,
            })
        {
            // erlang:setnode/3 takes a reference tick for the connection id and
            // one for the monitor of the connection process.
            self.ref_ticks += 2;
            self.dist_handle_created = true;
        }
    }

    fn spawn_result(&mut self, id: u32, monitor: bool) -> CompareTerm {
        if monitor {
            self.ref_ticks += 1;
            tuple(vec![
                CompareTerm::Pid(id),
                CompareTerm::Ref(self.ref_ticks),
            ])
        } else {
            CompareTerm::Pid(id)
        }
    }

    fn model(&mut self, call: &BifCall) -> Result<CompareTerm, &'static str> {
        match call.name.as_str() {
            "atomvm:add_avm_pack_binary/2" => {
                let [BifArg::Term(CompareTerm::Binary(bytes)), BifArg::Term(options)] =
                    call.args.as_slice()
                else {
                    return Err("badarg");
                };
                if !matches!(options, CompareTerm::Nil | CompareTerm::List(..)) {
                    return Err("badarg");
                }
                if *bytes == nif_probe_pack(false) {
                    self.probe_pack = true;
                } else if *bytes == nif_erlang_pack(true) {
                    self.erlang_pack = true;
                    self.erlang_apply_export = true;
                } else if *bytes == nif_erlang_pack(false) {
                    self.erlang_pack = true;
                } else if *bytes == nif_local_fun_pack() {
                    self.fun_pack = true;
                } else {
                    panic!("unexpected AVM pack");
                }
                Ok(atom("ok"))
            }
            "code:ensure_loaded/1" => {
                let [BifArg::Term(CompareTerm::Atom(module))] = call.args.as_slice() else {
                    return Err("badarg");
                };
                match module.as_slice() {
                    b"ephyra_probe" if self.probe_pack => {
                        self.probe_loaded = true;
                        Ok(tuple(vec![atom("module"), atom("ephyra_probe")]))
                    }
                    b"erlang" if self.erlang_pack => {
                        Ok(tuple(vec![atom("module"), atom("erlang")]))
                    }
                    b"ephyra_fun" if self.fun_pack => {
                        Ok(tuple(vec![atom("module"), atom("ephyra_fun")]))
                    }
                    _ => Ok(tuple(vec![atom("error"), atom("embedded")])),
                }
            }
            "erlang:spawn_opt/4" => {
                let [module, function, BifArg::Term(args), BifArg::Term(options)] =
                    call.args.as_slice()
                else {
                    return Err("badarg");
                };
                let (
                    BifArg::Term(CompareTerm::Atom(module)),
                    BifArg::Term(CompareTerm::Atom(function)),
                ) = (module, function)
                else {
                    return Err("badarg");
                };
                if !matches!(args, CompareTerm::Nil | CompareTerm::List(..))
                    || !matches!(options, CompareTerm::Nil | CompareTerm::List(..))
                {
                    return Err("badarg");
                }
                let options = spawn_options(options)?;
                let Some(args) = proper_list(args) else {
                    return Err("badarg");
                };
                let id = self.next_pid;
                self.next_pid += 1;
                let module_ok = module.as_slice() == b"ephyra_probe"
                    && (self.probe_loaded || self.probe_pack);
                if module_ok && self.probe_pack {
                    self.probe_loaded = true;
                }
                if !module_ok || function.as_slice() != b"probe" || args.len() != 1 {
                    return Ok(atom("undefined"));
                }
                if options.request == Request::Invalid {
                    return Err("badarg");
                }
                if let Request::Valid { remote_monitor } = options.request {
                    if !options.monitor {
                        if remote_monitor {
                            self.ref_ticks += 1;
                        }
                        return Ok(CompareTerm::Pid(id));
                    }
                }
                Ok(self.spawn_result(id, options.monitor))
            }
            "erlang:spawn_opt/2" => {
                let [fun, BifArg::Term(options)] = call.args.as_slice() else {
                    return Err("badarg");
                };
                if !matches!(options, CompareTerm::Nil | CompareTerm::List(..)) {
                    return Err("badarg");
                }
                let options = spawn_options(options)?;
                let uses_apply = match fun {
                    BifArg::Fun(_) => true,
                    BifArg::LocalFun {
                        module,
                        index,
                        free,
                    } if module.as_slice() == b"ephyra_fun" => match (*index, free.len()) {
                        (0, 1) | (2, 0) => false,
                        (1, 1) => true,
                        _ => return Err("badarg"),
                    },
                    BifArg::UnresolvedFun { .. } => return Err("badarg"),
                    _ => return Err("badarg"),
                };
                if uses_apply && (!self.erlang_pack || !self.erlang_apply_export) {
                    return Err("undef");
                }
                let id = self.next_pid;
                self.next_pid += 1;
                if options.request == Request::Invalid {
                    return Err("badarg");
                }
                if let Request::Valid { remote_monitor } = options.request {
                    if !options.monitor {
                        if remote_monitor {
                            self.ref_ticks += 1;
                        }
                        return Ok(CompareTerm::Pid(id));
                    }
                }
                Ok(self.spawn_result(id, options.monitor))
            }
            _ => unreachable!("unexpected call {}", call.name),
        }
    }
}

fn check(case: &BifCase) {
    let results = run(case);
    let mut state = State::new(case.ref_ticks);
    let mut expected = Vec::new();
    for call in &case.calls {
        state.prepare(call);
        expected.push(state.model(call));
    }
    for (call, (result, expected)) in case.calls.iter().zip(results.into_iter().zip(expected)) {
        assert!(!result.leaked, "memory not freed, call={call:?}");
        match (result.outcome, expected) {
            (Outcome::Value(actual), Ok(expected)) => assert!(
                compare_term_values(&actual, &expected, true) == Ordering::Equal,
                "call={call:?}, got {actual:?}, expected {expected:?}"
            ),
            (
                Outcome::Raise {
                    class,
                    reason,
                },
                Err(reason_name),
            ) => {
                assert!(
                    compare_term_values(&class, &atom("error"), true) == Ordering::Equal
                        && compare_term_values(&reason, &atom(reason_name), true)
                            == Ordering::Equal,
                    "call={call:?}, raised {class:?}:{reason:?}, expected error:{reason_name}"
                );
            }
            (actual, expected) => panic!(
                "call={call:?}, got {actual:?}, expected {expected:?}"
            ),
        }
    }
}

#[ephyra::test(gen = spawn_cases())]
fn spawn_opt_matches_model(case: BifCase) {
    check(&case);
}

fn list(items: Vec<CompareTerm>) -> CompareTerm {
    CompareTerm::List(items, Box::new(CompareTerm::Nil))
}

fn probe_pack_calls() -> Vec<BifCall> {
    let options = list(vec![CompareTerm::Tuple(vec![atom("name"), atom("pack")])]);
    vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(nif_probe_pack(false))),
                BifArg::Term(options),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
    ]
}

fn spawn_request_call(request_opts: CompareTerm, mut outer_options: Vec<CompareTerm>) -> BifCall {
    let request = CompareTerm::Tuple(vec![
        atom("request"),
        CompareTerm::Tuple(vec![
            CompareTerm::DistHandle,
            CompareTerm::ExternalRef,
            CompareTerm::ExternalPid,
            CompareTerm::Pid(1),
            request_opts,
        ]),
    ]);
    let mut options = vec![request];
    options.append(&mut outer_options);
    BifCall::new(
        "erlang:spawn_opt/4",
        vec![
            BifArg::atom(b"ephyra_probe"),
            BifArg::atom(b"probe"),
            BifArg::Term(list(vec![CompareTerm::Int(1)])),
            BifArg::Term(list(options)),
        ],
    )
}

#[test]
fn spawn_request_monitor_uses_dist_monitor() {
    for request_opts in [
        list(vec![atom("monitor")]),
        list(vec![CompareTerm::Tuple(vec![atom("monitor"), atom("true")])]),
    ] {
        let mut calls = probe_pack_calls();
        calls.push(spawn_request_call(request_opts, Vec::new()));
        // The remote monitor takes a reference tick before a local spawn monitor.
        calls.push(spawn_request_call(CompareTerm::Nil, vec![atom("monitor")]));
        check(&BifCase { ref_ticks: 0, calls });
    }
    // A nil monitor value in the request options does not create a monitor.
    let mut calls = probe_pack_calls();
    let nil_monitor = list(vec![CompareTerm::Tuple(vec![
        atom("monitor"),
        CompareTerm::Nil,
    ])]);
    calls.push(spawn_request_call(nil_monitor, Vec::new()));
    calls.push(spawn_request_call(CompareTerm::Nil, vec![atom("monitor")]));
    check(&BifCase { ref_ticks: 0, calls });
    // An outer monitor returns the local spawn monitor tuple and skips dist_monitor.
    let mut calls = probe_pack_calls();
    calls.push(spawn_request_call(list(vec![atom("monitor")]), vec![atom("monitor")]));
    check(&BifCase { ref_ticks: 0, calls });
}

#[test]
fn spawn_monitor_out_of_memory_when_heap_cannot_grow() {
    let mut calls = probe_pack_calls();
    let mut call = BifCall::new(
        "erlang:spawn_opt/4",
        vec![
            BifArg::atom(b"ephyra_probe"),
            BifArg::atom(b"probe"),
            BifArg::Term(list(vec![CompareTerm::Int(1)])),
            BifArg::Term(list(vec![atom("monitor")])),
        ],
    );
    call.deny_growth = true;
    calls.push(call);
    calls.push(BifCall::new(
        "erlang:process_info/2",
        vec![BifArg::Term(CompareTerm::Pid(1)), BifArg::atom(b"links")],
    ));
    calls.push(BifCall::new(
        "erlang:process_info/2",
        vec![BifArg::Term(CompareTerm::Pid(1)), BifArg::atom(b"monitored_by")],
    ));
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert!(!results[0].leaked);
    assert!(!results[1].leaked);
    match &results[0].outcome {
        Outcome::Value(val) => assert_eq!(val, &atom("ok")),
        other => panic!("expected ok from add_avm_pack_binary, got {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Value(val) => {
            assert_eq!(val, &CompareTerm::Tuple(vec![atom("module"), atom("ephyra_probe")]))
        }
        other => panic!("expected loaded module from ensure_loaded, got {other:?}"),
    }
    let result = &results[2];
    assert!(!result.leaked);
    match &result.outcome {
        Outcome::Raise { class, reason } => {
            assert_eq!(
                compare_term_values(class, &atom("error"), true),
                Ordering::Equal
            );
            assert_eq!(
                compare_term_values(reason, &atom("out_of_memory"), true),
                Ordering::Equal
            );
        }
        other => panic!("expected out_of_memory, got {other:?}"),
    }
    assert!(!results[3].leaked);
    match &results[3].outcome {
        Outcome::Value(val) => {
            assert_eq!(val, &CompareTerm::Tuple(vec![atom("links"), CompareTerm::Nil]))
        }
        other => panic!("expected links info, got {other:?}"),
    }
    assert!(!results[4].leaked);
    match &results[4].outcome {
        Outcome::Value(val) => {
            assert_eq!(val, &CompareTerm::Tuple(vec![atom("monitored_by"), CompareTerm::Nil]))
        }
        other => panic!("expected monitored_by info, got {other:?}"),
    }
}

fn local_fun_pack_calls() -> Vec<BifCall> {
    let options = list(vec![CompareTerm::Tuple(vec![
        atom("name"),
        atom("funpack"),
    ])]);
    vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(nif_local_fun_pack())),
                BifArg::Term(options),
            ],
        ),
        BifCall::new("code:ensure_loaded/1", vec![BifArg::atom(b"ephyra_fun")]),
    ]
}

#[test]
fn spawn_opt_local_fun_paths() {
    let mut calls = local_fun_pack_calls();
    // Fun 0 is a 0-arity closure with one freeze variable.
    calls.push(BifCall::new(
        "erlang:spawn_opt/2",
        vec![
            BifArg::LocalFun {
                module: b"ephyra_fun".to_vec(),
                index: 0,
                free: vec![CompareTerm::Int(42)],
            },
            BifArg::Term(CompareTerm::Nil),
        ],
    ));
    // Fun 2 has no freeze variables.
    calls.push(BifCall::new(
        "erlang:spawn_opt/2",
        vec![
            BifArg::LocalFun {
                module: b"ephyra_fun".to_vec(),
                index: 2,
                free: vec![],
            },
            BifArg::Term(list(vec![atom("monitor")])),
        ],
    ));
    // Fun 1 has arity 1 and one freeze variable, so it goes through
    // erlang:apply/2 and needs the erlang module with apply/2.
    let erlang_options = list(vec![CompareTerm::Tuple(vec![
        atom("name"),
        atom("erlang"),
    ])]);
    calls.push(BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(nif_erlang_pack(true))),
            BifArg::Term(erlang_options),
        ],
    ));
    calls.push(BifCall::new(
        "code:ensure_loaded/1",
        vec![BifArg::atom(b"erlang")],
    ));
    calls.push(BifCall::new(
        "erlang:spawn_opt/2",
        vec![
            BifArg::LocalFun {
                module: b"ephyra_fun".to_vec(),
                index: 1,
                free: vec![CompareTerm::Int(7)],
            },
            BifArg::Term(CompareTerm::Nil),
        ],
    ));
    check(&BifCase { ref_ticks: 0, calls });
}

#[test]
fn spawn_opt_unresolved_local_fun_raises_badarg() {
    check(&BifCase {
        ref_ticks: 0,
        calls: vec![BifCall::new(
            "erlang:spawn_opt/2",
            vec![
                BifArg::UnresolvedFun {
                    module: b"ephyra_fun".to_vec(),
                    index: 0,
                    arity: 0,
                },
                BifArg::Term(CompareTerm::Nil),
            ],
        )],
    });
}


fn exact_equal(a: &CompareTerm, b: &CompareTerm) -> bool {
    compare_term_values(a, b, true) == Ordering::Equal
}

fn assert_setup_ok(results: &[CallResult]) {
    assert_eq!(results.len(), 4, "expected 2 setup + spawn + process_info");
    assert!(!results[0].leaked && !results[1].leaked);
    match &results[0].outcome {
        Outcome::Value(v) => assert!(
            exact_equal(v, &atom("ok")),
            "add_avm_pack_binary setup: {v:?}"
        ),
        other => panic!("add_avm_pack_binary setup failed: {other:?}"),
    }
    match &results[1].outcome {
        Outcome::Value(v) => assert!(
            exact_equal(v, &tuple(vec![atom("module"), atom("ephyra_fun")])),
            "ensure_loaded setup: {v:?}"
        ),
        other => panic!("ensure_loaded setup failed: {other:?}"),
    }
}

fn check_spawn_oom_case(
    link: bool,
    monitor: bool,
    monitor_alias: bool,
    bad_monitor_opt: bool,
    min_heap_size: u16,
    fail_at: u16,
) {
    let mut opts = Vec::new();
    if link {
        opts.push(atom("link"));
    }
    if monitor_alias {
        opts.push(tuple(vec![
            atom("monitor"),
            list(vec![tuple(vec![atom("alias"), atom("reply_demonitor")])]),
        ]));
    } else if bad_monitor_opt {
        opts.push(tuple(vec![atom("monitor"), list(vec![atom("bad")])]));
    } else if monitor {
        opts.push(atom("monitor"));
    }
    if min_heap_size > 0 {
        opts.push(tuple(vec![
            atom("min_heap_size"),
            CompareTerm::Int(min_heap_size as i64),
        ]));
    }
    let opts_term = if opts.is_empty() {
        CompareTerm::Nil
    } else {
        list(opts)
    };
    let mut calls = local_fun_pack_calls();
    let mut call = BifCall::new(
        "erlang:spawn_opt/2",
        vec![
            BifArg::LocalFun {
                module: b"ephyra_fun".to_vec(),
                index: 0,
                free: vec![CompareTerm::Int(42)],
            },
            BifArg::Term(opts_term.clone()),
        ],
    );
    call.malloc_fail_at = fail_at;
    calls.push(call);
    calls.push(BifCall::new(
        "erlang:process_info/2",
        vec![
            BifArg::Term(CompareTerm::Pid(1)),
            BifArg::Term(list(vec![atom("links")])),
        ],
    ));
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert_setup_ok(&results);
    assert!(
        results.iter().all(|r| !r.leaked),
        "link={link} mon={monitor} alias={monitor_alias} bad={bad_monitor_opt} min_heap={min_heap_size} fail_at={fail_at} leaked"
    );

    // validate_spawn_options calls parse_monitor_opts before context_new_spawning.
    // context_new_spawning performs 2 allocations; do_spawn performs:
    //   2 * link + is_alias + 4 * monitor (new_monitor, self_monitor, 2 GC allocs for result tuple).
    let do_spawn_mallocs = 2 * (link as u16) + (monitor_alias as u16) + 4 * (monitor as u16);
    let total_mallocs = 2 + do_spawn_mallocs;
    let spawn_outcome = &results[2].outcome;
    let links_outcome = &results[3].outcome;
    let empty_links = list(vec![tuple(vec![atom("links"), CompareTerm::Nil])]);
    let ctx_desc = format!(
        "link={link} mon={monitor} alias={monitor_alias} bad={bad_monitor_opt} min_heap={min_heap_size} fail_at={fail_at} total={total_mallocs}"
    );
    if bad_monitor_opt {
        assert!(
            matches!(spawn_outcome, Outcome::Raise { class, reason } if exact_equal(class, &atom("error")) && exact_equal(reason, &atom("badarg"))),
            "{ctx_desc}: expected error:badarg, got {spawn_outcome:?}"
        );
        assert!(
            matches!(links_outcome, Outcome::Value(v) if exact_equal(v, &empty_links)),
            "{ctx_desc}: expected empty links, got {links_outcome:?}"
        );
    } else if fail_at <= total_mallocs {
        assert!(
            matches!(spawn_outcome, Outcome::Raise { class, reason } if exact_equal(class, &atom("error")) && exact_equal(reason, &atom("out_of_memory"))),
            "{ctx_desc}: expected error:out_of_memory, got {spawn_outcome:?}"
        );
        assert!(
            matches!(links_outcome, Outcome::Value(v) if exact_equal(v, &empty_links)),
            "{ctx_desc}: expected empty links, got {links_outcome:?}"
        );
    } else {
        let expected_spawn = if monitor {
            tuple(vec![CompareTerm::Pid(2), CompareTerm::Ref(1)])
        } else {
            CompareTerm::Pid(2)
        };
        assert!(
            matches!(spawn_outcome, Outcome::Value(v) if exact_equal(v, &expected_spawn)),
            "{ctx_desc}: expected {expected_spawn:?}, got {spawn_outcome:?}"
        );
        let expected_links = if link {
            list(vec![tuple(vec![atom("links"), list(vec![CompareTerm::Pid(2)])])])
        } else {
            empty_links
        };
        assert!(
            matches!(links_outcome, Outcome::Value(v) if exact_equal(v, &expected_links)),
            "{ctx_desc}: expected {expected_links:?}, got {links_outcome:?}"
        );
    }
}

#[test]
fn spawn_opt_monitor_and_link_allocation_failures() {
    let configs = [
        (true, false, false, false),
        (false, true, false, false),
        (false, true, false, true),
        (false, true, true, false),
        (true, true, false, false),
    ];
    for (link, monitor, alias, bad) in configs {
        for fail_at in 1..=14u16 {
            check_spawn_oom_case(link, monitor, alias, bad, 0, fail_at);
        }
    }
}

#[ephyra::test(gen = spawn_oom_cases())]
fn spawn_opt_oom_matches_model(case: SpawnOomCase) {
    check_spawn_oom_case(
        case.link,
        case.monitor,
        case.monitor_alias,
        case.bad_monitor_opt,
        case.min_heap_size,
        case.fail_at,
    );
}

#[ephyra::test(gen = spawn_cases())]
fn spawn_opt_sets_child_links_monitors_and_heap(case: BifCase) {
    // Only inspect cases that do a single successful spawn_opt call with known options.
    let ops = encode_bif_calls(&case);
    let mut out = vec![0u8; 1 << 18];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_spawn_inspect_run(
            ops.as_ptr(),
            ops.len(),
            case.ref_ticks,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "spawn_inspect shim failed for case={case:?}");
    let mut rest = &out[..out_len];
    let mut take = |len: usize| {
        let (taken, after) = rest.split_at(len);
        rest = after;
        taken.to_vec()
    };
    let take_term = |take: &mut dyn FnMut(usize) -> Vec<u8>| {
        let len = take(2);
        let len = u16::from_le_bytes([len[0], len[1]]) as usize;
        let bytes = take(len);
        parse_compare_desc_prefix(&bytes)
            .expect("invalid descriptor")
            .0
    };
    let mut state = State::new(case.ref_ticks);
    let mut expected_children: Vec<(bool, bool, bool)> = Vec::new(); // (link, monitor, has_min_heap)
    for call in &case.calls {
        let _outcome = match take(1)[0] {
            0 => Outcome::Value(take_term(&mut take)),
            1 => Outcome::Raise {
                class: take_term(&mut take),
                reason: {
                    let _stack = take_term(&mut take);
                    take_term(&mut take)
                },
            },
            2 => Outcome::Fail,
            _ => Outcome::FailAndRaise,
        };
        let _leaked = take(1)[0];
        let _args = take_term(&mut take);
        state.prepare(call);
        let exp = state.model(call);
        if exp.is_ok() && matches!(call.name.as_str(), "erlang:spawn_opt/2" | "erlang:spawn_opt/4") {
            let opt_idx = if call.name == "erlang:spawn_opt/2" { 1 } else { 3 };
            if let Some(BifArg::Term(opts_term)) = call.args.get(opt_idx) {
                if let Ok(opts) = spawn_options(opts_term) {
                    if let Ok(CompareTerm::Pid(_)) | Ok(CompareTerm::Tuple(_)) = exp {
                        let opt_items = proper_list(opts_term).unwrap_or_default();
                        let link = opt_items.iter().any(|item| *item == atom("link"));
                        let min_heap = opt_items.iter().any(|item| {
                            matches!(item, CompareTerm::Tuple(p) if p.len() == 2 && p[0] == atom("min_heap_size"))
                        });
                        expected_children.push((link, opts.monitor, min_heap));
                    }
                }
            }
        }
    }
    let child_count = take(1)[0] as usize;
    assert_eq!(child_count, expected_children.len(), "child_count mismatch for case={case:?}");
    for (ci, &(exp_link, exp_mon, exp_min_heap)) in expected_children.iter().enumerate() {
        let _pid = u64::from_le_bytes(take(8).try_into().unwrap());
        let has_min_heap = take(1)[0] != 0;
        let _min_heap_size = u64::from_le_bytes(take(8).try_into().unwrap());
        let caller_linked = take(1)[0] != 0;
        let child_linked = take(1)[0] != 0;
        let caller_monitors = take(1)[0] != 0;
        let child_monitored_by = take(1)[0] != 0;
        assert_eq!(caller_linked, exp_link, "child={ci} caller_linked case={case:?}");
        assert_eq!(child_linked, exp_link, "child={ci} child_linked case={case:?}");
        assert_eq!(caller_monitors, exp_mon, "child={ci} caller_monitors case={case:?}");
        assert_eq!(child_monitored_by, exp_mon, "child={ci} child_monitored_by case={case:?}");
        if exp_min_heap {
            assert!(has_min_heap, "child={ci} expected min_heap_size set");
        }
    }
    let _alias_count = take(1)[0];
    assert!(rest.is_empty(), "trailing bytes in spawn_inspect output");
}

#[ephyra::test(gen = atomvm_ephyra::spawn4_oom_cases())]
fn spawn_opt4_oom_matches_model(case: atomvm_ephyra::Spawn4OomCase) {
    let mut opts = Vec::new();
    if case.link {
        opts.push(atom("link"));
    }
    if case.monitor_alias {
        opts.push(tuple(vec![
            atom("monitor"),
            list(vec![tuple(vec![atom("alias"), atom("reply_demonitor")])]),
        ]));
    } else if case.monitor {
        opts.push(atom("monitor"));
    }
    if case.min_heap_size > 0 {
        opts.push(tuple(vec![
            atom("min_heap_size"),
            CompareTerm::Int(case.min_heap_size as i64),
        ]));
    }
    if case.remote_monitor {
        opts.push(tuple(vec![
            atom("request"),
            tuple(vec![
                CompareTerm::DistHandle,
                CompareTerm::ExternalRef,
                CompareTerm::ExternalPid,
                CompareTerm::Pid(1),
                list(vec![atom("monitor")]),
            ]),
        ]));
    }
    let opts_term = if opts.is_empty() {
        CompareTerm::Nil
    } else {
        list(opts)
    };
    let bin = if case.arg_has_refc {
        CompareTerm::Binary(vec![0x5Au8; 72])
    } else {
        CompareTerm::Binary(vec![1, 2, 3, 4])
    };
    let args_term = list(vec![tuple(vec![CompareTerm::Int(7), bin])]);
    let mut calls = vec![
        BifCall::new(
            "atomvm:add_avm_pack_binary/2",
            vec![
                BifArg::Term(CompareTerm::Binary(nif_probe_pack(false))),
                BifArg::Term(CompareTerm::Nil),
            ],
        ),
        BifCall::new(
            "code:ensure_loaded/1",
            vec![BifArg::atom(b"ephyra_probe")],
        ),
    ];
    let mut spawn_call = BifCall::new(
        "erlang:spawn_opt/4",
        vec![
            BifArg::atom(b"ephyra_probe"),
            BifArg::atom(b"probe"),
            BifArg::Term(args_term),
            BifArg::Term(opts_term),
        ],
    );
    spawn_call.malloc_fail_at = case.fail_at;
    calls.push(spawn_call);
    calls.push(BifCall::new(
        "erlang:process_info/2",
        vec![
            BifArg::Term(CompareTerm::Pid(1)),
            BifArg::Term(list(vec![atom("links")])),
        ],
    ));
    let results = run(&BifCase { ref_ticks: 0, calls });
    assert!(
        results.iter().all(|r| !r.leaked),
        "spawn_opt/4 leaked memory for case={case:?}"
    );
    let empty_links = list(vec![tuple(vec![atom("links"), CompareTerm::Nil])]);
    match &results[2].outcome {
        Outcome::Raise { class, reason } => {
            assert!(
                exact_equal(class, &atom("error")) && exact_equal(reason, &atom("out_of_memory")),
                "unexpected raise {class:?}:{reason:?} case={case:?}"
            );
            assert!(
                matches!(&results[3].outcome, Outcome::Value(v) if exact_equal(v, &empty_links)),
                "expected links rolled back on OOM for case={case:?}, got {:?}",
                results[3].outcome
            );
        }
        Outcome::Value(v) => {
            if case.monitor {
                assert!(
                    matches!(v, CompareTerm::Tuple(p) if p.len() == 2 && matches!(p[0], CompareTerm::Pid(2)) && matches!(p[1], CompareTerm::Ref(_))),
                    "expected {{Pid, Ref}}, got {v:?}"
                );
            } else {
                assert!(exact_equal(v, &CompareTerm::Pid(2)), "expected Pid(2), got {v:?}");
            }
            let exp_links = if case.link {
                list(vec![tuple(vec![atom("links"), list(vec![CompareTerm::Pid(2)])])])
            } else {
                empty_links
            };
            assert!(
                matches!(&results[3].outcome, Outcome::Value(lv) if exact_equal(lv, &exp_links)),
                "links mismatch after spawn_opt/4 success: {:?} vs {exp_links:?}",
                results[3].outcome
            );
        }
        other => panic!("unexpected outcome {other:?} for case={case:?}"),
    }
}
