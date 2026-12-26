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
    compare_term_values, encode_bif_calls, ffi, nif_erlang_pack, nif_probe_pack,
    parse_compare_desc_prefix, spawn_cases, BifArg, BifCall, BifCase, CompareTerm,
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
    Valid,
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
                                Request::Valid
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
                if options.request == Request::Valid && !options.monitor {
                    return Ok(CompareTerm::Pid(id));
                }
                Ok(self.spawn_result(id, options.monitor))
            }
            "erlang:spawn_opt/2" => {
                let [fun, BifArg::Term(options)] = call.args.as_slice() else {
                    return Err("badarg");
                };
                if !matches!(fun, BifArg::Fun(_)) {
                    return Err("badarg");
                }
                if !matches!(options, CompareTerm::Nil | CompareTerm::List(..)) {
                    return Err("badarg");
                }
                let options = spawn_options(options)?;
                if !self.erlang_pack || !self.erlang_apply_export {
                    return Err("undef");
                }
                let id = self.next_pid;
                self.next_pid += 1;
                if options.request == Request::Invalid {
                    return Err("badarg");
                }
                if options.request == Request::Valid && !options.monitor {
                    return Ok(CompareTerm::Pid(id));
                }
                Ok(self.spawn_result(id, options.monitor))
            }
            _ => unreachable!("unexpected call {}", call.name),
        }
    }
}

#[ephyra::test(gen = spawn_cases())]
fn spawn_opt_matches_model(case: BifCase) {
    let results = run(&case);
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
