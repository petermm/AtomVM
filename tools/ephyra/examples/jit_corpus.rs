//! Generates an `EVC1` bytecode replay corpus for a given JIT target (or
//! `"interpreter"`). Expected outputs are computed on the host runtime via
//! `avm_shim_module_run`; each module is then compiled for `EPHYRA_JIT_TARGET`
//! with `jit_precompile` (optionally with DWARF info when `EPHYRA_JIT_DWARF=1`).
//!
//! Environment variables:
//! - `EPHYRA_JIT_TARGET`: target string (e.g. `aarch64`, `x86_64`, `arm32`,
//!   `armv6m`, `armv6m+thumb2`, `riscv32`, `riscv64`, `xtensa`, or `interpreter`)
//! - `EPHYRA_JIT_CORPUS_OUT`: output `.evc` path
//! - `EPHYRA_JIT_DWARF`: set to `1` to emit DWARF debug info (default `0`)
//! - `EPHYRA_JIT_CASES`: cases per bytecode suite (default `25`)

use atomvm_ephyra::bytecode::binary::{binary_cases, encode_binary_module};
use atomvm_ephyra::bytecode::calls::{calls_cases, encode_calls_module};
use atomvm_ephyra::bytecode::data::{data_cases, encode_data_module};
use atomvm_ephyra::bytecode::exceptions::{encode_exception_module, exception_cases};
use atomvm_ephyra::bytecode::{
    encode_fun_call_module, encode_receive_module, fun_call_cases, receive_cases,
};
use atomvm_ephyra::{avm_no_emu, ffi, jit};
use ephyra::{Gen, Source};
use std::env;
use std::fs;
use std::path::PathBuf;

fn run_expected(beam: &[u8]) -> Option<Vec<u8>> {
    let mut out = vec![0u8; 32768];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_run(
            beam.as_ptr(),
            beam.len(),
            std::ptr::null(),
            0,
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    if !ok {
        return None;
    }
    out.truncate(out_len);
    Some(out)
}

fn collect<T>(
    suite_id: u64,
    target_count: usize,
    generator: impl Gen<Value = T>,
    mut encode: impl FnMut(&T) -> Vec<u8>,
    target: &str,
    dwarf: bool,
    entries: &mut Vec<(Vec<u8>, Vec<u8>)>,
) {
    let mut kept = 0usize;
    let mut attempt = 0u64;
    while kept < target_count && attempt < (target_count as u64) * 20 {
        let size = 1 + (attempt as usize % 32);
        let seed = 0xB17C0DE0_00000000u64 ^ (suite_id << 32) ^ attempt;
        let case = generator.generate(&mut Source::new(seed, size));
        attempt += 1;
        let raw_beam = encode(&case);
        let host_beam = if avm_no_emu() {
            match jit::compile_host(&raw_beam) {
                Ok(b) => b,
                Err(_) => continue,
            }
        } else {
            raw_beam.clone()
        };
        let Some(expected) = run_expected(&host_beam) else {
            continue;
        };
        let packed_beam = if target == "interpreter" {
            raw_beam
        } else {
            jit::compile_for(target, dwarf, &raw_beam).unwrap_or_else(|err| {
                panic!("jit_precompile failed for target={target} dwarf={dwarf} suite={suite_id} attempt={attempt}: {err}")
            })
        };
        let mut input = Vec::with_capacity(8 + packed_beam.len());
        input.extend_from_slice(&(packed_beam.len() as u32).to_le_bytes());
        input.extend_from_slice(&packed_beam);
        input.extend_from_slice(&0u32.to_le_bytes()); // empty other_beam
        entries.push((input, expected));
        kept += 1;
    }
    assert!(
        kept > 0,
        "suite {suite_id} produced 0 valid cases for target={target}"
    );
}

fn main() {
    let target = env::var("EPHYRA_JIT_TARGET").expect("set EPHYRA_JIT_TARGET");
    let out_path = PathBuf::from(env::var("EPHYRA_JIT_CORPUS_OUT").expect("set EPHYRA_JIT_CORPUS_OUT"));
    let dwarf = env::var("EPHYRA_JIT_DWARF").is_ok_and(|v| v == "1" || v.eq_ignore_ascii_case("true"));
    let per_suite: usize = env::var("EPHYRA_JIT_CASES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(25);

    let mut entries: Vec<(Vec<u8>, Vec<u8>)> = Vec::new();
    collect(1, per_suite, receive_cases(), encode_receive_module, &target, dwarf, &mut entries);
    collect(2, per_suite, fun_call_cases(), encode_fun_call_module, &target, dwarf, &mut entries);
    collect(3, per_suite, data_cases(), encode_data_module, &target, dwarf, &mut entries);
    collect(4, per_suite, binary_cases(), |case| {
        if target == "interpreter" {
            let mut portable = case.clone();
            portable.resolve_native_endian();
            encode_binary_module(&portable)
        } else {
            encode_binary_module(case)
        }
    }, &target, dwarf, &mut entries);
    collect(5, per_suite, calls_cases(), encode_calls_module, &target, dwarf, &mut entries);
    collect(
        6,
        per_suite,
        exception_cases(),
        encode_exception_module,
        &target,
        dwarf,
        &mut entries,
    );

    let mut corpus = Vec::new();
    corpus.extend_from_slice(b"EVC1");
    corpus.extend_from_slice(&1u32.to_le_bytes()); // 1 suite
    let suite_name = b"module_run";
    corpus.extend_from_slice(&(suite_name.len() as u16).to_le_bytes());
    corpus.extend_from_slice(suite_name);
    corpus.extend_from_slice(&(entries.len() as u32).to_le_bytes());
    for (input, expected) in &entries {
        corpus.extend_from_slice(&(input.len() as u32).to_le_bytes());
        corpus.extend_from_slice(input);
        corpus.extend_from_slice(&(expected.len() as u32).to_le_bytes());
        corpus.extend_from_slice(expected);
    }

    if let Some(parent) = out_path.parent() {
        fs::create_dir_all(parent).expect("create output parent dir");
    }
    fs::write(&out_path, &corpus).expect("write EVC1 corpus");
    eprintln!(
        "wrote {} cases ({} bytes) for target={target} dwarf={dwarf} to {}",
        entries.len(),
        corpus.len(),
        out_path.display()
    );
}
