//! Compiles modules to native code with `jit_precompile`, in an Erlang VM.

use std::cell::RefCell;
use std::io::{Read, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::sync::atomic::{AtomicU32, Ordering};

/// Every target that modules can be precompiled for.
pub const TARGETS: [&str; 11] = [
    "aarch64",
    "x86_64",
    "arm32",
    "armv6m",
    "armv6m+thumb2",
    "armv6m+thumb2+float32",
    "riscv32",
    "riscv64",
    "wasm32",
    "xtensa",
    "xtensa+float32",
];

/// The target whose code can run in the tests, if any.
pub const HOST_TARGET: Option<&str> = if cfg!(target_arch = "aarch64") {
    Some("aarch64")
} else if cfg!(target_arch = "x86_64") {
    Some("x86_64")
} else {
    None
};

struct Compiler {
    child: Child,
    // Closed first, so that the VM exits
    stdin: Option<ChildStdin>,
    stdout: ChildStdout,
    target_count: usize,
}

impl Compiler {
    fn start(targets: &[&str], dwarf: bool) -> Self {
        static COUNT: AtomicU32 = AtomicU32::new(0);
        let count = COUNT.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("ephyra-jit-{}-{count}", std::process::id()));
        let mut child = Command::new("erl")
            .args(["-noinput", "-pa", env!("EPHYRA_JIT_BEAMS"), "-s", "ephyra_jit", "-extra"])
            .arg(dir)
            .arg(if dwarf { "dwarf" } else { "nodwarf" })
            .args(targets)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("failed to start erl");
        let stdin = child.stdin.take();
        let stdout = child.stdout.take().unwrap();
        Compiler {
            child,
            stdin,
            stdout,
            target_count: targets.len(),
        }
    }

    fn compile(&mut self, beam: &[u8]) -> std::io::Result<Vec<Result<Vec<u8>, String>>> {
        let stdin = self.stdin.as_mut().unwrap();
        stdin.write_all(&(beam.len() as u32).to_be_bytes())?;
        stdin.write_all(beam)?;
        stdin.flush()?;
        self.read_packet_size()?;
        (0..self.target_count)
            .map(|_| {
                let mut compiled = [0];
                self.stdout.read_exact(&mut compiled)?;
                let mut data = vec![0; self.read_packet_size()?];
                self.stdout.read_exact(&mut data)?;
                Ok(match compiled {
                    [1] => Ok(data),
                    _ => Err(String::from_utf8_lossy(&data).into_owned()),
                })
            })
            .collect()
    }

    fn read_packet_size(&mut self) -> std::io::Result<usize> {
        let mut size = [0; 4];
        self.stdout.read_exact(&mut size)?;
        Ok(u32::from_be_bytes(size) as usize)
    }
}

impl Drop for Compiler {
    fn drop(&mut self) {
        self.stdin.take();
        let _ = self.child.wait();
    }
}

/// Compiles a module for each of [`TARGETS`]: a module with native code, or the
/// reason why the compiler failed.
pub fn compile(beam: &[u8]) -> Vec<Result<Vec<u8>, String>> {
    compile_with_dwarf(beam, !crate::avm_no_jit_dwarf())
}

/// Compiles a module for each of [`TARGETS`], optionally with DWARF info.
pub fn compile_with_dwarf(beam: &[u8], dwarf: bool) -> Vec<Result<Vec<u8>, String>> {
    thread_local! {
        static COMPILER_NO_DWARF: RefCell<Option<Compiler>> = const { RefCell::new(None) };
        static COMPILER_DWARF: RefCell<Option<Compiler>> = const { RefCell::new(None) };
    }
    let slot = if dwarf {
        &COMPILER_DWARF
    } else {
        &COMPILER_NO_DWARF
    };
    slot.with_borrow_mut(|compiler| {
        compiler
            .get_or_insert_with(|| Compiler::start(&TARGETS, dwarf))
            .compile(beam)
            .expect("the compiler exited")
    })
}

/// Compiles a module for a single target (e.g. `"aarch64"` or `"armv6m+thumb2"`).
pub fn compile_for(target: &str, dwarf: bool, beam: &[u8]) -> Result<Vec<u8>, String> {
    thread_local! {
        static SINGLE_COMPILER: RefCell<Option<(String, bool, Compiler)>> =
            const { RefCell::new(None) };
    }
    SINGLE_COMPILER.with_borrow_mut(|slot| {
        if slot
            .as_ref()
            .is_none_or(|(t, d, _)| t != target || *d != dwarf)
        {
            *slot = Some((
                target.to_string(),
                dwarf,
                Compiler::start(&[target], dwarf),
            ));
        }
        slot.as_mut()
            .unwrap()
            .2
            .compile(beam)
            .expect("the compiler exited")
            .into_iter()
            .next()
            .expect("missing target output")
    })
}

/// Compiles a module for the host architecture (used by tests running under `AVM_NO_EMU`).
pub fn compile_host(beam: &[u8]) -> Result<Vec<u8>, String> {
    let target = HOST_TARGET.expect("no JIT target for host architecture");
    compile_for(target, !crate::avm_no_jit_dwarf(), beam)
}
