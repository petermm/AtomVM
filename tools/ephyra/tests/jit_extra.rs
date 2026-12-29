//! Direct coverage for the JIT primitives and native interface helpers.

use atomvm_ephyra::bytecode::{Arg, Module};
use atomvm_ephyra::ffi;

fn module_beam() -> Vec<u8> {
    use Arg::{Atom, Int, U, X};
    let mut m = Module::new("jitmod");
    // The import order is visible to the shim.
    m.import("erlang", "abs", 1);
    m.import("erlang", "length", 1);
    m.import("erlang", "+", 2);
    m.import("erlang", "binary_part", 3);
    m.import("erlang", "is_atom", 1);
    m.import("erlang", "is_function", 2);
    m.import("erlang", "is_integer", 3);
    m.import("erlang", "self", 0);
    m.import("erlang", "atom_to_list", 1);
    m.import("jitmod", "target", 0);
    m.import("missingmod", "f", 0);

    let target = m.function("target", 0);
    m.op(64, &[Atom("ok"), X(0)]);
    m.op(19, &[]);
    let start = m.function("start", 0);
    m.op(64, &[Int(0), X(0)]);
    m.op(19, &[]);
    m.fun(target, 0, 0);
    m.fun(target, 0, 20);
    let _nil_literal = m.literal(&[106]);
    // Make sure the start label is used.
    let _ = (start, U(0));
    m.encode()
}

#[test]
fn jit_primitives_cover_helpers() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn jit_call_fun_apply_and_timeouts() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_callable_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn jit_oom_cleanup_paths() {
    let beam = module_beam();
    assert!(unsafe { ffi::avm_shim_jit_oom_run(beam.as_ptr(), beam.len()) });
}

fn dwarf_chunk(info_size: u32, elf: &[u8], relocs: &[u32]) -> Vec<u8> {
    let mut out = Vec::new();
    out.extend_from_slice(&info_size.to_be_bytes());
    out.resize(4 + info_size as usize, 0);
    out.extend_from_slice(elf);
    if !relocs.is_empty() {
        out.extend_from_slice(&(relocs.len() as u32).to_le_bytes());
        for &r in relocs {
            out.extend_from_slice(&r.to_le_bytes());
        }
    }
    out
}

#[test]
fn jit_dwarf_register_bounds_and_unregister() {
    if atomvm_ephyra::avm_no_jit() || atomvm_ephyra::avm_no_jit_dwarf() {
        return;
    }
    let check = |chunk: &[u8], label: &str| {
        let mut delta = -1i64;
        assert!(
            unsafe { ffi::avm_shim_jit_dwarf_fuzz_run(chunk.as_ptr(), chunk.len(), &mut delta) },
            "{label}: shim failed"
        );
        assert_eq!(delta, 0, "{label}: leaked {delta} blocks");
    };

    // Too short, overflowing info_size (small buffers so we don't allocate 4 GiB), missing ELF magic.
    check(&[], "empty");
    check(&[0; 4], "short");
    let mut info_max = u32::MAX.to_be_bytes().to_vec();
    info_max.extend_from_slice(&[0u8; 16]);
    check(&info_max, "info_size_max");
    let mut info_wrap = 0xFFFF_FFFCu32.to_be_bytes().to_vec();
    info_wrap.extend_from_slice(&[0u8; 16]);
    check(&info_wrap, "info_size_wrap");
    check(&dwarf_chunk(0, b"NOPE", &[]), "bad_magic");

    // Valid synthetic 64-byte ELF64 header with 1 allocatable PROGBITS section header (64 bytes).
    let ehdr_size = 64usize;
    let shdr_size = 64usize;
    let mut elf = vec![0u8; ehdr_size + shdr_size];
    elf[0..4].copy_from_slice(b"\x7fELF");
    elf[4] = 2; // ELFCLASS64
    // e_shoff = 64 (u64le at offset 40)
    elf[40..48].copy_from_slice(&(ehdr_size as u64).to_le_bytes());
    // e_shentsize = 64 (u16le at offset 58), e_shnum = 1 (u16le at offset 60)
    elf[58..60].copy_from_slice(&(shdr_size as u16).to_le_bytes());
    elf[60..62].copy_from_slice(&1u16.to_le_bytes());
    // sh_type = SHT_PROGBITS (1) at shdr+4, sh_flags = SHF_ALLOC|SHF_EXECINSTR (6) at shdr+8
    elf[ehdr_size + 4..ehdr_size + 8].copy_from_slice(&1u32.to_le_bytes());
    elf[ehdr_size + 8..ehdr_size + 16].copy_from_slice(&6u64.to_le_bytes());

    // Valid ELF with in-bounds and out-of-bounds/wrapping relocation offsets.
    check(&dwarf_chunk(4, &elf, &[0, 64, elf.len() as u32, u32::MAX]), "valid_and_oob_reloc");

    // Undersized e_shentsize must be rejected cleanly without OOB read.
    let mut bad_shent = elf.clone();
    bad_shent[58..60].copy_from_slice(&4u16.to_le_bytes());
    check(&dwarf_chunk(0, &bad_shent, &[]), "undersized_shentsize");

    // Wrapping e_shoff must be rejected cleanly.
    let mut bad_shoff = elf.clone();
    bad_shoff[40..48].copy_from_slice(&u64::MAX.to_le_bytes());
    check(&dwarf_chunk(0, &bad_shoff, &[]), "wrapping_shoff");

    // Wrapping reloc_count must be ignored cleanly.
    let mut bad_reloc = dwarf_chunk(0, &elf, &[]);
    bad_reloc.extend_from_slice(&u32::MAX.to_le_bytes());
    bad_reloc.extend_from_slice(&[0u8; 8]);
    check(&bad_reloc, "wrapping_reloc_count");
}
