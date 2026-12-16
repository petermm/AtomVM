//! Properties for BEAM module loading (`module_new_from_iff_binary`) over
//! generated minimal modules: an atoms table (short or long encoding), an
//! import table, an export table, and a code chunk containing a single
//! int_call_end. Loading must succeed and report back the module name, the
//! local atoms in order, the imports, and export label searches.

use atomvm_ephyra::{
    beam_cases, encode_module_beam, encode_module_beam_with_line, ffi, module_line_cases, BeamCase,
    ModuleLineCase,
};
use std::ffi::c_void;

struct Global(*mut c_void);

impl Global {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_global_new() };
        assert!(!ptr.is_null(), "globalcontext_new failed");
        Self(ptr)
    }
}

impl Drop for Global {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_global_destroy(self.0) };
    }
}

struct Loaded {
    name: Vec<u8>,
    atoms: Vec<Vec<u8>>,
    imports: Vec<(Vec<u8>, Vec<u8>)>,
    labels: Vec<u64>,
}

fn load(case: &BeamCase) -> Option<Loaded> {
    load_beam(&encode_module_beam(case))
}

fn load_beam(beam: &[u8]) -> Option<Loaded> {
    let global = Global::new();
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = usize::MAX;
    let ok = unsafe {
        ffi::avm_shim_module_load(
            global.0,
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module load shim failed");
    out.truncate(out_len);

    let mut pos = 0usize;
    if out[pos] == 0 {
        return None;
    }
    pos += 1;
    let read_atom = |pos: &mut usize| -> Vec<u8> {
        let len = u64::from_le_bytes(out[*pos..*pos + 8].try_into().unwrap()) as usize;
        *pos += 8;
        let bytes = out[*pos..*pos + len].to_vec();
        *pos += len;
        bytes
    };
    let read_u64 = |pos: &mut usize| -> u64 {
        let v = u64::from_le_bytes(out[*pos..*pos + 8].try_into().unwrap());
        *pos += 8;
        v
    };

    let name = read_atom(&mut pos);
    let natoms = read_u64(&mut pos) as usize;
    let atoms = (0..natoms).map(|_| read_atom(&mut pos)).collect();
    let nimports = read_u64(&mut pos) as usize;
    let imports = (0..nimports)
        .map(|_| {
            let module = read_atom(&mut pos);
            let function = read_atom(&mut pos);
            (module, function)
        })
        .collect();
    let nexports = read_u64(&mut pos) as usize;
    let labels = (0..nexports).map(|_| read_u64(&mut pos)).collect();
    assert_eq!(pos, out.len(), "trailing bytes in shim output");
    Some(Loaded {
        name,
        atoms,
        imports,
        labels,
    })
}

#[ephyra::test(gen = beam_cases())]
fn module_load_matches_model(case: BeamCase) {
    let loaded = load(&case).unwrap_or_else(|| panic!("generated module must load: {case:?}"));

    assert_eq!(loaded.name, case.atoms[0], "case={case:?}");
    assert_eq!(loaded.atoms, case.atoms, "case={case:?}");

    let expected_imports: Vec<(Vec<u8>, Vec<u8>)> = case
        .imports
        .iter()
        .map(|&(m, f, _)| {
            (
                case.atoms[(m - 1) as usize].clone(),
                case.atoms[(f - 1) as usize].clone(),
            )
        })
        .collect();
    assert_eq!(loaded.imports, expected_imports, "case={case:?}");

    assert_eq!(loaded.labels.len(), case.exports.len(), "case={case:?}");
    for (i, &(atom_id, arity, _label)) in case.exports.iter().enumerate() {
        // Search compares by global atom index, so local ids whose atoms have
        // identical bytes are interchangeable; the first match wins.
        let expected = case
            .exports
            .iter()
            .find(|&&(a, ar, _)| {
                ar == arity && case.atoms[(a - 1) as usize] == case.atoms[(atom_id - 1) as usize]
            })
            .map(|&(_, _, label)| label as u64)
            .unwrap_or(0);
        assert_eq!(loaded.labels[i], expected, "export {i} case={case:?}");
    }
}

#[ephyra::test(gen = module_line_cases())]
fn module_load_handles_line_chunks_safely(case: ModuleLineCase) {
    let beam = encode_module_beam_with_line(&case.chunk);
    let loaded = load_beam(&beam)
        .unwrap_or_else(|| panic!("valid module with Line chunk must load: {case:?}"));
    assert_eq!(loaded.name, b"m".to_vec(), "case={case:?}");
}

#[test]
fn module_load_minimal() {
    let case = BeamCase {
        atoms: vec![b"mymod".to_vec(), b"myfun".to_vec()],
        long_format: false,
        imports: vec![(1, 2, 3)],
        exports: vec![(2, 0, 7)],
    };
    let loaded = load(&case).expect("minimal module loads");
    assert_eq!(loaded.name, b"mymod".to_vec());
    assert_eq!(loaded.atoms, case.atoms);
    assert_eq!(loaded.imports, vec![(b"mymod".to_vec(), b"myfun".to_vec())]);
    assert_eq!(loaded.labels, vec![7]);
}

#[test]
fn module_load_zero_imports_exports_and_labels() {
    let case = BeamCase {
        atoms: vec![b"empty".to_vec()],
        long_format: false,
        imports: vec![],
        exports: vec![],
    };
    let loaded = load(&case).expect("module with empty import/export/label tables loads");
    assert_eq!(loaded.name, b"empty".to_vec());
    assert_eq!(loaded.atoms, case.atoms);
    assert!(loaded.imports.is_empty());
    assert!(loaded.labels.is_empty());
}

#[test]
fn module_load_long_atom_encoding() {
    let long_atom = vec![b'x'; 300];
    let case = BeamCase {
        atoms: vec![b"m".to_vec(), long_atom.clone()],
        long_format: true,
        imports: vec![(2, 1, 0)],
        exports: vec![],
    };
    let loaded = load(&case).expect("long-format module loads");
    assert_eq!(loaded.atoms, case.atoms);
    assert_eq!(loaded.imports, vec![(long_atom, b"m".to_vec())]);
}
