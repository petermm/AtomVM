//! Properties for BEAM module loading (`module_new_from_iff_binary`) over
//! generated minimal modules: an atoms table (short or long encoding), an
//! import table, an export table, and a code chunk containing a single
//! int_call_end. Loading must succeed and report back the module name, the
//! local atoms in order, the imports, and export label searches.

use atomvm_ephyra::{
    beam_cases, encode_beam, encode_literal_chunk_payload, encode_literal_table,
    encode_module_beam, encode_module_beam_with_chunks, encode_module_beam_with_line,
    encode_module_beam_with_line_lookup, encode_module_beam_with_literal,
    encode_module_beam_with_type, encode_module_introspect_beam, encode_module_introspect_target,
    encode_module_table_case, ffi, module_introspect_cases, module_line_cases,
    module_line_lookup_cases, module_line_lookup_expected, module_literal_cases,
    module_native_cases, module_oom_cases, module_table_cases, module_type_cases,
    module_type_expected, parse_compare_desc_prefix, BeamCase, CompareTerm, IffCase, IffChunk,
    LiteralChunkKind, ModuleCorruption, ModuleIntrospectCase, ModuleLineCase, ModuleLineEntry,
    ModuleLineLookupCase, ModuleLiteralCase, ModuleNativeCase, ModuleOomCase, ModuleTable,
    ModuleTableCase, ModuleTypeCase,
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

#[ephyra::test(gen = module_table_cases())]
fn module_load_rejects_corrupt_tables(case: ModuleTableCase) {
    let loaded = load_beam(&encode_module_table_case(&case));
    if case.corruption.is_some() {
        if atomvm_ephyra::avm_no_emu()
            && matches!(case.corruption, Some(ModuleCorruption::CodeLabel { .. }))
        {
            return;
        }
        assert!(loaded.is_none(), "corrupt table must fail load: case={case:?}");
        return;
    }
    let loaded = loaded.unwrap_or_else(|| panic!("valid table must load: case={case:?}"));
    assert_eq!(loaded.name, case.atoms[0], "case={case:?}");
    assert_eq!(loaded.atoms, case.atoms, "case={case:?}");
    let expected_imports: Vec<(Vec<u8>, Vec<u8>)> = case
        .imports
        .iter()
        .map(|&[m, f, _]| {
            (
                case.atoms[(m - 1) as usize].clone(),
                case.atoms[(f - 1) as usize].clone(),
            )
        })
        .collect();
    assert_eq!(loaded.imports, expected_imports, "case={case:?}");
    assert_eq!(loaded.labels.len(), case.exports.len(), "case={case:?}");
    for (i, &[atom_id, arity, _label]) in case.exports.iter().enumerate() {
        let expected = case
            .exports
            .iter()
            .find(|&&[a, ar, _]| {
                ar == arity && case.atoms[(a - 1) as usize] == case.atoms[(atom_id - 1) as usize]
            })
            .map(|&[_, _, label]| label as u64)
            .unwrap_or(0);
        assert_eq!(loaded.labels[i], expected, "export {i} case={case:?}");
    }
}

/// Result of `code:load_binary/3`: the returned term, or the exception reason.
fn code_load_binary(beam: &[u8]) -> Result<CompareTerm, CompareTerm> {
    let mut out = vec![0u8; 1 << 12];
    let mut out_len = 0usize;
    // Exact allocation, so that reads past the end are detected
    let beam: Box<[u8]> = beam.into();
    let ok = unsafe {
        ffi::avm_shim_code_load_binary(
            beam.as_ptr(),
            beam.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "code:load_binary/3 shim failed");
    let (term, used) =
        parse_compare_desc_prefix(&out[1..out_len]).expect("invalid result descriptor");
    assert_eq!(used + 1, out_len, "trailing shim output");
    if out[0] == 1 {
        Ok(term)
    } else {
        Err(term)
    }
}

fn atom_pair(first: &[u8], second: &[u8]) -> CompareTerm {
    CompareTerm::Tuple(vec![
        CompareTerm::Atom(first.to_vec()),
        CompareTerm::Atom(second.to_vec()),
    ])
}

#[ephyra::test(gen = module_table_cases())]
fn code_load_binary_returns_badfile_for_corrupt_tables(case: ModuleTableCase) {
    if atomvm_ephyra::avm_no_emu()
        && matches!(case.corruption, Some(ModuleCorruption::CodeLabel { .. }))
    {
        return;
    }
    let expected = if case.corruption.is_none() {
        atom_pair(b"module", b"loaded")
    } else {
        atom_pair(b"error", b"badfile")
    };
    let result = code_load_binary(&encode_module_table_case(&case));
    assert_eq!(result, Ok(expected), "case={case:?}");
}

#[test]
fn code_load_binary_returns_badfile_for_malformed_files() {
    let beam = encode_module_table_case(&table_case(None));
    assert_eq!(code_load_binary(&beam), Ok(atom_pair(b"module", b"loaded")));
    let bad_literals = encode_module_beam_with_literal(&ModuleLiteralCase {
        kind: LiteralChunkKind::LitU,
        payload: vec![0, 0, 0, 1],
        expected_terms: None,
        queries: vec![0],
    });
    let mut files = vec![b"FOR1\0\0\0\x04BEAM".to_vec(), bad_literals];
    // The IFF size says that the file is longer than the binary
    files.push(beam[..beam.len() / 2].to_vec());
    for file in files {
        assert_eq!(
            code_load_binary(&file),
            Ok(atom_pair(b"error", b"badfile")),
            "file={file:?}"
        );
    }
}

fn table_case(corruption: Option<ModuleCorruption>) -> ModuleTableCase {
    ModuleTableCase {
        atoms: vec![b"m".to_vec(), b"f".to_vec()],
        long_format: true,
        imports: vec![[1, 2, 0]],
        exports: vec![[2, 0, 1]],
        locals: Some(vec![[2, 1, 2]]),
        funs: Some(vec![[2, 0, 2, 0, 0, 42]]),
        labels_count: 3,
        code_labels: vec![1, 2],
        corruption,
    }
}

fn assert_rejected(corruption: ModuleCorruption) {
    assert!(load_beam(&encode_module_table_case(&table_case(None))).is_some());
    let case = table_case(Some(corruption));
    assert!(
        load_beam(&encode_module_table_case(&case)).is_none(),
        "case={case:?}"
    );
}

#[test]
fn module_load_rejects_label_past_the_labels_count() {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    assert_rejected(ModuleCorruption::CodeLabel { entry: 1, value: 3 });
}

#[test]
fn module_load_rejects_missing_atoms() {
    assert_rejected(ModuleCorruption::Missing(ModuleTable::Atoms));
}

#[test]
fn module_load_rejects_missing_imports() {
    assert_rejected(ModuleCorruption::Missing(ModuleTable::Imports));
}

#[test]
fn module_load_rejects_missing_exports() {
    assert_rejected(ModuleCorruption::Missing(ModuleTable::Exports));
}

#[test]
fn module_load_rejects_missing_code() {
    assert_rejected(ModuleCorruption::Missing(ModuleTable::Code));
}

#[test]
fn module_load_rejects_atoms_count_past_the_table() {
    assert_rejected(ModuleCorruption::Count {
        table: ModuleTable::Atoms,
        value: 3u32.wrapping_neg(),
    });
}

// Tables without entries, as any atom index is already invalid without atoms
#[test]
fn module_load_rejects_zero_atoms() {
    let case = ModuleTableCase {
        imports: vec![],
        exports: vec![],
        locals: None,
        funs: None,
        corruption: Some(ModuleCorruption::Count {
            table: ModuleTable::Atoms,
            value: 0,
        }),
        ..table_case(None)
    };
    assert!(load_beam(&encode_module_table_case(&case)).is_none());
}

#[test]
fn module_load_rejects_imports_count_past_the_table() {
    assert_rejected(ModuleCorruption::Count {
        table: ModuleTable::Imports,
        value: 2,
    });
}

#[test]
fn module_load_rejects_exports_count_past_the_table() {
    assert_rejected(ModuleCorruption::Count {
        table: ModuleTable::Exports,
        value: 2,
    });
}

#[test]
fn module_load_rejects_funs_count_past_the_table() {
    assert_rejected(ModuleCorruption::Count {
        table: ModuleTable::Funs,
        value: 2,
    });
}

#[test]
fn module_load_rejects_import_atom_past_the_atoms() {
    assert_rejected(ModuleCorruption::AtomIndex {
        table: ModuleTable::Imports,
        entry: 0,
        field: 1,
        value: 3,
    });
}

#[test]
fn module_load_rejects_export_atom_past_the_atoms() {
    assert_rejected(ModuleCorruption::AtomIndex {
        table: ModuleTable::Exports,
        entry: 0,
        field: 0,
        value: 3,
    });
}

#[test]
fn module_load_rejects_export_label_past_the_labels_count() {
    assert_rejected(ModuleCorruption::EntryLabel {
        table: ModuleTable::Exports,
        entry: 0,
        value: 3,
    });
}

const MODULE_LOAD_OK: u8 = 0;
const MODULE_ERROR_FAILED_ALLOCATION: u8 = 1;
const MODULE_ERROR_INVALID: u8 = 2;

#[derive(Debug)]
struct DetailedLoad {
    loaded: bool,
    load_result: u8,
    malloc_triggered: bool,
    alloc_calls: u32,
    leaked: bool,
    name: Vec<u8>,
    atoms: Vec<Vec<u8>>,
    imports: Vec<(Vec<u8>, Vec<u8>)>,
    labels: Vec<u64>,
    has_native_code: bool,
    has_line_chunk: bool,
    line_refs_offsets_count: u64,
    end_instruction_ii: u64,
    literals_count: u64,
    literals: Vec<Option<CompareTerm>>,
    line_results: Vec<Option<(u64, Vec<u8>)>>,
}

fn load_beam_detailed(beam: &[u8], fail_at: i32, line_queries: &[u32]) -> DetailedLoad {
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_load_detailed(
            std::ptr::null_mut(),
            beam.as_ptr(),
            beam.len(),
            fail_at,
            line_queries.as_ptr(),
            line_queries.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module_load_detailed shim failed for fail_at={fail_at}");
    let out = &out[..out_len];
    let mut pos = 0usize;
    let read_u8 = |pos: &mut usize| -> u8 {
        let v = out[*pos];
        *pos += 1;
        v
    };
    let read_u64 = |pos: &mut usize| -> u64 {
        let v = u64::from_le_bytes(out[*pos..*pos + 8].try_into().unwrap());
        *pos += 8;
        v
    };
    let read_bytes = |pos: &mut usize| -> Vec<u8> {
        let len = read_u64(pos) as usize;
        let b = out[*pos..*pos + len].to_vec();
        *pos += len;
        b
    };

    let loaded = read_u8(&mut pos) != 0;
    let load_result = read_u8(&mut pos);
    let malloc_triggered = read_u8(&mut pos) != 0;
    let alloc_calls = read_u64(&mut pos) as u32;
    let leaked = read_u8(&mut pos) != 0;
    if !loaded {
        assert_eq!(pos, out.len(), "trailing bytes on failed detailed load");
        return DetailedLoad {
            loaded: false,
            load_result,
            malloc_triggered,
            alloc_calls,
            leaked,
            name: Vec::new(),
            atoms: Vec::new(),
            imports: Vec::new(),
            labels: Vec::new(),
            has_native_code: false,
            has_line_chunk: false,
            line_refs_offsets_count: 0,
            end_instruction_ii: 0,
            literals_count: 0,
            literals: Vec::new(),
            line_results: Vec::new(),
        };
    }
    let name = read_bytes(&mut pos);
    let natoms = read_u64(&mut pos) as usize;
    let atoms = (0..natoms).map(|_| read_bytes(&mut pos)).collect();
    let nimports = read_u64(&mut pos) as usize;
    let imports = (0..nimports)
        .map(|_| {
            let m = read_bytes(&mut pos);
            let f = read_bytes(&mut pos);
            (m, f)
        })
        .collect();
    let nexports = read_u64(&mut pos) as usize;
    let labels = (0..nexports).map(|_| read_u64(&mut pos)).collect();
    let has_native_code = read_u8(&mut pos) != 0;
    let has_line_chunk = read_u8(&mut pos) != 0;
    let line_refs_offsets_count = read_u64(&mut pos);
    let end_instruction_ii = read_u64(&mut pos);
    let literals_count = read_u64(&mut pos);
    let mut literals = Vec::with_capacity(literals_count as usize);
    for _ in 0..literals_count {
        if read_u8(&mut pos) == 0 {
            literals.push(None);
        } else {
            let (term, used) = parse_compare_desc_prefix(&out[pos..]).expect("literal term");
            pos += used;
            literals.push(Some(term));
        }
    }
    let mut line_results = Vec::with_capacity(line_queries.len());
    for _ in line_queries {
        if read_u8(&mut pos) == 0 {
            line_results.push(None);
        } else {
            let line = read_u64(&mut pos);
            let fname = read_bytes(&mut pos);
            line_results.push(Some((line, fname)));
        }
    }
    assert_eq!(pos, out.len(), "trailing bytes on detailed load");
    DetailedLoad {
        loaded: true,
        load_result,
        malloc_triggered,
        alloc_calls,
        leaked,
        name,
        atoms,
        imports,
        labels,
        has_native_code,
        has_line_chunk,
        line_refs_offsets_count,
        end_instruction_ii,
        literals_count,
        literals,
        line_results,
    }
}

#[ephyra::test(gen = module_line_cases())]
fn module_load_handles_line_chunks_safely(case: ModuleLineCase) {
    let beam = encode_module_beam_with_line(&case.chunk);
    let det = load_beam_detailed(&beam, 0, &[0, 1]);
    assert!(det.loaded, "valid module with Line chunk must load: {case:?}");
    assert!(!det.leaked);
    assert_eq!(det.name, b"m".to_vec(), "case={case:?}");
    assert!(
        det.line_results.iter().all(|r| r.is_none()),
        "module without OP_LINE must return no line lookups: {case:?} got {:?}",
        det.line_results
    );
    if !det.has_line_chunk {
        assert_eq!(det.line_refs_offsets_count, 0);
    }
}

fn run_type_queries(case: &ModuleTypeCase) -> Vec<Option<CompareTerm>> {
    let beam = encode_module_beam_with_type(case.chunk.as_deref());
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_type_run(
            beam.as_ptr(),
            beam.len(),
            case.queries.as_ptr(),
            case.queries.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module type shim failed: {case:?}");
    out.truncate(out_len);
    assert_eq!(out[0], 1, "module with Type chunk must load: {case:?}");
    let mut pos = 1usize;
    let mut results = Vec::new();
    for _ in &case.queries {
        let present = out[pos];
        pos += 1;
        if present == 0 {
            results.push(None);
        } else {
            assert_eq!(present, 1);
            let (term, used) = parse_compare_desc_prefix(&out[pos..])
                .unwrap_or_else(|| panic!("invalid type term descriptor: {case:?}"));
            pos += used;
            results.push(Some(term));
        }
    }
    assert_eq!(pos, out.len(), "trailing shim output: {case:?}");
    results
}

#[ephyra::test(gen = module_type_cases())]
fn module_type_queries_match_model(case: ModuleTypeCase) {
    let results = run_type_queries(&case);
    assert_eq!(results.len(), case.queries.len());
    for (i, &index) in case.queries.iter().enumerate() {
        let expected = module_type_expected(case.chunk.as_deref(), index);
        assert_eq!(
            results[i].as_ref(),
            Some(&expected),
            "query={index} case={case:?}"
        );
    }
}

struct LiteralRun {
    loaded: bool,
    count: usize,
    results: Vec<Option<CompareTerm>>,
}

fn run_literals(case: &ModuleLiteralCase) -> LiteralRun {
    let beam = encode_module_beam_with_literal(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_literal_run(
            beam.as_ptr(),
            beam.len(),
            case.queries.as_ptr(),
            case.queries.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module literal shim failed: {case:?}");
    out.truncate(out_len);
    if out[0] == 0 {
        return LiteralRun {
            loaded: false,
            count: 0,
            results: Vec::new(),
        };
    }
    assert_eq!(out[0], 1, "case={case:?}");
    let mut pos = 1usize;
    let count = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
    pos += 8;
    let mut results = Vec::new();
    for _ in &case.queries {
        let present = out[pos];
        pos += 1;
        match present {
            0 => results.push(None),
            1 => {
                let (term, used) = parse_compare_desc_prefix(&out[pos..])
                    .unwrap_or_else(|| panic!("invalid literal term descriptor: {case:?}"));
                pos += used;
                results.push(Some(term));
            }
            other => panic!("invalid presence byte {other}: {case:?}"),
        }
    }
    assert_eq!(pos, out.len(), "trailing shim output: {case:?}");
    LiteralRun {
        loaded: true,
        count,
        results,
    }
}

#[ephyra::test(gen = module_literal_cases())]
fn module_literals_match_model(case: ModuleLiteralCase) {
    let run = run_literals(&case);
    let Some(terms) = &case.expected_terms else {
        assert!(!run.loaded, "malformed literal chunk must fail: {case:?}");
        return;
    };
    assert!(run.loaded, "valid literal chunk must load: {case:?}");
    assert_eq!(run.count, terms.len(), "case={case:?}");
    for (i, &index) in case.queries.iter().enumerate() {
        let expected = if index >= 0 && (index as usize) < terms.len() {
            Some(terms[index as usize].to_compare_term())
        } else {
            None
        };
        assert_eq!(run.results[i], expected, "query={index} case={case:?}");
    }
}

struct LineRun {
    loaded: bool,
    has_line_chunk: bool,
    results: Vec<Option<(u64, Vec<u8>)>>,
}

fn run_line_queries(case: &ModuleLineLookupCase) -> LineRun {
    let beam = encode_module_beam_with_line_lookup(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_line_run(
            beam.as_ptr(),
            beam.len(),
            case.queries.as_ptr(),
            case.queries.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module line shim failed: {case:?}");
    out.truncate(out_len);
    if out[0] == 0 {
        return LineRun {
            loaded: false,
            has_line_chunk: false,
            results: Vec::new(),
        };
    }
    assert_eq!(out[0], 1, "case={case:?}");
    let has_line_chunk = out[1] != 0;
    let mut pos = 2usize;
    let mut results = Vec::new();
    for _ in &case.queries {
        let found = out[pos];
        pos += 1;
        if found == 0 {
            results.push(None);
        } else {
            assert_eq!(found, 1);
            let line = u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap());
            pos += 8;
            let filename_len =
                u64::from_le_bytes(out[pos..pos + 8].try_into().unwrap()) as usize;
            pos += 8;
            let filename = out[pos..pos + filename_len].to_vec();
            pos += filename_len;
            results.push(Some((line, filename)));
        }
    }
    assert_eq!(pos, out.len(), "trailing shim output: {case:?}");
    LineRun {
        loaded: true,
        has_line_chunk,
        results,
    }
}

#[ephyra::test(gen = module_line_lookup_cases())]
fn module_line_lookup_matches_model(case: ModuleLineLookupCase) {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    let run = run_line_queries(&case);
    assert!(run.loaded, "valid Line module must load: {case:?}");
    assert!(run.has_line_chunk, "valid Line chunk must be visible: {case:?}");
    for (i, &offset) in case.queries.iter().enumerate() {
        let expected = module_line_lookup_expected(&case, offset);
        match (&run.results[i], expected.found) {
            (None, false) => {}
            (Some((line, filename)), true) => {
                assert_eq!(*line, expected.line as u64, "offset={offset} case={case:?}");
                assert_eq!(
                    *filename, expected.filename,
                    "offset={offset} case={case:?}"
                );
            }
            (actual, found) => panic!(
                "line lookup mismatch offset={offset} found={found} actual={actual:?} case={case:?}"
            ),
        }
    }
}

#[test]
fn module_line_lookup_known_offsets() {
    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    // Code: OP_LINE(1) at offset 0 (operand at 1), OP_LINE(2) at offset 2
    // (operand at 3), then int_call_end.
    let mut code_data = vec![0u8; 20];
    code_data.extend_from_slice(&[153, 0x10, 153, 0x20, 3]);
    // Line refs: line 10 with location 0, then line 5 with location 1.
    let mut line_chunk = Vec::new();
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&2u32.to_be_bytes());
    line_chunk.extend_from_slice(&1u32.to_be_bytes());
    line_chunk.extend_from_slice(&[0xA1, 0x12, 0x51]);
    line_chunk.extend_from_slice(&5u16.to_be_bytes());
    line_chunk.extend_from_slice(b"a.erl");
    let case = ModuleLineLookupCase {
        line_chunk,
        code_data,
        queries: vec![0, 1, 2, 3, 4, 5, 100],
        refs: vec![
            ModuleLineEntry {
                line: 10,
                location_ix: 0,
            },
            ModuleLineEntry {
                line: 5,
                location_ix: 1,
            },
        ],
        file_names: vec![b"a.erl".to_vec()],
        code_refs: vec![(1, 1), (3, 2)],
    };
    let run = run_line_queries(&case);
    assert!(run.loaded && run.has_line_chunk);
    let expected = [
        None,
        Some((10u64, Vec::new())),
        Some((10u64, Vec::new())),
        Some((5u64, b"a.erl".to_vec())),
        Some((5u64, b"a.erl".to_vec())),
        Some((5u64, b"a.erl".to_vec())),
        Some((5u64, b"a.erl".to_vec())),
    ];
    assert_eq!(run.results, expected);
}

#[test]
fn module_line_lookup_out_of_range_ref_returns_not_found() {
    let mut code_data = vec![0u8; 20];
    // OP_LINE with line_ref 2, but the Line chunk contains only one ref.
    code_data.extend_from_slice(&[153, 0x20, 3]);
    let mut line_chunk = Vec::new();
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&1u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&[0xA1]);
    let case = ModuleLineLookupCase {
        line_chunk,
        code_data,
        queries: vec![1, 2],
        refs: vec![ModuleLineEntry {
            line: 10,
            location_ix: 0,
        }],
        file_names: Vec::new(),
        code_refs: vec![(1, 2)],
    };
    let run = run_line_queries(&case);
    assert!(run.loaded && run.has_line_chunk);
    assert_eq!(run.results, vec![None, None]);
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

#[test]
fn module_load_reports_allocation_failures() {
    let beam = encode_module_table_case(&table_case(None));
    let base = load_beam_detailed(&beam, 0, &[]);
    assert!(base.loaded && !base.leaked && !base.malloc_triggered);
    let min_allocs = if atomvm_ephyra::avm_no_emu() {
        4
    } else if atomvm_ephyra::avm_no_smp() {
        5
    } else {
        6
    };
    assert!(base.alloc_calls >= min_allocs, "alloc_calls={}", base.alloc_calls);
    for fail_at in 1..=(base.alloc_calls as i32 + 1) {
        let det = load_beam_detailed(&beam, fail_at, &[]);
        assert!(!det.leaked, "fail_at={fail_at} leaked");
        if fail_at <= base.alloc_calls as i32 {
            assert!(
                !det.loaded && det.malloc_triggered,
                "fail_at={fail_at}/{} expected failed+triggered, got {det:?}",
                base.alloc_calls
            );
        } else {
            assert!(det.loaded && !det.malloc_triggered);
            assert_eq!(det.name, base.name);
            assert_eq!(det.atoms, base.atoms);
            assert_eq!(det.imports, base.imports);
            assert_eq!(det.labels, base.labels);
        }
    }
}


fn beam_with_code(code: &[u8], extra_chunks: Vec<IffChunk>) -> Vec<u8> {
    let mut code_data = vec![0u8; 20];
    code_data.extend_from_slice(code);
    let mut chunks = vec![
        IffChunk {
            name: *b"AtU8",
            data: vec![0, 0, 0, 1, 1, b'm'],
        },
        IffChunk {
            name: *b"Code",
            data: code_data,
        },
        IffChunk {
            name: *b"ImpT",
            data: 0u32.to_be_bytes().to_vec(),
        },
        IffChunk {
            name: *b"ExpT",
            data: 0u32.to_be_bytes().to_vec(),
        },
    ];
    chunks.extend(extra_chunks);
    encode_beam(&IffCase { chunks })
}

fn host_jit_arch() -> Option<u16> {
    if cfg!(target_arch = "aarch64") {
        Some(2)
    } else if cfg!(target_arch = "x86_64") {
        Some(1)
    } else {
        None
    }
}

fn native_chunk_payload(version: u16, archs: &[(u16, u16, u32)], code: &[u8]) -> Vec<u8> {
    let info_size = 8 + archs.len() * 8;
    let mut payload = Vec::new();
    payload.extend_from_slice(&(info_size as u32).to_be_bytes());
    payload.extend_from_slice(&0u32.to_be_bytes());
    payload.extend_from_slice(&version.to_be_bytes());
    payload.extend_from_slice(&(archs.len() as u16).to_be_bytes());
    for &(arch, variant, offset) in archs {
        payload.extend_from_slice(&arch.to_be_bytes());
        payload.extend_from_slice(&variant.to_be_bytes());
        payload.extend_from_slice(&offset.to_be_bytes());
    }
    payload.extend_from_slice(code);
    payload
}

fn native_only_beam(payload: Vec<u8>) -> Vec<u8> {
    encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: vec![0, 0, 0, 1, 1, b'm'],
            },
            IffChunk {
                name: *b"ImpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
            IffChunk {
                name: *b"ExpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
            IffChunk {
                name: *b"avmN",
                data: payload,
            },
        ],
    })
}

#[test]
fn module_load_rejects_record_atom_past_the_atoms() {
    // `-record #m{m = m}.` in a module whose only atom is `m`, as compact terms.
    // The name, `exported`, the field and its default are atoms.
    let record = [5u8, 0x12, 0x12, 0x17, 0x20, 0x12, 0x12];
    let load = |record: &[u8]| {
        let header = [0u32, 1, 1].into_iter().flat_map(u32::to_be_bytes);
        let data = header.chain(record.iter().copied()).collect();
        load_beam(&beam_with_code(&[3], vec![IffChunk { name: *b"Recs", data }]))
    };
    assert!(load(&record).is_some());
    for position in [1, 2, 5, 6] {
        // 2, then 1000 with two bytes, then 2^24 with more
        for atom in [&[0x22u8][..], &[0x6a, 0xe8], &[0x5a, 1, 0, 0, 0]] {
            let mut record = record.to_vec();
            record.splice(position..=position, atom.iter().copied());
            assert!(load(&record).is_none(), "position={position} atom={atom:?}");
        }
    }
    // Only a default can be nil
    for position in [1, 2, 5] {
        let mut record = record;
        record[position] = 0x02;
        assert!(load(&record).is_none(), "position={position}");
    }
}

#[test]
fn module_load_native_chunk_version_and_architecture_errors() {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let Some(arch) = host_jit_arch() else {
        return;
    };
    // Version mismatch: the chunk is rejected and the module has no code.
    let bad_version = native_only_beam(native_chunk_payload(
        0,
        &[(arch, 1, 0)],
        &[0, 0, 0, 0],
    ));
    let det = load_beam_detailed(&bad_version, 0, &[]);
    assert!(!det.loaded && !det.leaked);
    // No architecture entry matches the host runtime.
    let bad_arch = native_only_beam(native_chunk_payload(
        1,
        &[(arch.wrapping_add(97), 1, 0)],
        &[0, 0, 0, 0],
    ));
    let det = load_beam_detailed(&bad_arch, 0, &[]);
    assert!(!det.loaded && !det.leaked);
    // A matching first architecture with a following architecture entry
    // checks the next entry's offset when sizing the code section.
    let two_arch = native_only_beam(native_chunk_payload(
        1,
        &[(arch, 1, 0), (arch.wrapping_add(97), 1, 4)],
        &[0, 0, 0, 0],
    ));
    let det = load_beam_detailed(&two_arch, 0, &[]);
    assert!(det.loaded && !det.leaked && det.has_native_code);
    assert_eq!(det.name, b"m".to_vec());
}

fn expected_native_loaded(payload: &[u8]) -> bool {
    let Some(host_arch) = host_jit_arch() else {
        return false;
    };
    if payload.len() < 12 {
        return false;
    }
    let read_u32 = |off: usize| u32::from_be_bytes(payload[off..off + 4].try_into().unwrap());
    let read_u16 = |off: usize| u16::from_be_bytes(payload[off..off + 2].try_into().unwrap());
    let chunk_size = payload.len();
    let info_size = read_u32(0) as usize;
    let version = read_u16(8);
    let arch_count = read_u16(10) as usize;
    let min_info_size = 8 + arch_count * 8;
    if chunk_size < 4 || info_size > chunk_size - 4 || info_size < min_info_size || version != 1 {
        return false;
    }
    let code_section_size = chunk_size - 4 - info_size;
    let runtime_variant: u16 = 1; // JIT_VARIANT_PIC
    for i in 0..arch_count {
        let entry = 12 + i * 8;
        let arch = read_u16(entry);
        let variant = read_u16(entry + 2);
        if arch == host_arch && variant == runtime_variant {
            let arch_offset = read_u32(entry + 4) as usize;
            let end_offset = if i + 1 < arch_count {
                read_u32(12 + (i + 1) * 8 + 4) as usize
            } else {
                code_section_size
            };
            return arch_offset <= code_section_size
                && end_offset >= arch_offset
                && end_offset <= code_section_size;
        }
    }
    false
}

#[ephyra::test(gen = module_native_cases())]
fn module_native_chunks_match_model(case: ModuleNativeCase) {
    if atomvm_ephyra::avm_no_jit() {
        return;
    }
    let payload = match &case {
        ModuleNativeCase::Raw(bytes) => bytes.clone(),
        ModuleNativeCase::Structured {
            version,
            archs,
            code_len,
            info_size_override,
        } => {
            let info_size = info_size_override.unwrap_or((8 + archs.len() * 8) as u32);
            let mut p = Vec::new();
            p.extend_from_slice(&info_size.to_be_bytes());
            p.extend_from_slice(&0u32.to_be_bytes());
            p.extend_from_slice(&version.to_be_bytes());
            p.extend_from_slice(&(archs.len() as u16).to_be_bytes());
            for &(arch, variant, offset) in archs {
                p.extend_from_slice(&arch.to_be_bytes());
                p.extend_from_slice(&variant.to_be_bytes());
                p.extend_from_slice(&offset.to_be_bytes());
            }
            p.extend(std::iter::repeat(0u8).take(*code_len));
            p
        }
    };
    let expected = expected_native_loaded(&payload);
    let beam = native_only_beam(payload);
    let det = load_beam_detailed(&beam, 0, &[]);
    assert!(!det.leaked, "native chunk leaked for {case:?}");
    assert_eq!(det.loaded, expected, "case={case:?}");
    assert_eq!(det.has_native_code, expected, "case={case:?}");
    assert_eq!(
        det.load_result,
        if expected {
            MODULE_LOAD_OK
        } else {
            MODULE_ERROR_INVALID
        },
        "case={case:?}"
    );
    if expected {
        assert_eq!(det.name, b"m".to_vec());
    }
}

#[test]
fn module_load_validates_large_line_ref_and_nbits_integer_operands() {
    // Line chunk with a large-atom tag whose payload is not 11 bits.
    let mut line_chunk = Vec::new();
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&1u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.push(0x1A);
    let det = load_beam_detailed(&encode_module_beam_with_line(&line_chunk), 0, &[0, 1]);
    assert!(det.loaded && !det.leaked && !det.has_line_chunk);
    assert_eq!(det.line_refs_offsets_count, 0);
    assert_eq!(det.line_results, vec![None, None]);

    let mut bad_large_int = line_chunk[..line_chunk.len() - 1].to_vec();
    bad_large_int.push(0x09);
    let det = load_beam_detailed(&encode_module_beam_with_line(&bad_large_int), 0, &[0, 1]);
    assert!(det.loaded && !det.leaked && !det.has_line_chunk);
    assert_eq!(det.line_refs_offsets_count, 0);
    assert_eq!(det.line_results, vec![None, None]);

    // OP_IS_INTEGER with fail label 0 and a compact operand that forces
    // decode_nbits_integer for a >64-bit integer encoding.
    let mut code = vec![45, 0x05, 0xF9, 0x10];
    code.extend_from_slice(&[0u8; 10]);
    code.push(3);
    let beam = beam_with_code(&code, Vec::new());
    let det = load_beam_detailed(&beam, 0, &[]);
    assert!(det.loaded && !det.leaked);
    assert_eq!(det.name, b"m".to_vec());
    if !atomvm_ephyra::avm_no_emu() {
        assert!(det.end_instruction_ii > 0);
    }
}

#[test]
fn module_load_allocation_failure_sweep_for_literals_and_lines() {
    let table = encode_literal_table(&[vec![131, 97, 7]]);
    let lit_payload = encode_literal_chunk_payload(LiteralChunkKind::LitTCompressed, &table);
    let lit_beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitT",
        data: lit_payload,
    }]);
    let lit_base = load_beam_detailed(&lit_beam, 0, &[]);
    assert!(lit_base.loaded && !lit_base.leaked);
    assert_eq!(lit_base.literals_count, 1);
    assert_eq!(lit_base.literals, vec![Some(CompareTerm::Int(7))]);

    for fail_at in 1..=(lit_base.alloc_calls as i32 + 1) {
        let det = load_beam_detailed(&lit_beam, fail_at, &[]);
        assert!(!det.leaked, "lit_beam leaked at fail_at={fail_at}");
        if fail_at <= lit_base.alloc_calls as i32 {
            assert!(det.malloc_triggered, "lit_beam fail_at={fail_at} did not trigger");
            assert!(!det.loaded, "lit_beam fail_at={fail_at}/{} unexpectedly loaded", lit_base.alloc_calls);
            assert_eq!(
                det.load_result, MODULE_ERROR_FAILED_ALLOCATION,
                "lit_beam fail_at={fail_at}"
            );
        } else {
            assert!(det.loaded && !det.malloc_triggered);
            assert_eq!(det.load_result, MODULE_LOAD_OK);
            assert_eq!(det.literals, vec![Some(CompareTerm::Int(7))]);
        }
    }

    if atomvm_ephyra::avm_no_emu() {
        return;
    }
    // A valid Line table plus an OP_LINE instruction exercises line-ref and
    // line-offset allocations (which gracefully degrade to no line info on OOM).
    let mut line_chunk = Vec::new();
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.extend_from_slice(&2u32.to_be_bytes());
    line_chunk.extend_from_slice(&0u32.to_be_bytes());
    line_chunk.push(0x11);
    line_chunk.push(0x21);
    let line_beam = beam_with_code(
        &[153, 0x10, 153, 0x20, 3],
        vec![IffChunk {
            name: *b"Line",
            data: line_chunk,
        }],
    );
    let line_base = load_beam_detailed(&line_beam, 0, &[1, 3]);
    assert!(line_base.loaded && !line_base.leaked && line_base.has_line_chunk);
    assert_eq!(line_base.line_refs_offsets_count, 2);
    assert_eq!(
        line_base.line_results,
        vec![Some((1, Vec::new())), Some((2, Vec::new()))]
    );
    let mut failed_count = 0usize;
    let mut degraded_count = 0usize;
    for fail_at in 1..=(line_base.alloc_calls as i32 + 1) {
        let det = load_beam_detailed(&line_beam, fail_at, &[1, 3]);
        assert!(!det.leaked, "line_beam leaked at fail_at={fail_at}");
        if fail_at <= line_base.alloc_calls as i32 {
            assert!(det.malloc_triggered, "line_beam fail_at={fail_at} did not trigger");
            if det.loaded {
                degraded_count += 1;
                assert_eq!(det.load_result, MODULE_LOAD_OK);
                assert!(
                    !det.has_line_chunk && det.line_results == vec![None, None],
                    "line_beam fail_at={fail_at} degraded load kept line chunk"
                );
            } else {
                failed_count += 1;
                assert_eq!(det.load_result, MODULE_ERROR_FAILED_ALLOCATION);
            }
        } else {
            assert!(det.loaded && !det.malloc_triggered && det.has_line_chunk);
            assert_eq!(det.load_result, MODULE_LOAD_OK);
            assert_eq!(det.line_refs_offsets_count, 2);
            assert_eq!(
                det.line_results,
                vec![Some((1, Vec::new())), Some((2, Vec::new()))]
            );
        }
    }
    assert!(failed_count > 0 && degraded_count > 0, "failed={failed_count} degraded={degraded_count}");
}

#[ephyra::test(gen = module_oom_cases())]
fn module_load_oom_sweep_matches_model(case: ModuleOomCase) {
    let mut atoms = vec![b"oommod".to_vec()];
    for i in 0..case.imports.max(case.exports) {
        atoms.push(format!("f{i}").into_bytes());
    }
    let mut chunks = Vec::new();
    let mut at_data = (atoms.len() as u32).to_be_bytes().to_vec();
    for a in &atoms {
        at_data.push(a.len() as u8);
        at_data.extend_from_slice(a);
    }
    chunks.push(IffChunk { name: *b"AtU8", data: at_data });
    let mut imp_data = (case.imports as u32).to_be_bytes().to_vec();
    for i in 0..case.imports {
        imp_data.extend_from_slice(&1u32.to_be_bytes());
        imp_data.extend_from_slice(&((i + 2) as u32).to_be_bytes());
        imp_data.extend_from_slice(&0u32.to_be_bytes());
    }
    chunks.push(IffChunk { name: *b"ImpT", data: imp_data });
    let mut exp_data = (case.exports as u32).to_be_bytes().to_vec();
    for i in 0..case.exports {
        exp_data.extend_from_slice(&((i + 2) as u32).to_be_bytes());
        exp_data.extend_from_slice(&0u32.to_be_bytes());
        exp_data.extend_from_slice(&0u32.to_be_bytes());
    }
    chunks.push(IffChunk { name: *b"ExpT", data: exp_data });
    let mut code_data = vec![0u8; 20];
    if case.exports > 0 {
        code_data[12..16].copy_from_slice(&1u32.to_be_bytes());
    }
    if case.has_lines {
        code_data.extend_from_slice(&[153, 0x10, 3]);
        let mut lc = Vec::new();
        lc.extend_from_slice(&0u32.to_be_bytes());
        lc.extend_from_slice(&0u32.to_be_bytes());
        lc.extend_from_slice(&0u32.to_be_bytes());
        lc.extend_from_slice(&1u32.to_be_bytes());
        lc.extend_from_slice(&0u32.to_be_bytes());
        lc.push(0x11);
        chunks.push(IffChunk { name: *b"Line", data: lc });
    } else {
        code_data.push(3);
    }
    chunks.push(IffChunk { name: *b"Code", data: code_data });
    if case.has_literals {
        let table = encode_literal_table(&[vec![131, 97, 9]]);
        let payload = encode_literal_chunk_payload(LiteralChunkKind::LitTCompressed, &table);
        chunks.push(IffChunk { name: *b"LitT", data: payload });
    }
    let beam = encode_beam(&IffCase { chunks });
    let base = load_beam_detailed(&beam, 0, &[1]);
    assert!(
        base.loaded && !base.leaked,
        "case={case:?} loaded={} leaked={} alloc_calls={}",
        base.loaded,
        base.leaked,
        base.alloc_calls
    );
    for fail_at in 1..=(base.alloc_calls as i32 + 1) {
        let det = load_beam_detailed(&beam, fail_at, &[1]);
        assert!(!det.leaked, "case={case:?} fail_at={fail_at} leaked");
        if fail_at > base.alloc_calls as i32 {
            assert!(det.loaded && !det.malloc_triggered);
            assert_eq!(det.load_result, MODULE_LOAD_OK);
            assert_eq!(det.has_line_chunk, case.has_lines);
            assert_eq!(det.literals_count, u64::from(case.has_literals));
        } else {
            assert!(det.malloc_triggered);
            if det.loaded {
                assert_eq!(det.load_result, MODULE_LOAD_OK);
                assert!(
                    case.has_lines && !det.has_line_chunk,
                    "unexpected success on OOM for case={case:?} fail_at={fail_at}"
                );
            } else {
                assert_eq!(det.load_result, MODULE_ERROR_FAILED_ALLOCATION);
            }
        }
    }
}


#[test]
fn module_extra_lookup_and_resolution_paths() {
    let mut case = table_case(None);
    // Two unresolved imports let the first resolution exercise the native
    // function wrapper and the second the emulated function wrapper.
    case.imports = vec![[1, 2, 0], [1, 2, 0]];
    let beam = encode_module_table_case(&case);
    assert!(unsafe { ffi::avm_shim_module_extra_run(beam.as_ptr(), beam.len()) });
}

#[test]
fn module_line_chunks_reject_bad_tags() {
    for tag in [0x00u8, 0x79u8] {
        let mut chunk = Vec::new();
        chunk.extend_from_slice(&0u32.to_be_bytes());
        chunk.extend_from_slice(&0u32.to_be_bytes());
        chunk.extend_from_slice(&0u32.to_be_bytes());
        chunk.extend_from_slice(&1u32.to_be_bytes());
        chunk.extend_from_slice(&0u32.to_be_bytes());
        chunk.push(tag);
        let beam = encode_module_beam_with_line(&chunk);
        let det = load_beam_detailed(&beam, 0, &[0, 1]);
        assert!(det.loaded && !det.leaked, "tag={tag:#x}");
        assert!(!det.has_line_chunk, "tag={tag:#x} must reject line chunk");
        assert_eq!(det.line_refs_offsets_count, 0, "tag={tag:#x}");
        assert_eq!(det.line_results, vec![None, None], "tag={tag:#x}");
    }
}

#[test]
fn module_load_rejects_invalid_long_atom_encoding() {
    // AtU8 with negative count selects long encoding; 0x18 has both length
    // extension bits set, which read_encoded_len reports as invalid.
    let atoms_data = vec![0xFF, 0xFF, 0xFF, 0xFF, 0x18];
    let mut code_data = vec![0u8; 20];
    code_data.push(3);
    let beam = encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: atoms_data,
            },
            IffChunk {
                name: *b"Code",
                data: code_data,
            },
            IffChunk {
                name: *b"ImpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
            IffChunk {
                name: *b"ExpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
        ],
    });
    assert!(load_beam(&beam).is_none());
}

fn read_u32le(buf: &[u8], pos: &mut usize) -> u32 {
    let v = u32::from_le_bytes(buf[*pos..*pos + 4].try_into().unwrap());
    *pos += 4;
    v
}

fn read_u64le(buf: &[u8], pos: &mut usize) -> u64 {
    let v = u64::from_le_bytes(buf[*pos..*pos + 8].try_into().unwrap());
    *pos += 8;
    v
}

fn run_module_introspect(case: &ModuleIntrospectCase) {
    let beam = encode_module_introspect_beam(case);
    let target = encode_module_introspect_target(case);
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_module_introspect_run(
            beam.as_ptr(),
            beam.len(),
            if target.is_empty() {
                std::ptr::null()
            } else {
                target.as_ptr()
            },
            target.len(),
            if case.str_offsets.is_empty() {
                std::ptr::null()
            } else {
                case.str_offsets.as_ptr()
            },
            case.str_offsets.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "module_introspect shim failed: case={case:?}");
    out.truncate(out_len);
    let mut pos = 0usize;

    // 1. Exported functions list (reverse order of ExpT)
    let exp_count = read_u32le(&out, &mut pos) as usize;
    assert_eq!(exp_count, case.exports.len(), "exp_count case={case:?}");
    let (exp_list, used) = parse_compare_desc_prefix(&out[pos..]).expect("exp_list desc");
    pos += used;
    let mut expected_exports: Vec<CompareTerm> = case
        .exports
        .iter()
        .rev()
        .map(|&[f_atom, arity, _]| {
            CompareTerm::Tuple(vec![
                CompareTerm::Atom(case.atoms[(f_atom - 1) as usize].clone()),
                CompareTerm::Int(arity as i64),
            ])
        })
        .collect();
    let expected_list = if expected_exports.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(expected_exports.drain(..).collect(), Box::new(CompareTerm::Nil))
    };
    assert_eq!(exp_list, expected_list, "exports list case={case:?}");

    // 2. Fun table accessors
    let funs_count = read_u32le(&out, &mut pos) as usize;
    let expected_funs = case.funs.as_deref().unwrap_or(&[]);
    assert_eq!(funs_count, expected_funs.len(), "funs_count case={case:?}");
    for &[_, arity, label, old_index, n_freeze, old_uniq] in expected_funs {
        let got_label = read_u32le(&out, &mut pos);
        let got_arity = read_u32le(&out, &mut pos);
        let got_freeze = read_u32le(&out, &mut pos);
        let got_old_index = read_u32le(&out, &mut pos);
        let got_old_uniq = read_u32le(&out, &mut pos);
        assert_eq!(
            (got_label, got_arity, got_freeze, got_old_index, got_old_uniq),
            (label, arity, n_freeze, old_index, old_uniq),
            "fun entry mismatch case={case:?}"
        );
    }

    // 3. String table offsets
    let str_count = read_u32le(&out, &mut pos) as usize;
    assert_eq!(str_count, case.str_offsets.len());
    for &offset in &case.str_offsets {
        let found = out[pos] != 0;
        pos += 1;
        let expected_str = case.str_table.as_ref().and_then(|st| {
            let off = offset as usize;
            (off < st.len()).then(|| &st[off..])
        });
        match expected_str {
            Some(exp_bytes) => {
                assert!(found, "expected str at offset {offset} case={case:?}");
                let rem = read_u64le(&out, &mut pos) as usize;
                assert_eq!(rem, exp_bytes.len(), "str rem case={case:?}");
                assert_eq!(&out[pos..pos + rem], exp_bytes, "str bytes case={case:?}");
                pos += rem;
            }
            None => {
                assert!(!found, "expected None str at offset {offset} case={case:?}");
            }
        }
    }

    // 4. Imported functions & module_resolve_function0
    let imp_count = read_u32le(&out, &mut pos) as usize;
    assert_eq!(imp_count, case.imports.len(), "imp_count case={case:?}");
    for &[m_atom, f_atom, arity] in &case.imports {
        let expected_m = &case.atoms[(m_atom - 1) as usize];
        let expected_f = &case.atoms[(f_atom - 1) as usize];
        let (got_m, used) = parse_compare_desc_prefix(&out[pos..]).expect("mod atom");
        pos += used;
        let (got_f, used) = parse_compare_desc_prefix(&out[pos..]).expect("fun atom");
        pos += used;
        assert_eq!(got_m, CompareTerm::Atom(expected_m.clone()));
        assert_eq!(got_f, CompareTerm::Atom(expected_f.clone()));

        let was_unresolved = out[pos] != 0;
        let resolved_kind = out[pos + 1];
        pos += 2;
        assert!(was_unresolved, "non-BIF import should start unresolved: {case:?}");

        let expected_resolved = case
            .target_name
            .as_ref()
            .filter(|tn| tn.as_slice() == expected_m.as_slice())
            .and_then(|tn| {
                case.target_exports
                    .iter()
                    .find(|(ef, ea, _)| ef.as_slice() == expected_f.as_slice() && *ea == arity)
                    .map(|&(_, _, el)| (tn.clone(), el))
            });
        match expected_resolved {
            Some((exp_mod, exp_label)) => {
                assert_eq!(resolved_kind, 1, "expected resolved ModuleFunction case={case:?}");
                let (got_target, used) = parse_compare_desc_prefix(&out[pos..]).expect("target mod");
                pos += used;
                let got_label = read_u32le(&out, &mut pos);
                assert_eq!(got_target, CompareTerm::Atom(exp_mod));
                assert_eq!(got_label, exp_label);
            }
            None => {
                assert_eq!(resolved_kind, 0, "expected NULL resolution case={case:?}");
            }
        }
    }
    assert_eq!(pos, out.len(), "trailing bytes in introspect shim output");
}

#[ephyra::test(gen = module_introspect_cases())]
fn module_introspect_matches_model(case: ModuleIntrospectCase) {
    run_module_introspect(&case);
}

#[test]
fn module_introspect_deterministic_resolution_and_tables() {
    let base = ModuleIntrospectCase {
        atoms: vec![
            b"caller".to_vec(),
            b"callee".to_vec(),
            b"no_such_mod".to_vec(),
            b"ok_fn".to_vec(),
            b"missing_fn".to_vec(),
        ],
        long_format: true,
        exports: vec![[4, 0, 1], [5, 2, 2]],
        imports: vec![
            [2, 4, 0], // resolved
            [2, 5, 0], // missing export
            [3, 4, 0], // missing module
        ],
        funs: Some(vec![[4, 1, 1, 7, 2, 0x1234_5678]]),
        str_table: Some(b"hello\0world".to_vec()),
        str_offsets: vec![0, 6, 10, 11, 99],
        target_name: Some(b"callee".to_vec()),
        target_exports: vec![(b"ok_fn".to_vec(), 0, 1)],
    };
    run_module_introspect(&base);

    // Without FunT or StrT
    let bare = ModuleIntrospectCase {
        funs: None,
        str_table: None,
        str_offsets: vec![0, 1],
        exports: vec![],
        target_name: None,
        target_exports: vec![],
        ..base
    };
    run_module_introspect(&bare);
}
