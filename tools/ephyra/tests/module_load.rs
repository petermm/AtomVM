//! Properties for BEAM module loading (`module_new_from_iff_binary`) over
//! generated minimal modules: an atoms table (short or long encoding), an
//! import table, an export table, and a code chunk containing a single
//! int_call_end. Loading must succeed and report back the module name, the
//! local atoms in order, the imports, and export label searches.

use atomvm_ephyra::{
    beam_cases, encode_beam, encode_literal_chunk_payload, encode_literal_table,
    encode_module_beam, encode_module_beam_with_chunks, encode_module_beam_with_line,
    encode_module_beam_with_line_lookup, encode_module_beam_with_literal,
    encode_module_beam_with_type, encode_module_table_case, ffi, module_line_cases,
    module_line_lookup_cases, module_line_lookup_expected, module_literal_cases,
    module_table_cases, module_type_cases, module_type_expected, parse_compare_desc_prefix,
    BeamCase, CompareTerm, IffCase, IffChunk, LiteralChunkKind, ModuleCorruption, ModuleLineCase,
    ModuleLineEntry, ModuleLineLookupCase, ModuleLiteralCase, ModuleTable, ModuleTableCase,
    ModuleTypeCase,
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
    let loaded = load_beam(&encode_module_table_case(&case)).is_some();
    assert_eq!(loaded, case.corruption.is_none(), "case={case:?}");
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

#[ephyra::test(gen = module_line_cases())]
fn module_load_handles_line_chunks_safely(case: ModuleLineCase) {
    let beam = encode_module_beam_with_line(&case.chunk);
    let loaded = load_beam(&beam)
        .unwrap_or_else(|| panic!("valid module with Line chunk must load: {case:?}"));
    assert_eq!(loaded.name, b"m".to_vec(), "case={case:?}");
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
fn module_load_fail_at_worker() {
    if let Ok(value) = std::env::var("EPH_MFAT") {
        let fail_at: i32 = value.parse().unwrap();
        let beam = encode_module_table_case(&table_case(None));
        let global = Global::new();
        let mut out = vec![0u8; 1 << 16];
        let mut out_len = 0usize;
        unsafe { ffi::avm_shim_set_malloc_fail_at(fail_at) };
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
        unsafe { ffi::avm_shim_clear_malloc_fail() };
        let result = if !ok {
            "SHIMFAIL"
        } else if out_len == 0 || out[0] == 0 {
            "FAILED"
        } else {
            "LOADED"
        };
        println!("RESULT={result}");
    }
}

fn load_beam_with_fail(beam: &[u8], fail_at: i32) -> bool {
    let global = Global::new();
    let mut out = vec![0u8; 1 << 16];
    let mut out_len = 0usize;
    unsafe { ffi::avm_shim_set_malloc_fail_at(fail_at) };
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
    unsafe { ffi::avm_shim_clear_malloc_fail() };
    assert!(ok, "shim failed for fail_at={fail_at}");
    out_len > 0 && out[0] != 0
}

#[test]
fn module_load_reports_allocation_failures() {
    let beam = encode_module_table_case(&table_case(None));
    // Allocation 2 is the module mutex and aborts inside smp_mutex_create.
    for fail_at in [1, 3, 4, 5, 6] {
        assert!(
            !load_beam_with_fail(&beam, fail_at),
            "fail_at={fail_at} should fail module load"
        );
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
fn module_load_native_chunk_version_and_architecture_errors() {
    let Some(arch) = host_jit_arch() else {
        return;
    };
    // Version mismatch: the chunk is rejected and the module has no code.
    let bad_version = native_only_beam(native_chunk_payload(
        0,
        &[(arch, 1, 0)],
        &[0, 0, 0, 0],
    ));
    assert!(load_beam(&bad_version).is_none());
    // No architecture entry matches the host runtime.
    let bad_arch = native_only_beam(native_chunk_payload(
        1,
        &[(arch.wrapping_add(97), 1, 0)],
        &[0, 0, 0, 0],
    ));
    assert!(load_beam(&bad_arch).is_none());
    // A matching first architecture with a following architecture entry
    // checks the next entry's offset when sizing the code section.
    let two_arch = native_only_beam(native_chunk_payload(
        1,
        &[(arch, 1, 0), (arch.wrapping_add(97), 1, 4)],
        &[0, 0, 0, 0],
    ));
    assert!(load_beam(&two_arch).is_some());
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
    assert!(load_beam(&encode_module_beam_with_line(&line_chunk)).is_some());
    let mut bad_large_int = line_chunk[..line_chunk.len() - 1].to_vec();
    bad_large_int.push(0x09);
    assert!(load_beam(&encode_module_beam_with_line(&bad_large_int)).is_some());

    // OP_IS_INTEGER with fail label 0 and a compact operand that forces
    // decode_nbits_integer for a >64-bit integer encoding.
    let mut code = vec![45, 0x05, 0xF9, 0x10];
    code.extend_from_slice(&[0u8; 10]);
    code.push(3);
    let beam = beam_with_code(&code, Vec::new());
    assert!(load_beam(&beam).is_some());
}

#[test]
fn module_load_allocation_failure_sweep_for_literals_and_lines() {
    let table = encode_literal_table(&[vec![131, 97, 7]]);
    let lit_payload = encode_literal_chunk_payload(LiteralChunkKind::LitTCompressed, &table);
    let lit_beam = encode_module_beam_with_chunks(vec![IffChunk {
        name: *b"LitT",
        data: lit_payload,
    }]);

    // A valid Line table plus an OP_LINE instruction exercises line-ref and
    // line-offset allocations.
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

    for beam in [&lit_beam, &line_beam] {
        let mut succeeded = false;
        for fail_at in 1..=32i32 {
            // Allocation 2 is the module mutex and aborts inside smp_mutex_create.
            if fail_at == 2 {
                continue;
            }
            let global = Global::new();
            let mut out = vec![0u8; 1 << 16];
            let mut out_len = 0usize;
            unsafe { ffi::avm_shim_set_malloc_fail_at(fail_at) };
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
            unsafe { ffi::avm_shim_clear_malloc_fail() };
            assert!(ok, "shim failed for fail_at={fail_at}");
            if out_len > 0 && out[0] != 0 {
                succeeded = true;
            }
        }
        assert!(succeeded, "allocation failures must not reject every load");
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
        assert!(load_beam(&beam).is_some(), "tag={tag:#x}");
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
