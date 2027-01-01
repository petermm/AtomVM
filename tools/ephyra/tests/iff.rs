//! Properties for the BEAM IFF scanner in `src/libAtomVM/iff.c`.
//!
//! Generated BEAM files are well formed (`FOR1`, size, `BEAM`, aligned
//! chunks), so the model is simply the last occurrence of each known chunk
//! name. Deterministic tests then probe malformed files: truncated trailing
//! chunk headers and chunk sizes that run past the end of the file (or wrap
//! the advance arithmetic) must terminate the scan instead of reading out of
//! bounds or looping forever.

use atomvm_ephyra::{
    encode_beam, encode_module_table_case, ffi, iff_align4, iff_cases, iff_malformed_cases,
    module_table_cases, IffCase, IffChunk, IffRawCase, ModuleTableCase,
    IFF_TABLE_LEN as MAX_OFFS,
};

fn is_valid_beam(buf: &[u8]) -> bool {
    unsafe { ffi::avm_shim_iff_is_valid_beam(buf.as_ptr(), buf.len()) }
}

fn scan(buf: &[u8]) -> (bool, [usize; MAX_OFFS], [usize; MAX_OFFS]) {
    let mut offsets = [usize::MAX; MAX_OFFS];
    let mut sizes = [usize::MAX; MAX_OFFS];
    let ok = unsafe {
        ffi::avm_shim_scan_iff(
            buf.as_ptr(),
            buf.len(),
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        )
    };
    (ok, offsets, sizes)
}

fn scan_beam(buf: &[u8]) -> (bool, [usize; MAX_OFFS], [usize; MAX_OFFS]) {
    let mut offsets = [usize::MAX; MAX_OFFS];
    let mut sizes = [usize::MAX; MAX_OFFS];
    let ok = unsafe {
        ffi::avm_shim_scan_beam_module(
            buf.as_ptr(),
            buf.len(),
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        )
    };
    (ok, offsets, sizes)
}

fn model_scan_iff(buf: &[u8]) -> (bool, [usize; MAX_OFFS], [usize; MAX_OFFS]) {
    let mut offsets = [0usize; MAX_OFFS];
    let mut sizes = [0usize; MAX_OFFS];
    if buf.len() < 12 {
        return (false, offsets, sizes);
    }
    let iff_size = u32::from_be_bytes(buf[4..8].try_into().unwrap()) as usize;
    if buf.len() < iff_size {
        return (false, offsets, sizes);
    }
    let scan_limit = if buf.len() - iff_size >= 8 {
        iff_size + 8
    } else {
        buf.len()
    };
    let mut pos = 12usize;
    while pos + 8 <= scan_limit {
        let name: [u8; 4] = buf[pos..pos + 4].try_into().unwrap();
        let chunk_size = u32::from_be_bytes(buf[pos + 4..pos + 8].try_into().unwrap()) as usize;
        if let Some(index) = known_index(&name) {
            offsets[index] = pos;
            sizes[index] = chunk_size;
        }
        if chunk_size > scan_limit - pos - 8 {
            return (false, offsets, sizes);
        }
        pos = pos.saturating_add(iff_align4(chunk_size).saturating_add(8));
    }
    (true, offsets, sizes)
}

fn model_is_valid_atoms_table(table: &[u8]) -> Option<u32> {
    let mut count = u32::from_be_bytes(table[0..4].try_into().unwrap());
    let is_long_format = (count & 0x8000_0000) != 0;
    if is_long_format {
        count = count.wrapping_neg();
    }
    let mut pos = 4usize;
    for _ in 0..count {
        if pos >= table.len() {
            return None;
        }
        let mut atom_len = table[pos] as usize;
        pos += 1;
        if is_long_format {
            if (atom_len & 0x8) == 0 {
                atom_len >>= 4;
            } else if (atom_len & 0x10) == 0 && pos < table.len() {
                atom_len = ((atom_len >> 5) << 8) | (table[pos] as usize);
                pos += 1;
            } else {
                return None;
            }
        }
        if atom_len > table.len() - pos {
            return None;
        }
        pos += atom_len;
    }
    (count > 0).then_some(count)
}

fn model_is_valid_atom_index(data: &[u8], atoms_count: u32) -> bool {
    let index = u32::from_be_bytes(data[0..4].try_into().unwrap());
    index > 0 && index <= atoms_count
}

fn model_is_valid_imports_table(table: &[u8], atoms_count: u32) -> bool {
    let count = u32::from_be_bytes(table[0..4].try_into().unwrap()) as usize;
    if count > (table.len() - 4) / 12 {
        return false;
    }
    for i in 0..count {
        let entry = &table[4 + i * 12..4 + (i + 1) * 12];
        if !model_is_valid_atom_index(&entry[0..4], atoms_count)
            || !model_is_valid_atom_index(&entry[4..8], atoms_count)
        {
            return false;
        }
    }
    true
}

fn model_is_valid_functions_table(
    table: &[u8],
    entry_size: usize,
    atoms_count: u32,
    labels_count: u32,
) -> bool {
    let count = u32::from_be_bytes(table[0..4].try_into().unwrap()) as usize;
    if count > (table.len() - 4) / entry_size {
        return false;
    }
    for i in 0..count {
        let entry = &table[4 + i * entry_size..4 + (i + 1) * entry_size];
        let label = u32::from_be_bytes(entry[8..12].try_into().unwrap());
        if !model_is_valid_atom_index(&entry[0..4], atoms_count) || label >= labels_count {
            return false;
        }
    }
    true
}

fn model_scan_beam_module(buf: &[u8]) -> (bool, [usize; MAX_OFFS], [usize; MAX_OFFS]) {
    let (ok, offsets, sizes) = model_scan_iff(buf);
    if !ok {
        return (false, offsets, sizes);
    }
    if sizes[0] < 4 || sizes[4] < 4 || sizes[2] < 4 {
        return (false, offsets, sizes);
    }
    if (offsets[3] != 0 && sizes[3] < 4) || (offsets[7] != 0 && sizes[7] < 4) {
        return (false, offsets, sizes);
    }
    let code_ok = if offsets[1] != 0 {
        sizes[1] >= 20
    } else {
        offsets[10] != 0
    };
    if !code_ok {
        return (false, offsets, sizes);
    }
    let at_slice = &buf[offsets[0] + 8..offsets[0] + 8 + sizes[0]];
    let Some(atoms_count) = model_is_valid_atoms_table(at_slice) else {
        return (false, offsets, sizes);
    };
    let imp_slice = &buf[offsets[4] + 8..offsets[4] + 8 + sizes[4]];
    if !model_is_valid_imports_table(imp_slice, atoms_count) {
        return (false, offsets, sizes);
    }
    let labels_count = if offsets[1] != 0 {
        u32::from_be_bytes(
            buf[offsets[1] + 8 + 12..offsets[1] + 8 + 16]
                .try_into()
                .unwrap(),
        )
    } else {
        u32::MAX
    };
    for &(sec, entry_size) in &[(2usize, 12usize), (3, 12), (7, 24)] {
        if offsets[sec] != 0 {
            let slice = &buf[offsets[sec] + 8..offsets[sec] + 8 + sizes[sec]];
            if !model_is_valid_functions_table(slice, entry_size, atoms_count, labels_count) {
                return (false, offsets, sizes);
            }
        }
    }
    (true, offsets, sizes)
}

fn known_index(name: &[u8; 4]) -> Option<usize> {
    Some(match name {
        b"AtU8" => 0,
        b"Code" => 1,
        b"ExpT" => 2,
        b"LocT" => 3,
        b"ImpT" => 4,
        b"LitT" => 5,
        b"LitU" => 6,
        b"FunT" => 7,
        b"StrT" => 8,
        b"Line" => 9,
        b"avmN" => 10,
        b"Type" => 11,
        b"Recs" => 12,
        _ => return None,
    })
}

#[ephyra::test(gen = iff_cases())]
fn scan_iff_matches_model(case: IffCase) {
    let beam = encode_beam(&case);
    assert!(is_valid_beam(&beam), "case={case:?}");

    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    let mut pos = 12usize;
    for chunk in &case.chunks {
        if let Some(index) = known_index(&chunk.name) {
            expected_offsets[index] = pos;
            expected_sizes[index] = chunk.data.len();
        }
        pos += 8 + iff_align4(chunk.data.len());
    }
    assert_eq!(pos, beam.len(), "case={case:?}");

    let (ok, offsets, sizes) = scan(&beam);
    assert!(ok, "case={case:?}");
    assert_eq!(offsets, expected_offsets, "case={case:?}");
    assert_eq!(sizes, expected_sizes, "case={case:?}");
}

#[test]
fn iff_is_valid_beam_checks_for1() {
    assert!(is_valid_beam(b"FOR1"));
    assert!(is_valid_beam(b"FOR1anything"));
    assert!(!is_valid_beam(b"FOR2"));
    assert!(!is_valid_beam(b"BEAM"));
    assert!(!is_valid_beam(b"FOR"));
    assert!(!is_valid_beam(b""));
}

fn beam_with_chunks(chunks: Vec<IffChunk>) -> Vec<u8> {
    encode_beam(&IffCase { chunks })
}

fn set_be32(buf: &mut [u8], offset: usize, value: u32) {
    buf[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
}

/// Builds a file whose chunk header starts near the end: the declared size
/// covers only a `FOR1` header and one chunk, and the buffer then ends four
/// bytes into a second chunk header (no room for its size field).
#[test]
fn scan_iff_stops_at_truncated_chunk_header() {
    let mut beam = beam_with_chunks(vec![IffChunk {
        name: *b"AtU8",
        data: vec![1, 2, 3, 4],
    }]);
    // Append only the name of a second chunk: the scan must not read the
    // missing size field past the allocation (boxed slice: exact fit).
    beam.extend_from_slice(b"Code");
    let boxed: Box<[u8]> = beam.into_boxed_slice();
    let (ok, offsets, sizes) = scan(&boxed);
    assert!(ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[0] = 12;
    expected_sizes[0] = 4;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
    assert_eq!(offsets[1], 0);
    assert_eq!(sizes[1], 0);
}

#[test]
fn scan_iff_header_only_file_has_no_sections() {
    // A bare 12-byte header (iff_size = 4) contains no chunk header.
    let mut beam = Vec::from(*b"FOR1");
    beam.extend_from_slice(&4u32.to_be_bytes());
    beam.extend_from_slice(b"BEAM");
    let boxed: Box<[u8]> = beam.into_boxed_slice();
    let (ok, offsets, sizes) = scan(&boxed);
    assert!(ok);
    assert_eq!(offsets, [0; MAX_OFFS]);
    assert_eq!(sizes, [0; MAX_OFFS]);
}

#[test]
fn scan_iff_chunk_size_past_eof_terminates_scan() {
    let mut beam = beam_with_chunks(vec![
        IffChunk {
            name: *b"AtU8",
            data: vec![1, 2, 3, 4],
        },
        IffChunk {
            name: *b"Code",
            data: vec![5, 6, 7, 8],
        },
    ]);
    // The chunk claims to be far larger than the remaining file. Its header
    // is still recorded, but the scan must stop instead of following the
    // bogus size to the next "chunk".
    set_be32(&mut beam, 12 + 4, 0x0000_1000);
    let (ok, offsets, sizes) = scan(&beam);
    assert!(!ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[0] = 12;
    expected_sizes[0] = 0x0000_1000;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
}

#[test]
fn scan_iff_wrapping_chunk_size_terminates_scan() {
    let mut beam = beam_with_chunks(vec![IffChunk {
        name: *b"AtU8",
        data: vec![1, 2, 3, 4],
    }]);
    // size + 8 wraps to a small value in 32-bit arithmetic; the advance must
    // not wrap around and rescan (loop forever).
    set_be32(&mut beam, 12 + 4, 0xFFFF_FFF8);
    let (ok, offsets, sizes) = scan(&beam);
    assert!(!ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[0] = 12;
    expected_sizes[0] = 0xFFFF_FFF8;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
}

#[test]
fn scan_iff_rejects_short_buffers() {
    let short = b"FOR1\0\0\0\x04BEA";
    let (ok, offsets, sizes) = scan(short);
    assert!(!ok);
    assert_eq!(offsets, [0; MAX_OFFS]);
    assert_eq!(sizes, [0; MAX_OFFS]);

    let mut truncated = Vec::from(*b"FOR1");
    truncated.extend_from_slice(&32u32.to_be_bytes());
    truncated.extend_from_slice(b"BEAM");
    let (ok, offsets, sizes) = scan(&truncated);
    assert!(!ok);
    assert_eq!(offsets, [0; MAX_OFFS]);
    assert_eq!(sizes, [0; MAX_OFFS]);
}

#[test]
fn scan_iff_zero_size_chunk_advances_by_header() {
    let beam = beam_with_chunks(vec![
        IffChunk {
            name: *b"AtU8",
            data: Vec::new(),
        },
        IffChunk {
            name: *b"Code",
            data: vec![9; 5],
        },
    ]);
    let (ok, offsets, sizes) = scan(&beam);
    assert!(ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[0] = 12;
    expected_sizes[0] = 0;
    expected_offsets[1] = 20;
    expected_sizes[1] = 5;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
}

#[test]
fn scan_iff_handles_misaligned_buffer() {
    let beam = beam_with_chunks(vec![IffChunk {
        name: *b"AtU8",
        data: vec![1, 2, 3, 4],
    }]);
    let mut storage = vec![0xAAu8];
    storage.extend_from_slice(&beam);
    let mut offsets = [usize::MAX; MAX_OFFS];
    let mut sizes = [usize::MAX; MAX_OFFS];
    let ok = unsafe {
        ffi::avm_shim_scan_iff(
            storage.as_ptr().add(1),
            beam.len(),
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        )
    };
    assert!(ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[0] = 12;
    expected_sizes[0] = 4;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
}

#[test]
fn scan_iff_last_duplicate_chunk_wins() {
    let beam = beam_with_chunks(vec![
        IffChunk {
            name: *b"StrT",
            data: vec![1, 2, 3, 4],
        },
        IffChunk {
            name: *b"StrT",
            data: vec![1, 2],
        },
    ]);
    let (ok, offsets, sizes) = scan(&beam);
    assert!(ok);
    let mut expected_offsets = [0usize; MAX_OFFS];
    let mut expected_sizes = [0usize; MAX_OFFS];
    expected_offsets[8] = 24;
    expected_sizes[8] = 2;
    assert_eq!(offsets, expected_offsets);
    assert_eq!(sizes, expected_sizes);
}

#[ephyra::test(gen = iff_malformed_cases())]
fn scan_iff_malformed_matches_model(case: IffRawCase) {
    let expected = model_scan_iff(&case.bytes);
    let actual = scan(&case.bytes);
    assert_eq!(actual, expected, "bytes={:?}", case.bytes);
}

#[ephyra::test(gen = iff_malformed_cases())]
fn scan_beam_module_malformed_matches_model(case: IffRawCase) {
    let expected = model_scan_beam_module(&case.bytes);
    let actual = scan_beam(&case.bytes);
    assert_eq!(actual, expected, "bytes={:?}", case.bytes);
}

#[ephyra::test(gen = module_table_cases())]
fn scan_beam_module_table_cases_match_model(case: ModuleTableCase) {
    let beam = encode_module_table_case(&case);
    let expected = model_scan_beam_module(&beam);
    let actual = scan_beam(&beam);
    assert_eq!(actual, expected, "case={case:?}");
}
