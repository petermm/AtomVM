//! Properties for the BEAM IFF scanner in `src/libAtomVM/iff.c`.
//!
//! Generated BEAM files are well formed (`FOR1`, size, `BEAM`, aligned
//! chunks), so the model is simply the last occurrence of each known chunk
//! name. Deterministic tests then probe malformed files: truncated trailing
//! chunk headers and chunk sizes that run past the end of the file (or wrap
//! the advance arithmetic) must terminate the scan instead of reading out of
//! bounds or looping forever.

use atomvm_ephyra::{encode_beam, ffi, iff_align4, iff_cases, IffCase, IffChunk};

const MAX_OFFS: usize = 12;

fn is_valid_beam(buf: &[u8]) -> bool {
    unsafe { ffi::avm_shim_iff_is_valid_beam(buf.as_ptr(), buf.len()) }
}

fn scan(buf: &[u8]) -> ([usize; MAX_OFFS], [usize; MAX_OFFS]) {
    let mut offsets = [usize::MAX; MAX_OFFS];
    let mut sizes = [usize::MAX; MAX_OFFS];
    unsafe {
        ffi::avm_shim_scan_iff(
            buf.as_ptr(),
            buf.len() as i32,
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        )
    };
    (offsets, sizes)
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

    let (offsets, sizes) = scan(&beam);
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
    let (offsets, sizes) = scan(&boxed);
    assert_eq!(offsets[0], 12);
    assert_eq!(sizes[0], 4);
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
    let (offsets, sizes) = scan(&boxed);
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
    let (offsets, sizes) = scan(&beam);
    assert_eq!(offsets[0], 12);
    assert_eq!(sizes[0], 0x0000_1000);
    assert_eq!(offsets[1], 0);
    assert_eq!(sizes[1], 0);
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
    let (offsets, sizes) = scan(&beam);
    assert_eq!(offsets[0], 12);
    assert_eq!(sizes[0], 0xFFFF_FFF8);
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
    let (offsets, sizes) = scan(&beam);
    assert_eq!(offsets[0], 12);
    assert_eq!(sizes[0], 0);
    assert_eq!(offsets[1], 20);
    assert_eq!(sizes[1], 5);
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
    unsafe {
        ffi::avm_shim_scan_iff(
            storage.as_ptr().add(1),
            beam.len() as i32,
            offsets.as_mut_ptr(),
            sizes.as_mut_ptr(),
        );
    }
    assert_eq!(offsets[0], 12);
    assert_eq!(sizes[0], 4);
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
    let (offsets, sizes) = scan(&beam);
    assert_eq!(offsets[8], 24);
    assert_eq!(sizes[8], 2);
}
