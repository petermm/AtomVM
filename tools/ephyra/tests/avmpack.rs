//! Properties for the AVM pack parser in `src/libAtomVM/avmpack.c`.
//!
//! The generator builds packs by construction (magic header, big-endian
//! section headers with NUL-padded names, payloads, and the 16-byte end
//! marker). The expected results are computed from the section list, and every
//! prefix of a generated pack is also checked, so truncations at any point
//! must be handled without reading out of bounds.

use atomvm_ephyra::{
    avmpack_cases, avmpack_corrupt_cases, encode_avmpack, ffi, AvmPackCase, AvmPackCorruptCase,
    AvmPackSection, AVMPACK_END_MARKER_SIZE, AVMPACK_HEADER_SIZE,
};

fn is_valid(pack: &[u8]) -> bool {
    unsafe { ffi::avm_shim_avmpack_is_valid(pack.as_ptr(), pack.len() as u32) }
}

fn is_complete(pack: &[u8]) -> bool {
    unsafe { ffi::avm_shim_avmpack_is_complete(pack.as_ptr(), pack.len()) }
}

fn compute_size(pack: &[u8]) -> Option<u32> {
    let mut real_size = u32::MAX;
    let ok = unsafe {
        ffi::avm_shim_avmpack_compute_size(pack.as_ptr(), pack.len() as u32, &mut real_size)
    };
    ok.then_some(real_size)
}

fn find_by_flag(pack: &[u8], mask: u32, value: u32) -> Option<(u32, u32, Vec<u8>)> {
    let mut offset = u32::MAX;
    let mut size = u32::MAX;
    let mut name = vec![0u8; 512];
    let mut name_len = u32::MAX;
    let found = unsafe {
        ffi::avm_shim_avmpack_find_by_flag(
            pack.as_ptr(),
            pack.len() as u32,
            mask,
            value,
            &mut offset,
            &mut size,
            name.as_mut_ptr(),
            name.len(),
            &mut name_len,
        )
    };
    assert!(found >= 0, "find_by_flag shim failed");
    if found == 0 {
        None
    } else {
        name.truncate(name_len as usize);
        Some((offset, size, name))
    }
}

fn find_by_name(pack: &[u8], query: &[u8]) -> Option<(u32, u32)> {
    let mut offset = u32::MAX;
    let mut size = u32::MAX;
    let found = unsafe {
        ffi::avm_shim_avmpack_find_by_name(
            pack.as_ptr(),
            pack.len() as u32,
            query.as_ptr(),
            query.len(),
            &mut offset,
            &mut size,
        )
    };
    assert!(found >= 0, "find_by_name shim failed");
    (found == 1).then_some((offset, size))
}

#[derive(Debug, PartialEq, Eq)]
struct FoldedSection {
    section_offset: u32,
    section_size: u32,
    flags: u32,
    data_offset: u32,
    data_size: u32,
    name: Vec<u8>,
}

fn fold(pack: &[u8], capacity: usize) -> Vec<FoldedSection> {
    let mut count = u32::MAX;
    let mut section_offsets = vec![u32::MAX; capacity];
    let mut section_sizes = vec![u32::MAX; capacity];
    let mut flags_values = vec![u32::MAX; capacity];
    let mut data_offsets = vec![u32::MAX; capacity];
    let mut data_sizes = vec![u32::MAX; capacity];
    let mut name_lens = vec![u32::MAX; capacity];
    let mut names = vec![0u8; 4096];
    let ok = unsafe {
        ffi::avm_shim_avmpack_fold(
            pack.as_ptr(),
            pack.len() as u32,
            capacity as u32,
            &mut count,
            section_offsets.as_mut_ptr(),
            section_sizes.as_mut_ptr(),
            flags_values.as_mut_ptr(),
            data_offsets.as_mut_ptr(),
            data_sizes.as_mut_ptr(),
            name_lens.as_mut_ptr(),
            names.as_mut_ptr(),
            names.len(),
        )
    };
    assert!(ok, "fold shim overflowed its buffers");
    let mut out = Vec::new();
    let mut name_pos = 0usize;
    for i in 0..count as usize {
        let len = name_lens[i] as usize;
        out.push(FoldedSection {
            section_offset: section_offsets[i],
            section_size: section_sizes[i],
            flags: flags_values[i],
            data_offset: data_offsets[i],
            data_size: data_sizes[i],
            name: names[name_pos..name_pos + len].to_vec(),
        });
        name_pos += len;
    }
    out
}

fn pad4(size: usize) -> usize {
    size.div_ceil(4) * 4
}

fn section_size(section: &AvmPackSection) -> usize {
    12 + pad4(section.name.len() + 1) + section.data.len()
}

/// (section start, data offset) for each section, plus the end marker offset.
fn layout(case: &AvmPackCase) -> (Vec<(usize, usize)>, usize) {
    let mut offset = AVMPACK_HEADER_SIZE;
    let mut positions = Vec::new();
    for section in &case.sections {
        positions.push((offset, offset + 12 + pad4(section.name.len() + 1)));
        offset += section_size(section);
    }
    (positions, offset)
}

#[ephyra::test(gen = avmpack_cases())]
fn avmpack_matches_model(case: AvmPackCase) {
    let pack = encode_avmpack(&case);
    let (positions, end_offset) = layout(&case);
    let real_size = (end_offset + AVMPACK_END_MARKER_SIZE) as u32;

    assert!(is_valid(&pack), "generated pack must be valid: {case:?}");

    assert_eq!(
        is_complete(&pack),
        case.include_end && case.trailing_len == 0,
        "case={case:?}"
    );
    assert_eq!(
        compute_size(&pack),
        case.include_end.then_some(real_size),
        "case={case:?}"
    );

    // find by name: first complete section with a matching name
    let expected_name = case
        .sections
        .iter()
        .zip(positions.iter())
        .find(|(section, _)| section.name == case.name_query)
        .map(|(section, &(_, data_offset))| (data_offset as u32, section.data.len() as u32));
    assert_eq!(
        find_by_name(&pack, &case.name_query),
        expected_name,
        "case={case:?}"
    );

    // find by flag: first matching regular section, otherwise the end marker
    // (flags 0) pseudo-section
    let mut expected_flag = None;
    for (section, &(_, data_offset)) in case.sections.iter().zip(positions.iter()) {
        if section.flags & case.flag_mask == case.flag_value {
            expected_flag = Some((
                data_offset as u32,
                section.data.len() as u32,
                section.name.clone(),
            ));
            break;
        }
    }
    if expected_flag.is_none() && case.include_end && 0 & case.flag_mask == case.flag_value {
        expected_flag = Some((
            (end_offset + AVMPACK_END_MARKER_SIZE) as u32,
            0,
            case.end_name.clone(),
        ));
    }
    assert_eq!(
        find_by_flag(&pack, case.flag_mask, case.flag_value),
        expected_flag,
        "case={case:?}"
    );

    // fold visits every regular section in order, even without the end marker
    let folded = fold(&pack, case.sections.len() + 2);
    assert_eq!(folded.len(), case.sections.len(), "case={case:?}");
    for (folded, (section, &(section_offset, data_offset))) in folded
        .iter()
        .zip(case.sections.iter().zip(positions.iter()))
    {
        assert_eq!(
            *folded,
            FoldedSection {
                section_offset: section_offset as u32,
                section_size: section_size(section) as u32,
                flags: section.flags,
                data_offset: data_offset as u32,
                data_size: section.data.len() as u32,
                name: section.name.clone(),
            },
            "case={case:?}"
        );
        assert_eq!(
            &pack[data_offset..data_offset + section.data.len()],
            &section.data[..]
        );
    }

    // Every truncation must behave like the (shortened) model: only complete
    // sections are visible, and size computations only succeed once the whole
    // end marker fits.
    for prefix in 0..=pack.len() {
        let truncated = &pack[..prefix];
        assert_eq!(
            is_valid(truncated),
            prefix >= AVMPACK_HEADER_SIZE,
            "prefix={prefix} case={case:?}"
        );
        assert_eq!(
            compute_size(truncated),
            (case.include_end && prefix >= real_size as usize).then_some(real_size),
            "prefix={prefix} case={case:?}"
        );
        assert_eq!(
            is_complete(truncated),
            case.include_end && prefix == real_size as usize,
            "prefix={prefix} case={case:?}"
        );

        let complete: Vec<_> = case
            .sections
            .iter()
            .zip(positions.iter())
            .take_while(|(section, &(start, _))| start + section_size(section) <= prefix)
            .collect();
        let expected_name = complete
            .iter()
            .find(|(section, _)| section.name == case.name_query)
            .map(|(section, &(_, data_offset))| (data_offset as u32, section.data.len() as u32));
        assert_eq!(
            find_by_name(truncated, &case.name_query),
            expected_name,
            "prefix={prefix} case={case:?}"
        );
        let mut expected_flag = None;
        for (section, &(_, data_offset)) in &complete {
            if section.flags & case.flag_mask == case.flag_value {
                expected_flag = Some((
                    data_offset as u32,
                    section.data.len() as u32,
                    section.name.clone(),
                ));
                break;
            }
        }
        if expected_flag.is_none()
            && case.include_end
            && prefix >= end_offset + AVMPACK_END_MARKER_SIZE
            && 0 & case.flag_mask == case.flag_value
        {
            expected_flag = Some((
                (end_offset + AVMPACK_END_MARKER_SIZE) as u32,
                0,
                case.end_name.clone(),
            ));
        }
        assert_eq!(
            find_by_flag(truncated, case.flag_mask, case.flag_value),
            expected_flag,
            "prefix={prefix} case={case:?}"
        );
        let expected_folded: Vec<FoldedSection> = complete
            .iter()
            .map(|(section, &(section_offset, data_offset))| FoldedSection {
                section_offset: section_offset as u32,
                section_size: section_size(section) as u32,
                flags: section.flags,
                data_offset: data_offset as u32,
                data_size: section.data.len() as u32,
                name: section.name.clone(),
            })
            .collect();
        assert_eq!(
            fold(truncated, case.sections.len() + 2),
            expected_folded,
            "prefix={prefix} case={case:?}"
        );
    }
}

fn sample_case() -> AvmPackCase {
    AvmPackCase {
        sections: vec![
            AvmPackSection {
                name: b"first.beam".to_vec(),
                flags: 1,
                data: vec![0xDE, 0xAD, 0xBE, 0xEF],
            },
            AvmPackSection {
                name: b"second.beam".to_vec(),
                flags: 2,
                data: vec![1, 2, 3, 4, 5, 6, 7, 8],
            },
        ],
        end_name: b"END".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 1,
        flag_value: 1,
        name_query: b"second.beam".to_vec(),
    }
}

fn write_be32(buf: &mut [u8], offset: usize, value: u32) {
    buf[offset..offset + 4].copy_from_slice(&value.to_be_bytes());
}

#[test]
fn avmpack_empty_pack() {
    let case = AvmPackCase {
        sections: Vec::new(),
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 255,
        flag_value: 0,
        name_query: b"anything".to_vec(),
    };
    let pack = encode_avmpack(&case);
    assert_eq!(pack.len(), AVMPACK_HEADER_SIZE + AVMPACK_END_MARKER_SIZE);
    assert!(is_valid(&pack));
    assert!(is_complete(&pack));
    assert_eq!(compute_size(&pack), Some(pack.len() as u32));
    assert_eq!(find_by_name(&pack, b"anything"), None);
    // The end marker shows up as a flags-0 pseudo-section, which is how the
    // flash-streaming code locates terminators (mask 255, value 0).
    assert_eq!(
        find_by_flag(&pack, 255, 0),
        Some((pack.len() as u32, 0, b"end".to_vec()))
    );
    assert_eq!(find_by_flag(&pack, 1, 1), None);
    assert!(fold(&pack, 2).is_empty());
}

#[test]
fn avmpack_rejects_bad_magic_and_short_header() {
    let mut pack = encode_avmpack(&sample_case());
    pack[0] = b'X';
    assert!(!is_valid(&pack));
    assert!(!is_complete(&pack));
    assert_eq!(compute_size(&pack), None);

    let good = encode_avmpack(&sample_case());
    for len in [0usize, 1, 23] {
        assert!(!is_valid(&good[..len]));
        assert!(!is_complete(&good[..len]));
        assert_eq!(compute_size(&good[..len]), None);
    }
}

#[test]
fn avmpack_rejects_corrupt_section_sizes() {
    let good = encode_avmpack(&sample_case());
    let first_size = AVMPACK_HEADER_SIZE;
    let second_start = AVMPACK_HEADER_SIZE + section_size(&sample_case().sections[0]);

    // Unaligned section size: the walk stops at the corrupt section.
    let mut pack = good.clone();
    let size = u32::from_be_bytes(pack[first_size..first_size + 4].try_into().unwrap());
    write_be32(&mut pack, first_size, size + 1);
    assert_eq!(compute_size(&pack), None);
    assert!(fold(&pack, 4).is_empty());

    // Size below the minimum section length.
    let mut pack = good.clone();
    write_be32(&mut pack, second_start, 12);
    assert_eq!(compute_size(&pack), None);
    assert_eq!(fold(&pack, 4).len(), 1);
    assert_eq!(find_by_name(&pack, b"second.beam"), None);
    assert_eq!(
        find_by_name(&pack, b"first.beam"),
        Some((find_by_name(&good, b"first.beam").unwrap().0, 4))
    );

    // Size running past the end of the buffer.
    let mut pack = good.clone();
    write_be32(&mut pack, second_start, u32::MAX & !3);
    assert_eq!(compute_size(&pack), None);
    assert_eq!(fold(&pack, 4).len(), 1);

    // Zero size with nonzero flags is not an end marker.
    let mut pack = good.clone();
    write_be32(&mut pack, second_start, 0);
    write_be32(&mut pack, second_start + 4, 9);
    assert_eq!(compute_size(&pack), None);
    assert_eq!(fold(&pack, 4).len(), 1);
    // Completeness only inspects the header and the last 16 bytes, so the
    // intact end marker still makes the pack "complete" despite the corrupt
    // middle section.
    assert!(is_complete(&pack));
}

#[test]
fn avmpack_rejects_section_without_nul_terminated_name() {
    let case = sample_case();
    let mut pack = encode_avmpack(&case);
    let start = AVMPACK_HEADER_SIZE;
    let end = start + section_size(&case.sections[0]);
    // Remove every NUL from the name region (which spans the whole section
    // after the 12-byte header).
    for byte in &mut pack[start + 12..end] {
        *byte = b'A';
    }
    assert_eq!(compute_size(&pack), None);
    assert!(fold(&pack, 4).is_empty());
    assert_eq!(find_by_name(&pack, b"first.beam"), None);
}

#[test]
fn avmpack_trailing_bytes_affect_completeness_but_not_size() {
    let mut case = sample_case();
    case.trailing_len = 4;
    let pack = encode_avmpack(&case);
    let real_size = (pack.len() - 4) as u32;
    assert!(is_valid(&pack));
    assert!(!is_complete(&pack), "trailing bytes shift the end marker");
    assert_eq!(compute_size(&pack), Some(real_size));
    assert!(is_complete(&pack[..real_size as usize]));

    // A size that is not a multiple of four can never be complete.
    let mut odd = encode_avmpack(&sample_case());
    odd.push(0);
    assert!(!is_complete(&odd));
    assert_eq!(compute_size(&odd), Some((odd.len() - 1) as u32));
}

#[test]
fn avmpack_end_marker_name_is_case_insensitive() {
    for end_name in [&b"end"[..], &b"END"[..], &b"End"[..], &b"eNd"[..]] {
        let mut case = sample_case();
        case.end_name = end_name.to_vec();
        let pack = encode_avmpack(&case);
        assert!(is_complete(&pack), "end_name={end_name:?}");
        assert_eq!(
            compute_size(&pack),
            Some(pack.len() as u32),
            "end_name={end_name:?}"
        );
    }

    // A different three-letter name is not a terminator.
    let mut case = sample_case();
    case.end_name = b"xyz".to_vec();
    let pack = encode_avmpack(&case);
    assert!(!is_complete(&pack));
    assert_eq!(compute_size(&pack), None);
}

const AVMPACK_MAGIC: [u8; 24] = [
    0x23, 0x21, 0x2f, 0x75, 0x73, 0x72, 0x2f, 0x62, 0x69, 0x6e, 0x2f, 0x65, 0x6e, 0x76, 0x20,
    0x41, 0x74, 0x6f, 0x6d, 0x56, 0x4d, 0x0a, 0x00, 0x00,
];

enum ModelSection {
    Invalid,
    End {
        data_offset: u32,
        name: Vec<u8>,
    },
    Regular {
        section_offset: u32,
        section_size: u32,
        flags: u32,
        data_offset: u32,
        data_size: u32,
        name: Vec<u8>,
    },
}

fn model_is_valid(pack: &[u8]) -> bool {
    pack.len() >= 24 && pack[..24] == AVMPACK_MAGIC
}

fn model_is_end_name(name: &[u8]) -> bool {
    name.len() >= 4
        && (name[0] == b'e' || name[0] == b'E')
        && (name[1] == b'n' || name[1] == b'N')
        && (name[2] == b'd' || name[2] == b'D')
        && name[3] == 0
}

fn model_read_section(pack: &[u8], offset: u32) -> ModelSection {
    let pack_len = pack.len() as u32;
    if offset > pack_len || pack_len - offset < 16 {
        return ModelSection::Invalid;
    }
    let off = offset as usize;
    let section_size = u32::from_be_bytes(pack[off..off + 4].try_into().unwrap());
    let flags = u32::from_be_bytes(pack[off + 4..off + 8].try_into().unwrap());
    let name_slice = &pack[off + 12..];
    if section_size == 0 {
        if flags == 0 && model_is_end_name(name_slice) {
            return ModelSection::End {
                data_offset: offset + 16,
                name: name_slice[..3].to_vec(),
            };
        }
        return ModelSection::Invalid;
    }
    if section_size < 16 || (section_size & 3) != 0 || section_size > pack_len - offset {
        return ModelSection::Invalid;
    }
    let name_region = &pack[off + 12..off + section_size as usize];
    let Some(nul_idx) = name_region.iter().position(|&b| b == 0) else {
        return ModelSection::Invalid;
    };
    let padded_name_len = pad4(nul_idx + 1) as u32;
    ModelSection::Regular {
        section_offset: offset,
        section_size,
        flags,
        data_offset: offset + 12 + padded_name_len,
        data_size: section_size - 12 - padded_name_len,
        name: name_region[..nul_idx].to_vec(),
    }
}

fn model_is_complete(pack: &[u8]) -> bool {
    if !model_is_valid(pack) || pack.len() < 40 || (pack.len() & 3) != 0 {
        return false;
    }
    matches!(
        model_read_section(pack, pack.len() as u32 - 16),
        ModelSection::End { .. }
    )
}

fn model_compute_size(pack: &[u8]) -> Option<u32> {
    if !model_is_valid(pack) {
        return None;
    }
    let mut offset = 24u32;
    loop {
        match model_read_section(pack, offset) {
            ModelSection::Regular { section_size, .. } => offset += section_size,
            ModelSection::End { .. } => return Some(offset + 16),
            ModelSection::Invalid => return None,
        }
    }
}

fn model_find_by_flag(pack: &[u8], mask: u32, value: u32) -> Option<(u32, u32, Vec<u8>)> {
    let mut offset = 24u32;
    loop {
        match model_read_section(pack, offset) {
            ModelSection::Regular {
                section_size,
                flags,
                data_offset,
                data_size,
                name,
                ..
            } => {
                if flags & mask == value {
                    return Some((data_offset, data_size, name));
                }
                offset += section_size;
            }
            ModelSection::End { data_offset, name } => {
                if 0 & mask == value {
                    return Some((data_offset, 0, name));
                }
                return None;
            }
            ModelSection::Invalid => return None,
        }
    }
}

fn model_find_by_name(pack: &[u8], query: &[u8]) -> Option<(u32, u32)> {
    let mut offset = 24u32;
    loop {
        match model_read_section(pack, offset) {
            ModelSection::Regular {
                section_size,
                data_offset,
                data_size,
                name,
                ..
            } => {
                if name == query {
                    return Some((data_offset, data_size));
                }
                offset += section_size;
            }
            ModelSection::End { .. } | ModelSection::Invalid => return None,
        }
    }
}

fn model_fold(pack: &[u8]) -> Vec<FoldedSection> {
    let mut out = Vec::new();
    let mut offset = 24u32;
    while let ModelSection::Regular {
        section_offset,
        section_size,
        flags,
        data_offset,
        data_size,
        name,
    } = model_read_section(pack, offset)
    {
        out.push(FoldedSection {
            section_offset,
            section_size,
            flags,
            data_offset,
            data_size,
            name,
        });
        offset += section_size;
    }
    out
}

#[ephyra::test(gen = avmpack_corrupt_cases())]
fn avmpack_corrupt_matches_model(case: AvmPackCorruptCase) {
    let pack = &case.bytes;
    assert_eq!(is_valid(pack), model_is_valid(pack), "case={case:?}");
    assert_eq!(is_complete(pack), model_is_complete(pack), "case={case:?}");
    assert_eq!(compute_size(pack), model_compute_size(pack), "case={case:?}");
    assert_eq!(
        find_by_flag(pack, case.flag_mask, case.flag_value),
        model_find_by_flag(pack, case.flag_mask, case.flag_value),
        "case={case:?}"
    );
    assert_eq!(
        find_by_name(pack, &case.name_query),
        model_find_by_name(pack, &case.name_query),
        "case={case:?}"
    );
    let capacity = (pack.len() / 16) + 2;
    assert_eq!(fold(pack, capacity), model_fold(pack), "case={case:?}");
}
