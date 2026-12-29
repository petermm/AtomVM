//! Properties for `src/libAtomVM/atom_table.c`.
//!
//! The atom table keeps insertion indices stable while growing, deduplicates
//! atoms by their raw bytes and compares them lexicographically. These
//! properties exercise the public table API through the plain-data shim,
//! including copied versus borrowed atom bytes and both module atom-table
//! encodings (one-byte lengths and the long two-byte length format).

use atomvm_ephyra::{
    atom_batch_cases, atom_table_cases, ffi, AtomBatchCase, AtomTableCase,
    ATOM_TABLE_ALREADY_EXISTING, ATOM_TABLE_COPY_ATOM, ATOM_TABLE_NO_OPTS, ENSURE_ATOMS_NO_OPTS,
    ENSURE_LONG_ENCODING,
};

const GET_CAP: usize = 4096;

struct Table(*mut core::ffi::c_void);

impl Table {
    fn new() -> Self {
        let ptr = unsafe { ffi::avm_shim_atom_table_new() };
        assert!(!ptr.is_null(), "atom_table_new returned NULL");
        Table(ptr)
    }

    fn count(&self) -> usize {
        unsafe { ffi::avm_shim_atom_table_count(self.0) }
    }

    fn ensure_atom(&self, data: &[u8], opts: i32) -> (i32, u32) {
        let mut index = u32::MAX;
        let result = unsafe {
            ffi::avm_shim_atom_table_ensure_atom(
                self.0,
                data.as_ptr(),
                data.len(),
                opts,
                &mut index,
            )
        };
        (result, index)
    }

    fn ensure_atoms(&self, encoded: &[u8], count: usize, opts: i32) -> (i32, Vec<u32>) {
        let mut translate = vec![u32::MAX; count];
        let result = unsafe {
            ffi::avm_shim_atom_table_ensure_atoms(
                self.0,
                encoded.as_ptr(),
                count,
                translate.as_mut_ptr(),
                opts,
            )
        };
        (result, translate)
    }

    fn get(&self, index: u32) -> Option<Vec<u8>> {
        let mut out = vec![0u8; GET_CAP];
        let mut len = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_atom_table_get_atom_string(
                self.0,
                index,
                out.as_mut_ptr(),
                out.len(),
                &mut len,
            )
        };
        if !ok {
            return None;
        }
        assert!(len <= out.len());
        out.truncate(len);
        Some(out)
    }

    fn get_ptr_len(&self, index: u32) -> Option<Vec<u8>> {
        let mut out = vec![0u8; GET_CAP];
        let mut len = usize::MAX;
        let ok = unsafe {
            ffi::avm_shim_atom_table_get_ptr_and_len(
                self.0,
                index,
                out.as_mut_ptr(),
                out.len(),
                &mut len,
            )
        };
        if !ok {
            return None;
        }
        assert!(len <= out.len());
        out.truncate(len);
        Some(out)
    }

    fn cmp(&self, a: u32, b: u32) -> i32 {
        unsafe { ffi::avm_shim_atom_table_cmp(self.0, a, b) }
    }

    fn is_equal(&self, index: u32, atom_string: &[u8]) -> bool {
        unsafe { ffi::avm_shim_atom_table_is_equal(self.0, index, atom_string.as_ptr()) }
    }
}

impl Drop for Table {
    fn drop(&mut self) {
        unsafe { ffi::avm_shim_atom_table_destroy(self.0) }
    }
}

#[derive(Default)]
struct Model {
    unique: Vec<Vec<u8>>,
}

impl Model {
    fn ensure(&mut self, atom: &[u8]) -> (bool, u32) {
        if let Some(pos) = self.unique.iter().position(|a| a.as_slice() == atom) {
            (false, pos as u32)
        } else {
            let index = self.unique.len() as u32;
            self.unique.push(atom.to_vec());
            (true, index)
        }
    }
}

fn atom_string(data: &[u8]) -> Vec<u8> {
    assert!(data.len() <= 255);
    let mut out = Vec::with_capacity(data.len() + 1);
    out.push(data.len() as u8);
    out.extend_from_slice(data);
    out
}

fn ordering_sign(ordering: std::cmp::Ordering) -> i32 {
    match ordering {
        std::cmp::Ordering::Less => -1,
        std::cmp::Ordering::Equal => 0,
        std::cmp::Ordering::Greater => 1,
    }
}

fn encode_atoms_short(atoms: &[Vec<u8>]) -> Vec<u8> {
    let mut out = Vec::new();
    for atom in atoms {
        assert!(atom.len() <= 255);
        out.push(atom.len() as u8);
        out.extend_from_slice(atom);
    }
    out
}

fn encode_atoms_long(atoms: &[Vec<u8>]) -> Vec<u8> {
    let mut out = Vec::new();
    for atom in atoms {
        let len = atom.len();
        assert!(len <= 2047);
        if len <= 15 {
            out.push((len as u8) << 4);
        } else {
            out.push(0x08 | (((len >> 8) as u8) << 5));
            out.push((len & 0xFF) as u8);
        }
        out.extend_from_slice(atom);
    }
    out
}

#[ephyra::test(gen = atom_table_cases())]
fn atom_table_ensure_atom_matches_reference(case: AtomTableCase) {
    let table = Table::new();
    let opts = if case.copy {
        ATOM_TABLE_COPY_ATOM
    } else {
        ATOM_TABLE_NO_OPTS
    };
    let mut model = Model::default();

    for atom in &case.atoms {
        let (_, expected_index) = model.ensure(atom);
        let (result, index) = table.ensure_atom(atom, opts);
        assert_eq!(result, 0, "atom={atom:?} copy={}", case.copy);
        assert_eq!(index, expected_index, "atom={atom:?} copy={}", case.copy);
        assert_eq!(table.count(), model.unique.len(), "atom={atom:?}");
        assert_eq!(
            table.get(index).as_deref(),
            Some(atom.as_slice()),
            "atom={atom:?}"
        );
    }

    let before = table.count();
    for (i, atom) in model.unique.iter().enumerate() {
        let (result, index) = table.ensure_atom(atom, ATOM_TABLE_ALREADY_EXISTING);
        assert_eq!(result, 0, "missing existing atom {atom:?}");
        assert_eq!(index, i as u32);
        assert_eq!(table.count(), before);
    }

    let missing = b"\xFE\xFD\xFC\xFB\xFA\xF9\xF8";
    if !model.unique.iter().any(|a| a.as_slice() == &missing[..]) {
        let (result, _) = table.ensure_atom(missing, ATOM_TABLE_ALREADY_EXISTING);
        assert_eq!(result, -1);
        assert_eq!(table.count(), before);
    }

    for i in 0..model.unique.len() {
        for j in 0..model.unique.len() {
            let actual = table.cmp(i as u32, j as u32).signum();
            let expected = ordering_sign(model.unique[i].cmp(&model.unique[j]));
            assert_eq!(actual, expected, "i={i} j={j}");
        }
    }
    let invalid = model.unique.len() as u32;
    if !model.unique.is_empty() {
        assert_eq!(table.cmp(invalid, 0), -1);
        assert_eq!(table.cmp(0, invalid), 1);
    }
    assert_eq!(table.cmp(invalid, invalid), -1);
    assert_eq!(table.get(invalid), None);

    for (i, atom) in model.unique.iter().enumerate() {
        if atom.len() <= 255 {
            assert!(table.is_equal(i as u32, &atom_string(atom)), "i={i}");
        }
        let mut other = atom.clone();
        if other.len() < 255 {
            other.push(0xAB);
        } else if !other.is_empty() {
            other[0] ^= 0xFF;
        }
        if other.as_slice() != atom.as_slice() && other.len() <= 255 {
            assert!(!table.is_equal(i as u32, &atom_string(&other)), "i={i}");
        }
    }
}

#[ephyra::test(gen = atom_table_cases())]
fn atom_table_get_ptr_and_len_matches_string(case: AtomTableCase) {
    let table = Table::new();
    let mut model = Model::default();

    for atom in &case.atoms {
        let (_, expected_index) = model.ensure(atom);
        let (result, index) = table.ensure_atom(atom, ATOM_TABLE_COPY_ATOM);
        assert_eq!(result, 0, "atom={atom:?}");
        assert_eq!(index, expected_index, "atom={atom:?}");
    }

    for (i, atom) in model.unique.iter().enumerate() {
        assert_eq!(
            table.get_ptr_len(i as u32).as_deref(),
            Some(atom.as_slice()),
            "i={i}"
        );
    }
    assert_eq!(table.get_ptr_len(model.unique.len() as u32), None);
}

#[ephyra::test(gen = atom_batch_cases())]
fn atom_table_ensure_atoms_matches_reference(case: AtomBatchCase) {
    let encoded = if case.long_format {
        encode_atoms_long(&case.atoms)
    } else {
        encode_atoms_short(&case.atoms)
    };
    let opts = if case.long_format {
        ENSURE_LONG_ENCODING
    } else {
        ENSURE_ATOMS_NO_OPTS
    };

    let table = Table::new();
    let (result, translate) = table.ensure_atoms(&encoded, case.atoms.len(), opts);
    assert_eq!(
        result, 0,
        "atoms={:?} long_format={}",
        case.atoms, case.long_format
    );

    let mut model = Model::default();
    let expected: Vec<u32> = case.atoms.iter().map(|a| model.ensure(a).1).collect();
    assert_eq!(translate, expected);
    assert_eq!(table.count(), model.unique.len());
    for (i, atom) in model.unique.iter().enumerate() {
        assert_eq!(
            table.get(i as u32).as_deref(),
            Some(atom.as_slice()),
            "i={i}"
        );
    }

    let (result2, translate2) = table.ensure_atoms(&encoded, case.atoms.len(), opts);
    assert_eq!(result2, 0);
    assert_eq!(translate2, expected);
    assert_eq!(table.count(), model.unique.len());
}

#[test]
fn atom_table_long_format_boundaries() {
    let atoms: Vec<Vec<u8>> = vec![
        Vec::new(),
        vec![b'a'],
        vec![b'b'; 15],
        vec![b'c'; 16],
        vec![b'd'; 255],
        vec![b'e'; 256],
        vec![b'f'; 2047],
    ];
    let encoded = encode_atoms_long(&atoms);
    let table = Table::new();
    let (result, translate) = table.ensure_atoms(&encoded, atoms.len(), ENSURE_LONG_ENCODING);
    assert_eq!(result, 0);
    assert_eq!(translate, (0..atoms.len() as u32).collect::<Vec<_>>());
    for (i, atom) in atoms.iter().enumerate() {
        assert_eq!(
            table.get(i as u32).as_deref(),
            Some(atom.as_slice()),
            "len={}",
            atom.len()
        );
    }
}

#[test]
fn atom_table_ensure_atoms_rejects_invalid_long_length() {
    let table = Table::new();
    let encoded = [0x18u8, 0x00, b'a'];
    let (result, _) = table.ensure_atoms(&encoded, 1, ENSURE_LONG_ENCODING);
    assert_eq!(result, -3);
    assert_eq!(table.count(), 0);
}

#[test]
fn atom_table_rejects_overlong_atom_and_invalid_is_equal() {
    let table = Table::new();
    let probe = atom_string(b"abc");
    assert!(!table.is_equal(0, &probe));
    assert!(!table.is_equal(u32::MAX, &probe));

    let (res, idx) = table.ensure_atom(b"abc", ATOM_TABLE_COPY_ATOM);
    assert_eq!(res, 0);
    assert!(table.is_equal(idx, &probe));
    assert!(!table.is_equal(table.count() as u32, &probe));
    assert!(!table.is_equal(u32::MAX, &probe));

    let over4096 = vec![b'x'; 4096];
    let over5000 = vec![b'y'; 5000];
    let before = table.count();
    assert_eq!(table.ensure_atom(&over4096, ATOM_TABLE_COPY_ATOM).0, -3);
    assert_eq!(table.count(), before);
    assert_eq!(table.ensure_atom(&over5000, ATOM_TABLE_NO_OPTS).0, -3);
    assert_eq!(table.count(), before);
}

#[test]
fn atom_table_write_mfa_formats_and_preserves_sentinel() {
    let table = Table::new();
    let (_, m_idx) = table.ensure_atom(b"mymod", ATOM_TABLE_COPY_ATOM);
    let (_, f_idx) = table.ensure_atom(b"myfun", ATOM_TABLE_COPY_ATOM);
    let (_, e_idx) = table.ensure_atom(b"", ATOM_TABLE_COPY_ATOM);
    for (mi, fi, arity, expected) in [
        (m_idx, f_idx, 3u32, b"mymod:myfun/3\0".as_slice()),
        (e_idx, e_idx, 0u32, b":/0\0".as_slice()),
        (m_idx, f_idx, u32::MAX, b"mymod:myfun/4294967295\0".as_slice()),
    ] {
        let mut buf = vec![0xA5u8; expected.len() + 8];
        unsafe {
            ffi::avm_shim_atom_table_write_mfa(table.0, buf.as_mut_ptr(), expected.len(), mi, fi, arity);
        }
        assert_eq!(&buf[..expected.len()], expected);
        assert!(buf[expected.len()..].iter().all(|&b| b == 0xA5));
    }
}

#[ephyra::test(gen = atom_table_cases())]
fn atom_table_multi_batch_mixed_state_machine(case: AtomTableCase) {
    let mut buffers: Vec<Vec<u8>> = Vec::new();
    let table = Table::new();
    let mut model = Model::default();

    // Seed >24 distinct atoms in mixed ensure_atom / ensure_atoms batches.
    let mut extra: Vec<Vec<u8>> = (0..32u8)
        .map(|i| format!("mb_atom_{i:02}").into_bytes())
        .collect();
    extra.extend(case.atoms.iter().cloned());

    let mut pos = 0usize;
    let mut batch_no = 0usize;
    while pos < extra.len() {
        match batch_no % 3 {
            0 => {
                let end = (pos + 5).min(extra.len());
                let slice = &extra[pos..end];
                let copy = (batch_no & 1) == 0;
                for atom in slice {
                    let (_, exp_idx) = model.ensure(atom);
                    let opts = if copy {
                        ATOM_TABLE_COPY_ATOM
                    } else {
                        ATOM_TABLE_NO_OPTS
                    };
                    let (r, idx) = table.ensure_atom(atom, opts);
                    assert_eq!(r, 0);
                    assert_eq!(idx, exp_idx);
                }
                pos = end;
            }
            1 => {
                let end = (pos + 9).min(extra.len());
                let slice: Vec<Vec<u8>> = extra[pos..end]
                    .iter()
                    .filter(|a| a.len() <= 255)
                    .cloned()
                    .collect();
                if !slice.is_empty() {
                    let encoded = encode_atoms_short(&slice);
                    let (r, translate) = table.ensure_atoms(&encoded, slice.len(), ENSURE_ATOMS_NO_OPTS);
                    assert_eq!(r, 0);
                    let expected: Vec<u32> = slice.iter().map(|a| model.ensure(a).1).collect();
                    assert_eq!(translate, expected);
                    buffers.push(encoded);
                }
                pos = end;
            }
            _ => {
                let end = (pos + 9).min(extra.len());
                let slice: Vec<Vec<u8>> = extra[pos..end]
                    .iter()
                    .filter(|a| a.len() <= 2047)
                    .cloned()
                    .collect();
                if !slice.is_empty() {
                    let encoded = encode_atoms_long(&slice);
                    let (r, translate) = table.ensure_atoms(&encoded, slice.len(), ENSURE_LONG_ENCODING);
                    assert_eq!(r, 0);
                    let expected: Vec<u32> = slice.iter().map(|a| model.ensure(a).1).collect();
                    assert_eq!(translate, expected);
                    buffers.push(encoded);
                }
                pos = end;
            }
        }
        assert_eq!(table.count(), model.unique.len());
        batch_no += 1;
    }

    assert!(model.unique.len() >= 32);
    for (i, atom) in model.unique.iter().enumerate() {
        assert_eq!(table.get(i as u32).as_deref(), Some(atom.as_slice()));
        assert_eq!(table.get_ptr_len(i as u32).as_deref(), Some(atom.as_slice()));
        if atom.len() <= 255 {
            assert!(table.is_equal(i as u32, &atom_string(atom)));
        }
    }
    assert_eq!(table.cmp(0, 1).signum(), ordering_sign(model.unique[0].cmp(&model.unique[1])));
}

#[test]
fn atom_table_oom_sweep() {
    assert_eq!(unsafe { ffi::avm_shim_atom_table_oom_sweep() }, 0);
}
