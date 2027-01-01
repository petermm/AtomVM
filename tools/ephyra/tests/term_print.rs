//! `term_snprint`, `term_fprint` and `term_display` in `src/libAtomVM/term.c`.
//!
//! Each kind of term is formatted through the descriptor shim and compared
//! with the text `term_funprint` produces for it. The same call also formats
//! through the `FILE *` wrappers, covering all term branches.

use atomvm_ephyra::{
    encode_compare_desc, encode_external_port_desc, encode_process_ref_desc,
    encode_unresolved_fun_desc, ffi, generated_terms, CompareTerm,
};
use std::ffi::CString;

fn format_bytes(desc: &[u8], cap: usize) -> (usize, Vec<u8>) {
    let mut out = vec![0u8; cap];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_format(
            desc.as_ptr(),
            desc.len(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok, "format failed");
    let written = out_len;
    out.truncate(written.min(cap));
    (written, out)
}

fn format_desc(desc: &[u8]) -> String {
    let (written, bytes) = format_bytes(desc, 4096);
    assert_eq!(written, bytes.len());
    String::from_utf8(bytes).expect("formatted term is utf-8")
}

fn format(term: &CompareTerm) -> String {
    format_desc(&encode_compare_desc(term))
}

fn atom_index(name: &str, insert: bool) -> u32 {
    let c = CString::new(name).unwrap();
    let mut idx = 0u32;
    let ok = unsafe { ffi::avm_shim_global_atom_index(c.as_ptr(), name.len(), insert, &mut idx) };
    assert!(ok, "atom index lookup failed for {name}");
    idx
}

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn list(items: Vec<CompareTerm>, tail: CompareTerm) -> CompareTerm {
    CompareTerm::List(items, Box::new(tail))
}

fn is_printable_byte(b: u8) -> bool {
    (0x20..=0x7e).contains(&b)
}

fn flatten_list(term: &CompareTerm) -> (Vec<&CompareTerm>, &CompareTerm) {
    let mut heads = Vec::new();
    let mut cur = term;
    loop {
        match cur {
            CompareTerm::List(items, tail) => {
                heads.extend(items.iter());
                cur = tail;
            }
            other => return (heads, other),
        }
    }
}

fn model_format_bytes(term: &CompareTerm, ephyra_idx: u32) -> Vec<u8> {
    match term {
        CompareTerm::Atom(bytes) => {
            let end = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
            bytes[..end].to_vec()
        }
        CompareTerm::Int(v) => v.to_string().into_bytes(),
        CompareTerm::Float(bits) => {
            let f = f64::from_bits(*bits);
            format!("{f:.6}").into_bytes()
        }
        CompareTerm::Nil => b"[]".to_vec(),
        CompareTerm::List(_, _) => {
            let (heads, tail) = flatten_list(term);
            let printable = matches!(tail, CompareTerm::Nil)
                && !heads.is_empty()
                && heads.iter().all(|h| match h {
                    CompareTerm::Int(v) if (0..=255).contains(v) => is_printable_byte(*v as u8),
                    _ => false,
                });
            if printable {
                let mut out = vec![b'"'];
                for h in heads {
                    if let CompareTerm::Int(v) = h {
                        out.push(*v as u8);
                    }
                }
                out.push(b'"');
                out
            } else {
                let mut out = vec![b'['];
                for (i, h) in heads.iter().enumerate() {
                    if i != 0 {
                        out.push(b',');
                    }
                    out.extend_from_slice(&model_format_bytes(h, ephyra_idx));
                }
                if !matches!(tail, CompareTerm::Nil) {
                    out.push(b'|');
                    out.extend_from_slice(&model_format_bytes(tail, ephyra_idx));
                }
                out.push(b']');
                out
            }
        }
        CompareTerm::Tuple(items) => {
            let mut out = vec![b'{'];
            for (i, item) in items.iter().enumerate() {
                if i != 0 {
                    out.push(b',');
                }
                out.extend_from_slice(&model_format_bytes(item, ephyra_idx));
            }
            out.push(b'}');
            out
        }
        CompareTerm::Map(entries) => {
            let mut out = b"#{".to_vec();
            for (i, (k, v)) in entries.iter().enumerate() {
                if i != 0 {
                    out.push(b',');
                }
                out.extend_from_slice(&model_format_bytes(k, ephyra_idx));
                out.extend_from_slice(b"=>");
                out.extend_from_slice(&model_format_bytes(v, ephyra_idx));
            }
            out.push(b'}');
            out
        }
        CompareTerm::Binary(bytes) => {
            let printable = !bytes.is_empty() && bytes.iter().all(|&b| is_printable_byte(b));
            let mut out = b"<<".to_vec();
            if printable {
                out.push(b'"');
                out.extend_from_slice(bytes);
                out.push(b'"');
            } else {
                for (i, b) in bytes.iter().enumerate() {
                    if i != 0 {
                        out.push(b',');
                    }
                    out.extend_from_slice(b.to_string().as_bytes());
                }
            }
            out.extend_from_slice(b">>");
            out
        }
        CompareTerm::Bitstring { bytes, bits } => {
            let trailing = (*bits % 8) as usize;
            let full_len = (*bits / 8) as usize;
            let full = &bytes[..full_len];
            let printable =
                trailing == 0 && full_len > 0 && full.iter().all(|&b| is_printable_byte(b));
            let mut out = b"<<".to_vec();
            if printable {
                out.push(b'"');
                out.extend_from_slice(full);
                out.push(b'"');
            } else {
                for (i, b) in full.iter().enumerate() {
                    if i != 0 {
                        out.push(b',');
                    }
                    out.extend_from_slice(b.to_string().as_bytes());
                }
            }
            if trailing != 0 {
                if full_len != 0 {
                    out.push(b',');
                }
                let val = bytes[full_len] >> (8 - trailing);
                out.extend_from_slice(format!("{val}:{trailing}").as_bytes());
            }
            out.extend_from_slice(b">>");
            out
        }
        CompareTerm::Pid(id) => format!("<0.{id}.0>").into_bytes(),
        CompareTerm::Port(id) => format!("#Port<0.{id}>").into_bytes(),
        CompareTerm::Ref(ticks) => {
            format!("#Ref<0.{}.{}>", ticks >> 32, *ticks as u32).into_bytes()
        }
        CompareTerm::BigInt { neg, digits } => atomvm_ephyra::big::Big {
            neg: *neg,
            mag: digits.clone(),
        }
        .to_string_in_base(10)
        .into_bytes(),
        CompareTerm::Fun(arity) => format!("fun erlang:self/{arity}").into_bytes(),
        CompareTerm::ExternalPid => format!("<{ephyra_idx}.77.1>").into_bytes(),
        CompareTerm::ExternalRef => format!("#Ref<{ephyra_idx}.3.2.1>").into_bytes(),
        CompareTerm::DistHandle | CompareTerm::Record { .. } => {
            unreachable!("not generated by generated_terms")
        }
    }
}

#[test]
fn prints_atoms_integers_and_nil() {
    assert_eq!(format(&atom("hello")), "hello");
    assert_eq!(format(&CompareTerm::Int(0)), "0");
    assert_eq!(format(&CompareTerm::Int(-5)), "-5");
    assert_eq!(format(&CompareTerm::Int(i64::MAX)), i64::MAX.to_string());
    assert_eq!(format(&CompareTerm::Int(i64::MIN)), i64::MIN.to_string());
    assert_eq!(format(&CompareTerm::Nil), "[]");
    assert_eq!(format(&CompareTerm::Float(1.5f64.to_bits())), "1.500000");
}

#[test]
fn prints_lists_printable_and_improper() {
    let hello = list(
        b"hello".iter().map(|&b| CompareTerm::Int(b as i64)).collect(),
        CompareTerm::Nil,
    );
    assert_eq!(format(&hello), "\"hello\"");

    let mixed = list(vec![CompareTerm::Int(1), atom("a")], CompareTerm::Nil);
    assert_eq!(format(&mixed), "[1,a]");

    let improper = list(vec![CompareTerm::Int(1)], CompareTerm::Int(2));
    assert_eq!(format(&improper), "[1|2]");
}

#[test]
fn prints_tuples_maps_and_binaries() {
    assert_eq!(format(&CompareTerm::Tuple(vec![])), "{}");
    assert_eq!(
        format(&CompareTerm::Tuple(vec![atom("a"), CompareTerm::Int(1)])),
        "{a,1}"
    );

    let map = CompareTerm::Map(vec![
        (atom("a"), CompareTerm::Int(1)),
        (atom("b"), CompareTerm::Int(2)),
    ]);
    assert_eq!(format(&map), "#{a=>1,b=>2}");

    assert_eq!(format(&CompareTerm::Binary(vec![])), "<<>>");
    assert_eq!(
        format(&CompareTerm::Binary(b"abc".to_vec())),
        "<<\"abc\">>"
    );
    assert_eq!(format(&CompareTerm::Binary(vec![1, 2])), "<<1,2>>");
    assert_eq!(
        format(&CompareTerm::Bitstring {
            bytes: vec![0xa5],
            bits: 3,
        }),
        "<<5:3>>"
    );
}

#[test]
fn prints_pids_ports_refs_and_funs() {
    let ephyra_idx = atom_index("ephyra@nohost", true);
    assert_eq!(format(&CompareTerm::Pid(1)), "<0.1.0>");
    assert_eq!(format(&CompareTerm::Port(2)), "#Port<0.2>");
    assert_eq!(format(&CompareTerm::Ref(0x1234)), "#Ref<0.0.4660>");
    assert_eq!(format(&CompareTerm::Fun(2)), "fun erlang:self/2");
    assert_eq!(
        format(&CompareTerm::ExternalPid),
        format!("<{ephyra_idx}.77.1>")
    );
    assert_eq!(
        format(&CompareTerm::ExternalRef),
        format!("#Ref<{ephyra_idx}.3.2.1>")
    );
}

#[test]
fn snprint_truncates_and_reports_the_full_length() {
    let full = "{alpha,beta,gamma}";
    let desc = encode_compare_desc(&CompareTerm::Tuple(vec![
        atom("alpha"),
        atom("beta"),
        atom("gamma"),
    ]));
    for cap in [0usize, 1, 4, 18, 19] {
        let mut out = vec![0xA5u8; cap];
        let mut out_len = 0usize;
        let ok = unsafe {
            ffi::avm_shim_term_format(
                desc.as_ptr(),
                desc.len(),
                out.as_mut_ptr(),
                out.len(),
                &mut out_len,
            )
        };
        assert!(ok, "cap={cap}");
        assert_eq!(out_len, full.len(), "cap={cap}");
        if cap == 0 {
            assert!(out.is_empty());
        } else {
            let text_len = (cap - 1).min(full.len());
            assert_eq!(&out[..text_len], &full.as_bytes()[..text_len], "cap={cap}");
            assert_eq!(out[text_len], 0, "expected NUL terminator for cap={cap}");
        }
    }
}

#[test]
fn prints_local_fun_metadata() {
    let desc = encode_unresolved_fun_desc(b"mod", 5, 2, 7, 9, &[CompareTerm::Int(1)]);
    assert_eq!(format_desc(&desc), "#Fun<mod.7.9>");
}

#[test]
fn prints_process_refs_bigints_and_external_ports() {
    let nonode_idx = atom_index("nonode@nohost", false);
    let process_ref = encode_process_ref_desc(0x1_0000_0002, 7);
    assert_eq!(format_desc(&process_ref), "#Ref<7.1.2>");

    // SMALL_BIG_EXT descriptor payload for 2^64. The term printer uses the
    // decimal bigint formatter for boxed integers wider than one limb.
    let mut bigint = vec![2u8, 9, 0];
    bigint.extend_from_slice(&[0, 0, 0, 0, 0, 0, 0, 0, 1]);
    assert_eq!(format_desc(&bigint), "18446744073709551616");

    let external_port = format_desc(&encode_external_port_desc(true, 12, 0));
    assert_eq!(external_port, format!("#Port<{nonode_idx}.12>"));

    let mut words = [0u32; 4];
    let mut out = vec![0u8; 128];
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_format_resource(
            words.as_mut_ptr(),
            out.as_mut_ptr(),
            out.len(),
            &mut out_len,
        )
    };
    assert!(ok);
    let resource = String::from_utf8(out[..out_len].to_vec()).unwrap();
    assert_eq!(
        resource,
        format!("#Ref<0.{}.{}.{}.{}>", words[0], words[1], words[2], words[3])
    );
}

fn check_printer_errors(term: &CompareTerm, ephyra_idx: u32) {
    let desc = encode_compare_desc(term);
    let expected = model_format_bytes(term, ephyra_idx);
    let mut buf = vec![0u8; expected.len() + 128];
    let mut total_calls = 0i32;
    let mut failed_at = 0i32;
    let mut failed_ret = 0i32;
    let mut failed_calls = 0i32;
    let mut out_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_format_fail_sweep(
            desc.as_ptr(),
            desc.len(),
            &mut total_calls,
            &mut failed_at,
            &mut failed_ret,
            &mut failed_calls,
            buf.as_mut_ptr(),
            buf.len(),
            &mut out_len,
        )
    };
    assert!(ok, "format_fail_sweep failed for {term:?}");
    assert_eq!(
        failed_at, -2,
        "printer fail mismatch for {term:?}: failed_at={failed_at} total={total_calls} ret={failed_ret} calls={failed_calls}"
    );
    assert_eq!(&buf[..out_len], expected.as_slice(), "term={term:?}");
}

#[test]
fn covers_printer_error_returns() {
    let ephyra_idx = atom_index("ephyra@nohost", true);
    let terms = [
        CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"a".to_vec()),
            CompareTerm::List(
                vec![
                    CompareTerm::Int(1),
                    CompareTerm::Atom(b"b".to_vec()),
                    CompareTerm::Int(2),
                ],
                Box::new(CompareTerm::Int(3)),
            ),
        ]),
        CompareTerm::List(
            vec![CompareTerm::Int(1), CompareTerm::Int(2)],
            Box::new(CompareTerm::Int(3)),
        ),
        CompareTerm::Map(vec![
            (
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Atom(b"b".to_vec()),
            ),
            (CompareTerm::Int(1), CompareTerm::Int(2)),
        ]),
        CompareTerm::Binary(vec![1, 2, 3, 4, 5]),
        CompareTerm::Binary(b"printable".to_vec()),
        CompareTerm::Bitstring {
            bytes: vec![0xa5, 0xff],
            bits: 13,
        },
        CompareTerm::ExternalRef,
    ];
    for term in &terms {
        check_printer_errors(term, ephyra_idx);
    }
}

#[ephyra::test(gen = generated_terms())]
fn term_snprint_matches_model_and_truncates(term: CompareTerm) {
    let ephyra_idx = atom_index("ephyra@nohost", true);
    let desc = encode_compare_desc(&term);
    let expected = model_format_bytes(&term, ephyra_idx);
    let cap = expected.len() + 64;
    let (written, bytes) = format_bytes(&desc, cap);
    assert_eq!(written, expected.len(), "term={term:?}");
    assert_eq!(bytes, expected, "term={term:?}");
    let mid = expected.len() / 2;
    let mut trunc = vec![0xA5u8; mid + 1];
    let mut trunc_len = 0usize;
    let ok = unsafe {
        ffi::avm_shim_term_format(
            desc.as_ptr(),
            desc.len(),
            trunc.as_mut_ptr(),
            trunc.len(),
            &mut trunc_len,
        )
    };
    assert!(ok);
    assert_eq!(trunc_len, expected.len());
    assert_eq!(&trunc[..mid], &expected[..mid]);
    assert_eq!(trunc[mid], 0);
}

#[ephyra::test(gen = generated_terms())]
fn term_funprint_propagates_printer_errors(term: CompareTerm) {
    let ephyra_idx = atom_index("ephyra@nohost", true);
    check_printer_errors(&term, ephyra_idx);
}
