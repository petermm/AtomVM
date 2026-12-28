//! `term_snprint`, `term_fprint` and `term_display` in `src/libAtomVM/term.c`.
//!
//! Each kind of term is formatted through the descriptor shim and compared
//! with the text `term_funprint` produces for it. The same call also formats
//! through the `FILE *` wrappers, covering all term branches.

use atomvm_ephyra::{
    encode_compare_desc, encode_external_port_desc, encode_process_ref_desc,
    encode_resource_ref_desc, encode_unresolved_fun_desc, ffi, CompareTerm,
};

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

fn atom(name: &str) -> CompareTerm {
    CompareTerm::Atom(name.as_bytes().to_vec())
}

fn list(items: Vec<CompareTerm>, tail: CompareTerm) -> CompareTerm {
    CompareTerm::List(items, Box::new(tail))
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
    assert_eq!(
        format(&CompareTerm::Binary(vec![1, 2])),
        "<<1,2>>"
    );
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
    assert_eq!(format(&CompareTerm::Pid(1)), "<0.1.0>");
    assert_eq!(format(&CompareTerm::Port(2)), "#Port<0.2>");
    assert_eq!(format(&CompareTerm::Ref(0x1234)), "#Ref<0.0.4660>");
    assert_eq!(format(&CompareTerm::Fun(2)), "fun erlang:self/2");
    assert!(format(&CompareTerm::ExternalPid).starts_with('<'));
    assert!(format(&CompareTerm::ExternalRef).starts_with("#Ref<"));
}

#[test]
fn snprint_truncates_and_reports_the_full_length() {
    let desc = encode_compare_desc(&CompareTerm::Tuple(vec![
        atom("alpha"),
        atom("beta"),
        atom("gamma"),
    ]));
    let (written, bytes) = format_bytes(&desc, 4);
    assert!(written > bytes.len());
    assert_eq!(&bytes[..bytes.len().min(3)], b"{al");
}


#[test]
fn prints_local_fun_metadata() {
    let desc = encode_unresolved_fun_desc(b"mod", 5, 2, 7, 9, &[CompareTerm::Int(1)]);
    assert_eq!(format_desc(&desc), "#Fun<mod.7.9>");
}

#[test]
fn prints_process_refs_bigints_and_external_ports() {
    let process_ref = encode_process_ref_desc(0x1_0000_0002, 7);
    assert_eq!(format_desc(&process_ref), "#Ref<7.1.2>");

    // SMALL_BIG_EXT descriptor payload for 2^64. The term printer uses the
    // decimal bigint formatter for boxed integers wider than one limb.
    let mut bigint = vec![2u8, 9, 0];
    bigint.extend_from_slice(&[0, 0, 0, 0, 0, 0, 0, 0, 1]);
    assert_eq!(format_desc(&bigint), "18446744073709551616");

    let external_port = format_desc(&encode_external_port_desc(true, 12, 0));
    assert!(external_port.starts_with("#Port<"));
    assert!(external_port.ends_with('>'));

    let resource = format_desc(&encode_resource_ref_desc(16, 0x5a));
    assert!(resource.starts_with("#Ref<0."));
    assert!(resource.ends_with('>'));
}

#[test]
fn covers_printer_error_returns() {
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
    ];
    for term in &terms {
        let desc = encode_compare_desc(term);
        for fail_at in 0..64 {
            let ok = unsafe {
                ffi::avm_shim_term_format_fail(desc.as_ptr(), desc.len(), fail_at)
            };
            assert!(ok, "fail_at={fail_at} term={term:?}");
        }
    }
}
