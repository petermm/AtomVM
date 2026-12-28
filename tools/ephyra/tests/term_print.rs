//! `term_snprint`, `term_fprint` and `term_display` in `src/libAtomVM/term.c`.
//!
//! Each kind of term is formatted through the descriptor shim and compared
//! with the text `term_funprint` produces for it. The same call also formats
//! through the `FILE *` wrappers, covering all term branches.

use atomvm_ephyra::{encode_compare_desc, encode_unresolved_fun_desc, ffi, CompareTerm};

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

fn format(term: &CompareTerm) -> String {
    let desc = encode_compare_desc(term);
    let (written, bytes) = format_bytes(&desc, 4096);
    assert_eq!(written, bytes.len());
    String::from_utf8(bytes).expect("formatted term is utf-8")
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
    let (written, bytes) = format_bytes(&desc, 4096);
    assert_eq!(written, bytes.len());
    assert_eq!(String::from_utf8(bytes).unwrap(), "#Fun<mod.7.9>");
}
