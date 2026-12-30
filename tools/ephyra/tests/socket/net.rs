//! Resolver properties use numeric hosts so they never need DNS.

use super::{atom, int, lock, ok_value, run, tuple, CompareTerm, Outcome};
use atomvm_ephyra::{
    encode_compare_desc,
    socket::{encode_nif, Wait},
};
use std::net::Ipv4Addr;

fn string(s: &str) -> CompareTerm {
    CompareTerm::List(s.bytes().map(|b| int(b.into())).collect(), Box::new(CompareTerm::Nil))
}

fn warm_resolver() {
    use std::sync::Once;
    static ONCE: Once = Once::new();
    ONCE.call_once(|| unsafe {
        // macOS lazily opens two com.apple.netsrc kernel control sockets on the
        // first loopback and non-loopback IPv4 getaddrinfo calls.
        let mut hints: libc::addrinfo = std::mem::zeroed();
        hints.ai_family = libc::PF_INET;
        for host in [c"127.0.0.1".as_ptr(), c"192.0.2.1".as_ptr()] {
            for service in [std::ptr::null(), c"80".as_ptr()] {
                let mut res: *mut libc::addrinfo = std::ptr::null_mut();
                let rc = libc::getaddrinfo(host, service, &hints, &mut res);
                if rc == 0 && !res.is_null() {
                    libc::freeaddrinfo(res);
                }
            }
        }
    });
}

fn call(name: &str, args: &[CompareTerm]) -> Outcome {
    warm_resolver();
    let mut ops = Vec::new();
    encode_nif(name, 0, false, Wait::No, args.iter().map(encode_compare_desc), &mut ops);
    let (mut calls, left, leaked) = run(&ops);
    assert!(!left);
    assert_eq!(leaked, 0, "files left open by {name}");
    assert_eq!(calls.len(), 1, "unexpected call count for {name}: {calls:?}");
    let mut outcomes = calls.pop().unwrap();
    assert_eq!(outcomes.len(), 1, "unexpected outcome count for {name}: {outcomes:?}");
    outcomes.pop().unwrap()
}

fn check_map_keys(map: &CompareTerm, expected_keys: &[&str]) {
    let CompareTerm::Map(entries) = map else { panic!("not a map: {map:?}") };
    assert_eq!(entries.len(), expected_keys.len(), "unexpected map entries: {entries:?}");
    for key in expected_keys {
        let count = entries.iter().filter(|(k, _)| k == &atom(key)).count();
        assert_eq!(count, 1, "key {key:?} appeared {count} times in {entries:?}");
    }
}

fn field<'a>(map: &'a CompareTerm, key: &str) -> &'a CompareTerm {
    let CompareTerm::Map(entries) = map else { panic!("not a map: {map:?}") };
    let mut matches = entries.iter().filter(|(k, _)| k == &atom(key));
    let (_, value) = matches.next().unwrap_or_else(|| panic!("missing key {key:?} in {map:?}"));
    assert!(matches.next().is_none(), "duplicate key {key:?} in {map:?}");
    value
}

fn eai_errno_to_term(err: i32) -> CompareTerm {
    match err {
        libc::EAI_AGAIN => atom("eaiagain"),
        libc::EAI_BADFLAGS => atom("eaibadflags"),
        libc::EAI_FAIL => atom("eaifail"),
        libc::EAI_FAMILY => atom("eaifamily"),
        libc::EAI_MEMORY => atom("eaimemory"),
        libc::EAI_NONAME => atom("eainoname"),
        libc::EAI_SERVICE => atom("eaiservice"),
        libc::EAI_SOCKTYPE => atom("eaisocktype"),
        _ => int(err.into()),
    }
}

#[ephyra::test(gen = ephyra::any::<(u32, Option<u16>)>())]
fn numeric_address(case: (u32, Option<u16>)) {
    let _lock = lock();
    let (ip, port) = case;
    let ip = Ipv4Addr::from(ip);
    let service = port.map_or_else(|| atom("undefined"), |p| string(&p.to_string()));
    let result = call("net:getaddrinfo_nif/2", &[string(&ip.to_string()), service]);
    let CompareTerm::List(infos, tail) = ok_value(&result, "getaddrinfo") else {
        panic!("no addresses: {result:?}");
    };
    assert_eq!(**tail, CompareTerm::Nil);
    let mut tcp = false;
    let mut udp = false;
    for info in infos {
        check_map_keys(info, &["family", "protocol", "type", "address", "addr"]);
        assert_eq!(field(info, "family"), &atom("inet"));
        let addr = field(info, "addr");
        check_map_keys(addr, &["family", "addr", "port"]);
        assert_eq!(field(info, "address"), addr);
        assert_eq!(field(addr, "family"), &atom("inet"));
        assert_eq!(field(addr, "addr"), &tuple(ip.octets().map(|b| int(b.into())).to_vec()));
        assert_eq!(field(addr, "port"), &int(port.unwrap_or_default().into()));
        let protocol = field(info, "protocol");
        let kind = field(info, "type");
        if protocol == &atom("tcp") {
            assert_eq!(kind, &atom("stream"));
            tcp = true;
        } else if protocol == &atom("udp") {
            assert_eq!(kind, &atom("dgram"));
            udp = true;
        } else {
            // Linux also returns a raw socket.
            assert_eq!((protocol, kind), (&atom("undefined"), &atom("undefined")));
        }
    }
    assert!(tcp && udp);
}

#[test]
fn platform_resolver_errors() {
    let _lock = lock();
    unsafe extern "C" {
        fn avm_shim_check_eai_errors() -> libc::c_int;
    }
    assert_eq!(unsafe { avm_shim_check_eai_errors() }, 0, "incorrect EAI mapping");
}

#[test]
fn resolver_accepts_mixed_iolists() {
    let _lock = lock();
    let lookup = "net:getaddrinfo_nif/2";
    let expected = call(lookup, &[string("127.0.0.1"), string("80")]);
    ok_value(&expected, lookup);
    let mixed = |prefix: &str, suffix: &[u8]| CompareTerm::List(
        vec![string(prefix), CompareTerm::Binary(suffix.to_vec())],
        Box::new(CompareTerm::Nil),
    );
    assert_eq!(call(lookup, &[mixed("127.", b"0.0.1"), mixed("8", b"0")]), expected);
}

#[test]
fn bad_arguments_and_hostname() {
    let _lock = lock();
    let missing = atom("undefined");
    for args in
        [[missing.clone(), missing.clone()], [int(1), missing], [string("127.0.0.1"), int(80)]]
    {
        assert_eq!(call("net:getaddrinfo_nif/2", &args), Outcome::Raise(atom("badarg")));
    }
    // The IPv4 resolver rejects IPv6 literals. Compare against libc::getaddrinfo(PF_INET).
    let expected_rc = unsafe {
        let mut hints: libc::addrinfo = std::mem::zeroed();
        hints.ai_family = libc::PF_INET;
        let mut res: *mut libc::addrinfo = std::ptr::null_mut();
        let rc = libc::getaddrinfo(c"::1".as_ptr(), std::ptr::null(), &hints, &mut res);
        if !res.is_null() {
            libc::freeaddrinfo(res);
        }
        rc
    };
    assert_ne!(expected_rc, 0, "expected PF_INET getaddrinfo(::1) to fail");
    let result = call("net:getaddrinfo_nif/2", &[string("::1"), atom("undefined")]);
    assert_eq!(result, Outcome::Value(tuple(vec![atom("error"), eai_errno_to_term(expected_rc)])));

    let mut buf = [0u8; 256];
    assert_eq!(unsafe { libc::gethostname(buf.as_mut_ptr().cast(), buf.len()) }, 0);
    let len = buf.iter().position(|&b| b == 0).unwrap();
    let result = call("net:gethostname/0", &[]);
    assert_eq!(
        ok_value(&result, "gethostname"),
        &string(std::str::from_utf8(&buf[..len]).unwrap())
    );
}
