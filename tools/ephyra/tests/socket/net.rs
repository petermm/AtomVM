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

fn call(name: &str, args: &[CompareTerm]) -> Outcome {
    let mut ops = Vec::new();
    encode_nif(name, 0, false, Wait::No, args.iter().map(encode_compare_desc), &mut ops);
    let (mut calls, left, _) = run(&ops);
    assert!(!left);
    calls.pop().unwrap().pop().unwrap()
}

fn field<'a>(map: &'a CompareTerm, key: &str) -> &'a CompareTerm {
    let CompareTerm::Map(entries) = map else { panic!("not a map: {map:?}") };
    &entries.iter().find(|(k, _)| k == &atom(key)).unwrap().1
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
        assert_eq!(field(info, "family"), &atom("inet"));
        let addr = field(info, "addr");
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
fn bad_arguments_and_hostname() {
    let _lock = lock();
    let missing = atom("undefined");
    for args in
        [[missing.clone(), missing.clone()], [int(1), missing], [string("127.0.0.1"), int(80)]]
    {
        assert_eq!(call("net:getaddrinfo_nif/2", &args), Outcome::Raise(atom("badarg")));
    }
    // The IPv4 resolver rejects IPv6 literals. The EAI code depends on libc.
    let result = call("net:getaddrinfo_nif/2", &[string("::1"), atom("undefined")]);
    let Outcome::Value(CompareTerm::Tuple(items)) = result else { panic!("{result:?}") };
    assert!(
        matches!(&items[..], [status, CompareTerm::Atom(_) | CompareTerm::Int(_)] if status == &atom("error"))
    );

    let mut buf = [0u8; 256];
    assert_eq!(unsafe { libc::gethostname(buf.as_mut_ptr().cast(), buf.len()) }, 0);
    let len = buf.iter().position(|&b| b == 0).unwrap();
    let result = call("net:gethostname/0", &[]);
    assert_eq!(
        ok_value(&result, "gethostname"),
        &string(std::str::from_utf8(&buf[..len]).unwrap())
    );
}
