//! Each case starts a fresh AtomVM client and connects to the same echo peer.

use super::{
    atom, encode_step, int, lock, ok_value, run, Address, CompareTerm, Op, Outcome, Step, Wait,
};
use atomvm_ephyra::{
    encode_compare_desc,
    socket::{encode_nif, Port, DESC_SLOT},
};
use std::io::{BufRead, BufReader};
use std::process::{Command, Stdio};

fn exchange(port: u16, data: Vec<u8>, chunk: u8) {
    let mut ops = Vec::new();
    let mut expected = Vec::new();
    let slot = |i| vec![DESC_SLOT, i];
    let term = |t| encode_compare_desc(&t);
    let mut ssl = |name: &str, dest, args: Vec<Vec<u8>>, result: &'static str| {
        let mfa = format!("ssl:nif_{name}/{}", args.len());
        let wait = match name {
            "handshake_step" => Wait::Yes,
            "read" => Wait::Drain(data.len() as u32),
            _ => Wait::No,
        };
        encode_nif(&mfa, dest, false, wait, args.into_iter(), &mut ops);
        expected.push((mfa, result));
    };
    // The RNG retains the entropy source, so the SSL context can reuse slot 1.
    ssl("entropy_init", 1, vec![], "resource");
    ssl("ctr_drbg_init", 2, vec![], "resource");
    ssl("ctr_drbg_seed", 0, vec![slot(2), slot(1), term(CompareTerm::Binary(vec![]))], "ok");
    ssl("init", 1, vec![], "resource");
    ssl("set_bio", 0, vec![slot(1), slot(0)], "ok");
    ssl("config_init", 3, vec![], "resource");
    ssl("setup", 0, vec![slot(1), slot(2)], "badarg");
    ssl("conf_authmode", 0, vec![slot(3), term(atom("invalid"))], "badarg");
    ssl("config_defaults", 0, vec![slot(3), term(atom("client")), term(atom("stream"))], "ok");
    ssl("conf_rng", 0, vec![slot(3), slot(2)], "ok");
    ssl("conf_authmode", 0, vec![slot(3), term(atom("none"))], "ok");
    ssl("setup", 0, vec![slot(1), slot(3)], "ok");
    ssl("set_hostname", 0, vec![slot(1), term(CompareTerm::Binary(b"localhost".to_vec()))], "ok");
    ssl("handshake_step", 0, vec![slot(1)], "done");
    ssl("write", 0, vec![slot(1), term(CompareTerm::Binary(data.clone()))], "ok");
    ssl("read", 0, vec![slot(1), term(int(chunk.into()))], "data");
    ssl("close_notify", 0, vec![slot(1)], "ok");

    let mut calls = Vec::new();
    let addr = Address::Map {
        family: Some(atom("inet")),
        addr: Some(atom("loopback")),
        port: Some(Port::Int(port.into())),
        extra: false,
    };
    for op in [Op::Open { tcp: true }, Op::Connect(addr)] {
        encode_step(&Step { slot: 0, limit: false, op }, Wait::No, &[], &mut calls);
    }
    // connect only starts the nonblocking connect, and connect_result reports
    // SO_ERROR, which is 0 before a pending connect completes. Wait until the
    // peer name is available, as socket:connect/2 waits for writability.
    encode_nif(
        "socket:peername/1",
        0,
        false,
        Wait::Yes,
        [slot(0)].into_iter(),
        &mut calls,
    );
    encode_step(
        &Step { slot: 0, limit: false, op: Op::ConnectResult },
        Wait::No,
        &[],
        &mut calls,
    );
    calls.extend(ops);
    let (results, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(results.len(), 4 + expected.len());
    assert_eq!(results[0], [Outcome::Value(atom("resource"))]);
    assert!(["ok", "undefined"].iter().any(|s| results[1] == [Outcome::Value(atom(s))]));
    assert!(matches!(ok_value(&results[2][0], "peername"), CompareTerm::Map(_)));
    assert_eq!(results[3], [Outcome::Value(atom("ok"))]);
    for ((name, result), outcomes) in expected.into_iter().zip(&results[4..]) {
        if result == "data" {
            let mut received = Vec::new();
            for outcome in outcomes {
                let CompareTerm::Binary(bytes) = ok_value(outcome, &name) else {
                    panic!("{outcome:?}")
                };
                assert!(!bytes.is_empty() && (chunk == 0 || bytes.len() <= chunk as usize));
                received.extend_from_slice(bytes);
            }
            assert_eq!(received, data);
        } else if result == "badarg" {
            assert_eq!(outcomes, &[Outcome::Raise(atom(result))], "{name}");
        } else {
            assert_eq!(outcomes, &[Outcome::Value(atom(result))], "{name}");
        }
    }
}

#[test]
fn tls_echo() {
    let _lock = lock();
    let mut peer = Command::new("python3")
        .arg("tests/socket/peer.py")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut line = String::new();
    BufReader::new(peer.stdout.take().unwrap()).read_line(&mut line).unwrap();
    let port = line.trim().parse().expect("TLS peer did not report a port");
    let config = ephyra::Config::default().name("tls_echo").tests(50);
    let report = ephyra::check(&config, ephyra::any::<(Vec<u8>, u8)>(), |(mut data, chunk)| {
        data.push(0);
        exchange(port, data, chunk);
    });
    // wait closes stdin, which tells the peer to stop accepting connections.
    assert!(peer.wait().unwrap().success());
    report.assert_passed();
}
