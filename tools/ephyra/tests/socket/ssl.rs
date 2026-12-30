//! Each case starts a fresh AtomVM client and connects to the same echo peer.

use super::{
    atom, encode_step, int, lock, ok_value, run, tuple, Address, CompareTerm, Op, Outcome, Step,
    Wait,
};
use atomvm_ephyra::{
    encode_compare_desc,
    socket::{
        encode_nif, ssl_exchange_cases, ssl_state_machine_cases, Port, SslExchangeCase,
        SslStateCase, SslStateOp, DESC_SLOT,
    },
};

fn assert_loopback_peername(term: &CompareTerm, expected_port: u16) {
    let CompareTerm::Map(entries) = term else {
        panic!("expected peername map, got {term:?}");
    };
    assert_eq!(entries.len(), 3, "unexpected peername entries: {entries:?}");
    let get = |key: &str| {
        entries
            .iter()
            .find(|(k, _)| k == &atom(key))
            .map(|(_, v)| v)
            .unwrap_or_else(|| panic!("missing peername key {key:?} in {entries:?}"))
    };
    assert_eq!(get("family"), &atom("inet"));
    assert_eq!(
        get("addr"),
        &CompareTerm::Tuple(vec![int(127), int(0), int(0), int(1)])
    );
    assert_eq!(get("port"), &int(i64::from(expected_port)));
}

fn assert_connect_results(results: &[Vec<Outcome>], port: u16) {
    assert_eq!(results[0], [Outcome::Value(tuple(vec![atom("ok"), atom("socket")]))]);
    // Nonblocking loopback connect returns `ok` immediately or `undefined`
    // (EINPROGRESS) until peername completes the handshake.
    assert!(
        results[1] == [Outcome::Value(atom("ok"))]
            || results[1] == [Outcome::Value(atom("undefined"))],
        "unexpected connect outcome: {:?}",
        results[1]
    );
    assert_loopback_peername(ok_value(&results[2][0], "peername"), port);
    assert_eq!(results[3], [Outcome::Value(atom("ok"))]);
}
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
    // The handshake must use the connected replacement, not the first socket.
    ssl("set_bio", 0, vec![slot(1), slot(3)], "ok");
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
    ssl("write", 0, vec![slot(1), term(CompareTerm::Binary(vec![]))], "ok");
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
    encode_step(
        &Step { slot: 3, limit: false, op: Op::Open { tcp: true } },
        Wait::No,
        &[],
        &mut calls,
    );
    calls.extend(ops);
    let (results, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(results.len(), 5 + expected.len());
    assert_connect_results(&results[..4], port);
    assert_eq!(results[4], vec![Outcome::Value(tuple(vec![atom("ok"), atom("socket")]))]);
    for ((name, result), outcomes) in expected.into_iter().zip(&results[5..]) {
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

fn spawn_peer(strict: bool) -> (std::process::Child, u16) {
    let mut cmd = Command::new("python3");
    cmd.arg("tests/socket/peer.py");
    if strict {
        cmd.arg("--strict");
    }
    let mut peer = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut line = String::new();
    BufReader::new(peer.stdout.take().unwrap())
        .read_line(&mut line)
        .unwrap();
    let port = line.trim().parse().expect("TLS peer did not report a port");
    (peer, port)
}

fn connect_calls(port: u16) -> Vec<u8> {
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
        [vec![DESC_SLOT, 0]].into_iter(),
        &mut calls,
    );
    encode_step(
        &Step {
            slot: 0,
            limit: false,
            op: Op::ConnectResult,
        },
        Wait::No,
        &[],
        &mut calls,
    );
    calls
}

#[test]
fn tls_echo() {
    let _lock = lock();
    let (mut peer, port) = spawn_peer(true);
    let config = ephyra::Config::default().name("tls_echo").tests(50);
    let report = ephyra::check(&config, ephyra::any::<(Vec<u8>, u8)>(), |(mut data, chunk)| {
        data.push(0);
        exchange(port, data, chunk);
    });
    // wait closes stdin, which tells the peer to stop accepting connections.
    assert!(peer.wait().unwrap().success());
    report.assert_passed();
}

#[test]
fn tls_partial_write_and_read() {
    let _lock = lock();
    let (mut peer, port) = spawn_peer(false);
    let slot = |i: u8| vec![DESC_SLOT, i];
    let term = |t: CompareTerm| encode_compare_desc(&t);
    let mut calls = connect_calls(port);
    let mut ssl = |name: &str, dest: u8, args: Vec<Vec<u8>>, wait: Wait| {
        let mfa = format!("ssl:nif_{name}/{}", args.len());
        encode_nif(&mfa, dest, false, wait, args.into_iter(), &mut calls);
    };
    ssl("entropy_init", 1, vec![], Wait::No);
    ssl("ctr_drbg_init", 2, vec![], Wait::No);
    ssl(
        "ctr_drbg_seed",
        0,
        vec![
            slot(2),
            slot(1),
            term(CompareTerm::Binary(vec![])),
        ],
        Wait::No,
    );
    ssl("init", 1, vec![], Wait::No);
    ssl("set_bio", 0, vec![slot(1), slot(0)], Wait::No);
    ssl("config_init", 3, vec![], Wait::No);
    ssl(
        "config_defaults",
        0,
        vec![slot(3), term(atom("client")), term(atom("stream"))],
        Wait::No,
    );
    ssl("conf_rng", 0, vec![slot(3), slot(2)], Wait::No);
    ssl(
        "conf_authmode",
        0,
        vec![slot(3), term(atom("none"))],
        Wait::No,
    );
    ssl("setup", 0, vec![slot(1), slot(3)], Wait::No);
    ssl(
        "set_hostname",
        0,
        vec![slot(1), term(CompareTerm::Binary(b"localhost".to_vec()))],
        Wait::No,
    );
    ssl("handshake_step", 0, vec![slot(1)], Wait::Yes);

    let payload_len = 40000usize;
    let payload: Vec<u8> = (0..payload_len)
        .map(|i| ((i * 131 + 17) & 0xff) as u8)
        .collect();
    ssl(
        "write",
        0,
        vec![slot(1), term(CompareTerm::Binary(payload.clone()))],
        Wait::No,
    );
    ssl("read", 0, vec![slot(1), term(int(65536))], Wait::Yes);
    // A partial write that cannot grow the heap raises out_of_memory.
    encode_nif(
        "ssl:nif_write/2",
        0,
        true,
        Wait::No,
        [slot(1), term(CompareTerm::Binary(payload.clone()))].into_iter(),
        &mut calls,
    );

    let (results, left, leaked) = run(&calls);
    assert!(!left);
    assert_eq!(leaked, 0);
    // The handshake step drains through Wait::Yes to a single outcome.
    assert_eq!(results.len(), 4 + 15);
    assert_connect_results(&results[..4], port);
    assert_eq!(results[4 + 11], vec![Outcome::Value(atom("done"))]);
    let write_outcomes = &results[4 + 12];
    assert_eq!(write_outcomes.len(), 1);
    let rest = match &write_outcomes[0] {
        Outcome::Value(CompareTerm::Tuple(items))
            if items.len() == 2 && items[0] == atom("ok") =>
        {
            match &items[1] {
                CompareTerm::Binary(rest) => rest,
                other => panic!("unexpected partial write payload: {other:?}"),
            }
        }
        other => panic!("unexpected partial write outcome: {other:?}"),
    };
    assert!(rest.len() > 0 && rest.len() < payload_len);
    let written = payload_len - rest.len();
    assert_eq!(rest.as_slice(), &payload[written..]);
    let read_outcomes = &results[4 + 13];
    assert_eq!(read_outcomes.len(), 1);
    let read_data = match &read_outcomes[0] {
        Outcome::Value(CompareTerm::Tuple(items))
            if items.len() == 2 && items[0] == atom("ok") =>
        {
            match &items[1] {
                CompareTerm::Binary(data) => data,
                other => panic!("unexpected partial read payload: {other:?}"),
            }
        }
        other => panic!("unexpected partial read outcome: {other:?}"),
    };
    assert!(!read_data.is_empty() && read_data.len() <= written);
    assert_eq!(read_data.as_slice(), &payload[..read_data.len()]);
    assert_eq!(
        results[4 + 14],
        vec![Outcome::Raise(atom("out_of_memory"))],
        "limited partial write"
    );
    assert!(peer.wait().unwrap().success());

    // Verify full 100% byte accounting of the written prefix by draining the
    // exact remaining bytes from a second connection.
    let (mut peer2, port2) = spawn_peer(true);
    let mut drain_calls = connect_calls(port2);
    let mut ssl2 = |name: &str, dest: u8, args: Vec<Vec<u8>>, wait: Wait| {
        let mfa = format!("ssl:nif_{name}/{}", args.len());
        encode_nif(&mfa, dest, false, wait, args.into_iter(), &mut drain_calls);
    };
    ssl2("entropy_init", 1, vec![], Wait::No);
    ssl2("ctr_drbg_init", 2, vec![], Wait::No);
    ssl2("ctr_drbg_seed", 0, vec![slot(2), slot(1), term(CompareTerm::Binary(vec![]))], Wait::No);
    ssl2("init", 1, vec![], Wait::No);
    ssl2("set_bio", 0, vec![slot(1), slot(0)], Wait::No);
    ssl2("config_init", 3, vec![], Wait::No);
    ssl2("config_defaults", 0, vec![slot(3), term(atom("client")), term(atom("stream"))], Wait::No);
    ssl2("conf_rng", 0, vec![slot(3), slot(2)], Wait::No);
    ssl2("conf_authmode", 0, vec![slot(3), term(atom("none"))], Wait::No);
    ssl2("setup", 0, vec![slot(1), slot(3)], Wait::No);
    ssl2("set_hostname", 0, vec![slot(1), term(CompareTerm::Binary(b"localhost".to_vec()))], Wait::No);
    ssl2("handshake_step", 0, vec![slot(1)], Wait::Yes);
    let prefix = &payload[..written];
    for chunk in prefix.chunks(8192) {
        ssl2("write", 0, vec![slot(1), term(CompareTerm::Binary(chunk.to_vec()))], Wait::Yes);
    }
    ssl2("read", 0, vec![slot(1), term(int(4096))], Wait::Drain(prefix.len() as u32));
    ssl2("close_notify", 0, vec![slot(1)], Wait::No);
    let (res2, left2, leaked2) = run(&drain_calls);
    assert!(!left2);
    assert_eq!(leaked2, 0);
    assert_connect_results(&res2[..4], port2);
    let n_chunks = prefix.chunks(8192).len();
    let mut full_echo = Vec::new();
    for outcome in &res2[4 + 12 + n_chunks] {
        let CompareTerm::Binary(bytes) = ok_value(outcome, "ssl:nif_read/2") else {
            panic!("{outcome:?}");
        };
        full_echo.extend_from_slice(bytes);
    }
    assert_eq!(full_echo, prefix);
    assert_eq!(res2[4 + 12 + n_chunks + 1], vec![Outcome::Value(atom("ok"))]);
    assert!(peer2.wait().unwrap().success());
}

#[test]
fn ssl_set_bio_retains_socket_after_drop() {
    let _lock = lock();
    let slot = |i: u8| vec![DESC_SLOT, i];
    let term = |t: CompareTerm| encode_compare_desc(&t);
    let mut ops = Vec::new();
    encode_nif(
        "socket:open/3",
        0,
        false,
        Wait::No,
        [term(atom("inet")), term(atom("stream")), term(atom("tcp"))].into_iter(),
        &mut ops,
    );
    encode_nif("ssl:nif_init/0", 1, false, Wait::No, [].into_iter(), &mut ops);
    encode_nif(
        "ssl:nif_set_bio/2",
        0,
        false,
        Wait::No,
        [slot(1), slot(0)].into_iter(),
        &mut ops,
    );
    // Overwrite slot 0 with a fresh SSL context so the original socket ref in
    // slot 0 is dropped and collected; ssl context in slot 1 must retain it.
    encode_nif("ssl:nif_init/0", 0, false, Wait::No, [].into_iter(), &mut ops);
    encode_nif(
        "erlang:garbage_collect/0",
        0,
        false,
        Wait::No,
        [].into_iter(),
        &mut ops,
    );
    encode_nif(
        "ssl:nif_entropy_init/0",
        2,
        false,
        Wait::No,
        [].into_iter(),
        &mut ops,
    );
    encode_nif(
        "ssl:nif_ctr_drbg_init/0",
        3,
        false,
        Wait::No,
        [].into_iter(),
        &mut ops,
    );
    encode_nif(
        "ssl:nif_ctr_drbg_seed/3",
        0,
        false,
        Wait::No,
        [slot(3), slot(2), term(CompareTerm::Binary(vec![]))].into_iter(),
        &mut ops,
    );
    encode_nif("ssl:nif_config_init/0", 0, false, Wait::No, [].into_iter(), &mut ops);
    encode_nif(
        "ssl:nif_config_defaults/3",
        0,
        false,
        Wait::No,
        [slot(0), term(atom("client")), term(atom("stream"))].into_iter(),
        &mut ops,
    );
    encode_nif(
        "ssl:nif_conf_rng/2",
        0,
        false,
        Wait::No,
        [slot(0), slot(3)].into_iter(),
        &mut ops,
    );
    encode_nif(
        "ssl:nif_setup/2",
        0,
        false,
        Wait::No,
        [slot(1), slot(0)].into_iter(),
        &mut ops,
    );
    // Advance through mbedTLS client hello steps until send_cb runs on the retained SocketResource.
    encode_nif(
        "ssl:nif_handshake_step/1",
        0,
        false,
        Wait::Yes,
        [slot(1)].into_iter(),
        &mut ops,
    );
    let (results, left, leaked) = run(&ops);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(results[0], vec![Outcome::Value(tuple(vec![atom("ok"), atom("socket")]))]);
    assert_eq!(results[1], vec![Outcome::Value(atom("resource"))]);
    assert_eq!(results[2], vec![Outcome::Value(atom("ok"))]);
    assert_eq!(results[3], vec![Outcome::Value(atom("resource"))]);
    assert_eq!(results[8], vec![Outcome::Value(atom("resource"))]);
    assert_eq!(results[11], vec![Outcome::Value(atom("ok"))]);
    let (last, prefix) = results[12].split_last().expect("handshake_step result");
    assert!(
        prefix.iter().all(|o| *o == Outcome::Value(atom("ok"))),
        "unexpected intermediate handshake_step results: {:?}",
        results[12]
    );
    assert!(
        matches!(
            last,
            Outcome::Value(CompareTerm::Tuple(items)) if items.len() == 2 && items[0] == atom("error")
        ),
        "unexpected final handshake_step result: {last:?}"
    );
}

#[ephyra::test(gen = ssl_state_machine_cases())]
fn ssl_state_machine_matches_model(case: SslStateCase) {
    let _lock = lock();
    let slot = |i: u8| vec![DESC_SLOT, i];
    let term = |t: CompareTerm| encode_compare_desc(&t);
    let mut ops = Vec::new();
    let mut expected: Vec<Outcome> = Vec::with_capacity(case.ops.len());

    // Fixed slots: 0=entropy, 1=ctr_drbg, 2=ssl_ctx, 3=ssl_conf.
    let mut has_entropy = false;
    let mut has_drbg = false;
    let mut drbg_seeded = false;
    let mut has_ssl = false;
    let mut has_conf = false;
    let mut conf_defaults = false;
    let mut conf_has_rng = false;
    let mut has_setup = false;

    for op in &case.ops {
        match op {
            SslStateOp::EntropyInit => {
                encode_nif("ssl:nif_entropy_init/0", 0, false, Wait::No, [].into_iter(), &mut ops);
                has_entropy = true;
                expected.push(Outcome::Value(atom("resource")));
            }
            SslStateOp::CtrDrbgInit => {
                encode_nif("ssl:nif_ctr_drbg_init/0", 1, false, Wait::No, [].into_iter(), &mut ops);
                has_drbg = true;
                drbg_seeded = false;
                expected.push(Outcome::Value(atom("resource")));
            }
            SslStateOp::CtrDrbgSeed { personal } => {
                let drbg_arg = if has_drbg { slot(1) } else { term(atom("bad")) };
                let ent_arg = if has_entropy { slot(0) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_ctr_drbg_seed/3",
                    0,
                    false,
                    Wait::No,
                    [drbg_arg, ent_arg, term(CompareTerm::Binary(personal.clone()))].into_iter(),
                    &mut ops,
                );
                if has_drbg && has_entropy && !drbg_seeded && personal.len() <= 336 {
                    drbg_seeded = true;
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::Init => {
                encode_nif("ssl:nif_init/0", 2, false, Wait::No, [].into_iter(), &mut ops);
                has_ssl = true;
                has_setup = false;
                expected.push(Outcome::Value(atom("resource")));
            }
            SslStateOp::ConfigInit => {
                encode_nif("ssl:nif_config_init/0", 3, false, Wait::No, [].into_iter(), &mut ops);
                has_conf = true;
                conf_defaults = false;
                conf_has_rng = false;
                expected.push(Outcome::Value(atom("resource")));
            }
            SslStateOp::ConfigDefaults { valid } => {
                let conf_arg = if has_conf { slot(3) } else { term(atom("bad")) };
                let endpoint = if *valid { atom("client") } else { atom("invalid") };
                encode_nif(
                    "ssl:nif_config_defaults/3",
                    0,
                    false,
                    Wait::No,
                    [conf_arg, term(endpoint), term(atom("stream"))].into_iter(),
                    &mut ops,
                );
                if has_conf && *valid {
                    conf_defaults = true;
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::ConfRng => {
                let conf_arg = if has_conf { slot(3) } else { term(atom("bad")) };
                let drbg_arg = if has_drbg { slot(1) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_conf_rng/2",
                    0,
                    false,
                    Wait::No,
                    [conf_arg, drbg_arg].into_iter(),
                    &mut ops,
                );
                if has_conf && has_drbg {
                    conf_has_rng = true;
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::ConfAuthmode { mode } => {
                let conf_arg = if has_conf { slot(3) } else { term(atom("bad")) };
                let mode_atom = match mode {
                    0 => "none",
                    1 => "optional",
                    2 => "required",
                    _ => "invalid",
                };
                encode_nif(
                    "ssl:nif_conf_authmode/2",
                    0,
                    false,
                    Wait::No,
                    [conf_arg, term(atom(mode_atom))].into_iter(),
                    &mut ops,
                );
                if has_conf && *mode <= 2 {
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::Setup { valid } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                let conf_arg = if *valid && has_conf {
                    slot(3)
                } else {
                    term(atom("bad"))
                };
                encode_nif(
                    "ssl:nif_setup/2",
                    0,
                    false,
                    Wait::No,
                    [ssl_arg, conf_arg].into_iter(),
                    &mut ops,
                );
                // Mbed TLS 2.28 accepts a freshly initialized config at setup.
                let config_ready = cfg!(mbedtls_v2) || (conf_has_rng && conf_defaults);
                if has_ssl && !has_setup && *valid && has_conf && config_ready {
                    has_setup = true;
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::SetHostname { host } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_set_hostname/2",
                    0,
                    false,
                    Wait::No,
                    [ssl_arg, term(CompareTerm::Binary(host.clone()))].into_iter(),
                    &mut ops,
                );
                if has_ssl {
                    let _ = host;
                    // interop_term_to_string truncates binaries at the first NUL byte.
                    expected.push(Outcome::Value(atom("ok")));
                } else {
                    expected.push(Outcome::Raise(atom("badarg")));
                }
            }
            SslStateOp::HandshakeStep { limit } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_handshake_step/1",
                    0,
                    *limit,
                    Wait::No,
                    [ssl_arg].into_iter(),
                    &mut ops,
                );
                if !has_ssl {
                    expected.push(Outcome::Raise(atom("badarg")));
                } else if *limit {
                    expected.push(Outcome::Raise(atom("out_of_memory")));
                } else {
                    let _ = (conf_defaults, has_setup);
                    // Unconnected SSL context (no BIO) returns MBEDTLS_ERR_SSL_BAD_INPUT_DATA (-28928).
                    expected.push(Outcome::Value(CompareTerm::Tuple(vec![
                        atom("error"),
                        int(-28928),
                    ])));
                }
            }
            SslStateOp::Read { len } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_read/2",
                    0,
                    false,
                    Wait::No,
                    [ssl_arg, term(int(*len))].into_iter(),
                    &mut ops,
                );
                if !has_ssl || *len < 0 {
                    expected.push(Outcome::Raise(atom("badarg")));
                } else {
                    expected.push(Outcome::Value(CompareTerm::Tuple(vec![
                        atom("error"),
                        int(-28928),
                    ])));
                }
            }
            SslStateOp::Write { bytes, limit } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_write/2",
                    0,
                    *limit,
                    Wait::No,
                    [ssl_arg, term(CompareTerm::Binary(bytes.clone()))].into_iter(),
                    &mut ops,
                );
                if !has_ssl {
                    expected.push(Outcome::Raise(atom("badarg")));
                } else if *limit {
                    expected.push(Outcome::Raise(atom("out_of_memory")));
                } else {
                    expected.push(Outcome::Value(CompareTerm::Tuple(vec![
                        atom("error"),
                        int(-28928),
                    ])));
                }
            }
            SslStateOp::CloseNotify { limit } => {
                let ssl_arg = if has_ssl { slot(2) } else { term(atom("bad")) };
                encode_nif(
                    "ssl:nif_close_notify/1",
                    0,
                    *limit,
                    Wait::No,
                    [ssl_arg].into_iter(),
                    &mut ops,
                );
                if !has_ssl {
                    expected.push(Outcome::Raise(atom("badarg")));
                } else if has_setup {
                    // Without a BIO/handshake, mbedtls_ssl_close_notify() on a
                    // set-up context returns 0 (OK_ATOM, no heap allocation).
                    expected.push(Outcome::Value(atom("ok")));
                } else if *limit {
                    expected.push(Outcome::Raise(atom("out_of_memory")));
                } else {
                    expected.push(Outcome::Value(CompareTerm::Tuple(vec![
                        atom("error"),
                        int(-28928),
                    ])));
                }
            }
        }
    }

    let (results, left, leaked) = run(&ops);
    assert!(!left);
    assert_eq!(leaked, 0);
    assert_eq!(results.len(), expected.len());
    for (idx, (got, exp)) in results.iter().zip(expected.iter()).enumerate() {
        assert_eq!(got, &[exp.clone()], "op #{idx} {:?} mismatch", case.ops[idx]);
    }
}

#[test]
fn ssl_partial_exchange_matches_model() {
    let _lock = lock();
    let (mut peer, port) = spawn_peer(true);
    let config = ephyra::Config::default()
        .name("ssl_partial_exchange_matches_model")
        .tests(
            std::env::var("EPHYRA_TESTS")
                .ok()
                .and_then(|v| v.parse().ok())
                .unwrap_or(50),
        );
    let report = ephyra::check(&config, ssl_exchange_cases(), |case: SslExchangeCase| {
        let payload: Vec<u8> = (0..case.payload_len)
            .map(|i| case.seed.wrapping_add(((i * 131 + 17) & 0xff) as u8))
            .collect();
        let slot = |i: u8| vec![DESC_SLOT, i];
        let term = |t: CompareTerm| encode_compare_desc(&t);
        let mut calls = connect_calls(port);
        let mut ssl = |name: &str, dest: u8, args: Vec<Vec<u8>>, wait: Wait| {
            let mfa = format!("ssl:nif_{name}/{}", args.len());
            encode_nif(&mfa, dest, false, wait, args.into_iter(), &mut calls);
        };
        ssl("entropy_init", 1, vec![], Wait::No);
        ssl("ctr_drbg_init", 2, vec![], Wait::No);
        ssl(
            "ctr_drbg_seed",
            0,
            vec![slot(2), slot(1), term(CompareTerm::Binary(vec![]))],
            Wait::No,
        );
        ssl("init", 1, vec![], Wait::No);
        ssl("set_bio", 0, vec![slot(1), slot(0)], Wait::No);
        ssl("config_init", 3, vec![], Wait::No);
        ssl(
            "config_defaults",
            0,
            vec![slot(3), term(atom("client")), term(atom("stream"))],
            Wait::No,
        );
        ssl("conf_rng", 0, vec![slot(3), slot(2)], Wait::No);
        ssl(
            "conf_authmode",
            0,
            vec![slot(3), term(atom("none"))],
            Wait::No,
        );
        ssl("setup", 0, vec![slot(1), slot(3)], Wait::No);
        ssl(
            "set_hostname",
            0,
            vec![slot(1), term(CompareTerm::Binary(b"localhost".to_vec()))],
            Wait::No,
        );
        ssl("handshake_step", 0, vec![slot(1)], Wait::Yes);

        let mut sent_chunks = Vec::new();
        for chunk in payload.chunks(usize::from(case.write_chunk)) {
            sent_chunks.push(chunk.to_vec());
            ssl(
                "write",
                0,
                vec![slot(1), term(CompareTerm::Binary(chunk.to_vec()))],
                Wait::Yes,
            );
        }
        ssl(
            "read",
            0,
            vec![slot(1), term(int(i64::from(case.read_chunk)))],
            Wait::Drain(payload.len() as u32),
        );
        ssl("close_notify", 0, vec![slot(1)], Wait::No);

        let (results, left, leaked) = run(&calls);
        assert!(!left);
        assert_eq!(leaked, 0);
        assert_connect_results(&results[..4], port);
        assert_eq!(results[4 + 11], vec![Outcome::Value(atom("done"))]);
        let after_hs = 4 + 12;
        for (idx, _chunk) in sent_chunks.iter().enumerate() {
            assert_eq!(
                results[after_hs + idx],
                vec![Outcome::Value(atom("ok"))],
                "chunk #{idx} did not write completely"
            );
        }
        let read_idx = after_hs + sent_chunks.len();
        let mut received = Vec::new();
        for outcome in &results[read_idx] {
            let CompareTerm::Binary(bytes) = ok_value(outcome, "ssl:nif_read/2") else {
                panic!("{outcome:?}");
            };
            assert!(!bytes.is_empty());
            if case.read_chunk > 0 {
                assert!(bytes.len() <= usize::from(case.read_chunk));
            }
            received.extend_from_slice(bytes);
        }
        assert_eq!(received, payload);
        assert_eq!(results[read_idx + 1], vec![Outcome::Value(atom("ok"))]);
    });
    assert!(peer.wait().unwrap().success());
    report.assert_passed();
}
