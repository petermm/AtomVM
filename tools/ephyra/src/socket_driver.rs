//! Generated loopback TCP/UDP command sequences for `socket_driver.c`.

use ephyra::{Gen, GenExt, Source};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SocketDriverScenario {
    TcpPassiveEcho {
        active_binary: bool,
        buffer: u16,
        payloads: Vec<Vec<u8>>,
        recv_lens: Vec<u16>,
    },
    TcpActiveEcho {
        server_binary: bool,
        client_binary: bool,
        to_server: Vec<u8>,
        to_client: Vec<u8>,
    },
    UdpExchange {
        server_binary: bool,
        buffer: u16,
        packets: Vec<Vec<u8>>,
    },
    InvalidCommand {
        proto_tcp: bool,
        kind: u8,
    },
}

pub fn socket_driver_case_support(case: &SocketDriverScenario) -> bool {
    match case {
        SocketDriverScenario::TcpPassiveEcho {
            buffer,
            payloads,
            recv_lens,
            ..
        } => {
            *buffer >= 1
                && *buffer <= 1024
                && !payloads.is_empty()
                && payloads.len() <= 4
                && payloads.iter().all(|p| !p.is_empty() && p.len() <= 64)
                && recv_lens.len() == payloads.len()
                && recv_lens.iter().all(|&l| l <= 64)
        }
        SocketDriverScenario::TcpActiveEcho {
            to_server,
            to_client,
            ..
        } => {
            !to_server.is_empty()
                && to_server.len() <= 64
                && !to_client.is_empty()
                && to_client.len() <= 64
        }
        SocketDriverScenario::UdpExchange {
            buffer, packets, ..
        } => {
            *buffer >= 1
                && *buffer <= 1024
                && !packets.is_empty()
                && packets.len() <= 4
                && packets.iter().all(|p| p.len() <= 64)
        }
        SocketDriverScenario::InvalidCommand { kind, .. } => *kind <= 4,
    }
}

pub fn socket_driver_case_metrics(
    case: &SocketDriverScenario,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    let kind = match case {
        SocketDriverScenario::TcpPassiveEcho { .. } => 1.0,
        SocketDriverScenario::TcpActiveEcho { .. } => 2.0,
        SocketDriverScenario::UdpExchange { .. } => 3.0,
        SocketDriverScenario::InvalidCommand { .. } => 4.0,
    };
    vec![("kind", kind)]
}

#[ephyra::shrinker]
fn shrink_socket_driver_case(case: &SocketDriverScenario) -> Vec<SocketDriverScenario> {
    let mut out = Vec::new();
    match case {
        SocketDriverScenario::TcpPassiveEcho {
            active_binary,
            buffer,
            payloads,
            recv_lens,
        } => {
            if payloads.len() > 1 {
                out.push(SocketDriverScenario::TcpPassiveEcho {
                    active_binary: *active_binary,
                    buffer: *buffer,
                    payloads: payloads[..1].to_vec(),
                    recv_lens: recv_lens[..1].to_vec(),
                });
            }
            if payloads[0].len() > 1 {
                out.push(SocketDriverScenario::TcpPassiveEcho {
                    active_binary: *active_binary,
                    buffer: *buffer,
                    payloads: vec![payloads[0][..1].to_vec()],
                    recv_lens: vec![recv_lens[0].min(1)],
                });
            }
        }
        SocketDriverScenario::TcpActiveEcho {
            server_binary,
            client_binary,
            to_server,
            to_client,
        } => {
            if to_server.len() > 1 || to_client.len() > 1 {
                out.push(SocketDriverScenario::TcpActiveEcho {
                    server_binary: *server_binary,
                    client_binary: *client_binary,
                    to_server: to_server[..1].to_vec(),
                    to_client: to_client[..1].to_vec(),
                });
            }
        }
        SocketDriverScenario::UdpExchange {
            server_binary,
            buffer,
            packets,
        } => {
            if packets.len() > 1 {
                out.push(SocketDriverScenario::UdpExchange {
                    server_binary: *server_binary,
                    buffer: *buffer,
                    packets: packets[..1].to_vec(),
                });
            }
        }
        SocketDriverScenario::InvalidCommand { .. } => {}
    }
    out
}

fn gen_payload(g: &mut Source, min_len: usize, max_len: usize) -> Vec<u8> {
    let len = g.int(min_len..=max_len);
    let seed = g.int(0u8..=255);
    (0..len)
        .map(|i| seed.wrapping_add((i * 37 + 11) as u8))
        .collect()
}

#[ephyra::generator(socket_driver_case_support, metrics = socket_driver_case_metrics)]
pub fn socket_driver_cases() -> impl Gen<Value = SocketDriverScenario> {
    (|g: &mut Source| match g.index(4) {
        0 => {
            let count = g.int(1usize..=3);
            let mut payloads = Vec::with_capacity(count);
            let mut recv_lens = Vec::with_capacity(count);
            for _ in 0..count {
                let p = gen_payload(g, 1, 24);
                let l = if g.bool_with(0.5) {
                    0
                } else {
                    g.int(1u16..=(p.len() as u16))
                };
                payloads.push(p);
                recv_lens.push(l);
            }
            SocketDriverScenario::TcpPassiveEcho {
                active_binary: g.bool_with(0.5),
                buffer: g.int(8u16..=64),
                payloads,
                recv_lens,
            }
        }
        1 => SocketDriverScenario::TcpActiveEcho {
            server_binary: g.bool_with(0.5),
            client_binary: g.bool_with(0.5),
            to_server: gen_payload(g, 1, 32),
            to_client: gen_payload(g, 1, 32),
        },
        2 => {
            let count = g.int(1usize..=3);
            let packets = (0..count).map(|_| gen_payload(g, 0, 24)).collect();
            SocketDriverScenario::UdpExchange {
                server_binary: g.bool_with(0.5),
                buffer: g.int(8u16..=64),
                packets,
            }
        }
        _ => SocketDriverScenario::InvalidCommand {
            proto_tcp: g.bool_with(0.5),
            kind: g.int(0u8..=4),
        },
    })
    .with_shrink(shrink_socket_driver_case)
}
