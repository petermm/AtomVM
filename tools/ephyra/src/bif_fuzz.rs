//! Generated cases for Phase 7 BIF, ETS rollback, distribution packet, and
//! deep compare/ETF OOM property tests.

use crate::CompareTerm;
use ephyra::{Gen, GenExt, Source};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OomBifKind {
    ListToAtom,
    BinaryToAtom,
    BinaryToInteger,
    FloatToBinary,
    FloatToList,
    UniqueInteger,
    MemoryBinary,
    ListToBinary,
    ListToBitstring,
    ListsFlatten,
    ZlibCompress,
    CryptoHashInit,
    CryptoMacInit,
    CryptoCipherInit,
    CryptoPbkdf2,
    CryptoAeadGcm,
    EtsNewNamed,
    SystemInfoMachine,
}

impl OomBifKind {
    pub const ALL: [OomBifKind; 18] = [
        OomBifKind::ListToAtom,
        OomBifKind::BinaryToAtom,
        OomBifKind::BinaryToInteger,
        OomBifKind::FloatToBinary,
        OomBifKind::FloatToList,
        OomBifKind::UniqueInteger,
        OomBifKind::MemoryBinary,
        OomBifKind::ListToBinary,
        OomBifKind::ListToBitstring,
        OomBifKind::ListsFlatten,
        OomBifKind::ZlibCompress,
        OomBifKind::CryptoHashInit,
        OomBifKind::CryptoMacInit,
        OomBifKind::CryptoCipherInit,
        OomBifKind::CryptoPbkdf2,
        OomBifKind::CryptoAeadGcm,
        OomBifKind::EtsNewNamed,
        OomBifKind::SystemInfoMachine,
    ];
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BifOomCase {
    pub kind: OomBifKind,
    pub payload_len: u16,
    pub depth: u8,
    pub fail_at: u16,
    pub deny_growth: bool,
}

pub fn bif_oom_case_support(case: &BifOomCase) -> bool {
    case.payload_len <= 128 && case.depth <= 12 && case.fail_at <= 10
}

pub fn bif_oom_case_metrics(case: &BifOomCase, _size: usize) -> Vec<(&'static str, f64)> {
    let kind_idx = OomBifKind::ALL
        .iter()
        .position(|k| *k == case.kind)
        .unwrap_or(0);
    vec![
        ("kind", kind_idx as f64),
        ("fail_at", case.fail_at as f64),
        ("deny", if case.deny_growth { 1.0 } else { 0.0 }),
    ]
}

#[ephyra::shrinker]
fn shrink_bif_oom_case(case: &BifOomCase) -> Vec<BifOomCase> {
    let mut out = Vec::new();
    if case.fail_at > 0 {
        out.push(BifOomCase {
            fail_at: 0,
            ..case.clone()
        });
    }
    if case.deny_growth {
        out.push(BifOomCase {
            deny_growth: false,
            ..case.clone()
        });
    }
    if case.depth > 1 {
        out.push(BifOomCase {
            depth: 1,
            ..case.clone()
        });
    }
    if case.payload_len > 4 {
        out.push(BifOomCase {
            payload_len: 4,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(bif_oom_case_support, metrics = bif_oom_case_metrics)]
pub fn bifs_and_nifs_oom_cases() -> impl Gen<Value = BifOomCase> {
    (|g: &mut Source| BifOomCase {
        kind: OomBifKind::ALL[g.index(OomBifKind::ALL.len())],
        payload_len: g.int(0u16..=128),
        depth: g.int(0u8..=12),
        fail_at: g.int(0u16..=10),
        deny_growth: g.bool_with(0.5),
    })
    .with_shrink(shrink_bif_oom_case)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EtsTableType {
    Set,
    OrderedSet,
    Bag,
    DuplicateBag,
}

impl EtsTableType {
    pub const ALL: [EtsTableType; 4] = [
        EtsTableType::Set,
        EtsTableType::OrderedSet,
        EtsTableType::Bag,
        EtsTableType::DuplicateBag,
    ];

    pub fn atom_name(self) -> &'static str {
        match self {
            EtsTableType::Set => "set",
            EtsTableType::OrderedSet => "ordered_set",
            EtsTableType::Bag => "bag",
            EtsTableType::DuplicateBag => "duplicate_bag",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EtsMultimapOomCase {
    pub table_type: EtsTableType,
    pub insert_new: bool,
    pub batch: Vec<(u8, i16)>,
    pub fail_at: u16,
}

pub fn ets_multimap_oom_support(case: &EtsMultimapOomCase) -> bool {
    !case.batch.is_empty()
        && case.batch.len() <= 5
        && case.batch.iter().all(|(k, _)| *k < 6)
        && case.fail_at <= 20
}

pub fn ets_multimap_oom_metrics(
    case: &EtsMultimapOomCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("batch_len", case.batch.len() as f64),
        ("insert_new", if case.insert_new { 1.0 } else { 0.0 }),
        ("fail_at", case.fail_at as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_ets_multimap_oom_case(case: &EtsMultimapOomCase) -> Vec<EtsMultimapOomCase> {
    let mut out = Vec::new();
    if case.batch.len() > 1 {
        out.push(EtsMultimapOomCase {
            batch: case.batch[..1].to_vec(),
            ..case.clone()
        });
    }
    if case.fail_at > 0 {
        out.push(EtsMultimapOomCase {
            fail_at: 0,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(ets_multimap_oom_support, metrics = ets_multimap_oom_metrics)]
pub fn ets_multimap_oom_cases() -> impl Gen<Value = EtsMultimapOomCase> {
    (|g: &mut Source| {
        let len = g.int(1usize..=5);
        let batch = (0..len)
            .map(|_| (g.int(0u8..=5), g.int(-50i16..=50)))
            .collect();
        EtsMultimapOomCase {
            table_type: EtsTableType::ALL[g.index(EtsTableType::ALL.len())],
            insert_new: g.bool_with(0.5),
            batch,
            fail_at: g.int(0u16..=20),
        }
    })
    .with_shrink(shrink_ets_multimap_oom_case)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DistOpKind {
    Link,
    Unlink,
    Send,
    Exit,
    MonitorP,
    DemonitorP,
    SendSender,
    PayloadExit,
    SpawnRequest,
    UnlinkId,
    UnlinkIdAck,
    MalformedOpcode,
}

impl DistOpKind {
    pub const ALL: [DistOpKind; 12] = [
        DistOpKind::Link,
        DistOpKind::Unlink,
        DistOpKind::Send,
        DistOpKind::Exit,
        DistOpKind::MonitorP,
        DistOpKind::DemonitorP,
        DistOpKind::SendSender,
        DistOpKind::PayloadExit,
        DistOpKind::SpawnRequest,
        DistOpKind::UnlinkId,
        DistOpKind::UnlinkIdAck,
        DistOpKind::MalformedOpcode,
    ];
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DistPacketCase {
    pub op: DistOpKind,
    pub id: u8,
    pub fail_at: u16,
    pub deny_growth: bool,
}

pub fn dist_packet_case_support(case: &DistPacketCase) -> bool {
    case.fail_at <= 8
}

pub fn dist_packet_case_metrics(
    case: &DistPacketCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    let idx = DistOpKind::ALL
        .iter()
        .position(|k| *k == case.op)
        .unwrap_or(0);
    vec![
        ("op", idx as f64),
        ("fail_at", case.fail_at as f64),
        ("deny", if case.deny_growth { 1.0 } else { 0.0 }),
    ]
}

#[ephyra::shrinker]
fn shrink_dist_packet_case(case: &DistPacketCase) -> Vec<DistPacketCase> {
    let mut out = Vec::new();
    if case.fail_at > 0 {
        out.push(DistPacketCase {
            fail_at: 0,
            ..case.clone()
        });
    }
    if case.deny_growth {
        out.push(DistPacketCase {
            deny_growth: false,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(dist_packet_case_support, metrics = dist_packet_case_metrics)]
pub fn dist_packet_cases() -> impl Gen<Value = DistPacketCase> {
    (|g: &mut Source| DistPacketCase {
        op: DistOpKind::ALL[g.index(DistOpKind::ALL.len())],
        id: g.int(0u8..=10),
        fail_at: g.int(0u16..=8),
        deny_growth: g.bool_with(0.5),
    })
    .with_shrink(shrink_dist_packet_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DeepTermShape {
    List,
    Tuple,
    Map,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DeepCompareOomCase {
    pub shape: DeepTermShape,
    pub depth: u8,
    pub leaf_a: i8,
    pub leaf_b: i8,
    pub compare_lt: bool,
    pub fail_at: u16,
    pub deny_growth: bool,
}

pub fn deep_compare_oom_support(case: &DeepCompareOomCase) -> bool {
    let max_depth = match case.shape {
        DeepTermShape::List => 16,
        DeepTermShape::Tuple => 10,
        DeepTermShape::Map => 6,
    };
    case.depth >= 1 && case.depth <= max_depth && case.fail_at <= 8
}

pub fn deep_compare_oom_metrics(
    case: &DeepCompareOomCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    let shape = match case.shape {
        DeepTermShape::List => 0.0,
        DeepTermShape::Tuple => 1.0,
        DeepTermShape::Map => 2.0,
    };
    vec![
        ("shape", shape),
        ("depth", case.depth as f64),
        ("fail_at", case.fail_at as f64),
    ]
}

impl DeepCompareOomCase {
    pub fn build_terms(&self) -> (CompareTerm, CompareTerm) {
        let wrap = |mut t: CompareTerm| -> CompareTerm {
            for _ in 0..self.depth {
                t = match self.shape {
                    DeepTermShape::List => {
                        CompareTerm::List(vec![t], Box::new(CompareTerm::Nil))
                    }
                    DeepTermShape::Tuple => {
                        CompareTerm::Tuple(vec![t, CompareTerm::Int(1)])
                    }
                    DeepTermShape::Map => CompareTerm::Map(vec![
                        (CompareTerm::Int(1), t),
                        (CompareTerm::Int(2), CompareTerm::Int(2)),
                    ]),
                };
            }
            t
        };
        (
            wrap(CompareTerm::Int(self.leaf_a as i64)),
            wrap(CompareTerm::Int(self.leaf_b as i64)),
        )
    }

    pub fn build_etf(&self) -> (Vec<u8>, CompareTerm) {
        let mut bytes = vec![131u8];
        let mut term = CompareTerm::Int(self.leaf_a.unsigned_abs() as i64);
        for _ in 0..self.depth.min(8) {
            bytes.extend_from_slice(&[104, 1]);
            term = CompareTerm::Tuple(vec![term]);
        }
        bytes.extend_from_slice(&[97, self.leaf_a.unsigned_abs()]);
        (bytes, term)
    }
}

#[ephyra::shrinker]
fn shrink_deep_compare_oom_case(case: &DeepCompareOomCase) -> Vec<DeepCompareOomCase> {
    let mut out = Vec::new();
    if case.depth > 1 {
        out.push(DeepCompareOomCase {
            depth: 1,
            ..case.clone()
        });
    }
    if case.fail_at > 0 {
        out.push(DeepCompareOomCase {
            fail_at: 0,
            ..case.clone()
        });
    }
    if case.deny_growth {
        out.push(DeepCompareOomCase {
            deny_growth: false,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(deep_compare_oom_support, metrics = deep_compare_oom_metrics)]
pub fn term_compare_oom_cases() -> impl Gen<Value = DeepCompareOomCase> {
    (|g: &mut Source| {
        let (shape, max_depth) = match g.index(3) {
            0 => (DeepTermShape::List, 16u8),
            1 => (DeepTermShape::Tuple, 10u8),
            _ => (DeepTermShape::Map, 6u8),
        };
        DeepCompareOomCase {
            shape,
            depth: g.int(1u8..=max_depth),
            leaf_a: g.int(-10i8..=10),
            leaf_b: g.int(-10i8..=10),
            compare_lt: g.bool_with(0.5),
            fail_at: g.int(0u16..=8),
            deny_growth: g.bool_with(0.5),
        }
    })
    .with_shrink(shrink_deep_compare_oom_case)
}
