//! Generates the deterministic input-only corpus (EVI1) replayed by the
//! embedded target simulator harness in `tools/ephyra/sim`.
//!
//! `tools/ephyra/sim/generate_corpus.py` runs this example and feeds its
//! output to the host-side replay runner to produce the expected outputs.

use atomvm_ephyra::*;
use ephyra::{Gen, Source};

#[derive(Default)]
struct Enc(Vec<u8>);
impl Enc {
    fn u8(&mut self, v: u8) { self.0.push(v); }
    fn u32(&mut self, v: u32) { self.0.extend_from_slice(&v.to_le_bytes()); }
    fn i32(&mut self, v: i32) { self.0.extend_from_slice(&v.to_le_bytes()); }
    fn u64(&mut self, v: u64) { self.0.extend_from_slice(&v.to_le_bytes()); }
    fn i64(&mut self, v: i64) { self.0.extend_from_slice(&v.to_le_bytes()); }
    fn bytes(&mut self, b: &[u8]) { self.u32(b.len() as u32); self.0.extend_from_slice(b); }
    fn u32s(&mut self, v: &[u32]) {
        let mut b = Vec::with_capacity(v.len() * 4);
        for &x in v { b.extend_from_slice(&x.to_le_bytes()); }
        self.bytes(&b);
    }
    fn finish(self) -> Vec<u8> { self.0 }
}

fn gen_inputs<T>(
    idx: u64,
    count: usize,
    generator: impl Gen<Value = T>,
    mut encode: impl FnMut(&T) -> Vec<Vec<u8>>,
) -> Vec<Vec<u8>> {
    let mut out = Vec::new();
    let mut attempt = 0u64;
    while out.len() < count && attempt < 10000 {
        let size = 1 + (attempt as usize % 64);
        let seed = 0xE9A22026_00000000u64 ^ (idx << 32) ^ attempt;
        let case = generator.generate(&mut Source::new(seed, size));
        attempt += 1;
        for input in encode(&case) {
            if input.len() <= 1200 && out.len() < count {
                out.push(input);
            }
        }
    }
    out
}

fn one(mut e: Enc) -> Vec<Vec<u8>> { vec![e.finish()] }

fn enc_binary(a: &[u32], a_sign: i32, b: &[u32], b_sign: i32) -> Enc {
    let mut e = Enc::default();
    e.u32s(a); e.i32(a_sign); e.u32s(b); e.i32(b_sign);
    e
}

fn encode_atoms_short(atoms: &[Vec<u8>]) -> Vec<u8> {
    let mut out = Vec::new();
    for atom in atoms {
        out.push(atom.len() as u8);
        out.extend_from_slice(atom);
    }
    out
}

fn encode_atoms_long(atoms: &[Vec<u8>]) -> Vec<u8> {
    let mut out = Vec::new();
    for atom in atoms {
        let len = atom.len();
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

fn main() {
    let mut suites: Vec<(&'static str, Vec<Vec<u8>>)> = Vec::new();
    let mut idx = 0u64;
    let mut add = |name: &'static str, inputs: Vec<Vec<u8>>| {
        eprintln!("suite {name}: {} cases", inputs.len());
        suites.push((name, inputs));
    };

    // bitstring_copy
    {
        let mut v = gen_inputs(idx, 20, copy_bits_cases(), |c| {
            let mut e = Enc::default();
            e.u8(0); e.u32(c.bits_offset as u32); e.u32(c.bits_count as u32);
            e.bytes(&c.src); e.bytes(&c.dst); one(e)
        });
        idx += 1;
        v.extend(gen_inputs(idx, 20, copy_bits_from_cases(), |c| {
            let mut e = Enc::default();
            e.u8(1); e.u32(c.src_offset as u32); e.u32(c.bits_count as u32);
            e.bytes(&c.src); e.bytes(&c.dst); one(e)
        }));
        idx += 1;
        v.extend(gen_inputs(idx, 20, copy_bits_cases(), |c| {
            let mut e = Enc::default();
            e.u8(2); e.u32(c.bits_offset as u32); e.u32(c.bits_count as u32);
            e.bytes(&c.src); e.bytes(&c.dst); one(e)
        }));
        idx += 1;
        add("bitstring_copy", v);
    }

    // bitstring_fields: 4 operations
    {
        let mk = |op: u8, c: &IntegerFieldCase, data: &[u8]| {
            let mut e = Enc::default();
            e.u8(op); e.u32(c.offset as u32);
            e.i64(if op == 1 || op == 3 { c.value } else { 0 });
            e.u32(c.bit_count as u32); e.i32(c.flags as i32); e.bytes(data);
            one(e)
        };
        let mut v = gen_inputs(idx, 25, integer_field_cases(), |c| mk(0, c, &c.src));
        idx += 1;
        v.extend(gen_inputs(idx, 25, integer_field_cases(), |c| mk(1, c, &c.dst)));
        idx += 1;
        v.extend(gen_inputs(idx, 25, integer_field_cases(), |c| mk(2, c, &c.src)));
        idx += 1;
        v.extend(gen_inputs(idx, 25, integer_field_cases(), |c| mk(3, c, &c.dst)));
        idx += 1;
        add("bitstring_fields", v);
    }

    // bitstring_utf_codepoint
    {
        let v = gen_inputs(idx, 60, codepoint_cases(), |c| {
            (0u8..=2u8).map(|kind| {
                let mut e = Enc::default();
                e.u8(kind); e.u32(c.codepoint); e.i32(c.flags as i32);
                e.finish()
            }).collect()
        });
        idx += 1;
        add("bitstring_utf_codepoint", v);
    }

    // bitstring_utf_decode
    {
        let flags_list = [0u32, 2, 0x10, 0x12];
        let v = gen_inputs(idx, 180, encoded_bytes_cases(), |c| {
            let mut v = Vec::new();
            for &flags in &flags_list {
                for len in 0..=c.bytes.len() {
                    for kind in 0u8..=1u8 {
                        if kind == 0 || kind == 1 {
                            let mut e = Enc::default();
                            e.u8(kind); e.i32(flags as i32); e.bytes(&c.bytes[..len]);
                            v.push(e.finish());
                        }
                    }
                }
            }
            v
        });
        idx += 1;
        add("bitstring_utf_decode", v);
    }

    // bitstring_insert_utf
    {
        let v = gen_inputs(idx, 108, codepoint_cases(), |c| {
            let mut v = Vec::new();
            for &offset in &[0usize, 1, 7, 8, 9, 31] {
                let binary_size = bits_to_bytes(offset + 32);
                let initial: Vec<u8> = (0..binary_size)
                    .map(|i| (i as u8).wrapping_mul(37).wrapping_add(0x5A))
                    .collect();
                for kind in 0u8..=2u8 {
                    let mut e = Enc::default();
                    e.u8(kind); e.u32(offset as u32); e.u32(c.codepoint);
                    e.i32(c.flags as i32); e.bytes(&initial);
                    v.push(e.finish());
                }
            }
            v
        });
        idx += 1;
        add("bitstring_insert_utf", v);
    }

    // bitstring_slice
    {
        let v = gen_inputs(idx, 60, slice_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.bytes); e.u32(c.bit_len as u32); e.u32(c.offset as u32);
            e.u32(c.len_bits as u32); one(e)
        });
        idx += 1;
        add("bitstring_slice", v);
    }

    // bitstring_float_fields
    {
        let mut v = gen_inputs(idx, 30, float_field_extract_cases(), |c| {
            let mut e = Enc::default();
            e.u8(0); e.u32(c.width); e.u32(c.offset as u32); e.i32(c.flags as i32);
            e.u64(0); e.bytes(&c.bytes); one(e)
        });
        idx += 1;
        v.extend(gen_inputs(idx, 40, float_field_insert_cases(), |c| {
            let mut e = Enc::default();
            e.u8(1); e.u32(c.width); e.u32(c.offset as u32); e.i32(c.flags as i32);
            e.u64(c.bits); e.bytes(&c.initial); one(e)
        }));
        idx += 1;
        add("bitstring_float_fields", v);
    }

    // bitstring_bigint_fields
    {
        let mut v = gen_inputs(idx, 30, bigint_field_insert_cases(), |c| {
            let mut e = Enc::default();
            e.u8(0); e.u32(c.offset as u32); e.u32(c.n as u32);
            e.i32(c.flags as i32); e.i32(c.sign);
            e.u32s(&c.digits); e.bytes(&c.initial); one(e)
        });
        idx += 1;
        v.extend(gen_inputs(idx, 30, bigint_field_extract_cases(), |c| {
            let mut e = Enc::default();
            e.u8(1); e.u32(c.offset as u32); e.u32(c.n as u32);
            e.i32(c.flags as i32); e.i32(0);
            e.u32s(&[]); e.bytes(&c.bytes); one(e)
        }));
        idx += 1;
        add("bitstring_bigint_fields", v);
    }

    // bitstring_match_utf
    {
        let flags_list = [0u32, 2, 0x10, 0x12];
        let v = gen_inputs(idx, 216, encoded_bytes_cases(), |c| {
            let total_bits = c.bytes.len() * 8;
            let mut offsets = vec![0usize, 1, 7, 8, 9, 15];
            offsets.retain(|&o| o <= total_bits);
            offsets.push(total_bits);
            offsets.sort_unstable();
            offsets.dedup();
            let mut v = Vec::new();
            for &offset in &offsets {
                let mut e = Enc::default();
                e.u8(0); e.i32(0); e.u32(offset as u32); e.bytes(&c.bytes);
                v.push(e.finish());
                for &flags in &flags_list {
                    for kind in 1u8..=2u8 {
                        let mut e = Enc::default();
                        e.u8(kind); e.i32(flags as i32); e.u32(offset as u32);
                        e.bytes(&c.bytes);
                        v.push(e.finish());
                    }
                }
            }
            v
        });
        idx += 1;
        add("bitstring_match_utf", v);
    }

    // bitstring_flags_opts
    {
        let v = (0..=31u32).map(|flags| {
            let mut e = Enc::default(); e.i32(flags as i32); e.finish()
        }).collect();
        add("bitstring_flags_opts", v);
    }

    // unicode
    {
        let v = gen_inputs(idx, 50, codepoint_cases(), |c| {
            let mut e = Enc::default(); e.u32(c.codepoint); one(e)
        });
        idx += 1; add("unicode_codepoint", v);
        let v = gen_inputs(idx, 50, utf8_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.bytes); one(e)
        });
        idx += 1; add("unicode_utf8", v);
    }

    // atom
    {
        let v = gen_inputs(idx, 40, atom_cstring_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.data); e.u32(c.bufsize as u32); one(e)
        });
        idx += 1; add("atom_string_to_c", v);
        let v = gen_inputs(idx, 40, atom_pair_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.a); e.bytes(&c.b); one(e)
        });
        idx += 1; add("atom_are_equals", v);
        let v = gen_inputs(idx, 40, atom_mfa_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.module); e.bytes(&c.function); e.u32(c.arity); one(e)
        });
        idx += 1; add("atom_write_mfa", v);
    }

    // utils
    {
        let v = gen_inputs(idx, 50, int_write_cases(), |c| {
            let mut e = Enc::default(); e.u8(0); e.i64(c.value); e.u32(c.base); one(e)
        });
        idx += 1; add("utils_int_write", v);
        let v = gen_inputs(idx, 50, int_parse_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.bytes); e.u32(c.base); e.i32(c.options as i32); one(e)
        });
        idx += 1; add("utils_int_parse", v);
        let v = gen_inputs(idx, 50, align_cases(), |c| {
            let mut e = Enc::default(); e.u64(c.n as u64); e.u64(c.align as u64); one(e)
        });
        idx += 1; add("utils_align", v);
        let v = gen_inputs(idx, 50, int_shift_cases(), |c| {
            let mut e = Enc::default(); e.i64(c.value); e.u32(c.shift as u32); one(e)
        });
        idx += 1; add("utils_shift", v);
    }

    // intn binary ops
    {
        let names = ["intn_cmp", "intn_add", "intn_sub", "intn_mul", "intn_bitwise"];
        for name in names {
            let v = gen_inputs(idx, 40, intn_binary_cases(), |c| {
                one(enc_binary(&c.a, c.a_sign, &c.b, c.b_sign))
            });
            idx += 1;
            add(name, v);
        }
        let v = gen_inputs(idx, 50, intn_division_cases(), |c| {
            one(enc_binary(&c.a, c.a_sign, &c.b, c.b_sign))
        });
        idx += 1; add("intn_div", v);
    }

    // intn unary and derived
    {
        let v = gen_inputs(idx, 50, intn_unary_cases(), |c| {
            let mut e = Enc::default();
            e.u32s(&c.digits); e.i32(c.sign); e.u32(c.shift as u32); one(e)
        });
        idx += 1; add("intn_unary", v);
        let v = gen_inputs(idx, 40, intn_unary_cases(), |c| {
            let mut e = Enc::default(); e.u32s(&c.digits); e.i32(c.sign); one(e)
        });
        idx += 1; add("intn_count_double", v);
        let v = gen_inputs(idx, 40, intn_byte_input_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.bytes); e.u32(c.opts); one(e)
        });
        idx += 1; add("intn_from_bytes", v);
        let v = gen_inputs(idx, 40, intn_byte_output_cases(), |c| {
            let mut e = Enc::default();
            e.u32s(&c.digits); e.i32(c.sign); e.u32(c.opts); e.u32(c.out_len as u32); one(e)
        });
        idx += 1; add("intn_to_bytes", v);
        let v = gen_inputs(idx, 40, intn_byte_output_cases(), |c| {
            let mut e = Enc::default(); e.u32s(&c.digits); e.i32(c.sign); one(e)
        });
        idx += 1; add("intn_required_bytes", v);
        let v = gen_inputs(idx, 40, intn_string_cases(), |c| {
            let mut e = Enc::default();
            e.u32s(&c.digits); e.i32(c.sign); e.u32(c.base); one(e)
        });
        idx += 1; add("intn_string", v);
        let v = gen_inputs(idx, 40, intn_double_cases(), |c| {
            let mut e = Enc::default(); e.u64(c.bits); one(e)
        });
        idx += 1; add("intn_from_double", v);
        let v = gen_inputs(idx, 40, intn_value_cases(), |c| {
            let mut e = Enc::default(); e.i64(c.value); one(e)
        });
        idx += 1; add("intn_value", v);
        let values = [0i64, 1, -1, i64::MAX, i64::MIN, 0x1_0000_0000,
            -0x1_0000_0000, 123_456_789, -987_654_321];
        let mut v = Vec::new();
        for &a in &values {
            for &b in &values {
                let mut e = Enc::default(); e.i64(a); e.i64(b); v.push(e.finish());
            }
        }
        idx += 1; add("intn_int64", v);
        let v = [0u32, 1, 2, 3, 4, 5, 7, 8, 9, 31, 32, 33, 255, 256, 257]
            .into_iter().map(|size| {
                let mut e = Enc::default(); e.u32(size); e.finish()
            }).collect();
        idx += 1; add("intn_required_digits", v);
    }
    let _ = idx;

    // external term and term compare
    {
        let v = gen_inputs(idx, 30, external_term_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.desc); one(e)
        });
        idx += 1; add("external_roundtrip", v);
        let v = gen_inputs(idx, 40, raw_external_cases(), |c| {
            let mut e = Enc::default(); e.bytes(&c.bytes); one(e)
        });
        idx += 1; add("external_validate", v);
        let v = gen_inputs(idx, 30, term_compare_cases(), |c| {
            let mut out = Vec::new();
            for exact in [0u8, 1u8] {
                for (a, b) in [(&c.a, &c.b), (&c.b, &c.a)] {
                    let mut e = Enc::default();
                    e.bytes(a); e.bytes(b); e.u8(exact);
                    out.push(e.finish());
                }
            }
            out
        });
        idx += 1; add("term_compare", v);
    }

    // avmpack
    {
        let v = gen_inputs(idx, 25, avmpack_cases(), |c| {
            let pack = encode_avmpack(c);
            let capacity = (c.sections.len() as u32 + 2).min(64);
            let mut prefixes = vec![pack.len(), 0, 4, 11, 12, pack.len() / 2];
            if !pack.is_empty() {
                prefixes.push(pack.len() - 1);
            }
            prefixes.sort_unstable();
            prefixes.dedup();
            let mut out = Vec::new();
            for plen in prefixes {
                let mut e = Enc::default();
                e.bytes(&pack[..plen]);
                e.bytes(&c.name_query);
                e.u32(c.flag_mask);
                e.u32(c.flag_value);
                e.u32(capacity);
                out.push(e.finish());
            }
            out
        });
        idx += 1; add("avmpack", v);
    }

    // iff
    {
        let v = gen_inputs(idx, 30, iff_cases(), |c| {
            let beam = encode_beam(c);
            let mut out = vec![beam];
            if out[0].len() > 12 {
                out.push(out[0][..12].to_vec());
            }
            out.into_iter().map(|bytes| {
                let mut e = Enc::default(); e.bytes(&bytes); e.finish()
            }).collect()
        });
        idx += 1;
        let mut v = v;
        let mut fixed: Vec<Vec<u8>> = vec![
            b"FOR1".to_vec(), b"FOR1anything".to_vec(), b"FOR2".to_vec(),
            b"BEAM".to_vec(), b"FOR".to_vec(), Vec::new(),
        ];
        let mut header = b"FOR1".to_vec();
        header.extend_from_slice(&4u32.to_be_bytes());
        header.extend_from_slice(b"BEAM");
        fixed.push(header);
        let mut truncated_header = Vec::from(*b"FOR1");
        truncated_header.extend_from_slice(&20u32.to_be_bytes());
        truncated_header.extend_from_slice(b"BEAM");
        truncated_header.extend_from_slice(b"AtU8");
        truncated_header.extend_from_slice(&4u32.to_be_bytes());
        truncated_header.extend_from_slice(&[1, 2, 3, 4]);
        truncated_header.extend_from_slice(b"Code");
        fixed.push(truncated_header);
        let mut wrapping = Vec::from(*b"FOR1");
        wrapping.extend_from_slice(&20u32.to_be_bytes());
        wrapping.extend_from_slice(b"BEAM");
        wrapping.extend_from_slice(b"AtU8");
        wrapping.extend_from_slice(&0xFFFF_FFF8u32.to_be_bytes());
        wrapping.extend_from_slice(&[1, 2, 3, 4]);
        fixed.push(wrapping);
        for bytes in fixed {
            let mut e = Enc::default(); e.bytes(&bytes); v.push(e.finish());
        }
        add("iff", v);
    }

    // valueshashtable
    {
        let v = gen_inputs(idx, 30, values_hash_cases(), |c| {
            let mut e = Enc::default();
            e.u32(c.default_value as u32);
            e.u32(c.ops.len() as u32);
            for op in &c.ops {
                match *op {
                    ValuesHashOp::Insert { key, value } => {
                        e.u8(0); e.u32(key as u32); e.u32(value as u32);
                    }
                    ValuesHashOp::Get { key } => { e.u8(1); e.u32(key as u32); }
                    ValuesHashOp::Has { key } => { e.u8(2); e.u32(key as u32); }
                }
            }
            one(e)
        });
        idx += 1; add("valueshashtable", v);
    }

    // tempstack
    {
        let v = gen_inputs(idx, 30, temp_stack_cases(), |c| {
            let mut e = Enc::default();
            e.i64(c.capacity);
            e.u32(c.ops.len() as u32);
            for op in &c.ops {
                match *op {
                    TempStackOp::Push(value) => { e.u8(0); e.u64(value); }
                    TempStackOp::Pop => { e.u8(1); }
                }
            }
            one(e)
        });
        idx += 1; add("tempstack", v);
    }

    // list
    {
        let v = gen_inputs(idx, 30, list_cases(), |c| {
            let mut e = Enc::default();
            e.u32(c.node_count);
            e.u32(c.ops.len() as u32);
            for op in &c.ops {
                match *op {
                    ListOp::Prepend(n) => { e.u8(0); e.u32(n); e.u32(0); }
                    ListOp::Append(n) => { e.u8(1); e.u32(n); e.u32(0); }
                    ListOp::Remove(n) => { e.u8(2); e.u32(n); e.u32(0); }
                    ListOp::InsertAfter { anchor, node } => {
                        e.u8(3); e.u32(anchor); e.u32(node);
                    }
                    ListOp::InsertBefore { anchor, node } => {
                        e.u8(4); e.u32(anchor); e.u32(node);
                    }
                }
            }
            one(e)
        });
        idx += 1; add("list", v);
    }

    // globalcontext atoms
    {
        let v = gen_inputs(idx, 30, global_atom_cases(), |c| {
            let mut e = Enc::default();
            e.u32(c.inserts.len() as u32);
            for ins in &c.inserts {
                e.u8(u8::from(ins.copy));
                e.bytes(&ins.bytes);
            }
            e.u32(c.queries.len() as u32);
            for q in &c.queries {
                e.bytes(q);
            }
            one(e)
        });
        idx += 1; add("globalcontext_atoms", v);
    }

    // atom table
    {
        let v = gen_inputs(idx, 25, atom_table_cases(), |c| {
            let mut e = Enc::default();
            e.u32(c.atoms.len() as u32);
            e.u8(u8::from(c.copy));
            for atom in &c.atoms {
                e.bytes(atom);
            }
            one(e)
        });
        idx += 1; add("atom_table", v);
        let v = gen_inputs(idx, 25, atom_batch_cases(), |c| {
            let encoded = if c.long_format {
                encode_atoms_long(&c.atoms)
            } else {
                encode_atoms_short(&c.atoms)
            };
            let mut e = Enc::default();
            e.bytes(&encoded);
            e.u32(c.atoms.len() as u32);
            e.i32(if c.long_format { 1 } else { 0 });
            one(e)
        });
        idx += 1; add("atom_table_batch", v);
    }

    // module load
    {
        let mut v = gen_inputs(idx, 20, beam_cases(), |c| {
            let beam = encode_module_beam(c);
            let mut e = Enc::default(); e.bytes(&beam); one(e)
        });
        idx += 1;
        v.extend(gen_inputs(idx, 20, module_line_cases(), |c| {
            let beam = encode_module_beam_with_line(&c.chunk);
            let mut e = Enc::default(); e.bytes(&beam); one(e)
        }));
        idx += 1; add("module_load", v);
    }

    // module parser queries
    {
        let v = gen_inputs(idx, 25, module_type_cases(), |c| {
            let beam = encode_module_beam_with_type(c.chunk.as_deref());
            let mut e = Enc::default();
            e.bytes(&beam);
            e.u32(c.queries.len() as u32);
            for &q in &c.queries { e.i32(q); }
            one(e)
        });
        idx += 1; add("module_type", v);

        let v = gen_inputs(idx, 25, module_literal_cases(), |c| {
            // Embedded target replay builds may omit zlib; valid compressed
            // LitT chunks are covered on the host Ephyra build instead.
            if c.kind == LiteralChunkKind::LitTCompressed && c.expected_terms.is_some() {
                return Vec::new();
            }
            let beam = encode_module_beam_with_literal(c);
            let mut e = Enc::default();
            e.bytes(&beam);
            e.u32(c.queries.len() as u32);
            for &q in &c.queries { e.i32(q); }
            one(e)
        });
        idx += 1; add("module_literal", v);

        let v = gen_inputs(idx, 25, module_line_lookup_cases(), |c| {
            let beam = encode_module_beam_with_line_lookup(c);
            let mut e = Enc::default();
            e.bytes(&beam);
            e.u32(c.queries.len() as u32);
            for &q in &c.queries { e.u32(q); }
            one(e)
        });
        idx += 1; add("module_line", v);
    }

    // external-term safe mode and full entrypoints
    {
        let v = gen_inputs(idx, 25, external_safe_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.body);
            e.u8(u8::from(c.safe));
            one(e)
        });
        idx += 1; add("external_safe", v);

        let v = gen_inputs(idx, 25, external_binary_roots_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.data);
            e.u32(c.offset);
            e.bytes(&c.extra_desc);
            one(e)
        });
        idx += 1; add("external_binary_roots", v);

        let v = gen_inputs(idx, 20, external_term_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.desc);
            one(e)
        });
        idx += 1; add("external_to_binary", v);

        let v = gen_inputs(idx, 25, external_const_literal_cases(), |c| {
            let mut e = Enc::default();
            e.bytes(&c.literal);
            one(e)
        });
        idx += 1; add("external_const_literal", v);
    }

    // GC and term_reuse_binary
    {
        let v = gen_inputs(idx, 20, gc_cases(), |c| {
            if !gc_case_target_safe(c) {
                return Vec::new();
            }
            let mut e = Enc::default();
            e.bytes(&encode_gc_case(c));
            one(e)
        });
        idx += 1; add("gc", v);

        let v = gen_inputs(idx, 25, term_reuse_cases(), |c| {
            if !term_reuse_case_target_safe(c) {
                return Vec::new();
            }
            let mut e = Enc::default();
            e.bytes(&encode_term_reuse_case(c));
            one(e)
        });
        idx += 1; add("term_reuse", v);

        let v = gen_inputs(idx, 20, map_cases(), |c| {
            if !map_case_target_safe(c) {
                return Vec::new();
            }
            let mut e = Enc::default();
            e.bytes(&encode_map_case(c));
            one(e)
        });
        idx += 1; add("map", v);

        let v = gen_inputs(idx, 20, mailbox_cases(), |c| {
            if !mailbox_case_target_safe(c) {
                return Vec::new();
            }
            let mut e = Enc::default();
            e.bytes(&encode_mailbox_ops(c));
            one(e)
        });
        idx += 1; add("mailbox", v);

        let v = gen_inputs(idx, 20, scheduler_timeout_cases(), |c| {
            if !scheduler_timeout_case_target_safe(c) {
                return Vec::new();
            }
            let mut e = Enc::default();
            e.bytes(&encode_scheduler_timeout_ops(c));
            one(e)
        });
        idx += 1; add("scheduler_timeout", v);
    }

    // bif registry
    {
        let v = gen_inputs(idx, 20, bif_lookup_cases(), |c| {
            c.names.iter().map(|name| {
                let mut e = Enc::default(); e.bytes(name); e.finish()
            }).collect()
        });
        idx += 1;
        let mut v = v;
        for name in [
            b"erlang:self/0".as_slice(), b"erlang:node/0".as_slice(),
            b"erlang:self/1".as_slice(), b"erlang:bogus_function/2".as_slice(),
            b"lists:reverse/1".as_slice(), b"".as_slice(),
            b"erlang:length/1 ".as_slice(),
        ] {
            let mut e = Enc::default(); e.bytes(name); v.push(e.finish());
        }
        add("bif_registry", v);
    }

    let mut blob = Vec::new();
    blob.extend_from_slice(b"EVI1");
    blob.extend_from_slice(&(suites.len() as u32).to_le_bytes());
    for (name, cases) in &suites {
        blob.extend_from_slice(&(name.len() as u16).to_le_bytes());
        blob.extend_from_slice(name.as_bytes());
        blob.extend_from_slice(&(cases.len() as u32).to_le_bytes());
        for input in cases {
            blob.extend_from_slice(&(input.len() as u32).to_le_bytes());
            blob.extend_from_slice(input);
        }
    }
    let path = std::env::var("EPHYRA_TARGET_INPUTS_OUT")
        .unwrap_or_else(|_| "/tmp/ephyra_target_inputs.evi".to_string());
    std::fs::write(&path, &blob).unwrap();
    eprintln!("wrote {} bytes to {}", blob.len(), path);
}
