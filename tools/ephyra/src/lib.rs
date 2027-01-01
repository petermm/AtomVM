//! Rust bridge and Ephyra generators for testing AtomVM's C code.
//!
//! The C entry points in `ffi` are implemented by `csrc/avm_shim.c`, which is
//! compiled with ASan/UBSan (and optional clang coverage) together with
//! AtomVM's host libraries by `build.rs`.
//!
//! Keep all generators in this crate, marked with `#[ephyra::generator]`, so
//! `ephyra check` can verify their support, shrinkers and mutators.

use big::{Big, normalize};
use ephyra::{Gen, GenExt, Source};

pub mod bif_fuzz;
pub mod big;
pub mod bytecode;
pub mod jit;
pub mod jit_stream;
pub mod posix;
pub mod socket;
pub mod socket_driver;

pub mod ffi {
    unsafe extern "C" {
        pub fn avm_shim_bitstring_copy_bits(
            dst: *mut u8,
            bits_offset: usize,
            src: *const u8,
            bits_count: usize,
        );
        pub fn avm_shim_bitstring_copy_bits_from(
            dst: *mut u8,
            src: *const u8,
            src_offset: usize,
            bits_count: usize,
        );
        pub fn avm_shim_bitstring_copy_bits_incomplete_bytes(
            dst: *mut u8,
            bits_offset: usize,
            src: *const u8,
            bits_count: usize,
        );
        pub fn avm_shim_bitstring_extract_any_integer(
            src: *const u8,
            offset: usize,
            n: usize,
            bs_flags: i32,
            out: *mut u64,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_any_integer(
            dst: *mut u8,
            offset: usize,
            value: i64,
            n: usize,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_extract_integer(
            src: *const u8,
            src_size: usize,
            offset: usize,
            n: usize,
            bs_flags: i32,
            out: *mut u64,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_integer(
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            value: i64,
            n: usize,
            bs_flags: i32,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_utf8(
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            c: u32,
            out_size: *mut usize,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_utf16(
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            c: u32,
            bs_flags: i32,
            out_size: *mut usize,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_utf32(
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            c: u32,
            bs_flags: i32,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_match_utf8(
            src: *const u8,
            src_size: usize,
            offset: usize,
            c: *mut u32,
            out_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_match_utf16(
            src: *const u8,
            src_size: usize,
            offset: usize,
            c: *mut i32,
            out_size: *mut usize,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_match_utf32(
            src: *const u8,
            src_size: usize,
            offset: usize,
            c: *mut i32,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_extract_float(
            width: i32,
            src: *const u8,
            src_size: usize,
            offset: usize,
            n: i32,
            bs_flags: i32,
            out: *mut f64,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_float(
            width: i32,
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            value: f64,
            bs_flags: i32,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_insert_float_term(
            size_bits: i32,
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            val_kind: u8,
            raw_val: u64,
            digits: *const u32,
            digits_len: usize,
            sign: i32,
            flags: i32,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_slice_shared_check(
            src: *const u8,
            src_len: usize,
            src_bit_len: usize,
            offset: usize,
            len_bits: usize,
            force_refc: bool,
            shared_out: *mut bool,
            out: *mut u8,
            out_cap: usize,
            out_size: *mut usize,
            out_bit_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_get_tail(
            src: *const u8,
            src_len: usize,
            src_bit_len: usize,
            offset: usize,
            out: *mut u8,
            out_cap: usize,
            out_size: *mut usize,
            out_bit_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_flags_to_intn_opts(bs_flags: i32) -> i32;
        pub fn avm_shim_bitstring_insert_bigint(
            initial: *const u8,
            binary_size: usize,
            offset: usize,
            digits: *const u32,
            big_len: usize,
            big_sign: i32,
            n: usize,
            bs_flags: i32,
            out: *mut u8,
        ) -> bool;
        pub fn avm_shim_bitstring_extract_bigint_bytes(
            src: *const u8,
            src_size: usize,
            offset: usize,
            n: usize,
            bs_flags: i32,
            out: *mut u8,
            out_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_utf8_encode(c: u32, buf: *mut u8, out_size: *mut usize) -> bool;
        pub fn avm_shim_bitstring_utf16_encode(
            c: u32,
            buf: *mut u8,
            bs_flags: i32,
            out_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_bitstring_utf16_decode(
            buf: *const u8,
            len: usize,
            c: *mut i32,
            out_size: *mut usize,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_utf32_encode(c: u32, buf: *mut u8, bs_flags: i32) -> bool;
        pub fn avm_shim_bitstring_utf32_decode(
            buf: *const u8,
            len: usize,
            c: *mut i32,
            bs_flags: i32,
        ) -> bool;
        pub fn avm_shim_bitstring_utf8_size(c: u32, out_size: *mut usize) -> bool;
        pub fn avm_shim_bitstring_utf16_size(c: u32, out_size: *mut usize) -> bool;
        pub fn avm_shim_bitstring_slice(
            src: *const u8,
            src_size: usize,
            src_bit_len: usize,
            offset: usize,
            len_bits: usize,
            out: *mut u8,
            out_cap: usize,
            out_size: *mut usize,
            out_bit_size: *mut usize,
        ) -> bool;
        pub fn avm_shim_unicode_utf8_decode(
            buf: *const u8,
            len: usize,
            c: *mut u32,
            out_size: *mut usize,
        ) -> i32;
        pub fn avm_shim_unicode_is_valid_utf8_buf(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_unicode_buf_utf8_len(buf: *const u8, len: usize) -> usize;
        pub fn avm_shim_unicode_buf_is_ascii(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_unicode_latin1_buf_size_as_utf8(buf: *const u8, len: usize) -> usize;
        pub fn avm_shim_unicode_is_valid_codepoint(codepoint: u32) -> bool;
        pub fn avm_shim_external_roundtrip(
            desc: *const u8,
            desc_len: usize,
            serialized_out: *mut u8,
            serialized_cap: usize,
            serialized_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_validate_raw(
            buf: *const u8,
            len: usize,
            required_heap: *mut usize,
            required_stack: *mut usize,
            bytes_read: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_safe_run(
            body: *const u8,
            body_len: usize,
            safe: bool,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_edges_run(nested_body: *const u8, nested_len: usize) -> bool;
        pub fn avm_shim_external_binary_roots_run(
            data: *const u8,
            data_len: usize,
            offset: u32,
            extra_desc: *const u8,
            extra_desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_to_binary_run(
            desc: *const u8,
            desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_const_literal_run(
            literal: *const u8,
            len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_external_term_oom_sweep_run(
            mode: u8,
            input: *const u8,
            input_len: usize,
            extra1_desc: *const u8,
            extra1_len: usize,
            extra2_desc: *const u8,
            extra2_len: usize,
            binary_ix: u8,
            offset: u32,
            fail_at: i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
            fail_hit_out: *mut bool,
            block_delta_out: *mut i64,
        ) -> bool;
        pub fn avm_shim_global_new() -> *mut core::ffi::c_void;
        pub fn avm_shim_global_destroy(glb: *mut core::ffi::c_void);
        pub fn avm_shim_global_new_with_fail(
            fail_at: i32,
            succeeded_out: *mut bool,
            malloc_triggered_out: *mut bool,
            total_allocs_out: *mut i32,
            realloc_indices_out: *mut i32,
            realloc_cap: usize,
            realloc_count_out: *mut usize,
            leaked_out: *mut bool,
            atoms_ok_out: *mut bool,
            fd0_ok_out: *mut bool,
        ) -> bool;
        pub fn avm_shim_global_insert_atom(
            glb: *mut core::ffi::c_void,
            data: *const u8,
            len: usize,
            copy: bool,
            index_out: *mut u32,
        ) -> bool;
        pub fn avm_shim_global_existing_atom(
            glb: *mut core::ffi::c_void,
            data: *const u8,
            len: usize,
            index_out: *mut u32,
        ) -> bool;
        pub fn avm_shim_global_is_atom_equal(
            glb: *mut core::ffi::c_void,
            index: u32,
            data: *const u8,
            len: usize,
        ) -> i32;
        pub fn avm_shim_term_compare_desc(
            glb: *mut core::ffi::c_void,
            a: *const u8,
            a_len: usize,
            b: *const u8,
            b_len: usize,
            exact: bool,
            result: *mut i32,
        ) -> bool;
        pub fn avm_shim_term_compare_fail(
            glb: *mut core::ffi::c_void,
            a: *const u8,
            a_len: usize,
            b: *const u8,
            b_len: usize,
            exact: bool,
            fail_at: i32,
            result: *mut i32,
            leaked_out: *mut bool,
            malloc_calls_out: *mut i32,
        ) -> bool;
        pub fn avm_shim_term_compare_resource_refs(
            glb: *mut core::ffi::c_void,
            words_a: *mut u32,
            words_b: *mut u32,
            results: *mut i32,
        ) -> bool;
        pub fn avm_shim_term_format(
            desc: *const u8,
            desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_term_format_resource(
            words_out: *mut u32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_global_atom_index(
            name: *const core::ffi::c_char,
            name_len: usize,
            insert: bool,
            idx_out: *mut u32,
        ) -> bool;
        pub fn avm_shim_term_format_fail(
            desc: *const u8,
            desc_len: usize,
            fail_at: i32,
            ret_out: *mut i32,
            calls_out: *mut i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_term_format_fail_sweep(
            desc: *const u8,
            desc_len: usize,
            total_calls_out: *mut i32,
            failed_at_out: *mut i32,
            failed_ret_out: *mut i32,
            failed_calls_out: *mut i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_avmpack_is_valid(buf: *const u8, size: u32) -> bool;
        pub fn avm_shim_avmpack_is_complete(buf: *const u8, size: usize) -> bool;
        pub fn avm_shim_avmpack_compute_size(
            buf: *const u8,
            max_size: u32,
            real_size: *mut u32,
        ) -> bool;
        pub fn avm_shim_avmpack_find_by_flag(
            buf: *const u8,
            size: u32,
            flags_mask: u32,
            flags_value: u32,
            offset_out: *mut u32,
            size_out: *mut u32,
            name_out: *mut u8,
            name_cap: usize,
            name_len_out: *mut u32,
        ) -> i32;
        pub fn avm_shim_avmpack_find_by_name(
            buf: *const u8,
            size: u32,
            name: *const u8,
            name_len: usize,
            offset_out: *mut u32,
            size_out: *mut u32,
        ) -> i32;
        pub fn avm_shim_avmpack_fold(
            buf: *const u8,
            size: u32,
            capacity: u32,
            count_out: *mut u32,
            section_offsets: *mut u32,
            section_sizes: *mut u32,
            flags_values: *mut u32,
            data_offsets: *mut u32,
            data_sizes: *mut u32,
            name_lens: *mut u32,
            names: *mut u8,
            names_cap: usize,
        ) -> bool;
        pub fn avm_shim_intn_cmpu(a: *const u32, a_len: usize, b: *const u32, b_len: usize) -> i32;
        pub fn avm_shim_intn_cmp(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
        ) -> i32;
        pub fn avm_shim_intn_addu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_add(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_subu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_sub(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_mulu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            out: *mut u32,
        );
        pub fn avm_shim_intn_mul(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        );
        pub fn avm_shim_intn_divu(
            a: *const u32,
            a_len: usize,
            b: *const u32,
            b_len: usize,
            q_out: *mut u32,
            r_out: *mut u32,
            r_out_len: *mut usize,
        ) -> usize;
        pub fn avm_shim_intn_div(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            q_out: *mut u32,
            q_sign: *mut i32,
            r_out: *mut u32,
            r_out_len: *mut usize,
        ) -> usize;
        pub fn avm_shim_intn_bor(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_band(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bxor(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            b: *const u32,
            b_len: usize,
            b_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bnot(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> usize;
        pub fn avm_shim_intn_bsl(a: *const u32, a_len: usize, n: usize, out: *mut u32) -> usize;
        pub fn avm_shim_intn_bsr(
            a: *const u32,
            a_len: usize,
            a_sign: i32,
            n: usize,
            out: *mut u32,
        ) -> usize;
        pub fn avm_shim_intn_count_digits(num: *const u32, num_len: usize) -> usize;
        pub fn avm_shim_intn_to_double(num: *const u32, num_len: usize, sign: i32) -> f64;
        pub fn avm_shim_intn_from_double(dnum: f64, out: *mut u32, out_sign: *mut i32) -> i32;
        pub fn avm_shim_intn_from_uint64(value: u64, out: *mut u32);
        pub fn avm_shim_intn_from_int64(value: i64, out: *mut u32, out_sign: *mut i32);
        pub fn avm_shim_intn_to_uint64(num: *const u32) -> u64;
        pub fn avm_shim_intn_to_int64(num: *const u32, len: usize, sign: i32) -> i64;
        pub fn avm_shim_intn_fits_int64(num: *const u32, len: usize, sign: i32) -> bool;
        pub fn avm_shim_intn_is_uint64(num: *const u32, len: usize) -> bool;
        pub fn avm_shim_intn_required_digits_for_unsigned_integer(size_in_bytes: usize) -> usize;
        pub fn avm_shim_intn_negate_sign(sign: i32) -> i32;
        pub fn avm_shim_intn_copy(num: *const u32, num_len: usize, out: *mut u32, extend_to: usize);
        pub fn avm_shim_intn_add_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32) -> usize;
        pub fn avm_shim_intn_sub_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32) -> usize;
        pub fn avm_shim_intn_mul_int64(a: i64, b: i64, out: *mut u32, out_sign: *mut i32);
        pub fn avm_shim_intn_from_integer_bytes(
            input: *const u8,
            in_size: usize,
            opts: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> i32;
        pub fn avm_shim_intn_to_integer_bytes(
            input: *const u32,
            in_len: usize,
            in_sign: i32,
            opts: i32,
            out: *mut u8,
            out_len: usize,
        ) -> i32;
        pub fn avm_shim_intn_required_unsigned_integer_bytes(
            input: *const u32,
            in_len: usize,
        ) -> usize;
        pub fn avm_shim_intn_parse(
            buf: *const u8,
            buf_len: usize,
            base: i32,
            out: *mut u32,
            out_sign: *mut i32,
        ) -> i32;
        pub fn avm_shim_intn_to_string(
            num: *const u32,
            len: usize,
            sign: i32,
            base: i32,
            buf: *mut u8,
            buf_len: usize,
        ) -> i32;
        pub fn avm_shim_double_write_to_ascii_buf(
            value: f64,
            format: i32,
            precision: i32,
            out: *mut u8,
            out_len: usize,
        ) -> i32;
        pub fn avm_shim_reference_format_double(
            value: f64,
            scientific: i32,
            precision: i32,
            out: *mut u8,
            out_len: usize,
        ) -> i32;
        pub fn avm_shim_unlocalized_validate_bare_float_format(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_unlocalized_strtod(buf: *const u8, len: usize, out: *mut f64) -> i32;
        pub fn avm_shim_int64_write_to_ascii_buf(
            value: i64,
            base: u32,
            out: *mut u8,
            out_len: usize,
        ) -> usize;
        pub fn avm_shim_intptr_write_to_ascii_buf(
            value: i64,
            base: u32,
            out: *mut u8,
            out_len: usize,
        ) -> usize;
        pub fn avm_shim_int64_parse_ascii_buf(
            buf: *const u8,
            buf_len: usize,
            base: u32,
            options: i32,
            out: *mut i64,
        ) -> i32;
        pub fn avm_shim_atom_string_to_c(data: *const u8, len: usize, buf: *mut u8, bufsize: usize);
        pub fn avm_shim_atom_are_equals(
            a: *const u8,
            a_len: usize,
            b: *const u8,
            b_len: usize,
        ) -> i32;
        pub fn avm_shim_atom_write_mfa(
            buf: *mut u8,
            buf_size: usize,
            module: *const u8,
            module_len: usize,
            function: *const u8,
            function_len: usize,
            arity: u32,
        );
        pub fn avm_shim_atom_table_new() -> *mut core::ffi::c_void;
        pub fn avm_shim_atom_table_destroy(table: *mut core::ffi::c_void);
        pub fn avm_shim_valueshashtable_new() -> *mut core::ffi::c_void;
        pub fn avm_shim_valueshashtable_destroy(table: *mut core::ffi::c_void);
        pub fn avm_shim_valueshashtable_insert(
            table: *mut core::ffi::c_void,
            key: usize,
            value: usize,
        ) -> i32;
        pub fn avm_shim_valueshashtable_get_value(
            table: *mut core::ffi::c_void,
            key: usize,
            default_value: usize,
        ) -> usize;
        pub fn avm_shim_valueshashtable_has_key(table: *mut core::ffi::c_void, key: usize) -> i32;
        pub fn avm_shim_iff_is_valid_beam(buf: *const u8, len: usize) -> bool;
        pub fn avm_shim_scan_iff(buf: *const u8, size: usize, offsets: *mut usize, sizes: *mut usize) -> bool;
        pub fn avm_shim_scan_beam_module(
            buf: *const u8,
            size: usize,
            offsets: *mut usize,
            sizes: *mut usize,
        ) -> bool;
        pub fn avm_shim_temp_stack_new(capacity: i64) -> *mut core::ffi::c_void;
        pub fn avm_shim_temp_stack_destroy(handle: *mut core::ffi::c_void);
        pub fn avm_shim_temp_stack_push(handle: *mut core::ffi::c_void, value: u64) -> bool;
        pub fn avm_shim_temp_stack_pop(handle: *mut core::ffi::c_void) -> u64;
        pub fn avm_shim_temp_stack_is_empty(handle: *mut core::ffi::c_void) -> bool;
        pub fn avm_shim_refc_new(size: usize, resource: bool) -> *mut core::ffi::c_void;
        pub fn avm_shim_refc_destroy(handle: *mut core::ffi::c_void);
        pub fn avm_shim_refc_is_freed(handle: *mut core::ffi::c_void) -> bool;
        pub fn avm_shim_refc_get_refcount(handle: *mut core::ffi::c_void) -> u64;
        pub fn avm_shim_refc_raw_word(handle: *mut core::ffi::c_void) -> u64;
        pub fn avm_shim_refc_add_refcount(handle: *mut core::ffi::c_void, delta: u64);
        pub fn avm_shim_refc_sub_refcount(handle: *mut core::ffi::c_void, delta: u64) -> u64;
        pub fn avm_shim_refc_or_refcount(handle: *mut core::ffi::c_void, mask: u64);
        pub fn avm_shim_refc_cas_refcount(
            handle: *mut core::ffi::c_void,
            expected: *mut u64,
            desired: u64,
        ) -> bool;
        pub fn avm_shim_refc_increment(handle: *mut core::ffi::c_void);
        pub fn avm_shim_refc_decrement(handle: *mut core::ffi::c_void) -> bool;
        pub fn avm_shim_refc_data_roundtrip(handle: *mut core::ffi::c_void) -> bool;
        pub fn avm_shim_refc_info_run(total_size_out: *mut usize) -> bool;
        pub fn avm_shim_list_new(node_count: u32) -> *mut core::ffi::c_void;
        pub fn avm_shim_list_destroy(handle: *mut core::ffi::c_void);
        pub fn avm_shim_list_prepend(handle: *mut core::ffi::c_void, index: u32) -> bool;
        pub fn avm_shim_list_append(handle: *mut core::ffi::c_void, index: u32) -> bool;
        pub fn avm_shim_list_remove(handle: *mut core::ffi::c_void, index: u32) -> bool;
        pub fn avm_shim_list_insert_after(
            handle: *mut core::ffi::c_void,
            anchor: u32,
            index: u32,
        ) -> bool;
        pub fn avm_shim_list_insert_before(
            handle: *mut core::ffi::c_void,
            anchor: u32,
            index: u32,
        ) -> bool;
        pub fn avm_shim_list_snapshot(
            handle: *mut core::ffi::c_void,
            forward: *mut u64,
            forward_cap: u32,
            forward_len: *mut u32,
            backward: *mut u64,
            backward_cap: u32,
            backward_len: *mut u32,
            is_empty: *mut bool,
            first: *mut u64,
            last: *mut u64,
        ) -> bool;
        pub fn avm_shim_dictionary_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_interop_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_interop_oom_sweep_run(
            mode: u8,
            desc: *const u8,
            desc_len: usize,
            in_enc: u8,
            out_enc: u8,
            fail_at: i32,
            code_out: *mut u8,
            fail_hit_out: *mut bool,
            block_delta_out: *mut i64,
        ) -> bool;
        pub fn avm_shim_memory_copy_run(
            desc: *const u8,
            desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_memory_gc_run(
            input: *const u8,
            input_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_memory_gc_stack_and_dag_run(
            input: *const u8,
            input_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_memory_gc_oom_sweep_run() -> bool;
        pub fn avm_shim_memory_copy_to_storage_run(
            desc: *const u8,
            desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_memory_fragments_and_overflow_run() -> bool;
        pub fn avm_shim_refc_resource_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_resources_extra_fuzz_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_resource_oom_run() -> bool;
        pub fn avm_shim_ets_two_proc_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_sizeof_message() -> usize;
        pub fn avm_shim_mailbox_ext_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_mailbox_oom_sweep_run() -> bool;
        pub fn avm_shim_term_reuse_binary_run(
            input: *const u8,
            input_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_map_run(
            input: *const u8,
            input_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_term_inline_helpers_run() -> u32;
        pub fn avm_shim_header_inline_extra_run() -> u32;
        pub fn avm_shim_interop_direct_run() -> bool;
        pub fn avm_shim_context_dump_run(
            beam: *const u8,
            beam_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_context_extra_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_context_oom_cleanup(
            fail_at: i32,
            created_out: *mut bool,
            leaked_out: *mut bool,
            process_id_out: *mut i32,
            last_pid_out: *mut i32,
            table_count_out: *mut usize,
        ) -> bool;
        pub fn avm_shim_context_edges_run() -> bool;
        pub fn avm_shim_display_string_closed_stdout_run(
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_mailbox_oom_run(
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_mailbox_concurrent_enqueue_run() -> bool;
        pub fn avm_shim_scheduler_wakeup_run() -> bool;
        pub fn avm_shim_scheduler_smp_run() -> bool;
        pub fn avm_shim_process_lock_run() -> bool;
        pub fn avm_shim_match_state_size_run() -> bool;
        pub fn avm_shim_memory_env_ensure_free_run() -> bool;
        pub fn avm_shim_term_extra_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_ets_multimap_extra_run() -> bool;
        pub fn avm_shim_resources_extra_run() -> bool;
        pub fn avm_shim_stacktrace_extra_run(
            beam: *const u8,
            beam_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_jit_extra_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_jit_callable_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_jit_oom_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_jit_dwarf_fuzz_run(
            chunk: *const u8,
            chunk_len: usize,
            block_delta_out: *mut i64,
        ) -> bool;
        pub fn avm_shim_globalcontext_extra_run(
            startup_beam: *const u8,
            startup_len: usize,
            init_beam: *const u8,
            init_len: usize,
        ) -> bool;
        pub fn avm_shim_scheduler_extra_run() -> bool;
        pub fn avm_shim_term_query_catch_label_check() -> bool;
        pub fn avm_shim_term_query_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_ets_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_mailbox_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_port_helpers_run() -> bool;
        pub fn avm_shim_port_console_capture_run(
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_port_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_socket_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_load(
            glb: *mut core::ffi::c_void,
            beam: *const u8,
            len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_load_detailed(
            glb: *mut core::ffi::c_void,
            beam: *const u8,
            len: usize,
            fail_at: i32,
            line_queries: *const u32,
            line_query_count: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_extra_run(beam: *const u8, beam_len: usize) -> bool;
        pub fn avm_shim_code_load_binary(
            beam: *const u8,
            beam_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_run(
            beam: *const u8,
            beam_len: usize,
            other_beam: *const u8,
            other_beam_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_introspect_run(
            beam: *const u8,
            beam_len: usize,
            target_beam: *const u8,
            target_beam_len: usize,
            str_offsets: *const u32,
            str_offsets_count: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_emscripten_set_fetch(status: u16, data: *const u8, len: usize);
        pub fn avm_shim_emscripten_open_fetch_count() -> i32;
        pub fn avm_shim_emscripten_open_avm(
            path: *const core::ffi::c_char,
            is_local: bool,
            fail_at: i32,
            result_out: *mut i32,
            size_out: *mut u32,
            fail_hit_out: *mut bool,
            block_delta_out: *mut i64,
        ) -> bool;
        pub fn avm_shim_emscripten_load_module(
            glb: *mut core::ffi::c_void,
            path: *const core::ffi::c_char,
            name_out: *mut u8,
            name_cap: usize,
            name_len_out: *mut usize,
            exports_count_out: *mut usize,
        ) -> bool;
        pub fn avm_shim_emscripten_main(path: *const core::ffi::c_char) -> i32;
        pub fn avm_shim_generic_unix_main(path: *const core::ffi::c_char) -> i32;
        pub fn avm_shim_generic_unix_main_with_fail(
            path: *const core::ffi::c_char,
            fail_at: i32,
        ) -> i32;
        pub fn avm_shim_generic_unix_main_argv(
            argc: i32,
            argv: *mut *mut core::ffi::c_char,
            fail_at: i32,
        ) -> i32;
        pub fn avm_shim_module_type_run(
            beam: *const u8,
            beam_len: usize,
            indices: *const i32,
            indices_count: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_literal_run(
            beam: *const u8,
            beam_len: usize,
            indices: *const i32,
            indices_count: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_module_line_run(
            beam: *const u8,
            beam_len: usize,
            offsets: *const u32,
            offsets_count: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_resource_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_hash_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_stream_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_mac_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_mac_run_with_fail(
            ops: *const u8,
            ops_len: usize,
            fail_at: i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
            leaked_out: *mut bool,
        ) -> bool;
        pub fn avm_shim_crypto_one_time_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_cipher_stream_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_sign_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_zlib_compress_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_bif_registry_has(mfa: *const u8, len: usize) -> bool;
        pub fn avm_shim_bif_registry_info(
            mfa: *const u8,
            len: usize,
            out_type: *mut std::ffi::c_int,
            out_fn_ptr: *mut usize,
        ) -> bool;
        pub fn avm_shim_bif_run(
            ops: *const u8,
            ops_len: usize,
            ref_ticks: u64,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_posix_errno_term(
            err: i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_posix_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_links_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_scheduler_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_scheduler_timeout_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_pbkdf2_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_mac_stream_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_aead_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_hash_equals_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_crypto_strong_rand_bytes_run(
            ops: *const u8,
            ops_len: usize,
            fail_at: i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
            leaked_out: *mut bool,
        ) -> bool;
        pub fn avm_shim_crypto_mlkem768_run(
            ops: *const u8,
            ops_len: usize,
            fail_at: i32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
            leaked_out: *mut bool,
        ) -> bool;
        pub fn avm_shim_crypto_oom_sweep_run(
            kind: u8,
            fail_at: i32,
            saw_oom_out: *mut bool,
            saw_ok_out: *mut bool,
            leaked_out: *mut bool,
        ) -> bool;
        pub fn avm_shim_timer_list_new(
            expiries: *const u64,
            item_count: u32,
        ) -> *mut core::ffi::c_void;
        pub fn avm_shim_timer_list_destroy(handle: *mut core::ffi::c_void);
        pub fn avm_shim_set_malloc_fail_at(fail_at: i32);
        pub fn avm_shim_clear_malloc_fail();
        pub fn avm_shim_timer_insert(handle: *mut core::ffi::c_void, item: u32);
        pub fn avm_shim_timer_remove(handle: *mut core::ffi::c_void, item: u32);
        pub fn avm_shim_timer_next(handle: *mut core::ffi::c_void, now: u64);
        pub fn avm_shim_timer_take_fired(
            handle: *mut core::ffi::c_void,
            out: *mut u64,
            cap: u32,
        ) -> u32;
        pub fn avm_shim_timer_count(handle: *mut core::ffi::c_void) -> i32;
        pub fn avm_shim_timer_is_empty(handle: *mut core::ffi::c_void) -> bool;
        pub fn avm_shim_timer_next_timer(handle: *mut core::ffi::c_void) -> u64;
        pub fn avm_shim_timer_set_reenter(
            handle: *mut core::ffi::c_void,
            on_id: i64,
            insert_id: u32,
        );
        pub fn avm_shim_timer_set_reenter_remove(
            handle: *mut core::ffi::c_void,
            on_id: i64,
            remove_id: u32,
        );
        pub fn avm_shim_scheduler_ext_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_scheduler_stop_all_run() -> bool;
        pub fn avm_shim_scheduler_timeout_ext_run(
            ops: *const u8,
            ops_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_spawn_inspect_run(
            ops: *const u8,
            ops_len: usize,
            ref_ticks: u64,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_port_parse_gen_message(
            desc: *const u8,
            desc_len: usize,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_port_oom_sweep_run() -> bool;
        pub fn avm_shim_module_run_with_strategy(
            beam: *const u8,
            beam_len: usize,
            other_beam: *const u8,
            other_beam_len: usize,
            strategy: u8,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_atom_table_count(table: *mut core::ffi::c_void) -> usize;
        pub fn avm_shim_atom_table_ensure_atom(
            table: *mut core::ffi::c_void,
            data: *const u8,
            len: usize,
            opts: i32,
            result: *mut u32,
        ) -> i32;
        pub fn avm_shim_atom_table_ensure_atoms(
            table: *mut core::ffi::c_void,
            atoms: *const u8,
            count: usize,
            translate: *mut u32,
            opts: i32,
        ) -> i32;
        pub fn avm_shim_atom_table_get_atom_string(
            table: *mut core::ffi::c_void,
            index: u32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_atom_table_get_ptr_and_len(
            table: *mut core::ffi::c_void,
            index: u32,
            out: *mut u8,
            out_cap: usize,
            out_len: *mut usize,
        ) -> bool;
        pub fn avm_shim_atom_table_cmp(table: *mut core::ffi::c_void, a: u32, b: u32) -> i32;
        pub fn avm_shim_atom_table_is_equal(
            table: *mut core::ffi::c_void,
            index: u32,
            atom_string: *const u8,
        ) -> bool;
        pub fn avm_shim_size_align_up_pow2(n: usize, align: usize) -> usize;
        pub fn avm_shim_size_align_up(n: usize, align: usize) -> usize;
        pub fn avm_shim_size_align_down(n: usize, align: usize) -> usize;
        pub fn avm_shim_uint32_does_overflow_int32(u32: u32, is_negative: bool) -> bool;
        pub fn avm_shim_uint64_does_overflow_int64(u64: u64, is_negative: bool) -> bool;
        pub fn avm_shim_int32_safe_unsigned_abs(i32: i32) -> u32;
        pub fn avm_shim_int64_safe_unsigned_abs(i64: i64) -> u64;
        pub fn avm_shim_int64_is_int32(value: i64) -> bool;
        pub fn avm_shim_int32_bsr(n: i32, rshift: usize) -> i32;
        pub fn avm_shim_int64_bsr(n: i64, rshift: usize) -> i64;
        pub fn avm_shim_int32_bsr_safe(n: i32, rshift: usize) -> i32;
        pub fn avm_shim_int64_bsr_safe(n: i64, rshift: usize) -> i64;
        pub fn avm_shim_int32_bsl_overflow(n: i32, lshift: usize, out: *mut i32) -> bool;
        pub fn avm_shim_int64_bsl_overflow(n: i64, lshift: usize, out: *mut i64) -> bool;
        pub fn avm_shim_int32_neg_unsigned(u32: u32) -> i32;
        pub fn avm_shim_int64_neg_unsigned(u64: u64) -> i64;
        pub fn avm_shim_int32_cond_neg_unsigned(u32: u32, negative: bool) -> i32;
        pub fn avm_shim_int64_cond_neg_unsigned(u64: u64, negative: bool) -> i64;
        pub fn avm_shim_read_16_unaligned(p: *const u8) -> u16;
        pub fn avm_shim_read_32_unaligned(p: *const u8) -> u32;
        pub fn avm_shim_read_64_unaligned(p: *const u8) -> u64;
        pub fn avm_shim_write_16_unaligned(p: *mut u8, v: u16);
        pub fn avm_shim_write_32_unaligned(p: *mut u8, v: u32);
        pub fn avm_shim_write_64_unaligned(p: *mut u8, v: u64);
        pub fn avm_shim_read_32_aligned(p: *const u32) -> u32;
        pub fn avm_shim_endian_swap_16(v: u16) -> u16;
        pub fn avm_shim_endian_swap_32(v: u32) -> u32;
        pub fn avm_shim_list_remove_if_mask(
            handle: *mut core::ffi::c_void,
            remove_mask: u64,
            visited_out: *mut u64,
            visited_cap: u32,
            visited_len: *mut u32,
        ) -> bool;
        pub fn avm_shim_atom_table_write_mfa(
            table: *mut core::ffi::c_void,
            buf: *mut u8,
            buf_size: usize,
            module: u32,
            function: u32,
            arity: u32,
        );
        pub fn avm_shim_global_existing_term_from_atom_string(
            glb: *mut core::ffi::c_void,
            atom_string: *const u8,
            index_out: *mut u32,
        ) -> bool;
        pub fn avm_shim_global_make_atom(
            glb: *mut core::ffi::c_void,
            atom_string: *const u8,
            index_out: *mut u32,
        ) -> bool;
        pub fn avm_shim_global_is_term_equal_to_atom_string(
            glb: *mut core::ffi::c_void,
            index: u32,
            atom_string: *const u8,
            non_atom: bool,
        ) -> bool;
        pub fn avm_shim_atom_table_oom_sweep() -> i32;
        pub fn avm_shim_valueshashtable_oom_sweep() -> i32;
        pub fn avm_shim_dictionary_oom_sweep() -> i32;
        pub fn avm_shim_temp_stack_oom_sweep() -> i32;
        pub fn avm_shim_term_reuse_oom_sweep() -> i32;
        pub fn avm_shim_intn_to_string_oom_sweep() -> i32;
        pub fn avm_shim_bitstring_slice_oom_sweep() -> i32;
        pub fn avm_shim_map_find_pos_oom_sweep() -> i32;
        pub fn avm_shim_global_insert_atom_oom_sweep() -> i32;
    }
}

/// Number of bytes needed to hold `bits` bits.
#[inline]
pub fn bits_to_bytes(bits: usize) -> usize {
    (bits + 7) / 8
}

fn draw_edge_usize(g: &mut Source, max: usize) -> usize {
    if max == 0 {
        return 0;
    }
    if g.bool_with(0.5) {
        g.int(0usize..=max)
    } else {
        let edges = [0, 1, max - 1, max];
        edges[g.index(edges.len())]
    }
}

fn draw_bytes(g: &mut Source, len: usize) -> Vec<u8> {
    (0..len).map(|_| g.int(0u8..=255)).collect()
}

fn draw_u64(g: &mut Source) -> u64 {
    ((g.int(0u32..=u32::MAX) as u64) << 32) | (g.int(0u32..=u32::MAX) as u64)
}

// ---------------------------------------------------------------------------
// bitstring_copy_bits
// ---------------------------------------------------------------------------

/// Input for `bitstring_copy_bits`: copy `bits_count` bits from the start of
/// `src` into `dst` at bit offset `bits_offset`, preserving the other bits of
/// `dst`.
///
/// Valid by construction: `src` and `dst` have exactly the bytes required for
/// the copy, with no slack that could hide an out-of-bounds read or write.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CopyBitsCase {
    pub bits_offset: usize,
    pub bits_count: usize,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl CopyBitsCase {
    pub fn size(&self) -> u64 {
        (self.bits_offset + self.bits_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn copy_bits_case_support(case: &CopyBitsCase) -> bool {
    case.bits_offset <= 63
        && case.bits_count <= 128
        && case.src.len() == bits_to_bytes(case.bits_count)
        && case.dst.len() == bits_to_bytes(case.bits_offset + case.bits_count)
}

pub fn copy_bits_case_metrics(case: &CopyBitsCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("bits_offset", case.bits_offset as f64),
        ("bits_count", case.bits_count as f64),
        ("src_len", case.src.len() as f64),
        ("dst_len", case.dst.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_copy_bits_case(case: &CopyBitsCase) -> Vec<CopyBitsCase> {
    let mut out = Vec::new();
    if case.bits_offset > 0 {
        out.push(CopyBitsCase {
            bits_offset: 0,
            bits_count: case.bits_count,
            src: case.src.clone(),
            dst: case.dst[..bits_to_bytes(case.bits_count)].to_vec(),
        });
        if case.bits_offset > 1 {
            let half = case.bits_offset / 2;
            out.push(CopyBitsCase {
                bits_offset: half,
                bits_count: case.bits_count,
                src: case.src.clone(),
                dst: case.dst[..bits_to_bytes(half + case.bits_count)].to_vec(),
            });
        }
    }
    if case.bits_count > 0 {
        out.push(CopyBitsCase {
            bits_offset: case.bits_offset,
            bits_count: 0,
            src: Vec::new(),
            dst: case.dst[..bits_to_bytes(case.bits_offset)].to_vec(),
        });
        if case.bits_count > 1 {
            let half = case.bits_count / 2;
            out.push(CopyBitsCase {
                bits_offset: case.bits_offset,
                bits_count: half,
                src: case.src[..bits_to_bytes(half)].to_vec(),
                dst: case.dst[..bits_to_bytes(case.bits_offset + half)].to_vec(),
            });
        }
    }
    out
}

#[ephyra::generator(
    copy_bits_case_support,
    metrics = copy_bits_case_metrics
)]
pub fn copy_bits_cases() -> impl Gen<Value = CopyBitsCase> {
    (|g: &mut Source| {
        let bits_offset = draw_edge_usize(g, 63);
        let bits_count = draw_edge_usize(g, 128);
        let src = draw_bytes(g, bits_to_bytes(bits_count));
        let dst = draw_bytes(g, bits_to_bytes(bits_offset + bits_count));
        CopyBitsCase {
            bits_offset,
            bits_count,
            src,
            dst,
        }
    })
    .with_shrink(shrink_copy_bits_case)
}

// ---------------------------------------------------------------------------
// bitstring_copy_bits_from
// ---------------------------------------------------------------------------

/// Input for `bitstring_copy_bits_from`: copy `bits_count` bits from
/// `src[src_offset..]` into a zeroed `dst`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CopyBitsFromCase {
    pub src_offset: usize,
    pub bits_count: usize,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl CopyBitsFromCase {
    pub fn size(&self) -> u64 {
        (self.src_offset + self.bits_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn copy_bits_from_case_support(case: &CopyBitsFromCase) -> bool {
    case.src_offset <= 63
        && case.bits_count <= 128
        && case.src.len() == bits_to_bytes(case.src_offset + case.bits_count)
        && case.dst.len() == bits_to_bytes(case.bits_count)
        && case.dst.iter().all(|&b| b == 0)
}

pub fn copy_bits_from_case_metrics(
    case: &CopyBitsFromCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("src_offset", case.src_offset as f64),
        ("bits_count", case.bits_count as f64),
        ("src_len", case.src.len() as f64),
        ("dst_len", case.dst.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_copy_bits_from_case(case: &CopyBitsFromCase) -> Vec<CopyBitsFromCase> {
    let mut out = Vec::new();
    if case.src_offset > 0 {
        out.push(CopyBitsFromCase {
            src_offset: 0,
            bits_count: case.bits_count,
            src: case.src[..bits_to_bytes(case.bits_count)].to_vec(),
            dst: case.dst.clone(),
        });
        if case.src_offset > 1 {
            let half = case.src_offset / 2;
            out.push(CopyBitsFromCase {
                src_offset: half,
                bits_count: case.bits_count,
                src: case.src[..bits_to_bytes(half + case.bits_count)].to_vec(),
                dst: case.dst.clone(),
            });
        }
    }
    if case.bits_count > 0 {
        out.push(CopyBitsFromCase {
            src_offset: case.src_offset,
            bits_count: 0,
            src: case.src[..bits_to_bytes(case.src_offset)].to_vec(),
            dst: Vec::new(),
        });
        if case.bits_count > 1 {
            let half = case.bits_count / 2;
            out.push(CopyBitsFromCase {
                src_offset: case.src_offset,
                bits_count: half,
                src: case.src[..bits_to_bytes(case.src_offset + half)].to_vec(),
                dst: case.dst[..bits_to_bytes(half)].to_vec(),
            });
        }
    }
    out
}

#[ephyra::generator(
    copy_bits_from_case_support,
    metrics = copy_bits_from_case_metrics
)]
pub fn copy_bits_from_cases() -> impl Gen<Value = CopyBitsFromCase> {
    (|g: &mut Source| {
        let src_offset = draw_edge_usize(g, 63);
        let bits_count = draw_edge_usize(g, 128);
        let src = draw_bytes(g, bits_to_bytes(src_offset + bits_count));
        let dst = vec![0u8; bits_to_bytes(bits_count)];
        CopyBitsFromCase {
            src_offset,
            bits_count,
            src,
            dst,
        }
    })
    .with_shrink(shrink_copy_bits_from_case)
}

// ---------------------------------------------------------------------------
// bitstring_slice
// ---------------------------------------------------------------------------

/// Input bitstring and requested slice for `bitstring_slice`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SliceCase {
    pub bytes: Vec<u8>,
    pub bit_len: usize,
    pub offset: usize,
    pub len_bits: usize,
}

impl SliceCase {
    pub fn size(&self) -> u64 {
        (self.bytes.len() + self.offset + self.len_bits) as u64
    }
}

#[ephyra::generator]
pub fn slice_case_support(case: &SliceCase) -> bool {
    case.bytes.len() == bits_to_bytes(case.bit_len)
        && case.bytes.len() <= 128
        && case.offset <= case.bit_len
        && case.len_bits <= case.bit_len - case.offset
}

pub fn slice_case_metrics(case: &SliceCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("bit_len", case.bit_len as f64),
        ("offset", case.offset as f64),
        ("len_bits", case.len_bits as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_slice_case(case: &SliceCase) -> Vec<SliceCase> {
    let mut out = Vec::new();
    if case.offset != 0 {
        out.push(SliceCase {
            offset: 0,
            ..case.clone()
        });
        if case.offset / 2 != 0 {
            out.push(SliceCase {
                offset: case.offset / 2,
                ..case.clone()
            });
        }
    }
    if case.len_bits != 0 {
        out.push(SliceCase {
            len_bits: 0,
            ..case.clone()
        });
        if case.len_bits > 1 {
            out.push(SliceCase {
                len_bits: case.len_bits / 2,
                ..case.clone()
            });
        }
    }
    let min_bit_len = case.offset + case.len_bits;
    if case.bit_len > min_bit_len {
        let new_bit_len = min_bit_len.max(case.bit_len / 2);
        if new_bit_len < case.bit_len {
            out.push(SliceCase {
                bytes: case.bytes[..bits_to_bytes(new_bit_len)].to_vec(),
                bit_len: new_bit_len,
                offset: case.offset,
                len_bits: case.len_bits,
            });
        }
    }
    out
}

#[ephyra::generator(slice_case_support, metrics = slice_case_metrics)]
pub fn slice_cases() -> impl Gen<Value = SliceCase> {
    (|g: &mut Source| {
        let capacity = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            2 => g.int(0usize..=32),
            3 => g.int(64usize..=128),
            _ => *g.pick(&[0usize, 1, 2, 15, 16, 17, 31, 32, 63, 64, 65, 80, 128]),
        };
        let max_bits = capacity * 8;
        let bit_len = match g.index(4) {
            0 => max_bits,
            1 => {
                let lose = *g.pick(&[0usize, 1, 7, 8]);
                max_bits.saturating_sub(lose)
            }
            2 => g.int(0usize..=max_bits),
            _ => {
                let picked = *g.pick(&[0usize, 1, 7, 8, 9, 63, 64, 127, 128, 129, 255]);
                picked.min(max_bits)
            }
        };
        let byte_len = bits_to_bytes(bit_len);
        let bytes = draw_bytes(g, byte_len);
        let offset = if bit_len == 0 {
            0
        } else {
            match g.index(4) {
                0 => 0,
                1 => {
                    let picked = *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24, 31, 32]);
                    picked.min(bit_len)
                }
                2 => g.int(0usize..=bit_len),
                _ => draw_edge_usize(g, bit_len),
            }
        };
        let max_len = bit_len - offset;
        let len_bits = match g.index(4) {
            0 => max_len,
            1 => g.int(0usize..=max_len),
            2 => {
                let picked = *g.pick(&[0usize, 1, 7, 8, 9, 127, 128, 129, 135, 136, 137]);
                picked.min(max_len)
            }
            _ => draw_edge_usize(g, max_len),
        };
        SliceCase {
            bytes,
            bit_len,
            offset,
            len_bits,
        }
    })
    .with_shrink(shrink_slice_case)
}

// ---------------------------------------------------------------------------
// external term serialization / deserialization
// ---------------------------------------------------------------------------

const EXT_DESC_NIL: u8 = 0;
const EXT_DESC_INT: u8 = 1;
const EXT_DESC_BIGINT: u8 = 2;
const EXT_DESC_FLOAT: u8 = 3;
const EXT_DESC_BINARY: u8 = 4;
const EXT_DESC_BITSTRING: u8 = 5;
const EXT_DESC_TUPLE: u8 = 6;
const EXT_DESC_LIST: u8 = 7;
const EXT_DESC_MAP: u8 = 8;
const EXT_DESC_ATOM: u8 = 9;
const EXT_DESC_REF: u8 = 10;
const EXT_DESC_PID: u8 = 11;
const EXT_DESC_PORT: u8 = 12;
/// A nested `fun erlang:self/Arity`, matching the shim's function reference.
const EXT_DESC_FUN: u8 = 18;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternalTermCase {
    pub desc: Vec<u8>,
}

impl ExternalTermCase {
    pub fn size(&self) -> u64 {
        self.desc.len() as u64
    }
}

fn read_desc_u16(bytes: &[u8], pos: usize) -> Option<u16> {
    let slice = bytes.get(pos..pos + 2)?;
    Some(u16::from_le_bytes([slice[0], slice[1]]))
}

fn read_desc_u64(bytes: &[u8], pos: usize) -> Option<u64> {
    let slice = bytes.get(pos..pos + 8)?;
    let mut arr = [0u8; 8];
    arr.copy_from_slice(slice);
    Some(u64::from_le_bytes(arr))
}

fn validate_external_desc_at(bytes: &[u8], pos: usize, depth: usize) -> Option<usize> {
    if depth > 8 {
        return None;
    }
    let tag = *bytes.get(pos)?;
    let mut p = pos + 1;
    match tag {
        EXT_DESC_NIL => Some(p),
        EXT_DESC_INT => {
            read_desc_u64(bytes, p)?;
            Some(p + 8)
        }
        EXT_DESC_BIGINT => {
            let len = *bytes.get(p)? as usize;
            p += 1;
            let sign = *bytes.get(p)?;
            p += 1;
            if len == 0 || len > 32 || sign > 1 || bytes.len().saturating_sub(p) < len {
                return None;
            }
            Some(p + len)
        }
        EXT_DESC_FLOAT => {
            let bits = read_desc_u64(bytes, p)?;
            if !f64::from_bits(bits).is_finite() {
                return None;
            }
            Some(p + 8)
        }
        EXT_DESC_BINARY => {
            let len = read_desc_u16(bytes, p)? as usize;
            p += 2;
            if len > 1024 || bytes.len().saturating_sub(p) < len {
                return None;
            }
            Some(p + len)
        }
        EXT_DESC_BITSTRING => {
            let trailing = *bytes.get(p)?;
            p += 1;
            let len = read_desc_u16(bytes, p)? as usize;
            p += 2;
            if !(1..=7).contains(&trailing)
                || len == 0
                || len > 1024
                || bytes.len().saturating_sub(p) < len
            {
                return None;
            }
            Some(p + len)
        }
        EXT_DESC_TUPLE => {
            let arity = read_desc_u16(bytes, p)? as usize;
            p += 2;
            if arity > 1024 {
                return None;
            }
            for _ in 0..arity {
                p = validate_external_desc_at(bytes, p, depth + 1)?;
            }
            Some(p)
        }
        EXT_DESC_LIST => {
            let count = read_desc_u16(bytes, p)? as usize;
            p += 2;
            if count > 256 {
                return None;
            }
            for _ in 0..count {
                p = validate_external_desc_at(bytes, p, depth + 1)?;
            }
            p = validate_external_desc_at(bytes, p, depth + 1)?;
            Some(p)
        }
        EXT_DESC_MAP => {
            let count = *bytes.get(p)? as usize;
            p += 1;
            if count > 32 {
                return None;
            }
            let mut prev: Option<i64> = None;
            for _ in 0..count {
                if *bytes.get(p)? != EXT_DESC_INT {
                    return None;
                }
                p += 1;
                let key = read_desc_u64(bytes, p)? as i64;
                p += 8;
                if let Some(prev_key) = prev {
                    if key <= prev_key {
                        return None;
                    }
                }
                prev = Some(key);
                p = validate_external_desc_at(bytes, p, depth + 1)?;
            }
            Some(p)
        }
        EXT_DESC_ATOM => {
            let len = read_desc_u16(bytes, p)? as usize;
            p += 2;
            let name = std::str::from_utf8(bytes.get(p..p + len)?).ok()?;
            if name.chars().count() > 255 {
                return None;
            }
            Some(p + len)
        }
        EXT_DESC_REF => {
            read_desc_u64(bytes, p)?;
            Some(p + 8)
        }
        EXT_DESC_PID | EXT_DESC_PORT => {
            let bits = read_desc_u64(bytes, p)?;
            if bits > 0x0FFF_FFFF {
                return None;
            }
            Some(p + 8)
        }
        _ => None,
    }
}

fn validate_external_desc(bytes: &[u8]) -> bool {
    bytes.len() <= 4096 && validate_external_desc_at(bytes, 0, 0) == Some(bytes.len())
}

#[ephyra::generator]
pub fn external_term_case_support(case: &ExternalTermCase) -> bool {
    validate_external_desc(&case.desc)
}

pub fn external_term_case_metrics(
    case: &ExternalTermCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("desc_len", case.desc.len() as f64),
        ("tag", case.desc.first().copied().unwrap_or(0) as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_external_term_case(case: &ExternalTermCase) -> Vec<ExternalTermCase> {
    let mut out = Vec::new();
    let mut int_zero = vec![EXT_DESC_INT];
    int_zero.extend_from_slice(&0i64.to_le_bytes());
    for candidate in [vec![EXT_DESC_NIL], int_zero, vec![EXT_DESC_BINARY, 0, 0]] {
        if candidate.len() < case.desc.len() && candidate != case.desc {
            out.push(ExternalTermCase { desc: candidate });
        }
    }
    out
}

fn gen_external_leaf(g: &mut Source, out: &mut Vec<u8>) {
    match g.index(10) {
        0 => out.push(EXT_DESC_NIL),
        1 => {
            out.push(EXT_DESC_INT);
            let value = match g.index(5) {
                0 => *g.pick(&[
                    0i64,
                    1,
                    127,
                    128,
                    255,
                    256,
                    -1,
                    -128,
                    -129,
                    i32::MIN as i64,
                    i32::MAX as i64,
                    i64::MIN,
                    i64::MAX,
                ]),
                1 => g.int(-1000i64..=1000),
                2 => g.int(i32::MIN as i64..=i32::MAX as i64),
                3 => *g.pick(&[i64::MIN, i64::MAX, -(1i64 << 60), (1i64 << 60) - 1]),
                _ => draw_u64(g) as i64,
            };
            out.extend_from_slice(&value.to_le_bytes());
        }
        2 => {
            out.push(EXT_DESC_BIGINT);
            let len = match g.index(4) {
                0 => *g.pick(&[1usize, 8, 9, 16, 31, 32]),
                1 => g.int(1usize..=32),
                2 => g.int(1usize..=8),
                _ => g.int(8usize..=16).min(32),
            };
            let sign = if g.bool_with(0.5) { 0u8 } else { 1u8 };
            out.push(len as u8);
            out.push(sign);
            let high_nonzero = g.bool_with(0.7);
            for i in 0..len {
                let byte = if high_nonzero && i + 1 == len {
                    let b = g.int(1u8..=255);
                    b
                } else {
                    g.int(0u8..=255)
                };
                out.push(byte);
            }
        }
        3 => {
            out.push(EXT_DESC_FLOAT);
            let bits = match g.index(5) {
                0 => *g.pick(&[
                    0.0f64.to_bits(),
                    (-0.0f64).to_bits(),
                    1.0f64.to_bits(),
                    (-1.5f64).to_bits(),
                    0.5f64.to_bits(),
                    f64::MAX.to_bits(),
                    f64::MIN_POSITIVE.to_bits(),
                    f64::from_bits(1).to_bits(),
                ]),
                1 => ((g.int(-100_000i32..=100_000) as f64) / 100.0).to_bits(),
                2 => draw_finite_float_bits(g),
                _ => draw_finite_float_bits(g),
            };
            let bits = if f64::from_bits(bits).is_finite() {
                bits
            } else {
                0
            };
            out.extend_from_slice(&bits.to_le_bytes());
        }
        4 => {
            out.push(EXT_DESC_BINARY);
            let len = match g.index(6) {
                0 => 0,
                1 => g.int(0usize..=8),
                2 => g.int(0usize..=63),
                3 => g.int(0usize..=256),
                4 => *g.pick(&[
                    0usize, 1, 7, 8, 16, 31, 32, 63, 64, 65, 127, 128, 255, 256, 512, 1024,
                ]),
                _ => g.int(0usize..=1024),
            };
            out.extend_from_slice(&(len as u16).to_le_bytes());
            for _ in 0..len {
                out.push(g.int(0u8..=255));
            }
        }
        5 => {
            out.push(EXT_DESC_BITSTRING);
            let trailing = *g.pick(&[1u8, 2, 3, 7]);
            let len = match g.index(5) {
                0 => 1,
                1 => g.int(1usize..=8),
                2 => g.int(1usize..=63),
                3 => g.int(1usize..=256),
                _ => *g.pick(&[1usize, 31, 32, 63, 64, 65, 127, 128, 255, 256, 512, 1024]),
            };
            out.push(trailing);
            out.extend_from_slice(&(len as u16).to_le_bytes());
            for _ in 0..len {
                out.push(g.int(0u8..=255));
            }
        }
        6 => {
            out.push(EXT_DESC_ATOM);
            let len = match g.index(5) {
                0 => 0,
                1 => g.int(0usize..=8),
                2 => g.int(0usize..=32),
                3 => *g.pick(&[0usize, 1, 2, 15, 16, 127, 128, 254, 255]),
                _ => g.int(0usize..=255),
            };
            // Atoms have up to 255 characters, but can have more bytes
            let characters = match g.index(3) {
                0 => 'a' as u32..='z' as u32,
                1 => 0xE0..=0xF6,
                _ => 0x4E00..=0x4E20,
            };
            let name: String =
                (0..len).map(|_| char::from_u32(g.int(characters.clone())).unwrap()).collect();
            out.extend_from_slice(&(name.len() as u16).to_le_bytes());
            out.extend_from_slice(name.as_bytes());
        }
        7 => {
            out.push(EXT_DESC_REF);
            out.extend_from_slice(&draw_u64(g).to_le_bytes());
        }
        8 => {
            out.push(EXT_DESC_PID);
            out.extend_from_slice(&(g.int(0u64..=0x0FFF_FFFF)).to_le_bytes());
        }
        _ => {
            out.push(EXT_DESC_PORT);
            out.extend_from_slice(&(g.int(0u64..=0x0FFF_FFFF)).to_le_bytes());
        }
    }
}

fn gen_external_deep(g: &mut Source, depth: usize, out: &mut Vec<u8>) {
    if depth >= 8 {
        gen_external_leaf(g, out);
        return;
    }
    let is_list = match g.index(3) {
        0 => {
            out.push(EXT_DESC_TUPLE);
            out.extend_from_slice(&1u16.to_le_bytes());
            false
        }
        1 => {
            out.push(EXT_DESC_LIST);
            out.extend_from_slice(&1u16.to_le_bytes());
            true
        }
        _ => {
            out.push(EXT_DESC_MAP);
            out.push(1);
            out.push(EXT_DESC_INT);
            out.extend_from_slice(&(depth as i64).to_le_bytes());
            false
        }
    };
    gen_external_deep(g, depth + 1, out);
    if is_list {
        out.push(EXT_DESC_NIL);
    }
}

fn gen_external_desc(g: &mut Source, depth: usize, out: &mut Vec<u8>) {
    if depth == 0 && g.index(8) == 0 {
        gen_external_deep(g, 0, out);
        return;
    }
    if depth >= 4 || g.bool_with(0.35) {
        gen_external_leaf(g, out);
        return;
    }
    match g.index(10) {
        0..=4 => gen_external_leaf(g, out),
        5 => {
            out.push(EXT_DESC_TUPLE);
            let arity = match g.index(5) {
                0 => 0,
                1 => g.int(0usize..=4),
                2 => g.int(0usize..=16),
                3 => *g.pick(&[255usize, 256, 300]),
                _ => g.int(0usize..=32),
            };
            out.extend_from_slice(&(arity as u16).to_le_bytes());
            if arity >= 64 {
                for _ in 0..arity {
                    out.push(EXT_DESC_NIL);
                }
            } else if arity >= 16 {
                for _ in 0..arity {
                    gen_external_leaf(g, out);
                }
            } else {
                for _ in 0..arity {
                    gen_external_desc(g, depth + 1, out);
                }
            }
        }
        6 => {
            out.push(EXT_DESC_LIST);
            let count = match g.index(5) {
                0 => 0,
                1 => g.int(0usize..=4),
                2 => g.int(0usize..=16),
                3 => *g.pick(&[0usize, 1, 2, 8, 16, 32, 64]),
                _ => g.int(0usize..=32),
            };
            out.extend_from_slice(&(count as u16).to_le_bytes());
            if count >= 32 {
                for _ in 0..count {
                    gen_external_leaf(g, out);
                }
            } else {
                for _ in 0..count {
                    gen_external_desc(g, depth + 1, out);
                }
            }
            if g.bool_with(0.8) {
                out.push(EXT_DESC_NIL);
            } else {
                gen_external_desc(g, depth + 1, out);
            }
        }
        7 => {
            out.push(EXT_DESC_MAP);
            let count = match g.index(4) {
                0 => 0,
                1 => g.int(0usize..=3),
                2 => g.int(0usize..=8),
                _ => *g.pick(&[0usize, 1, 2, 4, 8]),
            };
            out.push(count as u8);
            let base = *g.pick(&[0i64, -10, 250, 1000, -1000, i32::MAX as i64 - 8]);
            for i in 0..count {
                out.push(EXT_DESC_INT);
                out.extend_from_slice(&(base + i as i64).to_le_bytes());
                gen_external_desc(g, depth + 1, out);
            }
        }
        8 => {
            out.push(EXT_DESC_LIST);
            let count = 2usize;
            out.extend_from_slice(&(count as u16).to_le_bytes());
            // A short ASCII-friendly character list exercises STRING_EXT.
            for _ in 0..count {
                out.push(EXT_DESC_INT);
                out.extend_from_slice(&(g.int(0i64..=255)).to_le_bytes());
            }
            out.push(EXT_DESC_NIL);
        }
        _ => gen_external_leaf(g, out),
    }
}

#[ephyra::generator(
    external_term_case_support,
    metrics = external_term_case_metrics
)]
pub fn external_term_cases() -> impl Gen<Value = ExternalTermCase> {
    (|g: &mut Source| {
        let mut desc = Vec::new();
        gen_external_desc(g, 0, &mut desc);
        if desc.len() > 4096 || !validate_external_desc(&desc) {
            desc = vec![EXT_DESC_NIL];
        }
        ExternalTermCase { desc }
    })
    .with_shrink(shrink_external_term_case)
}

/// Arbitrary raw external-term bytes for validator robustness checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RawExternalCase {
    pub bytes: Vec<u8>,
}

impl RawExternalCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn raw_external_case_support(case: &RawExternalCase) -> bool {
    case.bytes.len() <= 64
}

pub fn raw_external_case_metrics(case: &RawExternalCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        ("tag", case.bytes.first().copied().unwrap_or(0) as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_raw_external_case(case: &RawExternalCase) -> Vec<RawExternalCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(RawExternalCase { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(RawExternalCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(RawExternalCase {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

const EXTERNAL_TAGS: [u8; 20] = [
    70, 77, 88, 90, 97, 98, 100, 104, 105, 106, 107, 108, 109, 110, 112, 113, 116, 118, 119, 120,
];

const EXTERNAL_INTERESTING_BYTES: [u8; 16] =
    [0, 1, 2, 3, 4, 8, 16, 29, 30, 31, 32, 63, 64, 127, 128, 255];

#[ephyra::generator(
    raw_external_case_support,
    metrics = raw_external_case_metrics
)]
pub fn raw_external_cases() -> impl Gen<Value = RawExternalCase> {
    (|g: &mut Source| {
        let len = match g.index(4) {
            0 => 0,
            1 => g.int(0usize..=8),
            2 => g.int(0usize..=64),
            _ => *g.pick(&[1usize, 2, 3, 4, 5, 6, 9, 30, 34, 63, 64]),
        };
        let mut bytes = Vec::with_capacity(len);
        if len != 0 {
            if g.bool_with(0.75) {
                bytes.push(EXTERNAL_TAGS[g.index(EXTERNAL_TAGS.len())]);
            } else {
                bytes.push(g.int(0u8..=255));
            }
            for _ in 1..len {
                if g.bool_with(0.5) {
                    bytes.push(
                        EXTERNAL_INTERESTING_BYTES[g.index(EXTERNAL_INTERESTING_BYTES.len())],
                    );
                } else {
                    bytes.push(g.int(0u8..=255));
                }
            }
        }
        RawExternalCase { bytes }
    })
    .with_shrink(shrink_raw_external_case)
}

// ---------------------------------------------------------------------------
// external term safe mode, binary roots and full entrypoints
// ---------------------------------------------------------------------------

/// Atom names seeded by `avm_shim_external_seed_safe_atoms` in the C shim.
pub fn external_safe_known_atoms() -> Vec<Vec<u8>> {
    vec![
        b"foo".to_vec(),
        b"bar".to_vec(),
        b"erlang".to_vec(),
        b"+".to_vec(),
        b"-".to_vec(),
        b"lists".to_vec(),
        b"reverse".to_vec(),
        b"no_such".to_vec(),
        b"true".to_vec(),
        b"false".to_vec(),
        b"nonode@nohost".to_vec(),
        b"ok".to_vec(),
        b"id".to_vec(),
        b"caf\xC3\xA9".to_vec(),
        vec![b'm'; 255],
        vec![b'f'; 255],
    ]
}

fn latin1_to_utf8(bytes: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(bytes.len() * 2);
    for &byte in bytes {
        if byte < 0x80 {
            out.push(byte);
        } else {
            out.push(0xC0 | (byte >> 6));
            out.push(0x80 | (byte & 0x3F));
        }
    }
    out
}

fn encode_small_atom_utf8(bytes: &[u8]) -> Vec<u8> {
    debug_assert!(bytes.len() <= 255);
    let mut out = vec![119, bytes.len() as u8];
    out.extend_from_slice(bytes);
    out
}

fn encode_atom_utf8_ext(bytes: &[u8]) -> Vec<u8> {
    debug_assert!(bytes.len() <= 255);
    let mut out = vec![118];
    out.extend_from_slice(&(bytes.len() as u16).to_be_bytes());
    out.extend_from_slice(bytes);
    out
}

fn encode_atom_ext_latin1(raw: &[u8]) -> Vec<u8> {
    debug_assert!(raw.len() <= 255);
    let mut out = vec![100];
    out.extend_from_slice(&(raw.len() as u16).to_be_bytes());
    out.extend_from_slice(raw);
    out
}

fn gen_safe_atom_token(g: &mut Source, force_fresh: bool) -> (Vec<u8>, Vec<u8>, bool) {
    let is_fresh = force_fresh || g.bool_with(0.35);
    if !is_fresh {
        let known = external_safe_known_atoms();
        let simple_count = known.len() - 2;
        let norm = known[g.int(0usize..simple_count)].clone();
        let encoded = match g.index(3) {
            0 => encode_small_atom_utf8(&norm),
            1 => encode_atom_utf8_ext(&norm),
            _ => {
                if norm == b"caf\xC3\xA9" {
                    encode_atom_ext_latin1(b"caf\xE9")
                } else {
                    encode_atom_ext_latin1(&norm)
                }
            }
        };
        return (encoded, norm, false);
    }
    match g.index(3) {
        0 | 1 => {
            let norm: Vec<u8> = match g.index(4) {
                0 => b"\xC3\x9F".to_vec(),
                1 => b"\xE2\x98\x83".to_vec(),
                2 => b"zz_fresh_utf8".to_vec(),
                _ => format!("zz_fresh_{}", g.int(0u32..=999)).into_bytes(),
            };
            let encoded = if g.bool_with(0.5) {
                encode_small_atom_utf8(&norm)
            } else {
                encode_atom_utf8_ext(&norm)
            };
            (encoded, norm, true)
        }
        _ => {
            let raw: Vec<u8> = match g.index(4) {
                0 => vec![0xE9, 0xE9],
                1 => vec![0xFF],
                2 => vec![b'z', 0x80],
                _ => vec![b'q', 0xC0, g.int(0x80u8..=0xBF)],
            };
            let norm = latin1_to_utf8(&raw);
            (encode_atom_ext_latin1(&raw), norm, true)
        }
    }
}

#[derive(Clone)]
struct SafeModel {
    term: CompareTerm,
    has_fresh: bool,
    export_resolvable: bool,
}

fn combine_safe_terms(terms: Vec<SafeModel>, make: impl FnOnce(Vec<CompareTerm>) -> CompareTerm) -> SafeModel {
    let has_fresh = terms.iter().any(|model| model.has_fresh);
    let export_resolvable = terms.iter().all(|model| model.export_resolvable);
    let expected = terms.into_iter().map(|model| model.term).collect();
    SafeModel {
        term: make(expected),
        has_fresh,
        export_resolvable,
    }
}

fn gen_safe_simple(g: &mut Source, depth: usize, out: &mut Vec<u8>) -> SafeModel {
    let kind = if depth >= 3 {
        g.index(3)
    } else {
        g.index(7)
    };
    match kind {
        0 => {
            let (encoded, norm, fresh) = gen_safe_atom_token(g, false);
            out.extend_from_slice(&encoded);
            SafeModel {
                term: CompareTerm::Atom(norm),
                has_fresh: fresh,
                export_resolvable: true,
            }
        }
        1 => {
            let value = match g.index(4) {
                0 => g.int(0i32..=255),
                1 => g.int(-1000i32..=1000),
                2 => *g.pick(&[i32::MIN, -1, 0, 255, 256, i32::MAX]),
                _ => draw_u64(g) as u32 as i32,
            };
            if (0..=255).contains(&value) {
                out.push(97);
                out.push(value as u8);
            } else {
                out.push(98);
                out.extend_from_slice(&value.to_be_bytes());
            }
            SafeModel {
                term: CompareTerm::Int(value as i64),
                has_fresh: false,
                export_resolvable: true,
            }
        }
        2 => {
            let len = match g.index(4) {
                0 => 0,
                1 => g.int(0usize..=16),
                2 => g.int(0usize..=96),
                _ => *g.pick(&[31usize, 32, 33, 64, 80]),
            };
            let bytes = draw_bytes(g, len);
            out.push(109);
            out.extend_from_slice(&(len as u32).to_be_bytes());
            out.extend_from_slice(&bytes);
            SafeModel {
                term: CompareTerm::Binary(bytes),
                has_fresh: false,
                export_resolvable: true,
            }
        }
        3 => {
            let trailing_bits = *g.pick(&[1u8, 2, 3, 7]);
            let len = *g.pick(&[1usize, 2, 5, 8, 9, 32]);
            let mut bytes = draw_bytes(g, len);
            bytes[len - 1] &= !((1u8 << (8 - trailing_bits)) - 1);
            out.push(77);
            out.extend_from_slice(&(len as u32).to_be_bytes());
            out.push(trailing_bits);
            out.extend_from_slice(&bytes);
            SafeModel {
                term: CompareTerm::Bitstring {
                    bits: (len - 1) * 8 + trailing_bits as usize,
                    bytes,
                },
                has_fresh: false,
                export_resolvable: true,
            }
        }
        4 => {
            let arity = g.int(0usize..=3);
            out.push(104);
            out.push(arity as u8);
            let mut elements = Vec::new();
            for _ in 0..arity {
                elements.push(gen_safe_simple(g, depth + 1, out));
            }
            combine_safe_terms(elements, CompareTerm::Tuple)
        }
        5 => {
            let count = g.int(0usize..=3);
            out.push(108);
            out.extend_from_slice(&(count as u32).to_be_bytes());
            let mut elements = Vec::new();
            for _ in 0..count {
                elements.push(gen_safe_simple(g, depth + 1, out));
            }
            out.push(106);
            combine_safe_terms(elements, |heads| {
                if heads.is_empty() {
                    CompareTerm::Nil
                } else {
                    CompareTerm::List(heads, Box::new(CompareTerm::Nil))
                }
            })
        }
        6 => {
            let count = g.int(0u32..=2) as i64;
            out.push(116);
            out.extend_from_slice(&(count as u32).to_be_bytes());
            let mut entries = Vec::new();
            let mut models = Vec::new();
            for i in 0..count {
                let key = i;
                out.push(97);
                out.push(key as u8);
                let value = gen_safe_simple(g, depth + 1, out);
                entries.push((CompareTerm::Int(key), value.term.clone()));
                models.push(value);
            }
            combine_safe_terms(models, |_| CompareTerm::Map(entries))
        }
        _ => {
            out.push(106);
            SafeModel {
                term: CompareTerm::Nil,
                has_fresh: false,
                export_resolvable: true,
            }
        }
    }
}

fn gen_safe_special(g: &mut Source, kind: usize, out: &mut Vec<u8>) -> SafeModel {
    match kind {
        0 => {
            // NEW_PID_EXT
            let node_choice = g.index(3);
            let (node_encoded, node_norm, node_fresh) = if node_choice == 0 {
                (encode_small_atom_utf8(b"nonode@nohost"), b"nonode@nohost".to_vec(), false)
            } else if node_choice == 1 {
                (encode_small_atom_utf8(b"foo"), b"foo".to_vec(), false)
            } else {
                let norm = b"zz_fresh_node".to_vec();
                (encode_small_atom_utf8(&norm), norm, true)
            };
            let number = g.int(0u32..=1000);
            let serial = if node_norm == b"nonode@nohost" {
                0
            } else {
                g.int(0u32..=100)
            };
            let creation = if node_norm == b"nonode@nohost" {
                0
            } else {
                g.int(0u32..=100)
            };
            out.push(88);
            out.extend_from_slice(&node_encoded);
            out.extend_from_slice(&number.to_be_bytes());
            out.extend_from_slice(&serial.to_be_bytes());
            out.extend_from_slice(&creation.to_be_bytes());
            let term = if node_norm == b"nonode@nohost" {
                CompareTerm::Pid(number)
            } else {
                CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"ext_pid".to_vec()),
                    CompareTerm::Atom(node_norm),
                    CompareTerm::Int(number as i64),
                    CompareTerm::Int(serial as i64),
                    CompareTerm::Int(creation as i64),
                ])
            };
            SafeModel {
                term,
                has_fresh: node_fresh,
                export_resolvable: true,
            }
        }
        1 => {
            // V4_PORT_EXT
            let node_choice = g.index(3);
            let (node_encoded, node_norm, node_fresh) = if node_choice == 0 {
                (encode_small_atom_utf8(b"nonode@nohost"), b"nonode@nohost".to_vec(), false)
            } else if node_choice == 1 {
                (encode_small_atom_utf8(b"foo"), b"foo".to_vec(), false)
            } else {
                let norm = b"zz_fresh_port_node".to_vec();
                (encode_small_atom_utf8(&norm), norm, true)
            };
            let number = g.int(0u64..=1000);
            let creation = if node_norm == b"nonode@nohost" {
                0
            } else {
                g.int(0u32..=100)
            };
            out.push(120);
            out.extend_from_slice(&node_encoded);
            out.extend_from_slice(&number.to_be_bytes());
            out.extend_from_slice(&creation.to_be_bytes());
            let term = if node_norm == b"nonode@nohost" {
                CompareTerm::Port(number as u32)
            } else {
                CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"ext_port".to_vec()),
                    CompareTerm::Atom(node_norm),
                    CompareTerm::Int(number as i64),
                    CompareTerm::Int(creation as i64),
                ])
            };
            SafeModel {
                term,
                has_fresh: node_fresh,
                export_resolvable: true,
            }
        }
        2 => {
            // NEWER_REFERENCE_EXT with two words.
            let node_choice = g.index(3);
            let (node_encoded, node_norm, node_fresh) = if node_choice == 0 {
                (encode_small_atom_utf8(b"nonode@nohost"), b"nonode@nohost".to_vec(), false)
            } else if node_choice == 1 {
                (encode_small_atom_utf8(b"foo"), b"foo".to_vec(), false)
            } else {
                let norm = b"zz_fresh_ref_node".to_vec();
                (encode_small_atom_utf8(&norm), norm, true)
            };
            let creation = if node_norm == b"nonode@nohost" {
                0
            } else {
                g.int(0u32..=100)
            };
            let word0 = g.int(0u32..=0xFFFF);
            let word1 = g.int(0u32..=0xFFFF);
            out.push(90);
            out.extend_from_slice(&2u16.to_be_bytes());
            out.extend_from_slice(&node_encoded);
            out.extend_from_slice(&creation.to_be_bytes());
            out.extend_from_slice(&word0.to_be_bytes());
            out.extend_from_slice(&word1.to_be_bytes());
            let term = if node_norm == b"nonode@nohost" && creation == 0 {
                CompareTerm::Ref(((word0 as u64) << 32) | word1 as u64)
            } else {
                CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"ext_ref".to_vec()),
                    CompareTerm::Atom(node_norm),
                    CompareTerm::Int(creation as i64),
                    CompareTerm::Int(2),
                    CompareTerm::Int(word0 as i64),
                    CompareTerm::Int(word1 as i64),
                ])
            };
            SafeModel {
                term,
                has_fresh: node_fresh,
                export_resolvable: true,
            }
        }
        3 => {
            // EXPORT_EXT
            let combo = g.index(7);
            let (m_bytes, m_norm, m_fresh) = match combo {
                0 => (encode_small_atom_utf8(b"erlang"), b"erlang".to_vec(), false),
                1 => (encode_small_atom_utf8(b"lists"), b"lists".to_vec(), false),
                2 => (encode_small_atom_utf8(b"erlang"), b"erlang".to_vec(), false),
                3 => (encode_small_atom_utf8(&[b'm'; 255]), vec![b'm'; 255], false),
                4 => (
                    encode_small_atom_utf8(b"zz_fresh_mod"),
                    b"zz_fresh_mod".to_vec(),
                    true,
                ),
                5 => (encode_small_atom_utf8(b"foo"), b"foo".to_vec(), false),
                _ => (encode_small_atom_utf8(b"erlang"), b"erlang".to_vec(), false),
            };
            let (f_bytes, f_norm, f_fresh) = match combo {
                0 | 6 => (encode_small_atom_utf8(b"+"), b"+".to_vec(), false),
                1 => (encode_small_atom_utf8(b"reverse"), b"reverse".to_vec(), false),
                2 => (encode_small_atom_utf8(b"no_such"), b"no_such".to_vec(), false),
                3 => (encode_small_atom_utf8(&[b'f'; 255]), vec![b'f'; 255], false),
                4 => (encode_small_atom_utf8(b"id"), b"id".to_vec(), false),
                5 => (
                    encode_small_atom_utf8(b"zz_fresh_fun"),
                    b"zz_fresh_fun".to_vec(),
                    true,
                ),
                _ => (encode_small_atom_utf8(b"+"), b"+".to_vec(), false),
            };
            let arity = match combo {
                0 => 2u32,
                1 => 1,
                2 => 1,
                3 => 1,
                4 => 1,
                5 => 0,
                _ => 256,
            };
            out.push(113);
            out.extend_from_slice(&m_bytes);
            out.extend_from_slice(&f_bytes);
            if arity <= 255 {
                out.push(97);
                out.push(arity as u8);
            } else {
                out.push(98);
                out.extend_from_slice(&(arity as i32).to_be_bytes());
            }
            let resolvable = combo == 0 || combo == 1;
            SafeModel {
                term: CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"ext_fun".to_vec()),
                    CompareTerm::Atom(m_norm),
                    CompareTerm::Atom(f_norm),
                    CompareTerm::Int(arity as i64),
                ]),
                has_fresh: m_fresh || f_fresh,
                export_resolvable: resolvable,
            }
        }
        _ => {
            // NEW_FUN_EXT
            let module_fresh = g.bool_with(0.35);
            let module_norm = if module_fresh {
                b"zz_fresh_fun_mod".to_vec()
            } else {
                b"foo".to_vec()
            };
            let module_bytes = encode_small_atom_utf8(&module_norm);
            let num_free = g.int(0u32..=1);
            let mut free_bytes = Vec::new();
            let mut free_fresh = false;
            if num_free == 1 {
                let (encoded, _, fresh) = gen_safe_atom_token(g, false);
                free_bytes.extend_from_slice(&encoded);
                free_fresh = fresh;
            }
            let pid_node_fresh = g.bool_with(0.25);
            let pid_node_norm = if pid_node_fresh {
                b"zz_fresh_fun_pid".to_vec()
            } else {
                b"nonode@nohost".to_vec()
            };
            let mut pid_bytes = vec![88];
            pid_bytes.extend_from_slice(&encode_small_atom_utf8(&pid_node_norm));
            pid_bytes.extend_from_slice(&0u32.to_be_bytes());
            pid_bytes.extend_from_slice(&0u32.to_be_bytes());
            pid_bytes.extend_from_slice(&0u32.to_be_bytes());
            let arity = 1u8;
            let index = 0u32;
            let mut rest = vec![arity];
            rest.extend_from_slice(&[0u8; 16]);
            rest.extend_from_slice(&index.to_be_bytes());
            rest.extend_from_slice(&num_free.to_be_bytes());
            rest.extend_from_slice(&module_bytes);
            rest.push(97);
            rest.push(0); // old_index
            rest.push(97);
            rest.push(0); // old_uniq
            rest.extend_from_slice(&pid_bytes);
            rest.extend_from_slice(&free_bytes);
            out.push(112);
            out.extend_from_slice(&((4 + rest.len()) as u32).to_be_bytes());
            out.extend_from_slice(&rest);
            SafeModel {
                term: CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"fun".to_vec()),
                    CompareTerm::Atom(module_norm),
                    CompareTerm::Int(index as i64),
                    CompareTerm::Int(arity as i64),
                ]),
                has_fresh: module_fresh || free_fresh || pid_node_fresh,
                export_resolvable: true,
            }
        }
    }
}

/// Structured external-term body for safe/no-safe validation and decoding.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternalSafeCase {
    pub body: Vec<u8>,
    pub safe: bool,
    pub expect_validate_ok: bool,
    pub expect_decode_ok: bool,
    pub expected_term: Option<CompareTerm>,
    pub expect_atoms_changed: bool,
}

impl ExternalSafeCase {
    pub fn size(&self) -> u64 {
        self.body.len() as u64
    }
}

#[ephyra::generator]
pub fn external_safe_case_support(case: &ExternalSafeCase) -> bool {
    case.body.len() <= 2048
        && case.expected_term.as_ref().map_or(true, |term| {
            encode_compare_desc(term).len() <= 4096
        })
}

pub fn external_safe_case_metrics(case: &ExternalSafeCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("body_len", case.body.len() as f64),
        ("safe", if case.safe { 1.0 } else { 0.0 }),
        ("decode_ok", if case.expect_decode_ok { 1.0 } else { 0.0 }),
    ]
}

fn external_safe_trivial_case(safe: bool) -> ExternalSafeCase {
    ExternalSafeCase {
        body: encode_small_atom_utf8(b"foo"),
        safe,
        expect_validate_ok: true,
        expect_decode_ok: true,
        expected_term: Some(CompareTerm::Atom(b"foo".to_vec())),
        expect_atoms_changed: false,
    }
}

#[ephyra::shrinker]
fn shrink_external_safe_case(case: &ExternalSafeCase) -> Vec<ExternalSafeCase> {
    let mut out = Vec::new();
    let minimal = external_safe_trivial_case(case.safe);
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    let other = external_safe_trivial_case(!case.safe);
    if other.size() < case.size() {
        out.push(other);
    }
    if !case.body.is_empty() && case.body.len() <= 8 {
        out.push(ExternalSafeCase {
            body: Vec::new(),
            safe: case.safe,
            expect_validate_ok: false,
            expect_decode_ok: false,
            expected_term: None,
            expect_atoms_changed: false,
        });
    }
    out
}

#[ephyra::generator(
    external_safe_case_support,
    metrics = external_safe_case_metrics
)]
pub fn external_safe_cases() -> impl Gen<Value = ExternalSafeCase> {
    (|g: &mut Source| {
        let mut body = Vec::new();
        let model = if g.index(12) < 7 {
            gen_safe_simple(g, 0, &mut body)
        } else {
            let kind = g.index(5);
            gen_safe_special(g, kind, &mut body)
        };
        let safe = g.bool_with(0.5);
        let expect_validate_ok = !safe || !model.has_fresh;
        let expect_decode_ok = !safe || (!model.has_fresh && model.export_resolvable);
        let expected_term = if expect_decode_ok {
            Some(model.term)
        } else {
            None
        };
        ExternalSafeCase {
            body,
            safe,
            expect_validate_ok,
            expect_decode_ok,
            expected_term,
            expect_atoms_changed: !safe && model.has_fresh,
        }
    })
    .with_shrink(shrink_external_safe_case)
}

/// Case for `external_term_from_binary_with_roots`: binary root contents and
/// offset plus a heap-allocated extra root.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternalBinaryRootsCase {
    pub data: Vec<u8>,
    pub offset: u32,
    pub extra_desc: Vec<u8>,
    pub expected_term: Option<CompareTerm>,
    pub expected_bytes_read: Option<u64>,
}

impl ExternalBinaryRootsCase {
    pub fn size(&self) -> u64 {
        (self.data.len() + self.extra_desc.len()) as u64
    }
}

#[ephyra::generator]
pub fn external_binary_roots_case_support(case: &ExternalBinaryRootsCase) -> bool {
    case.data.len() <= 1200
        && case.extra_desc.len() <= 256
        && parse_compare_desc(&case.extra_desc).is_some()
        && case.expected_term.as_ref().map_or(true, |term| {
            encode_compare_desc(term).len() <= 4096
        })
}

pub fn external_binary_roots_case_metrics(
    case: &ExternalBinaryRootsCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("data_len", case.data.len() as f64),
        ("offset", case.offset as f64),
        ("valid", if case.expected_term.is_some() { 1.0 } else { 0.0 }),
    ]
}

fn external_binary_roots_trivial_case() -> ExternalBinaryRootsCase {
    let term = vec![131, 104, 2, 97, 1, 97, 2];
    let extra = CompareTerm::Tuple(vec![CompareTerm::Int(7), CompareTerm::Int(8)]);
    ExternalBinaryRootsCase {
        data: term.clone(),
        offset: 0,
        extra_desc: encode_compare_desc(&extra),
        expected_term: Some(CompareTerm::Tuple(vec![
            CompareTerm::Int(1),
            CompareTerm::Int(2),
        ])),
        expected_bytes_read: Some(term.len() as u64),
    }
}

#[ephyra::shrinker]
fn shrink_external_binary_roots_case(case: &ExternalBinaryRootsCase) -> Vec<ExternalBinaryRootsCase> {
    let mut out = Vec::new();
    let minimal = external_binary_roots_trivial_case();
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    if !case.data.is_empty() {
        out.push(ExternalBinaryRootsCase {
            data: Vec::new(),
            offset: case.offset,
            extra_desc: case.extra_desc.clone(),
            expected_term: None,
            expected_bytes_read: None,
        });
    }
    out
}

fn encode_wrapped_tuple(spec: &LiteralSpec) -> Vec<u8> {
    let mut out = vec![131, 104, 2];
    spec.encode_etf_body(&mut out);
    out.push(97);
    out.push(42);
    out
}

#[ephyra::generator(
    external_binary_roots_case_support,
    metrics = external_binary_roots_case_metrics
)]
pub fn external_binary_roots_cases() -> impl Gen<Value = ExternalBinaryRootsCase> {
    (|g: &mut Source| {
        let spec = gen_literal_spec(g, 0);
        let wrapped = encode_wrapped_tuple(&spec);
        let expected_tuple = CompareTerm::Tuple(vec![spec.to_compare_term(), CompareTerm::Int(42)]);
        let extra_desc = encode_compare_desc(&CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"extra".to_vec()),
            CompareTerm::Int(g.int(-100i64..=100)),
            CompareTerm::Int(g.int(0i64..=1000)),
        ]));
        let prefix_len = g.int(0usize..=6);
        let suffix_len = g.int(0usize..=6);
        let mut prefix = draw_bytes(g, prefix_len);
        if !prefix.is_empty() {
            prefix[0] = if g.bool_with(0.9) {
                g.int(0u8..=130)
            } else {
                g.int(132u8..=255)
            };
        }
        let suffix = draw_bytes(g, suffix_len);
        let mut data = Vec::new();
        data.extend_from_slice(&prefix);
        let term_start = data.len();
        data.extend_from_slice(&wrapped);
        data.extend_from_slice(&suffix);
        let default_offset = term_start as u32;
        let fault = g.index(10);
        let (offset, expected_term, expected_bytes_read) = match fault {
            0..=6 => (
                default_offset,
                Some(expected_tuple),
                Some(wrapped.len() as u64),
            ),
            7 => (
                0,
                if prefix.is_empty() {
                    Some(expected_tuple)
                } else {
                    None
                },
                if prefix.is_empty() {
                    Some(wrapped.len() as u64)
                } else {
                    None
                },
            ),
            8 => (
                (data.len() as u32).saturating_add(g.int(0u32..=3)),
                None,
                None,
            ),
            9 => {
                let cut = g.int(1usize..wrapped.len());
                let kept = term_start + wrapped.len() - cut;
                data.truncate(kept);
                (default_offset, None, None)
            }
            _ => {
                if g.bool_with(0.5) {
                    data[term_start] = 132;
                    (default_offset, None, None)
                } else {
                    let extra_len = g.int(1usize..=4);
                    let extra = draw_bytes(g, extra_len);
                    data.extend_from_slice(&extra);
                    (
                        default_offset,
                        Some(expected_tuple),
                        Some(wrapped.len() as u64),
                    )
                }
            }
        };
        ExternalBinaryRootsCase {
            data,
            offset,
            extra_desc,
            expected_term,
            expected_bytes_read,
        }
    })
    .with_shrink(shrink_external_binary_roots_case)
}

/// Case for `external_term_from_const_literal` over a literal buffer.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExternalConstLiteralCase {
    pub literal: Vec<u8>,
    pub expected_term: Option<CompareTerm>,
    pub expect_points_into_input: bool,
}

impl ExternalConstLiteralCase {
    pub fn size(&self) -> u64 {
        self.literal.len() as u64
    }
}

#[ephyra::generator]
pub fn external_const_literal_case_support(case: &ExternalConstLiteralCase) -> bool {
    case.literal.len() <= 1200
        && case
            .expected_term
            .as_ref()
            .map_or(true, |term| encode_compare_desc(term).len() <= 4096)
}

pub fn external_const_literal_case_metrics(
    case: &ExternalConstLiteralCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("literal_len", case.literal.len() as f64),
        (
            "valid",
            if case.expected_term.is_some() { 1.0 } else { 0.0 },
        ),
    ]
}

fn external_const_literal_trivial_case() -> ExternalConstLiteralCase {
    ExternalConstLiteralCase {
        literal: vec![131, 119, 3, b'f', b'o', b'o'],
        expected_term: Some(CompareTerm::Atom(b"foo".to_vec())),
        expect_points_into_input: false,
    }
}

#[ephyra::shrinker]
fn shrink_external_const_literal_case(case: &ExternalConstLiteralCase) -> Vec<ExternalConstLiteralCase> {
    let mut out = Vec::new();
    let minimal = external_const_literal_trivial_case();
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    if !case.literal.is_empty() {
        out.push(ExternalConstLiteralCase {
            literal: Vec::new(),
            expected_term: None,
            expect_points_into_input: false,
        });
    }
    out
}

fn encode_simple_etf_term(t: &CompareTerm, out: &mut Vec<u8>) {
    match t {
        CompareTerm::Nil => out.push(106),
        CompareTerm::Int(v) if (0..=255).contains(v) => {
            out.push(97);
            out.push(*v as u8);
        }
        CompareTerm::Int(v) if i32::try_from(*v).is_ok() => {
            out.push(98);
            out.extend_from_slice(&(*v as i32).to_be_bytes());
        }
        CompareTerm::Atom(bytes) => {
            out.push(119);
            out.push(bytes.len() as u8);
            out.extend_from_slice(bytes);
        }
        CompareTerm::Binary(bytes) => {
            out.push(109);
            out.extend_from_slice(&(bytes.len() as u32).to_be_bytes());
            out.extend_from_slice(bytes);
        }
        _ => out.push(106),
    }
}

#[ephyra::generator(
    external_const_literal_case_support,
    metrics = external_const_literal_case_metrics
)]
pub fn external_const_literal_cases() -> impl Gen<Value = ExternalConstLiteralCase> {
    (|g: &mut Source| {
        let (mut literal, expected_term, expect_points) = match g.index(8) {
            0 => {
                // BINARY_EXT (including >= 64 byte refc-sized binaries)
                let len = g.int(0usize..=96);
                let bytes = draw_bytes(g, len);
                let spec = LiteralSpec::Binary(bytes.clone());
                (spec.encode_etf(), Some(CompareTerm::Binary(bytes)), true)
            }
            1 => {
                // BIT_BINARY_EXT with last_byte_bits in 1..=8
                let len = g.int(1usize..=96);
                let last_bits = g.int(1u8..=8);
                let mut bytes = draw_bytes(g, len);
                if last_bits < 8 {
                    let mask = 0xFFu8 << (8 - last_bits);
                    *bytes.last_mut().unwrap() &= mask;
                }
                let mut etf = vec![131, 77];
                etf.extend_from_slice(&(bytes.len() as u32).to_be_bytes());
                etf.push(last_bits);
                etf.extend_from_slice(&bytes);
                let term = if last_bits == 8 {
                    CompareTerm::Binary(bytes)
                } else {
                    CompareTerm::Bitstring {
                        bits: (bytes.len() - 1) * 8 + last_bits as usize,
                        bytes,
                    }
                };
                (etf, Some(term), true)
            }
            2 => {
                // LARGE_TUPLE_EXT (tag 105)
                let arity = g.int(0usize..=6);
                let mut items = Vec::with_capacity(arity);
                let mut etf = vec![131, 105];
                etf.extend_from_slice(&(arity as u32).to_be_bytes());
                for _ in 0..arity {
                    let spec = gen_literal_spec(g, 2);
                    spec.encode_etf_body(&mut etf);
                    items.push(spec.to_compare_term());
                }
                (etf, Some(CompareTerm::Tuple(items)), false)
            }
            3 => {
                // MAP_EXT (tag 116) with distinct keys
                let count = g.int(0usize..=4);
                let mut entries: Vec<(CompareTerm, CompareTerm)> = Vec::new();
                for k in 0..count {
                    let key = match g.index(3) {
                        0 => CompareTerm::Int(k as i64 * 7 - 5),
                        1 => CompareTerm::Atom(format!("k{k}").into_bytes()),
                        _ => CompareTerm::Binary(vec![b'b', k as u8]),
                    };
                    let val = match g.index(3) {
                        0 => CompareTerm::Int(g.int(-1000i64..=1000)),
                        1 => CompareTerm::Atom(format!("v{k}").into_bytes()),
                        _ => CompareTerm::Nil,
                    };
                    entries.push((key, val));
                }
                let mut etf = vec![131, 116];
                etf.extend_from_slice(&(entries.len() as u32).to_be_bytes());
                for (k, v) in &entries {
                    encode_simple_etf_term(k, &mut etf);
                    encode_simple_etf_term(v, &mut etf);
                }
                entries.sort_by(|a, b| compare_term_values(&a.0, &b.0, true));
                (etf, Some(CompareTerm::Map(entries)), false)
            }
            4 => {
                // NEW_FUN_EXT (tag 112) with 0..=3 free variables
                let mod_name = g.pick(&[&b"ephyra_m"[..], &b"test_mod"[..]]).to_vec();
                let arity = g.int(0u8..=4);
                let index = g.int(0u32..=16);
                let old_index = g.int(0u8..=16);
                let old_uniq = g.int(0u8..=16);
                let num_free = g.int(0usize..=3);
                let mut body = Vec::new();
                body.push(arity);
                body.extend_from_slice(&[0u8; 16]); // uniq
                body.extend_from_slice(&index.to_be_bytes());
                body.extend_from_slice(&(num_free as u32).to_be_bytes());
                body.push(119);
                body.push(mod_name.len() as u8);
                body.extend_from_slice(&mod_name);
                body.extend_from_slice(&[97, old_index]);
                body.extend_from_slice(&[97, old_uniq]);
                // NEW_PID_EXT (88) for nonode@nohost
                body.push(88);
                body.push(119);
                let nonode = b"nonode@nohost";
                body.push(nonode.len() as u8);
                body.extend_from_slice(nonode);
                body.extend_from_slice(&0u32.to_be_bytes());
                body.extend_from_slice(&0u32.to_be_bytes());
                body.extend_from_slice(&0u32.to_be_bytes());
                for i in 0..num_free {
                    body.extend_from_slice(&[97, (i * 11) as u8]);
                }
                let size = (4 + body.len()) as u32;
                let mut etf = vec![131, 112];
                etf.extend_from_slice(&size.to_be_bytes());
                etf.extend_from_slice(&body);
                let expected = CompareTerm::Tuple(vec![
                    CompareTerm::Atom(b"fun".to_vec()),
                    CompareTerm::Atom(mod_name),
                    CompareTerm::Int(index as i64),
                    CompareTerm::Int(arity as i64),
                ]);
                (etf, Some(expected), false)
            }
            _ => {
                let spec = gen_literal_spec(g, 0);
                let points = matches!(
                    spec,
                    LiteralSpec::Binary(_) | LiteralSpec::Bitstring { .. }
                );
                (spec.encode_etf(), Some(spec.to_compare_term()), points)
            }
        };
        let fault = g.index(8);
        let (expected_term, expect_points_into_input) = match fault {
            0..=4 => (expected_term, expect_points),
            5 => {
                let extra_len = g.int(1usize..=4);
                let extra = draw_bytes(g, extra_len);
                literal.extend_from_slice(&extra);
                (expected_term, expect_points)
            }
            6 => {
                if literal.len() > 1 {
                    let cut = g.int(1usize..=literal.len() - 1);
                    literal.truncate(cut);
                }
                (None, false)
            }
            7 => {
                if let Some(first) = literal.first_mut() {
                    *first ^= 1;
                }
                (None, false)
            }
            _ => {
                literal.clear();
                (None, false)
            }
        };
        ExternalConstLiteralCase {
            literal,
            expected_term,
            expect_points_into_input,
        }
    })
    .with_shrink(shrink_external_const_literal_case)
}

// ---------------------------------------------------------------------------
// term comparison
// ---------------------------------------------------------------------------

const COMPARE_DESC_ATOM: u8 = 9;
const COMPARE_DESC_REF: u8 = 10;
const COMPARE_DESC_PID: u8 = 11;
const COMPARE_DESC_PORT: u8 = 12;
const COMPARE_DESC_DIST_HANDLE: u8 = 13;
const COMPARE_DESC_EXTERNAL_PID: u8 = 14;
const COMPARE_DESC_EXTERNAL_REF: u8 = 15;
const COMPARE_DESC_RECORD: u8 = 27;

/// A term model that mirrors the ordering implemented by `term_compare`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CompareTerm {
    Nil,
    Int(i64),
    /// Multi-limb integer outside `i64` range (normalized, `1..=8` limbs).
    BigInt { neg: bool, digits: Vec<u32> },
    Float(u64),
    Atom(Vec<u8>),
    Ref(u64),
    /// `fun erlang:self/Arity`, for stack frames and other nested contexts.
    Fun(u8),
    Pid(u32),
    Port(u32),
    /// A resource handle of the shim's generated dist connection.
    DistHandle,
    /// A fixed external pid on the shim's generated dist node.
    ExternalPid,
    /// A fixed external reference on the shim's generated dist node.
    ExternalRef,
    Binary(Vec<u8>),
    Bitstring { bytes: Vec<u8>, bits: usize },
    Tuple(Vec<CompareTerm>),
    List(Vec<CompareTerm>, Box<CompareTerm>),
    Map(Vec<(CompareTerm, CompareTerm)>),
    /// A native record. Only modules with its definition can create it.
    Record {
        module: Vec<u8>,
        name: Vec<u8>,
        exported: bool,
        /// Names and values, in the order of the definition
        fields: Vec<(Vec<u8>, CompareTerm)>,
    },
}

impl CompareTerm {
    fn type_rank(&self) -> u8 {
        match self {
            CompareTerm::Int(_) | CompareTerm::BigInt { .. } => 1,
            CompareTerm::Float(_) => 2,
            CompareTerm::Atom(_) => 3,
            CompareTerm::Ref(_) | CompareTerm::ExternalRef => 4,
            CompareTerm::Fun(_) => 5,
            CompareTerm::Port(_) => 6,
            CompareTerm::Pid(_) | CompareTerm::ExternalPid => 7,
            CompareTerm::Tuple(_) => 8,
            CompareTerm::Record { .. } => 9,
            CompareTerm::Map(_) => 10,
            CompareTerm::Nil => 11,
            CompareTerm::List(_, _) => 12,
            CompareTerm::Binary(_) | CompareTerm::Bitstring { .. } => 13,
            CompareTerm::DistHandle => 14,
        }
    }

    fn is_numeric(&self) -> bool {
        matches!(
            self,
            CompareTerm::Int(_) | CompareTerm::BigInt { .. } | CompareTerm::Float(_)
        )
    }
}

pub fn compare_bigint_heap_words(digits_len: usize, term_bytes: usize) -> u64 {
    let bytes = digits_len * 4;
    let rounded = (bytes + 7) & !7;
    let mut data_size = rounded / term_bytes;
    let int64_terms = 8 / term_bytes;
    if data_size == int64_terms {
        data_size += 1;
    }
    1 + data_size as u64
}

fn compare_term_to_big(term: &CompareTerm) -> Big {
    match term {
        CompareTerm::Int(v) => Big::from_i128(*v as i128),
        CompareTerm::BigInt { neg, digits } => Big {
            neg: *neg,
            mag: normalize(digits.clone()),
        },
        _ => unreachable!("not an integer"),
    }
}

/// Ordering of two finite float bit patterns. `-0.0` and `0.0` are equal unless
/// the comparison is exact, as in OTP since version 27.
fn compare_float_bits(a: u64, b: u64, exact: bool) -> std::cmp::Ordering {
    let a = f64::from_bits(a);
    let b = f64::from_bits(b);
    if exact {
        a.total_cmp(&b)
    } else {
        a.partial_cmp(&b).unwrap()
    }
}

fn compare_bits(a: &[u8], a_bits: usize, b: &[u8], b_bits: usize) -> std::cmp::Ordering {
    let common = a_bits.min(b_bits);
    for bit in 0..common {
        let a_byte = a.get(bit / 8).copied().unwrap_or(0);
        let b_byte = b.get(bit / 8).copied().unwrap_or(0);
        let a_bit = (a_byte >> (7 - bit % 8)) & 1;
        let b_bit = (b_byte >> (7 - bit % 8)) & 1;
        if a_bit != b_bit {
            return a_bit.cmp(&b_bit);
        }
    }
    a_bits.cmp(&b_bits)
}

// List tails are compared like any other term. `nil` has its own slot in the
// type order (between maps and lists), so a proper-list prefix sorts below the
// longer list ("a" < "ab") while an improper tail compares against `nil` by
// term order ([1, 2 | 3] < [1, 2] because numbers sort below nil).
fn compare_list_tail(a: &CompareTerm, b: &CompareTerm, exact: bool) -> std::cmp::Ordering {
    compare_term_values(a, b, exact)
}

fn compare_cons(
    a_heads: &[CompareTerm],
    a_tail: &CompareTerm,
    b_heads: &[CompareTerm],
    b_tail: &CompareTerm,
    exact: bool,
) -> std::cmp::Ordering {
    use std::cmp::Ordering;
    let common = a_heads.len().min(b_heads.len());
    for i in 0..common {
        let ordering = compare_term_values(&a_heads[i], &b_heads[i], exact);
        if ordering != Ordering::Equal {
            return ordering;
        }
    }
    if a_heads.len() > common {
        let rest = CompareTerm::List(a_heads[common..].to_vec(), Box::new(a_tail.clone()));
        return compare_list_tail(&rest, b_tail, exact);
    }
    if b_heads.len() > common {
        let rest = CompareTerm::List(b_heads[common..].to_vec(), Box::new(b_tail.clone()));
        return compare_list_tail(a_tail, &rest, exact);
    }
    compare_list_tail(a_tail, b_tail, exact)
}

fn compare_map_entries(
    a: &[(CompareTerm, CompareTerm)],
    b: &[(CompareTerm, CompareTerm)],
    exact: bool,
) -> std::cmp::Ordering {
    use std::cmp::Ordering;
    let ordering = a.len().cmp(&b.len());
    if ordering != Ordering::Equal {
        return ordering;
    }
    // All keys are compared before any value, and always with exact semantics.
    for ((a_key, _), (b_key, _)) in a.iter().zip(b.iter()) {
        let ordering = compare_term_values(a_key, b_key, true);
        if ordering != Ordering::Equal {
            return ordering;
        }
    }
    for ((_, a_value), (_, b_value)) in a.iter().zip(b.iter()) {
        let ordering = compare_term_values(a_value, b_value, exact);
        if ordering != Ordering::Equal {
            return ordering;
        }
    }
    Ordering::Equal
}

/// Reference ordering for `term_compare` on the subset of terms that the
/// descriptor format can build.
pub fn compare_term_values(a: &CompareTerm, b: &CompareTerm, exact: bool) -> std::cmp::Ordering {
    use std::cmp::Ordering;
    if a.is_numeric() && b.is_numeric() {
        match (a, b) {
            (CompareTerm::Int(a), CompareTerm::Int(b)) => return a.cmp(b),
            (CompareTerm::Float(a), CompareTerm::Float(b)) => {
                return compare_float_bits(*a, *b, exact)
            }
            (
                a_int @ (CompareTerm::Int(_) | CompareTerm::BigInt { .. }),
                b_int @ (CompareTerm::Int(_) | CompareTerm::BigInt { .. }),
            ) => {
                return compare_term_to_big(a_int)
                    .cmp_signed(&compare_term_to_big(b_int))
                    .cmp(&0);
            }
            (a_int @ (CompareTerm::Int(_) | CompareTerm::BigInt { .. }), CompareTerm::Float(b))
                if !exact =>
            {
                return compare_term_to_big(a_int).cmp_f64(f64::from_bits(*b));
            }
            (CompareTerm::Float(a), b_int @ (CompareTerm::Int(_) | CompareTerm::BigInt { .. }))
                if !exact =>
            {
                return compare_term_to_big(b_int)
                    .cmp_f64(f64::from_bits(*a))
                    .reverse();
            }
            _ => {}
        }
    }

    let rank_a = a.type_rank();
    let rank_b = b.type_rank();
    if rank_a != rank_b {
        return rank_a.cmp(&rank_b);
    }

    match (a, b) {
        (CompareTerm::Nil, CompareTerm::Nil) => Ordering::Equal,
        (CompareTerm::Atom(a), CompareTerm::Atom(b)) => a.cmp(b),
        // Reference words are compared from the last word to the first (Erlang
        // treats them as little-endian limbs), so the low 32 bits of local ref
        // ticks are the most significant half.
        (CompareTerm::Ref(a), CompareTerm::Ref(b)) => {
            let a_low = *a as u32;
            let b_low = *b as u32;
            a_low.cmp(&b_low).then_with(|| (*a >> 32).cmp(&(*b >> 32)))
        }
        (CompareTerm::Pid(a), CompareTerm::Pid(b)) => a.cmp(b),
        (CompareTerm::Fun(a), CompareTerm::Fun(b)) => a.cmp(b),
        (CompareTerm::Pid(_), CompareTerm::ExternalPid)
        | (CompareTerm::Ref(_), CompareTerm::ExternalRef) => Ordering::Less,
        (CompareTerm::ExternalPid, CompareTerm::Pid(_))
        | (CompareTerm::ExternalRef, CompareTerm::Ref(_)) => Ordering::Greater,
        (CompareTerm::ExternalPid, CompareTerm::ExternalPid)
        | (CompareTerm::ExternalRef, CompareTerm::ExternalRef) => Ordering::Equal,
        (CompareTerm::Port(a), CompareTerm::Port(b)) => a.cmp(b),
        (CompareTerm::DistHandle, CompareTerm::DistHandle) => Ordering::Equal,
        (CompareTerm::Binary(a), CompareTerm::Binary(b)) => {
            compare_bits(a, a.len() * 8, b, b.len() * 8)
        }
        (
            CompareTerm::Bitstring {
                bytes: a,
                bits: a_bits,
            },
            CompareTerm::Bitstring {
                bytes: b,
                bits: b_bits,
            },
        ) => compare_bits(a, *a_bits, b, *b_bits),
        (
            CompareTerm::Binary(a),
            CompareTerm::Bitstring {
                bytes: b,
                bits: b_bits,
            },
        ) => compare_bits(a, a.len() * 8, b, *b_bits),
        (
            CompareTerm::Bitstring {
                bytes: a,
                bits: a_bits,
            },
            CompareTerm::Binary(b),
        ) => compare_bits(a, *a_bits, b, b.len() * 8),
        (CompareTerm::Tuple(a), CompareTerm::Tuple(b)) => {
            let ordering = a.len().cmp(&b.len());
            if ordering != Ordering::Equal {
                return ordering;
            }
            for (a, b) in a.iter().zip(b.iter()) {
                let ordering = compare_term_values(a, b, exact);
                if ordering != Ordering::Equal {
                    return ordering;
                }
            }
            Ordering::Equal
        }
        (CompareTerm::List(a_heads, a_tail), CompareTerm::List(b_heads, b_tail)) => {
            compare_cons(a_heads, a_tail, b_heads, b_tail, exact)
        }
        (CompareTerm::Map(a), CompareTerm::Map(b)) => compare_map_entries(a, b, exact),
        (
            CompareTerm::Record { module: a_module, name: a_name, fields: a, .. },
            CompareTerm::Record { module: b_module, name: b_name, fields: b, .. },
        ) => {
            // Records with the same module and name have the same definition
            let values = a.iter().zip(b).map(|((_, a), (_, b))| compare_term_values(a, b, exact));
            (a_module, a_name)
                .cmp(&(b_module, b_name))
                .then_with(|| values.fold(Ordering::Equal, Ordering::then))
        }
        _ => unreachable!("same-rank terms of different shape"),
    }
}

fn read_compare_u16(bytes: &[u8], pos: &mut usize) -> Option<u16> {
    let slice = bytes.get(*pos..*pos + 2)?;
    *pos += 2;
    Some(u16::from_le_bytes([slice[0], slice[1]]))
}

fn read_compare_u64(bytes: &[u8], pos: &mut usize) -> Option<u64> {
    let slice = bytes.get(*pos..*pos + 8)?;
    *pos += 8;
    Some(u64::from_le_bytes(slice.try_into().ok()?))
}

fn parse_compare_term_at(bytes: &[u8], pos: &mut usize, depth: usize) -> Option<CompareTerm> {
    if depth > 8 {
        return None;
    }
    let tag = *bytes.get(*pos)?;
    *pos += 1;
    match tag {
        EXT_DESC_NIL => Some(CompareTerm::Nil),
        EXT_DESC_INT => Some(CompareTerm::Int(read_compare_u64(bytes, pos)? as i64)),
        EXT_DESC_BIGINT => {
            let len = *bytes.get(*pos)? as usize;
            let sign = *bytes.get(*pos + 1)?;
            *pos += 2;
            if len == 0 || len > 32 || sign > 1 {
                return None;
            }
            let raw = bytes.get(*pos..*pos + len)?;
            *pos += len;
            let mut digits = vec![0u32; (len + 3) / 4];
            for (i, &b) in raw.iter().enumerate() {
                digits[i / 4] |= (b as u32) << (8 * (i % 4));
            }
            let digits = normalize(digits);
            if digits.is_empty() || digits.len() > INTN_MAX_IN_LEN {
                return None;
            }
            let neg = sign != 0;
            let big = Big {
                neg,
                mag: digits.clone(),
            };
            if let Some(i) = big.to_i64() {
                Some(CompareTerm::Int(i))
            } else {
                Some(CompareTerm::BigInt { neg, digits })
            }
        }
        EXT_DESC_FLOAT => {
            let bits = read_compare_u64(bytes, pos)?;
            if !f64::from_bits(bits).is_finite() {
                return None;
            }
            Some(CompareTerm::Float(bits))
        }
        EXT_DESC_BINARY => {
            let len = read_compare_u16(bytes, pos)? as usize;
            let data = bytes.get(*pos..*pos + len)?.to_vec();
            *pos += len;
            Some(CompareTerm::Binary(data))
        }
        EXT_DESC_BITSTRING => {
            let trailing = *bytes.get(*pos)? as usize;
            *pos += 1;
            let len = read_compare_u16(bytes, pos)? as usize;
            if !(1..=7).contains(&trailing) || len == 0 || len > 1024 {
                return None;
            }
            let data = bytes.get(*pos..*pos + len)?.to_vec();
            *pos += len;
            Some(CompareTerm::Bitstring {
                bytes: data,
                bits: (len - 1) * 8 + trailing,
            })
        }
        EXT_DESC_TUPLE => {
            let arity = read_compare_u16(bytes, pos)? as usize;
            if arity > 1024 {
                return None;
            }
            let mut items = Vec::with_capacity(arity);
            for _ in 0..arity {
                items.push(parse_compare_term_at(bytes, pos, depth + 1)?);
            }
            Some(CompareTerm::Tuple(items))
        }
        EXT_DESC_LIST => {
            let count = read_compare_u16(bytes, pos)? as usize;
            if count == 0 || count > 256 {
                return None;
            }
            let mut heads = Vec::with_capacity(count);
            for _ in 0..count {
                heads.push(parse_compare_term_at(bytes, pos, depth + 1)?);
            }
            let tail = parse_compare_term_at(bytes, pos, depth + 1)?;
            Some(CompareTerm::List(heads, Box::new(tail)))
        }
        EXT_DESC_MAP => {
            let count = *bytes.get(*pos)? as usize;
            *pos += 1;
            if count > 32 {
                return None;
            }
            let mut entries = Vec::with_capacity(count);
            for _ in 0..count {
                let key = parse_compare_term_at(bytes, pos, depth + 1)?;
                let value = parse_compare_term_at(bytes, pos, depth + 1)?;
                entries.push((key, value));
            }
            Some(CompareTerm::Map(entries))
        }
        COMPARE_DESC_ATOM => {
            let len = read_compare_u16(bytes, pos)? as usize;
            if len > 4095 {
                return None;
            }
            let data = bytes.get(*pos..*pos + len)?.to_vec();
            *pos += len;
            Some(CompareTerm::Atom(data))
        }
        COMPARE_DESC_REF => Some(CompareTerm::Ref(read_compare_u64(bytes, pos)?)),
        COMPARE_DESC_PID => {
            let id = read_compare_u64(bytes, pos)?;
            if id > 0x0FFF_FFFF {
                return None;
            }
            Some(CompareTerm::Pid(id as u32))
        }
        COMPARE_DESC_PORT => {
            let id = read_compare_u64(bytes, pos)?;
            if id > 0x0FFF_FFFF {
                return None;
            }
            Some(CompareTerm::Port(id as u32))
        }
        COMPARE_DESC_DIST_HANDLE => Some(CompareTerm::DistHandle),
        COMPARE_DESC_EXTERNAL_PID => Some(CompareTerm::ExternalPid),
        COMPARE_DESC_EXTERNAL_REF => Some(CompareTerm::ExternalRef),
        COMPARE_DESC_RECORD => {
            let atom = |pos: &mut usize| match parse_compare_term_at(bytes, pos, depth + 1)? {
                CompareTerm::Atom(name) => Some(name),
                _ => None,
            };
            let (module, name) = (atom(pos)?, atom(pos)?);
            let exported = *bytes.get(*pos)? != 0;
            *pos += 1;
            let count = read_compare_u16(bytes, pos)?;
            let mut fields = Vec::new();
            for _ in 0..count {
                fields.push((atom(pos)?, parse_compare_term_at(bytes, pos, depth + 1)?));
            }
            Some(CompareTerm::Record { module, name, exported, fields })
        }
        EXT_DESC_FUN => {
            let arity = *bytes.get(*pos)?;
            *pos += 1;
            Some(CompareTerm::Fun(arity))
        }
        _ => None,
    }
}

/// Parses a descriptor produced by [`encode_compare_desc`].
pub fn parse_compare_desc(bytes: &[u8]) -> Option<CompareTerm> {
    let mut pos = 0;
    let term = parse_compare_term_at(bytes, &mut pos, 0)?;
    if pos == bytes.len() {
        Some(term)
    } else {
        None
    }
}

/// Parses one descriptor from the front of `bytes`, returning it together
/// with the number of bytes consumed.
pub fn parse_compare_desc_prefix(bytes: &[u8]) -> Option<(CompareTerm, usize)> {
    let mut pos = 0;
    let term = parse_compare_term_at(bytes, &mut pos, 0)?;
    Some((term, pos))
}

/// Exception `(class, reason)` returned by crypto shim runners on failure.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoException {
    pub class: CompareTerm,
    pub reason: CompareTerm,
}

/// Parses an Erlang proper string (proper list of `0..=255` integers
/// terminated by `Nil`). Rejects binaries and improper lists.
pub fn parse_proper_string(term: &CompareTerm) -> Option<String> {
    match term {
        CompareTerm::Nil => Some(String::new()),
        CompareTerm::List(heads, tail) if **tail == CompareTerm::Nil => {
            let mut bytes = Vec::with_capacity(heads.len());
            for head in heads {
                match head {
                    CompareTerm::Int(value) if (0..=255).contains(value) => {
                        bytes.push(*value as u8);
                    }
                    _ => return None,
                }
            }
            String::from_utf8(bytes).ok()
        }
        _ => None,
    }
}

/// Asserts `exc` is `error:{expected_tag, {File, Line}, expected_msg}` where
/// `File` is a proper string ending in `"otp_crypto.c"` and `Line > 0`.
pub fn assert_crypto_error_3tuple(
    exc: &CryptoException,
    expected_tag: &str,
    expected_msg: &str,
) {
    assert_eq!(
        exc.class,
        CompareTerm::Atom(b"error".to_vec()),
        "unexpected exception class in {exc:?}"
    );
    let CompareTerm::Tuple(items) = &exc.reason else {
        panic!("expected 3-tuple crypto error reason, got {exc:?}");
    };
    assert_eq!(items.len(), 3, "expected 3-tuple crypto error reason, got {exc:?}");
    assert_eq!(
        items[0],
        CompareTerm::Atom(expected_tag.as_bytes().to_vec()),
        "unexpected crypto error tag in {exc:?}"
    );
    let CompareTerm::Tuple(loc) = &items[1] else {
        panic!("expected {{File, Line}} 2-tuple, got {:?}", items[1]);
    };
    assert_eq!(loc.len(), 2, "expected {{File, Line}} 2-tuple, got {loc:?}");
    let file =
        parse_proper_string(&loc[0]).unwrap_or_else(|| panic!("bad File string: {:?}", loc[0]));
    assert!(
        file.ends_with("otp_crypto.c"),
        "expected File ending in otp_crypto.c, got {file:?}"
    );
    match loc[1] {
        CompareTerm::Int(line) if line > 0 => {}
        ref other => panic!("expected positive Line int, got {other:?}"),
    }
    let msg =
        parse_proper_string(&items[2]).unwrap_or_else(|| panic!("bad Msg string: {:?}", items[2]));
    assert_eq!(msg, expected_msg, "unexpected crypto error message in {exc:?}");
}

/// Asserts `exc` is `error:{expected_tag, expected_msg}` (used by AEAD unknown cipher).
pub fn assert_crypto_error_2tuple(
    exc: &CryptoException,
    expected_tag: &str,
    expected_msg: &str,
) {
    assert_eq!(
        exc.class,
        CompareTerm::Atom(b"error".to_vec()),
        "unexpected exception class in {exc:?}"
    );
    let CompareTerm::Tuple(items) = &exc.reason else {
        panic!("expected 2-tuple crypto error reason, got {exc:?}");
    };
    assert_eq!(items.len(), 2, "expected 2-tuple crypto error reason, got {exc:?}");
    assert_eq!(
        items[0],
        CompareTerm::Atom(expected_tag.as_bytes().to_vec()),
        "unexpected crypto error tag in {exc:?}"
    );
    let msg =
        parse_proper_string(&items[1]).unwrap_or_else(|| panic!("bad Msg string: {:?}", items[1]));
    assert_eq!(msg, expected_msg, "unexpected crypto error message in {exc:?}");
}

/// Asserts `exc` is `error:expected_reason` where `expected_reason` is a bare atom.
pub fn assert_crypto_error_atom(exc: &CryptoException, expected_reason: &str) {
    assert_eq!(
        exc.class,
        CompareTerm::Atom(b"error".to_vec()),
        "unexpected exception class in {exc:?}"
    );
    assert_eq!(
        exc.reason,
        CompareTerm::Atom(expected_reason.as_bytes().to_vec()),
        "unexpected crypto error reason in {exc:?}"
    );
}

/// Encodes a local fun of an unloaded module for comparison and printing paths
/// that only need the fun metadata, without a loaded BEAM module.
pub fn encode_unresolved_fun_desc(
    module: &[u8],
    index: u8,
    arity: u8,
    old_index: u32,
    old_uniq: u32,
    free: &[CompareTerm],
) -> Vec<u8> {
    let mut out = vec![21];
    out.extend_from_slice(&(module.len() as u16).to_le_bytes());
    out.extend_from_slice(module);
    out.push(index);
    out.push(arity);
    out.extend_from_slice(&old_index.to_le_bytes());
    out.extend_from_slice(&old_uniq.to_le_bytes());
    out.extend_from_slice(&(free.len() as u16).to_le_bytes());
    for term in free {
        out.extend_from_slice(&encode_compare_desc(term));
    }
    out
}

pub fn encode_process_ref_desc(ticks: u64, pid: i32) -> Vec<u8> {
    let mut out = vec![22];
    out.extend_from_slice(&ticks.to_le_bytes());
    out.extend_from_slice(&(pid as u32).to_le_bytes());
    out
}

pub fn encode_external_pid_desc(
    local_node: bool,
    pid: u32,
    serial: u32,
    creation: u32,
) -> Vec<u8> {
    let mut out = vec![23, u8::from(local_node)];
    out.extend_from_slice(&pid.to_le_bytes());
    out.extend_from_slice(&serial.to_le_bytes());
    out.extend_from_slice(&creation.to_le_bytes());
    out
}

pub fn encode_external_ref_desc(local_node: bool, creation: u32, words: &[u32]) -> Vec<u8> {
    let mut out = vec![24, u8::from(local_node), words.len() as u8];
    out.extend_from_slice(&creation.to_le_bytes());
    for word in words {
        out.extend_from_slice(&word.to_le_bytes());
    }
    out
}

pub fn encode_external_port_desc(local_node: bool, number: u64, creation: u32) -> Vec<u8> {
    let mut out = vec![25, u8::from(local_node)];
    out.extend_from_slice(&number.to_le_bytes());
    out.extend_from_slice(&creation.to_le_bytes());
    out
}

pub fn encode_resource_ref_desc(size: u16, fill: u8) -> Vec<u8> {
    let mut out = vec![26];
    out.extend_from_slice(&size.to_le_bytes());
    out.push(fill);
    out
}

/// Encodes a term in the descriptor format consumed by the comparison shim.
pub fn encode_compare_desc(term: &CompareTerm) -> Vec<u8> {
    let mut out = Vec::new();
    encode_compare_term(term, &mut out);
    out
}

fn encode_compare_term(term: &CompareTerm, out: &mut Vec<u8>) {
    match term {
        CompareTerm::Nil => out.push(EXT_DESC_NIL),
        CompareTerm::Int(value) => {
            out.push(EXT_DESC_INT);
            out.extend_from_slice(&value.to_le_bytes());
        }
        CompareTerm::BigInt { neg, digits } => {
            let mut bytes = Vec::with_capacity(digits.len() * 4);
            for &d in digits {
                bytes.extend_from_slice(&d.to_le_bytes());
            }
            while bytes.len() > 1 && bytes.last() == Some(&0) {
                bytes.pop();
            }
            debug_assert!(!bytes.is_empty() && bytes.len() <= 32);
            out.push(EXT_DESC_BIGINT);
            out.push(bytes.len() as u8);
            out.push(u8::from(*neg));
            out.extend_from_slice(&bytes);
        }
        CompareTerm::Float(bits) => {
            out.push(EXT_DESC_FLOAT);
            out.extend_from_slice(&bits.to_le_bytes());
        }
        CompareTerm::Binary(bytes) => {
            debug_assert!(bytes.len() <= 65535);
            out.push(EXT_DESC_BINARY);
            out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
            out.extend_from_slice(bytes);
        }
        CompareTerm::Bitstring { bytes, bits } => {
            let trailing = bits % 8;
            debug_assert!(trailing != 0 && !bytes.is_empty() && bytes.len() <= 1024);
            out.push(EXT_DESC_BITSTRING);
            out.push(trailing as u8);
            out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
            out.extend_from_slice(bytes);
        }
        CompareTerm::Tuple(items) => {
            debug_assert!(items.len() <= 1024);
            out.push(EXT_DESC_TUPLE);
            out.extend_from_slice(&(items.len() as u16).to_le_bytes());
            for item in items {
                encode_compare_term(item, out);
            }
        }
        CompareTerm::List(heads, tail) => {
            debug_assert!(!heads.is_empty() && heads.len() <= 4096);
            out.push(EXT_DESC_LIST);
            out.extend_from_slice(&(heads.len() as u16).to_le_bytes());
            for head in heads {
                encode_compare_term(head, out);
            }
            encode_compare_term(tail, out);
        }
        CompareTerm::Map(entries) => {
            debug_assert!(entries.len() <= 32);
            out.push(EXT_DESC_MAP);
            out.push(entries.len() as u8);
            for (key, value) in entries {
                encode_compare_term(key, out);
                encode_compare_term(value, out);
            }
        }
        CompareTerm::Atom(bytes) => {
            debug_assert!(bytes.len() <= 4095);
            out.push(COMPARE_DESC_ATOM);
            out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
            out.extend_from_slice(bytes);
        }
        CompareTerm::Ref(ticks) => {
            out.push(COMPARE_DESC_REF);
            out.extend_from_slice(&ticks.to_le_bytes());
        }
        CompareTerm::Pid(id) => {
            debug_assert!(*id <= 0x0FFF_FFFF);
            out.push(COMPARE_DESC_PID);
            out.extend_from_slice(&(*id as u64).to_le_bytes());
        }
        CompareTerm::Port(id) => {
            debug_assert!(*id <= 0x0FFF_FFFF);
            out.push(COMPARE_DESC_PORT);
            out.extend_from_slice(&(*id as u64).to_le_bytes());
        }
        CompareTerm::DistHandle => out.push(COMPARE_DESC_DIST_HANDLE),
        CompareTerm::ExternalPid => out.push(COMPARE_DESC_EXTERNAL_PID),
        CompareTerm::ExternalRef => out.push(COMPARE_DESC_EXTERNAL_REF),
        CompareTerm::Fun(arity) => {
            out.push(EXT_DESC_FUN);
            out.push(*arity);
        }
        CompareTerm::Record { .. } => unreachable!("needs a module with its definition"),
    }
}

fn gen_compare_atom(g: &mut Source) -> CompareTerm {
    let bytes = match g.index(5) {
        0 => b"".to_vec(),
        1 => (*g.pick(&[
            &b"a"[..],
            &b"b"[..],
            &b"aa"[..],
            &b"ab"[..],
            &b"true"[..],
            &b"false"[..],
        ]))
        .to_vec(),
        2 => {
            let len = g.int(0usize..=4);
            draw_bytes(g, len)
        }
        _ => {
            let len = g.int(0usize..=16);
            draw_bytes(g, len)
        }
    };
    CompareTerm::Atom(bytes)
}

fn gen_compare_bigint(g: &mut Source) -> CompareTerm {
    let neg = g.bool();
    let limbs = match g.index(5) {
        0 => 2,
        1 => 3,
        2 => 4,
        3 => 8,
        _ => g.int(2usize..=8),
    };
    let mut digits = match g.index(5) {
        0 => {
            // Near 2^63 / 2^64 (float-equal boundaries).
            let mut d = vec![0u32; limbs];
            d[limbs - 1] = 1u32 << g.int(0u32..=31);
            if g.bool_with(0.5) {
                d[0] |= 1;
            }
            d
        }
        1 => vec![u32::MAX; limbs],
        _ => {
            let mut d: Vec<u32> = (0..limbs).map(|_| g.int(0u32..=u32::MAX)).collect();
            if d[limbs - 1] == 0 {
                d[limbs - 1] = 1;
            }
            d
        }
    };
    digits = normalize(digits);
    let big = Big {
        neg,
        mag: digits.clone(),
    };
    if let Some(i) = big.to_i64() {
        CompareTerm::Int(i)
    } else {
        CompareTerm::BigInt { neg, digits }
    }
}

fn gen_compare_leaf(g: &mut Source) -> CompareTerm {
    match g.index(10) {
        9 => gen_compare_bigint(g),
        0 => {
            let value = match g.index(6) {
                0 => *g.pick(&[
                    0i64,
                    1,
                    -1,
                    127,
                    128,
                    -128,
                    -129,
                    (1i64 << 60) - 1,
                    -(1i64 << 60),
                    1i64 << 60,
                    -(1i64 << 60) - 1,
                    i64::MAX,
                    i64::MIN,
                ]),
                1 => g.int(-1000i64..=1000),
                2 => g.int(i32::MIN as i64..=i32::MAX as i64),
                3 => *g.pick(&[i64::MIN, i64::MAX, -(1i64 << 60), (1i64 << 60) - 1]),
                _ => draw_u64(g) as i64,
            };
            CompareTerm::Int(value)
        }
        1 => {
            let bits = match g.index(5) {
                0 => *g.pick(&[
                    0.0f64.to_bits(),
                    (-0.0f64).to_bits(),
                    0.5f64.to_bits(),
                    1.0f64.to_bits(),
                    (-1.5f64).to_bits(),
                    1e300f64.to_bits(),
                    (-1e300f64).to_bits(),
                    f64::MIN_POSITIVE.to_bits(),
                ]),
                1 => ((g.int(-100_000i32..=100_000) as f64) / 100.0).to_bits(),
                _ => draw_finite_float_bits(g),
            };
            CompareTerm::Float(bits)
        }
        2 => gen_compare_atom(g),
        3 => CompareTerm::Ref(draw_u64(g)),
        4 => CompareTerm::Pid(g.int(0u32..=0x0FFF_FFFF)),
        5 => CompareTerm::Port(g.int(0u32..=0x0FFF_FFFF)),
        6 => {
            let len = match g.index(5) {
                0 => 0,
                1 => g.int(0usize..=8),
                2 => g.int(0usize..=63),
                3 => g.int(0usize..=256),
                _ => *g.pick(&[
                    0usize, 1, 2, 7, 8, 16, 31, 32, 63, 64, 65, 127, 128, 255, 256, 512, 1024,
                ]),
            };
            CompareTerm::Binary(draw_bytes(g, len))
        }
        _ => {
            let (len, trailing) = match g.index(5) {
                0 => (1, *g.pick(&[1usize, 2, 7])),
                1 => (g.int(1usize..=8), g.int(1usize..=7)),
                2 => (g.int(1usize..=32), g.int(1usize..=7)),
                3 => (g.int(1usize..=256), g.int(1usize..=7)),
                _ => (*g.pick(&[1usize, 2, 8, 16, 63, 64, 65, 128, 256, 512, 1024]), *g.pick(&[1usize, 3, 7])),
            };
            CompareTerm::Bitstring {
                bytes: draw_bytes(g, len),
                bits: (len - 1) * 8 + trailing,
            }
        }
    }
}

fn gen_compare_map(g: &mut Source, depth: usize) -> CompareTerm {
    let count = g.int(0usize..=3);
    let mut keys: Vec<CompareTerm> = match g.index(5) {
        0 => {
            let base = *g.pick(&[-2i64, 0, 1, 1000, i64::MAX - 8]);
            (0..count)
                .map(|i| CompareTerm::Int(base + i as i64))
                .collect()
        }
        1 => {
            let base = *g.pick(&[0.0f64, 0.5, 1.0, -1.5]);
            (0..count)
                .map(|i| CompareTerm::Float((base + i as f64).to_bits()))
                .collect()
        }
        2 => {
            let pool: [&[u8]; 6] = [b"", b"a", b"aa", b"ab", b"b", b"hello"];
            (0..count)
                .map(|i| CompareTerm::Atom(pool[i].to_vec()))
                .collect()
        }
        3 => {
            let mut pool = vec![
                CompareTerm::Int(-1),
                CompareTerm::Int(0),
                CompareTerm::Int(1),
                CompareTerm::Float(0.0f64.to_bits()),
                CompareTerm::Float(1.0f64.to_bits()),
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Atom(b"b".to_vec()),
            ];
            pool.truncate(count);
            pool
        }
        _ => {
            let pool = vec![
                CompareTerm::Int(-1),
                CompareTerm::Float((-0.0f64).to_bits()),
                CompareTerm::Float(0.0f64.to_bits()),
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Ref(0x0123_4567_89AB_CDEF),
                CompareTerm::Port(1),
                CompareTerm::Pid(2),
                CompareTerm::Tuple(vec![CompareTerm::Int(0)]),
                CompareTerm::Map(vec![]),
                CompareTerm::List(vec![CompareTerm::Int(0)], Box::new(CompareTerm::Nil)),
                CompareTerm::Binary(vec![0]),
            ];
            if count == 0 {
                Vec::new()
            } else {
                let start = g.int(0usize..=pool.len() - count);
                pool[start..start + count].to_vec()
            }
        }
    };
    keys.truncate(count);
    let entries = keys
        .into_iter()
        .map(|key| {
            let value = gen_compare_term(g, depth + 1);
            (key, value)
        })
        .collect();
    CompareTerm::Map(entries)
}

fn gen_compare_term(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 3 || g.bool_with(0.45) {
        return gen_compare_leaf(g);
    }
    match g.index(5) {
        0 => {
            let arity = match g.index(4) {
                0 => 0,
                1 => g.int(0usize..=4),
                _ => *g.pick(&[0usize, 1, 2, 3]),
            };
            CompareTerm::Tuple((0..arity).map(|_| gen_compare_term(g, depth + 1)).collect())
        }
        1 => {
            let count = 1 + g.int(0usize..=3);
            let heads = (0..count).map(|_| gen_compare_term(g, depth + 1)).collect();
            let tail = if g.bool_with(0.7) {
                CompareTerm::Nil
            } else {
                gen_compare_term(g, depth + 1)
            };
            CompareTerm::List(heads, Box::new(tail))
        }
        2 => gen_compare_map(g, depth),
        _ => gen_compare_leaf(g),
    }
}

fn perturb_compare_leaf(g: &mut Source, term: &CompareTerm) -> CompareTerm {
    match term {
        // Close to the integer, or equal to it
        CompareTerm::Int(value) if g.bool_with(0.3) => {
            let bits = (*value as f64).to_bits();
            CompareTerm::Float(match g.index(4) {
                0 if *value != 0 => bits - 1,
                1 => bits + 1,
                _ => bits,
            })
        }
        CompareTerm::Int(value) => CompareTerm::Int(match g.index(6) {
            0 => value.wrapping_add(1),
            1 => value.wrapping_sub(1),
            2 => 0,
            3 => i64::MAX,
            4 => i64::MIN,
            _ => g.int(i64::MIN..=i64::MAX),
        }),
        CompareTerm::Float(bits) => {
            let value = f64::from_bits(*bits);
            if g.bool_with(0.3) {
                return CompareTerm::Int((value as i64).saturating_add(g.int(-1i64..=1)));
            }
            CompareTerm::Float(match g.index(6) {
                0 => *bits,
                5 => (-value).to_bits(),
                1 => (value + 1.0).to_bits(),
                2 => (value - 1.0).to_bits(),
                3 => 0.0f64.to_bits(),
                _ => draw_finite_float_bits(g),
            })
        }
        CompareTerm::Atom(bytes) => {
            let mut bytes = bytes.clone();
            match g.index(4) {
                0 => {
                    if !bytes.is_empty() {
                        bytes.pop();
                    }
                }
                1 => {
                    if bytes.len() < 4095 {
                        bytes.push(g.int(1u8..=255));
                    }
                }
                2 => {
                    if !bytes.is_empty() {
                        let i = g.int(0usize..bytes.len());
                        bytes[i] ^= g.int(1u8..=255);
                    }
                }
                _ => {}
            }
            CompareTerm::Atom(bytes)
        }
        CompareTerm::Ref(ticks) => CompareTerm::Ref(match g.index(3) {
            0 => ticks.wrapping_add(1),
            1 => ticks.wrapping_sub(1),
            _ => draw_u64(g),
        }),
        CompareTerm::Pid(id) => CompareTerm::Pid(match g.index(3) {
            0 => id.wrapping_add(1) & 0x0FFF_FFFF,
            1 => id.wrapping_sub(1) & 0x0FFF_FFFF,
            _ => g.int(0u32..=0x0FFF_FFFF),
        }),
        CompareTerm::Port(id) => CompareTerm::Port(match g.index(3) {
            0 => id.wrapping_add(1) & 0x0FFF_FFFF,
            1 => id.wrapping_sub(1) & 0x0FFF_FFFF,
            _ => g.int(0u32..=0x0FFF_FFFF),
        }),
        CompareTerm::Binary(bytes) => {
            let mut bytes = bytes.clone();
            match g.index(4) {
                0 => {
                    if !bytes.is_empty() {
                        let i = g.int(0usize..bytes.len());
                        bytes[i] ^= 1 << g.int(0u8..=7);
                    }
                }
                1 => {
                    if bytes.len() < 1024 {
                        bytes.push(g.int(0u8..=255));
                    }
                }
                2 => {
                    bytes.pop();
                }
                _ => {}
            }
            CompareTerm::Binary(bytes)
        }
        CompareTerm::Bitstring { bytes, bits } => {
            let mut bytes = bytes.clone();
            let mut bits = *bits;
            match g.index(4) {
                0 => {
                    if !bytes.is_empty() {
                        let i = g.int(0usize..bytes.len());
                        bytes[i] ^= 1 << g.int(0u8..=7);
                    }
                }
                1 => {
                    if let Some(last) = bytes.last_mut() {
                        *last ^= 1 << g.int(0u8..=7);
                    }
                }
                2 => {
                    if bits > 9 {
                        bits -= 8;
                        bytes.pop();
                    }
                }
                _ => {
                    if bytes.len() < 1024 {
                        bits += 8;
                        bytes.push(g.int(0u8..=255));
                    }
                }
            }
            CompareTerm::Bitstring { bytes, bits }
        }
        _ => term.clone(),
    }
}

fn mutate_compare_term(g: &mut Source, term: &CompareTerm) -> CompareTerm {
    if g.bool_with(0.4) {
        return gen_compare_term(g, 0);
    }
    match term {
        CompareTerm::Tuple(items) => {
            let mut items = items.clone();
            match g.index(3) {
                0 if !items.is_empty() => {
                    let i = g.int(0usize..items.len());
                    items[i] = mutate_compare_term(g, &items[i]);
                }
                1 if items.len() < 4 => items.push(gen_compare_leaf(g)),
                2 if !items.is_empty() => {
                    items.pop();
                }
                _ => {}
            }
            CompareTerm::Tuple(items)
        }
        CompareTerm::List(heads, tail) => {
            let mut heads = heads.clone();
            let mut tail = (**tail).clone();
            match g.index(3) {
                0 if !heads.is_empty() => {
                    let i = g.int(0usize..heads.len());
                    heads[i] = mutate_compare_term(g, &heads[i]);
                }
                1 if heads.len() < 4 => heads.push(gen_compare_leaf(g)),
                _ if heads.len() > 1 => {
                    heads.pop();
                }
                _ => tail = mutate_compare_term(g, &tail),
            }
            CompareTerm::List(heads, Box::new(tail))
        }
        CompareTerm::Map(entries) => {
            let mut entries = entries.clone();
            if entries.is_empty() {
                return gen_compare_leaf(g);
            }
            match g.index(4) {
                0 => {
                    let i = g.int(0usize..entries.len());
                    entries[i].1 = mutate_compare_term(g, &entries[i].1);
                }
                1 if entries.len() > 1 => {
                    entries.pop();
                }
                2 => {
                    // An early value and the last key, that must stay the largest
                    entries[0].1 = mutate_compare_term(g, &entries[0].1);
                    entries.last_mut().unwrap().0 = CompareTerm::Binary(vec![0, 0]);
                }
                _ => {}
            }
            CompareTerm::Map(entries)
        }
        _ => perturb_compare_leaf(g, term),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TermCompareCase {
    pub a: Vec<u8>,
    pub b: Vec<u8>,
}

impl TermCompareCase {
    pub fn size(&self) -> u64 {
        (self.a.len() + self.b.len()) as u64
    }
}

#[ephyra::generator]
pub fn term_compare_case_support(case: &TermCompareCase) -> bool {
    case.a.len() <= 4096
        && case.b.len() <= 4096
        && parse_compare_desc(&case.a).is_some()
        && parse_compare_desc(&case.b).is_some()
}

pub fn term_compare_case_metrics(case: &TermCompareCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_term_compare_case(case: &TermCompareCase) -> Vec<TermCompareCase> {
    let mut out = Vec::new();
    let candidates = [
        (CompareTerm::Nil, CompareTerm::Nil),
        (CompareTerm::Int(0), CompareTerm::Int(0)),
        (CompareTerm::Int(0), CompareTerm::Int(1)),
        (CompareTerm::Int(0), CompareTerm::Float(0.0f64.to_bits())),
        (
            CompareTerm::List(vec![CompareTerm::Int(0)], Box::new(CompareTerm::Nil)),
            CompareTerm::Nil,
        ),
    ];
    for (a, b) in candidates {
        let mut a_desc = Vec::new();
        let mut b_desc = Vec::new();
        encode_compare_term(&a, &mut a_desc);
        encode_compare_term(&b, &mut b_desc);
        if a_desc.len() + b_desc.len() < case.a.len() + case.b.len() {
            out.push(TermCompareCase {
                a: a_desc,
                b: b_desc,
            });
        }
    }
    out
}

#[ephyra::generator(
    term_compare_case_support,
    metrics = term_compare_case_metrics
)]
pub fn term_compare_cases() -> impl Gen<Value = TermCompareCase> {
    (|g: &mut Source| {
        let a = gen_compare_term(g, 0);
        let b = match g.index(4) {
            0 => a.clone(),
            1 | 2 => mutate_compare_term(g, &a),
            _ => gen_compare_term(g, 0),
        };
        let mut a_desc = Vec::new();
        let mut b_desc = Vec::new();
        encode_compare_term(&a, &mut a_desc);
        encode_compare_term(&b, &mut b_desc);
        TermCompareCase {
            a: a_desc,
            b: b_desc,
        }
    })
    .with_shrink(shrink_term_compare_case)
}

#[ephyra::generator]
pub fn generated_term_support(_term: &CompareTerm) -> bool {
    true
}

#[ephyra::shrinker]
fn shrink_generated_term(term: &CompareTerm) -> Vec<CompareTerm> {
    let mut candidates = Vec::new();
    for candidate in [CompareTerm::Nil, CompareTerm::Int(0)] {
        if encode_compare_desc(&candidate).len() < encode_compare_desc(term).len() {
            candidates.push(candidate);
        }
    }
    candidates
}

/// Generator of single descriptor terms, for suites that operate on one term
/// at a time (copying, estimating, converting).
#[ephyra::generator(generated_term_support)]
pub fn generated_terms() -> impl Gen<Value = CompareTerm> {
    (|g: &mut Source| gen_compare_term(g, 0)).with_shrink(shrink_generated_term)
}

/// Heap word accounting model for a descriptor term on targets with the given
/// term width (4 or 8 bytes).
pub fn compare_term_heap_words(term: &CompareTerm, term_bytes: usize) -> u64 {
    fn binary_words(len: usize, term_bytes: usize) -> u64 {
        let refc_min = if term_bytes == 8 { 64 } else { 32 };
        if len >= refc_min {
            6
        } else {
            ((len + term_bytes - 1) / term_bytes + 2) as u64
        }
    }
    match term {
        CompareTerm::Nil
        | CompareTerm::Atom(_)
        | CompareTerm::Pid(_)
        | CompareTerm::Port(_) => 0,
        CompareTerm::DistHandle => 2,
        CompareTerm::ExternalPid => {
            if term_bytes == 8 {
                3
            } else {
                5
            }
        }
        CompareTerm::ExternalRef => {
            if term_bytes == 8 {
                4
            } else {
                6
            }
        }
        CompareTerm::Int(value) => {
            if term_bytes == 8 {
                if (-(1i64 << 59)..(1i64 << 59)).contains(value) {
                    0
                } else {
                    2
                }
            } else if (-(1i64 << 27)..(1i64 << 27)).contains(value) {
                0
            } else if (i32::MIN as i64..=i32::MAX as i64).contains(value) {
                2
            } else {
                3
            }
        }
        CompareTerm::BigInt { digits, .. } => compare_bigint_heap_words(digits.len(), term_bytes),
        CompareTerm::Float(_) => {
            if term_bytes == 8 {
                2
            } else {
                3
            }
        }
        CompareTerm::Ref(_) => {
            if term_bytes == 8 {
                2
            } else {
                3
            }
        }
        CompareTerm::Fun(_) => 4,
        CompareTerm::Binary(bytes) => binary_words(bytes.len(), term_bytes),
        CompareTerm::Bitstring { bytes, .. } => 4 + binary_words(bytes.len(), term_bytes),
        CompareTerm::Tuple(items) => {
            items.len() as u64
                + 1
                + items
                    .iter()
                    .map(|item| compare_term_heap_words(item, term_bytes))
                    .sum::<u64>()
        }
        CompareTerm::List(heads, tail) => {
            2 * heads.len() as u64
                + heads
                    .iter()
                    .map(|head| compare_term_heap_words(head, term_bytes))
                    .sum::<u64>()
                + compare_term_heap_words(tail, term_bytes)
        }
        CompareTerm::Map(entries) => {
            3 + 2 * entries.len() as u64
                + entries
                    .iter()
                    .map(|(key, value)| {
                        compare_term_heap_words(key, term_bytes)
                            + compare_term_heap_words(value, term_bytes)
                    })
                    .sum::<u64>()
        }
        CompareTerm::Record { .. } => unreachable!("not in a descriptor"),
    }
}

/// Number of non-const refc binary boxed terms a descriptor term creates on a
/// target with the given term width.
pub fn compare_term_refc_count(term: &CompareTerm, term_bytes: usize) -> u64 {
    fn binary_refc(len: usize, term_bytes: usize) -> u64 {
        let refc_min = if term_bytes == 8 { 64 } else { 32 };
        if len >= refc_min {
            1
        } else {
            0
        }
    }
    match term {
        CompareTerm::Binary(bytes) => binary_refc(bytes.len(), term_bytes),
        CompareTerm::Bitstring { bytes, .. } => binary_refc(bytes.len(), term_bytes),
        CompareTerm::Tuple(items) => items
            .iter()
            .map(|item| compare_term_refc_count(item, term_bytes))
            .sum(),
        CompareTerm::List(heads, tail) => {
            heads
                .iter()
                .map(|head| compare_term_refc_count(head, term_bytes))
                .sum::<u64>()
                + compare_term_refc_count(tail, term_bytes)
        }
        CompareTerm::Map(entries) => entries
            .iter()
            .map(|(key, value)| {
                compare_term_refc_count(key, term_bytes)
                    + compare_term_refc_count(value, term_bytes)
            })
            .sum(),
        _ => 0,
    }
}

/// Total byte length of non-const refc binary payloads in a descriptor term
/// on targets with the given term width.
pub fn compare_term_refc_bytes(term: &CompareTerm, term_bytes: usize) -> u64 {
    fn binary_bytes(len: usize, term_bytes: usize) -> u64 {
        let refc_min = if term_bytes == 8 { 64 } else { 32 };
        if len >= refc_min {
            len as u64
        } else {
            0
        }
    }
    match term {
        CompareTerm::Binary(bytes) => binary_bytes(bytes.len(), term_bytes),
        CompareTerm::Bitstring { bytes, .. } => binary_bytes(bytes.len(), term_bytes),
        CompareTerm::Tuple(items) => items
            .iter()
            .map(|item| compare_term_refc_bytes(item, term_bytes))
            .sum(),
        CompareTerm::List(heads, tail) => {
            heads
                .iter()
                .map(|head| compare_term_refc_bytes(head, term_bytes))
                .sum::<u64>()
                + compare_term_refc_bytes(tail, term_bytes)
        }
        CompareTerm::Map(entries) => entries
            .iter()
            .map(|(key, value)| {
                compare_term_refc_bytes(key, term_bytes)
                    + compare_term_refc_bytes(value, term_bytes)
            })
            .sum(),
        _ => 0,
    }
}

/// Whether refc binary classification (count and total bytes) of a descriptor
/// term is identical on 32-bit and 64-bit term targets.
pub fn compare_term_refc_width_independent(term: &CompareTerm) -> bool {
    compare_term_refc_count(term, 4) == compare_term_refc_count(term, 8)
        && compare_term_refc_bytes(term, 4) == compare_term_refc_bytes(term, 8)
}

/// Heap words saved by copy GC canonicalizing empty tuples (including the
/// implicit keys tuple of an empty map) to the global empty tuple.
pub fn compare_term_empty_tuple_savings(term: &CompareTerm) -> u64 {
    match term {
        CompareTerm::Tuple(items) => {
            if items.is_empty() {
                1
            } else {
                items
                    .iter()
                    .map(compare_term_empty_tuple_savings)
                    .sum()
            }
        }
        CompareTerm::List(heads, tail) => {
            heads
                .iter()
                .map(compare_term_empty_tuple_savings)
                .sum::<u64>()
                + compare_term_empty_tuple_savings(tail)
        }
        CompareTerm::Map(entries) => {
            let empty_keys = if entries.is_empty() { 1 } else { 0 };
            empty_keys
                + entries
                    .iter()
                    .map(|(key, value)| {
                        compare_term_empty_tuple_savings(key)
                            + compare_term_empty_tuple_savings(value)
                    })
                    .sum::<u64>()
        }
        _ => 0,
    }
}

fn compare_term_platform_independent(term: &CompareTerm) -> bool {
    match term {
        CompareTerm::Nil
        | CompareTerm::Atom(_)
        | CompareTerm::Fun(_)
        | CompareTerm::Pid(_)
        | CompareTerm::Port(_)
        | CompareTerm::DistHandle => true,
        CompareTerm::Int(_) | CompareTerm::BigInt { .. } => {
            compare_term_heap_words(term, 4) == compare_term_heap_words(term, 8)
        }
        CompareTerm::Float(_)
        | CompareTerm::Ref(_)
        | CompareTerm::ExternalPid
        | CompareTerm::ExternalRef => false,
        CompareTerm::Binary(_) | CompareTerm::Bitstring { .. } => {
            compare_term_heap_words(term, 4) == compare_term_heap_words(term, 8)
                && compare_term_refc_count(term, 4) == compare_term_refc_count(term, 8)
        }
        CompareTerm::Tuple(items) => items.iter().all(compare_term_platform_independent),
        CompareTerm::List(heads, tail) => {
            heads.iter().all(compare_term_platform_independent)
                && compare_term_platform_independent(tail)
        }
        CompareTerm::Map(entries) => entries.iter().all(|(key, value)| {
            compare_term_platform_independent(key) && compare_term_platform_independent(value)
        }),
        CompareTerm::Record { .. } => unreachable!("not in a descriptor"),
    }
}

// ---------------------------------------------------------------------------
// GC / heap growth-shrink / term_reuse_binary
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GcOpSpec {
    pub mode: u8,
    pub size: u64,
}

/// Generated operation sequence for memory_ensure_free_with_roots with a
/// root set and unrooted garbage terms.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GcCase {
    pub strategy: u8,
    pub has_min_heap_size: bool,
    pub min_heap_size: u64,
    pub has_max_heap_size: bool,
    pub max_heap_size: u64,
    pub roots: Vec<Vec<u8>>,
    pub garbage: Vec<Vec<u8>>,
    pub ops: Vec<GcOpSpec>,
}

impl GcCase {
    pub fn size(&self) -> u64 {
        (self.roots.iter().map(Vec::len).sum::<usize>()
            + self.garbage.iter().map(Vec::len).sum::<usize>()
            + self.ops.len() * 9) as u64
    }
}

#[ephyra::generator]
pub fn gc_case_support(case: &GcCase) -> bool {
    case.strategy <= 2
        && case.min_heap_size <= 20_000
        && case.max_heap_size <= 20_000
        && !case.roots.is_empty()
        && case.roots.len() <= 8
        && case.roots.iter().all(|desc| {
            desc.len() <= 512 && parse_compare_desc(desc).is_some()
        })
        && case.garbage.len() <= 8
        && case.garbage.iter().all(|desc| {
            desc.len() <= 512 && parse_compare_desc(desc).is_some()
        })
        && !case.ops.is_empty()
        && case.ops.len() <= 8
        && case
            .ops
            .iter()
            .all(|op| op.mode <= 3 && op.size <= 20_000)
}

pub fn gc_case_metrics(case: &GcCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("roots", case.roots.len() as f64),
        ("garbage", case.garbage.len() as f64),
        ("ops", case.ops.len() as f64),
        ("strategy", case.strategy as f64),
    ]
}

fn gc_case_trivial() -> GcCase {
    let root = encode_compare_desc(&CompareTerm::Tuple(vec![CompareTerm::Nil]));
    GcCase {
        strategy: 1,
        has_min_heap_size: false,
        min_heap_size: 0,
        has_max_heap_size: false,
        max_heap_size: 0,
        roots: vec![root],
        garbage: Vec::new(),
        ops: vec![GcOpSpec { mode: 2, size: 0 }],
    }
}

#[ephyra::shrinker]
fn shrink_gc_case(case: &GcCase) -> Vec<GcCase> {
    let mut out = Vec::new();
    let minimal = gc_case_trivial();
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    if case.ops.len() > 1 {
        let mut shorter = case.clone();
        shorter.ops.truncate(case.ops.len() / 2);
        if !shorter.ops.is_empty() && shorter.size() < case.size() {
            out.push(shorter);
        }
    }
    out
}

fn encode_gc_op(out: &mut Vec<u8>, op: GcOpSpec) {
    out.push(op.mode);
    out.extend_from_slice(&op.size.to_le_bytes());
}

pub fn encode_gc_case(case: &GcCase) -> Vec<u8> {
    let mut out = Vec::new();
    out.push(case.strategy);
    out.push(
        (u8::from(case.has_min_heap_size))
            | (u8::from(case.has_max_heap_size) << 1),
    );
    out.extend_from_slice(&case.min_heap_size.to_le_bytes());
    out.extend_from_slice(&case.max_heap_size.to_le_bytes());
    out.extend_from_slice(&(case.roots.len() as u32).to_le_bytes());
    for root in &case.roots {
        out.extend_from_slice(&(root.len() as u32).to_le_bytes());
        out.extend_from_slice(root);
    }
    out.extend_from_slice(&(case.garbage.len() as u32).to_le_bytes());
    for garbage in &case.garbage {
        out.extend_from_slice(&(garbage.len() as u32).to_le_bytes());
        out.extend_from_slice(garbage);
    }
    out.extend_from_slice(&(case.ops.len() as u32).to_le_bytes());
    for &op in &case.ops {
        encode_gc_op(&mut out, op);
    }
    out
}

pub fn gc_case_target_safe(case: &GcCase) -> bool {
    let root_safe = case.roots.iter().all(|desc| {
        parse_compare_desc(desc)
            .map(|term| compare_term_platform_independent(&term))
            .unwrap_or(false)
    });
    let garbage_safe = case.garbage.iter().all(|desc| {
        parse_compare_desc(desc)
            .map(|term| compare_term_platform_independent(&term))
            .unwrap_or(false)
    });
    root_safe && garbage_safe
}

fn gc_descriptor_for(term: CompareTerm, wrap: bool) -> Vec<u8> {
    let term = if wrap {
        CompareTerm::Tuple(vec![term])
    } else {
        term
    };
    let desc = encode_compare_desc(&term);
    if desc.len() <= 512 {
        desc
    } else {
        encode_compare_desc(&if wrap {
            CompareTerm::Tuple(vec![CompareTerm::Nil])
        } else {
            CompareTerm::Nil
        })
    }
}

fn gen_gc_term(g: &mut Source) -> CompareTerm {
    if g.index(4) == 0 {
        let len = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            2 => *g.pick(&[16usize, 31, 32, 33, 64]),
            3 => *g.pick(&[64usize, 65, 80, 128]),
            _ => g.int(0usize..=128),
        };
        CompareTerm::Binary(draw_bytes(g, len))
    } else {
        gen_compare_term(g, 0)
    }
}

#[ephyra::generator(gc_case_support, metrics = gc_case_metrics)]
pub fn gc_cases() -> impl Gen<Value = GcCase> {
    (|g: &mut Source| {
        let strategy = g.index(3) as u8;
        let fib_large = strategy == 2 && g.bool_with(0.3);
        let has_min_heap_size = if fib_large {
            g.bool_with(0.5)
        } else {
            g.bool_with(0.25)
        };
        let min_heap_size = if has_min_heap_size {
            if fib_large {
                g.int(10_500u64..=16_000)
            } else {
                g.int(0u64..=512)
            }
        } else {
            0
        };
        let has_max_heap_size = if fib_large {
            g.bool_with(0.2)
        } else {
            g.bool_with(0.15)
        };
        let max_heap_size = if has_max_heap_size {
            if fib_large {
                g.int(16_000u64..=20_000)
            } else {
                match g.index(3) {
                    0 => g.int(0u64..=64),
                    1 => g.int(64u64..=512),
                    _ => g.int(512u64..=4096),
                }
            }
        } else {
            0
        };
        let root_count = 1 + g.int(0usize..=2);
        let roots = (0..root_count)
            .map(|_| {
                let term = gen_gc_term(g);
                gc_descriptor_for(term, true)
            })
            .collect();
        let garbage_count = g.int(0usize..=3);
        let garbage = (0..garbage_count)
            .map(|_| {
                let term = if g.bool_with(0.5) {
                    let len = *g.pick(&[64usize, 80, 128]);
                    CompareTerm::Binary(draw_bytes(g, len))
                } else {
                    gen_gc_term(g)
                };
                gc_descriptor_for(term, false)
            })
            .collect();
        let op_count = if fib_large {
            2 + g.int(0usize..=2)
        } else {
            1 + g.int(0usize..=3)
        };
        let ops = (0..op_count)
            .map(|i| {
                if fib_large && i == 0 && !has_min_heap_size {
                    return GcOpSpec {
                        mode: 1,
                        size: g.int(10_500u64..=16_000),
                    };
                }
                if fib_large && i == 1 {
                    return GcOpSpec {
                        mode: 1,
                        size: g.int(0u64..=64),
                    };
                }
                let mode = match g.index(4) {
                    0 => 1,
                    1 => 0,
                    2 => 2,
                    _ => 3,
                };
                let size = match g.index(6) {
                    0 => 0,
                    1 => g.int(1u64..=32),
                    2 => g.int(0u64..=256),
                    3 => *g.pick(&[16u64, 32, 64, 128, 256, 512]),
                    4 => g.int(0u64..=64),
                    _ => g.int(0u64..=1024),
                };
                GcOpSpec { mode, size }
            })
            .collect();
        GcCase {
            strategy,
            has_min_heap_size,
            min_heap_size,
            has_max_heap_size,
            max_heap_size,
            roots,
            garbage,
            ops,
        }
    })
    .with_shrink(shrink_gc_case)
}

/// Input case for term_reuse_binary.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TermReuseCase {
    pub kind: u8,
    pub alias_refcount_gt1: bool,
    pub trailing_bits: u8,
    pub data: Vec<u8>,
    pub new_size: u64,
}

impl TermReuseCase {
    pub fn size(&self) -> u64 {
        (self.data.len() + 12) as u64
    }
}

#[ephyra::generator]
pub fn term_reuse_case_support(case: &TermReuseCase) -> bool {
    let is_sub = matches!(case.kind, 3 | 4 | 5 | 7);
    case.kind <= 7
        && case.trailing_bits <= 7
        && case.data.len() <= 1024
        && (!is_sub || case.trailing_bits == 0 || !case.data.is_empty())
        && (is_sub || case.trailing_bits == 0)
}

pub fn term_reuse_case_metrics(case: &TermReuseCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("kind", case.kind as f64),
        ("src_len", case.data.len() as f64),
        ("new_size", case.new_size as f64),
    ]
}

fn term_reuse_trivial_case() -> TermReuseCase {
    TermReuseCase {
        kind: 1,
        alias_refcount_gt1: false,
        trailing_bits: 0,
        data: vec![1, 2, 3, 4],
        new_size: 8,
    }
}

#[ephyra::shrinker]
fn shrink_term_reuse_case(case: &TermReuseCase) -> Vec<TermReuseCase> {
    let mut out = Vec::new();
    let minimal = term_reuse_trivial_case();
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    if case.new_size > 0 {
        let mut smaller = case.clone();
        smaller.new_size /= 2;
        if smaller.size() < case.size() {
            out.push(smaller);
        }
    }
    out
}

pub fn encode_term_reuse_case(case: &TermReuseCase) -> Vec<u8> {
    let mut out = Vec::new();
    out.push(case.kind);
    out.push(u8::from(case.alias_refcount_gt1));
    out.push(case.trailing_bits);
    out.extend_from_slice(&(case.data.len() as u32).to_le_bytes());
    out.extend_from_slice(&case.data);
    out.extend_from_slice(&case.new_size.to_le_bytes());
    out
}

pub fn term_reuse_case_target_safe(case: &TermReuseCase) -> bool {
    fn portable_len(len: usize) -> bool {
        !(32..64).contains(&len)
    }
    case.new_size <= 65536
        && portable_len(case.data.len())
        && portable_len(case.new_size as usize)
}

#[ephyra::generator(term_reuse_case_support, metrics = term_reuse_case_metrics)]
pub fn term_reuse_cases() -> impl Gen<Value = TermReuseCase> {
    (|g: &mut Source| {
        let kind = g.int(0u8..=7);
        let is_sub = matches!(kind, 3 | 4 | 5 | 7);
        let alias_refcount_gt1 = g.bool_with(0.3);
        let mut data_len = match g.index(5) {
            0 => g.int(0usize..=8),
            1 => g.int(0usize..=40),
            2 => g.int(0usize..=128),
            3 => *g.pick(&[0usize, 1, 2, 4, 8, 16, 31, 32, 33, 63, 64, 65, 128, 256]),
            _ => g.int(0usize..=96),
        };
        if is_sub && data_len == 0 {
            data_len = 1;
        }
        let trailing_bits = if is_sub && g.bool_with(0.4) {
            *g.pick(&[1u8, 2, 3, 5, 7])
        } else {
            0
        };
        let mut data = draw_bytes(g, data_len);
        if trailing_bits != 0 {
            let mask = (1u8 << (8 - trailing_bits)) - 1;
            data[data_len - 1] &= !mask;
        }
        let new_size = match g.index(7) {
            0 => 0,
            1 => g.int(0u64..=data_len.max(1) as u64),
            2 => g.int(0u64..=(data_len + 32) as u64),
            3 => *g.pick(&[0u64, 1, 2, 4, 8, 31, 32, 33, 63, 64, 65, 128]),
            4 => (data_len as u64).saturating_add(g.int(0u64..=64)),
            5 => *g.pick(&[u64::MAX, (u64::MAX >> 3).wrapping_add(1), u64::MAX - 16]),
            _ => g.int(0u64..=256),
        };
        TermReuseCase {
            kind,
            alias_refcount_gt1,
            trailing_bits,
            data,
            new_size,
        }
    })
    .with_shrink(shrink_term_reuse_case)
}

// ---------------------------------------------------------------------------
// Maps and term operations
// ---------------------------------------------------------------------------

const MAP_OP_LOOKUP: u8 = 0;
const MAP_OP_SET_ASSOC: u8 = 1;
const MAP_OP_SET_VALUE: u8 = 2;
const MAP_OP_GC: u8 = 3;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum MapOp {
    Lookup {
        slot: u8,
        key: CompareTerm,
        default: CompareTerm,
    },
    SetAssoc {
        slot: u8,
        pos: u8,
        key: CompareTerm,
        value: CompareTerm,
    },
    SetValue {
        slot: u8,
        pos: u8,
        value: CompareTerm,
    },
    Gc,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MapCase {
    pub shared_keys: bool,
    pub keys: Vec<CompareTerm>,
    pub values0: Vec<CompareTerm>,
    pub values1: Vec<CompareTerm>,
    pub ops: Vec<MapOp>,
}

impl MapCase {
    pub fn size(&self) -> u64 {
        let mut size = 2 + self.ops.len() as u64;
        for term in self
            .keys
            .iter()
            .chain(self.values0.iter())
            .chain(self.values1.iter())
        {
            size += encode_compare_desc(term).len() as u64;
        }
        for op in &self.ops {
            size += 1;
            match op {
                MapOp::Lookup { key, default, .. } => {
                    size += (encode_compare_desc(key).len()
                        + encode_compare_desc(default).len())
                        as u64;
                }
                MapOp::SetAssoc { key, value, .. } => {
                    size += (encode_compare_desc(key).len()
                        + encode_compare_desc(value).len())
                        as u64;
                }
                MapOp::SetValue { value, .. } => {
                    size += encode_compare_desc(value).len() as u64;
                }
                MapOp::Gc => {}
            }
        }
        size
    }
}

fn map_keys_sorted_unique(keys: &[CompareTerm]) -> bool {
    keys.windows(2).all(|pair| {
        compare_term_values(&pair[0], &pair[1], true) == std::cmp::Ordering::Less
    })
}

fn map_term_bounded(term: &CompareTerm) -> bool {
    encode_compare_desc(term).len() <= 512
}

#[ephyra::generator]
pub fn map_case_support(case: &MapCase) -> bool {
    if case.keys.len() > 8
        || case.values0.len() != case.keys.len()
        || case.values1.len() != case.keys.len()
        || case.ops.len() > 8
        || case.size() > 4096
        || !map_keys_sorted_unique(&case.keys)
    {
        return false;
    }
    for term in case
        .keys
        .iter()
        .chain(case.values0.iter())
        .chain(case.values1.iter())
    {
        if !map_term_bounded(term) {
            return false;
        }
    }

    let mut slot_keys = [case.keys.clone(), case.keys.clone()];
    for op in &case.ops {
        match op {
            MapOp::Lookup {
                slot, key, default, ..
            } => {
                if *slot > 1 || !map_term_bounded(key) || !map_term_bounded(default) {
                    return false;
                }
            }
            MapOp::SetValue { slot, pos, value } => {
                if *slot > 1
                    || *pos as usize >= case.keys.len()
                    || !map_term_bounded(value)
                {
                    return false;
                }
            }
            MapOp::SetAssoc {
                slot,
                pos,
                key,
                value,
            } => {
                if *slot > 1
                    || *pos as usize >= case.keys.len()
                    || !map_term_bounded(key)
                    || !map_term_bounded(value)
                {
                    return false;
                }
                let slot_index = *slot as usize;
                let pos_index = *pos as usize;
                if case.shared_keys {
                    if compare_term_values(
                        key,
                        &slot_keys[slot_index][pos_index],
                        true,
                    ) != std::cmp::Ordering::Equal
                    {
                        return false;
                    }
                } else {
                    slot_keys[slot_index][pos_index] = key.clone();
                    if !map_keys_sorted_unique(&slot_keys[slot_index]) {
                        return false;
                    }
                }
            }
            MapOp::Gc => {}
        }
    }
    true
}

pub fn map_case_metrics(case: &MapCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("entries", case.keys.len() as f64),
        ("ops", case.ops.len() as f64),
        ("shared", f64::from(case.shared_keys)),
        (
            "gc_ops",
            case.ops
                .iter()
                .filter(|op| matches!(op, MapOp::Gc))
                .count() as f64,
        ),
    ]
}

fn map_case_trivial() -> MapCase {
    MapCase {
        shared_keys: false,
        keys: Vec::new(),
        values0: Vec::new(),
        values1: Vec::new(),
        ops: vec![MapOp::Lookup {
            slot: 0,
            key: CompareTerm::Nil,
            default: CompareTerm::Nil,
        }],
    }
}

#[ephyra::shrinker]
fn shrink_map_case(case: &MapCase) -> Vec<MapCase> {
    let mut out = Vec::new();
    let minimal = map_case_trivial();
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    if case.ops.len() > 1 {
        let mut shorter = case.clone();
        shorter.ops.truncate(case.ops.len() / 2);
        if !shorter.ops.is_empty() && shorter.size() < case.size() {
            out.push(shorter);
        }
    }
    out
}

pub fn encode_map_case(case: &MapCase) -> Vec<u8> {
    let mut out = Vec::new();
    out.push(u8::from(case.shared_keys));
    out.push(case.keys.len() as u8);
    for i in 0..case.keys.len() {
        encode_compare_term(&case.keys[i], &mut out);
        encode_compare_term(&case.values0[i], &mut out);
        encode_compare_term(&case.values1[i], &mut out);
    }
    out.push(case.ops.len() as u8);
    for op in &case.ops {
        match op {
            MapOp::Lookup { slot, key, default } => {
                out.push(MAP_OP_LOOKUP);
                out.push(*slot);
                encode_compare_term(key, &mut out);
                encode_compare_term(default, &mut out);
            }
            MapOp::SetAssoc {
                slot,
                pos,
                key,
                value,
            } => {
                out.push(MAP_OP_SET_ASSOC);
                out.push(*slot);
                out.push(*pos);
                encode_compare_term(key, &mut out);
                encode_compare_term(value, &mut out);
            }
            MapOp::SetValue { slot, pos, value } => {
                out.push(MAP_OP_SET_VALUE);
                out.push(*slot);
                out.push(*pos);
                encode_compare_term(value, &mut out);
            }
            MapOp::Gc => out.push(MAP_OP_GC),
        }
    }
    out
}

pub fn map_case_target_safe(case: &MapCase) -> bool {
    let has_gc = case.ops.iter().any(|op| matches!(op, MapOp::Gc));
    if !has_gc {
        return true;
    }
    let mut terms: Vec<&CompareTerm> = Vec::new();
    terms.extend(case.keys.iter());
    terms.extend(case.values0.iter());
    terms.extend(case.values1.iter());
    for op in &case.ops {
        match op {
            MapOp::Lookup { key, default, .. } => {
                terms.push(key);
                terms.push(default);
            }
            MapOp::SetAssoc { key, value, .. } => {
                terms.push(key);
                terms.push(value);
            }
            MapOp::SetValue { value, .. } => terms.push(value),
            MapOp::Gc => {}
        }
    }
    terms
        .iter()
        .all(|term| compare_term_platform_independent(term))
}

fn gen_map_key_pool(g: &mut Source) -> Vec<CompareTerm> {
    let mut pool = match g.index(6) {
        0 => vec![
            CompareTerm::Int(-2),
            CompareTerm::Int(-1),
            CompareTerm::Int(0),
            CompareTerm::Int(1),
            CompareTerm::Int(2),
            CompareTerm::Int(42),
        ],
        1 => vec![
            CompareTerm::Float((-1.5f64).to_bits()),
            CompareTerm::Float(0.5f64.to_bits()),
            CompareTerm::Float(1.0f64.to_bits()),
            CompareTerm::Float(2.0f64.to_bits()),
            CompareTerm::Float(10.0f64.to_bits()),
        ],
        2 => vec![
            CompareTerm::Atom(b"".to_vec()),
            CompareTerm::Atom(b"a".to_vec()),
            CompareTerm::Atom(b"aa".to_vec()),
            CompareTerm::Atom(b"b".to_vec()),
            CompareTerm::Atom(b"z".to_vec()),
        ],
        3 => vec![
            CompareTerm::Binary(Vec::new()),
            CompareTerm::Binary(vec![0]),
            CompareTerm::Binary(vec![1]),
            CompareTerm::Binary(vec![1, 2]),
            CompareTerm::Binary(vec![0; 64]),
            CompareTerm::Bitstring {
                bytes: vec![0b1010_0000],
                bits: 3,
            },
        ],
        4 => vec![
            CompareTerm::Tuple(Vec::new()),
            CompareTerm::Tuple(vec![CompareTerm::Int(0)]),
            CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Atom(b"a".to_vec())]),
            CompareTerm::List(vec![CompareTerm::Int(0)], Box::new(CompareTerm::Nil)),
            CompareTerm::List(
                vec![CompareTerm::Int(1), CompareTerm::Int(2)],
                Box::new(CompareTerm::Nil),
            ),
            CompareTerm::Map(Vec::new()),
            CompareTerm::Map(vec![(
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Int(0),
            )]),
        ],
        _ => vec![
            CompareTerm::Int(-1),
            CompareTerm::Int(0),
            CompareTerm::Int(1),
            CompareTerm::Float(0.0f64.to_bits()),
            CompareTerm::Float(1.0f64.to_bits()),
            CompareTerm::Atom(b"a".to_vec()),
            CompareTerm::Atom(b"b".to_vec()),
            CompareTerm::Tuple(vec![CompareTerm::Int(0)]),
            CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Atom(b"a".to_vec())]),
            CompareTerm::List(vec![CompareTerm::Int(0)], Box::new(CompareTerm::Nil)),
            CompareTerm::Map(vec![(
                CompareTerm::Atom(b"a".to_vec()),
                CompareTerm::Int(0),
            )]),
            CompareTerm::Binary(vec![1]),
            CompareTerm::Binary(vec![0; 64]),
        ],
    };
    pool.sort_by(|a, b| compare_term_values(a, b, true));
    pool.dedup_by(|a, b| compare_term_values(a, b, true) == std::cmp::Ordering::Equal);
    pool
}

fn gen_map_value(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 2 {
        return match g.index(7) {
            0 => CompareTerm::Int(*g.pick(&[-2i64, -1, 0, 1, 2, 3, 42, 1000])),
            1 => CompareTerm::Float(
                (*g.pick(&[-1.5f64, 0.0, 0.5, 1.0, 2.0, 10.0])).to_bits(),
            ),
            2 => {
                let pool: [&[u8]; 5] = [b"", b"a", b"b", b"true", b"value"];
                CompareTerm::Atom(pool[g.index(pool.len())].to_vec())
            }
            3 => {
                let len = *g.pick(&[0usize, 1, 2, 3, 4]);
                CompareTerm::Binary(draw_bytes(g, len))
            }
            4 => {
                let len = *g.pick(&[64usize, 65, 80]);
                CompareTerm::Binary(draw_bytes(g, len))
            }
            5 => {
                let len = *g.pick(&[1usize, 2, 3, 4]);
                let trailing = *g.pick(&[1u8, 3, 5, 7]);
                let mut bytes = draw_bytes(g, len);
                let mask = (1u8 << (8 - trailing)) - 1;
                bytes[len - 1] &= !mask;
                CompareTerm::Bitstring {
                    bytes,
                    bits: (len - 1) * 8 + trailing as usize,
                }
            }
            _ => CompareTerm::Nil,
        };
    }
    match g.index(11) {
        0 => CompareTerm::Int(*g.pick(&[-2i64, -1, 0, 1, 2, 3, 42, 1000])),
        1 => CompareTerm::Float(
            (*g.pick(&[-1.5f64, 0.0, 0.5, 1.0, 2.0, 10.0])).to_bits(),
        ),
        2 => {
            let pool: [&[u8]; 5] = [b"", b"a", b"b", b"true", b"value"];
            CompareTerm::Atom(pool[g.index(pool.len())].to_vec())
        }
        3 => {
            let len = *g.pick(&[0usize, 1, 2, 3, 4]);
            CompareTerm::Binary(draw_bytes(g, len))
        }
        4 => {
            let len = *g.pick(&[64usize, 65, 80]);
            CompareTerm::Binary(draw_bytes(g, len))
        }
        5 => {
            let len = *g.pick(&[1usize, 2, 3, 4]);
            let trailing = *g.pick(&[1u8, 3, 5, 7]);
            let mut bytes = draw_bytes(g, len);
            let mask = (1u8 << (8 - trailing)) - 1;
            bytes[len - 1] &= !mask;
            CompareTerm::Bitstring {
                bytes,
                bits: (len - 1) * 8 + trailing as usize,
            }
        }
        6 => CompareTerm::Nil,
        7 => {
            let arity = *g.pick(&[0usize, 1, 2]);
            CompareTerm::Tuple(
                (0..arity)
                    .map(|_| gen_map_value(g, depth + 1))
                    .collect(),
            )
        }
        8 => {
            let count = *g.pick(&[1usize, 2]);
            let heads = (0..count)
                .map(|_| gen_map_value(g, depth + 1))
                .collect();
            let tail = if g.bool_with(0.25) {
                gen_map_value(g, depth + 1)
            } else {
                CompareTerm::Nil
            };
            CompareTerm::List(heads, Box::new(tail))
        }
        9 => {
            let entries = if g.bool_with(0.5) {
                vec![(
                    CompareTerm::Atom(b"a".to_vec()),
                    gen_map_value(g, depth + 1),
                )]
            } else {
                vec![
                    (
                        CompareTerm::Atom(b"a".to_vec()),
                        gen_map_value(g, depth + 1),
                    ),
                    (
                        CompareTerm::Atom(b"b".to_vec()),
                        gen_map_value(g, depth + 1),
                    ),
                ]
            };
            CompareTerm::Map(entries)
        }
        10 => {
            let entries = vec![
                (
                    CompareTerm::Int(0),
                    gen_map_value(g, depth + 1),
                ),
                (
                    CompareTerm::Int(1),
                    gen_map_value(g, depth + 1),
                ),
            ];
            CompareTerm::Map(entries)
        }
        _ => CompareTerm::Nil,
    }
}

fn numeric_twin(term: &CompareTerm) -> Option<CompareTerm> {
    match term {
        CompareTerm::Int(value) if (-1000..=1000).contains(value) => {
            Some(CompareTerm::Float((*value as f64).to_bits()))
        }
        CompareTerm::Float(bits) => {
            let value = f64::from_bits(*bits);
            if value.is_finite()
                && value.fract() == 0.0
                && value.abs() <= 1000.0
            {
                Some(CompareTerm::Int(value as i64))
            } else {
                None
            }
        }
        _ => None,
    }
}

fn gen_map_lookup(
    g: &mut Source,
    slot: u8,
    pool: &[CompareTerm],
    state_keys: &[Vec<CompareTerm>; 2],
) -> MapOp {
    let keys = &state_keys[slot as usize];
    let mut key = if !keys.is_empty() && g.bool_with(0.6) {
        keys[g.int(0..keys.len())].clone()
    } else {
        pool[g.int(0..pool.len())].clone()
    };
    if g.bool_with(0.3) {
        if let Some(twin) = numeric_twin(&key) {
            key = twin;
        }
    }
    let default = gen_map_value(g, 1);
    MapOp::Lookup {
        slot,
        key,
        default,
    }
}

fn sorted_key_candidates(
    keys: &[CompareTerm],
    pos: usize,
    pool: &[CompareTerm],
) -> Vec<CompareTerm> {
    let mut candidates = vec![keys[pos].clone()];
    for key in pool {
        let mut next = keys.to_vec();
        next[pos] = key.clone();
        if map_keys_sorted_unique(&next)
            && !candidates.iter().any(|existing| {
                compare_term_values(existing, key, true) == std::cmp::Ordering::Equal
            })
        {
            candidates.push(key.clone());
        }
    }
    candidates
}

#[ephyra::generator(map_case_support, metrics = map_case_metrics)]
pub fn map_cases() -> impl Gen<Value = MapCase> {
    (|g: &mut Source| {
        let shared_keys = g.bool_with(0.4);
        let pool = gen_map_key_pool(g);
        let max_count = pool.len().min(5);
        let count = match g.index(4) {
            0 => 0,
            1 => 1,
            2 => g.int(0usize..=max_count),
            _ => max_count,
        };
        let start = if count == 0 {
            0
        } else {
            g.int(0usize..=pool.len() - count)
        };
        let keys = pool[start..start + count].to_vec();
        let mut values0 = Vec::with_capacity(count);
        let mut values1 = Vec::with_capacity(count);
        for _ in 0..count {
            let value0 = gen_map_value(g, 0);
            let value1 = if g.bool_with(0.3) {
                numeric_twin(&value0).unwrap_or_else(|| gen_map_value(g, 0))
            } else {
                gen_map_value(g, 0)
            };
            values0.push(value0);
            values1.push(value1);
        }
        let mut state_keys = [keys.clone(), keys.clone()];
        let mut state_values = [values0.clone(), values1.clone()];
        let op_count = match g.index(4) {
            0 => 1,
            1 => g.int(1usize..=2),
            2 => g.int(1usize..=4),
            _ => g.int(1usize..=5),
        };
        let mut ops = Vec::with_capacity(op_count);
        for _ in 0..op_count {
            let choice = g.index(12);
            if count == 0 {
                if choice < 3 {
                    ops.push(MapOp::Gc);
                } else {
                    let slot = g.int(0u8..=1);
                    ops.push(gen_map_lookup(g, slot, &pool, &state_keys));
                }
                continue;
            }
            match choice {
                0..=2 => ops.push(MapOp::Gc),
                3..=5 => {
                    let slot = g.int(0u8..=1);
                    ops.push(gen_map_lookup(g, slot, &pool, &state_keys));
                }
                6..=8 => {
                    let slot = g.int(0u8..=1);
                    let pos = g.int(0usize..count) as u8;
                    let value = if g.bool_with(0.3) {
                        let other = &state_values[(1 - slot) as usize][pos as usize];
                        numeric_twin(other).unwrap_or_else(|| gen_map_value(g, 1))
                    } else {
                        gen_map_value(g, 1)
                    };
                    state_values[slot as usize][pos as usize] = value.clone();
                    ops.push(MapOp::SetValue { slot, pos, value });
                }
                _ => {
                    let slot = g.int(0u8..=1);
                    let pos = g.int(0usize..count) as u8;
                    let key = if shared_keys {
                        state_keys[slot as usize][pos as usize].clone()
                    } else {
                        let candidates = sorted_key_candidates(
                            &state_keys[slot as usize],
                            pos as usize,
                            &pool,
                        );
                        let index = if g.bool_with(0.5) {
                            0
                        } else {
                            g.int(0..candidates.len())
                        };
                        candidates[index].clone()
                    };
                    let value = if g.bool_with(0.3) {
                        let other = &state_values[(1 - slot) as usize][pos as usize];
                        numeric_twin(other).unwrap_or_else(|| gen_map_value(g, 1))
                    } else {
                        gen_map_value(g, 1)
                    };
                    if !shared_keys {
                        state_keys[slot as usize][pos as usize] = key.clone();
                    }
                    state_values[slot as usize][pos as usize] = value.clone();
                    ops.push(MapOp::SetAssoc {
                        slot,
                        pos,
                        key,
                        value,
                    });
                }
            }
        }
        MapCase {
            shared_keys,
            keys,
            values0,
            values1,
            ops,
        }
    })
    .with_shrink(shrink_map_case)
}

// ---------------------------------------------------------------------------
// avmpack parsing
// ---------------------------------------------------------------------------

pub const AVMPACK_HEADER: &[u8; 24] = b"#!/usr/bin/env AtomVM\n\0\0";
pub const AVMPACK_HEADER_SIZE: usize = 24;
pub const AVMPACK_END_MARKER_SIZE: usize = 16;

/// One regular section of an AVM pack: a name, flags and payload whose length
/// is a multiple of four (as produced by the packer).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AvmPackSection {
    pub name: Vec<u8>,
    pub flags: u32,
    pub data: Vec<u8>,
}

/// A generated AVM pack together with the queries to run against it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AvmPackCase {
    pub sections: Vec<AvmPackSection>,
    pub end_name: Vec<u8>,
    pub include_end: bool,
    pub trailing_len: usize,
    pub flag_mask: u32,
    pub flag_value: u32,
    pub name_query: Vec<u8>,
}

pub fn avmpack_pad4(size: usize) -> usize {
    size.div_ceil(4) * 4
}

pub fn avmpack_section_size(section: &AvmPackSection) -> usize {
    12 + avmpack_pad4(section.name.len() + 1) + section.data.len()
}

/// Encodes a pack: magic header, sections (big-endian size/flags, NUL-padded
/// name, payload), the 16-byte end marker, and optional trailing padding.
pub fn encode_avmpack(case: &AvmPackCase) -> Vec<u8> {
    let mut out = Vec::from(*AVMPACK_HEADER);
    for section in &case.sections {
        out.extend_from_slice(&(avmpack_section_size(section) as u32).to_be_bytes());
        out.extend_from_slice(&section.flags.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&section.name);
        out.push(0);
        // Pad the name field (name plus NUL) up to a multiple of four bytes,
        // relative to the start of the section header's name field.
        let name_field = avmpack_pad4(section.name.len() + 1);
        let section_start = out.len() - (12 + section.name.len() + 1);
        while out.len() - section_start - 12 < name_field {
            out.push(0);
        }
        out.extend_from_slice(&section.data);
    }
    if case.include_end {
        let end_start = out.len();
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&0u32.to_be_bytes());
        out.extend_from_slice(&case.end_name);
        out.push(0);
        while out.len() - end_start < AVMPACK_END_MARKER_SIZE {
            out.push(0);
        }
        debug_assert_eq!(out.len() - end_start, AVMPACK_END_MARKER_SIZE);
    }
    out.resize(out.len() + case.trailing_len, 0);
    out
}

#[ephyra::generator]
pub fn avmpack_case_support(case: &AvmPackCase) -> bool {
    case.sections.len() <= 8
        && case.sections.iter().all(|section| {
            section.name.len() <= 64
                && !section.name.contains(&0)
                && section.data.len() <= 256
                && section.data.len() % 4 == 0
        })
        && case.end_name.len() == 3
        && case
            .end_name
            .iter()
            .zip(b"end".iter())
            .all(|(a, b)| a.eq_ignore_ascii_case(b))
        && case.trailing_len <= 8
        && case.name_query.len() <= 64
        && !case.name_query.contains(&0)
}

pub fn avmpack_case_metrics(case: &AvmPackCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("sections", case.sections.len() as f64),
        ("pack_len", encode_avmpack(case).len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_avmpack_case(case: &AvmPackCase) -> Vec<AvmPackCase> {
    let original_len = encode_avmpack(case).len();
    let mut candidates = Vec::new();
    let empty = AvmPackCase {
        sections: Vec::new(),
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: Vec::new(),
    };
    if encode_avmpack(&empty).len() < original_len {
        candidates.push(empty);
    }
    if let Some(first) = case.sections.first() {
        let single = AvmPackCase {
            sections: vec![AvmPackSection {
                name: first.name.clone(),
                flags: 0,
                data: Vec::new(),
            }],
            end_name: b"end".to_vec(),
            include_end: true,
            trailing_len: 0,
            flag_mask: 0,
            flag_value: 0,
            name_query: first.name.clone(),
        };
        if avmpack_case_support(&single) && encode_avmpack(&single).len() < original_len {
            candidates.push(single);
        }
    }
    candidates
}

fn gen_avmpack_name(g: &mut Source) -> Vec<u8> {
    match g.index(6) {
        0 => Vec::new(),
        1 => (*g.pick(&[
            &b"a"[..],
            &b"END"[..],
            &b"end"[..],
            &b"module.beam"[..],
            &b"export_test_module.beam"[..],
            &b"BeamCode"[..],
        ]))
        .to_vec(),
        2 => {
            let len = g.int(0usize..=8);
            (0..len).map(|_| g.int(1u8..=255)).collect()
        }
        _ => {
            let len = g.int(0usize..=24);
            (0..len).map(|_| g.int(1u8..=255)).collect()
        }
    }
}

#[ephyra::generator(avmpack_case_support, metrics = avmpack_case_metrics)]
pub fn avmpack_cases() -> impl Gen<Value = AvmPackCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=2),
            _ => g.int(0usize..=4),
        };
        let sections: Vec<AvmPackSection> = (0..count)
            .map(|_| {
                let data_len = match g.index(5) {
                    0 => 0,
                    1 => *g.pick(&[4usize, 8, 12, 16]),
                    2 => g.int(0usize..=8) * 4,
                    _ => g.int(0usize..=16) * 4,
                };
                AvmPackSection {
                    name: gen_avmpack_name(g),
                    flags: match g.index(5) {
                        0 => 0,
                        1 => *g.pick(&[0u32, 1, 2, 3, 255, 256]),
                        2 => g.int(0u32..=255),
                        _ => g.int(0u32..=u32::MAX),
                    },
                    data: draw_bytes(g, data_len),
                }
            })
            .collect();

        let flag_mask = match g.index(5) {
            0 => 0,
            1 => *g.pick(&[1u32, 2, 3, 7, 255, 0xFF00]),
            _ => g.int(0u32..=u32::MAX),
        };
        let flag_value = match g.index(5) {
            0 if !sections.is_empty() => {
                let i = g.int(0usize..sections.len());
                sections[i].flags & flag_mask
            }
            1 => 0,
            2 => g.int(0u32..=255),
            _ => g.int(0u32..=u32::MAX),
        };
        let name_query = if !sections.is_empty() && g.bool_with(0.5) {
            let i = g.int(0usize..sections.len());
            sections[i].name.clone()
        } else {
            gen_avmpack_name(g)
        };

        AvmPackCase {
            sections,
            end_name: g
                .pick(&[&b"end"[..], &b"END"[..], &b"End"[..], &b"eND"[..]])
                .to_vec(),
            include_end: !g.bool_with(0.15),
            trailing_len: match g.index(4) {
                0 => 0,
                1 => 4,
                2 => 8,
                _ => 0,
            },
            flag_mask,
            flag_value,
            name_query,
        }
    })
    .with_shrink(shrink_avmpack_case)
}

// ---------------------------------------------------------------------------
// values hash table
// ---------------------------------------------------------------------------

/// One operation on a `ValuesHashTable`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ValuesHashOp {
    Insert { key: usize, value: usize },
    Get { key: usize },
    Has { key: usize },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ValuesHashCase {
    pub ops: Vec<ValuesHashOp>,
    pub default_value: usize,
}

impl ValuesHashCase {
    pub fn size(&self) -> u64 {
        self.ops.len() as u64 * 2
    }
}

#[ephyra::generator]
pub fn values_hash_case_support(case: &ValuesHashCase) -> bool {
    case.ops.len() <= 512
}

pub fn values_hash_case_metrics(case: &ValuesHashCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_values_hash_case(case: &ValuesHashCase) -> Vec<ValuesHashCase> {
    let mut candidates = Vec::new();
    let empty = ValuesHashCase {
        ops: Vec::new(),
        default_value: 0,
    };
    if empty.size() < case.size() {
        candidates.push(empty);
    }
    if let Some(first) = case.ops.first() {
        let single = ValuesHashCase {
            ops: vec![*first],
            default_value: case.default_value,
        };
        if single.size() < case.size() {
            candidates.push(single);
        }
    }
    candidates
}

fn gen_values_hash_key(g: &mut Source) -> usize {
    match g.index(7) {
        0 => g.int(0usize..=16),
        1 => g.int(0usize..=4) * 8,
        2 => *g.pick(&[0usize, 1, 7, 8, 9, 0xABCDEF01, 0xBBCDEF01, 0xCAFEBABE]),
        3 => usize::MAX - g.int(0usize..=16),
        4 => g.int(0usize..=256),
        _ => draw_u64(g) as usize,
    }
}

fn gen_values_hash_value(g: &mut Source) -> usize {
    match g.index(6) {
        0 => 0,
        1 => *g.pick(&[1usize, 42, 0x12345678, usize::MAX]),
        2 => g.int(0usize..=256),
        _ => draw_u64(g) as usize,
    }
}

#[ephyra::generator(values_hash_case_support, metrics = values_hash_case_metrics)]
pub fn values_hash_cases() -> impl Gen<Value = ValuesHashCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=8),
            2 => g.int(0usize..=32),
            3 => g.int(0usize..=64),
            _ => g.int(0usize..=256),
        };
        let ops = (0..count)
            .map(|_| match g.index(10) {
                0..=5 => ValuesHashOp::Insert {
                    key: gen_values_hash_key(g),
                    value: gen_values_hash_value(g),
                },
                6..=7 => ValuesHashOp::Get {
                    key: gen_values_hash_key(g),
                },
                _ => ValuesHashOp::Has {
                    key: gen_values_hash_key(g),
                },
            })
            .collect();
        ValuesHashCase {
            ops,
            default_value: gen_values_hash_value(g),
        }
    })
    .with_shrink(shrink_values_hash_case)
}

// ---------------------------------------------------------------------------
// BEAM IFF scanning
// ---------------------------------------------------------------------------

/// Number of offset and size entries written by the IFF scanner.
pub const IFF_TABLE_LEN: usize = 13;

/// One chunk of a generated BEAM file.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IffChunk {
    pub name: [u8; 4],
    pub data: Vec<u8>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IffCase {
    pub chunks: Vec<IffChunk>,
}

pub fn iff_align4(size: usize) -> usize {
    size.div_ceil(4) * 4
}

/// Encodes a BEAM file: `FOR1`, big-endian total size minus 8, `BEAM`, then
/// chunks of name, big-endian payload size, payload and zero padding to a
/// four-byte multiple.
pub fn encode_beam(case: &IffCase) -> Vec<u8> {
    let total: usize = 12
        + case
            .chunks
            .iter()
            .map(|chunk| 8 + iff_align4(chunk.data.len()))
            .sum::<usize>();
    let mut out = Vec::with_capacity(total);
    out.extend_from_slice(b"FOR1");
    out.extend_from_slice(&((total - 8) as u32).to_be_bytes());
    out.extend_from_slice(b"BEAM");
    for chunk in &case.chunks {
        out.extend_from_slice(&chunk.name);
        out.extend_from_slice(&(chunk.data.len() as u32).to_be_bytes());
        out.extend_from_slice(&chunk.data);
        let padded = iff_align4(chunk.data.len());
        out.resize(out.len() + (padded - chunk.data.len()), 0);
    }
    out
}

#[ephyra::generator]
pub fn iff_case_support(case: &IffCase) -> bool {
    case.chunks.len() <= 16 && case.chunks.iter().all(|chunk| chunk.data.len() <= 256)
}

pub fn iff_case_metrics(case: &IffCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("chunks", case.chunks.len() as f64),
        ("beam_len", encode_beam(case).len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_iff_case(case: &IffCase) -> Vec<IffCase> {
    let mut candidates = Vec::new();
    let empty = IffCase { chunks: Vec::new() };
    if encode_beam(&empty).len() < encode_beam(case).len() {
        candidates.push(empty);
    }
    if let Some(first) = case.chunks.first() {
        let single = IffCase {
            chunks: vec![first.clone()],
        };
        if encode_beam(&single).len() < encode_beam(case).len() {
            candidates.push(single);
        }
    }
    candidates
}

#[ephyra::generator(iff_case_support, metrics = iff_case_metrics)]
pub fn iff_cases() -> impl Gen<Value = IffCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => 1,
            2 => g.int(0usize..=4),
            _ => g.int(0usize..=8),
        };
        let chunks = (0..count)
            .map(|_| {
                let name = match g.index(8) {
                    0 => *b"AtU8",
                    1 => *b"Code",
                    2 => *g.pick(&[*b"ExpT", *b"LocT", *b"ImpT", *b"FunT"]),
                    3 => *g.pick(&[*b"LitT", *b"LitU", *b"StrT", *b"Line"]),
                    4 => *g.pick(&[*b"avmN", *b"Type", *b"Recs"]),
                    5 => *b"Xyz1",
                    6 => *b"FOR1",
                    _ => [
                        g.int(0u8..=255),
                        g.int(0u8..=255),
                        g.int(0u8..=255),
                        g.int(0u8..=255),
                    ],
                };
                let data_len = match g.index(5) {
                    0 => 0,
                    1 => g.int(0usize..=8),
                    2 => g.int(0usize..=32),
                    _ => g.int(0usize..=128),
                };
                IffChunk {
                    name,
                    data: draw_bytes(g, data_len),
                }
            })
            .collect();
        IffCase { chunks }
    })
    .with_shrink(shrink_iff_case)
}

// ---------------------------------------------------------------------------
// process dictionary
// ---------------------------------------------------------------------------

pub const DICT_OP_PUT: u8 = 0;
pub const DICT_OP_GET: u8 = 1;
pub const DICT_OP_ERASE: u8 = 2;

/// One operation against the term dictionary.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DictOp {
    Put {
        key: CompareTerm,
        value: CompareTerm,
    },
    Get {
        key: CompareTerm,
    },
    Erase {
        key: CompareTerm,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DictCase {
    pub ops: Vec<DictOp>,
}

/// Encodes dictionary operations as opcode bytes followed by key (and value)
/// descriptors.
pub fn encode_dict_ops(case: &DictCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            DictOp::Put { key, value } => {
                out.push(DICT_OP_PUT);
                encode_compare_term(key, &mut out);
                encode_compare_term(value, &mut out);
            }
            DictOp::Get { key } => {
                out.push(DICT_OP_GET);
                encode_compare_term(key, &mut out);
            }
            DictOp::Erase { key } => {
                out.push(DICT_OP_ERASE);
                encode_compare_term(key, &mut out);
            }
        }
    }
    out
}

fn dict_key_ok(term: &CompareTerm, depth: usize) -> bool {
    if depth > 8 {
        return false;
    }
    match term {
        CompareTerm::Map(_) => false,
        CompareTerm::Tuple(items) => items.iter().all(|item| dict_key_ok(item, depth + 1)),
        CompareTerm::List(heads, tail) => {
            heads.iter().all(|head| dict_key_ok(head, depth + 1)) && dict_key_ok(tail, depth + 1)
        }
        _ => true,
    }
}

#[ephyra::generator]
pub fn dict_case_support(case: &DictCase) -> bool {
    case.ops.len() <= 256
        && case.ops.iter().all(|op| match op {
            DictOp::Put { key, .. } => dict_key_ok(key, 0),
            DictOp::Get { key } => dict_key_ok(key, 0),
            DictOp::Erase { key } => dict_key_ok(key, 0),
        })
}

pub fn dict_case_metrics(case: &DictCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_dict_case(case: &DictCase) -> Vec<DictCase> {
    let mut candidates = Vec::new();
    let empty = DictCase { ops: Vec::new() };
    if encode_dict_ops(&empty).len() < encode_dict_ops(case).len() {
        candidates.push(empty);
    }
    let minimal = DictCase {
        ops: vec![
            DictOp::Put {
                key: CompareTerm::Int(0),
                value: CompareTerm::Int(0),
            },
            DictOp::Get {
                key: CompareTerm::Int(0),
            },
        ],
    };
    if encode_dict_ops(&minimal).len() < encode_dict_ops(case).len() {
        candidates.push(minimal);
    }
    candidates
}

fn gen_dict_key(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 3 {
        return gen_compare_leaf(g);
    }
    match g.index(10) {
        0..=6 => gen_compare_leaf(g),
        7 => {
            let arity = g.int(0usize..=3);
            CompareTerm::Tuple((0..arity).map(|_| gen_dict_key(g, depth + 1)).collect())
        }
        8 => {
            let count = 1 + g.int(0usize..=3);
            let heads = (0..count).map(|_| gen_dict_key(g, depth + 1)).collect();
            let tail = if g.bool_with(0.75) {
                CompareTerm::Nil
            } else {
                gen_dict_key(g, depth + 1)
            };
            CompareTerm::List(heads, Box::new(tail))
        }
        _ => gen_compare_leaf(g),
    }
}

#[ephyra::generator(dict_case_support, metrics = dict_case_metrics)]
pub fn dict_cases() -> impl Gen<Value = DictCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            2 => g.int(0usize..=16),
            3 => g.int(0usize..=48),
            _ => g.int(0usize..=128),
        };
        // Simulate the dictionary so later operations often reuse live keys.
        let mut live: Vec<CompareTerm> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let key = if !live.is_empty() && g.bool_with(0.55) {
                let i = g.int(0usize..live.len());
                live[i].clone()
            } else {
                gen_dict_key(g, 0)
            };
            match g.index(10) {
                0..=4 => {
                    let value = gen_compare_term(g, 0);
                    if !live
                        .iter()
                        .any(|k| compare_term_values(k, &key, true) == std::cmp::Ordering::Equal)
                    {
                        live.push(key.clone());
                    }
                    ops.push(DictOp::Put { key, value });
                }
                5..=7 => ops.push(DictOp::Get { key }),
                _ => {
                    live.retain(|k| {
                        compare_term_values(k, &key, true) != std::cmp::Ordering::Equal
                    });
                    ops.push(DictOp::Erase { key });
                }
            }
        }
        DictCase { ops }
    })
    .with_shrink(shrink_dict_case)
}

// ---------------------------------------------------------------------------
// interop term lookups and string conversion
// ---------------------------------------------------------------------------

pub const INTEROP_OP_PROPLIST_GET: u8 = 0;
pub const INTEROP_OP_MAP_GET: u8 = 1;
pub const INTEROP_OP_KV_GET: u8 = 2;
pub const INTEROP_OP_IOLIST_SIZE: u8 = 3;
pub const INTEROP_OP_IOLIST_WRITE: u8 = 4;
pub const INTEROP_OP_LIST_TO_STRING: u8 = 5;
pub const INTEROP_OP_LIST_TO_UTF8_STRING: u8 = 6;
pub const INTEROP_OP_TERM_TO_STRING: u8 = 7;
pub const INTEROP_OP_CHARDATA_SIZE: u8 = 8;
pub const INTEROP_OP_CHARDATA_BYTES: u8 = 9;
pub const INTEROP_OP_PROPLIST_GET_NO_DEFAULT: u8 = 10;
pub const INTEROP_OP_ATOM_SELECT_INT: u8 = 11;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum InteropOp {
    ProplistGet {
        list: CompareTerm,
        key: CompareTerm,
        default: CompareTerm,
    },
    MapGet {
        map: CompareTerm,
        key: CompareTerm,
        default: CompareTerm,
    },
    KvGet {
        kv: CompareTerm,
        key: Vec<u8>,
        default: CompareTerm,
    },
    IolistSize {
        term: CompareTerm,
    },
    IolistWrite {
        term: CompareTerm,
    },
    ListToString {
        term: CompareTerm,
    },
    ListToUtf8String {
        term: CompareTerm,
    },
    TermToString {
        term: CompareTerm,
    },
    ChardataSize {
        term: CompareTerm,
        in_encoding: u8,
        out_encoding: u8,
    },
    ChardataBytes {
        term: CompareTerm,
        in_encoding: u8,
        out_encoding: u8,
    },
    ProplistGetNoDefault {
        list: CompareTerm,
        key: CompareTerm,
    },
    AtomSelectInt {
        table: Vec<(Vec<u8>, i32)>,
        default_val: i32,
        term: CompareTerm,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InteropCase {
    pub ops: Vec<InteropOp>,
}

pub fn encode_interop_ops(case: &InteropCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            InteropOp::ProplistGet { list, key, default } => {
                out.push(INTEROP_OP_PROPLIST_GET);
                encode_compare_term(list, &mut out);
                encode_compare_term(key, &mut out);
                encode_compare_term(default, &mut out);
            }
            InteropOp::MapGet { map, key, default } => {
                out.push(INTEROP_OP_MAP_GET);
                encode_compare_term(map, &mut out);
                encode_compare_term(key, &mut out);
                encode_compare_term(default, &mut out);
            }
            InteropOp::KvGet { kv, key, default } => {
                out.push(INTEROP_OP_KV_GET);
                encode_compare_term(kv, &mut out);
                out.extend_from_slice(&(key.len() as u16).to_le_bytes());
                out.extend_from_slice(key);
                encode_compare_term(default, &mut out);
            }
            InteropOp::IolistSize { term } => {
                out.push(INTEROP_OP_IOLIST_SIZE);
                encode_compare_term(term, &mut out);
            }
            InteropOp::IolistWrite { term } => {
                out.push(INTEROP_OP_IOLIST_WRITE);
                encode_compare_term(term, &mut out);
            }
            InteropOp::ListToString { term } => {
                out.push(INTEROP_OP_LIST_TO_STRING);
                encode_compare_term(term, &mut out);
            }
            InteropOp::ListToUtf8String { term } => {
                out.push(INTEROP_OP_LIST_TO_UTF8_STRING);
                encode_compare_term(term, &mut out);
            }
            InteropOp::TermToString { term } => {
                out.push(INTEROP_OP_TERM_TO_STRING);
                encode_compare_term(term, &mut out);
            }
            InteropOp::ChardataSize {
                term,
                in_encoding,
                out_encoding,
            } => {
                out.push(INTEROP_OP_CHARDATA_SIZE);
                encode_compare_term(term, &mut out);
                out.push(*in_encoding);
                out.push(*out_encoding);
            }
            InteropOp::ChardataBytes {
                term,
                in_encoding,
                out_encoding,
            } => {
                out.push(INTEROP_OP_CHARDATA_BYTES);
                encode_compare_term(term, &mut out);
                out.push(*in_encoding);
                out.push(*out_encoding);
            }
            InteropOp::ProplistGetNoDefault { list, key } => {
                out.push(INTEROP_OP_PROPLIST_GET_NO_DEFAULT);
                encode_compare_term(list, &mut out);
                encode_compare_term(key, &mut out);
            }
            InteropOp::AtomSelectInt {
                table,
                default_val,
                term,
            } => {
                out.push(INTEROP_OP_ATOM_SELECT_INT);
                out.push(table.len() as u8);
                for (name, val) in table {
                    out.push(name.len() as u8);
                    out.extend_from_slice(name);
                    out.extend_from_slice(&val.to_le_bytes());
                }
                out.extend_from_slice(&default_val.to_le_bytes());
                encode_compare_term(term, &mut out);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn interop_case_support(case: &InteropCase) -> bool {
    // The generator constructs each operation's shapes by construction
    // (immediate proplist keys, sorted map keys, proper iolist structure);
    // the support only bounds the size so generic mutants, which may rewrite
    // a term into another variant, stay inside it.
    case.ops.len() <= 256
}

pub fn interop_case_metrics(case: &InteropCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_interop_case(case: &InteropCase) -> Vec<InteropCase> {
    let mut candidates = Vec::new();
    let empty = InteropCase { ops: Vec::new() };
    if encode_interop_ops(&empty).len() < encode_interop_ops(case).len() {
        candidates.push(empty);
    }
    if let Some(first) = case.ops.first() {
        let single = InteropCase {
            ops: vec![first.clone()],
        };
        if encode_interop_ops(&single).len() < encode_interop_ops(case).len() {
            candidates.push(single);
        }
    }
    candidates
}

fn gen_immediate_key(g: &mut Source) -> CompareTerm {
    match g.index(4) {
        0 => CompareTerm::Atom(
            g.pick(&[
                &b"a"[..],
                &b"b"[..],
                &b"name"[..],
                &b"true"[..],
                &b"undefined"[..],
            ])
            .to_vec(),
        ),
        1 => CompareTerm::Int(g.int(-1000i64..=1000)),
        2 => CompareTerm::Atom(gen_compare_atom_bytes(g)),
        _ => CompareTerm::Int(*g.pick(&[0i64, 1, -1, 42])),
    }
}

fn gen_compare_atom_bytes(g: &mut Source) -> Vec<u8> {
    match gen_compare_atom(g) {
        CompareTerm::Atom(bytes) => bytes,
        _ => unreachable!(),
    }
}

fn gen_proplist(g: &mut Source) -> CompareTerm {
    let count = g.int(0usize..=5);
    let heads: Vec<CompareTerm> = (0..count)
        .map(|_| match g.index(6) {
            0..=2 => CompareTerm::Tuple(vec![gen_immediate_key(g), gen_compare_term(g, 2)]),
            3 => gen_immediate_key(g),
            4 => CompareTerm::Int(g.int(0i64..=255)),
            _ => gen_compare_leaf(g),
        })
        .collect();
    if heads.is_empty() {
        return CompareTerm::Nil;
    }
    let tail = if g.bool_with(0.2) {
        gen_compare_leaf(g)
    } else {
        CompareTerm::Nil
    };
    CompareTerm::List(heads, Box::new(tail))
}

fn gen_iolist(g: &mut Source, depth: usize) -> CompareTerm {
    // The top-level term must be a binary or a list; wrap scalar leaves.
    let term = gen_iolist_inner(g, depth);
    match term {
        CompareTerm::Binary(_) | CompareTerm::List(_, _) => term,
        other => CompareTerm::List(vec![other], Box::new(CompareTerm::Nil)),
    }
}

fn gen_iolist_inner(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 3 || g.bool_with(0.3) {
        return match g.index(4) {
            0 => CompareTerm::Binary({
                let len = g.int(0usize..=8);
                draw_bytes(g, len)
            }),
            1 => CompareTerm::Int(g.int(0u8..=255) as i64),
            2 => CompareTerm::Int(*g.pick(&[256i64, -1, 1000])),
            _ => CompareTerm::Atom(b"x".to_vec()),
        };
    }
    let count = 1 + g.int(0usize..=3);
    CompareTerm::List(
        (0..count).map(|_| gen_iolist(g, depth + 1)).collect(),
        Box::new(CompareTerm::Nil),
    )
}

fn gen_byte_list(g: &mut Source) -> CompareTerm {
    let count = g.int(0usize..=8);
    let heads: Vec<CompareTerm> = (0..count)
        .map(|_| match g.index(6) {
            0 => CompareTerm::Int(*g.pick(&[0i64, 1, 65, 97, 255])),
            1 => CompareTerm::Int(g.int(0i64..=255)),
            2 => CompareTerm::Int(*g.pick(&[-1i64, 256, 1000, i64::MAX])),
            3 => CompareTerm::Atom(b"a".to_vec()),
            _ => CompareTerm::Binary(vec![g.int(0u8..=255)]),
        })
        .collect();
    if heads.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(heads, Box::new(CompareTerm::Nil))
    }
}

fn gen_codepoint_list(g: &mut Source) -> CompareTerm {
    let count = g.int(0usize..=8);
    let heads: Vec<CompareTerm> = (0..count)
        .map(|_| match g.index(7) {
            0 => CompareTerm::Int(*g.pick(&[0i64, 65, 97, 233, 0x20AC, 0x1F600])),
            1 => CompareTerm::Int(g.int(0i64..=0x2FFF)),
            2 => CompareTerm::Int(*g.pick(&[-1i64, 0xD800, 0xDFFF, 0x10FFFF + 1, i64::MIN])),
            3 => CompareTerm::Atom(b"a".to_vec()),
            _ => CompareTerm::Int(g.int(0i64..=127)),
        })
        .collect();
    if heads.is_empty() {
        CompareTerm::Nil
    } else {
        CompareTerm::List(heads, Box::new(CompareTerm::Nil))
    }
}

fn gen_scalar(g: &mut Source) -> u32 {
    match g.index(6) {
        0 => g.int(0u32..=127),
        1 => g.int(0u32..=255),
        2 => g.int(0x100u32..=0x2FFF),
        3 => g.int(0x1F300u32..=0x1FBFF),
        4 => *g.pick(&[0u32, 9, 10, 32, 65, 97, 233, 0x20AC, 0x1F600]),
        _ => {
            let value = g.int(0u32..=0x10FFFF);
            if (0xD800..=0xDFFF).contains(&value) {
                0xE9
            } else {
                value
            }
        }
    }
}

fn encode_scalar_in(scalar: u32, in_encoding: u8) -> Vec<u8> {
    if in_encoding == 0 {
        vec![scalar as u8]
    } else {
        let c = char::from_u32(scalar).expect("generator scalars are valid");
        let mut buf = [0u8; 4];
        c.encode_utf8(&mut buf).as_bytes().to_vec()
    }
}

fn gen_chardata_op(g: &mut Source, bytes: bool) -> InteropOp {
    let count = match g.index(5) {
        0 => 0,
        1 => g.int(0usize..=4),
        _ => g.int(0usize..=12),
    };
    let scalars: Vec<u32> = (0..count).map(|_| gen_scalar(g)).collect();
    let any_above_latin1 = scalars.iter().any(|&s| s > 255);
    let in_encoding = if any_above_latin1 {
        1
    } else {
        g.index(2) as u8
    };
    let out_encoding = if any_above_latin1 {
        1 + g.index(2) as u8
    } else {
        g.index(3) as u8
    };

    let mut elements: Vec<CompareTerm> = Vec::new();
    let mut i = 0;
    while i < scalars.len() {
        let chunk_len = 1 + g.int(0usize..=3).min(scalars.len() - i - 1);
        let chunk = &scalars[i..i + chunk_len];
        match g.index(3) {
            0 => {
                let mut data = Vec::new();
                for &s in chunk {
                    data.extend_from_slice(&encode_scalar_in(s, in_encoding));
                }
                elements.push(CompareTerm::Binary(data));
            }
            1 => {
                for &s in chunk {
                    elements.push(CompareTerm::Int(s as i64));
                }
            }
            _ => {
                let mut data = Vec::new();
                for &s in chunk {
                    data.extend_from_slice(&encode_scalar_in(s, in_encoding));
                }
                elements.push(CompareTerm::List(
                    vec![CompareTerm::Binary(data)],
                    Box::new(CompareTerm::Nil),
                ));
            }
        }
        i += chunk_len;
    }
    let term = if elements.len() == 1 {
        match &elements[0] {
            CompareTerm::Binary(data) => CompareTerm::Binary(data.clone()),
            other => CompareTerm::List(vec![other.clone()], Box::new(CompareTerm::Nil)),
        }
    } else if elements.is_empty() {
        CompareTerm::Binary(Vec::new())
    } else {
        CompareTerm::List(elements, Box::new(CompareTerm::Nil))
    };

    if bytes {
        InteropOp::ChardataBytes {
            term,
            in_encoding,
            out_encoding,
        }
    } else {
        InteropOp::ChardataSize {
            term,
            in_encoding,
            out_encoding,
        }
    }
}

#[ephyra::generator(interop_case_support, metrics = interop_case_metrics)]
pub fn interop_cases() -> impl Gen<Value = InteropCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=2),
            2 => g.int(0usize..=6),
            _ => g.int(0usize..=12),
        };
        let ops = (0..count)
            .map(|_| match g.index(12) {
                0 => InteropOp::ProplistGet {
                    list: gen_proplist(g),
                    key: gen_immediate_key(g),
                    default: gen_compare_term(g, 1),
                },
                1 => InteropOp::MapGet {
                    map: gen_compare_map(g, 0),
                    key: gen_dict_key(g, 0),
                    default: gen_compare_term(g, 1),
                },
                2 => InteropOp::KvGet {
                    kv: match g.index(3) {
                        0 => gen_proplist(g),
                        1 => gen_compare_map(g, 0),
                        _ => gen_compare_term(g, 1),
                    },
                    key: gen_compare_atom_bytes(g),
                    default: gen_compare_term(g, 1),
                },
                3 => InteropOp::IolistSize {
                    term: gen_iolist(g, 0),
                },
                4 => InteropOp::IolistWrite {
                    term: gen_iolist(g, 0),
                },
                5 => InteropOp::ListToString {
                    term: gen_byte_list(g),
                },
                6 => InteropOp::ListToUtf8String {
                    term: gen_codepoint_list(g),
                },
                7 => InteropOp::TermToString {
                    term: match g.index(4) {
                        0 => CompareTerm::Binary({
                            let len = g.int(0usize..=8);
                            draw_bytes(g, len)
                        }),
                        1 => gen_iolist(g, 0),
                        _ => gen_compare_term(g, 1),
                    },
                },
                8 => gen_chardata_op(g, false),
                9 => gen_chardata_op(g, true),
                10 => InteropOp::ProplistGetNoDefault {
                    list: gen_proplist(g),
                    key: gen_immediate_key(g),
                },
                _ => {
                    let entries = g.int(0usize..=6);
                    let mut table = Vec::with_capacity(entries);
                    for _ in 0..entries {
                        let name = gen_compare_atom_bytes(g);
                        let val = g.int(-1000i32..=1000);
                        table.push((name, val));
                    }
                    let default_val = g.int(-1000i32..=1000);
                    let term = if !table.is_empty() && g.bool_with(0.6) {
                        let idx = g.int(0usize..table.len());
                        CompareTerm::Atom(table[idx].0.clone())
                    } else if g.bool_with(0.5) {
                        CompareTerm::Atom(gen_compare_atom_bytes(g))
                    } else {
                        gen_compare_leaf(g)
                    };
                    InteropOp::AtomSelectInt {
                        table,
                        default_val,
                        term,
                    }
                }
            })
            .collect();
        InteropCase { ops }
    })
    .with_shrink(shrink_interop_case)
}

// ---------------------------------------------------------------------------
// temp stack
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TempStackOp {
    Push(u64),
    Pop,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TempStackCase {
    /// -1 selects `temp_stack_init`; otherwise the requested capacity.
    pub capacity: i64,
    pub ops: Vec<TempStackOp>,
}

impl TempStackCase {
    pub fn size(&self) -> u64 {
        self.ops.len() as u64
    }
}

#[ephyra::generator]
pub fn temp_stack_case_support(case: &TempStackCase) -> bool {
    case.ops.len() <= 512 && case.capacity <= 4096
}

pub fn temp_stack_case_metrics(case: &TempStackCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_temp_stack_case(case: &TempStackCase) -> Vec<TempStackCase> {
    let mut candidates = Vec::new();
    let empty = TempStackCase {
        capacity: case.capacity,
        ops: Vec::new(),
    };
    if empty.size() < case.size() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(temp_stack_case_support, metrics = temp_stack_case_metrics)]
pub fn temp_stack_cases() -> impl Gen<Value = TempStackCase> {
    (|g: &mut Source| {
        let capacity = match g.index(6) {
            0 => -1,
            1 => g.int(0i64..=8),
            2 => g.int(0i64..=20),
            3 => *g.pick(&[8i64, 9, 16, 17]),
            4 => g.int(0i64..=256),
            _ => g.int(0i64..=4096),
        };
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=8),
            2 => g.int(0usize..=32),
            _ => g.int(0usize..=256),
        };
        // Simulate the stack depth so pops only occur when non-empty
        // (popping an empty TempStack is undefined).
        let mut depth = 0usize;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            if depth > 0 && g.bool_with(0.45) {
                ops.push(TempStackOp::Pop);
                depth -= 1;
            } else {
                let value = match g.index(5) {
                    0 => 0,
                    1 => u64::MAX,
                    2 => *g.pick(&[1u64, 42, 0xDEADBEEF]),
                    _ => draw_u64(g),
                };
                ops.push(TempStackOp::Push(value));
                depth += 1;
            }
        }
        TempStackCase { capacity, ops }
    })
    .with_shrink(shrink_temp_stack_case)
}

// ---------------------------------------------------------------------------
// intrusive list
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ListOp {
    Prepend(u32),
    Append(u32),
    Remove(u32),
    InsertAfter { anchor: u32, node: u32 },
    InsertBefore { anchor: u32, node: u32 },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ListCase {
    pub node_count: u32,
    pub ops: Vec<ListOp>,
}

impl ListCase {
    pub fn size(&self) -> u64 {
        self.ops.len() as u64
    }
}

#[ephyra::generator]
pub fn list_case_support(case: &ListCase) -> bool {
    case.node_count <= 128 && case.ops.len() <= 512
}

pub fn list_case_metrics(case: &ListCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_list_case(case: &ListCase) -> Vec<ListCase> {
    let mut candidates = Vec::new();
    let empty = ListCase {
        node_count: case.node_count,
        ops: Vec::new(),
    };
    if empty.size() < case.size() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(list_case_support, metrics = list_case_metrics)]
pub fn list_cases() -> impl Gen<Value = ListCase> {
    (|g: &mut Source| {
        let node_count = match g.index(5) {
            0 => 1,
            1 => g.int(1u32..=8),
            2 => g.int(1u32..=32),
            _ => g.int(1u32..=128),
        };
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=8),
            2 => g.int(0usize..=32),
            _ => g.int(0usize..=128),
        };
        // Simulate membership and order so operations are always valid:
        // inserts use free nodes, removes/anchors use live ones.
        let mut model: Vec<u32> = Vec::new();
        let mut in_list = vec![false; node_count as usize];
        let pick_free = |g: &mut Source, in_list: &[bool]| -> Option<u32> {
            let free: Vec<u32> = (0..node_count).filter(|&i| !in_list[i as usize]).collect();
            if free.is_empty() {
                None
            } else {
                Some(free[g.int(0usize..free.len())])
            }
        };
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let insert_kind = g.index(5);
            if model.is_empty() || insert_kind >= 1 {
                let Some(node) = pick_free(g, &in_list) else {
                    // Pool exhausted: remove a random live node instead.
                    let i = g.int(0usize..model.len());
                    let node = model.remove(i);
                    in_list[node as usize] = false;
                    ops.push(ListOp::Remove(node));
                    continue;
                };
                in_list[node as usize] = true;
                match insert_kind {
                    1 => {
                        model.insert(0, node);
                        ops.push(ListOp::Prepend(node));
                    }
                    2 => {
                        model.push(node);
                        ops.push(ListOp::Append(node));
                    }
                    3 if !model.is_empty() => {
                        let at = g.int(0usize..model.len());
                        let anchor = model[at];
                        model.insert(at + 1, node);
                        ops.push(ListOp::InsertAfter { anchor, node });
                    }
                    3 => {
                        model.push(node);
                        ops.push(ListOp::Append(node));
                    }
                    _ if !model.is_empty() => {
                        let at = g.int(0usize..model.len());
                        let anchor = model[at];
                        model.insert(at, node);
                        ops.push(ListOp::InsertBefore { anchor, node });
                    }
                    _ => {
                        model.push(node);
                        ops.push(ListOp::Append(node));
                    }
                }
            } else {
                let i = g.int(0usize..model.len());
                let node = model.remove(i);
                in_list[node as usize] = false;
                ops.push(ListOp::Remove(node));
            }
        }
        ListCase { node_count, ops }
    })
    .with_shrink(shrink_list_case)
}

// ---------------------------------------------------------------------------
// globalcontext atom lookup
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GlobalAtomInsert {
    pub bytes: Vec<u8>,
    pub copy: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GlobalAtomCase {
    pub inserts: Vec<GlobalAtomInsert>,
    pub queries: Vec<Vec<u8>>,
}

impl GlobalAtomCase {
    pub fn size(&self) -> u64 {
        self.inserts
            .iter()
            .map(|i| i.bytes.len() as u64 + 1)
            .sum::<u64>()
            + self.queries.iter().map(|q| q.len() as u64 + 1).sum::<u64>()
    }
}

#[ephyra::generator]
pub fn global_atom_case_support(case: &GlobalAtomCase) -> bool {
    case.inserts.len() <= 64
        && case.queries.len() <= 64
        && case.inserts.iter().all(|i| i.bytes.len() <= 128)
        && case.queries.iter().all(|q| q.len() <= 128)
}

pub fn global_atom_case_metrics(case: &GlobalAtomCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("inserts", case.inserts.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_global_atom_case(case: &GlobalAtomCase) -> Vec<GlobalAtomCase> {
    let mut candidates = Vec::new();
    let empty = GlobalAtomCase {
        inserts: Vec::new(),
        queries: Vec::new(),
    };
    if empty.size() < case.size() {
        candidates.push(empty);
    }
    candidates
}

fn gen_atom_bytes(g: &mut Source) -> Vec<u8> {
    match g.index(6) {
        0 => Vec::new(),
        1 => (*g.pick(&[
            &b"a"[..],
            &b"true"[..],
            &b"false"[..],
            &b"undefined"[..],
            &b"hello"[..],
        ]))
        .to_vec(),
        2 => {
            let len = g.int(0usize..=8);
            draw_bytes(g, len)
        }
        _ => {
            let len = g.int(0usize..=32);
            draw_bytes(g, len)
        }
    }
}

#[ephyra::generator(global_atom_case_support, metrics = global_atom_case_metrics)]
pub fn global_atom_cases() -> impl Gen<Value = GlobalAtomCase> {
    (|g: &mut Source| {
        let insert_count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=16),
        };
        let inserts: Vec<GlobalAtomInsert> = (0..insert_count)
            .map(|_| GlobalAtomInsert {
                bytes: gen_atom_bytes(g),
                copy: g.bool_with(0.5),
            })
            .collect();
        let query_count = g.int(0usize..=16);
        let queries = (0..query_count)
            .map(|_| {
                if !inserts.is_empty() && g.bool_with(0.5) {
                    let i = g.int(0usize..inserts.len());
                    inserts[i].bytes.clone()
                } else {
                    gen_atom_bytes(g)
                }
            })
            .collect();
        GlobalAtomCase { inserts, queries }
    })
    .with_shrink(shrink_global_atom_case)
}

// ---------------------------------------------------------------------------
// refc binary refcounts
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RefcOp {
    Add(u64),
    Sub(u64),
    Or(u64),
    Cas { expected: u64, desired: u64 },
    Increment,
    Decrement,
    GetCount,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RefcCase {
    pub size: usize,
    pub ops: Vec<RefcOp>,
}

impl RefcCase {
    pub fn size(&self) -> u64 {
        self.ops.len() as u64
    }
}

#[ephyra::generator]
pub fn refc_case_support(case: &RefcCase) -> bool {
    case.size <= 1024 && case.ops.len() <= 256
}

pub fn refc_case_metrics(case: &RefcCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_refc_case(case: &RefcCase) -> Vec<RefcCase> {
    let mut candidates = Vec::new();
    let empty = RefcCase {
        size: case.size,
        ops: Vec::new(),
    };
    if empty.size() < case.size() {
        candidates.push(empty);
    }
    candidates
}

fn gen_refc_delta(g: &mut Source) -> u64 {
    match g.index(5) {
        0 => *g.pick(&[0u64, 1, 2, 3]),
        1 => g.int(0u64..=100),
        2 => g.int(0u64..=100000),
        3 => *g.pick(&[1u64 << 48, (1u64 << 63) - 1, u64::MAX - 1]),
        _ => draw_u64(g),
    }
}

#[ephyra::generator(refc_case_support, metrics = refc_case_metrics)]
pub fn refc_cases() -> impl Gen<Value = RefcCase> {
    (|g: &mut Source| {
        let size = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=16),
            _ => g.int(0usize..=256),
        };
        let count = g.int(0usize..=64);
        // Simulate the packed word (plain binary: the word is the count) so
        // decrements only happen above zero and generation stops at the
        // decrement that frees the binary.
        let mut word: u64 = 0;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(7) {
                0 => {
                    let delta = gen_refc_delta(g);
                    word = word.wrapping_add(delta);
                    ops.push(RefcOp::Add(delta));
                }
                1 => {
                    let delta = gen_refc_delta(g);
                    word = word.wrapping_sub(delta);
                    ops.push(RefcOp::Sub(delta));
                }
                2 => {
                    let mask = match g.index(4) {
                        0 => 1u64 << 48,
                        1 => 1u64 << 63,
                        2 => g.int(0u64..=0xFFFF),
                        _ => draw_u64(g),
                    };
                    word |= mask;
                    ops.push(RefcOp::Or(mask));
                }
                3 => {
                    let expected = if g.bool_with(0.5) {
                        word
                    } else {
                        gen_refc_delta(g)
                    };
                    let desired = gen_refc_delta(g);
                    if word == expected {
                        word = desired;
                    }
                    ops.push(RefcOp::Cas { expected, desired });
                }
                4 => {
                    word = word.wrapping_add(1);
                    ops.push(RefcOp::Increment);
                }
                5 if word >= 1 && word <= 1_000_000 => {
                    word -= 1;
                    ops.push(RefcOp::Decrement);
                    if word == 0 {
                        break;
                    }
                }
                _ => ops.push(RefcOp::GetCount),
            }
        }
        RefcCase { size, ops }
    })
    .with_shrink(shrink_refc_case)
}

// ---------------------------------------------------------------------------
// term predicates and conversions
// ---------------------------------------------------------------------------

pub const TQ_IS_ATOM: u8 = 0;
pub const TQ_IS_NIL: u8 = 1;
pub const TQ_IS_NONEMPTY_LIST: u8 = 2;
pub const TQ_IS_LIST: u8 = 3;
pub const TQ_IS_BOXED: u8 = 4;
pub const TQ_IS_BITSTRING: u8 = 5;
pub const TQ_IS_BINARY: u8 = 6;
pub const TQ_IS_REFC_BINARY: u8 = 7;
pub const TQ_IS_HEAP_BINARY: u8 = 8;
pub const TQ_IS_SUB_BINARY: u8 = 9;
pub const TQ_IS_INT: u8 = 10;
pub const TQ_IS_INTEGER: u8 = 11;
pub const TQ_IS_BOXED_INTEGER: u8 = 12;
pub const TQ_IS_ANY_INTEGER: u8 = 13;
pub const TQ_IS_INT32: u8 = 14;
pub const TQ_IS_INT64: u8 = 15;
pub const TQ_IS_UINT8: u8 = 16;
pub const TQ_IS_NON_NEG_INT: u8 = 17;
pub const TQ_IS_POS_INT: u8 = 18;
pub const TQ_IS_NEG_INT: u8 = 19;
pub const TQ_IS_POS_BOXED_INTEGER: u8 = 20;
pub const TQ_IS_NEG_BOXED_INTEGER: u8 = 21;
pub const TQ_IS_LOCAL_PID: u8 = 22;
pub const TQ_IS_PID: u8 = 23;
pub const TQ_IS_LOCAL_PORT: u8 = 24;
pub const TQ_IS_PORT: u8 = 25;
pub const TQ_IS_LOCAL_PID_OR_PORT: u8 = 26;
pub const TQ_IS_TUPLE: u8 = 27;
pub const TQ_IS_LOCAL_REFERENCE: u8 = 28;
pub const TQ_IS_REFERENCE: u8 = 29;
pub const TQ_IS_FUNCTION: u8 = 30;
pub const TQ_IS_FLOAT: u8 = 31;
pub const TQ_IS_CATCH_LABEL: u8 = 32;
pub const TQ_IS_EXTERNAL: u8 = 33;
pub const TQ_IS_MAP: u8 = 34;
pub const TQ_LIST_LENGTH: u8 = 35;
pub const TQ_CONV_TO_FLOAT: u8 = 36;
pub const TQ_TO_INT64: u8 = 37;
pub const TQ_TUPLE_ARITY: u8 = 38;
pub const TQ_IS_EXTERNAL_PID: u8 = 39;
pub const TQ_IS_EXTERNAL_PORT: u8 = 40;
pub const TQ_IS_EXTERNAL_REFERENCE: u8 = 41;
pub const TQ_IS_PROCESS_REFERENCE: u8 = 42;
pub const TQ_IS_RESOURCE_REFERENCE: u8 = 43;
pub const TQ_IS_FUN: u8 = 44;
pub const TQ_IS_EXTERNAL_FUN: u8 = 45;
pub const TQ_IS_ANY_POS_INTEGER: u8 = 46;
pub const TQ_IS_ANY_NEG_INTEGER: u8 = 47;
pub const TQ_IS_ANY_NON_NEG_INTEGER: u8 = 48;
pub const TQ_TO_INT32: u8 = 49;
pub const TQ_TO_UINT32: u8 = 50;
pub const TQ_TO_UINT64: u8 = 51;
pub const TQ_MAYBE_UNBOX_INT64: u8 = 52;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TermQueryOp {
    Predicate { kind: u8, term: CompareTerm },
    ListLength { term: CompareTerm },
    ConvToFloat { term: CompareTerm },
    ToInt64 { term: CompareTerm },
    ToInt32 { term: CompareTerm },
    ToUint32 { term: CompareTerm },
    ToUint64 { term: CompareTerm },
    MaybeUnboxInt64 { term: CompareTerm },
    TupleArity { term: CompareTerm },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TermQueryCase {
    pub ops: Vec<TermQueryOp>,
}

pub fn encode_term_query_ops(case: &TermQueryCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            TermQueryOp::Predicate { kind, term } => {
                out.push(*kind);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ListLength { term } => {
                out.push(TQ_LIST_LENGTH);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ConvToFloat { term } => {
                out.push(TQ_CONV_TO_FLOAT);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ToInt64 { term } => {
                out.push(TQ_TO_INT64);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ToInt32 { term } => {
                out.push(TQ_TO_INT32);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ToUint32 { term } => {
                out.push(TQ_TO_UINT32);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::ToUint64 { term } => {
                out.push(TQ_TO_UINT64);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::MaybeUnboxInt64 { term } => {
                out.push(TQ_MAYBE_UNBOX_INT64);
                encode_compare_term(term, &mut out);
            }
            TermQueryOp::TupleArity { term } => {
                out.push(TQ_TUPLE_ARITY);
                encode_compare_term(term, &mut out);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn term_query_case_support(case: &TermQueryCase) -> bool {
    case.ops.len() <= 256
        && case.ops.iter().all(|op| match op {
            TermQueryOp::Predicate { kind, .. } => {
                *kind <= TQ_IS_MAP
                    || (TQ_IS_EXTERNAL_PID..=TQ_IS_ANY_NON_NEG_INTEGER).contains(kind)
            }
            TermQueryOp::ListLength { .. } => true,
            TermQueryOp::ConvToFloat { term } => {
                matches!(
                    term,
                    CompareTerm::Int(_) | CompareTerm::BigInt { .. } | CompareTerm::Float(_)
                )
            }
            TermQueryOp::ToInt64 { term } | TermQueryOp::MaybeUnboxInt64 { term } => {
                matches!(term, CompareTerm::Int(_))
            }
            TermQueryOp::ToInt32 { term } => {
                matches!(term, CompareTerm::Int(v) if i32::try_from(*v).is_ok())
            }
            TermQueryOp::ToUint32 { term } => {
                matches!(term, CompareTerm::Int(v) if u32::try_from(*v).is_ok())
            }
            TermQueryOp::ToUint64 { term } => match term {
                CompareTerm::Int(v) => *v >= 0,
                CompareTerm::BigInt { neg, digits } => !neg && digits.len() == 2,
                _ => false,
            },
            TermQueryOp::TupleArity { term } => matches!(term, CompareTerm::Tuple(_)),
        })
}

pub fn term_query_case_metrics(case: &TermQueryCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_term_query_case(case: &TermQueryCase) -> Vec<TermQueryCase> {
    let mut candidates = Vec::new();
    let empty = TermQueryCase { ops: Vec::new() };
    if encode_term_query_ops(&empty).len() < encode_term_query_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(term_query_case_support, metrics = term_query_case_metrics)]
pub fn term_query_cases() -> impl Gen<Value = TermQueryCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=24),
        };
        let ops = (0..count)
            .map(|_| match g.index(13) {
                0 => TermQueryOp::Predicate {
                    kind: g.int(0u8..=TQ_IS_MAP),
                    term: gen_compare_term(g, 0),
                },
                1 => TermQueryOp::ListLength {
                    term: gen_compare_term(g, 0),
                },
                2 => TermQueryOp::ConvToFloat {
                    term: match gen_compare_leaf(g) {
                        t @ (CompareTerm::Int(_)
                        | CompareTerm::BigInt { .. }
                        | CompareTerm::Float(_)) => t,
                        _ => CompareTerm::Int(g.int(i64::MIN..=i64::MAX)),
                    },
                },
                3 => TermQueryOp::ToInt64 {
                    term: match gen_compare_leaf(g) {
                        CompareTerm::Int(v) => CompareTerm::Int(v),
                        _ => CompareTerm::Int(g.int(i64::MIN..=i64::MAX)),
                    },
                },
                4 => TermQueryOp::TupleArity {
                    term: match gen_compare_term(g, 0) {
                        t @ CompareTerm::Tuple(_) => t,
                        _ => CompareTerm::Tuple(vec![gen_compare_leaf(g)]),
                    },
                },
                5 => TermQueryOp::Predicate {
                    kind: *g.pick(&[
                        TQ_IS_EXTERNAL,
                        TQ_IS_EXTERNAL_PID,
                        TQ_IS_EXTERNAL_PORT,
                        TQ_IS_EXTERNAL_REFERENCE,
                        TQ_IS_PROCESS_REFERENCE,
                        TQ_IS_RESOURCE_REFERENCE,
                        TQ_IS_FUN,
                        TQ_IS_EXTERNAL_FUN,
                        TQ_IS_CATCH_LABEL,
                        TQ_IS_PID,
                        TQ_IS_REFERENCE,
                        TQ_IS_BOXED,
                    ]),
                    term: match g.index(4) {
                        0 => CompareTerm::ExternalPid,
                        1 => CompareTerm::ExternalRef,
                        2 => CompareTerm::Fun(g.int(0u8..=4)),
                        _ => gen_compare_leaf(g),
                    },
                },
                6 => TermQueryOp::Predicate {
                    kind: *g.pick(&[
                        TQ_IS_ANY_POS_INTEGER,
                        TQ_IS_ANY_NEG_INTEGER,
                        TQ_IS_ANY_NON_NEG_INTEGER,
                        TQ_IS_ANY_INTEGER,
                        TQ_IS_BOXED_INTEGER,
                        TQ_IS_POS_BOXED_INTEGER,
                        TQ_IS_NEG_BOXED_INTEGER,
                        TQ_IS_INT64,
                    ]),
                    term: if g.bool() {
                        gen_compare_bigint(g)
                    } else {
                        CompareTerm::Int(g.int(i64::MIN..=i64::MAX))
                    },
                },
                7 => TermQueryOp::ToInt32 {
                    term: CompareTerm::Int(g.int(i32::MIN as i64..=i32::MAX as i64)),
                },
                8 => TermQueryOp::ToUint32 {
                    term: CompareTerm::Int(g.int(0i64..=u32::MAX as i64)),
                },
                9 => {
                    if g.bool_with(0.4) {
                        let hi = g.int(0x8000_0000u32..=u32::MAX);
                        let lo = g.int(0u32..=u32::MAX);
                        TermQueryOp::ToUint64 {
                            term: CompareTerm::BigInt {
                                neg: false,
                                digits: vec![lo, hi],
                            },
                        }
                    } else {
                        TermQueryOp::ToUint64 {
                            term: CompareTerm::Int(g.int(0i64..=i64::MAX)),
                        }
                    }
                }
                10 => TermQueryOp::MaybeUnboxInt64 {
                    term: CompareTerm::Int(g.int(i64::MIN..=i64::MAX)),
                },
                _ => TermQueryOp::Predicate {
                    kind: g.int(0u8..=TQ_IS_MAP),
                    term: gen_compare_term(g, 0),
                },
            })
            .collect();
        TermQueryCase { ops }
    })
    .with_shrink(shrink_term_query_case)
}

// ---------------------------------------------------------------------------
// ETS tables
// ---------------------------------------------------------------------------

pub const ETS_OP_CREATE: u8 = 0;
pub const ETS_OP_INSERT: u8 = 1;
pub const ETS_OP_LOOKUP: u8 = 2;
pub const ETS_OP_MEMBER: u8 = 3;
pub const ETS_OP_TAKE: u8 = 4;
pub const ETS_OP_DELETE: u8 = 5;
pub const ETS_OP_DELETE_OBJECT: u8 = 6;
pub const ETS_OP_DELETE_TABLE: u8 = 7;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum EtsOp {
    Create {
        name: CompareTerm,
        named: bool,
        table_type: u8,
        access: u8,
        key_index: u32,
    },
    Insert {
        slot: u8,
        entry: CompareTerm,
        as_new: bool,
    },
    Lookup {
        slot: u8,
        key: CompareTerm,
    },
    Member {
        slot: u8,
        key: CompareTerm,
    },
    Take {
        slot: u8,
        key: CompareTerm,
    },
    Delete {
        slot: u8,
        key: CompareTerm,
    },
    DeleteObject {
        slot: u8,
        tuple: CompareTerm,
    },
    DeleteTable {
        slot: u8,
    },
    UpdateElement {
        slot: u8,
        key: CompareTerm,
        spec: CompareTerm,
        default: Option<CompareTerm>,
    },
    UpdateCounter {
        slot: u8,
        key: CompareTerm,
        op: CompareTerm,
        default: Option<CompareTerm>,
    },
    LookupElement {
        slot: u8,
        key: CompareTerm,
        index: CompareTerm,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EtsCase {
    pub ops: Vec<EtsOp>,
}

pub fn encode_ets_ops(case: &EtsCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            EtsOp::Create {
                name,
                named,
                table_type,
                access,
                key_index,
            } => {
                out.push(ETS_OP_CREATE);
                encode_compare_term(name, &mut out);
                out.push(u8::from(*named));
                out.push(*table_type);
                out.push(*access);
                out.extend_from_slice(&key_index.to_le_bytes());
            }
            EtsOp::Insert {
                slot,
                entry,
                as_new,
            } => {
                out.push(ETS_OP_INSERT);
                out.push(*slot);
                encode_compare_term(entry, &mut out);
                out.push(u8::from(*as_new));
            }
            EtsOp::Lookup { slot, key } => {
                out.push(ETS_OP_LOOKUP);
                out.push(*slot);
                encode_compare_term(key, &mut out);
            }
            EtsOp::Member { slot, key } => {
                out.push(ETS_OP_MEMBER);
                out.push(*slot);
                encode_compare_term(key, &mut out);
            }
            EtsOp::Take { slot, key } => {
                out.push(ETS_OP_TAKE);
                out.push(*slot);
                encode_compare_term(key, &mut out);
            }
            EtsOp::Delete { slot, key } => {
                out.push(ETS_OP_DELETE);
                out.push(*slot);
                encode_compare_term(key, &mut out);
            }
            EtsOp::DeleteObject { slot, tuple } => {
                out.push(ETS_OP_DELETE_OBJECT);
                out.push(*slot);
                encode_compare_term(tuple, &mut out);
            }
            EtsOp::DeleteTable { slot } => {
                out.push(ETS_OP_DELETE_TABLE);
                out.push(*slot);
            }
            EtsOp::UpdateElement {
                slot,
                key,
                spec,
                default,
            } => {
                out.push(8);
                out.push(*slot);
                encode_compare_term(key, &mut out);
                encode_compare_term(spec, &mut out);
                out.push(u8::from(default.is_some()));
                if let Some(default) = default {
                    encode_compare_term(default, &mut out);
                }
            }
            EtsOp::LookupElement { slot, key, index } => {
                out.push(10);
                out.push(*slot);
                encode_compare_term(key, &mut out);
                encode_compare_term(index, &mut out);
            }
            EtsOp::UpdateCounter {
                slot,
                key,
                op,
                default,
            } => {
                out.push(9);
                out.push(*slot);
                encode_compare_term(key, &mut out);
                encode_compare_term(op, &mut out);
                out.push(u8::from(default.is_some()));
                if let Some(default) = default {
                    encode_compare_term(default, &mut out);
                }
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn ets_case_support(case: &EtsCase) -> bool {
    case.ops.len() <= 256
}

pub fn ets_case_metrics(case: &EtsCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_ets_case(case: &EtsCase) -> Vec<EtsCase> {
    let mut candidates = Vec::new();
    let empty = EtsCase { ops: Vec::new() };
    if encode_ets_ops(&empty).len() < encode_ets_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

fn gen_ets_key(g: &mut Source) -> CompareTerm {
    match g.index(10) {
        0 => CompareTerm::Int(*g.pick(&[-1i64, 0, 1, 2, 3])),
        1 => CompareTerm::Int(g.int(0i64..=4)),
        2 => CompareTerm::Float(g.pick(&[0.0f64, -0.0, 1.0]).to_bits()),
        3 => CompareTerm::Atom(g.pick(&[&b"a"[..], &b"b"[..]]).to_vec()),
        4 => CompareTerm::Binary(vec![g.int(0u8..=3)]),
        5 => CompareTerm::Tuple(vec![CompareTerm::Int(1)]),
        6 => CompareTerm::ExternalPid,
        7 => CompareTerm::ExternalRef,
        8 => {
            let tail = if g.bool_with(0.7) {
                CompareTerm::Nil
            } else {
                CompareTerm::Int(g.int(0i64..=2))
            };
            CompareTerm::List(
                vec![CompareTerm::Int(g.int(0i64..=1)), CompareTerm::Atom(b"a".to_vec())],
                Box::new(tail),
            )
        }
        9 => {
            let count = g.int(0usize..=2);
            CompareTerm::Map(
                (0..count)
                    .map(|i| (CompareTerm::Int(i as i64), gen_compare_leaf(g)))
                    .collect(),
            )
        }
        _ => gen_compare_leaf(g),
    }
}

fn gen_ets_entry(g: &mut Source, key_index: u32) -> CompareTerm {
    let arity = match g.index(6) {
        0 => key_index as usize,
        1 => (key_index + 1) as usize,
        2 => (key_index + 1) as usize + g.int(0usize..=2),
        _ => g.int(1usize..=4),
    };
    let items: Vec<CompareTerm> = (0..arity)
        .map(|i| {
            if i as u32 == key_index {
                gen_ets_key(g)
            } else {
                gen_compare_leaf(g)
            }
        })
        .collect();
    CompareTerm::Tuple(items)
}

struct EtsSimTable {
    table_type: u8,
    key_index: u32,
    named: bool,
    name: Vec<u8>,
    alive: bool,
    entries: Vec<CompareTerm>,
}

fn ets_sim_key(entry: &CompareTerm, key_index: u32) -> Option<&CompareTerm> {
    match entry {
        CompareTerm::Tuple(items) => items.get(key_index as usize),
        _ => None,
    }
}

fn ets_sim_insert(table: &mut EtsSimTable, entry: &CompareTerm, as_new: bool) -> bool {
    if !table.alive {
        return false;
    }
    let Some(key) = ets_sim_key(entry, table.key_index).cloned() else {
        return false;
    };
    if as_new
        && table.entries.iter().any(|e| {
            ets_sim_key(e, table.key_index)
                .is_some_and(|k| compare_term_values(k, &key, true) == std::cmp::Ordering::Equal)
        })
    {
        return false;
    }
    match table.table_type {
        2 => {
            // bag: an exact duplicate tuple is ignored
            if table
                .entries
                .iter()
                .any(|e| compare_term_values(e, entry, true) == std::cmp::Ordering::Equal)
            {
                return true;
            }
            table.entries.push(entry.clone());
        }
        3 => table.entries.push(entry.clone()),
        _ => {
            table.entries.retain(|e| {
                ets_sim_key(e, table.key_index)
                    .is_none_or(|k| compare_term_values(k, &key, true) != std::cmp::Ordering::Equal)
            });
            table.entries.push(entry.clone());
        }
    }
    true
}

#[ephyra::generator(ets_case_support, metrics = ets_case_metrics)]
pub fn ets_cases() -> impl Gen<Value = EtsCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=6),
            _ => g.int(0usize..=48),
        };
        let mut tables: Vec<EtsSimTable> = Vec::new();
        let mut creates = 0u32;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let create = tables.is_empty() || (tables.len() < 8 && g.index(10) == 0);
            if create {
                let named = g.bool_with(0.6);
                let alive_named: Vec<Vec<u8>> = tables
                    .iter()
                    .filter(|t| t.alive && t.named)
                    .map(|t| t.name.clone())
                    .collect();
                // Occasionally reuse an alive named table's name to exercise
                // ETS_TABLE_NAME_EXISTS, without ever reusing a deleted name
                // (so old named slots cannot alias a new table).
                let name = if named && !alive_named.is_empty() && g.bool_with(0.3) {
                    alive_named[g.int(0usize..alive_named.len())].clone()
                } else {
                    creates += 1;
                    format!("t{creates}").into_bytes()
                };
                let table_type = g.index(4) as u8;
                let access = g.index(3) as u8;
                let key_index = match g.index(4) {
                    0 => 0,
                    1 => 0,
                    2 => 1,
                    _ => 2,
                };
                let duplicate =
                    named && tables.iter().any(|t| t.alive && t.named && t.name == name);
                ops.push(EtsOp::Create {
                    name: CompareTerm::Atom(name.clone()),
                    named,
                    table_type,
                    access,
                    key_index,
                });
                if !duplicate {
                    tables.push(EtsSimTable {
                        table_type,
                        key_index,
                        named,
                        name,
                        alive: true,
                        entries: Vec::new(),
                    });
                }
                continue;
            }
            let slot = g.int(0usize..tables.len()) as u8;
            let key_of = |g: &mut Source, table: &EtsSimTable| -> CompareTerm {
                if !table.entries.is_empty() && g.bool_with(0.5) {
                    let i = g.int(0usize..table.entries.len());
                    ets_sim_key(&table.entries[i], table.key_index)
                        .cloned()
                        .unwrap_or_else(|| gen_ets_key(g))
                } else {
                    gen_ets_key(g)
                }
            };
            match g.index(13) {
                0..=2 => {
                    let entry = gen_ets_entry(g, tables[slot as usize].key_index);
                    ets_sim_insert(&mut tables[slot as usize], &entry, false);
                    ops.push(EtsOp::Insert {
                        slot,
                        entry,
                        as_new: false,
                    });
                }
                3 => {
                    let entry = gen_ets_entry(g, tables[slot as usize].key_index);
                    ets_sim_insert(&mut tables[slot as usize], &entry, true);
                    ops.push(EtsOp::Insert {
                        slot,
                        entry,
                        as_new: true,
                    });
                }
                4..=5 => {
                    let key = key_of(g, &tables[slot as usize]);
                    ops.push(EtsOp::Lookup { slot, key });
                }
                6 => {
                    let key = key_of(g, &tables[slot as usize]);
                    ops.push(EtsOp::Member { slot, key });
                }
                7 => {
                    let key = key_of(g, &tables[slot as usize]);
                    let table = &mut tables[slot as usize];
                    if table.alive {
                        let key_index = table.key_index;
                        table.entries.retain(|e| {
                            ets_sim_key(e, key_index).is_none_or(|k| {
                                compare_term_values(k, &key, true) != std::cmp::Ordering::Equal
                            })
                        });
                    }
                    ops.push(EtsOp::Take { slot, key });
                }
                8 => {
                    let key = key_of(g, &tables[slot as usize]);
                    let table = &mut tables[slot as usize];
                    if table.alive {
                        let key_index = table.key_index;
                        table.entries.retain(|e| {
                            ets_sim_key(e, key_index).is_none_or(|k| {
                                compare_term_values(k, &key, true) != std::cmp::Ordering::Equal
                            })
                        });
                    }
                    ops.push(EtsOp::Delete { slot, key });
                }
                9 => {
                    let key = key_of(g, &tables[slot as usize]);
                    let key_index = tables[slot as usize].key_index;
                    let gen_spec = |g: &mut Source| -> CompareTerm {
                        let pos_term = match g.index(6) {
                            0 => CompareTerm::Int(0),
                            1 => CompareTerm::Int((key_index + 1) as i64),
                            2 => CompareTerm::Int(g.int(1i64..=4)),
                            3 => CompareTerm::Int(99),
                            4 => CompareTerm::Int(1i64 << 62),
                            _ => CompareTerm::Atom(b"x".to_vec()),
                        };
                        match g.index(4) {
                            0 => CompareTerm::Tuple(vec![pos_term, gen_compare_leaf(g)]),
                            1 => CompareTerm::List(
                                vec![CompareTerm::Tuple(vec![pos_term, gen_compare_leaf(g)])],
                                Box::new(CompareTerm::Nil),
                            ),
                            _ => CompareTerm::Tuple(vec![pos_term, gen_compare_leaf(g)]),
                        }
                    };
                    let spec = gen_spec(g);
                    let default = if g.bool_with(0.5) {
                        let arity = g.int(0usize..=4);
                        Some(CompareTerm::Tuple(
                            (0..arity).map(|_| gen_compare_leaf(g)).collect(),
                        ))
                    } else {
                        None
                    };
                    ops.push(EtsOp::UpdateElement {
                        slot,
                        key,
                        spec,
                        default,
                    });
                }
                10 => {
                    let key = key_of(g, &tables[slot as usize]);
                    let key_index = tables[slot as usize].key_index;
                    let gen_pos = |g: &mut Source| -> CompareTerm {
                        match g.index(5) {
                            0 => CompareTerm::Int((key_index + 1) as i64),
                            1 => CompareTerm::Int(g.int(1i64..=5)),
                            2 => CompareTerm::Int(0),
                            3 => CompareTerm::Int(1i64 << 62),
                            _ => CompareTerm::Atom(b"x".to_vec()),
                        }
                    };
                    let gen_incr = |g: &mut Source| -> CompareTerm {
                        match g.index(5) {
                            0 => CompareTerm::Int(*g.pick(&[1i64, -1, 2, -3])),
                            1 => CompareTerm::Int(g.int(-10i64..=10)),
                            2 => CompareTerm::Int(*g.pick(&[i64::MAX, (1 << 59) - 1])),
                            3 => CompareTerm::Int(*g.pick(&[i64::MIN, -(1 << 59)])),
                            _ => gen_compare_leaf(g),
                        }
                    };
                    let op_term = match g.index(5) {
                        0 => gen_incr(g),
                        1 => CompareTerm::Tuple(vec![gen_pos(g), gen_incr(g)]),
                        2 => CompareTerm::Tuple(vec![
                            gen_pos(g),
                            gen_incr(g),
                            CompareTerm::Int(g.int(-5i64..=5)),
                            CompareTerm::Int(g.int(-5i64..=5)),
                        ]),
                        3 => {
                            let gen_item = |g: &mut Source| match g.index(6) {
                                0 => gen_compare_leaf(g),
                                _ => CompareTerm::Tuple(vec![gen_pos(g), gen_incr(g)]),
                            };
                            let items = vec![gen_item(g), gen_item(g)];
                            let tail = match g.index(6) {
                                0 => CompareTerm::Atom(b"x".to_vec()),
                                _ => CompareTerm::Nil,
                            };
                            CompareTerm::List(items, Box::new(tail))
                        }
                        _ => CompareTerm::Atom(b"x".to_vec()),
                    };
                    let default = if g.bool_with(0.5) {
                        let arity = g.int(0usize..=4);
                        Some(CompareTerm::Tuple(
                            (0..arity).map(|_| gen_compare_leaf(g)).collect(),
                        ))
                    } else {
                        None
                    };
                    ops.push(EtsOp::UpdateCounter {
                        slot,
                        key,
                        op: op_term,
                        default,
                    });
                }
                11 => {
                    let key = key_of(g, &tables[slot as usize]);
                    let index = match g.index(6) {
                        0 => CompareTerm::Int(0),
                        1 => CompareTerm::Int(1),
                        2 => CompareTerm::Int(g.int(1i64..=5)),
                        3 => CompareTerm::Int(-1),
                        4 => CompareTerm::Int(1i64 << 62),
                        _ => gen_compare_leaf(g),
                    };
                    ops.push(EtsOp::LookupElement { slot, key, index });
                }
                _ => {
                    if g.bool_with(0.3) {
                        tables[slot as usize].alive = false;
                        ops.push(EtsOp::DeleteTable { slot });
                    } else {
                        let table = &tables[slot as usize];
                        let tuple = if !table.entries.is_empty() && g.bool_with(0.6) {
                            let i = g.int(0usize..table.entries.len());
                            table.entries[i].clone()
                        } else {
                            gen_ets_entry(g, table.key_index)
                        };
                        let table = &mut tables[slot as usize];
                        if table.alive {
                            table.entries.retain(|e| {
                                compare_term_values(e, &tuple, true) != std::cmp::Ordering::Equal
                            });
                        }
                        ops.push(EtsOp::DeleteObject { slot, tuple });
                    }
                }
            }
        }
        EtsCase { ops }
    })
    .with_shrink(shrink_ets_case)
}

// ---------------------------------------------------------------------------
// mailbox
// ---------------------------------------------------------------------------

pub const MAILBOX_OP_SEND: u8 = 0;
pub const MAILBOX_OP_PROCESS: u8 = 1;
pub const MAILBOX_OP_PEEK: u8 = 2;
pub const MAILBOX_OP_NEXT: u8 = 3;
pub const MAILBOX_OP_REMOVE: u8 = 4;
pub const MAILBOX_OP_HAS_NEXT: u8 = 5;
pub const MAILBOX_OP_LEN: u8 = 6;
pub const MAILBOX_OP_NORMAL_LEN: u8 = 7;
pub const MAILBOX_OP_RESET: u8 = 8;
pub const MAILBOX_OP_FIRST: u8 = 9;
pub const MAILBOX_OP_SEND_TERM_SIGNAL: u8 = 10;
pub const MAILBOX_OP_SEND_IMMEDIATE_SIGNAL: u8 = 11;
pub const MAILBOX_OP_SEND_REF_SIGNAL: u8 = 12;
pub const MAILBOX_OP_SEND_IMMEDIATE_REF_SIGNAL: u8 = 13;
pub const MAILBOX_OP_SEND_MONITOR_SIGNAL: u8 = 14;
pub const MAILBOX_OP_SEND_EMPTY_SIGNAL: u8 = 15;
pub const MAILBOX_OP_SEND_PROCESS_INFO_SIGNAL: u8 = 16;
pub const MAILBOX_OP_PENDING: u8 = 17;
pub const MAILBOX_OP_REQUEUE: u8 = 18;
pub const MAILBOX_OP_DISPOSE_PENDING: u8 = 19;
pub const MAILBOX_OP_DISPOSE_PENDING_UNSENT: u8 = 20;
pub const MAILBOX_OP_DESTROY_MAILBOX: u8 = 21;
pub const MAILBOX_OP_COLLECT: u8 = 22;
pub const MAILBOX_OP_REFC_STATS: u8 = 23;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum MailboxSignal {
    Term {
        msg_type: u8,
        term: CompareTerm,
    },
    Immediate {
        msg_type: u8,
        immediate: CompareTerm,
    },
    Ref {
        msg_type: u8,
        ref_ticks: u64,
    },
    ImmediateRef {
        msg_type: u8,
        immediate: CompareTerm,
        ref_ticks: u64,
    },
    Monitor {
        msg_type: u8,
    },
    Empty {
        msg_type: u8,
    },
    ProcessInfo {
        sender_pid: i32,
        mode: u8,
        atoms: Vec<CompareTerm>,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum MailboxOp {
    Send(CompareTerm),
    SendSignal(MailboxSignal),
    Process,
    Peek,
    Next,
    Remove,
    HasNext,
    Len,
    NormalLen,
    Reset,
    First,
    Pending,
    Requeue,
    DisposePending,
    DisposePendingUnsent,
    DestroyMailbox,
    Collect,
    RefcStats,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MailboxCase {
    pub ops: Vec<MailboxOp>,
}

fn encode_mailbox_signal(signal: &MailboxSignal, out: &mut Vec<u8>) {
    match signal {
        MailboxSignal::Term { msg_type, term } => {
            out.push(MAILBOX_OP_SEND_TERM_SIGNAL);
            out.push(*msg_type);
            encode_compare_term(term, out);
        }
        MailboxSignal::Immediate { msg_type, immediate } => {
            out.push(MAILBOX_OP_SEND_IMMEDIATE_SIGNAL);
            out.push(*msg_type);
            encode_compare_term(immediate, out);
        }
        MailboxSignal::Ref { msg_type, ref_ticks } => {
            out.push(MAILBOX_OP_SEND_REF_SIGNAL);
            out.push(*msg_type);
            out.extend_from_slice(&ref_ticks.to_le_bytes());
        }
        MailboxSignal::ImmediateRef {
            msg_type,
            immediate,
            ref_ticks,
        } => {
            out.push(MAILBOX_OP_SEND_IMMEDIATE_REF_SIGNAL);
            out.push(*msg_type);
            encode_compare_term(immediate, out);
            out.extend_from_slice(&ref_ticks.to_le_bytes());
        }
        MailboxSignal::Monitor { msg_type } => {
            out.push(MAILBOX_OP_SEND_MONITOR_SIGNAL);
            out.push(*msg_type);
        }
        MailboxSignal::Empty { msg_type } => {
            out.push(MAILBOX_OP_SEND_EMPTY_SIGNAL);
            out.push(*msg_type);
        }
        MailboxSignal::ProcessInfo {
            sender_pid,
            mode,
            atoms,
        } => {
            out.push(MAILBOX_OP_SEND_PROCESS_INFO_SIGNAL);
            out.extend_from_slice(&(*sender_pid as u32).to_le_bytes());
            out.push(*mode);
            out.push(atoms.len() as u8);
            for atom in atoms {
                encode_compare_term(atom, out);
            }
        }
    }
}

pub fn encode_mailbox_ops(case: &MailboxCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            MailboxOp::Send(term) => {
                out.push(MAILBOX_OP_SEND);
                encode_compare_term(term, &mut out);
            }
            MailboxOp::SendSignal(signal) => encode_mailbox_signal(signal, &mut out),
            MailboxOp::Process => out.push(MAILBOX_OP_PROCESS),
            MailboxOp::Peek => out.push(MAILBOX_OP_PEEK),
            MailboxOp::Next => out.push(MAILBOX_OP_NEXT),
            MailboxOp::Remove => out.push(MAILBOX_OP_REMOVE),
            MailboxOp::HasNext => out.push(MAILBOX_OP_HAS_NEXT),
            MailboxOp::Len => out.push(MAILBOX_OP_LEN),
            MailboxOp::NormalLen => out.push(MAILBOX_OP_NORMAL_LEN),
            MailboxOp::Reset => out.push(MAILBOX_OP_RESET),
            MailboxOp::First => out.push(MAILBOX_OP_FIRST),
            MailboxOp::Pending => out.push(MAILBOX_OP_PENDING),
            MailboxOp::Requeue => out.push(MAILBOX_OP_REQUEUE),
            MailboxOp::DisposePending => out.push(MAILBOX_OP_DISPOSE_PENDING),
            MailboxOp::DisposePendingUnsent => {
                out.push(MAILBOX_OP_DISPOSE_PENDING_UNSENT)
            }
            MailboxOp::DestroyMailbox => out.push(MAILBOX_OP_DESTROY_MAILBOX),
            MailboxOp::Collect => out.push(MAILBOX_OP_COLLECT),
            MailboxOp::RefcStats => out.push(MAILBOX_OP_REFC_STATS),
        }
    }
    out
}

fn mailbox_signal_supported(signal: &MailboxSignal) -> bool {
    match signal {
        MailboxSignal::Term { msg_type, .. } => matches!(
            *msg_type,
            1 | 4 | 8 | 12 | 13 | 14 | 16 | 18
        ),
        MailboxSignal::Immediate { msg_type, .. } => *msg_type == 5,
        MailboxSignal::Ref { msg_type, .. } => matches!(*msg_type, 6 | 7 | 15),
        MailboxSignal::ImmediateRef { msg_type, .. } => matches!(*msg_type, 10 | 11),
        MailboxSignal::Monitor { msg_type } => *msg_type == 9,
        MailboxSignal::Empty { msg_type } => matches!(*msg_type, 2 | 17),
        MailboxSignal::ProcessInfo { mode, atoms, .. } => {
            *mode <= 1
                && atoms.len() <= 16
                && atoms.iter().all(|atom| {
                    matches!(
                        atom,
                        CompareTerm::Atom(name)
                            if matches!(
                                name.as_slice(),
                                b"heap_size"
                                    | b"total_heap_size"
                                    | b"stack_size"
                                    | b"message_queue_len"
                                    | b"registered_name"
                                    | b"memory"
                                    | b"trap_exit"
                                    | b"links"
                                    | b"monitored_by"
                                    | b"current_stacktrace"
                            )
                    )
                })
        }
    }
}

#[ephyra::generator]
pub fn mailbox_case_support(case: &MailboxCase) -> bool {
    case.ops.len() <= 256
        && case.ops.iter().all(|op| match op {
            MailboxOp::SendSignal(signal) => mailbox_signal_supported(signal),
            _ => true,
        })
}

pub fn mailbox_case_metrics(case: &MailboxCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("ops", case.ops.len() as f64),
        (
            "signals",
            case.ops
                .iter()
                .filter(|op| matches!(op, MailboxOp::SendSignal(_)))
                .count() as f64,
        ),
    ]
}

#[ephyra::shrinker]
fn shrink_mailbox_case(case: &MailboxCase) -> Vec<MailboxCase> {
    let mut candidates = Vec::new();
    let empty = MailboxCase { ops: Vec::new() };
    if encode_mailbox_ops(&empty).len() < encode_mailbox_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

fn gen_mailbox_immediate(g: &mut Source) -> CompareTerm {
    match g.index(5) {
        0 => {
            let pool: [&[u8]; 5] = [b"", b"a", b"b", b"true", b"false"];
            CompareTerm::Atom(pool[g.index(pool.len())].to_vec())
        }
        1 => CompareTerm::Int(*g.pick(&[-1i64, 0, 1, 2, 42])),
        2 => CompareTerm::Nil,
        3 => CompareTerm::Atom(b"badarg".to_vec()),
        _ => CompareTerm::Int(*g.pick(&[-128i64, 127, 255])),
    }
}

fn gen_mailbox_signal(g: &mut Source) -> MailboxSignal {
    const TERM_TYPES: &[u8] = &[1, 4, 8, 12, 13, 14, 16, 18];
    const REF_TYPES: &[u8] = &[6, 7, 15];
    const IMM_REF_TYPES: &[u8] = &[10, 11];
    const EMPTY_TYPES: &[u8] = &[2, 17];
    const REF_TICKS: &[u64] = &[0, 1, 2, 0x0102_0304_0506_0708, u64::MAX];
    match g.index(7) {
        0 => MailboxSignal::Term {
            msg_type: TERM_TYPES[g.index(TERM_TYPES.len())],
            term: gen_compare_term(g, 0),
        },
        1 => MailboxSignal::Immediate {
            msg_type: 5,
            immediate: gen_mailbox_immediate(g),
        },
        2 => MailboxSignal::Ref {
            msg_type: REF_TYPES[g.index(REF_TYPES.len())],
            ref_ticks: REF_TICKS[g.index(REF_TICKS.len())],
        },
        3 => MailboxSignal::ImmediateRef {
            msg_type: IMM_REF_TYPES[g.index(IMM_REF_TYPES.len())],
            immediate: gen_mailbox_immediate(g),
            ref_ticks: REF_TICKS[g.index(REF_TICKS.len())],
        },
        4 => MailboxSignal::Monitor { msg_type: 9 },
        5 => MailboxSignal::Empty {
            msg_type: EMPTY_TYPES[g.index(EMPTY_TYPES.len())],
        },
        _ => {
            let atom_pool: [&[u8]; 10] = [
                b"heap_size",
                b"total_heap_size",
                b"stack_size",
                b"message_queue_len",
                b"registered_name",
                b"memory",
                b"trap_exit",
                b"links",
                b"monitored_by",
                b"current_stacktrace",
            ];
            let count = g.int(1usize..=3);
            let atoms = (0..count)
                .map(|_| CompareTerm::Atom(atom_pool[g.index(atom_pool.len())].to_vec()))
                .collect();
            MailboxSignal::ProcessInfo {
                sender_pid: g.int(-1000i32..=1000),
                mode: g.int(0u8..=1),
                atoms,
            }
        }
    }
}

#[derive(Clone)]
enum GenMailboxMessage {
    Normal(CompareTerm),
    Signal(MailboxSignal),
}

#[ephyra::generator(mailbox_case_support, metrics = mailbox_case_metrics)]
pub fn mailbox_cases() -> impl Gen<Value = MailboxCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=6),
            _ => g.int(0usize..=48),
        };
        let mut outer: Vec<GenMailboxMessage> = Vec::new();
        let mut inner: Vec<CompareTerm> = Vec::new();
        let mut pending: Vec<MailboxSignal> = Vec::new();
        let mut cursor: Option<usize> = None;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(20) {
                0..=3 => {
                    let term = gen_compare_term(g, 0);
                    outer.push(GenMailboxMessage::Normal(term.clone()));
                    ops.push(MailboxOp::Send(term));
                }
                4..=6 => {
                    let signal = gen_mailbox_signal(g);
                    outer.push(GenMailboxMessage::Signal(signal.clone()));
                    ops.push(MailboxOp::SendSignal(signal));
                }
                7..=8 => {
                    if pending.is_empty() {
                        let mut normals = Vec::new();
                        let mut signals = Vec::new();
                        for msg in outer.drain(..) {
                            match msg {
                                GenMailboxMessage::Normal(term) => normals.push(term),
                                GenMailboxMessage::Signal(signal) => signals.push(signal),
                            }
                        }
                        if !normals.is_empty() {
                            if cursor.is_none() {
                                cursor = Some(inner.len());
                            }
                            inner.extend(normals);
                        }
                        pending = signals;
                        ops.push(MailboxOp::Process);
                    } else {
                        match g.index(4) {
                            0 => {
                                let mut front: Vec<GenMailboxMessage> = pending
                                    .drain(..)
                                    .map(GenMailboxMessage::Signal)
                                    .collect();
                                front.append(&mut outer);
                                outer = front;
                                ops.push(MailboxOp::Requeue);
                            }
                            1 => {
                                pending.clear();
                                ops.push(MailboxOp::DisposePending);
                            }
                            2 => {
                                pending.clear();
                                ops.push(MailboxOp::DisposePendingUnsent);
                            }
                            _ => {
                                ops.push(MailboxOp::Pending);
                            }
                        }
                    }
                }
                9..=10 => ops.push(MailboxOp::Peek),
                11 => {
                    if cursor.is_some() {
                        ops.push(MailboxOp::Next);
                        let i = cursor.unwrap() + 1;
                        cursor = (i < inner.len()).then_some(i);
                    } else {
                        ops.push(MailboxOp::HasNext);
                    }
                }
                12 => {
                    if let Some(i) = cursor {
                        inner.remove(i);
                        cursor = (!inner.is_empty()).then_some(0);
                        ops.push(MailboxOp::Remove);
                    } else {
                        ops.push(MailboxOp::Peek);
                    }
                }
                13 => ops.push(MailboxOp::HasNext),
                14 => {
                    if g.bool_with(0.5) {
                        cursor = (!inner.is_empty()).then_some(0);
                        ops.push(MailboxOp::Reset);
                    } else {
                        ops.push(match g.index(3) {
                            0 => MailboxOp::Len,
                            1 => MailboxOp::NormalLen,
                            _ => MailboxOp::First,
                        });
                        if matches!(ops.last(), Some(MailboxOp::First)) {
                            cursor = (!inner.is_empty()).then_some(0);
                        }
                    }
                }
                15 => ops.push(MailboxOp::Pending),
                16 => {
                    let mut front: Vec<GenMailboxMessage> = pending
                        .drain(..)
                        .map(GenMailboxMessage::Signal)
                        .collect();
                    front.append(&mut outer);
                    outer = front;
                    ops.push(MailboxOp::Requeue);
                }
                17 => {
                    pending.clear();
                    if g.bool_with(0.5) {
                        ops.push(MailboxOp::DisposePending);
                    } else {
                        ops.push(MailboxOp::DisposePendingUnsent);
                    }
                }
                18 => {
                    if pending.is_empty() {
                        outer.clear();
                        inner.clear();
                        cursor = None;
                        ops.push(MailboxOp::DestroyMailbox);
                    } else {
                        let mut front: Vec<GenMailboxMessage> = pending
                            .drain(..)
                            .map(GenMailboxMessage::Signal)
                            .collect();
                        front.append(&mut outer);
                        outer = front;
                        ops.push(MailboxOp::Requeue);
                    }
                }
                _ => {
                    if g.bool_with(0.5) {
                        ops.push(MailboxOp::Collect);
                    } else {
                        ops.push(MailboxOp::RefcStats);
                    }
                }
            }
        }
        MailboxCase { ops }
    })
    .with_shrink(shrink_mailbox_case)
}

pub fn mailbox_case_target_safe(case: &MailboxCase) -> bool {
    for op in &case.ops {
        match op {
            MailboxOp::Send(term) => {
                if !compare_term_refc_width_independent(term) {
                    return false;
                }
            }
            MailboxOp::SendSignal(signal) => match signal {
                MailboxSignal::Term { term, .. } => {
                    if !compare_term_refc_width_independent(term) {
                        return false;
                    }
                }
                MailboxSignal::Immediate { immediate, .. } => {
                    if !compare_term_refc_width_independent(immediate) {
                        return false;
                    }
                }
                MailboxSignal::ImmediateRef { immediate, .. } => {
                    if !compare_term_refc_width_independent(immediate) {
                        return false;
                    }
                }
                MailboxSignal::ProcessInfo { atoms, .. } => {
                    if !atoms
                        .iter()
                        .all(compare_term_refc_width_independent)
                    {
                        return false;
                    }
                }
                MailboxSignal::Ref { .. }
                | MailboxSignal::Monitor { .. }
                | MailboxSignal::Empty { .. } => {}
            },
            _ => {}
        }
    }
    true
}

// ---------------------------------------------------------------------------
// timer list
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TimerOp {
    Insert(u32),
    Remove(u32),
    Next(u64),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TimerCase {
    pub expiries: Vec<u64>,
    pub ops: Vec<TimerOp>,
}

#[ephyra::generator]
pub fn timer_case_support(case: &TimerCase) -> bool {
    case.expiries.len() <= 64 && case.ops.len() <= 256
}

pub fn timer_case_metrics(case: &TimerCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_timer_case(case: &TimerCase) -> Vec<TimerCase> {
    let mut candidates = Vec::new();
    let empty = TimerCase {
        expiries: case.expiries.clone(),
        ops: Vec::new(),
    };
    if !case.ops.is_empty() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(timer_case_support, metrics = timer_case_metrics)]
pub fn timer_cases() -> impl Gen<Value = TimerCase> {
    (|g: &mut Source| {
        let item_count = match g.index(5) {
            0 => 0,
            1 => 1,
            2 => g.int(1usize..=8),
            _ => g.int(1usize..=24),
        };
        let expiries: Vec<u64> = (0..item_count)
            .map(|_| match g.index(6) {
                0 => 0,
                1 => *g.pick(&[1u64, 2, 5, 10]),
                2 => g.int(0u64..=20),
                3 => g.int(0u64..=1000),
                _ => g.int(0u64..=u64::MAX),
            })
            .collect();
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=8),
            _ => g.int(0usize..=64),
        };
        // Simulate membership (insertion-ordered live list) so inserts only
        // target dead items and removes may target any item.
        let mut live: Vec<u32> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(6) {
                0..=2 => {
                    let dead: Vec<u32> = (0..item_count as u32)
                        .filter(|i| !live.contains(i))
                        .collect();
                    if dead.is_empty() {
                        ops.push(TimerOp::Next(g.int(0u64..=20)));
                    } else {
                        let item = dead[g.int(0usize..dead.len())];
                        live.push(item);
                        ops.push(TimerOp::Insert(item));
                    }
                }
                3 => {
                    if item_count == 0 {
                        ops.push(TimerOp::Next(0));
                    } else {
                        let item = g.int(0u32..item_count as u32);
                        live.retain(|&i| i != item);
                        ops.push(TimerOp::Remove(item));
                    }
                }
                _ => {
                    let now = match g.index(4) {
                        0 => g.int(0u64..=20),
                        1 => g.int(0u64..=1000),
                        _ => *g.pick(&[0u64, 1, 5, 10, u64::MAX]),
                    };
                    live.retain(|&i| expiries[i as usize] > now);
                    ops.push(TimerOp::Next(now));
                }
            }
        }
        TimerCase { expiries, ops }
    })
    .with_shrink(shrink_timer_case)
}

// ---------------------------------------------------------------------------
// scheduler timeouts
// ---------------------------------------------------------------------------

const SCHED_TIMEOUT_OP_CREATE: u8 = 0;
const SCHED_TIMEOUT_OP_SET: u8 = 1;
const SCHED_TIMEOUT_OP_CANCEL: u8 = 2;
const SCHED_TIMEOUT_OP_TICK: u8 = 3;
const SCHED_TIMEOUT_OP_FLAGS: u8 = 4;
const SCHED_TIMEOUT_OP_TIMER_COUNT: u8 = 5;
const SCHED_TIMEOUT_OP_TIMER_EMPTY: u8 = 6;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SchedulerTimeoutOp {
    Create,
    SetTimeout { slot: u8, timeout_ms: i64 },
    CancelTimeout { slot: u8 },
    Tick { slot: u8 },
    Flags { slot: u8 },
    TimerCount,
    TimerEmpty,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SchedulerTimeoutCase {
    pub ops: Vec<SchedulerTimeoutOp>,
}

pub fn encode_scheduler_timeout_ops(case: &SchedulerTimeoutCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match *op {
            SchedulerTimeoutOp::Create => out.push(SCHED_TIMEOUT_OP_CREATE),
            SchedulerTimeoutOp::SetTimeout { slot, timeout_ms } => {
                out.push(SCHED_TIMEOUT_OP_SET);
                out.push(slot);
                out.extend_from_slice(&(timeout_ms as u64).to_le_bytes());
            }
            SchedulerTimeoutOp::CancelTimeout { slot } => {
                out.push(SCHED_TIMEOUT_OP_CANCEL);
                out.push(slot);
            }
            SchedulerTimeoutOp::Tick { slot } => {
                out.push(SCHED_TIMEOUT_OP_TICK);
                out.push(slot);
            }
            SchedulerTimeoutOp::Flags { slot } => {
                out.push(SCHED_TIMEOUT_OP_FLAGS);
                out.push(slot);
            }
            SchedulerTimeoutOp::TimerCount => out.push(SCHED_TIMEOUT_OP_TIMER_COUNT),
            SchedulerTimeoutOp::TimerEmpty => out.push(SCHED_TIMEOUT_OP_TIMER_EMPTY),
        }
    }
    out
}

#[ephyra::generator]
pub fn scheduler_timeout_case_support(case: &SchedulerTimeoutCase) -> bool {
    if case.ops.len() > 128 {
        return false;
    }
    let mut created = 0usize;
    for op in &case.ops {
        match *op {
            SchedulerTimeoutOp::Create => {
                created += 1;
                if created > 64 {
                    return false;
                }
            }
            SchedulerTimeoutOp::SetTimeout { slot, timeout_ms } => {
                if slot as usize >= created || timeout_ms < 0 {
                    return false;
                }
            }
            SchedulerTimeoutOp::CancelTimeout { slot }
            | SchedulerTimeoutOp::Tick { slot }
            | SchedulerTimeoutOp::Flags { slot } => {
                if slot as usize >= created {
                    return false;
                }
            }
            SchedulerTimeoutOp::TimerCount | SchedulerTimeoutOp::TimerEmpty => {}
        }
    }
    true
}

pub fn scheduler_timeout_case_metrics(
    case: &SchedulerTimeoutCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_scheduler_timeout_case(
    case: &SchedulerTimeoutCase,
) -> Vec<SchedulerTimeoutCase> {
    let mut out = Vec::new();
    let empty = SchedulerTimeoutCase { ops: Vec::new() };
    if encode_scheduler_timeout_ops(&empty).len()
        < encode_scheduler_timeout_ops(case).len()
    {
        out.push(empty);
    }
    out
}

// Large gaps make expiry order strictly follow this ladder despite the real
// monotonic clock's small elapsed time between set calls.
const SCHED_TIMEOUT_LADDER: &[i64] = &[
    0,
    1_000_000,
    2_000_000,
    3_000_000,
    4_000_000,
    5_000_000,
    6_000_000,
    7_000_000,
];

#[ephyra::generator(
    scheduler_timeout_case_support,
    metrics = scheduler_timeout_case_metrics
)]
pub fn scheduler_timeout_cases() -> impl Gen<Value = SchedulerTimeoutCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(1usize..=4),
            2 => g.int(1usize..=12),
            3 => g.int(1usize..=32),
            _ => g.int(1usize..=48),
        };
        let mut alive = 0usize;
        let mut live: Vec<(u8, i64)> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let alive_slots: Vec<u8> = (0..alive).map(|i| i as u8).collect();
            let non_live_slots: Vec<u8> = alive_slots
                .iter()
                .copied()
                .filter(|slot| !live.iter().any(|(s, _)| s == slot))
                .collect();
            let available_timeouts: Vec<i64> = SCHED_TIMEOUT_LADDER
                .iter()
                .copied()
                .filter(|timeout| !live.iter().any(|(_, t)| t == timeout))
                .collect();
            let can_set =
                !non_live_slots.is_empty() && !available_timeouts.is_empty();
            let choice = g.index(20);
            if alive == 0 || (alive < 8 && choice <= 2) {
                alive += 1;
                ops.push(SchedulerTimeoutOp::Create);
            } else if choice <= 7 && can_set {
                let slot = non_live_slots[g.index(non_live_slots.len())];
                let timeout = available_timeouts[g.index(available_timeouts.len())];
                live.push((slot, timeout));
                ops.push(SchedulerTimeoutOp::SetTimeout {
                    slot,
                    timeout_ms: timeout,
                });
            } else if choice <= 9 && !live.is_empty() {
                let idx = g.index(live.len());
                let target_timeout = live[idx].1;
                let target_slot = live[idx].0;
                live.retain(|(_, timeout)| *timeout > target_timeout);
                ops.push(SchedulerTimeoutOp::Tick { slot: target_slot });
            } else if choice <= 12 && !alive_slots.is_empty() {
                let slot = alive_slots[g.index(alive_slots.len())];
                live.retain(|(s, _)| *s != slot);
                ops.push(SchedulerTimeoutOp::CancelTimeout { slot });
            } else if choice <= 15 && !alive_slots.is_empty() {
                let slot = alive_slots[g.index(alive_slots.len())];
                ops.push(SchedulerTimeoutOp::Flags { slot });
            } else if choice == 16 {
                ops.push(SchedulerTimeoutOp::TimerCount);
            } else if choice == 17 {
                ops.push(SchedulerTimeoutOp::TimerEmpty);
            } else if !live.is_empty() {
                let idx = g.index(live.len());
                let target_timeout = live[idx].1;
                let target_slot = live[idx].0;
                live.retain(|(_, timeout)| *timeout > target_timeout);
                ops.push(SchedulerTimeoutOp::Tick { slot: target_slot });
            } else if can_set {
                let slot = non_live_slots[g.index(non_live_slots.len())];
                let timeout = available_timeouts[g.index(available_timeouts.len())];
                live.push((slot, timeout));
                ops.push(SchedulerTimeoutOp::SetTimeout {
                    slot,
                    timeout_ms: timeout,
                });
            } else {
                ops.push(SchedulerTimeoutOp::Flags {
                    slot: g.int(0u8..alive as u8),
                });
            }
        }
        SchedulerTimeoutCase { ops }
    })
    .with_shrink(shrink_scheduler_timeout_case)
}

pub fn scheduler_timeout_case_target_safe(case: &SchedulerTimeoutCase) -> bool {
    case.ops.iter().all(|op| match op {
        SchedulerTimeoutOp::SetTimeout { timeout_ms, .. } => *timeout_ms >= 0,
        _ => true,
    })
}

// ---------------------------------------------------------------------------
// BEAM module loading
// ---------------------------------------------------------------------------

/// A generated minimal BEAM module: an atoms table, an import table, an
/// export table, and a code chunk whose stream is a single int_call_end.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BeamCase {
    pub atoms: Vec<Vec<u8>>,
    pub long_format: bool,
    pub imports: Vec<(u32, u32, u32)>,
    pub exports: Vec<(u32, u32, u32)>,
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
        debug_assert!(len <= 2047);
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

/// Encodes a minimal loadable BEAM: AtU8 atoms, ImpT imports, ExpT exports
/// and a Code chunk (header whose labels count covers every exported label,
/// then int_call_end).
pub fn encode_module_beam(case: &BeamCase) -> Vec<u8> {
    let mut atoms_data = Vec::new();
    let count = case.atoms.len() as i32;
    let signed_count = if case.long_format { -count } else { count };
    atoms_data.extend_from_slice(&signed_count.to_be_bytes());
    if case.long_format {
        atoms_data.extend_from_slice(&encode_atoms_long(&case.atoms));
    } else {
        atoms_data.extend_from_slice(&encode_atoms_short(&case.atoms));
    }

    let mut imports_data = Vec::new();
    imports_data.extend_from_slice(&(case.imports.len() as u32).to_be_bytes());
    for (module, function, arity) in &case.imports {
        imports_data.extend_from_slice(&module.to_be_bytes());
        imports_data.extend_from_slice(&function.to_be_bytes());
        imports_data.extend_from_slice(&arity.to_be_bytes());
    }

    let mut exports_data = Vec::new();
    exports_data.extend_from_slice(&(case.exports.len() as u32).to_be_bytes());
    for (atom_id, arity, label) in &case.exports {
        exports_data.extend_from_slice(&atom_id.to_be_bytes());
        exports_data.extend_from_slice(&arity.to_be_bytes());
        exports_data.extend_from_slice(&label.to_be_bytes());
    }

    // CodeChunk overlays the chunk header (name+size), so its fields are:
    // info_size, version, opcode_max, labels, functions_count (5 words of
    // chunk data), followed by the instruction stream.
    let mut code_data = vec![0u8; 20];
    let labels_count = case.exports.iter().map(|&(_, _, label)| label + 1).max();
    code_data[12..16].copy_from_slice(&labels_count.unwrap_or(0).to_be_bytes());
    code_data.push(3);

    encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: atoms_data,
            },
            IffChunk {
                name: *b"Code",
                data: code_data,
            },
            IffChunk {
                name: *b"ImpT",
                data: imports_data,
            },
            IffChunk {
                name: *b"ExpT",
                data: exports_data,
            },
        ],
    })
}

/// Encodes a minimal valid module with one extra `Line` chunk payload.
pub fn encode_module_beam_with_line(line_data: &[u8]) -> Vec<u8> {
    let mut atoms_data = Vec::new();
    atoms_data.extend_from_slice(&1i32.to_be_bytes());
    atoms_data.push(1);
    atoms_data.push(b'm');
    let mut code_data = vec![0u8; 20];
    code_data.push(3);
    let imports_data = 0u32.to_be_bytes().to_vec();
    let exports_data = 0u32.to_be_bytes().to_vec();
    encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: atoms_data,
            },
            IffChunk {
                name: *b"Code",
                data: code_data,
            },
            IffChunk {
                name: *b"ImpT",
                data: imports_data,
            },
            IffChunk {
                name: *b"ExpT",
                data: exports_data,
            },
            IffChunk {
                name: *b"Line",
                data: line_data.to_vec(),
            },
        ],
    })
}

/// Arbitrary or truncated BEAM `Line` chunk payloads.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleLineCase {
    pub chunk: Vec<u8>,
}

impl ModuleLineCase {
    pub fn size(&self) -> u64 {
        self.chunk.len() as u64
    }
}

#[ephyra::generator]
pub fn module_line_case_support(case: &ModuleLineCase) -> bool {
    case.chunk.len() <= 2048
}

pub fn module_line_case_metrics(case: &ModuleLineCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.chunk.len() as f64),
        ("version", case.chunk.first().copied().unwrap_or(0) as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_module_line_case(case: &ModuleLineCase) -> Vec<ModuleLineCase> {
    let mut out = Vec::new();
    if !case.chunk.is_empty() {
        out.push(ModuleLineCase { chunk: Vec::new() });
    }
    if case.chunk.len() > 1 {
        out.push(ModuleLineCase {
            chunk: case.chunk[..case.chunk.len() / 2].to_vec(),
        });
        out.push(ModuleLineCase {
            chunk: case.chunk[..case.chunk.len() - 1].to_vec(),
        });
    }
    out
}

fn push_compact_line_ref(out: &mut Vec<u8>, line: u32) {
    const COMPACT_INTEGER: u8 = 1;
    const COMPACT_LARGE_INTEGER: u8 = 9;
    const COMPACT_11BITS_VALUE: u8 = 0x8;
    const COMPACT_NBITS_VALUE: u8 = 0x18;
    if line <= 15 {
        out.push(((line as u8) << 4) | COMPACT_INTEGER);
    } else if line <= 0x7FF {
        let high = ((line >> 8) & 0x7) as u8;
        out.push((high << 5) | COMPACT_LARGE_INTEGER | COMPACT_11BITS_VALUE);
        out.push(line as u8);
    } else {
        let (sz, bytes) = if line <= 0xFFFF {
            (2usize, line.to_be_bytes()[2..].to_vec())
        } else if line <= 0xFF_FFFF {
            (3usize, line.to_be_bytes()[1..].to_vec())
        } else {
            (4usize, line.to_be_bytes().to_vec())
        };
        out.push((((sz - 2) as u8) << 5) | COMPACT_LARGE_INTEGER | COMPACT_NBITS_VALUE);
        out.extend_from_slice(&bytes);
    }
}

#[ephyra::generator(module_line_case_support, metrics = module_line_case_metrics)]
pub fn module_line_cases() -> impl Gen<Value = ModuleLineCase> {
    (|g: &mut Source| {
        let files = match g.index(4) {
            0 => 0usize,
            1 => g.int(0usize..=2),
            2 => g.int(0usize..=4),
            _ => *g.pick(&[0usize, 1, 2, 8, 16]),
        };
        let refs = match g.index(4) {
            0 => 0usize,
            1 => g.int(0usize..=4),
            2 => g.int(0usize..=12),
            _ => *g.pick(&[0usize, 1, 2, 4, 8]),
        };
        let version = if g.bool_with(0.85) {
            0u32
        } else {
            g.int(1u32..=3)
        };
        let mut chunk = Vec::new();
        chunk.extend_from_slice(&version.to_be_bytes());
        chunk.extend_from_slice(&(g.int(0u32..=255)).to_be_bytes());
        chunk.extend_from_slice(&(g.int(0u32..=64)).to_be_bytes());
        chunk.extend_from_slice(&(refs as u32).to_be_bytes());
        chunk.extend_from_slice(&(files as u32).to_be_bytes());
        for _ in 0..refs {
            if files > 0 && g.bool_with(0.4) {
                let loc = g.int(0usize..=files) as u32;
                if loc <= 15 && g.bool_with(0.7) {
                    chunk.push((((loc as u8) << 4) & 0xF0) | 2);
                } else {
                    chunk.push(((((loc >> 8) & 0x7) as u8) << 5) | 0x0A);
                    chunk.push((loc & 0xFF) as u8);
                }
            }
            let line = match g.index(5) {
                0 => g.int(0u32..=15),
                1 => g.int(0u32..=0x7FF),
                2 => g.int(0u32..=0xFFFF),
                3 => g.int(0u32..=0xFF_FFFF),
                _ => g.int(0u32..=0x7FFF_FFFF),
            };
            push_compact_line_ref(&mut chunk, line);
        }
        for _ in 0..files {
            let name_len = g.int(0usize..=12);
            chunk.extend_from_slice(&(name_len as u16).to_be_bytes());
            for _ in 0..name_len {
                chunk.push(g.int(b'a'..=b'z'));
            }
        }
        match g.index(4) {
            0 | 1 => {}
            2 => {
                if !chunk.is_empty() {
                    let cut = g.int(0usize..=chunk.len());
                    chunk.truncate(cut);
                }
            }
            _ => {
                if !chunk.is_empty() {
                    let pos = g.int(0usize..chunk.len());
                    chunk[pos] ^= g.int(1u8..=255);
                }
            }
        }
        if chunk.len() > 2048 {
            chunk.truncate(2048);
        }
        ModuleLineCase { chunk }
    })
    .with_shrink(shrink_module_line_case)
}

/// Encodes the same minimal module as [`encode_module_beam`] with module name
/// `m`, empty import/export tables, one int_call_end instruction, and any
/// extra chunks appended in order.
pub fn encode_module_beam_with_chunks(extra_chunks: Vec<IffChunk>) -> Vec<u8> {
    let atoms_data = vec![0, 0, 0, 1, 1, b'm'];
    let mut code_data = vec![0u8; 20];
    code_data.push(3);
    let imports_data = 0u32.to_be_bytes().to_vec();
    let exports_data = 0u32.to_be_bytes().to_vec();
    let mut chunks = vec![
        IffChunk {
            name: *b"AtU8",
            data: atoms_data,
        },
        IffChunk {
            name: *b"Code",
            data: code_data,
        },
        IffChunk {
            name: *b"ImpT",
            data: imports_data,
        },
        IffChunk {
            name: *b"ExpT",
            data: exports_data,
        },
    ];
    chunks.extend(extra_chunks);
    encode_beam(&IffCase { chunks })
}

/// Encodes a minimal module named `m` with only a native code chunk for the
/// host JIT architecture and variant, and no `Code` chunk.
pub fn encode_native_only_module_beam() -> Option<Vec<u8>> {
    let arch: u16 = if cfg!(target_arch = "aarch64") {
        2
    } else if cfg!(target_arch = "x86_64") {
        1
    } else {
        return None;
    };
    let mut payload = Vec::new();
    payload.extend_from_slice(&16u32.to_be_bytes());
    payload.extend_from_slice(&0u32.to_be_bytes());
    payload.extend_from_slice(&1u16.to_be_bytes());
    payload.extend_from_slice(&1u16.to_be_bytes());
    payload.extend_from_slice(&arch.to_be_bytes());
    payload.extend_from_slice(&1u16.to_be_bytes());
    payload.extend_from_slice(&0u32.to_be_bytes());
    payload.extend_from_slice(&[0, 0, 0, 0]);
    let atoms_data = vec![0, 0, 0, 1, 1, b'm'];
    Some(encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: atoms_data,
            },
            IffChunk {
                name: *b"ImpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
            IffChunk {
                name: *b"ExpT",
                data: 0u32.to_be_bytes().to_vec(),
            },
            IffChunk {
                name: *b"avmN",
                data: payload,
            },
        ],
    }))
}

fn read_be_u16(bytes: &[u8], pos: usize) -> Option<u16> {
    let slice = bytes.get(pos..pos + 2)?;
    Some(u16::from_be_bytes([slice[0], slice[1]]))
}

fn read_be_u32(bytes: &[u8], pos: usize) -> Option<u32> {
    let slice = bytes.get(pos..pos + 4)?;
    Some(u32::from_be_bytes([slice[0], slice[1], slice[2], slice[3]]))
}

fn read_be_i64(bytes: &[u8], pos: usize) -> Option<i64> {
    let slice = bytes.get(pos..pos + 8)?;
    Some(i64::from_be_bytes(slice.try_into().ok()?))
}

// ---------------------------------------------------------------------------
// BEAM Type chunk parsing
// ---------------------------------------------------------------------------

/// Arbitrary or truncated BEAM `Type` chunk payloads and `Type` indices to
/// query with `module_get_type_by_index`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleTypeCase {
    pub chunk: Option<Vec<u8>>,
    pub queries: Vec<i32>,
}

impl ModuleTypeCase {
    pub fn size(&self) -> u64 {
        (self.chunk.as_ref().map_or(0, Vec::len) + self.queries.len() * 4) as u64
    }
}

#[ephyra::generator]
pub fn module_type_case_support(case: &ModuleTypeCase) -> bool {
    case.chunk.as_ref().map_or(true, |chunk| chunk.len() <= 1024)
        && !case.queries.is_empty()
        && case.queries.len() <= 32
}

pub fn module_type_case_metrics(case: &ModuleTypeCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("chunk_len", case.chunk.as_ref().map_or(0, Vec::len) as f64),
        ("queries", case.queries.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_module_type_case(case: &ModuleTypeCase) -> Vec<ModuleTypeCase> {
    let mut out = Vec::new();
    if let Some(chunk) = &case.chunk {
        if !chunk.is_empty() {
            let cut = chunk.len() / 2;
            let shortened = chunk[..cut].to_vec();
            if shortened.len() < chunk.len() {
                out.push(ModuleTypeCase {
                    chunk: Some(shortened),
                    queries: case.queries.clone(),
                });
            }
        }
        out.push(ModuleTypeCase {
            chunk: None,
            queries: case.queries.clone(),
        });
    }
    if case.queries.len() > 1 {
        out.push(ModuleTypeCase {
            chunk: case.chunk.clone(),
            queries: case.queries[..case.queries.len() / 2].to_vec(),
        });
    }
    out
}

fn gen_type_pattern(g: &mut Source, is_v4: bool) -> u16 {
    let bit_count = if is_v4 { 13u32 } else { 12u32 };
    let mask_limit = 1u32 << bit_count;
    match g.index(6) {
        0 => 0,
        1 => 1u16 << g.int(0u32..bit_count),
        2 => *g.pick(&[
            (1 << 0) as u16,
            (1 << 1) as u16,
            (1 << 2) as u16,
            (1 << 3) as u16,
            (1 << 4) as u16,
            (1 << 5) as u16,
            (1 << 6) as u16,
            (1 << 7) as u16,
            (1 << 8) as u16,
            (1 << 9) as u16,
            (1 << 10) as u16,
            (1 << 11) as u16,
            (1 << 12) as u16,
            (1 << 3 | 1 << 5) as u16,
            (1 << 2 | 1 << 7) as u16,
        ]),
        3 => (mask_limit - 1) as u16,
        4 => g.int(0u32..mask_limit) as u16,
        5 => g.int(0u32..32) as u16,
        _ => (1u32 << g.int(0u32..bit_count)) as u16,
    }
}

fn gen_type_bound(g: &mut Source) -> i64 {
    match g.index(7) {
        0 => 0,
        1 => -1,
        2 => i64::MIN,
        3 => i64::MAX,
        4 => g.int(-1000i64..=1000),
        5 => g.int(-(1i64 << 40)..=(1i64 << 40)),
        _ => draw_u64(g) as i64,
    }
}

#[ephyra::generator(module_type_case_support, metrics = module_type_case_metrics)]
pub fn module_type_cases() -> impl Gen<Value = ModuleTypeCase> {
    (|g: &mut Source| {
        if g.index(10) == 0 {
            let mut queries = vec![-1i32, 0, i32::MIN, i32::MAX];
            for _ in 0..g.int(0usize..=4) {
                queries.push(g.int(-3i32..=8));
            }
            return ModuleTypeCase {
                chunk: None,
                queries,
            };
        }
        let version = match g.index(6) {
            0 | 1 => 3u32,
            2 | 3 => 4u32,
            4 => g.int(0u32..=8),
            _ => *g.pick(&[0u32, 2, 5, u32::MAX]),
        };
        let is_v4 = version == 4;
        let (lower_flag, upper_flag, unit_flag) = if is_v4 {
            (1u16 << 13, 1u16 << 14, 1u16 << 15)
        } else {
            (1u16 << 12, 1u16 << 13, 1u16 << 14)
        };
        let entry_count = g.int(0usize..=6);
        let mut entries = Vec::new();
        for _ in 0..entry_count {
            let pattern = gen_type_pattern(g, is_v4);
            let mut bits = pattern;
            if g.bool_with(0.35) {
                bits |= lower_flag;
            }
            if g.bool_with(0.35) {
                bits |= upper_flag;
            }
            if g.bool_with(0.35) {
                bits |= unit_flag;
            }
            if !is_v4 && g.bool_with(0.1) {
                bits |= 1u16 << 15;
            }
            entries.extend_from_slice(&bits.to_be_bytes());
            if bits & lower_flag != 0 {
                entries.extend_from_slice(&gen_type_bound(g).to_be_bytes());
            }
            if bits & upper_flag != 0 {
                entries.extend_from_slice(&gen_type_bound(g).to_be_bytes());
            }
            if bits & unit_flag != 0 {
                entries.push(g.int(0u8..=255));
            }
        }
        let declared_count = match g.index(8) {
            0..=5 => entry_count as u32,
            6 => *g.pick(&[0u32, 1, entry_count as u32 + 1, 0x8000_0000]),
            _ => g.int(0u32..=12),
        };
        let mut chunk = Vec::new();
        chunk.extend_from_slice(&version.to_be_bytes());
        chunk.extend_from_slice(&declared_count.to_be_bytes());
        chunk.extend_from_slice(&entries);
        match g.index(8) {
            0 if !chunk.is_empty() => {
                let cut = g.int(0usize..=chunk.len());
                chunk.truncate(cut);
            }
            1 if !chunk.is_empty() => {
                let pos = g.int(0usize..chunk.len());
                chunk[pos] ^= g.int(1u8..=255);
            }
            _ => {}
        }
        let mut queries = vec![
            -1,
            0,
            i32::MIN,
            i32::MAX,
            entry_count as i32,
            entry_count as i32 + 1,
        ];
        if entry_count > 0 {
            queries.push(entry_count as i32 - 1);
        }
        for _ in 0..g.int(0usize..=5) {
            queries.push(g.int(-4i32..=12));
        }
        ModuleTypeCase {
            chunk: Some(chunk),
            queries,
        }
    })
    .with_shrink(shrink_module_type_case)
}

fn type_atom(name: &[u8]) -> CompareTerm {
    CompareTerm::Atom(name.to_vec())
}

/// Reference model for `module_get_type_by_index` over a raw Type chunk
/// payload, mirroring the bounds handling of the C parser.
pub fn module_type_expected(chunk: Option<&[u8]>, type_index: i32) -> CompareTerm {
    let any = type_atom(b"any");
    let Some(bytes) = chunk else {
        return any;
    };
    if bytes.len() < 8 || type_index < 0 {
        return any;
    }
    let Some(version) = read_be_u32(bytes, 0) else {
        return any;
    };
    let Some(count) = read_be_u32(bytes, 4) else {
        return any;
    };
    if version != 3 && version != 4 {
        return any;
    }
    if (type_index as u32) >= count {
        return any;
    }
    let (lower_flag, upper_flag, unit_flag, bits_mask): (u16, u16, u16, u16) = if version == 4 {
        (1 << 13, 1 << 14, 1 << 15, 0x1FFF)
    } else {
        (1 << 12, 1 << 13, 1 << 14, 0x0FFF)
    };
    let target = type_index as usize;
    let mut pos = 8usize;
    let mut type_bits = 0u16;
    for i in 0..=target {
        let Some(bits) = read_be_u16(bytes, pos) else {
            return any;
        };
        type_bits = bits;
        pos += 2;
        let mut extra = 0usize;
        if bits & lower_flag != 0 {
            extra += 8;
        }
        if bits & upper_flag != 0 {
            extra += 8;
        }
        if bits & unit_flag != 0 {
            extra += 1;
        }
        if bytes.len() - pos < extra {
            return any;
        }
        if i == target {
            break;
        }
        pos += extra;
    }
    let has_lower = type_bits & lower_flag != 0;
    let has_upper = type_bits & upper_flag != 0;
    let has_unit = type_bits & unit_flag != 0;
    let mut lower = None;
    let mut upper = None;
    let mut unit = 1i64;
    if has_lower {
        let Some(value) = read_be_i64(bytes, pos) else {
            return any;
        };
        lower = Some(value);
        pos += 8;
    }
    if has_upper {
        let Some(value) = read_be_i64(bytes, pos) else {
            return any;
        };
        upper = Some(value);
        pos += 8;
    }
    if has_unit {
        let Some(&stored) = bytes.get(pos) else {
            return any;
        };
        unit = stored as i64 + 1;
    }
    let pattern = type_bits & bits_mask;
    match pattern {
        p if p == (1 << 0) => type_atom(b"t_atom"),
        p if p == (1 << 1) => CompareTerm::Tuple(vec![
            type_atom(b"t_bs_matchable"),
            CompareTerm::Int(unit),
        ]),
        p if p == (1 << 2) => type_atom(b"t_cons"),
        p if p == (1 << 3) => type_atom(b"t_float"),
        p if p == (1 << 4) => type_atom(b"t_fun"),
        p if p == ((1 << 3) | (1 << 5)) => {
            if has_lower || has_upper {
                number_bounds_type(b"t_number", lower, upper)
            } else {
                type_atom(b"t_number")
            }
        }
        p if p == (1 << 5) => {
            if has_lower || has_upper {
                number_bounds_type(b"t_integer", lower, upper)
            } else {
                type_atom(b"t_integer")
            }
        }
        p if p == (1 << 6) => type_atom(b"t_map"),
        p if p == (1 << 7) => type_atom(b"nil"),
        p if p == ((1 << 7) | (1 << 2)) => type_atom(b"t_list"),
        p if p == (1 << 8) => type_atom(b"pid"),
        p if p == (1 << 9) => type_atom(b"port"),
        p if p == (1 << 10) => type_atom(b"reference"),
        p if p == (1 << 11) => type_atom(b"t_tuple"),
        p if p == (1 << 12) => type_atom(b"t_record"),
        _ => any,
    }
}

fn number_bounds_type(name: &[u8], lower: Option<i64>, upper: Option<i64>) -> CompareTerm {
    let lower = lower.map(CompareTerm::Int).unwrap_or_else(|| type_atom(b"-inf"));
    let upper = upper.map(CompareTerm::Int).unwrap_or_else(|| type_atom(b"+inf"));
    CompareTerm::Tuple(vec![
        type_atom(name),
        CompareTerm::Tuple(vec![lower, upper]),
    ])
}

/// Encodes a minimal module with an optional Type chunk payload.
pub fn encode_module_beam_with_type(chunk: Option<&[u8]>) -> Vec<u8> {
    let chunks = chunk
        .map(|data| {
            vec![IffChunk {
                name: *b"Type",
                data: data.to_vec(),
            }]
        })
        .unwrap_or_default();
    encode_module_beam_with_chunks(chunks)
}

#[ephyra::generator]
pub fn beam_case_support(case: &BeamCase) -> bool {
    !case.atoms.is_empty()
        && case.atoms.len() <= 16
        && case
            .atoms
            .iter()
            .all(|a| a.len() <= 2047 && (case.long_format || a.len() <= 255))
        && case.imports.len() <= 16
        && case.exports.len() <= 16
        && case.imports.iter().all(|&(m, f, _)| {
            m >= 1 && f >= 1 && (m as usize) <= case.atoms.len() && (f as usize) <= case.atoms.len()
        })
        && case
            .exports
            .iter()
            .all(|&(f, _, _)| f >= 1 && (f as usize) <= case.atoms.len())
}

pub fn beam_case_metrics(case: &BeamCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("atoms", case.atoms.len() as f64),
        ("imports", case.imports.len() as f64),
        ("exports", case.exports.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_beam_case(case: &BeamCase) -> Vec<BeamCase> {
    let mut candidates = Vec::new();
    if let Some(first) = case.atoms.first() {
        let minimal = BeamCase {
            atoms: vec![first.clone()],
            long_format: case.long_format,
            imports: Vec::new(),
            exports: Vec::new(),
        };
        if encode_module_beam(&minimal).len() < encode_module_beam(case).len() {
            candidates.push(minimal);
        }
    }
    candidates
}

pub fn flatten_iolist_bytes(term: &CompareTerm) -> Option<Vec<u8>> {
    fn flatten_element(term: &CompareTerm) -> Option<Vec<u8>> {
        match term {
            CompareTerm::Int(value) if (0..=255).contains(value) => Some(vec![*value as u8]),
            _ => flatten_iolist_bytes(term),
        }
    }
    match term {
        CompareTerm::Binary(bytes) => Some(bytes.clone()),
        CompareTerm::Nil => Some(Vec::new()),
        CompareTerm::List(heads, tail) => {
            let mut out = Vec::new();
            for head in heads {
                out.extend(flatten_element(head)?);
            }
            match &**tail {
                CompareTerm::Nil => Some(out),
                CompareTerm::Binary(bytes) => {
                    out.extend_from_slice(bytes);
                    Some(out)
                }
                _ => None,
            }
        }
        _ => None,
    }
}

fn gen_beam_atom(g: &mut Source, long_format: bool) -> Vec<u8> {
    match g.index(6) {
        0 => (*g.pick(&[
            &b"m"[..],
            &b"hello"[..],
            &b"lists"[..],
            &b"erlang"[..],
            &b"undefined"[..],
        ]))
        .to_vec(),
        1 => {
            let len = g.int(1usize..=16);
            draw_bytes(g, len)
        }
        2 if long_format => {
            let len = *g.pick(&[0usize, 15, 16, 255, 256, 300]);
            draw_bytes(g, len)
        }
        _ => {
            let len = g.int(0usize..=64);
            draw_bytes(g, len)
        }
    }
}

#[ephyra::generator(beam_case_support, metrics = beam_case_metrics)]
pub fn beam_cases() -> impl Gen<Value = BeamCase> {
    (|g: &mut Source| {
        let long_format = g.bool_with(0.35);
        let atom_count = 1 + g.int(0usize..=7);
        let atoms: Vec<Vec<u8>> = (0..atom_count)
            .map(|_| gen_beam_atom(g, long_format))
            .collect();
        let max_id = atoms.len() as u32;
        let imports: Vec<(u32, u32, u32)> = (0..g.int(0usize..=6))
            .map(|_| (g.int(1u32..=max_id), g.int(1u32..=max_id), g.int(0u32..=10)))
            .collect();
        let exports: Vec<(u32, u32, u32)> = (0..g.int(0usize..=6))
            .map(|_| {
                (
                    g.int(1u32..=max_id),
                    g.int(0u32..=10),
                    *g.pick(&[1u32, 2, 3, 17, 100]),
                )
            })
            .collect();
        BeamCase {
            atoms,
            long_format,
            imports,
            exports,
        }
    })
    .with_shrink(shrink_beam_case)
}

// ---------------------------------------------------------------------------
// Corrupt BEAM module tables
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ModuleTable {
    Atoms,
    Imports,
    Exports,
    Locals,
    Funs,
    Code,
}

impl ModuleTable {
    pub const ALL: [ModuleTable; 6] = [
        ModuleTable::Atoms,
        ModuleTable::Imports,
        ModuleTable::Exports,
        ModuleTable::Locals,
        ModuleTable::Funs,
        ModuleTable::Code,
    ];

    pub fn chunk_name(self) -> [u8; 4] {
        match self {
            ModuleTable::Atoms => *b"AtU8",
            ModuleTable::Imports => *b"ImpT",
            ModuleTable::Exports => *b"ExpT",
            ModuleTable::Locals => *b"LocT",
            ModuleTable::Funs => *b"FunT",
            ModuleTable::Code => *b"Code",
        }
    }
}

/// The single defect of a corrupt module. Every variant makes a valid module
/// invalid, see [`module_table_case_support`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ModuleCorruption {
    /// Required chunk that is not in the file.
    Missing(ModuleTable),
    /// Chunk payload cut to `len` bytes.
    Truncated { table: ModuleTable, len: usize },
    /// Raw value of the count field at the start of a table.
    Count { table: ModuleTable, value: u32 },
    /// The last atom claims one byte more than the table holds.
    AtomLength,
    /// Atom index of a table entry. `field` is the 32-bit word in the entry.
    AtomIndex {
        table: ModuleTable,
        entry: usize,
        field: usize,
        value: u32,
    },
    /// Label of an exports, locals or funs entry.
    EntryLabel {
        table: ModuleTable,
        entry: usize,
        value: u32,
    },
    /// Operand of a label instruction.
    CodeLabel { entry: usize, value: u32 },
}

/// A module with every table the loader indexes, and at most one corruption.
/// Without corruption the module is valid and must load.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleTableCase {
    pub atoms: Vec<Vec<u8>>,
    pub long_format: bool,
    /// Module atom, function atom, arity.
    pub imports: Vec<[u32; 3]>,
    /// Function atom, arity, label.
    pub exports: Vec<[u32; 3]>,
    /// Same as exports. The chunk is optional.
    pub locals: Option<Vec<[u32; 3]>>,
    /// Function atom, arity, label, index, num free, old uniq. The chunk is
    /// optional.
    pub funs: Option<Vec<[u32; 6]>>,
    pub labels_count: u32,
    pub code_labels: Vec<u32>,
    pub corruption: Option<ModuleCorruption>,
}

impl ModuleTableCase {
    fn entries(&self, table: ModuleTable) -> Option<usize> {
        match table {
            ModuleTable::Atoms => Some(self.atoms.len()),
            ModuleTable::Imports => Some(self.imports.len()),
            ModuleTable::Exports => Some(self.exports.len()),
            ModuleTable::Locals => self.locals.as_ref().map(Vec::len),
            ModuleTable::Funs => self.funs.as_ref().map(Vec::len),
            ModuleTable::Code => Some(self.code_labels.len()),
        }
    }
}

/// Encodes an unsigned operand as a compact term with the literal tag.
fn encode_compact_literal(value: u32) -> Vec<u8> {
    if value < 16 {
        vec![(value as u8) << 4]
    } else if value < 2048 {
        vec![0x08 | (((value >> 8) as u8) << 5), value as u8]
    } else {
        // A leading zero byte would be needed for values with the top bit
        // set, which are not generated.
        let mut out = vec![0x18 | (2 << 5)];
        out.extend_from_slice(&value.to_be_bytes());
        out
    }
}

fn encode_word_table<const N: usize>(entries: &[[u32; N]]) -> Vec<u8> {
    let mut out = (entries.len() as u32).to_be_bytes().to_vec();
    for word in entries.iter().flatten() {
        out.extend_from_slice(&word.to_be_bytes());
    }
    out
}

/// Payload of one chunk, before corruption.
fn module_table_payload(case: &ModuleTableCase, table: ModuleTable) -> Option<Vec<u8>> {
    match table {
        ModuleTable::Atoms => {
            let count = case.atoms.len() as i32;
            let mut out = if case.long_format { -count } else { count }
                .to_be_bytes()
                .to_vec();
            out.extend(if case.long_format {
                encode_atoms_long(&case.atoms)
            } else {
                encode_atoms_short(&case.atoms)
            });
            Some(out)
        }
        ModuleTable::Imports => Some(encode_word_table(&case.imports)),
        ModuleTable::Exports => Some(encode_word_table(&case.exports)),
        ModuleTable::Locals => case.locals.as_deref().map(encode_word_table),
        ModuleTable::Funs => case.funs.as_deref().map(encode_word_table),
        ModuleTable::Code => {
            let mut out = vec![0u8; 20];
            out[12..16].copy_from_slice(&case.labels_count.to_be_bytes());
            for (i, &label) in case.code_labels.iter().enumerate() {
                let operand = match case.corruption {
                    Some(ModuleCorruption::CodeLabel { entry, value }) if entry == i => value,
                    _ => label,
                };
                out.push(1);
                out.extend(encode_compact_literal(operand));
            }
            out.push(3);
            Some(out)
        }
    }
}

pub fn encode_module_table_case(case: &ModuleTableCase) -> Vec<u8> {
    let put = |payload: &mut Vec<u8>, pos: usize, value: u32| {
        payload[pos..pos + 4].copy_from_slice(&value.to_be_bytes());
    };
    let mut chunks = Vec::new();
    for table in ModuleTable::ALL {
        let Some(mut payload) = module_table_payload(case, table) else {
            continue;
        };
        match case.corruption {
            Some(ModuleCorruption::Missing(t)) if t == table => continue,
            Some(ModuleCorruption::Truncated { table: t, len }) if t == table => {
                payload.truncate(len)
            }
            Some(ModuleCorruption::Count { table: t, value }) if t == table => {
                put(&mut payload, 0, value)
            }
            Some(ModuleCorruption::AtomLength) if table == ModuleTable::Atoms => {
                // Dropping the last byte has the same effect as increasing the
                // length, for both encodings.
                payload.pop();
            }
            Some(ModuleCorruption::AtomIndex {
                table: t,
                entry,
                field,
                value,
            }) if t == table => {
                let words = if table == ModuleTable::Funs { 6 } else { 3 };
                put(&mut payload, 4 + (entry * words + field) * 4, value);
            }
            Some(ModuleCorruption::EntryLabel {
                table: t,
                entry,
                value,
            }) if t == table => {
                let words = if table == ModuleTable::Funs { 6 } else { 3 };
                put(&mut payload, 4 + (entry * words + 2) * 4, value);
            }
            _ => {}
        }
        chunks.push(IffChunk {
            name: table.chunk_name(),
            data: payload,
        });
    }
    encode_beam(&IffCase { chunks })
}

fn module_corruption_support(case: &ModuleTableCase, corruption: &ModuleCorruption) -> bool {
    let max_atom = case.atoms.len() as u32;
    let bad_atom = |value: u32| value == 0 || value > max_atom;
    match *corruption {
        ModuleCorruption::Missing(table) => {
            !matches!(table, ModuleTable::Locals | ModuleTable::Funs)
        }
        ModuleCorruption::Truncated { table, len } => match table {
            // Only the header of the code is checked when loading.
            ModuleTable::Code => len < 20,
            _ => module_table_payload(case, table).is_some_and(|payload| len < payload.len()),
        },
        ModuleCorruption::Count { table, value } => match table {
            ModuleTable::Code => false,
            // The first atom is the module name.
            ModuleTable::Atoms if value == 0 => true,
            ModuleTable::Atoms if case.long_format => value.wrapping_neg() as i32 > max_atom as i32,
            ModuleTable::Atoms => value as i32 > max_atom as i32,
            _ => case.entries(table).is_some_and(|len| value as usize > len),
        },
        ModuleCorruption::AtomLength => case.atoms.last().is_some_and(|atom| !atom.is_empty()),
        ModuleCorruption::AtomIndex {
            table,
            entry,
            field,
            value,
        } => {
            !matches!(table, ModuleTable::Atoms | ModuleTable::Code)
                && field <= usize::from(table == ModuleTable::Imports)
                && case.entries(table).is_some_and(|len| entry < len)
                && bad_atom(value)
        }
        ModuleCorruption::EntryLabel {
            table,
            entry,
            value,
        } => {
            matches!(
                table,
                ModuleTable::Exports | ModuleTable::Locals | ModuleTable::Funs
            ) && case.entries(table).is_some_and(|len| entry < len)
                && value >= case.labels_count
        }
        ModuleCorruption::CodeLabel { entry, value } => {
            entry < case.code_labels.len() && value >= case.labels_count && value < 0x8000_0000
        }
    }
}

#[ephyra::generator]
pub fn module_table_case_support(case: &ModuleTableCase) -> bool {
    let max_atom = case.atoms.len() as u32;
    let atom_ok = |value: u32| value >= 1 && value <= max_atom;
    let function_ok = |atom: u32, label: u32| atom_ok(atom) && label < case.labels_count;
    !case.atoms.is_empty()
        && case.atoms.len() <= 8
        && case.atoms.iter().all(|a| a.len() <= 255)
        && case.imports.len() <= 8
        && case.imports.iter().all(|e| atom_ok(e[0]) && atom_ok(e[1]))
        && case.exports.len() <= 8
        && case.exports.iter().all(|e| function_ok(e[0], e[2]))
        && case
            .locals
            .iter()
            .flatten()
            .all(|e| function_ok(e[0], e[2]))
        && case.funs.iter().flatten().all(|e| function_ok(e[0], e[2]))
        && case.code_labels.len() <= 8
        && case.code_labels.iter().all(|&l| l < case.labels_count)
        && case
            .corruption
            .as_ref()
            .map_or(true, |c| module_corruption_support(case, c))
}

pub fn module_table_case_metrics(
    case: &ModuleTableCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    let is = |matched: bool| if matched { 1.0 } else { 0.0 };
    let c = &case.corruption;
    vec![
        ("beam_len", encode_module_table_case(case).len() as f64),
        ("valid", is(c.is_none())),
        ("missing", is(matches!(c, Some(ModuleCorruption::Missing(_))))),
        ("truncated", is(matches!(c, Some(ModuleCorruption::Truncated { .. })))),
        ("count", is(matches!(c, Some(ModuleCorruption::Count { .. })))),
        ("atom_length", is(matches!(c, Some(ModuleCorruption::AtomLength)))),
        ("atom_index", is(matches!(c, Some(ModuleCorruption::AtomIndex { .. })))),
        ("entry_label", is(matches!(c, Some(ModuleCorruption::EntryLabel { .. })))),
        ("code_label", is(matches!(c, Some(ModuleCorruption::CodeLabel { .. })))),
    ]
}

#[ephyra::shrinker]
fn shrink_module_table_case(case: &ModuleTableCase) -> Vec<ModuleTableCase> {
    let mut candidates = Vec::new();
    // Drop the last entry of each table, as long as the corruption still
    // applies.
    for table in ModuleTable::ALL {
        let mut smaller = case.clone();
        let dropped = match table {
            ModuleTable::Atoms => smaller.atoms.pop().is_some(),
            ModuleTable::Imports => smaller.imports.pop().is_some(),
            ModuleTable::Exports => smaller.exports.pop().is_some(),
            ModuleTable::Locals => smaller.locals.as_mut().is_some_and(|t| t.pop().is_some()),
            ModuleTable::Funs => smaller.funs.as_mut().is_some_and(|t| t.pop().is_some()),
            ModuleTable::Code => smaller.code_labels.pop().is_some(),
        };
        if dropped
            && module_table_case_support(&smaller)
            && encode_module_table_case(&smaller).len() < encode_module_table_case(case).len()
        {
            candidates.push(smaller);
        }
    }
    candidates
}

fn gen_module_corruption(g: &mut Source, case: &ModuleTableCase) -> ModuleCorruption {
    let max_atom = case.atoms.len() as u32;
    let with_entries = |tables: &[ModuleTable]| -> Vec<ModuleTable> {
        tables
            .iter()
            .copied()
            .filter(|&t| case.entries(t).is_some_and(|len| len > 0))
            .collect()
    };
    let gen_label = |g: &mut Source| match g.index(4) {
        // the first label after the end of the labels table
        0 | 1 => case.labels_count,
        2 => case.labels_count + g.int(1u32..=2000),
        _ => *g.pick(&[0xFFFFu32, 0x0100_0000, 0x7FFF_FFFF]),
    };
    let present: Vec<ModuleTable> = ModuleTable::ALL
        .into_iter()
        .filter(|&t| case.entries(t).is_some())
        .collect();
    match g.index(7) {
        0 => ModuleCorruption::Missing(*g.pick(&[
            ModuleTable::Atoms,
            ModuleTable::Imports,
            ModuleTable::Exports,
            ModuleTable::Code,
        ])),
        1 => {
            let table = *g.pick(&present);
            let len = match table {
                ModuleTable::Code => 20,
                _ => module_table_payload(case, table).map_or(4, |payload| payload.len()),
            };
            ModuleCorruption::Truncated {
                table,
                len: g.int(0usize..len),
            }
        }
        2 => {
            let tables: Vec<ModuleTable> = present
                .into_iter()
                .filter(|&t| t != ModuleTable::Code)
                .collect();
            let table = *g.pick(&tables);
            let len = case.entries(table).unwrap_or(0) as u32;
            // The large counts wrap 32 bits when multiplied by the size of an
            // entry (12 or 24 bytes).
            let count = match g.index(4) {
                0 | 1 => len + 1,
                2 => len + g.int(1u32..=1000),
                _ => *g.pick(&[0x2000_0000u32, 0x4000_0000, 0x7FFF_FFFF]),
            };
            let value = if table != ModuleTable::Atoms {
                *g.pick(&[count, count, count, 0xFFFF_FFFF])
            } else if g.bool_with(0.1) {
                0
            } else if case.long_format {
                count.wrapping_neg()
            } else {
                count
            };
            ModuleCorruption::Count { table, value }
        }
        3 if case.atoms.last().is_some_and(|atom| !atom.is_empty()) => ModuleCorruption::AtomLength,
        4 => {
            let tables = with_entries(&[
                ModuleTable::Imports,
                ModuleTable::Exports,
                ModuleTable::Locals,
                ModuleTable::Funs,
            ]);
            if tables.is_empty() {
                return ModuleCorruption::Missing(ModuleTable::Exports);
            }
            let table = *g.pick(&tables);
            ModuleCorruption::AtomIndex {
                table,
                entry: g.int(0usize..case.entries(table).unwrap_or(1)),
                field: if table == ModuleTable::Imports {
                    g.index(2)
                } else {
                    0
                },
                value: *g.pick(&[0, max_atom + 1, max_atom + 2, 0xFFFF, 0x7FFF_FFFF, u32::MAX]),
            }
        }
        5 => {
            let tables = with_entries(&[
                ModuleTable::Exports,
                ModuleTable::Locals,
                ModuleTable::Funs,
            ]);
            if tables.is_empty() {
                return ModuleCorruption::Missing(ModuleTable::Imports);
            }
            let table = *g.pick(&tables);
            ModuleCorruption::EntryLabel {
                table,
                entry: g.int(0usize..case.entries(table).unwrap_or(1)),
                value: gen_label(g),
            }
        }
        _ if !case.code_labels.is_empty() => ModuleCorruption::CodeLabel {
            entry: g.int(0usize..case.code_labels.len()),
            value: gen_label(g),
        },
        _ => ModuleCorruption::Missing(ModuleTable::Code),
    }
}

#[ephyra::generator(module_table_case_support, metrics = module_table_case_metrics)]
pub fn module_table_cases() -> impl Gen<Value = ModuleTableCase> {
    (|g: &mut Source| {
        let long_format = g.bool_with(0.5);
        let atoms: Vec<Vec<u8>> = (0..g.int(1usize..=5))
            .map(|_| {
                let len = *g.pick(&[0usize, 1, 3, 15, 16, 40, 255]);
                draw_bytes(g, len)
            })
            .collect();
        let max_atom = atoms.len() as u32;
        let labels_count = *g.pick(&[1u32, 2, 3, 15, 16, 17, 40]);
        let functions = |g: &mut Source| -> Vec<[u32; 3]> {
            (0..g.int(0usize..=4))
                .map(|_| {
                    [
                        g.int(1u32..=max_atom),
                        g.int(0u32..=10),
                        g.int(0u32..labels_count),
                    ]
                })
                .collect()
        };
        let imports = (0..g.int(0usize..=4))
            .map(|_| {
                [
                    g.int(1u32..=max_atom),
                    g.int(1u32..=max_atom),
                    g.int(0u32..=10),
                ]
            })
            .collect();
        let exports = functions(g);
        let locals = if g.bool_with(0.7) {
            Some(functions(g))
        } else {
            None
        };
        let funs = if g.bool_with(0.7) {
            Some(
                functions(g)
                    .into_iter()
                    .enumerate()
                    .map(|(i, [atom, arity, label])| [atom, arity, label, i as u32, 0, 42])
                    .collect(),
            )
        } else {
            None
        };
        let code_labels = (0..g.int(0usize..=4))
            .map(|_| g.int(0u32..labels_count))
            .collect();
        let mut case = ModuleTableCase {
            atoms,
            long_format,
            imports,
            exports,
            locals,
            funs,
            labels_count,
            code_labels,
            corruption: None,
        };
        if g.bool_with(0.75) {
            case.corruption = Some(gen_module_corruption(g, &case));
        }
        case
    })
    .with_shrink(shrink_module_table_case)
}

// ---------------------------------------------------------------------------
// BEAM literal tables (LitU / LitT)
// ---------------------------------------------------------------------------

/// A simple term that can be encoded as an external term literal entry.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum LiteralSpec {
    Nil,
    Int(i32),
    Atom(Vec<u8>),
    Binary(Vec<u8>),
    Bitstring {
        bytes: Vec<u8>,
        trailing_bits: u8,
    },
    Tuple(Vec<LiteralSpec>),
}

impl LiteralSpec {
    pub fn to_compare_term(&self) -> CompareTerm {
        match self {
            LiteralSpec::Nil => CompareTerm::Nil,
            LiteralSpec::Int(value) => CompareTerm::Int(*value as i64),
            LiteralSpec::Atom(bytes) => CompareTerm::Atom(bytes.clone()),
            LiteralSpec::Binary(bytes) => CompareTerm::Binary(bytes.clone()),
            LiteralSpec::Bitstring {
                bytes,
                trailing_bits,
            } => CompareTerm::Bitstring {
                bytes: bytes.clone(),
                bits: (bytes.len() - 1) * 8 + *trailing_bits as usize,
            },
            LiteralSpec::Tuple(items) => CompareTerm::Tuple(
                items.iter().map(LiteralSpec::to_compare_term).collect(),
            ),
        }
    }

    pub(crate) fn encode_etf_body(&self, out: &mut Vec<u8>) {
        match self {
            LiteralSpec::Nil => out.push(106),
            LiteralSpec::Int(value) => {
                if (0..=255).contains(value) {
                    out.push(97);
                    out.push(*value as u8);
                } else {
                    out.push(98);
                    out.extend_from_slice(&value.to_be_bytes());
                }
            }
            LiteralSpec::Atom(bytes) => {
                out.push(119);
                out.push(bytes.len() as u8);
                out.extend_from_slice(bytes);
            }
            LiteralSpec::Binary(bytes) => {
                out.push(109);
                out.extend_from_slice(&(bytes.len() as u32).to_be_bytes());
                out.extend_from_slice(bytes);
            }
            LiteralSpec::Bitstring {
                bytes,
                trailing_bits,
            } => {
                out.push(77);
                out.extend_from_slice(&(bytes.len() as u32).to_be_bytes());
                out.push(*trailing_bits);
                out.extend_from_slice(bytes);
            }
            LiteralSpec::Tuple(items) => {
                out.push(104);
                out.push(items.len() as u8);
                for item in items {
                    item.encode_etf_body(out);
                }
            }
        }
    }

    pub fn encode_etf(&self) -> Vec<u8> {
        let mut out = vec![131];
        self.encode_etf_body(&mut out);
        out
    }
}

pub(crate) fn literal_spec_support(term: &LiteralSpec, depth: usize, total: &mut usize) -> bool {
    if depth > 4 {
        return false;
    }
    match term {
        LiteralSpec::Nil => {
            *total += 1;
            *total <= 512
        }
        LiteralSpec::Int(_) => {
            *total += 5;
            *total <= 512
        }
        LiteralSpec::Atom(bytes) => {
            if bytes.is_empty() || bytes.len() > 64 || !bytes.iter().all(u8::is_ascii) {
                return false;
            }
            *total += 2 + bytes.len();
            *total <= 512
        }
        LiteralSpec::Binary(bytes) => {
            if bytes.len() > 256 {
                return false;
            }
            *total += 5 + bytes.len();
            *total <= 512
        }
        LiteralSpec::Bitstring {
            bytes,
            trailing_bits,
        } => {
            if bytes.is_empty()
                || bytes.len() > 256
                || !(1..=7).contains(trailing_bits)
                || (bytes[bytes.len() - 1] & ((1u8 << (8 - *trailing_bits)) - 1)) != 0
            {
                return false;
            }
            *total += 6 + bytes.len();
            *total <= 512
        }
        LiteralSpec::Tuple(items) => {
            if items.len() > 4 {
                return false;
            }
            *total += 2;
            if *total > 512 {
                return false;
            }
            items
                .iter()
                .all(|item| literal_spec_support(item, depth + 1, total))
        }
    }
}

fn zlib_stored_compress(data: &[u8]) -> Vec<u8> {
    let mut out = vec![0x78, 0x01];
    let chunks: Vec<&[u8]> = data.chunks(65535).collect();
    if chunks.is_empty() {
        out.extend_from_slice(&[0x01, 0x00, 0x00, 0xFF, 0xFF]);
    } else {
        for (index, chunk) in chunks.iter().enumerate() {
            let final_block = index + 1 == chunks.len();
            out.push(if final_block { 0x01 } else { 0x00 });
            let len = chunk.len() as u16;
            out.extend_from_slice(&len.to_le_bytes());
            out.extend_from_slice(&(!len).to_le_bytes());
            out.extend_from_slice(chunk);
        }
    }
    let mut a = 1u32;
    let mut b = 0u32;
    for &byte in data {
        a = (a + byte as u32) % 65521;
        b = (b + a) % 65521;
    }
    out.extend_from_slice(&((b << 16) | a).to_be_bytes());
    out
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LiteralChunkKind {
    LitU,
    LitTUncompressed,
    LitTCompressed,
}

pub fn encode_literal_table(entries: &[Vec<u8>]) -> Vec<u8> {
    let mut table = (entries.len() as u32).to_be_bytes().to_vec();
    for entry in entries {
        table.extend_from_slice(&(entry.len() as u32).to_be_bytes());
        table.extend_from_slice(entry);
    }
    table
}

pub fn encode_literal_chunk_payload(kind: LiteralChunkKind, table: &[u8]) -> Vec<u8> {
    match kind {
        LiteralChunkKind::LitU => table.to_vec(),
        LiteralChunkKind::LitTUncompressed => {
            let mut payload = 0u32.to_be_bytes().to_vec();
            payload.extend_from_slice(table);
            payload
        }
        LiteralChunkKind::LitTCompressed => {
            let mut payload = (table.len() as u32).to_be_bytes().to_vec();
            payload.extend_from_slice(&zlib_stored_compress(table));
            payload
        }
    }
}

/// Arbitrary literal chunk payloads and `module_load_literal` queries.
/// `expected_terms` is `None` when loading the module must fail, or the
/// literal table prefix/list that must load when it succeeds.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleLiteralCase {
    pub kind: LiteralChunkKind,
    pub payload: Vec<u8>,
    pub expected_terms: Option<Vec<LiteralSpec>>,
    pub queries: Vec<i32>,
}

impl ModuleLiteralCase {
    pub fn size(&self) -> u64 {
        (self.payload.len()
            + self.expected_terms.as_ref().map_or(0, |v| v.len() * 8)
            + self.queries.len() * 4) as u64
    }
}

#[ephyra::generator]
pub fn module_literal_case_support(case: &ModuleLiteralCase) -> bool {
    case.payload.len() <= 1024
        && !case.queries.is_empty()
        && case.queries.len() <= 32
        && case.expected_terms.as_ref().map_or(true, |terms| {
            terms.len() <= 8
                && terms.iter().all(|term| {
                    let mut size = 0;
                    literal_spec_support(term, 0, &mut size)
                })
        })
}

pub fn module_literal_case_metrics(case: &ModuleLiteralCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("payload_len", case.payload.len() as f64),
        (
            "terms",
            case.expected_terms.as_ref().map_or(0, Vec::len) as f64,
        ),
        ("loads", if case.expected_terms.is_some() { 1.0 } else { 0.0 }),
    ]
}

#[ephyra::shrinker]
fn shrink_module_literal_case(case: &ModuleLiteralCase) -> Vec<ModuleLiteralCase> {
    let mut out = Vec::new();
    if case.queries.len() > 1 {
        out.push(ModuleLiteralCase {
            kind: case.kind,
            payload: case.payload.clone(),
            expected_terms: case.expected_terms.clone(),
            queries: case.queries[..case.queries.len() / 2].to_vec(),
        });
    }
    let empty_table = encode_literal_table(&[]);
    let minimal = ModuleLiteralCase {
        kind: case.kind,
        payload: encode_literal_chunk_payload(case.kind, &empty_table),
        expected_terms: Some(Vec::new()),
        queries: vec![0, -1, 1],
    };
    if minimal.size() < case.size() {
        out.push(minimal);
    }
    out
}

pub(crate) fn gen_literal_spec(g: &mut Source, depth: usize) -> LiteralSpec {
    let tuple_ok = depth < 3;
    let choice = g.index(if tuple_ok { 7 } else { 6 });
    match choice {
        0 => LiteralSpec::Nil,
        1 => LiteralSpec::Int(match g.index(5) {
            0 => g.int(0i32..=255),
            1 => g.int(-1000i32..=1000),
            2 => *g.pick(&[i32::MIN, -1, 0, 255, 256, i32::MAX]),
            3 => g.int(-100_000i32..=100_000),
            _ => draw_u64(g) as u32 as i32,
        }),
        2 => {
            let len = g.int(1usize..=12);
            LiteralSpec::Atom((0..len).map(|_| g.int(b'a'..=b'z')).collect())
        }
        3 => {
            let len = match g.index(5) {
                0 => 0,
                1 => g.int(0usize..=16),
                2 => g.int(0usize..=96),
                3 => *g.pick(&[31usize, 32, 33, 64]),
                _ => g.int(0usize..=32),
            };
            LiteralSpec::Binary(draw_bytes(g, len))
        }
        4 if tuple_ok => {
            let arity = g.int(0usize..=3);
            LiteralSpec::Tuple((0..arity).map(|_| gen_literal_spec(g, depth + 1)).collect())
        }
        5 => {
            let trailing_bits = *g.pick(&[1u8, 2, 3, 7]);
            let len = match g.index(5) {
                0 => 1,
                1 => g.int(1usize..=8),
                2 => g.int(1usize..=40),
                3 => *g.pick(&[31usize, 32, 33, 64]),
                _ => g.int(1usize..=16),
            };
            let mut bytes = draw_bytes(g, len);
            let mask = (1u8 << (8 - trailing_bits)) - 1;
            bytes[len - 1] &= !mask;
            LiteralSpec::Bitstring {
                bytes,
                trailing_bits,
            }
        }
        _ => LiteralSpec::Int(g.int(-10i32..=10)),
    }
}

fn compressed_size_mismatch(g: &mut Source, payload: &mut [u8], required: u32) {
    let bad = if g.bool_with(0.5) {
        required.wrapping_add(1)
    } else if required > 1 {
        required - 1
    } else {
        required.wrapping_add(2)
    };
    let bad = if bad == 0 || bad == required {
        required.wrapping_add(3)
    } else {
        bad
    };
    payload[0..4].copy_from_slice(&bad.to_be_bytes());
}

#[ephyra::generator(module_literal_case_support, metrics = module_literal_case_metrics)]
pub fn module_literal_cases() -> impl Gen<Value = ModuleLiteralCase> {
    (|g: &mut Source| {
        let kind = match g.index(3) {
            0 => LiteralChunkKind::LitU,
            1 => LiteralChunkKind::LitTUncompressed,
            _ => LiteralChunkKind::LitTCompressed,
        };
        let term_count = g.int(0usize..=5);
        let terms: Vec<LiteralSpec> = (0..term_count)
            .map(|_| gen_literal_spec(g, 0))
            .collect();
        let entries: Vec<Vec<u8>> = terms.iter().map(LiteralSpec::encode_etf).collect();
        let table = encode_literal_table(&entries);
        let base_payload = encode_literal_chunk_payload(kind, &table);
        let mut payload = base_payload.clone();
        let mut expected_terms = Some(terms.clone());
        let table_start = match kind {
            LiteralChunkKind::LitU => 0usize,
            LiteralChunkKind::LitTUncompressed => 4usize,
            LiteralChunkKind::LitTCompressed => 0usize,
        };
        match g.index(10) {
            0..=5 => {}
            6 => {
                let cut = g.int(0usize..=payload.len());
                let base_len = payload.len();
                payload.truncate(cut);
                if cut < base_len {
                    expected_terms = None;
                }
            }
            7 => {
                match kind {
                    LiteralChunkKind::LitU | LiteralChunkKind::LitTUncompressed => {
                        let actual = terms.len() as u32;
                        let mut bad = match g.index(4) {
                            0 => actual.saturating_sub(1),
                            1 => actual.wrapping_add(1),
                            2 => 0xFFFF_FFFF,
                            _ => 0,
                        };
                        if bad == actual {
                            bad = bad.wrapping_add(1);
                        }
                        payload[table_start..table_start + 4]
                            .copy_from_slice(&bad.to_be_bytes());
                    }
                    LiteralChunkKind::LitTCompressed => {
                        compressed_size_mismatch(g, &mut payload, table.len() as u32);
                    }
                }
                expected_terms = None;
            }
            8 => {
                if kind == LiteralChunkKind::LitTCompressed {
                    compressed_size_mismatch(g, &mut payload, table.len() as u32);
                    expected_terms = None;
                } else if !entries.is_empty() {
                    let index = g.int(0usize..entries.len());
                    let mut offset = table_start + 4;
                    for entry in &entries[..index] {
                        offset += 4 + entry.len();
                    }
                    let original = entries[index].len() as u32;
                    let bad = if g.bool_with(0.5) {
                        original.wrapping_add(1)
                    } else if original > 0 {
                        original - 1
                    } else {
                        1
                    };
                    payload[offset..offset + 4].copy_from_slice(&bad.to_be_bytes());
                    expected_terms = None;
                } else if kind == LiteralChunkKind::LitTUncompressed {
                    payload[0..4].copy_from_slice(&1u32.to_be_bytes());
                    expected_terms = None;
                } else {
                    payload[0..4].copy_from_slice(&1u32.to_be_bytes());
                    expected_terms = None;
                }
            }
            _ => {
                match kind {
                    LiteralChunkKind::LitTUncompressed => {
                        payload[0..4].copy_from_slice(&1u32.to_be_bytes());
                    }
                    LiteralChunkKind::LitTCompressed => {
                        compressed_size_mismatch(g, &mut payload, table.len() as u32);
                    }
                    LiteralChunkKind::LitU => {
                        payload.push(g.int(1u8..=255));
                    }
                }
                expected_terms = None;
            }
        }
        let n = terms.len() as i32;
        let mut queries = vec![-1, 0, i32::MIN, i32::MAX, n, n + 1];
        if n > 0 {
            queries.push(n - 1);
        }
        for _ in 0..g.int(0usize..=4) {
            queries.push(g.int(-3i32..=10));
        }
        ModuleLiteralCase {
            kind,
            payload,
            expected_terms,
            queries,
        }
    })
    .with_shrink(shrink_module_literal_case)
}

/// Encodes a minimal module with the generated LitU or LitT chunk.
pub fn encode_module_beam_with_literal(case: &ModuleLiteralCase) -> Vec<u8> {
    let name = match case.kind {
        LiteralChunkKind::LitU => *b"LitU",
        LiteralChunkKind::LitTUncompressed | LiteralChunkKind::LitTCompressed => *b"LitT",
    };
    encode_module_beam_with_chunks(vec![IffChunk {
        name,
        data: case.payload.clone(),
    }])
}

// ---------------------------------------------------------------------------
// BEAM line lookup (module_find_line)
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleLineEntry {
    pub line: u32,
    pub location_ix: u16,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleLineLookupCase {
    pub line_chunk: Vec<u8>,
    pub code_data: Vec<u8>,
    pub queries: Vec<u32>,
    pub refs: Vec<ModuleLineEntry>,
    pub file_names: Vec<Vec<u8>>,
    pub code_refs: Vec<(u32, u32)>,
}

impl ModuleLineLookupCase {
    pub fn size(&self) -> u64 {
        (self.line_chunk.len()
            + self.code_data.len()
            + self.queries.len() * 4
            + self.code_refs.len() * 8) as u64
    }
}

#[ephyra::generator]
pub fn module_line_lookup_case_support(case: &ModuleLineLookupCase) -> bool {
    case.line_chunk.len() <= 2048
        && case.code_data.len() <= 2048
        && !case.queries.is_empty()
        && case.queries.len() <= 32
        && case.refs.len() <= 16
        && case.file_names.len() <= 8
        && case.file_names.iter().all(|name| name.len() <= 16)
        && case.code_refs.len() <= 32
        && case.refs.iter().all(|entry| entry.location_ix as usize <= case.file_names.len())
        && case.code_refs.iter().all(|&(offset, _)| offset < u32::MAX)
}

pub fn module_line_lookup_case_metrics(
    case: &ModuleLineLookupCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("line_chunk_len", case.line_chunk.len() as f64),
        ("code_len", case.code_data.len() as f64),
        ("queries", case.queries.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_module_line_lookup_case(case: &ModuleLineLookupCase) -> Vec<ModuleLineLookupCase> {
    let mut out = Vec::new();
    if case.queries.len() > 1 {
        out.push(ModuleLineLookupCase {
            line_chunk: case.line_chunk.clone(),
            code_data: case.code_data.clone(),
            queries: case.queries[..case.queries.len() / 2].to_vec(),
            refs: case.refs.clone(),
            file_names: case.file_names.clone(),
            code_refs: case.code_refs.clone(),
        });
    }
    out
}

fn push_code_literal(out: &mut Vec<u8>, value: u32) {
    if value <= 15 {
        out.push((value as u8) << 4);
    } else if value <= 0x7FF {
        out.push(((((value >> 8) & 0x7) as u8) << 5) | 0x08);
        out.push(value as u8);
    } else {
        let (sz, bytes) = if value <= 0xFFFF {
            (2usize, value.to_be_bytes()[2..].to_vec())
        } else if value <= 0xFF_FFFF {
            (3usize, value.to_be_bytes()[1..].to_vec())
        } else {
            (4usize, value.to_be_bytes().to_vec())
        };
        out.push((((sz - 2) as u8) << 5) | 0x18);
        out.extend_from_slice(&bytes);
    }
}

fn push_line_location_tag(out: &mut Vec<u8>, location_ix: u16, prefer_large: bool) {
    if location_ix <= 15 && !prefer_large {
        out.push((((location_ix as u8) << 4) & 0xF0) | 2);
    } else {
        out.push(((((location_ix >> 8) & 0x7) as u8) << 5) | 0x0A);
        out.push((location_ix & 0xFF) as u8);
    }
}

#[ephyra::generator(
    module_line_lookup_case_support,
    metrics = module_line_lookup_case_metrics
)]
pub fn module_line_lookup_cases() -> impl Gen<Value = ModuleLineLookupCase> {
    (|g: &mut Source| {
        let file_count = g.int(0usize..=4);
        let file_names: Vec<Vec<u8>> = (0..file_count)
            .map(|_| {
                let len = g.int(0usize..=12);
                (0..len).map(|_| g.int(b'a'..=b'z')).collect()
            })
            .collect();
        let ref_count = g.int(0usize..=6);
        let mut line_chunk = Vec::new();
        line_chunk.extend_from_slice(&0u32.to_be_bytes());
        line_chunk.extend_from_slice(&g.int(0u32..=255).to_be_bytes());
        line_chunk.extend_from_slice(&g.int(0u32..=64).to_be_bytes());
        line_chunk.extend_from_slice(&(ref_count as u32).to_be_bytes());
        line_chunk.extend_from_slice(&(file_count as u32).to_be_bytes());
        let mut refs = Vec::new();
        let mut location_ix = 0u16;
        for _ in 0..ref_count {
            if file_count > 0 && g.bool_with(0.45) {
                location_ix = g.int(0u32..=file_count as u32) as u16;
                push_line_location_tag(&mut line_chunk, location_ix, g.bool_with(0.35));
            }
            let line = match g.index(5) {
                0 => g.int(0u32..=15),
                1 => g.int(0u32..=0x7FF),
                2 => g.int(0u32..=0xFFFF),
                3 => g.int(0u32..=0xFF_FFFF),
                _ => draw_u64(g) as u32,
            };
            let mut encoded = Vec::new();
            push_compact_line_ref(&mut encoded, line);
            line_chunk.extend_from_slice(&encoded);
            refs.push(ModuleLineEntry { line, location_ix });
        }
        for name in &file_names {
            line_chunk.extend_from_slice(&(name.len() as u16).to_be_bytes());
            line_chunk.extend_from_slice(name);
        }

        let instruction_count = g.int(0usize..=6);
        let mut code = Vec::new();
        let mut code_refs = Vec::new();
        for _ in 0..instruction_count {
            let line_ref = match g.index(7) {
                0 => 0u32,
                1..=3 => {
                    if ref_count > 0 {
                        g.int(1u32..=ref_count as u32)
                    } else {
                        0
                    }
                }
                4 => *g.pick(&[0x800u32, 0x1_0000, 0x100_0000, 0xFFFF_FFFF]),
                5 => g.int(0u32..=ref_count as u32 + 2),
                _ => {
                    if ref_count > 0 {
                        g.int(1u32..=ref_count as u32)
                    } else {
                        g.int(0u32..=2)
                    }
                }
            };
            code.push(153); // OP_LINE
            let operand_offset = code.len() as u32;
            push_code_literal(&mut code, line_ref);
            if line_ref != 0 {
                code_refs.push((operand_offset, line_ref));
            }
        }
        code.push(3); // OP_INT_CALL_END
        let mut code_data = vec![0u8; 20];
        code_data.extend_from_slice(&code);

        let mut queries = vec![0u32];
        for &(offset, _) in &code_refs {
            queries.push(offset);
            queries.push(offset.saturating_sub(1));
            queries.push(offset.saturating_add(1));
            queries.push(offset.saturating_add(2));
        }
        queries.push(code.len() as u32);
        queries.push(code.len() as u32 + 1);
        for _ in 0..g.int(0usize..=3) {
            queries.push(g.int(0u32..=code.len() as u32 + 4));
        }
        queries.sort_unstable();
        queries.dedup();
        if queries.len() > 32 {
            queries.truncate(32);
        }
        ModuleLineLookupCase {
            line_chunk,
            code_data,
            queries,
            refs,
            file_names,
            code_refs,
        }
    })
    .with_shrink(shrink_module_line_lookup_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleLineLookupResult {
    pub found: bool,
    pub line: u32,
    pub filename: Vec<u8>,
}

/// Reference model for `module_find_line` over a generated line-lookup case.
pub fn module_line_lookup_expected(
    case: &ModuleLineLookupCase,
    offset: u32,
) -> ModuleLineLookupResult {
    let not_found = ModuleLineLookupResult {
        found: false,
        line: 0,
        filename: Vec::new(),
    };
    if case.code_refs.is_empty() {
        return not_found;
    }
    let lookup = |line_ref: u32| -> ModuleLineLookupResult {
        if line_ref == 0 || line_ref > case.refs.len() as u32 {
            return not_found.clone();
        }
        let entry = &case.refs[(line_ref - 1) as usize];
        let filename = if entry.location_ix == 0 {
            Vec::new()
        } else {
            case.file_names
                .get((entry.location_ix - 1) as usize)
                .cloned()
                .unwrap_or_default()
        };
        ModuleLineLookupResult {
            found: true,
            line: entry.line,
            filename,
        }
    };
    let mut prev_line_ref = None;
    for &(ref_offset, line_ref) in &case.code_refs {
        if offset == ref_offset {
            return lookup(line_ref);
        }
        if offset < ref_offset {
            return match prev_line_ref {
                Some(prev) => lookup(prev),
                None => not_found,
            };
        }
        prev_line_ref = Some(line_ref);
    }
    match prev_line_ref {
        Some(prev) => lookup(prev),
        None => not_found,
    }
}

/// Encodes a minimal module with generated Code and Line chunks.
pub fn encode_module_beam_with_line_lookup(case: &ModuleLineLookupCase) -> Vec<u8> {
    let atoms_data = vec![0, 0, 0, 1, 1, b'm'];
    let imports_data = 0u32.to_be_bytes().to_vec();
    let exports_data = 0u32.to_be_bytes().to_vec();
    encode_beam(&IffCase {
        chunks: vec![
            IffChunk {
                name: *b"AtU8",
                data: atoms_data,
            },
            IffChunk {
                name: *b"Code",
                data: case.code_data.clone(),
            },
            IffChunk {
                name: *b"ImpT",
                data: imports_data,
            },
            IffChunk {
                name: *b"ExpT",
                data: exports_data,
            },
            IffChunk {
                name: *b"Line",
                data: case.line_chunk.clone(),
            },
        ],
    })
}

// ---------------------------------------------------------------------------
// NIF resource lifecycle
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResourceOp {
    Alloc { size: u32 },
    Keep(u8),
    Release(u8),
    Serialize(u8),
    Unserialize(u64),
    Unmark(u8),
    RefCount(u8),
    DtorCount(u8),
    Roundtrip(u8),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResourceCase {
    pub ops: Vec<ResourceOp>,
}

pub fn encode_resource_ops(case: &ResourceCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            ResourceOp::Alloc { size } => {
                out.push(0);
                out.extend_from_slice(&size.to_le_bytes());
            }
            ResourceOp::Keep(slot) => {
                out.push(1);
                out.push(*slot);
            }
            ResourceOp::Release(slot) => {
                out.push(2);
                out.push(*slot);
            }
            ResourceOp::Serialize(slot) => {
                out.push(3);
                out.push(*slot);
            }
            ResourceOp::Unserialize(reference) => {
                out.push(4);
                out.extend_from_slice(&reference.to_le_bytes());
            }
            ResourceOp::Unmark(slot) => {
                out.push(5);
                out.push(*slot);
            }
            ResourceOp::RefCount(slot) => {
                out.push(6);
                out.push(*slot);
            }
            ResourceOp::DtorCount(slot) => {
                out.push(7);
                out.push(*slot);
            }
            ResourceOp::Roundtrip(slot) => {
                out.push(8);
                out.push(*slot);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn resource_case_support(case: &ResourceCase) -> bool {
    case.ops.len() <= 256
}

pub fn resource_case_metrics(case: &ResourceCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_resource_case(case: &ResourceCase) -> Vec<ResourceCase> {
    let mut candidates = Vec::new();
    let empty = ResourceCase { ops: Vec::new() };
    if encode_resource_ops(&empty).len() < encode_resource_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(resource_case_support, metrics = resource_case_metrics)]
pub fn resource_cases() -> impl Gen<Value = ResourceCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=6),
            _ => g.int(0usize..=48),
        };
        // Simulate slots (refcount, alive, serialize ref) so operations target
        // live objects and unserialize queries cover live, unmarked/destroyed,
        // and bogus high-bit refs.
        let mut slots: Vec<(u64, bool, Option<u64>)> = Vec::new();
        let mut seen_refs: Vec<u64> = Vec::new();
        let mut next_ref_ticks: u64 = 1;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let live: Vec<u8> = slots
                .iter()
                .enumerate()
                .filter(|(_, s)| s.1)
                .map(|(i, _)| i as u8)
                .collect();
            match g.index(8) {
                0..=1 => {
                    let size = match g.index(5) {
                        0 => 16,
                        1 => g.int(16u32..=64),
                        _ => g.int(16u32..=4096),
                    };
                    slots.push((1, true, None));
                    ops.push(ResourceOp::Alloc { size });
                }
                2 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    slots[slot as usize].0 += 1;
                    ops.push(ResourceOp::Keep(slot));
                }
                3 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    let entry = &mut slots[slot as usize];
                    entry.0 -= 1;
                    if entry.0 == 0 {
                        entry.1 = false;
                        entry.2 = None;
                    }
                    ops.push(ResourceOp::Release(slot));
                }
                4 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    ops.push(ResourceOp::Serialize(slot));
                    if slots[slot as usize].2.is_none() {
                        let r = next_ref_ticks;
                        next_ref_ticks += 1;
                        slots[slot as usize].2 = Some(r);
                        seen_refs.push(r);
                    }
                }
                5 => {
                    if !live.is_empty() && g.bool_with(0.45) {
                        let slot = live[g.int(0usize..live.len())];
                        if slots[slot as usize].2.is_none() {
                            let r = next_ref_ticks;
                            next_ref_ticks += 1;
                            slots[slot as usize].2 = Some(r);
                            seen_refs.push(r);
                        }
                        ops.push(ResourceOp::Roundtrip(slot));
                    } else {
                        let marked_refs: Vec<u64> = slots
                            .iter()
                            .filter_map(|s| if s.1 { s.2 } else { None })
                            .collect();
                        let reference = match g.index(3) {
                            0 if !marked_refs.is_empty() => {
                                marked_refs[g.int(0usize..marked_refs.len())]
                            }
                            1 if !seen_refs.is_empty() => {
                                seen_refs[g.int(0usize..seen_refs.len())]
                            }
                            _ => draw_u64(g) | (1u64 << 63),
                        };
                        ops.push(ResourceOp::Unserialize(reference));
                    }
                }
                6 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    slots[slot as usize].2 = None;
                    ops.push(ResourceOp::Unmark(slot));
                }
                _ => {
                    if slots.is_empty() {
                        ops.push(ResourceOp::Alloc { size: 16 });
                        slots.push((1, true, None));
                    } else {
                        let slot = g.int(0usize..slots.len()) as u8;
                        ops.push(match g.index(2) {
                            0 => ResourceOp::RefCount(slot),
                            _ => ResourceOp::DtorCount(slot),
                        });
                    }
                }
            }
        }
        ResourceCase { ops }
    })
    .with_shrink(shrink_resource_case)
}

// ---------------------------------------------------------------------------
// crypto hash
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoHashOp {
    pub algo: Vec<u8>,
    pub bad_algo: Option<CompareTerm>,
    pub data: CompareTerm,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoCase {
    pub ops: Vec<CryptoHashOp>,
}

pub fn encode_crypto_ops(case: &CryptoCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        if let Some(term) = &op.bad_algo {
            out.push(1);
            encode_compare_term(term, &mut out);
        } else {
            out.push(0);
            out.extend_from_slice(&(op.algo.len() as u16).to_le_bytes());
            out.extend_from_slice(&op.algo);
        }
        encode_compare_term(&op.data, &mut out);
    }
    out
}

#[ephyra::generator]
pub fn crypto_case_support(case: &CryptoCase) -> bool {
    case.ops.len() <= 64
        && case
            .ops
            .iter()
            .all(|op| op.bad_algo.is_some() || op.algo.len() <= 254)
}

pub fn crypto_case_metrics(case: &CryptoCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_case(case: &CryptoCase) -> Vec<CryptoCase> {
    let mut candidates = Vec::new();
    let empty = CryptoCase { ops: Vec::new() };
    if encode_crypto_ops(&empty).len() < encode_crypto_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_case_support, metrics = crypto_case_metrics)]
pub fn crypto_cases() -> impl Gen<Value = CryptoCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        let ops = (0..count)
            .map(|_| {
                let (algo, bad_algo) = match g.index(10) {
                    0 => (b"md5".to_vec(), None),
                    1 => (b"sha".to_vec(), None),
                    2 => (b"sha224".to_vec(), None),
                    3 => (b"sha256".to_vec(), None),
                    4 => (b"sha384".to_vec(), None),
                    5 => (b"sha512".to_vec(), None),
                    6 => (
                        (*g.pick(&[&b"bogus"[..], &b"sha3_256"[..], &b""[..]])).to_vec(),
                        None,
                    ),
                    7 => {
                        let bad = match g.index(4) {
                            0 => CompareTerm::Int(42),
                            1 => CompareTerm::Binary(b"sha256".to_vec()),
                            2 => CompareTerm::Tuple(vec![CompareTerm::Atom(b"sha256".to_vec())]),
                            _ => CompareTerm::Nil,
                        };
                        (Vec::new(), Some(bad))
                    }
                    _ => {
                        let len = g.int(0usize..=10);
                        (draw_bytes(g, len), None)
                    }
                };
                CryptoHashOp {
                    algo,
                    bad_algo,
                    data: gen_iolist(g, 0),
                }
            })
            .collect();
        CryptoCase { ops }
    })
    .with_shrink(shrink_crypto_case)
}

// ---------------------------------------------------------------------------
// Pure-Rust hash oracle (MD5, SHA-1, SHA-256/224, SHA-512/384)
// ---------------------------------------------------------------------------

pub fn oracle_pad_md(data: &[u8], block_size: usize, little_endian_len: bool) -> Vec<u8> {
    let bit_len = (data.len() as u64) * 8;
    let mut padded = data.to_vec();
    padded.push(0x80);
    while padded.len() % block_size != block_size - 8 {
        padded.push(0);
    }
    if little_endian_len {
        padded.extend_from_slice(&bit_len.to_le_bytes());
    } else {
        padded.extend_from_slice(&bit_len.to_be_bytes());
    }
    padded
}

pub fn md5(data: &[u8]) -> [u8; 16] {
    const S: [[u32; 4]; 4] = [
        [7, 12, 17, 22],
        [5, 9, 14, 20],
        [4, 11, 16, 23],
        [6, 10, 15, 21],
    ];
    let msg = oracle_pad_md(data, 64, true);
    let (mut a0, mut b0, mut c0, mut d0): (u32, u32, u32, u32) =
        (0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476);
    for chunk in msg.chunks_exact(64) {
        let mut m = [0u32; 16];
        for i in 0..16 {
            m[i] = u32::from_le_bytes(chunk[i * 4..i * 4 + 4].try_into().unwrap());
        }
        let (mut a, mut b, mut c, mut d) = (a0, b0, c0, d0);
        for i in 0..64 {
            let (f, g) = match i / 16 {
                0 => ((b & c) | (!b & d), i),
                1 => ((d & b) | (!d & c), (5 * i + 1) % 16),
                2 => (b ^ c ^ d, (3 * i + 5) % 16),
                _ => (c ^ (b | !d), (7 * i) % 16),
            };
            let sum = a.wrapping_add(f).wrapping_add(MD5_K[i]).wrapping_add(m[g]);
            let rotated = sum.rotate_left(S[i / 16][i % 4]);
            a = d;
            d = c;
            c = b;
            b = b.wrapping_add(rotated);
        }
        a0 = a0.wrapping_add(a);
        b0 = b0.wrapping_add(b);
        c0 = c0.wrapping_add(c);
        d0 = d0.wrapping_add(d);
    }
    let mut out = [0u8; 16];
    out[0..4].copy_from_slice(&a0.to_le_bytes());
    out[4..8].copy_from_slice(&b0.to_le_bytes());
    out[8..12].copy_from_slice(&c0.to_le_bytes());
    out[12..16].copy_from_slice(&d0.to_le_bytes());
    out
}

pub fn sha1(data: &[u8]) -> [u8; 20] {
    let msg = oracle_pad_md(data, 64, false);
    let mut h: [u32; 5] = [0x67452301, 0xEFCDAB89, 0x98BADCFE, 0x10325476, 0xC3D2E1F0];
    for chunk in msg.chunks_exact(64) {
        let mut w = [0u32; 80];
        for i in 0..16 {
            w[i] = u32::from_be_bytes(chunk[i * 4..i * 4 + 4].try_into().unwrap());
        }
        for i in 16..80 {
            w[i] = (w[i - 3] ^ w[i - 8] ^ w[i - 14] ^ w[i - 16]).rotate_left(1);
        }
        let (mut a, mut b, mut c, mut d, mut e) = (h[0], h[1], h[2], h[3], h[4]);
        for i in 0..80 {
            let (f, k) = match i {
                0..=19 => ((b & c) | (!b & d), 0x5A827999u32),
                20..=39 => (b ^ c ^ d, 0x6ED9EBA1),
                40..=59 => ((b & c) | (b & d) | (c & d), 0x8F1BBCDC),
                _ => (b ^ c ^ d, 0xCA62C1D6),
            };
            let temp = a
                .rotate_left(5)
                .wrapping_add(f)
                .wrapping_add(e)
                .wrapping_add(k)
                .wrapping_add(w[i]);
            e = d;
            d = c;
            c = b.rotate_left(30);
            b = a;
            a = temp;
        }
        h[0] = h[0].wrapping_add(a);
        h[1] = h[1].wrapping_add(b);
        h[2] = h[2].wrapping_add(c);
        h[3] = h[3].wrapping_add(d);
        h[4] = h[4].wrapping_add(e);
    }
    let mut out = [0u8; 20];
    for (i, word) in h.iter().enumerate() {
        out[i * 4..i * 4 + 4].copy_from_slice(&word.to_be_bytes());
    }
    out
}

pub fn sha256_with_iv(data: &[u8], iv: &[u32; 8]) -> [u8; 32] {
    let msg = oracle_pad_md(data, 64, false);
    let mut h = *iv;
    for chunk in msg.chunks_exact(64) {
        let mut w = [0u32; 64];
        for i in 0..16 {
            w[i] = u32::from_be_bytes(chunk[i * 4..i * 4 + 4].try_into().unwrap());
        }
        for i in 16..64 {
            let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16]
                .wrapping_add(s0)
                .wrapping_add(w[i - 7])
                .wrapping_add(s1);
        }
        let (mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh) =
            (h[0], h[1], h[2], h[3], h[4], h[5], h[6], h[7]);
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let ch = (e & f) ^ (!e & g);
            let t1 = hh
                .wrapping_add(s1)
                .wrapping_add(ch)
                .wrapping_add(SHA256_K[i])
                .wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (x, y) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *x = x.wrapping_add(y);
        }
    }
    let mut out = [0u8; 32];
    for (i, word) in h.iter().enumerate() {
        out[i * 4..i * 4 + 4].copy_from_slice(&word.to_be_bytes());
    }
    out
}

pub fn sha512_with_iv(data: &[u8], iv: &[u64; 8]) -> [u8; 64] {
    let bit_len = (data.len() as u128) * 8;
    let mut padded = data.to_vec();
    padded.push(0x80);
    while padded.len() % 128 != 112 {
        padded.push(0);
    }
    padded.extend_from_slice(&bit_len.to_be_bytes());
    let mut h = *iv;
    for chunk in padded.chunks_exact(128) {
        let mut w = [0u64; 80];
        for i in 0..16 {
            w[i] = u64::from_be_bytes(chunk[i * 8..i * 8 + 8].try_into().unwrap());
        }
        for i in 16..80 {
            let s0 = w[i - 15].rotate_right(1) ^ w[i - 15].rotate_right(8) ^ (w[i - 15] >> 7);
            let s1 = w[i - 2].rotate_right(19) ^ w[i - 2].rotate_right(61) ^ (w[i - 2] >> 6);
            w[i] = w[i - 16]
                .wrapping_add(s0)
                .wrapping_add(w[i - 7])
                .wrapping_add(s1);
        }
        let (mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh) =
            (h[0], h[1], h[2], h[3], h[4], h[5], h[6], h[7]);
        for i in 0..80 {
            let s1 = e.rotate_right(14) ^ e.rotate_right(18) ^ e.rotate_right(41);
            let ch = (e & f) ^ (!e & g);
            let t1 = hh
                .wrapping_add(s1)
                .wrapping_add(ch)
                .wrapping_add(SHA512_K[i])
                .wrapping_add(w[i]);
            let s0 = a.rotate_right(28) ^ a.rotate_right(34) ^ a.rotate_right(39);
            let maj = (a & b) ^ (a & c) ^ (b & c);
            let t2 = s0.wrapping_add(maj);
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (x, y) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *x = x.wrapping_add(y);
        }
    }
    let mut out = [0u8; 64];
    for (i, word) in h.iter().enumerate() {
        out[i * 8..i * 8 + 8].copy_from_slice(&word.to_be_bytes());
    }
    out
}

pub const SHA256_K: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0xfc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x6ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];
pub const SHA512_K: [u64; 80] = [
    0x428a2f98d728ae22,
    0x7137449123ef65cd,
    0xb5c0fbcfec4d3b2f,
    0xe9b5dba58189dbbc,
    0x3956c25bf348b538,
    0x59f111f1b605d019,
    0x923f82a4af194f9b,
    0xab1c5ed5da6d8118,
    0xd807aa98a3030242,
    0x12835b0145706fbe,
    0x243185be4ee4b28c,
    0x550c7dc3d5ffb4e2,
    0x72be5d74f27b896f,
    0x80deb1fe3b1696b1,
    0x9bdc06a725c71235,
    0xc19bf174cf692694,
    0xe49b69c19ef14ad2,
    0xefbe4786384f25e3,
    0xfc19dc68b8cd5b5,
    0x240ca1cc77ac9c65,
    0x2de92c6f592b0275,
    0x4a7484aa6ea6e483,
    0x5cb0a9dcbd41fbd4,
    0x76f988da831153b5,
    0x983e5152ee66dfab,
    0xa831c66d2db43210,
    0xb00327c898fb213f,
    0xbf597fc7beef0ee4,
    0xc6e00bf33da88fc2,
    0xd5a79147930aa725,
    0x6ca6351e003826f,
    0x142929670a0e6e70,
    0x27b70a8546d22ffc,
    0x2e1b21385c26c926,
    0x4d2c6dfc5ac42aed,
    0x53380d139d95b3df,
    0x650a73548baf63de,
    0x766a0abb3c77b2a8,
    0x81c2c92e47edaee6,
    0x92722c851482353b,
    0xa2bfe8a14cf10364,
    0xa81a664bbc423001,
    0xc24b8b70d0f89791,
    0xc76c51a30654be30,
    0xd192e819d6ef5218,
    0xd69906245565a910,
    0xf40e35855771202a,
    0x106aa07032bbd1b8,
    0x19a4c116b8d2d0c8,
    0x1e376c085141ab53,
    0x2748774cdf8eeb99,
    0x34b0bcb5e19b48a8,
    0x391c0cb3c5c95a63,
    0x4ed8aa4ae3418acb,
    0x5b9cca4f7763e373,
    0x682e6ff3d6b2b8a3,
    0x748f82ee5defb2fc,
    0x78a5636f43172f60,
    0x84c87814a1f0ab72,
    0x8cc702081a6439ec,
    0x90befffa23631e28,
    0xa4506cebde82bde9,
    0xbef9a3f7b2c67915,
    0xc67178f2e372532b,
    0xca273eceea26619c,
    0xd186b8c721c0c207,
    0xeada7dd6cde0eb1e,
    0xf57d4f7fee6ed178,
    0x6f067aa72176fba,
    0xa637dc5a2c898a6,
    0x113f9804bef90dae,
    0x1b710b35131c471b,
    0x28db77f523047d84,
    0x32caab7b40c72493,
    0x3c9ebe0a15c9bebc,
    0x431d67c49c100d4c,
    0x4cc5d4becb3e42b6,
    0x597f299cfc657e2a,
    0x5fcb6fab3ad6faec,
    0x6c44198c4a475817,
];
pub const MD5_K: [u32; 64] = [
    0xd76aa478, 0xe8c7b756, 0x242070db, 0xc1bdceee, 0xf57c0faf, 0x4787c62a, 0xa8304613, 0xfd469501,
    0x698098d8, 0x8b44f7af, 0xffff5bb1, 0x895cd7be, 0x6b901122, 0xfd987193, 0xa679438e, 0x49b40821,
    0xf61e2562, 0xc040b340, 0x265e5a51, 0xe9b6c7aa, 0xd62f105d, 0x2441453, 0xd8a1e681, 0xe7d3fbc8,
    0x21e1cde6, 0xc33707d6, 0xf4d50d87, 0x455a14ed, 0xa9e3e905, 0xfcefa3f8, 0x676f02d9, 0x8d2a4c8a,
    0xfffa3942, 0x8771f681, 0x6d9d6122, 0xfde5380c, 0xa4beea44, 0x4bdecfa9, 0xf6bb4b60, 0xbebfbc70,
    0x289b7ec6, 0xeaa127fa, 0xd4ef3085, 0x4881d05, 0xd9d4d039, 0xe6db99e5, 0x1fa27cf8, 0xc4ac5665,
    0xf4292244, 0x432aff97, 0xab9423a7, 0xfc93a039, 0x655b59c3, 0x8f0ccc92, 0xffeff47d, 0x85845dd1,
    0x6fa87e4f, 0xfe2ce6e0, 0xa3014314, 0x4e0811a1, 0xf7537e82, 0xbd3af235, 0x2ad7d2bb, 0xeb86d391,
];
pub const SHA256_IV: [u32; 8] = [
    0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
];
pub const SHA224_IV: [u32; 8] = [
    0xc1059ed8, 0x367cd507, 0x3070dd17, 0xf70e5939, 0xffc00b31, 0x68581511, 0x64f98fa7, 0xbefa4fa4,
];
pub const SHA512_IV: [u64; 8] = [
    0x6a09e667f3bcc908,
    0xbb67ae8584caa73b,
    0x3c6ef372fe94f82b,
    0xa54ff53a5f1d36f1,
    0x510e527fade682d1,
    0x9b05688c2b3e6c1f,
    0x1f83d9abfb41bd6b,
    0x5be0cd19137e2179,
];
pub const SHA384_IV: [u64; 8] = [
    0xcbbb9d5dc1059ed8,
    0x629a292a367cd507,
    0x9159015a3070dd17,
    0x152fecd8f70e5939,
    0x67332667ffc00b31,
    0x8eb44a8768581511,
    0xdb0c2e0d64f98fa7,
    0x47b5481dbefa4fa4,
];

// ---------------------------------------------------------------------------
// streaming crypto hash
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoStreamOp {
    Init { algo: Vec<u8> },
    Update { slot: u8, data: CompareTerm },
    Final { slot: u8 },
    InitBadAlgo { algo: CompareTerm },
    UpdateBad { data: CompareTerm },
    FinalBad,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoStreamCase {
    pub ops: Vec<CryptoStreamOp>,
}

pub fn encode_crypto_stream_ops(case: &CryptoStreamCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            CryptoStreamOp::Init { algo } => {
                out.push(0);
                out.extend_from_slice(&(algo.len() as u16).to_le_bytes());
                out.extend_from_slice(algo);
            }
            CryptoStreamOp::Update { slot, data } => {
                out.push(1);
                out.push(*slot);
                encode_compare_term(data, &mut out);
            }
            CryptoStreamOp::Final { slot } => {
                out.push(2);
                out.push(*slot);
            }
            CryptoStreamOp::InitBadAlgo { algo } => {
                out.push(3);
                encode_compare_term(algo, &mut out);
            }
            CryptoStreamOp::UpdateBad { data } => {
                out.push(4);
                encode_compare_term(data, &mut out);
            }
            CryptoStreamOp::FinalBad => {
                out.push(5);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_stream_case_support(case: &CryptoStreamCase) -> bool {
    case.ops.len() <= 128
        && case.ops.iter().all(|op| match op {
            CryptoStreamOp::Init { algo } => algo.len() <= 254,
            _ => true,
        })
}

pub fn crypto_stream_case_metrics(
    case: &CryptoStreamCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_stream_case(case: &CryptoStreamCase) -> Vec<CryptoStreamCase> {
    let mut candidates = Vec::new();
    let empty = CryptoStreamCase { ops: Vec::new() };
    if encode_crypto_stream_ops(&empty).len() < encode_crypto_stream_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_stream_case_support, metrics = crypto_stream_case_metrics)]
pub fn crypto_stream_cases() -> impl Gen<Value = CryptoStreamCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=24),
        };
        let mut slots: Vec<Vec<u8>> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(11) {
                0..=1 => {
                    let algo = match g.index(8) {
                        0 => b"md5".to_vec(),
                        1 => b"sha".to_vec(),
                        2 => b"sha224".to_vec(),
                        3 => b"sha256".to_vec(),
                        4 => b"sha384".to_vec(),
                        5 => b"sha512".to_vec(),
                        6 => b"bogus".to_vec(),
                        _ => b"sha999".to_vec(),
                    };
                    let valid = algo != b"bogus" && algo != b"sha999";
                    ops.push(CryptoStreamOp::Init { algo });
                    if valid {
                        slots.push(Vec::new());
                    }
                }
                2..=5 if !slots.is_empty() => {
                    let slot = g.int(0usize..slots.len()) as u8;
                    let data = gen_iolist(g, 0);
                    if let Some(bytes) = flatten_iolist_bytes(&data) {
                        let mut extended = slots[slot as usize].clone();
                        extended.extend_from_slice(&bytes);
                        slots.push(extended);
                    }
                    ops.push(CryptoStreamOp::Update { slot, data });
                }
                6 => {
                    let algo = match g.index(3) {
                        0 => CompareTerm::Int(7),
                        1 => CompareTerm::Binary(b"sha256".to_vec()),
                        _ => CompareTerm::Nil,
                    };
                    ops.push(CryptoStreamOp::InitBadAlgo { algo });
                }
                7 => ops.push(CryptoStreamOp::UpdateBad {
                    data: gen_iolist(g, 0),
                }),
                8 => ops.push(CryptoStreamOp::FinalBad),
                _ if !slots.is_empty() => {
                    let slot = g.int(0usize..slots.len()) as u8;
                    ops.push(CryptoStreamOp::Final { slot });
                }
                _ => {
                    let algo = b"sha256".to_vec();
                    ops.push(CryptoStreamOp::Init { algo });
                    slots.push(Vec::new());
                }
            }
        }
        CryptoStreamCase { ops }
    })
    .with_shrink(shrink_crypto_stream_case)
}

// ---------------------------------------------------------------------------
// crypto mac (HMAC)
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoMacOp {
    pub mac_type: Vec<u8>,
    pub sub_type: Vec<u8>,
    pub key: CompareTerm,
    pub data: CompareTerm,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoMacCase {
    pub ops: Vec<CryptoMacOp>,
}

pub fn encode_crypto_mac_ops(case: &CryptoMacCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        out.extend_from_slice(&(op.mac_type.len() as u16).to_le_bytes());
        out.extend_from_slice(&op.mac_type);
        out.extend_from_slice(&(op.sub_type.len() as u16).to_le_bytes());
        out.extend_from_slice(&op.sub_type);
        encode_compare_term(&op.key, &mut out);
        encode_compare_term(&op.data, &mut out);
    }
    out
}

#[ephyra::generator]
pub fn crypto_mac_case_support(case: &CryptoMacCase) -> bool {
    case.ops.len() <= 64
        && case
            .ops
            .iter()
            .all(|op| op.mac_type.len() <= 254 && op.sub_type.len() <= 254)
}

pub fn crypto_mac_case_metrics(case: &CryptoMacCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_mac_case(case: &CryptoMacCase) -> Vec<CryptoMacCase> {
    let mut candidates = Vec::new();
    let empty = CryptoMacCase { ops: Vec::new() };
    if encode_crypto_mac_ops(&empty).len() < encode_crypto_mac_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_mac_case_support, metrics = crypto_mac_case_metrics)]
pub fn crypto_mac_cases() -> impl Gen<Value = CryptoMacCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        let ops = (0..count)
            .map(|_| {
                let mac_type = match g.index(6) {
                    0..=3 => b"hmac".to_vec(),
                    4 => b"bogus".to_vec(),
                    _ => b"cmac".to_vec(),
                };
                let mut sub_type = match g.index(9) {
                    0 => b"md5".to_vec(),
                    1 => b"sha".to_vec(),
                    2 => b"sha224".to_vec(),
                    3 => b"sha256".to_vec(),
                    4 => b"sha384".to_vec(),
                    5 => b"sha512".to_vec(),
                    6 => b"aes_128".to_vec(),
                    7 => b"bogus".to_vec(),
                    _ => b"sha999".to_vec(),
                };
                let mut key = gen_iolist(g, 0);
                if mac_type == b"cmac" {
                    let (sub, key_len) = match g.index(8) {
                        0 => (b"aes_128_cbc".to_vec(), 16usize),
                        1 => (b"aes_128_ecb".to_vec(), 16),
                        2 => (b"aes_192_cbc".to_vec(), 24),
                        3 => (b"aes_192_ecb".to_vec(), 24),
                        4 => (b"aes_256_cbc".to_vec(), 32),
                        5 => (b"aes_256_ecb".to_vec(), 32),
                        6 => (b"aes_128".to_vec(), 16),
                        _ => (b"bogus".to_vec(), 16),
                    };
                    sub_type = sub;
                    key = match g.index(4) {
                        0 => CompareTerm::Binary(draw_bytes(g, key_len)),
                        1 => {
                            let half = key_len / 2;
                            CompareTerm::List(
                                vec![
                                    CompareTerm::Binary(draw_bytes(g, half)),
                                    CompareTerm::Binary(draw_bytes(g, key_len - half)),
                                ],
                                Box::new(CompareTerm::Nil),
                            )
                        }
                        2 => CompareTerm::Binary(vec![1, 2, 3]), // invalid key size
                        _ => gen_iolist(g, 0),
                    };
                }
                CryptoMacOp {
                    mac_type,
                    sub_type,
                    key,
                    data: gen_iolist(g, 0),
                }
            })
            .collect();
        CryptoMacCase { ops }
    })
    .with_shrink(shrink_crypto_mac_case)
}

// ---------------------------------------------------------------------------
// crypto one-time cipher
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoOneTimeOp {
    pub cipher: Vec<u8>,
    pub has_iv: bool,
    pub key: CompareTerm,
    pub iv: CompareTerm,
    pub data: CompareTerm,
    pub options: CompareTerm,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoOneTimeCase {
    pub ops: Vec<CryptoOneTimeOp>,
}

pub fn encode_crypto_one_time_ops(case: &CryptoOneTimeCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        out.extend_from_slice(&(op.cipher.len() as u16).to_le_bytes());
        out.extend_from_slice(&op.cipher);
        out.push(u8::from(op.has_iv));
        encode_compare_term(&op.key, &mut out);
        encode_compare_term(&op.iv, &mut out);
        encode_compare_term(&op.data, &mut out);
        encode_compare_term(&op.options, &mut out);
    }
    out
}

#[ephyra::generator]
pub fn crypto_one_time_case_support(case: &CryptoOneTimeCase) -> bool {
    case.ops.len() <= 64 && case.ops.iter().all(|op| op.cipher.len() <= 254)
}

pub fn crypto_one_time_case_metrics(
    case: &CryptoOneTimeCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_one_time_case(case: &CryptoOneTimeCase) -> Vec<CryptoOneTimeCase> {
    let mut candidates = Vec::new();
    let empty = CryptoOneTimeCase { ops: Vec::new() };
    if encode_crypto_one_time_ops(&empty).len() < encode_crypto_one_time_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_one_time_case_support, metrics = crypto_one_time_case_metrics)]
pub fn crypto_one_time_cases() -> impl Gen<Value = CryptoOneTimeCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        let prop = |k: &[u8], v: &[u8]| {
            CompareTerm::Tuple(vec![
                CompareTerm::Atom(k.to_vec()),
                CompareTerm::Atom(v.to_vec()),
            ])
        };
        let ops = (0..count)
            .map(|_| {
                let (cipher, key_bytes, mode): (Vec<u8>, usize, u8) = match g.index(14) {
                    0 => (b"aes_128_ecb".to_vec(), 16, 0),
                    1 => (b"aes_192_ecb".to_vec(), 24, 0),
                    2 => (b"aes_256_ecb".to_vec(), 32, 0),
                    3 => (b"aes_128_cbc".to_vec(), 16, 1),
                    4 => (b"aes_192_cbc".to_vec(), 24, 1),
                    5 => (b"aes_256_cbc".to_vec(), 32, 1),
                    6 => (b"aes_128_cfb128".to_vec(), 16, 2),
                    7 => (b"aes_192_cfb128".to_vec(), 24, 2),
                    8 => (b"aes_256_cfb128".to_vec(), 32, 2),
                    9 => (b"aes_128_ctr".to_vec(), 16, 3),
                    10 => (b"aes_192_ctr".to_vec(), 24, 3),
                    11 => (b"aes_256_ctr".to_vec(), 32, 3),
                    12 => (b"bogus".to_vec(), 16, 0),
                    _ => (b"aes_128_gcm".to_vec(), 16, 0),
                };
                let key = match g.index(5) {
                    0 => CompareTerm::Binary(draw_bytes(g, key_bytes)),
                    1 => CompareTerm::Binary({
                        let len = g.int(0usize..=32);
                        draw_bytes(g, len)
                    }),
                    _ => gen_iolist(g, 0),
                };
                let has_iv = if g.bool_with(0.15) {
                    mode == 0 // deliberately mismatched has_iv
                } else {
                    mode != 0
                };
                let iv = match g.index(5) {
                    0 if has_iv => CompareTerm::Binary(draw_bytes(g, 16)),
                    1 if has_iv => CompareTerm::Binary({
                        let len = g.int(0usize..=20);
                        draw_bytes(g, len)
                    }),
                    _ => CompareTerm::Binary(Vec::new()),
                };
                let enc_atom: &[u8] = if g.bool_with(0.6) { b"true" } else { b"false" };
                let options = match g.index(10) {
                    0 => CompareTerm::Atom(enc_atom.to_vec()),
                    1..=3 => CompareTerm::List(
                        vec![prop(b"encrypt", enc_atom)],
                        Box::new(CompareTerm::Nil),
                    ),
                    4 => CompareTerm::List(
                        vec![prop(b"encrypt", enc_atom), prop(b"padding", b"none")],
                        Box::new(CompareTerm::Nil),
                    ),
                    5..=6 => CompareTerm::List(
                        vec![
                            prop(b"encrypt", enc_atom),
                            prop(b"padding", b"pkcs_padding"),
                        ],
                        Box::new(CompareTerm::Nil),
                    ),
                    7 => CompareTerm::List(
                        vec![prop(b"encrypt", enc_atom), prop(b"padding", b"bogus")],
                        Box::new(CompareTerm::Nil),
                    ),
                    8 => CompareTerm::List(
                        vec![prop(b"padding", b"none")],
                        Box::new(CompareTerm::Nil),
                    ),
                    _ => CompareTerm::Int(1),
                };
                CryptoOneTimeOp {
                    cipher,
                    has_iv,
                    key,
                    iv,
                    data: gen_iolist(g, 0),
                    options,
                }
            })
            .collect();
        CryptoOneTimeCase { ops }
    })
    .with_shrink(shrink_crypto_one_time_case)
}

// ---------------------------------------------------------------------------
// crypto AEAD (AES-GCM)
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AeadMode {
    EncryptDefaultTag,
    EncryptTagLength(u32),
    Decrypt { tag: CompareTerm },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoAeadOp {
    pub cipher: Vec<u8>,
    pub key: CompareTerm,
    pub iv: CompareTerm,
    pub intext: CompareTerm,
    pub aad: CompareTerm,
    pub mode: AeadMode,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoAeadCase {
    pub ops: Vec<CryptoAeadOp>,
}

pub fn encode_crypto_aead_ops(case: &CryptoAeadCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        out.extend_from_slice(&(op.cipher.len() as u16).to_le_bytes());
        out.extend_from_slice(&op.cipher);
        encode_compare_term(&op.key, &mut out);
        encode_compare_term(&op.iv, &mut out);
        encode_compare_term(&op.intext, &mut out);
        encode_compare_term(&op.aad, &mut out);
        match &op.mode {
            AeadMode::EncryptDefaultTag => out.push(0),
            AeadMode::EncryptTagLength(tag_len) => {
                out.push(1);
                out.extend_from_slice(&tag_len.to_le_bytes());
            }
            AeadMode::Decrypt { tag } => {
                out.push(2);
                encode_compare_term(tag, &mut out);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_aead_case_support(case: &CryptoAeadCase) -> bool {
    case.ops.len() <= 64 && case.ops.iter().all(|op| op.cipher.len() <= 254)
}

pub fn crypto_aead_case_metrics(case: &CryptoAeadCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_aead_case(case: &CryptoAeadCase) -> Vec<CryptoAeadCase> {
    let mut candidates = Vec::new();
    let empty = CryptoAeadCase { ops: Vec::new() };
    if encode_crypto_aead_ops(&empty).len() < encode_crypto_aead_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_aead_case_support, metrics = crypto_aead_case_metrics)]
pub fn crypto_aead_cases() -> impl Gen<Value = CryptoAeadCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        let ops = (0..count)
            .map(|_| {
                let (cipher, key_bytes): (Vec<u8>, usize) = match g.index(9) {
                    0 => (b"aes_128_gcm".to_vec(), 16),
                    1 => (b"aes_192_gcm".to_vec(), 24),
                    2 => (b"aes_256_gcm".to_vec(), 32),
                    3 => (b"aes_128_gcm".to_vec(), 16),
                    4 => (b"aes_128_ccm".to_vec(), 16),
                    5 => (b"aes_256_ccm".to_vec(), 32),
                    6 => (b"chacha20_poly1305".to_vec(), 32),
                    7 => (b"bogus".to_vec(), 16),
                    _ => (b"aes_128_gcm".to_vec(), 16),
                };
                let key = match g.index(5) {
                    0 => CompareTerm::Binary(draw_bytes(g, key_bytes)),
                    1 => {
                        let len = g.int(0usize..=32);
                        CompareTerm::Binary(draw_bytes(g, len))
                    }
                    _ => gen_iolist(g, 0),
                };
                let iv = match g.index(5) {
                    0 => CompareTerm::Binary(draw_bytes(g, 12)),
                    1 => {
                        let len = *g.pick(&[0usize, 8, 16, 20]);
                        CompareTerm::Binary(draw_bytes(g, len))
                    }
                    _ => gen_iolist(g, 0),
                };
                let mode = match g.index(6) {
                    0..=2 => AeadMode::EncryptDefaultTag,
                    3..=4 => AeadMode::EncryptTagLength(*g.pick(&[4u32, 8, 12, 16, 0, 3, 20])),
                    _ => AeadMode::Decrypt {
                        tag: CompareTerm::Binary(draw_bytes(g, 16)),
                    },
                };
                CryptoAeadOp {
                    cipher,
                    key,
                    iv,
                    intext: gen_iolist(g, 0),
                    aad: gen_iolist(g, 0),
                    mode,
                }
            })
            .collect();
        CryptoAeadCase { ops }
    })
    .with_shrink(shrink_crypto_aead_case)
}

// ---------------------------------------------------------------------------
// AES oracle (S-box derived by GF(2^8) inversion)
// ---------------------------------------------------------------------------

pub fn gf_mul(mut a: u8, mut b: u8) -> u8 {
    let mut result = 0u8;
    while b != 0 {
        if b & 1 != 0 {
            result ^= a;
        }
        let hi = a & 0x80;
        a <<= 1;
        if hi != 0 {
            a ^= 0x1b;
        }
        b >>= 1;
    }
    result
}

pub fn gf_pow(a: u8, mut e: u16) -> u8 {
    let mut result = 1u8;
    let mut base = a;
    while e != 0 {
        if e & 1 != 0 {
            result = gf_mul(result, base);
        }
        base = gf_mul(base, base);
        e >>= 1;
    }
    result
}

pub fn sbox_tables() -> ([u8; 256], [u8; 256]) {
    use std::sync::OnceLock;
    static TABLES: OnceLock<([u8; 256], [u8; 256])> = OnceLock::new();
    *TABLES.get_or_init(|| {
        let mut sbox = [0u8; 256];
        let mut inv_sbox = [0u8; 256];
        for i in 0..256 {
            let inv = if i == 0 { 0 } else { gf_pow(i as u8, 254) };
            let s = inv
                ^ inv.rotate_left(1)
                ^ inv.rotate_left(2)
                ^ inv.rotate_left(3)
                ^ inv.rotate_left(4)
                ^ 0x63;
            sbox[i] = s;
            inv_sbox[s as usize] = i as u8;
        }
        (sbox, inv_sbox)
    })
}

pub fn key_expansion(key: &[u8]) -> Vec<[u8; 4]> {
    let (sbox, _) = sbox_tables();
    let nk = key.len() / 4;
    let nr = nk + 6;
    let mut w: Vec<[u8; 4]> = Vec::with_capacity(4 * (nr + 1));
    for i in 0..nk {
        w.push(key[i * 4..i * 4 + 4].try_into().unwrap());
    }
    let mut rcon = 1u8;
    for i in nk..4 * (nr + 1) {
        let mut temp = w[i - 1];
        if i % nk == 0 {
            temp = [
                sbox[temp[1] as usize] ^ rcon,
                sbox[temp[2] as usize],
                sbox[temp[3] as usize],
                sbox[temp[0] as usize],
            ];
            rcon = gf_mul(rcon, 2);
        } else if nk > 6 && i % nk == 4 {
            temp = [
                sbox[temp[0] as usize],
                sbox[temp[1] as usize],
                sbox[temp[2] as usize],
                sbox[temp[3] as usize],
            ];
        }
        let prev = w[i - nk];
        w.push([
            prev[0] ^ temp[0],
            prev[1] ^ temp[1],
            prev[2] ^ temp[2],
            prev[3] ^ temp[3],
        ]);
    }
    w
}

pub fn add_round_key(state: &mut [u8; 16], words: &[[u8; 4]], round: usize) {
    for col in 0..4 {
        for row in 0..4 {
            state[col * 4 + row] ^= words[round * 4 + col][row];
        }
    }
}

pub fn shift_rows(state: &mut [u8; 16], inverse: bool) {
    let old = *state;
    for row in 0..4 {
        for col in 0..4 {
            let src_col = if inverse {
                (col + 4 - row) % 4
            } else {
                (col + row) % 4
            };
            state[col * 4 + row] = old[src_col * 4 + row];
        }
    }
}

pub fn mix_columns(state: &mut [u8; 16], inverse: bool) {
    for col in 0..4 {
        let a = &state[col * 4..col * 4 + 4];
        let (a0, a1, a2, a3) = (a[0], a[1], a[2], a[3]);
        let out = if inverse {
            [
                gf_mul(a0, 14) ^ gf_mul(a1, 11) ^ gf_mul(a2, 13) ^ gf_mul(a3, 9),
                gf_mul(a0, 9) ^ gf_mul(a1, 14) ^ gf_mul(a2, 11) ^ gf_mul(a3, 13),
                gf_mul(a0, 13) ^ gf_mul(a1, 9) ^ gf_mul(a2, 14) ^ gf_mul(a3, 11),
                gf_mul(a0, 11) ^ gf_mul(a1, 13) ^ gf_mul(a2, 9) ^ gf_mul(a3, 14),
            ]
        } else {
            [
                gf_mul(a0, 2) ^ gf_mul(a1, 3) ^ a2 ^ a3,
                a0 ^ gf_mul(a1, 2) ^ gf_mul(a2, 3) ^ a3,
                a0 ^ a1 ^ gf_mul(a2, 2) ^ gf_mul(a3, 3),
                gf_mul(a0, 3) ^ a1 ^ a2 ^ gf_mul(a3, 2),
            ]
        };
        state[col * 4..col * 4 + 4].copy_from_slice(&out);
    }
}

pub fn aes_encrypt_block(key: &[u8], block: &[u8; 16]) -> [u8; 16] {
    let (sbox, _) = sbox_tables();
    let words = key_expansion(key);
    let nr = words.len() / 4 - 1;
    let mut state = *block;
    add_round_key(&mut state, &words, 0);
    for round in 1..nr {
        for b in state.iter_mut() {
            *b = sbox[*b as usize];
        }
        shift_rows(&mut state, false);
        mix_columns(&mut state, false);
        add_round_key(&mut state, &words, round);
    }
    for b in state.iter_mut() {
        *b = sbox[*b as usize];
    }
    shift_rows(&mut state, false);
    add_round_key(&mut state, &words, nr);
    state
}

pub fn aes_decrypt_block(key: &[u8], block: &[u8; 16]) -> [u8; 16] {
    let (_, inv_sbox) = sbox_tables();
    let words = key_expansion(key);
    let nr = words.len() / 4 - 1;
    let mut state = *block;
    add_round_key(&mut state, &words, nr);
    for round in (1..nr).rev() {
        shift_rows(&mut state, true);
        for b in state.iter_mut() {
            *b = inv_sbox[*b as usize];
        }
        add_round_key(&mut state, &words, round);
        mix_columns(&mut state, true);
    }
    shift_rows(&mut state, true);
    for b in state.iter_mut() {
        *b = inv_sbox[*b as usize];
    }
    add_round_key(&mut state, &words, 0);
    state
}

// Pure-Rust RIPEMD-160 (ISO/IEC 10118-3) for PBKDF2-HMAC-RIPEMD160 verification.
pub fn ripemd160(data: &[u8]) -> [u8; 20] {
    #[inline]
    fn f(j: usize, x: u32, y: u32, z: u32) -> u32 {
        match j {
            0..=15 => x ^ y ^ z,
            16..=31 => (x & y) | (!x & z),
            32..=47 => (x | !y) ^ z,
            48..=63 => (x & z) | (y & !z),
            _ => x ^ (y | !z),
        }
    }
    const KL: [u32; 5] = [0x0000_0000, 0x5A82_7999, 0x6ED9_EBA1, 0x8F1B_BCDC, 0xA953_FD4E];
    const KR: [u32; 5] = [0x50A2_8BE6, 0x5C4D_D124, 0x6D70_3EF3, 0x7A6D_76E9, 0x0000_0000];
    const RL: [usize; 80] = [
        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15,
        7, 4, 13, 1, 10, 6, 15, 3, 12, 0, 9, 5, 2, 14, 11, 8,
        3, 10, 14, 4, 9, 15, 8, 1, 2, 7, 0, 6, 13, 11, 5, 12,
        1, 9, 11, 10, 0, 8, 12, 4, 13, 3, 7, 15, 14, 5, 6, 2,
        4, 0, 5, 9, 7, 12, 2, 10, 14, 1, 3, 8, 11, 6, 15, 13,
    ];
    const RR: [usize; 80] = [
        5, 14, 7, 0, 9, 2, 11, 4, 13, 6, 15, 8, 1, 10, 3, 12,
        6, 11, 3, 7, 0, 13, 5, 10, 14, 15, 8, 12, 4, 9, 1, 2,
        15, 5, 1, 3, 7, 14, 6, 9, 11, 8, 12, 2, 10, 0, 4, 13,
        8, 6, 4, 1, 3, 11, 15, 0, 5, 12, 2, 13, 9, 7, 10, 14,
        12, 15, 10, 4, 1, 5, 8, 7, 6, 2, 13, 14, 0, 3, 9, 11,
    ];
    const SL: [u32; 80] = [
        11, 14, 15, 12, 5, 8, 7, 9, 11, 13, 14, 15, 6, 7, 9, 8,
        7, 6, 8, 13, 11, 9, 7, 15, 7, 12, 15, 9, 11, 7, 13, 12,
        11, 13, 6, 7, 14, 9, 13, 15, 14, 8, 13, 6, 5, 12, 7, 5,
        11, 12, 14, 15, 14, 15, 9, 8, 9, 14, 5, 6, 8, 6, 5, 12,
        9, 15, 5, 11, 6, 8, 13, 12, 5, 12, 13, 14, 11, 8, 5, 6,
    ];
    const SR: [u32; 80] = [
        8, 9, 9, 11, 13, 15, 15, 5, 7, 7, 8, 11, 14, 14, 12, 6,
        9, 13, 15, 7, 12, 8, 9, 11, 7, 7, 12, 7, 6, 15, 13, 11,
        9, 7, 15, 11, 8, 6, 6, 14, 12, 13, 5, 14, 13, 13, 7, 5,
        15, 5, 8, 11, 14, 14, 6, 14, 6, 9, 12, 9, 12, 5, 15, 8,
        8, 5, 12, 9, 12, 5, 14, 6, 8, 13, 6, 5, 15, 13, 11, 11,
    ];
    let mut msg = data.to_vec();
    let bit_len = (data.len() as u64).wrapping_mul(8);
    msg.push(0x80);
    while msg.len() % 64 != 56 {
        msg.push(0);
    }
    msg.extend_from_slice(&bit_len.to_le_bytes());

    let mut h = [0x6745_2301u32, 0xEFCD_AB89, 0x98BA_DCFE, 0x1032_5476, 0xC3D2_E1F0];
    for chunk in msg.chunks_exact(64) {
        let mut x = [0u32; 16];
        for i in 0..16 {
            x[i] = u32::from_le_bytes(chunk[i * 4..i * 4 + 4].try_into().unwrap());
        }
        let (mut al, mut bl, mut cl, mut dl, mut el) = (h[0], h[1], h[2], h[3], h[4]);
        let (mut ar, mut br, mut cr, mut dr, mut er) = (h[0], h[1], h[2], h[3], h[4]);
        for j in 0..80 {
            let round = j / 16;
            let tl = al
                .wrapping_add(f(j, bl, cl, dl))
                .wrapping_add(x[RL[j]])
                .wrapping_add(KL[round])
                .rotate_left(SL[j])
                .wrapping_add(el);
            al = el;
            el = dl;
            dl = cl.rotate_left(10);
            cl = bl;
            bl = tl;

            let tr = ar
                .wrapping_add(f(79 - j, br, cr, dr))
                .wrapping_add(x[RR[j]])
                .wrapping_add(KR[round])
                .rotate_left(SR[j])
                .wrapping_add(er);
            ar = er;
            er = dr;
            dr = cr.rotate_left(10);
            cr = br;
            br = tr;
        }
        let t = h[1].wrapping_add(cl).wrapping_add(dr);
        h[1] = h[2].wrapping_add(dl).wrapping_add(er);
        h[2] = h[3].wrapping_add(el).wrapping_add(ar);
        h[3] = h[4].wrapping_add(al).wrapping_add(br);
        h[4] = h[0].wrapping_add(bl).wrapping_add(cr);
        h[0] = t;
    }
    let mut out = [0u8; 20];
    for (i, w) in h.iter().enumerate() {
        out[i * 4..i * 4 + 4].copy_from_slice(&w.to_le_bytes());
    }
    out
}

// RFC 4493 AES-CMAC oracle shared by crypto_mac and crypto_mac_stream.
pub fn oracle_cmac(key: &[u8], data: &[u8]) -> Vec<u8> {
    fn dbl(block: [u8; 16]) -> [u8; 16] {
        let mut out = [0u8; 16];
        let mut carry = 0u8;
        for i in (0..16).rev() {
            let new_carry = block[i] >> 7;
            out[i] = (block[i] << 1) | carry;
            carry = new_carry;
        }
        if block[0] & 0x80 != 0 {
            out[15] ^= 0x87;
        }
        out
    }
    let l = aes_encrypt_block(key, &[0u8; 16]);
    let k1 = dbl(l);
    let k2 = dbl(k1);
    let mut x = [0u8; 16];
    let mut chunks: Vec<&[u8]> = data.chunks(16).collect();
    if data.is_empty() {
        chunks.push(&[]);
    }
    let last_index = chunks.len() - 1;
    for (i, chunk) in chunks.iter().enumerate() {
        let mut block = [0u8; 16];
        if i == last_index {
            if chunk.len() == 16 {
                for j in 0..16 {
                    block[j] = chunk[j] ^ k1[j];
                }
            } else {
                block[..chunk.len()].copy_from_slice(chunk);
                block[chunk.len()] = 0x80;
                for j in 0..16 {
                    block[j] ^= k2[j];
                }
            }
        } else {
            block[..chunk.len()].copy_from_slice(chunk);
        }
        for j in 0..16 {
            x[j] ^= block[j];
        }
        x = aes_encrypt_block(key, &x);
    }
    x.to_vec()
}

// HMAC construction over the hash oracle above, shared by the mac and pbkdf2 suites.
pub fn oracle_hash(algo: &[u8], data: &[u8]) -> Option<(Vec<u8>, usize)> {
    // (digest, block size)
    match algo {
        b"md5" => Some((md5(data).to_vec(), 64)),
        b"sha" => Some((sha1(data).to_vec(), 64)),
        b"sha224" => Some((sha256_with_iv(data, &SHA224_IV)[..28].to_vec(), 64)),
        b"sha256" => Some((sha256_with_iv(data, &SHA256_IV).to_vec(), 64)),
        b"sha384" => Some((sha512_with_iv(data, &SHA384_IV)[..48].to_vec(), 128)),
        b"sha512" => Some((sha512_with_iv(data, &SHA512_IV).to_vec(), 128)),
        b"ripemd160" => Some((ripemd160(data).to_vec(), 64)),
        _ => None,
    }
}

pub fn oracle_hmac(algo: &[u8], key: &[u8], data: &[u8]) -> Option<Vec<u8>> {
    let (_, block_size) = oracle_hash(algo, b"")?;
    let mut key_block = vec![0u8; block_size];
    if key.len() > block_size {
        let hashed = oracle_hash(algo, key)?.0;
        key_block[..hashed.len()].copy_from_slice(&hashed);
    } else {
        key_block[..key.len()].copy_from_slice(key);
    }
    let ipad: Vec<u8> = key_block.iter().map(|b| b ^ 0x36).collect();
    let opad: Vec<u8> = key_block.iter().map(|b| b ^ 0x5c).collect();
    let mut inner: Vec<u8> = ipad;
    inner.extend_from_slice(data);
    let inner_digest = oracle_hash(algo, &inner)?.0;
    let mut outer = opad;
    outer.extend_from_slice(&inner_digest);
    oracle_hash(algo, &outer).map(|(digest, _)| digest)
}

// ---------------------------------------------------------------------------
// crypto pbkdf2
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoPbkdf2Op {
    pub digest: Vec<u8>,
    pub bad_digest: Option<CompareTerm>,
    pub password: CompareTerm,
    pub salt: CompareTerm,
    pub iterations: CompareTerm,
    pub key_len: CompareTerm,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoPbkdf2Case {
    pub ops: Vec<CryptoPbkdf2Op>,
}

pub fn encode_crypto_pbkdf2_ops(case: &CryptoPbkdf2Case) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        if let Some(term) = &op.bad_digest {
            out.push(1);
            encode_compare_term(term, &mut out);
        } else {
            out.push(0);
            out.extend_from_slice(&(op.digest.len() as u16).to_le_bytes());
            out.extend_from_slice(&op.digest);
        }
        encode_compare_term(&op.password, &mut out);
        encode_compare_term(&op.salt, &mut out);
        encode_compare_term(&op.iterations, &mut out);
        encode_compare_term(&op.key_len, &mut out);
    }
    out
}

#[ephyra::generator]
pub fn crypto_pbkdf2_case_support(case: &CryptoPbkdf2Case) -> bool {
    case.ops.len() <= 64
        && case
            .ops
            .iter()
            .all(|op| op.bad_digest.is_some() || op.digest.len() <= 254)
}

pub fn crypto_pbkdf2_case_metrics(
    case: &CryptoPbkdf2Case,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_pbkdf2_case(case: &CryptoPbkdf2Case) -> Vec<CryptoPbkdf2Case> {
    let mut candidates = Vec::new();
    let empty = CryptoPbkdf2Case { ops: Vec::new() };
    if encode_crypto_pbkdf2_ops(&empty).len() < encode_crypto_pbkdf2_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_pbkdf2_case_support, metrics = crypto_pbkdf2_case_metrics)]
pub fn crypto_pbkdf2_cases() -> impl Gen<Value = CryptoPbkdf2Case> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        let ops = (0..count)
            .map(|_| {
                let (digest, bad_digest) = match g.index(10) {
                    0 => (b"sha".to_vec(), None),
                    1 => (b"sha224".to_vec(), None),
                    2 => (b"sha256".to_vec(), None),
                    3 => (b"sha384".to_vec(), None),
                    4 => (b"sha512".to_vec(), None),
                    5 => (b"md5".to_vec(), None),
                    6 => (b"ripemd160".to_vec(), None),
                    7 => (b"bogus".to_vec(), None),
                    8 => {
                        let bad = match g.index(3) {
                            0 => CompareTerm::Int(9),
                            1 => CompareTerm::Binary(b"sha256".to_vec()),
                            _ => CompareTerm::Nil,
                        };
                        (Vec::new(), Some(bad))
                    }
                    _ => (b"sha999".to_vec(), None),
                };
                let iterations = match g.index(6) {
                    0 => CompareTerm::Int(*g.pick(&[1i64, 2, 3, 100])),
                    1 => CompareTerm::Int(g.int(1i64..=50)),
                    2 => CompareTerm::Int(0),
                    3 => CompareTerm::Int(-1),
                    4 => CompareTerm::Int(1i64 << 40),
                    _ => match gen_compare_leaf(g) {
                        CompareTerm::Int(v) if v > 100_000 => CompareTerm::Int(2),
                        other => other,
                    },
                };
                let key_len = match g.index(6) {
                    0 => CompareTerm::Int(*g.pick(&[16i64, 20, 32, 64])),
                    1 => CompareTerm::Int(g.int(1i64..=64)),
                    2 => CompareTerm::Int(0),
                    3 => CompareTerm::Int(-5),
                    4 => CompareTerm::Int(i64::MAX),
                    _ => match gen_compare_leaf(g) {
                        CompareTerm::Int(v) if v > 4096 => CompareTerm::Int(20),
                        other => other,
                    },
                };
                CryptoPbkdf2Op {
                    digest,
                    bad_digest,
                    password: gen_iolist(g, 0),
                    salt: gen_iolist(g, 0),
                    iterations,
                    key_len,
                }
            })
            .collect();
        CryptoPbkdf2Case { ops }
    })
    .with_shrink(shrink_crypto_pbkdf2_case)
}

// ---------------------------------------------------------------------------
// streaming crypto mac
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoMacStreamOp {
    Init {
        mac_type: Vec<u8>,
        sub_type: Vec<u8>,
        key: CompareTerm,
    },
    Update {
        slot: u8,
        data: CompareTerm,
    },
    Final {
        slot: u8,
    },
    FinalN {
        slot: u8,
        len: CompareTerm,
    },
    UpdateBad {
        data: CompareTerm,
    },
    FinalBad,
    FinalNBad {
        len: CompareTerm,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoMacStreamCase {
    pub ops: Vec<CryptoMacStreamOp>,
}

pub fn encode_crypto_mac_stream_ops(case: &CryptoMacStreamCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            CryptoMacStreamOp::Init {
                mac_type,
                sub_type,
                key,
            } => {
                out.push(0);
                out.extend_from_slice(&(mac_type.len() as u16).to_le_bytes());
                out.extend_from_slice(mac_type);
                out.extend_from_slice(&(sub_type.len() as u16).to_le_bytes());
                out.extend_from_slice(sub_type);
                encode_compare_term(key, &mut out);
            }
            CryptoMacStreamOp::Update { slot, data } => {
                out.push(1);
                out.push(*slot);
                encode_compare_term(data, &mut out);
            }
            CryptoMacStreamOp::Final { slot } => {
                out.push(2);
                out.push(*slot);
            }
            CryptoMacStreamOp::FinalN { slot, len } => {
                out.push(3);
                out.push(*slot);
                encode_compare_term(len, &mut out);
            }
            CryptoMacStreamOp::UpdateBad { data } => {
                out.push(4);
                encode_compare_term(data, &mut out);
            }
            CryptoMacStreamOp::FinalBad => {
                out.push(5);
            }
            CryptoMacStreamOp::FinalNBad { len } => {
                out.push(6);
                encode_compare_term(len, &mut out);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_mac_stream_case_support(case: &CryptoMacStreamCase) -> bool {
    case.ops.len() <= 128
        && case.ops.iter().all(|op| match op {
            CryptoMacStreamOp::Init {
                mac_type, sub_type, ..
            } => mac_type.len() <= 254 && sub_type.len() <= 254,
            _ => true,
        })
}

pub fn crypto_mac_stream_case_metrics(
    case: &CryptoMacStreamCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_mac_stream_case(case: &CryptoMacStreamCase) -> Vec<CryptoMacStreamCase> {
    let mut candidates = Vec::new();
    let empty = CryptoMacStreamCase { ops: Vec::new() };
    if encode_crypto_mac_stream_ops(&empty).len() < encode_crypto_mac_stream_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_mac_stream_case_support, metrics = crypto_mac_stream_case_metrics)]
pub fn crypto_mac_stream_cases() -> impl Gen<Value = CryptoMacStreamCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=24),
        };
        // Slot simulation: (finalized?) per slot; init appends on the
        // generator's validity model (known mac/sub types), final/finalN
        // consume the slot.
        let mut finalized: Vec<bool> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(11) {
                0..=1 => {
                    let mac_type = match g.index(5) {
                        0..=2 => b"hmac".to_vec(),
                        3 => b"cmac".to_vec(),
                        _ => b"bogus".to_vec(),
                    };
                    let (sub_type, key) = if mac_type == b"cmac" {
                        let (sub, key_len) = match g.index(7) {
                            0 => (b"aes_128_cbc".to_vec(), 16usize),
                            1 => (b"aes_128_ecb".to_vec(), 16),
                            2 => (b"aes_192_cbc".to_vec(), 24),
                            3 => (b"aes_192_ecb".to_vec(), 24),
                            4 => (b"aes_256_cbc".to_vec(), 32),
                            5 => (b"aes_256_ecb".to_vec(), 32),
                            _ => (b"bogus".to_vec(), 16),
                        };
                        let key = match g.index(4) {
                            0 => CompareTerm::Binary(draw_bytes(g, key_len)),
                            1 => {
                                let len = g.int(0usize..=32);
                                CompareTerm::Binary(draw_bytes(g, len))
                            }
                            _ => gen_iolist(g, 0),
                        };
                        (sub, key)
                    } else {
                        let sub = match g.index(8) {
                            0 => b"md5".to_vec(),
                            1 => b"sha".to_vec(),
                            2 => b"sha224".to_vec(),
                            3 => b"sha256".to_vec(),
                            4 => b"sha384".to_vec(),
                            5 => b"sha512".to_vec(),
                            6 => b"bogus".to_vec(),
                            _ => b"sha999".to_vec(),
                        };
                        (sub, gen_iolist(g, 0))
                    };
                    let key_len_ok = flatten_iolist_bytes(&key).is_some();
                    let valid = match (mac_type.as_slice(), sub_type.as_slice()) {
                        (
                            b"hmac",
                            b"md5" | b"sha" | b"sha224" | b"sha256" | b"sha384" | b"sha512",
                        ) => key_len_ok,
                        (b"cmac", b"aes_128_cbc" | b"aes_128_ecb") => {
                            flatten_iolist_bytes(&key).is_some_and(|b| b.len() == 16)
                        }
                        (b"cmac", b"aes_192_cbc" | b"aes_192_ecb") => {
                            flatten_iolist_bytes(&key).is_some_and(|b| b.len() == 24)
                        }
                        (b"cmac", b"aes_256_cbc" | b"aes_256_ecb") => {
                            flatten_iolist_bytes(&key).is_some_and(|b| b.len() == 32)
                        }
                        _ => false,
                    };
                    ops.push(CryptoMacStreamOp::Init {
                        mac_type,
                        sub_type,
                        key,
                    });
                    if valid {
                        finalized.push(false);
                    }
                }
                2..=4 if !finalized.is_empty() => {
                    let slot = g.int(0usize..finalized.len()) as u8;
                    ops.push(CryptoMacStreamOp::Update {
                        slot,
                        data: gen_iolist(g, 0),
                    });
                }
                5..=6 if !finalized.is_empty() => {
                    let slot = g.int(0usize..finalized.len()) as u8;
                    finalized[slot as usize] = true;
                    ops.push(CryptoMacStreamOp::Final { slot });
                }
                7 if !finalized.is_empty() => {
                    let slot = g.int(0usize..finalized.len()) as u8;
                    finalized[slot as usize] = true;
                    let len = match g.index(5) {
                        0 => CompareTerm::Int(*g.pick(&[1i64, 4, 8, 16, 32])),
                        1 => CompareTerm::Int(0),
                        2 => CompareTerm::Int(-1),
                        3 => CompareTerm::Int(1i64 << 40),
                        _ => gen_compare_leaf(g),
                    };
                    ops.push(CryptoMacStreamOp::FinalN { slot, len });
                }
                8 => ops.push(CryptoMacStreamOp::UpdateBad {
                    data: gen_iolist(g, 0),
                }),
                9 => ops.push(CryptoMacStreamOp::FinalBad),
                10 => ops.push(CryptoMacStreamOp::FinalNBad {
                    len: CompareTerm::Int(8),
                }),
                _ => {
                    finalized.push(false);
                    ops.push(CryptoMacStreamOp::Init {
                        mac_type: b"hmac".to_vec(),
                        sub_type: b"sha256".to_vec(),
                        key: CompareTerm::Binary(vec![1, 2, 3]),
                    })
                }
            }
        }
        CryptoMacStreamCase { ops }
    })
    .with_shrink(shrink_crypto_mac_stream_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoCipherStreamOp {
    Init {
        cipher: Vec<u8>,
        key: CompareTerm,
        iv: CompareTerm,
        options: CompareTerm,
    },
    Update {
        slot: u8,
        data: CompareTerm,
    },
    Final {
        slot: u8,
    },
    UpdateBad {
        data: CompareTerm,
    },
    FinalBad,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoCipherStreamCase {
    pub ops: Vec<CryptoCipherStreamOp>,
}

/// Validates streaming cipher init parameters matching `otp_crypto.c`.
/// Returns `Ok((key_len, is_cbc, is_ecb))` when init succeeds and allocates a slot.
fn cipher_stream_init_is_valid(
    cipher: &[u8],
    key: &CompareTerm,
    iv: &CompareTerm,
    options: &CompareTerm,
) -> bool {
    let (expected_key_len, is_cbc, is_ecb) = match cipher {
        b"aes_128_ecb" => (16, false, true),
        b"aes_192_ecb" => (24, false, true),
        b"aes_256_ecb" => (32, false, true),
        b"aes_128_cbc" => (16, true, false),
        b"aes_192_cbc" => (24, true, false),
        b"aes_256_cbc" => (32, true, false),
        b"aes_128_cfb128" | b"aes_128_ctr" | b"aes_128_ofb" => (16, false, false),
        b"aes_192_cfb128" | b"aes_192_ctr" | b"aes_192_ofb" => (24, false, false),
        b"aes_256_cfb128" | b"aes_256_ctr" | b"aes_256_ofb" => (32, false, false),
        _ => return false,
    };
    let mut padding_is_pkcs = false;
    match options {
        CompareTerm::Atom(name) if name == b"true" || name == b"false" => {}
        CompareTerm::Nil => {}
        CompareTerm::List(items, tail) if **tail == CompareTerm::Nil => {
            for item in items {
                let CompareTerm::Tuple(pair) = item else {
                    return false;
                };
                if pair.len() != 2 {
                    return false;
                }
                match (&pair[0], &pair[1]) {
                    (CompareTerm::Atom(k), CompareTerm::Atom(v))
                        if k == b"encrypt" && (v == b"true" || v == b"false") => {}
                    (CompareTerm::Atom(k), CompareTerm::Atom(v))
                        if k == b"padding" && (v == b"none" || v == b"pkcs_padding") =>
                    {
                        padding_is_pkcs = v == b"pkcs_padding";
                    }
                    _ => return false,
                }
            }
        }
        _ => return false,
    }
    let CompareTerm::Binary(key_bytes) = key else {
        return false;
    };
    if key_bytes.len() != expected_key_len {
        return false;
    }
    let CompareTerm::Binary(iv_bytes) = iv else {
        return false;
    };
    if !is_ecb && iv_bytes.len() != 16 {
        return false;
    }
    if padding_is_pkcs && !is_cbc {
        return false;
    }
    true
}

pub fn encode_crypto_cipher_stream_ops(case: &CryptoCipherStreamCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            CryptoCipherStreamOp::Init {
                cipher,
                key,
                iv,
                options,
            } => {
                out.push(0);
                out.extend_from_slice(&(cipher.len() as u16).to_le_bytes());
                out.extend_from_slice(cipher);
                encode_compare_term(key, &mut out);
                encode_compare_term(iv, &mut out);
                encode_compare_term(options, &mut out);
            }
            CryptoCipherStreamOp::Update { slot, data } => {
                out.push(1);
                out.push(*slot);
                encode_compare_term(data, &mut out);
            }
            CryptoCipherStreamOp::Final { slot } => {
                out.push(2);
                out.push(*slot);
            }
            CryptoCipherStreamOp::UpdateBad { data } => {
                out.push(3);
                encode_compare_term(data, &mut out);
            }
            CryptoCipherStreamOp::FinalBad => {
                out.push(4);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_cipher_stream_case_support(case: &CryptoCipherStreamCase) -> bool {
    if case.ops.len() > 128 {
        return false;
    }
    let mut slot_count = 0usize;
    for op in &case.ops {
        match op {
            CryptoCipherStreamOp::Init {
                cipher,
                key,
                iv,
                options,
            } => {
                if cipher.len() > 254 {
                    return false;
                }
                if cipher_stream_init_is_valid(cipher, key, iv, options) {
                    if slot_count >= 255 {
                        return false;
                    }
                    slot_count += 1;
                }
            }
            CryptoCipherStreamOp::Update { slot, .. }
            | CryptoCipherStreamOp::Final { slot } => {
                if (*slot as usize) >= slot_count {
                    return false;
                }
            }
            CryptoCipherStreamOp::UpdateBad { .. } | CryptoCipherStreamOp::FinalBad => {}
        }
    }
    true
}

pub fn crypto_cipher_stream_case_metrics(
    case: &CryptoCipherStreamCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_cipher_stream_case(case: &CryptoCipherStreamCase) -> Vec<CryptoCipherStreamCase> {
    let mut candidates = Vec::new();
    let empty = CryptoCipherStreamCase { ops: Vec::new() };
    if encode_crypto_cipher_stream_ops(&empty).len() < encode_crypto_cipher_stream_ops(case).len() {
        candidates.push(empty);
    }
    if case.ops.len() > 1 {
        let mut trimmed = case.clone();
        trimmed.ops.pop();
        if crypto_cipher_stream_case_support(&trimmed) {
            candidates.push(trimmed);
        }
    }
    candidates
}

#[ephyra::generator(crypto_cipher_stream_case_support, metrics = crypto_cipher_stream_case_metrics)]
pub fn crypto_cipher_stream_cases() -> impl Gen<Value = CryptoCipherStreamCase> {
    const VALID_CIPHERS: &[(&[u8], usize)] = &[
        (b"aes_128_ecb", 16),
        (b"aes_192_ecb", 24),
        (b"aes_256_ecb", 32),
        (b"aes_128_cbc", 16),
        (b"aes_192_cbc", 24),
        (b"aes_256_cbc", 32),
        (b"aes_128_cfb128", 16),
        (b"aes_192_cfb128", 24),
        (b"aes_256_cfb128", 32),
        (b"aes_128_ctr", 16),
        (b"aes_192_ctr", 24),
        (b"aes_256_ctr", 32),
        (b"aes_128_ofb", 16),
        (b"aes_192_ofb", 24),
        (b"aes_256_ofb", 32),
    ];
    let atom = |s: &[u8]| CompareTerm::Atom(s.to_vec());
    let prop = move |k: &[u8], v: &[u8]| {
        CompareTerm::Tuple(vec![atom(k), atom(v)])
    };
    (move |g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(1usize..=6),
            _ => g.int(1usize..=28),
        };
        let mut slot_count = 0usize;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let roll = if slot_count == 0 {
                g.index(4)
            } else {
                g.index(12)
            };
            match roll {
                0..=2 => {
                    let (cipher, key_len) = if g.index(10) == 0 {
                        (b"aes_128_foo".to_vec(), 16usize)
                    } else {
                        let (c, kl) = *g.pick(VALID_CIPHERS);
                        (c.to_vec(), kl)
                    };
                    let key = match g.index(10) {
                        0 => atom(b"bad"),
                        1 => {
                            let bad_len = *g.pick(&[0usize, 8, 15, 17, 24, 31, 33]);
                            CompareTerm::Binary(draw_bytes(g, bad_len))
                        }
                        _ => CompareTerm::Binary(draw_bytes(g, key_len)),
                    };
                    let iv = match g.index(10) {
                        0 => atom(b"bad"),
                        1 => {
                            let bad_len = *g.pick(&[0usize, 8, 12, 15, 17]);
                            CompareTerm::Binary(draw_bytes(g, bad_len))
                        }
                        _ => CompareTerm::Binary(draw_bytes(g, 16)),
                    };
                    let options = match g.index(12) {
                        0 => atom(b"true"),
                        1 => atom(b"false"),
                        2 => CompareTerm::Nil,
                        3 => CompareTerm::List(
                            vec![prop(b"encrypt", if g.bool() { b"true" } else { b"false" })],
                            Box::new(CompareTerm::Nil),
                        ),
                        4 => CompareTerm::List(
                            vec![prop(b"padding", if g.bool() { b"none" } else { b"pkcs_padding" })],
                            Box::new(CompareTerm::Nil),
                        ),
                        5..=6 => CompareTerm::List(
                            vec![
                                prop(b"encrypt", if g.bool() { b"true" } else { b"false" }),
                                prop(b"padding", if g.bool() { b"none" } else { b"pkcs_padding" }),
                            ],
                            Box::new(CompareTerm::Nil),
                        ),
                        7 => CompareTerm::List(
                            vec![
                                prop(b"encrypt", b"true"),
                                prop(b"encrypt", b"false"),
                            ],
                            Box::new(CompareTerm::Nil),
                        ),
                        8 => CompareTerm::Int(1),
                        9 => CompareTerm::List(
                            vec![CompareTerm::Tuple(vec![atom(b"encrypt")])],
                            Box::new(CompareTerm::Nil),
                        ),
                        10 => CompareTerm::List(
                            vec![prop(b"foo", b"true")],
                            Box::new(CompareTerm::Nil),
                        ),
                        _ => CompareTerm::List(
                            vec![prop(b"encrypt", b"true")],
                            Box::new(atom(b"tail")),
                        ),
                    };
                    if cipher_stream_init_is_valid(&cipher, &key, &iv, &options) {
                        slot_count += 1;
                    }
                    ops.push(CryptoCipherStreamOp::Init {
                        cipher,
                        key,
                        iv,
                        options,
                    });
                }
                3..=8 if slot_count > 0 => {
                    let slot = g.int(0usize..slot_count) as u8;
                    let data = match g.index(10) {
                        0 => CompareTerm::Binary(Vec::new()),
                        1..=3 => {
                            let len = *g.pick(&[1usize, 2, 3, 5, 15, 16, 17, 31, 32, 33, 48]);
                            CompareTerm::Binary(draw_bytes(g, len))
                        }
                        4..=7 => gen_iolist(g, 0),
                        8 => CompareTerm::Int(1),
                        _ => CompareTerm::List(vec![CompareTerm::Int(1)], Box::new(atom(b"tail"))),
                    };
                    ops.push(CryptoCipherStreamOp::Update { slot, data });
                }
                9..=10 if slot_count > 0 => {
                    let slot = g.int(0usize..slot_count) as u8;
                    ops.push(CryptoCipherStreamOp::Final { slot });
                }
                _ => {
                    if g.bool() {
                        let len = g.int(0usize..=8);
                        ops.push(CryptoCipherStreamOp::UpdateBad {
                            data: CompareTerm::Binary(draw_bytes(g, len)),
                        });
                    } else {
                        ops.push(CryptoCipherStreamOp::FinalBad);
                    }
                }
            }
        }
        CryptoCipherStreamCase { ops }
    })
    .with_shrink(shrink_crypto_cipher_stream_case)
}

// ---------------------------------------------------------------------------
// ECDSA sign / verify
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoSignOp {
    GenerateKey {
        curve: Vec<u8>,
    },
    Sign {
        slot: u8,
        hash: Vec<u8>,
        data: CompareTerm,
    },
    Verify {
        slot: u8,
        hash: Vec<u8>,
        data: CompareTerm,
        signature: Vec<u8>,
    },
    SignWithKey {
        hash: Vec<u8>,
        data: CompareTerm,
        key_list: CompareTerm,
    },
    VerifyWithKey {
        hash: Vec<u8>,
        data: CompareTerm,
        signature: Vec<u8>,
        key_list: CompareTerm,
    },
    VerifySlot {
        key_slot: u8,
        sig_slot: u8,
        hash: Vec<u8>,
        data: CompareTerm,
        tamper_sig: bool,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoSignCase {
    pub ops: Vec<CryptoSignOp>,
}

pub fn encode_crypto_sign_ops(case: &CryptoSignCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            CryptoSignOp::GenerateKey { curve } => {
                out.push(0);
                out.extend_from_slice(&(curve.len() as u16).to_le_bytes());
                out.extend_from_slice(curve);
            }
            CryptoSignOp::Sign { slot, hash, data } => {
                out.push(1);
                out.push(*slot);
                out.extend_from_slice(&(hash.len() as u16).to_le_bytes());
                out.extend_from_slice(hash);
                encode_compare_term(data, &mut out);
            }
            CryptoSignOp::Verify {
                slot,
                hash,
                data,
                signature,
            } => {
                out.push(2);
                out.push(*slot);
                out.extend_from_slice(&(hash.len() as u16).to_le_bytes());
                out.extend_from_slice(hash);
                encode_compare_term(data, &mut out);
                out.extend_from_slice(&(signature.len() as u16).to_le_bytes());
                out.extend_from_slice(signature);
            }
            CryptoSignOp::SignWithKey {
                hash,
                data,
                key_list,
            } => {
                out.push(3);
                out.extend_from_slice(&(hash.len() as u16).to_le_bytes());
                out.extend_from_slice(hash);
                encode_compare_term(data, &mut out);
                encode_compare_term(key_list, &mut out);
            }
            CryptoSignOp::VerifyWithKey {
                hash,
                data,
                signature,
                key_list,
            } => {
                out.push(4);
                out.extend_from_slice(&(hash.len() as u16).to_le_bytes());
                out.extend_from_slice(hash);
                encode_compare_term(data, &mut out);
                out.extend_from_slice(&(signature.len() as u16).to_le_bytes());
                out.extend_from_slice(signature);
                encode_compare_term(key_list, &mut out);
            }
            CryptoSignOp::VerifySlot {
                key_slot,
                sig_slot,
                hash,
                data,
                tamper_sig,
            } => {
                out.push(6);
                out.push(*key_slot);
                out.push(*sig_slot);
                out.push(u8::from(*tamper_sig));
                out.extend_from_slice(&(hash.len() as u16).to_le_bytes());
                out.extend_from_slice(hash);
                encode_compare_term(data, &mut out);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_sign_case_support(case: &CryptoSignCase) -> bool {
    if case.ops.len() > 64 {
        return false;
    }
    let mut key_curves: Vec<Vec<u8>> = Vec::new();
    let mut sig_count: usize = 0;
    for op in &case.ops {
        match op {
            CryptoSignOp::GenerateKey { curve } => {
                if curve.len() > 254 {
                    return false;
                }
                if matches!(
                    curve.as_slice(),
                    b"secp256r1"
                        | b"secp384r1"
                        | b"secp521r1"
                        | b"secp256k1"
                        | b"brainpoolP256r1"
                        | b"brainpoolP384r1"
                        | b"brainpoolP512r1"
                        | b"x25519"
                ) {
                    key_curves.push(curve.clone());
                }
            }
            CryptoSignOp::Sign { slot, hash, data } => {
                if hash.len() > 254 || (*slot as usize) >= key_curves.len() {
                    return false;
                }
                let valid_curve = key_curves[*slot as usize] != b"x25519";
                let valid_hash = matches!(
                    hash.as_slice(),
                    b"sha256" | b"sha384" | b"sha512" | b"sha" | b"md5"
                );
                if valid_curve && valid_hash && flatten_iolist_bytes(data).is_some() {
                    sig_count += 1;
                }
            }
            CryptoSignOp::Verify { slot, hash, .. } => {
                if hash.len() > 254 || (*slot as usize) >= key_curves.len() {
                    return false;
                }
            }
            CryptoSignOp::SignWithKey { hash, .. }
            | CryptoSignOp::VerifyWithKey { hash, .. } => {
                if hash.len() > 254 {
                    return false;
                }
            }
            CryptoSignOp::VerifySlot {
                key_slot,
                sig_slot,
                hash,
                ..
            } => {
                if hash.len() > 254
                    || (*key_slot as usize) >= key_curves.len()
                    || (*sig_slot as usize) >= sig_count
                {
                    return false;
                }
            }
        }
    }
    true
}

pub fn crypto_sign_case_metrics(case: &CryptoSignCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_sign_case(case: &CryptoSignCase) -> Vec<CryptoSignCase> {
    let mut candidates = Vec::new();
    let empty = CryptoSignCase { ops: Vec::new() };
    if encode_crypto_sign_ops(&empty).len() < encode_crypto_sign_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_sign_case_support, metrics = crypto_sign_case_metrics)]
pub fn crypto_sign_cases() -> impl Gen<Value = CryptoSignCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=16),
        };
        let mut key_curves: Vec<Vec<u8>> = Vec::new();
        let mut sig_slots: Vec<(u8, Vec<u8>, Vec<u8>)> = Vec::new(); // (key_slot, hash, flat_data)
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(12) {
                0..=2 => {
                    let curve = match g.index(11) {
                        0 => b"secp256r1".to_vec(),
                        1 => b"secp384r1".to_vec(),
                        2 => b"secp521r1".to_vec(),
                        3 => b"secp256k1".to_vec(),
                        4 => b"brainpoolP256r1".to_vec(),
                        5 => b"brainpoolP384r1".to_vec(),
                        6 => b"brainpoolP512r1".to_vec(),
                        7 => b"x25519".to_vec(),
                        8 => b"ed25519".to_vec(),
                        _ => b"bogus".to_vec(),
                    };
                    let valid = matches!(
                        curve.as_slice(),
                        b"secp256r1"
                            | b"secp384r1"
                            | b"secp521r1"
                            | b"secp256k1"
                            | b"brainpoolP256r1"
                            | b"brainpoolP384r1"
                            | b"brainpoolP512r1"
                            | b"x25519"
                    );
                    ops.push(CryptoSignOp::GenerateKey {
                        curve: curve.clone(),
                    });
                    if valid {
                        key_curves.push(curve);
                    }
                }
                3..=6 if !key_curves.is_empty() => {
                    let slot = g.int(0usize..key_curves.len()) as u8;
                    let hash = match g.index(6) {
                        0 => b"sha256".to_vec(),
                        1 => b"sha384".to_vec(),
                        2 => b"sha512".to_vec(),
                        3 => b"sha".to_vec(),
                        4 => b"bogus".to_vec(),
                        _ => b"md5".to_vec(),
                    };
                    let data = gen_iolist(g, 0);
                    let valid_curve = key_curves[slot as usize] != b"x25519";
                    let valid_hash = matches!(
                        hash.as_slice(),
                        b"sha256" | b"sha384" | b"sha512" | b"sha" | b"md5"
                    );
                    if valid_curve && valid_hash {
                        if let Some(flat) = flatten_iolist_bytes(&data) {
                            sig_slots.push((slot, hash.clone(), flat));
                        }
                    }
                    ops.push(CryptoSignOp::Sign { slot, hash, data });
                }
                7..=9 if !sig_slots.is_empty() => {
                    let sig_slot = g.int(0usize..sig_slots.len());
                    let (orig_key, orig_hash, orig_data) = sig_slots[sig_slot].clone();
                    match g.index(6) {
                        0..=1 => {
                            // Exact match (binary or equivalent split iolist).
                            let data = if g.bool() || orig_data.is_empty() {
                                CompareTerm::Binary(orig_data)
                            } else {
                                let mid = orig_data.len() / 2;
                                CompareTerm::List(
                                    vec![
                                        CompareTerm::Binary(orig_data[..mid].to_vec()),
                                        CompareTerm::Binary(orig_data[mid..].to_vec()),
                                    ],
                                    Box::new(CompareTerm::Nil),
                                )
                            };
                            ops.push(CryptoSignOp::VerifySlot {
                                key_slot: orig_key,
                                sig_slot: sig_slot as u8,
                                hash: orig_hash,
                                data,
                                tamper_sig: false,
                            });
                        }
                        2 => {
                            // Tampered signature.
                            ops.push(CryptoSignOp::VerifySlot {
                                key_slot: orig_key,
                                sig_slot: sig_slot as u8,
                                hash: orig_hash,
                                data: CompareTerm::Binary(orig_data),
                                tamper_sig: true,
                            });
                        }
                        3 => {
                            // Tampered data.
                            let mut bad = orig_data;
                            bad.push(0xA5);
                            ops.push(CryptoSignOp::VerifySlot {
                                key_slot: orig_key,
                                sig_slot: sig_slot as u8,
                                hash: orig_hash,
                                data: CompareTerm::Binary(bad),
                                tamper_sig: false,
                            });
                        }
                        4 => {
                            // Mismatched hash.
                            let hash = if orig_hash == b"sha256" {
                                b"sha384".to_vec()
                            } else {
                                b"sha256".to_vec()
                            };
                            ops.push(CryptoSignOp::VerifySlot {
                                key_slot: orig_key,
                                sig_slot: sig_slot as u8,
                                hash,
                                data: CompareTerm::Binary(orig_data),
                                tamper_sig: false,
                            });
                        }
                        _ => {
                            // Possibly different key slot.
                            let key_slot = g.int(0usize..key_curves.len()) as u8;
                            ops.push(CryptoSignOp::VerifySlot {
                                key_slot,
                                sig_slot: sig_slot as u8,
                                hash: orig_hash,
                                data: CompareTerm::Binary(orig_data),
                                tamper_sig: false,
                            });
                        }
                    }
                }
                _ if !key_curves.is_empty() => {
                    let slot = g.int(0usize..key_curves.len()) as u8;
                    let hash = match g.index(5) {
                        0 => b"sha256".to_vec(),
                        1 => b"sha384".to_vec(),
                        2 => b"sha512".to_vec(),
                        3 => b"bogus".to_vec(),
                        _ => b"sha256".to_vec(),
                    };
                    let sig_len = match g.index(4) {
                        0 => 0,
                        1 => g.int(0usize..=80),
                        _ => *g.pick(&[70usize, 72, 96, 104]),
                    };
                    ops.push(CryptoSignOp::Verify {
                        slot,
                        hash,
                        data: gen_iolist(g, 0),
                        signature: draw_bytes(g, sig_len),
                    });
                }
                _ => {
                    key_curves.push(b"secp256r1".to_vec());
                    ops.push(CryptoSignOp::GenerateKey {
                        curve: b"secp256r1".to_vec(),
                    });
                }
            }
        }
        CryptoSignCase { ops }
    })
    .with_shrink(shrink_crypto_sign_case)
}

// ---------------------------------------------------------------------------
// ECDH compute_key
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CryptoComputeOp {
    GenerateKey {
        curve: Vec<u8>,
    },
    Compute {
        key_type: Vec<u8>,
        curve: Vec<u8>,
        priv_slot: u8,
        pub_slot: u8,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoComputeCase {
    pub ops: Vec<CryptoComputeOp>,
}

pub fn encode_crypto_compute_ops(case: &CryptoComputeCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            CryptoComputeOp::GenerateKey { curve } => {
                out.push(0);
                out.extend_from_slice(&(curve.len() as u16).to_le_bytes());
                out.extend_from_slice(curve);
            }
            CryptoComputeOp::Compute {
                key_type,
                curve,
                priv_slot,
                pub_slot,
            } => {
                out.push(5);
                out.extend_from_slice(&(key_type.len() as u16).to_le_bytes());
                out.extend_from_slice(key_type);
                out.extend_from_slice(&(curve.len() as u16).to_le_bytes());
                out.extend_from_slice(curve);
                out.push(*priv_slot);
                out.push(*pub_slot);
            }
        }
    }
    out
}

#[ephyra::generator]
pub fn crypto_compute_case_support(case: &CryptoComputeCase) -> bool {
    case.ops.len() <= 64
        && case.ops.iter().all(|op| match op {
            CryptoComputeOp::GenerateKey { curve } => curve.len() <= 254,
            CryptoComputeOp::Compute {
                key_type, curve, ..
            } => key_type.len() <= 254 && curve.len() <= 254,
        })
}

pub fn crypto_compute_case_metrics(
    case: &CryptoComputeCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_compute_case(case: &CryptoComputeCase) -> Vec<CryptoComputeCase> {
    let mut candidates = Vec::new();
    let empty = CryptoComputeCase { ops: Vec::new() };
    if encode_crypto_compute_ops(&empty).len() < encode_crypto_compute_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(crypto_compute_case_support, metrics = crypto_compute_case_metrics)]
pub fn crypto_compute_cases() -> impl Gen<Value = CryptoComputeCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=16),
        };
        // Slot curves for successful generations, in order.
        let mut slots: Vec<Vec<u8>> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            match g.index(6) {
                0..=1 => {
                    let curve = match g.index(11) {
                        0 => b"secp256r1".to_vec(),
                        1 => b"secp384r1".to_vec(),
                        2 => b"secp521r1".to_vec(),
                        3 => b"secp256k1".to_vec(),
                        4 => b"brainpoolP256r1".to_vec(),
                        5 => b"brainpoolP384r1".to_vec(),
                        6 => b"brainpoolP512r1".to_vec(),
                        7 => b"x25519".to_vec(),
                        8 => b"x448".to_vec(),
                        9 => b"ed25519".to_vec(),
                        _ => b"bogus".to_vec(),
                    };
                    let valid = matches!(
                        curve.as_slice(),
                        b"secp256r1"
                            | b"secp384r1"
                            | b"secp521r1"
                            | b"secp256k1"
                            | b"brainpoolP256r1"
                            | b"brainpoolP384r1"
                            | b"brainpoolP512r1"
                            | b"x25519"
                    ) || (cfg!(has_x448) && curve == b"x448");
                    ops.push(CryptoComputeOp::GenerateKey {
                        curve: curve.clone(),
                    });
                    if valid {
                        slots.push(curve);
                    }
                }
                _ if !slots.is_empty() => {
                    let priv_slot = g.int(0usize..slots.len()) as u8;
                    let pub_slot = if g.bool_with(0.7) {
                        // Prefer a same-curve peer when one exists.
                        let same: Vec<u8> = (0..slots.len() as u8)
                            .filter(|&i| slots[i as usize] == slots[priv_slot as usize])
                            .collect();
                        same[g.int(0usize..same.len())]
                    } else {
                        g.int(0usize..slots.len()) as u8
                    };
                    let key_type = match g.index(4) {
                        0 => b"ecdh".to_vec(),
                        1 => b"eddh".to_vec(),
                        2 => b"bogus".to_vec(),
                        _ => b"ecdh".to_vec(),
                    };
                    // The curve argument always matches the private key's
                    // curve; the public slot may be from another curve, in
                    // which case agreement fails point validation.
                    let curve = slots[priv_slot as usize].clone();
                    ops.push(CryptoComputeOp::Compute {
                        key_type,
                        curve,
                        priv_slot,
                        pub_slot,
                    });
                }
                _ => {
                    let curve = b"secp256r1".to_vec();
                    slots.push(curve.clone());
                    ops.push(CryptoComputeOp::GenerateKey { curve });
                }
            }
        }
        CryptoComputeCase { ops }
    })
    .with_shrink(shrink_crypto_compute_case)
}

// ---------------------------------------------------------------------------
// zlib compress
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ZlibCase {
    pub datas: Vec<CompareTerm>,
}

pub fn encode_zlib_ops(case: &ZlibCase) -> Vec<u8> {
    let mut out = Vec::new();
    for data in &case.datas {
        encode_compare_term(data, &mut out);
    }
    out
}

#[ephyra::generator]
pub fn zlib_case_support(case: &ZlibCase) -> bool {
    case.datas.len() <= 64
}

pub fn zlib_case_metrics(case: &ZlibCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("datas", case.datas.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_zlib_case(case: &ZlibCase) -> Vec<ZlibCase> {
    let mut candidates = Vec::new();
    let empty = ZlibCase { datas: Vec::new() };
    if encode_zlib_ops(&empty).len() < encode_zlib_ops(case).len() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(zlib_case_support, metrics = zlib_case_metrics)]
pub fn zlib_cases() -> impl Gen<Value = ZlibCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=3),
            _ => g.int(0usize..=12),
        };
        ZlibCase {
            datas: (0..count).map(|_| gen_iolist(g, 0)).collect(),
        }
    })
    .with_shrink(shrink_zlib_case)
}

// ---------------------------------------------------------------------------
// BIF registry lookup
// ---------------------------------------------------------------------------

/// The MFA names and whether each is a GCBif registered in `src/libAtomVM/bifs.gperf`.
pub fn registered_bif_entries() -> &'static Vec<(String, bool)> {
    use std::sync::OnceLock;
    static ENTRIES: OnceLock<Vec<(String, bool)>> = OnceLock::new();
    ENTRIES.get_or_init(|| {
        let text = include_str!("../../../src/libAtomVM/bifs.gperf");
        let mut in_entries = false;
        let mut entries = Vec::new();
        for line in text.lines() {
            if line == "%%" {
                in_entries = true;
                continue;
            }
            if !in_entries {
                continue;
            }
            let Some(comma) = line.find(',') else {
                continue;
            };
            let name = line[..comma].trim();
            if name.contains(':') {
                let is_gcbif = if line.contains("GCBIFFunctionType") {
                    true
                } else if line.contains("BIFFunctionType") {
                    false
                } else {
                    panic!("bifs.gperf entry has unknown FunctionType: {line}");
                };
                entries.push((name.to_string(), is_gcbif));
            }
        }
        entries
    })
}

/// The MFA names registered in `src/libAtomVM/bifs.gperf`, parsed at
/// compile time from the same source the gperf table is generated from.
pub fn registered_bif_names() -> &'static Vec<String> {
    use std::sync::OnceLock;
    static NAMES: OnceLock<Vec<String>> = OnceLock::new();
    NAMES.get_or_init(|| registered_bif_entries().iter().map(|(n, _)| n.clone()).collect())
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BifLookupCase {
    pub names: Vec<Vec<u8>>,
}

#[ephyra::generator]
pub fn bif_lookup_case_support(case: &BifLookupCase) -> bool {
    case.names
        .iter()
        .all(|n| n.len() < 512 && !n.contains(&0))
        && case.names.len() <= 64
}

pub fn bif_lookup_case_metrics(case: &BifLookupCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("names", case.names.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_bif_lookup_case(case: &BifLookupCase) -> Vec<BifLookupCase> {
    let mut candidates = Vec::new();
    if !case.names.is_empty() {
        candidates.push(BifLookupCase { names: Vec::new() });
        for i in 0..case.names.len() {
            let mut without = case.names.clone();
            without.remove(i);
            candidates.push(BifLookupCase { names: without });
            if !case.names[i].is_empty() {
                let mut shorter = case.names.clone();
                shorter[i].pop();
                candidates.push(BifLookupCase { names: shorter });
            }
        }
    }
    candidates
}

#[ephyra::generator(bif_lookup_case_support, metrics = bif_lookup_case_metrics)]
pub fn bif_lookup_cases() -> impl Gen<Value = BifLookupCase> {
    (|g: &mut Source| {
        let registered = registered_bif_names();
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=4),
            _ => g.int(0usize..=16),
        };
        let names = (0..count)
            .map(|_| match g.index(5) {
                0..=1 => {
                    let chosen = &registered[g.int(0usize..registered.len())];
                    chosen.as_bytes().to_vec()
                }
                2 => {
                    // Mutations of a registered name: tweak the arity digit,
                    // case, or truncate/extend.
                    let mut bytes = registered[g.int(0usize..registered.len())]
                        .as_bytes()
                        .to_vec();
                    match g.index(4) {
                        0 => {
                            if let Some(last) = bytes.last_mut() {
                                *last = b'0' + ((*last - b'0') % 10 + 1) % 10;
                            }
                        }
                        1 => {
                            for b in bytes.iter_mut() {
                                b.make_ascii_uppercase();
                            }
                        }
                        2 => bytes.push(b' '),
                        _ => {
                            let cut = g.int(0usize..bytes.len());
                            bytes.truncate(cut);
                        }
                    }
                    bytes
                }
                3 => {
                    let module =
                        *g.pick(&[&b"erlang"[..], &b"lists"[..], &b"crypto"[..], &b""[..]]);
                    let fun_len = g.int(0usize..=12);
                    let mut fun = draw_bytes(g, fun_len);
                    fun.retain(|b| *b != 0);
                    let mut name = module.to_vec();
                    name.push(b':');
                    name.extend_from_slice(&fun);
                    name.push(b'/');
                    name.extend_from_slice(g.int(0u32..=9).to_string().as_bytes());
                    name
                }
                _ => {
                    let len = g.int(0usize..=40);
                    let mut bytes = draw_bytes(g, len);
                    bytes.retain(|b| *b != 0);
                    bytes
                }
            })
            .collect();
        BifLookupCase { names }
    })
    .with_shrink(shrink_bif_lookup_case)
}

// ---------------------------------------------------------------------------
// BIF calls
// ---------------------------------------------------------------------------

/// Largest magnitude of an AtomVM integer, in `u32` limbs.
pub const BIF_MAX_INT_LIMBS: usize = 8;

/// `BIF_DESC_FUN` in the shim.
const BIF_DESC_FUN: u8 = 27;
/// `BIF_DESC_JIT_STREAM` in the shim.
const BIF_DESC_JIT_STREAM: u8 = 16;
/// `BIF_DESC_CONST_BINARY` in the shim.
const BIF_DESC_CONST_BINARY: u8 = 17;
/// `BIF_DESC_LOCAL_FUN` in the shim.
const BIF_DESC_LOCAL_FUN: u8 = 18;
/// `BIF_DESC_UNRESOLVED_FUN` in the shim.
const BIF_DESC_UNRESOLVED_FUN: u8 = 19;
/// `BIF_DESC_SUB_BINARY` in the shim.
const BIF_DESC_SUB_BINARY: u8 = 20;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum BifArg {
    Term(CompareTerm),
    /// Most recent local reference result, or the inactive ref zero after shrinking.
    LastRef,
    ExternalPort(u64),
    /// An integer that does not fit in 64 bits, others are `CompareTerm::Int`.
    Big(Big),
    /// `fun erlang:self/Arity`
    Fun(u8),
    /// A local fun of a loaded module, with its freeze variables.
    LocalFun {
        module: Vec<u8>,
        index: u8,
        free: Vec<CompareTerm>,
    },
    /// A local fun decoded before its module was loaded.
    UnresolvedFun {
        module: Vec<u8>,
        index: u8,
        arity: u8,
    },
    /// A slice of `len` whole bytes starting at a bit offset in `bytes`.
    SubBinary {
        bytes: Vec<u8>,
        offset_bits: u32,
        len: u16,
    },
    /// A fresh `jit_stream_mmap` resource of this size, in bytes.
    JitStream(u16),
    /// A const refc binary whose data points into the encoded call.
    ConstBinary(Vec<u8>),
}

impl BifArg {
    pub fn int(value: Big) -> Self {
        match value.to_i64() {
            Some(value) => BifArg::Term(CompareTerm::Int(value)),
            None => BifArg::Big(value),
        }
    }

    pub fn atom(name: &[u8]) -> Self {
        BifArg::Term(CompareTerm::Atom(name.to_vec()))
    }

    pub fn as_int(&self) -> Option<Big> {
        match self {
            BifArg::Term(CompareTerm::Int(value)) => Some(Big::from_i128(*value as i128)),
            BifArg::Term(CompareTerm::BigInt { neg, digits }) => {
                let mag = big::normalize(digits.clone());
                Some(Big {
                    neg: *neg && !mag.is_empty(),
                    mag,
                })
            }
            BifArg::Big(value) => Some(value.clone()),
            _ => None,
        }
    }

    fn encode(&self, out: &mut Vec<u8>) {
        match self {
            BifArg::LastRef => out.push(28), // AVM_SHIM_BIF_DESC_LAST_REF
            BifArg::ExternalPort(number) => {
                out.extend_from_slice(&[25, 0]); // AVM_SHIM_DESC_EXTERNAL_PORT_CUSTOM, remote
                out.extend_from_slice(&number.to_le_bytes());
                out.extend_from_slice(&7u32.to_le_bytes());
            }
            // The nested fun tag (18) denotes a local closure at the top level.
            BifArg::Term(CompareTerm::Fun(arity)) | BifArg::Fun(arity) => {
                out.extend_from_slice(&[BIF_DESC_FUN, *arity]);
            }
            BifArg::Term(term) => encode_compare_term(term, out),
            BifArg::Big(value) => encode_bif_big(value, out),
            BifArg::LocalFun {
                module,
                index,
                free,
            } => {
                out.extend_from_slice(&[BIF_DESC_LOCAL_FUN, module.len() as u8]);
                out.extend_from_slice(module);
                out.push(*index);
                out.push(free.len() as u8);
                for term in free {
                    encode_compare_term(term, out);
                }
            }
            BifArg::UnresolvedFun {
                module,
                index,
                arity,
            } => {
                out.extend_from_slice(&[BIF_DESC_UNRESOLVED_FUN, module.len() as u8]);
                out.extend_from_slice(module);
                out.extend_from_slice(&[*index, *arity]);
            }
            BifArg::SubBinary { bytes, offset_bits, len } => {
                out.push(BIF_DESC_SUB_BINARY);
                out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
                out.extend_from_slice(bytes);
                out.extend_from_slice(&offset_bits.to_le_bytes());
                out.extend_from_slice(&len.to_le_bytes());
            }
            BifArg::JitStream(size) => {
                out.push(BIF_DESC_JIT_STREAM);
                out.extend_from_slice(&size.to_le_bytes());
            }
            BifArg::ConstBinary(bytes) => {
                out.push(BIF_DESC_CONST_BINARY);
                out.extend_from_slice(&(bytes.len() as u16).to_le_bytes());
                out.extend_from_slice(bytes);
            }
        }
    }
}

/// Appends the descriptor of an integer that does not fit in 64 bits.
pub fn encode_bif_big(value: &Big, out: &mut Vec<u8>) {
    let mut bytes: Vec<u8> = value.mag.iter().flat_map(|limb| limb.to_le_bytes()).collect();
    while bytes.last() == Some(&0) {
        bytes.pop();
    }
    out.extend_from_slice(&[EXT_DESC_BIGINT, bytes.len() as u8, u8::from(value.neg)]);
    out.extend_from_slice(&bytes);
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BifCall {
    /// Name in `bifs.gperf` or `NIF_NAMES`, such as `erlang:+/2`.
    pub name: String,
    /// Called from a guard, where errors must not raise.
    pub fail_label: bool,
    /// The heap of the process may not grow during the call.
    pub deny_growth: bool,
    /// The heap of the process may not allocate anything during the call.
    pub deny_any_growth: bool,
    /// Fail the N-th product malloc family call with `ENOMEM`; zero disables.
    pub malloc_fail_at: u16,
    pub args: Vec<BifArg>,
}

impl BifCall {
    pub fn new(name: &str, args: Vec<BifArg>) -> Self {
        BifCall {
            name: name.to_string(),
            fail_label: false,
            deny_growth: false,
            deny_any_growth: false,
            malloc_fail_at: 0,
            args,
        }
    }
}

/// Calls to BIFs from the same process.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BifCase {
    /// Last value of the counter behind references and unique integers.
    pub ref_ticks: u64,
    pub calls: Vec<BifCall>,
}

pub fn encode_bif_calls(case: &BifCase) -> Vec<u8> {
    let mut out = Vec::new();
    for call in &case.calls {
        out.push(call.name.len() as u8);
        out.extend_from_slice(call.name.as_bytes());
        let mut flags = u8::from(call.fail_label) | (u8::from(call.deny_growth) << 1);
        if call.malloc_fail_at != 0 {
            flags |= 4;
        }
        if call.deny_any_growth {
            flags |= 8;
        }
        out.push(flags);
        if call.malloc_fail_at != 0 {
            out.extend_from_slice(&call.malloc_fail_at.to_le_bytes());
        }
        out.push(call.args.len() as u8);
        for arg in &call.args {
            arg.encode(&mut out);
        }
    }
    out
}

pub fn bif_arity(name: &str) -> usize {
    (name.as_bytes()[name.len() - 1] - b'0') as usize
}

fn bif_list_len(term: &CompareTerm) -> usize {
    match term {
        CompareTerm::List(heads, tail) => heads.len() + bif_list_len(tail),
        _ => 0,
    }
}

#[ephyra::generator]
pub fn bif_case_support(case: &BifCase) -> bool {
    case.calls.len() <= 16
        && case.calls.iter().all(|call| {
            (registered_bif_names().contains(&call.name)
                || (NIF_NAMES.contains(&call.name.as_str()) && !call.fail_label))
                && call.args.len() == bif_arity(&call.name)
                && call.args.iter().all(|arg| match arg {
                    BifArg::Term(term) => bif_list_len(term) <= 256,
                    BifArg::Big(value) => {
                        value.to_i64().is_none()
                            && value.mag.len() <= BIF_MAX_INT_LIMBS
                            && value.mag.last() != Some(&0)
                    }
                    BifArg::LastRef | BifArg::ExternalPort(_) | BifArg::Fun(_)
                    | BifArg::LocalFun { .. }
                    | BifArg::UnresolvedFun { .. }
                    | BifArg::JitStream(_) => true,
                    BifArg::SubBinary { bytes, offset_bits, len } => {
                        bytes.len() <= u16::MAX as usize
                            && usize::from(*len) <= bytes.len()
                            && *offset_bits as usize <= (bytes.len() - usize::from(*len)) * 8
                    }
                    BifArg::ConstBinary(bytes) => bytes.len() <= u16::MAX as usize,
                })
        })
}

pub fn bif_case_metrics(case: &BifCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("calls", case.calls.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_bif_case(case: &BifCase) -> Vec<BifCase> {
    // Keep the relative order of calls that share process state.
    let with_calls = |calls: Vec<BifCall>| BifCase {
        ref_ticks: case.ref_ticks,
        calls,
    };
    let mut candidates = Vec::new();
    if case.calls.len() > 1 {
        candidates.extend(case.calls.iter().map(|call| with_calls(vec![call.clone()])));
        for i in 0..case.calls.len() {
            let mut calls = case.calls.clone();
            calls.remove(i);
            candidates.push(with_calls(calls));
        }
    }
    candidates
}

/// Atoms that exist in every node.
pub fn default_atom_names() -> &'static Vec<Vec<u8>> {
    use std::sync::OnceLock;
    static NAMES: OnceLock<Vec<Vec<u8>>> = OnceLock::new();
    NAMES.get_or_init(|| {
        include_str!("../../../src/libAtomVM/defaultatoms.def")
            .lines()
            .filter(|line| line.starts_with("X("))
            .map(|line| line.split('"').nth(3).unwrap().as_bytes().to_vec())
            .collect()
    })
}

pub fn platform_default_atom_names() -> &'static Vec<Vec<u8>> {
    use std::sync::OnceLock;
    static NAMES: OnceLock<Vec<Vec<u8>>> = OnceLock::new();
    NAMES.get_or_init(|| {
        include_str!("../../../src/platforms/generic_unix/lib/platform_defaultatoms.def")
            .lines()
            .filter(|line| line.starts_with("X("))
            .map(|line| line.split('"').nth(3).unwrap().as_bytes().to_vec())
            .collect()
    })
}

/// Values reported by `erlang:system_info/1`, from the C build and the host.
pub fn atomvm_version() -> &'static [u8] {
    env!("EPHYRA_ATOMVM_VERSION").as_bytes()
}

pub fn system_architecture() -> &'static [u8] {
    env!("EPHYRA_SYSTEM_ARCHITECTURE_STRING").as_bytes()
}

pub fn avm_floatsize() -> usize {
    env!("EPHYRA_AVM_FLOATSIZE").parse().unwrap()
}

pub fn avm_no_smp() -> bool {
    env!("EPHYRA_AVM_NO_SMP") == "1"
}

pub fn avm_no_emu() -> bool {
    env!("EPHYRA_AVM_NO_EMU") == "1"
}

pub fn avm_no_jit() -> bool {
    env!("EPHYRA_AVM_NO_JIT") == "1"
}

pub fn avm_no_jit_dwarf() -> bool {
    env!("EPHYRA_AVM_NO_JIT_DWARF") == "1"
}

pub fn online_processors() -> usize {
    if avm_no_smp() {
        return 1;
    }
    #[cfg(unix)]
    {
        let processors = unsafe { libc::sysconf(libc::_SC_NPROCESSORS_ONLN) };
        if processors > 0 {
            processors as usize
        } else {
            1
        }
    }
    #[cfg(not(unix))]
    {
        std::thread::available_parallelism().map(|n| n.get()).unwrap_or(1)
    }
}

fn gen_bif_big(g: &mut Source) -> Big {
    // Limits of integers without a box, boxed integers and big integers, on
    // 32 and 64 bit platforms
    const EXPONENTS: [usize; 14] = [27, 28, 31, 32, 53, 59, 60, 63, 64, 96, 127, 128, 255, 256];
    let mut value = match g.index(6) {
        0 => Big::from_i128(g.int(-3i64..=3) as i128),
        1 => Big::from_i128(g.int(-1000i64..=1000) as i128),
        2 => Big::from_i128(draw_u64(g) as i64 as i128),
        3 => {
            let len = g.int(1usize..=BIF_MAX_INT_LIMBS);
            let limbs: Vec<u32> = (0..len)
                .map(|_| match g.index(4) {
                    0 => 0,
                    1 => u32::MAX,
                    _ => g.int(0u32..=u32::MAX),
                })
                .collect();
            Big::from_parts(&limbs, INTN_POSITIVE)
        }
        _ => Big::power_of_two(*g.pick(&EXPONENTS), g.int(-2i64..=2)),
    };
    if value.mag.len() > BIF_MAX_INT_LIMBS {
        value.mag = vec![u32::MAX; BIF_MAX_INT_LIMBS];
    }
    if g.bool_with(0.5) {
        value.negate()
    } else {
        value
    }
}

fn gen_bif_float(g: &mut Source) -> CompareTerm {
    let value = match g.index(4) {
        0 => f64::from_bits(draw_finite_float_bits(g)),
        1 => g.int(-10i32..=10) as f64 / 4.0,
        2 => gen_bif_big(g).to_f64() + *g.pick(&[-0.5, 0.0, 0.5]),
        _ => {
            // Next to an integer
            let bits = gen_bif_big(g).to_f64().to_bits();
            f64::from_bits(match g.index(3) {
                0 => bits.saturating_sub(1),
                1 => bits,
                _ => bits + 1,
            })
        }
    };
    CompareTerm::Float(if value.is_finite() { value } else { f64::MAX }.to_bits())
}

fn gen_bif_number(g: &mut Source) -> BifArg {
    if g.bool_with(0.6) {
        BifArg::int(gen_bif_big(g))
    } else {
        BifArg::Term(gen_bif_float(g))
    }
}

fn gen_bif_any(g: &mut Source) -> BifArg {
    match g.index(8) {
        0 => BifArg::Fun(g.int(0u8..=3)),
        1 => gen_bif_number(g),
        _ => BifArg::Term(gen_compare_term(g, 0)),
    }
}

fn gen_bif_shift(g: &mut Source) -> BifArg {
    match g.index(4) {
        0 => BifArg::int(gen_bif_big(g)),
        1 => BifArg::Term(CompareTerm::Int(*g.pick(&[
            -(1i64 << 59),
            -(1i64 << 59) + 1,
            -(1i64 << 59) - 1,
            (1i64 << 59) - 1,
            1i64 << 59,
        ]))),
        _ => BifArg::Term(CompareTerm::Int(g.int(-300i64..=300))),
    }
}

/// Another term, that is often equal to `term` or close to it.
fn gen_bif_similar(g: &mut Source, term: &BifArg) -> BifArg {
    match (g.index(4), term) {
        (0, _) => term.clone(),
        (1, BifArg::Term(CompareTerm::Float(bits))) => {
            let mut value = Big::from_f64_trunc(f64::from_bits(*bits));
            value.mag.truncate(BIF_MAX_INT_LIMBS);
            BifArg::int(Big::from_parts(
                &value.mag,
                if value.neg { INTN_NEGATIVE } else { INTN_POSITIVE },
            ))
        }
        (1, _) if term.as_int().is_some() => {
            BifArg::Term(CompareTerm::Float(term.as_int().unwrap().to_f64().to_bits()))
        }
        (2, BifArg::Term(term)) => BifArg::Term(mutate_compare_term(g, term)),
        (2, BifArg::Big(value)) => {
            let mut value = value.clone();
            value.mag[0] ^= 1;
            BifArg::int(value)
        }
        _ => gen_bif_any(g),
    }
}

/// Text of an atom, as UTF-8, that may be too long.
fn gen_bif_atom_text(g: &mut Source) -> String {
    match g.index(4) {
        0 => {
            let names = default_atom_names();
            String::from_utf8(names[g.int(0usize..names.len())].clone()).unwrap()
        }
        1 => (*g.pick(&["", "a", "b", "no such atom", "\u{e9}", "\u{1f311}"])).to_string(),
        _ => {
            let count = *g.pick(&[1usize, 2, 31, 254, 255, 256]);
            (*g.pick(&["a", "\u{ff}", "\u{30a2}", "\u{1f311}"])).repeat(count)
        }
    }
}

fn gen_bif_boolean(g: &mut Source) -> BifArg {
    BifArg::atom(*g.pick(&[&b"true"[..], &b"false"[..]]))
}

fn gen_bif_binary_part(g: &mut Source) -> Vec<BifArg> {
    let size = match g.index(3) {
        0 => g.int(0usize..=8),
        1 => g.int(0usize..=200),
        _ => *g.pick(&[15usize, 16, 17, 63, 64, 65]),
    } as i64;
    let mut pos = g.int(0i64..=size);
    let mut len = g.int(-pos..=size - pos);
    match g.index(8) {
        0 => len += *g.pick(&[-1i64, 1]),
        1 => pos += *g.pick(&[-1i64, 1]),
        2 => len = *g.pick(&[i64::MIN, -(1i64 << 59), (1i64 << 59) - 1, i64::MAX]),
        _ => {}
    }
    vec![
        BifArg::Term(CompareTerm::Binary(draw_bytes(g, size as usize))),
        BifArg::Term(CompareTerm::Int(pos)),
        BifArg::Term(CompareTerm::Int(len)),
    ]
}

/// Arguments that the BIF mostly accepts.
fn gen_bif_args(g: &mut Source, name: &str) -> Vec<BifArg> {
    let function = name.strip_prefix("erlang:").unwrap_or(name);
    let function = &function[..function.len() - "/1".len()];
    match (function, bif_arity(name)) {
        ("+" | "-" | "*" | "/", 2) => vec![gen_bif_number(g), gen_bif_number(g)],
        ("div" | "rem" | "band" | "bor" | "bxor", _) => {
            vec![BifArg::int(gen_bif_big(g)), BifArg::int(gen_bif_big(g))]
        }
        ("bsl" | "bsr", _) => vec![BifArg::int(gen_bif_big(g)), gen_bif_shift(g)],
        ("bnot", _) => vec![BifArg::int(gen_bif_big(g))],
        ("+" | "-" | "abs" | "float", 1) => vec![gen_bif_number(g)],
        ("ceil" | "floor" | "round" | "trunc", _) => vec![if g.bool_with(0.8) {
            BifArg::Term(gen_bif_float(g))
        } else {
            BifArg::int(gen_bif_big(g))
        }],
        ("not", _) => vec![gen_bif_boolean(g)],
        ("and" | "or" | "xor", _) => vec![gen_bif_boolean(g), gen_bif_boolean(g)],
        ("==" | "/=" | "=:=" | "=/=" | "<" | ">" | "=<" | ">=" | "min" | "max", _) => {
            let a = if g.bool_with(0.5) {
                gen_bif_number(g)
            } else {
                gen_bif_any(g)
            };
            let b = gen_bif_similar(g, &a);
            vec![a, b]
        }
        ("is_integer", 3) => {
            let value = BifArg::int(gen_bif_big(g));
            vec![
                value.clone(),
                gen_bif_similar(g, &value),
                gen_bif_similar(g, &value),
            ]
        }
        ("is_function", 2) => vec![
            BifArg::Fun(g.int(0u8..=3)),
            if g.bool_with(0.7) {
                BifArg::Term(CompareTerm::Int(g.int(-1i64..=3)))
            } else {
                BifArg::int(gen_bif_big(g))
            },
        ],
        ("is_record", 1) => vec![gen_bif_any(g)],
        ("is_record" | "element" | "tuple_size", argc) => {
            let arity = g.int(0usize..=4);
            let mut items: Vec<CompareTerm> = (0..arity).map(|_| gen_compare_term(g, 1)).collect();
            if function == "tuple_size" {
                return vec![BifArg::Term(CompareTerm::Tuple(items))];
            }
            if function == "is_record" {
                let tag = gen_compare_atom(g);
                if arity > 0 && g.bool_with(0.6) {
                    items[0] = tag.clone();
                }
                let mut args = vec![BifArg::Term(CompareTerm::Tuple(items)), BifArg::Term(tag)];
                if argc == 3 {
                    args.push(BifArg::Term(match g.index(3) {
                        0 => gen_compare_atom(g),
                        1 => CompareTerm::Int(arity as i64),
                        _ => CompareTerm::Int(g.int(-1i64..=5)),
                    }));
                }
                return args;
            }
            let index = g.int(-1i64..=5);
            let index = match g.index(6) {
                // Same low 32 bits as an index in the tuple
                0 => index + (1i64 << 32),
                1 => index - (1i64 << 32),
                2 => return vec![
                    BifArg::int(gen_bif_big(g)),
                    BifArg::Term(CompareTerm::Tuple(items)),
                ],
                _ => index,
            };
            vec![
                BifArg::Term(CompareTerm::Int(index)),
                BifArg::Term(CompareTerm::Tuple(items)),
            ]
        }
        ("map_size", _) => vec![BifArg::Term(gen_compare_map(g, 0))],
        ("map_get" | "is_map_key", _) => {
            let map = gen_compare_map(g, 0);
            let key = match &map {
                CompareTerm::Map(entries) if !entries.is_empty() && g.bool_with(0.7) => {
                    BifArg::Term(entries[g.int(0usize..entries.len())].0.clone())
                }
                _ => gen_bif_any(g),
            };
            vec![key, BifArg::Term(map)]
        }
        ("hd" | "tl" | "length", _) => {
            let count = g.int(1usize..=5);
            let heads = (0..count).map(|_| gen_compare_term(g, 1)).collect();
            let tail = if g.bool_with(0.8) {
                CompareTerm::Nil
            } else {
                gen_compare_term(g, 1)
            };
            vec![BifArg::Term(CompareTerm::List(heads, Box::new(tail)))]
        }
        ("byte_size" | "bit_size" | "size", _) => {
            let len = g.int(1usize..=80);
            let bytes = draw_bytes(g, len);
            vec![BifArg::Term(match g.int(0usize..=7) {
                0 => CompareTerm::Binary(bytes),
                trailing => CompareTerm::Bitstring {
                    bytes,
                    bits: (len - 1) * 8 + trailing,
                },
            })]
        }
        ("binary_part", _) => gen_bif_binary_part(g),
        ("list_to_atom" | "list_to_existing_atom", _) => {
            let mut chars: Vec<CompareTerm> = gen_bif_atom_text(g)
                .chars()
                .map(|c| CompareTerm::Int(c as i64))
                .collect();
            if chars.is_empty() {
                return vec![BifArg::Term(CompareTerm::Nil)];
            }
            let mut tail = CompareTerm::Nil;
            match g.index(8) {
                0 => {
                    let i = g.int(0usize..chars.len());
                    chars[i] = CompareTerm::Int(*g.pick(&[
                        -1i64,
                        0,
                        0xD7FF,
                        0xD800,
                        0xDFFF,
                        0xE000,
                        0x10FFFF,
                        0x110000,
                        (1i64 << 32) + 97,
                        i64::MAX,
                    ]));
                }
                1 => tail = gen_compare_leaf(g),
                _ => {}
            }
            vec![BifArg::Term(CompareTerm::List(chars, Box::new(tail)))]
        }
        ("binary_to_atom" | "binary_to_existing_atom", _) => {
            let text = gen_bif_atom_text(g);
            let bytes = match g.index(4) {
                0 => {
                    let len = *g.pick(&[1usize, 2, 8, 255, 256]);
                    draw_bytes(g, len)
                }
                1 => text.chars().map(|c| c as u32 as u8).collect(),
                _ => text.into_bytes(),
            };
            let encoding = *g.pick(&[&b"latin1"[..], &b"utf8"[..], &b"unicode"[..], &b"utf16"[..]]);
            vec![
                BifArg::Term(CompareTerm::Binary(bytes)),
                BifArg::atom(encoding),
            ]
        }
        (_, arity) => (0..arity).map(|_| gen_bif_any(g)).collect(),
    }
}

// Preserve the generated contents (including valid BEAM headers) while varying
// the representation passed to the VM. A leading byte keeps aligned views
// distinct from the complete binary.
fn vary_binary(g: &mut Source, arg: &mut BifArg) {
    let BifArg::Term(CompareTerm::Binary(data)) = arg else { return };
    if data.len() > u16::MAX as usize - 2 {
        return;
    }
    let shift = match g.index(6) {
        0 => {
            *arg = BifArg::ConstBinary(std::mem::take(data));
            return;
        }
        1 => 0,
        2 => g.int(1u32..=7),
        _ => return,
    };
    let mut bytes = vec![0xa5];
    if shift == 0 {
        bytes.extend_from_slice(data);
    } else {
        bytes.push(0);
        for (i, byte) in data.iter().enumerate() {
            bytes[i + 1] |= byte >> shift;
            bytes.push(byte << (8 - shift));
        }
    }
    *arg = BifArg::SubBinary { bytes, offset_bits: 8 + shift, len: data.len() as u16 };
}

#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn bif_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let names = registered_bif_names();
        let count = g.int(0usize..=16);
        let calls = (0..count)
            .map(|_| {
                let name = &names[g.int(0usize..names.len())];
                let mut args = gen_bif_args(g, name);
                if !args.is_empty() && g.bool_with(0.1) {
                    let i = g.int(0usize..args.len());
                    args[i] = gen_bif_any(g);
                }
                for arg in &mut args {
                    vary_binary(g, arg);
                }
                BifCall {
                    name: name.clone(),
                    fail_label: g.bool_with(0.3),
                    deny_growth: false,
                    deny_any_growth: false,
                    malloc_fail_at: 0,
                    args,
                }
            })
            .collect();
        BifCase {
            // Around the largest integers without a box
            ref_ticks: *g.pick(&[0u64, (1 << 27) - 2, (1 << 59) - 2]),
            calls,
        }
    })
    .with_shrink(shrink_bif_case)
}

/// NIFs that are called like the BIFs.
pub const NIF_NAMES: [&str; 204] = [
    "atomvm:add_avm_pack_binary/2",
    "atomvm:add_avm_pack_file/2",
    "atomvm:close_avm_pack/2",
    "atomvm:get_creation/0",
    "atomvm:get_start_beam/1",
    "atomvm:read_priv/2",
    "base64:decode/1",
    "base64:decode/2",
    "base64:decode_to_string/1",
    "base64:decode_to_string/2",
    "base64:encode/1",
    "base64:encode/2",
    "base64:encode_to_string/1",
    "base64:encode_to_string/2",
    "binary:at/2",
    "binary:copy/1",
    "binary:copy/2",
    "binary:first/1",
    "binary:last/1",
    "binary:list_to_bin/1",
    "binary:longest_common_prefix/1",
    "binary:match/2",
    "binary:match/3",
    "binary:part/3",
    "binary:replace/3",
    "binary:replace/4",
    "binary:split/2",
    "binary:split/3",
    "calendar:system_time_to_universal_time/2",
    "code:all_available/0",
    "code:all_loaded/0",
    "code:ensure_loaded/1",
    "code:get_object_code/1",
    "code:load_abs/1",
    "code:load_binary/3",
    "code_server:atom_resolver/2",
    "code_server:code_chunk/1",
    "code_server:import_resolver/2",
    "code_server:is_loaded/1",
    "code_server:literal_resolver/2",
    "code_server:record_resolver/2",
    "code_server:resume/2",
    "code_server:set_native_code/3",
    "code_server:type_resolver/2",
    "console:print/1",
    "console:print_err/1",
    "erlang:display_string/1",
    "erlang:display_string/2",
    "erlang:!/2",
    "erlang:++/2",
    "erlang:--/2",
    "erlang:alias/0",
    "erlang:alias/1",
    "erlang:atom_to_binary/1",
    "erlang:atom_to_binary/2",
    "erlang:atom_to_list/1",
    "erlang:binary_to_atom/1",
    "erlang:binary_to_existing_atom/1",
    "erlang:binary_to_float/1",
    "erlang:binary_to_integer/1",
    "erlang:binary_to_integer/2",
    "erlang:binary_to_list/1",
    "erlang:binary_to_term/1",
    "erlang:binary_to_term/2",
    "erlang:bitstring_to_list/1",
    "erlang:crc32/1",
    "erlang:crc32/2",
    "erlang:crc32_combine/3",
    "erlang:delete_element/2",
    "erlang:demonitor/1",
    "erlang:demonitor/2",
    "erlang:erase/0",
    "erlang:erase/1",
    "erlang:error/1",
    "erlang:error/2",
    "erlang:error/3",
    "erlang:exit/1",
    "erlang:float_to_binary/1",
    "erlang:float_to_binary/2",
    "erlang:float_to_list/1",
    "erlang:float_to_list/2",
    "erlang:fun_info/2",
    "erlang:fun_to_list/1",
    "erlang:function_exported/3",
    "erlang:garbage_collect/0",
    "erlang:garbage_collect/1",
    "erlang:get/0",
    "erlang:get_module_info/1",
    "erlang:get_module_info/2",
    "erlang:group_leader/0",
    "erlang:group_leader/2",
    "erlang:insert_element/3",
    "erlang:integer_to_binary/1",
    "erlang:integer_to_binary/2",
    "erlang:integer_to_list/1",
    "erlang:integer_to_list/2",
    "erlang:iolist_size/1",
    "erlang:iolist_to_binary/1",
    "erlang:is_builtin/3",
    "erlang:is_process_alive/1",
    "erlang:link/1",
    "erlang:list_to_binary/1",
    "erlang:list_to_bitstring/1",
    "erlang:list_to_float/1",
    "erlang:list_to_integer/1",
    "erlang:list_to_integer/2",
    "erlang:list_to_tuple/1",
    "erlang:loaded/0",
    "erlang:localtime/0",
    "erlang:localtime/1",
    "erlang:make_fun/3",
    "erlang:make_ref/0",
    "erlang:make_tuple/2",
    "erlang:module_loaded/1",
    "erlang:monitor/2",
    "erlang:monitor/3",
    "erlang:monotonic_time/0",
    "erlang:monotonic_time/1",
    "erlang:nif_error/1",
    "erlang:open_port/2",
    "erlang:pid_to_list/1",
    "erlang:port_to_list/1",
    "erlang:process_flag/2",
    "erlang:process_flag/3",
    "erlang:process_info/2",
    "erlang:processes/0",
    "erlang:put/2",
    "erlang:raise/3",
    "erlang:ref_to_list/1",
    "erlang:register/2",
    "erlang:send/2",
    "erlang:setelement/3",
    "erlang:setnode/2",
    "erlang:split_binary/2",
    "erlang:system_flag/2",
    "erlang:system_info/1",
    "erlang:system_time/0",
    "erlang:system_time/1",
    "erlang:term_to_binary/1",
    "erlang:term_to_binary/2",
    "erlang:throw/1",
    "erlang:timestamp/0",
    "erlang:tuple_to_list/1",
    "erlang:unalias/1",
    "erlang:universaltime/0",
    "erlang:unlink/1",
    "erlang:unregister/1",
    "erlang:whereis/1",
    "erts_debug:flat_size/1",
    "erts_internal:cmp_term/2",
    "ets:delete/1",
    "ets:delete/2",
    "ets:delete_object/2",
    "ets:insert/2",
    "ets:insert_new/2",
    "ets:lookup/2",
    "ets:lookup_element/3",
    "ets:lookup_element/4",
    "ets:member/2",
    "ets:new/2",
    "ets:take/2",
    "ets:update_counter/3",
    "ets:update_counter/4",
    "ets:update_element/3",
    "ets:update_element/4",
    "lists:flatten/1",
    "lists:keyfind/3",
    "lists:keymember/3",
    "lists:member/2",
    "lists:reverse/1",
    "lists:reverse/2",
    "maps:from_keys/2",
    "maps:next/1",
    "math:acos/1",
    "math:acosh/1",
    "math:asin/1",
    "math:asinh/1",
    "math:atan/1",
    "math:atan2/2",
    "math:atanh/1",
    "math:ceil/1",
    "math:cos/1",
    "math:cosh/1",
    "math:exp/1",
    "math:floor/1",
    "math:fmod/2",
    "math:log/1",
    "math:log10/1",
    "math:log2/1",
    "math:pow/2",
    "math:sin/1",
    "math:sinh/1",
    "math:sqrt/1",
    "math:tan/1",
    "math:tanh/1",
    "os:getenv/1",
    "os:system_time/0",
    "os:system_time/1",
    "unicode:characters_to_binary/1",
    "unicode:characters_to_binary/2",
    "unicode:characters_to_binary/3",
    "unicode:characters_to_list/1",
    "unicode:characters_to_list/2",
    "zlib:compress/1",
];

fn nif_list(items: Vec<CompareTerm>, tail: CompareTerm) -> CompareTerm {
    if items.is_empty() {
        tail
    } else {
        CompareTerm::List(items, Box::new(tail))
    }
}

/// Mostly the end of a proper list.
fn gen_nif_tail(g: &mut Source) -> CompareTerm {
    if g.bool_with(0.1) {
        gen_compare_leaf(g)
    } else {
        CompareTerm::Nil
    }
}

/// Text with many matches of the patterns of `gen_nif_pattern`.
fn gen_nif_text(g: &mut Source) -> Vec<u8> {
    let len = if g.bool_with(0.7) {
        g.int(0usize..=12)
    } else {
        g.int(60usize..=140)
    };
    (0..len).map(|_| *g.pick(b"aaab\0\xc3\xa9\xff")).collect()
}

fn gen_nif_pattern(g: &mut Source) -> CompareTerm {
    let len = if g.bool_with(0.05) { 0 } else { g.int(1usize..=4) };
    CompareTerm::Binary((0..len).map(|_| *g.pick(b"aab\0\xc3\xa9\xff")).collect())
}

fn gen_nif_patterns(g: &mut Source) -> CompareTerm {
    if g.bool_with(0.5) {
        return gen_nif_pattern(g);
    }
    let count = g.int(0usize..=4);
    let patterns = (0..count).map(|_| gen_nif_pattern(g)).collect();
    nif_list(patterns, gen_nif_tail(g))
}

/// A position and a length, mostly in a binary of this size.
fn gen_nif_range(g: &mut Source, size: usize) -> [CompareTerm; 2] {
    let size = size as i64;
    let pos = g.int(0i64..=size);
    let len = g.int(-pos..=size - pos);
    let (pos, len) = match g.index(8) {
        0 => (pos + g.int(-2i64..=2), len + g.int(-2i64..=2)),
        1 => (pos, *g.pick(&[-(1i64 << 59), (1 << 59) - 1, i64::MIN, i64::MAX])),
        _ => (pos, len),
    };
    [CompareTerm::Int(pos), CompareTerm::Int(len)]
}

fn gen_nif_options(g: &mut Source, names: &[&str]) -> CompareTerm {
    let count = g.int(0usize..=3);
    let options = (0..count)
        .map(|_| CompareTerm::Atom(g.pick(names).as_bytes().to_vec()))
        .collect();
    nif_list(options, gen_nif_tail(g))
}

fn gen_nif_split_option(g: &mut Source, size: usize) -> CompareTerm {
    let scope = |range: CompareTerm| {
        CompareTerm::Tuple(vec![CompareTerm::Atom(b"scope".to_vec()), range])
    };
    match g.index(16) {
        0..=5 => {
            CompareTerm::Atom((*g.pick(&[&b"global"[..], b"trim", b"trim_all"])).to_vec())
        }
        6..=10 => scope(if g.bool_with(0.9) {
            CompareTerm::Tuple(gen_nif_range(g, size).to_vec())
        } else {
            gen_compare_term(g, 1)
        }),
        11 => CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"other".to_vec()),
            CompareTerm::Tuple(gen_nif_range(g, size).to_vec()),
        ]),
        12 => scope(CompareTerm::Tuple(vec![CompareTerm::Int(1)])),
        13 => scope(CompareTerm::Tuple(vec![
            gen_compare_term(g, 1),
            gen_compare_term(g, 1),
        ])),
        14 => gen_compare_term(g, 1),
        _ => scope(CompareTerm::Tuple(if g.bool_with(0.5) {
            vec![CompareTerm::Int(size as i64), CompareTerm::Int(0)]
        } else {
            vec![CompareTerm::Int(0), CompareTerm::Int(-(size as i64))]
        })),
    }
}

fn gen_nif_iolist(g: &mut Source, depth: usize, allow_bits: bool) -> CompareTerm {
    let count = g.int(0usize..=4);
    let piece = |g: &mut Source| {
        let len = if g.bool_with(0.1) { 64 } else { g.int(0usize..=5) };
        if allow_bits && g.bool_with(0.6) {
            CompareTerm::Bitstring {
                bytes: draw_bytes(g, len + 1),
                bits: len * 8 + g.int(1usize..=7),
            }
        } else {
            CompareTerm::Binary(draw_bytes(g, len))
        }
    };
    let items = (0..count)
        .map(|_| match g.index(16) {
            0 => CompareTerm::Int(*g.pick(&[-1i64, 256, 1 << 32])),
            1..=3 if depth < 3 => gen_nif_iolist(g, depth + 1, allow_bits),
            4..=8 => piece(g),
            _ => CompareTerm::Int(g.int(0i64..=255)),
        })
        .collect();
    let tail = match g.index(8) {
        0 => piece(g),
        1 => gen_nif_tail(g),
        _ => CompareTerm::Nil,
    };
    nif_list(items, tail)
}

fn gen_nif_iodata(g: &mut Source) -> CompareTerm {
    if g.bool_with(0.5) {
        let len = g.int(0usize..=100);
        CompareTerm::Binary(draw_bytes(g, len))
    } else {
        gen_nif_iolist(g, 0, false)
    }
}

/// Short printable binaries, so that console output stays readable.
fn gen_console_print_bytes(g: &mut Source, len: usize) -> Vec<u8> {
    (0..len).map(|_| *g.pick(b"ab \n\0")).collect()
}

/// Nested lists of bytes and binaries, with invalid elements and tails.
fn gen_console_print_list(g: &mut Source, depth: usize) -> CompareTerm {
    let count = g.int(0usize..=4);
    let items = (0..count)
        .map(|_| match g.index(12) {
            0 => CompareTerm::Int(g.int(0i64..=255)),
            1..=3 if depth < 2 => gen_console_print_list(g, depth + 1),
            4..=6 => {
                let len = g.int(0usize..=4);
                CompareTerm::Binary(gen_console_print_bytes(g, len))
            }
            7 => CompareTerm::Int(*g.pick(&[-1i64, 256, 1 << 32])),
            8 => CompareTerm::Bitstring {
                bytes: vec![0xaa],
                bits: 3,
            },
            9 => CompareTerm::Atom(b"bad".to_vec()),
            10 => CompareTerm::Tuple(vec![CompareTerm::Int(1)]),
            _ => CompareTerm::Int(*g.pick(&[0, 10, 255, 65, 97])),
        })
        .collect();
    let tail = match g.index(8) {
        0..=1 => {
            let len = g.int(0usize..=3);
            CompareTerm::Binary(gen_console_print_bytes(g, len))
        }
        2 => CompareTerm::Int(65),
        3 => CompareTerm::Atom(b"bad".to_vec()),
        _ => CompareTerm::Nil,
    };
    nif_list(items, tail)
}

/// A binary, an iolist, or a term that is neither.
fn gen_console_print_data(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=3 => {
            let len = g.int(0usize..=6);
            CompareTerm::Binary(gen_console_print_bytes(g, len))
        }
        4..=7 => gen_console_print_list(g, 0),
        8 => CompareTerm::Nil,
        9 => CompareTerm::Int(*g.pick(&[-1i64, 0, 256])),
        10 => CompareTerm::Bitstring {
            bytes: vec![0xaa, 0xbb],
            bits: 9,
        },
        _ => CompareTerm::Atom(b"bad".to_vec()),
    }
}

fn gen_nif_crc(g: &mut Source) -> i64 {
    match g.index(8) {
        0 => *g.pick(&[-1i64, 0, u32::MAX as i64, 1 << 32]),
        _ => g.int(0i64..=u32::MAX as i64),
    }
}

/// Encoded data, with the right number of `=` most of the time.
fn gen_nif_base64(g: &mut Source) -> CompareTerm {
    let len = if g.bool_with(0.7) { g.int(0usize..=9) } else { g.int(80usize..=100) };
    let urlsafe = g.bool_with(0.3);
    let mut text: Vec<u8> = (0..len)
        .map(|_| *g.pick(if urlsafe { b"ABgz09-_" } else { b"ABgz09+/" }))
        .collect();
    if g.bool_with(0.1) && len > 0 {
        let i = g.int(0usize..len);
        text[i] = *g.pick(b"= %\xff\0");
    }
    let padding = match g.index(4) {
        0 => g.int(0usize..=4),
        1 => 0,
        _ => (4 - len % 4) % 4,
    };
    text.extend(vec![b'='; padding]);
    if g.bool_with(0.6) {
        return CompareTerm::Binary(text);
    }
    let split = g.int(0usize..=text.len());
    let mut items: Vec<CompareTerm> =
        text[..split].iter().map(|&c| CompareTerm::Int(c as i64)).collect();
    items.push(CompareTerm::Binary(text[split..].to_vec()));
    nif_list(items, gen_nif_tail(g))
}

fn gen_nif_base64_options(g: &mut Source) -> CompareTerm {
    if g.bool_with(0.05) {
        return gen_compare_leaf(g);
    }
    let atom = |name: &str| CompareTerm::Atom(name.as_bytes().to_vec());
    // Keys in order
    let mut entries = Vec::new();
    if g.bool_with(0.5) {
        let mode = *g.pick(&["standard", "urlsafe", "other"]);
        entries.push((atom("mode"), atom(mode)));
    }
    if g.bool_with(0.7) {
        let padding = *g.pick(&["true", "false", "false", "other"]);
        entries.push((atom("padding"), atom(padding)));
    }
    CompareTerm::Map(entries)
}

/// A list with nested lists. Each level can have elements after the next one,
/// that a traversal has to remember.
fn gen_nif_deep_list(g: &mut Source) -> CompareTerm {
    let levels = if g.bool_with(0.3) { g.int(8usize..=20) } else { g.int(0usize..=4) };
    let items = |g: &mut Source| -> Vec<CompareTerm> {
        let count = g.int(0usize..=2);
        (0..count)
            .map(|_| match g.index(4) {
                0 => CompareTerm::Nil,
                1 => gen_compare_term(g, 2),
                _ => gen_compare_leaf(g),
            })
            .collect()
    };
    // Improper lists are errors, so there must be few of them
    let tail = |g: &mut Source| {
        if g.bool_with(0.02) {
            gen_compare_leaf(g)
        } else {
            CompareTerm::Nil
        }
    };
    let mut list = nif_list(items(g), tail(g));
    for _ in 0..levels {
        let mut level = items(g);
        level.push(list);
        level.extend(items(g));
        list = nif_list(level, tail(g));
    }
    list
}

/// Elements that often are equal, or only differ in their type.
fn gen_nif_similar_items(g: &mut Source, key: &CompareTerm, max: usize) -> Vec<CompareTerm> {
    let count = g.int(0usize..=max);
    (0..count)
        .map(|_| match gen_bif_similar(g, &BifArg::Term(key.clone())) {
            BifArg::Term(term) => term,
            _ => key.clone(),
        })
        .collect()
}

fn gen_nif_key(g: &mut Source) -> CompareTerm {
    match g.index(3) {
        0 => CompareTerm::Int(g.int(-2i64..=2)),
        1 => gen_bif_float(g),
        _ => gen_compare_term(g, 1),
    }
}

/// A number of elements or an index, also of tuples with too many elements.
fn gen_nif_count(g: &mut Source) -> i64 {
    match g.index(4) {
        0 => *g.pick(&[
            -1i64,
            1 << 26,
            1 << 31,
            1 << 32,
            (1 << 32) + 1,
            (1 << 59) - 1,
            1 << 59,
            -(1 << 59),
        ]),
        _ => g.int(0i64..=8),
    }
}

fn gen_number_text(g: &mut Source, name: &str, mut bytes: Vec<u8>) -> BifArg {
    if name.starts_with("erlang:binary_") {
        return BifArg::Term(CompareTerm::Binary(bytes));
    }
    bytes.truncate(256);
    let mut items: Vec<_> = bytes
        .into_iter()
        .map(|b| CompareTerm::Int(b.into()))
        .collect();
    if !items.is_empty() && g.bool_with(0.1) {
        items[0] = CompareTerm::Int(256);
    }
    BifArg::Term(nif_list(items, gen_nif_tail(g)))
}

pub fn nif_probe_beam() -> Vec<u8> {
    static BEAM: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
    BEAM.get_or_init(|| {
        let mut m = bytecode::Module::new("ephyra_probe");
        m.function("probe", 1);
        m.op(64, &[bytecode::Arg::Atom("ok"), bytecode::Arg::X(0)]);
        m.op(19, &[]);
        let raw = m.encode();
        if avm_no_emu() {
            jit::compile_host(&raw).expect("jit::compile_host(nif_probe_beam) failed")
        } else {
            raw
        }
    })
    .clone()
}

/// Kinds of files used by the `code:load_abs/1` properties.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LoadAbsFixtureKind {
    Valid,
    Invalid,
    Missing,
}

/// A path without the `.beam` suffix whose basename records how the test
/// fixtures prepare it.
pub fn load_abs_fixture_path(kind: LoadAbsFixtureKind, module: &[u8]) -> Vec<u8> {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let kind = match kind {
        LoadAbsFixtureKind::Valid => b"valid".as_slice(),
        LoadAbsFixtureKind::Invalid => b"invalid".as_slice(),
        LoadAbsFixtureKind::Missing => b"missing".as_slice(),
    };
    let mut path = std::env::temp_dir().to_string_lossy().into_owned().into_bytes();
    path.extend_from_slice(b"/ephyra-load-abs-");
    path.extend_from_slice(kind);
    path.push(b'-');
    path.extend_from_slice(module);
    path.push(b'-');
    path.extend_from_slice(std::process::id().to_string().as_bytes());
    path.push(b'-');
    path.extend_from_slice(
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            .to_string()
            .as_bytes(),
    );
    path
}

/// Reads the fixture kind and module name from a path made by
/// `load_abs_fixture_path`.
pub fn parse_load_abs_fixture_path(path: &[u8]) -> Option<(LoadAbsFixtureKind, Vec<u8>)> {
    let name = path.rsplit(|&b| b == b'/').next()?;
    let rest = name.strip_prefix(b"ephyra-load-abs-")?;
    let mut parts = rest.split(|&b| b == b'-');
    let kind = match parts.next()? {
        b"valid" => LoadAbsFixtureKind::Valid,
        b"invalid" => LoadAbsFixtureKind::Invalid,
        b"missing" => LoadAbsFixtureKind::Missing,
        _ => return None,
    };
    let module = parts.next()?;
    if module.is_empty()
        || parts.next().is_none_or(<[u8]>::is_empty)
        || parts.next().is_none_or(<[u8]>::is_empty)
        || parts.next().is_some()
    {
        return None;
    }
    Some((kind, module.to_vec()))
}

/// Kinds of files used by the `atomvm:add_avm_pack_file/2` properties.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AvmPackFixtureKind {
    Valid,
    Invalid,
    Missing,
}

/// A path whose basename records how the test fixtures prepare it.
pub fn avm_pack_fixture_path(kind: AvmPackFixtureKind, tag: &[u8]) -> Vec<u8> {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let kind = match kind {
        AvmPackFixtureKind::Valid => b"valid".as_slice(),
        AvmPackFixtureKind::Invalid => b"invalid".as_slice(),
        AvmPackFixtureKind::Missing => b"missing".as_slice(),
    };
    let mut path = std::env::temp_dir().to_string_lossy().into_owned().into_bytes();
    path.extend_from_slice(b"/ephyra-avm-pack-");
    path.extend_from_slice(kind);
    path.push(b'-');
    path.extend_from_slice(tag);
    path.push(b'-');
    path.extend_from_slice(std::process::id().to_string().as_bytes());
    path.push(b'-');
    path.extend_from_slice(
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            .to_string()
            .as_bytes(),
    );
    path
}

/// Reads the fixture kind and tag from a path made by `avm_pack_fixture_path`.
pub fn parse_avm_pack_fixture_path(path: &[u8]) -> Option<(AvmPackFixtureKind, Vec<u8>)> {
    let name = path.rsplit(|&b| b == b'/').next()?;
    let rest = name.strip_prefix(b"ephyra-avm-pack-")?;
    let mut parts = rest.split(|&b| b == b'-');
    let kind = match parts.next()? {
        b"valid" => AvmPackFixtureKind::Valid,
        b"invalid" => AvmPackFixtureKind::Invalid,
        b"missing" => AvmPackFixtureKind::Missing,
        _ => return None,
    };
    let tag = parts.next()?;
    if tag.is_empty()
        || parts.next().is_none_or(<[u8]>::is_empty)
        || parts.next().is_none_or(<[u8]>::is_empty)
        || parts.next().is_some()
    {
        return None;
    }
    Some((kind, tag.to_vec()))
}

/// A valid AVM pack with no sections, small enough to be a heap binary.
pub fn nif_minimal_avm_pack() -> Vec<u8> {
    encode_avmpack(&AvmPackCase {
        sections: vec![],
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: vec![],
    })
}

pub fn nif_probe_pack(start: bool) -> Vec<u8> {
    encode_avmpack(&AvmPackCase {
        sections: vec![
            AvmPackSection {
                name: b"ephyra_probe.beam".to_vec(),
                flags: if start { 3 } else { 2 },
                data: nif_probe_beam(),
            },
            AvmPackSection {
                name: b"probe/priv/data".to_vec(),
                flags: 0,
                data: vec![0, 0, 0, 3, 1, 0, 2, 0],
            },
        ],
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: vec![],
    })
}

/// An `erlang` module, with or without an `apply/2` export, for spawning funs.
pub fn nif_erlang_pack(apply_export: bool) -> Vec<u8> {
    let beam = if apply_export && avm_no_emu() {
        static ERLANG_BEAM: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
        ERLANG_BEAM
            .get_or_init(|| {
                let mut m = bytecode::Module::new("erlang");
                m.function("apply", 2);
                m.op(64, &[bytecode::Arg::Atom("ok"), bytecode::Arg::X(0)]);
                m.op(19, &[]);
                jit::compile_host(&m.encode()).expect("jit::compile_host(erlang) failed")
            })
            .clone()
    } else {
        let (atoms, exports) = if apply_export {
            (vec![b"erlang".to_vec(), b"apply".to_vec()], vec![(2, 2, 1)])
        } else {
            (vec![b"erlang".to_vec()], vec![])
        };
        encode_module_beam(&BeamCase {
            atoms,
            long_format: false,
            imports: vec![],
            exports,
        })
    };
    encode_avmpack(&AvmPackCase {
        sections: vec![AvmPackSection {
            name: b"erlang.beam".to_vec(),
            flags: 2,
            data: beam,
        }],
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: vec![],
    })
}

/// An `ephyra_fun` module with local fun table entries for `spawn_fun_opt`:
/// fun 0 is a 0-arity closure with one freeze variable, fun 1 has arity 1
/// and one freeze variable (spawned through `erlang:apply/2`), and fun 2 is
/// a 0-arity function without freeze variables.
pub fn nif_local_fun_pack() -> Vec<u8> {
    let beam = if avm_no_emu() {
        static FUN_BEAM: std::sync::OnceLock<Vec<u8>> = std::sync::OnceLock::new();
        FUN_BEAM
            .get_or_init(|| {
                let mut m = bytecode::Module::new("ephyra_fun");
                let f = m.function("f", 0);
                m.op(64, &[bytecode::Arg::Atom("ok"), bytecode::Arg::X(0)]);
                m.op(19, &[]);
                m.fun(f, 0, 1);
                m.fun(f, 1, 1);
                m.fun(f, 0, 0);
                jit::compile_host(&m.encode()).expect("jit::compile_host(ephyra_fun) failed")
            })
            .clone()
    } else {
        encode_module_table_case(&ModuleTableCase {
            atoms: vec![b"ephyra_fun".to_vec(), b"f".to_vec()],
            long_format: false,
            imports: vec![],
            exports: vec![],
            locals: None,
            funs: Some(vec![
                [2, 1, 0, 0, 1, 0],
                [2, 2, 0, 1, 1, 0],
                [2, 0, 0, 2, 0, 0],
            ]),
            labels_count: 1,
            code_labels: vec![0],
            corruption: None,
        })
    };
    encode_avmpack(&AvmPackCase {
        sections: vec![AvmPackSection {
            name: b"ephyra_fun.beam".to_vec(),
            flags: 2,
            data: beam,
        }],
        end_name: b"end".to_vec(),
        include_end: true,
        trailing_len: 0,
        flag_mask: 0,
        flag_value: 0,
        name_query: vec![],
    })
}

fn gen_dict_bif_key(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=3 => type_atom(b"a"),
        4..=5 => type_atom(b"b"),
        6 => CompareTerm::Int(0),
        7 => CompareTerm::Int(1),
        8 => CompareTerm::Float(1.0f64.to_bits()),
        9 => CompareTerm::Float(0.0f64.to_bits()),
        10 => type_atom(b"undefined"),
        11 => CompareTerm::Binary(vec![0]),
        _ => CompareTerm::Tuple(vec![type_atom(b"k")]),
    }
}

fn gen_ets_bif_key(g: &mut Source) -> CompareTerm {
    match g.index(8) {
        0..=3 => type_atom(b"a"),
        4..=5 => type_atom(b"b"),
        6 => CompareTerm::Int(0),
        _ => CompareTerm::Int(1),
    }
}

fn gen_ets_bif_value(g: &mut Source) -> CompareTerm {
    match g.index(8) {
        0..=5 => CompareTerm::Int(g.int(-2i64..=20)),
        6..=7 => gen_ets_bif_key(g),
        _ => type_atom(b"v"),
    }
}

fn gen_ets_bif_name(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=4 => type_atom(b"t1"),
        5..=7 => type_atom(b"t2"),
        8..=9 => type_atom(b"t3"),
        10 => CompareTerm::Int(1),
        11 => CompareTerm::Binary(vec![0]),
        _ => CompareTerm::Pid(1),
    }
}

fn gen_ets_bif_table(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=5 => type_atom(b"t1"),
        6..=8 => type_atom(b"t2"),
        9 => type_atom(b"t3"),
        10 => CompareTerm::Ref(0),
        11 => CompareTerm::Pid(1),
        _ => CompareTerm::Int(1),
    }
}

fn gen_ets_bif_entry(g: &mut Source) -> CompareTerm {
    match g.index(10) {
        0 | 1 => CompareTerm::Tuple(vec![gen_ets_bif_key(g), gen_ets_bif_value(g)]),
        2..=4 => CompareTerm::Tuple(vec![
            gen_ets_bif_key(g),
            gen_ets_bif_key(g),
            gen_ets_bif_value(g),
        ]),
        5 => CompareTerm::Tuple(vec![gen_ets_bif_key(g)]),
        6 => CompareTerm::Tuple(vec![
            gen_ets_bif_key(g),
            gen_ets_bif_key(g),
            gen_ets_bif_value(g),
            gen_ets_bif_value(g),
        ]),
        7 => CompareTerm::Tuple(vec![]),
        8 => type_atom(b"entry"),
        _ => CompareTerm::Int(1),
    }
}

fn gen_ets_bif_default(g: &mut Source) -> CompareTerm {
    match g.index(10) {
        0..=4 => CompareTerm::Tuple(vec![gen_ets_bif_key(g), gen_ets_bif_value(g)]),
        5..=7 => CompareTerm::Tuple(vec![
            gen_ets_bif_key(g),
            gen_ets_bif_key(g),
            gen_ets_bif_value(g),
        ]),
        8 => CompareTerm::Tuple(vec![gen_ets_bif_key(g)]),
        9 => CompareTerm::Tuple(vec![]),
        _ => CompareTerm::Int(0),
    }
}

fn gen_ets_bif_pos(g: &mut Source) -> CompareTerm {
    match g.index(12) {
        0..=4 => CompareTerm::Int(1),
        5..=7 => CompareTerm::Int(2),
        8 => CompareTerm::Int(3),
        9 => CompareTerm::Int(0),
        10 => CompareTerm::Int(-1),
        11 => CompareTerm::Float(1.0f64.to_bits()),
        _ => type_atom(b"pos"),
    }
}

fn gen_ets_bif_spec(g: &mut Source) -> CompareTerm {
    let one = |g: &mut Source| {
        CompareTerm::Tuple(vec![gen_ets_bif_pos(g), gen_ets_bif_value(g)])
    };
    match g.index(10) {
        0..=4 => one(g),
        5..=7 => CompareTerm::List(vec![one(g)], Box::new(CompareTerm::Nil)),
        8..=9 => CompareTerm::List(vec![one(g), one(g)], Box::new(CompareTerm::Nil)),
        _ => CompareTerm::Int(0),
    }
}

fn gen_ets_bif_op(g: &mut Source) -> CompareTerm {
    let pos = |g: &mut Source| match g.index(4) {
        0..=2 => CompareTerm::Int(2),
        _ => gen_ets_bif_pos(g),
    };
    let delta = |g: &mut Source| CompareTerm::Int(g.int(-5i64..=5));
    let simple = |g: &mut Source| CompareTerm::Tuple(vec![pos(g), delta(g)]);
    match g.index(10) {
        0 => CompareTerm::Int(g.int(-5i64..=5)),
        1..=4 => simple(g),
        5..=7 => CompareTerm::Tuple(vec![
            pos(g),
            delta(g),
            CompareTerm::Int(g.int(-10i64..=10)),
            CompareTerm::Int(g.int(-10i64..=10)),
        ]),
        8 => CompareTerm::List(vec![simple(g)], Box::new(CompareTerm::Nil)),
        9 => CompareTerm::List(vec![simple(g), simple(g)], Box::new(CompareTerm::Nil)),
        _ => type_atom(b"op"),
    }
}

fn gen_ets_bif_options(g: &mut Source) -> CompareTerm {
    let mut opts = Vec::new();
    if g.bool_with(0.9) {
        opts.push(type_atom(b"named_table"));
    }
    match g.index(12) {
        0 => opts.push(type_atom(b"set")),
        1 => opts.push(type_atom(b"bag")),
        2 => opts.push(type_atom(b"duplicate_bag")),
        3 => {
            opts.push(type_atom(b"set"));
            opts.push(type_atom(b"bag"));
        }
        4 => {
            opts.push(type_atom(b"bag"));
            opts.push(type_atom(b"set"));
        }
        5 => {
            opts.push(type_atom(b"duplicate_bag"));
            opts.push(type_atom(b"bag"));
        }
        6 => {
            opts.push(type_atom(b"bag"));
            opts.push(type_atom(b"duplicate_bag"));
        }
        7 => {
            opts.push(type_atom(b"duplicate_bag"));
            opts.push(type_atom(b"set"));
        }
        8 => opts.push(type_atom(b"ordered_set")),
        9 => {
            opts.push(type_atom(b"ordered_set"));
            opts.push(type_atom(b"bag"));
        }
        10 => {
            opts.push(type_atom(b"duplicate_bag"));
            opts.push(type_atom(b"ordered_set"));
        }
        _ => (),
    }
    match g.index(10) {
        0 => opts.push(type_atom(b"private")),
        1 => opts.push(type_atom(b"public")),
        2 => opts.push(type_atom(b"protected")),
        3 => {
            opts.push(type_atom(b"private"));
            opts.push(type_atom(b"public"));
        }
        4 => {
            opts.push(type_atom(b"public"));
            opts.push(type_atom(b"private"));
        }
        5 => {
            opts.push(type_atom(b"private"));
            opts.push(type_atom(b"protected"));
        }
        6 => {
            opts.push(type_atom(b"public"));
            opts.push(type_atom(b"protected"));
        }
        _ => (),
    }
    match g.index(10) {
        0..=2 => (),
        3 => opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(1)])),
        4 | 5 => opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(2)])),
        6 => {
            opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(2)]));
            opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(1)]));
        }
        7 => {
            opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(1)]));
            opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(2)]));
        }
        8 => opts.push(CompareTerm::Tuple(vec![type_atom(b"keypos"), CompareTerm::Int(3)])),
        _ => (),
    }
    if g.bool_with(0.08) {
        opts.push(type_atom(b"compressed"));
    }
    if g.bool_with(0.05) {
        let value = *g.pick(&[&b"true"[..], b"false", b"auto"]);
        opts.push(CompareTerm::Tuple(vec![
            type_atom(b"write_concurrency"),
            type_atom(value),
        ]));
    }
    match g.index(8) {
        0 => {
            let value = *g.pick(&[&b"true"[..], b"false"]);
            opts.push(CompareTerm::Tuple(vec![
                type_atom(b"read_concurrency"),
                type_atom(value),
            ]));
        }
        1 => {
            let value = *g.pick(&[&b"true"[..], b"false"]);
            opts.push(CompareTerm::Tuple(vec![
                type_atom(b"decentralized_counters"),
                type_atom(value),
            ]));
        }
        2 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"heir"),
            CompareTerm::Pid(g.int(1u32..=2)),
            CompareTerm::Ref(0),
        ])),
        _ => (),
    }
    match g.index(18) {
        0 => opts.push(type_atom(b"bad_option")),
        1 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"named_table"),
            type_atom(b"true"),
        ])),
        2 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"named_table"),
            type_atom(b"false"),
        ])),
        3 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"private"),
            type_atom(b"true"),
        ])),
        4 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"public"),
            type_atom(b"x"),
        ])),
        5 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"foo"),
            type_atom(b"true"),
        ])),
        6 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"keypos"),
            CompareTerm::Int(0),
        ])),
        7 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"keypos"),
            CompareTerm::Int(-1),
        ])),
        8 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"keypos"),
            CompareTerm::Float(1.0f64.to_bits()),
        ])),
        9 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"keypos"),
            CompareTerm::Int(1),
            CompareTerm::Int(2),
        ])),
        10 => opts.push(CompareTerm::Int(1)),
        11 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"heir"),
            type_atom(b"notpid"),
        ])),
        12 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"read_concurrency"),
            type_atom(b"bad"),
        ])),
        13 => opts.push(CompareTerm::Tuple(vec![type_atom(b"heir")])),
        14 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"heir"),
            CompareTerm::Int(1),
            type_atom(b"data"),
        ])),
        15 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"decentralized_counters"),
            type_atom(b"bad"),
        ])),
        16 => opts.push(CompareTerm::Tuple(vec![
            type_atom(b"heir"),
            CompareTerm::Pid(1),
            CompareTerm::Int(0),
            type_atom(b"extra"),
        ])),
        _ => (),
    }
    if g.bool_with(0.03) {
        if opts.is_empty() {
            opts.push(type_atom(b"named_table"));
        }
        CompareTerm::List(opts, Box::new(type_atom(b"bad_tail")))
    } else {
        nif_list(opts, CompareTerm::Nil)
    }
}

/// ETF vectors for both directions of the NIF model. Keep the expected bytes
/// independent of the VM serializer, including unused bits and word order.
pub fn nif_etf_vectors() -> [(CompareTerm, &'static [u8]); 6] {
    use CompareTerm::*;
    [
        (BigInt { neg: true, digits: vec![42, 0, 1] }, b"\x83n\x09\x01*\0\0\0\0\0\0\0\x01"),
        (BigInt { neg: false, digits: vec![1, 2, 3] }, b"\x83n\x09\0\x01\0\0\0\x02\0\0\0\x03"),
        (Bitstring { bytes: vec![0xab, 0xc0], bits: 11 }, b"\x83M\0\0\0\x02\x03\xab\xc0"),
        (Fun(0), b"\x83qw\x06erlangw\x04selfa\0"),
        (ExternalPid, b"\x83Xw\rephyra@nohost\0\0\0M\0\0\0\x01\0\0\0\x07"),
        (ExternalRef, b"\x83Z\0\x03w\rephyra@nohost\0\0\0\x07\0\0\0\x01\0\0\0\x02\0\0\0\x03"),
    ]
}

fn gen_nif_args(g: &mut Source, name: &str) -> Vec<BifArg> {
    let int = |value: i64| BifArg::Term(CompareTerm::Int(value));
    let mut args = match name {
        "ets:new/2" => vec![
            BifArg::Term(gen_ets_bif_name(g)),
            BifArg::Term(gen_ets_bif_options(g)),
        ],
        "ets:insert/2" | "ets:insert_new/2" | "ets:delete_object/2" => vec![
            BifArg::Term(gen_ets_bif_table(g)),
            BifArg::Term(gen_ets_bif_entry(g)),
        ],
        "ets:lookup/2" | "ets:member/2" | "ets:take/2" | "ets:delete/2" => vec![
            BifArg::Term(gen_ets_bif_table(g)),
            BifArg::Term(gen_ets_bif_key(g)),
        ],
        "ets:delete/1" => vec![BifArg::Term(gen_ets_bif_table(g))],
        "ets:lookup_element/3" | "ets:lookup_element/4" => vec![
            BifArg::Term(gen_ets_bif_table(g)),
            BifArg::Term(gen_ets_bif_key(g)),
            BifArg::Term(gen_ets_bif_pos(g)),
            BifArg::Term(gen_ets_bif_default(g)),
        ],
        "ets:update_element/3" | "ets:update_element/4" => vec![
            BifArg::Term(gen_ets_bif_table(g)),
            BifArg::Term(gen_ets_bif_key(g)),
            BifArg::Term(gen_ets_bif_spec(g)),
            BifArg::Term(gen_ets_bif_default(g)),
        ],
        "ets:update_counter/3" | "ets:update_counter/4" => vec![
            BifArg::Term(gen_ets_bif_table(g)),
            BifArg::Term(gen_ets_bif_key(g)),
            BifArg::Term(gen_ets_bif_op(g)),
            BifArg::Term(gen_ets_bif_default(g)),
        ],
        "erts_debug:flat_size/1" => vec![BifArg::Term(gen_compare_term(g, 0))],
        "erts_internal:cmp_term/2" => {
            let a = gen_bif_any(g);
            let b = if g.bool_with(0.2) {
                a.clone()
            } else {
                gen_bif_any(g)
            };
            vec![a, b]
        }
        "os:getenv/1" => {
            let mut key: Vec<_> = "EPHYRA_ENV_CHECK"
                .bytes()
                .map(|b| CompareTerm::Int(b.into()))
                .collect();
            match g.index(8) {
                0 => key.clear(),
                1 => key.push(type_atom(b"bad")),
                2 => key.push(CompareTerm::Int(0xd800)),
                3 => key.push(CompareTerm::Int(0x100)),
                4 | 5 => {
                    key.push(CompareTerm::Int(*g.pick(&[0, 61])));
                    key.push(CompareTerm::Int(88));
                }
                _ => (),
            }
            vec![BifArg::Term(nif_list(key, gen_nif_tail(g)))]
        }
        name if name.starts_with("unicode:") => {
            use CompareTerm::{Binary, Int, Nil};
            let prefix = Int(g.int(0i64..=127));
            let data = match g.index(12) {
                0 => Nil,
                1 => Binary("café".as_bytes().to_vec()),
                2 | 3 => {
                    // Keep the malformed sequence in its own binary so the
                    // model can preserve the unconverted remainder exactly.
                    let bytes: &[u8] = *g.pick(&[
                        &b"\xc3"[..],
                        b"\xe2",
                        b"\xe2\x82",
                        b"\xf0",
                        b"\xf0\x9f",
                        b"\xf0\x9f\x8c",
                        b"\xe0\x80\x80",
                        b"\xf0\x80\x80\x80",
                        b"\xe2(\xa1",
                        b"\xf0\x9f(\x80",
                    ]);
                    let tail = match g.index(4) {
                        0 => Nil,
                        1 => Binary(vec![]),
                        2 => nif_list(vec![Nil, Binary(vec![])], Nil),
                        _ => Int(65),
                    };
                    nif_list(vec![prefix, Binary(bytes.to_vec()), tail], Nil)
                }
                4 => Binary(b"a\0".repeat(g.int(33usize..=70))),
                5 => nif_list(
                    vec![prefix, Binary(b"a\0".to_vec())],
                    type_atom(b"improper"),
                ),
                _ => {
                    let c = *g.pick(&[
                        -1,
                        255,
                        256,
                        0xd7ff,
                        0xd800,
                        0xdfff,
                        0xe000,
                        0x10ffff,
                        0x110000,
                        i64::MAX,
                        i64::MIN,
                    ]);
                    nif_list(vec![prefix, Int(c), Int(66)], Nil)
                }
            };
            // AtomVM supports only latin1/UTF-8; UTF-16/32 tuples exercise
            // documented encoding validation rather than conversion support.
            let encoding = |g: &mut Source| match g.index(8) {
                0 => type_atom(b"latin1"),
                1..=4 => type_atom(*g.pick(&[&b"utf8"[..], b"unicode"])),
                5..=6 => CompareTerm::Tuple(vec![
                    type_atom(*g.pick(&[&b"utf16"[..], b"utf32"])),
                    type_atom(*g.pick(&[&b"big"[..], b"little"])),
                ]),
                _ => type_atom(b"invalid"),
            };
            vec![
                BifArg::Term(data),
                BifArg::Term(encoding(g)),
                BifArg::Term(encoding(g)),
            ]
        }
        "erlang:binary_to_term/1" | "erlang:binary_to_term/2" => {
            let mut bytes = match g.index(9) {
                0 => vec![131, 97, g.int(0u8..=255)],
                1 => vec![131, 119, 4, b't', b'r', b'u', b'e'],
                4 => vec![131, 116, 0, 0, 0, 2, 97, 1, 97, 2, 97, 1, 97, 3],
                // COMPRESSED containing SMALL_INTEGER_EXT 42 (unsupported).
                5 => vec![131, 80, 0, 0, 0, 2, 120, 156, 75, 212, 2, 0, 0, 238, 0, 140],
                6.. => {
                    let bytes = g.pick(&nif_etf_vectors()).1.to_vec();
                    // Avoid dependence on which node and function atoms are already interned.
                    let opts = if g.bool_with(0.5) { vec![type_atom(b"used")] } else { vec![] };
                    return vec![BifArg::Term(CompareTerm::Binary(bytes)), BifArg::Term(nif_list(opts, CompareTerm::Nil))]
                        .into_iter().take(bif_arity(name)).collect();
                }
                mode => {
                    let bits = if mode == 2 {
                        draw_finite_float_bits(g)
                    } else {
                        draw_u64(g) | f64::INFINITY.to_bits()
                    };
                    let mut buf = vec![131, 70];
                    buf.extend_from_slice(&bits.to_be_bytes());
                    buf
                }
            };
            if g.bool_with(0.2) {
                bytes.truncate(g.int(0usize..bytes.len()));
            } else if g.bool_with(0.5) {
                bytes.push(42);
            }
            let count = g.int(0usize..=4);
            let opts = (0..count)
                .map(|_| match g.index(8) {
                    0 => type_atom(b"unknown"),
                    1 => CompareTerm::Tuple(vec![type_atom(b"safe"), type_atom(b"false")]),
                    2..=4 => type_atom(b"safe"),
                    _ => type_atom(b"used"),
                })
                .collect();
            vec![
                BifArg::Term(CompareTerm::Binary(bytes)),
                BifArg::Term(nif_list(opts, gen_nif_tail(g))),
            ]
        }
        "erlang:term_to_binary/1" | "erlang:term_to_binary/2" => {
            let item = match g.index(6) {
                0 => CompareTerm::Int(g.int(-512i64..=512)),
                1 => CompareTerm::Binary(gen_nif_text(g)),
                2 => gen_bif_float(g),
                _ => g.pick(&nif_etf_vectors()).0.clone(),
            };
            let opt = match g.index(4) {
                0 => type_atom(b"deterministic"),
                1 => type_atom(b"compressed"),
                mode => CompareTerm::Tuple(vec![
                    type_atom(if mode == 2 {
                        b"compressed"
                    } else {
                        b"minor_version"
                    }),
                    CompareTerm::Int(g.int(-1i64..=10)),
                ]),
            };
            vec![
                BifArg::Term(item),
                BifArg::Term(nif_list(vec![opt], gen_nif_tail(g))),
            ]
        }
        name if name.starts_with("math:") => (0..bif_arity(name))
            .map(|_| match g.index(5) {
                0 => gen_bif_any(g),
                1 => int(*g.pick(&[-1000, -2, -1, 0, 1, 2, 1000, 1024])),
                2 => {
                    let x = *g.pick(&[-1.5_f64, -0.5, -0.0, 0.0, 0.5, 1.5]);
                    BifArg::Term(CompareTerm::Float(x.to_bits()))
                }
                _ => gen_bif_number(g),
            })
            .collect(),
        "maps:from_keys/2" => {
            let count = g.int(0usize..=6);
            let mut keys: Vec<_> = (0..count).map(|_| gen_compare_term(g, 1)).collect();
            if !keys.is_empty() && g.bool_with(0.5) {
                keys.push(keys[0].clone());
            }
            vec![
                BifArg::Term(nif_list(keys, gen_nif_tail(g))),
                BifArg::Term(gen_compare_term(g, 1)),
            ]
        }
        "maps:next/1" => {
            let CompareTerm::Map(entries) = gen_compare_map(g, 0) else {
                unreachable!()
            };
            let size = entries.len() as i64;
            let iterator = match g.index(8) {
                0 => type_atom(b"none"),
                1 => CompareTerm::Tuple(vec![
                    gen_compare_leaf(g),
                    gen_compare_term(g, 1),
                    type_atom(b"none"),
                ]),
                mode => {
                    let pos = match mode {
                        2 => CompareTerm::Int(*g.pick(&[-1, size + 1, 1 << 32])),
                        3 => nif_list(
                            entries.iter().rev().map(|(k, _)| k.clone()).collect(),
                            CompareTerm::Nil,
                        ),
                        4 => nif_list(vec![type_atom(b"missing")], CompareTerm::Nil),
                        5 if !entries.is_empty() => {
                            nif_list(vec![entries[0].0.clone()], type_atom(b"bad"))
                        }
                        _ => CompareTerm::Int(g.int(0i64..=size)),
                    };
                    nif_list(vec![pos], CompareTerm::Map(entries))
                }
            };
            vec![BifArg::Term(iterator)]
        }
        "atomvm:add_avm_pack_binary/2" | "atomvm:add_avm_pack_file/2" => {
            let pack = if name == "atomvm:add_avm_pack_binary/2" {
                CompareTerm::Binary(nif_probe_pack(false))
            } else {
                // The runner supplies the temporary file path.
                CompareTerm::Nil
            };
            let id = if g.bool_with(0.2) {
                CompareTerm::Int(42)
            } else {
                type_atom(b"pack")
            };
            let opts = nif_list(
                vec![CompareTerm::Tuple(vec![type_atom(b"name"), id])],
                CompareTerm::Nil,
            );
            vec![BifArg::Term(pack), BifArg::Term(opts)]
        }
        "atomvm:close_avm_pack/2" | "atomvm:get_start_beam/1" => {
            vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)]
        }
        "atomvm:read_priv/2" => {
            let app = match g.index(8) {
                0..=5 => BifArg::atom(b"probe"),
                6 => BifArg::atom(b"other"),
                7 => BifArg::Term(CompareTerm::Int(1)),
                _ => BifArg::Term(CompareTerm::Binary(b"probe".to_vec())),
            };
            let char_list = |bytes: &[u8]| {
                CompareTerm::List(
                    bytes
                        .iter()
                        .map(|&b| CompareTerm::Int(b as i64))
                        .collect(),
                    Box::new(CompareTerm::Nil),
                )
            };
            let path = match g.index(12) {
                0..=4 => CompareTerm::Binary(b"data".to_vec()),
                5..=6 => CompareTerm::Binary(b"missing".to_vec()),
                7 => CompareTerm::Binary(vec![]),
                8 => char_list(b"data"),
                9 => CompareTerm::List(
                    vec![
                        CompareTerm::Binary(b"da".to_vec()),
                        CompareTerm::Int(b't' as i64),
                        CompareTerm::Binary(b"a".to_vec()),
                    ],
                    Box::new(CompareTerm::Nil),
                ),
                10 => CompareTerm::Nil,
                11 => CompareTerm::Int(1),
                _ => CompareTerm::Atom(b"data".to_vec()),
            };
            vec![app, BifArg::Term(path)]
        }
        "erlang:module_loaded/1"
        | "erlang:get_module_info/1"
        | "erlang:get_module_info/2"
        | "code:ensure_loaded/1"
        | "code:get_object_code/1" => {
            let module = if g.bool_with(0.8) {
                "ephyra_probe"
            } else {
                "ephyra_missing"
            };
            let key = g.pick(&["module", "attributes", "compile", "exports", "invalid"]);
            vec![
                BifArg::atom(module.as_bytes()),
                BifArg::atom(key.as_bytes()),
            ]
        }
        "code:all_available/0"
        | "code:all_loaded/0"
        | "atomvm:get_creation/0"
        | "erlang:alias/0"
        | "erlang:erase/0"
        | "erlang:get/0"
        | "erlang:localtime/0"
        | "erlang:make_ref/0"
        | "erlang:monotonic_time/0"
        | "erlang:node/0"
        | "erlang:system_time/0"
        | "os:system_time/0"
        | "erlang:loaded/0"
        | "erlang:garbage_collect/0"
        | "erlang:group_leader/0"
        | "erlang:processes/0"
        | "erlang:timestamp/0"
        | "erlang:universaltime/0" => vec![],
        "code_server:code_chunk/1" => vec![match g.index(8) {
            0..=4 => BifArg::atom(*g.pick(&[&b"loaded"[..], b"ephyra_loaded", b"missing"])),
            5 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
            6 => BifArg::Term(CompareTerm::Nil),
            _ => BifArg::Term(CompareTerm::Binary(b"loaded".to_vec())),
        }],
        "code:load_abs/1" => vec![match g.index(16) {
            0..=7 => {
                let kind = match g.index(8) {
                    0..=4 => LoadAbsFixtureKind::Valid,
                    5..=6 => LoadAbsFixtureKind::Invalid,
                    _ => LoadAbsFixtureKind::Missing,
                };
                let module = *g.pick(&[
                    &b"load_abs_mod"[..],
                    b"load_abs_other",
                    b"load_abs_third",
                ]);
                let path = load_abs_fixture_path(kind, module)
                    .into_iter()
                    .map(|byte| CompareTerm::Int(byte as i64))
                    .collect();
                BifArg::Term(nif_list(path, CompareTerm::Nil))
            }
            8 => BifArg::Term(CompareTerm::Nil),
            9 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=300))),
            10 => BifArg::Term(CompareTerm::Binary(b"load_abs_mod".to_vec())),
            11 => BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
            12 => BifArg::Term(CompareTerm::Atom(b"load_abs_mod".to_vec())),
            13 => BifArg::Term(CompareTerm::List(
                vec![CompareTerm::Int(300)],
                Box::new(CompareTerm::Nil),
            )),
            14 => BifArg::Term(CompareTerm::List(
                vec![CompareTerm::Atom(b"a".to_vec())],
                Box::new(CompareTerm::Nil),
            )),
            _ => BifArg::Term(CompareTerm::List(
                vec![CompareTerm::Int(108)],
                Box::new(CompareTerm::Int(1)),
            )),
        }],
        "code_server:is_loaded/1" => vec![match g.index(8) {
            0..=4 => BifArg::atom(*g.pick(&[
                &b"loaded"[..],
                b"ephyra_loaded",
                b"ephyra_probe",
                b"is_loaded_mod",
                b"missing",
            ])),
            5 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
            6 => BifArg::Term(CompareTerm::Nil),
            _ => BifArg::Term(CompareTerm::Binary(b"loaded".to_vec())),
        }],
        "code_server:atom_resolver/2"
        | "code_server:import_resolver/2"
        | "code_server:literal_resolver/2"
        | "code_server:type_resolver/2" => {
            let module = match g.index(8) {
                0..=4 => BifArg::atom(*g.pick(&[&b"loaded"[..], b"ephyra_loaded", b"missing"])),
                5 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                6 => BifArg::Term(CompareTerm::Nil),
                _ => BifArg::Term(CompareTerm::Binary(b"loaded".to_vec())),
            };
            let index = match g.index(16) {
                0..=4 => int(g.int(-2i64..=8)),
                5 => int(1i64 << 32),
                6 => int((1i64 << 32) + 1),
                7 => int(i64::MAX),
                8 => int(i64::MIN),
                9 => int((1i64 << 59) - 1),
                10 => int(1i64 << 59),
                11 => BifArg::Big(Big::power_of_two(64, 0)),
                12 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                13 => BifArg::Term(CompareTerm::Nil),
                14 => BifArg::Term(CompareTerm::Atom(b"index_atom".to_vec())),
                _ => BifArg::Term(CompareTerm::Binary(vec![0])),
            };
            vec![module, index]
        }
        "code_server:record_resolver/2" => {
            let arg = |g: &mut Source, atoms: &[&[u8]]| match g.index(8) {
                0..=4 => BifArg::atom(*g.pick(atoms)),
                5 => int(g.int(-2i64..=2)),
                6 => BifArg::Term(CompareTerm::Nil),
                _ => BifArg::Term(CompareTerm::Binary(atoms[0].to_vec())),
            };
            vec![arg(g, &[b"loaded", b"ephyra_loaded", b"missing"]), arg(g, &[b"pair", b"missing"])]
        }
        "code_server:resume/2" => {
            let pid = match g.index(8) {
                0..=4 => CompareTerm::Pid(1),
                5 => CompareTerm::Pid(2),
                6 => CompareTerm::Pid(0),
                7 => CompareTerm::Port(1),
                _ => CompareTerm::Int(g.int(-1i64..=2)),
            };
            let result = match g.index(6) {
                0..=3 => type_atom(b"ok"),
                4 => type_atom(b"undef"),
                5 => type_atom(b"resume_error"),
                _ => CompareTerm::Nil,
            };
            vec![BifArg::Term(pid), BifArg::Term(result)]
        }
        "code_server:set_native_code/3" => {
            let module = match g.index(8) {
                0..=4 => BifArg::atom(*g.pick(&[&b"loaded"[..], b"ephyra_loaded", b"missing"])),
                5 => BifArg::atom(b"set_native_mod"),
                6 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                7 => BifArg::Term(CompareTerm::Nil),
                _ => BifArg::Term(CompareTerm::Binary(b"loaded".to_vec())),
            };
            let labels = match g.index(12) {
                0..=4 => int(g.int(-2i64..=4)),
                5 => int(1),
                6 => int(0),
                7 => int(0xFFFF_FFFF),
                8 => int(1i64 << 32),
                9 => int(1i64 << 59),
                10 => BifArg::Big(Big::power_of_two(64, 0)),
                _ => BifArg::Term(CompareTerm::Atom(b"labels".to_vec())),
            };
            let stream = match g.index(8) {
                0..=4 => BifArg::JitStream(g.int(1u16..=64)),
                5 => BifArg::Term(CompareTerm::Nil),
                6 => int(0),
                _ => BifArg::Term(CompareTerm::Atom(b"stream".to_vec())),
            };
            vec![module, labels, stream]
        }
        "erlang:setnode/2" => {
            let node = match g.index(8) {
                0..=4 => BifArg::atom(*g.pick(&[
                    &b"test@test_node"[..],
                    b"other@host",
                    b"nonode@nohost",
                ])),
                5 => BifArg::Term(CompareTerm::Int(g.int(-1i64..=1))),
                6 => BifArg::Term(CompareTerm::Nil),
                _ => BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
            };
            let creation = match g.index(16) {
                0..=4 => int(g.int(-2i64..=100)),
                5 => int(0),
                6 => int(42),
                7 => int(u32::MAX as i64),
                8 => int(1i64 << 32),
                9 => int(-1),
                10 => int((1i64 << 59) - 1),
                11 => int(i64::MAX),
                12 => int(i64::MIN),
                13 => BifArg::Big(Big::power_of_two(64, 0)),
                14 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                _ => BifArg::Term(CompareTerm::Nil),
            };
            vec![node, creation]
        }
        "erlang:node/1" => vec![BifArg::Term(match g.index(8) {
            0 => CompareTerm::Pid(1),
            1 => CompareTerm::Pid(2),
            2 => CompareTerm::Port(1),
            3 => CompareTerm::Ref(100),
            4 => CompareTerm::Pid(g.int(0u32..=0x0FFF_FFFF)),
            5 => CompareTerm::Port(g.int(0u32..=0x0FFF_FFFF)),
            6 => CompareTerm::Ref(draw_u64(g)),
            _ => CompareTerm::Int(g.int(0i64..=2)),
        })],
        "erlang:put/2" => vec![
            BifArg::Term(gen_dict_bif_key(g)),
            BifArg::Term(gen_compare_term(g, 1)),
        ],
        "erlang:erase/1" => vec![BifArg::Term(gen_dict_bif_key(g))],
        "erlang:monotonic_time/1" | "erlang:system_time/1" | "os:system_time/1" => {
            let units = [
                b"second".as_slice(),
                b"millisecond",
                b"microsecond",
                b"nanosecond",
                b"native",
                b"perf_counter",
            ];
            let unit = match g.index(12) {
                0..=6 => BifArg::Term(type_atom(g.pick(&units))),
                7 => BifArg::atom(b"minute"),
                8 => int(*g.pick(&[
                    1i64,
                    2,
                    3,
                    10,
                    1000,
                    1_000_000,
                    1_000_000_000,
                    1_500_000_000,
                ])),
                9 => int(match g.index(4) {
                    0 => 0,
                    1 => -1,
                    2 => -1000,
                    _ => i64::MIN,
                }),
                10 => BifArg::Big(Big::power_of_two(64, 0)),
                _ => BifArg::Term(match g.index(3) {
                    0 => CompareTerm::Float(1.5f64.to_bits()),
                    1 => CompareTerm::Tuple(vec![]),
                    _ => CompareTerm::Binary(b"second".to_vec()),
                }),
            };
            vec![unit]
        }
        "zlib:compress/1" => {
            let input = match g.index(12) {
                0 => CompareTerm::Binary(vec![]),
                1 => CompareTerm::Nil,
                2 => CompareTerm::Binary(b"hello".to_vec()),
                3 => CompareTerm::List(
                    vec![CompareTerm::Binary(b"hello".to_vec())],
                    Box::new(CompareTerm::Nil),
                ),
                4 => CompareTerm::List(
                    vec![
                        CompareTerm::Int(104),
                        CompareTerm::Binary(b"ell".to_vec()),
                        CompareTerm::List(
                            vec![CompareTerm::Int(111)],
                            Box::new(CompareTerm::Nil),
                        ),
                    ],
                    Box::new(CompareTerm::Nil),
                ),
                5 => CompareTerm::Binary(vec![b'a'; 100]),
                6 => CompareTerm::List(
                    vec![
                        CompareTerm::Binary(vec![b'a'; 50]),
                        CompareTerm::Binary(vec![b'a'; 50]),
                    ],
                    Box::new(CompareTerm::Nil),
                ),
                7 => CompareTerm::List(
                    vec![CompareTerm::Int(256)],
                    Box::new(CompareTerm::Nil),
                ),
                8 => CompareTerm::List(
                    vec![CompareTerm::Atom(b"x".to_vec())],
                    Box::new(CompareTerm::Nil),
                ),
                9 => CompareTerm::Int(1),
                10 => CompareTerm::Atom(b"x".to_vec()),
                _ => CompareTerm::Tuple(vec![]),
            };
            vec![BifArg::Term(input)]
        }
        "erlang:localtime/1" => {
            let bytes: &[u8] = *g.pick(&[
                &b"UTC"[..],
                b"UTC0",
                b"UTC+5",
                b"UTC-5:30",
                b"JST-9",
                b"EST5EDT,M3.2.0/2,M11.1.0/2",
                b"not a timezone",
                b"UTC+bad",
                b"UTC\0ignored",
                b"UTC+5\0UTC-9",
                b"\0UTC",
                b"",
            ]);
            let text = bytes
                .iter()
                .map(|byte| CompareTerm::Int((*byte).into()))
                .collect();
            let arg = match g.index(12) {
                0..=2 => nif_list(text, CompareTerm::Nil),
                3..=4 => CompareTerm::Binary(bytes.to_vec()),
                5 => CompareTerm::Nil,
                6 => CompareTerm::Binary(vec![]),
                7 => nif_list(vec![CompareTerm::Int(256)], CompareTerm::Nil),
                8 => nif_list(vec![CompareTerm::Int(-1)], CompareTerm::Nil),
                9 => type_atom(b"utc"),
                10 => nif_list(vec![CompareTerm::Int(85)], type_atom(b"improper")),
                _ => CompareTerm::Int(1),
            };
            vec![BifArg::Term(arg)]
        }
        "erlang:display_string/1" | "erlang:display_string/2" => {
            let device = if g.bool_with(0.1) {
                type_atom(b"bad")
            } else if g.bool_with(0.5) {
                type_atom(b"stdout")
            } else {
                type_atom(b"stderr")
            };
            let string = match g.index(10) {
                0..=3 => CompareTerm::Binary(vec![]),
                4 => CompareTerm::Binary(vec![b'a']),
                5..=6 => CompareTerm::Nil,
                7 => nif_list(vec![CompareTerm::Int(65)], CompareTerm::Nil),
                8 => nif_list(vec![CompareTerm::Int(256)], CompareTerm::Nil),
                9 => nif_list(vec![CompareTerm::Int(-1)], CompareTerm::Nil),
                _ if g.bool_with(0.5) => type_atom(b"bad"),
                _ => CompareTerm::Int(g.int(0i64..=2)),
            };
            if bif_arity(name) == 1 {
                vec![BifArg::Term(string)]
            } else {
                vec![BifArg::Term(device), BifArg::Term(string)]
            }
        }
        "erlang:monitor/2" | "erlang:monitor/3" => {
            let kind = if g.bool_with(0.5) {
                BifArg::atom(b"process")
            } else {
                BifArg::atom(b"port")
            };
            let target = match g.index(5) {
                0 => CompareTerm::Pid(1),
                1 => CompareTerm::Pid(2),
                2 => CompareTerm::Port(2),
                3 => type_atom(b"first"),
                _ => CompareTerm::Nil,
            };
            let mode = *g.pick(&["demonitor", "reply_demonitor", "explicit_unalias", "bad"]);
            let option = CompareTerm::Tuple(vec![type_atom(b"alias"), type_atom(mode.as_bytes())]);
            vec![
                kind,
                BifArg::Term(target),
                BifArg::Term(nif_list(vec![option], CompareTerm::Nil)),
            ]
        }
        "erlang:alias/1" | "erlang:demonitor/2" => {
            // Flush traps are exercised by the links suite, which processes signals.
            let choices = if name == "erlang:alias/1" {
                &["reply", "explicit_unalias", "bad"][..]
            } else {
                &["info", "bad"][..]
            };
            let options = (0..g.index(4))
                .map(|_| type_atom(g.pick(choices).as_bytes()))
                .collect();
            let opts = BifArg::Term(nif_list(options, gen_nif_tail(g)));
            if name == "erlang:alias/1" {
                vec![opts]
            } else {
                vec![BifArg::Term(CompareTerm::Ref(100)), opts]
            }
        }
        "erlang:demonitor/1" | "erlang:unalias/1" => vec![BifArg::Term(if g.bool_with(0.5) {
            CompareTerm::ExternalRef
        } else {
            CompareTerm::Ref(100)
        })],
        "erlang:link/1" | "erlang:unlink/1" | "erlang:send/2" | "erlang:!/2" => {
            let target = match g.index(7) {
                0 => CompareTerm::Pid(1),
                1 => CompareTerm::Pid(2),
                2 => CompareTerm::Port(2),
                3 => CompareTerm::Ref(100),
                4 => type_atom(b"first"),
                5 => CompareTerm::Tuple(vec![type_atom(b"first"), type_atom(b"nonode@nohost")]),
                _ => CompareTerm::Tuple(vec![CompareTerm::Pid(1), type_atom(b"nonode@nohost")]),
            };
            vec![BifArg::Term(target), int(g.int(-100i64..=100))]
        }
        "erlang:register/2" | "erlang:unregister/1" | "erlang:whereis/1" => {
            let key = match g.index(8) {
                0 => gen_compare_atom(g),
                1 => type_atom(b"undefined"),
                2..=4 => type_atom(b"first"),
                _ => type_atom(b"second"),
            };
            let mut args = vec![BifArg::Term(key)];
            if name == "erlang:register/2" {
                args.push(BifArg::Term(match g.index(8) {
                    0 => CompareTerm::Pid(2),
                    1 => CompareTerm::Port(2),
                    2 => CompareTerm::Nil,
                    _ => CompareTerm::Pid(1),
                }));
            }
            args
        }
        "erlang:process_flag/2" => vec![
            BifArg::atom(if g.bool_with(0.8) {
                b"trap_exit"
            } else {
                b"bad"
            }),
            BifArg::atom(g.pick(&[&b"true"[..], b"false", b"invalid"])),
        ],
        "erlang:process_flag/3" => {
            let pid = match g.index(8) {
                0..=3 => CompareTerm::Pid(1),
                4..=5 => CompareTerm::Pid(2),
                6 => CompareTerm::Pid(0),
                7 => CompareTerm::Port(1),
                _ => CompareTerm::Int(g.int(-1i64..=2)),
            };
            let flag = match g.index(8) {
                0..=3 => BifArg::atom(b"trap_exit"),
                4..=5 => BifArg::atom(b"trace_calls"),
                6 => BifArg::atom(b"bad"),
                _ => BifArg::Term(CompareTerm::Int(1)),
            };
            let value = match g.index(6) {
                0..=2 => BifArg::atom(b"true"),
                3 => BifArg::atom(b"false"),
                4 => BifArg::atom(b"invalid"),
                _ => BifArg::Term(CompareTerm::Nil),
            };
            vec![BifArg::Term(pid), flag, value]
        }
        "erlang:group_leader/2" => (0..2)
            .map(|_| BifArg::Term(match g.index(5) {
                0 => CompareTerm::ExternalPid,
                1 => CompareTerm::Pid(0),
                2 => CompareTerm::Pid(2),
                _ => CompareTerm::Pid(1),
            }))
            .collect(),
        "erlang:function_exported/3" | "erlang:is_builtin/3" => {
            let mfa = if g.bool_with(0.5) {
                g.pick(registered_bif_names()).as_str()
            } else {
                *g.pick(&NIF_NAMES)
            };
            let (module, rest) = mfa.split_once(':').unwrap();
            let (function, _) = rest.rsplit_once('/').unwrap();
            let mut args = vec![
                BifArg::atom(module.as_bytes()),
                BifArg::atom(function.as_bytes()),
                int(bif_arity(mfa) as i64),
            ];
            match g.index(8) {
                0 => args[1] = BifArg::atom(format!("{rest}\0suffix").as_bytes()),
                1 => args[2] = int(*g.pick(&[-1, 255, 256, i64::MAX])),
                2 => args[1] = int(1),
                3 => args[2] = BifArg::atom(b"invalid"),
                _ => (),
            }
            args
        }
        "erlang:garbage_collect/1" | "erlang:is_process_alive/1" | "erlang:process_info/2" => {
            let target = match g.index(6) {
                0 => gen_bif_any(g),
                1 => BifArg::Term(CompareTerm::Port(1)),
                2 => BifArg::Term(CompareTerm::Pid(2)),
                _ => BifArg::Term(CompareTerm::Pid(1)),
            };
            let mut args = vec![target];
            if name == "erlang:process_info/2" {
                // message_queue_len needs a running scheduler to reply.
                let keys = [
                    "links",
                    "monitored_by",
                    "registered_name",
                    "trap_exit",
                    "current_stacktrace",
                    "invalid",
                ];
                args.push(BifArg::Term(if g.bool_with(0.5) {
                    type_atom(g.pick(&keys).as_bytes())
                } else {
                    gen_nif_options(g, &keys)
                }));
            }
            args
        }
        "erlang:system_flag/2" => {
            let key = match g.index(6) {
                0..=3 => BifArg::atom(b"schedulers_online"),
                4 => BifArg::atom(b"no_such_flag"),
                5 => int(1),
                _ => BifArg::Term(CompareTerm::Nil),
            };
            let processors = online_processors() as i64;
            let value = match g.index(8) {
                0..=1 => int(1),
                2 => int(processors),
                3 => int(0),
                4 => int(-1),
                5 => int(processors + 1),
                6 => int(2),
                _ => BifArg::atom(b"bad"),
            };
            vec![key, value]
        }
        "erlang:system_info/1" => {
            let keys = [
                "process_count",
                "port_count",
                "atom_count",
                "wordsize",
                "machine",
                "avm_floatsize",
                "system_architecture",
                "atomvm_version",
                "system_version",
                "otp_release",
                "break_ignored",
                "schedulers",
                "schedulers_online",
                "emu_flavor",
                "no_such_key",
            ];
            vec![BifArg::atom(g.pick(&keys).as_bytes())]
        }
        "erlang:make_fun/3" => {
            let arity = if g.bool_with(0.8) {
                int(*g.pick(&[-1, 0, 1, 254, 255, 256, 1 << 32]))
            } else {
                gen_bif_any(g)
            };
            vec![
                BifArg::Term(gen_compare_atom(g)),
                BifArg::Term(gen_compare_atom(g)),
                arity,
            ]
        }
        "erlang:fun_info/2" | "erlang:fun_to_list/1" => {
            let key = *g.pick(&[
                &b"module"[..],
                b"name",
                b"arity",
                b"type",
                b"env",
                b"invalid",
            ]);
            vec![BifArg::Fun(g.int(0u8..=255)), BifArg::atom(key)]
        }
        "erlang:error/1" | "erlang:error/2" | "erlang:error/3" | "erlang:exit/1"
        | "erlang:throw/1" => (0..bif_arity(name)).map(|_| gen_bif_any(g)).collect(),
        "erlang:raise/3" => {
            let class = g.pick(&["error", "exit", "throw", "invalid"]);
            let mut frames = Vec::new();
            for _ in 0..g.int(0usize..=4) {
                let mut frame = vec![type_atom(b"m"), type_atom(b"f"), gen_compare_leaf(g)];
                match g.index(12) {
                    0 => frame.truncate(2),
                    1 => frame[1] = CompareTerm::Int(1),
                    2 => frame.push(type_atom(b"invalid")),
                    3 | 4 => frame.push(CompareTerm::Nil),
                    5 => {
                        frame.truncate(2);
                        frame[0] = CompareTerm::Fun(g.int(0u8..=4));
                    }
                    6 => frame[0] = CompareTerm::Fun(g.int(0u8..=4)),
                    7 => {
                        frame.push(CompareTerm::Nil);
                        frame[0] = CompareTerm::Fun(g.int(0u8..=4));
                    }
                    _ => (),
                }
                frames.push(CompareTerm::Tuple(frame));
            }
            vec![
                BifArg::atom(class.as_bytes()),
                gen_bif_any(g),
                BifArg::Term(nif_list(frames, gen_nif_tail(g))),
            ]
        }
        "erlang:nif_error/1" => vec![if g.bool_with(0.2) {
            BifArg::atom(b"undefined")
        } else {
            gen_bif_any(g)
        }],
        "erlang:pid_to_list/1" => vec![BifArg::Term(CompareTerm::Pid(g.int(0u32..=0x0FFF_FFFF)))],
        "erlang:open_port/2" => {
            let name = match g.index(12) {
                0..=4 => {
                    let drivers: [&[u8]; 6] = [b"echo", b"console", b"socket", b"unknown", b"", b"ec\0ho"];
                    let driver = (*g.pick(&drivers)).to_vec();
                    CompareTerm::Tuple(vec![type_atom(b"spawn"), CompareTerm::Binary(driver)])
                }
                5..=6 => {
                    let drivers: [&[u8]; 3] = [b"echo", b"console", b"socket"];
                    let driver = *g.pick(&drivers);
                    let bytes = driver.iter().map(|&b| CompareTerm::Int(b as i64)).collect();
                    CompareTerm::Tuple(vec![
                        type_atom(b"spawn"),
                        nif_list(bytes, gen_nif_tail(g)),
                    ])
                }
                7 => CompareTerm::Tuple(vec![
                    CompareTerm::Int(1),
                    CompareTerm::Binary(b"echo".to_vec()),
                ]),
                8 => CompareTerm::Tuple(vec![type_atom(b"spawn")]),
                9 => CompareTerm::Tuple(vec![type_atom(b"spawn"), type_atom(b"echo")]),
                10 => {
                    let bad = if g.bool_with(0.5) {
                        vec![CompareTerm::Int(256)]
                    } else {
                        vec![CompareTerm::Int(101), CompareTerm::Int(-1)]
                    };
                    CompareTerm::Tuple(vec![type_atom(b"spawn"), nif_list(bad, CompareTerm::Nil)])
                }
                _ => CompareTerm::Int(1),
            };
            let opts = match g.index(10) {
                0..=4 => CompareTerm::Nil,
                5 => nif_list(vec![type_atom(b"binary")], CompareTerm::Nil),
                6 => CompareTerm::Map(vec![]),
                7 => CompareTerm::Map(vec![(type_atom(b"foo"), CompareTerm::Int(1))]),
                8 => CompareTerm::Bitstring {
                    bytes: vec![0xaa],
                    bits: 3,
                },
                _ => type_atom(b"bad"),
            };
            vec![BifArg::Term(name), BifArg::Term(opts)]
        }
        "erlang:port_to_list/1" => vec![BifArg::Term(CompareTerm::Port(g.int(0u32..=0x0FFF_FFFF)))],
        "erlang:ref_to_list/1" => vec![BifArg::Term(CompareTerm::Ref(draw_u64(g)))],
        "erlang:binary_to_atom/1" | "erlang:binary_to_existing_atom/1" => gen_bif_args(g, name),
        "erlang:integer_to_binary/1"
        | "erlang:integer_to_binary/2"
        | "erlang:integer_to_list/1"
        | "erlang:integer_to_list/2"
        | "erlang:binary_to_integer/1"
        | "erlang:binary_to_integer/2"
        | "erlang:list_to_integer/1"
        | "erlang:list_to_integer/2" => {
            let base = if bif_arity(name) == 1 {
                10
            } else if g.bool_with(0.5) {
                *g.pick(&[-1, 1, 2, 10, 16, 36, 37, 258, 1 << 32])
            } else {
                g.int(2i64..=36)
            };
            let number = gen_bif_big(g);
            let arg = if name.starts_with("erlang:integer_") {
                BifArg::int(number)
            } else {
                let mut bytes = number
                    .to_string_in_base(base.clamp(2, 36) as u32)
                    .into_bytes();
                match g.index(9) {
                    0 => bytes.clear(),
                    1 => bytes.push(0),
                    2 => bytes.insert(0, b'+'),
                    3 => bytes.make_ascii_lowercase(),
                    4 => bytes.insert(usize::from(number.neg), b'0'),
                    5 => bytes.push(b'!'),
                    _ => {}
                }
                gen_number_text(g, name, bytes)
            };
            vec![arg, int(base)]
        }
        "erlang:binary_to_float/1" | "erlang:list_to_float/1" => {
            let bytes = draw_bare_float_bytes(g);
            vec![gen_number_text(g, name, bytes)]
        }
        "erlang:float_to_binary/1"
        | "erlang:float_to_binary/2"
        | "erlang:float_to_list/1"
        | "erlang:float_to_list/2" => {
            let mut opts = Vec::new();
            for _ in 0..g.int(0usize..=3) {
                let option = match g.index(8) {
                    0 => type_atom(b"compact"),
                    5 | 6 => type_atom(b"short"),
                    7 => CompareTerm::Tuple(vec![type_atom(b"decimals")]),
                    1..=3 => {
                        let mode = if g.bool_with(0.5) {
                            type_atom(b"scientific")
                        } else {
                            type_atom(b"decimals")
                        };
                        let precision = *g.pick(&[-1, 0, 1, 3, 20, 249, 250, 253, 254]);
                        CompareTerm::Tuple(vec![mode, CompareTerm::Int(precision)])
                    }
                    _ => type_atom(b"invalid"),
                };
                opts.push(option);
            }
            let number = if opts.contains(&type_atom(b"short")) {
                CompareTerm::Float(g.pick(&[-0.0_f64, 1.5, 0.1, 1000.0, 1.0e20]).to_bits())
            } else {
                gen_bif_float(g)
            };
            vec![
                BifArg::Term(number),
                BifArg::Term(nif_list(opts, gen_nif_tail(g))),
            ]
        }
        "erlang:make_tuple/2" => {
            let item = BifArg::Term(gen_compare_term(g, 0));
            vec![int(gen_nif_count(g)), item]
        }
        "erlang:delete_element/2" => {
            let arity = g.int(0usize..=8);
            let items = (0..arity).map(|_| gen_compare_leaf(g)).collect();
            vec![
                int(gen_nif_count(g)),
                BifArg::Term(CompareTerm::Tuple(items)),
            ]
        }
        "erlang:setelement/3" | "erlang:insert_element/3" => {
            let arity = g.int(0usize..=8);
            let items = (0..arity).map(|_| gen_compare_leaf(g)).collect();
            vec![
                int(gen_nif_count(g)),
                BifArg::Term(CompareTerm::Tuple(items)),
                BifArg::Term(gen_compare_term(g, 0)),
            ]
        }
        "erlang:tuple_to_list/1" | "erlang:list_to_tuple/1" | "lists:reverse/1"
        | "lists:reverse/2" | "erlang:++/2" => {
            let count = g.int(0usize..=8);
            let items = (0..count).map(|_| gen_compare_term(g, 1)).collect();
            let first = if name == "erlang:tuple_to_list/1" {
                CompareTerm::Tuple(items)
            } else {
                nif_list(items, gen_nif_tail(g))
            };
            vec![BifArg::Term(first), BifArg::Term(gen_compare_term(g, 0))]
        }
        "erlang:--/2" | "lists:member/2" => {
            let key = gen_nif_key(g);
            let first = if name == "lists:member/2" {
                key.clone()
            } else {
                nif_list(gen_nif_similar_items(g, &key, 8), gen_nif_tail(g))
            };
            let second = nif_list(gen_nif_similar_items(g, &key, 5), gen_nif_tail(g));
            vec![BifArg::Term(first), BifArg::Term(second)]
        }
        "lists:keyfind/3" | "lists:keymember/3" => {
            let key = gen_nif_key(g);
            let items = gen_nif_similar_items(g, &key, 6)
                .into_iter()
                .map(|item| match g.index(8) {
                    0 => item,
                    1 => CompareTerm::Tuple(vec![]),
                    2 => CompareTerm::Tuple(vec![gen_compare_leaf(g), item]),
                    _ => CompareTerm::Tuple(vec![item, gen_compare_leaf(g)]),
                })
                .collect();
            let index = if g.bool_with(0.8) { g.int(1i64..=2) } else { gen_nif_count(g) };
            vec![
                BifArg::Term(key),
                int(index),
                BifArg::Term(nif_list(items, gen_nif_tail(g))),
            ]
        }
        "lists:flatten/1" => vec![BifArg::Term(gen_nif_deep_list(g))],
        "binary:first/1" | "binary:last/1" | "binary:at/2" | "binary:part/3"
        | "erlang:split_binary/2" | "erlang:binary_to_list/1" | "erlang:bitstring_to_list/1" => {
            let mut bytes = gen_nif_text(g);
            let [pos, len] = gen_nif_range(g, bytes.len());
            let bitstring = matches!(name, "erlang:split_binary/2" | "erlang:bitstring_to_list/1");
            let trailing = if g.bool_with(if bitstring { 0.5 } else { 0.05 }) {
                g.int(1usize..=7)
            } else {
                0
            };
            let first = if trailing == 0 {
                CompareTerm::Binary(bytes)
            } else {
                let bits = bytes.len() * 8 + trailing;
                bytes.push(0xa5);
                CompareTerm::Bitstring { bytes, bits }
            };
            vec![BifArg::Term(first), BifArg::Term(pos), BifArg::Term(len)]
        }
        "binary:longest_common_prefix/1" => {
            let mut text = gen_nif_text(g);
            let count = g.int(0usize..=4);
            let items = (0..count)
                .map(|_| {
                    if !text.is_empty() && g.bool_with(0.4) {
                        let i = g.int(0usize..text.len());
                        text[i] ^= 1;
                    }
                    let len = g.int(0usize..=text.len());
                    CompareTerm::Binary(text[..len].to_vec())
                })
                .collect();
            vec![BifArg::Term(nif_list(items, gen_nif_tail(g)))]
        }
        "binary:match/2" | "binary:match/3" => {
            let text = gen_nif_text(g);
            let count = g.int(0usize..=2);
            let scopes = (0..count)
                .map(|_| {
                    CompareTerm::Tuple(vec![
                        CompareTerm::Atom(b"scope".to_vec()),
                        if g.bool_with(0.95) {
                            CompareTerm::Tuple(gen_nif_range(g, text.len()).to_vec())
                        } else {
                            gen_compare_term(g, 1)
                        },
                    ])
                })
                .collect();
            let options = nif_list(scopes, gen_nif_tail(g));
            vec![
                BifArg::Term(CompareTerm::Binary(text)),
                BifArg::Term(gen_nif_patterns(g)),
                BifArg::Term(options),
            ]
        }
        "binary:split/2" | "binary:split/3" => {
            let text = gen_nif_text(g);
            let count = g.int(0usize..=3);
            let options = (0..count)
                .map(|_| gen_nif_split_option(g, text.len()))
                .collect();
            vec![
                BifArg::Term(CompareTerm::Binary(text)),
                BifArg::Term(gen_nif_patterns(g)),
                BifArg::Term(nif_list(options, gen_nif_tail(g))),
            ]
        }
        "binary:replace/3" | "binary:replace/4" => {
            let text = gen_nif_text(g);
            let replacement = gen_nif_text(g);
            let count = g.int(0usize..=3);
            // Only global is supported by AtomVM. OTP's other replacement
            // options and pattern lists must be rejected with badarg.
            let options = (0..count)
                .map(|_| match g.index(6) {
                    0..=2 => type_atom(b"global"),
                    3 => CompareTerm::Tuple(vec![
                        type_atom(b"scope"),
                        CompareTerm::Tuple(gen_nif_range(g, text.len()).to_vec()),
                    ]),
                    4 => CompareTerm::Tuple(vec![
                        type_atom(b"insert_replaced"),
                        if g.bool() {
                            CompareTerm::Int(g.int(0i64..=replacement.len() as i64))
                        } else {
                            nif_list(vec![CompareTerm::Int(0)], CompareTerm::Nil)
                        },
                    ]),
                    _ => type_atom(b"trim"),
                })
                .collect();
            vec![
                BifArg::Term(CompareTerm::Binary(text)),
                BifArg::Term(gen_nif_patterns(g)),
                BifArg::Term(CompareTerm::Binary(replacement)),
                BifArg::Term(nif_list(options, gen_nif_tail(g))),
            ]
        }
        "console:print/1" | "console:print_err/1" => {
            vec![BifArg::Term(gen_console_print_data(g))]
        }
        "erlang:list_to_bitstring/1" => {
            let term = match g.index(8) {
                0..=5 => gen_nif_iolist(g, 0, true),
                6 => CompareTerm::List(
                    vec![CompareTerm::Atom(b"bad".to_vec())],
                    Box::new(CompareTerm::Nil),
                ),
                7 => CompareTerm::List(
                    vec![CompareTerm::Int(1)],
                    Box::new(CompareTerm::Int(2)),
                ),
                _ => CompareTerm::List(
                    vec![CompareTerm::List(
                        vec![CompareTerm::Int(1)],
                        Box::new(CompareTerm::Bitstring {
                            bytes: vec![0xaa],
                            bits: 3,
                        }),
                    )],
                    Box::new(CompareTerm::Bitstring {
                        bytes: vec![0x55],
                        bits: 5,
                    }),
                ),
            };
            vec![BifArg::Term(term)]
        }
        "binary:list_to_bin/1"
        | "erlang:iolist_size/1"
        | "erlang:iolist_to_binary/1"
        | "erlang:list_to_binary/1"
        | "erlang:crc32/1" => vec![BifArg::Term(gen_nif_iodata(g))],
        "erlang:crc32/2" => vec![int(gen_nif_crc(g)), BifArg::Term(gen_nif_iodata(g))],
        "erlang:crc32_combine/3" => {
            let size = match g.index(4) {
                0 => *g.pick(&[-1i64, 1 << 32, i64::MAX]),
                _ => g.int(0i64..=1000),
            };
            vec![int(gen_nif_crc(g)), int(gen_nif_crc(g)), int(size)]
        }
        "base64:encode/1" | "base64:encode/2" | "base64:encode_to_string/1"
        | "base64:encode_to_string/2" => vec![
            BifArg::Term(gen_nif_iodata(g)),
            BifArg::Term(gen_nif_base64_options(g)),
        ],
        "base64:decode/1" | "base64:decode/2" | "base64:decode_to_string/1"
        | "base64:decode_to_string/2" => vec![
            BifArg::Term(gen_nif_base64(g)),
            BifArg::Term(gen_nif_base64_options(g)),
        ],
        "binary:copy/1" | "binary:copy/2" => {
            // Either small, or a large count of an empty binary or of one that is
            // large enough for the size to overflow
            let (size, count) = if g.bool_with(0.2) {
                let size = if g.bool_with(0.5) { 0 } else { g.int(33usize..=100) };
                (size, *g.pick(&[(1i64 << 59) - 1, 1 << 59]))
            } else {
                (g.int(0usize..=100), g.int(-1i64..=8))
            };
            vec![BifArg::Term(CompareTerm::Binary(draw_bytes(g, size))), int(count)]
        }
        "erlang:atom_to_list/1" | "erlang:atom_to_binary/1" | "erlang:atom_to_binary/2" => {
            // Around the sizes where a binary is not on the heap, as latin1
            // and as UTF-8
            let count = g.int(0usize..=255);
            let mut text = g.pick(&["a", "\u{e9}", "\u{ff}"]).repeat(count);
            if g.bool_with(0.2) {
                text.pop();
                text.push(*g.pick(&['b', '\u{100}', '\u{1f311}']));
            }
            vec![
                BifArg::atom(text.as_bytes()),
                BifArg::atom(g.pick(&[&b"latin1"[..], b"utf8", b"unicode", b"utf16"])),
            ]
        }
        "calendar:system_time_to_universal_time/2" => {
            let time = match g.index(4) {
                0 => g.int(-100_000i64..=100_000),
                1 => *g.pick(&[i64::MIN, i64::MAX, 971_890_963_200, -62_167_219_201]),
                _ => (draw_u64(g) as i64) >> g.int(0u32..=40),
            };
            let units: [&[u8]; 7] = [
                b"second",
                b"millisecond",
                b"microsecond",
                b"nanosecond",
                b"native",
                b"perf_counter",
                b"minute",
            ];
            let unit = match g.index(12) {
                0..=8 => BifArg::atom(g.pick(&units)),
                9 => int(*g.pick(&[
                    1i64,
                    2,
                    3,
                    10,
                    1000,
                    1_000_000,
                    1_000_000_000,
                    1_500_000_000,
                ])),
                10 => int(match g.index(4) {
                    0 => 0,
                    1 => -1,
                    2 => -1000,
                    _ => i64::MIN,
                }),
                11 => BifArg::Big(Big::power_of_two(64, 0)),
                _ => BifArg::Term(match g.index(3) {
                    0 => CompareTerm::Float(1.5f64.to_bits()),
                    1 => CompareTerm::Tuple(vec![]),
                    _ => CompareTerm::Binary(b"second".to_vec()),
                }),
            };
            vec![int(time), unit]
        }
        _ => unreachable!("no arguments for {name}"),
    };
    args.truncate(bif_arity(name));
    args
}

#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn nif_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        if g.bool_with(0.08) {
            // An echo port stays alive until the end of the stream. Monitoring
            // self or a nonexistent process would leave no monitor to remove.
            let mut calls = Vec::new();
            let alias = g.bool_with(0.5);
            if alias {
                calls.push(BifCall::new("erlang:alias/0", vec![]));
            } else {
                calls.push(BifCall::new("erlang:open_port/2", vec![
                    BifArg::Term(CompareTerm::Tuple(vec![type_atom(b"spawn"), CompareTerm::Binary(b"echo".to_vec())])),
                    BifArg::Term(CompareTerm::Nil),
                ]));
                calls.push(BifCall::new("erlang:monitor/2", vec![
                    BifArg::atom(b"port"), BifArg::Term(CompareTerm::Port(2)),
                ]));
            }
            let info = BifArg::Term(nif_list(vec![type_atom(b"info")], CompareTerm::Nil));
            for i in 0..g.int(2usize..=5) {
                calls.push(if alias {
                    BifCall::new("erlang:unalias/1", vec![BifArg::LastRef])
                } else if i == 0 && g.bool_with(0.5) {
                    BifCall::new("erlang:demonitor/1", vec![BifArg::LastRef])
                } else {
                    BifCall::new("erlang:demonitor/2", vec![BifArg::LastRef, info.clone()])
                });
            }
            return BifCase { ref_ticks: g.int(0u64..=u32::MAX as u64), calls };
        }
        let count = g.int(0usize..=16);
        // Draw related calls together so later queries observe earlier changes.
        let process_calls = [
            "erlang:link/1",
            "erlang:unlink/1",
            "erlang:send/2",
            "erlang:!/2",
            "erlang:get/0",
            "erlang:put/2",
            "erlang:erase/0",
            "erlang:erase/1",
            "erlang:alias/0",
            "erlang:alias/1",
            "erlang:unalias/1",
            "erlang:make_ref/0",
            "erlang:monitor/2",
            "erlang:monitor/3",
            "erlang:demonitor/1",
            "erlang:demonitor/2",
            "erlang:register/2",
            "erlang:unregister/1",
            "erlang:whereis/1",
            "erlang:setnode/2",
            "erlang:node/0",
            "erlang:node/1",
            "atomvm:get_creation/0",
            "erlang:process_info/2",
            "erlang:process_flag/2",
            "erlang:process_flag/3",
            "erlang:group_leader/2",
            "erlang:group_leader/0",
        ];
        let ets_calls = [
            "ets:new/2",
            "ets:new/2",
            "ets:new/2",
            "ets:lookup/2",
            "ets:lookup_element/3",
            "ets:lookup_element/4",
            "ets:member/2",
            "ets:insert/2",
            "ets:insert_new/2",
            "ets:take/2",
            "ets:update_element/3",
            "ets:update_element/4",
            "ets:update_counter/3",
            "ets:update_counter/4",
            "ets:delete/1",
            "ets:delete/2",
            "ets:delete_object/2",
        ];
        let module_calls = [
            "atomvm:add_avm_pack_binary/2",
            "atomvm:add_avm_pack_file/2",
            "atomvm:close_avm_pack/2",
            "atomvm:get_start_beam/1",
            "atomvm:read_priv/2",
            "erlang:module_loaded/1",
            "erlang:get_module_info/1",
            "erlang:get_module_info/2",
            "code:ensure_loaded/1",
            "code:get_object_code/1",
            "code:all_available/0",
            "code:all_loaded/0",
            "code_server:is_loaded/1",
            "code_server:resume/2",
            "erlang:loaded/0",
        ];
        // open_port creates a live process id, which the stateful calls do not
        // model, and code:load_binary mutates the module table.
        let nif_names: Vec<&str> = NIF_NAMES
            .iter()
            .copied()
            .filter(|name| {
                !matches!(
                    *name,
                    "erlang:open_port/2" | "code:load_abs/1" | "code:load_binary/3"
                )
            })
            .collect();
        let names = if g.bool_with(0.2) {
            &process_calls[..]
        } else if g.bool_with(0.2) {
            &module_calls[..]
        } else if g.bool_with(0.35) {
            &ets_calls[..]
        } else {
            &nif_names[..]
        };
        let calls = (0..count)
            .map(|_| {
                let name = *g.pick(names);
                let mut args = gen_nif_args(g, name);
                // The wrong type, but not another count for a large binary
                if !args.is_empty() && g.bool_with(0.1) {
                    args[0] = BifArg::Term(CompareTerm::Float(1.5f64.to_bits()));
                }
                if name.starts_with("binary:") || name.starts_with("base64:") {
                    for arg in &mut args {
                        vary_binary(g, arg);
                    }
                }
                BifCall::new(name, args)
            })
            .collect();
        BifCase {
            ref_ticks: 0,
            calls,
        }
    })
    .with_shrink(shrink_bif_case)
}

fn gen_code_load_binary_beam(g: &mut Source) -> CompareTerm {
    let module_names: [&[u8]; 3] = [b"loaded", b"ephyra_loaded", b"beam_mod"];
    match g.index(12) {
        0..=6 => {
            let module = *g.pick(&module_names);
            let long_format = g.bool_with(0.25);
            CompareTerm::Binary(encode_module_beam(&BeamCase {
                atoms: vec![module.to_vec()],
                long_format,
                imports: Vec::new(),
                exports: Vec::new(),
            }))
        }
        7 => CompareTerm::Binary(vec![]),
        8 => CompareTerm::Binary(b"FOR1".to_vec()),
        9 => CompareTerm::Binary(b"FOR1\0\0\0\x04BEAM".to_vec()),
        10 => {
            let valid = encode_module_beam(&BeamCase {
                atoms: vec![b"loaded".to_vec()],
                long_format: false,
                imports: Vec::new(),
                exports: Vec::new(),
            });
            CompareTerm::Binary(valid[..valid.len() / 2].to_vec())
        }
        _ => CompareTerm::Binary(b"not a beam file".to_vec()),
    }
}

#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_load_binary_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 3] = [b"loaded", b"ephyra_loaded", b"beam_mod"];
        let count = g.int(1usize..=4);
        let calls = (0..count)
            .map(|_| {
                let module = match g.index(10) {
                    0..=6 => BifArg::atom(*g.pick(&module_names)),
                    7 => BifArg::Term(CompareTerm::Int(g.int(-1i64..=2))),
                    8 => BifArg::Term(CompareTerm::Nil),
                    9 => BifArg::Term(CompareTerm::Binary(b"loaded".to_vec())),
                    _ => BifArg::Term(CompareTerm::Tuple(vec![])),
                };
                let file = match g.index(6) {
                    0 => CompareTerm::Nil,
                    1 => CompareTerm::Binary(b"loaded.beam".to_vec()),
                    2 => CompareTerm::Atom(b"loaded".to_vec()),
                    3 => CompareTerm::Int(0),
                    4 => CompareTerm::List(
                        vec![CompareTerm::Int(108)],
                        Box::new(CompareTerm::Nil),
                    ),
                    _ => CompareTerm::Tuple(vec![]),
                };
                let binary = match g.index(12) {
                    0..=7 => gen_code_load_binary_beam(g),
                    8 => CompareTerm::Int(1),
                    9 => CompareTerm::Atom(b"binary".to_vec()),
                    10 => CompareTerm::Nil,
                    _ => CompareTerm::Tuple(vec![]),
                };
                let mut beam = BifArg::Term(binary);
                vary_binary(g, &mut beam);
                BifCall::new("code:load_binary/3", vec![module, BifArg::Term(file), beam])
            })
            .collect();
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Paths passed to `code:load_abs/1` with the fixture files prepared by the
/// test harness, covering valid, invalid and missing beam paths and invalid
/// argument lists.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_load_abs_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let modules: [&[u8]; 3] = [
            b"load_abs_mod",
            b"load_abs_other",
            b"load_abs_third",
        ];
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=4) {
            let arg = match g.index(16) {
                0..=7 => {
                    let kind = match g.index(8) {
                        0..=4 => LoadAbsFixtureKind::Valid,
                        5..=6 => LoadAbsFixtureKind::Invalid,
                        _ => LoadAbsFixtureKind::Missing,
                    };
                    let module = *g.pick(&modules);
                    let path = load_abs_fixture_path(kind, module)
                        .into_iter()
                        .map(|byte| CompareTerm::Int(byte as i64))
                        .collect();
                    BifArg::Term(nif_list(path, CompareTerm::Nil))
                }
                8 => BifArg::Term(CompareTerm::Nil),
                9 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=300))),
                10 => BifArg::Term(CompareTerm::Binary(b"load_abs_mod".to_vec())),
                11 => BifArg::Term(CompareTerm::Float(1.5f64.to_bits())),
                12 => BifArg::Term(CompareTerm::Atom(b"load_abs_mod".to_vec())),
                13 => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Int(300)],
                    Box::new(CompareTerm::Nil),
                )),
                14 => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Atom(b"a".to_vec())],
                    Box::new(CompareTerm::Nil),
                )),
                _ => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Int(108)],
                    Box::new(CompareTerm::Int(1)),
                )),
            };
            calls.push(BifCall::new("code:load_abs/1", vec![arg]));
            if g.bool_with(0.4) {
                let module = *g.pick(&modules);
                calls.push(BifCall::new(
                    "erlang:module_loaded/1",
                    vec![BifArg::atom(module)],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// AVM pack binaries passed to `atomvm:add_avm_pack_binary/2`, covering heap,
/// refc, const and invalid binaries and invalid options.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn avm_pack_binary_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let opts = nif_list(
            vec![CompareTerm::Tuple(vec![
                type_atom(b"name"),
                type_atom(b"pack"),
            ])],
            CompareTerm::Nil,
        );
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=4) {
            let pack_arg = match g.index(16) {
                0..=4 => BifArg::Term(CompareTerm::Binary(nif_probe_pack(false))),
                5..=7 => BifArg::Term(CompareTerm::Binary(nif_minimal_avm_pack())),
                8..=9 => BifArg::ConstBinary(nif_probe_pack(false)),
                10 => BifArg::ConstBinary(nif_minimal_avm_pack()),
                11 => BifArg::Term(CompareTerm::Binary(b"not an avm pack".to_vec())),
                12 => {
                    let mut pack = nif_probe_pack(false);
                    pack.pop();
                    BifArg::Term(CompareTerm::Binary(pack))
                }
                13 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=42))),
                14 => BifArg::Term(CompareTerm::Nil),
                _ => BifArg::Term(CompareTerm::Binary(vec![])),
            };
            let opts_arg = match g.index(8) {
                0..=5 => BifArg::Term(opts.clone()),
                6 => BifArg::Term(nif_list(
                    vec![CompareTerm::Tuple(vec![
                        type_atom(b"name"),
                        CompareTerm::Int(42),
                    ])],
                    CompareTerm::Nil,
                )),
                7 => BifArg::Term(CompareTerm::Int(1)),
                _ => BifArg::Term(CompareTerm::Tuple(vec![])),
            };
            calls.push(BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![pack_arg, opts_arg],
            ));
            if g.bool_with(0.25) {
                calls.push(BifCall::new(
                    "atomvm:close_avm_pack/2",
                    vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Paths passed to `atomvm:add_avm_pack_file/2` with the fixtures prepared by
/// the test harness, covering valid, invalid and missing pack files and
/// invalid path arguments.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn avm_pack_file_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let opts = nif_list(
            vec![CompareTerm::Tuple(vec![
                type_atom(b"name"),
                type_atom(b"pack"),
            ])],
            CompareTerm::Nil,
        );
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=4) {
            let path_arg = match g.index(16) {
                0..=9 => {
                    let kind = match g.index(8) {
                        0..=3 => AvmPackFixtureKind::Valid,
                        4..=6 => AvmPackFixtureKind::Invalid,
                        _ => AvmPackFixtureKind::Missing,
                    };
                    let tag = *g.pick(&[&b"probe"[..], b"other", b"third"]);
                    let path = avm_pack_fixture_path(kind, tag)
                        .into_iter()
                        .map(|byte| CompareTerm::Int(byte as i64))
                        .collect();
                    BifArg::Term(nif_list(path, CompareTerm::Nil))
                }
                10 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=42))),
                11 => BifArg::Term(CompareTerm::Binary(b"avm".to_vec())),
                12 => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Atom(b"a".to_vec())],
                    Box::new(CompareTerm::Nil),
                )),
                13 => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Int(300)],
                    Box::new(CompareTerm::Nil),
                )),
                14 => BifArg::Term(CompareTerm::List(
                    vec![CompareTerm::Int(108)],
                    Box::new(CompareTerm::Int(1)),
                )),
                _ => BifArg::Term(CompareTerm::Tuple(vec![])),
            };
            calls.push(BifCall::new(
                "atomvm:add_avm_pack_file/2",
                vec![path_arg, BifArg::Term(opts.clone())],
            ));
            if g.bool_with(0.3) {
                calls.push(BifCall::new(
                    "atomvm:close_avm_pack/2",
                    vec![BifArg::atom(b"pack"), BifArg::Term(CompareTerm::Nil)],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` and queried through
/// `code_server:import_resolver/2`, including reloading a module name and
/// indices around the table boundaries and beyond 32 bits.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_import_resolver_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 4] = [
            b"resolver_mod",
            b"resolver_other",
            b"resolver_third",
            b"resolver_empty",
        ];
        let imported_atoms: [&[u8]; 5] = [
            b"fun_a",
            b"fun_b",
            b"other_mod",
            b"with space",
            b"long_atom_name_for_imports",
        ];
        let mut calls = Vec::new();
        let mut last_module: Option<Vec<u8>> = None;
        for _ in 0..g.int(1usize..=2) {
            let beam_name = match last_module.as_ref() {
                Some(previous) if g.bool_with(0.4) => previous.clone(),
                _ => g.pick(&module_names).to_vec(),
            };
            last_module = Some(beam_name.clone());
            let requested_name = *g.pick(&module_names);
            let mut atoms = vec![beam_name.clone()];
            for _ in 0..g.int(0usize..=3) {
                atoms.push((*g.pick(&imported_atoms)).to_vec());
            }
            let import_count = g.int(0usize..=4);
            let imports = (0..import_count)
                .map(|_| {
                    let module_atom = g.int(1u32..=atoms.len() as u32);
                    let function_atom = g.int(1u32..=atoms.len() as u32);
                    let arity = *g.pick(&[
                        0u32,
                        1,
                        2,
                        10,
                        255,
                        256,
                        0xFFFF,
                        0x7FFF_FFFF,
                        0xFFFF_FFFF,
                    ]);
                    (module_atom, function_atom, arity)
                })
                .collect();
            let beam = encode_module_beam(&BeamCase {
                atoms,
                long_format: g.bool_with(0.3),
                imports,
                exports: Vec::new(),
            });
            let beam_bytes = if g.bool_with(0.15) {
                let cut = g.int(0usize..beam.len());
                beam[..cut].to_vec()
            } else {
                beam
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(requested_name),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam_bytes)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(12) {
                    0..=5 => BifArg::atom(&beam_name),
                    6 => BifArg::atom(requested_name),
                    7 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"resolver_none",
                    ])),
                    8 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    9 => BifArg::Term(CompareTerm::Nil),
                    10 => BifArg::Term(CompareTerm::Binary(beam_name.clone())),
                    11 => BifArg::Term(CompareTerm::Tuple(Vec::new())),
                    _ => BifArg::atom(*g.pick(&module_names)),
                };
                let index_arg = match g.index(16) {
                    0..=5 if import_count > 0 => {
                        BifArg::Term(CompareTerm::Int(g.int(0i64..import_count as i64)))
                    }
                    6 => BifArg::Term(CompareTerm::Int(import_count as i64)),
                    7 => BifArg::Term(CompareTerm::Int(import_count as i64 + 1)),
                    8 => BifArg::Term(CompareTerm::Int(-1)),
                    9 => BifArg::Term(CompareTerm::Int(1i64 << 32)),
                    10 => BifArg::Term(CompareTerm::Int((1i64 << 32) + g.int(0i64..=3))),
                    11 => BifArg::Term(CompareTerm::Int(*g.pick(&[
                        i64::MAX,
                        i64::MIN,
                        (1i64 << 59) - 1,
                        -(1i64 << 59),
                        1i64 << 59,
                    ]))),
                    12 => BifArg::Big(Big::power_of_two(64, 0)),
                    13 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                    14 => BifArg::Term(CompareTerm::Atom(b"index_atom".to_vec())),
                    _ => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                };
                calls.push(BifCall::new(
                    "code_server:import_resolver/2",
                    vec![module_arg, index_arg],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` and queried through
/// `code_server:atom_resolver/2`, including reloads and indices around the
/// atom table boundaries and beyond 32 bits.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_atom_resolver_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 4] = [
            b"atom_mod",
            b"atom_other",
            b"atom_third",
            b"atom_empty",
        ];
        let other_atoms: [&[u8]; 5] = [
            b"alpha",
            b"beta",
            b"with space",
            b"a_very_long_atom_name_for_resolution",
            b"gamma",
        ];
        let mut calls = Vec::new();
        let mut last_module: Option<Vec<u8>> = None;
        for _ in 0..g.int(1usize..=2) {
            let beam_name = match last_module.as_ref() {
                Some(previous) if g.bool_with(0.4) => previous.clone(),
                _ => g.pick(&module_names).to_vec(),
            };
            last_module = Some(beam_name.clone());
            let requested_name = *g.pick(&module_names);
            let mut atoms = vec![beam_name.clone()];
            for _ in 0..g.int(0usize..=4) {
                atoms.push((*g.pick(&other_atoms)).to_vec());
            }
            let atom_count = atoms.len() as i64;
            let beam = encode_module_beam(&BeamCase {
                atoms,
                long_format: g.bool_with(0.4),
                imports: Vec::new(),
                exports: Vec::new(),
            });
            let beam_bytes = if g.bool_with(0.15) {
                let cut = g.int(0usize..beam.len());
                beam[..cut].to_vec()
            } else {
                beam
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(requested_name),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam_bytes)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(12) {
                    0..=5 => BifArg::atom(&beam_name),
                    6 => BifArg::atom(requested_name),
                    7 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"resolver_none",
                    ])),
                    8 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    9 => BifArg::Term(CompareTerm::Nil),
                    10 => BifArg::Term(CompareTerm::Binary(beam_name.clone())),
                    11 => BifArg::Term(CompareTerm::Tuple(Vec::new())),
                    _ => BifArg::atom(*g.pick(&module_names)),
                };
                let index_arg = match g.index(16) {
                    0..=5 => BifArg::Term(CompareTerm::Int(g.int(1i64..=atom_count))),
                    6 => BifArg::Term(CompareTerm::Int(0)),
                    7 => BifArg::Term(CompareTerm::Int(-1)),
                    8 => BifArg::Term(CompareTerm::Int(atom_count + 1)),
                    9 => BifArg::Term(CompareTerm::Int(1i64 << 32)),
                    10 => BifArg::Term(CompareTerm::Int((1i64 << 32) + g.int(0i64..=3))),
                    11 => BifArg::Term(CompareTerm::Int(*g.pick(&[
                        i64::MAX,
                        i64::MIN,
                        (1i64 << 59) - 1,
                        -(1i64 << 59),
                        1i64 << 59,
                    ]))),
                    12 => BifArg::Big(Big::power_of_two(64, 0)),
                    13 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                    14 => BifArg::Term(CompareTerm::Atom(b"index_atom".to_vec())),
                    _ => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                };
                calls.push(BifCall::new(
                    "code_server:atom_resolver/2",
                    vec![module_arg, index_arg],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` with generated literal tables
/// and queried through `code_server:literal_resolver/2`, including missing
/// tables, malformed literal entries, reloads and indices around the table
/// boundaries and beyond 32 bits.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_literal_resolver_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=2) {
            let with_literals = g.bool_with(0.85);
            let term_count = g.int(0usize..=5);
            let terms: Vec<LiteralSpec> =
                (0..term_count).map(|_| gen_literal_spec(g, 0)).collect();
            let entries: Vec<Vec<u8>> = terms
                .iter()
                .map(|term| {
                    if g.bool_with(0.1) {
                        match g.index(4) {
                            0 => Vec::new(),
                            1 => vec![0],
                            2 => vec![131],
                            _ => vec![131, 97],
                        }
                    } else {
                        term.encode_etf()
                    }
                })
                .collect();
            let table = encode_literal_table(&entries);
            let beam = if with_literals {
                let (name, kind) = if g.bool_with(0.5) {
                    (*b"LitU", LiteralChunkKind::LitU)
                } else {
                    (*b"LitT", LiteralChunkKind::LitTUncompressed)
                };
                let payload = encode_literal_chunk_payload(kind, &table);
                encode_module_beam_with_chunks(vec![IffChunk { name, data: payload }])
            } else {
                encode_module_beam_with_chunks(Vec::new())
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"m"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(10) {
                    0..=5 => BifArg::atom(b"m"),
                    6 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"requested",
                    ])),
                    7 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    8 => BifArg::Term(CompareTerm::Nil),
                    _ => BifArg::Term(CompareTerm::Binary(b"m".to_vec())),
                };
                let index_arg = match g.index(16) {
                    0..=4 if term_count > 0 => {
                        BifArg::Term(CompareTerm::Int(g.int(0i64..term_count as i64)))
                    }
                    5 => BifArg::Term(CompareTerm::Int(term_count as i64)),
                    6 => BifArg::Term(CompareTerm::Int(-1)),
                    7 => BifArg::Term(CompareTerm::Int(term_count as i64 + 1)),
                    8 => BifArg::Term(CompareTerm::Int(1i64 << 32)),
                    9 => BifArg::Term(CompareTerm::Int((1i64 << 32) + g.int(0i64..=3))),
                    10 => BifArg::Term(CompareTerm::Int(*g.pick(&[
                        i64::MAX,
                        i64::MIN,
                        (1i64 << 59) - 1,
                        -(1i64 << 59),
                        1i64 << 59,
                    ]))),
                    11 => BifArg::Big(Big::power_of_two(64, 0)),
                    12 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                    13 => BifArg::Term(CompareTerm::Atom(b"index_atom".to_vec())),
                    _ => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                };
                calls.push(BifCall::new(
                    "code_server:literal_resolver/2",
                    vec![module_arg, index_arg],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` with generated Type chunks
/// and queried through `code_server:type_resolver/2`, covering valid,
/// out-of-range, negative and beyond-32-bit indices.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_type_resolver_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let mut calls = Vec::new();
        for _ in 0..g.int(1usize..=2) {
            let chunk = if g.bool_with(0.2) {
                None
            } else {
                let version = match g.index(5) {
                    0 | 1 => 4u32,
                    2 | 3 => 3u32,
                    _ => g.int(0u32..=6),
                };
                let is_v4 = version == 4;
                let (lower_flag, upper_flag, unit_flag) = if is_v4 {
                    (1u16 << 13, 1u16 << 14, 1u16 << 15)
                } else {
                    (1u16 << 12, 1u16 << 13, 1u16 << 14)
                };
                let entry_count = g.int(0usize..=5);
                let mut entries = Vec::new();
                for _ in 0..entry_count {
                    let mut bits = gen_type_pattern(g, is_v4);
                    if g.bool_with(0.35) {
                        bits |= lower_flag;
                    }
                    if g.bool_with(0.35) {
                        bits |= upper_flag;
                    }
                    if g.bool_with(0.35) {
                        bits |= unit_flag;
                    }
                    entries.extend_from_slice(&bits.to_be_bytes());
                    if bits & lower_flag != 0 {
                        entries.extend_from_slice(&gen_type_bound(g).to_be_bytes());
                    }
                    if bits & upper_flag != 0 {
                        entries.extend_from_slice(&gen_type_bound(g).to_be_bytes());
                    }
                    if bits & unit_flag != 0 {
                        entries.push(g.int(0u8..=255));
                    }
                }
                let count = if g.bool_with(0.75) {
                    entry_count as u32
                } else {
                    g.int(0u32..=8)
                };
                let mut chunk = Vec::new();
                chunk.extend_from_slice(&version.to_be_bytes());
                chunk.extend_from_slice(&count.to_be_bytes());
                chunk.extend_from_slice(&entries);
                if g.bool_with(0.2) && !chunk.is_empty() {
                    match g.index(3) {
                        0 => {
                            let cut = g.int(0usize..=chunk.len());
                            chunk.truncate(cut);
                        }
                        1 => {
                            let pos = g.int(0usize..chunk.len());
                            chunk[pos] ^= g.int(1u8..=255);
                        }
                        _ => {}
                    }
                }
                Some(chunk)
            };
            let beam = encode_module_beam_with_type(chunk.as_deref());
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(b"m"),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(10) {
                    0..=5 => BifArg::atom(b"m"),
                    6 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"requested",
                    ])),
                    7 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    8 => BifArg::Term(CompareTerm::Nil),
                    _ => BifArg::Term(CompareTerm::Binary(b"m".to_vec())),
                };
                let index_arg = match g.index(16) {
                    0..=5 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=6))),
                    6 => BifArg::Term(CompareTerm::Int(0)),
                    7 => BifArg::Term(CompareTerm::Int(-1)),
                    8 => BifArg::Term(CompareTerm::Int(1i64 << 32)),
                    9 => BifArg::Term(CompareTerm::Int((1i64 << 32) + g.int(0i64..=3))),
                    10 => BifArg::Term(CompareTerm::Int(-(1i64 << 32) + g.int(0i64..=3))),
                    11 => BifArg::Term(CompareTerm::Int(*g.pick(&[
                        i64::MAX,
                        i64::MIN,
                        (1i64 << 59) - 1,
                        -(1i64 << 59),
                        1i64 << 59,
                    ]))),
                    12 => BifArg::Big(Big::power_of_two(64, 0)),
                    13 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                    14 => BifArg::Term(CompareTerm::Atom(b"index_atom".to_vec())),
                    _ => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                };
                calls.push(BifCall::new(
                    "code_server:type_resolver/2",
                    vec![module_arg, index_arg],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` and queried through
/// `code_server:code_chunk/1`, including modules with only a host native
/// code chunk and modules reloaded over them.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_code_chunk_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 3] = [b"code_mod", b"code_other", b"code_third"];
        let native_beam = encode_native_only_module_beam();
        let mut calls = Vec::new();
        let mut last_module: Option<Vec<u8>> = None;
        for _ in 0..g.int(1usize..=2) {
            let native = native_beam.is_some() && g.bool_with(0.25);
            let beam_name = if native {
                b"m".to_vec()
            } else {
                match last_module.as_ref() {
                    Some(previous) if g.bool_with(0.4) => previous.clone(),
                    _ => g.pick(&module_names).to_vec(),
                }
            };
            last_module = Some(beam_name.clone());
            let requested_name = *g.pick(&module_names);
            let beam = if native {
                native_beam.clone().unwrap()
            } else {
                let exports = (0..g.int(0usize..=3))
                    .map(|_| (1u32, g.int(0u32..=3), g.int(1u32..=8)))
                    .collect();
                encode_module_beam(&BeamCase {
                    atoms: vec![beam_name.clone()],
                    long_format: g.bool_with(0.3),
                    imports: Vec::new(),
                    exports,
                })
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(requested_name),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(10) {
                    0..=5 => BifArg::atom(&beam_name),
                    6 => BifArg::atom(requested_name),
                    7 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"requested",
                    ])),
                    8 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    9 => BifArg::Term(CompareTerm::Nil),
                    _ => BifArg::Term(CompareTerm::Binary(beam_name.clone())),
                };
                calls.push(BifCall::new("code_server:code_chunk/1", vec![module_arg]));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` and published through
/// `code_server:set_native_code/3`, including invalid arguments, modules with
/// only a host native code chunk and modules reloaded over native code.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_set_native_code_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 3] = [
            b"set_native_mod",
            b"set_native_other",
            b"set_native_third",
        ];
        let native_beam = encode_native_only_module_beam();
        let mut calls = Vec::new();
        let mut last_module: Option<Vec<u8>> = None;
        for _ in 0..g.int(1usize..=2) {
            let native = native_beam.is_some() && g.bool_with(0.15);
            let beam_name = if native {
                b"m".to_vec()
            } else {
                match last_module.as_ref() {
                    Some(previous) if g.bool_with(0.4) => previous.clone(),
                    _ => g.pick(&module_names).to_vec(),
                }
            };
            last_module = Some(beam_name.clone());
            let requested_name = *g.pick(&module_names);
            let beam = if native {
                native_beam.clone().unwrap()
            } else {
                encode_module_beam(&BeamCase {
                    atoms: vec![beam_name.clone()],
                    long_format: g.bool_with(0.3),
                    imports: Vec::new(),
                    exports: Vec::new(),
                })
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(requested_name),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ));
            for _ in 0..g.int(1usize..=4) {
                let module_arg = match g.index(10) {
                    0..=5 => BifArg::atom(&beam_name),
                    6 => BifArg::atom(requested_name),
                    7 => BifArg::atom(*g.pick(&[
                        &b"missing_module"[..],
                        b"other_module",
                        b"set_native_requested",
                    ])),
                    8 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    9 => BifArg::Term(CompareTerm::Nil),
                    _ => BifArg::Term(CompareTerm::Binary(beam_name.clone())),
                };
                let labels_arg = match g.index(16) {
                    0..=5 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=4))),
                    6 => BifArg::Term(CompareTerm::Int(0)),
                    7 => BifArg::Term(CompareTerm::Int(1)),
                    8 => BifArg::Term(CompareTerm::Int(0xFFFF_FFFFi64)),
                    9 => BifArg::Term(CompareTerm::Int(1i64 << 32)),
                    10 => BifArg::Term(CompareTerm::Int((1i64 << 32) + g.int(0i64..=2))),
                    11 => BifArg::Term(CompareTerm::Int((1i64 << 59) - 1)),
                    12 => BifArg::Term(CompareTerm::Int(-(1i64 << 59))),
                    13 => BifArg::Big(Big::power_of_two(64, 0)),
                    14 => BifArg::Term(CompareTerm::Float(1.0f64.to_bits())),
                    15 => BifArg::Term(CompareTerm::Atom(b"labels".to_vec())),
                    _ => BifArg::Term(CompareTerm::Nil),
                };
                let stream_arg = match g.index(8) {
                    0..=4 => BifArg::JitStream(g.int(1u16..=64)),
                    5 => BifArg::Term(CompareTerm::Nil),
                    6 => BifArg::Term(CompareTerm::Int(0)),
                    _ => BifArg::Term(CompareTerm::Atom(b"stream".to_vec())),
                };
                calls.push(BifCall::new(
                    "code_server:set_native_code/3",
                    vec![module_arg, labels_arg, stream_arg],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

/// Modules loaded through `code:load_binary/3` and available from an added AVM
/// pack, queried through `code_server:is_loaded/1`, including invalid
/// arguments, modules with and without native code and reloads.
#[ephyra::generator(bif_case_support, metrics = bif_case_metrics)]
pub fn code_server_is_loaded_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let module_names: [&[u8]; 3] = [
            b"is_loaded_mod",
            b"is_loaded_other",
            b"is_loaded_third",
        ];
        let native_beam = encode_native_only_module_beam();
        let mut calls = Vec::new();
        if g.bool_with(0.4) {
            let opts = nif_list(
                vec![CompareTerm::Tuple(vec![
                    type_atom(b"name"),
                    type_atom(b"pack"),
                ])],
                CompareTerm::Nil,
            );
            calls.push(BifCall::new(
                "atomvm:add_avm_pack_binary/2",
                vec![
                    BifArg::Term(CompareTerm::Binary(nif_probe_pack(false))),
                    BifArg::Term(opts),
                ],
            ));
        }
        for _ in 0..g.int(1usize..=2) {
            let native = native_beam.is_some() && g.bool_with(0.25);
            let beam_name = if native {
                b"m".to_vec()
            } else {
                g.pick(&module_names).to_vec()
            };
            let requested_name = *g.pick(&module_names);
            let beam = if native {
                native_beam.clone().unwrap()
            } else {
                encode_module_beam(&BeamCase {
                    atoms: vec![beam_name.clone()],
                    long_format: g.bool_with(0.3),
                    imports: Vec::new(),
                    exports: Vec::new(),
                })
            };
            calls.push(BifCall::new(
                "code:load_binary/3",
                vec![
                    BifArg::atom(requested_name),
                    BifArg::Term(CompareTerm::Nil),
                    BifArg::Term(CompareTerm::Binary(beam)),
                ],
            ));
            for _ in 0..g.int(1usize..=2) {
                let module_arg = match g.index(12) {
                    0..=5 => BifArg::atom(&beam_name),
                    6 => BifArg::atom(requested_name),
                    7 => BifArg::atom(b"missing_module"),
                    8 => BifArg::atom(b"ephyra_probe"),
                    9 => BifArg::Term(CompareTerm::Int(g.int(-2i64..=2))),
                    10 => BifArg::Term(CompareTerm::Nil),
                    _ => BifArg::Term(CompareTerm::Binary(beam_name.clone())),
                };
                calls.push(BifCall::new("code_server:is_loaded/1", vec![module_arg]));
                if g.bool_with(0.3) {
                    let query = if g.bool_with(0.5) {
                        &b"ephyra_probe"[..]
                    } else {
                        &beam_name[..]
                    };
                    calls.push(BifCall::new(
                        "erlang:module_loaded/1",
                        vec![BifArg::atom(query)],
                    ));
                }
            }
            if g.bool_with(0.35) {
                calls.push(BifCall::new(
                    "code_server:set_native_code/3",
                    vec![
                        BifArg::atom(&beam_name),
                        BifArg::Term(CompareTerm::Int(g.int(0i64..=4))),
                        BifArg::JitStream(g.int(1u16..=64)),
                    ],
                ));
                calls.push(BifCall::new(
                    "code_server:is_loaded/1",
                    vec![BifArg::atom(&beam_name)],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

pub fn open_port_case_support(case: &BifCase) -> bool {
    case.calls.len() <= 6
        && case.calls.iter().all(|call| {
            call.name == "erlang:open_port/2"
                && call.args.len() == 2
                && call.args.iter().all(|arg| match arg {
                    BifArg::Term(term) => bif_list_len(term) <= 256,
                    BifArg::Big(_)
                    | BifArg::LastRef
                    | BifArg::ExternalPort(_)
                    | BifArg::Fun(_)
                    | BifArg::LocalFun { .. }
                    | BifArg::UnresolvedFun { .. }
                    | BifArg::SubBinary { .. }
                    | BifArg::JitStream(_)
                    | BifArg::ConstBinary(_) => false,
                })
        })
}

#[ephyra::generator(open_port_case_support)]
pub fn open_port_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let count = g.int(1usize..=6);
        let calls = (0..count)
            .map(|_| {
                let mut args = gen_nif_args(g, "erlang:open_port/2");
                if g.bool_with(0.1) {
                    args[0] = BifArg::Term(CompareTerm::Float(1.5f64.to_bits()));
                }
                BifCall::new("erlang:open_port/2", args)
            })
            .collect();
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

// ---------------------------------------------------------------------------
// echo and console port drivers
// ---------------------------------------------------------------------------

pub const PORT_SLOTS: u8 = 4;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PortKind {
    Echo,
    Console,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PortMessage {
    Echo(u8),
    Close,
    PutChars(u8),
    PutCharsInvalid(u8),
    PutCharsBadArity(u8),
    IoBadRequest(u8),
    IoBadOuter(u8),
    GenFlush(u8),
    GenPuts(u8),
    GenPutsInvalid(u8),
    GenBadPut(u8),
    GenBadRequest(u8),
    GenBadRequestTuple(u8),
    GenBadFrom(u8),
    GenBadType(u8),
    GenBadPid(u8),
    GenBadRef(u8),
    Bare,
    Other(u8),
}

impl PortMessage {
    fn encode(self) -> (u8, u8) {
        match self {
            PortMessage::Echo(v) => (0, v),
            PortMessage::Close => (1, 0),
            PortMessage::PutChars(v) => (2, v),
            PortMessage::PutCharsInvalid(v) => (3, v),
            PortMessage::PutCharsBadArity(v) => (4, v),
            PortMessage::IoBadRequest(v) => (5, v),
            PortMessage::IoBadOuter(v) => (6, v),
            PortMessage::GenFlush(v) => (7, v),
            PortMessage::GenPuts(v) => (8, v),
            PortMessage::GenPutsInvalid(v) => (9, v),
            PortMessage::GenBadPut(v) => (10, v),
            PortMessage::GenBadRequest(v) => (11, v),
            PortMessage::GenBadRequestTuple(v) => (12, v),
            PortMessage::GenBadFrom(v) => (13, v),
            PortMessage::GenBadType(v) => (14, v),
            PortMessage::GenBadPid(v) => (15, v),
            PortMessage::GenBadRef(v) => (16, v),
            PortMessage::Bare => (17, 0),
            PortMessage::Other(v) => (18, v),
        }
    }

    fn payload(self) -> Option<u8> {
        match self {
            PortMessage::Close | PortMessage::Bare => None,
            PortMessage::Echo(v)
            | PortMessage::PutChars(v)
            | PortMessage::PutCharsInvalid(v)
            | PortMessage::PutCharsBadArity(v)
            | PortMessage::IoBadRequest(v)
            | PortMessage::IoBadOuter(v)
            | PortMessage::GenFlush(v)
            | PortMessage::GenPuts(v)
            | PortMessage::GenPutsInvalid(v)
            | PortMessage::GenBadPut(v)
            | PortMessage::GenBadRequest(v)
            | PortMessage::GenBadRequestTuple(v)
            | PortMessage::GenBadFrom(v)
            | PortMessage::GenBadType(v)
            | PortMessage::GenBadPid(v)
            | PortMessage::GenBadRef(v)
            | PortMessage::Other(v) => Some(v),
        }
    }

    pub fn fits(self, kind: PortKind) -> bool {
        match kind {
            PortKind::Echo => matches!(self, PortMessage::Echo(_) | PortMessage::Close),
            PortKind::Console => !matches!(self, PortMessage::Echo(_)),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PortOp {
    Open { slot: u8, kind: PortKind },
    Send { slot: u8, message: PortMessage },
    Run { slot: u8 },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortCase {
    pub ops: Vec<PortOp>,
}

pub fn encode_port_ops(case: &PortCase) -> Vec<u8> {
    let mut out = Vec::with_capacity(case.ops.len() * 4);
    for op in &case.ops {
        let bytes = match op {
            PortOp::Open { slot, kind } => [0, *slot, match kind {
                PortKind::Echo => 0,
                PortKind::Console => 1,
            }, 0],
            PortOp::Send { slot, message } => {
                let (kind, value) = message.encode();
                [1, *slot, kind, value]
            }
            PortOp::Run { slot } => [2, *slot, 0, 0],
        };
        out.extend_from_slice(&bytes);
    }
    out
}

type PortStates = [Option<(PortKind, Vec<PortMessage>)>; PORT_SLOTS as usize];

fn port_apply(ports: &mut PortStates, op: PortOp) -> bool {
    match op {
        PortOp::Open { slot, kind } => {
            if slot >= PORT_SLOTS || ports[slot as usize].is_some() {
                return false;
            }
            ports[slot as usize] = Some((kind, Vec::new()));
        }
        PortOp::Send { slot, message } => {
            if slot >= PORT_SLOTS || message.payload().is_some_and(|v| v > 9) {
                return false;
            }
            match &mut ports[slot as usize] {
                Some((kind, queue)) if message.fits(*kind) => queue.push(message),
                _ => return false,
            }
        }
        PortOp::Run { slot } => {
            if slot >= PORT_SLOTS {
                return false;
            }
            let Some((kind, queue)) = &mut ports[slot as usize] else {
                return false;
            };
            match kind {
                PortKind::Echo => {
                    if queue.is_empty() {
                        return false;
                    }
                    let message = queue.remove(0);
                    if message == PortMessage::Close {
                        ports[slot as usize] = None;
                    }
                }
                PortKind::Console => {
                    if queue.contains(&PortMessage::Close) {
                        ports[slot as usize] = None;
                    } else {
                        queue.clear();
                    }
                }
            }
        }
    }
    true
}

pub fn port_case_support(case: &PortCase) -> bool {
    if case.ops.is_empty() || case.ops.len() > 32 {
        return false;
    }
    let mut ports: PortStates = std::array::from_fn(|_| None);
    case.ops.iter().all(|op| port_apply(&mut ports, *op))
}

fn gen_port_message(g: &mut Source, kind: PortKind) -> PortMessage {
    let v = g.int(0u8..=9);
    match kind {
        PortKind::Echo => {
            if g.bool_with(0.15) {
                PortMessage::Close
            } else {
                PortMessage::Echo(v)
            }
        }
        PortKind::Console => match g.index(18) {
            0..=1 => PortMessage::Close,
            2..=4 => PortMessage::PutChars(v),
            5 => PortMessage::PutCharsInvalid(v),
            6 => PortMessage::PutCharsBadArity(v),
            7 => PortMessage::IoBadRequest(v),
            8..=10 => PortMessage::GenFlush(v),
            11..=13 => PortMessage::GenPuts(v),
            14 => PortMessage::GenPutsInvalid(v),
            15 => PortMessage::GenBadPut(v),
            16 => PortMessage::GenBadRequest(v),
            _ => PortMessage::GenBadRequestTuple(v),
        },
    }
}

#[ephyra::generator(port_case_support)]
pub fn port_cases() -> impl Gen<Value = PortCase> {
    (|g: &mut Source| {
        let mut ops = Vec::new();
        let mut ports: PortStates = std::array::from_fn(|_| None);
        let initial = g.int(1usize..=2);
        for slot in 0..initial {
            let kind = if g.bool_with(0.5) {
                PortKind::Echo
            } else {
                PortKind::Console
            };
            let op = PortOp::Open {
                slot: slot as u8,
                kind,
            };
            port_apply(&mut ports, op);
            ops.push(op);
        }
        let count = g.int(1usize..=24);
        for _ in 0..count {
            let free: Vec<u8> = (0..PORT_SLOTS)
                .filter(|slot| ports[*slot as usize].is_none())
                .collect();
            let alive: Vec<u8> = (0..PORT_SLOTS)
                .filter(|slot| ports[*slot as usize].is_some())
                .collect();
            if alive.is_empty() {
                if let Some(&slot) = free.get(g.int(0usize..free.len())) {
                    let kind = if g.bool_with(0.5) {
                        PortKind::Echo
                    } else {
                        PortKind::Console
                    };
                    let op = PortOp::Open { slot, kind };
                    if port_apply(&mut ports, op) {
                        ops.push(op);
                    }
                }
                continue;
            }
            let send = |g: &mut Source, slot: u8| {
                let kind = match &ports[slot as usize] {
                    Some((kind, _)) => *kind,
                    None => unreachable!(),
                };
                PortOp::Send {
                    slot,
                    message: gen_port_message(g, kind),
                }
            };
            let op = match g.index(10) {
                0 if !free.is_empty() => {
                    let slot = free[g.int(0usize..free.len())];
                    let kind = if g.bool_with(0.5) {
                        PortKind::Echo
                    } else {
                        PortKind::Console
                    };
                    PortOp::Open { slot, kind }
                }
                1..=5 => {
                    let slot = alive[g.int(0usize..alive.len())];
                    send(g, slot)
                }
                _ => {
                    let runnable: Vec<u8> = alive
                        .iter()
                        .copied()
                        .filter(|slot| match &ports[*slot as usize] {
                            Some((PortKind::Echo, queue)) => !queue.is_empty(),
                            Some((PortKind::Console, _)) => true,
                            None => false,
                        })
                        .collect();
                    if runnable.is_empty() {
                        let slot = alive[g.int(0usize..alive.len())];
                        send(g, slot)
                    } else {
                        PortOp::Run {
                            slot: runnable[g.int(0usize..runnable.len())],
                        }
                    }
                }
            };
            if port_apply(&mut ports, op) {
                ops.push(op);
            }
        }
        PortCase { ops }
    })
    .with_shrink(shrink_port_case)
}

#[ephyra::shrinker]
fn shrink_port_case(case: &PortCase) -> Vec<PortCase> {
    let mut candidates = Vec::new();
    for i in 0..case.ops.len() {
        let ops = case
            .ops
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, op)| *op)
            .collect();
        let candidate = PortCase { ops };
        if port_case_support(&candidate) {
            candidates.push(candidate);
        }
    }
    candidates
}

// ---------------------------------------------------------------------------
// spawn_opt
// ---------------------------------------------------------------------------

pub fn spawn_case_support(case: &BifCase) -> bool {
    case.calls.len() <= 12
        && case.calls.iter().all(|call| {
            matches!(
                call.name.as_str(),
                "atomvm:add_avm_pack_binary/2"
                    | "code:ensure_loaded/1"
                    | "erlang:spawn_opt/2"
                    | "erlang:spawn_opt/4"
            ) && call.args.len() == bif_arity(&call.name)
                && call.args.iter().enumerate().all(|(index, arg)| match arg {
                    BifArg::Term(term) => bif_list_len(term) <= 256,
                    BifArg::Fun(_)
                    | BifArg::LocalFun { .. }
                    | BifArg::UnresolvedFun { .. } => {
                        call.name == "erlang:spawn_opt/2" && index == 0
                    }
                    _ => false,
                })
        })
}

fn gen_spawn_heap_size(g: &mut Source) -> CompareTerm {
    match g.index(6) {
        0 => CompareTerm::Int(0),
        1 => CompareTerm::Int(1),
        2 => CompareTerm::Int(100),
        3 => CompareTerm::Int(-1),
        4 => type_atom(b"bad"),
        _ => CompareTerm::Int(1000),
    }
}

fn gen_spawn_request_tuple(g: &mut Source, arity: usize) -> CompareTerm {
    let dhandle = match g.index(6) {
        0 => CompareTerm::Int(g.int(-1i64..=1)),
        1 => type_atom(b"bad"),
        2 => CompareTerm::Pid(g.int(1u32..=3)),
        3 => CompareTerm::Ref(g.int(0u64..=2)),
        _ => CompareTerm::DistHandle,
    };
    let valid_handle = matches!(dhandle, CompareTerm::DistHandle);
    let request_monitor = valid_handle && g.bool_with(0.4);
    let request_opts = if valid_handle {
        if request_monitor {
            if g.bool_with(0.5) {
                nif_list(vec![type_atom(b"monitor")], CompareTerm::Nil)
            } else {
                nif_list(
                    vec![CompareTerm::Tuple(vec![
                        type_atom(b"monitor"),
                        type_atom(b"true"),
                    ])],
                    CompareTerm::Nil,
                )
            }
        } else {
            match g.index(3) {
                0 | 1 => CompareTerm::Nil,
                2 => nif_list(vec![type_atom(b"link")], CompareTerm::Nil),
                _ => type_atom(b"bad"),
            }
        }
    } else {
        match g.index(4) {
            0 => CompareTerm::Nil,
            1 => nif_list(vec![type_atom(b"monitor")], CompareTerm::Nil),
            2 => nif_list(vec![type_atom(b"link")], CompareTerm::Nil),
            _ => type_atom(b"bad"),
        }
    };
    let request_ref = if request_monitor {
        CompareTerm::ExternalRef
    } else {
        match g.index(3) {
            0 => CompareTerm::Ref(g.int(0u64..=2)),
            1 => type_atom(b"ref"),
            _ => CompareTerm::Int(g.int(-1i64..=2)),
        }
    };
    let request_from = if request_monitor {
        CompareTerm::ExternalPid
    } else {
        CompareTerm::Pid(g.int(1u32..=3))
    };
    let mut parts = vec![
        dhandle,
        request_ref,
        request_from,
        match g.index(4) {
            0..=1 => CompareTerm::Pid(g.int(1u32..=3)),
            2 => type_atom(b"leader"),
            _ => CompareTerm::Int(1),
        },
        request_opts,
    ];
    while parts.len() < arity {
        parts.push(CompareTerm::Int(g.int(-1i64..=3)));
    }
    parts.truncate(arity);
    CompareTerm::Tuple(parts)
}

fn gen_spawn_bif_options(g: &mut Source) -> CompareTerm {
    let pair = |key: &[u8], value: CompareTerm| {
        CompareTerm::Tuple(vec![type_atom(key), value])
    };
    let list = |items: Vec<CompareTerm>| nif_list(items, CompareTerm::Nil);
    match g.index(33) {
        0 => list(vec![]),
        1 => list(vec![type_atom(b"link")]),
        2 => list(vec![type_atom(b"monitor")]),
        3 => list(vec![type_atom(b"link"), type_atom(b"monitor")]),
        4 => list(vec![pair(b"min_heap_size", gen_spawn_heap_size(g))]),
        5 => list(vec![pair(b"max_heap_size", gen_spawn_heap_size(g))]),
        6 => list(vec![
            pair(b"min_heap_size", CompareTerm::Int(200)),
            pair(b"max_heap_size", CompareTerm::Int(100)),
        ]),
        7 => list(vec![
            pair(b"min_heap_size", CompareTerm::Int(0)),
            pair(b"max_heap_size", CompareTerm::Int(1000)),
        ]),
        8 => list(vec![pair(b"monitor", CompareTerm::Nil)]),
        9 => {
            let modes = [
                b"explicit_unalias".as_slice(),
                b"demonitor",
                b"reply_demonitor",
            ];
            let mode = type_atom(g.pick(&modes));
            list(vec![pair(
                b"monitor",
                list(vec![pair(b"alias", mode)]),
            )])
        }
        10 => list(vec![pair(b"monitor", list(vec![type_atom(b"bad")]))]),
        11 => list(vec![type_atom(b"bad_option")]),
        12 => list(vec![pair(b"bad_option", type_atom(b"true"))]),
        13 => list(vec![pair(b"link", type_atom(b"true"))]),
        14 => list(vec![pair(b"monitor", type_atom(b"true"))]),
        15 => list(vec![pair(b"min_heap_size", type_atom(b"bad"))]),
        16 => {
            let values = [
                b"bounded_free".as_slice(),
                b"minimum",
                b"fibonacci",
                b"bad",
            ];
            list(vec![pair(
                b"atomvm_heap_growth",
                type_atom(g.pick(&values)),
            )])
        }
        17 => {
            let values = [b"low".as_slice(), b"normal", b"high", b"max", b"bad"];
            list(vec![pair(b"priority", type_atom(g.pick(&values)))])
        }
        18 => list(vec![pair(b"fullsweep_after", gen_spawn_heap_size(g))]),
        19 => {
            let values = [b"off_heap".as_slice(), b"on_heap", b"bad"];
            list(vec![pair(
                b"message_queue_data",
                type_atom(g.pick(&values)),
            )])
        }
        20 => {
            let values = [b"true".as_slice(), b"false", b"bad"];
            list(vec![pair(b"async_dist", type_atom(g.pick(&values)))])
        }
        21 => list(vec![pair(
            b"min_bin_vheap_size",
            gen_spawn_heap_size(g),
        )]),
        22 => CompareTerm::List(
            vec![type_atom(b"monitor")],
            Box::new(type_atom(b"bad")),
        ),
        23 => CompareTerm::Int(1),
        24 => list(vec![CompareTerm::Int(1)]),
        25 => list(vec![pair(
            b"monitor",
            list(vec![pair(b"alias", type_atom(b"bad"))]),
        )]),
        26 => list(vec![
            pair(
                b"monitor",
                list(vec![pair(b"alias", type_atom(b"demonitor"))]),
            ),
            pair(b"atomvm_heap_growth", type_atom(b"fibonacci")),
        ]),
        27 => {
            let arity = g.int(5usize..=7);
            list(vec![pair(b"request", gen_spawn_request_tuple(g, arity))])
        }
        28 => {
            let arity = g.int(5usize..=7);
            list(vec![
                pair(b"request", gen_spawn_request_tuple(g, arity)),
                type_atom(b"link"),
            ])
        }
        29 => {
            let arity = g.int(5usize..=7);
            list(vec![
                pair(b"request", gen_spawn_request_tuple(g, arity)),
                type_atom(b"monitor"),
            ])
        }
        30 => list(vec![pair(b"request", CompareTerm::Int(1))]),
        31 => {
            let arity = g.int(0usize..=4);
            list(vec![pair(b"request", gen_spawn_request_tuple(g, arity))])
        }
        _ => list(vec![
            pair(b"min_heap_size", CompareTerm::Int(0)),
            pair(b"max_heap_size", CompareTerm::Int(1000)),
            pair(b"priority", type_atom(b"normal")),
            pair(b"fullsweep_after", CompareTerm::Int(0)),
            pair(b"message_queue_data", type_atom(b"off_heap")),
            pair(b"async_dist", type_atom(b"true")),
            pair(b"min_bin_vheap_size", CompareTerm::Int(0)),
        ]),
    }
}

fn spawn_pack_call() -> BifCall {
    let options = nif_list(
        vec![CompareTerm::Tuple(vec![
            type_atom(b"name"),
            type_atom(b"pack"),
        ])],
        CompareTerm::Nil,
    );
    BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(nif_probe_pack(false))),
            BifArg::Term(options),
        ],
    )
}

fn spawn_ensure_loaded_call(module: &[u8]) -> BifCall {
    BifCall::new("code:ensure_loaded/1", vec![BifArg::atom(module)])
}

fn spawn_erlang_pack_call(apply_export: bool) -> BifCall {
    let options = nif_list(
        vec![CompareTerm::Tuple(vec![
            type_atom(b"name"),
            type_atom(b"erlang"),
        ])],
        CompareTerm::Nil,
    );
    BifCall::new(
        "atomvm:add_avm_pack_binary/2",
        vec![
            BifArg::Term(CompareTerm::Binary(nif_erlang_pack(apply_export))),
            BifArg::Term(options),
        ],
    )
}

#[ephyra::generator(spawn_case_support)]
pub fn spawn_cases() -> impl Gen<Value = BifCase> {
    (|g: &mut Source| {
        let mut calls = Vec::new();
        if g.bool_with(0.75) {
            calls.push(spawn_pack_call());
            calls.push(spawn_ensure_loaded_call(b"ephyra_probe"));
        } else if g.bool_with(0.2) {
            calls.push(spawn_ensure_loaded_call(b"ephyra_probe"));
        }
        if g.bool_with(0.85) {
            let apply_export = g.bool_with(0.8);
            calls.push(spawn_erlang_pack_call(apply_export));
            calls.push(spawn_ensure_loaded_call(b"erlang"));
        }
        let count = g.int(1usize..=4);
        for _ in 0..count {
            let opts = gen_spawn_bif_options(g);
            if g.bool_with(0.6) {
                let module = match g.index(8) {
                    0..=4 => BifArg::atom(b"ephyra_probe"),
                    5..=6 => BifArg::atom(b"ephyra_missing"),
                    _ => BifArg::Term(CompareTerm::Int(1)),
                };
                let function = match g.index(8) {
                    0..=4 => BifArg::atom(b"probe"),
                    5..=6 => BifArg::atom(b"missing"),
                    _ => BifArg::Term(CompareTerm::Int(1)),
                };
                let args = match g.index(10) {
                    0..=4 => nif_list(
                        vec![CompareTerm::Int(g.int(-2i64..=2))],
                        CompareTerm::Nil,
                    ),
                    5 => CompareTerm::Nil,
                    6..=7 => nif_list(
                        vec![CompareTerm::Int(1), CompareTerm::Int(2)],
                        CompareTerm::Nil,
                    ),
                    8 => CompareTerm::List(
                        vec![CompareTerm::Int(1)],
                        Box::new(type_atom(b"bad")),
                    ),
                    _ => CompareTerm::Int(1),
                };
                calls.push(BifCall::new(
                    "erlang:spawn_opt/4",
                    vec![
                        module,
                        function,
                        BifArg::Term(args),
                        BifArg::Term(opts),
                    ],
                ));
            } else {
                let fun = if g.bool_with(0.75) {
                    BifArg::Fun(g.int(0u8..=4))
                } else {
                    BifArg::Term(CompareTerm::Int(1))
                };
                calls.push(BifCall::new(
                    "erlang:spawn_opt/2",
                    vec![fun, BifArg::Term(opts)],
                ));
            }
        }
        BifCase { ref_ticks: 0, calls }
    })
    .with_shrink(shrink_bif_case)
}

// ---------------------------------------------------------------------------
// scheduler lifecycle
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SchedulerOp {
    Create,
    MakeReady(u8),
    Terminate(u8),
    Flags(u8),
    CreateLeader,
    ReadyQueue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SchedulerCase {
    pub ops: Vec<SchedulerOp>,
}

pub fn encode_scheduler_ops(case: &SchedulerCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            SchedulerOp::Create => out.push(0),
            SchedulerOp::MakeReady(slot) => {
                out.push(1);
                out.push(*slot);
            }
            SchedulerOp::Terminate(slot) => {
                out.push(2);
                out.push(*slot);
            }
            SchedulerOp::Flags(slot) => {
                out.push(3);
                out.push(*slot);
            }
            SchedulerOp::CreateLeader => out.push(4),
            SchedulerOp::ReadyQueue => out.push(5),
        }
    }
    out
}

#[ephyra::generator]
pub fn scheduler_case_support(case: &SchedulerCase) -> bool {
    case.ops.len() <= 128
}

pub fn scheduler_case_metrics(case: &SchedulerCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_scheduler_case(case: &SchedulerCase) -> Vec<SchedulerCase> {
    let mut candidates = Vec::new();
    let empty = SchedulerCase { ops: Vec::new() };
    if !case.ops.is_empty() {
        candidates.push(empty);
    }
    candidates
}

#[ephyra::generator(scheduler_case_support, metrics = scheduler_case_metrics)]
pub fn scheduler_cases() -> impl Gen<Value = SchedulerCase> {
    (|g: &mut Source| {
        let count = match g.index(5) {
            0 => 0,
            1 => g.int(0usize..=6),
            _ => g.int(0usize..=48),
        };
        // Non-leaders are freed by scheduler_terminate; leaders stay alive with
        // Killed set so MakeReady/Flags can exercise the Killed guard path.
        let mut alive: Vec<bool> = Vec::new();
        let mut is_leader: Vec<bool> = Vec::new();
        let mut terminated: Vec<bool> = Vec::new();
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let live: Vec<u8> = alive
                .iter()
                .enumerate()
                .filter(|(_, a)| **a)
                .map(|(i, _)| i as u8)
                .collect();
            let terminable: Vec<u8> = alive
                .iter()
                .enumerate()
                .filter(|(i, a)| **a && !terminated[*i])
                .map(|(i, _)| i as u8)
                .collect();
            match g.index(8) {
                0..=1 if alive.len() < 16 => {
                    let leader = g.bool_with(0.35);
                    alive.push(true);
                    is_leader.push(leader);
                    terminated.push(false);
                    ops.push(if leader {
                        SchedulerOp::CreateLeader
                    } else {
                        SchedulerOp::Create
                    });
                }
                2..=3 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    ops.push(SchedulerOp::MakeReady(slot));
                }
                4 if !terminable.is_empty() => {
                    let slot = terminable[g.int(0usize..terminable.len())];
                    terminated[slot as usize] = true;
                    if !is_leader[slot as usize] {
                        alive[slot as usize] = false;
                    }
                    ops.push(SchedulerOp::Terminate(slot));
                }
                5 if !live.is_empty() => {
                    let slot = live[g.int(0usize..live.len())];
                    ops.push(SchedulerOp::Flags(slot));
                }
                6 => ops.push(SchedulerOp::ReadyQueue),
                _ if alive.len() < 16 => {
                    let leader = g.bool_with(0.35);
                    alive.push(true);
                    is_leader.push(leader);
                    terminated.push(false);
                    ops.push(if leader {
                        SchedulerOp::CreateLeader
                    } else {
                        SchedulerOp::Create
                    });
                }
                _ => ops.push(SchedulerOp::ReadyQueue),
            }
        }
        SchedulerCase { ops }
    })
    .with_shrink(shrink_scheduler_case)
}

// ---------------------------------------------------------------------------
// links, monitors and aliases
// ---------------------------------------------------------------------------

pub const LINKS_SLOTS: u8 = 4;
/// The next slots are processes of another node, that can only be linked, sent
/// messages and exited with `exit/2`.
pub const LINKS_REMOTE_SLOTS: u8 = 2;
/// A process of a previous instance of the other node.
pub const LINKS_OLD_SLOT: u8 = LINKS_SLOTS + LINKS_REMOTE_SLOTS;
/// A process of a previous instance of this node, that only the other node knows.
pub const LINKS_OLD_LOCAL_SLOT: u8 = LINKS_OLD_SLOT + 1;
/// Exit reason `kill`.
pub const LINKS_KILL: u8 = 6;

/// Operations of the process in the first field. Refs are indexes, in creation
/// order, into the refs that `Monitor` and `Alias` return.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LinksOp {
    Link(u8, u8),
    Unlink(u8, u8),
    TrapExit(u8, bool),
    Monitor {
        slot: u8,
        target: u8,
        alias: MonitorAliasMode,
        by_name: bool,
    },
    Demonitor {
        slot: u8,
        reference: u8,
        info: bool,
        flush: bool,
    },
    Alias {
        slot: u8,
        reply: bool,
    },
    Unalias(u8, u8),
    SendAlias {
        slot: u8,
        reference: u8,
        payload: u8,
    },
    /// Handle the received signals.
    Process(u8),
    /// Handle the received signals, then take all the messages.
    Receive(u8),
    /// Terminate with a reason, 0 is `normal`.
    Exit(u8, u8),
    /// `exit/2` with a process of this node, with a reason.
    Exit2(u8, u8, u8),
    /// `exit/2` with a target that is not a pid or port.
    Exit2Invalid(u8),
    /// Remove the registered name of a process.
    Unregister(u8),
    Info(u8, u8, InfoQuery),
    /// `link/1` in a process of the other node.
    RemoteLink(u8, u8),
    RemoteUnlink(u8, u8),
    RemoteExit(u8, u8),
    /// `exit/2` in a process of the other node, with a reason.
    RemoteExit2(u8, u8, u8),
    /// Send a payload from a process of the other node.
    RemoteSend(u8, u8, u8),
    /// `monitor/2` in a process of the other node. By name, the process of the
    /// previous instance is a name that is not registered.
    RemoteMonitor {
        slot: u8,
        target: u8,
        by_name: bool,
    },
    /// Remove a monitor of the other node, numbered in creation order.
    RemoteDemonitor(u8),
    /// This node handles the next packet of the other node.
    FromRemote,
    /// The other node handles the next packet for one of its processes.
    ToRemote(u8),
    /// The other node handles the `'DOWN'` packet of this monitor.
    ToRemoteDown(u8),
    /// Lose the connection, and the packets that were not handled.
    Disconnect,
    /// Same, when nothing has a reference to the handle of the connection.
    DisconnectReleased,
    /// Connect again, the processes of the other node are still the same.
    Connect,
    /// The process that handles the connection is dead before `setnode/3`.
    ConnectDead,
    /// Send a payload to a process of the other node.
    SendRemote(u8, u8, u8),
    /// `exit/2` with a process that is not on this node, with a reason.
    Exit2Remote(u8, u8, u8),
    /// `net_kernel` fails to connect. Attempt 0 is the last one, and any of them
    /// may have succeeded or failed already.
    AbortConnect(u8),
    /// Terminate `net_kernel`, or start it again.
    NetKernel(bool),
}

/// Second argument of `process_info/2`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum InfoQuery {
    Item(InfoItem),
    EmptyList,
    List(InfoItem),
    Pair(InfoItem, InfoItem),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum InfoItem {
    Links,
    MonitoredBy,
    TrapExit,
    MessageQueueLen,
    RegisteredName,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MonitorAliasMode {
    None,
    ExplicitUnalias,
    Demonitor,
    ReplyDemonitor,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinksCase {
    pub ops: Vec<LinksOp>,
}

/// Operations of the other node do nothing here: the test plays that node and
/// encodes the packets it sends.
pub fn encode_links_op(op: LinksOp) -> [u8; 5] {
    match op {
        LinksOp::Link(slot, target) => [0, slot, target, 0, 0],
        LinksOp::Unlink(slot, target) => [1, slot, target, 0, 0],
        LinksOp::TrapExit(slot, flag) => [2, slot, flag as u8, 0, 0],
        LinksOp::Monitor {
            slot,
            target,
            alias,
            by_name,
        } => [3, slot, target, alias as u8, by_name as u8],
        LinksOp::Demonitor {
            slot,
            reference,
            info,
            flush,
        } => [4, slot, reference, info as u8 | (flush as u8) << 1, 0],
        LinksOp::Alias { slot, reply } => [5, slot, reply as u8, 0, 0],
        LinksOp::Unalias(slot, reference) => [6, slot, reference, 0, 0],
        LinksOp::SendAlias {
            slot,
            reference,
            payload,
        } => [7, slot, reference, payload, 0],
        LinksOp::Process(slot) => [8, slot, 0, 0, 0],
        LinksOp::Receive(slot) => [9, slot, 0, 0, 0],
        LinksOp::Exit(slot, reason) => [10, slot, reason, 0, 0],
        LinksOp::Exit2(slot, target, reason) => [20, slot, target, reason, 0],
        LinksOp::Exit2Invalid(slot) => [21, slot, 0, 0, 0],
        LinksOp::Unregister(slot) => [22, slot, 0, 0, 0],
        LinksOp::Info(slot, target, query) => {
            let (kind, items) = match query {
                InfoQuery::Item(item) => (0, item as u8),
                InfoQuery::EmptyList => (1, 0),
                InfoQuery::List(item) => (2, item as u8),
                InfoQuery::Pair(first, second) => (3, first as u8 | (second as u8) << 4),
            };
            [11, slot, target, kind, items]
        }
        LinksOp::RemoteLink(..)
        | LinksOp::RemoteUnlink(..)
        | LinksOp::RemoteExit(..)
        | LinksOp::RemoteExit2(..)
        | LinksOp::RemoteSend(..)
        | LinksOp::RemoteMonitor { .. }
        | LinksOp::RemoteDemonitor(_)
        | LinksOp::FromRemote => [12, 0, 0, 0, 0],
        LinksOp::ToRemote(slot) => [13, slot, 0, 0, 0],
        LinksOp::ToRemoteDown(reference) => [13, 0, 1, reference, 0],
        LinksOp::Disconnect => [14, 0, 0, 0, 0],
        LinksOp::DisconnectReleased => [14, 1, 0, 0, 0],
        LinksOp::Connect => [15, 0, 0, 0, 0],
        LinksOp::ConnectDead => [15, 1, 0, 0, 0],
        LinksOp::SendRemote(slot, target, payload) => [16, slot, target, payload, 0],
        LinksOp::Exit2Remote(slot, target, reason) => [19, slot, target, reason, 0],
        LinksOp::AbortConnect(attempt) => [17, attempt, 0, 0, 0],
        LinksOp::NetKernel(running) => [18, running as u8, 0, 0, 0],
    }
}

#[ephyra::generator]
pub fn links_case_support(case: &LinksCase) -> bool {
    let is_remote = |slot| (LINKS_SLOTS..LINKS_OLD_SLOT).contains(&slot);
    let is_known = |target| target < LINKS_SLOTS || target == LINKS_OLD_LOCAL_SLOT;
    case.ops.len() <= 64
        && case.ops.iter().all(|op| match *op {
            LinksOp::Link(slot, target) | LinksOp::Unlink(slot, target) => {
                slot < LINKS_SLOTS && target <= LINKS_OLD_SLOT
            }
            LinksOp::Monitor { slot, target, .. } | LinksOp::Info(slot, target, _) => {
                slot < LINKS_SLOTS && target < LINKS_SLOTS
            }
            LinksOp::Exit(slot, reason) => slot < LINKS_SLOTS && reason <= 3,
            LinksOp::Exit2(slot, target, reason) => {
                slot < LINKS_SLOTS
                    && target < LINKS_SLOTS
                    && (reason <= 3 || reason == LINKS_KILL)
            }
            LinksOp::Exit2Invalid(slot) | LinksOp::Unregister(slot) => slot < LINKS_SLOTS,
            LinksOp::RemoteLink(slot, target) | LinksOp::RemoteUnlink(slot, target) => {
                is_remote(slot) && is_known(target)
            }
            LinksOp::RemoteSend(slot, target, _) => is_remote(slot) && is_known(target),
            LinksOp::RemoteMonitor { slot, target, .. } => is_remote(slot) && is_known(target),
            LinksOp::RemoteExit(slot, reason) => {
                is_remote(slot) && (reason <= 3 || reason == LINKS_KILL)
            }
            LinksOp::RemoteExit2(slot, target, reason) => {
                is_remote(slot) && is_known(target) && (reason <= 3 || reason == LINKS_KILL)
            }
            LinksOp::FromRemote
            | LinksOp::Disconnect
            | LinksOp::DisconnectReleased
            | LinksOp::Connect
            | LinksOp::ConnectDead
            | LinksOp::AbortConnect(_)
            | LinksOp::RemoteDemonitor(_)
            | LinksOp::ToRemoteDown(_)
            | LinksOp::NetKernel(_) => true,
            LinksOp::SendRemote(slot, target, _) => {
                slot < LINKS_SLOTS && (LINKS_SLOTS..=LINKS_OLD_SLOT).contains(&target)
            }
            LinksOp::Exit2Remote(slot, target, reason) => {
                slot < LINKS_SLOTS
                    && (LINKS_SLOTS..=LINKS_OLD_LOCAL_SLOT).contains(&target)
                    && (reason <= 3 || reason == LINKS_KILL)
            }
            LinksOp::ToRemote(slot) => is_remote(slot) || slot == LINKS_OLD_SLOT,
            LinksOp::TrapExit(slot, _)
            | LinksOp::Demonitor { slot, .. }
            | LinksOp::Alias { slot, .. }
            | LinksOp::Unalias(slot, _)
            | LinksOp::SendAlias { slot, .. }
            | LinksOp::Process(slot)
            | LinksOp::Receive(slot) => slot < LINKS_SLOTS,
        })
}

pub fn links_case_metrics(case: &LinksCase, _size: usize) -> Vec<(&'static str, f64)> {
    let count = |f: fn(&LinksOp) -> bool| case.ops.iter().filter(|op| f(op)).count() as f64;
    vec![
        ("ops", case.ops.len() as f64),
        ("links", count(|op| matches!(op, LinksOp::Link(..)))),
        ("unlinks", count(|op| matches!(op, LinksOp::Unlink(..)))),
        (
            "monitors",
            count(|op| matches!(op, LinksOp::Monitor { .. })),
        ),
        ("exits", count(|op| matches!(op, LinksOp::Exit(..)))),
        ("infos", count(|op| matches!(op, LinksOp::Info(..)))),
        (
            "remote",
            count(|op| matches!(op, LinksOp::FromRemote | LinksOp::ToRemote(_))),
        ),
        (
            "disconnects",
            count(|op| matches!(op, LinksOp::Disconnect | LinksOp::DisconnectReleased)),
        ),
        ("aborts", count(|op| matches!(op, LinksOp::AbortConnect(_)))),
    ]
}

#[ephyra::shrinker]
fn shrink_links_case(case: &LinksCase) -> Vec<LinksCase> {
    let len = case.ops.len();
    let mut ranges = Vec::new();
    if len > 3 {
        ranges.push(len / 2..len);
        ranges.push(0..len / 2);
    }
    ranges.extend((0..len).rev().map(|i| i..i + 1));
    let mut candidates = Vec::new();
    for range in ranges {
        let mut ops = case.ops.clone();
        ops.drain(range);
        candidates.push(LinksCase { ops });
    }
    candidates
}

#[ephyra::generator(links_case_support, metrics = links_case_metrics)]
pub fn links_cases() -> impl Gen<Value = LinksCase> {
    (|g: &mut Source| {
        let count = g.int(0usize..=40);
        // Few processes, so that operations often concern the same pair
        let slots = g.int(2u8..=LINKS_SLOTS);
        let has_remote = g.bool_with(0.6);
        let mut refs = 0u8;
        let mut remote_refs = 0u8;
        let mut ops = Vec::with_capacity(count);
        for _ in 0..count {
            let slot = g.int(0u8..slots);
            let other = (slot + g.int(1u8..slots)) % slots;
            let reference = if refs == 0 { 0 } else { g.int(0u8..refs) };
            let remote = g.int(LINKS_SLOTS..LINKS_OLD_SLOT);
            let linked = if has_remote && g.bool_with(0.5) {
                if g.bool_with(0.05) {
                    LINKS_OLD_SLOT
                } else {
                    remote
                }
            } else if g.bool_with(0.1) {
                slot
            } else {
                other
            };
            // Any process of the other node, or of its previous instance
            let remote_or_old = if g.bool_with(0.1) {
                LINKS_OLD_SLOT
            } else {
                remote
            };
            // Any process that the other node knows
            let known = if g.bool_with(0.1) {
                LINKS_OLD_LOCAL_SLOT
            } else {
                slot
            };
            let remote_reason = if g.bool_with(0.2) {
                LINKS_KILL
            } else {
                g.int(0u8..=3)
            };
            let local_reason = if g.bool_with(0.2) {
                LINKS_KILL
            } else {
                g.int(0u8..=3)
            };
            ops.push(match g.index(if has_remote { 58 } else { 23 }) {
                0..=2 => LinksOp::Link(slot, linked),
                3..=5 => LinksOp::Unlink(slot, linked),
                6 => LinksOp::TrapExit(slot, g.bool_with(0.7)),
                7..=8 => {
                    refs += 1;
                    LinksOp::Monitor {
                        slot,
                        target: if g.bool_with(0.1) { slot } else { other },
                        alias: *g.pick(&[
                            MonitorAliasMode::None,
                            MonitorAliasMode::ExplicitUnalias,
                            MonitorAliasMode::Demonitor,
                            MonitorAliasMode::ReplyDemonitor,
                        ]),
                        by_name: g.bool_with(0.3),
                    }
                }
                9 => {
                    refs += 1;
                    LinksOp::Alias {
                        slot,
                        reply: g.bool_with(0.5),
                    }
                }
                10..=11 if refs > 0 => LinksOp::Demonitor {
                    slot,
                    reference,
                    info: g.bool_with(0.5),
                    flush: g.bool_with(0.4),
                },
                12 if refs > 0 => LinksOp::Unalias(slot, reference),
                13 if refs > 0 => LinksOp::SendAlias {
                    slot,
                    reference,
                    payload: g.int(0u8..=9),
                },
                14 => LinksOp::Exit(slot, g.int(0u8..=3)),
                15..=16 => LinksOp::Receive(slot),
                17..=18 => {
                    let target = if g.bool_with(0.2) {
                        g.int(0u8..LINKS_SLOTS)
                    } else if g.bool_with(0.4) {
                        slot
                    } else {
                        other
                    };
                    LinksOp::Exit2(slot, target, local_reason)
                }
                19 => LinksOp::Exit2Invalid(slot),
                20..=22 => {
                    let mut item = || {
                        *g.pick(&[
                            InfoItem::Links,
                            InfoItem::MonitoredBy,
                            InfoItem::TrapExit,
                            InfoItem::MessageQueueLen,
                            InfoItem::RegisteredName,
                        ])
                    };
                    let (first, second) = (item(), item());
                    let query = match g.index(10) {
                        0..=4 => InfoQuery::Item(first),
                        5 => InfoQuery::EmptyList,
                        6 => InfoQuery::List(first),
                        _ => InfoQuery::Pair(first, second),
                    };
                    let target = if g.bool_with(0.3) { slot } else { other };
                    LinksOp::Info(slot, target, query)
                }
                23..=24 => LinksOp::RemoteLink(remote, known),
                25..=26 => LinksOp::RemoteUnlink(remote, known),
                27 => LinksOp::RemoteExit(remote, remote_reason),
                28..=30 => LinksOp::FromRemote,
                31..=34 => LinksOp::ToRemote(remote_or_old),
                35 => LinksOp::Disconnect,
                36 => LinksOp::DisconnectReleased,
                37..=39 => LinksOp::Connect,
                40..=41 => LinksOp::SendRemote(slot, remote_or_old, g.int(0u8..=9)),
                42..=43 => LinksOp::AbortConnect(if g.bool_with(0.7) { 0 } else { g.int(1u8..=2) }),
                44 => match g.index(3) {
                    0 => LinksOp::ConnectDead,
                    1 => LinksOp::NetKernel(false),
                    _ => LinksOp::NetKernel(true),
                },
                45..=46 => LinksOp::RemoteSend(remote, known, g.int(0u8..=9)),
                47..=49 => {
                    remote_refs += 1;
                    LinksOp::RemoteMonitor {
                        slot: remote,
                        target: known,
                        by_name: g.bool_with(0.5),
                    }
                }
                50 if remote_refs > 0 => LinksOp::RemoteDemonitor(g.int(0u8..remote_refs)),
                54..=55 => LinksOp::RemoteExit2(remote, known, remote_reason),
                56..=57 => {
                    let target = if g.bool_with(0.1) {
                        LINKS_OLD_LOCAL_SLOT
                    } else {
                        remote_or_old
                    };
                    LinksOp::Exit2Remote(slot, target, remote_reason)
                }
                51..=53 if remote_refs > 0 => LinksOp::ToRemoteDown(g.int(0u8..remote_refs)),
                _ => LinksOp::Process(slot),
            });
            // Connect again while signals about the lost connection are pending
            if matches!(
                ops.last(),
                Some(LinksOp::Disconnect | LinksOp::DisconnectReleased)
            ) && ops.len() < count
                && g.bool_with(0.4)
            {
                ops.push(LinksOp::Connect);
            }
            // Packets are handled in order: do not leave too many before this one
            if matches!(
                ops.last(),
                Some(
                    LinksOp::RemoteMonitor { .. }
                        | LinksOp::RemoteDemonitor(_)
                        | LinksOp::RemoteExit2(..)
                )
            ) && ops.len() < count
                && g.bool_with(0.6)
            {
                ops.push(LinksOp::FromRemote);
            }
            // The caller waits for the answer, let it continue most of the time
            if matches!(ops.last(), Some(LinksOp::Info(_, target, _)) if *target != slot)
                && ops.len() < count
                && g.bool_with(0.6)
            {
                ops.push(LinksOp::Process(other));
                ops.push(LinksOp::Process(slot));
            }
        }
        LinksCase { ops }
    })
    .with_shrink(shrink_links_case)
}

// ---------------------------------------------------------------------------
// bitstring float helpers
// ---------------------------------------------------------------------------

const BITSTRING_FLOAT_FLAGS: [u32; 4] = [0, 2, 0x10, 0x12];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FloatFieldExtractCase {
    pub bytes: Vec<u8>,
    pub offset: usize,
    pub width: u32,
    pub flags: u32,
}

impl FloatFieldExtractCase {
    pub fn size(&self) -> u64 {
        (self.bytes.len() + self.offset + self.width as usize) as u64
    }
}

#[ephyra::generator]
pub fn float_field_extract_case_support(case: &FloatFieldExtractCase) -> bool {
    case.bytes.len() <= 32
        && matches!(case.width, 16 | 32 | 64)
        && BITSTRING_FLOAT_FLAGS.contains(&case.flags)
        && case.offset + case.width as usize <= case.bytes.len() * 8
}

pub fn float_field_extract_case_metrics(
    case: &FloatFieldExtractCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        ("offset", case.offset as f64),
        ("width", case.width as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_float_field_extract_case(case: &FloatFieldExtractCase) -> Vec<FloatFieldExtractCase> {
    let mut out = Vec::new();
    if case.offset != 0 {
        out.push(FloatFieldExtractCase {
            offset: 0,
            ..case.clone()
        });
    }
    if case.width != 16 {
        out.push(FloatFieldExtractCase {
            width: 16,
            ..case.clone()
        });
    }
    let min_len = bits_to_bytes(case.offset + case.width as usize);
    if case.bytes.len() > min_len {
        out.push(FloatFieldExtractCase {
            bytes: case.bytes[..min_len].to_vec(),
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    float_field_extract_case_support,
    metrics = float_field_extract_case_metrics
)]
pub fn float_field_extract_cases() -> impl Gen<Value = FloatFieldExtractCase> {
    (|g: &mut Source| {
        let width = *g.pick(&[16u32, 32, 64]);
        let flags = *g.pick(&BITSTRING_FLOAT_FLAGS);
        let min_len = (width as usize) / 8;
        let len = match g.index(4) {
            0 => min_len,
            1 => {
                let picked = *g.pick(&[4usize, 8, 16, 32]);
                picked.max(min_len).min(32)
            }
            2 => g.int(min_len..=32),
            _ => g.int(min_len..=min_len + 8).min(32),
        };
        let max_offset = len * 8 - width as usize;
        let offset = if max_offset == 0 {
            0
        } else {
            match g.index(3) {
                0 => {
                    let picked = *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24, 31]);
                    picked.min(max_offset)
                }
                1 => g.int(0..=max_offset),
                _ => draw_edge_usize(g, max_offset),
            }
        };
        let bytes = if g.bool_with(0.5) {
            (0..len)
                .map(|_| match g.index(4) {
                    0 => 0,
                    1 => 0xFF,
                    2 => *g.pick(&[0x7F, 0x80, 0x3F, 0xC0, 0x00, 0x01]),
                    _ => g.int(0u8..=255),
                })
                .collect()
        } else {
            (0..len).map(|_| g.int(0u8..=255)).collect()
        };
        FloatFieldExtractCase {
            bytes,
            offset,
            width,
            flags,
        }
    })
    .with_shrink(shrink_float_field_extract_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FloatFieldInsertCase {
    pub bits: u64,
    pub width: u32,
    pub flags: u32,
    pub offset: usize,
    pub initial: Vec<u8>,
}

impl FloatFieldInsertCase {
    pub fn size(&self) -> u64 {
        (self.initial.len() + self.offset + self.width as usize) as u64
    }
}

#[ephyra::generator]
pub fn float_field_insert_case_support(case: &FloatFieldInsertCase) -> bool {
    f64::from_bits(case.bits).is_finite()
        && matches!(case.width, 32 | 64)
        && BITSTRING_FLOAT_FLAGS.contains(&case.flags)
        && case.initial.len() <= 32
        && case.offset + case.width as usize <= case.initial.len() * 8
}

pub fn float_field_insert_case_metrics(
    case: &FloatFieldInsertCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.initial.len() as f64),
        ("offset", case.offset as f64),
        ("width", case.width as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_float_field_insert_case(case: &FloatFieldInsertCase) -> Vec<FloatFieldInsertCase> {
    let mut out = Vec::new();
    if case.bits != 0 {
        out.push(FloatFieldInsertCase {
            bits: 0,
            ..case.clone()
        });
    }
    if case.offset != 0 {
        out.push(FloatFieldInsertCase {
            offset: 0,
            ..case.clone()
        });
    }
    if case.width != 32 {
        out.push(FloatFieldInsertCase {
            width: 32,
            ..case.clone()
        });
    }
    let min_len = bits_to_bytes(case.offset + case.width as usize);
    if case.initial.len() > min_len {
        out.push(FloatFieldInsertCase {
            initial: case.initial[..min_len].to_vec(),
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    float_field_insert_case_support,
    metrics = float_field_insert_case_metrics
)]
pub fn float_field_insert_cases() -> impl Gen<Value = FloatFieldInsertCase> {
    (|g: &mut Source| {
        let width = if g.bool_with(0.5) { 32 } else { 64 };
        let flags = *g.pick(&BITSTRING_FLOAT_FLAGS);
        let bits = match g.index(6) {
            0 => *g.pick(&[
                0.0f64.to_bits(),
                (-0.0f64).to_bits(),
                1.0f64.to_bits(),
                (-1.5f64).to_bits(),
                3.14159f64.to_bits(),
                f64::MAX.to_bits(),
                f64::MIN_POSITIVE.to_bits(),
                f64::from_bits(1).to_bits(),
            ]),
            1 => draw_finite_float_bits(g),
            2 => ((g.int(-100_000i32..=100_000) as f64) / 100.0).to_bits(),
            3 => ((g.int(-1_000_000i32..=1_000_000) as f64) * 1.0e20).to_bits(),
            _ => draw_finite_float_bits(g),
        };
        let bits = if f64::from_bits(bits).is_finite() {
            bits
        } else {
            0
        };
        let min_len = (width as usize) / 8;
        let len = match g.index(3) {
            0 => min_len,
            1 => g.int(min_len..=min_len + 8).min(32),
            _ => g.int(min_len..=32),
        };
        let max_offset = len * 8 - width as usize;
        let offset = if max_offset == 0 {
            0
        } else {
            match g.index(3) {
                0 => {
                    let picked = *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24, 31]);
                    picked.min(max_offset)
                }
                1 => g.int(0..=max_offset),
                _ => draw_edge_usize(g, max_offset),
            }
        };
        let initial: Vec<u8> = (0..len)
            .map(|_| *g.pick(&[0x00u8, 0xFF, 0x5A, 0xA5, 0x01, 0x80]))
            .collect();
        FloatFieldInsertCase {
            bits,
            width,
            flags,
            offset,
            initial,
        }
    })
    .with_shrink(shrink_float_field_insert_case)
}

/// Finite half-precision bit pattern for insert_f16 round-trip coverage.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HalfInsertCase {
    pub raw: u16,
    pub offset: usize,
    pub flags: u32,
    pub initial: Vec<u8>,
}

impl HalfInsertCase {
    pub fn size(&self) -> u64 {
        (self.initial.len() + self.offset) as u64
    }
}

fn half_is_finite(raw: u16) -> bool {
    ((raw >> 10) & 0x1F) != 0x1F
}

#[ephyra::generator]
pub fn half_insert_case_support(case: &HalfInsertCase) -> bool {
    half_is_finite(case.raw)
        && BITSTRING_FLOAT_FLAGS.contains(&case.flags)
        && case.initial.len() <= 32
        && case.offset + 16 <= case.initial.len() * 8
}

pub fn half_insert_case_metrics(case: &HalfInsertCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.initial.len() as f64),
        ("offset", case.offset as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_half_insert_case(case: &HalfInsertCase) -> Vec<HalfInsertCase> {
    let mut out = Vec::new();
    if case.raw != 0 {
        out.push(HalfInsertCase {
            raw: 0,
            ..case.clone()
        });
    }
    if case.offset != 0 {
        out.push(HalfInsertCase {
            offset: 0,
            ..case.clone()
        });
    }
    let min_len = bits_to_bytes(case.offset + 16);
    if case.initial.len() > min_len {
        out.push(HalfInsertCase {
            initial: case.initial[..min_len].to_vec(),
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    half_insert_case_support,
    metrics = half_insert_case_metrics
)]
pub fn half_insert_cases() -> impl Gen<Value = HalfInsertCase> {
    (|g: &mut Source| {
        let raw = loop {
            let candidate = match g.index(5) {
                0 => *g.pick(&[0x0000u16, 0x8000, 0x3C00, 0xBC00, 0x0400, 0x7BFF]),
                1 => g.int(0x0400u16..=0x7BFF),
                2 => g.int(0x8400u16..=0xFBFF),
                3 => g.int(0u16..=0xFFFF),
                _ => ((g.int(0u32..=0x00FF) << 8) | g.int(0u32..=0x00FF)) as u16,
            };
            if half_is_finite(candidate) {
                break candidate;
            }
        };
        let flags = *g.pick(&BITSTRING_FLOAT_FLAGS);
        let len = match g.index(3) {
            0 => 2,
            1 => g.int(2usize..=10).min(32),
            _ => g.int(2usize..=32),
        };
        let max_offset = len * 8 - 16;
        let offset = if max_offset == 0 {
            0
        } else {
            let picked = *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24]);
            picked.min(max_offset)
        };
        let initial: Vec<u8> = (0..len)
            .map(|_| *g.pick(&[0x00u8, 0xFF, 0x5A, 0xA5]))
            .collect();
        HalfInsertCase {
            raw,
            offset,
            flags,
            initial,
        }
    })
    .with_shrink(shrink_half_insert_case)
}

// ---------------------------------------------------------------------------
// bitstring bigint field helpers
// ---------------------------------------------------------------------------

const BIGINT_FIELD_FLAGS: [u32; 8] = [0, 2, 4, 6, 0x10, 0x12, 0x14, 0x16];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BigintFieldInsertCase {
    pub offset: usize,
    pub n: usize,
    pub flags: u32,
    pub digits: Vec<u32>,
    pub sign: i32,
    pub initial: Vec<u8>,
}

impl BigintFieldInsertCase {
    pub fn size(&self) -> u64 {
        (self.offset + self.n + self.initial.len() + self.digits.len()) as u64
    }
}

#[ephyra::generator]
pub fn bigint_field_insert_case_support(case: &BigintFieldInsertCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.digits)
        && valid_sign(case.sign)
        && (!magnitude_is_zero(&case.digits) || case.sign == INTN_POSITIVE)
        && BIGINT_FIELD_FLAGS.contains(&case.flags)
        && case.initial.len() <= 32
        && case.n <= 256
        && case.offset + case.n <= case.initial.len() * 8
}

pub fn bigint_field_insert_case_metrics(
    case: &BigintFieldInsertCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.initial.len() as f64),
        ("offset", case.offset as f64),
        ("n", case.n as f64),
        ("digits_len", case.digits.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_bigint_field_insert_case(case: &BigintFieldInsertCase) -> Vec<BigintFieldInsertCase> {
    let mut out = Vec::new();
    if case.digits != vec![0] {
        out.push(BigintFieldInsertCase {
            digits: vec![0],
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.sign != INTN_POSITIVE {
        out.push(BigintFieldInsertCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.flags != 0 {
        out.push(BigintFieldInsertCase {
            flags: 0,
            ..case.clone()
        });
    }
    if case.offset != 0 {
        out.push(BigintFieldInsertCase {
            offset: 0,
            ..case.clone()
        });
    }
    if case.n != 0 {
        out.push(BigintFieldInsertCase {
            n: 0,
            ..case.clone()
        });
        if case.n > 1 {
            out.push(BigintFieldInsertCase {
                n: case.n / 2,
                ..case.clone()
            });
        }
    }
    let min_len = bits_to_bytes(case.offset + case.n);
    if case.initial.len() > min_len {
        out.push(BigintFieldInsertCase {
            initial: case.initial[..min_len].to_vec(),
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    bigint_field_insert_case_support,
    metrics = bigint_field_insert_case_metrics
)]
pub fn bigint_field_insert_cases() -> impl Gen<Value = BigintFieldInsertCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let digits = trimmed_digits(&draw_digits(g, len));
        let sign = if magnitude_is_zero(&digits) {
            INTN_POSITIVE
        } else {
            draw_sign(g)
        };
        let flags = *g.pick(&BIGINT_FIELD_FLAGS);
        let n = match g.index(4) {
            0 => *g.pick(&[
                0usize, 1, 7, 8, 9, 15, 16, 31, 32, 33, 63, 64, 65, 127, 128, 129, 200, 255, 256,
            ]),
            1 => g.int(0usize..=128),
            2 => g.int(0usize..=256),
            _ => g.int(0usize..=32),
        };
        let n = n.min(256);
        let offset = if g.bool_with(0.5) {
            *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24, 31, 32])
        } else {
            0
        };
        let n = n.min(256usize.saturating_sub(offset));
        let min_len = bits_to_bytes(offset + n);
        let extra = if g.bool_with(0.3) && min_len < 32 {
            g.int(0usize..=(32 - min_len).min(2))
        } else {
            0
        };
        let binary_size = min_len + extra;
        let initial = (0..binary_size)
            .map(|_| *g.pick(&[0x00u8, 0xFF, 0x5A, 0xA5, 0x01, 0x80]))
            .collect();
        BigintFieldInsertCase {
            offset,
            n,
            flags,
            digits,
            sign,
            initial,
        }
    })
    .with_shrink(shrink_bigint_field_insert_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BigintFieldExtractCase {
    pub bytes: Vec<u8>,
    pub offset: usize,
    pub n: usize,
    pub flags: u32,
}

impl BigintFieldExtractCase {
    pub fn size(&self) -> u64 {
        (self.bytes.len() + self.offset + self.n) as u64
    }
}

#[ephyra::generator]
pub fn bigint_field_extract_case_support(case: &BigintFieldExtractCase) -> bool {
    case.bytes.len() <= 32
        && case.n <= 256
        && BIGINT_FIELD_FLAGS.contains(&case.flags)
        && case.offset <= case.bytes.len() * 8
        && case.offset + case.n <= case.bytes.len() * 8
}

pub fn bigint_field_extract_case_metrics(
    case: &BigintFieldExtractCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        ("offset", case.offset as f64),
        ("n", case.n as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_bigint_field_extract_case(case: &BigintFieldExtractCase) -> Vec<BigintFieldExtractCase> {
    let mut out = Vec::new();
    if case.flags != 0 {
        out.push(BigintFieldExtractCase {
            flags: 0,
            ..case.clone()
        });
    }
    if case.offset != 0 {
        out.push(BigintFieldExtractCase {
            offset: 0,
            ..case.clone()
        });
    }
    if case.n != 0 {
        out.push(BigintFieldExtractCase {
            n: 0,
            ..case.clone()
        });
        if case.n > 1 {
            out.push(BigintFieldExtractCase {
                n: case.n / 2,
                ..case.clone()
            });
        }
    }
    let min_len = bits_to_bytes(case.offset + case.n);
    if case.bytes.len() > min_len {
        out.push(BigintFieldExtractCase {
            bytes: case.bytes[..min_len].to_vec(),
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    bigint_field_extract_case_support,
    metrics = bigint_field_extract_case_metrics
)]
pub fn bigint_field_extract_cases() -> impl Gen<Value = BigintFieldExtractCase> {
    (|g: &mut Source| {
        let len = match g.index(4) {
            0 => *g.pick(&[1usize, 2, 4, 8, 16, 32]),
            1 => g.int(1usize..=8),
            2 => g.int(1usize..=16),
            _ => g.int(1usize..=32),
        };
        let max_bits = len * 8;
        let max_n = max_bits.min(256);
        let n = match g.index(4) {
            0 => {
                let picked = *g.pick(&[
                    0usize, 1, 7, 8, 9, 15, 16, 31, 32, 33, 63, 64, 65, 127, 128, 129, 200,
                ]);
                picked.min(max_n)
            }
            1 => g.int(0usize..=max_n),
            2 => g.int(0usize..=max_n.min(64)),
            _ => g.int(0usize..=max_n.min(16)),
        };
        let max_offset = max_bits - n;
        let offset = if max_offset == 0 {
            0
        } else {
            match g.index(3) {
                0 => {
                    let picked = *g.pick(&[0usize, 1, 7, 8, 9, 15, 16, 24, 31, 32]);
                    picked.min(max_offset)
                }
                1 => g.int(0..=max_offset),
                _ => draw_edge_usize(g, max_offset),
            }
        };
        let flags = *g.pick(&BIGINT_FIELD_FLAGS);
        let bytes = (0..len)
            .map(|_| {
                if g.bool_with(0.5) {
                    *g.pick(&[0x00u8, 0xFF, 0x80, 0x7F, 0x01, 0x5A, 0xA5])
                } else {
                    g.int(0u8..=255)
                }
            })
            .collect();
        BigintFieldExtractCase {
            bytes,
            offset,
            n,
            flags,
        }
    })
    .with_shrink(shrink_bigint_field_extract_case)
}

// ---------------------------------------------------------------------------
// bitstring integer fields
// ---------------------------------------------------------------------------

const INTEGER_FLAGS: [u32; 8] = [0, 2, 4, 6, 0x10, 0x12, 0x14, 0x16];

/// Input for `bitstring_extract_any_integer` and
/// `bitstring_insert_any_integer`.
///
/// The source and destination have exactly the bytes needed for the field, and
/// the destination starts zeroed as AtomVM binaries do when inserting.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntegerFieldCase {
    pub offset: usize,
    pub bit_count: usize,
    pub flags: u32,
    pub value: i64,
    pub src: Vec<u8>,
    pub dst: Vec<u8>,
}

impl IntegerFieldCase {
    pub fn size(&self) -> u64 {
        (self.offset + self.bit_count + self.src.len() + self.dst.len()) as u64
    }
}

#[ephyra::generator]
pub fn integer_field_case_support(case: &IntegerFieldCase) -> bool {
    let total = bits_to_bytes(case.offset + case.bit_count);
    case.offset <= 63
        && case.bit_count <= 64
        && INTEGER_FLAGS.contains(&case.flags)
        && case.src.len() == total
        && case.dst.len() == total
        && case.dst.iter().all(|&b| b == 0)
}

pub fn integer_field_case_metrics(
    case: &IntegerFieldCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("offset", case.offset as f64),
        ("bit_count", case.bit_count as f64),
        ("flags", case.flags as f64),
    ]
}

fn trimmed_field_case(
    case: &IntegerFieldCase,
    offset: usize,
    bit_count: usize,
    flags: u32,
    value: i64,
) -> IntegerFieldCase {
    let total = bits_to_bytes(offset + bit_count);
    let mut src = case.src.clone();
    src.resize(total, 0);
    src.truncate(total);
    IntegerFieldCase {
        offset,
        bit_count,
        flags,
        value,
        src,
        dst: vec![0; total],
    }
}

#[ephyra::shrinker]
fn shrink_integer_field_case(case: &IntegerFieldCase) -> Vec<IntegerFieldCase> {
    let mut out = Vec::new();
    if case.offset > 0 {
        out.push(trimmed_field_case(
            case,
            0,
            case.bit_count,
            case.flags,
            case.value,
        ));
        if case.offset > 1 {
            let half = case.offset / 2;
            out.push(trimmed_field_case(
                case,
                half,
                case.bit_count,
                case.flags,
                case.value,
            ));
        }
    }
    if case.bit_count > 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            0,
            case.flags,
            case.value,
        ));
        if case.bit_count > 1 {
            out.push(trimmed_field_case(
                case,
                case.offset,
                case.bit_count / 2,
                case.flags,
                case.value,
            ));
        }
    }
    if case.flags != 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            case.bit_count,
            0,
            case.value,
        ));
    }
    if case.value != 0 {
        out.push(trimmed_field_case(
            case,
            case.offset,
            case.bit_count,
            case.flags,
            0,
        ));
    }
    out
}

#[ephyra::generator(
    integer_field_case_support,
    metrics = integer_field_case_metrics
)]
pub fn integer_field_cases() -> impl Gen<Value = IntegerFieldCase> {
    (|g: &mut Source| {
        let offset = draw_edge_usize(g, 63);
        let bit_count = draw_edge_usize(g, 64);
        let flags = *g.pick(&INTEGER_FLAGS);
        let value = match g.index(6) {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MIN,
            4 => i64::MAX,
            _ => draw_u64(g) as i64,
        };
        let total = bits_to_bytes(offset + bit_count);
        IntegerFieldCase {
            offset,
            bit_count,
            flags,
            value,
            src: draw_bytes(g, total),
            dst: vec![0; total],
        }
    })
    .with_shrink(shrink_integer_field_case)
}

// ---------------------------------------------------------------------------
// UTF-8 / UTF-16 / UTF-32 bitstring helpers
// ---------------------------------------------------------------------------

const CODEPOINT_EDGES: [u32; 18] = [
    0,
    1,
    0x7F,
    0x80,
    0x7FF,
    0x800,
    0xD7FF,
    0xD800,
    0xDBFF,
    0xDC00,
    0xDFFF,
    0xE000,
    0xFFFF,
    0x10000,
    0x10FFFF,
    0x110000,
    0x10FFFF + 1,
    0xFFFF_FFFF,
];

const CODEPOINT_FLAGS: [u32; 4] = [0, 2, 0x10, 0x12];

/// Codepoint and endianness flags for the `bitstring_utf*_encode` helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CodepointCase {
    pub codepoint: u32,
    pub flags: u32,
}

impl CodepointCase {
    pub fn size(&self) -> u64 {
        self.codepoint as u64
    }
}

#[ephyra::generator]
pub fn codepoint_case_support(case: &CodepointCase) -> bool {
    CODEPOINT_FLAGS.contains(&case.flags)
}

pub fn codepoint_case_metrics(case: &CodepointCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("codepoint", case.codepoint as f64),
        ("flags", case.flags as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_codepoint_case(case: &CodepointCase) -> Vec<CodepointCase> {
    let mut out = Vec::new();
    if case.codepoint != 0 {
        out.push(CodepointCase {
            codepoint: 0,
            flags: case.flags,
        });
        if case.codepoint > 1 {
            out.push(CodepointCase {
                codepoint: case.codepoint / 2,
                flags: case.flags,
            });
        }
    }
    if case.flags != 0 {
        out.push(CodepointCase {
            codepoint: case.codepoint,
            flags: 0,
        });
    }
    out
}

#[ephyra::generator(
    codepoint_case_support,
    metrics = codepoint_case_metrics
)]
pub fn codepoint_cases() -> impl Gen<Value = CodepointCase> {
    (|g: &mut Source| {
        let codepoint = match g.index(5) {
            0 => CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())],
            1 => g.int(0u32..=0x10FFFF),
            2 => 0xD800 + g.int(0u32..=(0xDFFF - 0xD800)),
            3 => 0x10000 + g.int(0u32..=(0x10FFFF - 0x10000)),
            _ => g.int(0u32..=u32::MAX),
        };
        let flags = *g.pick(&CODEPOINT_FLAGS);
        CodepointCase { codepoint, flags }
    })
    .with_shrink(shrink_codepoint_case)
}

/// Bytes for decoding UTF-16/UTF-32 and for the unicode buffer helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EncodedBytesCase {
    pub bytes: Vec<u8>,
}

impl EncodedBytesCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn encoded_bytes_case_support(case: &EncodedBytesCase) -> bool {
    case.bytes.len() <= 12
}

pub fn encoded_bytes_case_metrics(
    case: &EncodedBytesCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_encoded_bytes_case(case: &EncodedBytesCase) -> Vec<EncodedBytesCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(EncodedBytesCase { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(EncodedBytesCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(EncodedBytesCase {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

fn push_u16(bytes: &mut Vec<u8>, unit: u16, little_endian: bool) {
    let hi = (unit >> 8) as u8;
    let lo = unit as u8;
    if little_endian {
        bytes.push(lo);
        bytes.push(hi);
    } else {
        bytes.push(hi);
        bytes.push(lo);
    }
}

fn push_u32(bytes: &mut Vec<u8>, value: u32, little_endian: bool) {
    let b = [
        (value >> 24) as u8,
        (value >> 16) as u8,
        (value >> 8) as u8,
        value as u8,
    ];
    if little_endian {
        bytes.extend_from_slice(&[b[3], b[2], b[1], b[0]]);
    } else {
        bytes.extend_from_slice(&b);
    }
}

fn encode_utf16_units(cp: u32) -> Option<[u16; 2]> {
    if cp > 0x10FFFF || (0xD800..=0xDFFF).contains(&cp) {
        return None;
    }
    let ch = char::from_u32(cp)?;
    let mut buf = [0u16; 2];
    let units = ch.encode_utf16(&mut buf);
    if units.len() == 1 {
        Some([units[0], 0])
    } else {
        Some([units[0], units[1]])
    }
}

#[ephyra::generator(
    encoded_bytes_case_support,
    metrics = encoded_bytes_case_metrics
)]
pub fn encoded_bytes_cases() -> impl Gen<Value = EncodedBytesCase> {
    (|g: &mut Source| {
        let mut bytes = Vec::new();
        match g.index(7) {
            0 => {}
            1 => {
                let len = g.int(0usize..=12);
                for _ in 0..len {
                    if g.bool_with(0.5) {
                        bytes.push(*g.pick(&INTERESTING_BYTES));
                    } else {
                        bytes.push(g.int(0u8..=255));
                    }
                }
            }
            2 => {
                let cp = match g.index(4) {
                    0 => CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())],
                    1 => g.int(0u32..=0x10FFFF),
                    2 => 0xD800 + g.int(0u32..=0x7FF),
                    _ => g.int(0u32..=0xFFFF),
                };
                let little = g.bool_with(0.5);
                if let Some(units) = encode_utf16_units(cp) {
                    push_u16(&mut bytes, units[0], little);
                    if units[1] != 0 || cp >= 0x10000 {
                        push_u16(&mut bytes, units[1], little);
                    }
                } else {
                    let unit = cp as u16;
                    push_u16(&mut bytes, unit, little);
                    push_u16(&mut bytes, g.int(0u16..=0xFFFF), little);
                    push_u16(&mut bytes, g.int(0u16..=0xFFFF), little);
                }
                if g.bool_with(0.25) {
                    bytes.push(g.int(0u8..=255));
                }
            }
            3 => {
                let little = g.bool_with(0.5);
                let unit = *g.pick(&[
                    0x0000u16, 0xD7FF, 0xD800, 0xDBFF, 0xDC00, 0xDFFF, 0xE000, 0xFFFF,
                ]);
                let second = *g.pick(&[0x0000u16, 0xDC00, 0xDFFF, 0xD800, 0xFFFF, 0x0041]);
                push_u16(&mut bytes, unit, little);
                push_u16(&mut bytes, second, little);
            }
            4 => {
                let little = g.bool_with(0.5);
                let cp = CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())];
                push_u32(&mut bytes, cp, little);
                let extra = g.int(0usize..=4);
                for _ in 0..extra {
                    bytes.push(g.int(0u8..=255));
                }
            }
            5 => {
                let little = g.bool_with(0.5);
                let word = if g.bool_with(0.5) {
                    CODEPOINT_EDGES[g.index(CODEPOINT_EDGES.len())]
                } else {
                    g.int(0u32..=u32::MAX)
                };
                push_u32(&mut bytes, word, little);
                if g.bool_with(0.5) {
                    bytes.pop();
                }
            }
            _ => {
                let word = g.int(0u32..=0xFFFF);
                let little = g.bool_with(0.5);
                push_u32(&mut bytes, word, little);
            }
        }
        EncodedBytesCase { bytes }
    })
    .with_shrink(shrink_encoded_bytes_case)
}

// ---------------------------------------------------------------------------
// UTF-8 decode / validation
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Utf8DecodeResult {
    Success,
    Fail,
    Incomplete,
}

impl Utf8DecodeResult {
    pub fn from_raw(raw: i32) -> Self {
        match raw {
            0 => Self::Success,
            1 => Self::Fail,
            2 => Self::Incomplete,
            other => panic!("unknown UnicodeTransformDecodeResult: {other}"),
        }
    }
}

/// Generate byte sequences biased toward valid UTF-8, with a fifth of the
/// inputs drawn from arbitrary/interesting bytes to exercise failure paths.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Utf8Case {
    pub bytes: Vec<u8>,
}

#[ephyra::generator]
pub fn utf8_case_support(case: &Utf8Case) -> bool {
    case.bytes.len() <= 24
}

pub fn utf8_case_metrics(case: &Utf8Case, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        (
            "valid",
            f64::from(u8::from(std::str::from_utf8(&case.bytes).is_ok())),
        ),
    ]
}

#[ephyra::shrinker]
fn shrink_utf8_case(case: &Utf8Case) -> Vec<Utf8Case> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(Utf8Case { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(Utf8Case {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(Utf8Case {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

fn push_char(bytes: &mut Vec<u8>, codepoint: u32) {
    let ch = char::from_u32(codepoint).expect("generator draws valid scalar values");
    let mut buf = [0u8; 4];
    bytes.extend_from_slice(ch.encode_utf8(&mut buf).as_bytes());
}

const INTERESTING_BYTES: [u8; 16] = [
    0x00, 0x01, 0x7F, 0x80, 0xBF, 0xC0, 0xC2, 0xDF, 0xE0, 0xED, 0xEF, 0xF0, 0xF4, 0xF5, 0xFE, 0xFF,
];

#[ephyra::generator(utf8_case_support, metrics = utf8_case_metrics)]
pub fn utf8_cases() -> impl Gen<Value = Utf8Case> {
    (|g: &mut Source| {
        let mut bytes = Vec::new();
        match g.index(6) {
            0 => {
                let count = g.int(0usize..=12);
                for _ in 0..count {
                    bytes.push(g.int(0x20u8..=0x7E));
                }
            }
            1 => {
                let count = g.int(0usize..=6);
                for _ in 0..count {
                    push_char(&mut bytes, g.int(0u32..=0x7FF));
                }
            }
            2 => {
                let count = g.int(0usize..=4);
                for _ in 0..count {
                    let codepoint = if g.bool_with(0.5) {
                        g.int(0x800u32..=0xD7FF)
                    } else {
                        g.int(0xE000u32..=0xFFFF)
                    };
                    push_char(&mut bytes, codepoint);
                }
            }
            3 => {
                let count = g.int(0usize..=2);
                for _ in 0..count {
                    push_char(&mut bytes, g.int(0x10000u32..=0x10FFFF));
                }
            }
            4 => {
                let count = g.int(0usize..=16);
                for _ in 0..count {
                    if g.bool_with(0.5) {
                        bytes.push(*g.pick(&INTERESTING_BYTES));
                    } else {
                        bytes.push(g.int(0u8..=255));
                    }
                }
            }
            _ => {
                let count = g.int(1usize..=8);
                for _ in 0..count {
                    let codepoint = if g.bool_with(0.5) {
                        g.int(0u32..=0x7F)
                    } else if g.bool_with(0.5) {
                        g.int(0x80u32..=0x7FF)
                    } else if g.bool_with(0.5) {
                        g.int(0x800u32..=0xD7FF)
                    } else {
                        g.int(0xE000u32..=0xFFFF)
                    };
                    push_char(&mut bytes, codepoint);
                }
            }
        }
        Utf8Case { bytes }
    })
    .with_shrink(shrink_utf8_case)
}

// ---------------------------------------------------------------------------
// intn (multi-precision integers)
// ---------------------------------------------------------------------------

pub const INTN_POSITIVE: i32 = 0;
pub const INTN_NEGATIVE: i32 = 4;
pub const INTN_MAX_IN_LEN: usize = 8;
pub const INTN_MAX_RES_LEN: usize = 11;

fn draw_digits(g: &mut Source, len: usize) -> Vec<u32> {
    (0..len)
        .map(|_| match g.index(8) {
            0 => 0,
            1 => 1,
            2 => u32::MAX,
            3 => 0x8000_0000,
            4 => 0x7FFF_FFFF,
            5 => 0xFFFF,
            _ => g.int(0u32..=u32::MAX),
        })
        .collect()
}

fn draw_digit_len(g: &mut Source, max: usize) -> usize {
    if g.bool_with(0.5) {
        g.int(1usize..=max)
    } else {
        let edges = [1, 2, 3, 4, max - 1, max];
        edges[g.index(edges.len())]
    }
}

fn draw_sign(g: &mut Source) -> i32 {
    if g.bool_with(0.5) {
        INTN_POSITIVE
    } else {
        INTN_NEGATIVE
    }
}

/// Compare two digit arrays by magnitude, ignoring leading zero digits.
pub fn compare_magnitudes(a: &[u32], b: &[u32]) -> i32 {
    let mut a_len = a.len();
    while a_len > 0 && a[a_len - 1] == 0 {
        a_len -= 1;
    }
    let mut b_len = b.len();
    while b_len > 0 && b[b_len - 1] == 0 {
        b_len -= 1;
    }
    if a_len != b_len {
        return if a_len > b_len { 1 } else { -1 };
    }
    for i in (0..a_len).rev() {
        if a[i] != b[i] {
            return if a[i] > b[i] { 1 } else { -1 };
        }
    }
    0
}

/// Two signed multi-precision integers for binary arithmetic/bitwise operations.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnBinaryCase {
    pub a: Vec<u32>,
    pub a_sign: i32,
    pub b: Vec<u32>,
    pub b_sign: i32,
}

impl IntnBinaryCase {
    pub fn size(&self) -> u64 {
        ((self.a.len() + self.b.len()) * 32) as u64
    }
}

fn valid_sign(sign: i32) -> bool {
    sign == INTN_POSITIVE || sign == INTN_NEGATIVE
}

#[ephyra::generator]
pub fn intn_binary_case_support(case: &IntnBinaryCase) -> bool {
    !case.a.is_empty()
        && case.a.len() <= INTN_MAX_IN_LEN
        && !case.b.is_empty()
        && case.b.len() <= INTN_MAX_IN_LEN
        && valid_sign(case.a_sign)
        && valid_sign(case.b_sign)
        && (!magnitude_is_zero(&case.a) || case.a_sign == INTN_POSITIVE)
        && (!magnitude_is_zero(&case.b) || case.b_sign == INTN_POSITIVE)
}

pub fn intn_binary_case_metrics(case: &IntnBinaryCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
        ("a_sign", case.a_sign as f64),
        ("b_sign", case.b_sign as f64),
    ]
}

fn trimmed_digits(digits: &[u32]) -> Vec<u32> {
    let mut len = digits.len();
    while len > 1 && digits[len - 1] == 0 {
        len -= 1;
    }
    digits[..len].to_vec()
}

fn canonical_sign(digits: &[u32], sign: i32) -> i32 {
    if magnitude_is_zero(digits) {
        INTN_POSITIVE
    } else {
        sign
    }
}

#[ephyra::shrinker]
fn shrink_intn_binary_case(case: &IntnBinaryCase) -> Vec<IntnBinaryCase> {
    let mut out = Vec::new();
    let a_trim = trimmed_digits(&case.a);
    let b_trim = trimmed_digits(&case.b);
    if a_trim.len() < case.a.len() {
        out.push(IntnBinaryCase {
            a: a_trim.clone(),
            a_sign: canonical_sign(&a_trim, case.a_sign),
            ..case.clone()
        });
    }
    if a_trim.len() > 1 {
        let half = (a_trim.len() / 2).max(1);
        let a = a_trim[..half].to_vec();
        out.push(IntnBinaryCase {
            a_sign: canonical_sign(&a, case.a_sign),
            a,
            ..case.clone()
        });
    } else if a_trim[0] != 0 {
        out.push(IntnBinaryCase {
            a: vec![0],
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if b_trim.len() < case.b.len() {
        out.push(IntnBinaryCase {
            b: b_trim.clone(),
            b_sign: canonical_sign(&b_trim, case.b_sign),
            ..case.clone()
        });
    }
    if b_trim.len() > 1 {
        let half = (b_trim.len() / 2).max(1);
        let b = b_trim[..half].to_vec();
        out.push(IntnBinaryCase {
            b_sign: canonical_sign(&b, case.b_sign),
            b,
            ..case.clone()
        });
    } else if b_trim[0] != 0 {
        out.push(IntnBinaryCase {
            b: vec![0],
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.a_sign != INTN_POSITIVE {
        out.push(IntnBinaryCase {
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.b_sign != INTN_POSITIVE {
        out.push(IntnBinaryCase {
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_binary_case_support,
    metrics = intn_binary_case_metrics
)]
pub fn intn_binary_cases() -> impl Gen<Value = IntnBinaryCase> {
    (|g: &mut Source| {
        let a_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let b_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut a = draw_digits(g, a_len);
        let mut b = draw_digits(g, b_len);
        if g.bool_with(0.1) && a.len() > 1 {
            let last = a.len() - 1;
            a[last] = 0;
        }
        if g.bool_with(0.1) && b.len() > 1 {
            let last = b.len() - 1;
            b[last] = 0;
        }
        let mut a_sign = draw_sign(g);
        let mut b_sign = draw_sign(g);
        if magnitude_is_zero(&a) {
            a_sign = INTN_POSITIVE;
        }
        if magnitude_is_zero(&b) {
            b_sign = INTN_POSITIVE;
        }
        IntnBinaryCase {
            a,
            a_sign,
            b,
            b_sign,
        }
    })
    .with_shrink(shrink_intn_binary_case)
}

/// Signed division inputs with a non-zero divisor and |a| >= |b|.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnDivisionCase {
    pub a: Vec<u32>,
    pub a_sign: i32,
    pub b: Vec<u32>,
    pub b_sign: i32,
}

impl IntnDivisionCase {
    pub fn size(&self) -> u64 {
        ((self.a.len() + self.b.len()) * 32) as u64
    }
}

fn magnitude_is_zero(digits: &[u32]) -> bool {
    digits.iter().all(|&d| d == 0)
}

#[ephyra::generator]
pub fn intn_division_case_support(case: &IntnDivisionCase) -> bool {
    !case.a.is_empty()
        && case.a.len() <= INTN_MAX_IN_LEN
        && !case.b.is_empty()
        && case.b.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.a)
        && normalized_digits(&case.b)
        && valid_sign(case.a_sign)
        && valid_sign(case.b_sign)
        && !magnitude_is_zero(&case.b)
        && compare_magnitudes(&case.a, &case.b) >= 0
}

pub fn intn_division_case_metrics(
    case: &IntnDivisionCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_division_case(case: &IntnDivisionCase) -> Vec<IntnDivisionCase> {
    let mut out = Vec::new();
    if case.a != case.b {
        out.push(IntnDivisionCase {
            a: case.b.clone(),
            ..case.clone()
        });
    }
    let a_trim = trimmed_digits(&case.a);
    if a_trim.len() < case.a.len() && compare_magnitudes(&a_trim, &case.b) >= 0 {
        out.push(IntnDivisionCase {
            a: a_trim,
            ..case.clone()
        });
    }
    if case.a.len() > 1 {
        let half = (case.a.len() / 2).max(1);
        let a_half = trimmed_digits(&case.a[..half]);
        if compare_magnitudes(&a_half, &case.b) >= 0 && !(a_half == case.a) {
            out.push(IntnDivisionCase {
                a: a_half,
                ..case.clone()
            });
        }
    }
    if case.b != vec![1] {
        out.push(IntnDivisionCase {
            b: vec![1],
            ..case.clone()
        });
    }
    if case.a_sign != INTN_POSITIVE {
        out.push(IntnDivisionCase {
            a_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.b_sign != INTN_POSITIVE {
        out.push(IntnDivisionCase {
            b_sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_division_case_support,
    metrics = intn_division_case_metrics
)]
pub fn intn_division_cases() -> impl Gen<Value = IntnDivisionCase> {
    (|g: &mut Source| {
        let a_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let b_len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut a = trimmed_digits(&draw_digits(g, a_len));
        let mut b = trimmed_digits(&draw_digits(g, b_len));
        if magnitude_is_zero(&b) {
            b = vec![1];
        }
        let mut a_sign = draw_sign(g);
        let mut b_sign = draw_sign(g);
        if compare_magnitudes(&a, &b) < 0 {
            // Keep the divisor non-zero: set a to a value at least as large
            // as b instead of swapping a zero dividend into the divisor slot.
            a = b.clone();
            if g.bool_with(0.5) && a.len() < INTN_MAX_IN_LEN {
                a.push(g.int(0u32..=u32::MAX));
            }
        }
        if magnitude_is_zero(&a) {
            a_sign = INTN_POSITIVE;
        }
        if magnitude_is_zero(&b) {
            b_sign = INTN_POSITIVE;
        }
        IntnDivisionCase {
            a,
            a_sign,
            b,
            b_sign,
        }
    })
    .with_shrink(shrink_intn_division_case)
}

/// Non-zero multi-precision integer with a shift amount.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnUnaryCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub shift: usize,
}

impl IntnUnaryCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.shift) as u64
    }
}

#[ephyra::generator]
pub fn intn_unary_case_support(case: &IntnUnaryCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && valid_sign(case.sign)
        && case.shift <= 512
        && !magnitude_is_zero(&case.digits)
}

pub fn intn_unary_case_metrics(case: &IntnUnaryCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("sign", case.sign as f64),
        ("shift", case.shift as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_unary_case(case: &IntnUnaryCase) -> Vec<IntnUnaryCase> {
    let mut out = Vec::new();
    if case.shift != 0 {
        out.push(IntnUnaryCase {
            shift: 0,
            ..case.clone()
        });
        if case.shift > 1 {
            out.push(IntnUnaryCase {
                shift: case.shift / 2,
                ..case.clone()
            });
        }
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnUnaryCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.digits != vec![1] {
        out.push(IntnUnaryCase {
            digits: vec![1],
            ..case.clone()
        });
    }
    if case.digits.len() > 1 {
        let low = if case.digits[0] != 0 {
            case.digits[0]
        } else {
            case.digits.iter().copied().find(|&d| d != 0).unwrap_or(1)
        };
        out.push(IntnUnaryCase {
            digits: vec![low],
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_unary_case_support,
    metrics = intn_unary_case_metrics
)]
pub fn intn_unary_cases() -> impl Gen<Value = IntnUnaryCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        if magnitude_is_zero(&digits) {
            digits[0] = 1;
        }
        let shift = match g.index(4) {
            0 => draw_edge_usize(g, 300),
            1 => g.int(0usize..=64),
            2 => g.int(0usize..=512),
            _ => *g.pick(&[0usize, 1, 31, 32, 33, 63, 64, 127, 128, 255, 256, 257, 512]),
        };
        IntnUnaryCase {
            digits,
            sign: draw_sign(g),
            shift,
        }
    })
    .with_shrink(shrink_intn_unary_case)
}

/// Byte array and options for `intn_from_integer_bytes`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnByteInputCase {
    pub bytes: Vec<u8>,
    pub opts: u32,
}

impl IntnByteInputCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn intn_byte_input_case_support(case: &IntnByteInputCase) -> bool {
    !case.bytes.is_empty() && case.bytes.len() <= 64 && case.opts <= 3
}

pub fn intn_byte_input_case_metrics(
    case: &IntnByteInputCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64), ("opts", case.opts as f64)]
}

#[ephyra::shrinker]
fn shrink_intn_byte_input_case(case: &IntnByteInputCase) -> Vec<IntnByteInputCase> {
    let mut out = Vec::new();
    if case.bytes.len() > 1 {
        let half = (case.bytes.len() / 2).max(1);
        out.push(IntnByteInputCase {
            bytes: case.bytes[..half].to_vec(),
            opts: case.opts,
        });
        out.push(IntnByteInputCase {
            bytes: case.bytes[1..].to_vec(),
            opts: case.opts,
        });
    }
    if case.bytes.len() == 1 && case.bytes[0] != 0 {
        out.push(IntnByteInputCase {
            bytes: vec![0],
            opts: case.opts,
        });
    }
    if case.opts != 0 {
        out.push(IntnByteInputCase {
            bytes: case.bytes.clone(),
            opts: 0,
        });
    }
    out
}

#[ephyra::generator(
    intn_byte_input_case_support,
    metrics = intn_byte_input_case_metrics
)]
pub fn intn_byte_input_cases() -> impl Gen<Value = IntnByteInputCase> {
    (|g: &mut Source| {
        let len = match g.index(4) {
            0 => g.int(1usize..=32),
            1 => g.int(33usize..=43),
            2 => g.int(44usize..=64),
            _ => *g.pick(&[1usize, 2, 4, 8, 16, 31, 32, 33, 40, 43, 44, 48, 64]),
        };
        let bytes = match g.index(6) {
            0 => vec![0u8; len],
            1 => vec![0xFFu8; len],
            2 => {
                let mut bytes = vec![0u8; len];
                bytes[0] = 0x80;
                bytes
            }
            3 => {
                let mut bytes = vec![0xFFu8; len];
                bytes[0] = 0x7F;
                bytes
            }
            _ => draw_bytes(g, len),
        };
        IntnByteInputCase {
            bytes,
            opts: g.int(0u32..=3),
        }
    })
    .with_shrink(shrink_intn_byte_input_case)
}

/// Normalized integer and output length for `intn_to_integer_bytes`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnByteOutputCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub opts: u32,
    pub out_len: usize,
}

impl IntnByteOutputCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.out_len) as u64
    }
}

pub fn normalized_digits(digits: &[u32]) -> bool {
    if digits.is_empty() {
        return false;
    }
    if digits.len() > 1 && digits[digits.len() - 1] == 0 {
        return false;
    }
    true
}

#[ephyra::generator]
pub fn intn_byte_output_case_support(case: &IntnByteOutputCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.digits)
        && valid_sign(case.sign)
        && (!magnitude_is_zero(&case.digits) || case.sign == INTN_POSITIVE)
        && case.opts <= 3
        && case.out_len <= 64
}

pub fn intn_byte_output_case_metrics(
    case: &IntnByteOutputCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("out_len", case.out_len as f64),
    ]
}

fn required_unsigned_bytes(digits: &[u32]) -> usize {
    for i in (0..digits.len()).rev() {
        if digits[i] != 0 {
            return i * 4 + 4 - (digits[i].leading_zeros() as usize / 8);
        }
    }
    0
}

#[ephyra::shrinker]
fn shrink_intn_byte_output_case(case: &IntnByteOutputCase) -> Vec<IntnByteOutputCase> {
    let mut out = Vec::new();
    let trimmed = trimmed_digits(&case.digits);
    if trimmed != case.digits {
        out.push(IntnByteOutputCase {
            digits: trimmed.clone(),
            ..case.clone()
        });
    }
    if trimmed.len() > 1 {
        let half = (trimmed.len() / 2).max(1);
        let digits = trimmed_digits(&trimmed[..half]);
        out.push(IntnByteOutputCase {
            sign: canonical_sign(&digits, case.sign),
            digits,
            ..case.clone()
        });
    } else if trimmed[0] != 0 {
        out.push(IntnByteOutputCase {
            digits: vec![0],
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnByteOutputCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.opts != 0 {
        out.push(IntnByteOutputCase {
            opts: 0,
            ..case.clone()
        });
    }
    if case.out_len != 0 {
        out.push(IntnByteOutputCase {
            out_len: 0,
            ..case.clone()
        });
        if case.out_len > 1 {
            out.push(IntnByteOutputCase {
                out_len: case.out_len / 2,
                ..case.clone()
            });
        }
    }
    out
}

#[ephyra::generator(
    intn_byte_output_case_support,
    metrics = intn_byte_output_case_metrics
)]
pub fn intn_byte_output_cases() -> impl Gen<Value = IntnByteOutputCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        if magnitude_is_zero(&digits) {
            digits = vec![0];
        } else if g.bool_with(0.5) {
            digits = trimmed_digits(&digits);
        }
        // Ensure normalized.
        while digits.len() > 1 && digits[digits.len() - 1] == 0 {
            digits.pop();
        }
        let min_bytes = required_unsigned_bytes(&digits);
        let out_len = match g.index(6) {
            0 => min_bytes,
            1 => min_bytes.saturating_sub(1),
            2 => min_bytes + 1,
            3 => 32,
            4 => g.int(0usize..=40),
            _ => draw_edge_usize(g, 64),
        };
        let sign = if magnitude_is_zero(&digits) {
            INTN_POSITIVE
        } else {
            draw_sign(g)
        };
        IntnByteOutputCase {
            digits,
            sign,
            opts: g.int(0u32..=3),
            out_len,
        }
    })
    .with_shrink(shrink_intn_byte_output_case)
}

/// Non-zero normalized integer and base for string conversion.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnStringCase {
    pub digits: Vec<u32>,
    pub sign: i32,
    pub base: u32,
}

impl IntnStringCase {
    pub fn size(&self) -> u64 {
        (self.digits.len() * 32 + self.base as usize) as u64
    }
}

#[ephyra::generator]
pub fn intn_string_case_support(case: &IntnStringCase) -> bool {
    !case.digits.is_empty()
        && case.digits.len() <= INTN_MAX_IN_LEN
        && normalized_digits(&case.digits)
        && !magnitude_is_zero(&case.digits)
        && valid_sign(case.sign)
        && (2..=36).contains(&case.base)
}

pub fn intn_string_case_metrics(case: &IntnStringCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("digits_len", case.digits.len() as f64),
        ("sign", case.sign as f64),
        ("base", case.base as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_string_case(case: &IntnStringCase) -> Vec<IntnStringCase> {
    let mut out = Vec::new();
    if case.digits != vec![1] {
        out.push(IntnStringCase {
            digits: vec![1],
            ..case.clone()
        });
    }
    if case.sign != INTN_POSITIVE {
        out.push(IntnStringCase {
            sign: INTN_POSITIVE,
            ..case.clone()
        });
    }
    if case.base > 10 {
        out.push(IntnStringCase {
            base: 10,
            ..case.clone()
        });
    }
    if case.base > 2 {
        out.push(IntnStringCase {
            base: 2,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    intn_string_case_support,
    metrics = intn_string_case_metrics
)]
pub fn intn_string_cases() -> impl Gen<Value = IntnStringCase> {
    (|g: &mut Source| {
        let len = draw_digit_len(g, INTN_MAX_IN_LEN);
        let mut digits = draw_digits(g, len);
        while digits.len() > 1 && digits[digits.len() - 1] == 0 {
            digits.pop();
        }
        if magnitude_is_zero(&digits) {
            digits[0] = 1;
        }
        let base = match g.index(5) {
            0 => *g.pick(&[2u32, 8, 10, 16, 36]),
            1 => g.int(2u32..=10),
            2 => g.int(10u32..=36),
            _ => g.int(2u32..=36),
        };
        IntnStringCase {
            digits,
            sign: draw_sign(g),
            base,
        }
    })
    .with_shrink(shrink_intn_string_case)
}

// ---------------------------------------------------------------------------
// intn.c double conversion and inline helpers
// ---------------------------------------------------------------------------

/// Finite double input for `intn_from_double`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnDoubleCase {
    pub bits: u64,
}

impl IntnDoubleCase {
    pub fn size(&self) -> u64 {
        u64::from(self.bits != 0)
    }
}

#[ephyra::generator]
pub fn intn_double_case_support(case: &IntnDoubleCase) -> bool {
    f64::from_bits(case.bits).is_finite()
}

pub fn intn_double_case_metrics(case: &IntnDoubleCase, _size: usize) -> Vec<(&'static str, f64)> {
    let magnitude = f64::from_bits(case.bits).abs();
    let exponent = if magnitude == 0.0 {
        0.0
    } else {
        magnitude.log2()
    };
    vec![
        ("negative", f64::from(u8::from(case.bits >> 63 != 0))),
        ("exponent", exponent),
    ]
}

#[ephyra::shrinker]
fn shrink_intn_double_case(case: &IntnDoubleCase) -> Vec<IntnDoubleCase> {
    let mut out = Vec::new();
    if case.bits != 0 {
        out.push(IntnDoubleCase { bits: 0 });
    }
    out
}

#[ephyra::generator(intn_double_case_support, metrics = intn_double_case_metrics)]
pub fn intn_double_cases() -> impl Gen<Value = IntnDoubleCase> {
    (|g: &mut Source| {
        let bits = match g.index(6) {
            0 => {
                let edges = float_edge_bits();
                edges[g.index(edges.len())]
            }
            1 => draw_finite_float_bits(g),
            2 => {
                let sign = (g.int(0u32..=1) as u64) << 63;
                let exp = g.int(0u32..=0x7FE);
                let mant = (g.int(0u32..=u32::MAX) as u64) << 20 | g.int(0u32..=0xFFFFF) as u64;
                sign | (exp as u64) << 52 | mant
            }
            3 => ((g.int(-1_000_000i32..=1_000_000) as f64) / 1000.0f64).to_bits(),
            4 => {
                // Values around the 256/320-bit bigint boundary.
                let sign = (g.int(0u32..=1) as u64) << 63;
                let exp = (1023i32 + g.int(-64i32..=360)) as u64;
                let mant = (g.int(0u32..=u32::MAX) as u64) << 20 | g.int(0u32..=0xFFFFF) as u64;
                sign | exp << 52 | mant
            }
            _ => {
                let edges = float_edge_bits();
                let value = f64::from_bits(edges[g.index(edges.len())]);
                if g.bool_with(0.5) {
                    value.to_bits()
                } else {
                    (value * 2.0f64.powi(g.int(-32i32..=32))).to_bits()
                }
            }
        };
        let bits = if f64::from_bits(bits).is_finite() {
            bits
        } else {
            0
        };
        IntnDoubleCase { bits }
    })
    .with_shrink(shrink_intn_double_case)
}

/// Signed 64-bit value for `intn` inline conversion helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnValueCase {
    pub value: i64,
}

impl IntnValueCase {
    pub fn size(&self) -> u64 {
        self.value.unsigned_abs().min(1_000_000)
    }
}

#[ephyra::generator]
pub fn intn_value_case_support(_case: &IntnValueCase) -> bool {
    true
}

pub fn intn_value_case_metrics(case: &IntnValueCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("value", case.value as f64)]
}

#[ephyra::shrinker]
fn shrink_intn_value_case(case: &IntnValueCase) -> Vec<IntnValueCase> {
    let mut out = Vec::new();
    if case.value != 0 {
        out.push(IntnValueCase { value: 0 });
        if case.value > 1 || case.value < -1 {
            out.push(IntnValueCase {
                value: if case.value > 0 { 1 } else { -1 },
            });
        }
    }
    out
}

#[ephyra::generator(intn_value_case_support, metrics = intn_value_case_metrics)]
pub fn intn_value_cases() -> impl Gen<Value = IntnValueCase> {
    (|g: &mut Source| {
        let value = match g.index(7) {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MAX,
            4 => i64::MIN,
            5 => *g.pick(&[
                255i64,
                256,
                65_535,
                -65_536,
                u32::MAX as i64,
                (u32::MAX as i64) + 1,
                i32::MAX as i64,
                i32::MIN as i64,
                0x1_0000_0000,
                -0x1_0000_0000,
            ]),
            6 => g.int(-10_000i32..=10_000) as i64,
            _ => draw_u64(g) as i64,
        };
        IntnValueCase { value }
    })
    .with_shrink(shrink_intn_value_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnParseStringCase {
    pub bytes: Vec<u8>,
    pub base: u32,
}

impl IntnParseStringCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn intn_parse_string_case_support(case: &IntnParseStringCase) -> bool {
    case.bytes.len() <= 300 && (2..=36).contains(&case.base)
}

pub fn intn_parse_string_case_metrics(
    case: &IntnParseStringCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64), ("base", case.base as f64)]
}

#[ephyra::shrinker]
fn shrink_intn_parse_string_case(case: &IntnParseStringCase) -> Vec<IntnParseStringCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(IntnParseStringCase {
            bytes: Vec::new(),
            base: case.base,
        });
        if case.bytes.len() > 1 {
            out.push(IntnParseStringCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
                base: case.base,
            });
        }
    }
    out
}

#[ephyra::generator(
    intn_parse_string_case_support,
    metrics = intn_parse_string_case_metrics
)]
pub fn intn_parse_string_cases() -> impl Gen<Value = IntnParseStringCase> {
    (|g: &mut Source| {
        let base = match g.index(4) {
            0 => *g.pick(&[2u32, 8, 10, 16, 36]),
            _ => g.int(2u32..=36),
        };
        let bytes = match g.index(7) {
            0 => (*g.pick(&[
                &b""[..],
                b"0",
                b"-0",
                b"+0",
                b"000",
                b"+",
                b"-",
                b" 1",
                b"1 ",
                b"\0",
                b"1\x002",
            ]))
            .to_vec(),
            1 => {
                let len = g.int(1usize..=80);
                let mut v = Vec::with_capacity(len + 2);
                if g.bool_with(0.4) {
                    v.push(if g.bool() { b'-' } else { b'+' });
                }
                if g.bool_with(0.3) {
                    let z = g.int(1usize..=5);
                    v.extend(std::iter::repeat(b'0').take(z));
                }
                for _ in 0..len {
                    let d = g.int(0u32..base);
                    let ch = if d < 10 {
                        b'0' + d as u8
                    } else if g.bool() {
                        b'a' + (d - 10) as u8
                    } else {
                        b'A' + (d - 10) as u8
                    };
                    v.push(ch);
                }
                v.truncate(300);
                v
            }
            2 => {
                // Overflow >256 bits
                let mut v = Vec::new();
                if g.bool() {
                    v.push(b'-');
                }
                let len = g.int(65usize..=280);
                for _ in 0..len {
                    v.push(if base == 2 { b'1' } else { b'0' + (base.min(10) - 1) as u8 });
                }
                v
            }
            _ => {
                let len = g.int(0usize..=40);
                (0..len)
                    .map(|_| {
                        *g.pick(&[
                            b'0', b'1', b'9', b'a', b'z', b'A', b'Z', b'+', b'-', b' ', b'\0',
                            b'/', b':', b'@', b'[', b'`', b'{', 0xFF,
                        ])
                    })
                    .collect()
            }
        };
        IntnParseStringCase { bytes, base }
    })
    .with_shrink(shrink_intn_parse_string_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntnInt64PairCase {
    pub a: i64,
    pub b: i64,
}

impl IntnInt64PairCase {
    pub fn size(&self) -> u64 {
        (self.a.unsigned_abs().leading_zeros() + self.b.unsigned_abs().leading_zeros()) as u64
    }
}

#[ephyra::generator]
pub fn intn_int64_pair_case_support(_case: &IntnInt64PairCase) -> bool {
    true
}

pub fn intn_int64_pair_case_metrics(
    _case: &IntnInt64PairCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    Vec::new()
}

#[ephyra::shrinker]
fn shrink_intn_int64_pair_case(case: &IntnInt64PairCase) -> Vec<IntnInt64PairCase> {
    let mut out = Vec::new();
    if case.a != 0 {
        out.push(IntnInt64PairCase { a: 0, b: case.b });
    }
    if case.b != 0 {
        out.push(IntnInt64PairCase { a: case.a, b: 0 });
    }
    out
}

#[ephyra::generator(
    intn_int64_pair_case_support,
    metrics = intn_int64_pair_case_metrics
)]
pub fn intn_int64_pair_cases() -> impl Gen<Value = IntnInt64PairCase> {
    (|g: &mut Source| {
        let pick = |g: &mut Source| match g.index(5) {
            0 => *g.pick(&[
                0i64,
                1,
                -1,
                i64::MAX,
                i64::MIN,
                i64::MAX - 1,
                i64::MIN + 1,
                i32::MAX as i64,
                i32::MIN as i64,
                0x1_0000_0000,
                -0x1_0000_0000,
            ]),
            1 => g.int(-10_000i32..=10_000) as i64,
            _ => draw_u64(g) as i64,
        };
        IntnInt64PairCase {
            a: pick(g),
            b: pick(g),
        }
    })
    .with_shrink(shrink_intn_int64_pair_case)
}

// ---------------------------------------------------------------------------
// atom.c
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AtomCStringCase {
    pub data: Vec<u8>,
    pub bufsize: usize,
}

impl AtomCStringCase {
    pub fn size(&self) -> u64 {
        (self.data.len() + self.bufsize) as u64
    }
}

#[ephyra::generator]
pub fn atom_cstring_case_support(case: &AtomCStringCase) -> bool {
    case.data.len() <= 255 && (1..=300).contains(&case.bufsize)
}

pub fn atom_cstring_case_metrics(case: &AtomCStringCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.data.len() as f64),
        ("bufsize", case.bufsize as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_atom_cstring_case(case: &AtomCStringCase) -> Vec<AtomCStringCase> {
    let mut out = Vec::new();
    if !case.data.is_empty() {
        out.push(AtomCStringCase {
            data: Vec::new(),
            ..case.clone()
        });
        if case.data.len() > 1 {
            out.push(AtomCStringCase {
                data: case.data[..case.data.len() / 2].to_vec(),
                ..case.clone()
            });
        }
    }
    if case.bufsize > 1 {
        out.push(AtomCStringCase {
            bufsize: 1,
            ..case.clone()
        });
    }
    out
}

fn draw_atom_bytes(g: &mut Source) -> Vec<u8> {
    const ATOM_BYTES: [u8; 16] = [
        b'a', b'b', b'z', b'A', b'0', b'_', b'-', b'@', 0x00, 0x7F, 0x80, 0xC3, 0xA9, 0xFF, 0x01,
        b' ',
    ];
    let len = match g.index(5) {
        0 => *g.pick(&[0usize, 1, 2, 3, 4, 8, 16, 32, 64, 127, 128, 254, 255]),
        1 => g.int(0usize..=4),
        2 => g.int(0usize..=32),
        3 => g.int(0usize..=128),
        _ => g.int(0usize..=255),
    };
    (0..len)
        .map(|_| {
            if g.bool_with(0.5) {
                ATOM_BYTES[g.index(ATOM_BYTES.len())]
            } else {
                g.int(0u8..=255)
            }
        })
        .collect()
}

#[ephyra::generator(
    atom_cstring_case_support,
    metrics = atom_cstring_case_metrics
)]
pub fn atom_cstring_cases() -> impl Gen<Value = AtomCStringCase> {
    (|g: &mut Source| {
        let data = draw_atom_bytes(g);
        let bufsize = match g.index(6) {
            0 => 1,
            1 => 2,
            2 => data.len().max(1),
            3 => data.len() + 1,
            4 => *g.pick(&[3usize, 5, 8, 16, 32, 64, 128, 255, 256, 264]),
            _ => g.int(1usize..=264),
        };
        let bufsize = bufsize.min(300).max(1);
        AtomCStringCase { data, bufsize }
    })
    .with_shrink(shrink_atom_cstring_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AtomPairCase {
    pub a: Vec<u8>,
    pub b: Vec<u8>,
}

impl AtomPairCase {
    pub fn size(&self) -> u64 {
        (self.a.len() + self.b.len()) as u64
    }
}

#[ephyra::generator]
pub fn atom_pair_case_support(case: &AtomPairCase) -> bool {
    case.a.len() <= 255 && case.b.len() <= 255
}

pub fn atom_pair_case_metrics(case: &AtomPairCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("a_len", case.a.len() as f64),
        ("b_len", case.b.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_atom_pair_case(case: &AtomPairCase) -> Vec<AtomPairCase> {
    let mut out = Vec::new();
    if !case.a.is_empty() {
        out.push(AtomPairCase {
            a: Vec::new(),
            ..case.clone()
        });
        if case.a.len() > 1 {
            out.push(AtomPairCase {
                a: case.a[..case.a.len() / 2].to_vec(),
                ..case.clone()
            });
        }
    }
    if !case.b.is_empty() {
        out.push(AtomPairCase {
            b: Vec::new(),
            ..case.clone()
        });
        if case.b.len() > 1 {
            out.push(AtomPairCase {
                b: case.b[..case.b.len() / 2].to_vec(),
                ..case.clone()
            });
        }
    }
    out
}

#[ephyra::generator(atom_pair_case_support, metrics = atom_pair_case_metrics)]
pub fn atom_pair_cases() -> impl Gen<Value = AtomPairCase> {
    (|g: &mut Source| {
        let a = draw_atom_bytes(g);
        let b = match g.index(5) {
            0 => a.clone(),
            1 => {
                let mut b = a.clone();
                if g.bool_with(0.5) && !b.is_empty() {
                    let idx = g.int(0usize..b.len());
                    b[idx] ^= 1 << g.int(0u32..=7);
                } else if g.bool_with(0.5) && b.len() < 255 {
                    b.push(g.int(0u8..=255));
                } else {
                    b.truncate(b.len().saturating_sub(1));
                }
                b
            }
            2 => {
                let mut b = a.clone();
                if !b.is_empty() {
                    b.remove(g.int(0usize..b.len()));
                }
                b
            }
            3 => {
                let mut b = a.clone();
                b.reverse();
                b
            }
            _ => draw_atom_bytes(g),
        };
        AtomPairCase { a, b }
    })
    .with_shrink(shrink_atom_pair_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AtomMfaCase {
    pub module: Vec<u8>,
    pub function: Vec<u8>,
    pub arity: u32,
}

impl AtomMfaCase {
    pub fn size(&self) -> u64 {
        (self.module.len() + self.function.len() + self.arity as usize) as u64
    }
}

#[ephyra::generator]
pub fn atom_mfa_case_support(case: &AtomMfaCase) -> bool {
    case.module.len() <= 255 && case.function.len() <= 255
}

pub fn atom_mfa_case_metrics(case: &AtomMfaCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("module_len", case.module.len() as f64),
        ("function_len", case.function.len() as f64),
        ("arity", case.arity as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_atom_mfa_case(case: &AtomMfaCase) -> Vec<AtomMfaCase> {
    let mut out = Vec::new();
    if !case.module.is_empty() {
        out.push(AtomMfaCase {
            module: Vec::new(),
            ..case.clone()
        });
        if case.module.len() > 1 {
            out.push(AtomMfaCase {
                module: case.module[..case.module.len() / 2].to_vec(),
                ..case.clone()
            });
        }
    }
    if !case.function.is_empty() {
        out.push(AtomMfaCase {
            function: Vec::new(),
            ..case.clone()
        });
        if case.function.len() > 1 {
            out.push(AtomMfaCase {
                function: case.function[..case.function.len() / 2].to_vec(),
                ..case.clone()
            });
        }
    }
    if case.arity != 0 {
        out.push(AtomMfaCase {
            arity: 0,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(atom_mfa_case_support, metrics = atom_mfa_case_metrics)]
pub fn atom_mfa_cases() -> impl Gen<Value = AtomMfaCase> {
    (|g: &mut Source| {
        let module = draw_atom_bytes(g);
        let function = draw_atom_bytes(g);
        let arity = match g.index(5) {
            0 => 0,
            1 => *g.pick(&[
                1u32,
                9,
                10,
                11,
                99,
                100,
                101,
                999,
                1000,
                1001,
                9999,
                10000,
                10001,
                123_456_789,
                u32::MAX,
            ]),
            2 => g.int(0u32..=20),
            3 => g.int(0u32..=100_000),
            _ => g.int(0u32..=u32::MAX),
        };
        AtomMfaCase {
            module,
            function,
            arity,
        }
    })
    .with_shrink(shrink_atom_mfa_case)
}

// ---------------------------------------------------------------------------
// atom_table.c
// ---------------------------------------------------------------------------

pub const ATOM_TABLE_NO_OPTS: i32 = 0;
pub const ATOM_TABLE_COPY_ATOM: i32 = 1;
pub const ATOM_TABLE_ALREADY_EXISTING: i32 = 2;
pub const ENSURE_ATOMS_NO_OPTS: i32 = 0;
pub const ENSURE_LONG_ENCODING: i32 = 1;

const ATOM_TABLE_MAX_LEN: usize = 4095;
const ATOM_TABLE_LONG_FORMAT_MAX_LEN: usize = 2047;
const ATOM_TABLE_SHORT_FORMAT_MAX_LEN: usize = 255;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AtomTableCase {
    pub atoms: Vec<Vec<u8>>,
    pub copy: bool,
}

impl AtomTableCase {
    pub fn size(&self) -> u64 {
        self.atoms.iter().map(|a| a.len() as u64 + 1).sum()
    }
}

#[ephyra::generator]
pub fn atom_table_case_support(case: &AtomTableCase) -> bool {
    case.atoms.len() <= 24 && case.atoms.iter().all(|a| a.len() <= ATOM_TABLE_MAX_LEN)
}

pub fn atom_table_case_metrics(case: &AtomTableCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("count", case.atoms.len() as f64),
        (
            "total_len",
            case.atoms.iter().map(|a| a.len()).sum::<usize>() as f64,
        ),
        (
            "max_len",
            case.atoms.iter().map(|a| a.len()).max().unwrap_or(0) as f64,
        ),
        ("copy", if case.copy { 1.0 } else { 0.0 }),
    ]
}

fn draw_atom_table_atom(g: &mut Source, len: usize, index: usize) -> Vec<u8> {
    const ATOM_TABLE_BYTES: [u8; 12] = [
        0, 1, b'a', b'Z', b'0', b'_', 0x7F, 0x80, 0xC3, 0xA9, 0xFE, 0xFF,
    ];
    match g.index(6) {
        0 => vec![b'a' + (index % 26) as u8; len],
        1 => (0..len)
            .map(|i| (i as u8).wrapping_add(index as u8))
            .collect(),
        2 => (0..len).map(|_| g.int(0u8..=255)).collect(),
        3 => (0..len)
            .map(|_| ATOM_TABLE_BYTES[g.index(ATOM_TABLE_BYTES.len())])
            .collect(),
        4 => vec![0u8; len],
        _ => (0..len).map(|i| (i as u8) ^ (index as u8)).collect(),
    }
}

fn draw_atom_table_len(g: &mut Source, max_len: usize) -> usize {
    if max_len == 0 {
        return 0;
    }
    let edge = *g.pick(&[
        0usize, 1, 2, 3, 4, 7, 8, 15, 16, 31, 32, 63, 64, 127, 128, 255, 256, 257, 511, 1023, 1024,
        1025, 2047, 4095,
    ]);
    match g.index(4) {
        0 => edge.min(max_len),
        1 => g.int(0..=max_len.min(64)),
        2 => g.int(0..=max_len),
        _ => g.int(0..=max_len).min(edge),
    }
}

fn draw_atom_table_sequence(g: &mut Source, count: usize, max_len: usize) -> Vec<Vec<u8>> {
    let mut atoms: Vec<Vec<u8>> = Vec::with_capacity(count);
    for i in 0..count {
        let len = draw_atom_table_len(g, max_len);
        let mut atom = match g.index(7) {
            0 if !atoms.is_empty() => atoms[g.int(0..atoms.len())].clone(),
            1 if !atoms.is_empty() => {
                let mut base = atoms[g.int(0..atoms.len())].clone();
                if base.len() < max_len && g.bool_with(0.5) {
                    base.push(g.int(0u8..=255));
                } else if !base.is_empty() {
                    base.truncate(base.len() - 1);
                }
                base
            }
            2 if !atoms.is_empty() => {
                let base = &atoms[g.int(0..atoms.len())];
                let prefix_len = if base.is_empty() {
                    0
                } else {
                    g.int(0..=base.len())
                };
                base[..prefix_len].to_vec()
            }
            _ => draw_atom_table_atom(g, len, i),
        };
        if atom.len() > max_len {
            atom.truncate(max_len);
        }
        atoms.push(atom);
    }
    atoms
}

fn draw_atom_table_count(g: &mut Source) -> usize {
    match g.index(5) {
        0 => 0,
        1 => 1,
        2 => g.int(0usize..=4),
        3 => g.int(0usize..=12),
        _ => g.int(0usize..=24),
    }
}

#[ephyra::shrinker]
fn shrink_atom_table_case(case: &AtomTableCase) -> Vec<AtomTableCase> {
    let mut out = Vec::new();
    if !case.atoms.is_empty() {
        out.push(AtomTableCase {
            atoms: Vec::new(),
            copy: case.copy,
        });
        if case.atoms.len() > 1 {
            out.push(AtomTableCase {
                atoms: case.atoms[..case.atoms.len() / 2].to_vec(),
                copy: case.copy,
            });
            out.push(AtomTableCase {
                atoms: case.atoms[1..].to_vec(),
                copy: case.copy,
            });
        }
        if !case.atoms[0].is_empty() {
            let mut atoms = case.atoms.clone();
            let half = atoms[0].len() / 2;
            atoms[0].truncate(half);
            out.push(AtomTableCase {
                atoms,
                copy: case.copy,
            });
        }
        if case.copy {
            out.push(AtomTableCase {
                atoms: case.atoms.clone(),
                copy: false,
            });
        }
    }
    out
}

#[ephyra::generator(atom_table_case_support, metrics = atom_table_case_metrics)]
pub fn atom_table_cases() -> impl Gen<Value = AtomTableCase> {
    (|g: &mut Source| {
        let count = draw_atom_table_count(g);
        let atoms = draw_atom_table_sequence(g, count, ATOM_TABLE_MAX_LEN);
        let copy = g.bool_with(0.5);
        AtomTableCase { atoms, copy }
    })
    .with_shrink(shrink_atom_table_case)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AtomBatchCase {
    pub atoms: Vec<Vec<u8>>,
    pub long_format: bool,
}

impl AtomBatchCase {
    pub fn size(&self) -> u64 {
        self.atoms.iter().map(|a| a.len() as u64 + 2).sum()
    }
}

#[ephyra::generator]
pub fn atom_batch_case_support(case: &AtomBatchCase) -> bool {
    let max_len = if case.long_format {
        ATOM_TABLE_LONG_FORMAT_MAX_LEN
    } else {
        ATOM_TABLE_SHORT_FORMAT_MAX_LEN
    };
    case.atoms.len() <= 24 && case.atoms.iter().all(|a| a.len() <= max_len)
}

pub fn atom_batch_case_metrics(case: &AtomBatchCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("count", case.atoms.len() as f64),
        (
            "total_len",
            case.atoms.iter().map(|a| a.len()).sum::<usize>() as f64,
        ),
        (
            "max_len",
            case.atoms.iter().map(|a| a.len()).max().unwrap_or(0) as f64,
        ),
        ("long_format", if case.long_format { 1.0 } else { 0.0 }),
    ]
}

#[ephyra::shrinker]
fn shrink_atom_batch_case(case: &AtomBatchCase) -> Vec<AtomBatchCase> {
    let mut out = Vec::new();
    if !case.atoms.is_empty() {
        out.push(AtomBatchCase {
            atoms: Vec::new(),
            long_format: case.long_format,
        });
        if case.atoms.len() > 1 {
            out.push(AtomBatchCase {
                atoms: case.atoms[..case.atoms.len() / 2].to_vec(),
                long_format: case.long_format,
            });
            out.push(AtomBatchCase {
                atoms: case.atoms[1..].to_vec(),
                long_format: case.long_format,
            });
        }
        if !case.atoms[0].is_empty() {
            let mut atoms = case.atoms.clone();
            let half = atoms[0].len() / 2;
            atoms[0].truncate(half);
            out.push(AtomBatchCase {
                atoms,
                long_format: case.long_format,
            });
        }
        if case.long_format
            && case
                .atoms
                .iter()
                .all(|a| a.len() <= ATOM_TABLE_SHORT_FORMAT_MAX_LEN)
        {
            out.push(AtomBatchCase {
                atoms: case.atoms.clone(),
                long_format: false,
            });
        }
    }
    out
}

#[ephyra::generator(atom_batch_case_support, metrics = atom_batch_case_metrics)]
pub fn atom_batch_cases() -> impl Gen<Value = AtomBatchCase> {
    (|g: &mut Source| {
        let long_format = g.bool_with(0.5);
        let max_len = if long_format {
            ATOM_TABLE_LONG_FORMAT_MAX_LEN
        } else {
            ATOM_TABLE_SHORT_FORMAT_MAX_LEN
        };
        let count = draw_atom_table_count(g);
        let atoms = draw_atom_table_sequence(g, count, max_len);
        AtomBatchCase { atoms, long_format }
    })
    .with_shrink(shrink_atom_batch_case)
}

// ---------------------------------------------------------------------------
// float_utils.c / unlocalized.c
// ---------------------------------------------------------------------------

pub const FLOAT_FORMAT_SHORT: u32 = 0;
pub const FLOAT_FORMAT_SCIENTIFIC: u32 = 1;
pub const FLOAT_FORMAT_DECIMALS: u32 = 2;
pub const FLOAT_FORMAT_DECIMALS_COMPACT: u32 = 3;

fn float_edge_bits() -> [u64; 18] {
    [
        0.0f64.to_bits(),
        (-0.0f64).to_bits(),
        1.0f64.to_bits(),
        (-1.0f64).to_bits(),
        0.1f64.to_bits(),
        0.2f64.to_bits(),
        0.3f64.to_bits(),
        3.14f64.to_bits(),
        1.0e23f64.to_bits(),
        9.0e-265f64.to_bits(),
        f64::MAX.to_bits(),
        f64::MIN.to_bits(),
        f64::MIN_POSITIVE.to_bits(),
        f64::from_bits(1).to_bits(),
        (9_007_199_254_740_992.0f64).to_bits(),
        (-9_007_199_254_740_992.0f64).to_bits(),
        1.0e-300f64.to_bits(),
        1.0e300f64.to_bits(),
    ]
}

fn draw_finite_float_bits(g: &mut Source) -> u64 {
    let mut bits = ((g.int(0u32..=u32::MAX) as u64) << 32) | g.int(0u32..=u32::MAX) as u64;
    if !f64::from_bits(bits).is_finite() {
        bits &= 0x7FEF_FFFF_FFFF_FFFF;
    }
    bits
}

/// Finite double and output format/precision for
/// `double_write_to_ascii_buf`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FloatFormatCase {
    pub bits: u64,
    pub format: u32,
    pub precision: i32,
}

impl FloatFormatCase {
    pub fn size(&self) -> u64 {
        (self.precision.max(0) as u64) + self.format as u64
    }
}

#[ephyra::generator]
pub fn float_format_case_support(case: &FloatFormatCase) -> bool {
    f64::from_bits(case.bits).is_finite()
        && case.format <= FLOAT_FORMAT_DECIMALS_COMPACT
        && (0..=300).contains(&case.precision)
}

pub fn float_format_case_metrics(case: &FloatFormatCase, _size: usize) -> Vec<(&'static str, f64)> {
    let magnitude = f64::from_bits(case.bits).abs();
    let exponent = if magnitude == 0.0 {
        0.0
    } else {
        magnitude.log10()
    };
    vec![
        ("format", case.format as f64),
        ("precision", case.precision as f64),
        ("exponent", exponent),
    ]
}

#[ephyra::shrinker]
fn shrink_float_format_case(case: &FloatFormatCase) -> Vec<FloatFormatCase> {
    let mut out = Vec::new();
    if case.precision > 0 {
        out.push(FloatFormatCase {
            precision: 0,
            ..case.clone()
        });
    }
    if case.format != 0 {
        out.push(FloatFormatCase {
            format: 0,
            ..case.clone()
        });
    }
    if case.bits != 0 {
        out.push(FloatFormatCase {
            bits: 0,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(
    float_format_case_support,
    metrics = float_format_case_metrics
)]
pub fn float_format_cases() -> impl Gen<Value = FloatFormatCase> {
    (|g: &mut Source| {
        let edges = float_edge_bits();
        let bits = match g.index(5) {
            0 => edges[g.index(edges.len())],
            1 => {
                let exp = g.int(0u32..=0x7FE);
                let mant = ((g.int(0u32..=u32::MAX) as u64) << 20) | (g.int(0u32..=0xFFFFF) as u64);
                (g.int(0u32..=1) as u64) << 63 | ((exp as u64) << 52) | mant
            }
            2 => ((g.int(-100_000i32..=100_000) as f64) / 1000.0f64).to_bits(),
            _ => draw_finite_float_bits(g),
        };
        let format = match g.index(6) {
            0 => FLOAT_FORMAT_SHORT,
            1 => FLOAT_FORMAT_SCIENTIFIC,
            2 => FLOAT_FORMAT_DECIMALS,
            3 => FLOAT_FORMAT_DECIMALS_COMPACT,
            _ => g.int(0u32..=3),
        };
        let precision = match g.index(5) {
            0 => *g.pick(&[0i32, 1, 2, 6, 15, 17, 20, 30, 240, 250, 255, 256, 300]),
            1 => g.int(0i32..=17),
            2 => g.int(0i32..=30),
            3 => g.int(240i32..=300),
            _ => g.int(0i32..=2),
        };
        FloatFormatCase {
            bits,
            format,
            precision,
        }
    })
    .with_shrink(shrink_float_format_case)
}

/// Byte sequence for `unlocalized_validate_bare_float_format` and
/// `unlocalized_strtod`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BareFloatCase {
    pub bytes: Vec<u8>,
}

impl BareFloatCase {
    pub fn size(&self) -> u64 {
        self.bytes.len() as u64
    }
}

#[ephyra::generator]
pub fn bare_float_case_support(case: &BareFloatCase) -> bool {
    case.bytes.len() <= 300
}

pub fn bare_float_case_metrics(case: &BareFloatCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_bare_float_case(case: &BareFloatCase) -> Vec<BareFloatCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(BareFloatCase { bytes: Vec::new() });
        if case.bytes.len() > 1 {
            out.push(BareFloatCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
            });
            out.push(BareFloatCase {
                bytes: case.bytes[1..].to_vec(),
            });
        }
    }
    out
}

const FLOAT_TOKEN_BYTES: [u8; 20] = [
    b'0', b'1', b'9', b'.', b'e', b'E', b'+', b'-', b'x', b' ', b',', b'i', b'n', b'f', b'_', 0,
    b'a', b'F', b'/', b':',
];

fn push_float_digits(g: &mut Source, bytes: &mut Vec<u8>, count: usize) {
    for _ in 0..count {
        if g.bool_with(0.25) {
            bytes.push(*g.pick(&[b'0', b'9', b'5']));
        } else {
            bytes.push(b'0' + g.int(0u8..=9));
        }
    }
}

fn draw_bare_float_bytes(g: &mut Source) -> Vec<u8> {
    match g.index(8) {
        0 => {
            let mut bytes = Vec::new();
            match g.index(3) {
                0 => {}
                1 => bytes.push(b'-'),
                _ => bytes.push(b'+'),
            }
            let whole = g.int(1usize..=8);
            push_float_digits(g, &mut bytes, whole);
            bytes.push(b'.');
            let frac = g.int(1usize..=8);
            push_float_digits(g, &mut bytes, frac);
            if g.bool_with(0.5) {
                bytes.push(*g.pick(&[b'e', b'E']));
                match g.index(3) {
                    0 => {}
                    1 => bytes.push(b'-'),
                    _ => bytes.push(b'+'),
                }
                let exp_len = g.int(1usize..=3);
                for _ in 0..exp_len {
                    bytes.push(b'0' + g.int(0u8..=9));
                }
            }
            bytes
        }
        1 => {
            let target = *g.pick(&[254usize, 255, 256, 257, 300]);
            let mut bytes = vec![b'0', b'.'];
            bytes.resize(target, b'0');
            bytes
        }
        2 => {
            let mut bytes = draw_bare_float_bytes_simple(g);
            match g.index(5) {
                0 => {
                    if !bytes.is_empty() {
                        let idx = g.int(0usize..bytes.len());
                        bytes[idx] = FLOAT_TOKEN_BYTES[g.index(FLOAT_TOKEN_BYTES.len())];
                    }
                }
                1 => {
                    let cut = g.int(0usize..=bytes.len());
                    bytes.truncate(cut);
                }
                2 => {
                    bytes.push(FLOAT_TOKEN_BYTES[g.index(FLOAT_TOKEN_BYTES.len())]);
                }
                3 => {
                    if !bytes.is_empty() {
                        bytes.remove(g.int(0usize..bytes.len()));
                    }
                }
                _ => {
                    bytes.reverse();
                }
            }
            bytes
        }
        3 => {
            let len = g.int(0usize..=24);
            (0..len)
                .map(|_| FLOAT_TOKEN_BYTES[g.index(FLOAT_TOKEN_BYTES.len())])
                .collect()
        }
        4 => {
            let candidates: &[&[u8]] = &[
                b"",
                b"-",
                b"+",
                b".",
                b"1.",
                b".1",
                b"1.0",
                b"-1.0",
                b"+1.0",
                b"1e1",
                b"1.0e",
                b"1.0e+",
                b"1.0e-",
                b"1.0E+1",
                b"1.0e01",
                b"1.0e999",
                b"1.0e-999",
                b"0.0",
                b"-0.0",
                b"00.00",
                b"1.0x",
                b" 1.0",
                b"1.0 ",
                b"1,0",
                b"inf",
                b"nan",
                b"0x1.0p0",
                b"1.0e+12x",
            ];
            g.pick(candidates).to_vec()
        }
        5 => {
            let mut bytes = Vec::new();
            if g.bool_with(0.5) {
                bytes.push(b'-');
            }
            bytes.extend_from_slice(&[b'0', b'.']);
            let frac = g.int(1usize..=4);
            push_float_digits(g, &mut bytes, frac);
            bytes.push(b'e');
            bytes.push(b'0' + g.int(0u8..=9));
            if g.bool_with(0.3) {
                bytes.push(b'0' + g.int(0u8..=9));
            }
            bytes
        }
        _ => {
            let mut bytes = Vec::new();
            let len = g.int(1usize..=12);
            for _ in 0..len {
                bytes.push(FLOAT_TOKEN_BYTES[g.index(FLOAT_TOKEN_BYTES.len())]);
            }
            bytes
        }
    }
}

fn draw_bare_float_bytes_simple(g: &mut Source) -> Vec<u8> {
    let mut bytes = Vec::new();
    if g.bool_with(0.5) {
        bytes.push(b'-');
    }
    let whole = g.int(1usize..=4);
    push_float_digits(g, &mut bytes, whole);
    bytes.push(b'.');
    let frac = g.int(1usize..=4);
    push_float_digits(g, &mut bytes, frac);
    if g.bool_with(0.4) {
        bytes.push(b'e');
        bytes.push(b'0' + g.int(0u8..=9));
    }
    bytes
}

#[ephyra::generator(
    bare_float_case_support,
    metrics = bare_float_case_metrics
)]
pub fn bare_float_cases() -> impl Gen<Value = BareFloatCase> {
    (|g: &mut Source| BareFloatCase {
        bytes: draw_bare_float_bytes(g),
    })
    .with_shrink(shrink_bare_float_case)
}

// ---------------------------------------------------------------------------
// utils.c / utils.h integer helpers
// ---------------------------------------------------------------------------

pub const BUF_TO_INT64_REJECT_SIGN: u32 = 1;

/// Integer and base for `int64_write_to_ascii_buf`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntWriteCase {
    pub value: i64,
    pub base: u32,
}

impl IntWriteCase {
    pub fn size(&self) -> u64 {
        self.base as u64
    }
}

#[ephyra::generator]
pub fn int_write_case_support(case: &IntWriteCase) -> bool {
    (2..=36).contains(&case.base)
}

pub fn int_write_case_metrics(case: &IntWriteCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("base", case.base as f64), ("value", case.value as f64)]
}

#[ephyra::shrinker]
fn shrink_int_write_case(case: &IntWriteCase) -> Vec<IntWriteCase> {
    let mut out = Vec::new();
    if case.value != 0 {
        out.push(IntWriteCase {
            value: 0,
            ..case.clone()
        });
        if case.value > 1 || case.value < -1 {
            out.push(IntWriteCase {
                value: if case.value > 0 { 1 } else { -1 },
                ..case.clone()
            });
        }
    }
    if case.base > 10 {
        out.push(IntWriteCase {
            base: 10,
            ..case.clone()
        });
    }
    if case.base > 2 {
        out.push(IntWriteCase {
            base: 2,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(int_write_case_support, metrics = int_write_case_metrics)]
pub fn int_write_cases() -> impl Gen<Value = IntWriteCase> {
    (|g: &mut Source| {
        let value = match g.index(7) {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MAX,
            4 => i64::MIN,
            5 => *g.pick(&[255i64, 256, 65_535, -65_536, 0x1_0000_0000, -0x1_0000_0000]),
            _ => draw_u64(g) as i64,
        };
        let base = match g.index(4) {
            0 => *g.pick(&[2u32, 8, 10, 16, 36]),
            1 => g.int(2u32..=10),
            2 => g.int(10u32..=36),
            _ => g.int(2u32..=36),
        };
        IntWriteCase { value, base }
    })
    .with_shrink(shrink_int_write_case)
}

/// Byte string, base and options for `int64_parse_ascii_buf`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntParseCase {
    pub bytes: Vec<u8>,
    pub base: u32,
    pub options: u32,
}

impl IntParseCase {
    pub fn size(&self) -> u64 {
        (self.bytes.len() + self.base as usize) as u64
    }
}

#[ephyra::generator]
pub fn int_parse_case_support(case: &IntParseCase) -> bool {
    case.bytes.len() <= 80
        && (2..=36).contains(&case.base)
        && (case.options == 0 || case.options == BUF_TO_INT64_REJECT_SIGN)
}

pub fn int_parse_case_metrics(case: &IntParseCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("len", case.bytes.len() as f64),
        ("base", case.base as f64),
        ("options", case.options as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_int_parse_case(case: &IntParseCase) -> Vec<IntParseCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(IntParseCase {
            bytes: Vec::new(),
            ..case.clone()
        });
        if case.bytes.len() > 1 {
            out.push(IntParseCase {
                bytes: case.bytes[..case.bytes.len() / 2].to_vec(),
                ..case.clone()
            });
            out.push(IntParseCase {
                bytes: case.bytes[1..].to_vec(),
                ..case.clone()
            });
        }
    }
    if case.options != 0 {
        out.push(IntParseCase {
            options: 0,
            ..case.clone()
        });
    }
    if case.base > 10 {
        out.push(IntParseCase {
            base: 10,
            ..case.clone()
        });
    }
    if case.base > 2 {
        out.push(IntParseCase {
            base: 2,
            ..case.clone()
        });
    }
    out
}

fn digit_for_base(g: &mut Source, base: u32) -> u8 {
    const DIGITS: &[u8] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";
    let d = g.int(0u32..base);
    let c = DIGITS[d as usize];
    if d >= 10 && g.bool_with(0.5) {
        c.to_ascii_lowercase()
    } else {
        c
    }
}

#[ephyra::generator(int_parse_case_support, metrics = int_parse_case_metrics)]
pub fn int_parse_cases() -> impl Gen<Value = IntParseCase> {
    (|g: &mut Source| {
        let base = match g.index(4) {
            0 => *g.pick(&[2u32, 8, 10, 16, 36]),
            1 => g.int(2u32..=10),
            2 => g.int(10u32..=36),
            _ => g.int(2u32..=36),
        };
        let options = if g.bool_with(0.2) {
            BUF_TO_INT64_REJECT_SIGN
        } else {
            0
        };
        let bytes = match g.index(7) {
            0 => {
                let mut bytes = Vec::new();
                if options == 0 {
                    match g.index(3) {
                        0 => {}
                        1 => bytes.push(b'-'),
                        _ => bytes.push(b'+'),
                    }
                }
                let zeros = if g.bool_with(0.2) {
                    g.int(1usize..=4)
                } else {
                    0
                };
                bytes.extend(std::iter::repeat(b'0').take(zeros));
                let digits = g.int(1usize..=24);
                for _ in 0..digits {
                    bytes.push(digit_for_base(g, base));
                }
                bytes
            }
            1 => {
                let mut bytes = Vec::new();
                if options == 0 && g.bool_with(0.5) {
                    bytes.push(b'-');
                }
                let digits = match g.index(4) {
                    0 => g.int(1usize..=70),
                    1 => 19,
                    2 => 16,
                    _ => 20,
                };
                let max_digit = (base - 1) as u8;
                for _ in 0..digits {
                    bytes.push(if max_digit < 10 {
                        b'0' + max_digit
                    } else {
                        b'A' + max_digit - 10
                    });
                }
                bytes
            }
            2 => {
                let candidates: &[&[u8]] = &[
                    b"",
                    b"-",
                    b"+",
                    b"0",
                    b"-0",
                    b"+0",
                    b"000",
                    b"-000",
                    b"--1",
                    b"+-1",
                    b"123x",
                    b" 123",
                    b"123 ",
                    b"12,3",
                    b"0x10",
                    b"0b10",
                    b"-x",
                    b"+",
                    b"9999999999999999999",
                    b"1000000000000000000x",
                    b"1000000000000000000",
                    b"9223372036854775807",
                    b"9223372036854775808",
                    b"-9223372036854775808",
                    b"-9223372036854775809",
                    b"FFFFFFFFFFFFFFFF",
                    b"7FFFFFFFFFFFFFFF",
                    b"8000000000000000",
                ];
                g.pick(candidates).to_vec()
            }
            3 => {
                let len = g.int(0usize..=20);
                let mut bytes = Vec::with_capacity(len);
                for _ in 0..len {
                    let c = FLOAT_TOKEN_BYTES[g.index(FLOAT_TOKEN_BYTES.len())];
                    bytes.push(c);
                }
                bytes
            }
            4 => {
                let mut bytes = if g.bool_with(0.5) {
                    vec![b'-']
                } else {
                    Vec::new()
                };
                let digits = g.int(15usize..=20);
                for _ in 0..digits {
                    bytes.push(digit_for_base(g, base));
                }
                bytes
            }
            _ => {
                let mut bytes = Vec::new();
                if options == 0 && g.bool_with(0.5) {
                    bytes.push(b'-');
                }
                let len = g.int(1usize..=30);
                for _ in 0..len {
                    bytes.push(digit_for_base(g, base));
                }
                bytes
            }
        };
        IntParseCase {
            bytes,
            base,
            options,
        }
    })
    .with_shrink(shrink_int_parse_case)
}

/// Alignment arguments for `size_align_up_pow2`, `size_align_up` and
/// `size_align_down`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AlignCase {
    pub n: usize,
    pub align: usize,
}

impl AlignCase {
    pub fn size(&self) -> u64 {
        (self.n + self.align) as u64
    }
}

#[ephyra::generator]
pub fn align_case_support(case: &AlignCase) -> bool {
    case.n <= 10_000_000 && case.align <= 4_000_000
}

pub fn align_case_metrics(case: &AlignCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("n", case.n as f64), ("align", case.align as f64)]
}

#[ephyra::shrinker]
fn shrink_align_case(case: &AlignCase) -> Vec<AlignCase> {
    let mut out = Vec::new();
    if case.n != 0 {
        out.push(AlignCase {
            n: 0,
            ..case.clone()
        });
        if case.n > 1 {
            out.push(AlignCase {
                n: case.n / 2,
                ..case.clone()
            });
        }
    }
    if case.align != 0 {
        out.push(AlignCase {
            align: 0,
            ..case.clone()
        });
        if case.align > 1 {
            out.push(AlignCase {
                align: case.align / 2,
                ..case.clone()
            });
        }
    }
    out
}

#[ephyra::generator(align_case_support, metrics = align_case_metrics)]
pub fn align_cases() -> impl Gen<Value = AlignCase> {
    (|g: &mut Source| {
        let n = match g.index(5) {
            0 => *g.pick(&[
                0usize, 1, 7, 8, 15, 16, 17, 31, 32, 33, 100, 1000, 65_535, 1_000_001, 10_000_000,
            ]),
            1 => draw_edge_usize(g, 1024),
            2 => g.int(0usize..=100_000),
            3 => g.int(1_000_000usize..=10_000_000),
            _ => g.int(0usize..=1_000_000),
        };
        let align = match g.index(5) {
            0 => *g.pick(&[
                0usize, 1, 2, 3, 4, 7, 8, 10, 16, 32, 64, 100, 512, 1024, 1_000_001, 1 << 20,
                2_000_000, 4_000_000,
            ]),
            1 => 1usize << g.int(0u32..=21),
            2 => g.int(0usize..=1024),
            3 => g.int(1_000_001usize..=4_000_000),
            _ => g.int(0usize..=64),
        };
        AlignCase { n, align }
    })
    .with_shrink(shrink_align_case)
}

/// Signed integer and shift amount for `utils.h` shift/overflow helpers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IntShiftCase {
    pub value: i64,
    pub shift: usize,
}

impl IntShiftCase {
    pub fn size(&self) -> u64 {
        self.shift as u64
    }
}

#[ephyra::generator]
pub fn int_shift_case_support(case: &IntShiftCase) -> bool {
    case.shift <= 128
}

pub fn int_shift_case_metrics(case: &IntShiftCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("value", case.value as f64), ("shift", case.shift as f64)]
}

#[ephyra::shrinker]
fn shrink_int_shift_case(case: &IntShiftCase) -> Vec<IntShiftCase> {
    let mut out = Vec::new();
    if case.value != 0 {
        out.push(IntShiftCase {
            value: 0,
            ..case.clone()
        });
        if case.value > 1 || case.value < -1 {
            out.push(IntShiftCase {
                value: if case.value > 0 { 1 } else { -1 },
                ..case.clone()
            });
        }
    }
    if case.shift != 0 {
        out.push(IntShiftCase {
            shift: 0,
            ..case.clone()
        });
        if case.shift > 1 {
            out.push(IntShiftCase {
                shift: case.shift / 2,
                ..case.clone()
            });
        }
    }
    out
}

#[ephyra::generator(int_shift_case_support, metrics = int_shift_case_metrics)]
pub fn int_shift_cases() -> impl Gen<Value = IntShiftCase> {
    (|g: &mut Source| {
        let value = match g.index(8) {
            0 => 0,
            1 => 1,
            2 => -1,
            3 => i64::MAX,
            4 => i64::MIN,
            5 => *g.pick(&[i32::MAX as i64, i32::MIN as i64, 255, -256, 0x1_0000_0000]),
            6 => g.int(-10_000i32..=10_000) as i64,
            _ => draw_u64(g) as i64,
        };
        let shift = match g.index(4) {
            0 => *g.pick(&[0usize, 1, 7, 8, 15, 16, 31, 32, 33, 63, 64, 65, 127, 128]),
            1 => g.int(0usize..=32),
            2 => g.int(0usize..=64),
            _ => g.int(0usize..=128),
        };
        IntShiftCase { value, shift }
    })
    .with_shrink(shrink_int_shift_case)
}

/// Generated chardata conversion case emphasizing prefixes before errors,
/// invalid codepoints, improper tails, and truncated UTF-8 sequences.
#[derive(Clone, Debug, PartialEq)]
pub struct ChardataErrorCase {
    pub term: CompareTerm,
    pub in_encoding: u8,
    pub out_encoding: u8,
}

impl ChardataErrorCase {
    pub fn size(&self) -> u64 {
        let mut buf = Vec::new();
        encode_compare_term(&self.term, &mut buf);
        buf.len() as u64
    }
}

fn chardata_term_valid(term: &CompareTerm) -> bool {
    match term {
        CompareTerm::List(items, tail) => {
            !items.is_empty()
                && items.len() <= 4096
                && items.iter().all(chardata_term_valid)
                && chardata_term_valid(tail)
        }
        _ => true,
    }
}

#[ephyra::generator]
pub fn chardata_error_case_support(case: &ChardataErrorCase) -> bool {
    case.in_encoding <= 1 && case.out_encoding <= 2 && chardata_term_valid(&case.term)
}

pub fn chardata_error_case_metrics(
    case: &ChardataErrorCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("in_enc", case.in_encoding as f64),
        ("out_enc", case.out_encoding as f64),
        ("bytes", case.size() as f64),
    ]
}

fn shrink_chardata_term(term: &CompareTerm) -> Vec<CompareTerm> {
    let mut out = Vec::new();
    match term {
        CompareTerm::List(items, tail) => {
            if !items.is_empty() {
                if items.len() == 1 {
                    out.push((**tail).clone());
                } else {
                    for i in 0..items.len() {
                        let mut smaller = items.clone();
                        smaller.remove(i);
                        out.push(CompareTerm::List(smaller, tail.clone()));
                    }
                }
                for (i, item) in items.iter().enumerate() {
                    for s in shrink_chardata_term(item) {
                        let mut next = items.clone();
                        next[i] = s;
                        out.push(CompareTerm::List(next, tail.clone()));
                    }
                }
            }
            if !matches!(**tail, CompareTerm::Nil) {
                out.push(CompareTerm::List(items.clone(), Box::new(CompareTerm::Nil)));
                for s in shrink_chardata_term(tail) {
                    out.push(CompareTerm::List(items.clone(), Box::new(s)));
                }
            }
        }
        CompareTerm::Binary(bytes) => {
            if !bytes.is_empty() {
                out.push(CompareTerm::Binary(Vec::new()));
                if bytes.len() > 1 {
                    out.push(CompareTerm::Binary(bytes[1..].to_vec()));
                    out.push(CompareTerm::Binary(bytes[..bytes.len() - 1].to_vec()));
                }
            }
        }
        _ => {}
    }
    out
}

#[ephyra::shrinker]
fn shrink_chardata_error_case(case: &ChardataErrorCase) -> Vec<ChardataErrorCase> {
    shrink_chardata_term(&case.term)
        .into_iter()
        .map(|term| ChardataErrorCase {
            term,
            in_encoding: case.in_encoding,
            out_encoding: case.out_encoding,
        })
        .collect()
}

fn gen_chardata_prefix(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 2 {
        return match g.index(3) {
            0 => CompareTerm::Binary(Vec::new()),
            1 => CompareTerm::Binary(b"ab".to_vec()),
            _ => CompareTerm::Binary("é".as_bytes().to_vec()),
        };
    }
    match g.index(5) {
        0 => CompareTerm::Binary(b"hi".to_vec()),
        1 => CompareTerm::Binary("é€".as_bytes().to_vec()),
        2 => CompareTerm::Int(*g.pick(&[b'a' as i64, 0xE9, 0x20AC])),
        3 => CompareTerm::Nil,
        _ => {
            let n = g.int(0usize..=2);
            if n == 0 {
                CompareTerm::Nil
            } else {
                let items = (0..n).map(|_| gen_chardata_prefix(g, depth + 1)).collect();
                CompareTerm::List(items, Box::new(CompareTerm::Nil))
            }
        }
    }
}

fn gen_chardata_bad(g: &mut Source) -> CompareTerm {
    match g.index(8) {
        0 => CompareTerm::Binary(vec![0xFF, 0x41]),
        1 => CompareTerm::Binary(vec![0xC3]),
        2 => CompareTerm::Binary(vec![0xE2, 0x82]),
        3 => CompareTerm::Int(-1),
        4 => CompareTerm::Int(300),
        5 => CompareTerm::Int(0xD800),
        6 => CompareTerm::Int(0x11_0000),
        _ => CompareTerm::Atom(b"bad".to_vec()),
    }
}

fn gen_chardata_node(g: &mut Source, depth: usize) -> CompareTerm {
    if depth >= 2 {
        return if g.index(2) == 0 {
            gen_chardata_prefix(g, depth)
        } else {
            gen_chardata_bad(g)
        };
    }
    let count = g.int(1usize..=4);
    let mut items = Vec::with_capacity(count);
    for _ in 0..count {
        let elem = match g.index(5) {
            0 | 1 => gen_chardata_prefix(g, depth + 1),
            2 | 3 => gen_chardata_bad(g),
            _ => gen_chardata_node(g, depth + 1),
        };
        items.push(elem);
    }
    let tail = match g.index(5) {
        0..=2 => CompareTerm::Nil,
        3 => gen_chardata_prefix(g, depth + 1),
        _ => gen_chardata_bad(g),
    };
    CompareTerm::List(items, Box::new(tail))
}

#[ephyra::generator(chardata_error_case_support, metrics = chardata_error_case_metrics)]
pub fn chardata_error_cases() -> impl Gen<Value = ChardataErrorCase> {
    (|g: &mut Source| {
        let in_encoding = g.index(2) as u8;
        let out_encoding = g.index(3) as u8;
        let term = match g.index(4) {
            0 => gen_chardata_bad(g),
            _ => gen_chardata_node(g, 0),
        };
        ChardataErrorCase {
            term,
            in_encoding,
            out_encoding,
        }
    })
    .with_shrink(shrink_chardata_error_case)
}

/// Generated `erlang:spawn_opt/2` OOM sweep configuration.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpawnOomCase {
    pub link: bool,
    pub monitor: bool,
    pub monitor_alias: bool,
    pub bad_monitor_opt: bool,
    pub min_heap_size: u16,
    pub fail_at: u16,
}

impl SpawnOomCase {
    pub fn size(&self) -> u64 {
        (self.link as u64)
            + (self.monitor as u64)
            + (self.monitor_alias as u64)
            + (self.min_heap_size as u64)
            + (self.fail_at as u64)
    }
}

#[ephyra::generator]
pub fn spawn_oom_case_support(case: &SpawnOomCase) -> bool {
    case.min_heap_size <= 8
        && case.fail_at >= 1
        && case.fail_at <= 14
        && (!case.monitor_alias || case.monitor)
        && (!case.bad_monitor_opt || case.monitor)
        && !(case.monitor_alias && case.bad_monitor_opt)
}

pub fn spawn_oom_case_metrics(case: &SpawnOomCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("link", case.link as u8 as f64),
        ("monitor", case.monitor as u8 as f64),
        ("alias", case.monitor_alias as u8 as f64),
        ("min_heap", case.min_heap_size as f64),
        ("fail_at", case.fail_at as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_spawn_oom_case(case: &SpawnOomCase) -> Vec<SpawnOomCase> {
    let mut out = Vec::new();
    if case.link {
        out.push(SpawnOomCase {
            link: false,
            ..case.clone()
        });
    }
    if case.monitor_alias {
        out.push(SpawnOomCase {
            monitor_alias: false,
            ..case.clone()
        });
    }
    if case.bad_monitor_opt {
        out.push(SpawnOomCase {
            bad_monitor_opt: false,
            ..case.clone()
        });
    }
    if case.monitor && !case.monitor_alias && !case.bad_monitor_opt {
        out.push(SpawnOomCase {
            monitor: false,
            ..case.clone()
        });
    }
    if case.min_heap_size > 0 {
        out.push(SpawnOomCase {
            min_heap_size: 0,
            ..case.clone()
        });
    }
    if case.fail_at > 1 {
        out.push(SpawnOomCase {
            fail_at: case.fail_at - 1,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(spawn_oom_case_support, metrics = spawn_oom_case_metrics)]
pub fn spawn_oom_cases() -> impl Gen<Value = SpawnOomCase> {
    (|g: &mut Source| {
        let link = g.index(2) == 1;
        let monitor = g.index(2) == 1;
        let (monitor_alias, bad_monitor_opt) = if monitor {
            match g.index(3) {
                0 => (false, false),
                1 => (true, false),
                _ => (false, true),
            }
        } else {
            (false, false)
        };
        let min_heap_size = match g.index(3) {
            0 => 0,
            1 => 4,
            _ => g.int(0u16..=8),
        };
        let fail_at = g.int(1u16..=14);
        SpawnOomCase {
            link,
            monitor,
            monitor_alias,
            bad_monitor_opt,
            min_heap_size,
            fail_at,
        }
    })
    .with_shrink(shrink_spawn_oom_case)
}

/// Generated `avmN` native chunk case for testing bounds/version/arch checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ModuleNativeCase {
    Structured {
        version: u16,
        archs: Vec<(u16, u16, u32)>,
        code_len: usize,
        info_size_override: Option<u32>,
    },
    Raw(Vec<u8>),
}

impl ModuleNativeCase {
    pub fn size(&self) -> u64 {
        match self {
            ModuleNativeCase::Structured { archs, code_len, .. } => (archs.len() + *code_len) as u64,
            ModuleNativeCase::Raw(bytes) => bytes.len() as u64,
        }
    }
}

#[ephyra::generator]
pub fn module_native_case_support(case: &ModuleNativeCase) -> bool {
    match case {
        ModuleNativeCase::Structured { archs, code_len, .. } => archs.len() <= 4 && *code_len <= 32,
        ModuleNativeCase::Raw(bytes) => bytes.len() <= 64,
    }
}

pub fn module_native_case_metrics(case: &ModuleNativeCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("size", case.size() as f64)]
}

#[ephyra::shrinker]
fn shrink_module_native_case(case: &ModuleNativeCase) -> Vec<ModuleNativeCase> {
    match case {
        ModuleNativeCase::Raw(bytes) if !bytes.is_empty() => {
            vec![ModuleNativeCase::Raw(bytes[..bytes.len() - 1].to_vec())]
        }
        ModuleNativeCase::Structured { archs, code_len, version, info_size_override } => {
            let mut out = Vec::new();
            if archs.len() > 1 {
                let mut smaller = archs.clone();
                smaller.pop();
                out.push(ModuleNativeCase::Structured {
                    version: *version,
                    archs: smaller,
                    code_len: *code_len,
                    info_size_override: *info_size_override,
                });
            }
            if *code_len > 4 {
                out.push(ModuleNativeCase::Structured {
                    version: *version,
                    archs: archs.clone(),
                    code_len: 4,
                    info_size_override: *info_size_override,
                });
            }
            out
        }
        _ => Vec::new(),
    }
}

#[ephyra::generator(module_native_case_support, metrics = module_native_case_metrics)]
pub fn module_native_cases() -> impl Gen<Value = ModuleNativeCase> {
    (|g: &mut Source| {
        let host_arch: u16 = if cfg!(target_arch = "aarch64") {
            2
        } else if cfg!(target_arch = "x86_64") {
            1
        } else {
            0
        };
        if g.index(5) == 0 {
            let len = g.int(0usize..=24);
            let bytes = (0..len).map(|_| g.int(0u8..=255)).collect();
            return ModuleNativeCase::Raw(bytes);
        }
        let version = match g.index(4) {
            0 | 1 => 1,
            2 => 0,
            _ => 2,
        };
        let n_archs = g.int(0usize..=3);
        let code_len = *g.pick(&[0usize, 4, 8, 16]);
        let mut archs = Vec::with_capacity(n_archs);
        for i in 0..n_archs {
            let arch = match g.index(3) {
                0 => host_arch,
                1 => host_arch.wrapping_add(97),
                _ => g.int(0u16..=5),
            };
            let variant = if g.index(2) == 0 { 1 } else { 0 };
            let offset = match g.index(4) {
                0 => 0,
                1 => (i * 4) as u32,
                2 => code_len as u32,
                _ => (code_len as u32).saturating_add(8),
            };
            archs.push((arch, variant, offset));
        }
        let info_size_override = match g.index(5) {
            0 => Some(0),
            1 => Some(u32::MAX),
            2 => Some(4),
            _ => None,
        };
        ModuleNativeCase::Structured {
            version,
            archs,
            code_len,
            info_size_override,
        }
    })
    .with_shrink(shrink_module_native_case)
}

/// Generated minimal BEAM module configuration for OOM sweep testing.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleOomCase {
    pub has_literals: bool,
    pub has_lines: bool,
    pub imports: u8,
    pub exports: u8,
}

impl ModuleOomCase {
    pub fn size(&self) -> u64 {
        (self.has_literals as u64)
            + (self.has_lines as u64)
            + (self.imports as u64)
            + (self.exports as u64)
    }
}

#[ephyra::generator]
pub fn module_oom_case_support(case: &ModuleOomCase) -> bool {
    case.imports <= 3 && case.exports <= 3
}

pub fn module_oom_case_metrics(case: &ModuleOomCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("literals", case.has_literals as u8 as f64),
        ("lines", case.has_lines as u8 as f64),
        ("imports", case.imports as f64),
        ("exports", case.exports as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_module_oom_case(case: &ModuleOomCase) -> Vec<ModuleOomCase> {
    let mut out = Vec::new();
    if case.has_literals {
        out.push(ModuleOomCase {
            has_literals: false,
            ..case.clone()
        });
    }
    if case.has_lines {
        out.push(ModuleOomCase {
            has_lines: false,
            ..case.clone()
        });
    }
    if case.imports > 0 {
        out.push(ModuleOomCase {
            imports: case.imports - 1,
            ..case.clone()
        });
    }
    if case.exports > 0 {
        out.push(ModuleOomCase {
            exports: case.exports - 1,
            ..case.clone()
        });
    }
    out
}

#[ephyra::generator(module_oom_case_support, metrics = module_oom_case_metrics)]
pub fn module_oom_cases() -> impl Gen<Value = ModuleOomCase> {
    (|g: &mut Source| ModuleOomCase {
        has_literals: g.index(2) == 1,
        has_lines: g.index(2) == 1,
        imports: g.int(0u8..=3),
        exports: g.int(0u8..=3),
    })
    .with_shrink(shrink_module_oom_case)
}

// ---------------------------------------------------------------------------
// Phase 4B-1 generators: gc_stack_dag_cases, refc_resource_cases,
// resources_extra_cases, ets_two_proc_cases, mailbox_ext_cases.
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum GcStackEntry {
    Term(Vec<u8>),
    Cp(u32),
    CatchLabel { mod_idx: u16, label: u16 },
    SharedLeafRef,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GcStackDagCase {
    pub strategy: u8,
    pub shared_leaf: Vec<u8>,
    pub stack: Vec<GcStackEntry>,
    pub garbage: Vec<Vec<u8>>,
    pub ops: Vec<GcOpSpec>,
}

pub fn encode_gc_stack_dag_case(case: &GcStackDagCase) -> Vec<u8> {
    let mut out = Vec::new();
    out.push(case.strategy);
    out.extend_from_slice(&case.shared_leaf);
    out.push(case.stack.len() as u8);
    for entry in &case.stack {
        match entry {
            GcStackEntry::Term(desc) => {
                out.push(0);
                out.extend_from_slice(desc);
            }
            GcStackEntry::Cp(id) => {
                out.push(1);
                out.extend_from_slice(&id.to_le_bytes());
            }
            GcStackEntry::CatchLabel { mod_idx, label } => {
                out.push(2);
                out.extend_from_slice(&mod_idx.to_le_bytes());
                out.extend_from_slice(&label.to_le_bytes());
            }
            GcStackEntry::SharedLeafRef => {
                out.push(3);
            }
        }
    }
    out.push(case.garbage.len() as u8);
    for g in &case.garbage {
        out.extend_from_slice(g);
    }
    out.push(case.ops.len() as u8);
    for op in &case.ops {
        out.push(op.mode);
        out.extend_from_slice(&op.size.to_le_bytes());
    }
    out
}

#[cfg(test)]
fn gc_stack_dag_case_support(case: &GcStackDagCase) -> bool {
    if case.strategy > 2
        || parse_compare_desc(&case.shared_leaf).is_none()
        || case.stack.len() > 6
        || case.garbage.len() > 4
        || case.ops.is_empty()
        || case.ops.len() > 6
    {
        return false;
    }
    for entry in &case.stack {
        if let GcStackEntry::Term(desc) = entry {
            if parse_compare_desc(desc).is_none() {
                return false;
            }
        }
    }
    for g in &case.garbage {
        if parse_compare_desc(g).is_none() {
            return false;
        }
    }
    case.ops.iter().all(|op| op.mode <= 3 && op.size <= 256)
}

#[cfg(test)]
fn gc_stack_dag_case_metrics(case: &GcStackDagCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("strategy", case.strategy as f64),
        ("stack", case.stack.len() as f64),
        ("garbage", case.garbage.len() as f64),
        ("ops", case.ops.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_gc_stack_dag_case(case: &GcStackDagCase) -> Vec<GcStackDagCase> {
    let mut out = Vec::new();
    if case.stack.len() > 1 {
        let mut c = case.clone();
        c.stack.pop();
        out.push(c);
    }
    if !case.garbage.is_empty() {
        let mut c = case.clone();
        c.garbage.pop();
        out.push(c);
    }
    if case.ops.len() > 1 {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

fn gen_small_gc_term_desc(g: &mut Source) -> Vec<u8> {
    let term = match g.index(5) {
        0 => CompareTerm::Int(g.int(-1000i64..=1000)),
        1 => CompareTerm::Tuple(vec![
            CompareTerm::Atom(b"k".to_vec()),
            CompareTerm::Int(g.int(0i64..=100)),
        ]),
        2 => CompareTerm::Binary(vec![g.int(0u8..=255); g.int(0usize..=80)]),
        3 => CompareTerm::List(
            vec![CompareTerm::Int(g.int(0i64..=9)), CompareTerm::Int(g.int(0i64..=9))],
            Box::new(CompareTerm::Nil),
        ),
        _ => CompareTerm::Tuple(vec![]),
    };
    encode_compare_desc(&term)
}

#[ephyra::generator(gc_stack_dag_case_support, metrics = gc_stack_dag_case_metrics)]
pub fn gc_stack_dag_cases() -> impl Gen<Value = GcStackDagCase> {
    (|g: &mut Source| {
        let strategy = g.int(0u8..=2);
        let shared_leaf = gen_small_gc_term_desc(g);
        let stack_len = g.int(0usize..=6);
        let mut stack = Vec::with_capacity(stack_len);
        for _ in 0..stack_len {
            let entry = match g.index(4) {
                0 => GcStackEntry::Term(gen_small_gc_term_desc(g)),
                1 => GcStackEntry::Cp(g.int(0u32..=1000)),
                2 => GcStackEntry::CatchLabel {
                    mod_idx: g.int(0u16..=63),
                    label: g.int(0u16..=500),
                },
                _ => GcStackEntry::SharedLeafRef,
            };
            stack.push(entry);
        }
        let garbage_len = g.int(0usize..=4);
        let garbage = (0..garbage_len).map(|_| gen_small_gc_term_desc(g)).collect();
        let op_len = g.int(1usize..=6);
        let ops = (0..op_len)
            .map(|_| GcOpSpec {
                mode: g.int(0u8..=3),
                size: g.int(0u64..=128),
            })
            .collect();
        GcStackDagCase {
            strategy,
            shared_leaf,
            stack,
            garbage,
            ops,
        }
    })
    .with_shrink(shrink_gc_stack_dag_case)
}

// --- refc_resource_cases ---

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RefcResourceOp {
    IncCount,
    DecCount,
    AddMonitor,
    FireMonitor,
    GetCount,
    RawWord,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RefcResourceCase {
    pub ops: Vec<RefcResourceOp>,
}

pub fn encode_refc_resource_ops(case: &RefcResourceCase) -> Vec<u8> {
    case.ops
        .iter()
        .map(|op| match op {
            RefcResourceOp::IncCount => 0,
            RefcResourceOp::DecCount => 1,
            RefcResourceOp::AddMonitor => 2,
            RefcResourceOp::FireMonitor => 3,
            RefcResourceOp::GetCount => 4,
            RefcResourceOp::RawWord => 5,
        })
        .collect()
}

#[cfg(test)]
fn refc_resource_case_support(case: &RefcResourceCase) -> bool {
    if case.ops.len() > 64 {
        return false;
    }
    let mut count: u64 = 1;
    let mut monitors: u64 = 0;
    let mut dying = false;
    let mut freed = false;
    for op in &case.ops {
        if freed {
            return false;
        }
        match op {
            RefcResourceOp::IncCount => {
                if dying || count >= 100 {
                    return false;
                }
                count += 1;
            }
            RefcResourceOp::DecCount => {
                if count == 0 {
                    return false;
                }
                count -= 1;
                if count == 0 {
                    dying = true;
                    if monitors == 0 {
                        freed = true;
                    }
                }
            }
            RefcResourceOp::AddMonitor => {
                if dying || monitors >= 20 {
                    return false;
                }
                monitors += 1;
            }
            RefcResourceOp::FireMonitor => {
                if monitors == 0 {
                    return false;
                }
                monitors -= 1;
                if dying && monitors == 0 {
                    freed = true;
                }
            }
            RefcResourceOp::GetCount | RefcResourceOp::RawWord => {}
        }
    }
    true
}

#[cfg(test)]
fn refc_resource_case_metrics(case: &RefcResourceCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_refc_resource_case(case: &RefcResourceCase) -> Vec<RefcResourceCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

#[ephyra::generator(refc_resource_case_support, metrics = refc_resource_case_metrics)]
pub fn refc_resource_cases() -> impl Gen<Value = RefcResourceCase> {
    (|g: &mut Source| {
        let max_ops = g.int(0usize..=48);
        let mut ops = Vec::with_capacity(max_ops);
        let mut count: u64 = 1;
        let mut monitors: u64 = 0;
        let mut dying = false;
        let mut freed = false;
        for _ in 0..max_ops {
            if freed {
                break;
            }
            let op = match g.index(6) {
                0 if !dying && count < 100 => RefcResourceOp::IncCount,
                1 if count > 0 => RefcResourceOp::DecCount,
                2 if !dying && monitors < 20 => RefcResourceOp::AddMonitor,
                3 if monitors > 0 => RefcResourceOp::FireMonitor,
                4 => RefcResourceOp::GetCount,
                5 => RefcResourceOp::RawWord,
                _ => RefcResourceOp::GetCount,
            };
            match op {
                RefcResourceOp::IncCount => count += 1,
                RefcResourceOp::DecCount => {
                    count -= 1;
                    if count == 0 {
                        dying = true;
                        if monitors == 0 {
                            freed = true;
                        }
                    }
                }
                RefcResourceOp::AddMonitor => monitors += 1,
                RefcResourceOp::FireMonitor => {
                    monitors -= 1;
                    if dying && monitors == 0 {
                        freed = true;
                    }
                }
                RefcResourceOp::GetCount | RefcResourceOp::RawWord => {}
            }
            ops.push(op);
        }
        RefcResourceCase { ops }
    })
    .with_shrink(shrink_refc_resource_case)
}

// --- resources_extra_cases ---

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResourcesExtraOp {
    Alloc { kind: u8 },
    Keep { r: u8 },
    Release { r: u8 },
    Monitor { r: u8, p: u8 },
    IngestSignals { p: u8 },
    Demonitor { r: u8, mon_idx: u8, wrong_type: bool },
    DestroyProcess { p: u8 },
    Select { r: u8, fd_slot: u8, kind: u8 },
    Notify { fd_slot: u8, is_read: bool, is_write: bool },
    SweepClosed,
    Stats,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResourcesExtraCase {
    pub ops: Vec<ResourcesExtraOp>,
}

pub fn encode_resources_extra_ops(case: &ResourcesExtraCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match *op {
            ResourcesExtraOp::Alloc { kind } => {
                out.push(0);
                out.push(kind);
            }
            ResourcesExtraOp::Keep { r } => {
                out.push(1);
                out.push(r);
            }
            ResourcesExtraOp::Release { r } => {
                out.push(2);
                out.push(r);
            }
            ResourcesExtraOp::Monitor { r, p } => {
                out.push(3);
                out.push(r);
                out.push(p);
            }
            ResourcesExtraOp::IngestSignals { p } => {
                out.push(4);
                out.push(p);
            }
            ResourcesExtraOp::Demonitor { r, mon_idx, wrong_type } => {
                out.push(5);
                out.push(r);
                out.push(mon_idx);
                out.push(u8::from(wrong_type));
            }
            ResourcesExtraOp::DestroyProcess { p } => {
                out.push(6);
                out.push(p);
            }
            ResourcesExtraOp::Select { r, fd_slot, kind } => {
                out.push(7);
                out.push(r);
                out.push(fd_slot);
                out.push(kind);
            }
            ResourcesExtraOp::Notify { fd_slot, is_read, is_write } => {
                out.push(8);
                out.push(fd_slot);
                out.push(u8::from(is_read));
                out.push(u8::from(is_write));
            }
            ResourcesExtraOp::SweepClosed => out.push(9),
            ResourcesExtraOp::Stats => out.push(10),
        }
    }
    out
}

#[cfg(test)]
fn resources_extra_case_support(case: &ResourcesExtraCase) -> bool {
    if case.ops.len() > 64 {
        return false;
    }
    let mut r_counts: Vec<u32> = Vec::new();
    let mut mon_count: usize = 0;
    for op in &case.ops {
        match *op {
            ResourcesExtraOp::Alloc { kind } => {
                if kind > 2 || r_counts.len() >= 4 {
                    return false;
                }
                r_counts.push(1);
            }
            ResourcesExtraOp::Keep { r } => {
                if (r as usize) >= r_counts.len() || r_counts[r as usize] == 0 {
                    return false;
                }
                r_counts[r as usize] += 1;
            }
            ResourcesExtraOp::Release { r } => {
                if (r as usize) >= r_counts.len() || r_counts[r as usize] == 0 {
                    return false;
                }
                r_counts[r as usize] -= 1;
            }
            ResourcesExtraOp::Monitor { r, p } => {
                if (r as usize) >= r_counts.len()
                    || r_counts[r as usize] == 0
                    || p > 3
                    || mon_count >= 16
                {
                    return false;
                }
                mon_count += 1;
            }
            ResourcesExtraOp::IngestSignals { p } | ResourcesExtraOp::DestroyProcess { p } => {
                if p > 2 {
                    return false;
                }
            }
            ResourcesExtraOp::Demonitor { r, mon_idx, .. } => {
                if (r as usize) >= r_counts.len()
                    || r_counts[r as usize] == 0
                    || (mon_idx as usize) >= mon_count
                {
                    return false;
                }
            }
            ResourcesExtraOp::Select { r, fd_slot, kind } => {
                if (r as usize) >= r_counts.len()
                    || r_counts[r as usize] == 0
                    || fd_slot > 1
                    || kind > 9
                {
                    return false;
                }
            }
            ResourcesExtraOp::Notify { fd_slot, .. } => {
                if fd_slot > 1 {
                    return false;
                }
            }
            ResourcesExtraOp::SweepClosed | ResourcesExtraOp::Stats => {}
        }
    }
    true
}

#[cfg(test)]
fn resources_extra_case_metrics(case: &ResourcesExtraCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_resources_extra_case(case: &ResourcesExtraCase) -> Vec<ResourcesExtraCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

#[ephyra::generator(resources_extra_case_support, metrics = resources_extra_case_metrics)]
pub fn resources_extra_cases() -> impl Gen<Value = ResourcesExtraCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=40);
        let mut ops = Vec::with_capacity(n);
        let mut r_counts: Vec<u32> = Vec::new();
        let mut mon_count: usize = 0;
        for _ in 0..n {
            let live: Vec<u8> = r_counts
                .iter()
                .enumerate()
                .filter_map(|(i, &c)| (c > 0).then_some(i as u8))
                .collect();
            let op = if live.is_empty() && r_counts.len() < 4 {
                let kind = g.int(0u8..=2);
                r_counts.push(1);
                ResourcesExtraOp::Alloc { kind }
            } else {
                match g.index(11) {
                    0 if r_counts.len() < 4 => {
                        let kind = g.int(0u8..=2);
                        r_counts.push(1);
                        ResourcesExtraOp::Alloc { kind }
                    }
                    1 if !live.is_empty() => {
                        let r = live[g.index(live.len())];
                        r_counts[r as usize] += 1;
                        ResourcesExtraOp::Keep { r }
                    }
                    2 if !live.is_empty() => {
                        let r = live[g.index(live.len())];
                        r_counts[r as usize] -= 1;
                        ResourcesExtraOp::Release { r }
                    }
                    3 if !live.is_empty() && mon_count < 16 => {
                        let r = live[g.index(live.len())];
                        let p = g.int(0u8..=3);
                        mon_count += 1;
                        ResourcesExtraOp::Monitor { r, p }
                    }
                    4 => ResourcesExtraOp::IngestSignals { p: g.int(0u8..=2) },
                    5 if !live.is_empty() && mon_count > 0 => ResourcesExtraOp::Demonitor {
                        r: live[g.index(live.len())],
                        mon_idx: g.index(mon_count) as u8,
                        wrong_type: g.bool_with(0.25),
                    },
                    6 => ResourcesExtraOp::DestroyProcess { p: g.int(0u8..=2) },
                    7 if !live.is_empty() => ResourcesExtraOp::Select {
                        r: live[g.index(live.len())],
                        fd_slot: g.int(0u8..=1),
                        kind: g.int(0u8..=9),
                    },
                    8 => ResourcesExtraOp::Notify {
                        fd_slot: g.int(0u8..=1),
                        is_read: g.bool_with(0.5),
                        is_write: g.bool_with(0.5),
                    },
                    9 => ResourcesExtraOp::SweepClosed,
                    _ => ResourcesExtraOp::Stats,
                }
            };
            ops.push(op);
        }
        ResourcesExtraCase { ops }
    })
    .with_shrink(shrink_resources_extra_case)
}

// --- ets_two_proc_cases ---

#[derive(Clone, Debug, PartialEq)]
pub enum EtsTwoProcOp {
    Create {
        proc: u8,
        name: Vec<u8>,
        named: bool,
        table_type: u8,
        access: u8,
        key_index: u32,
    },
    Insert {
        proc: u8,
        slot: u8,
        entry: CompareTerm,
        as_new: bool,
    },
    InsertMany {
        proc: u8,
        slot: u8,
        entries: Vec<CompareTerm>,
        improper_tail: Option<CompareTerm>,
        as_new: bool,
    },
    Lookup {
        proc: u8,
        slot: u8,
        key: CompareTerm,
    },
    Take {
        proc: u8,
        slot: u8,
        key: CompareTerm,
    },
    Member {
        proc: u8,
        slot: u8,
        key: CompareTerm,
    },
    Delete {
        proc: u8,
        slot: u8,
        key: CompareTerm,
    },
    DeleteTable {
        proc: u8,
        slot: u8,
    },
    DeleteOwnedTables {
        proc: u8,
    },
    CheckRefc,
    UpdateCounter {
        proc: u8,
        slot: u8,
        key: CompareTerm,
        op: CompareTerm,
        default: Option<CompareTerm>,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub struct EtsTwoProcCase {
    pub ops: Vec<EtsTwoProcOp>,
}

pub fn encode_ets_two_proc_ops(case: &EtsTwoProcCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            EtsTwoProcOp::Create {
                proc,
                name,
                named,
                table_type,
                access,
                key_index,
            } => {
                out.push(0);
                out.push(*proc);
                out.extend_from_slice(&encode_compare_desc(&CompareTerm::Atom(name.clone())));
                out.push(u8::from(*named));
                out.push(*table_type);
                out.push(*access);
                out.extend_from_slice(&key_index.to_le_bytes());
            }
            EtsTwoProcOp::Insert {
                proc,
                slot,
                entry,
                as_new,
            } => {
                out.push(1);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(entry));
                out.push(u8::from(*as_new));
            }
            EtsTwoProcOp::InsertMany {
                proc,
                slot,
                entries,
                improper_tail,
                as_new,
            } => {
                out.push(2);
                out.push(*proc);
                out.push(*slot);
                out.push(u8::from(*as_new));
                out.push(entries.len() as u8);
                for e in entries {
                    out.extend_from_slice(&encode_compare_desc(e));
                }
                match improper_tail {
                    Some(t) => {
                        out.push(1);
                        out.extend_from_slice(&encode_compare_desc(t));
                    }
                    None => out.push(0),
                }
            }
            EtsTwoProcOp::Lookup { proc, slot, key } => {
                out.push(3);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(key));
            }
            EtsTwoProcOp::Take { proc, slot, key } => {
                out.push(4);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(key));
            }
            EtsTwoProcOp::Member { proc, slot, key } => {
                out.push(5);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(key));
            }
            EtsTwoProcOp::Delete { proc, slot, key } => {
                out.push(6);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(key));
            }
            EtsTwoProcOp::DeleteTable { proc, slot } => {
                out.push(7);
                out.push(*proc);
                out.push(*slot);
            }
            EtsTwoProcOp::DeleteOwnedTables { proc } => {
                out.push(8);
                out.push(*proc);
            }
            EtsTwoProcOp::CheckRefc => out.push(9),
            EtsTwoProcOp::UpdateCounter {
                proc,
                slot,
                key,
                op,
                default,
            } => {
                out.push(10);
                out.push(*proc);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(key));
                out.extend_from_slice(&encode_compare_desc(op));
                match default {
                    Some(d) => {
                        out.push(1);
                        out.extend_from_slice(&encode_compare_desc(d));
                    }
                    None => out.push(0),
                }
            }
        }
    }
    out
}

#[cfg(test)]
fn ets_two_proc_case_support(case: &EtsTwoProcCase) -> bool {
    if case.ops.len() > 32 {
        return false;
    }
    let mut created = 0usize;
    let mut live_names: Vec<Vec<u8>> = Vec::new();
    for op in &case.ops {
        match op {
            EtsTwoProcOp::Create {
                proc,
                name,
                named,
                table_type,
                access,
                key_index,
            } => {
                if *proc > 1
                    || created >= 16
                    || name.is_empty()
                    || !matches!(table_type, 0 | 2 | 3)
                    || *access > 2
                    || *key_index > 1
                {
                    return false;
                }
                if !(*named && live_names.contains(name)) {
                    created += 1;
                    if *named {
                        live_names.push(name.clone());
                    }
                }
            }
            EtsTwoProcOp::Insert { proc, slot, .. }
            | EtsTwoProcOp::Lookup { proc, slot, .. }
            | EtsTwoProcOp::Take { proc, slot, .. }
            | EtsTwoProcOp::Member { proc, slot, .. }
            | EtsTwoProcOp::Delete { proc, slot, .. }
            | EtsTwoProcOp::DeleteTable { proc, slot }
            | EtsTwoProcOp::UpdateCounter { proc, slot, .. } => {
                if *proc > 1 || (*slot as usize) >= created {
                    return false;
                }
            }
            EtsTwoProcOp::InsertMany {
                proc,
                slot,
                entries,
                ..
            } => {
                if *proc > 1 || (*slot as usize) >= created || entries.len() > 6 {
                    return false;
                }
            }
            EtsTwoProcOp::DeleteOwnedTables { proc } => {
                if *proc > 1 {
                    return false;
                }
            }
            EtsTwoProcOp::CheckRefc => {}
        }
    }
    true
}

#[cfg(test)]
fn ets_two_proc_case_metrics(case: &EtsTwoProcCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_ets_two_proc_case(case: &EtsTwoProcCase) -> Vec<EtsTwoProcCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

fn gen_ets_two_proc_key(g: &mut Source) -> CompareTerm {
    match g.index(4) {
        0 => CompareTerm::Int(g.int(0i64..=3)),
        1 => CompareTerm::Atom(vec![b'a' + g.int(0u8..=2)]),
        2 => CompareTerm::Binary(vec![0x41; g.int(0usize..=4)]),
        _ => CompareTerm::Int(0),
    }
}

fn gen_ets_val(g: &mut Source) -> CompareTerm {
    match g.index(4) {
        0 => CompareTerm::Int(g.int(-5i64..=5)),
        1 => CompareTerm::Binary(vec![g.int(1u8..=250); 72]),
        2 => CompareTerm::Atom(b"v".to_vec()),
        _ => CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Binary(vec![0x33; 68])]),
    }
}

#[ephyra::generator(ets_two_proc_case_support, metrics = ets_two_proc_case_metrics)]
pub fn ets_two_proc_cases() -> impl Gen<Value = EtsTwoProcCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=24);
        let mut ops = Vec::with_capacity(n);
        let mut created = 0usize;
        let names = [b"t0".as_slice(), b"t1".as_slice(), b"t2".as_slice()];
        let mut live_names: Vec<Vec<u8>> = Vec::new();
        for _ in 0..n {
            let proc = g.int(0u8..=1);
            if created == 0 || (created < 6 && g.bool_with(0.2)) {
                let name = names[g.index(names.len())].to_vec();
                let named = g.bool_with(0.5);
                let table_type = [0u8, 2, 3][g.index(3)];
                let access = g.int(0u8..=2);
                let key_index = g.int(0u32..=1);
                if !(named && live_names.contains(&name)) {
                    created += 1;
                    if named {
                        live_names.push(name.clone());
                    }
                }
                ops.push(EtsTwoProcOp::Create {
                    proc,
                    name,
                    named,
                    table_type,
                    access,
                    key_index,
                });
                continue;
            }
            let slot = g.index(created) as u8;
            let op = match g.index(10) {
                0 => {
                    let k = gen_ets_two_proc_key(g);
                    let v = gen_ets_val(g);
                    let entry = if g.bool_with(0.15) {
                        CompareTerm::Atom(b"bad".to_vec())
                    } else {
                        CompareTerm::Tuple(vec![k, v])
                    };
                    EtsTwoProcOp::Insert {
                        proc,
                        slot,
                        entry,
                        as_new: g.bool_with(0.4),
                    }
                }
                1 => {
                    let cnt = g.int(0usize..=5);
                    let entries = (0..cnt)
                        .map(|_| {
                            if g.bool_with(0.15) {
                                CompareTerm::Int(99)
                            } else {
                                CompareTerm::Tuple(vec![gen_ets_two_proc_key(g), gen_ets_val(g)])
                            }
                        })
                        .collect();
                    let improper_tail = if g.bool_with(0.2) {
                        Some(CompareTerm::Atom(b"imp".to_vec()))
                    } else {
                        None
                    };
                    EtsTwoProcOp::InsertMany {
                        proc,
                        slot,
                        entries,
                        improper_tail,
                        as_new: g.bool_with(0.4),
                    }
                }
                2 => EtsTwoProcOp::Lookup {
                    proc,
                    slot,
                    key: gen_ets_two_proc_key(g),
                },
                3 => EtsTwoProcOp::Take {
                    proc,
                    slot,
                    key: gen_ets_two_proc_key(g),
                },
                4 => EtsTwoProcOp::Member {
                    proc,
                    slot,
                    key: gen_ets_two_proc_key(g),
                },
                5 => EtsTwoProcOp::Delete {
                    proc,
                    slot,
                    key: gen_ets_two_proc_key(g),
                },
                6 => EtsTwoProcOp::DeleteTable { proc, slot },
                7 => EtsTwoProcOp::DeleteOwnedTables { proc },
                8 => EtsTwoProcOp::UpdateCounter {
                    proc,
                    slot,
                    key: gen_ets_two_proc_key(g),
                    op: if g.bool_with(0.5) {
                        CompareTerm::Int(g.int(-2i64..=3))
                    } else {
                        CompareTerm::Tuple(vec![CompareTerm::Int(2), CompareTerm::Int(g.int(-2i64..=3))])
                    },
                    default: if g.bool_with(0.4) {
                        Some(CompareTerm::Tuple(vec![CompareTerm::Int(0), CompareTerm::Int(0)]))
                    } else {
                        None
                    },
                },
                _ => EtsTwoProcOp::CheckRefc,
            };
            ops.push(op);
        }
        EtsTwoProcCase { ops }
    })
    .with_shrink(shrink_ets_two_proc_case)
}

// --- mailbox_ext_cases ---

#[derive(Clone, Debug, PartialEq)]
pub enum MailboxExtOp {
    Send(CompareTerm),
    CreateAlias { alias_type: u8 },
    Unalias { slot: u8 },
    SendAlias { slot: u8, term: CompareTerm },
    SendMonitorDown { slot: u8 },
    Process,
    Take,
    Next,
    Reset,
    Peek,
    Size,
    Len,
    NormalLen,
    Collect,
    RefcStats,
    Crashdump,
}

#[derive(Clone, Debug, PartialEq)]
pub struct MailboxExtCase {
    pub ops: Vec<MailboxExtOp>,
}

pub fn encode_mailbox_ext_ops(case: &MailboxExtCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match op {
            MailboxExtOp::Send(t) => {
                out.push(0);
                out.extend_from_slice(&encode_compare_desc(t));
            }
            MailboxExtOp::CreateAlias { alias_type } => {
                out.push(1);
                out.push(*alias_type);
            }
            MailboxExtOp::Unalias { slot } => {
                out.push(2);
                out.push(*slot);
            }
            MailboxExtOp::SendAlias { slot, term } => {
                out.push(3);
                out.push(*slot);
                out.extend_from_slice(&encode_compare_desc(term));
            }
            MailboxExtOp::SendMonitorDown { slot } => {
                out.push(4);
                out.push(*slot);
            }
            MailboxExtOp::Process => out.push(5),
            MailboxExtOp::Take => out.push(6),
            MailboxExtOp::Next => out.push(7),
            MailboxExtOp::Reset => out.push(8),
            MailboxExtOp::Peek => out.push(9),
            MailboxExtOp::Size => out.push(10),
            MailboxExtOp::Len => out.push(11),
            MailboxExtOp::NormalLen => out.push(12),
            MailboxExtOp::Collect => out.push(13),
            MailboxExtOp::RefcStats => out.push(14),
            MailboxExtOp::Crashdump => out.push(15),
        }
    }
    out
}

#[cfg(test)]
fn mailbox_ext_case_support(case: &MailboxExtCase) -> bool {
    if case.ops.len() > 40 {
        return false;
    }
    let mut aliases = 0usize;
    for op in &case.ops {
        match op {
            MailboxExtOp::CreateAlias { alias_type } => {
                if *alias_type > 2 || aliases >= 8 {
                    return false;
                }
                aliases += 1;
            }
            MailboxExtOp::Unalias { slot } => {
                if (*slot as usize) >= aliases {
                    return false;
                }
            }
            MailboxExtOp::SendAlias { slot, .. } | MailboxExtOp::SendMonitorDown { slot } => {
                if *slot != 0xFF && (*slot as usize) >= aliases {
                    return false;
                }
            }
            _ => {}
        }
    }
    true
}

#[cfg(test)]
fn mailbox_ext_case_metrics(case: &MailboxExtCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_mailbox_ext_case(case: &MailboxExtCase) -> Vec<MailboxExtCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

fn gen_mbox_term(g: &mut Source) -> CompareTerm {
    match g.index(5) {
        0 => CompareTerm::Int(g.int(-10i64..=10)),
        1 => CompareTerm::Atom(b"m".to_vec()),
        2 => CompareTerm::Binary(vec![g.int(1u8..=250); 72]),
        3 => CompareTerm::Tuple(vec![CompareTerm::Atom(b"t".to_vec()), CompareTerm::Int(g.int(0i64..=9))]),
        _ => CompareTerm::List(vec![CompareTerm::Int(1)], Box::new(CompareTerm::Nil)),
    }
}

#[ephyra::generator(mailbox_ext_case_support, metrics = mailbox_ext_case_metrics)]
pub fn mailbox_ext_cases() -> impl Gen<Value = MailboxExtCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=32);
        let mut ops = Vec::with_capacity(n);
        let mut aliases = 0usize;
        for _ in 0..n {
            let op = match g.index(16) {
                0 | 1 => MailboxExtOp::Send(gen_mbox_term(g)),
                2 if aliases < 8 => {
                    aliases += 1;
                    MailboxExtOp::CreateAlias {
                        alias_type: g.int(0u8..=2),
                    }
                }
                3 if aliases > 0 => MailboxExtOp::Unalias {
                    slot: g.index(aliases) as u8,
                },
                4 | 5 => MailboxExtOp::SendAlias {
                    slot: if aliases == 0 || g.bool_with(0.2) {
                        0xFF
                    } else {
                        g.index(aliases) as u8
                    },
                    term: gen_mbox_term(g),
                },
                6 => MailboxExtOp::SendMonitorDown {
                    slot: if aliases == 0 || g.bool_with(0.2) {
                        0xFF
                    } else {
                        g.index(aliases) as u8
                    },
                },
                7 => MailboxExtOp::Process,
                8 => MailboxExtOp::Take,
                9 => MailboxExtOp::Next,
                10 => MailboxExtOp::Reset,
                11 => MailboxExtOp::Peek,
                12 => MailboxExtOp::Size,
                13 => MailboxExtOp::Len,
                14 => MailboxExtOp::NormalLen,
                _ => match g.index(3) {
                    0 => MailboxExtOp::Collect,
                    1 => MailboxExtOp::RefcStats,
                    _ => MailboxExtOp::Crashdump,
                },
            };
            ops.push(op);
        }
        MailboxExtCase { ops }
    })
    .with_shrink(shrink_mailbox_ext_case)
}

// ---------------------------------------------------------------------------
// Phase 4B-2 generators: scheduler_ext_cases, scheduler_timeout_ext_cases,
// spawn4_oom_cases, port_gen_message_cases, generic_unix_file_cases.
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SchedulerExtOp {
    Create,
    CreateLeader,
    CreateSpawning,
    InitReady(u8),
    MakeReady(u8),
    RunOnce,
    Next(u8),
    Wait(u8),
    Terminate(u8),
    Flags(u8),
    ReadyQueue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SchedulerExtCase {
    pub ops: Vec<SchedulerExtOp>,
}

pub fn encode_scheduler_ext_ops(case: &SchedulerExtCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match *op {
            SchedulerExtOp::Create => out.push(0),
            SchedulerExtOp::CreateLeader => out.push(1),
            SchedulerExtOp::CreateSpawning => out.push(2),
            SchedulerExtOp::InitReady(s) => {
                out.push(3);
                out.push(s);
            }
            SchedulerExtOp::MakeReady(s) => {
                out.push(4);
                out.push(s);
            }
            SchedulerExtOp::RunOnce => out.push(5),
            SchedulerExtOp::Next(s) => {
                out.push(6);
                out.push(s);
            }
            SchedulerExtOp::Wait(s) => {
                out.push(7);
                out.push(s);
            }
            SchedulerExtOp::Terminate(s) => {
                out.push(8);
                out.push(s);
            }
            SchedulerExtOp::Flags(s) => {
                out.push(9);
                out.push(s);
            }
            SchedulerExtOp::ReadyQueue => out.push(10),
        }
    }
    out
}

#[cfg(test)]
fn sched_ext_case_support(case: &SchedulerExtCase) -> bool {
    const F_READY: u64 = 8;
    const F_KILLED: u64 = 16;
    const F_RUNNING: u64 = 4;
    const F_SPAWNING: u64 = 128;
    if case.ops.len() > 40 {
        return false;
    }
    let mut flags: Vec<u64> = Vec::new();
    let mut alive: Vec<bool> = Vec::new();
    let mut leader: Vec<bool> = Vec::new();
    let mut ready: Vec<u8> = Vec::new();
    for op in &case.ops {
        match *op {
            SchedulerExtOp::Create | SchedulerExtOp::CreateLeader | SchedulerExtOp::CreateSpawning => {
                if flags.len() >= 16 {
                    return false;
                }
                flags.push(if matches!(op, SchedulerExtOp::CreateSpawning) { F_SPAWNING } else { 0 });
                alive.push(true);
                leader.push(matches!(op, SchedulerExtOp::CreateLeader));
            }
            SchedulerExtOp::InitReady(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] {
                    return false;
                }
                flags[idx] &= !F_SPAWNING;
                if flags[idx] & F_KILLED == 0 {
                    flags[idx] |= F_READY;
                    ready.retain(|&x| x != s);
                    ready.push(s);
                }
            }
            SchedulerExtOp::MakeReady(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] {
                    return false;
                }
                if flags[idx] & (F_KILLED | F_SPAWNING) == 0 {
                    flags[idx] |= F_READY;
                    ready.retain(|&x| x != s);
                    ready.push(s);
                }
            }
            SchedulerExtOp::RunOnce => {
                let Some(pos) = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0) else {
                    return false;
                };
                let chosen = ready.remove(pos) as usize;
                flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
            }
            SchedulerExtOp::Next(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] || flags[idx] & F_RUNNING == 0 {
                    return false;
                }
                ready.retain(|&x| x != s);
                ready.push(s);
                flags[idx] &= !F_RUNNING;
                let Some(pos) = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0) else {
                    return false;
                };
                let chosen = ready.remove(pos) as usize;
                flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
            }
            SchedulerExtOp::Wait(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] || flags[idx] & F_RUNNING == 0 {
                    return false;
                }
                flags[idx] &= !F_RUNNING;
                let Some(pos) = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0) else {
                    return false;
                };
                let chosen = ready.remove(pos) as usize;
                flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
            }
            SchedulerExtOp::Terminate(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] {
                    return false;
                }
                flags[idx] |= F_KILLED;
                ready.retain(|&x| x != s);
                if !leader[idx] {
                    alive[idx] = false;
                }
            }
            SchedulerExtOp::Flags(s) => {
                let idx = s as usize;
                if idx >= flags.len() || !alive[idx] {
                    return false;
                }
            }
            SchedulerExtOp::ReadyQueue => {}
        }
    }
    true
}

#[cfg(test)]
fn sched_ext_case_metrics(case: &SchedulerExtCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_sched_ext_case(case: &SchedulerExtCase) -> Vec<SchedulerExtCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

#[ephyra::generator(sched_ext_case_support, metrics = sched_ext_case_metrics)]
pub fn scheduler_ext_cases() -> impl Gen<Value = SchedulerExtCase> {
    (|g: &mut Source| {
        const F_READY: u64 = 8;
        const F_KILLED: u64 = 16;
        const F_RUNNING: u64 = 4;
        const F_SPAWNING: u64 = 128;
        let n = g.int(1usize..=28);
        let mut ops = Vec::with_capacity(n);
        let mut flags: Vec<u64> = Vec::new();
        let mut alive: Vec<bool> = Vec::new();
        let mut leader: Vec<bool> = Vec::new();
        let mut ready: Vec<u8> = Vec::new();
        for _ in 0..n {
            let live: Vec<u8> = alive
                .iter()
                .enumerate()
                .filter_map(|(i, &a)| a.then_some(i as u8))
                .collect();
            let running: Vec<u8> = live
                .iter()
                .copied()
                .filter(|&s| flags[s as usize] & F_RUNNING != 0)
                .collect();
            let has_runnable = ready.iter().any(|&x| flags[x as usize] & F_RUNNING == 0);
            let op = if live.is_empty() && flags.len() < 16 {
                match g.index(3) {
                    0 => {
                        flags.push(0);
                        alive.push(true);
                        leader.push(false);
                        SchedulerExtOp::Create
                    }
                    1 => {
                        flags.push(0);
                        alive.push(true);
                        leader.push(true);
                        SchedulerExtOp::CreateLeader
                    }
                    _ => {
                        flags.push(F_SPAWNING);
                        alive.push(true);
                        leader.push(false);
                        SchedulerExtOp::CreateSpawning
                    }
                }
            } else {
                match g.index(11) {
                    0 if flags.len() < 16 => {
                        let k = g.index(3);
                        flags.push(if k == 2 { F_SPAWNING } else { 0 });
                        alive.push(true);
                        leader.push(k == 1);
                        match k {
                            0 => SchedulerExtOp::Create,
                            1 => SchedulerExtOp::CreateLeader,
                            _ => SchedulerExtOp::CreateSpawning,
                        }
                    }
                    1 if !live.is_empty() => {
                        let s = live[g.index(live.len())];
                        flags[s as usize] &= !F_SPAWNING;
                        if flags[s as usize] & F_KILLED == 0 {
                            flags[s as usize] |= F_READY;
                            ready.retain(|&x| x != s);
                            ready.push(s);
                        }
                        SchedulerExtOp::InitReady(s)
                    }
                    2 if !live.is_empty() => {
                        let s = live[g.index(live.len())];
                        if flags[s as usize] & (F_KILLED | F_SPAWNING) == 0 {
                            flags[s as usize] |= F_READY;
                            ready.retain(|&x| x != s);
                            ready.push(s);
                        }
                        SchedulerExtOp::MakeReady(s)
                    }
                    3 if has_runnable => {
                        let pos = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0).unwrap();
                        let chosen = ready.remove(pos) as usize;
                        flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
                        SchedulerExtOp::RunOnce
                    }
                    4 if !running.is_empty() => {
                        let s = running[g.index(running.len())];
                        ready.retain(|&x| x != s);
                        ready.push(s);
                        flags[s as usize] &= !F_RUNNING;
                        let pos = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0).unwrap();
                        let chosen = ready.remove(pos) as usize;
                        flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
                        SchedulerExtOp::Next(s)
                    }
                    5 if !running.is_empty() && (has_runnable || flags[running[0] as usize] & F_READY != 0) => {
                        let s = running.iter().copied().find(|&x| has_runnable || flags[x as usize] & F_READY != 0).unwrap();
                        flags[s as usize] &= !F_RUNNING;
                        if let Some(pos) = ready.iter().position(|&x| flags[x as usize] & F_RUNNING == 0) {
                            let chosen = ready.remove(pos) as usize;
                            flags[chosen] = (flags[chosen] & !F_READY) | F_RUNNING;
                            SchedulerExtOp::Wait(s)
                        } else {
                            flags[s as usize] |= F_RUNNING;
                            SchedulerExtOp::ReadyQueue
                        }
                    }
                    6 if !live.is_empty() => {
                        let s = live[g.index(live.len())];
                        flags[s as usize] |= F_KILLED;
                        ready.retain(|&x| x != s);
                        if !leader[s as usize] {
                            alive[s as usize] = false;
                        }
                        SchedulerExtOp::Terminate(s)
                    }
                    7 if !live.is_empty() => SchedulerExtOp::Flags(live[g.index(live.len())]),
                    _ => SchedulerExtOp::ReadyQueue,
                }
            };
            ops.push(op);
        }
        SchedulerExtCase { ops }
    })
    .with_shrink(shrink_sched_ext_case)
}

// --- scheduler_timeout_ext_cases ---

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SchedulerTimeoutExtOp {
    Create { leader: bool },
    SetExactExpiry { slot: u8, expiry: u64 },
    CancelTimeout(u8),
    TickAt(u64),
    Terminate(u8),
    Flags(u8),
    TimerCount,
    ReadyQueue,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SchedulerTimeoutExtCase {
    pub ops: Vec<SchedulerTimeoutExtOp>,
}

pub fn encode_scheduler_timeout_ext_ops(case: &SchedulerTimeoutExtCase) -> Vec<u8> {
    let mut out = Vec::new();
    for op in &case.ops {
        match *op {
            SchedulerTimeoutExtOp::Create { leader } => {
                out.push(0);
                out.push(u8::from(leader));
            }
            SchedulerTimeoutExtOp::SetExactExpiry { slot, expiry } => {
                out.push(2);
                out.push(slot);
                out.extend_from_slice(&expiry.to_le_bytes());
            }
            SchedulerTimeoutExtOp::CancelTimeout(s) => {
                out.push(3);
                out.push(s);
            }
            SchedulerTimeoutExtOp::TickAt(now) => {
                out.push(4);
                out.extend_from_slice(&now.to_le_bytes());
            }
            SchedulerTimeoutExtOp::Terminate(s) => {
                out.push(5);
                out.push(s);
            }
            SchedulerTimeoutExtOp::Flags(s) => {
                out.push(6);
                out.push(s);
            }
            SchedulerTimeoutExtOp::TimerCount => out.push(7),
            SchedulerTimeoutExtOp::ReadyQueue => out.push(8),
        }
    }
    out
}

#[cfg(test)]
fn sched_to_ext_support(case: &SchedulerTimeoutExtCase) -> bool {
    if case.ops.len() > 40 {
        return false;
    }
    let mut alive: Vec<bool> = Vec::new();
    let mut leader: Vec<bool> = Vec::new();
    let mut armed: Vec<Option<u64>> = Vec::new();
    for op in &case.ops {
        match *op {
            SchedulerTimeoutExtOp::Create { leader: l } => {
                if alive.len() >= 16 {
                    return false;
                }
                alive.push(true);
                leader.push(l);
                armed.push(None);
            }
            SchedulerTimeoutExtOp::SetExactExpiry { slot, expiry } => {
                let i = slot as usize;
                if i >= alive.len() || !alive[i] || armed[i].is_some() {
                    return false;
                }
                armed[i] = Some(expiry);
            }
            SchedulerTimeoutExtOp::CancelTimeout(s) => {
                let i = s as usize;
                if i >= alive.len() || !alive[i] {
                    return false;
                }
                armed[i] = None;
            }
            SchedulerTimeoutExtOp::TickAt(now) => {
                for a in &mut armed {
                    if let Some(exp) = *a {
                        if exp <= now {
                            *a = None;
                        }
                    }
                }
            }
            SchedulerTimeoutExtOp::Terminate(s) => {
                let i = s as usize;
                if i >= alive.len() || !alive[i] {
                    return false;
                }
                if !leader[i] {
                    alive[i] = false;
                    armed[i] = None;
                }
            }
            SchedulerTimeoutExtOp::Flags(s) => {
                let i = s as usize;
                if i >= alive.len() || !alive[i] {
                    return false;
                }
            }
            SchedulerTimeoutExtOp::TimerCount | SchedulerTimeoutExtOp::ReadyQueue => {}
        }
    }
    true
}

#[cfg(test)]
fn sched_to_ext_metrics(case: &SchedulerTimeoutExtCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_sched_to_ext_case(case: &SchedulerTimeoutExtCase) -> Vec<SchedulerTimeoutExtCase> {
    let mut out = Vec::new();
    if !case.ops.is_empty() {
        let mut c = case.clone();
        c.ops.pop();
        out.push(c);
    }
    out
}

#[ephyra::generator(sched_to_ext_support, metrics = sched_to_ext_metrics)]
pub fn scheduler_timeout_ext_cases() -> impl Gen<Value = SchedulerTimeoutExtCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=28);
        let mut ops = Vec::with_capacity(n);
        let mut alive: Vec<bool> = Vec::new();
        let mut leader: Vec<bool> = Vec::new();
        let mut live_timers: Vec<(u8, u64)> = Vec::new();
        let expiries = [0u64, 1, 5, 10, 10, 20, u64::MAX - 1, u64::MAX];
        for _ in 0..n {
            let live: Vec<u8> = alive
                .iter()
                .enumerate()
                .filter_map(|(i, &a)| a.then_some(i as u8))
                .collect();
            let op = if live.is_empty() && alive.len() < 16 {
                let l = g.bool_with(0.4);
                alive.push(true);
                leader.push(l);
                SchedulerTimeoutExtOp::Create { leader: l }
            } else {
                match g.index(8) {
                    0 if alive.len() < 16 => {
                        let l = g.bool_with(0.4);
                        alive.push(true);
                        leader.push(l);
                        SchedulerTimeoutExtOp::Create { leader: l }
                    }
                    1 => {
                        let unarmed: Vec<u8> = live
                            .iter()
                            .copied()
                            .filter(|s| !live_timers.iter().any(|(t, _)| t == s))
                            .collect();
                        if let Some(&s) = unarmed.get(g.index(unarmed.len().max(1))) {
                            let exp = *g.pick(&expiries);
                            live_timers.push((s, exp));
                            SchedulerTimeoutExtOp::SetExactExpiry { slot: s, expiry: exp }
                        } else {
                            SchedulerTimeoutExtOp::TimerCount
                        }
                    }
                    2 if !live.is_empty() => {
                        let s = live[g.index(live.len())];
                        live_timers.retain(|(t, _)| *t != s);
                        SchedulerTimeoutExtOp::CancelTimeout(s)
                    }
                    3 => {
                        let now = *g.pick(&[0u64, 4, 5, 10, 15, 25, u64::MAX - 2, u64::MAX]);
                        live_timers.retain(|(_, exp)| *exp > now);
                        SchedulerTimeoutExtOp::TickAt(now)
                    }
                    4 if !live.is_empty() => {
                        let s = live[g.index(live.len())];
                        if !leader[s as usize] {
                            alive[s as usize] = false;
                            live_timers.retain(|(t, _)| *t != s);
                        }
                        SchedulerTimeoutExtOp::Terminate(s)
                    }
                    5 if !live.is_empty() => SchedulerTimeoutExtOp::Flags(live[g.index(live.len())]),
                    6 => SchedulerTimeoutExtOp::TimerCount,
                    _ => SchedulerTimeoutExtOp::ReadyQueue,
                }
            };
            ops.push(op);
        }
        SchedulerTimeoutExtCase { ops }
    })
    .with_shrink(shrink_sched_to_ext_case)
}

// --- spawn4_oom_cases ---

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Spawn4OomCase {
    pub link: bool,
    pub monitor: bool,
    pub monitor_alias: bool,
    pub remote_monitor: bool,
    pub min_heap_size: u16,
    pub arg_has_refc: bool,
    pub fail_at: u16,
}

#[cfg(test)]
fn spawn4_oom_support(case: &Spawn4OomCase) -> bool {
    !(case.monitor_alias && !case.monitor)
        && case.min_heap_size <= 128
        && case.fail_at >= 1
        && case.fail_at <= 24
}

#[cfg(test)]
fn spawn4_oom_metrics(case: &Spawn4OomCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("fail_at", case.fail_at as f64),
        ("refc", usize::from(case.arg_has_refc) as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_spawn4_oom_case(case: &Spawn4OomCase) -> Vec<Spawn4OomCase> {
    let mut out = Vec::new();
    if case.fail_at > 1 {
        out.push(Spawn4OomCase {
            fail_at: case.fail_at - 1,
            ..*case
        });
    }
    if case.remote_monitor {
        out.push(Spawn4OomCase {
            remote_monitor: false,
            ..*case
        });
    }
    if case.arg_has_refc {
        out.push(Spawn4OomCase {
            arg_has_refc: false,
            ..*case
        });
    }
    out
}

#[ephyra::generator(spawn4_oom_support, metrics = spawn4_oom_metrics)]
pub fn spawn4_oom_cases() -> impl Gen<Value = Spawn4OomCase> {
    (|g: &mut Source| {
        let monitor = g.bool_with(0.5);
        Spawn4OomCase {
            link: g.bool_with(0.5),
            monitor,
            monitor_alias: monitor && g.bool_with(0.4),
            remote_monitor: g.bool_with(0.4),
            min_heap_size: match g.index(3) {
                0 => 0,
                1 => 32,
                _ => 64,
            },
            arg_has_refc: g.bool_with(0.5),
            fail_at: g.int(1u16..=20),
        }
    })
    .with_shrink(shrink_spawn4_oom_case)
}

// --- port_gen_message_cases ---

#[cfg(test)]
fn port_gen_msg_support(term: &CompareTerm) -> bool {
    let _ = encode_compare_desc(term);
    true
}

#[cfg(test)]
fn port_gen_msg_metrics(term: &CompareTerm, _size: usize) -> Vec<(&'static str, f64)> {
    let is_call = matches!(term, CompareTerm::Tuple(items) if items.len() == 3 && items[0] == CompareTerm::Atom(b"$call".to_vec()));
    vec![("is_call", usize::from(is_call) as f64)]
}

#[ephyra::shrinker]
fn shrink_port_gen_msg(term: &CompareTerm) -> Vec<CompareTerm> {
    match term {
        CompareTerm::Tuple(items) if !items.is_empty() => vec![items[0].clone()],
        _ => Vec::new(),
    }
}

#[ephyra::generator(port_gen_msg_support, metrics = port_gen_msg_metrics)]
pub fn port_gen_message_cases() -> impl Gen<Value = CompareTerm> {
    (|g: &mut Source| match g.index(4) {
        0 => {
            let pid = if g.bool_with(0.75) {
                CompareTerm::Pid(g.int(1u32..=10))
            } else {
                CompareTerm::ExternalPid
            };
            let rf = if g.bool_with(0.75) {
                CompareTerm::Ref(g.int(1u64..=50))
            } else {
                CompareTerm::ExternalRef
            };
            let tag = match g.index(4) {
                0 | 1 | 2 => CompareTerm::Atom(b"$call".to_vec()),
                _ => CompareTerm::Atom(b"$gen_call".to_vec()),
            };
            CompareTerm::Tuple(vec![tag, CompareTerm::Tuple(vec![pid, rf]), CompareTerm::Int(g.int(0i64..=9))])
        }
        1 => {
            let from = match g.index(4) {
                0 => CompareTerm::Tuple(vec![CompareTerm::Int(1), CompareTerm::Ref(1)]),
                1 => CompareTerm::Tuple(vec![CompareTerm::Pid(1), CompareTerm::Int(1)]),
                2 => CompareTerm::Tuple(vec![CompareTerm::Pid(1)]),
                _ => CompareTerm::Atom(b"bad".to_vec()),
            };
            CompareTerm::Tuple(vec![CompareTerm::Atom(b"$call".to_vec()), from, CompareTerm::Nil])
        }
        _ => gen_compare_leaf(g),
    })
    .with_shrink(shrink_port_gen_msg)
}

// --- generic_unix_file_cases ---

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct GenericUnixFileCase {
    pub is_avm: bool,
    pub bytes: Vec<u8>,
}

#[cfg(test)]
fn gu_file_support(case: &GenericUnixFileCase) -> bool {
    case.bytes.len() <= 2048
}

#[cfg(test)]
fn gu_file_metrics(case: &GenericUnixFileCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![
        ("is_avm", usize::from(case.is_avm) as f64),
        ("len", case.bytes.len() as f64),
    ]
}

#[ephyra::shrinker]
fn shrink_gu_file_case(case: &GenericUnixFileCase) -> Vec<GenericUnixFileCase> {
    let mut out = Vec::new();
    if case.bytes.len() > 1 {
        let mut c = case.clone();
        c.bytes.truncate(c.bytes.len() / 2);
        out.push(c);
    }
    out
}

fn code_chunk_payload_ranges(bytes: &[u8]) -> Vec<std::ops::Range<usize>> {
    let mut ranges = Vec::new();
    let mut i = 0;
    while i + 8 <= bytes.len() {
        if &bytes[i..i + 4] == b"Code" {
            let len = u32::from_be_bytes([
                bytes[i + 4],
                bytes[i + 5],
                bytes[i + 6],
                bytes[i + 7],
            ]) as usize;
            let start = i + 8;
            let end = start.saturating_add(len).min(bytes.len());
            if start < end {
                ranges.push(start..end);
            }
            i = end;
        } else {
            i += 1;
        }
    }
    ranges
}

#[ephyra::generator(gu_file_support, metrics = gu_file_metrics)]
pub fn generic_unix_file_cases() -> impl Gen<Value = GenericUnixFileCase> {
    (|g: &mut Source| {
        let is_avm = g.bool_with(0.5);
        let bytes = match g.index(3) {
            0 => {
                let len = g.int(0usize..=128);
                (0..len).map(|_| g.int(0u8..=255)).collect()
            }
            1 => {
                let mut base = if is_avm {
                    nif_probe_pack(false)
                } else {
                    let mut m = bytecode::Module::new("fuzz_mod");
                    m.function("other", 0);
                    m.op(64, &[bytecode::Arg::Atom("ok"), bytecode::Arg::X(0)]);
                    m.op(19, &[]);
                    m.encode()
                };
                if !base.is_empty() {
                    let new_len = g.int(0usize..=base.len());
                    base.truncate(new_len);
                }
                base
            }
            _ => {
                let mut base = if is_avm {
                    nif_probe_pack(false)
                } else {
                    let mut m = bytecode::Module::new("fuzz_mod");
                    m.function("other", 0);
                    m.op(64, &[bytecode::Arg::Atom("ok"), bytecode::Arg::X(0)]);
                    m.op(19, &[]);
                    m.encode()
                };
                let code_ranges = code_chunk_payload_ranges(&base);
                let mutable: Vec<usize> = (0..base.len())
                    .filter(|idx| !code_ranges.iter().any(|r| r.contains(idx)))
                    .collect();
                if !mutable.is_empty() {
                    let flips = g.int(1usize..=4);
                    for _ in 0..flips {
                        let idx = mutable[g.index(mutable.len())];
                        base[idx] ^= g.int(1u8..=255);
                    }
                }
                base
            }
        };
        GenericUnixFileCase { is_avm, bytes }
    })
    .with_shrink(shrink_gu_file_case)
}

// --- Phase 4C-1: hash_equals, strong_rand_bytes, ML-KEM-768 ---

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoHashEqualsCase {
    pub pairs: Vec<(CompareTerm, CompareTerm)>,
}

#[cfg(test)]
fn crypto_hash_equals_support(case: &CryptoHashEqualsCase) -> bool {
    case.pairs.len() <= 32
}

#[cfg(test)]
fn crypto_hash_equals_metrics(
    case: &CryptoHashEqualsCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("pairs", case.pairs.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_hash_equals(case: &CryptoHashEqualsCase) -> Vec<CryptoHashEqualsCase> {
    if case.pairs.is_empty() {
        Vec::new()
    } else {
        vec![CryptoHashEqualsCase {
            pairs: case.pairs[..case.pairs.len() - 1].to_vec(),
        }]
    }
}

#[ephyra::generator(crypto_hash_equals_support, metrics = crypto_hash_equals_metrics)]
pub fn crypto_hash_equals_cases() -> impl Gen<Value = CryptoHashEqualsCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=16);
        let mut pairs = Vec::with_capacity(n);
        for _ in 0..n {
            match g.index(5) {
                0 => {
                    let len = g.int(0usize..=96);
                    let b = draw_bytes(g, len);
                    pairs.push((CompareTerm::Binary(b.clone()), CompareTerm::Binary(b)));
                }
                1 => {
                    let len = g.int(1usize..=96);
                    let a = draw_bytes(g, len);
                    let mut b = a.clone();
                    let idx = g.index(len);
                    b[idx] ^= 1u8 << g.index(8);
                    pairs.push((CompareTerm::Binary(a), CompareTerm::Binary(b)));
                }
                2 => {
                    let l1 = g.int(0usize..=48);
                    let mut l2 = g.int(0usize..=48);
                    if l2 == l1 {
                        l2 = l1 + 1;
                    }
                    pairs.push((
                        CompareTerm::Binary(draw_bytes(g, l1)),
                        CompareTerm::Binary(draw_bytes(g, l2)),
                    ));
                }
                3 => {
                    pairs.push((gen_compare_leaf(g), CompareTerm::Binary(draw_bytes(g, 8))));
                }
                _ => {
                    pairs.push((CompareTerm::Binary(draw_bytes(g, 8)), gen_compare_leaf(g)));
                }
            }
        }
        CryptoHashEqualsCase { pairs }
    })
    .with_shrink(shrink_crypto_hash_equals)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CryptoStrongRandCase {
    pub counts: Vec<CompareTerm>,
}

#[cfg(test)]
fn crypto_strong_rand_support(case: &CryptoStrongRandCase) -> bool {
    case.counts.len() <= 24
        && case.counts.iter().all(|c| match c {
            CompareTerm::Int(n) => *n <= 256 && *n >= -256,
            _ => true,
        })
}

#[cfg(test)]
fn crypto_strong_rand_metrics(
    case: &CryptoStrongRandCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("counts", case.counts.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_crypto_strong_rand(case: &CryptoStrongRandCase) -> Vec<CryptoStrongRandCase> {
    if case.counts.is_empty() {
        Vec::new()
    } else {
        vec![CryptoStrongRandCase {
            counts: case.counts[..case.counts.len() - 1].to_vec(),
        }]
    }
}

#[ephyra::generator(crypto_strong_rand_support, metrics = crypto_strong_rand_metrics)]
pub fn crypto_strong_rand_bytes_cases() -> impl Gen<Value = CryptoStrongRandCase> {
    (|g: &mut Source| {
        let n = g.int(1usize..=12);
        let counts = (0..n)
            .map(|_| match g.index(6) {
                0 => CompareTerm::Int(0),
                1..=2 => CompareTerm::Int(g.int(1i64..=128)),
                3 => CompareTerm::Int(*g.pick(&[-1i64, -16, -100])),
                4 => CompareTerm::BigInt {
                    neg: g.bool(),
                    digits: vec![0, 0, 1],
                },
                _ => match g.index(3) {
                    0 => CompareTerm::Atom(b"bad".to_vec()),
                    1 => CompareTerm::Binary(vec![1, 2]),
                    _ => CompareTerm::Tuple(vec![CompareTerm::Int(4)]),
                },
            })
            .collect();
        CryptoStrongRandCase { counts }
    })
    .with_shrink(shrink_crypto_strong_rand)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Mlkem768Op {
    KeyGen {
        algo: Vec<u8>,
        params: CompareTerm,
    },
    Encapsulate {
        algo: Vec<u8>,
        key_slot: u8,
        bad_pk_mode: u8,
    },
    Decapsulate {
        algo: Vec<u8>,
        key_slot: u8,
        encap_slot: u8,
        tamper_mode: u8,
        other_key_slot: u8,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Mlkem768Case {
    pub ops: Vec<Mlkem768Op>,
}

#[cfg(test)]
fn mlkem768_support(case: &Mlkem768Case) -> bool {
    if case.ops.len() > 24 {
        return false;
    }
    let mut keys = 0usize;
    let mut encaps = 0usize;
    for op in &case.ops {
        match op {
            Mlkem768Op::KeyGen { algo, params } => {
                if algo.len() > 254 {
                    return false;
                }
                if algo == b"mlkem768" && *params == CompareTerm::Nil {
                    keys += 1;
                }
            }
            Mlkem768Op::Encapsulate {
                algo,
                key_slot,
                bad_pk_mode,
            } => {
                if algo.len() > 254 || (*key_slot as usize) >= keys || *bad_pk_mode > 2 {
                    return false;
                }
                if algo == b"mlkem768" && *bad_pk_mode == 0 {
                    encaps += 1;
                }
            }
            Mlkem768Op::Decapsulate {
                algo,
                key_slot,
                encap_slot,
                tamper_mode,
                other_key_slot,
            } => {
                if algo.len() > 254
                    || (*key_slot as usize) >= keys
                    || (*encap_slot as usize) >= encaps
                    || *tamper_mode > 4
                {
                    return false;
                }
                if *tamper_mode == 4 && (*other_key_slot as usize) >= keys {
                    return false;
                }
            }
        }
    }
    true
}

#[cfg(test)]
fn mlkem768_metrics(case: &Mlkem768Case, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("ops", case.ops.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_mlkem768(case: &Mlkem768Case) -> Vec<Mlkem768Case> {
    if case.ops.is_empty() {
        Vec::new()
    } else {
        vec![Mlkem768Case {
            ops: case.ops[..case.ops.len() - 1].to_vec(),
        }]
    }
}

#[ephyra::generator(mlkem768_support, metrics = mlkem768_metrics)]
pub fn crypto_mlkem768_cases() -> impl Gen<Value = Mlkem768Case> {
    (|g: &mut Source| {
        let n = g.int(1usize..=10);
        let mut keys = 0usize;
        let mut encaps: Vec<u8> = Vec::new(); // key_slot that created each encap
        let mut ops = Vec::with_capacity(n);
        for _ in 0..n {
            let roll = if keys == 0 { 0 } else { g.index(6) };
            match roll {
                0..=1 => {
                    let algo = if g.bool_with(0.8) {
                        b"mlkem768".to_vec()
                    } else {
                        b"bogus".to_vec()
                    };
                    let params = if g.bool_with(0.85) {
                        CompareTerm::Nil
                    } else {
                        CompareTerm::Atom(b"bad".to_vec())
                    };
                    if algo == b"mlkem768" && params == CompareTerm::Nil {
                        keys += 1;
                    }
                    ops.push(Mlkem768Op::KeyGen { algo, params });
                }
                2..=3 => {
                    let key_slot = g.int(0usize..keys) as u8;
                    let algo = if g.bool_with(0.85) {
                        b"mlkem768".to_vec()
                    } else {
                        b"bogus".to_vec()
                    };
                    let bad_pk_mode = match g.index(6) {
                        0 => 1,
                        1 => 2,
                        _ => 0,
                    };
                    if algo == b"mlkem768" && bad_pk_mode == 0 {
                        encaps.push(key_slot);
                    }
                    ops.push(Mlkem768Op::Encapsulate {
                        algo,
                        key_slot,
                        bad_pk_mode,
                    });
                }
                _ if !encaps.is_empty() => {
                    let eslot = g.int(0usize..encaps.len());
                    let kslot = encaps[eslot];
                    let algo = if g.bool_with(0.9) {
                        b"mlkem768".to_vec()
                    } else {
                        b"bogus".to_vec()
                    };
                    let (tamper_mode, other_key_slot) = match g.index(6) {
                        0..=1 => (0, kslot),
                        2 => (1, kslot), // flip ct
                        3 => (2, kslot), // flip H(ek) in sk
                        4 => (3, kslot), // short ct
                        _ if keys >= 2 => {
                            let other = ((kslot as usize + 1) % keys) as u8;
                            (4, other)
                        }
                        _ => (0, kslot),
                    };
                    ops.push(Mlkem768Op::Decapsulate {
                        algo,
                        key_slot: kslot,
                        encap_slot: eslot as u8,
                        tamper_mode,
                        other_key_slot,
                    });
                }
                _ => {
                    keys += 1;
                    ops.push(Mlkem768Op::KeyGen {
                        algo: b"mlkem768".to_vec(),
                        params: CompareTerm::Nil,
                    });
                }
            }
        }
        Mlkem768Case { ops }
    })
    .with_shrink(shrink_mlkem768)
}

// ---------------------------------------------------------------------------
// Phase 4C-2: iff_malformed, avmpack_corrupt, module_introspect
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IffRawCase {
    pub bytes: Vec<u8>,
}

#[ephyra::generator]
pub fn iff_malformed_case_support(case: &IffRawCase) -> bool {
    case.bytes.len() <= 8192
}

pub fn iff_malformed_case_metrics(case: &IffRawCase, _size: usize) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_iff_malformed(case: &IffRawCase) -> Vec<IffRawCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(IffRawCase { bytes: Vec::new() });
        let half = case.bytes.len() / 2;
        if half < case.bytes.len() {
            out.push(IffRawCase {
                bytes: case.bytes[..half].to_vec(),
            });
        }
    }
    out
}

#[ephyra::generator(iff_malformed_case_support, metrics = iff_malformed_case_metrics)]
pub fn iff_malformed_cases() -> impl Gen<Value = IffRawCase> {
    (|g: &mut Source| {
        let mut bytes = match g.index(8) {
            0 => {
                // Short buffers 0..=15
                let len = g.int(0usize..=15);
                let mut b = draw_bytes(g, len);
                if len >= 4 && g.bool_with(0.5) {
                    b[..4].copy_from_slice(b"FOR1");
                }
                b
            }
            1 => {
                // Valid BEAM with mutated iff_size (past EOF, legacy clamp, exact, small)
                let base = IffCase {
                    chunks: vec![
                        IffChunk {
                            name: *b"AtU8",
                            data: vec![0, 0, 0, 1, 1, b'm'],
                        },
                        IffChunk {
                            name: *b"Code",
                            data: vec![0u8; 20],
                        },
                    ],
                };
                let mut b = encode_beam(&base);
                let len = b.len() as u32;
                let new_size = match g.index(5) {
                    0 => len.saturating_add(g.int(1u32..=64)),
                    1 => len.saturating_sub(g.int(0u32..=7)), // legacy clamp
                    2 => len.saturating_sub(8),
                    3 => len.saturating_sub(g.int(9u32..=len)),
                    _ => g.int(0u32..=11),
                };
                b[4..8].copy_from_slice(&new_size.to_be_bytes());
                b
            }
            2 => {
                // Valid BEAM with mutated chunk size (past EOF, wrapping, 0)
                let base = IffCase {
                    chunks: vec![
                        IffChunk {
                            name: *b"AtU8",
                            data: vec![0, 0, 0, 1, 1, b'm'],
                        },
                        IffChunk {
                            name: *b"StrT",
                            data: vec![1, 2, 3, 4],
                        },
                    ],
                };
                let mut b = encode_beam(&base);
                let bogus = match g.index(4) {
                    0 => 0u32,
                    1 => g.int(1u32..=4096),
                    2 => g.int(0xFFFF_FFF8u32..=0xFFFF_FFFF),
                    _ => 0x8000_0000u32,
                };
                b[16..20].copy_from_slice(&bogus.to_be_bytes());
                b
            }
            3 => {
                // Valid BEAM with truncated trailing chunk header (1..=7 bytes)
                let base = IffCase {
                    chunks: vec![IffChunk {
                        name: *b"AtU8",
                        data: vec![0, 0, 0, 1, 1, b'm'],
                    }],
                };
                let mut b = encode_beam(&base);
                let extra = g.int(1usize..=7);
                let tail = draw_bytes(g, extra);
                b.extend_from_slice(&tail);
                b
            }
            4 => {
                // Duplicate & unknown chunks + optional avmN
                let names = [
                    b"AtU8", b"Code", b"ExpT", b"LocT", b"ImpT", b"LitT", b"LitU", b"FunT",
                    b"StrT", b"Line", b"avmN", b"Type", b"Recs", b"ZZZZ", b"Dbgi",
                ];
                let count = g.int(0usize..=6);
                let mut chunks = Vec::with_capacity(count);
                for _ in 0..count {
                    let name = **g.pick(&names);
                    let len = g.int(0usize..=24);
                    let data = draw_bytes(g, len);
                    chunks.push(IffChunk { name, data });
                }
                encode_beam(&IffCase { chunks })
            }
            5 => {
                // Valid-ish BEAM module for scan_beam_module edge cases
                let mut chunks = Vec::new();
                if g.bool_with(0.85) {
                    let mut atoms = Vec::new();
                    let long = g.bool_with(0.4);
                    let n = g.int(0u32..=3);
                    let count_word = if long { n.wrapping_neg() } else { n };
                    atoms.extend_from_slice(&count_word.to_be_bytes());
                    for i in 0..n {
                        let alen = if g.bool_with(0.8) { 1 } else { 20 };
                        if long {
                            if alen < 16 {
                                atoms.push((alen << 4) as u8);
                            } else {
                                atoms.push((((alen >> 8) << 5) | 0x08) as u8);
                                atoms.push((alen & 0xFF) as u8);
                            }
                        } else {
                            atoms.push(alen as u8);
                        }
                        for _ in 0..alen {
                            atoms.push(b'a' + (i as u8 % 26));
                        }
                    }
                    chunks.push(IffChunk {
                        name: *b"AtU8",
                        data: atoms,
                    });
                }
                if g.bool_with(0.85) {
                    let mut impt = 0u32.to_be_bytes().to_vec();
                    if g.bool_with(0.4) {
                        impt = 1u32.to_be_bytes().to_vec();
                        let m = g.int(0u32..=4);
                        let f = g.int(0u32..=4);
                        impt.extend_from_slice(&m.to_be_bytes());
                        impt.extend_from_slice(&f.to_be_bytes());
                        impt.extend_from_slice(&0u32.to_be_bytes());
                    }
                    chunks.push(IffChunk {
                        name: *b"ImpT",
                        data: impt,
                    });
                }
                if g.bool_with(0.85) {
                    let mut expt = 0u32.to_be_bytes().to_vec();
                    if g.bool_with(0.4) {
                        expt = 1u32.to_be_bytes().to_vec();
                        expt.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                        expt.extend_from_slice(&0u32.to_be_bytes());
                        expt.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                    }
                    chunks.push(IffChunk {
                        name: *b"ExpT",
                        data: expt,
                    });
                }
                if g.bool_with(0.4) {
                    let mut loct = Vec::new();
                    if g.bool_with(0.3) {
                        loct.extend_from_slice(&[0, 0]); // truncated
                    } else {
                        loct.extend_from_slice(&1u32.to_be_bytes());
                        loct.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                        loct.extend_from_slice(&0u32.to_be_bytes());
                        loct.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                    }
                    chunks.push(IffChunk {
                        name: *b"LocT",
                        data: loct,
                    });
                }
                if g.bool_with(0.4) {
                    let mut funt = Vec::new();
                    if g.bool_with(0.3) {
                        funt.extend_from_slice(&[0, 0]); // truncated
                    } else {
                        funt.extend_from_slice(&1u32.to_be_bytes());
                        funt.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                        funt.extend_from_slice(&0u32.to_be_bytes());
                        funt.extend_from_slice(&g.int(0u32..=4).to_be_bytes());
                        funt.extend_from_slice(&0u32.to_be_bytes());
                        funt.extend_from_slice(&0u32.to_be_bytes());
                        funt.extend_from_slice(&0u32.to_be_bytes());
                    }
                    chunks.push(IffChunk {
                        name: *b"FunT",
                        data: funt,
                    });
                }
                if g.bool_with(0.7) {
                    let mut code = vec![0u8; 20];
                    let labels = g.int(0u32..=4);
                    code[12..16].copy_from_slice(&labels.to_be_bytes());
                    if g.bool_with(0.25) {
                        code.truncate(g.int(0usize..=19));
                    }
                    chunks.push(IffChunk {
                        name: *b"Code",
                        data: code,
                    });
                } else if g.bool_with(0.6) {
                    chunks.push(IffChunk {
                        name: *b"avmN",
                        data: vec![1, 2, 3, 4],
                    });
                }
                encode_beam(&IffCase { chunks })
            }
            6 => {
                // Random byte flip on a valid minimal module
                let mut b = encode_beam(&IffCase {
                    chunks: vec![
                        IffChunk {
                            name: *b"AtU8",
                            data: vec![0, 0, 0, 1, 1, b'm'],
                        },
                        IffChunk {
                            name: *b"ImpT",
                            data: vec![0, 0, 0, 0],
                        },
                        IffChunk {
                            name: *b"ExpT",
                            data: vec![0, 0, 0, 0],
                        },
                        IffChunk {
                            name: *b"Code",
                            data: vec![0u8; 20],
                        },
                    ],
                });
                let flips = g.int(1usize..=4);
                for _ in 0..flips {
                    let idx = g.int(0usize..b.len());
                    b[idx] ^= g.int(1u8..=255);
                }
                b
            }
            _ => {
                // Pure arbitrary bytes
                let len = g.int(0usize..=96);
                draw_bytes(g, len)
            }
        };
        if bytes.len() > 8192 {
            bytes.truncate(8192);
        }
        IffRawCase { bytes }
    })
    .with_shrink(shrink_iff_malformed)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AvmPackCorruptCase {
    pub bytes: Vec<u8>,
    pub flag_mask: u32,
    pub flag_value: u32,
    pub name_query: Vec<u8>,
}

#[ephyra::generator]
pub fn avmpack_corrupt_case_support(case: &AvmPackCorruptCase) -> bool {
    case.bytes.len() <= 2048
        && case.name_query.len() <= 256
        && !case.name_query.contains(&0)
}

pub fn avmpack_corrupt_case_metrics(
    case: &AvmPackCorruptCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![("len", case.bytes.len() as f64)]
}

#[ephyra::shrinker]
fn shrink_avmpack_corrupt(case: &AvmPackCorruptCase) -> Vec<AvmPackCorruptCase> {
    let mut out = Vec::new();
    if !case.bytes.is_empty() {
        out.push(AvmPackCorruptCase {
            bytes: Vec::new(),
            flag_mask: case.flag_mask,
            flag_value: case.flag_value,
            name_query: case.name_query.clone(),
        });
    }
    out
}

const AVMPACK_MAGIC: [u8; 24] = [
    0x23, 0x21, 0x2f, 0x75, 0x73, 0x72, 0x2f, 0x62, 0x69, 0x6e, 0x2f, 0x65, 0x6e, 0x76, 0x20,
    0x41, 0x74, 0x6f, 0x6d, 0x56, 0x4d, 0x0a, 0x00, 0x00,
];

#[ephyra::generator(avmpack_corrupt_case_support, metrics = avmpack_corrupt_case_metrics)]
pub fn avmpack_corrupt_cases() -> impl Gen<Value = AvmPackCorruptCase> {
    (|g: &mut Source| {
        let make_base = |g: &mut Source| -> (Vec<u8>, Vec<u8>) {
            let dup = g.bool_with(0.4);
            let s1_name = b"a.beam".to_vec();
            let s2_name = if dup {
                b"a.beam".to_vec()
            } else {
                b"b.beam".to_vec()
            };
            let s1_data = if g.bool_with(0.4) {
                Vec::new()
            } else {
                vec![1, 2, 3, 4]
            };
            let s2_data = if g.bool_with(0.4) {
                Vec::new()
            } else {
                vec![5, 6, 7, 8]
            };
            let pack = encode_avmpack(&AvmPackCase {
                sections: vec![
                    AvmPackSection {
                        name: s1_name.clone(),
                        flags: g.int(0u32..=3),
                        data: s1_data,
                    },
                    AvmPackSection {
                        name: s2_name,
                        flags: g.int(0u32..=3),
                        data: s2_data,
                    },
                ],
                end_name: g.pick(&[&b"end"[..], &b"END"[..], &b"EnD"[..]]).to_vec(),
                include_end: g.bool_with(0.8),
                trailing_len: if g.bool_with(0.2) {
                    g.int(1usize..=8)
                } else {
                    0
                },
                flag_mask: 0,
                flag_value: 0,
                name_query: Vec::new(),
            });
            (pack, s1_name)
        };

        let mut query = b"a.beam".to_vec();
        let bytes = match g.index(8) {
            0 => {
                // Valid pack with 0-byte payloads / duplicate names
                let (p, n) = make_base(g);
                query = n;
                p
            }
            1 => {
                // Misaligned section_size
                let (mut p, _) = make_base(g);
                let orig = u32::from_be_bytes(p[24..28].try_into().unwrap());
                let mis = orig | g.int(1u32..=3);
                p[24..28].copy_from_slice(&mis.to_be_bytes());
                p
            }
            2 => {
                // section_size < 16 or 0 with nonzero flags / bad name
                let (mut p, _) = make_base(g);
                let bad = match g.index(3) {
                    0 => g.int(1u32..=15),
                    1 => {
                        p[28..32].copy_from_slice(&1u32.to_be_bytes());
                        0
                    }
                    _ => {
                        p[36..40].copy_from_slice(b"nope");
                        0
                    }
                };
                p[24..28].copy_from_slice(&bad.to_be_bytes());
                p
            }
            3 => {
                // Overflowing section_size
                let (mut p, _) = make_base(g);
                let bad = *g.pick(&[
                    (p.len() as u32).saturating_add(4),
                    0xFFFF_FFFC,
                    0xFFFF_FFFF,
                    0x8000_0000,
                ]);
                p[24..28].copy_from_slice(&bad.to_be_bytes());
                p
            }
            4 => {
                // Missing NUL terminator in section name region
                let (mut p, _) = make_base(g);
                let sec_size = u32::from_be_bytes(p[24..28].try_into().unwrap()) as usize;
                for byte in &mut p[36..24 + sec_size] {
                    if *byte == 0 {
                        *byte = b'x';
                    }
                }
                p
            }
            5 => {
                // Truncated pack
                let (mut p, _) = make_base(g);
                let cut = g.int(0usize..p.len());
                p.truncate(cut);
                p
            }
            6 => {
                // Valid magic + arbitrary bytes
                let len = g.int(0usize..=96);
                let mut b = AVMPACK_MAGIC.to_vec();
                b.extend_from_slice(&draw_bytes(g, len));
                b
            }
            _ => {
                // Pure arbitrary bytes
                let len = g.int(0usize..=96);
                draw_bytes(g, len)
            }
        };
        let flag_mask = *g.pick(&[0u32, 1, 2, 3, 0xFF]);
        let flag_value = g.int(0u32..=3);
        AvmPackCorruptCase {
            bytes,
            flag_mask,
            flag_value,
            name_query: query,
        }
    })
    .with_shrink(shrink_avmpack_corrupt)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleIntrospectCase {
    pub atoms: Vec<Vec<u8>>,
    pub long_format: bool,
    /// (local_atom_id, arity, label)
    pub exports: Vec<[u32; 3]>,
    /// (mod_atom_id, fun_atom_id, arity)
    pub imports: Vec<[u32; 3]>,
    /// (fun_atom_id, arity, label, old_index, n_freeze, old_uniq)
    pub funs: Option<Vec<[u32; 6]>>,
    pub str_table: Option<Vec<u8>>,
    pub str_offsets: Vec<u32>,
    pub target_name: Option<Vec<u8>>,
    /// (fun_name, arity, label)
    pub target_exports: Vec<(Vec<u8>, u32, u32)>,
}

pub fn encode_module_introspect_beam(case: &ModuleIntrospectCase) -> Vec<u8> {
    let mut chunks = Vec::new();
    // AtU8
    let mut atoms = Vec::new();
    let count = case.atoms.len() as u32;
    let count_word = if case.long_format {
        count.wrapping_neg()
    } else {
        count
    };
    atoms.extend_from_slice(&count_word.to_be_bytes());
    for atom in &case.atoms {
        let len = atom.len();
        if case.long_format {
            if len < 16 {
                atoms.push((len << 4) as u8);
            } else {
                atoms.push((((len >> 8) << 5) | 0x08) as u8);
                atoms.push((len & 0xFF) as u8);
            }
        } else {
            atoms.push(len as u8);
        }
        atoms.extend_from_slice(atom);
    }
    chunks.push(IffChunk {
        name: *b"AtU8",
        data: atoms,
    });

    // ImpT
    let mut impt = (case.imports.len() as u32).to_be_bytes().to_vec();
    for &[m, f, a] in &case.imports {
        impt.extend_from_slice(&m.to_be_bytes());
        impt.extend_from_slice(&f.to_be_bytes());
        impt.extend_from_slice(&a.to_be_bytes());
    }
    chunks.push(IffChunk {
        name: *b"ImpT",
        data: impt,
    });

    // ExpT
    let mut expt = (case.exports.len() as u32).to_be_bytes().to_vec();
    for &[f, a, l] in &case.exports {
        expt.extend_from_slice(&f.to_be_bytes());
        expt.extend_from_slice(&a.to_be_bytes());
        expt.extend_from_slice(&l.to_be_bytes());
    }
    chunks.push(IffChunk {
        name: *b"ExpT",
        data: expt,
    });

    // FunT
    if let Some(funs) = &case.funs {
        let mut funt = (funs.len() as u32).to_be_bytes().to_vec();
        for &[f, a, l, idx, n_freeze, uniq] in funs {
            for w in [f, a, l, idx, n_freeze, uniq] {
                funt.extend_from_slice(&w.to_be_bytes());
            }
        }
        chunks.push(IffChunk {
            name: *b"FunT",
            data: funt,
        });
    }

    // StrT
    if let Some(str_data) = &case.str_table {
        chunks.push(IffChunk {
            name: *b"StrT",
            data: str_data.clone(),
        });
    }

    // Code (labels 1..=max_label, each label followed by int_call_end (3))
    let mut max_label = 1u32;
    for &e in &case.exports {
        max_label = max_label.max(e[2]);
    }
    if let Some(funs) = &case.funs {
        for &f in funs {
            max_label = max_label.max(f[2]);
        }
    }
    let labels_count = max_label + 1;
    let mut code = Vec::new();
    code.extend_from_slice(&16u32.to_be_bytes()); // info_size
    code.extend_from_slice(&0u32.to_be_bytes()); // instruction_set
    code.extend_from_slice(&169u32.to_be_bytes()); // opcode_max
    code.extend_from_slice(&labels_count.to_be_bytes());
    code.extend_from_slice(&1u32.to_be_bytes()); // fun_count
    for lbl in 1..=max_label {
        code.push(1); // label
        code.push(((lbl as u8) << 4) & 0xF0);
    }
    code.push(3); // int_code_end
    chunks.push(IffChunk {
        name: *b"Code",
        data: code,
    });

    encode_beam(&IffCase { chunks })
}

pub fn encode_module_introspect_target(case: &ModuleIntrospectCase) -> Vec<u8> {
    let Some(target_name) = &case.target_name else {
        return Vec::new();
    };
    let mut atoms = vec![target_name.clone()];
    let mut exports = Vec::new();
    for (fname, arity, label) in &case.target_exports {
        let pos = atoms
            .iter()
            .position(|a| a == fname)
            .unwrap_or_else(|| {
                atoms.push(fname.clone());
                atoms.len() - 1
            });
        exports.push([(pos + 1) as u32, *arity, *label]);
    }
    encode_module_introspect_beam(&ModuleIntrospectCase {
        atoms,
        long_format: true,
        exports,
        imports: Vec::new(),
        funs: None,
        str_table: None,
        str_offsets: Vec::new(),
        target_name: None,
        target_exports: Vec::new(),
    })
}

#[ephyra::generator]
pub fn module_introspect_case_support(case: &ModuleIntrospectCase) -> bool {
    !case.atoms.is_empty()
        && case.atoms.len() <= 16
        && case.exports.len() <= 8
        && case.imports.len() <= 8
        && case.str_offsets.len() <= 8
        && case.exports.iter().all(|e| e[2] >= 1 && e[2] <= 12)
        && case
            .funs
            .as_ref()
            .map_or(true, |fs| fs.len() <= 8 && fs.iter().all(|f| f[2] >= 1 && f[2] <= 12))
}

pub fn module_introspect_case_metrics(
    case: &ModuleIntrospectCase,
    _size: usize,
) -> Vec<(&'static str, f64)> {
    vec![
        ("exports", case.exports.len() as f64),
        ("imports", case.imports.len() as f64),
        (
            "funs",
            case.funs.as_ref().map_or(0, Vec::len) as f64,
        ),
    ]
}

#[ephyra::shrinker]
fn shrink_module_introspect(case: &ModuleIntrospectCase) -> Vec<ModuleIntrospectCase> {
    let mut out = Vec::new();
    let minimal = ModuleIntrospectCase {
        atoms: vec![b"m".to_vec()],
        long_format: true,
        exports: Vec::new(),
        imports: Vec::new(),
        funs: None,
        str_table: None,
        str_offsets: Vec::new(),
        target_name: None,
        target_exports: Vec::new(),
    };
    if case != &minimal {
        out.push(minimal);
    }
    out
}

#[ephyra::generator(module_introspect_case_support, metrics = module_introspect_case_metrics)]
pub fn module_introspect_cases() -> impl Gen<Value = ModuleIntrospectCase> {
    (|g: &mut Source| {
        // atoms: [self_mod, target_mod, missing_mod, f0, f1, f2]
        let atoms = vec![
            b"ephyra_introspect".to_vec(),
            b"ephyra_target".to_vec(),
            b"ephyra_missing".to_vec(),
            b"f0".to_vec(),
            b"f1".to_vec(),
            b"f2".to_vec(),
        ];
        let long_format = g.bool_with(0.5);
        let exp_count = g.int(0usize..=4);
        let mut exports = Vec::with_capacity(exp_count);
        for i in 0..exp_count {
            let f_atom = g.int(4u32..=6);
            let arity = g.int(0u32..=3);
            let label = (i + 1) as u32;
            exports.push([f_atom, arity, label]);
        }

        let has_target = g.bool_with(0.75);
        let target_exports = if has_target {
            vec![(b"f0".to_vec(), 0, 1), (b"f1".to_vec(), 1, 2)]
        } else {
            Vec::new()
        };
        let target_name = has_target.then(|| b"ephyra_target".to_vec());

        let imp_count = g.int(0usize..=5);
        let mut imports = Vec::with_capacity(imp_count);
        for _ in 0..imp_count {
            let (m, f, a) = match g.index(4) {
                0 => (2, 4, 0), // target:f0/0 -> resolves if has_target
                1 => (2, 5, 1), // target:f1/1 -> resolves if has_target
                2 => (2, 6, g.int(0u32..=2)), // target:f2/a -> missing export
                _ => (3, g.int(4u32..=6), g.int(0u32..=2)), // missing module
            };
            imports.push([m, f, a]);
        }

        let funs = if g.bool_with(0.7) {
            let fcount = g.int(0usize..=4);
            let mut list = Vec::with_capacity(fcount);
            for i in 0..fcount {
                list.push([
                    g.int(4u32..=6),
                    g.int(0u32..=4),
                    (i + 1) as u32,
                    g.int(0u32..=100),
                    g.int(0u32..=8),
                    g.int(0u32..=0xFFFF_FFFF),
                ]);
            }
            Some(list)
        } else {
            None
        };

        let str_table = if g.bool_with(0.7) {
            let len = g.int(0usize..=24);
            Some(draw_bytes(g, len))
        } else {
            None
        };
        let str_offsets_count = g.int(0usize..=5);
        let str_offsets = (0..str_offsets_count)
            .map(|_| match g.index(4) {
                0 => 0,
                1 => g.int(0u32..=24),
                2 => str_table.as_ref().map_or(0, |s| s.len() as u32),
                _ => 100,
            })
            .collect();

        ModuleIntrospectCase {
            atoms,
            long_format,
            exports,
            imports,
            funs,
            str_table,
            str_offsets,
            target_name,
            target_exports,
        }
    })
    .with_shrink(shrink_module_introspect)
}
