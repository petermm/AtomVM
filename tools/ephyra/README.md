# AtomVM Ephyra tests

Property tests for AtomVM's C implementation using
[Ephyra](https://github.com/datadog-labs/ephyra). This is a separate Cargo
workspace under `tools/ephyra`, isolated from AtomVM's CMake build and
existing C test suite.

## What is here

- `build.rs` configures and builds AtomVM's host libraries (`libAtomVM` and
  the `generic_unix` platform library) into `target/atomvm-build` with
  AddressSanitizer and UBSan by default, then compiles `csrc/avm_shim.c`,
  `csrc/generic_unix_shim.c` and, when MbedTLS is found,
  `csrc/emscripten_shim.c`.
- `csrc/avm_shim.c` is the plain-data FFI layer. AtomVM headers expose many
  `static inline` functions, macros and internal structs; Rust calls these
  wrappers instead of binding them directly.
- `src/lib.rs` holds Ephyra generators/shrinkers and safe types shared by the
  tests. Generators are marked with `#[ephyra::generator]` so `ephyra check`
  verifies their support predicates, shrinkers and mutators.
- `tests/bitstring.rs` checks `bitstring_copy_bits`,
  `bitstring_copy_bits_from` and `bitstring_copy_bits_incomplete_bytes`
  against a bit-at-a-time reference with guard bytes; it also checks
  `bitstring_insert_any_integer`/`bitstring_extract_any_integer` and the
  UTF-8/16/32 encode/decode helpers across endianness, signedness and bit
  offset boundaries. It also checks the UTF-8/UTF-16 size wrappers, the
  static-inline integer fast paths and term-backed UTF insert/match helpers,
  bigint field insertion/extraction, float extraction/insertion and
  `bitstring_slice` (including heap-size reservation checks and refc-backed
  results) using temporary heap binaries in the shim (with a temporary global
  context when the binary is refc-backed on 32-bit term targets), plus the
  flags-to-intn options mapping.
- `tests/external_term.rs` checks external-term serialization,
  validation and deserialization round trips for integers, bigints, floats,
  binaries, bitstrings, atoms, references, pids, ports, tuples, lists, maps
  and strings, including deep nesting, larger refc-backed binaries and
  bitstrings around both 32-bit and 64-bit `REFC_BINARY_MIN` thresholds, and
  malformed or truncated buffer rejection. It also covers
  `ExternalTermReadSafe` against a known atom pool (fresh atoms, latin1 atom
  re-encoding, embedded atoms in pids/ports/refs/exported and local funs,
  resolvable BIF/NIF exports and unresolved exports),
  `external_term_from_binary_with_roots` with prefixes, suffixes, offsets,
  truncated terms and forced GC/root relocation, `external_term_to_binary`
  against the raw serializer, and `external_term_from_const_literal`
  copy-free binary/bitstring lifetimes and malformed literals.
- `tests/unicode.rs` checks `unicode_utf8_decode`,
  `unicode_is_valid_utf8_buf`, `unicode_is_valid_codepoint` and the UTF-8
  buffer helpers against Rust's `std::str::from_utf8` and simple reference
  implementations.
- `tests/atom.rs` checks `atom_string_to_c`, `atom_are_equals` and
  `atom_write_mfa` formatting against raw-byte reference behavior.
- `tests/atom_table.rs` checks the global atom table insertion, deduplication,
  stable indices, lexicographic comparison, copied versus borrowed atom bytes
  and both module atom-table encodings (one-byte lengths and the long
  two-byte length format), including bulk rehashing.
- `tests/term_compare.rs` checks `term_compare` against an independent
  ordering model for numbers (including int/float exact and inexact
  comparisons), atoms, local references, pids, ports, tuples, maps (whose
  keys are always compared exactly), proper and improper lists, binaries and
  bitstrings. Terms are built from a descriptor format with a real
  `GlobalContext`, so atom ordering goes through the atom table.
- `tests/avmpack.rs` checks the AVM pack parser (`avmpack_is_valid`,
  `avmpack_is_complete`, `avmpack_compute_size`, section lookup by name and
  by flags, and folding) against a section-list model. Generated packs are
  also truncated at every byte offset and must behave like the shortened
  model, and corrupt section sizes, missing name terminators and bad end
  markers are rejected.
- `tests/valueshashtable.rs` replays generated insert/get/has-key operation
  sequences against `valueshashtable` and a hash-map model, with keys drawn
  from small pools so same-bucket chains and in-place updates dominate.
- `tests/iff.rs` checks the BEAM IFF scanner (`iff_is_valid_beam` and
  `scan_iff`) against a chunk-list model for generated well-formed files, and
  pins truncated trailing headers, header-only files, misaligned buffers and
  chunk sizes that run past the end of the file or wrap the advance arithmetic.
- `tests/dictionary.rs` replays generated put/get/erase sequences against
  the process dictionary under exact term-comparison key semantics (`1` and
  `1.0` are different keys; `-0.0`/`0.0` collide), returning old values
  through a term serializer in the shim.
- `tests/interop.rs` checks `interop.c` proplist/map/kv lookups (immediate
  keys for proplists, sorted exact keys for maps), the iolist/list string
  conversions against flattening and byte-list models (including invalid
  elements, improper tails and embedded-NUL truncation of C strings), and
  chardata size/bytes conversion between Latin1, UTF-8 and UCS4 encodings
  for generated valid inputs plus pinned error codes.
- `tests/tempstack.rs` replays generated push/pop sequences against
  `TempStack` and a vector model, checking LIFO order and emptiness after
  every operation, with capacities clustered around the inline-buffer
  boundary where the stack splices between its inline and heap buffers.
- `tests/list.rs` replays generated prepend/append/remove/insert-after/
  insert-before sequences over a fixed node pool against the intrusive
  list helpers and a vector model, walking the list in both directions
  (next and prev links) after every operation.
- `tests/globalcontext_atoms.rs` checks globalcontext atom insertion
  (copied and borrowed), by-bytes lookup of existing atoms (seeded with the
  pre-registered default atoms), stable/distinct indices, and atom-string
  equality by index.
- `tests/refc_binary.rs` replays generated add/sub/or/CAS/increment/
  decrement operations against a plain refc binary's count word and a
  wrapping model, stopping at the decrement that frees it, plus the packed
  resource layout where the getter masks out monitor/dying bits.
- `tests/memory.rs` checks `memory_copy_term_tree` (the copy must serialize
  identically after the source heap is freed, proving a deep copy, including
  refc-backed binaries) and `memory_estimate_usage` against a word-accounting
  model of AtomVM's term layout.
- `tests/map.rs` drives map allocation, `term_set_map_assoc`,
  `term_set_map_value`, exact-key `term_get_map_assoc`/default lookup and the
  `is_map_key`/`map_get`/`map_size` BIFs over complex keys (including
  numeric int/float exactness boundaries, tuples, lists, maps, binaries and
  bitstrings). It checks shared versus independent keys tuples, map updates
  and ordering through `term_compare`, and exact GC heap-word accounting
  after map updates and shared-key clones.
- `tests/gc.rs` drives `memory_ensure_free_with_roots` over generated heap
  root sets and unrooted garbage terms, checking root survival and
  compaction, unrooted refc binary sweeping, heap fragment consolidation,
  `MEMORY_NO_GC` fragments, all three heap growth strategies, minimum and
  maximum heap sizes, shrink passes and denied allocations against a state
  machine model.
- `tests/term_reuse.rs` checks `term_reuse_binary` on automatic, explicit
  refc, const and sub-binary sources with refcount 1 or shared, shrinking and
  growing the result, verifying in-place reuse, zero padding, truncation,
  fallback copies for const/shared/subbinary sources and alias survival,
  plus oversized result rejection.
- `tests/term_query.rs` checks the `term.h` inline predicates
  (`term_is_*`, including the immediate/boxed integer boundary at 2^59 and
  the sign/uint8/int32 predicates) plus `term_list_length`,
  `term_conv_to_float`, `term_to_int64` and `term_get_tuple_arity` against
  a model over descriptor terms.
- `tests/ets.rs` replays generated create/insert/insert_new/lookup/
  lookup_element/member/take/delete/delete_object/delete_table/
  update_element/update_counter
  sequences against ETS tables of
  all four types under a real `GlobalContext`/`Context`, with a model for
  set replacement, bag duplicate suppression, duplicate bags, exact-key
  matching, lookup ordering, BadAccess on deleted tables, set-only
  update defaults, default-tuple arity, and immediate-integer spec/counter
  validation. Named slots resolve by name, so the generator never reuses
  a named table's name.
- `tests/mailbox.rs` replays generated send/process/peek/next/remove/reset/
  first/length sequences against a process mailbox under a real
  `Context`, modelling the LIFO outer list, FIFO inner list, receive cursor
  and signal separation. It sends term, immediate, ref, immediate-ref,
  monitor and process-info signals, checks exact pending-signal order,
  `mailbox_normal_message_len` alias accounting, requeue-after-newer-send
  ordering, unsent signal disposal, mailbox destruction and GC collection,
  and validates refc binary counts/refcounts/payload bytes around disposal
  and collection.
- `tests/port.rs` opens echo and console ports through `erlang:open_port/2`,
  sends messages to them and runs their native handlers, comparing the
  replies in the caller's mailbox with a model of both drivers. It covers
  echo and close, console writes, replies, malformed and invalid messages,
  queued messages and reopening a port slot. The allocation failure branches
  of the handlers are not covered.
- `tests/links.rs` drives four processes through the link, unlink, monitor,
  demonitor, alias, unalias, send, `exit/2`, `process_flag` and
  `process_info/2` NIFs, and compares results, messages, links, monitors and
  alias counts with a model of OTP's link protocol. Processes only handle
  signals when a case says so, so that unlink acknowledgements, exits,
  `'DOWN'` signals and process-info requests and answers arrive in every
  order. The test also plays another node, whose processes link, unlink and
  exit through the packets of the distribution protocol. The connection with
  that node can be lost, whether or not something still has its handle, and
  set up again, with packets and signals still pending. The test plays
  `net_kernel` too: a link, a message or `exit/2` to the node when it is not
  connected starts an attempt, that can succeed, fail, or end with
  `net_kernel`. The other node can also send packets for a process from
  before this node was restarted, monitor processes by pid or by name,
  registered or not, and call `exit/2`. `exit/2` between processes of this
  node is covered, including traps, self-signals and invalid targets. A
  process can lose its registered name, after which `process_info/2` reports
  `[]` for it. The code of `net_kernel.erl` is not covered.
- `tests/spawn.rs` calls `erlang:spawn_opt/2` and `erlang:spawn_opt/4`
  through the BIF shim with generated module packs, funs, argument lists and
  options, including spawn request tuples with a generated dist connection
  handle, and compares the returned pids, monitor references and errors with
  a model of OTP option validation and process allocation.
- `tests/timer_list.rs` replays generated insert/remove/next sequences
  against `TimerList` and an insertion-ordered model, checking fired sets
  in list order, counts and emptiness, plus reentrant insertion from the
  firing callback.
- `tests/posix.rs` calls the NIFs of `posix_nifs.c` that work on files and
  directories, in generated sequences and in a directory of their own, and
  compares each result with the one of the system call, made in another
  directory. Files can be used after they are closed, `/dev/null` and
  directories can be selected, and calls can run out of memory. No file may be
  left open. Subprocesses, signals, terminals, `atomvm:posix_clock_settime/2`,
  reads too large to allocate and the messages of select events are not covered.
- `tests/socket.rs` calls the NIFs of `otp_socket.c` with BSD sockets, in
  generated sequences that exchange TCP and UDP data on the loopback interface
  between up to four sockets, and compares each result with a model that has the
  errors of OTP. Arguments can be wrong, sockets can be used after they are
  closed, and calls can run out of memory. No socket may be left open. Steps
  whose result depends on the operating system are left out. lwIP, multicast,
  broadcast, the messages of select events and `socket.erl` are not covered.
- `tests/socket/net.rs` checks the IPv4 address, port and protocol in each
  resolver result against numeric inputs, without relying on DNS. It also
  checks invalid arguments, an IPv6 literal and the host name.
- `tests/socket/ssl.rs` connects an AtomVM TLS client to a loopback echo peer
  with a temporary self-signed certificate. It checks configuration errors,
  the handshake, writes, reads with varying buffer sizes, close notification
  and resource cleanup. The client disables certificate verification.
- `tests/scheduler_timeout.rs` drives `scheduler_set_timeout`,
  `scheduler_cancel_timeout`, and the real timeout callback through
  `TimerList` over fresh contexts. Widely separated timeout values make
  expiry order deterministic; it checks insertion-order firing, flag
  transitions (`WaitingTimeout`, `WaitingTimeoutExpired`, `Ready`),
  cancellation and expired-flag clearing, timer counts and emptiness.
- `tests/resource.rs` replays generated alloc/keep/release/serialize/
  unserialize/unmark sequences against the NIF resource lifecycle
  (`enif_alloc_resource` and friends) with a counting destructor, checking
  refcounts, idempotent serialize refs while marked, round-trip lookup,
  and exactly-once destruction.
- `tests/crypto_hash.rs` drives `crypto:hash/2` through its registered
  NIF over generated iolist data and algorithm atoms, checking digests
  against a pure-Rust MD5/SHA-1/SHA-2 oracle (constants derived exactly
  from the prime fractional parts and pinned to FIPS vectors) and `badarg`
  exceptions for invalid iolists and unknown algorithms. The oracle lives
  in `src/lib.rs` and is shared with `tests/crypto_stream.rs`, which
  drives the streaming `hash_init`/`hash_update`/`hash_final` API and
  checks clone semantics (updates and finals do not mutate the source
  context) with slot terms rooted in the process dictionary, and with
  `tests/crypto_mac.rs`, which checks HMAC construction (including empty
  keys) over the same oracle, `tests/crypto_pbkdf2.rs`, which checks
  PBKDF2-HMAC derivation (including mbedTLS treating 0 iterations as 1),
  and `tests/crypto_mac_stream.rs`, which drives the streaming
  `mac_init`/`mac_update`/`mac_final`/`mac_finalN` API over HMAC and CMAC
  (RFC 4493 oracle) with slot terms rooted in the process dictionary.
- `tests/crypto_sign.rs` drives ECDSA `generate_key`/`sign`/`verify`
  through their registered NIFs over generated keys and iodata, checking
  generation success per curve family, DER signature structure, and
  `false` for signatures not produced in-run, plus a full
  generate/sign/verify round trip across shim runs. The descriptor
  builder now accepts binaries of 64+ bytes (refc-backed) so public keys
  can travel as descriptor terms.
- `tests/zlib_compress.rs` drives `zlib:compress/1` through its
  registered NIF over generated iodata, verifying the inflate round trip
  (via libz in the shim), the zlib header check bits and Adler-32
  trailer, and exact compressed bytes for fixed inputs (matching
  Python's `zlib.compress` at the default level).
- `tests/bif_registry.rs` checks `bif_registry_get_handler` lookups
  against the name list parsed at compile time from the same
  `bifs.gperf` source the word set is generated from (registered names,
  arity/case mutations, truncations, and random names).
- `tests/bif.rs` calls every BIF of `bifs.gperf` as bytecode does, with and
  without a fail label, and compares results and errors with a model of the
  Erlang functions. The heap has no free term when a BIF is called, so one
  that asks for less memory than it needs writes past its end. It also checks
  that arguments do not change and that looking up an existing atom frees its
  memory. Pinned cases cover shifts by the smallest integer without a box,
  `binary_part/3` with a negative length and `element/2` indexes above 32 bits.
  The NIFs of `NIF_NAMES` are called in the same way: functions on tuples,
  lists, binaries and iolists of the `erlang`, `lists` and `binary` modules,
  CRC, `base64`, `maps`, `math` and `calendar:system_time_to_universal_time/2`.
  Module queries run alongside calls that open AVM packs from binaries and
  temporary files, look up the start module, read private data and close
  packs. The model tracks which packs supply loaded code or private data
  and must stay open.
  Process calls check reference allocation, monitor target types, alias
  options and inactive references. A link to self is a no-op, and a link
  to a dead process or port raises `noproc` unless `trap_exit` is set, when
  it delivers an exit signal. Sends target processes, ports, references,
  registered names and `{Name, node()}`. The links suite checks active
  monitors, link exits with `noproc`, and the messages left after
  `demonitor/2` with `flush`.
  ETS calls create named tables and exercise table options, option
  precedence, key positions, inserts, lookups, takes, updates, deletes
  and default tuples.
  Dictionary calls check stored pairs and creation, ignoring the order of
  `get/0` and `erase/0`. Time calls check units, date and time shapes, and
  values against the wall clock. System info calls cover every key AtomVM
  answers, including build and host values and `undefined` for unknown keys.
  Scheduler flag calls update the online scheduler count used by later calls.
  Display strings check devices and
  character data. Console print calls check binaries, iodata, nested lists,
  improper tails and invalid terms. Open port calls check the port name
  tuple, binary and iolist driver names including embedded NULs, list and
  map options, the echo, console and socket drivers, unknown drivers and
  the port ids they allocate. Process info calls cover every key,
  including the heap, stack and memory sizes and an empty stacktrace, return
  `[]` for an empty request and `undefined` for dead processes, and return
  `out_of_memory` when the heap cannot grow.
  Math calls check float results and distinguish overflow and domain errors
  (`badarith`) from non-numeric arguments (`badarg`). Functions of
  `lists`, and any call that raises, must free the memory they allocate. The
  differences with OTP that the model accepts are listed in the test.
- `tests/bytecode.rs` runs generated modules in the interpreter, and then as
  native code on aarch64 and x86_64, with the same result. The JIT must
  compile them for each of its targets, and free all the native registers
  after each instruction. Processes receive messages with valid and invalid
  timeouts, and the results and the order of the messages left are compared
  with a model. Another model covers calls to local and external funs with a
  right or wrong number of arguments, also when there are more than registers.
  Other tests spawn external and local funs, with and without arguments. Three
  more models cover sequences of instructions: `src/bytecode/data.rs` moves,
  tests, compares and selects terms, and works with maps, records, floats and
  exceptions in more registers than a process has; `src/bytecode/binary.rs`
  constructs, appends to and matches binaries and bitstrings; and
  `src/bytecode/calls.rs` makes local, external, tail and `apply` calls, with
  frames that are trimmed and processes that are scheduled out. The model of
  segments was compared with OTP 26 to 29; unlike OTP, a size in a register
  can be `all`. The instructions of modules compiled with `no_bs_create_bin`
  are not covered. `src/bytecode/records.rs` creates, updates, reads, matches
  and compares native records of two modules, with the instructions of OTP 29
  and 30, calls `is_record` and the `records` module, and copies records
  through external terms, messages, garbage collection and ETS. Its model
  follows OTP 29. Another property corrupts the table of records (`Recs`): the
  loader must reject the module, or its records must be safe to read.
  `tests/bif.rs` checks the definitions that `code_server:record_resolver/2`
  gives to the JIT compiler.
- `tests/scheduler.rs` drives fresh process contexts through
  make-ready/terminate flag transitions (`Ready` set unless Killed,
  terminate sets `Killed` and frees the context) against a flag model.
- `tests/crypto_compute_key.rs` drives ECDH `compute_key/4` over keys
  generated in-run, checking shared-secret symmetry
  ((A priv, B pub) == (B priv, A pub)), field-size lengths, and failures
  for type/curve mismatches, with slot terms rooted in the process
  dictionary.
- `tests/crypto_one_time.rs` drives `crypto:crypto_one_time/4,5` (AES
  ECB/CBC/CFB128/CTR) through its registered NIF against a pure-Rust AES
  oracle (S-box derived by GF(2^8) inversion, pinned to FIPS-197 vectors),
  modelling mbedTLS quirks: ECB only processes exactly one block, PKCS7
  is rejected for ECB, and unaligned CBC input returns only complete
  blocks (with padding validated only when block-aligned).
- `tests/crypto_aead.rs` drives `crypto:crypto_one_time_aead/6,7`
  (AES-GCM, AES-CCM and ChaCha20-Poly1305) through its registered NIF
  against pure-Rust AEAD oracles (GHASH + AES-CTR, CCM formatting with
  padded AAD sections, and ChaCha20 with a limb-based Poly1305), pinned
  to Python `cryptography` vectors. It covers default and shortened
  tags (CCM tags must be even, ChaCha tags must be full-length),
  nonce length rules per family, binary-only keys/IVs, and the `error`
  atom returned on authentication failure.
- `tests/module_load.rs` generates minimal loadable BEAM modules (atoms
  table in short or long encoding, import/export tables, and a code chunk
  ending in int_call_end) and checks `module_new_from_iff_binary` reports
  the module name, local atoms, imports, and export label searches, including
  modules with empty import, export and label tables and valid, truncated or
  corrupted `Line` chunks. It also checks `module_get_type_by_index` against
  a model for generated V3/V4 and malformed `Type` chunks (all type patterns,
  bounds, units, truncation and negative/out-of-range indices),
  `module_load_literal` for `LitU` and compressed/uncompressed `LitT` tables
  (valid terms, zero literals, truncation, bad counts/sizes, compressed-size
  mismatches and invalid indices), and `module_find_line` over generated
  `Code`/`Line` pairs with multiple line refs, filenames and offsets.
  `module_table_cases` generates modules with at most one corruption: a
  missing or truncated chunk, a bad table count, atom length or atom index,
  or a label past the labels count. The loader must reject exactly the
  corrupt ones, and `code:load_binary/3`, called through its NIF, must
  return `{error, badfile}` for them. A module whose native records have atom
  indexes past the atoms must be rejected too.
- `tests/generic_unix_main.rs` calls the `main` function of the generic_unix
  VM, through `csrc/generic_unix_shim.c`, with missing, empty and corrupt
  `.beam` and `.avm` files. It must return a failure status.
- `tests/emscripten.rs` checks how the emscripten platform loads `.beam` and
  `.avm` files, local or downloaded, at startup or later. The platform's
  `sys.c` and `main.c` are compiled for the host by `csrc/emscripten_shim.c`,
  against the stand-in headers in `csrc/emscripten_stub`, where
  `emscripten_fetch` can succeed, fail, or return NULL as it does on the main
  thread. It uses corrupt and truncated modules, then looks up the atoms of
  modules that failed to load. JavaScript and browser code is not covered.
- `tests/float.rs` checks `double_write_to_ascii_buf` and the
  locale-independent float validation/parsing helpers. Short formatting is
  checked for round-trip correctness; known Grisu3 fallback outputs that
  differ from the shortest representation are pinned as expected differences
  in `known_grisu3_fallback_expected_failures` so changes to them are caught.
- `tests/utils.rs` checks `int64_write_to_ascii_buf`,
  `intptr_write_to_ascii_buf`, `int64_parse_ascii_buf`, alignment helpers
  and the inline integer shift/overflow helpers against Rust reference
  implementations.
- `tests/intn.rs` checks AtomVM's multi-precision integer arithmetic,
  bitwise and shift operations, byte conversions, decimal/string round trips,
  double conversion and inline width/range helpers against a small
  arbitrary-precision reference model, in `src/big.rs`.
- `tests/regressions.rs` pins deterministic regression cases for the bugs
  found and fixed while adding these properties: signed-shift overflow in
  UTF-32 decoding and `divmnu16`, out-of-bounds reads in `intn_subu` and
  zero-input shifts, `intn_bnot`/bitwise sign-extension bugs, `intn_bsl`/
  `intn_bsr` edge cases, `INT64_MIN` parsing without negation overflow,
  `intn_is_uint64` accepting short magnitudes, unaligned bit writes
  overwriting existing bits, float32 subnormal bit conversions,
  `unicode_is_valid_codepoint` excluding the
  surrogate range endpoints, signed left-shift undefined behavior in
  `term_from_int*` for negative values and a validator heap-buffer-overflow
  on a truncated `SMALL_BIG_EXT` header. Atom table regressions cover atom
  byte lengths above 1023 being truncated, the `atom_ref` length/lock bug,
  duplicate atoms in a bulk insert, copied atoms being leaked at table
  destruction and empty copied atoms staying distinguishable from an invalid
  index. IFF regressions cover a header-only BEAM being read past the buffer,
  misaligned chunk headers and a wrapping chunk size looping forever.
  Module-load regressions cover a null dereference on unresolved imports,
  long MFA names overflowing or aborting the load, empty tables on targets
  where `calloc(0)` returns `NULL`, a truncated `Line` line-ref table
  reading past its chunk, truncated or oversized `Type` and `LitU`/`LitT`
  chunks, negative or out-of-range type and literal indices, zero-sized
  literal entries and chunk sizes extending past the end of the BEAM.
  External-term regressions cover `[safe]` decoding of an `EXPORT_EXT` with
  255-byte existing module and function atoms aborting in MFA formatting.
  The binary reuse regression covers oversized result sizes overflowing
  `term_reuse_binary`'s refc allocation arithmetic; `tests/test-enif.c` also
  covers resource-managed binaries falling back to a copy.
  The term comparison regression covers improper list tails comparing against nil
  by term order rather than a synthetic bottom term.
  The same user-visible cases are covered in AtomVM's pure Erlang test
  harness by `tests/erlang_tests/test_intn_regressions.erl`,
  `tests/erlang_tests/test_binary_to_term.erl`,
  `tests/erlang_tests/test_improper_cmp.erl`,
  `tests/erlang_tests/test_flat_size_empty_tuple.erl`,
  `tests/erlang_tests/test_code_load_bad_line.erl` and
  `tests/erlang_tests/test_code_load_bad_lit.erl`, so `test-erlang` runs
  them in CI without the Ephyra toolchain.
- `tests/coverage.rs` is an optional smoke test (under the `coverage`
  feature) showing Ephyra reading AtomVM's C counters in-process.

## Requirements

- Erlang/OTP, with `erl` and `erlc` in `PATH`, to run the JIT compiler.
- CMake 3.13+, a C compiler (clang recommended; required for coverage), and
  Ninja or Unix Makefiles so CMake exports `compile_commands.json` (Ninja is
  used automatically when available).
- `build.rs` tries `/opt/homebrew/opt/mbedtls@3` and
  `/usr/local/opt/mbedtls@3` when `CMAKE_PREFIX_PATH` is unset; MbedTLS is
  optional for AtomVM, as in its normal build. With MbedTLS, the TLS echo
  test needs Python 3.8+ with `ssl` and the `openssl` command in `PATH`.

## Running

```sh
cd tools/ephyra
cargo test -- --nocapture
```

Useful Ephyra controls:

```sh
EPHYRA_TESTS=100000 EPHYRA_SEED=7 cargo test
EPHYRA_FAILURES=10 EPHYRA_BUDGET_MS=60000 cargo test
cargo test -- --ignored # run the generated generator checks directly
```

With `ephyra-cli` installed:

```sh
cargo install ephyra-cli
ephyra check            # verifies all #[ephyra::generator] definitions
ephyra test             # runs the suite and writes artifacts to .ephyra/
```

## Build options

- `EPHYRA_ATOMVM_NO_SANITIZE=1` builds without ASan/UBSan.
- `EPHYRA_ATOMVM_BUILD_DIR=/path` selects the CMake build directory.
- `EPHYRA_ATOMVM_CMAKE_ARGS="..."` adds extra CMake configure arguments.
- `CC=...` selects the C compiler (default `clang` when available).

The `coverage` feature compiles AtomVM's C code and the shim with clang's
`-fprofile-instr-generate -fcoverage-mapping`, links clang's profile runtime,
and enables Ephyra's coverage support (`ephyra/coverage-force`). Coverage
builds also pass `-mllvm -limited-coverage-experimental=true` so unused
`static inline` definitions in headers do not appear as missed lines in an
`llvm-cov` report. Rust code is not instrumented, so Ephyra's per-property
coverage, `coverage::snapshot()` and `coverage::Functions::get()` report
AtomVM's C functions and their counters. Run coverage tests with a single
test thread for exact attribution:

```sh
cargo test --features coverage -- --test-threads=1
```

The optional `LLVM_PROFILE_FILE=target/profraw/%m_%p.profraw` environment
variable also writes profraw files for `llvm-profdata` / `llvm-cov`.

Do not combine `--features coverage` with
`RUSTFLAGS="-C instrument-coverage"`: rustc's LLVM profile runtime and the
clang 21 runtime use incompatible record layouts and cannot share one binary.
`build.rs` rejects that combination.

## Embedded target replay

`sim/` replays a deterministic subset of the Ephyra suites on embedded target
firmware, catching platform differences that a 64-bit host build cannot see
(32-bit term layout, refc binary thresholds, libc `calloc(0)` behavior, float
conversion shims, and so on).

Generate the expected-output corpus from the repository root:

```sh
python3 tools/ephyra/sim/generate_corpus.py
```

This runs the `target_inputs` Rust example through the shim, compiles the
shared C replay runner on the host with the same AtomVM libraries, and writes
an ignored `tools/ephyra/sim/out/ephyra_corpus.c` containing the expected
outputs.

Build either target firmware with `AVM_EPHYRA_TARGET_REPLAY=ON`:

```sh
# Raspberry Pi Pico (rp2040js)
cd src/platforms/rp2
cmake -B build -DAVM_EPHYRA_TARGET_REPLAY=ON
cmake --build build --target rp2_tests --parallel
cd tests
npx tsx run-tests.ts ../build/tests/rp2_tests.uf2 \
  ../build/tests/test_erl_sources/rp2_test_modules.uf2

# ESP32 (esp32sim), with your usual IDF configuration
cd src/platforms/esp32/test
idf.py -B build -DIDF_TARGET=esp32 \
  -DAVM_EPHYRA_TARGET_REPLAY=ON build
```

Run the resulting firmware in the simulator. Replay mode prints
`EPHYRA_RESULT PASS ...` followed by `EPHYRA OK` (or `FAIL` with the first
differing case) and skips the Unity tests. Pass
`-DAVM_EPHYRA_TARGET_CORPUS=/path/to/ephyra_corpus.c` to use a corpus
generated elsewhere.

## Adding a target

1. Add a plain-data wrapper to `csrc/avm_shim.c` (and a matching declaration
   in the `ffi` module) for the C functions you want to reach. Avoid exposing
   `term`, `Heap` or other internal struct layouts to Rust.
2. Add a valid-by-construction generator and shrinker to `src/lib.rs`.
3. Add properties in `tests/` with an oracle (reference model, round trip,
   invariant, metamorphic relation).
4. Run `cargo test` and `ephyra check`.
