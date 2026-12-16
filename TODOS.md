# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus passes 2428/2428 cases on both esp32sim and
rp2040js across 48 suites.

## Next core Ephyra targets

1. **Module parser hardening (highest value)**
   - Add shim wrappers and generators for:
     - `module_get_type_by_index` with V3/V4 `Type` chunks: every type
       pattern, bounds, units, and truncation.
     - `module_load_literal` with `LitU`/`LitT` tables, compressed and
       uncompressed, zero/huge counts, and malformed entry sizes.
     - `module_find_line` and line-ref lookup after the recent `Line`
       bounds fix.
   - Likely bug territory: `module_get_type_by_index` and
     `module_build_literals_table` walk chunk data without tracked
     chunk-length bounds, unlike the hardened `Line` parser. This may need
     `types_data_size` / `literals_data_size` stored in `Module`.

2. **External-term safe mode and full entrypoints**
   - Test `ExternalTermReadSafe`: unknown atoms, embedded atoms in
     pids/ports/refs/funs, and exports that are resolvable vs not.
   - Add `external_term_from_binary_with_roots` properties: offsets,
     prefixes, GC during decode, root relocation, and malformed sizes.
   - Test `external_term_to_binary` and
     `external_term_from_const_literal` with `copy=false` lifetimes and
     malformed/truncated literals.

3. **Real GC / heap / refc interactions**
   - Current `memory.rs` covers copy and estimate. Next, trigger actual
     GC with small heaps via `memory_ensure_free_with_roots`: generated
     term graphs and root sets, compaction, refc binary survival,
     mso-list cleanup, and heap growth/shrink.
   - Add properties for `term_reuse_binary`: shrink/grow, refcount 1 vs
     >1, const binaries, sub-binary inputs, and aliasing.

4. **Maps and term operations**
   - Property-test `term_set_map_assoc`, `term_get_map_assoc`, and map
     lookup over complex keys: inserts, updates, exact vs inexact
     comparisons, shared maps, ordering, and GC-size accounting after
     updates.

5. **Mailbox signals and scheduler timers**
   - Extend mailbox tests beyond normal messages to term/immediate/ref/
     monitor signals, `mailbox_requeue_outer_signals` ordering, and refc
     cleanup on message disposal.
   - Add `scheduler_set_timeout` / `scheduler_cancel_timeout` properties
     against `TimerList` ordering, firing, and cancellation, then move
     toward `context.c` monitor/link/unlink and process-info state
     machines.

6. **Mirror portable suites into target replay**
   - As each new generator becomes target-safe, add it to
     `tools/ephyra/sim` so 32-bit ESP32/RP2040 replay catches layout and
     libc differences automatically.

## Suggested starting point

Start with **module literal/type parsing**, because it is close to the
`Line` bug just found and likely exposes similar missing bounds checks.
