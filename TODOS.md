# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus covers the portable parser suites on both
esp32sim and rp2040js.

## Next core Ephyra targets

1. **External-term safe mode and full entrypoints**
   - Test `ExternalTermReadSafe`: unknown atoms, embedded atoms in
     pids/ports/refs/funs, and exports that are resolvable vs not.
   - Add `external_term_from_binary_with_roots` properties: offsets,
     prefixes, GC during decode, root relocation, and malformed sizes.
   - Test `external_term_to_binary` and
     `external_term_from_const_literal` with `copy=false` lifetimes and
     malformed/truncated literals.

2. **Real GC / heap / refc interactions**
   - Current `memory.rs` covers copy and estimate. Next, trigger actual
     GC with small heaps via `memory_ensure_free_with_roots`: generated
     term graphs and root sets, compaction, refc binary survival,
     mso-list cleanup, and heap growth/shrink.
   - Add properties for `term_reuse_binary`: shrink/grow, refcount 1 vs
     >1, const binaries, sub-binary inputs, and aliasing.

3. **Maps and term operations**
   - Property-test `term_set_map_assoc`, `term_get_map_assoc`, and map
     lookup over complex keys: inserts, updates, exact vs inexact
     comparisons, shared maps, ordering, and GC-size accounting after
     updates.

4. **Mailbox signals and scheduler timers**
   - Extend mailbox tests beyond normal messages to term/immediate/ref/
     monitor signals, `mailbox_requeue_outer_signals` ordering, and refc
     cleanup on message disposal.
   - Add `scheduler_set_timeout` / `scheduler_cancel_timeout` properties
     against `TimerList` ordering, firing, and cancellation, then move
     toward `context.c` monitor/link/unlink and process-info state
     machines.

5. **Mirror portable suites into target replay**
   - As each new generator becomes target-safe, add it to
     `tools/ephyra/sim` so 32-bit ESP32/RP2040 replay catches layout and
     libc differences automatically.

## Suggested starting point

Start with **external-term safe mode**, extending the existing descriptor
and raw-byte generators through the safe read entrypoints and GC/root
interactions.
