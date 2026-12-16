# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus covers the portable parser suites on both
esp32sim and rp2040js.

## Next core Ephyra targets

1. **Real GC / heap / refc interactions**
   - Current `memory.rs` covers copy and estimate. Next, trigger actual
     GC with small heaps via `memory_ensure_free_with_roots`: generated
     term graphs and root sets, compaction, refc binary survival,
     mso-list cleanup, and heap growth/shrink.
   - Add properties for `term_reuse_binary`: shrink/grow, refcount 1 vs
     >1, const binaries, sub-binary inputs, and aliasing.

2. **Maps and term operations**
   - Property-test `term_set_map_assoc`, `term_get_map_assoc`, and map
     lookup over complex keys: inserts, updates, exact vs inexact
     comparisons, shared maps, ordering, and GC-size accounting after
     updates.

3. **Mailbox signals and scheduler timers**
   - Extend mailbox tests beyond normal messages to term/immediate/ref/
     monitor signals, `mailbox_requeue_outer_signals` ordering, and refc
     cleanup on message disposal.
   - Add `scheduler_set_timeout` / `scheduler_cancel_timeout` properties
     against `TimerList` ordering, firing, and cancellation, then move
     toward `context.c` monitor/link/unlink and process-info state
     machines.

4. **Mirror portable suites into target replay**
   - As each new generator becomes target-safe, add it to
     `tools/ephyra/sim` so 32-bit ESP32/RP2040 replay catches layout and
     libc differences automatically.

## Suggested starting point

Start with **real GC/heap/refc interactions**, triggering actual GC through
`memory_ensure_free_with_roots` with generated term graphs and root sets,
then covering `term_reuse_binary`.
