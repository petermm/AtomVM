# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus covers the portable parser, external-term, GC
and binary reuse suites on both esp32sim and rp2040js.

## Next core Ephyra targets

1. **Maps and term operations**
   - Property-test `term_set_map_assoc`, `term_get_map_assoc`, and map
     lookup over complex keys: inserts, updates, exact vs inexact
     comparisons, shared maps, ordering, and GC-size accounting after
     updates.

2. **Mailbox signals and scheduler timers**
   - Extend mailbox tests beyond normal messages to term/immediate/ref/
     monitor signals, `mailbox_requeue_outer_signals` ordering, and refc
     cleanup on message disposal.
   - Add `scheduler_set_timeout` / `scheduler_cancel_timeout` properties
     against `TimerList` ordering, firing, and cancellation, then move
     toward `context.c` monitor/link/unlink and process-info state
     machines.

3. **Mirror portable suites into target replay**
   - As each new generator becomes target-safe, add it to
     `tools/ephyra/sim` so 32-bit ESP32/RP2040 replay catches layout and
     libc differences automatically.

## Suggested starting point

Start with **maps and term operations**, testing `term_set_map_assoc` and
`term_get_map_assoc` over complex keys, exact vs inexact comparisons, shared
maps, and ordering.
