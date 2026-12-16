# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus covers the portable parser, external-term, GC,
binary reuse and map suites on both esp32sim and rp2040js.

## Next core Ephyra targets

1. **Mailbox signals and scheduler timers**
   - Extend mailbox tests beyond normal messages to term/immediate/ref/
     monitor signals, `mailbox_requeue_outer_signals` ordering, and refc
     cleanup on message disposal.
   - Add `scheduler_set_timeout` / `scheduler_cancel_timeout` properties
     against `TimerList` ordering, firing, and cancellation, then move
     toward `context.c` monitor/link/unlink and process-info state
     machines.

2. **Mirror portable suites into target replay**
   - As each new generator becomes target-safe, add it to
     `tools/ephyra/sim` so 32-bit ESP32/RP2040 replay catches layout and
     libc differences automatically.

## Suggested starting point

Start with **mailbox signals and scheduler timers**, extending the mailbox
tests to signals and refc cleanup, then covering scheduler timeout
set/cancel behavior.
