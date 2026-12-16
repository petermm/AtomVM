# Ephyra Expansion TODOs

Current baseline: core host properties pass under ASan/UBSan, and the
embedded target replay corpus covers the portable parser, external-term, GC,
binary reuse, map, mailbox and scheduler-timeout suites on both esp32sim and
rp2040js.

## Next core Ephyra targets

1. **Context monitors, links, aliases and process info**
   - Property-test `context.c` monitor/link/unlink/alias state machines:
     add/remove monitors, link/unlink acknowledgements, monitor-down and
     link-exit signal processing, alias activation/deactivation and
     `active_alias_count` saturation, plus process-info queries and
     process-info request signal answers.

2. **Mirror portable suites into target replay**
   - Add the remaining portable suites (for example ETS, scheduler lifecycle,
     timer list and context monitor state) to `tools/ephyra/sim` so 32-bit
     ESP32/RP2040 replay catches layout and libc differences automatically.

## Suggested starting point

Start with **context monitor/link/alias and process-info state machines**,
building on the mailbox signal coverage and verifying monitor list mutations,
signal-generated replies and alias lifetime transitions against a model.
