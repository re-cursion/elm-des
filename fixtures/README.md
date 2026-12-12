# fixtures/

Small sample event logs (JSON) exported from elm-des, used to test renderers
(Godot replay, future tools). Keep files small; large runs are not committed.

## Files

- `belter-shipyard-seed42.runlog.json` — 120 ticks, fixed-time interrupts, no random meetings.
- `dockyard-allhands-seed1.runlog.json` — 2000 ticks, time scaled x5 (slow repairs, ~140 ships), one long random all-hands (t = 488–902, the crew gathers for most of it).

Regenerate: `node tools/export-runlog.js <scenario> <seed> <duration> fixtures/<name>.runlog.json`
(format: `../docs/event-log-format.md`).
