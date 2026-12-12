# fixtures/

Small sample event logs (JSON) exported from elm-des, used to test renderers
(Godot replay, future tools). Keep files small; large runs are not committed.

## Files

- `belter-shipyard-seed42.runlog.json` — 120 ticks, fixed-time interrupts, no random meetings.
- `dockyard-allhands-seed3.runlog.json` — 500 ticks, one random all-hands (gather + meeting around t = 229–339).

Regenerate: `node tools/export-runlog.js <scenario> <seed> <duration> fixtures/<name>.runlog.json`
(format: `../docs/event-log-format.md`).
