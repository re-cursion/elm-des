# godot/ — offline 3D replay renderer

A Godot 4 project that **replays an elm-des event log** in 3D (Tycho Station dockyard)
and records video clips. It contains no simulation logic: the Elm engine produces the
run, Godot only draws it. Format: [`../docs/event-log-format.md`](../docs/event-log-format.md).

```
elm-des (Elm) --run log JSON--> godot/ (replay) --> renders/*.avi
```

## Status

Runs on Godot 4.7 (needs 4.3+). Procedural Tycho-style station interior, Expanse-flavoured
ships (swappable via `assets/models/<slot>.glb`), suited crews boarding ships and walking to
the all-hands hall. Camera modes: C or 1-5 (overview, cinematic, hall, chase ship, crew FPV);
`--cam=N` selects one at start.

**Two scenes.** `main.tscn` is the station interior (default). `orbital.tscn` shows the station as
a drum from outside: docks on the hull, a holding zone and arrival/departure gates far out, crews
walking on the hull to an assembly module. Run it with
`godot --path godot res://orbital.tscn -- --log=<file>`; cameras there: overview, docks, hall,
chase, crew FPV, orbit (C or 1-6).

Implemented: loader (`scripts/run_log.gd`), procedural scene from the embedded scenario
(nodes as blocks, queues as pads, ships as prisms by priority/size), event replay,
HUD with time / completed jobs / meeting phase (gathering n/N → in meeting), docks
turn red while halted and glow green while busy.

Not yet: side-by-side runs (good day vs bad day), crew walking to a briefing room,
themed models, thruster effects, smoother ship paths.

## Use

```bash
# interactive (open the project once in the Godot editor first so it imports)
godot --path godot -- --log=../fixtures/dockyard-allhands-seed1.runlog.json --speed=10
# keys: Space pause, Up/Down speed x2 / x0.5, R restart, C/1-5 camera

# record a clip
godot --path godot --write-movie renders/allhands.avi --fixed-fps 30 \
      -- --log=../fixtures/dockyard-allhands-seed1.runlog.json --speed=12 --quit-at-end
```

Make a log: `node tools/export-runlog.js dockyard-allhands <seed> <duration> out.runlog.json`
(from the repo root).

## Conventions

- Input comes only from event-log JSON; never call back into Elm.
- Replay is deterministic: the same log gives the same clip.
- Large binaries (models, textures, renders) go through Git LFS (`../.gitattributes`).
  `.godot/`, `export/` and `renders/` are ignored.
- A browser export (if ever needed) goes to `export/web/` and is copied into
  elm-presentation at build time, never committed here.
