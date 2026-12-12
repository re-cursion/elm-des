# godot/ — offline 3D replay renderer

A Godot 4 project that **replays an elm-des event log** in 3D (Tycho Station dockyard)
and records video clips for the presentation. It contains no simulation logic: the Elm
engine produces the run, Godot only draws it.

```
elm-des (Elm)  --event log JSON-->  godot/ (replay)  -->  renders/*.mp4
```

## Status

Placeholder. Not yet created: the Godot project (`project.godot`), the event-log exporter
in Elm, and the format spec. Planned order:

1. Define the event-log JSON format (topology + scene layout + timestamped events).
2. Add an exporter in Elm and sample logs in `../fixtures/`.
3. Create the Godot project and a replay scene that reads a log.
4. Record side-by-side "good day / bad day" clips of the all-hands scenario.

## Conventions

- Input comes only from event-log JSON; never call back into Elm.
- Replay is deterministic: the same log gives the same clip.
- Large binaries (models, textures, renders) are not committed until Git LFS is set up.
  `.godot/`, `export/` and `renders/` are ignored.
- A browser export (if ever needed) goes to `export/web/` and is copied into
  elm-presentation at build time, never committed here.
