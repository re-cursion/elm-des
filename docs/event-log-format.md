# elm-des event-log format (v1, draft)

A run exported from elm-des as one JSON file, consumed by offline renderers
(Godot replay in `godot/`, future tools). The file is self-contained: a renderer
needs nothing else to replay the run. Replay is deterministic and read-only.

File extension: `.runlog.json`. Encoding: UTF-8. Sample files: `../fixtures/`.

## Top level

```jsonc
{
  "format":  "elm-des-runlog",
  "version": 1,
  "run": {
    "scenario": "belter-shipyard",   // scenario id
    "seed":     42,                  // seed of THIS replica (replayable in elm-des)
    "replica":  7,                   // index within the ensemble, or null
    "duration": 2000.0,              // simulated time units, end of run
    "timeUnit": "tick"
  },
  "scenario": { /* scenario JSON, see below */ },
  "jobs":     { /* job attributes, see below */ },
  "events":   [ /* event list, see below */ ],
  "summary":  { /* optional metrics, see below */ },
  "ensemble": { /* optional, see below */ }
}
```

## `scenario`

The exact scenario JSON used for the run (PLAN.md, "Scenario Configuration"):
`nodes`, `queues`, `edges`, `jobTypes`, and the scene layout. It is embedded, not
referenced, so a log stays valid when the scenario file changes. Renderers use
`nodes[].kind`, `label`, positions and `edges` to build the scene, and `jobTypes`
to pick ship models by `priority` / `label` / `size`.

Meeting settings are part of this JSON (`scheduledEvents` with `"stochastic": true`).
The embedded `meta.seed` is the scenario's default; the seed actually used is `run.seed`.
A stochastic run logs a `meeting-end` at t = 0 that only bootstraps the first interval.

## `jobs`

Job attributes are given once, keyed by job id, so events stay small:

```jsonc
"jobs": { "17": { "priority": "high", "label": "Medivac freighter", "size": 1.5, "arrivedAt": 312.4 } }
```

## `events`

Array in **non-decreasing time order**; ties keep simulation order (replay in array
order). Oldest first (elm-des keeps the log newest-first internally; the exporter
reverses it).

Common fields: `t` (number, simulated time), `type` (string). IDs are integers
(`node`, `queue`, `lock`, `job`) matching the embedded scenario.

| `type` | Extra fields | Meaning |
|---|---|---|
| `job-arrived` | `node`, `job` | Job created at a source. |
| `service-started` | `node`, `job` | Worker begins service. |
| `service-complete` | `node`, `job` | Worker finished the job. |
| `service-preempted` | `node`, `job` | Job interrupted mid-service by a higher priority. |
| `job-enqueued` | `queue`, `job` | Job placed in a queue. |
| `job-dequeued` | `queue`, `node`, `job` | Job taken from a queue by a node. |
| `job-blocked` | `queue`, `job` | Output queue full; job waits at the node. |
| `job-dropped` | `queue`, `job` | Job discarded (queue overflow). |
| `signoff-requested` | `node`, `lock`, `job` | Worker waits for the approver. |
| `signoff-started` | `node`, `lock`, `job` | Approver begins. |
| `signoff-complete` | `node`, `lock`, `job` | Approval done. |
| `interrupt-started` / `interrupt-ended` | – | Fixed-time halt of all workers. |
| `interrupt-pending` | `duration` | Graceful interrupt requested; workers halt when free. |
| `meeting-start` | – | Stochastic all-hands begins gathering. Its length is `meeting-end.t − t` of the last `worker-halted`/start (the engine samples it internally and does not log it). |
| `meeting-end` | – | All workers resume. |
| `worker-halted` | `node` | Worker enters a meeting or interrupt (arrives at the meeting point). |
| `worker-resumed` | `node` | Worker leaves it. |

The `type` names map 1:1 to the constructors of `Event.EventType` (kebab-case).
Renderers must ignore unknown `type` values (forward compatibility).

### Derived state

Renderers derive state by replaying events; the log carries no snapshots.

- Node state: idle → `service-started` → busy → `service-complete`; `job-blocked`
  → blocked; `worker-halted` → at the meeting; `worker-resumed` → back to work.
- Meeting phases: from `meeting-start` until the last `worker-halted`, the crew is
  **gathering** (idle workers waiting); then **in meeting** until `meeting-end`.
  The gather duration is where the capacity loss behind the variance study sits,
  so renderers should make it visible.
- Queue contents: from enqueue / dequeue / drop events.

## `summary` (optional)

```jsonc
"summary": { "completedJobs": 412, "throughput": 12.3, "utilisation": 0.81, "meetings": 3 }
```

Definitions follow the `Metrics` module.

## `ensemble` (optional)

```jsonc
"ensemble": { "replicas": 20, "throughputMean": 11.1, "throughputStd": 1.19 }
```

Lets a clip be labelled "good day" / "bad day" with its place in the distribution.

## Conventions

- Times are floats in the scenario's unit; no wall-clock times.
- No randomness or simulation logic in renderers: same file, same replay.
- Keep sample logs in `fixtures/` small (short duration, few workers).
- Changes that break readers bump `version`; adding event types or fields does not.

## Open points

1. Compact encoding for long runs (a 2000-tick, 14-worker run may be tens of thousands
   of events; arrays of tuples vs objects).
2. Whether the exporter should also emit positions of in-transit jobs, or leave
   animation entirely to the renderer (current choice: renderer).
3. One file per replica (current choice, plus `ensemble` info) vs several replicas
   in one file for side-by-side clips.
