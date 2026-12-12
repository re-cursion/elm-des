# elm-des — Discrete Event Simulation in the Browser

A visual, interactive discrete event simulation (DES) engine written in Elm,
running entirely in the browser. The goal is to make it easy to build, run,
and observe queuing networks — from a simple assembly line to a supermarket,
a CPU pipeline, or a software team.

---

## Core Concepts

### Jobs (formerly "Work")

A **Job** is the unit of work flowing through the system. It carries:

- A unique `JobID`
- Timestamps of when it entered/left each node and queue (for cycle-time
  metrics)
- Any payload relevant to the theme (e.g. "customer", "packet", "ticket")

### Queues

A **Queue** is a bounded FIFO buffer that sits *between* nodes. It has:

- A maximum capacity
- An overflow behaviour: `Block | DropFirst | DropLast`
- No processing logic — it only holds jobs

### Nodes

A **Node** does work. Every node has exactly the same interface to the network:
it reads from **exactly one** input queue and writes to **one or more** output
queues. The *kind* of work it performs determines its subtype:

| Node kind | What it does |
|---|---|
| **Source** | Generates new jobs (Poisson inter-arrival times) |
| **Worker** | Processes one job at a time (configurable service-time distribution) |
| **Dispatcher** | Routes jobs to one of N output queues (with delay) |
| **Sink** | Absorbs finished jobs and records completion stats |
| **Boss** *(later)* | Broadcasts a "stop" event that pauses all Workers |

### Events

Everything that happens is an **Event** — a timestamped fact about a state
change. Events are the only mechanism of causality in the simulation.

```
type EventType
    = JobArrived      NodeID JobID
    | ServiceStarted  NodeID JobID
    | ServiceComplete NodeID JobID
    | JobEnqueued     QueueID JobID
    | JobDequeued     QueueID NodeID JobID
    | JobBlocked      QueueID JobID          -- queue full, job waiting
    | JobDropped      QueueID JobID          -- job discarded (Drop behaviour)
    | SignoffRequested NodeID LockID JobID   -- worker waiting for approver
    | SignoffStarted   NodeID LockID JobID   -- approver began inspection
    | SignoffComplete  NodeID LockID JobID   -- job cleared; worker unblocked
    | InterruptStarted                       -- interrupt node: all workers hold
    | InterruptEnded
```

The event log is the ground truth of the simulation — metrics, replays, and
visualisations are all derived from it.

---

## Architecture

### The Bipartite Topology Constraint

The single most important structural rule:

> **Nodes only connect to Queues. Queues only connect to Nodes.**
> No node-to-node edges. No queue-to-queue edges.

This gives us a **bipartite graph**: `Node ↔ Queue ↔ Node ↔ Queue …`

Benefits:
- The system is always analysable: throughput, utilisation, and cycle time
  are always well-defined.
- Adding a dispatcher or boss node fits naturally — they are just nodes with
  different processing logic, the graph structure stays the same.
- Visualisation is straightforward: alternate columns/rows of nodes and queues.

### Separating Topology from State

The current code embeds input/output queue IDs *inside* each Resource. This
means the topology (who connects to whom) is tangled with the runtime state
(idle/busy, current job). That makes it hard to query "which nodes pull from
queue Q?" without scanning all nodes.

**Proposed split:**

```elm
-- Static — defined once, never changes during a run
type alias Topology =
    { nodeInput   : Dict NodeID QueueID          -- node's single input queue
    , nodeOutputs : Dict NodeID (List QueueID)   -- node → queues it feeds into
    , queueOutputs : Dict QueueID (List NodeID)  -- queue → nodes that pull from it
    }

-- Dynamic — changes with every event
type alias SimState =
    { nodes      : Dict NodeID  NodeState
    , queues     : Dict QueueID QueueState
    , locks      : Dict LockID  LockState   -- sign-off resource pools
    , clock      : EventTime
    , eventQueue : List Event               -- sorted by time, next event at head
    , eventLog   : List Event               -- full history for metrics / replay
    }

type alias LockState =
    { config   : Lock
    , inUse    : Int                        -- currently occupied slots
    , waiters  : List (NodeID, JobID)       -- workers waiting for a slot (FIFO)
    }
```

`Topology` is essentially two dictionaries that together form the bipartite
adjacency relation. Together they can answer both directions of traversal in O(1).

### On the "Matrix" Question

A 2-D matrix `Bool[numNodes][numQueues]` can represent the same bipartite
graph, and is intuitive as a grid. However in Elm it would be
`Array (Array Bool)` which requires index arithmetic and is harder to extend
(adding a node means resizing every row).

`Dict NodeID (List QueueID)` achieves the same adjacency lookup, reads
naturally in Elm, and handles sparse topologies (most nodes only touch 1–2
queues). The dictionary approach is recommended. If a grid-style UI for
editing connectivity is wanted later, it can be rendered from the dicts without
the simulation engine needing to use arrays internally.

### Event-Driven Simulation Engine

The simulation clock should **jump to the next event time**, not advance by
fixed increments. This is the standard DES approach and allows simulating
long time horizons instantly.

```
processNextEvent : Topology -> SimState -> SimState
processNextEvent topology state =
    case state.eventQueue of
        [] ->
            state  -- simulation complete

        (nextEvent :: rest) ->
            let
                state1 = { state | clock = timeOf nextEvent, eventQueue = rest }
                newEvents = handleEvent topology state1 nextEvent
            in
            insertAll newEvents state1
            |> appendLog nextEvent
```

`handleEvent` dispatches on `EventType` and returns a list of new events to
schedule. State transitions and event generation are always co-located in the
same handler, making causality easy to trace.

### Service Time Distributions

Service time is a property of the **node** (its `WorkerConfig`) — the node
represents a capability (crane, cashier, dock worker) whose speed is stable.

A job's **size** (`job.size : Float`, default `1.0`) scales the median duration.
This models jobs that are intrinsically more or less work regardless of who
handles them — a warship takes longer than a freighter at every dock worker.

```
actual_duration  =  sample(node.serviceTime)  ×  job.size
```

#### Why not Poisson?

Poisson is a **count** distribution — it answers "how many arrivals in the next
N ticks?" It is discrete and always ≥ 0, so it is used for arrival processes,
not durations. The duration distribution that naturally pairs with a Poisson
arrival process is the **exponential** (inter-event times of a Poisson stream
are exponentially distributed). M/M/1 queueing theory uses exponential service
times exactly for this reason.

The limitation of exponential is that its peak is at zero — the most likely
service time is the shortest one. Real tasks have a mode well above zero with a
tail toward longer times. That calls for different distributions.

#### The `ServiceTime` type

```elm
type ServiceTime
    = Exponential Float          -- mean = 1/rate; memoryless; peak at zero
    | LogNormal Float Float      -- mu sigma; median = exp(mu); right-skewed tail; hard cutoff at 0
    | Erlang Int Float           -- k phases at rate r; mean = k/r; more bell-shaped than exponential
    | Deterministic Int          -- always exactly N ticks (machinery, conveyors)
    | Uniform Int Int            -- flat in [lo, hi] ticks
```

| Distribution | When it fits |
|---|---|
| `Exponential` | Truly random/bursty work (bosmang mood, support queue) |
| `LogNormal mu sigma` | Human tasks: peaked around a typical time, occasional long outliers. Standard fit for software estimates, manual labour, inspections. Small sigma → near-deterministic; large sigma → heavy tail |
| `Erlang k r` | Multi-phase service requiring k sub-steps each taking ~1/r ticks. Less variance than exponential; useful when "it always takes *at least* a few steps" |
| `Deterministic n` | Fixed mechanical time: crane cycle, conveyor belt, automated test suite |
| `Uniform lo hi` | Roughly fixed but with known slack, e.g. a 3–7 minute coffee break |

`LogNormal` is the default recommendation for human operators.
`Deterministic` + `Erlang` cover machinery and multi-step assembly.

#### In the Belter shipyard

| Node | Suggested distribution | Rationale |
|---|---|---|
| Hull welder | `LogNormal 2.0 0.5` | Skilled but variable — some welds are nastier |
| Systems tech | `LogNormal 1.8 0.4` | Similar; slightly faster |
| Bosmang sign-off | `LogNormal 1.2 0.7` | Unpredictable; sometimes very quick, sometimes lengthy |
| Airlock cycle | `Deterministic 3` | Fixed mechanical procedure |

Ship sizes: MCRN warship `size = 3.0`, medivac `size = 1.5`, civilian hauler
`size = 1.0`, derelict `size = 0.6`.

---

### Node State Machine

Every Worker node follows:

```
Idle ──(JobDequeued)──► Busy
Busy ──(ServiceComplete)──► Idle
```

When a Worker becomes Idle it immediately attempts to dequeue from its single
input queue. When service completes it checks whether a sign-off is required
(see below); if not, it immediately attempts to enqueue into each of its output
queues in turn until one accepts the job. If all output queues are full (Block
behaviour) the worker enters `WaitingForOutputSpace` and retries whenever a
`JobDequeued` event fires on any of its output queues.

### Sign-off Resources

Some nodes require approval from a separate, limited resource before a finished
job can leave. The approver (bosmang, quality inspector, safety officer) has
finite capacity and takes time — so workers queue up for their attention just
as jobs queue up for workers.

#### How it works

A **Lock** is a named resource with a capacity and a service time:

```elm
type LockID = LockID String

type alias Lock =
    { id          : LockID
    , label       : String
    , capacity    : Int          -- how many simultaneous sign-offs
    , serviceTime : ServiceTime  -- how long each approval takes (see ServiceTime type)
    }
```

A Worker node may declare `signoff : Maybe LockID`. When it does, after
completing service the worker does **not** immediately push the job to its
output queue. Instead:

1. Worker enters `WaitingForSignoff JobID LockID` — it cannot start a new job.
2. If the lock has a free slot, the sign-off starts immediately; otherwise the
   worker waits until a slot opens.
3. After sign-off service time elapses a `SignoffComplete` event fires.
4. The job is pushed to the output queue(s); the lock slot is freed; the worker
   becomes `Idle`.

The worker is **blocked** for the entire sign-off duration. This models the
real constraint: the dock worker must be present while the bosmang inspects,
so the bay stays occupied.

#### Expanded Worker state machine

```
Idle
 │  JobDequeued
 ▼
Busy (JobID, completionTime)
 │  ServiceComplete
 ▼
WaitingForSignoff (JobID, LockID)  ◄── only if signoff configured
 │  SignoffComplete
 ▼
WaitingForOutputSpace (JobID)      ◄── only if all output queues full
 │  QueueSpaceAvailable
 ▼
Idle
```

If no sign-off is configured, the worker goes straight from `Busy` →
`WaitingForOutputSpace` → `Idle` (skipping the signoff step).

#### Locks vs. Boss node

| | Lock | Boss node |
|---|---|---|
| **Triggered by** | Worker finishing a job | Scheduled time or external event |
| **Who waits** | The worker that finished | All workers simultaneously |
| **Duration** | Per-job service time | Fixed meeting duration |
| **Capacity** | N simultaneous approvals | N/A (broadcast) |

They compose: a bosmang can be both a Boss node (calls all-hands meetings) *and*
a Lock resource (signs off individual jobs). A warship arriving might trigger an
early meeting *and* jump the sign-off queue, stacking multiple demo-worthy
effects at once.

#### In the Belter shipyard

The bosmang inspects every completed repair before a ship is cleared for
departure. Dock workers line up for the bosmang's attention while the airlock
queue builds behind them — a natural bottleneck that shows clearly in the
utilisation and cycle-time charts.

```json
"locks": [
  { "id": "bosmang", "label": "Bosmang inspection", "capacity": 1, "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.7 } }
],
"nodes": [
  { "id": 2, "kind": "worker", "label": "Hull welder", "signoff": "bosmang", ... }
]
```

---

### Job Priorities

Some jobs are more urgent than others — a warship needs to be combat-ready,
an ambulance cannot wait behind a delivery truck. Priorities affect two
independent decisions:

#### 1. Queue ordering (which job is served next)

`PriorityFIFO` keeps the queue sorted by priority, with arrival order as the
tiebreaker. When a new job is enqueued it is inserted at the correct position
rather than appended. The head of the queue is always the highest-priority
waiting job.

`FIFO` queues ignore priority entirely — useful for stages where strict arrival
order must be preserved (e.g. an assembly line conveyor).

#### 2. Overflow eviction (what happens when the queue is full)

`DropLowestPriority` is a new overflow behaviour: when the queue is at
capacity, the lowest-priority job already in the queue is dropped to make room
for the incoming job *if* the incoming job has higher priority. If the incoming
job is the lowest-priority job, it is dropped instead. This is particularly
dramatic in a demo — a warship arrives and immediately bumps a freighter out of
the queue.

#### 3. Preemption (can a new job interrupt a worker mid-task?)

This is per-worker and optional. Two modes:

| Mode | Behaviour |
|---|---|
| **Non-preemptive** | Higher-priority jobs jump the queue but cannot interrupt a job already being processed. Simpler; most real systems work this way. |
| **Preemptive** | A `Critical` job arriving at a busy worker interrupts the current job. The remaining service time is saved; the interrupted job re-enters the input queue at its original priority. |

Preemption produces striking demo moments: a warship arrives, a freighter is
immediately put down mid-weld, and the dock worker switches tasks. The
interrupted freighter's total cycle time visibly increases in the charts.

The `Preempted JobID EventTime` activity state carries the remaining time so
that if the interrupted job is picked up again it does not restart from scratch.

#### In the Belter shipyard theme

| Priority | Ship type |
|---|---|
| `Critical` | MCRN or UNN warship under combat orders |
| `High` | Medivac / emergency supply run |
| `Normal` | Civilian freighter |
| `Low` | Decommissioned hulk being stripped for parts |

When the bosmang sees a warship arrive he might also call the all-hands earlier
than scheduled — a combined Boss + Priority event that showcases both mechanics
at once.

---

### Playback Layer (Engine vs. Display)

The simulation engine and the display are deliberately decoupled:

- **Engine**: always computes at full speed — one call to `processNextEvent`
  costs only a Dict lookup and a list insert.
- **Playback layer**: decides *when* to call the engine and push the result to
  the view.

This means the engine never contains `sleep` or `Time` subscriptions.
Those live entirely in `Main.elm`'s subscription/update loop.

#### Playback modes

| Mode | Behaviour |
|---|---|
| `Stopped` | Nothing advances; user must click "Step" or pick a speed |
| `Stepping` | One event per click; good for debugging |
| `Playing N` | Animation loop fires 60×/s; advances `N/60` simulated units per frame |
| `Scrubbing T` | Sim already complete; display time `T` driven by a time slider |

#### `Playing N` — wall-clock pacing

`N` is expressed as **simulated time-units per real second** (e.g. `N = 10`
means 10 ticks of simulation clock per second of real time).

On each `Time.every` tick the update loop advances the engine by *as many
events as fall within the next `1/fps` slice of simulated time*. With 60 fps
and `N = 10` that is a slice of `10/60 ≈ 0.17` simulated time-units — often
zero or one event, which keeps animation smooth.

```elm
-- milliseconds between animation frames
framePeriodMs : Float
framePeriodMs = 1000 / 60   -- 60 fps

-- simulated time-units that elapse in one frame at speed N
simTimePerFrame : Float -> Float
simTimePerFrame n = n / 60

-- in the update loop:
TickFrame now ->
    case model.playback of
        Playing n ->
            let
                deadline = model.simState.clock + simTimePerFrame n
                newState = advanceUntil deadline model.simState
            in
            ( { model | simState = newState }, Cmd.none )
        _ ->
            ( model, Cmd.none )
```

`advanceUntil deadline state` calls `processNextEvent` in a tail-recursive
loop, stopping when the next event's time would exceed `deadline` or the event
queue is empty.

#### Speed slider in the UI

A range input maps to `N`. Suggested defaults:

| Slider label | N value |
|---|---|
| ×1 (demo) | 1 |
| ×10 | 10 |
| ×100 | 100 |
| Max (instant) | `Infinity` — drains the whole event queue in one frame |

At `Infinity` the simulation finishes in a single update cycle; the UI then
shows the final state and full event log. This doubles as the "run to
completion" button without needing a separate code path.

#### Scrubbing mode — time travel through a completed run

Once a simulation has run to completion its full event log is preserved.
`Scrubbing` is a fourth playback mode in which a time slider controls which
moment in the simulation is displayed. The engine is not called; instead the
view derives the display state from the log up to the selected time.

```elm
type PlaybackMode
    = Stopped
    | Stepping
    | Playing Float
    | Scrubbing EventTime   -- display time driven by slider; sim already complete
```

Going backward is not possible by un-applying events, so the approach is
**periodic snapshots**: during a run (or at the moment `drainAll` completes)
the engine records a checkpoint `SimState` every `snapshotInterval` events.

```elm
type alias CompletedRun =
    { snapshots        : Array SimState   -- checkpoint every snapshotInterval events
    , snapshotInterval : Int              -- e.g. 100 events per checkpoint
    , finalState       : SimState         -- state at t_max
    }
```

Scrubbing to time `T`:
1. Find the largest snapshot with `snapshot.clock ≤ T`
2. Call `advanceUntil T topo snapshot` to replay forward to `T`
3. Render the resulting state plus all metrics derived from events up to `T`

The `Model` holds both the live state and the completed run:

```elm
type alias Model =
    { scenario     : ScenarioConfig
    , topology     : Topology
    , simState     : SimState          -- live state during Playing/Stepping
    , completedRun : Maybe CompletedRun  -- populated once simulation ends
    , playback     : PlaybackMode
    , camera       : Camera            -- isometric camera (Phase 5+)
    , theme        : Theme
    }
```

Switching from `Playing` to `Scrubbing` is triggered either by reaching the
end of the event queue or by clicking "Run to end". Switching back to `Playing`
from a scrub position resumes from that position (the scrub becomes the new
`simState`).

**Practical use**: run the simulation at Max speed, then scrub back to the
interesting moment — the bosmang interruption, a queue overflow, a preemption
— and watch it frame-by-frame at ×1. This is the primary demo workflow.

---

## Metrics & Observability

### The event log as ground truth

`SimState.eventLog` is a complete, ordered record of every state change. Every
metric the system could report is derivable from it by a single linear scan.
No separate counters or accumulators are needed during the simulation run —
metrics are a pure function of the log.

```elm
-- Metrics.elm  (new module, Phase 3)
computeMetrics : EventTime -> List Event -> SystemMetrics
```

The argument `EventTime` is the current display time (for scrubbing); only
events up to that time are included.

### Metric catalogue

| Metric | Derived from |
|---|---|
| **Worker utilisation** | `Σ (ServiceComplete.time − ServiceStarted.time)` ÷ elapsed time, per node |
| **Throughput** | count `JobArrived sinkId` per time window |
| **Cycle time** (per job) | `JobArrived sinkId` − `JobArrived sourceId` for the same `JobID` |
| **Queue length over time** | replay `JobEnqueued` / `JobDequeued` / `JobDropped` per queue |
| **Wait time in queue** | `JobDequeued.time − JobEnqueued.time` per (queue, job) pair |
| **Service time** (actual) | `ServiceComplete.time − ServiceStarted.time` per job |
| **Sign-off latency** | `SignoffComplete.time − SignoffRequested.time` per job |
| **Blocking time** | time a node spent in `WaitingForOutput` state |
| **Drop rate** | count `JobDropped` per queue ÷ total arrivals |
| **Interrupt overhead** | `Σ (InterruptEnded.time − InterruptStarted.time)` as % of elapsed |

Aggregate statistics (mean, p50, p95, max) are computed over each job-level
series. Cycle time, wait time, and service time are the most useful for demos.

```elm
type alias NodeMetrics =
    { utilisation    : Float                        -- 0.0..1.0
    , jobsProcessed  : Int
    , avgServiceTime : Float
    , busyIntervals  : List ( EventTime, EventTime )  -- for the timeline strip
    }

type alias QueueMetrics =
    { avgLength     : Float
    , maxLength     : Int
    , dropCount     : Int
    , lengthHistory : List ( EventTime, Int )         -- for sparklines
    }

type alias JobMetrics =
    { jobId       : JobID
    , cycleTime   : Int    -- ticks from source to sink
    , waitTime    : Int    -- ticks spent in queues
    , serviceTime : Int    -- ticks actually being processed
    , signoffTime : Int    -- ticks waiting for sign-off
    }

type alias SystemMetrics =
    { throughput    : Float           -- completed jobs per time unit
    , avgCycleTime  : Float
    , p50CycleTime  : Float
    , p95CycleTime  : Float
    , totalDropped  : Int
    , nodes         : Dict Int NodeMetrics
    , queues        : Dict Int QueueMetrics
    , jobs          : List JobMetrics
    }
```

### Visualisation — the scene is the dashboard

Metrics live close to the things they describe. There are three display layers:

#### Layer 1 — inline indicators (always visible)

Rendered directly on the node or queue shape in the scene:

| Element | Inline indicator |
|---|---|
| Worker node | Utilisation bar along one edge (0–100 % fill, colour shifts green → amber → red) |
| Queue | Slot fill level is the visualisation; a small number badge shows current length |
| Queue (overflow) | Drop counter badge in a warning colour; flashes on each drop |
| Edge / connector | Throughput label (jobs/time unit) or animated flow thickness |

In the isometric view these become overlays on the box faces — the utilisation
bar sits on the front face; queue fill is literal (job cubes occupying slots).

#### Layer 2 — sparklines attached to the scene

Small time-series charts floating just above or beside each element, in scene
coordinates so they rotate with the isometric view:

| Element | Sparkline |
|---|---|
| Worker node | Busy/idle timeline strip (green = busy, grey = idle, red = blocked) |
| Queue | Queue-length histogram over time |
| Lock | Sign-off latency distribution (small bar chart) |

Sparklines cover only the last `sparklineWindow` time units (configurable).
At high playback speeds they update in real time; in Scrubbing mode they show
the full history up to the scrub position.

#### Layer 3 — global metrics panel

A collapsible side panel showing aggregate system statistics:

- End-to-end cycle time: histogram of all completed jobs, with p50/p95 lines
- Throughput over time: rolling average
- System utilisation: average across all workers (single number + history chart)
- Queue drop events: timeline of drops per queue
- Meeting overhead: fraction of elapsed time workers spent paused

The panel is entirely derived from `SystemMetrics`; it has no simulation state
of its own.

### Metrics and time travel

When the user scrubs to time `T`, all three layers update to show metrics
computed from events `[0..T]`. The sparklines truncate at `T`. The global
panel reflects the state of the system at that moment. This makes it possible
to scrub to the instant before and after a bosmang meeting and see utilisation
drop to zero in real time.

---

## Ensemble / Monte Carlo Runner

A single simulation run is one stochastic sample. To get reliable estimates of
steady-state behaviour — and to quantify uncertainty — you run N independent
replicas of the same scenario and aggregate their outputs into distributions.

### What it does

`Ensemble.run { replicas : Int, duration : Int } topo initState` runs N replicas,
each for `duration` simulated ticks, each with a distinct random seed derived from
the base seed in `initState`. It then aggregates `Metrics.SystemMetrics` from each
replica into `EnsembleStats`, where every numeric outcome is a `Distribution`:

```elm
type alias Distribution =
    { mean   : Float
    , stdDev : Float
    , min    : Float
    , p05    : Float
    , p50    : Float   -- median
    , p95    : Float
    , max    : Float
    }

type alias EnsembleStats =
    { n            : Int
    , duration     : Int
    , throughput   : Distribution
    , avgCycleTime : Distribution
    , p95CycleTime : Distribution
    , utilisation  : Dict Int Distribution   -- by NodeID
    , avgQueueLen  : Dict Int Distribution   -- by QueueID
    , dropCount    : Dict Int Distribution   -- by QueueID
    }
```

### Seed generation

Each replica gets an independent seed by advancing the base seed once per replica:

```elm
generateSeeds : Int -> Random.Seed -> List Random.Seed
```

This keeps runs fully reproducible from the initial seed.

### UI integration

The main view has an "Ensemble / Monte Carlo" panel with:
- Replica count input (default 100)
- Duration input (default 1 000 ticks)
- "Run N replicas" button → `RunEnsemble` message
- Stats tables rendered as `distTable` rows (mean, stdDev, p05, p50, p95, min, max)

### Typical use

- **Capacity planning**: vary queue capacity or worker count, compare p95 cycle time
- **Sensitivity analysis**: change `arrivalRate` or `serviceTime` parameters, observe
  how distributions shift and widen
- **Bottleneck detection**: look for nodes with utilisation distributions near 1.0 — those
  are the constraints

---

## Data Model (Proposed)

```elm
-- Identifiers
type JobID   = JobID   Int
type NodeID  = NodeID  Int
type QueueID = QueueID Int

-- Time
type EventTime = EventTime Int   -- keep as-is, works well

-- Job priority
type Priority
    = Low
    | Normal
    | High
    | Critical    -- e.g. warship, ambulance, emergency packet

-- Service time distributions (node property; see "Service Time Distributions" section)
type ServiceTime
    = Exponential Float          -- mean = 1/rate
    | LogNormal Float Float      -- mu sigma; median = exp(mu)
    | Erlang Int Float           -- k phases at rate r
    | Deterministic Int          -- always exactly N ticks
    | Uniform Int Int            -- uniform in [lo, hi] ticks

-- Jobs
type alias Job =
    { id        : JobID
    , priority  : Priority
    , size      : Float                          -- scales service duration (1.0 = baseline)
    , label     : String
    , arrivedAt : EventTime
    , history   : List (EventTime, EventType)   -- for cycle-time tracking
    }

-- Queue ordering discipline
type QueueDiscipline
    = FIFO                  -- arrival order, ignores priority
    | PriorityFIFO          -- sorted by priority; ties broken by arrival order
    | LIFO                  -- stack (useful for some buffer models)

-- Queue overflow behaviour (applied after discipline ordering)
type QueueBehaviour = Block | DropFirst | DropLast | DropLowestPriority

type alias QueueState =
    { capacity   : Int
    , discipline : QueueDiscipline
    , behaviour  : QueueBehaviour
    , jobs       : List Job          -- always kept sorted by discipline
    }

-- Node kinds and their state
type NodeState
    = SourceNode  SourceState
    | WorkerNode  WorkerState
    | Dispatcher  DispatcherState
    | Interrupt                    -- no config; events pre-scheduled or triggered from UI
    | SinkNode    SinkState

type alias WorkerState =
    { activity    : WorkerActivity
    , serviceTime : ServiceTime     -- distribution for how long this node takes per job
    , signoff     : Maybe LockID    -- lock to acquire before releasing output
    , preemptive  : Bool
    }

type WorkerActivity
    = Idle
    | Busy JobID EventTime          -- job being processed, completion time
    | WaitingForSignoff JobID LockID -- service done; awaiting approver
    | WaitingForOutput JobID        -- signoff done but output queue(s) full
    | Preempted JobID EventTime     -- higher-priority job took over; remaining time saved
    | Paused (Maybe WorkerActivity) -- halted by boss; resumes previous activity

-- Topology (static)
type alias Topology =
    { nodeOutputs  : Dict NodeID  (List QueueID)
    , queueOutputs : Dict QueueID (List NodeID)
    }

-- Playback control (separate from the engine)
-- See "Scrubbing mode" in the Playback Layer section for full semantics.
type PlaybackMode
    = Stopped
    | Stepping                    -- advance one event per user click
    | Playing Float               -- N simulated time-units shown per real second
    | Scrubbing EventTime         -- display time driven by slider; sim already complete

-- Completed run — populated once the event queue drains
type alias CompletedRun =
    { snapshots        : Array SimState   -- checkpoint every snapshotInterval events
    , snapshotInterval : Int
    , finalState       : SimState
    }

-- Theme (swappable skin, no engine logic) — mirrors Theme2D above
type alias Theme =
    { defs           : Svg Msg
    , background     : Int -> Int -> Svg Msg
    , nodeView       : NodeID -> NodeState -> NodeMetrics -> Svg Msg
    , queueView      : QueueID -> QueueState -> QueueMetrics -> Svg Msg
    , jobView        : Job -> JobVisual -> Svg Msg
    , sparklineView  : NodeID -> NodeMetrics -> Svg Msg      -- Layer 2: timeline strip
    , vocab          : Vocabulary
    }

type alias Vocabulary =
    { job    : String   -- "customer", "ship", "packet", "story"
    , worker : String   -- "cashier", "dock worker", "core", "developer"
    , queue  : String   -- "queue", "berth", "buffer", "backlog"
    , boss   : String   -- "manager", "bosmang", "scheduler"
    }

-- Full model
type alias Model =
    { scenario     : ScenarioConfig     -- decoded from JSON; drives topology + initial state
    , topology     : Topology
    , simState     : SimState           -- live state during Playing/Stepping
    , completedRun : Maybe CompletedRun -- populated once simulation ends
    , playback     : PlaybackMode
    , camera       : Camera             -- isometric camera (Phase 5+); ignored in 2D
    , theme        : Theme
    }
```

---

## Scenario Configuration (JSON)

Each scenario is a single JSON file. Loading one fully defines the network
topology, the initial simulation parameters, the layout positions for the
visual editor, and which theme to apply. No Elm recompilation is needed to
add or change a scenario.

```jsonc
{
  "meta": {
    "id":    "belter-shipyard",
    "title": "Belter Shipyard — Tycho Station",
    "theme": "expanse",
    "seed":  42,
    "speed": 10          // simulated time-units per real second (default)
  },
  "nodes": [
    { "id": 1, "kind": "source",     "label": "Docking collar",    "x": 80,  "y": 200, "arrivalRate": 0.4, "priority": "normal" },
    { "id": 2, "kind": "worker",     "label": "Hull welder",        "x": 280, "y": 120, "serviceTime": { "kind": "log-normal", "mu": 2.0, "sigma": 0.5 }, "preemptive": true },
    { "id": 3, "kind": "worker",     "label": "Systems tech",       "x": 280, "y": 280, "serviceTime": { "kind": "log-normal", "mu": 1.8, "sigma": 0.4 }, "preemptive": false },
    { "id": 4, "kind": "dispatcher", "label": "Shift coordinator",  "x": 480, "y": 200, "rule": "shortest-queue", "dispatchTime": 0.5 },
    { "id": 5, "kind": "sink",       "label": "Airlock out",        "x": 680, "y": 200 },
    { "id": 6, "kind": "boss",       "label": "Bosmang",            "x": 200, "y": 400 }
  ],
  "queues": [
    { "id": 1, "label": "Berth queue",    "x": 180, "y": 200, "capacity": 4, "discipline": "priority-fifo",  "overflow": "drop-lowest-priority" },
    { "id": 2, "label": "Welding bay",    "x": 380, "y": 120, "capacity": 2, "discipline": "fifo",           "overflow": "block" },
    { "id": 3, "label": "Systems bay",    "x": 380, "y": 280, "capacity": 2, "discipline": "fifo",           "overflow": "block" },
    { "id": 4, "label": "Airlock queue",  "x": 580, "y": 200, "capacity": 3, "discipline": "priority-fifo",  "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "queue:1", "to": "node:3"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "node:3",  "to": "queue:3" },
    { "from": "queue:2", "to": "node:4"  },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "node:4",  "to": "queue:4" },
    { "from": "queue:4", "to": "node:5"  }
  ],
  "scheduledEvents": [
    { "at": 50,  "kind": "boss-meeting", "nodeId": 6, "duration": 15, "label": "Bosmang all-hands" },
    { "at": 120, "kind": "boss-meeting", "nodeId": 6, "duration": 10, "label": "Emergency drill" }
  ],
  "jobTypes": [
    { "priority": "critical", "label": "MCRN warship",      "weight": 0.05, "size": 3.0 },
    { "priority": "high",     "label": "Medivac freighter",  "weight": 0.15, "size": 1.5 },
    { "priority": "normal",   "label": "Civilian hauler",    "weight": 0.60, "size": 1.0 },
    { "priority": "low",      "label": "Derelict for parts", "weight": 0.20, "size": 0.6 }
  ]
}
```

### Decoding pipeline

```
JSON string
  → Json.Decode  →  ScenarioConfig   (Elm record, validated)
  → buildTopology  →  Topology
  → initSimState   →  SimState
  → resolveTheme   →  Theme           (looked up by meta.theme string)
  → Model
```

`ScenarioConfig` is the single source of truth. The topology and visual layout
are both derived from it, so they can never drift out of sync. If the JSON
fails to decode, a friendly error is shown instead of the simulation.

Scenarios can be:
- **Bundled** — shipped as Elm `flags` from `index.html` (a JSON literal in
  the page or fetched before Elm starts)
- **Loaded at runtime** — via `Http.get` from a `/scenarios/` folder, enabling
  a scenario picker without recompiling

---

## Theming (2D, Isometric, WebGL)

A theme is a pure mapping from simulation entities to visual representations.
The engine never knows a theme exists. Each renderer tier (flat 2D SVG,
rotatable isometric SVG, full WebGL) uses the same `SpriteSource` and
`Background` types but a different scene graph.

---

### Sprites and backgrounds — shared types

```elm
-- Where a visual comes from; used by all renderer tiers
type SpriteSource
    = VectorSymbol String        -- SVG <symbol> id defined in defs; stamped with <use>
    | RasterImage  String        -- URL to PNG/WebP; rendered via SVG <image> or WebGL texture
    | SpriteSheet                -- clip one frame from a larger sheet
        { url : String
        , x   : Int, y : Int     -- top-left of the clip rect (pixels)
        , w   : Int, h : Int
        }

-- Background of the whole canvas / scene
type Background
    = SolidColour  String                  -- CSS colour
    | SVGPattern   String                  -- <pattern> id defined in defs (2D only)
    | ImageBackground                      -- single image scaled to fill
        { url     : String
        , opacity : Float                  -- 0.0..1.0; tint over the image
        }
    | ParallaxBackground (List ParallaxLayer)

type alias ParallaxLayer =
    { url     : String
    , depth   : Float  -- 0.0 = screen-fixed; 1.0 = moves 1:1 with camera
    , opacity : Float
    , tileX   : Bool
    , tileY   : Bool
    }
```

`SpriteSource` values are passed to the render layer, which knows whether to
emit an SVG `<use>`, an SVG `<image>`, or a WebGL textured quad. The theme
never calls a renderer API directly — it only declares *what* to show.

No special asset-loading pipeline is needed in the browser: SVG `<image>` and
CSS `background-image` accept URLs directly, and the browser handles caching.
For WebGL textures the same URLs are loaded via `elm-explorations/webgl`.

---

### 2D (SVG) — Phase 3/4

Each theme is an Elm record of rendering functions:

```elm
type alias Theme2D =
    { background    : Background
    , defs          : Svg msg              -- SVG <defs>: symbols, patterns, filters
    , jobSprite     : Job -> SpriteSource  -- sprite for this job type/priority
    , nodeSprite    : NodeID -> NodeState -> SpriteSource
    , nodeView      : NodeID -> NodeState -> NodeMetrics -> Svg msg
    , queueView     : QueueID -> QueueState -> QueueMetrics -> Svg msg
    , jobView       : Job -> JobVisual -> Svg msg
    , sparklineView : NodeID -> NodeMetrics -> Svg msg
    , vocab         : Vocabulary
    }

type alias JobVisual =
    { x      : Float
    , y      : Float
    , scale  : Float          -- 1.0 in transit; smaller when packed in a queue
    , state  : JobVisualState
    }

type JobVisualState
    = InQueue    Int          -- slot index (0 = front)
    | InTransit  Float        -- 0.0 just left source → 1.0 arrived
    | AtWorker                -- being processed; theme may add a progress ring
    | AwaitingSignoff         -- worker blocked, approver en route
```

#### Sprites in practice

Jobs are themed silhouettes. Vector shapes are defined once as `<symbol>`
elements in `defs` and stamped with `<use>` — path data stays out of the
render loop and the browser caches the shapes. Raster sprites are placed with
`<image>` elements. A `SpriteSheet` clips a specific frame from a larger PNG.

| Theme | Job sprite | Variant per priority |
|---|---|---|
| `expanse` | Side-profile spaceship | Angular military hull (Critical) · medivac cross (High) · boxy hauler (Normal) · broken derelict (Low) |
| `supermarket` | Top-down shopping trolley | Overflowing cart (High) · standard cart (Normal) · basket only (Low) |
| `software-team` | Ticket / index card | Red border (Critical) · yellow (High) · white (Normal) · grey (Low) |
| `traffic` | Top-down car | Ambulance/police (Critical) · taxi (High) · sedan (Normal) · old banger (Low) |
| `cpu` | Labelled packet square | Colour-coded by priority |

Node sprites follow the same pattern: one `SpriteSource` per `(NodeID, NodeState)`
pair. A worker node shows an idle sprite, a busy sprite (with a progress ring
overlay), a blocked sprite, and a paused/dark sprite during a boss meeting.

#### Background in 2D

The background is rendered as the bottom layer of the SVG before any nodes or
jobs are drawn:

- `SolidColour` → a `<rect>` filling the canvas
- `SVGPattern` → a `<rect>` with `fill="url(#patternId)"`
- `ImageBackground` → `<image href="..." width="100%" height="100%">` with an
  optional semi-transparent `<rect>` overlay for the tint
- `ParallaxBackground` → multiple `<image>` layers; each layer's `x`/`y`
  offset is driven by the camera pan position multiplied by its `depth` factor

For the Expanse 2D theme: a dark station-interior photograph at low opacity
behind the node/queue grid, giving depth without obscuring the simulation.

#### Animated transit

```elm
-- Purely visual — lives in Model, not SimState
type alias AnimationState =
    { transitions : Dict JobID Transition }

type alias Transition =
    { from     : ( Float, Float )
    , to       : ( Float, Float )
    , progress : Float              -- 0.0 → 1.0, advanced each frame
    , easing   : Float -> Float     -- e.g. easeInOut
    }
```

On each `TickFrame` progress values advance by `dt * speed`. At high playback
speeds transitions are skipped (jobs teleport) to avoid visual chaos.
`Critical` jobs get a shorter transit time — urgency is visible in motion.

#### In the Expanse 2D theme

```
  ╔══════════════╗          ╔══════════════╗
  ║  Docking     ║  >>>🚀  ║  Hull        ║
  ║  collar      ║──🛸────►║  welder      ║
  ║  [Source]    ║  >>>💥  ║  [Worker]    ║
  ╚══════════════╝          ╚══════════════╝
         queue: [🚀🛸💥🛸]  (berth queue, 4 slots)
         🚀 = MCRN warship (Critical) — SpriteSheet frame
         🛸 = civilian hauler (Normal) — SpriteSheet frame
         💥 = derelict (Low) — SpriteSheet frame
```

Background: a wide station-interior image (`ImageBackground`, opacity 0.35).
Workers show a welding-spark animation while `Busy`; a blinking amber light
while `AwaitingSignoff`; go dark while `Paused` (bosmang meeting).

### Rotatable Isometric View — Phase 5 target

The isometric renderer is a **SVG-only upgrade** — no WebGL, no extra
dependencies. All scene objects get `(x, y, z)` world coordinates. On each
frame the view applies a rotation matrix and a fixed isometric projection, then
emits SVG. The engine and `SimState` are entirely unchanged.

#### The camera

```elm
type alias Camera =
    { spinAngle : Float   -- Y-axis rotation, user-controlled (radians, 0..2π)
    , tiltAngle : Float   -- isometric tilt from horizontal (default: pi/6 ≈ 30°)
    , scale     : Float   -- pixels per world unit
    , origin    : ( Float, Float )   -- screen centre
    }

defaultCamera : Camera
defaultCamera =
    { spinAngle = pi / 4   -- classic 45° isometric start angle
    , tiltAngle = pi / 6   -- 30° tilt
    , scale     = 48
    , origin    = ( 600, 300 )
    }
```

#### The projection pipeline

Every world point goes through three steps:

```
world (x, y, z)
  ──[1. rotateY(spinAngle)]──►  camera-space (x', y', z')
  ──[2. isometric project]───►  screen (sx, sy)
  ──[3. painter's sort]──────►  far objects drawn first (occluded by near)
```

```elm
project : Camera -> { x : Float, y : Float, z : Float } -> ( Float, Float )
project cam { x, y, z } =
    let
        -- 1. rotate around Y axis
        xr =  x * cos cam.spinAngle + z * sin cam.spinAngle
        zr = -x * sin cam.spinAngle + z * cos cam.spinAngle

        -- 2. isometric project (fixed tilt)
        sx = (xr - zr) * cos cam.tiltAngle * cam.scale
        sy = (-(xr + zr) * sin cam.tiltAngle - y) * cam.scale
    in
    ( cam.origin |> Tuple.first  |> (+) sx
    , cam.origin |> Tuple.second |> (+) sy
    )
```

Depth for painter's sort is `xr + zr` after rotation — the larger this value,
the further from the viewer, so objects are drawn farthest-first.

#### Scene objects

Everything in the scene is a `SceneObject`:

```elm
type alias SceneObject msg =
    { pos     : { x : Float, y : Float, z : Float }
    , height  : Float          -- vertical extent (used to build box faces)
    , shape   : SceneShape msg
    , sortKey : Float          -- depth after rotation; computed each frame
    }

type SceneShape msg
    = Box               BoxFaces       -- 3 programmatic faces: top, left, right
    | FlatTile          { w : Float, d : Float }  -- floor quad (rhombus)
    | BillboardSprite   SpriteSource   -- always faces camera; projected to screen pos
    | DirectionalSprite                -- sprite sheet; frame chosen by spinAngle
        { source       : SpriteSource
        , directions   : Int           -- how many frames (4 or 8 is standard)
        }
    | Path3D            (List { x : Float, y : Float, z : Float })  -- edge connector
```

A `Box` renders three shaded faces. `BillboardSprite` is projected to a screen
point and rendered as a flat image always facing the viewer — good for people,
workers, small decorative objects. `DirectionalSprite` picks a frame from a
sprite sheet based on the current `spinAngle`, giving the impression the object
has volume and orientation as the scene rotates (classic isometric-game look).

**When to use each shape:**

| Scene element | Recommended shape |
|---|---|
| Nodes (worker bays, stations) | `Box` — programmatic, shading is automatic |
| Floor tiles | `FlatTile` |
| Queue slots / platforms | `Box` (low height) |
| Jobs in transit or in queue | `DirectionalSprite` (8 frames for ships/vehicles) or `BillboardSprite` (tickets, packets) |
| People / dock workers | `BillboardSprite` |
| Edge connectors | `Path3D` |

#### Sprites in the isometric view

**`DirectionalSprite` frame selection:**

The sprite sheet has `directions` equally spaced frames (typically 8, covering
360°). The visible frame index is:

```elm
directionFrame : Int -> Float -> Int
directionFrame directions spinAngle =
    let
        normalized = modBy directions (round (spinAngle / (2 * pi) * toFloat directions))
    in
    normalized
```

For an 8-direction ship sprite sheet, this picks the frame that shows the ship
broadside-on, bow-forward, stern-forward, etc. as the camera rotates. The
sprite sheet URL and clip rects live in `SpriteSource.SpriteSheet`.

**`BillboardSprite`** is simpler: the sprite is always drawn upright at its
projected screen position, scaled by `cam.scale * job.size`. It can have
animation frames driven by a per-job timer (e.g. a blinking light, an
exhaust glow).

#### Background in isometric

The background is a `ParallaxBackground` with two or three layers:

1. **Sky/space layer** (`depth = 0.0`) — a static space or environment image
   filling the canvas behind everything
2. **Distant environment** (`depth = 0.2`) — a faint station structure or
   cityscape that shifts slightly as the camera spins, giving depth
3. **Floor environment** (`depth = 1.0`) — moves fully with the camera; used
   for a tiled ground texture that lines up with the `FlatTile` floor objects

As `spinAngle` changes, each layer's `x` offset shifts by `depth * spinAngle *
parallaxScale`. This gives a convincing sense of a three-dimensional space even
though everything is still SVG.

#### Scene layout in the scenario JSON

Nodes and queues already have `x` and `y` in the flat 2D layout. The isometric
scene adds `z` and `h` (height):

```jsonc
"nodes": [
  { "id": 2, "label": "Hull welder", "x": 4, "y": 0, "z": 2, "h": 1.5, ... }
],
"queues": [
  { "id": 1, "label": "Berth queue", "x": 2, "y": 0, "z": 2, "h": 0.3, ... }
]
```

`y` is the vertical axis (height above floor). Nodes and queues sit on the
floor (`y = 0`). Jobs animate upward slightly while being processed.
The `h` field gives the visual box height — taller for important/large nodes.

2D and isometric renderers share the same `x`/`z` layout coordinates.
The 2D renderer simply ignores `z` and `h`.

#### Job animation in isometric

Jobs are small cubes that move along edges. Their world position is
interpolated between source and destination during transit. In queue slots they
are stacked or arranged in a row along the queue's orientation axis. While being
processed at a worker they hover slightly above the node surface (`y += 0.2`
with a gentle bob animation).

Priority is expressed visually: `Critical` jobs are larger (`size * 1.2`),
`Low` jobs are smaller. The theme supplies the top-face colour or sprite.

#### User controls

| Gesture | Effect |
|---|---|
| Drag horizontally | Adjust `spinAngle` (rotate around Y axis) |
| Drag vertically | Adjust `tiltAngle` (zoom from top-down to oblique) |
| Scroll / pinch | Adjust `scale` |
| Double-click | Reset camera to `defaultCamera` |

Controls are wired via `Browser.Events.onMouseMove` / `onMouseDown` with a
`Dragging Bool` flag in the UI model. The camera lives in `Model`, not
`SimState`, so resetting the simulation never moves the camera.

#### In the Expanse isometric theme

Background: three parallax layers — static deep-space starfield (depth 0.0),
faint asteroid/station silhouettes (depth 0.2), hex-panel floor texture
matching the `FlatTile` grid (depth 1.0).

Floor: `FlatTile` shapes with a hex-panel PNG texture, giving the station
deck a gritty industrial look.

Nodes: `Box` shapes with corrugated-metal shading on side faces; an animated
welding-spark overlay (SVG filter) while `Busy`; amber beacon while
`AwaitingSignoff`; dark and silent while `Paused`.

Ships (jobs): `DirectionalSprite` with an 8-direction sprite sheet. Four ship
types (one per priority), each with 8 angle frames = 32 sprites total per
sheet. Ships glow faintly while moving, grow dim at low priority, blaze with
running lights at `Critical`.

Workers / bosmang: `BillboardSprite` with idle / working / gesturing frames.

The bosmang's office is a taller `Box` in the corner of the scene; a red
rotating beacon activates during a meeting.

#### Relationship to the full WebGL upgrade (Phase 6)

The isometric renderer and the WebGL renderer share the same:
- Scene layout data (`x, y, z, h` per node/queue in the JSON)
- `Camera` record (spin, tilt, scale, origin)

Migrating a theme from isometric SVG to WebGL means replacing `SceneShape`
with 3D mesh objects and the SVG projection with a proper MVP matrix.
The engine, SimState, and scenario JSON all stay identical.

---

### WebGL 3D — Phase 6

In Phase 6 jobs, nodes, and queues are **real 3D objects** with geometry,
materials, and lighting — not sprites. The SVG scene graph is replaced with
a `WebGL.toHtml` call; everything else (engine, SimState, Camera, scenario
JSON) stays identical.

```elm
-- A 3D mesh asset
type alias Mesh3D =
    { vertices  : List Vec3
    , normals   : List Vec3
    , uvCoords  : List Vec2
    , faces     : List ( Int, Int, Int )   -- triangle indices
    , material  : Material3D
    }

type alias Material3D =
    { albedo    : String        -- URL to diffuse texture (or CSS colour for solid)
    , normal    : Maybe String  -- normal map URL
    , roughness : Float         -- 0.0 = mirror, 1.0 = fully diffuse
    , metalness : Float         -- 0.0 = plastic, 1.0 = metal
    }

-- Theme3D replaces SceneShape with mesh references
type alias Theme3D =
    { background  : Background       -- becomes a skybox or environment map
    , jobMesh     : Job -> Mesh3D
    , nodeMesh    : NodeID -> NodeState -> Mesh3D
    , queueMesh   : QueueID -> QueueState -> Mesh3D
    , lighting    : List Light3D
    , vocab       : Vocabulary
    }

type Light3D
    = DirectionalLight { direction : Vec3, colour : Vec3, intensity : Float }
    | AmbientLight     { colour : Vec3, intensity : Float }
    | PointLight       { position : Vec3, colour : Vec3, range : Float }
```

`Background` in 3D becomes a **skybox** (six-face cubemap) or an **HDRI
environment map** that also drives image-based lighting on surfaces.

#### In the Expanse 3D theme

- Ships are low-poly OBJ meshes with diffuse + normal maps; running lights are
  `PointLight` objects parented to each ship, moving with it
- Station floor: tiled geometry with a worn-metal PBR material
- Workers: rigged character meshes with idle/working/gesturing animations
  (skeletal animation driven by `WorkerActivity` state)
- The bosmang meeting: a station-wide red-alert point light pulses across all
  surfaces; workers' meshes switch to a "standing" idle pose
- Particle systems for welding sparks and thruster exhaust (modelled as
  `PointLight` + billboard quads, using `elm-explorations/webgl` instanced rendering)

---

## elm-presentation Integration

`elm-presentation` is a separate Elm application for slide-based presentations.
elm-des scenarios should be embeddable as **live, running slides** — the
simulation keeps ticking while the presenter focuses on that slide.

### Integration strategy: elm-des as a library

elm-des exposes a clean component interface per scenario:

```elm
-- Des.Scenario public API
init         : ScenarioConfig -> Seed -> (Model, Cmd Msg)
update       : Msg -> Model -> (Model, Cmd Msg)
view         : Model -> Html Msg
subscriptions: Model -> Sub Msg
```

elm-presentation imports `Des.Scenario` and holds one `Model` per scenario
slide in its own model:

```elm
-- inside elm-presentation
type alias PresentationModel =
    { slides     : Array Slide
    , current    : Int
    , scenarios  : Dict SlideId Des.Scenario.Model   -- all kept alive
    }
```

When a slide is focused its scenario's `view` fills the slide area. When the
presenter moves to a different slide, the scenario's `subscriptions` can
optionally be paused (`Paused` playback mode) or left running — presenter's
choice, controlled by the slide definition.

### Scenario slide definition (in elm-presentation's JSON)

```jsonc
{
  "kind":     "des-scenario",
  "scenario": "belter-shipyard",   // matches meta.id in the scenario JSON
  "speed":    5,                   // override meta.speed for this slide
  "playback": "playing"            // "paused" | "stepping" | "playing"
}
```

### Communication between presenter and scenario

elm-presentation can send `Des.Scenario.Msg` values to control playback
(pause, step, change speed) without knowing the simulation internals. This
maps neatly onto Elm's `Html.map` / `Cmd.map` component pattern.

---

## Implementation Phases

### Testing Policy

Every module ships with a corresponding test file. Tests are the executable
specification — if it isn't tested it isn't defined.

| Module | What to test |
|---|---|
| `Queue` | enqueue/dequeue for all overflow behaviours and disciplines; boundary at capacity=1 and capacity=max |
| `Job` | priority ordering; `comparePriority` totality |
| `Engine` | single-step transitions for each event type; Source→Worker→Sink end-to-end; blocking and unblocking; sign-off flow |
| `Topology` | valid and invalid graphs (disconnected node, missing input queue) |
| `Lock` | capacity=1 and capacity=N; waiter queue ordering |
| `Metrics` | utilisation of a known busy/idle sequence; cycle time from a hand-crafted event log; queue length history; scrub to mid-run matches hand-computed state |
| `ServiceTime` | each variant produces durations in expected range; `size` scaling; LogNormal samples are always positive |
| `Isometric` | `project` round-trips at known angles; `directionFrame` selects correct frame for 4- and 8-direction sheets; painter sort produces correct depth order for a known set of objects |

Tests use `elm-explorations/test` with `fuzz` tests for priority ordering and
queue invariants (the queue always stays ≤ capacity; discipline order is
maintained after every put).

### Phase 1 — Solid Core ✅ done (commit e90cbb3)

Goal: a working, correctly simulating engine with a plain-text / table UI.

- [x] `Id.elm` — shared ID types (JobID, NodeID, QueueID, LockID)
- [x] `Job.elm` — Job, Priority, comparePriority
- [x] `Queue.elm` — rewrite with Discipline, Overflow, EnqueueResult
- [x] `Node.elm` — NodeKind, NodeState, WorkerActivity
- [x] `Lock.elm` — Lock, LockState
- [x] `Event.elm` — full EventType union per plan
- [x] `Topology.elm` — nodeInput, nodeOutputs, queueOutputs
- [x] `SimState.elm` — SimState with seed, eventQueue, eventLog, job store
- [x] `Engine.elm` — processNextEvent, advanceUntil, drainAll; Source, Worker, Sink handlers
- [x] `Main.elm` — Browser.element, Step / Run-to-end / Reset controls, event log view
- [x] 31 tests passing: TestQueue, TestJob, TestEngine (end-to-end Source→Worker→Sink)

**What Phase 1 does not yet include** (deferred to later phases):
- Playback speed slider / `Time.every` animation loop (Phase 2+)
- Dispatcher and Interrupt nodes (Phase 3)
- JSON scenario loading (Phase 3)
- Flat 2D SVG visualisation and themed job shapes (Phase 3/4)
- Rotatable isometric view (Phase 5)
- Full WebGL renderer (Phase 6)

### Phase 2 — Service Time Distributions + Metrics + Ensemble Runner ✅ done

- [x] `ServiceTime.elm` — `Exponential | LogNormal | Erlang | Deterministic | Uniform`
- [x] `size : Float` field on `Job` (default `1.0`); scales actual service duration
- [x] Engine `startService` samples from `ServiceTime` and multiplies by `job.size`
- [x] Box-Muller transform helper for `LogNormal` sampling
- [x] `drainAll` bounded to 100 000 events (Source nodes create infinite event chains)
- [x] Animated playback via `Browser.Events.onAnimationFrame`; speed buttons ×1…Max
- [x] `Metrics.elm` — single-pass event-log scan → `SystemMetrics` (throughput, cycle times,
      utilisation, queue avg length, drop count)
- [x] `Ensemble.elm` — `run N replicas` → `EnsembleStats` with `Distribution` per metric
      (mean, stdDev, p05, p50, p95, min, max)
- [x] Ensemble UI panel in `Main.elm`: replica count + duration inputs, results tables
- [x] 65 tests passing: TestQueue, TestJob, TestEngine, TestServiceTime, TestMetrics, TestEnsemble

### Phase 3 — 2D Visual Renderer + Node Types + Topology Presets ✅ largely done

**Engine additions:**
- [x] `Dispatcher` node — `ShortestQueue` routing (routes to least-loaded output queue);
      `RoundRobin` implemented and selectable via UI; `RandomChoice` stub present
- [x] `Interrupt` node — fires `InterruptStarted` / `InterruptEnded`; per-worker `halted : Bool`
      in `WorkerConfig` replaces the former global `SimState.interruptActive` flag; `onInterruptStarted`
      fans out to all Workers and logs `WorkerHalted NodeID`; `onInterruptResumed` clears halted and
      wakes idle workers, logging `WorkerResumed NodeID`
- [x] `SimState.isInterruptActive` — derived helper (any Worker cfg.halted == True); replaces
      direct field access
- [x] `Engine.wakeConsumers` guards Workers against starting new jobs while `cfg.halted`
- [x] Preemptive scheduling — `ServicePreempted NodeID JobID` event; `tryPreempt` in engine;
      stale `ServiceComplete` guard; all presets use `preemptive = True` on workers
- [x] `Signoff / Lock` exercised in `TwoParallel` — Worker B requires inspector sign-off
      (capacity=1 lock, `Deterministic 5` ticks); purple `Signoff` state visible on canvas

**2D visual renderer:**
- [x] SVG canvas with three hardcoded preset layouts (not yet driven by JSON/Theme2D)
- [x] Animated job transit dots — `JobAnim` tracks current and target canvas position;
      dots move at 400 SVG-units/sec in real time, cleared at Max speed
- [x] Layer 1 inline indicators: utilisation bar on Worker nodes (per-node, not hardcoded),
      fill-level bar + slot dots on queues, drop-count badge, priority-coloured job dots,
      inspector lock badge below Worker B showing `free` / `busy` / `+N wait` state
- [x] Layer 2 sparklines: busy/idle strip per Worker, step-function queue-length chart
- [x] Layer 3 histogram: cycle-time distribution with p50 (green) and p95 (orange) markers
- [x] `Metrics.computeTimelines` — single-pass to produce `BusySegment` / `QueueStep` lists
- [x] `CompletedRun` snapshots — checkpoint every 100 events during `buildCheckpoints`
- [x] Time-travel scrubber — range slider; replays from nearest checkpoint via `Engine.advanceUntil`

**Scenario system:**
- [x] `TopologyPreset` — `SingleWorker` (M/M/1) | `TwoParallel` (M/M/2) | `ThreePipeline`;
      dropdown selector in the scenario panel
- [x] Scenario parameter panel — arrival rate, service-time distribution + params, queue
      capacity, % high-priority, dispatch rule (ShortestQueue / RoundRobin for TwoParallel)
- [x] `Interrupt` events pre-scheduled at t=150–170 and t=350–370; interactive "Interrupt"
      button in playback controls for manual one-shot interrupts
- [x] Ensemble runner uses the currently selected preset and parameters
- [x] 95 tests: TestQueue, TestJob, TestEngine (Dispatcher + Interrupt + preemption + RandomChoice),
      TestServiceTime, TestMetrics (interrupt-aware utilisation, JobMetrics), TestEnsemble,
      TestScenarioConfig (decode + toTopologyAndState)

**Still pending from Phase 3:**
- [x] `ScenarioConfig` Elm type + `Json.Decode` pipeline — `ScenarioConfig.elm` decodes the
      full JSON schema (meta, nodes, queues, edges, locks, scheduledEvents) and
      `toTopologyAndState` builds `(Topology, SimState)` from a decoded config;
      10 tests in `TestScenarioConfig.elm`
- [x] `Theme2D` type — `Theme.elm` defines `SpriteSource`, `Background`, `ParallaxLayer`,
      `JobVisual`, `JobVisualState`, `Vocabulary`, and `Theme2D msg`; canvas still
      hard-codes shapes/colours (a full default theme is Phase 4)
- [x] `Job.history : List (EventTime, EventType)` — stamped at 6 transitions (source arrival,
      ServiceStarted, ServiceComplete, SignoffRequested, SignoffComplete, sink arrival); store copy
      used in `tryPullFromQueue` so history survives queue residence; completed jobs move to
      `SimState.completedJobs` (replacing `removeJob` at Sink)
- [x] `JobMetrics` — cycleTime, serviceTime, signoffTime, waitTime computed from each completed
      job's history via `computeWindowSum`; exposed in `SystemMetrics.jobs`
- [x] Metrics: `haltedTicks` per worker tracked from `WorkerHalted`/`WorkerResumed` events;
      utilisation denominator is `totalTicks − haltedTicks[nid]` so halted windows don't deflate utilisation
- [x] `RandomChoice` routing in `Dispatcher` — seeds `Random.int 0 (n-1)`, threads updated seed
      back through `state.seed` before `tryQueues`

### Phase 4 — Themed Scenarios + elm-presentation Bridge

Each theme provides:
- Visual skin (node shapes, colours, labels, background)
- Vocabulary (jobs called "customers", "packets", "stories", …)
- Preset topology JSON (e.g. 3-cashier supermarket, 4-stage pipeline)

| Theme | Vocabulary | Notable mechanic |
|---|---|---|
| Supermarket | Customers, cashiers, self-checkout | Rush-hour arrival bursts |
| CPU / Bus | Packets, cores, memory bus | Back-pressure / blocking |
| Street traffic | Vehicles, intersections, lanes | Traffic-light boss node |
| Software team | Stories, developers, code review | PR review as dispatcher |
| Belter shipyard *(The Expanse)* | Welding jobs, dock workers, airlocks | Bosmang all-hands interruption |

**Belter shipyard notes:**

The setting is a Belter asteroid mining station (think Tycho, Ceres, or Pallas).
Ships come in for repair and refit; dock workers process jobs through a series of
stages — hull integrity checks, welding, systems refit, and pressure testing
before the ship is cleared through the airlock back into the void.

| Simulation concept | Belter flavour |
|---|---|
| Source node | Ships arriving at the docking collar |
| Worker node | Dock worker (e.g. "Welder", "Systems tech") |
| Dispatcher node | Shift coordinator routing jobs to available workers |
| Queue | Work queue at each station; also the airlock holding area |
| Sink node | Ship cleared and departing |
| Boss node | **Bosmang** — calls an unscheduled all-hands ("*Kang da pensa, inyalowda!*"); all dock workers down tools for the duration |
| Job | A repair/refit order for one ship |

The bosmang interruption is a natural showcase for the Boss node mechanic:
utilisation drops to zero, queues back up, and cycle time spikes — exactly the
kind of effect the simulation is meant to make visible.

Theming is purely cosmetic — the engine does not change.

- [x] `SpriteSource` and `Background` types in `Theme.elm` (done in Phase 3)
- [~] `expanse` theme (flat 2D): **colour skin done** — `Des.Scenario.viewCanvas` reads
      `config.meta.theme` and threads it through `svgEdges` / `svgQueues` / `svgNodes` /
      `svgWorker` / `svgDispatcher` / `svgInterruptBadge` / `svgCircle`. The `expanse`
      theme paints a near-black canvas (`#0d1117`), steel-blue edges, dark-navy queues with
      teal fill, steel/orange/dark-red worker states, amber dispatcher, dark-teal source,
      dark-purple sink, and an interrupt badge that shows the node label uppercased + ⚡ when
      active. Still pending: ship sprite sheet (4 priorities × frames), station-interior
      background image, hex-panel SVG pattern for queue slots.
- [x] `belterShipyard` scenario in `src/Scenarios.elm` + dropdown entry in `Demo.elm` —
      **redesigned as a ship-docking station** (the natural fit for the limited-resource story):
      Arrivals (source) → Holding Pattern (priority-fifo, cap 8) → Traffic Control (dispatcher,
      shortest-queue) → Bay A/B/C (cap-1 approach lanes) → Dock A/B/C (three identical preemptive
      worker docks — the *limited number of docks*) → Outbound (cap 6) → Departure (sink). When all
      docks are occupied the dispatcher blocks and the Holding Pattern backs up, modelling ships
      waiting for a free dock; Traffic Control then assigns each waiting ship to a free bay. Critical
      warships sort to the front of Holding (priority-fifo) and can preempt a busy dock. Two scheduled
      Bosmang all-hands interrupts at t=200 (35 ticks) and t=500 (25 ticks). `theme: "expanse"`.
      Sign-off lock dropped (story is dock-occupancy, not inspection).
- [ ] `supermarket` theme (flat 2D): trolley sprite sheet, supermarket background
- [ ] `software-team` theme (flat 2D): ticket sprites, office background
- [x] elm-presentation integration: `Des.Scenario` component API in `src/Des/Scenario.elm` —
      `init : ScenarioConfig -> (Model, Cmd Msg)`, `update`, `view`, `subscriptions`;
      generic SVG canvas driven by config `x`/`y` positions (no hardcoded preset layouts);
      playback controls + scrubber embedded in `view`; 11 tests in `TestDesScenario.elm`
- [x] `z` and `h` layout fields added to `ScenarioConfig.NodeSpec` and `QueueSpec`
      (defaults z=0.0, h=1.0 for nodes / h=0.3 for queues); Phase 5 isometric renderer
      can read them without a config schema change
- [x] Bundled scenario JSON strings in `src/Scenarios.elm` — `singleWorker`, `twoParallel`,
      `threePipeline`; same topologies as the legacy hardcoded presets, now expressed as
      `ScenarioConfig` JSON usable via `ScenarioConfig.decode` or browser flags
- [x] 106 tests passing

### Phase 5 — Rotatable Isometric Renderer

- [x] `Camera` type and `project` function (Y-axis rotation + isometric projection) — `Camera.elm`
- [x] `SceneObject` / `SceneShape` types (`Box`, `FlatTile`, `BillboardSprite`, `DirectionalSprite`, `Path3D`, `RawSvg`) — `SceneObject.elm`
- [x] Painter's-algorithm depth sort (`sortByDepth` via `Camera.depthOf`, recomputed each frame) —
      covered by `TestSceneObject` (farthest-first ordering, height-independence, stability under a
      full 2π spin); `Camera.project`/`depthOf` covered by `TestCamera`. 121 tests passing.
- [x] `Box` face rendering: **all four side walls + top, depth-sorted farthest-first** so the
      box stays solid at any `spinAngle` (see "Box convention" below). x-walls use `leftColour`,
      z-walls use `rightColour`, top uses `topColour`.
- [x] `FlatTile` floor: single thick `Box` slab + flat checker tiles on top (`floorSlab` +
      `floorTiles`), rendered in ordered passes so tiles always sit on the slab surface.
      Theme-aware colours (near-black navy for `expanse`, slate for plain). PNG-textured
      tiles still pending.
- [x] `BillboardSprite`: handles all three `SpriteSource` variants (`VectorSymbol` → `<use>`,
      `RasterImage` → `<image>`, `SpriteSheet` → nested `<svg viewBox>` clip), scaled by `cam.scale`.
      Not yet exercised by a theme (no sprite assets bundled).
- [x] `DirectionalSprite`: frame index chosen from `cam.spinAngle` (`modBy directions`), frames
      laid out horizontally in the sheet. Not yet exercised by a theme.
- [x] `ParallaxBackground` for isometric scenes: `IsoRenderer.viewStarfield` — 3 deterministic
      depth layers (LCG positions) scrolling at 4 % / 10 % / 20 % of canvas width per camera
      revolution, wrapping seamlessly. Rendered behind the scene in `Des.Scenario.viewCanvas`.
- [x] Camera drag controls: horizontal drag → `spinAngle`, vertical drag → `tiltAngle`, scroll → `scale`
      (`DragStart/DragMove/DragEnd/WheelZoom`, global mouse subs while dragging, `preventDefaultOn "wheel"`)
- [x] `z` and `h` fields read by iso renderer; 2D renderer ignores them
- [x] Jobs animate along edges: dots project through the camera, cast a soft floor shadow ellipse,
      and use differentiated flight heights (`transitY`): queue-endpoint legs skim at `q.h / 2`;
      node-to-node legs arc to `arcY`. Ships in queue slots park at tube centre Y. Edge lines and
      ship paths agree (both straight for queue legs, arc for node legs). Original "sample along
      Path3D arc geometry" approach was superseded by the per-segment height rule, which is simpler
      and visually cleaner.
- [x] Queue job cubes arranged in a row along the platform's x-axis (individual priority-coloured
      cubes, not slot circles); centred per 0.4-wide cell under the center convention. Each
      capacity slot also renders a recessed dark **socket** (`slotSockets`), so empty capacity is
      visible at a glance (a "3/6 full" buffer reads without the label) — informed by Simul8's
      queue-visualisation conventions (configurable item gap; gauge fill at a glance). Filled
      slots seat a bright cube on top of the socket.
- [~] `expanse` isometric theme: **fully vector-based; all structural features done.**
      Transparent tube queues; ships pile up in slots; flight height matches tube level for queue
      legs and arcs for node legs; ships and mini-ships scale with zoom; sphere activity bubbles;
      per-priority hull silhouettes; per-node station dressing (hex bay, tripod TC, gate arches);
      utilisation bars, drop flashes, capacity-pressure overlay, welding sparks, bosmang alert
      banner, HUD legend. **Still pending (needs binary assets):** raster hex-panel floor texture,
      8-direction ship sprite sheet (32 frames), station background image, worker billboards.
      Jobs render as proper **ships** (`shipMarker`: hull + swept wings + cockpit + pulsing SMIL
      engine) that bank to their travel heading and **pull up to a berth port** when docked
      (`nearestDock` offsets them to the dock's −x approach face and noses them in). Nodes get
      **station dressing** (`expanseDecor`):
      docks gain docking-clamp arms + a guidance light, Traffic Control a beacon antenna, and
      Arrivals/Departure become jump-gate arches. The all-hands banner pulses (`smilPulse`). Still
      pending (needs binary assets): raster hex-panel floor texture, 8-direction ship sprite sheet
      (32 frames), station background image, worker billboards. (Web research: classic dimetric 2:1 /
      26.565° vs our true-iso 30° tilt; 8-direction sprite sheets are the standard for ships.)
- [x] Camera reset on double-click (`ResetCamera`); camera state lives in `Des.Scenario.Model`, never in `SimState`
- [x] **State-reactive iso nodes**: `nodeToObjects` now takes the live `Maybe NodeState`. During a
      bosmang all-hands the node box renders dark/lifeless (`isPaused`), and every active node grows a
      small corner **beacon mast** whose colour signals state (`beaconColour`: busy=amber, blocked=red,
      signoff=purple, preempted=orange, paused=deep-red alert). Makes the interrupt unmistakable in 3D,
      mirroring the flat-2D state colours.
- [x] **Interrupt alert banner**: `IsoRenderer.viewAlert` draws a red "⚡ BOSMANG ALL-HANDS —
      WORKERS DOWN TOOLS ⚡" banner across the top of the iso canvas while `SimState.isInterruptActive`,
      drawn over the scene. Showcases the boss-node mechanic the plan calls out as the primary demo beat.
- [x] **Dock landing pads**: worker (dock) nodes render a `FlatTile` landing pad that reads free
      (green) when `Idle` vs occupied (amber) otherwise / dim during a meeting — makes "wait until a
      dock is free" legible at a glance, supporting the redesigned docking scenario.

**Box / coordinate convention (Phase 5 cleanup).** Originally `renderBox` treated `pos` as the
bottom-left-front *corner* and grew +w/+d from it, while edges (`resolveEndpoint`) and job dots
used `spec.x/48` as the *centre*. This caused two visible bugs: (1) edges and dots were offset by
(w/2, d/2) from each box, and (2) only three fixed faces were drawn, so spinning the camera
revealed see-through boxes. Both are fixed by a single convention: **`pos` is the centre of the
footprint at floor level**; `renderBox` spans ±w/2 in x, ±d/2 in z, rises `height` in y, and draws
all four walls depth-sorted + top. `renderFlatTile` matches. Node/queue labels dropped their old
`+0.5` / `+barW/2` offsets accordingly. Belter node heights were also flattened (was 1.0–2.5, now
1.0–1.4) so the skyline reads calmly.

**Known iso limitations (future polish):**
- [x] Edges now sample their quadratic arc into 10 short segments (`edgeToObjects` →
  `arcSamples`/`segmentPairs`), each emitted as its own SceneObject positioned at the segment
  midpoint, so the painter's-algorithm depth sort interleaves edge segments with the boxes they
  pass in front of / behind instead of sorting a whole edge by one endpoint. (Also renders a
  smoother curve.)
- [x] Node utilisation bar is now a left-anchored gauge: the fill grows rightward from the node's
  left edge (`pos.x - nodeW/2`), reading as a 0→100% bar rather than a centre-anchored slab.
- [x] Job transit now follows the quadratic Bézier arc height: `JobAnim` tracks `segYFrom`,
  `segYTo`, `segDist` per segment; `jobPositions` computes arc progress `t` and lifts the ship
  to `max(segYFrom, segYTo) + 0.2` at the midpoint, matching the drawn connector arc. Waypoints
  are now 3-tuples `(pixelX, pixelZ, worldY)`.
- [x] Shadow dot now projects from `baseX/baseZ` (the ship's true ground position) rather than
  `renderPos` (which is dock-snapped); shadow no longer drifts when a ship enters a berth.
- [x] Thruster exhaust trail: 3 fading dots behind ships in open transit (expanse
  theme only, suppressed on dock approach); dots scale with `priorityScale`, colored
  cyan (normal) or orange-red (critical) to match the engine glow.
- [x] Welding sparks on busy dock nodes (expanse theme): 5 SMIL-animated amber dots
  scattered above the node surface with prime-ish independent pulse durations (0.5–0.9 s)
  so they flicker asynchronously, making "ship being serviced" unmistakable at a glance.
- [x] In-transit approach vectors (expanse theme): faint dashed priority-coloured line from
  each ship to its next waypoint while in open transit, making the dispatcher's routing
  decision visually clear before the ship arrives. Suppressed when docked or trivially close.
- [x] Queue drop flash (expanse + plain): when a `JobDropped` event fires, the queue platform
  shows a red overlay that fades from 55% → 0% opacity over 0.6 s. Detected from `newEventsChron`
  in the `Tick` handler; `dropFlash : Dict Int Float` decays each frame in the model.
- [x] Per-priority hull shapes: each priority gets a distinct ship silhouette — Critical: swept-wing
  warship with 3-engine stern cluster; High: wide medivac body with twin engines; Normal: reference
  hauler (unchanged); Low: stubby shuttle with single centre engine. Ships now read by outline alone.
- [x] Queue capacity-pressure overlay: amber tint at ≥75% full, red at 100%, fading in linearly
  over the 75–100% range. Purely renderer-side from current queue state; sits below ships and above
  the drop flash so both signals are readable at once.
- [x] Gate-arch arrival/departure flash: `nodeFlash : Dict Int Float` in model; teal ring on
  Arrivals gate when a ship spawns (`JobArrived` at source), purple ring on Departure gate when
  one clears (`JobArrived` at sink). 0.5 s decay, 28 px screen-space stroke ring.
- [x] Ship size now encodes priority: `priorityScale` maps Low→0.82×, Normal→1.0×,
  High→1.18×, Critical→1.38×. `shipMarker` refactored to relative coords + a
  `translate + rotate + scale` transform; shadow ellipse rx/ry scale to match.
- [x] Expanse queue platforms now have hex-panel deck plating: an SVG `<pattern>` (`hex-queue`,
  pointy-top hexagons s=5, `patternUnits=userSpaceOnUse`) is injected via `hexQueueDefs` and
  referenced as `topColour` on the platform box, so the top face shows the texture without
  any extra scene objects or z-fighting.
- [x] Major iso visual redesign — invisible node boxes + station structures: all non-Interrupt
  node box faces set to `fill="none" stroke="none"` so only the theme decor is visible.
  Worker dock nodes: hex bay (5 of 6 pillars, approach gap at −x, hexFloorRing, hexRim, guidance
  light). Dispatcher: tripod legs + amber hex ring + compact head + mast + beacon. Source/Sink:
  hex ground ring + gate arch pylons. Queue: transparent rgba tube (8 `Path3D` wireframe edges)
  with mini ship SVGs inside at slot positions. Edges: curved arcs for node→queue / queue→node,
  straight for node→node.
- [x] Sphere activity rings: `sphereBubble` helper layers outer glow + interior tint + rim ring +
  inner ring + specular dot + glare streak; used for both `preemptRings` and `nodeGlows` so
  active nodes pulse with a translucent sphere instead of a flat ring.
- [x] Ships pile up in queue slots: `queueSlots : Dict Int { slotX, tubeY, tubeZ }` pre-computed
  each frame by grouping non-transit jobs at each queue position and sorting by job ID; each ship
  snaps to `leftEdge + (slot + 0.5) × 0.4` in X and `q.h / 2` in Y (tube centre); ground shadow
  suppressed inside the tube; ships face downstream (toward +X).
- [x] Flight height differentiates queue vs. node transit: `transitY` checks both `job.x/y` and
  `job.tx/ty` against queue positions; if either endpoint is a queue the ship skims at `q.h / 2`
  (inside the tube) instead of the high `arcY` arc. Pure node-to-node hops keep the full arc.
- [x] Edge line routing matches ship flight: queue-involving edges use `straightSamples` (flat,
  matching the ship skim height); node-to-node edges keep the quadratic `arcSamples` arc. The
  two visualisations — drawn connector and animated ship — agree at every segment.
- [x] Ships and queue mini-ships scale with camera zoom: `cam.scale` threaded into
  `IsoTheme.jobMarker` (new fourth `Float` argument) and `SceneObject.RawSvg` (signature changed
  from `(Float, Float) → Svg msg` to `(Float, Float) → Float → Svg msg`); both `shipMarker` and
  `miniShipSvg` multiply their base scale by `camScale / 48.0`, keeping the default size at the
  default zoom and doubling at 2× zoom. Plain theme dot radius also scales.

### Phase 6 — WebGL 3D (future)

Jobs, nodes, and queues become **real 3D objects with geometry and materials**,
not sprites. The SVG scene graph is replaced with `WebGL.toHtml`
(`elm-explorations/webgl`). The engine, SimState, Camera, scenario JSON, and
elm-presentation bridge are all unchanged.

- [ ] `Mesh3D` and `Material3D` types; OBJ/glTF loader or hand-authored meshes
- [ ] `Theme3D` record: `jobMesh`, `nodeMesh`, `queueMesh`, `lighting`
- [ ] MVP matrix replacing the SVG `project` call
- [ ] PBR lighting: directional + ambient + point lights; `roughness` / `metalness`
- [ ] `Background` becomes a skybox (six-face cubemap) or HDRI environment map
- [ ] `expanse` 3D theme: low-poly ship meshes with diffuse + normal maps, running-light point lights
- [ ] Station floor: tiled geometry with worn-metal PBR material
- [ ] Worker character meshes: idle / working / gesturing poses driven by `WorkerActivity`
- [ ] Particle system: welding sparks, thruster exhaust (instanced billboard quads)
- [ ] Red-alert point light pulsing across all surfaces during boss meeting
- [ ] Heat-map texture on floor (utilisation baked per update into a `WebGL.Texture`)
- [ ] Free-orbit camera (full pitch + yaw, replacing Y-axis-only spin)

---

## What to Keep from the Existing Code

| Component | Decision |
|---|---|
| `EventTime` | Keep as-is — clean and simple |
| `Queue` with overflow behaviours | Keep the logic, update the types |
| `Event` / `EventType` | Extend, rename variants for clarity |
| `Interactions.elm` | Absorb into per-node handlers; delete the file |
| `Resource.elm` | Replace with the new `NodeState` union type |
| `Types.elm` | Replace with the split `Topology` / `SimState` / `Model` |
| `Main.elm` fixed-increment loop | Replace with event-time-jump loop |
| `ResourceView.elm` | Delete (was mostly commented out anyway) |
| Test files | Adapt to new types; keep test discipline |

---

## Design Review (2026-06-04)

Four questions examined against the current source. Findings and recommended
actions below.

---

### A. Is `Lock` the right abstraction? Could it be subsumed?

**What Lock does.** A `Lock` is a named shared resource with `capacity` slots
and its own `serviceTime`. A Worker's `signoff : Maybe LockID` means "after
service completes, acquire a slot in this lock before releasing the job to the
output queue." Multiple Workers can share one Lock; they queue up for it in
FIFO order. The Lock module itself is 58 lines and entirely clean.

**Could it be an Interrupt?** No — Interrupt is a broadcast halt (all Workers
pause simultaneously). Lock is a per-job resource with queued waiters and its
own service duration. They model orthogonal phenomena.

**Could it be a Worker node?** In principle yes: a Lock is isomorphic to a
Worker with `capacity > 1` inserted as an explicit topology stage. But this
would require:
- Adding multi-slot capacity to Worker (currently 1 job at a time, by definition)
- Making the sign-off queue explicit in the topology and JSON
- Losing the "orthogonal shared resource" semantics — the Lock is not a stage
  a job visits; it's a gating condition for a job already at a dock

**Verdict: keep Lock.** The concept is correct, the code is small, and removing
it would complicate the topology without reducing model fidelity. The friction
is in `Engine.elm`'s sign-off path (see §C), not in `Lock.elm` itself.

**One caveat.** No current scenario other than `twoParallel` uses a Lock, and
that scenario's Lock is a boilerplate inspector, not the bosmang mechanic the
plan describes. If the belter shipyard scenario never adds a real Lock usage,
it could quietly die unused. Consider: does the bosmang sign-off belong in the
belter scenario, or is the Interrupt + priority-queue drama already sufficient?
Worth deciding before building more around it.

---

### B. Scenario / engine separation

**The engine is clean.** `Engine.elm` contains no scenario or theme logic —
it only speaks `NodeKind`, `EventType`, and `SimState`. This is correct.

**`ScenarioConfig.elm` is where coupling leaks in.**

1. `toTopologyAndState` hard-codes `"boss-meeting"` as the only recognised
   scheduled-event `kind`, mapping it directly to `InterruptStarted /
   InterruptEnded`. This is scenario-specific vocabulary baked into a generic
   builder. A cleaner design: scheduled events would name engine event types
   directly (e.g. `kind: "interrupt-start"`) or the event spec would carry a
   typed discriminator. The current approach means adding a new scenario-level
   event kind requires editing `ScenarioConfig.elm`.

2. `nodeKindDecoder` accepts both `"boss"` and `"interrupt"` as aliases for
   `InterruptSpec` — a leaky compatibility shim that should pick one canonical
   name.

3. `SourceSpec` hard-codes a two-priority model (`jobPriority` + a
   `highPriorityFraction` upgrade to `High`). Scenarios that want Critical
   arrivals, or mixed Low/Normal, cannot express this without code changes. A
   `priorityWeights : List (Priority, Float)` list would generalise this.

**`IsoRenderer.elm` mixes theme and rendering.**
The renderer currently contains ~8 string comparisons `theme == "expanse"`,
determining floor colours, node colours, queue colours, job marker style,
decor placement, sparks, trails, and approach vectors. Adding a second theme
requires touching every one of these branches. See §D.

**`Des/Scenario.elm` leaks theme into init.**
`isExpanse = cfg.meta.theme == "expanse"` controls the default render mode and
playback state. This is acceptable as a thin convenience but would need
revisiting if a third renderer tier (e.g. WebGL) were added.

**Recommended actions (in priority order):**
- [ ] Replace `"boss-meeting"` hard-code with a generic `InterruptSpec` event
  kind in `ScheduledEventSpec` — e.g. `kind: "interrupt"` with `at`, `duration`.
- [ ] Pick one canonical name: `"interrupt"` (drop `"boss"` alias).
- [ ] Generalise `SourceSpec` arrivals from `(priority, fraction)` to
  `priorityWeights : List (Priority, Float)` (weighted sampling).

---

### C. Engine simplifications

Two concrete duplications worth fixing:

**1. `tryQueues` / `tryRoute` are 95% the same function.**
Both iterate a list of queues trying to enqueue a job and handle all four
`EnqueueResult` cases identically. The only difference: `tryRoute` returns
`(Bool, SimState)` (needed by `dispatchRoute` to detect "routed or blocked"),
while `tryQueues` returns just `SimState`. `tryQueues` can be eliminated by
having it call `tryRoute` and discard the `Bool`:

```elm
tryQueues : Topology -> Job -> List QueueID -> SimState -> SimState
tryQueues topo job qids state =
    Tuple.second (tryRoute topo job qids state)
```

This removes ~35 lines of duplicated pattern matching.

**2. `becomeIdle` Worker / non-Worker split.**
The Worker branch guards on `cfg.halted` before pulling from queue. The `_`
branch is identical without that guard. The guard could be pulled into
`tryPullFromQueue` as a node-state check, unifying the two branches. Minor
gain but removes a separate structural case.

**3. `startService` timed-dispatch duplication.**
The `Worker` and `Dispatcher` cases both sample a service time, compute a
completion deadline, set `Busy`, log `ServiceStarted`, and schedule
`ServiceComplete`. Only the node kind differs. Extracting a helper
`scheduleService : NodeID -> NodeData -> Job -> ServiceTime -> SimState -> SimState`
would halve the repeated structure.

**What NOT to change.** `handleEvent` dispatching on `EventType` is correct
and clean — it maps one-to-one with the DES event model. `wakeConsumers` and
`wakeBlockedProducers` are each single-responsibility. The `tryPreempt` logic
is complex but correct and hard to simplify further. The `Lock` interaction
in `onSignoffComplete` is minimal and correct.

**Net estimate.** The three cleanups above would shrink `Engine.elm` by ~50
lines (from ~720 to ~670) and eliminate one full duplicated pattern-match
block. Tests would not need to change.

---

### D. Theming as a proper layer

**Current state.** Theme is a `String` (`"expanse"` or `"plain"`) threaded
through rendering calls. Every visual decision — floor colour, node colour,
queue texture, job marker shape, decor placement, animation visibility — is
gated by `if theme == "expanse" then … else …` scattered across `IsoRenderer`.

**Proposed: an `IsoTheme` record** passed once into `viewScene` and forwarded
to each sub-renderer. All string comparisons disappear; adding a theme means
adding a record value.

```elm
type alias IsoTheme msg =
    { floor      : { slab : BoxStyle, tileA : String, tileB : String, seam : String }
    , nodeStyle  : NodeSpecKind -> Float -> BoxStyle   -- kind, utilisation
    , queueStyle : { top : String, left : String, right : String }
    , socketStyle : BoxStyle
    , jobMarker  : Float -> Float -> Float -> Priority -> Svg msg
    , decor      : NodeSpec -> { x:Float, y:Float, z:Float } -> Float -> Float -> List (SceneObject msg)
    , sparks     : Bool
    , trail      : Bool
    , approach   : Bool
    }

expanseTheme : IsoTheme msg
plainTheme   : IsoTheme msg
```

`resolveTheme : String -> IsoTheme msg` maps the meta theme string to the
right record once, at scenario init time. After that, no string comparisons.

**Cost.** Medium refactor — touches `IsoRenderer`, `Des/Scenario`, and the two
theme definitions. Tests are unaffected (rendering is untested). Benefit is
clean extensibility: a `supermarket` iso theme is one new record, no renderer
edits.

**Recommended order of operations:**
1. [x] Engine cleanups (§C) — `tryQueues` unified, `becomeIdle` simplified, `scheduleService` extracted.
2. [x] ScenarioConfig cleanups (§B) — `"boss"` alias dropped; `ScheduledEventSpec.kind` is now a typed
   `ScheduledEventKind` variant; `SourceSpec` uses `priorityWeights : List (Priority, Float)` decoded
   from both new (`priorityWeights` array) and legacy (`priority` + `highPriorityFraction`) JSON.
3. [x] `IsoTheme` record (§D) — all `theme == "expanse"` comparisons removed from `IsoRenderer`;
   `resolveTheme : String -> IsoTheme msg` is the single dispatch point; `expanseTheme` and `plainTheme`
   are plain records; adding a new theme is one record value + zero renderer edits.
4. Lock (§A) — no action required now; revisit when/if a second Lock scenario is designed.

---

## USL / Scaling Study — Theory and Target Output

### Background: the Universal Scalability Law

The Python project at `various/python/universal_scalability_law/` uses SimPy to sweep
worker counts and fit the resulting throughput data to the **Universal Scalability Law**:

```
C(N) = λ · N / (1 + σ·(N−1) + κ·N·(N−1))
```

| Parameter | Name | Physical meaning in the shipyard |
|---|---|---|
| λ | concurrency | throughput per worker in the unconstrained limit (≈ 1 / service_time) |
| σ | contention | fraction of time serialized — modelled by **dispatch time** (the dispatcher holding each job) |
| κ | coherence | pair-wise coordination cost — modelled by **all-hands meetings** or **signoff lock** |

Special cases:
- κ = 0 → Amdahl's law: throughput saturates at `λ/σ`, never turns over
- σ = 0, κ = 0 → ideal linear scaling: `C(N) = λN`
- κ > 0 → USL: throughput peaks at `N* = √((1−σ)/κ)` and then *declines*

### What the four Python screenshots demonstrate

The screenshots were produced by `usl2.py`, which swept workers 1..50 with 4 replicas
per point, measuring throughput (cumulative service time) and utilisation, with
parameters `{service_time=30, dispatch_time=2, bosmang_approval_time, allhands_duration}`:

| Screenshot | Parameters | Shape | Interpretation |
|---|---|---|---|
| 4 | approval=0, meetings=0 | Linear rise then flat | Ideal: throughput tracks workers, util drops as workers exceed demand |
| 1 | approval=0, meetings=5 ticks | Small hump then flat | Low σ from dispatch; mild κ from short meetings |
| 2 | approval=0, meetings=50 ticks | Pronounced noise at high N | Long meetings → high variance; throughput degrades |
| 3 | approval=3, meetings=5 ticks | Saturation at ~10 workers, util≈1 | Amdahl bottleneck: signoff lock serialises all workers regardless of count |

Screenshot 3 is the most striking: the bosmang approval time acts as a shared
serialising resource, capping throughput almost immediately while keeping utilisation
near 100% — exactly the scenario the Lock mechanic was built to model.

### Elm-des vs Python project: what each brings

| Capability | Python (SimPy) | elm-des |
|---|---|---|
| DES engine | simpy | Custom Elm engine |
| Worker sweep | ✅ | ✅ (`Sweep.run`) |
| Ensemble / replicas | partial (hard-coded 4×) | ✅ (`Ensemble.run`) |
| Dispatch overhead | ✅ | ✅ (`dispatchTime`) |
| All-hands meetings | ✅ (random, gathered) | ✅ (`stochasticMeeting`; fixed `meetingEvery`/`meetingLen` kept for demos) |
| Signoff lock (approval time) | ✅ (`bosmang_approval_time`) | ✅ (`commLockTime`) |
| Graceful interrupt | ❌ | ✅ |
| Scatter + band plot | ✅ | ❌ **missing** |
| Dual Y-axis (throughput + util) | ✅ | ❌ **missing** |
| USL curve fitting | ✅ (scipy) | ❌ **missing** |
| Visual DES playback | ❌ | ✅ (isometric SVG) |
| Event log / time travel | ❌ | ✅ |
| Priority queues, preemption | ❌ | ✅ |
| JSON scenario config | ❌ | ✅ |

### Target chart format (to recreate the Python screenshots in elm-des)

```
Y-left  (blue): throughput (jobs / tick)
Y-right (red):  utilisation (0..1)

Per series:
  - scatter dots (individual replicas, alpha 0.25)
  - solid trend line (mean per worker count)
  - shaded band (± 1 stdDev, alpha 0.1)

Overlay (optional):
  - fitted USL curve in the same colour, dashed
  - caption: "σ = 0.04 (contention)  κ = 0.0002 (coherence)"
```

### Required additions to Sweep / Demo

#### 1. Scatter + band visualisation (`Demo.elm` / `Sweep.elm`)

`SweepPoint` already carries `rawThroughput : List Float` and `rawCycleTime : List Float`
(individual replica values). Add analogous `rawUtilisation : List Float` to `SweepPoint`.
In `viewSweepChart`:
- Draw each raw value as a small SVG circle (opacity 0.25) at the correct (workers, value) position
- Draw a solid polyline through the per-worker means
- Draw an SVG `<polygon>` for the ±1σ band (or the p25–p75 range from `Distribution`)

#### 2. Dual Y-axis

Render throughput on the left scale (blue) and utilisation on the right scale (red)
in the same chart, sharing the X axis (worker count). Both axes are already computed
in `EnsembleStats`; surface `utilisation : Dict Int Distribution` from the per-replica
`Metrics.compute` calls inside `Sweep.buildScenario`.

`SweepPoint` additions:
```elm
, utilisationMean : Float
, utilisationDist : Distribution
, rawUtilisation  : List Float
```

#### 3. USL curve fitting (pure Elm, no scipy)

Implement Newton-Raphson or a simple gradient-descent minimiser over the three
USL parameters (λ, σ, κ), fitting to the per-worker-count mean throughput values
collected from the sweep. The loss function is sum of squared residuals.

```elm
-- Sweep.elm
type alias UslFit =
    { lambda      : Float   -- concurrency baseline
    , sigma       : Float   -- contention
    , kappa       : Float   -- coherence
    , rSquared    : Float   -- goodness of fit
    , peakWorkers : Maybe Int  -- floor(sqrt((1-σ)/κ)) if κ > 0
    }

uslCurve : Float -> Float -> Float -> Int -> Float
uslCurve lambda sigma kappa n =
    lambda * toFloat n / (1 + sigma * toFloat (n-1) + kappa * toFloat (n * (n-1)))

fitUsl : List (Int, Float) -> UslFit   -- (workers, meanThroughput) pairs
```

Overlay the fitted curve as a dashed polyline on the chart.
Report σ and κ in a small table below the chart with a tooltip explaining
what each parameter means in the shipyard context.

#### 4. Four canonical sweep variants matching the Python screenshots

Replace the current default `SweepConfig.variants` with four variants that
directly recreate the four Python scenarios (scaled to elm-des time units):

| Variant | dispatchTime | meetingEvery | meetingLen | commLockTime | Expected shape |
|---|---|---|---|---|---|
| "Ideal (no overhead)" | 0 | 0 | 0 | 0 | Linear → flat |
| "Dispatch overhead (σ dominant)" | 2 | 0 | 0 | 0 | Early saturation |
| "All-hands meetings (κ effect, short)" | 2 | 500 | 5 | 0 | Moderate hump |
| "Bosmang approval (Amdahl bottleneck)" | 2 | 500 | 5 | 3 | Immediate saturation, util≈1 |

These correspond to screenshots 4→1→2/1→3 and make the USL theory vivid.

#### 5. Showcase parameter set (required to see variance growth)

The **variance growth with meetings** — clearly visible in the Python screenshots
(scatter spread increases with worker count) — is correctly modelled in elm-des
but invisible at the current defaults (`maxWorkers = 6`, `duration = 400`).

**Why it only appears at scale:**
- Each meeting destroys N×D worker-capacity-ticks (N workers × D meeting duration)
- Whether jobs are in-flight when a meeting fires depends on stochastic arrivals
- The outcome variance grows with N because more workers means a larger swing
  between "meeting hit during a slack period" vs "meeting hit during a peak"
- At N ≤ 10 the effect is below the noise floor of normal service-time variance

**Recommended showcase config:**
```elm
{ maxWorkers = 50
, replicas   = 20        -- 20 dots per X-point, enough to show spread
, duration   = 2000      -- long enough for ~4 meetings at period=500
, serviceTimeMu  = 3.5   -- service_time ≈ 30 ticks (exp(3.5) ≈ 33)
, serviceTimeSig = 0.3
}
```

With these settings the meeting-duration variants will show growing scatter at N > 20,
matching the Python screenshots.

Note: this earlier assumption (fixed-period meetings) was wrong for the Python model —
the notebook's meeting timing is random. elm-des now samples meeting intervals and
durations stochastically (`Engine.onMeetingStart`, `stochasticMeeting`). See the next
section for why this matters and which differences remain.

### Where the variance really comes from: synchronised stoppage

Source notes: `queueing-variance.md`; experiment script `allhands_variance.py`
(SimPy re-implementation of the notebook `usl2.ipynb`: Source → Dispatcher (cap 1,
mean 2) → n Workers (exp. service, mean 30), T = 2000).

**Rule: delays that hit workers independently average out; delays that hit everyone at
once do not.** Switching time on every job lowers throughput but adds almost no variance
(hundreds of jobs per run average it away). A shared stoppage — all workers halted by the
same event — is what produces the large spread.

#### What the Python notebook does

`AllHands` requests the worker resource one worker at a time. Each request joins the back of
the FIFO line behind all waiting jobs. Collected workers sit idle, so capacity shrinks and the
backlog grows. In 500 seeds per setting only ~2–4 % of runs ever got everyone into a meeting
(n = 2..40). Consequences:

- meeting duration 5 vs 50 gives practically the same result (the meeting rarely completes),
- the spread comes mainly from *when* the first call happens (random, mean 500, run 2000),
- after the first call capacity stays degraded for the rest of the run.

14 workers, duration 5, 200 seeds:

| Variant | Throughput | Std dev |
|---|---|---|
| No all-hands | 13.5 | 0.19 |
| Notebook all-hands | 8.4 | 2.90 |
| Call jumps the queue (priority -1) | 11.9 | 0.79 |

#### Mechanism comparison (14 workers, 300 seeds, call jumps the queue)

| Variant | Throughput | Std dev |
|---|---|---|
| Baseline | 13.5 | 0.19 |
| Meetings, mean interval 50 / 200 / 500 | 11.1 / 9.3 / 7.5 | 1.19 / 2.25 / 2.94 |
| Switching time 3 / 10 on every job | 12.4 / 10.2 | 0.12 / 0.14 |
| Rare stall of 300 / 1000 (1 % of jobs) | 12.4 / 10.8 | 0.40 / 0.91 |

Even fixed-length meetings (200) give std 1.83, so random *timing* alone matters.

#### Closed-form estimate (fixed-length meetings, random intervals, no catch-up)

```
G = S · (1 + 1/2 + … + 1/n − 1)   gathering loss (S = mean service time; G ≈ 68 for n = 14, S = 30)
L = D + G                         stop per meeting (D = meeting length)
f = L / (P + L)                   fraction of time lost (P = mean time from meeting end to next call)
N = T / (P + L)                   meetings per run (T = run length)

mean ≈ C · (1 − f)
std  ≈ C · f · (1 − f) / √N       (add baseline noise as root of summed squares)
```

C = throughput without meetings (≈ 13.5 at n = 14). Checks against simulation:

| D | T | Simulated std | Formula std |
|---|---|---|---|
| 50 | 2000 | 1.05 | 1.17 |
| 200 | 2000 | 1.83 | 1.91 |
| 500 | 2000 | 2.33 | 2.46 |
| 50 | 20000 | 0.37 | 0.38 |
| 200 | 20000 | 0.64 | 0.62 |
| 500 | 20000 | 0.81 | 0.80 |

Implications:

- Variance is *not* proportional to meeting time: it grows roughly with L² for short meetings,
  then levels off and falls (a team almost always in meetings is predictably slow).
- Std shrinks ~1/√N with run length — this is a **short-run effect**; the showcase config
  (`duration = 2000`) is deliberately short for that reason.
- Catch-up condition: with spare capacity (40 workers, D = 200, T = 20000) std was unchanged
  with or without meetings (0.21) — the backlog is worked off afterwards.
- The formula does not apply to the original notebook, where the meeting usually never starts.

#### Gaps between elm-des and the Python model

| Aspect | pysim notebook | elm-des |
|---|---|---|
| Meeting timing | random (exponential gaps) | ✅ stochastic (`stochasticMeeting`); older `scheduledEvents` meetings are fixed-time and do not reproduce the effect |
| Gathering | workers collected one at a time; a free worker is held until all have arrived | ✅ `meetingGather` phase: idle workers captured at once, busy ones when they finish. The `grip` parameter models competition with the live job stream (grip = 0 → clean drain-then-halt barrier) |
| Meeting vs queued jobs | call joins back of the FIFO behind waiting jobs (notebook) or jumps it (priority variant) | determined by `grip`; no exact equivalent of either variant |
| Plain `InterruptStarted` (graceful interrupt) | n/a | sets `halted` only: a busy worker finishes and stops pulling; nobody waits, no capacity is lost while gathering — cannot show the effect |
| Output queue full with `Block` | stalled stage backs up into previous stage | `tryQueues` returns `WasBlocked`; verify the job is held rather than dropped (the notes recorded it vanishing) |
| Replica seeding | independent per run | `Ensemble.generateSeeds` advances one stream one step per replica, so replicas are *not* independent. Use `Random.independentSeed` or a proper split |

#### Follow-ups

1. Fix replica seeding in `Ensemble.generateSeeds` (affects every spread statistic, not just meetings).
2. Confirm `Block` stalls the producer instead of dropping the job.
3. Optional: a "call jumps the queue" vs "call joins the queue" switch to reproduce both Python variants.
4. Test with a fixed job count per run to check the 1/√N behaviour.
5. Add a test comparing simulated std against the closed-form estimate above (loose tolerance, ~10 %).

---

## Open Questions

1. **Seeded randomness** — Elm's `Random` module is pure and requires threading
   a `Seed` through state. For reproducible simulations the seed should be part
   of `SimState` and exposed in the UI so runs can be replayed exactly.

2. **Multiple input queues per node** — Should a Worker pull from the *first
   non-empty* queue, or merge all inputs? Probably configurable per node.

3. **Dispatcher routing rules** — `ShortestQueue` is implemented. `RoundRobin`
   needs per-node mutable state (a counter in `DispatcherConfig.roundRobinIndex`,
   already present but not updated). `RandomChoice` needs the seed threaded into
   `startService`.

4. **Time units** — Integer ticks work fine for now. A future improvement is
   floating-point time for more accurate Poisson sampling, especially when
   combining fast and slow nodes.

5. **Frame rate vs. speed slider interaction** — At very high N values many
   events may fall within one frame slice; the UI should still remain
   responsive. A cap of, say, 500 events per frame prevents jank while still
   feeling "fast". Above that cap, just switch to the `Infinity` / drain path.
