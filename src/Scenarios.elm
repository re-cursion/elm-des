module Scenarios exposing
    ( singleWorker
    , twoParallel
    , threePipeline
    , belterShipyard
    , dockyardAllHands
    , supermarket
    , softwareTeam
    , emergencyDept
    )

{-| Bundled scenario JSON strings.

These are the same three topologies as the legacy hardcoded presets in Main.elm,
expressed as ScenarioConfig JSON so they can be loaded via ScenarioConfig.decode
or passed as browser flags from index.html.
-}


singleWorker : String
singleWorker =
    """{
  "meta": {
    "id": "single-worker",
    "title": "M/M/1 — Single Worker",
    "theme": "plain",
    "seed": 42,
    "speed": 10
  },
  "nodes": [
    { "id": 1, "kind": "source",    "label": "Source",    "x": 164, "y": 90,
      "arrivalRate": 0.3, "priority": "normal", "highPriorityFraction": 0.15 },
    { "id": 2, "kind": "worker",    "label": "Worker",    "x": 399, "y": 90,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": true },
    { "id": 3, "kind": "sink",      "label": "Sink",      "x": 634, "y": 90 },
    { "id": 6, "kind": "interrupt", "label": "Interrupt", "x": 702, "y": 20, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Q1", "x": 254, "y": 90, "capacity": 5,
      "discipline": "fifo", "overflow": "block" },
    { "id": 2, "label": "Q2", "x": 544, "y": 90, "capacity": 5,
      "discipline": "fifo", "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "queue:2", "to": "node:3"  }
  ],
  "scheduledEvents": [
    { "at": 150, "kind": "interrupt", "duration": 20, "label": "Interrupt 1" },
    { "at": 350, "kind": "interrupt", "duration": 20, "label": "Interrupt 2" }
  ]
}"""


twoParallel : String
twoParallel =
    """{
  "meta": {
    "id": "two-parallel",
    "title": "M/M/2 — Two Parallel Workers",
    "theme": "plain",
    "seed": 42,
    "speed": 10
  },
  "nodes": [
    { "id": 1, "kind": "source",     "label": "Source",    "x": 18,  "y": 125,
      "arrivalRate": 0.3, "priority": "normal", "highPriorityFraction": 0.15 },
    { "id": 2, "kind": "dispatcher", "label": "Dispatch",  "x": 192, "y": 125,
      "rule": "shortest-queue",
      "serviceTime": { "kind": "deterministic", "ticks": 3 } },
    { "id": 3, "kind": "worker",     "label": "Worker A",  "x": 384, "y": 82,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": false },
    { "id": 4, "kind": "worker",     "label": "Worker B",  "x": 384, "y": 168,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": false, "signoff": "inspector" },
    { "id": 5, "kind": "sink",       "label": "Sink",      "x": 630, "y": 125 },
    { "id": 6, "kind": "interrupt",  "label": "Interrupt", "x": 702, "y": 20, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Q1", "x": 105, "y": 125, "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 2, "label": "Q2", "x": 282, "y": 82,  "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 3, "label": "Q3", "x": 282, "y": 168, "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 4, "label": "Q4", "x": 490, "y": 125, "capacity": 5, "discipline": "fifo", "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "node:2",  "to": "queue:3" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "node:3",  "to": "queue:4" },
    { "from": "node:4",  "to": "queue:4" },
    { "from": "queue:4", "to": "node:5"  }
  ],
  "locks": [
    { "id": "inspector", "label": "Inspector", "capacity": 1,
      "serviceTime": { "kind": "deterministic", "ticks": 5 } }
  ],
  "scheduledEvents": [
    { "at": 150, "kind": "interrupt", "duration": 20, "label": "Interrupt 1" },
    { "at": 350, "kind": "interrupt", "duration": 20, "label": "Interrupt 2" }
  ]
}"""


threePipeline : String
threePipeline =
    """{
  "meta": {
    "id": "three-pipeline",
    "title": "Pipeline — 3 Sequential Stages",
    "theme": "plain",
    "seed": 42,
    "speed": 10
  },
  "nodes": [
    { "id": 1, "kind": "source",    "label": "Source",  "x": 69,  "y": 90,
      "arrivalRate": 0.3, "priority": "normal", "highPriorityFraction": 0.15 },
    { "id": 2, "kind": "worker",    "label": "Stage 1", "x": 215, "y": 90,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": true },
    { "id": 3, "kind": "worker",    "label": "Stage 2", "x": 387, "y": 90,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": true },
    { "id": 4, "kind": "worker",    "label": "Stage 3", "x": 559, "y": 90,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.4 },
      "preemptive": true },
    { "id": 5, "kind": "sink",      "label": "Sink",    "x": 691, "y": 90 },
    { "id": 6, "kind": "interrupt", "label": "Interrupt", "x": 738, "y": 20, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Q1", "x": 129, "y": 90, "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 2, "label": "Q2", "x": 301, "y": 90, "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 3, "label": "Q3", "x": 473, "y": 90, "capacity": 5, "discipline": "fifo", "overflow": "block" },
    { "id": 4, "label": "Q4", "x": 645, "y": 90, "capacity": 5, "discipline": "fifo", "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "node:3",  "to": "queue:3" },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "node:4",  "to": "queue:4" },
    { "from": "queue:4", "to": "node:5"  }
  ],
  "scheduledEvents": [
    { "at": 150, "kind": "interrupt", "duration": 20, "label": "Interrupt 1" },
    { "at": 350, "kind": "interrupt", "duration": 20, "label": "Interrupt 2" }
  ]
}"""


belterShipyard : String
belterShipyard =
    """{
  "meta": {
    "id": "belter-shipyard",
    "title": "Tycho Station — Ship Docking",
    "theme": "expanse",
    "seed": 42,
    "speed": 10
  },
  "nodes": [
    { "id": 1, "kind": "source",
      "label": "Arrivals", "x": 70, "y": 170, "h": 1.0,
      "arrivalRate": 0.45, "priority": "normal", "highPriorityFraction": 0.25 },
    { "id": 2, "kind": "dispatcher",
      "label": "Traffic Control", "x": 290, "y": 170, "h": 1.4,
      "rule": "shortest-queue",
      "serviceTime": { "kind": "deterministic", "ticks": 2 } },
    { "id": 3, "kind": "worker",
      "label": "Dock A — Light Craft", "x": 560, "y": 60, "h": 0.9,
      "serviceTime": { "kind": "log-normal", "mu": 1.0, "sigma": 0.3 },
      "preemptive": true },
    { "id": 4, "kind": "worker",
      "label": "Dock B — Freighter", "x": 560, "y": 170, "h": 1.3,
      "serviceTime": { "kind": "log-normal", "mu": 1.8, "sigma": 0.5 },
      "preemptive": true },
    { "id": 5, "kind": "worker",
      "label": "Dock C — Heavy Refit", "x": 560, "y": 280, "h": 1.8,
      "serviceTime": { "kind": "log-normal", "mu": 2.6, "sigma": 0.6 },
      "preemptive": false },
    { "id": 6, "kind": "sink",
      "label": "Departure", "x": 790, "y": 170, "h": 1.0 },
    { "id": 7, "kind": "interrupt",
      "label": "Bosmang", "x": 290, "y": 30, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Holding Pattern", "x": 180, "y": 170, "h": 0.4, "capacity": 8, "discipline": "priority-fifo", "overflow": "block" },
    { "id": 2, "label": "Bay A", "x": 430, "y": 60,  "h": 0.4, "capacity": 1, "discipline": "fifo", "overflow": "block" },
    { "id": 3, "label": "Bay B", "x": 430, "y": 170, "h": 0.4, "capacity": 1, "discipline": "fifo", "overflow": "block" },
    { "id": 4, "label": "Bay C", "x": 430, "y": 280, "h": 0.4, "capacity": 1, "discipline": "fifo", "overflow": "block" },
    { "id": 5, "label": "Outbound", "x": 680, "y": 170, "h": 0.4, "capacity": 6, "discipline": "fifo", "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "node:2",  "to": "queue:3" },
    { "from": "node:2",  "to": "queue:4" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "queue:4", "to": "node:5"  },
    { "from": "node:3",  "to": "queue:5" },
    { "from": "node:4",  "to": "queue:5" },
    { "from": "node:5",  "to": "queue:5" },
    { "from": "queue:5", "to": "node:6"  }
  ],
  "scheduledEvents": [
    { "at": 200, "kind": "interrupt", "duration": 35, "label": "Bosmang All-Hands" },
    { "at": 500, "kind": "interrupt", "duration": 25, "label": "Safety Briefing" }
  ]
}"""


-- Tycho Station with random all-hands meetings (variance showcase).
-- Same dockyard as belterShipyard, but the bosmang calls a meeting at random
-- (mean every 500 ticks, mean length 20).  Every worker must arrive before the
-- meeting starts, so a call stops the whole crew at once — the synchronised
-- stoppage that makes daily throughput vary (see docs / PLAN.md).
dockyardAllHands : String
dockyardAllHands =
    belterShipyard
        |> String.replace "\"id\": \"belter-shipyard\"" "\"id\": \"dockyard-allhands\""
        -- Time scaled x5 (slower, fewer ships, same utilisation): arrivals 0.45 -> 0.09,
        -- log-normal mu + ln 5 (= 1.609), dispatch 2 -> 10 ticks.
        |> String.replace "\"arrivalRate\": 0.45" "\"arrivalRate\": 0.09"
        -- Three identical docks (one class): same service time, same preemption, same size.
        |> String.replace "\"mu\": 2.6, \"sigma\": 0.6" "\"mu\": 3.2, \"sigma\": 0.5"
        |> String.replace "\"mu\": 1.8, \"sigma\": 0.5" "\"mu\": 3.2, \"sigma\": 0.5"
        |> String.replace "\"mu\": 1.0, \"sigma\": 0.3" "\"mu\": 3.2, \"sigma\": 0.5"
        |> String.replace "Dock A — Light Craft\", \"x\": 560, \"y\": 60, \"h\": 0.9" "Dock A\", \"x\": 560, \"y\": 60, \"h\": 1.3"
        |> String.replace "Dock B — Freighter" "Dock B"
        |> String.replace "Dock C — Heavy Refit\", \"x\": 560, \"y\": 280, \"h\": 1.8" "Dock C\", \"x\": 560, \"y\": 280, \"h\": 1.3"
        |> String.replace "\"preemptive\": false" "\"preemptive\": true"
        |> String.replace "\"ticks\": 2" "\"ticks\": 10"
        |> String.replace
            "{ \"at\": 200, \"kind\": \"interrupt\", \"duration\": 35, \"label\": \"Bosmang All-Hands\" },\n    { \"at\": 500, \"kind\": \"interrupt\", \"duration\": 25, \"label\": \"Safety Briefing\" }"
            "{ \"at\": 2500, \"kind\": \"interrupt\", \"duration\": 100, \"stochastic\": true, \"grip\": 0.5, \"label\": \"Bosmang All-Hands\" }"


-- Supermarket checkout.
-- Mechanic: priority-FIFO shared queue (basket-only customers go first),
-- ShortestQueue dispatcher routes to 2 staffed cashiers + 1 self-checkout,
-- shift-change interrupt drains the store mid-simulation.
supermarket : String
supermarket =
    """{
  "meta": {
    "id": "supermarket",
    "title": "Busy Supermarket — Checkout",
    "theme": "plain",
    "seed": 7,
    "speed": 8
  },
  "nodes": [
    { "id": 1, "kind": "source",
      "label": "Shoppers", "x": 70, "y": 200, "h": 1.0,
      "arrivalRate": 0.50,
      "priorityWeights": [
        { "priority": "high",   "weight": 0.25 },
        { "priority": "normal", "weight": 0.65 },
        { "priority": "low",    "weight": 0.10 }
      ] },
    { "id": 2, "kind": "dispatcher",
      "label": "Checkout Manager", "x": 280, "y": 200, "h": 1.1,
      "rule": "shortest-queue",
      "serviceTime": { "kind": "deterministic", "ticks": 1 } },
    { "id": 3, "kind": "worker",
      "label": "Cashier 1", "x": 530, "y": 80, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 1.4, "sigma": 0.4 },
      "preemptive": false },
    { "id": 4, "kind": "worker",
      "label": "Cashier 2", "x": 530, "y": 200, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 1.2, "sigma": 0.3 },
      "preemptive": false },
    { "id": 5, "kind": "worker",
      "label": "Self-Checkout", "x": 530, "y": 320, "h": 0.8,
      "serviceTime": { "kind": "log-normal", "mu": 1.9, "sigma": 0.5 },
      "preemptive": false },
    { "id": 6, "kind": "sink",
      "label": "Exit", "x": 750, "y": 200, "h": 1.0 },
    { "id": 7, "kind": "interrupt",
      "label": "Shift Change", "x": 280, "y": 50, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Checkout Queue", "x": 170, "y": 200, "h": 0.4,
      "capacity": 12, "discipline": "priority-fifo", "overflow": "block" },
    { "id": 2, "label": "Lane 1",         "x": 405, "y": 80,  "h": 0.4,
      "capacity": 3,  "discipline": "fifo",          "overflow": "block" },
    { "id": 3, "label": "Lane 2",         "x": 405, "y": 200, "h": 0.4,
      "capacity": 3,  "discipline": "fifo",          "overflow": "block" },
    { "id": 4, "label": "Self-Checkout",  "x": 405, "y": 320, "h": 0.4,
      "capacity": 4,  "discipline": "fifo",          "overflow": "block" },
    { "id": 5, "label": "Exit",           "x": 650, "y": 200, "h": 0.4,
      "capacity": 8,  "discipline": "fifo",          "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "node:2",  "to": "queue:3" },
    { "from": "node:2",  "to": "queue:4" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "queue:4", "to": "node:5"  },
    { "from": "node:3",  "to": "queue:5" },
    { "from": "node:4",  "to": "queue:5" },
    { "from": "node:5",  "to": "queue:5" },
    { "from": "queue:5", "to": "node:6"  }
  ],
  "scheduledEvents": [
    { "at": 180, "kind": "interrupt", "duration": 20, "label": "Shift Change" },
    { "at": 420, "kind": "interrupt", "duration": 15, "label": "Inventory Count" }
  ]
}"""


-- Software team sprint board.
-- Mechanic: two-stage pipeline. Tech lead dispatches to devs (stage 1);
-- all finished work feeds a single code-reviewer who is the deliberate
-- bottleneck (ρ ≈ 0.95). Sprint-planning interrupt shows the whole team
-- stopping and the PR queue draining while reviews pile up on resume.
softwareTeam : String
softwareTeam =
    """{
  "meta": {
    "id": "software-team",
    "title": "Software Team — Sprint Board",
    "theme": "plain",
    "seed": 13,
    "speed": 6
  },
  "nodes": [
    { "id": 1, "kind": "source",
      "label": "Backlog", "x": 60, "y": 200, "h": 1.0,
      "arrivalRate": 0.25,
      "priorityWeights": [
        { "priority": "critical", "weight": 0.05 },
        { "priority": "high",     "weight": 0.25 },
        { "priority": "normal",   "weight": 0.55 },
        { "priority": "low",      "weight": 0.15 }
      ] },
    { "id": 2, "kind": "dispatcher",
      "label": "Tech Lead", "x": 250, "y": 200, "h": 1.2,
      "rule": "shortest-queue",
      "serviceTime": { "kind": "deterministic", "ticks": 3 } },
    { "id": 3, "kind": "worker",
      "label": "Dev A", "x": 460, "y": 80, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 1.8, "sigma": 0.5 },
      "preemptive": true },
    { "id": 4, "kind": "worker",
      "label": "Dev B", "x": 460, "y": 200, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 1.7, "sigma": 0.4 },
      "preemptive": true },
    { "id": 5, "kind": "worker",
      "label": "Dev C", "x": 460, "y": 320, "h": 0.9,
      "serviceTime": { "kind": "log-normal", "mu": 2.2, "sigma": 0.6 },
      "preemptive": false },
    { "id": 6, "kind": "worker",
      "label": "Code Review", "x": 670, "y": 200, "h": 1.1,
      "serviceTime": { "kind": "log-normal", "mu": 1.4, "sigma": 0.5 },
      "preemptive": false },
    { "id": 7, "kind": "sink",
      "label": "Shipped", "x": 860, "y": 200, "h": 1.0 },
    { "id": 8, "kind": "interrupt",
      "label": "Sprint Planning", "x": 250, "y": 50, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Sprint Queue", "x": 155, "y": 200, "h": 0.4,
      "capacity": 10, "discipline": "priority-fifo", "overflow": "block" },
    { "id": 2, "label": "Dev A Work",   "x": 358, "y": 80,  "h": 0.4,
      "capacity": 2,  "discipline": "fifo",          "overflow": "block" },
    { "id": 3, "label": "Dev B Work",   "x": 358, "y": 200, "h": 0.4,
      "capacity": 2,  "discipline": "fifo",          "overflow": "block" },
    { "id": 4, "label": "Dev C Work",   "x": 358, "y": 320, "h": 0.4,
      "capacity": 2,  "discipline": "fifo",          "overflow": "block" },
    { "id": 5, "label": "PR Queue",     "x": 565, "y": 200, "h": 0.4,
      "capacity": 8,  "discipline": "priority-fifo", "overflow": "block" },
    { "id": 6, "label": "Done",         "x": 765, "y": 200, "h": 0.4,
      "capacity": 4,  "discipline": "fifo",          "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "node:2",  "to": "queue:3" },
    { "from": "node:2",  "to": "queue:4" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "queue:4", "to": "node:5"  },
    { "from": "node:3",  "to": "queue:5" },
    { "from": "node:4",  "to": "queue:5" },
    { "from": "node:5",  "to": "queue:5" },
    { "from": "queue:5", "to": "node:6"  },
    { "from": "node:6",  "to": "queue:6" },
    { "from": "queue:6", "to": "node:7"  }
  ],
  "scheduledEvents": [
    { "at": 200, "kind": "interrupt", "duration": 30, "label": "Sprint Planning" },
    { "at": 480, "kind": "interrupt", "duration": 20, "label": "Retrospective" }
  ]
}"""


-- Hospital emergency department.
-- Mechanic: triage worker (fast single filter) → dispatcher routes to
-- two ER doctors + one GP. ER doctors are preemptive so Critical patients
-- can bump a Normal patient mid-treatment. Mass-casualty interrupt floods
-- the system while staff are otherwise occupied.
emergencyDept : String
emergencyDept =
    """{
  "meta": {
    "id": "emergency-dept",
    "title": "Hospital Emergency Department",
    "theme": "plain",
    "seed": 19,
    "speed": 8
  },
  "nodes": [
    { "id": 1, "kind": "source",
      "label": "Admissions", "x": 70, "y": 200, "h": 1.0,
      "arrivalRate": 0.30,
      "priorityWeights": [
        { "priority": "critical", "weight": 0.10 },
        { "priority": "high",     "weight": 0.25 },
        { "priority": "normal",   "weight": 0.45 },
        { "priority": "low",      "weight": 0.20 }
      ] },
    { "id": 2, "kind": "worker",
      "label": "Triage Nurse", "x": 240, "y": 200, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 0.5, "sigma": 0.3 },
      "preemptive": true },
    { "id": 3, "kind": "dispatcher",
      "label": "Charge Nurse", "x": 420, "y": 200, "h": 1.1,
      "rule": "shortest-queue",
      "serviceTime": { "kind": "deterministic", "ticks": 1 } },
    { "id": 4, "kind": "worker",
      "label": "ER Doctor A", "x": 630, "y": 90, "h": 1.2,
      "serviceTime": { "kind": "log-normal", "mu": 2.2, "sigma": 0.6 },
      "preemptive": true },
    { "id": 5, "kind": "worker",
      "label": "ER Doctor B", "x": 630, "y": 210, "h": 1.2,
      "serviceTime": { "kind": "log-normal", "mu": 2.2, "sigma": 0.6 },
      "preemptive": true },
    { "id": 6, "kind": "worker",
      "label": "GP On-Call", "x": 630, "y": 330, "h": 1.0,
      "serviceTime": { "kind": "log-normal", "mu": 1.6, "sigma": 0.4 },
      "preemptive": false },
    { "id": 7, "kind": "sink",
      "label": "Discharged", "x": 830, "y": 200, "h": 1.0 },
    { "id": 8, "kind": "interrupt",
      "label": "Mass Casualty", "x": 240, "y": 50, "h": 0.5 }
  ],
  "queues": [
    { "id": 1, "label": "Waiting Room", "x": 155, "y": 200, "h": 0.4,
      "capacity": 10, "discipline": "priority-fifo", "overflow": "drop-lowest-priority" },
    { "id": 2, "label": "Post-Triage",  "x": 330, "y": 200, "h": 0.4,
      "capacity": 6,  "discipline": "priority-fifo", "overflow": "block" },
    { "id": 3, "label": "Bay A",        "x": 525, "y": 90,  "h": 0.4,
      "capacity": 2,  "discipline": "priority-fifo", "overflow": "block" },
    { "id": 4, "label": "Bay B",        "x": 525, "y": 210, "h": 0.4,
      "capacity": 2,  "discipline": "priority-fifo", "overflow": "block" },
    { "id": 5, "label": "GP Queue",     "x": 525, "y": 330, "h": 0.4,
      "capacity": 3,  "discipline": "priority-fifo", "overflow": "block" },
    { "id": 6, "label": "Discharge",    "x": 735, "y": 200, "h": 0.4,
      "capacity": 6,  "discipline": "fifo",          "overflow": "block" }
  ],
  "edges": [
    { "from": "node:1",  "to": "queue:1" },
    { "from": "queue:1", "to": "node:2"  },
    { "from": "node:2",  "to": "queue:2" },
    { "from": "queue:2", "to": "node:3"  },
    { "from": "node:3",  "to": "queue:3" },
    { "from": "node:3",  "to": "queue:4" },
    { "from": "node:3",  "to": "queue:5" },
    { "from": "queue:3", "to": "node:4"  },
    { "from": "queue:4", "to": "node:5"  },
    { "from": "queue:5", "to": "node:6"  },
    { "from": "node:4",  "to": "queue:6" },
    { "from": "node:5",  "to": "queue:6" },
    { "from": "node:6",  "to": "queue:6" },
    { "from": "queue:6", "to": "node:7"  }
  ],
  "scheduledEvents": [
    { "at": 150, "kind": "interrupt", "duration": 15, "label": "Shift Handover" },
    { "at": 380, "kind": "interrupt", "duration": 40, "label": "Mass Casualty Event" }
  ]
}"""
