module Sweep exposing
    ( SweepConfig
    , SweepVariant
    , SweepPoint
    , SweepResult
    , DispatchSweepPoint
    , DispatchSweepSeries
    , defaultConfig
    , run
    , runDispatchSweep
    , stepWorkerCount
    , stepDispatchWorker
    )

{-| Parameter sweep: run ensembles across a range of worker counts (1..maxWorkers)
for each variant, collecting throughput and cycle-time distributions.

A SweepVariant defines one series on the chart. Variants differ in:
  - dispatch overhead (ticks the dispatcher spends per job)
  - all-hands meeting schedule (periodic interrupts)
  - communication lock (shared resource workers must acquire post-service,
    modelling coordination overhead or a shared tool)
-}

import Ensemble exposing (Distribution)
import Job exposing (Priority(..))
import Node exposing (DispatchRule(..))
import Queue
import ScenarioConfig exposing
    ( ScenarioConfig, NodeSpec, NodeSpecKind(..)
    , QueueSpec, EdgeSpec, LockSpec, ScheduledEventSpec
    , ScheduledEventKind(..)
    , toTopologyAndState
    )
import ServiceTime exposing (ServiceTime(..))


-- ── Types ─────────────────────────────────────────────────────────────────────

type alias SweepVariant =
    { label           : String
    , dispatchTime    : Int      -- deterministic ticks the dispatcher holds each job
    , meetingEvery    : Int      -- 0 = no meetings; N = interrupt every N ticks
    , meetingLen      : Int      -- ticks each meeting lasts
    , commLockTime    : Int      -- 0 = no lock; N = coordinator lock takes N ticks
    , gracefulMeeting : Bool     -- if True, workers finish current job before the meeting starts
    }


type alias SweepConfig =
    { arrivalRate    : Float
    , serviceTimeMu  : Float
    , serviceTimeSig : Float
    , holdingCap     : Int    -- capacity of the pre-dispatcher holding queue
    , maxWorkers     : Int
    , replicas       : Int
    , duration       : Int
    , seed           : Int
    , variants       : List SweepVariant
    , stochastic     : Bool   -- Python-faithful mode: exponential service + seed-driven random meetings
    , meetingGrip    : Float  -- 0 = clean halt, 1 = progressive strangle (stochastic mode only)
    }


type alias SweepPoint =
    { workers       : Int
    , throughput    : Distribution
    , cycleTime     : Distribution
    , rawThroughput : List Float
    , rawCycleTime  : List Float
    }


type alias SweepResult =
    { variant : SweepVariant
    , points  : List SweepPoint
    }


-- ── Defaults ──────────────────────────────────────────────────────────────────

-- Four variants matching the Python USL study:
--   service_time ≈ exp(3.5 + 0.3²/2) ≈ 35 ticks/job
--   arrival_rate = 0.5  →  throughput saturates around N = 17 workers
--   Variant 1: no overhead          → tight scatter (low variance), linear then flat
--   Variant 2: dispatch overhead    → tight scatter, earlier saturation
--   Variant 3: long meetings        → scatter grows with N (high variance at N > 17)
--   Variant 4: Bosmang approval     → Amdahl-style saturation at low N, util ≈ 1
defaultConfig : SweepConfig
defaultConfig =
    { arrivalRate    = 2.0
    , serviceTimeMu  = 3.5
    , serviceTimeSig = 0.3
    , holdingCap     = 60
    , maxWorkers     = 50
    , replicas       = 10
    , duration       = 1000
    , seed           = 42
    , variants =
        [ { label           = "No overhead (ideal scaling)"
          , dispatchTime    = 0
          , meetingEvery    = 0
          , meetingLen      = 0
          , commLockTime    = 0
          , gracefulMeeting = False
          }
        , { label           = "Dispatch overhead (σ)"
          , dispatchTime    = 2
          , meetingEvery    = 0
          , meetingLen      = 0
          , commLockTime    = 0
          , gracefulMeeting = False
          }
        , { label           = "All-hands every 500 ticks (50 tick meetings)"
          , dispatchTime    = 0
          , meetingEvery    = 500
          , meetingLen      = 50
          , commLockTime    = 0
          , gracefulMeeting = True
          }
        , { label           = "Bosmang approval — Amdahl bottleneck"
          , dispatchTime    = 2
          , meetingEvery    = 0
          , meetingLen      = 0
          , commLockTime    = 3
          , gracefulMeeting = False
          }
        ]
    , stochastic     = False
    , meetingGrip    = 0.85
    }


-- ── Runner ────────────────────────────────────────────────────────────────────

-- ── Dispatch-time sweep types ─────────────────────────────────────────────────

-- Sweep where X-axis = dispatch time, one series per worker count.
-- Variants (meetings, comms lock) are taken from the first SweepVariant in cfg,
-- with only the dispatchTime field varied.
type alias DispatchSweepPoint =
    { dispatchTime  : Int
    , throughput    : Distribution
    , cycleTime     : Distribution
    , rawThroughput : List Float
    , rawCycleTime  : List Float
    }


type alias DispatchSweepSeries =
    { workers : Int
    , points  : List DispatchSweepPoint
    }


-- ── Runners ───────────────────────────────────────────────────────────────────

run : SweepConfig -> List SweepResult
run cfg =
    List.map (runVariant cfg) cfg.variants


-- Run the dispatch-time sweep for dispatch values 0..maxDispatch.
-- Each series is one worker count; each point is one dispatch-time value.
-- Uses the first SweepVariant's meeting/lock settings as the base; only
-- dispatchTime is varied across points.
runDispatchSweep : SweepConfig -> Int -> List DispatchSweepSeries
runDispatchSweep cfg maxDispatch =
    let
        baseVariant =
            List.head cfg.variants
                |> Maybe.withDefault
                    { label           = ""
                    , dispatchTime    = 1
                    , meetingEvery    = 0
                    , meetingLen      = 0
                    , commLockTime    = 0
                    , gracefulMeeting = False
                    }
    in
    List.range 1 cfg.maxWorkers
        |> List.map
            (\n ->
                { workers = n
                , points  =
                    List.range 0 maxDispatch
                        |> List.map
                            (\dt ->
                                let
                                    variant =
                                        { baseVariant | dispatchTime = dt }

                                    result =
                                        toTopologyAndState (buildScenario cfg variant n)
                                in
                                case result of
                                    Ok ( topo, state ) ->
                                        let
                                            stats =
                                                Ensemble.run
                                                    { replicas = cfg.replicas
                                                    , duration = cfg.duration
                                                    }
                                                    topo
                                                    state
                                        in
                                        { dispatchTime  = dt
                                        , throughput    = stats.throughput
                                        , cycleTime     = stats.avgCycleTime
                                        , rawThroughput = stats.rawThroughput
                                        , rawCycleTime  = stats.rawCycleTime
                                        }

                                    Err _ ->
                                        { dispatchTime  = dt
                                        , throughput    = zeroDist
                                        , cycleTime     = zeroDist
                                        , rawThroughput = []
                                        , rawCycleTime  = []
                                        }
                            )
                }
            )


-- Run one (variant, workerCount) combination → one SweepPoint.
runOnePoint : SweepConfig -> SweepVariant -> Int -> SweepPoint
runOnePoint cfg variant n =
    case toTopologyAndState (buildScenario cfg variant n) of
        Ok ( topo, state ) ->
            let
                stats =
                    Ensemble.runForSweep
                        { replicas = cfg.replicas
                        , duration = cfg.duration
                        }
                        topo
                        state
            in
            { workers       = n
            , throughput    = stats.throughput
            , cycleTime     = stats.avgCycleTime
            , rawThroughput = stats.rawThroughput
            , rawCycleTime  = stats.rawCycleTime
            }

        Err _ ->
            { workers       = n
            , throughput    = zeroDist
            , cycleTime     = zeroDist
            , rawThroughput = []
            , rawCycleTime  = []
            }


runVariant : SweepConfig -> SweepVariant -> SweepResult
runVariant cfg variant =
    { variant = variant
    , points  = List.range 1 cfg.maxWorkers |> List.map (runOnePoint cfg variant)
    }


{-| Process one worker count across all variants — one call per JS frame in the
step loop. Returns one SweepPoint per variant (same order as cfg.variants).
-}
stepWorkerCount : SweepConfig -> Int -> List SweepPoint
stepWorkerCount cfg n =
    List.map (\variant -> runOnePoint cfg variant n) cfg.variants


{-| Process one worker count for the dispatch-time sweep — one call per JS frame.
Returns one DispatchSweepSeries covering dispatch times 0..maxDispatch.
-}
stepDispatchWorker : SweepConfig -> Int -> Int -> DispatchSweepSeries
stepDispatchWorker cfg maxDispatch n =
    let
        baseVariant =
            List.head cfg.variants
                |> Maybe.withDefault
                    { label           = ""
                    , dispatchTime    = 1
                    , meetingEvery    = 0
                    , meetingLen      = 0
                    , commLockTime    = 0
                    , gracefulMeeting = False
                    }
    in
    { workers = n
    , points  =
        List.range 0 maxDispatch
            |> List.map
                (\dt ->
                    let
                        variant = { baseVariant | dispatchTime = dt }
                    in
                    case toTopologyAndState (buildScenario cfg variant n) of
                        Ok ( topo, state ) ->
                            let
                                stats =
                                    Ensemble.run
                                        { replicas = cfg.replicas
                                        , duration = cfg.duration
                                        }
                                        topo
                                        state
                            in
                            { dispatchTime  = dt
                            , throughput    = stats.throughput
                            , cycleTime     = stats.avgCycleTime
                            , rawThroughput = stats.rawThroughput
                            , rawCycleTime  = stats.rawCycleTime
                            }

                        Err _ ->
                            { dispatchTime  = dt
                            , throughput    = zeroDist
                            , cycleTime     = zeroDist
                            , rawThroughput = []
                            , rawCycleTime  = []
                            }
                )
    }


zeroDist : Distribution
zeroDist =
    { mean = 0, stdDev = 0, min = 0, p05 = 0, p50 = 0, p95 = 0, max = 0 }


-- ── Scenario builder ──────────────────────────────────────────────────────────

{-| Generate a homogeneous-worker scenario for n workers.

  Topology:
    Source → HoldingQueue → Dispatcher → [WorkerQueue_i → Worker_i] → OutputQueue → Sink
    + optional Interrupt node (if meetings scheduled)

  Node IDs:
    1 = source, 2 = dispatcher, 3..(n+2) = workers, (n+3) = sink
    (n+4) = interrupt (only when meetings > 0)

  Queue IDs:
    1 = holding, 2..(n+1) = per-worker queues, (n+2) = output
-}
buildScenario : SweepConfig -> SweepVariant -> Int -> ScenarioConfig
buildScenario cfg variant n =
    let
        -- IDs
        dispId       = 2
        workerIds    = List.range 3 (n + 2)
        sinkId       = n + 3
        interruptId  = n + 4

        holdQId      = 1
        workerQIds   = List.range 2 (n + 1)
        outputQId    = n + 2

        -- Layout: workers spread vertically around y=200
        workerY i =
            if n == 1 then
                200.0
            else
                80.0 + toFloat i * 240.0 / toFloat (n - 1)

        -- ── Nodes ───────────────────────────────────────────────────────────

        sourceNode : NodeSpec
        sourceNode =
            { id    = 1
            , kind  = SourceSpec
                { arrivalRate     = cfg.arrivalRate
                , priorityWeights = [ ( Normal, 1.0 ) ]
                }
            , label = "Arrivals"
            , x = 70.0, y = 200.0, z = 0.0, h = 1.0
            }

        dispNode : NodeSpec
        dispNode =
            { id    = dispId
            , kind  = DispatcherSpec
                { rule        = ShortestQueue
                , serviceTime =
                    if variant.dispatchTime <= 0 then
                        Nothing
                    else if cfg.stochastic then
                        -- Exponential dispatch (Python-faithful): a single serial
                        -- M/M/1 bottleneck whose variance dominates at saturation.
                        Just (Exponential (1.0 / toFloat variant.dispatchTime))
                    else
                        Just (Deterministic variant.dispatchTime)
                }
            , label = "Dispatcher"
            , x = 260.0, y = 200.0, z = 0.0, h = 1.2
            }

        workerNodes : List NodeSpec
        workerNodes =
            List.indexedMap
                (\i wid ->
                    { id    = wid
                    , kind  = WorkerSpec
                        { serviceTime =
                            if cfg.stochastic then
                                -- Exponential with the same mean as the log-normal (CV 1.0 vs ~0.3),
                                -- matching the Python USL study's expovariate service times.
                                Exponential (1.0 / e ^ (cfg.serviceTimeMu + cfg.serviceTimeSig ^ 2 / 2))
                            else
                                LogNormal cfg.serviceTimeMu cfg.serviceTimeSig
                        , preemptive  = False
                        , signoff     =
                            if variant.commLockTime > 0 then Just "coordinator"
                            else Nothing
                        }
                    , label = "Worker " ++ String.fromInt (i + 1)
                    , x = 500.0, y = workerY i, z = 0.0, h = 1.0
                    }
                )
                workerIds

        sinkNode : NodeSpec
        sinkNode =
            { id    = sinkId
            , kind  = SinkSpec
            , label = "Sink"
            , x = 720.0, y = 200.0, z = 0.0, h = 1.0
            }

        interruptNodes : List NodeSpec
        interruptNodes =
            if variant.meetingEvery > 0 then
                [ { id    = interruptId
                  , kind  = InterruptSpec
                  , label = "All-Hands"
                  , x = 260.0, y = 50.0, z = 0.0, h = 0.5
                  }
                ]
            else
                []

        -- ── Queues ──────────────────────────────────────────────────────────

        holdQueue : QueueSpec
        holdQueue =
            { id         = holdQId
            , label      = "Holding"
            , x          = 165.0
            , y          = 200.0
            , z          = 0.0
            , h          = 0.4
            , capacity   = cfg.holdingCap
            , discipline = Queue.FIFO
            , overflow   = Queue.Block
            }

        workerQueues : List QueueSpec
        workerQueues =
            List.indexedMap
                (\i wqId ->
                    { id         = wqId
                    , label      = "Q" ++ String.fromInt (i + 1)
                    , x          = 385.0
                    , y          = workerY i
                    , z          = 0.0
                    , h          = 0.4
                    , capacity   = 2
                    , discipline = Queue.FIFO
                    , overflow   = Queue.Block
                    }
                )
                workerQIds

        outputQueue : QueueSpec
        outputQueue =
            { id         = outputQId
            , label      = "Output"
            , x          = 620.0
            , y          = 200.0
            , z          = 0.0
            , h          = 0.4
            , capacity   = cfg.holdingCap
            , discipline = Queue.FIFO
            , overflow   = Queue.Block
            }

        -- ── Edges ───────────────────────────────────────────────────────────

        nid s = "node:"  ++ String.fromInt s
        qid s = "queue:" ++ String.fromInt s

        edges : List EdgeSpec
        edges =
            [ { from = nid 1,       to = qid holdQId  }
            , { from = qid holdQId, to = nid dispId   }
            ]
            ++ List.map (\q -> { from = nid dispId, to = qid q }) workerQIds
            ++ List.map2 (\q w -> { from = qid q, to = nid w }) workerQIds workerIds
            ++ List.map (\w -> { from = nid w, to = qid outputQId }) workerIds
            ++ [ { from = qid outputQId, to = nid sinkId } ]

        -- ── Locks (communication) ────────────────────────────────────────────

        locks : List LockSpec
        locks =
            if variant.commLockTime > 0 then
                [ { id          = "coordinator"
                  , label       = "Coordinator"
                  , capacity    = 1
                  , serviceTime = Deterministic variant.commLockTime
                  }
                ]
            else
                []

        -- ── Scheduled events (meetings) ──────────────────────────────────────

        scheduledEvents : List ScheduledEventSpec
        scheduledEvents =
            if variant.meetingEvery <= 0 then
                []
            else if cfg.stochastic then
                -- One recurring stochastic meeting: 'at' = mean interval, 'duration'
                -- = mean duration; the engine samples random exponential gaps.
                [ { at         = variant.meetingEvery
                  , kind       = InterruptEvent
                  , duration   = variant.meetingLen
                  , graceful   = variant.gracefulMeeting
                  , label      = Just "All-Hands"
                  , stochastic = True
                  , grip       = cfg.meetingGrip
                  }
                ]
            else
                List.range 1 (cfg.duration // variant.meetingEvery)
                    |> List.map
                        (\k ->
                            { at              = k * variant.meetingEvery
                            , kind            = InterruptEvent
                            , duration        = variant.meetingLen
                            , graceful        = variant.gracefulMeeting
                            , label           = Just "All-Hands"
                            , stochastic      = False
                            , grip            = 0.0
                            }
                        )
    in
    { meta =
        { id    = "sweep-n" ++ String.fromInt n
        , title = "Sweep"
        , theme = "plain"
        , seed  = cfg.seed
        , speed = 10.0
        }
    , nodes           = sourceNode :: dispNode :: workerNodes ++ (sinkNode :: interruptNodes)
    , queues          = holdQueue :: workerQueues ++ [ outputQueue ]
    , edges           = edges
    , locks           = locks
    , scheduledEvents = scheduledEvents
    }
