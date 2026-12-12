module Engine exposing
    ( processNextEvent
    , advanceUntil
    , advanceUntilCapped
    , drainAll
    , drainBounded
    )

import Dict
import Event exposing (Event, EventType(..), event)
import EventTime exposing (EventTime(..), addTimes, compareTimes)
import Id exposing (JobID(..), LockID(..), NodeID(..), QueueID(..))
import Job exposing (Job, Priority(..), priorityRank, newJob)
import Lock exposing (AcquireResult(..))
import Node exposing (DispatcherConfig, DispatchRule(..), NodeData, NodeKind(..), NodeState(..))
import Queue exposing (EnqueueResult(..))
import Random
import ServiceTime
import SimState exposing (SimState)
import Topology exposing (Topology)


-- ── Public API ────────────────────────────────────────────────────────────────

processNextEvent : Topology -> SimState -> SimState
processNextEvent topo state =
    case SimState.popNextEvent state of
        Nothing ->
            state

        Just ( evt, state1 ) ->
            handleEvent topo evt (SimState.logEvent evt state1)


advanceUntil : EventTime -> Topology -> SimState -> SimState
advanceUntil deadline topo state =
    case state.eventQueue of
        [] ->
            state

        next :: _ ->
            if compareTimes next.time deadline == GT then
                state
            else
                advanceUntil deadline topo (processNextEvent topo state)


-- Advance to `deadline` but process at most `maxEvents` events.
-- Useful for the animation loop: keeps each frame bounded even at high speed.
advanceUntilCapped : Int -> EventTime -> Topology -> SimState -> SimState
advanceUntilCapped maxEvents deadline topo state =
    if maxEvents <= 0 then
        state
    else
        case state.eventQueue of
            [] ->
                state

            next :: _ ->
                if compareTimes next.time deadline == GT then
                    state
                else
                    advanceUntilCapped (maxEvents - 1) deadline topo (processNextEvent topo state)


-- Drain at most maxEvents events (prevents infinite loops when Source nodes
-- keep scheduling new arrivals).
drainAll : Topology -> SimState -> SimState
drainAll =
    drainBounded 100000


drainBounded : Int -> Topology -> SimState -> SimState
drainBounded maxEvents topo state =
    if maxEvents <= 0 then
        state
    else
        case state.eventQueue of
            [] ->
                state
            _ ->
                drainBounded (maxEvents - 1) topo (processNextEvent topo state)


-- ── Dispatch ──────────────────────────────────────────────────────────────────

handleEvent : Topology -> Event -> SimState -> SimState
handleEvent topo evt state =
    case evt.kind of
        JobArrived nid jid ->
            onJobArrived topo nid jid state

        ServiceComplete nid jid ->
            onServiceComplete topo nid jid state

        SignoffComplete nid lid jid ->
            onSignoffComplete topo nid lid jid state

        InterruptStarted ->
            onInterruptStarted topo state

        InterruptEnded ->
            onInterruptResumed topo state

        InterruptPending duration ->
            onInterruptPending topo duration state

        MeetingStart ->
            onMeetingStart topo state

        MeetingEnd ->
            onMeetingEnd topo state

        -- All other event types are purely informational (already logged)
        _ ->
            state


-- ── Interrupt: halt / resume workers ─────────────────────────────────────────

-- Set halted=True on every Worker; log a WorkerHalted event for each.
onInterruptStarted : Topology -> SimState -> SimState
onInterruptStarted _ state =
    Dict.foldl
        (\nid node acc ->
            case node.kind of
                Worker cfg ->
                    SimState.putNode (NodeID nid) { node | kind = Worker { cfg | halted = True } } acc
                        |> SimState.logEvent (event state.clock (WorkerHalted (NodeID nid)))

                _ ->
                    acc
        )
        state
        state.nodes


-- Clear halted=False on every Worker; log WorkerResumed; wake idle ones.
onInterruptResumed : Topology -> SimState -> SimState
onInterruptResumed topo state =
    Dict.foldl
        (\nid node acc ->
            case node.kind of
                Worker cfg ->
                    let
                        resumedNode = { node | kind = Worker { cfg | halted = False } }
                        acc1 =
                            SimState.putNode (NodeID nid) resumedNode acc
                                |> SimState.logEvent (event state.clock (WorkerResumed (NodeID nid)))
                    in
                    if node.state == Idle then
                        tryPullFromAnyQueue topo (NodeID nid) resumedNode acc1
                    else
                        acc1

                _ ->
                    acc
        )
        state
        state.nodes


-- ── Graceful interrupt: wait for workers to finish, then halt ─────────────────

-- Fired by a scheduled InterruptPending event.
-- Idle workers are halted immediately; busy workers get pendingHalt=True and
-- finish their current job before halting.  When the last pending worker
-- settles, checkGracefulComplete fires the actual InterruptStarted and
-- schedules InterruptEnded.
onInterruptPending : Topology -> Int -> SimState -> SimState
onInterruptPending topo duration state =
    let
        state1 =
            { state | gracefulInterruptDuration = Just duration }

        state2 =
            Dict.foldl
                (\nid node acc ->
                    case node.kind of
                        Worker cfg ->
                            case node.state of
                                Idle ->
                                    -- already idle: halt now and log it
                                    SimState.putNode (NodeID nid) { node | kind = Worker { cfg | halted = True } } acc
                                        |> SimState.logEvent (event acc.clock (WorkerHalted (NodeID nid)))

                                _ ->
                                    -- busy: mark as pending, will halt when service finishes
                                    SimState.putNode (NodeID nid) { node | kind = Worker { cfg | pendingHalt = True } } acc

                        _ ->
                            acc
                )
                state1
                state1.nodes
    in
    checkGracefulComplete topo state2


-- Called after any worker becomes idle during a graceful interrupt.
-- If no workers remain with pendingHalt=True, fires InterruptStarted and
-- schedules InterruptEnded from the current clock time.
checkGracefulComplete : Topology -> SimState -> SimState
checkGracefulComplete _ state =
    let
        anyPending =
            Dict.values state.nodes
                |> List.any
                    (\node ->
                        case node.kind of
                            Worker cfg -> cfg.pendingHalt
                            _          -> False
                    )
    in
    if anyPending then
        state
    else
        case state.gracefulInterruptDuration of
            Nothing ->
                state

            Just duration ->
                let
                    (EventTime t) = state.clock
                in
                { state | gracefulInterruptDuration = Nothing }
                    |> SimState.logEvent (event state.clock InterruptStarted)
                    |> SimState.scheduleEvent (event (EventTime (t + toFloat duration)) InterruptEnded)


-- ── Stochastic all-hands meetings ────────────────────────────────────────────
-- Mirrors the Python USL `AllHands` loop: meeting intervals and durations are
-- exponentially-distributed and sampled from the simulation seed, so every
-- replica gets a different number of meetings at different times for different
-- lengths.  This (unlike fixed scheduled interrupts) produces the large,
-- N-growing throughput variance seen in the Python study.

-- A meeting begins: sample a random duration and enter the *gather* phase.
-- Idle workers are captured (halted) at once.  Busy workers are captured later,
-- as they finish jobs — but with probability `grip` a finishing worker escapes
-- back to work if work is waiting, deferring the meeting.  Higher grip = slower,
-- progressive lock that strangles throughput and grows variance with N,
-- mirroring Python's `request_n_resources_and_meet` competing with the live job
-- stream.  grip = 0 collapses to a clean drain-then-halt barrier.
onMeetingStart : Topology -> SimState -> SimState
onMeetingStart topo state =
    case state.stochasticMeeting of
        Nothing ->
            state

        Just mc ->
            let
                ( dur, seed1 ) =
                    sampleExp (1.0 / max 0.01 mc.meanDuration) state.seed

                state1 =
                    { state | seed = seed1, meetingGather = Just dur }

                -- Capture all currently-idle workers immediately (no work to defer with).
                state2 =
                    Dict.foldl
                        (\nid node acc ->
                            case node.kind of
                                Worker cfg ->
                                    if node.state == Idle && not cfg.halted then
                                        SimState.putNode (NodeID nid)
                                            { node | kind = Worker { cfg | halted = True } } acc
                                            |> SimState.logEvent (event acc.clock (WorkerHalted (NodeID nid)))
                                    else
                                        acc

                                _ ->
                                    acc
                        )
                        state1
                        state1.nodes
            in
            checkGatherComplete topo state2


-- Gather completes once every worker is halted: clear the gather flag and
-- schedule the meeting's end after the sampled duration.
checkGatherComplete : Topology -> SimState -> SimState
checkGatherComplete _ state =
    case state.meetingGather of
        Nothing ->
            state

        Just dur ->
            if allWorkersHalted state then
                let
                    (EventTime t) = state.clock
                in
                { state | meetingGather = Nothing }
                    |> SimState.logEvent (event state.clock InterruptStarted)
                    |> SimState.scheduleEvent (event (EventTime (t + dur)) MeetingEnd)
            else
                state


allWorkersHalted : SimState -> Bool
allWorkersHalted state =
    Dict.values state.nodes
        |> List.all
            (\node ->
                case node.kind of
                    Worker cfg -> cfg.halted
                    _          -> True
            )


-- True if any of this node's input queues holds a job it could pull.
workAvailable : Topology -> NodeID -> SimState -> Bool
workAvailable topo nid state =
    Topology.nodeInputs nid topo
        |> List.any
            (\qid ->
                case SimState.getQueue qid state of
                    Just q  -> not (Queue.isEmpty q)
                    Nothing -> False
            )


-- A meeting ends: resume all workers, sample the next interval, schedule the
-- next meeting start.  Also serves as the t=0 bootstrap (resume is a no-op when
-- nothing is halted), kicking off the recurring loop.
onMeetingEnd : Topology -> SimState -> SimState
onMeetingEnd topo state =
    case state.stochasticMeeting of
        Nothing ->
            state

        Just mc ->
            let
                resumed =
                    onInterruptResumed topo state

                ( gap, seed1 ) =
                    sampleExp (1.0 / max 0.01 mc.meanInterval) resumed.seed

                (EventTime t) =
                    resumed.clock
            in
            { resumed | seed = seed1 }
                |> SimState.scheduleEvent (event (EventTime (t + gap)) MeetingStart)


-- ── Source: new job arrives ───────────────────────────────────────────────────

onJobArrived : Topology -> NodeID -> JobID -> SimState -> SimState
onJobArrived topo nid jid state =
    case SimState.getNode nid state of
        Just { kind } ->
            case kind of
                Source cfg ->
                    let
                        -- Sample priority from weighted list (normalised internally).
                        ( roll, seed0 ) =
                            Random.step (Random.float 0 1) state.seed

                        priority =
                            samplePriority cfg.priorityWeights roll

                        rawJob =
                            newJob jid priority 1.0 cfg.jobLabel state.clock

                        job =
                            { rawJob | history = [ ( state.clock, JobArrived nid jid ) ] }

                        -- schedule next arrival
                        ( gap, seed1 ) =
                            sampleExp cfg.arrivalRate seed0

                        ( nextJid, state1 ) =
                            SimState.nextJobID { state | seed = seed1 }

                        state2 =
                            state1
                                |> SimState.putJob job
                                |> SimState.scheduleEvent
                                    (event (addTimes state.clock (EventTime gap))
                                        (JobArrived nid nextJid)
                                    )
                    in
                    pushToOutputs topo nid job state2

                _ ->
                    state

        Nothing ->
            state


-- ── Worker: service done ──────────────────────────────────────────────────────

onServiceComplete : Topology -> NodeID -> JobID -> SimState -> SimState
onServiceComplete topo nid jid state =
    case SimState.getNode nid state of
        Just ({ kind } as node) ->
            case kind of
                Worker cfg ->
                    -- Ignore stale completions from jobs that were preempted
                    case node.state of
                        Busy currentJid _ ->
                            if currentJid /= jid then
                                state
                            else
                                case cfg.signoff of
                                    Just lid ->
                                        startSignoffRequest nid lid jid node state

                                    Nothing ->
                                        releaseJobToOutputs topo nid jid node state

                        _ ->
                            state

                Dispatcher cfg ->
                    case node.state of
                        Busy currentJid _ ->
                            if currentJid /= jid then
                                state
                            else
                                case SimState.getJob jid state of
                                    Nothing ->
                                        state

                                    Just job ->
                                        let
                                            stamped =
                                                { job | history = ( state.clock, ServiceComplete nid jid ) :: job.history }
                                        in
                                        SimState.putJob stamped state
                                            |> dispatchRoute topo nid node cfg stamped

                        _ ->
                            state

                _ ->
                    state

        Nothing ->
            state


startSignoffRequest : NodeID -> LockID -> JobID -> NodeData -> SimState -> SimState
startSignoffRequest nid lid jid node state =
    case SimState.getLock lid state of
        Nothing ->
            state

        Just lock ->
            let
                state0 =
                    case SimState.getJob jid state of
                        Just job ->
                            SimState.putJob
                                { job | history = ( state.clock, SignoffRequested nid lid jid ) :: job.history }
                                state
                        Nothing ->
                            state

                updatedNode =
                    { node | state = Signoff jid lid }

                state1 =
                    SimState.putNode nid updatedNode state0
                        |> SimState.logEvent (event state.clock (SignoffRequested nid lid jid))
            in
            case Lock.acquire nid jid lock of
                Acquired lock1 ->
                    beginSignoff nid lid jid lock1 state1

                Queued lock1 ->
                    SimState.putLock lid lock1 state1


beginSignoff : NodeID -> LockID -> JobID -> Lock.LockState -> SimState -> SimState
beginSignoff nid lid jid lock state =
    let
        ( duration, seed1 ) =
            ServiceTime.sample lock.config.serviceTime 1.0 state.seed

        completionTime =
            addTimes state.clock (EventTime duration)
    in
    { state | seed = seed1 }
        |> SimState.putLock lid lock
        |> SimState.logEvent (event state.clock (SignoffStarted nid lid jid))
        |> SimState.scheduleEvent (event completionTime (SignoffComplete nid lid jid))


-- ── Sign-off complete ─────────────────────────────────────────────────────────

onSignoffComplete : Topology -> NodeID -> LockID -> JobID -> SimState -> SimState
onSignoffComplete topo nid lid jid state =
    case ( SimState.getNode nid state, SimState.getLock lid state ) of
        ( Just node, Just lock ) ->
            let
                ( lock1, maybeWaiter ) =
                    Lock.release lock

                state1 =
                    SimState.putLock lid lock1 state

                state2 =
                    case maybeWaiter of
                        Nothing ->
                            state1

                        Just ( waiterNid, waiterJid ) ->
                            beginSignoff waiterNid lid waiterJid lock1 state1

                state3 =
                    case SimState.getJob jid state2 of
                        Just job ->
                            SimState.putJob
                                { job | history = ( state.clock, SignoffComplete nid lid jid ) :: job.history }
                                state2
                        Nothing ->
                            state2
            in
            releaseJobToOutputs topo nid jid node state3

        _ ->
            state


-- ── Shared: push job to outputs, then go idle ─────────────────────────────────

releaseJobToOutputs : Topology -> NodeID -> JobID -> NodeData -> SimState -> SimState
releaseJobToOutputs topo nid jid node state =
    case SimState.getJob jid state of
        Nothing ->
            state

        Just job ->
            let
                stamped =
                    { job | history = ( state.clock, ServiceComplete nid jid ) :: job.history }
            in
            SimState.putJob stamped state
                |> pushToOutputs topo nid stamped
                |> becomeIdle topo nid node


pushToOutputs : Topology -> NodeID -> Job -> SimState -> SimState
pushToOutputs topo nid job state =
    tryQueues topo job (Topology.nodeOutputs nid topo) state


{-| Like tryQueues but returns whether the job was actually forwarded.
Returns False only when every candidate queue returned WasBlocked. -}
tryRoute : Topology -> Job -> List QueueID -> SimState -> ( Bool, SimState )
tryRoute topo job qids state =
    case qids of
        [] ->
            ( False, state )

        qid :: rest ->
            case SimState.getQueue qid state of
                Nothing ->
                    tryRoute topo job rest state

                Just queue ->
                    case Queue.enqueue job queue of
                        Enqueued queue1 ->
                            ( True
                            , state
                                |> SimState.putQueue qid queue1
                                |> SimState.logEvent (event state.clock (JobEnqueued qid job.id))
                                |> wakeConsumers topo qid
                            )

                        WasBlocked ->
                            tryRoute topo job rest state

                        DroppedExisting droppedID queue1 ->
                            ( True
                            , state
                                |> SimState.putQueue qid queue1
                                |> SimState.logEvent (event state.clock (JobDropped qid droppedID))
                                |> SimState.logEvent (event state.clock (JobEnqueued qid job.id))
                                |> wakeConsumers topo qid
                            )

                        DroppedIncoming ->
                            ( True
                            , state
                                |> SimState.logEvent (event state.clock (JobDropped qid job.id))
                            )


tryQueues : Topology -> Job -> List QueueID -> SimState -> SimState
tryQueues topo job qids state =
    Tuple.second (tryRoute topo job qids state)


-- After a job enters a queue, wake consumers:
--   • Idle Workers pull immediately (unless interrupted).
--   • Busy preemptive Workers may be displaced by a higher-priority arrival.
--   • Non-Worker nodes (Dispatcher, Sink) always pull when idle.
wakeConsumers : Topology -> QueueID -> SimState -> SimState
wakeConsumers topo qid state =
    List.foldl
        (\nid acc ->
            case SimState.getNode nid acc of
                Just node ->
                    case ( node.state, node.kind ) of
                        ( Idle, Worker cfg ) ->
                            if cfg.halted || cfg.pendingHalt || acc.gracefulInterruptDuration /= Nothing then
                                acc
                            else
                                tryPullFromQueue topo nid node qid acc

                        ( Busy busyJid _, Worker cfg ) ->
                            if cfg.preemptive && not cfg.halted then
                                tryPreempt topo nid node busyJid qid acc
                            else
                                acc

                        ( Idle, _ ) ->
                            tryPullFromQueue topo nid node qid acc

                        _ ->
                            acc

                Nothing ->
                    acc
        )
        state
        (Topology.queueConsumers qid topo)


-- Attempt to preempt a busy worker if the head of qid has strictly higher priority.
-- On preemption: dequeue the incoming job, re-enqueue the displaced job, start service.
tryPreempt : Topology -> NodeID -> NodeData -> JobID -> QueueID -> SimState -> SimState
tryPreempt topo nid workerNode busyJid qid state =
    case ( SimState.getJob busyJid state, SimState.getQueue qid state ) of
        ( Just busyJob, Just queue ) ->
            case Queue.peek queue of
                Nothing ->
                    state

                Just incomingJob ->
                    if priorityRank incomingJob.priority > priorityRank busyJob.priority then
                        case Queue.dequeue queue of
                            Nothing ->
                                state

                            Just ( dequeued, queue1 ) ->
                                let
                                    state1 =
                                        state
                                            |> SimState.putQueue qid queue1
                                            |> SimState.logEvent (event state.clock (JobDequeued qid nid dequeued.id))
                                            |> SimState.logEvent (event state.clock (ServicePreempted nid busyJid))

                                    -- Put the displaced job back in the queue
                                    state2 =
                                        case SimState.getQueue qid state1 of
                                            Just q ->
                                                case Queue.enqueue busyJob q of
                                                    Enqueued q1 ->
                                                        state1
                                                            |> SimState.putQueue qid q1
                                                            |> SimState.logEvent (event state1.clock (JobEnqueued qid busyJob.id))

                                                    _ ->
                                                        state1

                                            Nothing ->
                                                state1
                                in
                                startService topo nid { workerNode | state = Idle } dequeued state2
                    else
                        state

        _ ->
            state


becomeIdle : Topology -> NodeID -> NodeData -> SimState -> SimState
becomeIdle topo nid node state =
    case node.kind of
        Worker cfg ->
            if cfg.pendingHalt then
                -- Graceful interrupt: this worker just finished its last job before halting.
                let
                    haltedNode = { node | state = Idle, kind = Worker { cfg | pendingHalt = False, halted = True } }
                    state1     = SimState.putNode nid haltedNode state
                                    |> SimState.logEvent (event state.clock (WorkerHalted nid))
                in
                checkGracefulComplete topo state1

            else if cfg.halted then
                SimState.putNode nid { node | state = Idle } state

            else
                case state.meetingGather of
                    Just _ ->
                        gatherWorker topo nid node cfg state

                    Nothing ->
                        let idleNode = { node | state = Idle }
                        in  SimState.putNode nid idleNode state
                                |> tryPullFromAnyQueue topo nid idleNode

        _ ->
            let idleNode = { node | state = Idle }
            in  SimState.putNode nid idleNode state
                    |> tryPullFromAnyQueue topo nid idleNode


-- During a meeting's gather phase, a worker that just finished either escapes
-- back to work (probability = grip, only if work is waiting) or is captured
-- (halted) for the meeting.  Capture advances the barrier toward completion.
gatherWorker : Topology -> NodeID -> NodeData -> Node.WorkerConfig -> SimState -> SimState
gatherWorker topo nid node cfg state =
    let
        idleNode =
            { node | state = Idle }

        grip =
            state.stochasticMeeting |> Maybe.map .grip |> Maybe.withDefault 0.0

        -- Cap escape probability below 1 so capture always makes progress.
        escapeProb =
            0.9 * clamp 0.0 1.0 grip

        ( roll, seed1 ) =
            Random.step (Random.float 0.0 1.0) state.seed
    in
    if workAvailable topo nid state && roll < escapeProb then
        -- Escape: keep working, deferring the meeting.
        SimState.putNode nid idleNode { state | seed = seed1 }
            |> tryPullFromAnyQueue topo nid idleNode

    else
        -- Captured: halt for the meeting, then check if the barrier is complete.
        let
            haltedNode = { node | state = Idle, kind = Worker { cfg | halted = True } }
        in
        SimState.putNode nid haltedNode { state | seed = seed1 }
            |> SimState.logEvent (event state.clock (WorkerHalted nid))
            |> checkGatherComplete topo


-- Try each of the node's input queues in order; pull from the first non-empty one.
tryPullFromAnyQueue : Topology -> NodeID -> NodeData -> SimState -> SimState
tryPullFromAnyQueue topo nid node state =
    List.foldl
        (\qid ( done, s ) ->
            if done then
                ( done, s )
            else
                case SimState.getQueue qid s of
                    Just q ->
                        if Queue.isEmpty q then
                            ( False, s )
                        else
                            ( True, tryPullFromQueue topo nid node qid s )

                    Nothing ->
                        ( False, s )
        )
        ( False, state )
        (Topology.nodeInputs nid topo)
        |> Tuple.second


tryPullFromQueue : Topology -> NodeID -> NodeData -> QueueID -> SimState -> SimState
tryPullFromQueue topo nid node qid state =
    case SimState.getQueue qid state of
        Nothing ->
            state

        Just queue ->
            case Queue.dequeue queue of
                Nothing ->
                    state

                Just ( queueCopy, queue1 ) ->
                    -- Use the store copy so history stamped since enqueue is included
                    let
                        job =
                            SimState.getJob queueCopy.id state |> Maybe.withDefault queueCopy
                    in
                    SimState.putQueue qid queue1 state
                        |> SimState.logEvent (event state.clock (JobDequeued qid nid job.id))
                        |> startService topo nid { node | state = Idle } job
                        -- A slot opened in qid; wake any dispatcher blocked waiting to push there
                        |> wakeBlockedProducers topo qid


{-| When a queue slot opens up, retry any Dispatcher that was blocked trying
to push to that queue. -}
wakeBlockedProducers : Topology -> QueueID -> SimState -> SimState
wakeBlockedProducers topo freedQid state =
    Dict.foldl
        (\rawNid node acc ->
            case ( node.state, node.kind ) of
                ( Blocked jid, Dispatcher cfg ) ->
                    if List.member freedQid (Topology.nodeOutputs (NodeID rawNid) topo) then
                        case SimState.getJob jid acc of
                            Nothing ->
                                acc

                            Just job ->
                                dispatchRoute topo (NodeID rawNid) node cfg job acc

                    else
                        acc

                _ ->
                    acc
        )
        state
        state.nodes


startService : Topology -> NodeID -> NodeData -> Job -> SimState -> SimState
startService topo nid node job state =
    case node.kind of
        Worker cfg ->
            scheduleService nid node job cfg.serviceTime state

        Dispatcher cfg ->
            case cfg.serviceTime of
                Nothing -> dispatchRoute topo nid node cfg job state
                Just st -> scheduleService nid node job st state

        Sink ->
            let
                completed =
                    { job | history = ( state.clock, JobArrived nid job.id ) :: job.history }
            in
            state
                |> SimState.completeJob completed
                |> SimState.logEvent (event state.clock (JobArrived nid job.id))

        _ ->
            state


{-| Stamp the job, sample a duration, set the node Busy, and schedule
ServiceComplete. Used by both Worker and timed-Dispatcher paths. -}
scheduleService : NodeID -> NodeData -> Job -> ServiceTime.ServiceTime -> SimState -> SimState
scheduleService nid node job st state =
    let
        stamped =
            { job | history = ( state.clock, ServiceStarted nid job.id ) :: job.history }

        ( duration, seed1 ) =
            ServiceTime.sample st stamped.size state.seed

        completionTime =
            addTimes state.clock (EventTime duration)

        busyNode =
            { node | state = Busy stamped.id completionTime }
    in
    { state | seed = seed1 }
        |> SimState.putJob stamped
        |> SimState.putNode nid busyNode
        |> SimState.logEvent (event state.clock (ServiceStarted nid stamped.id))
        |> SimState.scheduleEvent (event completionTime (ServiceComplete nid stamped.id))


-- ── Dispatcher routing ───────────────────────────────────────────────────────

{-| Compute output order, route job, persist updated cfg, then become idle. -}
dispatchRoute : Topology -> NodeID -> NodeData -> DispatcherConfig -> Job -> SimState -> SimState
dispatchRoute topo nid node cfg job state =
    let
        outputs =
            Topology.nodeOutputs nid topo

        byLength qid =
            SimState.getQueue qid state |> Maybe.map Queue.size |> Maybe.withDefault 0

        ( orderedQueues, updatedCfg, seed1 ) =
            case cfg.rule of
                ShortestQueue ->
                    ( List.sortBy byLength outputs, cfg, state.seed )

                RoundRobin ->
                    let
                        n   = max 1 (List.length outputs)
                        idx = modBy n cfg.roundRobinIndex
                    in
                    ( List.drop idx outputs ++ List.take idx outputs
                    , { cfg | roundRobinIndex = cfg.roundRobinIndex + 1 }
                    , state.seed
                    )

                RandomChoice ->
                    let
                        n                = max 1 (List.length outputs)
                        ( idx, newSeed ) = Random.step (Random.int 0 (n - 1)) state.seed
                    in
                    ( List.drop idx outputs ++ List.take idx outputs
                    , cfg
                    , newSeed
                    )

        ( routed, state1 ) =
            tryRoute topo job orderedQueues { state | seed = seed1 }
    in
    if routed then
        let
            routedNode =
                { node | kind = Dispatcher updatedCfg, state = Idle }

            state2 =
                SimState.putNode nid routedNode state1
        in
        tryPullFromAnyQueue topo nid routedNode state2

    else
        -- All output queues full; hold the job and wait for a slot to open
        SimState.putNode nid { node | kind = Dispatcher updatedCfg, state = Blocked job.id } state1


-- ── Utility ───────────────────────────────────────────────────────────────────

{-| Pick a priority from a weighted list using a pre-drawn [0,1) roll.
Weights are normalised to sum to 1.0; negative weights are clamped to 0.
Falls back to Normal if the list is empty or all weights are zero. -}
samplePriority : List ( Priority, Float ) -> Float -> Priority
samplePriority weights roll =
    let
        total =
            List.foldl (\( _, w ) acc -> acc + max 0 w) 0 weights
    in
    if total <= 0 then
        Normal
    else
        let
            go remaining cum =
                case remaining of
                    [] ->
                        Normal

                    ( prio, w ) :: rest ->
                        let newCum = cum + max 0 w / total
                        in
                        if roll < newCum then prio
                        else go rest newCum
        in
        go weights 0


-- Exponential inter-arrival sampling for Source nodes (Poisson process).
-- Service time sampling is handled by ServiceTime.sample.
sampleExp : Float -> Random.Seed -> ( Float, Random.Seed )
sampleExp rate seed =
    let
        ( u, seed1 ) =
            Random.step (Random.float 0.001 1.0) seed

        gap =
            max 0.01 (negate (logBase e u) / max 0.001 rate)
    in
    ( gap, seed1 )
