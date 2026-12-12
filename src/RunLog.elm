module RunLog exposing (export, encode)

{-| Export a simulation run as an "elm-des-runlog" JSON document.

See docs/event-log-format.md.  The exporter is read-only: it runs a scenario
to a deadline and serialises the resulting event log, so offline renderers
(e.g. the Godot replay in godot/) can replay the run without any simulation logic.
-}

import Dict
import Event exposing (Event, EventType(..))
import EventTime exposing (EventTime(..), eventTimeValue)
import Id exposing (JobID(..), LockID(..), NodeID(..), QueueID(..))
import Job exposing (Job, Priority(..))
import Json.Decode as D
import Json.Encode as E
import Metrics
import ScenarioConfig
import SimState exposing (SimState)
import Engine


{-| Run `scenarioJson` until `duration` and return the run log as a JSON string.
`seed` overrides the scenario's seed (use it to pick a replica); `replica` is
only recorded as metadata.
-}
export :
    { scenarioJson : String
    , seed : Maybe Int
    , replica : Maybe Int
    , duration : Float
    }
    -> Result String String
export args =
    ScenarioConfig.decode args.scenarioJson
        |> Result.andThen
            (\cfg0 ->
                let
                    meta0 =
                        cfg0.meta

                    cfg =
                        { cfg0 | meta = { meta0 | seed = Maybe.withDefault meta0.seed args.seed } }
                in
                ScenarioConfig.toTopologyAndState cfg
                    |> Result.andThen
                        (\( topo, state0 ) ->
                            D.decodeString D.value args.scenarioJson
                                |> Result.mapError D.errorToString
                                |> Result.map
                                    (\scenarioValue ->
                                        let
                                            final =
                                                Engine.advanceUntil (EventTime args.duration) topo state0
                                        in
                                        encode
                                            { scenarioId = cfg.meta.id
                                            , seed = cfg.meta.seed
                                            , replica = args.replica
                                            , duration = args.duration
                                            , scenario = scenarioValue
                                            }
                                            final
                                            |> E.encode 0
                                    )
                        )
            )


{-| Encode a finished SimState (event log must have been recorded). -}
encode :
    { scenarioId : String
    , seed : Int
    , replica : Maybe Int
    , duration : Float
    , scenario : E.Value
    }
    -> SimState
    -> E.Value
encode info state =
    let
        events =
            List.reverse state.eventLog

        metrics =
            Metrics.compute state
    in
    E.object
        [ ( "format", E.string "elm-des-runlog" )
        , ( "version", E.int 1 )
        , ( "run"
          , E.object
                [ ( "scenario", E.string info.scenarioId )
                , ( "seed", E.int info.seed )
                , ( "replica", Maybe.map E.int info.replica |> Maybe.withDefault E.null )
                , ( "duration", E.float info.duration )
                , ( "timeUnit", E.string "tick" )
                ]
          )
        , ( "scenario", info.scenario )
        , ( "jobs", encodeJobs state )
        , ( "events", E.list encodeEvent events )
        , ( "summary"
          , E.object
                [ ( "completedJobs", E.int (Dict.size state.completedJobs) )
                , ( "throughput", E.float metrics.throughput )
                , ( "avgCycleTime", E.float metrics.avgCycleTime )
                , ( "p95CycleTime", E.float metrics.p95CycleTime )
                , ( "meetings", E.int (List.length (List.filter isMeetingStart events)) )
                ]
          )
        ]


isMeetingStart : Event -> Bool
isMeetingStart e =
    e.kind == MeetingStart


encodeJobs : SimState -> E.Value
encodeJobs state =
    Dict.union state.jobs state.completedJobs
        |> Dict.toList
        |> List.map (\( id, job ) -> ( String.fromInt id, encodeJob job ))
        |> E.object


encodeJob : Job -> E.Value
encodeJob job =
    E.object
        [ ( "priority", E.string (priorityName job.priority) )
        , ( "label", E.string job.label )
        , ( "size", E.float job.size )
        , ( "arrivedAt", E.float (eventTimeValue job.arrivedAt) )
        ]


priorityName : Priority -> String
priorityName p =
    case p of
        Low ->
            "low"

        Normal ->
            "normal"

        High ->
            "high"

        Critical ->
            "critical"


encodeEvent : Event -> E.Value
encodeEvent e =
    let
        base name fields =
            E.object (( "t", E.float (eventTimeValue e.time) ) :: ( "type", E.string name ) :: fields)

        node (NodeID n) =
            ( "node", E.int n )

        queue (QueueID q) =
            ( "queue", E.int q )

        lock (LockID l) =
            ( "lock", E.string l )

        job (JobID j) =
            ( "job", E.int j )
    in
    case e.kind of
        JobArrived n j ->
            base "job-arrived" [ node n, job j ]

        ServiceStarted n j ->
            base "service-started" [ node n, job j ]

        ServiceComplete n j ->
            base "service-complete" [ node n, job j ]

        ServicePreempted n j ->
            base "service-preempted" [ node n, job j ]

        JobEnqueued q j ->
            base "job-enqueued" [ queue q, job j ]

        JobDequeued q n j ->
            base "job-dequeued" [ queue q, node n, job j ]

        JobBlocked q j ->
            base "job-blocked" [ queue q, job j ]

        JobDropped q j ->
            base "job-dropped" [ queue q, job j ]

        SignoffRequested n l j ->
            base "signoff-requested" [ node n, lock l, job j ]

        SignoffStarted n l j ->
            base "signoff-started" [ node n, lock l, job j ]

        SignoffComplete n l j ->
            base "signoff-complete" [ node n, lock l, job j ]

        InterruptStarted ->
            base "interrupt-started" []

        InterruptEnded ->
            base "interrupt-ended" []

        InterruptPending d ->
            base "interrupt-pending" [ ( "duration", E.int d ) ]

        MeetingStart ->
            base "meeting-start" []

        MeetingEnd ->
            base "meeting-end" []

        WorkerHalted n ->
            base "worker-halted" [ node n ]

        WorkerResumed n ->
            base "worker-resumed" [ node n ]
