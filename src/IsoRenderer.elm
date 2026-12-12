module IsoRenderer exposing
    ( viewScene
    , viewStarfield
    , viewAlert
    , viewLegend
    , JobIsoData
    , nodeToObjects
    , queueToObjects
    , edgeToObjects
    )

{-| Converts simulation state + ScenarioConfig into SceneObjects, then renders
them via SceneObject.renderAll. Wired into Des.Scenario when isometric
rendering is requested.
-}

import Camera exposing (Camera)
import Dict
import Id exposing (JobID(..), NodeID(..), QueueID(..))
import IsoTheme exposing (IsoTheme, floorBounds, priorityColor, priorityScale, smilPulse)
import Job exposing (Priority(..))
import Metrics exposing (NodeMetrics, QueueMetrics, SystemMetrics)
import Node exposing (NodeState(..))
import Queue
import ScenarioConfig exposing (EdgeSpec, NodeSpec, QueueSpec, ScenarioConfig)
import SceneObject exposing (SceneObject, SceneShape(..), renderAll)
import SimState exposing (SimState)
import Svg exposing (Svg)
import Svg.Attributes as SA
import Theme.Expanse exposing (expanseTheme)
import Theme.Plain exposing (plainTheme)


resolveTheme : String -> IsoTheme msg
resolveTheme name =
    case name of
        "expanse" -> expanseTheme
        _         -> plainTheme


-- ── Types ─────────────────────────────────────────────────────────────────────

type alias JobIsoData =
    { x        : Float
    , y        : Float
    , tx       : Float
    , ty       : Float
    , inTransit : Bool
    , priority  : Priority
    , arcY     : Float
    }


-- ── Scene entry point ─────────────────────────────────────────────────────────

viewScene
    : Camera
    -> ScenarioConfig
    -> SimState
    -> SystemMetrics
    -> Dict.Dict Int JobIsoData
    -> Dict.Dict Int Float
    -> Dict.Dict Int Float
    -> Dict.Dict Int Float
    -> Svg msg
viewScene cam cfg state metrics jobPositions dropFlash nodeFlash preemptFlash =
    let
        theme = resolveTheme cfg.meta.theme

        nodeObjects =
            cfg.nodes
                |> List.concatMap
                    (\spec ->
                        let
                            nm = Dict.get spec.id metrics.nodes |> Maybe.withDefault emptyNodeMetrics
                            ns = SimState.getNode (NodeID spec.id) state |> Maybe.map .state
                        in
                        nodeToObjects theme spec nm ns
                    )

        queueObjects =
            cfg.queues
                |> List.concatMap
                    (\spec ->
                        let
                            qm    = Dict.get spec.id metrics.queues |> Maybe.withDefault emptyQueueMetrics
                            prios = SimState.getQueue (QueueID spec.id) state
                                        |> Maybe.map (\q -> List.map .priority (Queue.toList q))
                                        |> Maybe.withDefault []
                        in
                        queueToObjects theme spec prios qm
                    )

        edgeObjects =
            cfg.edges |> List.concatMap (edgeToObjects cfg)

        -- Assign each enqueued job a slot inside its queue tube.
        -- Uses the authoritative SimState queue membership (not position heuristics)
        -- so ships at nearby docks are never mistakenly counted as queued.
        queueSlots =
            cfg.queues
                |> List.foldl
                    (\qspec acc ->
                        let
                            qwx  = qspec.x / 48.0
                            qwz  = qspec.y / 48.0
                            barW = toFloat qspec.capacity * 0.4
                            lx   = qwx - barW / 2.0
                            -- job IDs actually in this queue according to SimState
                            enqueuedIds =
                                SimState.getQueue (QueueID qspec.id) state
                                    |> Maybe.map (Queue.toList >> List.map (.id >> (\(Id.JobID n) -> n)))
                                    |> Maybe.withDefault []
                                    |> List.sort
                        in
                        List.indexedMap
                            (\i jobId ->
                                ( jobId
                                , { slotX = lx + (toFloat i + 0.5) * 0.4
                                  , tubeY = qspec.h / 2.0
                                  , tubeZ = qwz
                                  }
                                )
                            )
                            enqueuedIds
                            |> List.foldl (\( id, info ) d -> Dict.insert id info d) acc
                    )
                    Dict.empty

        jobDots =
            Dict.toList jobPositions
                |> List.concatMap
                    (\( jobId, job ) ->
                        let
                            baseX = job.x / 48.0
                            baseZ = job.y / 48.0

                            -- Flight height: queue tube centre when either end is a
                            -- queue (ship skims straight through the conduit);
                            -- full arc only for node-to-node hops.
                            transitY =
                                if not job.inTransit then
                                    0.6
                                else
                                    cfg.queues
                                        |> List.filterMap
                                            (\q ->
                                                if abs (q.x - job.x) < 5 && abs (q.y - job.y) < 5 then
                                                    Just (q.h / 2.0)
                                                else if abs (q.x - job.tx) < 5 && abs (q.y - job.ty) < 5 then
                                                    Just (q.h / 2.0)
                                                else
                                                    Nothing
                                            )
                                        |> List.head
                                        |> Maybe.withDefault job.arcY

                            -- Priority: queue slot > dock berth > free flight.
                            flight =
                                case Dict.get jobId queueSlots of
                                    Just slot ->
                                        { renderPos = { x = slot.slotX, z = slot.tubeZ }
                                        , dotY      = slot.tubeY
                                        , target    = { x = slot.slotX + 0.4, z = slot.tubeZ }
                                        , notDocked = False
                                        }

                                    Nothing ->
                                        case nearestDock cfg baseX baseZ of
                                            Just c ->
                                                { renderPos = { x = c.x - 0.55, z = c.z }
                                                , dotY      = transitY
                                                , target    = { x = c.x, z = c.z }
                                                , notDocked = False
                                                }

                                            Nothing ->
                                                { renderPos = { x = baseX, z = baseZ }
                                                , dotY      = transitY
                                                , target    = { x = job.tx / 48.0, z = job.ty / 48.0 }
                                                , notDocked = True
                                                }

                            renderPos = flight.renderPos
                            dotY      = flight.dotY
                            target    = flight.target
                            notDocked = flight.notDocked

                            ( sx, sy )   = Camera.project cam { x = renderPos.x, y = dotY, z = renderPos.z }
                            ( shx, shy ) = Camera.project cam { x = renderPos.x, y = 0.02, z = renderPos.z }
                            -- Heading: project a look-ahead point and take the
                            -- screen-space bearing so the ship banks toward where
                            -- it is going (or noses into the berth when docked).
                            ( tsx, tsy ) = Camera.project cam { x = target.x, y = dotY, z = target.z }
                            dsx = tsx - sx
                            dsy = tsy - sy
                            -- Rest orientation: lie flat pointing downstream
                            -- (world +x), so a parked ship waits naturally
                            -- instead of standing upright (bow-up).
                            ( rsx, rsy ) = Camera.project cam { x = renderPos.x + 1.0, y = dotY, z = renderPos.z }
                            restHeading = atan2 (rsy - sy) (rsx - sx) * 180.0 / pi + 90.0
                            heading =
                                if dsx * dsx + dsy * dsy > 1.0 then
                                    atan2 dsy dsx * 180.0 / pi + 90.0
                                else
                                    restHeading
                            s = priorityScale job.priority

                            -- Exhaust trail: 3 fading dots behind the ship, shown
                            -- only while in open transit (not on dock approach).
                            trailDots =
                                if not theme.showTrail || not job.inTransit || not notDocked then
                                    []
                                else
                                    let
                                        bx  = sx - tsx
                                        by  = sy - tsy
                                        blen = sqrt (bx * bx + by * by)
                                    in
                                    if blen < 1 then []
                                    else
                                        let
                                            nbx = bx / blen
                                            nby = by / blen
                                            glowCol = if job.priority == Critical then "#ff7043" else "#4dd0e1"
                                        in
                                        List.range 1 3
                                            |> List.map
                                                (\i ->
                                                    let fi = toFloat i
                                                    in
                                                    Svg.circle
                                                        [ SA.cx      (String.fromFloat (sx + nbx * (fi * 5.0 * s + 8.0 * s)))
                                                        , SA.cy      (String.fromFloat (sy + nby * (fi * 5.0 * s + 8.0 * s)))
                                                        , SA.r       (String.fromFloat ((2.2 - fi * 0.5) * s))
                                                        , SA.fill    glowCol
                                                        , SA.opacity (String.fromFloat (0.48 - fi * 0.13))
                                                        ]
                                                        []
                                                )
                            -- Approach vector: faint dashed line toward the next
                            -- waypoint, making the dispatcher's routing decision
                            -- visible before the ship arrives. Suppressed when docked
                            -- (the ship is already committed to a berth) and when the
                            -- target is trivially close (avoids visual noise at rest).
                            approachVec =
                                if not theme.showApproach || not job.inTransit || not notDocked then
                                    []
                                else
                                    let
                                        ldx  = tsx - sx
                                        ldy  = tsy - sy
                                        dist = sqrt (ldx * ldx + ldy * ldy)
                                    in
                                    if dist < 8 then
                                        []
                                    else
                                        [ Svg.line
                                            [ SA.x1           (String.fromFloat sx)
                                            , SA.y1           (String.fromFloat sy)
                                            , SA.x2           (String.fromFloat tsx)
                                            , SA.y2           (String.fromFloat tsy)
                                            , SA.stroke       (priorityColor job.priority)
                                            , SA.strokeWidth  "0.8"
                                            , SA.strokeDasharray "3 4"
                                            , SA.opacity      "0.28"
                                            ]
                                            []
                                        ]
                        in
                        approachVec
                        ++ trailDots
                        ++ (if Dict.member jobId queueSlots then []
                            else
                                [ Svg.ellipse
                                    [ SA.cx (String.fromFloat shx)
                                    , SA.cy (String.fromFloat shy)
                                    , SA.rx (String.fromFloat (7 * s))
                                    , SA.ry (String.fromFloat (3 * s))
                                    , SA.fill "#000"
                                    , SA.opacity "0.22"
                                    ]
                                    []
                                ]
                           )
                        ++ [ theme.jobMarker sx sy heading cam.scale job.priority ]
                    )

        allObjects =
            edgeObjects ++ nodeObjects ++ queueObjects

        -- Welding sparks: small SMIL-animated dots above busy dock nodes.
        -- Each spark has a fixed screen-space offset and an independent pulse
        -- duration so they flicker asynchronously, reading as live work.
        weldingSparks =
            if not theme.showSparks then []
            else
                cfg.nodes
                    |> List.concatMap
                        (\spec ->
                            case spec.kind of
                                ScenarioConfig.WorkerSpec _ ->
                                    let
                                        mState = SimState.getNode (NodeID spec.id) state |> Maybe.map .state
                                    in
                                    case mState of
                                        Just (Busy _ _) ->
                                            let
                                                ( bsx, bsy ) =
                                                    Camera.project cam
                                                        { x = spec.x / 48.0
                                                        , y = spec.h + 0.05
                                                        , z = spec.y / 48.0
                                                        }
                                                -- Fixed offsets + SMIL durations: 5 sparks that
                                                -- never all fire at once (prime-ish periods).
                                                sparks =
                                                    [ { dx = 0,  dy = -9,  r = 1.8, dur = "0.6s" }
                                                    , { dx = -7, dy = -5,  r = 1.4, dur = "0.8s" }
                                                    , { dx = 6,  dy = -4,  r = 1.6, dur = "0.5s" }
                                                    , { dx = -3, dy = -13, r = 1.2, dur = "0.9s" }
                                                    , { dx = 5,  dy = -12, r = 1.0, dur = "0.7s" }
                                                    ]
                                            in
                                            List.map
                                                (\sp ->
                                                    let { dx, dy, r, dur } = sp
                                                    in
                                                    Svg.circle
                                                        [ SA.cx      (String.fromFloat (bsx + toFloat dx))
                                                        , SA.cy      (String.fromFloat (bsy + toFloat dy))
                                                        , SA.r       (String.fromFloat r)
                                                        , SA.fill    "#FFD54F"
                                                        , SA.opacity "0"
                                                        ]
                                                        [ smilPulse "opacity" "0;1;0" dur ]
                                                )
                                            sparks

                                        _ ->
                                            []

                                _ ->
                                    []
                        )

        -- Red flash overlay on queue platforms when a job is dropped.
        -- Opacity fades from 0.55 → 0 as the flash timer drains (0.6 → 0 s).
        dropFlashOverlays =
            cfg.queues
                |> List.filterMap
                    (\spec ->
                        Dict.get spec.id dropFlash
                            |> Maybe.map
                                (\t ->
                                    let
                                        intensity = clamp 0 1 (t / 0.6)
                                        barW      = toFloat spec.capacity * 0.4
                                        pos       = { x = spec.x / 48.0, y = spec.h + 0.01, z = spec.y / 48.0 }
                                        obj       =
                                            { pos    = pos
                                            , height = 0.0
                                            , shape  = FlatTile
                                                { w      = barW
                                                , d      = 0.6
                                                , fill   = "#EF5350"
                                                , stroke = "none"
                                                }
                                            }
                                    in
                                    Svg.g
                                        [ SA.opacity (String.fromFloat (intensity * 0.55)) ]
                                        (renderAll cam [ obj ])
                                )
                    )

        -- Persistent capacity-pressure overlay: amber tint at ≥75% full,
        -- red tint at 100%. Fades in linearly over the 75–100% range so it
        -- reads as "approaching danger" rather than snapping on all at once.
        -- Sits above the queue box but below ships and the transient drop flash.
        capacityWarnings =
            cfg.queues
                |> List.filterMap
                    (\spec ->
                        let
                            len =
                                SimState.getQueue (QueueID spec.id) state
                                    |> Maybe.map Queue.size
                                    |> Maybe.withDefault 0
                            fillFrac = toFloat len / toFloat spec.capacity
                        in
                        if fillFrac < 0.75 then
                            Nothing
                        else
                            let
                                pressure = (fillFrac - 0.75) / 0.25
                                color    = if fillFrac >= 1.0 then "#EF5350" else "#FFA726"
                                opacity  = pressure * 0.38
                                barW     = toFloat spec.capacity * 0.4
                                pos      = { x = spec.x / 48.0, y = spec.h + 0.005, z = spec.y / 48.0 }
                                obj      =
                                    { pos    = pos
                                    , height = 0.0
                                    , shape  = FlatTile { w = barW, d = 0.6, fill = color, stroke = "none" }
                                    }
                            in
                            Just
                                (Svg.g [ SA.opacity (String.fromFloat opacity) ]
                                    (renderAll cam [ obj ])
                                )
                    )

        -- Preemption rings: orange flash on the dock that was interrupted.
        -- Larger radius and shorter duration (0.7 s) than arrival glows so the
        -- "warship bumps freighter" moment reads as a distinct, violent event.
        preemptRings =
            cfg.nodes
                |> List.filterMap
                    (\spec ->
                        Dict.get spec.id preemptFlash
                            |> Maybe.map
                                (\t ->
                                    let
                                        intensity  = clamp 0 1 (t / 0.7)
                                        ( gx, gy ) =
                                            Camera.project cam
                                                { x = spec.x / 48.0
                                                , y = spec.h / 2.0
                                                , z = spec.y / 48.0
                                                }
                                    in
                                    sphereBubble gx gy 36 "#FF7043" (intensity * 0.9)
                                )
                    )

        -- Gate-arch flash rings: screen-space glow circles around source/sink
        -- nodes when a ship spawns or departs. Source = teal, Sink = purple.
        nodeGlows =
            cfg.nodes
                |> List.filterMap
                    (\spec ->
                        Dict.get spec.id nodeFlash
                            |> Maybe.map
                                (\t ->
                                    let
                                        intensity = clamp 0 1 (t / 0.5)
                                        ( gx, gy ) =
                                            Camera.project cam
                                                { x = spec.x / 48.0
                                                , y = spec.h / 2.0
                                                , z = spec.y / 48.0
                                                }
                                        colour =
                                            case spec.kind of
                                                ScenarioConfig.SinkSpec -> "#AB47BC"
                                                _                       -> "#26C6DA"
                                    in
                                    sphereBubble gx gy 28 colour (intensity * 0.85)
                                )
                    )

        nodeLabels =
            cfg.nodes
                |> List.map (\spec ->
                    let nm = Dict.get spec.id metrics.nodes |> Maybe.withDefault emptyNodeMetrics
                    in nodeLabel cam spec nm state
                )

        queueLabels =
            cfg.queues
                |> List.map (\spec ->
                    let
                        len = SimState.getQueue (QueueID spec.id) state
                                |> Maybe.map Queue.size
                                |> Maybe.withDefault 0
                        drops = Dict.get spec.id metrics.queues
                                |> Maybe.map .dropCount
                                |> Maybe.withDefault 0
                    in
                    queueLabel cam spec len drops
                )
    in
    Svg.g []
        ( theme.svgDefs
            :: renderAll cam [ floorSlab theme cfg ]
            ++ renderAll cam (theme.floorTiles (floorBounds cfg))
            ++ renderAll cam allObjects
            ++ capacityWarnings
            ++ jobDots
            ++ weldingSparks
            ++ dropFlashOverlays
            ++ preemptRings
            ++ nodeGlows
            ++ nodeLabels
            ++ queueLabels
        )


-- ── Floor ─────────────────────────────────────────────────────────────────────

{-| A single thick slab spanning the whole floor; gives the ground visible
edge thickness without drawing four walls per tile. -}
floorSlab : IsoTheme msg -> ScenarioConfig -> SceneObject msg
floorSlab theme cfg =
    let
        b  = floorBounds cfg
        w  = toFloat (b.x1 - b.x0)
        d  = toFloat (b.z1 - b.z0)
        cx = (toFloat b.x0 + toFloat b.x1) / 2
        cz = (toFloat b.z0 + toFloat b.z1) / 2
        sc = theme.floorSlabColors
        style = { topColour = sc.top, leftColour = sc.left, rightColour = sc.right, w = w, d = d }
    in
    { pos = { x = cx, y = -0.15, z = cz }, height = 0.15, shape = Box style }


-- ── Node → SceneObjects ───────────────────────────────────────────────────────

nodeToObjects : IsoTheme msg -> NodeSpec -> NodeMetrics -> Maybe NodeState -> List (SceneObject msg)
nodeToObjects theme spec metrics mState =
    let
        pos = { x = spec.x / 48.0, y = 0.0, z = spec.y / 48.0 }
        h   = spec.h
        u   = metrics.utilisation

        baseStyle = theme.nodeStyle spec.kind u
        nodeW = baseStyle.w

        -- During a bosmang all-hands the worker downs tools: render the box
        -- dark and lifeless so the interrupt is unmistakable in the iso view.
        isPaused =
            case mState of
                Just (Paused _) -> True
                _               -> False

        style =
            if isPaused then
                { topColour = "#263238", leftColour = "#1A2429", rightColour = "#121A1E"
                , w = baseStyle.w, d = baseStyle.d
                }
            else
                baseStyle

        node =
            { pos    = pos
            , height = h
            , shape  = Box style
            }

        -- Dock berths get a landing pad that reads free (green) vs occupied
        -- (amber), so "wait until a dock is free" is visible at a glance.
        isDock =
            case spec.kind of
                ScenarioConfig.WorkerSpec _ -> True
                _                           -> False

        pad =
            if isDock then
                let
                    ( padColour, padRim ) =
                        case mState of
                            Just Idle            -> ( "#1B5E20", "#43A047" )
                            Nothing              -> ( "#1B5E20", "#43A047" )
                            Just (Paused _)      -> ( "#3E2723", "#5D4037" )
                            Just (Preempted _ _) -> ( "#BF360C", "#FF7043" )
                            _                    -> ( "#B26A00", "#FFB300" )
                    ps = theme.landingPadSize
                in
                [ { pos    = { x = pos.x, y = 0.004, z = pos.z }
                  , height = 0.0
                  , shape  = FlatTile { w = ps, d = ps, fill = padColour, stroke = padRim }
                  }
                ]
            else
                []

        -- A small beacon mast on the back corner whose colour signals live
        -- state (busy / blocked / signoff / preempted / paused).
        beacon =
            case Maybe.andThen beaconColour mState of
                Just c ->
                    [ { pos    = { x = pos.x + nodeW / 2.0 - 0.12, y = h, z = pos.z - nodeW / 2.0 + 0.12 }
                      , height = 0.3
                      , shape  = Box
                            { topColour = c, leftColour = c, rightColour = c
                            , w = 0.1, d = 0.1
                            }
                      }
                    ]

                Nothing ->
                    []

        -- Left-anchored gauge: the fill grows rightward from the node's left
        -- edge (pos.x - nodeW/2), so it reads as a 0→100% bar rather than a
        -- slab that expands symmetrically from the centre.
        fillW = max 0.04 (u * nodeW)

        utilBar =
            { pos    = { x = pos.x - nodeW / 2.0 + fillW / 2.0, y = h + 0.02, z = pos.z }
            , height = 0.06
            , shape  = Box
                { topColour   = utilColour u
                , leftColour  = utilColour u
                , rightColour = utilColour u
                , w           = fillW
                , d           = 0.2
                }
            }

        decor =
            theme.decor spec pos h nodeW
    in
    pad ++ [ node, utilBar ] ++ beacon ++ decor


{-| State-signalling beacon colour for a worker node. `Idle` (and non-worker
states) get no beacon. -}
beaconColour : NodeState -> Maybe String
beaconColour st =
    case st of
        Busy _ _      -> Just "#FFD54F"   -- working: warm amber
        Blocked _     -> Just "#EF5350"   -- output blocked: red
        Signoff _ _   -> Just "#AB47BC"   -- awaiting sign-off: purple
        Preempted _ _ -> Just "#FF7043"   -- preempted: orange
        Paused _      -> Just "#B71C1C"   -- bosmang meeting: deep red alert
        Idle          -> Nothing


-- ── Queue → SceneObjects ──────────────────────────────────────────────────────

queueToObjects : IsoTheme msg -> QueueSpec -> List Priority -> QueueMetrics -> List (SceneObject msg)
queueToObjects theme spec prios _ =
    let
        pos  = { x = spec.x / 48.0, y = 0.0, z = spec.y / 48.0 }
        barW = toFloat spec.capacity * 0.4

        qc = theme.queueColors

        platform =
            { pos    = pos
            , height = spec.h
            , shape  = Box
                { topColour   = qc.top
                , leftColour  = qc.left
                , rightColour = qc.right
                , w = barW
                , d = 0.6
                }
            }

        -- Slots sit in a row along the platform's x-axis. The platform is
        -- centred on pos, so the first cell starts at the left edge and each
        -- slot is centred within its 0.4-wide cell. A gap (cell 0.4 vs cube
        -- 0.25) separates adjacent jobs so the queue reads slot-by-slot.
        cell     = 0.4
        leftEdge = pos.x - barW / 2
        slotX i  = leftEdge + (toFloat i + 0.5) * cell

        -- One recessed socket per capacity slot, so empty capacity is visible
        -- at a glance (a "3/6 full" buffer reads without the label).
        sc = theme.socketColors

        slotSockets =
            List.range 0 (spec.capacity - 1)
                |> List.map
                    (\i ->
                        { pos    = { x = slotX i, y = spec.h, z = pos.z }
                        , height = 0.05
                        , shape  = Box
                            { topColour = sc.top, leftColour = sc.left, rightColour = sc.right
                            , w = 0.3, d = 0.4
                            }
                        }
                    )

        -- Filled slots: theme-provided object per job (box, ship silhouette, etc.)
        jobObjects =
            List.indexedMap
                (\i prio -> theme.jobInQueue (slotX i) spec.h pos.z prio)
                prios
    in
    platform :: (slotSockets ++ jobObjects ++ theme.queueDecor spec prios)


-- ── Edge → SceneObject ────────────────────────────────────────────────────────

{-| An edge is sampled into several short segments along its quadratic arc, each
emitted as its own SceneObject positioned at the segment midpoint. This lets the
painter's-algorithm depth sort interleave edge segments with the boxes they pass
in front of / behind, instead of sorting the whole edge by a single endpoint. -}
edgeToObjects : ScenarioConfig -> EdgeSpec -> List (SceneObject msg)
edgeToObjects cfg edge =
    case ( resolveEndpoint cfg edge.from, resolveEndpoint cfg edge.to ) of
        ( Just fp, Just tp ) ->
            let
                -- Straight when either endpoint is a queue (ships skim the tube
                -- level); arc only for pure node-to-node hops.
                involvesQueue =
                    String.startsWith "queue:" edge.from
                    || String.startsWith "queue:" edge.to

                pts =
                    if involvesQueue then straightSamples fp tp 10
                    else arcSamples fp tp 10
            in
            pts
                |> segmentPairs
                |> List.map
                    (\( a, b ) ->
                        { pos    = midpoint a b
                        , height = 0.0
                        , shape  =
                            Path3D
                                { points = [ a, b ]
                                , stroke = "#90A4AE"
                                , width  = 2.0
                                }
                        }
                    )

        _ ->
            []


straightSamples :
    { x : Float, y : Float, z : Float }
    -> { x : Float, y : Float, z : Float }
    -> Int
    -> List { x : Float, y : Float, z : Float }
straightSamples a b n =
    List.range 0 n
        |> List.map
            (\i ->
                let t = toFloat i / toFloat n
                in { x = a.x + t * (b.x - a.x)
                   , y = a.y + t * (b.y - a.y)
                   , z = a.z + t * (b.z - a.z)
                   }
            )


{-| Sample a quadratic Bézier (from → arcMid → to) into n+1 points. -}
arcSamples :
    { x : Float, y : Float, z : Float }
    -> { x : Float, y : Float, z : Float }
    -> Int
    -> List { x : Float, y : Float, z : Float }
arcSamples a b n =
    let
        m = arcMid a b
        at t =
            let
                u = 1.0 - t
                q c0 c1 c2 = u * u * c0 + 2.0 * u * t * c1 + t * t * c2
            in
            { x = q a.x m.x b.x
            , y = q a.y m.y b.y
            , z = q a.z m.z b.z
            }
    in
    List.range 0 n |> List.map (\i -> at (toFloat i / toFloat n))


segmentPairs : List a -> List ( a, a )
segmentPairs xs =
    case xs of
        p :: ((q :: _) as rest) ->
            ( p, q ) :: segmentPairs rest

        _ ->
            []


midpoint :
    { x : Float, y : Float, z : Float }
    -> { x : Float, y : Float, z : Float }
    -> { x : Float, y : Float, z : Float }
midpoint a b =
    { x = (a.x + b.x) / 2.0
    , y = (a.y + b.y) / 2.0
    , z = (a.z + b.z) / 2.0
    }


resolveEndpoint : ScenarioConfig -> String -> Maybe { x : Float, y : Float, z : Float }
resolveEndpoint cfg ep =
    case String.split ":" ep of
        [ "node", n ] ->
            String.toInt n
                |> Maybe.andThen
                    (\id ->
                        cfg.nodes
                            |> List.filter (\s -> s.id == id)
                            |> List.head
                            |> Maybe.map (\s -> { x = s.x / 48.0, y = s.h / 2.0, z = s.y / 48.0 })
                    )

        [ "queue", n ] ->
            String.toInt n
                |> Maybe.andThen
                    (\id ->
                        cfg.queues
                            |> List.filter (\s -> s.id == id)
                            |> List.head
                            |> Maybe.map (\s -> { x = s.x / 48.0, y = s.h / 2.0, z = s.y / 48.0 })
                    )

        _ ->
            Nothing


{-| The world-space centre of the dock (worker node) the given world point is
sitting on, if any — used to pull a docked ship up to the berth port. -}
nearestDock : ScenarioConfig -> Float -> Float -> Maybe { x : Float, z : Float }
nearestDock cfg wx wz =
    cfg.nodes
        |> List.filterMap
            (\n ->
                case n.kind of
                    ScenarioConfig.WorkerSpec _ ->
                        let
                            nx = n.x / 48.0
                            nz = n.y / 48.0
                            d2 = (wx - nx) * (wx - nx) + (wz - nz) * (wz - nz)
                        in
                        if d2 < 0.45 * 0.45 then
                            Just ( d2, { x = nx, z = nz } )

                        else
                            Nothing

                    _ ->
                        Nothing
            )
        |> List.sortBy Tuple.first
        |> List.head
        |> Maybe.map Tuple.second


arcMid : { x : Float, y : Float, z : Float } -> { x : Float, y : Float, z : Float } -> { x : Float, y : Float, z : Float }
arcMid a b =
    { x = (a.x + b.x) / 2.0
    , y = max a.y b.y + 0.2
    , z = (a.z + b.z) / 2.0
    }


-- ── Labels ────────────────────────────────────────────────────────────────────

nodeLabel : Camera -> NodeSpec -> NodeMetrics -> SimState -> Svg msg
nodeLabel cam spec nm state =
    let
        pos    = { x = spec.x / 48.0, y = spec.h + 0.25, z = spec.y / 48.0 }
        ( sx, sy ) = Camera.project cam pos

        mNode  = SimState.getNode (NodeID spec.id) state
        stateStr =
            case mNode |> Maybe.map .state of
                Just (Busy _ _)      -> "busy"
                Just (Blocked _)     -> "blocked"
                Just (Signoff _ _)   -> "signoff"
                Just (Preempted _ _) -> "preempt"
                Just (Paused _)      -> "paused"
                Just Idle            -> "idle"
                Nothing              -> ""

        utilPct = String.fromInt (round (nm.utilisation * 100)) ++ "%"
        subLine =
            if stateStr == "" then ""
            else stateStr ++ " " ++ utilPct
    in
    Svg.g []
        [ isoText sx (sy - 4)  "#fff"  "11" "bold"   spec.label
        , isoText sx (sy + 10) "#aaa"  "9"  "normal" subLine
        ]


queueLabel : Camera -> QueueSpec -> Int -> Int -> Svg msg
queueLabel cam spec len drops =
    let
        pos    = { x = spec.x / 48.0, y = spec.h + 0.25, z = spec.y / 48.0 }
        ( sx, sy ) = Camera.project cam pos
        fillStr = String.fromInt len ++ "/" ++ String.fromInt spec.capacity
        dropLine =
            if drops > 0 then
                [ isoText sx (sy + 19) "#ff6b6b" "9" "bold" ("⚠ " ++ String.fromInt drops ++ " dropped") ]
            else
                []
    in
    Svg.g []
        ([ isoText sx (sy - 4)  "#fff" "10" "bold"   spec.label
         , isoText sx (sy + 8)  "#aaa" "9"  "normal" fillStr
         ]
            ++ dropLine
        )


isoText : Float -> Float -> String -> String -> String -> String -> Svg msg
isoText sx sy colour size weight content =
    Svg.text_
        [ SA.x          (String.fromFloat sx)
        , SA.y          (String.fromFloat sy)
        , SA.textAnchor "middle"
        , SA.fontSize   size
        , SA.fontWeight weight
        , SA.fontFamily "monospace"
        , SA.fill       colour
        ]
        [ Svg.text content ]


-- ── Interrupt alert overlay ───────────────────────────────────────────────────

{-| Screen-space banner shown across the top of the iso canvas while a bosmang
all-hands (interrupt) is active. Drawn last so it sits over the scene. -}
viewAlert : Bool -> Float -> Svg msg
viewAlert active canvasW =
    if not active then
        Svg.g [] []
    else
        Svg.g []
            [ Svg.rect
                [ SA.x "0", SA.y "0"
                , SA.width (String.fromFloat canvasW)
                , SA.height "26"
                , SA.fill "#B71C1C"
                , SA.opacity "0.88"
                ]
                [ smilPulse "opacity" "0.7;0.95;0.7" "1.2s" ]
            , Svg.text_
                [ SA.x (String.fromFloat (canvasW / 2.0))
                , SA.y "18"
                , SA.textAnchor "middle"
                , SA.fontSize "13"
                , SA.fontWeight "bold"
                , SA.fontFamily "monospace"
                , SA.fill "#fff"
                , SA.letterSpacing "1"
                ]
                [ Svg.text "⚡ BOSMANG ALL-HANDS — WORKERS DOWN TOOLS ⚡" ]
            ]


{-| Bottom-right HUD: ship priority key + dock status key. Screen-space, drawn
last so it always sits above the scene. -}
viewLegend : Float -> Svg msg
viewLegend canvasH =
    let
        x0 = 10
        y0 = canvasH - 118
        bg =
            Svg.rect
                [ SA.x (String.fromFloat (x0 - 6))
                , SA.y (String.fromFloat (y0 - 6))
                , SA.width  "148"
                , SA.height "118"
                , SA.rx "4"
                , SA.fill "#060D16"
                , SA.opacity "0.82"
                ]
                []

        row dy colour label =
            Svg.g []
                [ Svg.circle
                    [ SA.cx (String.fromFloat (x0 + 6))
                    , SA.cy (String.fromFloat (y0 + dy + 4))
                    , SA.r "5"
                    , SA.fill colour
                    ]
                    []
                , Svg.text_
                    [ SA.x  (String.fromFloat (x0 + 16))
                    , SA.y  (String.fromFloat (y0 + dy + 8))
                    , SA.fill "#c8d6e0"
                    , SA.fontSize "10"
                    , SA.fontFamily "monospace"
                    ]
                    [ Svg.text label ]
                ]

        padSwatch dy colour label =
            Svg.g []
                [ Svg.rect
                    [ SA.x  (String.fromFloat (x0 + 1))
                    , SA.y  (String.fromFloat (y0 + dy))
                    , SA.width "10", SA.height "10"
                    , SA.rx "2"
                    , SA.fill colour
                    ]
                    []
                , Svg.text_
                    [ SA.x  (String.fromFloat (x0 + 16))
                    , SA.y  (String.fromFloat (y0 + dy + 8))
                    , SA.fill "#c8d6e0"
                    , SA.fontSize "10"
                    , SA.fontFamily "monospace"
                    ]
                    [ Svg.text label ]
                ]

        hdr dy label =
            Svg.text_
                [ SA.x  (String.fromFloat x0)
                , SA.y  (String.fromFloat (y0 + dy))
                , SA.fill "#5d8aa0"
                , SA.fontSize "9"
                , SA.fontFamily "monospace"
                , SA.fontWeight "bold"
                , SA.letterSpacing "1"
                ]
                [ Svg.text label ]
    in
    Svg.g []
        [ bg
        , hdr  6  "SHIPS"
        , row 14  "#d63031" "Critical — warship"
        , row 28  "#fdcb6e" "High — medivac"
        , row 42  "#74b9ff" "Normal — freighter"
        , row 56  "#b2bec3" "Low — shuttle"
        , hdr 74  "DOCK PAD"
        , padSwatch 80 "#1B5E20" "Free"
        , padSwatch 94 "#B26A00" "Occupied"
        ]


-- ── Starfield ─────────────────────────────────────────────────────────────────

{-| Parallax starfield for the isometric background.
Three depth layers scroll at different rates as the camera spins.
Stars are deterministic (no random seed needed in the model). -}
viewStarfield : Camera -> Float -> Float -> Svg msg
viewStarfield cam canvasW canvasH =
    let
        layers =
            [ { count = 70, parallax = 0.04, minR = 0.4, maxR = 0.9, opacity = 0.35 }
            , { count = 40, parallax = 0.10, minR = 0.7, maxR = 1.3, opacity = 0.55 }
            , { count = 20, parallax = 0.20, minR = 1.0, maxR = 2.0, opacity = 0.80 }
            ]

        -- Simple deterministic LCG: avoids importing Random just for static positions
        lcg n = modBy 99991 (n * 48271 + 12345)

        renderStar layerIdx { parallax, minR, maxR, opacity } i =
            let
                s1 = lcg (i * 31337 + layerIdx * 99991)
                s2 = lcg (s1 + 7919)
                s3 = lcg (s2 + 4567)
                x0 = toFloat s1 / 99991.0
                y0 = toFloat s2 / 99991.0
                sz = toFloat s3 / 99991.0
                -- Parallax: one full camera revolution shifts a star by parallax*canvasW
                shift    = cam.spinAngle / (2 * pi) * parallax * canvasW
                rawX     = x0 * canvasW + shift
                n        = floor (rawX / canvasW)
                wrappedX = rawX - toFloat n * canvasW
                sy_      = y0 * canvasH
                r        = minR + sz * (maxR - minR)
            in
            Svg.circle
                [ SA.cx      (String.fromFloat wrappedX)
                , SA.cy      (String.fromFloat sy_)
                , SA.r       (String.fromFloat r)
                , SA.fill    "#ffffff"
                , SA.opacity (String.fromFloat opacity)
                ]
                []
    in
    Svg.g []
        (List.concat
            (List.indexedMap
                (\li layer ->
                    List.range 0 (layer.count - 1)
                        |> List.map (renderStar li layer)
                )
                layers
            )
        )


-- ── Sphere bubble ─────────────────────────────────────────────────────────────

{-| A layered "transparent energy sphere" effect at screen position (gx, gy).
  Layers, back to front:
    1. Soft outer glow  — wide fuzzy halo
    2. Interior tint    — very faint fill (refraction colour)
    3. Rim ring         — the sphere's bright edge
    4. Inner ring       — suggests glass thickness / depth
    5. Specular spot    — white highlight offset toward the light source
-}
sphereBubble : Float -> Float -> Float -> String -> Float -> Svg msg
sphereBubble gx gy r colour opacity =
    let
        cx  = String.fromFloat gx
        cy  = String.fromFloat gy
        rs  = String.fromFloat r
        ri  = String.fromFloat (r * 0.82)
        ro  = String.fromFloat (r * 1.22)
        -- Specular dot: main round highlight
        hx  = String.fromFloat (gx - r * 0.32)
        hy  = String.fromFloat (gy - r * 0.42)
        hrx = String.fromFloat (r * 0.22)
        hry = String.fromFloat (r * 0.14)
        -- Glare streak: thin horizontal slash above the dot (lens/glass glare)
        glx  = String.fromFloat (gx - r * 0.12)
        gly  = String.fromFloat (gy - r * 0.60)
        glrx = String.fromFloat (r * 0.30)
        glry = String.fromFloat (r * 0.045)
    in
    Svg.g [ SA.opacity (String.fromFloat opacity) ]
        [ Svg.circle
            [ SA.cx cx, SA.cy cy, SA.r ro
            , SA.fill "none", SA.stroke colour
            , SA.strokeWidth (String.fromFloat (r * 0.25))
            , SA.opacity "0.12"
            ] []
        , Svg.circle
            [ SA.cx cx, SA.cy cy, SA.r rs
            , SA.fill colour, SA.opacity "0.07"
            ] []
        , Svg.circle
            [ SA.cx cx, SA.cy cy, SA.r rs
            , SA.fill "none", SA.stroke colour
            , SA.strokeWidth "2", SA.opacity "0.9"
            ] []
        , Svg.circle
            [ SA.cx cx, SA.cy cy, SA.r ri
            , SA.fill "none", SA.stroke colour
            , SA.strokeWidth "1", SA.opacity "0.35"
            ] []
        , Svg.ellipse
            [ SA.cx hx, SA.cy hy, SA.rx hrx, SA.ry hry
            , SA.fill "#ffffff", SA.opacity "0.55"
            ] []
        , Svg.ellipse
            [ SA.cx glx, SA.cy gly, SA.rx glrx, SA.ry glry
            , SA.fill "#ffffff", SA.opacity "0.80"
            ] []
        ]


-- ── Colour helpers ────────────────────────────────────────────────────────────

utilColour : Float -> String
utilColour u =
    if u > 0.9 then "#EF5350"
    else if u > 0.7 then "#FFA726"
    else "#66BB6A"


-- ── Empty defaults ────────────────────────────────────────────────────────────

emptyNodeMetrics : NodeMetrics
emptyNodeMetrics =
    { utilisation    = 0.0
    , jobsProcessed  = 0
    , avgServiceTime = 0.0
    }


emptyQueueMetrics : QueueMetrics
emptyQueueMetrics =
    { avgLength = 0.0
    , maxLength = 0
    , dropCount = 0
    }
