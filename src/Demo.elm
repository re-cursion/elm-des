module Demo exposing (main)

import Browser
import Des.Scenario as Scenario
import Html exposing (Html, button, div, h2, h3, input, label, option, select, span, text)
import Html.Attributes exposing (checked, style, type_, value)
import Html.Events exposing (onClick, onInput)
import Process
import ScenarioConfig
import Scenarios
import Svg
import Svg.Attributes as SA
import Sweep exposing (SweepConfig, SweepResult, DispatchSweepSeries)
import Task


-- ── Model ─────────────────────────────────────────────────────────────────────

type Tab
    = ScenarioTab
    | SweepTab


type SweepMode
    = WorkerSweep
    | DispatchSweep


-- Raw strings for all editable sweep inputs.
-- Stored as strings so the user can clear a field and retype freely.
-- Parsed and clamped in ComputeSweep, not on every keystroke.
type alias SweepInputs =
    { maxWorkers     : String
    , arrivalRate    : String
    , serviceTimeMu  : String
    , serviceTimeSig : String
    , replicas       : String
    , duration       : String
    , meetingEvery   : String
    , meetingLen     : String
    , maxDispatch    : String
    , meetingGrip    : String
    }


-- Tracks an in-progress step-by-step sweep computation.
type alias SweepProgress =
    { remaining   : List Int    -- worker counts not yet processed
    , total       : Int         -- maxWorkers at run-start, for the progress bar
    , parsedCfg   : SweepConfig
    , maxDispatch : Int         -- only used for DispatchSweep
    }


type alias Model =
    { scenario        : Scenario.Model
    , selected        : String
    , tab             : Tab
    , sweepCfg        : SweepConfig
    , sweepMode       : SweepMode
    , sweepInputs     : SweepInputs
    , sweepRunning    : Bool
    , sweepProgress   : Maybe SweepProgress
    , workerResults   : Maybe (List SweepResult)
    , dispatchResults : Maybe (List DispatchSweepSeries)
    , sweepChart      : ChartMetric
    }


type ChartMetric
    = ShowThroughput
    | ShowCycleTime


-- ── Messages ──────────────────────────────────────────────────────────────────

type Msg
    = ScenarioMsg Scenario.Msg
    | SelectScenario String
    | SwitchTab Tab
    | SetSweepMode SweepMode
    | RunSweep
    | SweepStep
    | StopSweep
    | SetMetric ChartMetric
    | SetMaxDispatch String
    | SetMeetingEvery String
    | SetMeetingLen String
    | SetReplicas String
    | SetDuration String
    | SetArrivalRate String
    | SetServiceMu String
    | SetServiceSig String
    | SetMaxWorkers String
    | ToggleVariant Int Bool
    | LoadPreset SweepPreset
    | ToggleStochastic
    | SetMeetingGrip String


type SweepPreset
    = PythonUsl


-- ── Init ──────────────────────────────────────────────────────────────────────

loadScenario : String -> ( Scenario.Model, Cmd Scenario.Msg )
loadScenario key =
    let
        json =
            case key of
                "two-parallel"    -> Scenarios.twoParallel
                "three-pipeline"  -> Scenarios.threePipeline
                "belter-shipyard" -> Scenarios.belterShipyard
                "supermarket"     -> Scenarios.supermarket
                "software-team"   -> Scenarios.softwareTeam
                "emergency-dept"  -> Scenarios.emergencyDept
                _                 -> Scenarios.singleWorker
    in
    case ScenarioConfig.decode json of
        Ok cfg  -> Scenario.init cfg
        Err _   -> Scenario.init (ScenarioConfig.decode Scenarios.singleWorker |> Result.withDefault dummyCfg)


init : () -> ( Model, Cmd Msg )
init _ =
    let
        ( sm, sc ) = loadScenario "belter-shipyard"
    in
    let
        cfg = Sweep.defaultConfig
    in
    ( { scenario        = sm
      , selected        = "belter-shipyard"
      , tab             = ScenarioTab
      , sweepCfg        = cfg
      , sweepMode       = WorkerSweep
      , sweepInputs     =
            { maxWorkers     = String.fromInt   cfg.maxWorkers
            , arrivalRate    = String.fromFloat cfg.arrivalRate
            , serviceTimeMu  = String.fromFloat cfg.serviceTimeMu
            , serviceTimeSig = String.fromFloat cfg.serviceTimeSig
            , replicas       = String.fromInt   cfg.replicas
            , duration       = String.fromInt   cfg.duration
            , meetingEvery   = String.fromInt (cfg.variants |> List.filter (\v -> v.meetingEvery > 0) |> List.head |> Maybe.map .meetingEvery |> Maybe.withDefault 500)
            , meetingLen     = String.fromInt (cfg.variants |> List.filter (\v -> v.meetingLen  > 0) |> List.head |> Maybe.map .meetingLen  |> Maybe.withDefault 50)
            , meetingGrip    = String.fromFloat cfg.meetingGrip
            , maxDispatch    = "16"
            }
      , sweepRunning    = False
      , sweepProgress   = Nothing
      , workerResults   = Nothing
      , dispatchResults = Nothing
      , sweepChart      = ShowThroughput
      }
    , Cmd.map ScenarioMsg sc
    )


-- ── Update ────────────────────────────────────────────────────────────────────

update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        ScenarioMsg smsg ->
            let ( sm, sc ) = Scenario.update smsg model.scenario
            in  ( { model | scenario = sm }, Cmd.map ScenarioMsg sc )

        SelectScenario key ->
            let ( sm, sc ) = loadScenario key
            in  ( { model | scenario = sm, selected = key }, Cmd.map ScenarioMsg sc )

        SwitchTab t ->
            ( { model | tab = t }, Cmd.none )

        SetSweepMode m ->
            ( { model | sweepMode = m }, Cmd.none )

        RunSweep ->
            -- Parse inputs, initialise empty results, and kick off the step loop.
            let
                si  = model.sweepInputs
                cfg = model.sweepCfg
                iVal def mn s = max mn (s |> String.toInt   |> Maybe.withDefault def)
                fVal def mn s = max mn (s |> String.toFloat |> Maybe.withDefault def)
                every       = iVal 100  0    si.meetingEvery
                len         = iVal 20   1    si.meetingLen
                maxDispatch = iVal 16   0    si.maxDispatch
                parsedCfg =
                    { cfg
                    | maxWorkers     = iVal cfg.maxWorkers    1    si.maxWorkers
                    , arrivalRate    = fVal cfg.arrivalRate   0.01 si.arrivalRate
                    , serviceTimeMu  = si.serviceTimeMu  |> String.toFloat |> Maybe.withDefault cfg.serviceTimeMu
                    , serviceTimeSig = fVal cfg.serviceTimeSig 0   si.serviceTimeSig
                    , replicas       = iVal cfg.replicas      1    si.replicas
                    , duration       = iVal cfg.duration      1    si.duration
                    , meetingGrip    = clamp 0.0 1.0 (fVal cfg.meetingGrip 0 si.meetingGrip)
                    , variants =
                        List.map
                            (\v ->
                                if v.meetingLen > 0 || v.meetingEvery > 0 then
                                    { v | meetingEvery = every, meetingLen = len
                                        , label = "All-hands every " ++ String.fromInt every
                                                  ++ " ticks (" ++ String.fromInt len ++ " tick meetings)"
                                    }
                                else v
                            )
                            cfg.variants
                    }
                remaining = List.range 1 parsedCfg.maxWorkers
                progress =
                    { remaining   = remaining
                    , total       = parsedCfg.maxWorkers
                    , parsedCfg   = parsedCfg
                    , maxDispatch = maxDispatch
                    }
            in
            ( { model
                | sweepRunning    = True
                , sweepProgress   = Just progress
                , workerResults   =
                    if model.sweepMode == WorkerSweep then
                        Just (List.map (\v -> { variant = v, points = [] }) parsedCfg.variants)
                    else
                        model.workerResults
                , dispatchResults =
                    if model.sweepMode == DispatchSweep then Just []
                    else model.dispatchResults
              }
            , Process.sleep 0 |> Task.perform (\_ -> SweepStep)
            )

        SweepStep ->
            case model.sweepProgress of
                Nothing ->
                    ( { model | sweepRunning = False }, Cmd.none )

                Just progress ->
                    case progress.remaining of
                        [] ->
                            ( { model | sweepRunning = False, sweepProgress = Nothing }, Cmd.none )

                        _ ->
                            let
                                batchSize    = 4
                                cfg          = progress.parsedCfg
                                batch        = List.take batchSize progress.remaining
                                rest         = List.drop batchSize progress.remaining
                                nextProgress = { progress | remaining = rest }
                                done         = List.isEmpty rest
                            in
                            case model.sweepMode of
                                WorkerSweep ->
                                    let
                                        updatedResults =
                                            List.foldl
                                                (\n acc ->
                                                    let newPts = Sweep.stepWorkerCount cfg n
                                                    in  Maybe.map
                                                            (\existing -> List.map2 (\res pt -> { res | points = res.points ++ [ pt ] }) existing newPts)
                                                            acc
                                                )
                                                model.workerResults
                                                batch
                                    in
                                    ( { model | workerResults = updatedResults
                                              , sweepProgress = if done then Nothing else Just nextProgress
                                              , sweepRunning  = not done
                                      }
                                    , if done then Cmd.none
                                      else Process.sleep 0 |> Task.perform (\_ -> SweepStep)
                                    )

                                DispatchSweep ->
                                    let
                                        updatedResults =
                                            List.foldl
                                                (\n acc ->
                                                    let newSeries = Sweep.stepDispatchWorker cfg progress.maxDispatch n
                                                    in  Maybe.map (\existing -> existing ++ [ newSeries ]) acc
                                                )
                                                model.dispatchResults
                                                batch
                                    in
                                    ( { model | dispatchResults = updatedResults
                                              , sweepProgress = if done then Nothing else Just nextProgress
                                              , sweepRunning  = not done
                                      }
                                    , if done then Cmd.none
                                      else Process.sleep 0 |> Task.perform (\_ -> SweepStep)
                                    )

        StopSweep ->
            ( { model | sweepRunning = False, sweepProgress = Nothing }, Cmd.none )

        SetMetric m ->
            ( { model | sweepChart = m }, Cmd.none )

        -- All Set* messages just store the raw string; parsing happens in ComputeSweep.
        SetMaxDispatch s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | maxDispatch    = s } }, Cmd.none )

        SetMeetingEvery s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | meetingEvery   = s } }, Cmd.none )

        SetMeetingLen s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | meetingLen     = s } }, Cmd.none )

        SetReplicas s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | replicas       = s } }, Cmd.none )

        SetDuration s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | duration       = s } }, Cmd.none )

        SetArrivalRate s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | arrivalRate    = s } }, Cmd.none )

        SetServiceMu s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | serviceTimeMu  = s } }, Cmd.none )

        SetServiceSig s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | serviceTimeSig = s } }, Cmd.none )

        SetMaxWorkers s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | maxWorkers     = s } }, Cmd.none )

        ToggleVariant idx enabled ->
            let
                cfg = model.sweepCfg
                variants =
                    List.indexedMap
                        (\i v -> if i == idx then { v | label = if enabled then v.label else "(disabled)" } else v)
                        cfg.variants
            in
            ( { model | sweepCfg = { cfg | variants = variants } }, Cmd.none )

        LoadPreset PythonUsl ->
            let
                si = model.sweepInputs
            in
            ( { model | sweepInputs =
                    { si
                    | arrivalRate    = "3"
                    , serviceTimeMu  = "3.4"
                    , serviceTimeSig = "0.3"
                    , maxWorkers     = "50"
                    , replicas       = "15"
                    , duration       = "2000"
                    , meetingEvery   = "500"
                    , meetingLen     = "50"
                    }
              }
            , Cmd.none
            )

        ToggleStochastic ->
            let
                cfg = model.sweepCfg
            in
            ( { model | sweepCfg = { cfg | stochastic = not cfg.stochastic } }, Cmd.none )

        SetMeetingGrip s ->
            let si = model.sweepInputs in ( { model | sweepInputs = { si | meetingGrip = s } }, Cmd.none )


-- ── View ──────────────────────────────────────────────────────────────────────

view : Model -> Html Msg
view model =
    div [ style "padding" "1rem", style "font-family" "monospace" ]
        [ viewTabs model
        , case model.tab of
            ScenarioTab -> viewScenarioTab model
            SweepTab    -> viewSweepTab model
        ]


viewTabs : Model -> Html Msg
viewTabs model =
    let
        tabBtn t lbl =
            button
                [ onClick (SwitchTab t)
                , style "margin-right" "0.4rem"
                , style "padding" "0.3rem 0.8rem"
                , style "font-family" "monospace"
                , style "cursor" "pointer"
                , style "border" (if model.tab == t then "2px solid #555" else "1px solid #ccc")
                , style "background" (if model.tab == t then "#e8e8e8" else "white")
                ]
                [ text lbl ]
    in
    div [ style "margin-bottom" "0.75rem" ]
        [ tabBtn ScenarioTab "Simulation"
        , tabBtn SweepTab    "Scaling Study"
        ]


viewScenarioTab : Model -> Html Msg
viewScenarioTab model =
    div []
        [ div [ style "margin-bottom" "0.5rem" ]
            [ h2 [ style "margin" "0 0 0.4rem" ] [ text model.scenario.config.meta.title ]
            , select
                [ onInput SelectScenario
                , style "margin-right" "0.5rem"
                , Html.Attributes.value model.selected
                ]
                [ option [ value "belter-shipyard" ] [ text "Tycho Station — Ship Docking (expanse)" ]
                , option [ value "supermarket"     ] [ text "Busy Supermarket — Checkout" ]
                , option [ value "software-team"   ] [ text "Software Team — Sprint Board" ]
                , option [ value "emergency-dept"  ] [ text "Hospital Emergency Department" ]
                , option [ value "single-worker"   ] [ text "M/M/1 Single Worker (plain)" ]
                , option [ value "two-parallel"    ] [ text "M/M/2 Two Parallel (plain)" ]
                , option [ value "three-pipeline"  ] [ text "Three-stage Pipeline (plain)" ]
                ]
            ]
        , Html.map ScenarioMsg (Scenario.view model.scenario)
        ]


-- ── Sweep tab ─────────────────────────────────────────────────────────────────

viewSweepTab : Model -> Html Msg
viewSweepTab model =
    let
        modeBtn m lbl =
            button
                [ onClick (SetSweepMode m)
                , style "padding" "0.25rem 0.7rem"
                , style "margin-right" "0.3rem"
                , style "font-family" "monospace"
                , style "cursor" "pointer"
                , style "border" (if model.sweepMode == m then "2px solid #555" else "1px solid #ccc")
                , style "background" (if model.sweepMode == m then "#e8e8e8" else "white")
                ]
                [ text lbl ]

        chartArea =
            case model.sweepMode of
                WorkerSweep ->
                    case model.workerResults of
                        Nothing  -> div [ style "color" "#888" ] [ text "Configure and press Run." ]
                        Just res -> viewWorkerChart model res

                DispatchSweep ->
                    case model.dispatchResults of
                        Nothing  -> div [ style "color" "#888" ] [ text "Configure and press Run." ]
                        Just res -> viewDispatchChart model res
    in
    div []
        [ div [ style "display" "flex", style "align-items" "baseline", style "gap" "1rem", style "margin-bottom" "0.75rem" ]
            [ h2 [ style "margin" "0" ] [ text "Scaling Study" ]
            , modeBtn WorkerSweep  "X: Workers"
            , modeBtn DispatchSweep "X: Dispatch time"
            ]
        , div [ style "display" "flex", style "gap" "2rem", style "align-items" "flex-start" ]
            [ viewSweepControls model
            , div [ style "flex" "1" ] [ chartArea ]
            ]
        ]


viewSweepControls : Model -> Html Msg
viewSweepControls model =
    let
        cfg = model.sweepCfg

        -- Value is always a raw string; min is "" for no constraint.
        field lbl minVal val toMsg =
            div [ style "margin-bottom" "0.4rem" ]
                [ span [ style "display" "inline-block", style "width" "11rem" ] [ text lbl ]
                , input
                    ([ type_ "number", value val, onInput toMsg
                     , style "width" "5rem", style "font-family" "monospace"
                     ] ++ if minVal /= "" then [ Html.Attributes.min minVal ] else [])
                    []
                ]

        si = model.sweepInputs

        mu  = String.toFloat si.serviceTimeMu  |> Maybe.withDefault cfg.serviceTimeMu
        sig = String.toFloat si.serviceTimeSig |> Maybe.withDefault cfg.serviceTimeSig
    in
    div [ style "width" "18rem", style "flex-shrink" "0" ]
        [ h3 [ style "margin" "0 0 0.5rem" ] [ text "Parameters" ]
        , field "Max workers:"      "1"    si.maxWorkers     SetMaxWorkers
        , field "Arrival rate λ:"   "0.01" si.arrivalRate    SetArrivalRate
        , field "Service μ:"        ""     si.serviceTimeMu  SetServiceMu
        , field "Service σ:"        "0"    si.serviceTimeSig SetServiceSig
        , div [ style "margin-bottom" "0.4rem", style "color" "#666", style "font-size" "0.8rem", style "padding-left" "11rem" ]
            [ text ("≈ " ++ fmtCompact (e ^ (mu + sig ^ 2 / 2)) ++ " ticks/job mean") ]
        , field "Replicas:"         "1"    si.replicas       SetReplicas
        , field "Duration (ticks):" "1"    si.duration       SetDuration

        , h3 [ style "margin" "0.8rem 0 0.4rem" ] [ text "Series" ]
        , div []
            (List.indexedMap
                (\i v ->
                    div [ style "margin-bottom" "0.3rem", style "display" "flex", style "align-items" "center" ]
                        [ div
                            [ style "width" "12px", style "height" "12px"
                            , style "border-radius" "2px"
                            , style "background" (seriesColor i)
                            , style "margin-right" "0.4rem", style "flex-shrink" "0"
                            ]
                            []
                        , span [ style "font-size" "0.82rem", style "line-height" "1.3" ]
                            [ text v.label ]
                        ]
                )
                cfg.variants
            )

        , h3 [ style "margin" "0.8rem 0 0.4rem" ] [ text "Meeting settings" ]
        , field "Frequency (ticks):" "0" si.meetingEvery SetMeetingEvery
        , field "Duration (ticks):"  "1" si.meetingLen   SetMeetingLen

        , (if model.sweepMode == DispatchSweep then
               div []
                   [ h3 [ style "margin" "0.8rem 0 0.4rem" ] [ text "Dispatch sweep" ]
                   , field "Max dispatch time:" "0" si.maxDispatch SetMaxDispatch
                   ]
           else text ""
          )

        , h3 [ style "margin" "0.8rem 0 0.4rem" ] [ text "Presets" ]
        , button
            [ onClick (LoadPreset PythonUsl)
            , style "font-family" "monospace"
            , style "font-size" "0.8rem"
            , style "cursor" "pointer"
            , style "padding" "0.2rem 0.6rem"
            , style "border" "1px solid #aaa"
            , style "border-radius" "3px"
            , style "background" "#f5f5f5"
            ]
            [ text "Python USL" ]

        , div [ style "margin-top" "0.5rem" ]
            [ button
                [ onClick ToggleStochastic
                , style "font-family" "monospace"
                , style "font-size" "0.8rem"
                , style "cursor" "pointer"
                , style "padding" "0.2rem 0.6rem"
                , style "border" "1px solid #aaa"
                , style "border-radius" "3px"
                , style "background" (if cfg.stochastic then "#2e7d32" else "#f5f5f5")
                , style "color" (if cfg.stochastic then "white" else "#333")
                ]
                [ text ((if cfg.stochastic then "☑" else "☐") ++ " Random meetings + exp service") ]
            ]
        , div [ style "color" "#666", style "font-size" "0.72rem", style "margin-top" "0.25rem", style "line-height" "1.3" ]
            [ text "Seed-driven random meeting times & durations + exponential service times (Python-faithful). Produces the large, N-growing variance." ]
        , (if cfg.stochastic then
               div [ style "margin-top" "0.5rem" ]
                   [ field "Meeting grip (0–1):" "0" si.meetingGrip SetMeetingGrip
                   , div [ style "color" "#666", style "font-size" "0.72rem", style "line-height" "1.3", style "padding-left" "11rem" ]
                       [ text "0 = clean halt, full recovery. 1 = progressive strangle: ongoing work keeps deferring the meeting, locking workers one-by-one (heavy variance, like Python)." ]
                   ]
           else
               text ""
          )

        , h3 [ style "margin" "0.8rem 0 0.4rem" ] [ text "Display" ]
        , div []
            [ radioBtn ShowThroughput model.sweepChart "Throughput (jobs/tick)"
            , radioBtn ShowCycleTime  model.sweepChart "Avg cycle time (ticks)"
            ]

        , if model.sweepRunning then
            let
                pct =
                    case model.sweepProgress of
                        Nothing -> 0
                        Just p  ->
                            if p.total == 0 then 100
                            else (p.total - List.length p.remaining) * 100 // p.total
            in
            div [ style "margin-top" "0.8rem" ]
                [ div
                    [ style "background" "#e0e0e0"
                    , style "border-radius" "4px"
                    , style "height" "6px"
                    , style "width" "100%"
                    , style "margin-bottom" "0.5rem"
                    ]
                    [ div
                        [ style "background" "#2196F3"
                        , style "height" "100%"
                        , style "border-radius" "4px"
                        , style "width" (String.fromInt pct ++ "%")
                        ]
                        []
                    ]
                , button
                    [ onClick StopSweep
                    , style "padding" "0.35rem 1rem"
                    , style "font-family" "monospace"
                    , style "font-size" "0.95rem"
                    , style "cursor" "pointer"
                    , style "background" "#c62828"
                    , style "color" "white"
                    , style "border" "none"
                    , style "border-radius" "3px"
                    ]
                    [ text ("■ Stop  " ++ String.fromInt pct ++ "%") ]
                ]
          else
            button
                [ onClick RunSweep
                , style "margin-top" "0.8rem"
                , style "padding" "0.4rem 1.2rem"
                , style "font-family" "monospace"
                , style "font-size" "1rem"
                , style "cursor" "pointer"
                ]
                [ text "▶ Run" ]
        ]


radioBtn : ChartMetric -> ChartMetric -> String -> Html Msg
radioBtn target current lbl =
    label [ style "display" "block", style "margin-bottom" "0.25rem", style "cursor" "pointer" ]
        [ input
            [ type_ "radio"
            , checked (target == current)
            , onClick (SetMetric target)
            , style "margin-right" "0.3rem"
            ]
            []
        , text lbl
        ]


-- ── Chart ─────────────────────────────────────────────────────────────────────

seriesColor : Int -> String
seriesColor i =
    case i of
        0 -> "#2196F3"
        1 -> "#FF9800"
        2 -> "#4CAF50"
        3 -> "#E91E63"
        4 -> "#9C27B0"
        _ -> "#607D8B"


viewWorkerChart : Model -> List SweepResult -> Html Msg
viewWorkerChart model results =
    let
        w  = 600.0
        h  = 340.0
        pl = 55.0   -- left padding (y-axis labels)
        pr = 20.0
        pt = 20.0
        pb = 45.0   -- bottom padding (x-axis labels)
        pw = w - pl - pr
        ph = h - pt - pb

        metric r =
            case model.sweepChart of
                ShowThroughput -> r.throughput
                ShowCycleTime  -> r.cycleTime

        -- Gather all mean values to auto-scale y-axis
        allP95s =
            results
                |> List.concatMap
                    (\res -> List.map (\p -> (metric p).p95) res.points)

        yMax_ = List.maximum allP95s |> Maybe.withDefault 1.0
        yMax  = yMax_ * 1.1    -- 10 % headroom
        yMin  = 0.0

        -- Use the in-progress config's maxWorkers while computing; derive from
        -- actual results after completion so the scale is always correct.
        nWorkers =
            case model.sweepProgress of
                Just p  -> p.parsedCfg.maxWorkers
                Nothing ->
                    results
                        |> List.concatMap (.points >> List.map .workers)
                        |> List.maximum
                        |> Maybe.withDefault model.sweepCfg.maxWorkers

        -- Coordinate transforms
        xOf n    = pl + (toFloat n - 1.0) / toFloat (max 1 (nWorkers - 1)) * pw
        yOf v    = pt + ph - (v - yMin) / (max 0.0001 (yMax - yMin)) * ph

        -- Grid lines
        yTicks = niceYTicks yMin yMax 5
        gridLines =
            List.map
                (\yv ->
                    Svg.g []
                        [ Svg.line
                            [ SA.x1 (ft pl), SA.y1 (ft (yOf yv))
                            , SA.x2 (ft (pl + pw)), SA.y2 (ft (yOf yv))
                            , SA.stroke "#ddd", SA.strokeWidth "1"
                            ]
                            []
                        , Svg.text_
                            [ SA.x (ft (pl - 4)), SA.y (ft (yOf yv + 4))
                            , SA.textAnchor "end"
                            , SA.fontSize "11", SA.fill "#555"
                            ]
                            [ Svg.text (fmtFloat yv) ]
                        ]
                )
                yTicks

        -- X-axis tick labels — thinned at large N to avoid crowding.
        xTickStep =
            if nWorkers <= 10 then 1
            else if nWorkers <= 25 then 5
            else 10

        xLabels =
            List.range 1 nWorkers
                |> List.filter (\n -> n == 1 || n == nWorkers || modBy xTickStep n == 0)
                |> List.map
                    (\n ->
                        Svg.text_
                            [ SA.x (ft (xOf n))
                            , SA.y (ft (pt + ph + 18))
                            , SA.textAnchor "middle"
                            , SA.fontSize "12", SA.fill "#444"
                            ]
                            [ Svg.text (String.fromInt n) ]
                    )

        -- One series per result
        seriesSvg =
            List.indexedMap
                (\i res ->
                    let
                        color = seriesColor i
                        pts   = res.points

                        -- Mean line
                        lineStr =
                            pts
                                |> List.map (\p -> ft (xOf p.workers) ++ "," ++ ft (yOf (metric p).mean))
                                |> String.join " "

                        -- Min–max band (full observed range across replicas)
                        bandStr =
                            (List.map (\p -> ft (xOf p.workers) ++ "," ++ ft (yOf (metric p).min)) pts
                             ++ List.map (\p -> ft (xOf p.workers) ++ "," ++ ft (yOf (metric p).max)) (List.reverse pts))
                                |> String.join " "

                        minLineStr =
                            pts |> List.map (\p -> ft (xOf p.workers) ++ "," ++ ft (yOf (metric p).min)) |> String.join " "

                        maxLineStr =
                            pts |> List.map (\p -> ft (xOf p.workers) ++ "," ++ ft (yOf (metric p).max)) |> String.join " "

                        -- Individual replica dots (scatter)
                        rawField p =
                            case model.sweepChart of
                                ShowThroughput -> p.rawThroughput
                                ShowCycleTime  -> p.rawCycleTime

                        replicaDots =
                            List.concatMap
                                (\p ->
                                    List.map
                                        (\v ->
                                            Svg.circle
                                                [ SA.cx (ft (xOf p.workers))
                                                , SA.cy (ft (yOf v))
                                                , SA.r "2.5"
                                                , SA.fill color
                                                , SA.opacity "0.28"
                                                ]
                                                []
                                        )
                                        (rawField p)
                                )
                                pts

                    in
                    Svg.g []
                        (Svg.polygon [ SA.points bandStr, SA.fill color, SA.opacity "0.12" ] []
                         :: replicaDots
                         ++ [ Svg.polyline [ SA.points minLineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "1", SA.strokeDasharray "3,3", SA.opacity "0.6" ] []
                            , Svg.polyline [ SA.points maxLineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "1", SA.strokeDasharray "3,3", SA.opacity "0.6" ] []
                            , Svg.polyline [ SA.points lineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "2" ] []
                            ]
                        )
                )
                results

        -- Legend
        legend =
            List.indexedMap
                (\i res ->
                    Svg.g [ SA.transform ("translate(0," ++ String.fromInt (i * 18) ++ ")") ]
                        [ Svg.rect
                            [ SA.x (ft (pl + pw + 6)), SA.y "-5"
                            , SA.width "10", SA.height "10"
                            , SA.fill (seriesColor i)
                            ]
                            []
                        , Svg.text_
                            [ SA.x (ft (pl + pw + 20)), SA.y "4"
                            , SA.fontSize "10", SA.fill "#333"
                            ]
                            [ Svg.text res.variant.label ]
                        ]
                )
                results

        yLabel =
            case model.sweepChart of
                ShowThroughput -> "Throughput (jobs/tick)"
                ShowCycleTime  -> "Avg cycle time (ticks)"
    in
    div []
        [ Svg.svg
            [ SA.width  (String.fromFloat (w + 260))
            , SA.height (String.fromFloat h)
            , SA.style  "font-family: monospace; overflow: visible;"
            ]
            (gridLines
            ++ xLabels
            ++ seriesSvg
            ++ [ -- Axes
                 Svg.line [ SA.x1 (ft pl), SA.y1 (ft pt), SA.x2 (ft pl), SA.y2 (ft (pt + ph)), SA.stroke "#888", SA.strokeWidth "1" ] []
               , Svg.line [ SA.x1 (ft pl), SA.y1 (ft (pt + ph)), SA.x2 (ft (pl + pw)), SA.y2 (ft (pt + ph)), SA.stroke "#888", SA.strokeWidth "1" ] []
               -- X-axis title
               , Svg.text_ [ SA.x (ft (pl + pw / 2)), SA.y (ft (pt + ph + 35)), SA.textAnchor "middle", SA.fontSize "12", SA.fill "#444" ]
                   [ Svg.text "Number of workers" ]
               -- Y-axis title (rotated)
               , Svg.text_
                   [ SA.transform ("rotate(-90," ++ ft 12 ++ "," ++ ft (pt + ph / 2) ++ ")")
                   , SA.x (ft 12), SA.y (ft (pt + ph / 2))
                   , SA.textAnchor "middle", SA.fontSize "11", SA.fill "#555"
                   ]
                   [ Svg.text yLabel ]
               -- Legend group
               , Svg.g [ SA.transform ("translate(0," ++ ft (pt + 4) ++ ")") ]
                   legend
               ]
            )
        ]


-- ── Dispatch-time chart ───────────────────────────────────────────────────────

viewDispatchChart : Model -> List DispatchSweepSeries -> Html Msg
viewDispatchChart model series =
    let
        w  = 600.0
        h  = 340.0
        pl = 55.0
        pr = 20.0
        pt = 20.0
        pb = 45.0
        pw = w - pl - pr
        ph = h - pt - pb

        metric p =
            case model.sweepChart of
                ShowThroughput -> p.throughput
                ShowCycleTime  -> p.cycleTime

        rawField p =
            case model.sweepChart of
                ShowThroughput -> p.rawThroughput
                ShowCycleTime  -> p.rawCycleTime

        allDts =
            series
                |> List.head
                |> Maybe.map (.points >> List.map .dispatchTime)
                |> Maybe.withDefault []

        dtMin = List.minimum allDts |> Maybe.withDefault 0
        dtMax = List.maximum allDts |> Maybe.withDefault 1

        allP95s =
            series
                |> List.concatMap (\s -> List.map (\p -> (metric p).p95) s.points)

        yMax = (List.maximum allP95s |> Maybe.withDefault 1.0) * 1.1
        yMin = 0.0

        xOf dt = pl + toFloat (dt - dtMin) / toFloat (max 1 (dtMax - dtMin)) * pw
        yOf v  = pt + ph - (v - yMin) / max 0.0001 (yMax - yMin) * ph

        yTicks   = niceYTicks yMin yMax 5
        gridLines =
            List.map
                (\yv ->
                    Svg.g []
                        [ Svg.line [ SA.x1 (ft pl), SA.y1 (ft (yOf yv)), SA.x2 (ft (pl+pw)), SA.y2 (ft (yOf yv)), SA.stroke "#ddd", SA.strokeWidth "1" ] []
                        , Svg.text_ [ SA.x (ft (pl - 4)), SA.y (ft (yOf yv + 4)), SA.textAnchor "end", SA.fontSize "11", SA.fill "#555" ] [ Svg.text (fmtFloat yv) ]
                        ]
                )
                yTicks

        xLabels =
            allDts
                |> List.map
                    (\dt ->
                        Svg.text_
                            [ SA.x (ft (xOf dt)), SA.y (ft (pt+ph+18))
                            , SA.textAnchor "middle", SA.fontSize "11", SA.fill "#444"
                            ]
                            [ Svg.text (String.fromInt dt) ]
                    )

        seriesSvg =
            List.indexedMap
                (\i s ->
                    let
                        color = seriesColor i
                        pts   = s.points

                        lineStr =
                            pts |> List.map (\p -> ft (xOf p.dispatchTime) ++ "," ++ ft (yOf (metric p).mean)) |> String.join " "

                        bandStr =
                            (List.map (\p -> ft (xOf p.dispatchTime) ++ "," ++ ft (yOf (metric p).min)) pts
                             ++ List.map (\p -> ft (xOf p.dispatchTime) ++ "," ++ ft (yOf (metric p).max)) (List.reverse pts))
                                |> String.join " "

                        minLineStr =
                            pts |> List.map (\p -> ft (xOf p.dispatchTime) ++ "," ++ ft (yOf (metric p).min)) |> String.join " "

                        maxLineStr =
                            pts |> List.map (\p -> ft (xOf p.dispatchTime) ++ "," ++ ft (yOf (metric p).max)) |> String.join " "

                        replicaDots =
                            List.concatMap
                                (\p ->
                                    List.map
                                        (\v -> Svg.circle [ SA.cx (ft (xOf p.dispatchTime)), SA.cy (ft (yOf v)), SA.r "2.5", SA.fill color, SA.opacity "0.28" ] [])
                                        (rawField p)
                                )
                                pts

                    in
                    Svg.g []
                        (Svg.polygon [ SA.points bandStr, SA.fill color, SA.opacity "0.12" ] []
                         :: replicaDots
                         ++ [ Svg.polyline [ SA.points minLineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "1", SA.strokeDasharray "3,3", SA.opacity "0.6" ] []
                            , Svg.polyline [ SA.points maxLineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "1", SA.strokeDasharray "3,3", SA.opacity "0.6" ] []
                            , Svg.polyline [ SA.points lineStr, SA.fill "none", SA.stroke color, SA.strokeWidth "2" ] []
                            ]
                        )
                )
                series

        legend =
            List.indexedMap
                (\i s ->
                    Svg.g [ SA.transform ("translate(0," ++ String.fromInt (i * 18) ++ ")") ]
                        [ Svg.rect [ SA.x (ft (pl+pw+6)), SA.y "-5", SA.width "10", SA.height "10", SA.fill (seriesColor i) ] []
                        , Svg.text_ [ SA.x (ft (pl+pw+20)), SA.y "4", SA.fontSize "10", SA.fill "#333" ]
                            [ Svg.text (String.fromInt s.workers ++ " worker" ++ (if s.workers == 1 then "" else "s")) ]
                        ]
                )
                series

        yLabel =
            case model.sweepChart of
                ShowThroughput -> "Throughput (jobs/tick)"
                ShowCycleTime  -> "Avg cycle time (ticks)"
    in
    div []
        [ Svg.svg
            [ SA.width (String.fromFloat (w + 160)), SA.height (String.fromFloat h)
            , SA.style "font-family: monospace; overflow: visible;"
            ]
            (gridLines
             ++ xLabels
             ++ seriesSvg
             ++ [ Svg.line [ SA.x1 (ft pl), SA.y1 (ft pt), SA.x2 (ft pl), SA.y2 (ft (pt+ph)), SA.stroke "#888", SA.strokeWidth "1" ] []
                , Svg.line [ SA.x1 (ft pl), SA.y1 (ft (pt+ph)), SA.x2 (ft (pl+pw)), SA.y2 (ft (pt+ph)), SA.stroke "#888", SA.strokeWidth "1" ] []
                , Svg.text_ [ SA.x (ft (pl+pw/2)), SA.y (ft (pt+ph+35)), SA.textAnchor "middle", SA.fontSize "12", SA.fill "#444" ] [ Svg.text "Dispatch time (ticks)" ]
                , Svg.text_
                    [ SA.transform ("rotate(-90," ++ ft 12 ++ "," ++ ft (pt+ph/2) ++ ")")
                    , SA.x (ft 12), SA.y (ft (pt+ph/2)), SA.textAnchor "middle", SA.fontSize "11", SA.fill "#555"
                    ]
                    [ Svg.text yLabel ]
                , Svg.g [ SA.transform ("translate(0," ++ ft (pt+4) ++ ")") ] legend
                ]
            )
        ]


-- ── Helpers ───────────────────────────────────────────────────────────────────

ft : Float -> String
ft = String.fromFloat


fmtFloat : Float -> String
fmtFloat v =
    -- Round to 2 significant decimal places for chart axis labels.
    -- Only safe for numbers that fit in a float64 without 32-bit coercion issues
    -- (i.e. the input should already be a "small" axis tick, not an arbitrary float).
    let
        rounded = toFloat (round (v * 100)) / 100
    in
    String.fromFloat rounded


-- Compact formatter for potentially-huge values (service time hint, etc.).
-- Avoids multiplying by a large constant before round(), preventing Int overflow.
fmtCompact : Float -> String
fmtCompact v =
    if v >= 1.0e9 then
        String.fromFloat (toFloat (round (v / 1.0e8)) / 10) ++ "B"
    else if v >= 1.0e6 then
        String.fromFloat (toFloat (round (v / 1.0e5)) / 10) ++ "M"
    else if v >= 1.0e3 then
        String.fromFloat (toFloat (round (v / 100)) / 10) ++ "K"
    else if v >= 10 then
        String.fromFloat (toFloat (round v))
    else
        String.fromFloat (toFloat (round (v * 10)) / 10)


niceYTicks : Float -> Float -> Int -> List Float
niceYTicks lo hi n =
    let
        range  = hi - lo
        step0  = range / toFloat n
        mag    = 10.0 ^ toFloat (floor (logBase 10 step0))
        nice   = if step0 / mag < 2 then mag
                 else if step0 / mag < 5 then 2 * mag
                 else 5 * mag
        first  = toFloat (ceiling (lo / nice)) * nice
    in
    List.range 0 (n + 2)
        |> List.map (\i -> first + toFloat i * nice)
        |> List.filter (\v -> v <= hi + nice * 0.01)


-- ── Boilerplate ───────────────────────────────────────────────────────────────

subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.map ScenarioMsg (Scenario.subscriptions model.scenario)


main : Program () Model Msg
main =
    Browser.element
        { init = init, update = update, view = view, subscriptions = subscriptions }


dummyCfg : ScenarioConfig.ScenarioConfig
dummyCfg =
    { meta = { id = "err", title = "Error", theme = "plain", seed = 0, speed = 1 }
    , nodes = [], queues = [], edges = [], locks = [], scheduledEvents = []
    }
