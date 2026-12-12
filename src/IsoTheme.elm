module IsoTheme exposing
    ( IsoTheme
    , floorBounds
    , jobBoxStyle
    , priorityColor
    , priorityScale
    , smilPulse
    )

{-| Shared theme type and floor/priority utilities. Lives here (not in
IsoRenderer) to avoid circular imports when themes import the type they implement. -}

import Job exposing (Priority(..))
import ScenarioConfig exposing (ScenarioConfig, QueueSpec)
import SceneObject exposing (BoxStyle, SceneObject)
import Svg exposing (Svg)
import Svg.Attributes as SA


{-| All visual decisions that differ between themes. Resolved once from the
scenario's `meta.theme` string; the rest of the renderer is string-comparison-free. -}
type alias IsoTheme msg =
    { floorSlabColors : { top : String, left : String, right : String }
    , floorTiles      : { x0 : Int, z0 : Int, x1 : Int, z1 : Int } -> List (SceneObject msg)
    , nodeStyle       : ScenarioConfig.NodeSpecKind -> Float -> BoxStyle
    , queueColors     : { top : String, left : String, right : String }
    , socketColors    : { top : String, left : String, right : String }
    , jobMarker       : Float -> Float -> Float -> Float -> Priority -> Svg msg
    , decor           : ScenarioConfig.NodeSpec -> { x : Float, y : Float, z : Float } -> Float -> Float -> List (SceneObject msg)
    , showSparks      : Bool
    , showTrail       : Bool
    , showApproach    : Bool
    , svgDefs         : Svg msg
    , landingPadSize  : Float
    , queueDecor      : QueueSpec -> List Priority -> List (SceneObject msg)
    , jobInQueue      : Float -> Float -> Float -> Priority -> SceneObject msg
    }


{-| Integer floor-tile bounds, padded 1.5 tiles beyond the extreme node/queue
positions. Both IsoRenderer (for the slab) and theme floor-tile generators use
this so they all draw over the same footprint. -}
floorBounds : ScenarioConfig -> { x0 : Int, z0 : Int, x1 : Int, z1 : Int }
floorBounds cfg =
    let
        allX = List.map .x cfg.nodes ++ List.map .x cfg.queues
        allZ = List.map .y cfg.nodes ++ List.map .y cfg.queues

        minWX = (List.minimum allX |> Maybe.withDefault 0)   / 48.0
        maxWX = (List.maximum allX |> Maybe.withDefault 480) / 48.0
        minWZ = (List.minimum allZ |> Maybe.withDefault 0)   / 48.0
        maxWZ = (List.maximum allZ |> Maybe.withDefault 240) / 48.0
    in
    { x0 = floor   (minWX - 1.5)
    , z0 = floor   (minWZ - 1.5)
    , x1 = ceiling (maxWX + 1.5)
    , z1 = ceiling (maxWZ + 1.5)
    }


jobBoxStyle : Priority -> BoxStyle
jobBoxStyle prio =
    case prio of
        Low      -> { topColour = "#b2bec3", leftColour = "#8e9aa3", rightColour = "#747e86", w = 0.25, d = 0.35 }
        Normal   -> { topColour = "#74b9ff", leftColour = "#4a9de0", rightColour = "#2e7fc4", w = 0.25, d = 0.35 }
        High     -> { topColour = "#fdcb6e", leftColour = "#e0b050", rightColour = "#c49030", w = 0.25, d = 0.35 }
        Critical -> { topColour = "#d63031", leftColour = "#b52021", rightColour = "#961010", w = 0.25, d = 0.35 }


priorityColor : Priority -> String
priorityColor p =
    case p of
        Low      -> "#b2bec3"
        Normal   -> "#74b9ff"
        High     -> "#fdcb6e"
        Critical -> "#d63031"


priorityScale : Priority -> Float
priorityScale p =
    case p of
        Low      -> 0.82
        Normal   -> 1.0
        High     -> 1.18
        Critical -> 1.38


{-| A looping SMIL `<animate>` child — pulses an attribute through `values`
without any per-frame work in Elm (the browser drives it). -}
smilPulse : String -> String -> String -> Svg msg
smilPulse attr values dur =
    Svg.node "animate"
        [ SA.attributeName attr
        , SA.values values
        , SA.dur dur
        , SA.repeatCount "indefinite"
        ]
        []
