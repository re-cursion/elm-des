module Theme.Plain exposing (plainTheme)

{-| A clean, minimal theme with muted tones and simple dot job markers.
Intended as a readable default when the Expanse aesthetic is unwanted,
and as a reference starting point for new themes. -}

import IsoTheme exposing (IsoTheme, jobBoxStyle, priorityColor)
import Job exposing (Priority(..))
import ScenarioConfig
import SceneObject exposing (BoxStyle, SceneObject, SceneShape(..))
import Svg
import Svg.Attributes as SA


plainTheme : IsoTheme msg
plainTheme =
    { floorSlabColors = { top = "#2B3A42", left = "#1C2930", right = "#141E24" }
    , floorTiles      = plainFloorTiles
    , nodeStyle       = plainNodeStyle
    , queueColors     = { top = "#607D8B", left = "#455A64", right = "#37474F" }
    , socketColors    = { top = "#2F3E46", left = "#26333A", right = "#1C262C" }
    , jobMarker       = \sx sy _ camScale prio ->
        Svg.circle
            [ SA.cx (String.fromFloat sx)
            , SA.cy (String.fromFloat sy)
            , SA.r  (String.fromFloat (5 * camScale / 48.0))
            , SA.fill (priorityColor prio)
            ] []
    , decor           = \_ _ _ _ -> []
    , showSparks      = False
    , showTrail       = False
    , showApproach    = False
    , svgDefs         = Svg.g [] []
    , landingPadSize  = 1.4
    , queueDecor      = \_ _ -> []
    , jobInQueue      = plainJobInQueue
    }


plainJobInQueue : Float -> Float -> Float -> Job.Priority -> SceneObject msg
plainJobInQueue x h z prio =
    { pos    = { x = x, y = h + 0.05, z = z }
    , height = 0.28
    , shape  = Box (jobBoxStyle prio)
    }


plainFloorTiles : { x0 : Int, z0 : Int, x1 : Int, z1 : Int } -> List (SceneObject msg)
plainFloorTiles bounds =
    let
        cols = List.range bounds.x0 (bounds.x1 - 1)
        rows = List.range bounds.z0 (bounds.z1 - 1)
    in
    List.concatMap
        (\col ->
            List.map
                (\row ->
                    { pos    = { x = toFloat col + 0.5, y = 0.001, z = toFloat row + 0.5 }
                    , height = 0.0
                    , shape  = FlatTile
                        { w      = 0.96
                        , d      = 0.96
                        , fill   = if modBy 2 (col + row) == 0 then "#37474F" else "#2E3C44"
                        , stroke = "#26333A"
                        }
                    }
                )
                rows
        )
        cols


plainNodeStyle : ScenarioConfig.NodeSpecKind -> Float -> BoxStyle
plainNodeStyle kind u =
    case kind of
        ScenarioConfig.SourceSpec _ ->
            { topColour = "#4CAF50", leftColour = "#388E3C", rightColour = "#2E7D32", w = 1.0, d = 1.0 }

        ScenarioConfig.SinkSpec ->
            { topColour = "#9E9E9E", leftColour = "#757575", rightColour = "#616161", w = 1.0, d = 1.0 }

        ScenarioConfig.WorkerSpec _ ->
            let top = if u > 0.8 then "#EF5350" else if u > 0.5 then "#FFA726" else "#42A5F5"
            in { topColour = top, leftColour = darken top, rightColour = darken2 top, w = 1.0, d = 1.0 }

        ScenarioConfig.DispatcherSpec _ ->
            { topColour = "#AB47BC", leftColour = "#7B1FA2", rightColour = "#6A1B9A", w = 1.0, d = 1.0 }

        ScenarioConfig.InterruptSpec ->
            { topColour = "#F44336", leftColour = "#C62828", rightColour = "#B71C1C", w = 0.6, d = 0.6 }


darken : String -> String
darken c =
    case c of
        "#EF5350" -> "#C62828"
        "#FFA726" -> "#E65100"
        "#42A5F5" -> "#1565C0"
        _         -> "#333"


darken2 : String -> String
darken2 c =
    case c of
        "#EF5350" -> "#B71C1C"
        "#FFA726" -> "#BF360C"
        "#42A5F5" -> "#0D47A1"
        _         -> "#222"
