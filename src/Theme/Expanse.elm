module Theme.Expanse exposing (expanseTheme)

{-| The Expanse visual theme: dark space-station palette, distinct ship
silhouettes per priority, welding sparks, approach vectors, and a world-space
hexagonal deck-plating floor. -}

import IsoTheme exposing (IsoTheme, priorityColor, priorityScale, smilPulse)
import Job exposing (Priority(..))
import ScenarioConfig exposing (NodeSpec, QueueSpec)
import SceneObject exposing (BoxStyle, SceneObject, SceneShape(..))
import Svg exposing (Svg)
import Svg.Attributes as SA


expanseTheme : IsoTheme msg
expanseTheme =
    { floorSlabColors = { top = "#0A1422", left = "#060D16", right = "#04090F" }
    , floorTiles      = hexFloorTiles
    , nodeStyle       = expanseNodeStyle
    , queueColors     = { top   = "rgba(20,70,130,0.13)"
                        , left  = "rgba(20,70,130,0.22)"
                        , right = "rgba(20,70,130,0.08)" }
    , socketColors    = { top   = "rgba(38,198,218,0.18)"
                        , left  = "rgba(15,70,120,0.12)"
                        , right = "rgba(15,70,120,0.08)" }
    , jobMarker       = shipMarker
    , decor           = expanseDecor
    , showSparks      = True
    , showTrail       = True
    , showApproach    = True
    , svgDefs         = hexQueueDefs
    , landingPadSize  = 1.1
    , queueDecor      = expanseQueueDecor
    , jobInQueue      = expanseJobInQueue
    }


-- ── Hex floor ─────────────────────────────────────────────────────────────────

{-| World-space flat-top hexagonal deck tiles. Vertices are computed in world
XZ coordinates and projected through the camera, so the grid rotates correctly
when the camera spins — unlike an SVG pattern fill.

Flat-top orientation: vertices at 0°, 60°, 120°, 180°, 240°, 300°.
  column pitch = r * 1.5
  row pitch    = r * √3
  odd columns shifted +row_pitch/2 in z
-}
hexFloorTiles : { x0 : Int, z0 : Int, x1 : Int, z1 : Int } -> List (SceneObject msg)
hexFloorTiles bounds =
    let
        r   = 0.55
        dx  = r * 1.5
        dz  = r * sqrt 3.0

        -- Extend one extra hex beyond the integer bounds so there are no
        -- visible gaps at the floor edges when the camera is tilted.
        x0f = toFloat bounds.x0 - dx
        z0f = toFloat bounds.z0 - dz
        x1f = toFloat bounds.x1 + dx
        z1f = toFloat bounds.z1 + dz

        nCols = ceiling ((x1f - x0f) / dx)
        nRows = ceiling ((z1f - z0f) / dz)

        -- Flat-top hex: 6 absolute world-space XZ vertices around centre (cx, cz).
        hexVerts cx cz =
            List.range 0 5
                |> List.map
                    (\i ->
                        let angle = toFloat i * pi / 3.0
                        in { x = cx + r * cos angle, z = cz + r * sin angle }
                    )

        -- Three-shade panel sections cycling by column; in isometric view this
        -- projects as diagonal floor-plate strips.
        hexFill col _ =
            case modBy 3 col of
                0 -> "#0A1B2E"
                1 -> "#162D48"
                _ -> "#1C3A5C"

        hexAt cx cz col row =
            { pos    = { x = cx, y = 0.002, z = cz }
            , height = 0.0
            , shape  = FlatPolygon3D
                { vertices = hexVerts cx cz
                , fill     = hexFill col row
                , stroke   = "#1A3050"
                }
            }

        rowsForCol col =
            let
                cx   = x0f + toFloat col * dx
                zOff = if modBy 2 col == 0 then 0.0 else dz / 2.0
            in
            List.range 0 nRows
                |> List.map
                    (\row ->
                        hexAt cx (z0f + toFloat row * dz + zOff) col row
                    )
    in
    List.range 0 nCols |> List.concatMap rowsForCol


-- ── Node styles ───────────────────────────────────────────────────────────────

expanseNodeStyle : ScenarioConfig.NodeSpecKind -> Float -> BoxStyle
expanseNodeStyle kind _ =
    case kind of
        ScenarioConfig.SourceSpec _ ->
            { topColour = "none", leftColour = "none", rightColour = "none", w = 1.0, d = 1.0 }

        ScenarioConfig.SinkSpec ->
            { topColour = "none", leftColour = "none", rightColour = "none", w = 1.0, d = 1.0 }

        ScenarioConfig.WorkerSpec _ ->
            { topColour = "none", leftColour = "none", rightColour = "none", w = 0.7, d = 0.7 }

        ScenarioConfig.DispatcherSpec _ ->
            { topColour = "none", leftColour = "none", rightColour = "none", w = 0.8, d = 0.8 }

        ScenarioConfig.InterruptSpec ->
            { topColour = "#B71C1C", leftColour = "#7F0000", rightColour = "#5D0000", w = 0.8, d = 0.8 }


-- ── Station decor ─────────────────────────────────────────────────────────────

{-| Expanse "station dressing" — extra SceneObjects that make each node kind
read as part of a space station rather than a plain box. All built from Box
primitives so they depth-sort with the rest of the scene.

  * Dock (worker): two docking-clamp arms on the −x approach face + a guidance
    light the ship noses up to.
  * Dispatcher (Traffic Control): an antenna mast topped by a cyan beacon.
  * Source/Sink (Arrivals/Departure): a jump-gate arch (two pylons + top beam).
-}
expanseDecor : NodeSpec -> { x : Float, y : Float, z : Float } -> Float -> Float -> List (SceneObject msg)
expanseDecor spec pos h nodeW =
    let
        boxAt px py pz w d ph top left right =
            { pos    = { x = px, y = py, z = pz }
            , height = ph
            , shape  = Box { topColour = top, leftColour = left, rightColour = right, w = w, d = d }
            }

        strut px py pz ph w colour =
            boxAt px py pz w w ph colour colour colour

        hw = nodeW / 2.0
    in
    case spec.kind of
        ScenarioConfig.WorkerSpec _ ->
            let
                hexR     = 0.90
                hexAngle i = toFloat i * pi / 3.0
                hexPt    i =
                    { x = pos.x + hexR * cos (hexAngle i)
                    , z = pos.z + hexR * sin (hexAngle i)
                    }
                hexVerts = List.range 0 5 |> List.map hexPt

                pillar i =
                    let v = hexPt i
                    in { pos    = { x = v.x, y = 0.0, z = v.z }
                       , height = h
                       , shape  = Box { topColour = "#37474F", leftColour = "#263238"
                                      , rightColour = "#1C262C", w = 0.09, d = 0.09 }
                       }

                -- Floor ring: outline only so landing-pad state colour shows through
                hexFloorRing =
                    { pos = { x = pos.x, y = 0.003, z = pos.z }, height = 0.0
                    , shape = FlatPolygon3D { vertices = hexVerts, fill = "none", stroke = "#26C6DA" }
                    }

                -- Top rim visible above the tallest node
                hexRim =
                    { pos = { x = pos.x, y = h + 0.04, z = pos.z }, height = 0.0
                    , shape = FlatPolygon3D { vertices = hexVerts, fill = "none", stroke = "#26C6DA" }
                    }

                -- Guidance light at the open approach gap (−x side, index 3 skipped)
                guidanceLight =
                    { pos    = { x = pos.x - hexR - 0.06, y = h * 0.45, z = pos.z }
                    , height = 0.1
                    , shape  = Box { topColour = "#26C6DA", leftColour = "#0097A7"
                                   , rightColour = "#006064", w = 0.10, d = 0.10 }
                    }
            in
            -- 5 pillars (skip index 3 = angle π = open approach side on −x)
            List.map pillar [ 0, 1, 2, 4, 5 ]
            ++ [ hexFloorRing, hexRim, guidanceLight ]

        ScenarioConfig.DispatcherSpec _ ->
            let
                -- Three support legs at 90°, 210°, 330° — a tripod base
                legR = 0.38
                leg a =
                    let lx = pos.x + legR * cos a
                        lz = pos.z + legR * sin a
                    in strut lx 0.0 lz h 0.07 "#546E7A"
                -- Floor ring in amber to distinguish from teal docks
                hexR2    = 0.52
                hexVerts2 =
                    List.range 0 5
                        |> List.map (\i ->
                            { x = pos.x + hexR2 * cos (toFloat i * pi / 3.0)
                            , z = pos.z + hexR2 * sin (toFloat i * pi / 3.0)
                            })
                hexRing =
                    { pos = { x = pos.x, y = 0.003, z = pos.z }, height = 0.0
                    , shape = FlatPolygon3D { vertices = hexVerts2, fill = "none", stroke = "#FFB300" }
                    }
                -- Compact control head on top of the legs
                head =
                    boxAt pos.x h pos.z (nodeW * 0.72) (nodeW * 0.72) 0.32
                        "#FFB300" "#E65100" "#BF360C"
                -- Antenna mast + pulsing beacon above the head
                mast   = strut pos.x (h + 0.32) pos.z 0.6 0.07 "#90A4AE"
                beacon =
                    { pos    = { x = pos.x, y = h + 0.92, z = pos.z }
                    , height = 0.14
                    , shape  = Box { topColour = "#4DD0E1", leftColour = "#26C6DA"
                                   , rightColour = "#0097A7", w = 0.16, d = 0.16 }
                    }
            in
            List.map leg [ pi / 2, pi / 2 + 2 * pi / 3, pi / 2 + 4 * pi / 3 ]
            ++ [ hexRing, head, mast, beacon ]

        ScenarioConfig.SourceSpec _ ->
            let
                hexVerts3 =
                    List.range 0 5
                        |> List.map (\i ->
                            { x = pos.x + hw * cos (toFloat i * pi / 3.0)
                            , z = pos.z + hw * sin (toFloat i * pi / 3.0)
                            })
                groundRing =
                    { pos = { x = pos.x, y = 0.003, z = pos.z }, height = 0.0
                    , shape = FlatPolygon3D { vertices = hexVerts3, fill = "none", stroke = "#00838F" }
                    }
            in
            groundRing :: gateArch pos h hw "#00838F"

        ScenarioConfig.SinkSpec ->
            let
                hexVerts4 =
                    List.range 0 5
                        |> List.map (\i ->
                            { x = pos.x + hw * cos (toFloat i * pi / 3.0)
                            , z = pos.z + hw * sin (toFloat i * pi / 3.0)
                            })
                groundRing =
                    { pos = { x = pos.x, y = 0.003, z = pos.z }, height = 0.0
                    , shape = FlatPolygon3D { vertices = hexVerts4, fill = "none", stroke = "#AB47BC" }
                    }
            in
            groundRing :: gateArch pos h hw "#6A1B9A"

        ScenarioConfig.InterruptSpec ->
            []


{-| A jump-gate arch: two pylons flanking the node in z, joined by a top beam. -}
gateArch : { x : Float, y : Float, z : Float } -> Float -> Float -> String -> List (SceneObject msg)
gateArch pos h hw colour =
    let
        zoff = hw + 0.18
        topY = h + 0.35
        pylon pz =
            { pos    = { x = pos.x, y = 0.0, z = pos.z + pz }
            , height = topY
            , shape  = Box { topColour = colour, leftColour = darkenHex colour, rightColour = darkenHex colour, w = 0.14, d = 0.14 }
            }
    in
    [ pylon -zoff
    , pylon zoff
    , { pos    = { x = pos.x, y = topY, z = pos.z }
      , height = 0.14
      , shape  = Box { topColour = colour, leftColour = darkenHex colour, rightColour = darkenHex colour, w = 0.14, d = 2.0 * zoff + 0.14 }
      }
    ]


{-| Crude fixed darkening for the small set of gate colours used above. -}
darkenHex : String -> String
darkenHex c =
    case c of
        "#00838F" -> "#004D40"
        "#6A1B9A" -> "#2E0064"
        _         -> "#222"


-- ── Queue tube ────────────────────────────────────────────────────────────────

{-| World-space wire-frame tube outline. Eight Path3D edges define the tube's
silhouette so it reads as a glass conduit at any camera angle. -}
expanseQueueDecor : QueueSpec -> List Priority -> List (SceneObject msg)
expanseQueueDecor spec _ =
    let
        cx   = spec.x / 48.0
        cz   = spec.y / 48.0
        barW = toFloat spec.capacity * 0.4
        h    = spec.h
        lx   = cx - barW / 2
        rx   = cx + barW / 2
        fz   = cz - 0.3
        bz   = cz + 0.3

        p x y z = { x = x, y = y, z = z }

        seg a b =
            { pos    = { x = (a.x + b.x) / 2, y = (a.y + b.y) / 2, z = (a.z + b.z) / 2 }
            , height = 0.0
            , shape  = Path3D { points = [ a, b ], stroke = "#26C6DA", width = 0.9 }
            }
    in
    [ seg (p lx h fz) (p rx h fz)
    , seg (p lx h bz) (p rx h bz)
    , seg (p lx 0 fz) (p rx 0 fz)
    , seg (p lx 0 bz) (p rx 0 bz)
    , seg (p lx 0 fz) (p lx h fz)
    , seg (p rx 0 fz) (p rx h fz)
    , seg (p lx 0 bz) (p lx h bz)
    , seg (p rx 0 bz) (p rx h bz)
    ]


-- ── Queue job objects ─────────────────────────────────────────────────────────

{-| Mini ship silhouette inside the tube, vertically centred in the conduit. -}
expanseJobInQueue : Float -> Float -> Float -> Priority -> SceneObject msg
expanseJobInQueue x h z prio =
    { pos    = { x = x, y = h / 2.0, z = z }
    , height = 0.0
    , shape  = RawSvg (\( sx, sy ) camScale -> miniShipSvg sx sy camScale prio)
    }


miniShipSvg : Float -> Float -> Float -> Priority -> Svg msg
miniShipSvg sx sy camScale prio =
    let
        s  = 0.40 * priorityScale prio * (camScale / 48.0)
        xf = "translate(" ++ String.fromFloat sx ++ "," ++ String.fromFloat sy
             ++ ") scale(" ++ String.fromFloat s ++ ")"
    in
    Svg.g [ SA.transform xf ]
        [ Svg.polygon
            [ SA.points "-2,-7 2,-7 3.5,-2 3,4 0,6 -3,4 -3.5,-2"
            , SA.fill        (priorityColor prio)
            , SA.stroke      "#0b1b26"
            , SA.strokeWidth "1.2"
            , SA.strokeLinejoin "round"
            ] []
        , Svg.rect
            [ SA.x "-1.4", SA.y "2.5"
            , SA.width "2.8", SA.height "2"
            , SA.fill "#1C2F3A"
            ] []
        ]


-- ── Ship marker ───────────────────────────────────────────────────────────────

{-| Per-priority ship silhouette for the expanse theme. Each priority gets a
distinct hull outline, bridge, engine block, and engine count so ships read by
shape alone — not just size and colour. All coords are relative to origin with
bow pointing up (−y); the group transform handles translate + rotate + scale.

  Critical  — MCRN warship: swept wings, narrow bow, 3-engine stern cluster
  High      — Medivac/freighter: wide fat body, high-vis, twin engines
  Normal    — Standard hauler: reference design (unchanged)
  Low       — Derelict shuttle: stubby oval, single centre engine
-}
shipMarker : Float -> Float -> Float -> Float -> Priority -> Svg msg
shipMarker sx sy heading camScale prio =
    let
        pt dx dy = String.fromFloat dx ++ "," ++ String.fromFloat dy

        hd =
            case prio of
                Critical ->
                    { hull   = String.join " "
                        [ pt -1 -10, pt 1 -10
                        , pt 3.8 -3, pt 3.2 4
                        , pt 2.2 7, pt 3.2 9
                        , pt -3.2 9, pt -2.2 7
                        , pt -3.2 4, pt -3.8 -3
                        ]
                    , bridge = String.join " " [ pt -1 -7, pt 1 -7, pt 0.9 -2.5, pt -0.9 -2.5 ]
                    , drive  = String.join " " [ pt -3 7.2, pt 3 7.2, pt 3 9.5, pt -3 9.5 ]
                    , glowXs = [ -1.6, 0, 1.6 ]
                    , glowY  = 10.2
                    }

                High ->
                    { hull   = String.join " "
                        [ pt -3 -8, pt 3 -8
                        , pt 3.8 -1, pt 3.8 5.5
                        , pt 2.5 8.5, pt -2.5 8.5
                        , pt -3.8 5.5, pt -3.8 -1
                        ]
                    , bridge = String.join " " [ pt -2.2 -5, pt 2.2 -5, pt 2 -0.5, pt -2 -0.5 ]
                    , drive  = String.join " " [ pt -3.5 6.5, pt 3.5 6.5, pt 3.5 9, pt -3.5 9 ]
                    , glowXs = [ -2, 2 ]
                    , glowY  = 9.8
                    }

                Normal ->
                    { hull   = String.join " "
                        [ pt -1.8 -9, pt 1.8 -9
                        , pt 3 -5, pt 3 5
                        , pt 2.2 7.5, pt -2.2 7.5
                        , pt -3 5, pt -3 -5
                        ]
                    , bridge = String.join " " [ pt -1.4 -6, pt 1.4 -6, pt 1.1 -2.5, pt -1.1 -2.5 ]
                    , drive  = String.join " " [ pt -2.6 5.2, pt 2.6 5.2, pt 2.6 7.8, pt -2.6 7.8 ]
                    , glowXs = [ -1.3, 1.3 ]
                    , glowY  = 8.2
                    }

                Low ->
                    { hull   = String.join " "
                        [ pt -2 -6, pt 2 -6
                        , pt 2.8 -1, pt 2.5 5
                        , pt 1.5 7, pt -1.5 7
                        , pt -2.5 5, pt -2.8 -1
                        ]
                    , bridge = String.join " " [ pt -1.5 -4, pt 1.5 -4, pt 1.2 -0.5, pt -1.2 -0.5 ]
                    , drive  = String.join " " [ pt -2.2 5.2, pt 2.2 5.2, pt 2.2 7.5, pt -2.2 7.5 ]
                    , glowXs = [ 0 ]
                    , glowY  = 7.8
                    }

        { hull, bridge, drive, glowXs, glowY } = hd

        stroke =
            case prio of
                Critical -> "#ffe08a"
                _        -> "#0b1b26"

        s = priorityScale prio * (camScale / 48.0)

        rot =
            "translate(" ++ String.fromFloat sx ++ " " ++ String.fromFloat sy
                ++ ") rotate(" ++ String.fromFloat heading
                ++ ") scale(" ++ String.fromFloat s ++ ")"

        poly pts fill sw =
            Svg.polygon
                [ SA.points pts, SA.fill fill
                , SA.stroke "#0b1b26", SA.strokeWidth sw, SA.strokeLinejoin "round"
                ]
                []

        engineGlow ex =
            Svg.circle
                [ SA.cx (String.fromFloat ex)
                , SA.cy (String.fromFloat glowY)
                , SA.r "1.3"
                , SA.fill (if prio == Critical then "#ff7043" else "#4dd0e1")
                ]
                [ smilPulse "opacity" "0.4;1;0.4" "0.7s" ]
    in
    Svg.g [ SA.transform rot ]
        ([ Svg.polygon
            [ SA.points hull
            , SA.fill   (priorityColor prio)
            , SA.stroke stroke
            , SA.strokeWidth (if prio == Critical then "1.3" else "0.8")
            , SA.strokeLinejoin "round"
            ]
            []
        , poly drive "#263238" "0.4"
        , poly bridge "#90A4AE" "0.4"
        ]
        ++ List.map engineGlow glowXs
        )


-- ── Hex queue pattern ─────────────────────────────────────────────────────────

{-| SVG <defs> block defining the "hex-queue" pattern used on queue platform tops.

Pointy-top hexagons, side s=5, in screen-space coords (patternUnits=userSpaceOnUse).
Pattern tile: width = sqrt(3)*s ≈ 8.66, height = 3*s = 15. -}
hexQueueDefs : Svg msg
hexQueueDefs =
    Svg.node "defs"
        []
        [ Svg.node "pattern"
            [ SA.id "hex-queue"
            , SA.patternUnits "userSpaceOnUse"
            , SA.width "8.66"
            , SA.height "15"
            ]
            [ Svg.rect [ SA.width "8.66", SA.height "15", SA.fill "#8D4004" ] []
            , Svg.polygon
                [ SA.points "4.33,0 8.66,2.5 8.66,7.5 4.33,10 0,7.5 0,2.5"
                , SA.fill "none"
                , SA.stroke "#5A2000"
                , SA.strokeWidth "0.7"
                ] []
            , Svg.polygon
                [ SA.points "0,7.5 4.33,10 4.33,15 0,17.5 -4.33,15 -4.33,10"
                , SA.fill "none"
                , SA.stroke "#5A2000"
                , SA.strokeWidth "0.7"
                ] []
            , Svg.polygon
                [ SA.points "8.66,7.5 13,10 13,15 8.66,17.5 4.33,15 4.33,10"
                , SA.fill "none"
                , SA.stroke "#5A2000"
                , SA.strokeWidth "0.7"
                ] []
            ]
        ]
